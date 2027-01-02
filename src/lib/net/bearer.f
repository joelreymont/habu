\ bearer.f - OAuth bearer tokens (RFC 6750) on Habu's HTTP server. A route
\ admits a request whose Authorization carries a compact JWS that one issuer
\ signed RS256 with a key of its JWK Set, whose iss and aud name that issuer
\ and this server, and whose exp and nbf hold (RFC 7515, 7517, 7519). The host
\ states the issuer with ISSUER! before HTTP:START, guards a route with
\ `req res BEARER:ADMIT? if ... then`, reads the caller's claims with CLAIM$,
\ CLAIM-HOLDS?, CLAIM-EACH and EXPIRES and its token with TOKEN$. CALLER?
\ guards a route for a person whose token holds the stated scope or an app
\ APP! lists; PERSON? and CALLER-KEY say which it is.
\ METADATA! names this server's protected-resource metadata
\ (RFC 9728 5.1) and the scope its tokens need (RFC 6750 3) in each 401
\ challenge, and RESOURCE-METADATA answers that metadata's GET (RFC 9728 3),
\ which METADATA-ROUTES routes to it; beside that scope both name
\ offline_access, without which Entra gives a client no refresh token.
\ As a client, TOKEN gets a token from the token endpoint CLIENT! names, for
\ the client itself (RFC 6749 4.4) or for a person (Entra On-Behalf-Of),
\ REFRESH renews one with a refresh grant (RFC 6749 6), and REDEEM redeems a
\ sign-in's code (RFC 6749 4.1.3), trusting the person's tokens only once the
\ ID token passes OpenID Connect Core 3.1.3.7's checks; CURRENT keeps TOKEN's
\ token per grant and scope. REDEEM-AT and REFRESH-AT redeem a code and renew
\ a token for a client the caller states, whose server issues no ID token.
\ Each 2xx token answer's string scope member, the scope granted (RFC 6749
\ 5.1), is logged at info after the answer's status; no token is.
\ IDENTITY-TOKEN appends a managed identity's token for a resource from
\ Azure's metadata service at an origin (IMDS$), and USER-IDENTITY-TOKEN the
\ token of the user-assigned managed identity a client id names, each kept
\ per origin, client id and resource. Every other
\ URL BEARER fetches or advertises is https, or http to a loopback IP literal
\ for tests.
\ STORAGE CLASS. PROCESS-WIDE: the issuer, the apps APP! lists, the challenges,
\ resource and scope METADATA! states, and the path METADATA-ROUTES routes,
\ written before HTTP serves; KEYS-TIMEOUT-MS and TOKEN-TIMEOUT-MS, set at
\ load and changed only by tests; the key set, read and replaced under
\ KEYS-LOCK and fetched over CURL outside it by one task at a time, and its
\ keys decoded and checked once a round, under KEYS-LOCK; the tasks waiting
\ for that fetch, each linked by a record its wait owns, and the count of
\ fetches returned, under KEYS-LOCK; the client CLIENT!
\ states, written before any TOKEN, REFRESH or REDEEM; LINK-CLIENT, which
\ WEB-SESSION writes before HTTP serves; the idle CURL handles
\ EXCHANGE pools for later asks, under POOL-LOCK; and the entries CURRENT
\ keeps, one per scope for the client and one per assertion's SHA-256 and
\ scope for a person, freed once idle and stale, and IDENTITY-TOKEN and
\ USER-IDENTITY-TOKEN keep, one per origin, client id and resource, their
\ keys, links and users under ENTRIES-LOCK and their tokens each under its own
\ lock; CLIENT! empties CURRENT's.
\ CALLER-OWNED: the client REDEEM-AT and REFRESH-AT are given, and its texts.
\ TASK-LOCAL: TASK:+USER slots holding the admitted request and each request's
\ token, and the scratch a task makes on its first check, which its end frees,
\ the main thread's kept by the process.
\
\ Key lookup: a task looks for the token's kid in the cached key set under
\ KEYS-LOCK. When the set is empty or lacks the kid, no task is fetching and
\ no fetch returned within the last REFETCH-MS, that task becomes the one
\ fetcher: it fetches outside the lock, an accepted set replaces the cached one,
\ and it looks again; a kid the set lacks is invalid while the last fetch
\ accepted a set, else unavailable. A task that finds the kid missing while a
\ fetch is in flight waits parked for that fetch, then looks again; the others
\ answer from the set as it stands. The fetch's return wakes every waiter, and
\ a TASK:HALT ends a wait at once.
\
\ A kept entry's life, each step under ENTRIES-LOCK. An entry is in use while
\ it has users, the tasks between ENTRY-FOR and HELD's end, which hold or wait
\ on its lock; else it is idle. ENTRY-FOR hands out the key's entry: a found
\ entry gains a user; a new key links an entry with one user, a person's after
\ unlinking, wiping and freeing every idle person entry whose token is stale.
\ HELD's end takes the user away. Only an idle entry is freed, so no task holds
\ or waits on a freed entry.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/base64.f
require src/lib/json.f
require src/lib/log.f
require src/lib/task.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/adt/nullable.f
require src/core/exit-status.f
require src/lib/crypto/evp.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/reason.f
require src/lib/uri.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/net/http-router.f
require src/lib/time.f

package BEARER
public

-9630 s" no answer from the token endpoint" ERROR:CODE E-TRANSFER
-9631 s" the issuer rejected the request with a 4xx a retry will not change" ERROR:CODE E-REJECTED
-9632 s" a URL is not https (state https, or http only to 127.0.0.0/8 or [::1]), a METADATA! URL is not /.well-known/oauth-protected-resource right after its authority, then nothing or a path with no query or fragment (insert the segment before the resource's path; drop the query and fragment), a METADATA! URL holds a quote, backslash, brace, control or non-ASCII byte (percent-encode it), a scope is not tokens of printable ASCII but quote and backslash one space apart (remove the other bytes and spaces), a CLIENT! id or secret holds a control or non-ASCII byte (drop the line end a pasted or piped value keeps), a WEB-SESSION:START URL holds a byte outside $21..$7E, its redirect URI a query, fragment or brace, its authorize URL a fragment, its idle is under 1 ms, its key is not 32 bytes, or its store is no directory and cannot be made, is one others may reach or leaves its files' paths past PATH-CAP, or an APP! id is empty or holds a space, control or non-ASCII byte (state the app's client id alone)"
   ERROR:CODE E-OPERAND
-9633 s" the token endpoint answered a status a retry may change, or no key set could be fetched to check its ID token" ERROR:CODE E-UNAVAILABLE
-9634 s" the token endpoint answered a reply TOKEN, REFRESH or REDEEM cannot use" ERROR:CODE E-RESPONSE
private
EXPORT URI:DOT
EXPORT URI:HTTP-READ
EXPORT HTTP:OUT-OF-TURN
EXPORT HTTP:NOT-RUNNING
-9630 constant E-FIRST
-9639 constant E-LAST

60 constant LEEWAY-S                \ seconds of clock skew between issuer and server
$20 constant DIGEST-BYTES            \ a SHA-256
SHA256-CTX-BYTES DIGEST-BYTES + constant HASH-BYTES  \ its context, then it
$10000 constant KEYS-CAP            \ the largest key set text accepted
variable KEYS-TIMEOUT-MS            \ protective: the bound on the key set's whole answer
5000 KEYS-TIMEOUT-MS !
1000 constant REFETCH-MS
8 constant EXPONENT-CAP

0 constant ADMITTED
1 constant NO-TOKEN                 \ 401 challenging Bearer
2 constant INVALID                  \ 401 challenging Bearer error="invalid_token"
3 constant UNAVAILABLE              \ 503: no key set holding the kid, and none could be fetched

TYPED-VARIABLE ISSUER str SCRATCH-ONLY
TYPED-VARIABLE AUDIENCE str SCRATCH-ONLY
TYPED-VARIABLE KEYS-URL str SCRATCH-ONLY

: ISSUER$ ( -- str ) ISSUER @ ;
: AUDIENCE$ ( -- str ) AUDIENCE @ ;
: KEYS-URL$ ( -- str ) KEYS-URL @ ;

\ NAMED, an allocation holding METADATA!'s statement: the two challenges
\ naming its URL and scope, CHALLENGES-U bytes, the no-token one's NAMED-U
\ bytes first; then the resource its URL names, RESOURCE-U bytes, none
\ without a URL; then the scope. Empty while neither is stated. A built
\ program starts with the plain challenges: every cell here is scratch, zero
\ in the built program.
TYPED-VARIABLE NAMED SPAN:span<u8> SCRATCH-ONLY
SCRATCH-VARIABLE NAMED-U
SCRATCH-VARIABLE CHALLENGES-U
SCRATCH-VARIABLE RESOURCE-U

: NAMED-SPAN ( -- SPAN:span<u8> ) NAMED @ ;
: CHALLENGES ( -- SPAN:span<u8> ) NAMED-SPAN CHALLENGES-U @ SPAN:TAKE ;

: RESOURCE$ ( -- str )
   NAMED-SPAN CHALLENGES-U @ SPAN:SKIP RESOURCE-U @ SPAN:TAKE SPAN:$ ;

: SCOPE$ ( -- str )
   NAMED-SPAN CHALLENGES-U @ RESOURCE-U @ + SPAN:SKIP SPAN:$ ;

\ The path METADATA-ROUTES gave HTTP, whose routes read it in place; made at
\ its first call, so a built program keeps none.
TYPED-VARIABLE ROUTE-PATH nullable<VEC:vector<u8>> SCRATCH-ONLY

\ The ids APP! lists, one space apart; made at the first APP!, so a built
\ program keeps none.
TYPED-VARIABLE APPS nullable<VEC:vector<u8>> SCRATCH-ONLY

: APPS$ ( -- str )
   APPS @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;

\ The vector the cell holds, made if it holds none.
: MADE-VEC ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> ) {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

public
\ A task parked in PARKED-UNTIL, which owns it: linked in the list it waits on
\ from before its first check until it leaves, by a throw too.
STRUCTURE waiter OPAQUE DERIVE addr
   FIELD next ^waiter   \ the record linked after it, NULL-PTR for the last
   FIELD task ^n        \ TASK:SELF, which TASK:WAKE takes
;STRUCTURE
private

\ The key set's text, under KEYS-LOCK with KEYS-AT, FETCHING, PARKED, ROUND,
\ MISSED and the JWKS words below; FETCHED and ACCEPTED are the fetcher's alone.
KEYS-CAP SCRATCH-BUFFER: KEYS
SCRATCH-VARIABLE KEYS-U
SCRATCH-VARIABLE KEYS-AT            \ when the last fetch returned, a mono-ns; 0 before any
TYPED-VARIABLE FETCHING bool SCRATCH-ONLY
TYPED-VARIABLE PARKED ^waiter SCRATCH-ONLY \ the first waiter, NULL-PTR for none
SCRATCH-VARIABLE ROUND              \ fetches returned
TYPED-VARIABLE MISSED bool SCRATCH-ONLY \ the last fetch accepted no key set
TYPED-VARIABLE FETCHED nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE ACCEPTED bool SCRATCH-ONLY \ FETCHED holds a key set
TASK:FACILITY KEYS-LOCK
KEYS-LOCK TASK:FACILITY-INIT

\ A signing key of KEYS, its kid, n and e decoded into JWKS-BYTES; a broken one,
\ whose n or e is malformed or fails CRYPTO:RS256-CHECK, keeps kid and element.
STRUCTURE jwk DERIVE addr
   FIELD kid SPAN:span<u8>
   FIELD modulus SPAN:span<u8>
   FIELD exponent SPAN:span<u8>
   FIELD element JSON:value
   FIELD broken bool
;STRUCTURE

\ KEYS's signing keys as of round JWKS-ROUND, JWKS-U of them: each holds 22 text
\ bytes at least ({"kid":"","kty":"RSA"}) and decodes to no more than its text.
KEYS-CAP 22 / constant JWKS-CAP
JWKS-CAP TYPED-BUFFER JWKS jwk SCRATCH-ONLY
SCRATCH-VARIABLE JWKS-U
SCRATCH-VARIABLE JWKS-ROUND
KEYS-CAP SCRATCH-BUFFER: JWKS-BYTES
SCRATCH-VARIABLE JWKS-BYTES-U

\ PRESENTED and SIGNED borrow the token; HEADER, CLAIMS, SIGNATURE and KID the
\ rooms OPEN decodes it into; MODULUS and EXPONENT the task's scratch.
TASK:+USER PRESENTED SPAN:span<u8>
TASK:+USER SIGNED SPAN:span<u8>
TASK:+USER HEADER JSON:value
TASK:+USER CLAIMS JSON:value
TASK:+USER SIGNATURE SPAN:span<u8>
TASK:+USER KID SPAN:span<u8>
TASK:+USER MODULUS SPAN:span<u8>
TASK:+USER EXPONENT SPAN:span<u8>

\ The running task's: PASSED is nonzero while FROM, a request's number, stands
\ admitted by ADMIT? or SESSION-OUTCOME, neither rejected by CALLER? nor ended
\ by REDEEM.
TASK:+USER PASSED n
TASK:+USER FROM n

\ The scratch, made on the task's first check and freed at its end: a block
\ made at load lives in the loading process.
TASK:+USER SCRATCH-CELL nullable<VEC:vector<u8>>

: GIVE-BACK ( ^nullable<VEC:vector<u8>> -- )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE cell ! ;

: TASK-END ( -- ) SCRATCH-CELL GIVE-BACK ;

\ The main thread has no end to release at.
: TASK-MINE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF
         TASK:SELF-N 0<> if ['] TASK-END TASK:SELF TASK:AT-EXIT then
         cell MADE-VEC
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ The scratch: rooms as long as the token PRESENTED holds, for its segments,
\ the note (kid, then CLAIM$'s claim) and, apart, WORDS$'s claim; then the key.
: TOKEN-U ( -- n ) PRESENTED @ SPAN:LEN ;
0 constant SEGMENTS-OFF
: NOTE-OFF ( -- n ) TOKEN-U ;
: WORDS-OFF ( -- n ) TOKEN-U 2 * ;
: MODULUS-OFF ( -- n ) TOKEN-U 3 * ;
: EXPONENT-OFF ( -- n ) MODULUS-OFF CRYPTO:RS256-MAX-BYTES + ;
: SCRATCH-BYTES ( -- n ) EXPONENT-OFF EXPONENT-CAP + ;
: SCRATCH ( -- ^VEC:vector<u8> ) SCRATCH-CELL TASK-MINE ;

\ The token the task checks, its scratch grown to hold the token's rooms. The
\ scratch keeps its room, so it grows only past the longest token yet.
: PRESENT ( SPAN:span<u8> -- )
   PRESENTED !
   SCRATCH SCRATCH-BYTES VEC:ENSURE-N ;

: HEADER@ ( -- JSON:value ) HEADER @ ;
: CLAIMS@ ( -- JSON:value ) CLAIMS @ ;

: ROOM ( n n -- SPAN:span<u8> )
   {: off:n len:n :}
   SCRATCH VEC:SPAN off len SPAN:SUB ;

: DECODED ( str SPAN:span<u8> -- SPAN:span<u8> )
   {: s:str room :}
   s room BASE64:DECODE-URL {: got:n :}
   room 0 got SPAN:SUB ;


\ Input's fault: a JSON reader code JSON:INPUT-FAULT? names, or malformed
\ base64url.
: MALFORMED? ( n -- bool )
   {: code:n :}
   code JSON:INPUT-FAULT?
   code E-BASE64-LAST >= code E-BASE64-FIRST <= and or ;

: STEP ( [ bool -- bool ] -- bool )
   false swap catch {: ok code:n :}
   code 0= if ok exit then
   code MALFORMED? if false exit then
   code throw ;


: HAS? ( JSON:value str -- bool )
   JSON:FIND MATCH option
      none OF false ENDOF
      some OF {: v :} true ENDOF
   ;MATCH ;

\ Whether the member is a string equal to the text; the flag when the object
\ lacks it.
: MEMBER-IS? ( JSON:value str str bool -- bool )
   {: obj k:str w:str absent:bool :}
   obj k JSON:FIND MATCH option
      none OF absent ENDOF
      some OF w JSON:STRING= ENDOF
   ;MATCH ;

: INT-OF ( JSON:value -- n bool )
   {: v :}
   v JSON:INTEGER? 0= if 0 false exit then
   v JSON:>N true ;

\ An integer member that fits a cell; false when it is absent or no such
\ number.
: MEMBER-INT ( JSON:value str -- n bool )
   JSON:FIND MATCH option
      none OF 0 false ENDOF
      some OF INT-OF ENDOF
   ;MATCH ;

\ The decoded string copied into the room, its length: each caller's room is at
\ least the encoded text, which a decoded string never outgrows.
: COPIED ( str SPAN:span<u8> -- n )
   {: s:str room :}
   s room SPAN:COPY s STR:LEN ;

: INTO-ROOM ( JSON:value SPAN:span<u8> -- n )
   {: v room :}
   v JSON:STRING? 0= if -1 exit then
   v [: room COPIED ;] JSON:WITH-STRING ;

\ A string member decoded into the room; false when it is absent or no string.
: DECODED$ ( JSON:value str SPAN:span<u8> -- str bool )
   {: room :}
   JSON:FIND MATCH option
      none OF -1 ENDOF
      some OF room INTO-ROOM ENDOF
   ;MATCH {: got:n :}
   got 0< if s" " false exit then
   room SPAN:$ STR:DATA got >str true ;

: NOTE$ ( JSON:value str -- str bool )
   NOTE-OFF TOKEN-U ROOM DECODED$ ;


\ The token of the sole Authorization, when its scheme is Bearer, compared
\ case-insensitively (RFC 6750 2.1).
: TOKEN? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" Authorization" HTTP:HEADER-COUNT-OF 1 <> if false exit then
   asked s" Authorization" HTTP:HEADER-OF$ drop {: v:str :}
   v STR:LEN 7 <= if false exit then
   v STR:DATA 6 >str s" Bearer" STR:=CI 0= if false exit then
   v STR:DATA 6 + c@ 32 <> if false exit then
   v STR:DATA 7 + v STR:LEN 7 - SPAN:MAKE PRESENT true ;

: SEGMENT ( str SPAN:span<u8> n -- SPAN:span<u8> )
   SPAN:SKIP DECODED ;

\ PRESENTED into the rooms, segments then kid: true for an object header
\ naming a kid and object claims; a repeated member throws (RFC 7519 §4).
: OPEN ( SPAN:span<u8> SPAN:span<u8> -- bool )
   {: segs note :}
   PRESENTED @ SPAN:$ {: s:str :}
   s STR:DATA {: t:^ :}
   s STR:LEN {: u:n :}
   s 0 DOT {: d1:n :}
   d1 u = if false exit then
   s d1 1+ DOT {: d2:n :}
   d2 u = if false exit then
   s d2 1+ DOT u <> if false exit then
   t d1 >str segs 0 SEGMENT {: head :}
   t d1 + 1+ d2 d1 - 1- >str segs head SPAN:LEN SEGMENT {: body :}
   t d2 + 1+ u d2 - 1- >str segs head SPAN:LEN body SPAN:LEN + SEGMENT
      SIGNATURE !
   t d2 SPAN:MAKE SIGNED !
   head SPAN:$ JSON:PARSE {: h :}
   h JSON:OBJECT? 0= if false exit then
   body SPAN:$ JSON:PARSE {: c :}
   c JSON:OBJECT? 0= if false exit then
   h HEADER !
   c CLAIMS !
   h s" kid" note DECODED$ {: k:str named:bool :}
   k STR:DATA k STR:LEN SPAN:MAKE KID ! named ;


\ A string base64url-decoded into the room; empty for another kind.
: KEY-BYTES ( JSON:value SPAN:span<u8> -- SPAN:span<u8> )
   {: v room :}
   v JSON:STRING? 0= if s" " room DECODED exit then
   v [: room DECODED ;] JSON:WITH-STRING ;

\ A string member base64url-decoded into the room; empty when it is absent or
\ no string.
: KEY-PART ( JSON:value str SPAN:span<u8> -- SPAN:span<u8> )
   {: room :}
   JSON:FIND MATCH option
      none OF s" " room DECODED ENDOF
      some OF room KEY-BYTES ENDOF
   ;MATCH ;

\ Whether a key set's element may sign a token: an RSA key whose use, when
\ stated, is sig and whose alg, when stated, is RS256.
: SIGNING? ( JSON:value -- bool )
   {: m :}
   m JSON:OBJECT? 0= if false exit then
   m s" kty" s" RSA" false MEMBER-IS? 0= if false exit then
   m s" use" s" sig" true MEMBER-IS? 0= if false exit then
   m s" alg" s" RS256" true MEMBER-IS? ;

\ The element's n and e decoded into the task's scratch; a malformed one
\ throws, being the issuer's fault, not the caller's.
: DECODE-KEY ( JSON:value -- )
   {: m :}
   m s" n" MODULUS-OFF CRYPTO:RS256-MAX-BYTES ROOM KEY-PART MODULUS !
   m s" e" EXPONENT-OFF EXPONENT-CAP ROOM KEY-PART EXPONENT ! ;

\ Under KEYS-LOCK: JWKS-BYTES's free bytes, at most cap of them.
: FREE-ROOM ( n -- SPAN:span<u8> )
   {: cap:n :}
   KEYS-CAP JWKS-BYTES-U @ - cap min {: u:n :}
   JWKS-BYTES JWKS-BYTES-U @ + u SPAN:MAKE ;

\ Under KEYS-LOCK: a member base64url-decoded into JWKS-BYTES, at most cap
\ bytes, as KEY-PART decodes it.
: JWK-PART ( JSON:value str n -- SPAN:span<u8> )
   FREE-ROOM KEY-PART {: part :}
   part SPAN:LEN JWKS-BYTES-U +!
   part ;

: DECODE-JWK ( JSON:value ^jwk -- )
   {: m k:^jwk :}
   m s" n" CRYPTO:RS256-MAX-BYTES JWK-PART k JWK-MODULUS !
   m s" e" EXPONENT-CAP JWK-PART k JWK-EXPONENT ! ;

\ Under KEYS-LOCK: a signing element with a kid kept as the next JWK, broken
\ when decoding or checking its n and e throws.
: KEEP-JWK ( JSON:value -- )
   {: m :}
   m SIGNING? 0= if exit then
   m s" kid" KEYS-CAP FREE-ROOM DECODED$ 0= if drop exit then
   {: kid:str :}
   JWKS-U @ JWKS {: k:^jwk :}
   kid STR:DATA kid STR:LEN SPAN:MAKE k JWK-KID !
   kid STR:LEN JWKS-BYTES-U +!
   m k JWK-ELEMENT !
   [: m k DECODE-JWK
      k JWK-MODULUS @ SPAN:$ k JWK-EXPONENT @ SPAN:$ CRYPTO:RS256-CHECK ;]
   catch 0<> k JWK-BROKEN !
   1 JWKS-U +! ;

\ Under KEYS-LOCK: KEYS changes only with ROUND, so its keys are kept once a
\ round. The cached set is one a fetch accepted, so its keys member is an array.
: JWKS-READY ( -- )
   JWKS-ROUND @ ROUND @ = if exit then
   0 JWKS-U ! 0 JWKS-BYTES-U !
   KEYS KEYS-U @ >str JSON:PARSE s" keys" JSON:GET
   [: KEEP-JWK ;] JSON:EACH
   ROUND @ JWKS-ROUND ! ;

\ The kept bytes copied into the task's room.
: COPIED-PART ( SPAN:span<u8> n n -- SPAN:span<u8> )
   ROOM {: room :}
   SPAN:$ room COPIED {: got:n :}
   room 0 got SPAN:SUB ;

\ Under KEYS-LOCK: the JWK into the task's scratch. A broken one throws as it
\ did when kept: its n or e fails to decode, else the check's E-KEY.
: CHOSEN ( ^jwk -- )
   {: k:^jwk :}
   k JWK-BROKEN @ if k JWK-ELEMENT @ DECODE-KEY CRYPTO:E-KEY throw then
   k JWK-MODULUS @ MODULUS-OFF CRYPTO:RS256-MAX-BYTES COPIED-PART
      MODULUS !
   k JWK-EXPONENT @ EXPONENT-OFF EXPONENT-CAP COPIED-PART
      EXPONENT ! ;

: KID? ( str n -- bool ) JWKS JWK-KID @ SPAN:$ STR:= ;

\ Under KEYS-LOCK: the first JWK naming the token's kid, into the task's
\ scratch.
: SELECT? ( -- bool )
   KEYS-U @ 0= if false exit then
   JWKS-READY
   KID @ SPAN:$ {: kid:str :}
   JWKS-U @ 0 ?do
      kid i KID? if i JWKS CHOSEN true unloop exit then
   loop false ;


: OPEN-LINE ( -- )  LOG:ERROR s" bearer" LOG:LINE ;

\ Opens a failed key set fetch's line; LOOKUP starts at most one fetch per
\ REFETCH-MS, which bounds these lines.
: FETCH-LINE ( -- )
   OPEN-LINE s" key set fetch from " LOG:TEXT+  KEYS-URL$ LOG:TEXT+ ;

: FETCH-;LINE ( -- )
   s" ; tokens signed by a key not held are not admitted until a fetch"
   LOG:TEXT+  s"  succeeds; the first such token after " LOG:TEXT+
   REFETCH-MS LOG:INT+  s"  ms fetches again" LOG:TEXT+  LOG:;LINE ;

: CURL+ ( CURL:code -- )
   {: rc:CURL:code :}
   s"  failed: curl " LOG:TEXT+  rc CURL:CODE>N LOG:INT+
   s" : " LOG:TEXT+  rc CURL:ERROR$ LOG:TEXT+ ;
: FETCH-FAULT ( CURL:code -- )  FETCH-LINE CURL+ FETCH-;LINE ;

: FETCH-STATUS ( n -- )
   FETCH-LINE s"  answered " LOG:TEXT+  LOG:INT+  FETCH-;LINE ;

: FETCH-PAST ( -- )
   FETCH-LINE s" : answer past " LOG:TEXT+  KEYS-CAP LOG:INT+
   s"  bytes" LOG:TEXT+  FETCH-;LINE ;

: FETCH-NO-SET ( -- )
   FETCH-LINE S\" : answer holds no \"keys\" array" LOG:TEXT+  FETCH-;LINE ;

: OK? ( CURL:status -- bool )
   MATCH CURL:status
      ok OF true ENDOF
      failed OF FETCH-FAULT false ENDOF
   ;MATCH ;

: FETCHED-LEN ( CURL:fetch-result -- n )
   MATCH CURL:fetch-result
      response OF {: status:CURL:http-status got:len :}
         status CURL:HTTP-STATUS>N {: code:n :}
         code 200 = if got LEN>N else code FETCH-STATUS -1 then ENDOF
      truncated OF drop drop FETCH-PAST -1 ENDOF
      failed OF FETCH-FAULT -1 ENDOF
   ;MATCH ;

: TRANSFER ( CURL:handle -- n )
   {: h:CURL:handle :}
   h KEYS-URL$ CURL:URL! OK? 0= if -1 exit then
   h KEYS-TIMEOUT-MS @ >MS CURL:TIMEOUT! OK? 0= if -1 exit then
   h KEYS-CAP >LEN FETCHED MADE-VEC CURL:PERFORM FETCHED-LEN ;

: FETCHED$ ( -- str ) FETCHED MADE-VEC VEC:BYTES ;

: KEY-SET? ( -- bool )
   FETCHED$ JSON:PARSE {: set :}
   set JSON:OBJECT? 0= if false exit then
   set s" keys" JSON:FIND MATCH option
      none OF false ENDOF
      some OF JSON:ARRAY? ENDOF
   ;MATCH ;

: FETCH-UNREAD ( n -- )
   FETCH-LINE s" : answer not read as JSON: " LOG:TEXT+  LOG:CODE+
   FETCH-;LINE ;

\ Whether FETCHED is a key set, else one line logged saying why not.
: SET-READ? ( -- bool )
   false [: drop KEY-SET? ;] catch {: set code:n :}
   code 0= if set 0= if FETCH-NO-SET then set exit then
   code MALFORMED? 0= if code throw then
   code FETCH-UNREAD false ;

\ FETCHED is made on the first fetch: a block made at load lives in the
\ loading process, never in a program built from it.
: FETCHED-READY ( -- )
   FETCHED MADE-VEC 0 VEC:RESIZE ;

\ Outside KEYS-LOCK: the issuer's key set into the empty FETCHED, ACCEPTED
\ when answered whole with 200 as a key set, else one line logged saying why.
: FETCH ( -- )
   false ACCEPTED !
   FETCHED-READY
   CURL:INIT
   MATCH CURL:init-result
      ready OF {: h:CURL:handle :}
         [: h TRANSFER ;] [: h CURL:CLEANUP ;] finally ENDOF
      failed OF FETCH-FAULT -1 ENDOF
   ;MATCH 0< if exit then
   SET-READ? ACCEPTED ! ;

: LOCKED ( R [ R -- S ] -- S )
   KEYS-LOCK TASK:GET [: KEYS-LOCK TASK:RELEASE ;] finally ;

\ Under KEYS-LOCK.
: DUE? ( -- bool )
   KEYS-AT @ 0= if true exit then
   mono-ns KEYS-AT @ - REFETCH-MS TIME:NS-PER-MS * >= ;

\ Under KEYS-LOCK: the token's key from the set as it stands, into the task's
\ scratch; after a failed fetch a kid the set lacks may be one rotated in.
: CACHED ( -- n )
   KEYS-U @ 0= if UNAVAILABLE exit then
   SELECT? if ADMITTED exit then
   MISSED @ if UNAVAILABLE else INVALID then ;

ENUM lookup-step
   VARIANT answer FIELD outcome n ;VARIANT
   VARIANT fetch ;VARIANT
   VARIANT wait FIELD round n ;VARIANT
;ENUM

\ Under KEYS-LOCK.
: LOOKUP ( -- lookup-step )
   CACHED {: found:n :}
   found ADMITTED = if found construct lookup-step answer exit then
   FETCHING @ if ROUND @ construct lookup-step wait exit then
   DUE? 0= if found construct lookup-step answer exit then
   true FETCHING ! construct lookup-step fetch ;

\ Under KEYS-LOCK: FETCHED, at most KEYS-CAP bytes, into KEYS.
: KEEP-SET ( -- )
   FETCHED$ {: src:str :}
   src STR:DATA KEYS src STR:LEN BYTE-COPY src STR:LEN KEYS-U ! ;

\ The quotation run holding the lock, a TASK:FACILITY.
: UNDER ( R [ R -- S ] ^n -- S ) {: lock:^ :}
   lock TASK:GET [: lock TASK:RELEASE ;] finally ;

\ Under the list's lock: the waiter linked first in the list.
: PARK ( ^waiter ^^waiter -- ) {: w:^ list:^ :}
   list @ w WAITER-NEXT !  w list ! ;

\ Under the list's lock: the waiter unlinked from the list, which holds it.
: UNPARK ( ^waiter ^^waiter -- ) {: w:^ list:^ :}
   list @ w = if w WAITER-NEXT @ list ! exit then
   list @ begin dup WAITER-NEXT @ w <> while WAITER-NEXT @ repeat
   w WAITER-NEXT @ swap WAITER-NEXT ! ;

\ Under the list's lock: every waiter linked woken; each unlinks itself.
: WOKEN ( ^^waiter -- )
   @ begin dup NULL-PTR <> while
      dup WAITER-TASK @ TASK:WAKE  WAITER-NEXT @
   repeat drop ;

\ Parks the task on the list until done, run holding lock, a TASK:FACILITY,
\ answers true; a TASK:HALT ends the wait, served before each TASK:WAIT.
: PARKED-UNTIL ( ^^waiter ^n [ -- bool ] -- )
   {: list:^ lock:^ done :}
   HEAP:ALLOCATOR [type] waiter ALLOC:NEW {: w:^ :}
   TASK:SELF w WAITER-TASK !
   [: w list PARK ;] lock UNDER
   [: begin
         0 TASK:HALT-UNWIND
         done lock UNDER 0=
      while TASK:WAIT repeat ;]
   [: [: w list UNPARK ;] lock UNDER
      HEAP:ALLOCATOR w ALLOC:DELETE ;] finally ;

\ Under KEYS-LOCK: the fetch has returned, by a throw too.
: RETURNED ( -- )
   ACCEPTED @ if KEEP-SET then
   ACCEPTED @ 0= MISSED !
   mono-ns KEYS-AT !
   1 ROUND +!
   false FETCHING !
   PARKED WOKEN ;

: SETTLE ( -- ) [: RETURNED ;] LOCKED ;

\ Under KEYS-LOCK: whether the fetch of the round has returned.
: ROUND-OVER? ( n -- bool ) ROUND @ <> ;

\ Waits parked until the fetch of the round returns or a TASK:HALT ends it.
: AWAIT ( n -- )
   {: r:n :}
   PARKED KEYS-LOCK [: r ROUND-OVER? ;] PARKED-UNTIL ;

\ The token's key into the task's scratch, as CACHED answers.
\ KEYS-TIMEOUT-MS bounds the fetch a waiter waits for.
: KEY ( -- n )
   [: LOOKUP ;] LOCKED MATCH lookup-step
      answer OF ENDOF
      fetch OF
         [: FETCH ;] [: SETTLE ;] finally [: CACHED ;] LOCKED
      ENDOF
      wait OF AWAIT [: CACHED ;] LOCKED ENDOF
   ;MATCH ;


\ Only RS256 is ever verified, which rejects alg none and HS256; a header with
\ crit names extensions this verifier does not understand (RFC 7515 4.1.11).
: RS256? ( -- bool )
   HEADER@ s" alg" s" RS256" false MEMBER-IS? 0= if false exit then
   HEADER@ s" crit" HAS? if false exit then
   MODULUS @ SPAN:$ EXPONENT @ SPAN:$
   SIGNED @ SPAN:$ SIGNATURE @ SPAN:$ CRYPTO:RS256-VERIFY? ;

\ Whether the value is the string or an array holding it as an element.
: CONTAINS? ( JSON:value str -- bool )
   {: v w:str :}
   v JSON:STRING? if v w JSON:STRING= exit then
   v JSON:ARRAY? 0= if false exit then
   false v [: w JSON:STRING= nip dup 0= ;] JSON:EACH-WHILE ;

: HOLDS? ( JSON:value str str -- bool )
   {: obj k:str w:str :}
   obj k JSON:FIND MATCH option
      none OF false ENDOF
      some OF w CONTAINS? ENDOF
   ;MATCH ;

: AUDIENCE? ( str -- bool )
   {: aud:str :}
   CLAIMS@ s" aud" aud HOLDS? ;

\ The offset of the first space at or after from, or the end.
: SPACE-AT ( str n -- n )
   {: s:str from:n :}
   s STR:LEN from ?do
      s STR:DATA i + c@ $20 = if i unloop exit then
   loop s STR:LEN ;

\ Whether the name is one of the text's words from the offset on, runs of
\ bytes but spaces.
: WORD-FROM? ( str str n -- bool )
   {: s:str w:str from:n :}
   from begin {: at:n :} at s STR:LEN < while
      s at SPACE-AT {: to:n :}
      to at > if
         s STR:DATA at + to at - >str w STR:= if true exit then
      then
      to 1+
   repeat false ;

\ Appends a word to a list WORD-FROM? reads.
: WORD+ ( str ^VEC:vector<u8> -- )
   {: w:str list:^ :}
   list VEC:COUNT 0 > if s"  " list VEC:APPEND then
   w list VEC:APPEND ;

: WORDS$ ( str -- str bool )
   CLAIMS@ swap WORDS-OFF TOKEN-U ROOM DECODED$ ;

\ A string claim splits into words here, where AUDIENCE? compares aud whole
\ (RFC 7519 4.1.3).
: HELD? ( str str -- bool )
   {: name:str w:str :}
   name WORDS$ if w 0 WORD-FROM? exit then
   drop CLAIMS@ name w HOLDS? ;

: VALID? ( str n -- bool )
   {: aud:str now:n :}
   CLAIMS@ s" iss" ISSUER$ false MEMBER-IS? 0= if false exit then
   aud AUDIENCE? 0= if false exit then
   CLAIMS@ s" exp" MEMBER-INT 0= if drop false exit then
   now LEEWAY-S - > 0= if false exit then
   CLAIMS@ s" nbf" HAS? 0= if true exit then
   CLAIMS@ s" nbf" MEMBER-INT 0= if drop false exit then
   now LEEWAY-S + <= ;


: VERDICT ( -- n )
   SEGMENTS-OFF TOKEN-U ROOM {: segs :}
   NOTE-OFF TOKEN-U ROOM {: note :}
   [: drop segs note OPEN ;] STEP 0= if INVALID exit then
   KEY {: found:n :}
   found ADMITTED <> if found exit then
   RS256? 0= if INVALID exit then
   [: drop AUDIENCE$ epoch-seconds VALID? ;] STEP 0= if INVALID exit then
   ADMITTED ;

: OUTCOME ( HTTP:request -- n )
   TOKEN? 0= if NO-TOKEN exit then
   VERDICT ;

: NO-ISSUER ( str -- )
   s" before BEARER:ISSUER!; state the issuer first" OUT-OF-TURN ;

\ Admits the request as ADMIT? does by a session's token, borrowed while it
\ is answered, writing no response: VERDICT's outcome. The second text names the
\ public word asking.
: SESSION-OUTCOME ( HTTP:request str str -- n )
   {: asked:HTTP:request token:str call:str :}
   ISSUER$ STR:LEN 0= if call NO-ISSUER then
   0 PASSED !
   token STR:DATA token STR:LEN SPAN:MAKE PRESENT
   VERDICT {: outcome:n :}
   outcome ADMITTED <> if outcome exit then
   asked HTTP:REQUEST>N FROM !
   true bool>n PASSED !
   ADMITTED ;

: CHALLENGE ( HTTP:response str -- )
   {: answer:HTTP:response value:str :}
   answer 401 HTTP:STATUS!
   answer s" WWW-Authenticate" value HTTP:HEADER! ;

\ The challenge for NO-TOKEN or INVALID.
: CHALLENGE$ ( n -- str )
   {: outcome:n :}
   CHALLENGES {: named :}
   named SPAN:LEN 0= if
      outcome NO-TOKEN = if s" Bearer" exit then
      S\" Bearer error=\"invalid_token\"" exit
   then
   outcome NO-TOKEN = if named NAMED-U @ SPAN:TAKE SPAN:$ exit then
   named NAMED-U @ SPAN:SKIP SPAN:$ ;

: REJECT ( HTTP:response n -- )
   {: answer:HTTP:response outcome:n :}
   outcome UNAVAILABLE = if answer 503 HTTP:STATUS! exit then
   answer outcome CHALLENGE$ CHALLENGE ;

: NAMED-PREFIX ( -- str ) s" Bearer " ;
: INVALID-PREFIX ( -- str ) S\" Bearer error=\"invalid_token\", " ;
: METADATA-NAME ( -- str ) s" resource_metadata" ;
: SCOPE-NAME ( -- str ) s" scope" ;
: SEPARATOR ( -- str ) s" , " ;

: PUT ( str SPAN:span<u8> n -- n )
   {: s:str buf off:n :}
   s buf off SPAN:SKIP SPAN:COPY
   off s STR:LEN + ;

\ The bytes a parameter `name="value"` takes, from the name's and the value's
\ lengths; none for an empty value, which names nothing.
: PARAM-LEN ( n n -- n )
   {: nu:n vu:n :}
   vu 0= if 0 exit then
   nu vu + 3 + ;


\ Writes nothing for an empty value, as PARAM-LEN measures nothing.
: PARAM ( str str SPAN:span<u8> n -- n )
   {: name:str value:str buf off:n :}
   value STR:LEN 0= if off exit then
   name buf off PUT {: past-name:n :}
   S\" =\"" buf past-name PUT {: past-eq:n :}
   value buf past-eq PUT {: past-value:n :}
   S\" \"" buf past-value PUT ;


: NAMING ( str str str SPAN:span<u8> n -- n )
   {: pre:str url:str scope:str buf off:n :}
   pre buf off PUT {: past-pre:n :}
   METADATA-NAME url buf past-pre PARAM {: past-url:n :}
   url STR:LEN 0<> scope STR:LEN 0<> and
   if SEPARATOR buf past-url PUT else past-url then
   {: past-sep:n :}
   SCOPE-NAME scope buf past-sep PARAM ;

: CHALLENGES-LEN ( n n -- n )
   {: uu:n su:n :}
   uu 0= su 0= and if 0 exit then
   METADATA-NAME STR:LEN uu PARAM-LEN
   SCOPE-NAME STR:LEN su PARAM-LEN +
   uu 0<> su 0<> and if SEPARATOR STR:LEN + then {: params:n :}
   NAMED-PREFIX STR:LEN INVALID-PREFIX STR:LEN + params 2 * + ;

\ RFC 9728 3.1: the segment METADATA!'s URL holds between its authority and
\ the resource's path.
: WELL-KNOWN ( -- str ) s" /.well-known/oauth-protected-resource" ;

: RESOURCE-LEN ( n -- n ) dup 0= if exit then WELL-KNOWN STR:LEN - ;

\ The resource the URL names, its bytes but the well-known segment at end.
: RESOURCE+ ( str n SPAN:span<u8> n -- n )
   {: url:str end:n buf off:n :}
   url STR:LEN 0= if off exit then
   url STR:DATA end >str buf off PUT {: past:n :}
   end WELL-KNOWN STR:LEN + {: from:n :}
   url STR:DATA from + url STR:LEN from - >str buf past PUT ;

\ What a stated scope lacks to ask for a refresh token too.
: OFFLINE ( str -- str )
   {: scope:str :}
   scope STR:LEN 0= scope s" offline_access" 0 WORD-FROM? or if s" " exit then
   s"  offline_access" ;

\ METADATA!'s statement as NAMED holds it: the allocation, NAMED-U and
\ CHALLENGES-U; the well-known segment starts at end.
: COMPOSED ( str str n -- SPAN:span<u8> n n )
   {: url:str scope:str end:n :}
   scope OFFLINE {: more:str :}
   scope STR:LEN more STR:LEN + {: su:n :}
   url STR:LEN su CHALLENGES-LEN {: cu:n :}
   cu url STR:LEN RESOURCE-LEN + {: at:n :}
   at su + {: total:n :}
   total 0= if s" " STR:DATA 0 SPAN:MAKE 0 0 exit then
   total MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: buf :}
   more buf scope buf at PUT PUT drop
   buf at SPAN:SKIP SPAN:$ {: asked:str :}
   NAMED-PREFIX url asked buf 0 NAMING {: split:n :}
   INVALID-PREFIX url asked buf split NAMING drop
   url end buf cu RESOURCE+ drop
   buf split cu ;

\ Opens the text of a rejected setting: its name, its value quoted and cut at
\ REASON:QUOTE-MOST, `(hidden)` inside REASON:HIDDEN, then `: `.
: SETTING ( str str -- )
   {: value:str name:str :}
   REASON:OPEN name REASON:APPEND s"  " REASON:APPEND
   value REASON:SHOWN REASON:QUOTE
   s" : " REASON:APPEND ;

\ RFC 3986 2: a URL holds no control, non-ASCII or brace byte, and a quote or
\ backslash would end resource_metadata's quoted string early.
: QUOTABLE ( str -- )
   {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: c :}
      c $22 = c $5C = or c $7B = or c $7D = or c $20 < or c $7E > or if
         text s" METADATA!'s URL" SETTING REASON:EXPECTED
         s" no quote, backslash, brace, control or non-ASCII byte" REASON:APPEND
         c i REASON:FOUND-BYTE REASON:FIX s" percent-encode it" REASON:APPEND
         E-OPERAND REASON:STOP
      then
   loop ;


\ RFC 6749 A.1 and A.2: a client id and secret are VSCHAR, %x20-7E.
\ E-OPERAND names the setting and the first other byte.
: VSCHARS ( str str -- )
   {: text:str name:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: c :}
      c $20 < c $7E > or if
         text name SETTING REASON:EXPECTED s" bytes $20 to $7E" REASON:APPEND
         c i REASON:FOUND-BYTE REASON:FIX
         s" remove it, as the line end a pasted or piped value keeps" REASON:APPEND
         E-OPERAND REASON:STOP
      then
   loop ;

\ E-OPERAND naming the scope setting and the byte at fault.
: SCOPE-WRONG ( str str n n -- )
   {: text:str name:str c:n at:n :}
   text name SETTING REASON:EXPECTED
   s" tokens of printable ASCII but quote and backslash, one space apart"
   REASON:APPEND
   c at REASON:FOUND-BYTE REASON:FIX s" remove it" REASON:APPEND
   E-OPERAND REASON:STOP ;

\ RFC 6749 3.3: tokens of NQCHAR (%x21, %x23-5B, %x5D-7E), each one space
\ from the next. An empty scope names none. A rejection names the setting.
: SCOPE-TOKENS ( str str -- )
   {: text:str name:str :}
   text STR:LEN 0= if exit then
   text STR:DATA c@ $20 = if text name $20 0 SCOPE-WRONG then
   text STR:DATA text STR:LEN 1- + c@ $20 = if
      text name $20 text STR:LEN 1- SCOPE-WRONG
   then
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: c :}
      c $20 = if
         text STR:DATA i 1+ + c@ $20 = if
            text name $20 i 1+ SCOPE-WRONG
         then
      else
         c $21 < c $7E > or c $22 = or c $5C = or if
            text name c i SCOPE-WRONG
         then
      then
   loop ;

: ANSWERING? ( -- bool )
   PASSED @ 0= if false exit then
   FROM @ HTTP:>REQUEST HTTP:SERVING? ;

\ The URL of the named setting is https, or http to a loopback IP literal:
\ E-OPERAND for another http URL, URI:ORIGIN's code for one it cannot read,
\ each with a text naming the setting.
: SECURE ( str str -- )
   {: url:str name:str :}
   url HTTP-READ {: s:n h:str p:n end:n code:n :}
   code 0<> if
      url name SETTING code ERROR:TEXT$ REASON:APPEND
      code REASON:STOP
   then
   url URI:SECURE? if exit then
   url name SETTING url URI:SECURE-REASON
   E-OPERAND REASON:STOP ;

\ The resource's path: nothing, or `/` and no query or fragment.
: PATH? ( str -- bool )
   {: p:str :}
   p STR:LEN 0= if true exit then
   p STR:DATA c@ [char] / <> if false exit then
   p s" ?" STR:CONTAINS? 0= p s" #" STR:CONTAINS? 0= and ;

\ Appends `, found ` and the part quoted and cut at REASON:QUOTE-MOST, or
\ `nothing`, then `; `.
: FOUND-PART ( str -- )
   {: part:str :}
   REASON:FOUND
   part STR:LEN 0= if s" nothing" REASON:APPEND else
      part REASON:SHOWN REASON:QUOTE
   then
   REASON:FIX ;

\ Where the well-known segment starts in METADATA!'s URL, 0 for an empty
\ URL; SECURE's rejection, or E-OPERAND for a URL not of RFC 9728 3.1's form,
\ naming the part at fault.
: WELL-KNOWN-AT ( str -- n )
   {: url:str :}
   url STR:LEN 0= if 0 exit then
   url s" METADATA!'s URL" SECURE
   url URI:REQUEST-TARGET$ STR:DATA url STR:DATA - {: end:n :}
   url STR:DATA end + url STR:LEN end - >str {: rest:str :}
   rest WELL-KNOWN STR:STARTS-WITH? 0= if
      url s" METADATA!'s URL" SETTING REASON:EXPECTED
      s" `" REASON:APPEND WELL-KNOWN REASON:APPEND
      s" ` right after the authority" REASON:APPEND
      rest FOUND-PART
      s" insert it before the resource's path" REASON:APPEND
      E-OPERAND REASON:STOP
   then
   rest STR:DATA WELL-KNOWN STR:LEN +
   rest STR:LEN WELL-KNOWN STR:LEN - >str {: tail:str :}
   tail PATH? 0= if
      url s" METADATA!'s URL" SETTING REASON:EXPECTED
      s" nothing or a path with no query or fragment after `" REASON:APPEND
      WELL-KNOWN REASON:APPEND s" `" REASON:APPEND
      tail FOUND-PART
      s" start the resource's path with `/` and drop the query and fragment"
      REASON:APPEND
      E-OPERAND REASON:STOP
   then
   end ;

: SCOPES+ ( ^JSON:writer str n -- ^JSON:writer )
   {: s:str from:n :}
   from begin {: at:n :}
      s at SPACE-AT {: to:n :}
      s STR:DATA at + to at - >str JSON:WRITE-STRING
      to s STR:LEN <
   while JSON:WRITE-COMMA to 1+ repeat ;

: RESOURCE-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" resource" RESOURCE$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" authorization_servers" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   ISSUER$ JSON:WRITE-STRING JSON:WRITE-ARRAY-END
   SCOPE$ {: s:str :}
   s STR:LEN 0 > if
      JSON:WRITE-COMMA s" scopes_supported" JSON:WRITE-KEY
      JSON:WRITE-ARRAY-START s 0 SCOPES+ JSON:WRITE-ARRAY-END
   then
   JSON:WRITE-OBJECT-END ;

public

\ The issuer whose tokens ADMIT? accepts: its iss, the audience this server
\ answers to, and its JWK Set's URL. The texts are borrowed and outlive the
\ server, as literals do. A built program keeps none: it states them at run
\ time. E-HTTP-STATE while HTTP serves; E-OPERAND for an iss or key set URL
\ neither https nor http to a loopback IP literal, URI:ORIGIN's rejection for
\ one it cannot read, either leaving the previous issuer in force; each
\ rejection's REASON:TEXT$ names the setting, the value and the fix.
: ISSUER! ( str str str -- )
   {: iss:str aud:str url:str :}
   s" BEARER:ISSUER!" NOT-RUNNING
   iss s" ISSUER!'s iss" SECURE  url s" ISSUER!'s key set URL" SECURE
   iss ISSUER !  aud AUDIENCE !  url KEYS-URL !
   0 KEYS-U ! 0 KEYS-AT ! ;


\ The URL of this server's protected-resource metadata and the scope of access
\ a token needs here (RFC 6750 3), which each 401 challenge then names as
\ resource_metadata and scope, and RESOURCE-METADATA answers, the scope with
\ offline_access beside it; an empty text names none. The texts are copied, so
\ they need not outlive the call. A built
\ program keeps neither: it challenges plainly until it states METADATA! at
\ run time. E-OPERAND for a URL neither https nor http to a loopback IP
\ literal, or not of the form
\ `<scheme>://<authority>/.well-known/oauth-protected-resource[<path>]`
\ (RFC 9728 3.1), or holding a quote, a backslash, a brace, or a byte below $20
\ or above $7E unencoded, or for a scope that is not space-separated RFC 6749
\ 3.3 scope tokens; URI:ORIGIN's rejection for a URL it cannot read. A rejected
\ text or failed allocation leaves the previous statement in force. Each
\ rejection's REASON:TEXT$ names the setting, the value and the fix.
\ E-HTTP-STATE while HTTP serves.
: METADATA! ( str str -- )
   {: url:str scope:str :}
   s" BEARER:METADATA!" NOT-RUNNING
   url QUOTABLE
   url WELL-KNOWN-AT {: end:n :}
   scope s" METADATA!'s scope" SCOPE-TOKENS
   url scope end COMPOSED {: buf split:n cu:n :}
   NAMED-SPAN {: was :}
   buf NAMED !
   split NAMED-U ! cu CHALLENGES-U !
   url STR:LEN RESOURCE-LEN RESOURCE-U !
   was MEM:FREE-SPAN ;

private

: NO-METADATA ( str -- )
   s" with no BEARER:METADATA! URL stated; state one first" OUT-OF-TURN ;

public

\ The route handler a host gives HTTP:ROUTE for the GET of METADATA!'s URL
\ path: 200 with the protected-resource metadata (RFC 9728 2), naming the
\ resource that URL stands for, the issuer as its one authorization server
\ and the challenges' scope tokens as scopes_supported, absent for an empty
\ scope. E-HTTP-STATE before ISSUER! or with no METADATA! URL stated.
: RESOURCE-METADATA ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   ISSUER$ STR:LEN 0= if s" BEARER:RESOURCE-METADATA" NO-ISSUER then
   RESOURCE-U @ 0= if s" BEARER:RESOURCE-METADATA" NO-METADATA then
   answer 200 HTTP:STATUS!
   answer [: RESOURCE-BODY ;] HTTP:JSON! ;

private

\ METADATA!'s URL path: RESOURCE$ is that URL less the well-known segment.
: METADATA-PATH ( -- str )
   ROUTE-PATH MADE-VEC {: path:^ :}
   path 0 VEC:RESIZE
   WELL-KNOWN path VEC:APPEND
   RESOURCE$ URI:REQUEST-TARGET$ path VEC:APPEND
   path VEC:BYTES ;

: METADATA-ROUTE ( str -- )
   {: path:str :}
   s" GET" path [: RESOURCE-METADATA ;] HTTP:ROUTE ;

public

\ Adds RESOURCE-METADATA as the GET route of METADATA!'s URL path and, where
\ that path goes on past the well-known segment, of that segment alone too. A
\ second call replaces the text the first one's routes read, so
\ HTTP:ROUTES-RESET comes between. METADATA! comes before it: one stated after
\ leaves the routes at the old path. A built program keeps no route: it adds
\ them at run time. E-HTTP-STATE with no METADATA! URL stated or while HTTP
\ serves.
: METADATA-ROUTES ( -- )
   s" BEARER:METADATA-ROUTES" NOT-RUNNING
   RESOURCE-U @ 0= if s" BEARER:METADATA-ROUTES" NO-METADATA then
   METADATA-PATH {: path:str :}
   path METADATA-ROUTE
   path WELL-KNOWN STR:= if exit then
   WELL-KNOWN METADATA-ROUTE ;


\ Whether the request carries a current bearer token of the issuer's for this
\ server. A rejection answers the response itself, with an empty body: 401
\ challenging Bearer for no, several or a non-Bearer Authorization, or Bearer
\ error="invalid_token" for one that fails, either one naming METADATA!'s URL
\ and scope once stated; 503 when the key set lacks the token's kid and the
\ last fetch failed. A broken key of the issuer's passes its throw.
\ E-HTTP-STATE before ISSUER!.
: ADMIT? ( HTTP:request HTTP:response -- bool )
   {: asked:HTTP:request answer:HTTP:response :}
   ISSUER$ STR:LEN 0= if s" BEARER:ADMIT?" NO-ISSUER then
   0 PASSED !
   asked OUTCOME {: outcome:n :}
   outcome ADMITTED <> if answer outcome REJECT false exit then
   asked HTTP:REQUEST>N FROM !
   true bool>n PASSED !
   true ;


\ A string claim of the admitted request this task answers, decoded; false
\ outside one, or for a claim that is absent or not a string. The answer is
\ borrowed until the task's next CLAIM$, ADMIT?, SESSION-OUTCOME, CALLER-KEY
\ or REDEEM.
: CLAIM$ ( str -- str bool )
   {: name:str :}
   ANSWERING? 0= if s" " false exit then
   CLAIMS@ name NOTE$ ;

\ The exp of the admitted request this task answers, in Unix seconds
\ (RFC 7519 4.1.4); 0 false outside one.
: EXPIRES ( -- n bool )
   ANSWERING? 0= if 0 false exit then
   CLAIMS@ s" exp" MEMBER-INT ;

\ The bearer token of the admitted request this task answers, as presented
\ or as SESSION-OUTCOME was given it; false outside one. The answer is borrowed
\ while the request is answered.
: TOKEN$ ( -- str bool )
   ANSWERING? 0= if s" " false exit then
   PRESENTED @ SPAN:$ true ;

\ Whether a claim of the admitted request this task answers holds the
\ name: a string claim as one of its space-separated words (RFC 6749 3.3
\ scope), as Entra's scp; an array claim as an element, as Entra's roles;
\ false outside one.
: CLAIM-HOLDS? ( str str -- bool )
   {: name:str w:str :}
   ANSWERING? 0= if false exit then
   name w HELD? ;

private

: EACH-STRING ( JSON:value [ &str -- ] -- )
   {: v body :}
   v JSON:STRING? if v body JSON:WITH-STRING then ;

: EACH-ELEMENT ( JSON:value [ &str -- ] -- )
   {: v body :}
   v JSON:ARRAY? 0= if exit then
   v [: body EACH-STRING ;] JSON:EACH ;

public

\ Runs the quotation on each string element of an array claim of the
\ admitted request this task answers, decoded, in the claim's order, as
\ Entra's roles; skips an element that is no string, and runs it on none
\ outside one, or for a claim that is absent or not an array. Each element
\ is borrowed for its call only.
: CLAIM-EACH ( str [ &str -- ] -- )
   {: name:str body :}
   ANSWERING? 0= if exit then
   CLAIMS@ name JSON:FIND MATCH option
      none OF ENDOF
      some OF body EACH-ELEMENT ENDOF
   ;MATCH ;

private

: NONEMPTY? ( str -- bool )
   {: name:str :}
   CLAIMS@ name JSON:FIND MATCH option
      none OF false ENDOF
      some OF dup JSON:STRING? swap s" " JSON:STRING= 0= and ENDOF
   ;MATCH ;

\ The offset of the id's first byte outside $21..$7E, -1 for none.
: ID-FAULT ( str -- n )
   {: id:str :}
   id STR:LEN 0 ?do
      id STR:DATA i + c@ {: c :}
      c $21 < c $7E > or if i unloop exit then
   loop -1 ;

\ An id a caller's key can hold: not empty, no space, no control byte.
: ID? ( str -- bool )
   {: id:str :}
   id STR:LEN 0<> id ID-FAULT 0< and ;

: ID-CLAIM? ( str -- bool ) WORDS$ if ID? else drop false then ;

\ A stated scope as Entra writes it in scp: `access_as_user` for
\ `api://<id>/access_as_user`.
: SCP-NAME ( str -- str )
   {: s:str :}
   s STR:LEN begin
      dup 0 > if s STR:DATA over 1- + c@ [char] / <> else false then
   while 1- repeat {: at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

\ offline_access asks for a refresh token; Entra never writes it in scp.
: SCOPE-HELD? ( str -- bool )
   {: scope:str :}
   scope s" offline_access" STR:= if true exit then
   s" scp" scope SCP-NAME HELD? ;

: SCOPES-HELD? ( -- bool )
   SCOPE$ {: s:str :}
   0 begin {: at:n :} at s STR:LEN < while
      s at SPACE-AT {: to:n :}
      s STR:DATA at + to at - >str SCOPE-HELD? 0= if false exit then
      to 1+
   repeat true ;

\ The token's client id: azp, or with no azp a v1 token's appid.
: APP-ID ( -- str )
   CLAIMS@ s" azp" HAS? if s" azp" else s" appid" then {: name:str :}
   CLAIMS@ name NOTE$ drop ;

\ Whether the admitted request's token is a listed app's own: a delegated
\ token names the app too, but has an scp.
: APP? ( -- bool )
   ANSWERING? 0= if false exit then
   s" tid" ID-CLAIM? 0= if false exit then
   CLAIMS@ s" scp" HAS? if false exit then
   APPS$ APP-ID 0 WORD-FROM? ;

: CLAIM+ ( str ^VEC:vector<u8> -- )
   {: name:str buf:^ :}
   CLAIMS@ name NOTE$ drop buf VEC:APPEND ;

: TENANT+ ( str ^VEC:vector<u8> -- )
   {: kind:str buf:^ :}
   kind buf VEC:APPEND
   s" tid" buf CLAIM+
   s" :" buf VEC:APPEND ;

\ E-OPERAND naming APP!'s id and the byte at fault, or that it is empty.
: APP-WRONG ( str -- )
   {: id:str :}
   id ID-FAULT {: at:n :}
   id s" APP!'s id" SETTING REASON:EXPECTED
   s" bytes $21 to $7E, at least one" REASON:APPEND
   id STR:LEN 0= if
      id FOUND-PART s" state the app's client id" REASON:APPEND
   else
      id STR:DATA at + c@ at REASON:FOUND-BYTE REASON:FIX
      s" state the app's client id alone" REASON:APPEND
   then
   E-OPERAND REASON:STOP ;

public

\ Lists an app id that may call as itself, beside those listed before. The text
\ is copied. A built program keeps none: it states them at run time.
\ E-HTTP-STATE while HTTP serves; E-OPERAND for an id that is empty or holds a
\ byte outside $21..$7E, whose REASON:TEXT$ names the id and the byte.
: APP! ( str -- )
   {: id:str :}
   s" BEARER:APP!" NOT-RUNNING
   id ID? 0= if id APP-WRONG then
   id APPS MADE-VEC WORD+ ;


\ Whether the admitted request this task answers carries a person's token: a
\ tid and an oid that are nonempty strings with no byte outside $21..$7E, and a
\ nonempty string scp holding every scope METADATA! states, each by the part
\ after its last `/`, offline_access aside. With no scope stated any nonempty
\ scp will do: an app's own token has an oid and no scp. False outside an
\ admitted request.
: PERSON? ( -- bool )
   ANSWERING? 0= if false exit then
   s" tid" ID-CLAIM? s" oid" ID-CLAIM? and
   s" scp" NONEMPTY? and 0= if false exit then
   SCOPES-HELD? ;


\ Whether ADMIT? admits the request and its token is a person's (PERSON?) or a
\ listed app's: such a tid, no scp claim, and an azp, or where the token has no
\ azp an appid, that APP! lists. A rejection answers the response itself:
\ ADMIT?'s, or 403 caller_rejected, after which CLAIM$ and CLAIM-HOLDS? answer
\ false.
: CALLER? ( HTTP:request HTTP:response -- bool )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer ADMIT? 0= if false exit then
   PERSON? if true exit then
   APP? if true exit then
   0 PASSED !
   answer 403 s" caller_rejected"
   s" the token is neither a person's with this server's scope nor a listed app's"
   HTTP:ERROR! false ;


\ Appends who calls: `entra:<tid>:<oid>` for a person, `app:<tid>:<app id>` for
\ a listed app. E-HTTP-STATE when this task answers no admitted request of
\ either.
: CALLER-KEY ( ^VEC:vector<u8> -- )
   {: buf:^ :}
   PERSON? if
      s" entra:" buf TENANT+  s" oid" buf CLAIM+ exit
   then
   APP? 0= if
      s" BEARER:CALLER-KEY outside an admitted request of a person or a listed app; call it once BEARER:CALLER? answers true"
      E-HTTP-STATE REASON:THROW
   then
   s" app:" buf TENANT+  APP-ID buf VEC:APPEND ;


private

variable TOKEN-TIMEOUT-MS           \ protective: the bound on a token endpoint's or IMDS's whole answer
10000 TOKEN-TIMEOUT-MS !
$10000 constant TOKEN-CAP           \ protective: the largest token answer read

\ A token endpoint's URL and the client id and secret presented there; an
\ empty secret states a public client, which presents none (RFC 6749 2.3.1).
STRUCTURE client DERIVE addr
   FIELD url SPAN:span<u8>
   FIELD id SPAN:span<u8>
   FIELD secret SPAN:span<u8>
;STRUCTURE

1 TYPED-BUFFER PROCESS-CLIENTS client SCRATCH-ONLY

\ The client CLIENT! states.
: PROCESS-CLIENT ( -- ^client ) 0 PROCESS-CLIENTS ;

1 TYPED-BUFFER LINK-CLIENTS client SCRATCH-ONLY

\ The client WEB-SESSION's link records renew at.
: LINK-CLIENT ( -- ^client ) 0 LINK-CLIENTS ;

\ The client set to the URL, id and secret, whose texts it borrows.
: CLIENT-SET ( str str str ^client -- )
   {: url:str id:str secret:str c:^client :}
   url STR:DATA url STR:LEN SPAN:MAKE c CLIENT-URL !
   id STR:DATA id STR:LEN SPAN:MAKE c CLIENT-ID !
   secret STR:DATA secret STR:LEN SPAN:MAKE c CLIENT-SECRET ! ;

private

ENUM kept-state empty kept failed ;ENUM

\ A kept token: CURRENT's, a person's when digest is not empty, or with
\ identity set IDENTITY-TOKEN's, or USER-IDENTITY-TOKEN's when client is not
\ empty; region holds its lock.
STRUCTURE entry DERIVE addr
   FIELD next nullable<entry>
   FIELD users n
   FIELD identity bool
   FIELD state kept-state  \ whether one is kept or the last ask failed
   FIELD since n  \ the epoch second before the kept token's ask
   FIELD life n  \ seconds after since when it is asked again
   FIELD code n
   FIELD why nullable<VEC:vector<u8>>  \ the text code's throw stated
   FIELD asks n  \ the asks ended
   FIELD region SPAN:span<u8>
   FIELD origin ^VEC:vector<u8>  \ the IMDS's, for an identity entry
   FIELD client ^VEC:vector<u8>
   FIELD scope ^VEC:vector<u8>  \ CURRENT's scope, or the identity's resource
   FIELD digest nullable<VEC:vector<u8>>  \ a person's assertion's SHA-256
   FIELD token ^VEC:vector<u8>
   FIELD answer ^VEC:vector<u8>
;STRUCTURE

TYPED-VARIABLE NEWEST nullable<entry> SCRATCH-ONLY

\ Held to find, link or walk the entries, never across an ask.
TASK:FACILITY ENTRIES-LOCK
ENTRIES-LOCK TASK:FACILITY-INIT

: GUARD ( SPAN:span<u8> -- ^n ) SPAN:$ STR:DATA CELL-VIEW ;

: LISTED ( R [ R -- S ] -- S )
   ENTRIES-LOCK TASK:GET [: ENTRIES-LOCK TASK:RELEASE ;] finally ;

\ Under ENTRIES-LOCK: CURRENT's entries emptied.
: KEPT-DROPPED ( -- )
   NEWEST @ begin MATCH nullable
      none OF exit ENDOF
      some OF
         dup ENTRY-IDENTITY @ 0= if
            dup ENTRY-TOKEN @ 0 VEC:RESIZE
            construct kept-state empty over ENTRY-STATE !
         then
         ENTRY-NEXT @
      ENDOF
   ;MATCH again ;

\ Empties CURRENT's entries. The walk holds ENTRIES-LOCK: IDENTITY-TOKEN or
\ USER-IDENTITY-TOKEN may link an entry while CLIENT! runs.
: DROP-KEPT ( -- )
   [: KEPT-DROPPED ;] LISTED ;

public

\ How TOKEN asks: as the client itself (client credentials), or for the person
\ whose token is the assertion (Entra On-Behalf-Of).
ENUM grant
   VARIANT own ;VARIANT
   VARIANT for-person FIELD assertion str ;VARIANT
;ENUM

\ The token endpoint's URL, and the client id and secret this process presents
\ there, written before any TOKEN, REFRESH, REDEEM or CURRENT, not while one
\ runs; each kept token is dropped. An empty secret states a public client,
\ which presents none (RFC 6749 2.3.1). The texts are borrowed and outlive
\ every TOKEN, REFRESH and REDEEM, as literals do. A built program keeps none:
\ it states them at run time. E-OPERAND for a URL neither https nor http to a
\ loopback IP literal or an id or secret holding a byte outside %x20-7E,
\ URI:ORIGIN's rejection for a URL it cannot read, each leaving the previous
\ client in force; each rejection's REASON:TEXT$ names the setting, the value
\ and the fix, the secret's showing `(hidden)` for its value and byte.
: CLIENT! ( str str str -- )
   {: url:str id:str secret:str :}
   url s" CLIENT!'s token endpoint URL" SECURE
   id s" CLIENT!'s client id" VSCHARS
   secret s" CLIENT!'s client secret" [: VSCHARS ;] REASON:HIDDEN
   url id secret PROCESS-CLIENT CLIENT-SET
   DROP-KEPT ;

private

\ n grown by the bytes PAIR+ appends to a form of n bytes. A form's pairs run
\ through this to size EMPTIED's room, then through PAIR+ into it.
: PAIR-LEN ( n str str -- n )
   {: n:n k:str v:str :}
   n k STR:LEN + 1 +  v URI:FORM-LEN +
   n 0 > if 1 + then ;

: PAIR+ ( str str ^VEC:vector<u8> -- )
   {: k:str v:str buf:^ :}
   buf VEC:COUNT 0 > if [char] & buf VEC:PUSH c! then
   k buf VEC:APPEND
   [char] = buf VEC:PUSH c!
   v URI:FORM-LEN {: n:n :}
   v buf n VEC:EXTEND-N URI:FORM-ENCODE drop ;

: CREDENTIAL-PAIRS ( n [ n str str -- n ] ^client -- n )
   {: each c:^client :}
   s" client_id" c CLIENT-ID @ SPAN:$ each execute
   c CLIENT-SECRET @ SPAN:LEN 0= if exit then
   s" client_secret" c CLIENT-SECRET @ SPAN:$ each execute ;

\ What the vector held is wiped; its room holds the n-byte form, then an answer
\ and ISSUED's decode room: no secret or answer sits in storage a grow releases.
: EMPTIED ( n ^VEC:vector<u8> -- )
   {: n:n buf:^ :}
   buf 0 VEC:RESIZE  buf n TOKEN-CAP 2 * max VEC:RESERVE-N ;

: GRANT-PAIRS ( n [ n str str -- n ] ^client str grant -- n )
   {: each c:^client scope:str g :}
   g MATCH grant
      own OF
         s" grant_type" s" client_credentials" each execute
         each c CREDENTIAL-PAIRS
         s" scope" scope each execute ENDOF
      for-person OF {: a:str :}
         s" grant_type"
         s" urn:ietf:params:oauth:grant-type:jwt-bearer" each execute
         each c CREDENTIAL-PAIRS
         s" assertion" a each execute
         s" scope" scope each execute
         s" requested_token_use" s" on_behalf_of" each execute ENDOF
   ;MATCH ;

: FORM ( ^client str grant ^VEC:vector<u8> -- )
   {: c:^client scope:str g buf:^ :}
   0 [: PAIR-LEN ;] c scope g GRANT-PAIRS  buf EMPTIED
   0 [: buf PAIR+ ;] c scope g GRANT-PAIRS drop ;

\ The scope is optional (RFC 6749 6): an empty one is not sent.
: REFRESH-PAIRS ( n [ n str str -- n ] ^client str str -- n )
   {: each c:^client scope:str r:str :}
   s" grant_type" s" refresh_token" each execute
   each c CREDENTIAL-PAIRS
   s" refresh_token" r each execute
   scope STR:LEN 0= if exit then
   s" scope" scope each execute ;

: REFRESH-FORM ( ^client str str ^VEC:vector<u8> -- )
   {: c:^client scope:str r:str buf:^ :}
   0 [: PAIR-LEN ;] c scope r REFRESH-PAIRS  buf EMPTIED
   0 [: buf PAIR+ ;] c scope r REFRESH-PAIRS drop ;

: CODE-PAIRS ( n [ n str str -- n ] ^client str str str -- n )
   {: each c:^client code:str back:str verifier:str :}
   s" grant_type" s" authorization_code" each execute
   each c CREDENTIAL-PAIRS
   s" code" code each execute
   s" redirect_uri" back each execute
   s" code_verifier" verifier each execute ;

: CODE-FORM ( ^client str str str ^VEC:vector<u8> -- )
   {: c:^client code:str back:str verifier:str buf:^ :}
   0 [: PAIR-LEN ;] c code back verifier CODE-PAIRS  buf EMPTIED
   0 [: buf PAIR+ ;] c code back verifier CODE-PAIRS drop ;

: CURL-FAULT ( CURL:code -- )
   OPEN-LINE s" token request" LOG:TEXT+ CURL+ LOG:;LINE ;

: SET? ( CURL:status -- bool )
   MATCH CURL:status
      ok OF true ENDOF
      failed OF CURL-FAULT false ENDOF
   ;MATCH ;

\ The vector's form set as the request's body to the client's endpoint, then
\ wiped from the vector since the secret is in it; whether every setting
\ took, logging the first that did not.
: REQUESTED? ( CURL:handle ^client ^VEC:vector<u8> -- bool )
   {: h:CURL:handle c:^client buf:^ :}
   h buf VEC:BYTES CURL:BODY!
   buf 0 VEC:RESIZE
   SET? 0= if false exit then
   h c CLIENT-URL @ SPAN:$ CURL:URL! SET? 0= if false exit then
   h s" Content-Type: application/x-www-form-urlencoded" CURL:HEADER+ SET?
   0= if false exit then
   h s" Accept: application/json" CURL:HEADER+ SET? 0= if false exit then
   h TOKEN-TIMEOUT-MS @ >MS CURL:TIMEOUT! SET? ;

: STATUS-ERROR ( CURL:http-status -- n )
   {: status:CURL:http-status :}
   status CURL:UNAVAILABLE? if E-UNAVAILABLE exit then
   status CURL:HTTP-STATUS>N {: code:n :}
   code 400 >= code 500 < and if E-REJECTED exit then
   E-RESPONSE ;

\ The vector is empty with EMPTIED's room: the answer is appended to it, at
\ most TOKEN-CAP bytes, so the block never moves.
: RECEIVED ( CURL:handle ^VEC:vector<u8> [ CURL:http-status -- n ]
   -- option<CURL:http-status> )
   {: h:CURL:handle buf:^ map :}
   h TOKEN-CAP >LEN buf CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop OPTION:SOME ENDOF
      truncated OF
         drop {: status:CURL:http-status :}
         buf 0 VEC:RESIZE
         OPEN-LINE
         s" token answer " LOG:TEXT+  status CURL:HTTP-STATUS>N LOG:INT+
         s"  past " LOG:TEXT+  TOKEN-CAP LOG:INT+  s"  bytes" LOG:TEXT+
         LOG:;LINE
         status map execute throw ENDOF
      failed OF buf 0 VEC:RESIZE CURL-FAULT OPTION:NONE ENDOF
   ;MATCH ;

\ The idle handles, none in use by a task; null until the first is kept.
TYPED-VARIABLE POOL nullable<VEC:vector<CURL:handle>> SCRATCH-ONLY
TASK:FACILITY POOL-LOCK
POOL-LOCK TASK:FACILITY-INIT

: POOLED ( R [ R -- S ] -- S )
   POOL-LOCK TASK:GET [: POOL-LOCK TASK:RELEASE ;] finally ;

\ Under POOL-LOCK: the pool's vector, made if it has none.
: POOL-VEC ( -- ^VEC:vector<CURL:handle> )
   POOL @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] CURL:handle VEC:NEW
         dup NULLABLE:SOME POOL !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Under POOL-LOCK: the vector's last handle, taken out.
: LAST-HANDLE ( ^VEC:vector<CURL:handle> -- option<CURL:handle> )
   {: v:^ :}
   v VEC:COUNT 1- {: i:n :}
   i 0< if OPTION:NONE exit then
   v i VEC:AT @  v i VEC:RESIZE-N  OPTION:SOME ;

: IDLE-HANDLE ( -- option<CURL:handle> )
   [: POOL-VEC LAST-HANDLE ;] POOLED ;

: IDLED ( CURL:handle -- )
   {: h:CURL:handle :}
   [: h POOL-VEC VEC:PUSH ! ;] POOLED ;

: NEW-HANDLE ( -- option<CURL:handle> )
   CURL:INIT MATCH CURL:init-result
      ready OF OPTION:SOME ENDOF
      failed OF CURL-FAULT OPTION:NONE ENDOF
   ;MATCH ;

: TAKEN ( -- option<CURL:handle> )
   IDLE-HANDLE MATCH option
      some OF OPTION:SOME ENDOF
      none OF NEW-HANDLE ENDOF
   ;MATCH ;

\ RESET drops the body copy, which holds the secret.
: GIVEN-BACK ( CURL:handle -- )
   {: h:CURL:handle :}
   h CURL:RESET SET? 0= if h CURL:CLEANUP exit then
   [: h IDLED ;] catch {: code:n :}
   code 0<> if h CURL:CLEANUP code throw then ;

\ Unless the exchange ended, setting done: the handle cleaned up and the
\ vector emptied.
: ABANDON-UNDONE ( ^n CURL:handle ^VEC:vector<u8> -- )
   {: done:^ h:CURL:handle buf:^ :}
   done @ 0<> if exit then
   h CURL:CLEANUP buf 0 VEC:RESIZE ;

\ A halt unwinds past every catch and runs only finally, so a thrown or
\ halted exchange gives its handle up here.
: EXCHANGE-ON ( ^n CURL:handle ^VEC:vector<u8> [ CURL:handle -- bool ]
   [ CURL:http-status -- n ] -- option<CURL:http-status> )
   {: done:^ h:CURL:handle buf:^ set map :}
   0 done !
   [: h set execute if h buf map RECEIVED else OPTION:NONE then
      1 done ! ;]
   [: done h buf ABANDON-UNDONE ;] finally ;

\ A handle whose exchange got an answer goes back to the pool, keeping
\ libcurl's connections, DNS and TLS caches and dropping every option and
\ the body; a failed, thrown or halted exchange's is cleaned up.
: EXCHANGE ( ^VEC:vector<u8> [ CURL:handle -- bool ]
   [ CURL:http-status -- n ] -- option<CURL:http-status> )
   {: buf:^ set map :}
   TAKEN MATCH option
      some OF {: h:CURL:handle :}
         [type] n [: h buf set map EXCHANGE-ON ;] MEM:WITH-RECORD
         MATCH option
            some OF h GIVEN-BACK OPTION:SOME ENDOF
            none OF h CURL:CLEANUP OPTION:NONE ENDOF
         ;MATCH ENDOF
      none OF buf 0 VEC:RESIZE OPTION:NONE ENDOF
   ;MATCH ;

\ A string member of a token answer decoded into room, its length; -1 when
\ the answer has no such string.
: STRING-INTO ( JSON:value str SPAN:span<u8> -- n )
   {: room :}
   JSON:FIND MATCH option
      none OF -1 ENDOF
      some OF room INTO-ROOM ENDOF
   ;MATCH ;

: ACCESS-TOKEN ( JSON:value SPAN:span<u8> -- n )
   {: answer room :}
   answer s" access_token" room STRING-INTO ;

: ID-TOKEN ( JSON:value SPAN:span<u8> -- n )
   {: answer room :}
   answer s" id_token" room STRING-INTO ;

: SECONDS ( JSON:value -- n )
   {: v :}
   v JSON:STRING? if
      v [: STR:PARSE-POS MATCH option
         none OF -1 ENDOF
         some OF ENDOF
      ;MATCH ;] JSON:WITH-STRING exit
   then
   v INT-OF 0= if drop -1 then ;

\ The positive expires_in of a token answer, a JSON integer or a digit
\ string (IMDS and Entra's v1 endpoint send one), -1 when it lacks one.
: LIFETIME ( JSON:value -- n )
   s" expires_in" JSON:FIND MATCH option
      none OF -1 ENDOF
      some OF SECONDS ENDOF
   ;MATCH {: secs:n :}
   secs 0 > if secs else -1 then ;

\ The refresh_token string of a token answer decoded into room, its length;
\ 0 when the answer lacks it, -1 when it is no string.
: RENEWAL ( JSON:value SPAN:span<u8> -- n )
   {: answer room :}
   answer s" refresh_token" JSON:FIND MATCH option
      none OF 0 ENDOF
      some OF room INTO-ROOM ENDOF
   ;MATCH ;

\ ID-TOKEN decodes into the room past the refresh token, and only when
\ identifying after an access and a refresh token: else 0.
: IDENTIFIED ( JSON:value SPAN:span<u8> bool n n -- n )
   {: answer room identify:bool got:n kept:n :}
   identify got 0 >= and kept 0 >= and 0= if 0 exit then
   answer room got kept + SPAN:SKIP ID-TOKEN ;

: GRANTED ( n JSON:value -- )
   {: status:n answer :}
   answer s" scope" JSON:FIND MATCH option
      none OF ENDOF
      some OF {: v :}
         v JSON:STRING? if
            LOG:INFO s" bearer" LOG:LINE  s" token answer " LOG:TEXT+
            status LOG:INT+  s"  grants scope: " LOG:TEXT+
            v [: LOG:TEXT+ ;] JSON:WITH-STRING  LOG:;LINE
         then
      ENDOF
   ;MATCH ;

\ ACCESS-TOKEN's, LIFETIME's, RENEWAL's and IDENTIFIED's answers in place of
\ the last four cells, the status, texts and flags kept for catch. RENEWAL
\ decodes into the room past the access token, and only when renewing after an
\ access token: else 0.
: KEPT ( n SPAN:span<u8> SPAN:span<u8> bool bool n n n n
   -- n SPAN:span<u8> SPAN:span<u8> bool bool n n n n )
   2drop 2drop {: status:n text room renew:bool identify:bool :}
   status text room renew identify
   text SPAN:$ JSON:PARSE {: answer :}
   answer JSON:OBJECT? 0= if -1 -1 -1 -1 exit then
   status answer GRANTED
   answer room ACCESS-TOKEN {: got:n :}
   got answer LIFETIME
   renew got 0 >= and if answer room got SPAN:SKIP RENEWAL else 0 then
   {: kept:n :} kept
   answer room identify got kept IDENTIFIED ;

\ Opens the line on a 2xx answer that cannot be used, which is logged
\ without the answer: it can hold a token.
: ANSWER-LINE ( n -- )
   OPEN-LINE s" token answer " LOG:TEXT+  LOG:INT+  s"  " LOG:TEXT+ ;

: UNUSABLE ( n str str -- )
   {: status:n what:str why:str :}
   status ANSWER-LINE  what LOG:TEXT+  LOG:;LINE
   why E-RESPONSE REASON:THROW ;

: PARSED ( n SPAN:span<u8> SPAN:span<u8> bool bool -- n n n n )
   {: status:n text room renew:bool identify:bool :}
   status text room renew identify -1 -1 -1 -1
   [: [: KEPT ;] REASON:HIDDEN ;] catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   code 0= if
      {: was:n text room renew:bool identify:bool got:n secs:n kept:n id:n :}
      got secs kept id exit
   then
   2drop 2drop 2drop 2drop drop
   code MALFORMED? if
      status s" is not JSON naming each member once" why UNUSABLE
   then
   code throw ;

\ The 2xx answer's access_token, when renewing its refresh_token, empty when
\ absent, and when identifying its id_token, each decoded into the vector past
\ the answer's bytes right after the one before, then its expires_in; the
\ texts not asked for are empty. They are disjoint parts of the answer and a
\ decoded string never outgrows its text, so all fit.
: ISSUED ( n ^VEC:vector<u8> bool bool -- str str str n )
   {: status:n buf:^ renew:bool identify:bool :}
   buf VEC:COUNT {: u:n :}
   buf u VEC:EXTEND-N {: room :}
   status buf VEC:SPAN u SPAN:TAKE room renew identify PARSED
   {: got:n secs:n kept:n id:n :}
   got 0< if status s" lacks an access_token string" s" " UNUSABLE then
   kept 0< if status s" lacks a refresh_token string" s" " UNUSABLE then
   id 0< if status s" lacks an id_token string" s" " UNUSABLE then
   secs 0< if
      status s" lacks a positive integer expires_in" s" " UNUSABLE
   then
   room SPAN:$ STR:DATA {: at:^ :}
   at got >str  at got + kept >str  at got + kept + id >str  secs ;

\ The answer's string error member (RFC 6749 5.2), when it has one, added
\ to the open line.
: ERROR-MEMBER+ ( JSON:value -- )
   {: answer :}
   answer JSON:OBJECT? 0= if exit then
   answer s" error" JSON:FIND MATCH option
      none OF ENDOF
      some OF {: v :}
         v JSON:STRING? if
            v [: s" : " LOG:TEXT+  LOG:TEXT+ ;] JSON:WITH-STRING
         then
      ENDOF
   ;MATCH ;

\ The open line closed after ERROR-MEMBER+ of the answer; an answer that is
\ not JSON adds nothing.
: ERROR-LINE ( ^VEC:vector<u8> -- )
   {: buf:^ :}
   [: buf VEC:BYTES JSON:PARSE ERROR-MEMBER+ ;] catch {: code:n :}
   LOG:;LINE
   code 0= code MALFORMED? or if exit then
   code throw ;

\ A non-2xx answer logged after the token URL and its status: CLIENT!'s whole,
\ another client's error member alone, since an unknown server's answer may
\ echo the request.
: ANSWERED ( ^client n ^VEC:vector<u8> -- )
   {: c:^client status:n buf:^ :}
   OPEN-LINE s" token request to " LOG:TEXT+  c CLIENT-URL @ SPAN:$ LOG:TEXT+
   s"  answered " LOG:TEXT+  status LOG:INT+
   c PROCESS-CLIENT <> if buf ERROR-LINE exit then
   s" : " LOG:TEXT+  buf VEC:BYTES LOG:TEXT+  LOG:;LINE ;

\ E-HTTP-STATE for the call named before the word that states its client.
: STATED ( ^client str -- )
   {: c:^client call:str :}
   c CLIENT-URL @ SPAN:LEN 0<> if exit then
   c PROCESS-CLIENT = if
      call s" before BEARER:CLIENT!; state the client first" OUT-OF-TURN
   then
   call s" before OAUTH-LINK:START; call OAUTH-LINK:START first" OUT-OF-TURN ;

\ E-HTTP-STATE for the call named before CLIENT! or ISSUER!, which REDEEM needs.
: REDEEMABLE ( str -- )
   {: call:str :}
   PROCESS-CLIENT call STATED
   ISSUER$ STR:LEN 0= if call NO-ISSUER then ;

: ASKED-WITH ( ^client ^VEC:vector<u8> [ CURL:handle -- bool ]
   [ CURL:http-status -- n ] [ ^client n ^VEC:vector<u8> -- ] -- n )
   {: c:^client buf:^ set map rejected :}
   buf set map EXCHANGE MATCH option
      none OF E-TRANSFER throw ENDOF
      some OF ENDOF
   ;MATCH {: status:CURL:http-status :}
   status CURL:HTTP-STATUS>N {: code:n :}
   code 200 >= code 300 < and if code exit then
   c code buf rejected execute
   status map execute throw ;

: ASKED ( ^client ^VEC:vector<u8> [ CURL:handle -- bool ]
   [ CURL:http-status -- n ] -- n )
   ['] ANSWERED ASKED-WITH ;

\ A person's assertion and this client's secret may be echoed by an issuer.
\ OBO must never log any part of that answer, including its error member.
: PERSON-REJECTED ( ^client n ^VEC:vector<u8> -- )
   {: c:^client code:n buf:^ :}
   buf 0 VEC:RESIZE
   OPEN-LINE s" delegated token request to " LOG:TEXT+
   c CLIENT-URL @ SPAN:$ LOG:TEXT+ s"  answered " LOG:TEXT+ code LOG:INT+ LOG:;LINE ;

\ The IMDS request set on the handle, the vector left empty with EMPTIED's
\ room for RECEIVED; whether every setting took. IMDS must bypass proxies.
: IMDS-SET? ( CURL:handle str str str ^VEC:vector<u8> -- bool )
   {: h:CURL:handle o:str cid:str res:str buf:^ :}
   0 buf EMPTIED  o buf VEC:APPEND
   s" /metadata/identity/oauth2/token?api-version=2018-02-01&resource="
   buf VEC:APPEND  res buf URI:QUERY-ENCODE
   cid STR:LEN 0<> if
      s" &client_id=" buf VEC:APPEND  cid buf URI:QUERY-ENCODE
   then
   h buf VEC:BYTES CURL:URL!  buf 0 VEC:RESIZE
   SET? 0= if false exit then
   h s" Metadata: true" CURL:HEADER+ SET? 0= if false exit then
   h s" " CURL:PROXY! SET? 0= if false exit then
   h TOKEN-TIMEOUT-MS @ >MS CURL:TIMEOUT! SET? ;

\ 404 and 410 are E-UNAVAILABLE: Azure answers them while IMDS updates.
: IMDS-ERROR ( CURL:http-status -- n )
   {: status:CURL:http-status :}
   status CURL:HTTP-STATUS>N {: code:n :}
   code 404 = code 410 = or if E-UNAVAILABLE exit then
   status STATUS-ERROR ;

\ The resource's token from the IMDS at the origin for the client id's
\ identity, if any, borrowed from the vector as TOKEN's, then its expires_in.
: IMDS-TOKEN ( str str str ^VEC:vector<u8> -- str n )
   {: o:str cid:str res:str buf:^ :}
   PROCESS-CLIENT buf [: o cid res buf IMDS-SET? ;] [: IMDS-ERROR ;] ASKED
   buf false false ISSUED
   {: a:str r:str id:str secs:n :}
   a secs ;

\ Whether the answer is an object whose error member says the person must act
\ again: invalid_grant (RFC 6749 5.2) or interaction_required (OpenID Connect
\ Core 3.1.2.6).
: GRANT-INVALID? ( JSON:value -- bool )
   {: answer :}
   answer JSON:OBJECT? 0= if false exit then
   answer s" error" s" invalid_grant" false MEMBER-IS? if true exit then
   answer s" error" s" interaction_required" false MEMBER-IS? ;

\ STATUS-ERROR, but E-RESPONSE in place of its E-REJECTED when the answer is
\ not GRANT-INVALID?.
: GRANT-ERROR ( CURL:http-status ^VEC:vector<u8> -- n )
   {: status:CURL:http-status buf:^ :}
   status STATUS-ERROR {: code:n :}
   code E-REJECTED <> if code exit then
   [: drop buf VEC:BYTES JSON:PARSE GRANT-INVALID? ;] STEP
   if E-REJECTED else E-RESPONSE then ;

\ REFRESH at the client's token endpoint. A stated client's link outlives a
\ fault that fixing a setting clears; a lost sign-in costs only a sign-in. The
\ last text names the call.
: REFRESH-AT ( ^client str str ^VEC:vector<u8> str -- str str n )
   {: c:^client scope:str r:str buf:^ call:str :}
   c call STATED
   c scope r buf REFRESH-FORM
   c buf [: c buf REQUESTED? ;]
   [: c PROCESS-CLIENT = if STATUS-ERROR else buf GRANT-ERROR then ;] ASKED
   buf true false ISSUED {: a:str r:str id:str secs:n :}
   a r secs ;

public

\ An access token for the scope (for Entra a resource's `api://.../.default`)
\ from the endpoint CLIENT! names, borrowed from the vector until the caller
\ writes to it again, then the answer's expires_in: the token's lifetime in
\ seconds, positive. E-TRANSFER for no answer; E-UNAVAILABLE for a status
\ CURL:UNAVAILABLE? accepts; E-REJECTED for another 4xx, the vector then
\ holding the issuer's answer, empty past TOKEN-CAP; E-RESPONSE for a 2xx
\ that is not JSON naming each member once or lacks an access_token string or
\ a positive integer expires_in, a number or a digit string, or any other
\ status. Each of those failures first logs one line tagged bearer, never a
\ 2xx answer's text. A scope or assertion must not lie in the vector.
\ Callable from any task, many at once, each with its own vector.
\ E-HTTP-STATE before CLIENT!.
: TOKEN ( str grant ^VEC:vector<u8> -- str n )
   {: scope:str g buf:^ :}
   PROCESS-CLIENT {: c:^client :}
   c s" BEARER:TOKEN" STATED
   c scope g buf FORM
   c buf [: c buf REQUESTED? ;] [: STATUS-ERROR ;] ASKED
   buf false false ISSUED {: a:str r:str id:str secs:n :}
   a secs ;


\ As TOKEN for the currently admitted person, with this call's confidential
\ client and same-origin issuer endpoint, not CLIENT!'s. The caller states
\ its downstream scope. No OAuth response body is logged on rejection.
\ The returned token is borrowed from buf. No client or token is kept.
\ E-HTTP-STATE without an authenticated person on this request.
: PERSON-TOKEN-AT ( str str str str ^VEC:vector<u8> -- str n )
   {: url:str id:str secret:str scope:str buf:^ :}
   PERSON? 0= if
      s" BEARER:PERSON-TOKEN-AT outside an admitted request of a person; call it once BEARER:ADMIT? and BEARER:PERSON? answer true"
      E-HTTP-STATE REASON:THROW
   then
   TOKEN$ 0= if
      drop
      s" BEARER:PERSON-TOKEN-AT after the request's admission ended; call it before BEARER:REDEEM"
      E-HTTP-STATE REASON:THROW
   then {: assertion:str :}
   url s" PERSON-TOKEN-AT's token endpoint" SECURE
   url ISSUER$ URI:SAME-ORIGIN? 0= if
      url s" PERSON-TOKEN-AT's token endpoint" SETTING
      s" it needs the admitted issuer's origin" REASON:APPEND E-OPERAND REASON:STOP
   then
   id s" PERSON-TOKEN-AT's client id" VSCHARS
   secret s" PERSON-TOKEN-AT's client secret" [: VSCHARS ;] REASON:HIDDEN
   id STR:LEN secret STR:LEN min 0= if E-OPERAND throw then
   HEAP:ALLOCATOR [type] client ALLOC:NEW {: c:^client :}
   [: url id secret c CLIENT-SET
      c scope assertion BEARER-GRANT:FOR-PERSON buf FORM
      c buf [: c buf REQUESTED? ;] ['] STATUS-ERROR ['] PERSON-REJECTED ASKED-WITH
      buf false false ISSUED ;]
   [: HEAP:ALLOCATOR c ALLOC:DELETE ;] finally
   {: access:str refreshed:str identity:str secs:n :} access secs ;

\ A new access token for the scope from the endpoint CLIENT! names, by the
\ refresh grant with the refresh token (RFC 6749 6), then the answer's refresh
\ token, empty when it has none (the old one then stays the one to present),
\ then expires_in. Both texts are borrowed from the vector until the caller
\ writes to it again. It fails as TOKEN does, and E-RESPONSE for a 2xx whose
\ refresh_token is not a string. A scope or refresh token must not lie in the
\ vector.
: REFRESH ( str str ^VEC:vector<u8> -- str str n )
   {: scope:str r:str buf:^ :}
   PROCESS-CLIENT scope r buf s" BEARER:REFRESH" REFRESH-AT ;

private

\ The failed check's words and E-RESPONSE, no words and E-UNAVAILABLE, else 0:
\ the opened ID token names a kid of the key set, which signed it RS256.
: SIGNATURE-FAULT ( SPAN:span<u8> SPAN:span<u8> -- str n )
   {: segs note :}
   [: drop segs note OPEN ;] STEP 0= if
      s" that is no JWS naming a kid" E-RESPONSE exit
   then
   KEY {: found:n :}
   found UNAVAILABLE = if s" " E-UNAVAILABLE exit then
   found ADMITTED <> if s" whose kid the key set lacks" E-RESPONSE exit then
   RS256? 0= if s" without a valid RS256 signature" E-RESPONSE exit then
   s" " 0 ;

\ The failed check's words and E-RESPONSE, else 0: the opened ID token's iss
\ is ISSUER!'s, its aud holds CLIENT!'s id, its exp and nbf hold, its azp,
\ when present, is that id and its nonce is the expected one.
: CLAIMS-FAULT ( str -- str n )
   {: nonce:str :}
   PROCESS-CLIENT CLIENT-ID @ SPAN:$ {: id:str :}
   [: drop id epoch-seconds VALID? ;] STEP 0= if
      s" whose iss, aud, exp or nbf fails" E-RESPONSE exit
   then
   CLAIMS@ s" azp" id true MEMBER-IS? 0= if
      s" for another azp" E-RESPONSE exit
   then
   CLAIMS@ s" nonce" nonce false MEMBER-IS? 0= if
      s" without the expected nonce" E-RESPONSE exit
   then
   s" " 0 ;

: ID-TOKEN-FAULT ( str str -- str n )
   {: id:str nonce:str :}
   id STR:DATA id STR:LEN SPAN:MAKE PRESENT
   SEGMENTS-OFF TOKEN-U ROOM NOTE-OFF TOKEN-U ROOM SIGNATURE-FAULT
   {: what:str code:n :}
   code 0<> if what code exit then
   nonce CLAIMS-FAULT ;

: CHECK-LINE ( n str -- )
   {: status:n what:str :}
   status ANSWER-LINE  s" has an id_token " LOG:TEXT+  what LOG:TEXT+
   LOG:;LINE ;

\ The ID token trusted for the nonce, else its code thrown after a line naming
\ the check, FETCH's own for E-UNAVAILABLE; the scratch zeroed however it ends.
: TRUSTED ( n str str -- )
   {: status:n id:str nonce:str :}
   [: id nonce ID-TOKEN-FAULT ;] [: 0 SCRATCH VEC:SPAN SPAN:FILL ;] finally
   {: what:str code:n :}
   code 0= if exit then
   code E-UNAVAILABLE <> if status what CHECK-LINE then
   code throw ;

public

\ Redeems a sign-in's code (RFC 6749 4.1.3) with the redirect URI it was
\ asked for and the PKCE verifier (RFC 7636) at the endpoint CLIENT! names,
\ the person's ID token trusted first for the expected nonce (OpenID Connect
\ Core 3.1.3.7): a JWS the issuer signed RS256 with a key of its set, whose
\ iss is ISSUER!'s, whose aud holds CLIENT!'s id, whose exp and nbf hold,
\ whose azp, when present, is that id and whose nonce is the expected one.
\ Answers the access token, the refresh token, empty when the answer has none,
\ and expires_in, both texts borrowed from the vector until the caller writes to
\ it again. It runs on an HTTP connection's task, whose scratch it uses as ADMIT? does, and
\ ends the admission ADMIT? made there: CLAIM$, TOKEN$ and CLAIM-HOLDS? answer
\ false after it. It fails as REFRESH does, and E-RESPONSE for a 2xx without an
\ id_token string or with one that fails a check, after one line naming the
\ check, never the token; E-UNAVAILABLE when no key set could be fetched;
\ E-HTTP-STATE before CLIENT! or ISSUER!. The texts must not lie in the vector.
: REDEEM ( str str str str ^VEC:vector<u8> -- str str n )
   {: code:str back:str verifier:str nonce:str buf:^ :}
   0 PASSED !
   s" BEARER:REDEEM" REDEEMABLE
   PROCESS-CLIENT {: c:^client :}
   c code back verifier buf CODE-FORM
   c buf [: c buf REQUESTED? ;] [: STATUS-ERROR ;] ASKED {: status:n :}
   status buf true true ISSUED {: a:str r:str id:str secs:n :}
   status id nonce TRUSTED
   a r secs ;

private

\ Redeems a sign-in's code as REDEEM does at the client's token endpoint, for
\ a server that issues no ID token: none is read. It fails as REFRESH does.
: REDEEM-AT ( ^client str str str ^VEC:vector<u8> -- str str n )
   {: c:^client code:str back:str verifier:str buf:^ :}
   c s" OAUTH-LINK's callback" STATED
   c code back verifier buf CODE-FORM
   c buf [: c buf REQUESTED? ;] [: STATUS-ERROR ;] ASKED {: status:n :}
   status buf true false ISSUED {: a:str r:str id:str secs:n :}
   a r secs ;

: ENTRY-ORIGIN$ ( ^entry -- str ) ENTRY-ORIGIN @ VEC:BYTES ;
: ENTRY-CLIENT$ ( ^entry -- str ) ENTRY-CLIENT @ VEC:BYTES ;
: ENTRY-SCOPE$ ( ^entry -- str ) ENTRY-SCOPE @ VEC:BYTES ;
: DIGEST ( ^entry -- ^VEC:vector<u8> )
   ENTRY-DIGEST @ MATCH nullable
      none OF s" bearer.f: an entry's digest was read before MADE made it"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;
: ENTRY-DIGEST$ ( ^entry -- str ) DIGEST VEC:BYTES ;
: ENTRY-KEPT$ ( ^entry -- str ) ENTRY-TOKEN @ VEC:BYTES ;

\ Whether the entry is of the kind, origin, client id, scope and digest.
: KEYED? ( bool str str str str ^entry -- bool )
   {: id:bool o:str cid:str scope:str d:str r:^ :}
   r ENTRY-IDENTITY @ bool>n id bool>n =
   r ENTRY-ORIGIN$ o STR:= and
   r ENTRY-CLIENT$ cid STR:= and
   r ENTRY-SCOPE$ scope STR:= and
   r ENTRY-DIGEST$ d STR:= and ;

\ Under ENTRIES-LOCK: the linked entry of the kind, origin, client id, scope and
\ digest, else none.
: FOUND ( bool str str str str -- nullable<entry> )
   {: id:bool o:str cid:str scope:str d:str :}
   NEWEST @
   begin dup MATCH nullable
      none OF exit ENDOF
      some OF {: r:^ :}
         id o cid scope d r KEYED? if exit then
         drop r ENTRY-NEXT @
      ENDOF
   ;MATCH again ;

: EMPTY ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ The entry's lock made ready in its zeroed region and its vectors made, the
\ texts appended; a throw leaves what was made to UNMADE.
: MADE ( bool str str str str ^entry -- )
   {: id:bool o:str cid:str scope:str d:str r:^ :}
   id r ENTRY-IDENTITY !
   TASK:FACILITY-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN r ENTRY-REGION !
   0 r ENTRY-REGION @ SPAN:FILL
   r ENTRY-REGION @ GUARD TASK:FACILITY-INIT
   EMPTY r ENTRY-ORIGIN !  EMPTY r ENTRY-CLIENT !  EMPTY r ENTRY-SCOPE !
   EMPTY NULLABLE:SOME r ENTRY-DIGEST !  EMPTY r ENTRY-TOKEN !  EMPTY r ENTRY-ANSWER !
   NULLABLE:NONE r ENTRY-WHY !
   o r ENTRY-ORIGIN @ VEC:APPEND
   cid r ENTRY-CLIENT @ VEC:APPEND
   scope r ENTRY-SCOPE @ VEC:APPEND
   d r DIGEST VEC:APPEND ;

\ The entry's stated text deleted, if it holds one; the field still names it.
: WHY-DELETE ( ^entry -- )
   ENTRY-WHY @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH ;

\ Frees what MADE made of an unlinked entry, and the entry, the digest wiped.
: UNMADE ( ^entry -- )
   {: r:^ :}
   r ENTRY-DIGEST @ MATCH nullable
      none OF ENDOF
      some OF dup 0 VEC:RESIZE  VEC:DELETE ENDOF
   ;MATCH
   r ENTRY-ORIGIN @ VEC:DELETE  r ENTRY-CLIENT @ VEC:DELETE
   r ENTRY-SCOPE @ VEC:DELETE
   r ENTRY-TOKEN @ VEC:DELETE  r WHY-DELETE
   r ENTRY-ANSWER @ VEC:DELETE  r ENTRY-REGION @ MEM:FREE-SPAN
   HEAP:ALLOCATOR r ALLOC:DELETE ;

\ A new unlinked entry for the kind, origin, client id, scope and digest; a
\ throw leaves nothing allocated.
: NEW-ENTRY ( bool str str str str -- ^entry )
   {: id:bool o:str cid:str scope:str d:str :}
   HEAP:ALLOCATOR [type] entry ALLOC:NEW {: r:^ :}
   [: id o cid scope d r MADE ;] catch {: code:n :}
   code 0<> if r UNMADE code throw then
   r ;

\ Under ENTRIES-LOCK: the entry linked newest first.
: LINKED ( ^entry -- ^entry )
   {: r:^ :}
   NEWEST @ r ENTRY-NEXT !
   r NULLABLE:SOME NEWEST !  r ;

\ The token, the endpoint's answer and the stated text wiped, none kept.
: WIPED ( ^entry -- )
   {: r:^ :}
   r ENTRY-TOKEN @ 0 VEC:RESIZE  r ENTRY-ANSWER @ 0 VEC:RESIZE
   r ENTRY-WHY @ MATCH nullable
      none OF ENDOF
      some OF dup 0 VEC:RESIZE  VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE r ENTRY-WHY !
   construct kept-state empty r ENTRY-STATE ! ;

\ Under the entry's lock, or ENTRIES-LOCK for an entry no task uses: whether its
\ token is to be asked for.
: STALE? ( ^entry -- bool )
   {: r:^ :}
   r ENTRY-STATE @ MATCH kept-state
      empty OF true ENDOF
      kept OF epoch-seconds r ENTRY-SINCE @ - r ENTRY-LIFE @ >= ENDOF
      failed OF true ENDOF
   ;MATCH ;

\ Under ENTRIES-LOCK: whether the entry is a person's that no task uses, its
\ token stale.
: SPENT? ( ^entry -- bool )
   {: r:^ :}
   r ENTRY-USERS @ 0<> if false exit then
   r ENTRY-DIGEST$ STR:LEN 0= if false exit then
   r STALE? ;

\ Under ENTRIES-LOCK: the link to look at next; the entry r, which the link
\ holds, is unlinked, wiped and freed when spent.
: SWEEP ( ^nullable<entry> ^entry -- ^nullable<entry> )
   {: at:^ r:^ :}
   r SPENT? 0= if r ENTRY-NEXT exit then
   r ENTRY-NEXT @ at !
   r WIPED  r UNMADE  at ;

\ Under ENTRIES-LOCK: every spent entry unlinked, wiped and freed.
: SWEPT ( -- )
   NEWEST begin dup @ MATCH nullable
      none OF drop exit ENDOF
      some OF SWEEP ENDOF
   ;MATCH again ;

\ Under ENTRIES-LOCK: the entry for a key no entry has, linked; for a person,
\ once every spent entry is freed.
: ADDED ( bool str str str str -- ^entry )
   {: id:bool o:str cid:str scope:str d:str :}
   d STR:LEN 0<> if SWEPT then
   id o cid scope d NEW-ENTRY LINKED ;

\ Under ENTRIES-LOCK: the entry gains a user.
: HANDED ( ^entry -- ^entry )
   {: r:^ :}
   r ENTRY-USERS @ 1+ r ENTRY-USERS !  r ;

\ Under ENTRIES-LOCK: the key's entry, handed out.
: ENTRY-FOR ( bool str str str str -- ^entry )
   {: id:bool o:str cid:str scope:str d:str :}
   id o cid scope d FOUND MATCH nullable
      none OF id o cid scope d ADDED ENDOF
      some OF ENDOF
   ;MATCH HANDED ;

\ Under ENTRIES-LOCK, at HELD's end: the entry loses a user.
: LET-GO ( ^entry -- )
   {: r:^ :}
   r ENTRY-USERS @ 1- r ENTRY-USERS ! ;

: FAILED? ( ^entry -- bool )
   ENTRY-STATE @ MATCH kept-state
      empty OF false ENDOF
      kept OF false ENDOF
      failed OF true ENDOF
   ;MATCH ;

\ Under the entry's lock: a failed ask that ended after GUARDED read the asks
\ count throws its code and stated text to the task that waited on it.
: WAITED ( ^entry n -- )
   {: r:^ seen:n :}
   r ENTRY-ASKS @ seen > 0= if exit then
   r FAILED? 0= if exit then
   r ENTRY-WHY @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH r ENTRY-CODE @ REASON:THROW ;

\ The entry's token and expires_in: the IMDS's for an identity entry, else
\ TOKEN's with the grant.
: ISSUED-FOR ( ^entry grant -- str n )
   {: r:^ g :}
   r ENTRY-IDENTITY @ if
      r ENTRY-ORIGIN$ r ENTRY-CLIENT$ r ENTRY-SCOPE$ r ENTRY-ANSWER @ IMDS-TOKEN
   else
      r ENTRY-SCOPE$ g r ENTRY-ANSWER @ TOKEN
   then ;

\ Under the entry's lock: the answer's token in place of the old one, kept
\ for its expires_in less LEEWAY-S, counted from before the ask.
: KEEP ( ^entry grant -- )
   {: r:^ g :}
   epoch-seconds {: asked:n :}
   r g ISSUED-FOR {: a:str secs:n :}
   r ENTRY-TOKEN @ {: kept:^ :}
   kept 0 VEC:RESIZE  a kept VEC:APPEND
   asked r ENTRY-SINCE !  secs LEEWAY-S - r ENTRY-LIFE !
   construct kept-state kept r ENTRY-STATE ! ;

\ Under the entry's lock: one more ask ended, failed with code n and the kept
\ text unless n is 0. GUARDED reads asks outside the lock: atomic!.
: ENDED ( ^entry nullable<VEC:vector<u8>> n -- )
   {: r:^ why code:n :}
   code 0<> if
      code r ENTRY-CODE !  construct kept-state failed r ENTRY-STATE !
      r WHY-DELETE  why r ENTRY-WHY !
   else
      why MATCH nullable
         none OF ENDOF
         some OF VEC:DELETE ENDOF
      ;MATCH
   then
   r ENTRY-ASKS @ 1+ r ENTRY-ASKS atomic! ;

\ Under the entry's lock. The answer, which holds the token, is emptied however
\ KEEP ends, a halt included; the catch stays in this body so its throw throws on.
: FRESH ( ^entry grant -- )
   {: r:^ g :}
   r STALE? 0= if exit then
   [: [: r g KEEP ;] [: r ENTRY-ANSWER @ 0 VEC:RESIZE ;] finally ;] catch
   {: code:n :}
   code REASON:KEEP {: why :}
   r why code ENDED
   code 0<> if code throw then ;

\ Runs the quotation on the entry's token under the entry's lock, asked first
\ with the grant when stale; a waiter on a failed ask throws its code.
: GUARDED ( ^entry grant [ str -- ] -- )
   {: r:^ g q :}
   r ENTRY-ASKS atomic@ {: seen:n :}
   r ENTRY-REGION @ GUARD TASK:GET
   [: r seen WAITED r g FRESH r ENTRY-KEPT$ q execute ;]
   [: r ENTRY-REGION @ GUARD TASK:RELEASE ;] finally ;

\ GUARDED on an entry ENTRY-FOR handed out, let go however it ends.
: HELD ( ^entry grant [ str -- ] -- )
   {: r:^ g q :}
   [: r g q GUARDED ;] [: r [: LET-GO ;] LISTED ;] finally ;

\ The client's entry for the scope, handed out.
: OWN-ENTRY ( str -- ^entry )
   {: scope:str :}
   false s" " s" " scope s" " [: ENTRY-FOR ;] LISTED ;

\ The entry for the scope and the assertion's SHA-256, handed out; the
\ scratch holds the digest's context, then the digest, zero-filled after.
: PERSON-ENTRY ( str str ^u8 NUMBER:alloc-byte-len -- ^entry )
   drop {: scope:str a:str at:^ :}
   at SHA256-CTX-BYTES + {: dg:^ :}
   at a dg SHA256-IN
   [: false s" " s" " scope dg DIGEST-BYTES >str
      [: ENTRY-FOR ;] LISTED ;]
   [: 0 at HASH-BYTES SPAN:MAKE SPAN:FILL ;] finally ;

: GRANT-ENTRY ( str grant -- ^entry )
   {: scope:str g :}
   g MATCH grant
      own OF scope OWN-ENTRY ENDOF
      for-person OF {: a:str :}
         scope a HASH-BYTES MEM:BYTES-ALLOC-LEN
         [: PERSON-ENTRY ;] MEM:WITH-BYTES ENDOF
   ;MATCH ;

\ E-OPERAND naming USER-IDENTITY-TOKEN's client id, which is empty.
: CLIENT-EMPTY ( str -- )
   {: cid:str :}
   cid s" USER-IDENTITY-TOKEN's client id" SETTING
   REASON:EXPECTED s" a client id" REASON:APPEND  cid FOUND-PART
   s" state the user-assigned identity's client id" REASON:APPEND
   E-OPERAND REASON:STOP ;

public

\ Runs the quotation on an access token for the scope, asked with the grant
\ as TOKEN asks, from the endpoint CLIENT! names. A token is kept per scope
\ for own and per the assertion's SHA-256 and scope for a person, never the
\ assertion, and all that follows holds for both. It is asked again once
\ LEEWAY-S or less of its expires_in remains, counted in epoch seconds from
\ before the ask, so one that lasts LEEWAY-S or less is asked for on every
\ call. Callable from any task, many at once: tasks on one key ask one at a
\ time; one that waited on an ask that failed throws that ask's code, and a
\ call that begins after it asks again. The text is borrowed for the
\ quotation only, under the key's lock: the quotation copies what it keeps,
\ does no I/O and calls no CURRENT. A failed ask throws TOKEN's code. The
\ replaced token and the endpoint's answer are wiped. A person's kept token
\ is wiped and freed once no call uses it and it is stale, at the first call
\ for a person with another assertion or scope. A kept token is answered
\ without checking the assertion, which the caller admits first. The scope
\ and assertion are borrowed for the call. E-HTTP-STATE before CLIENT!.
: CURRENT ( str grant [ &str -- ] -- )
   {: scope:str g q :}
   PROCESS-CLIENT s" BEARER:CURRENT" STATED
   scope g GRANT-ENTRY g q HELD ;

\ Azure's metadata service (IMDS); production passes it to IDENTITY-TOKEN
\ and USER-IDENTITY-TOKEN.
: IMDS$ ( -- str ) s" http://169.254.169.254" ;

\ Appends to the vector the managed identity's token for the resource (for
\ Azure PostgreSQL `https://ossrdbms-aad.database.windows.net`) from the
\ IMDS at the origin, kept per origin and resource as CURRENT keeps a
\ scope's: asked again once LEEWAY-S or less of its expires_in remains, one
\ task at a time, a task that waited on a failed ask throwing its code.
\ Callable from any task. E-TRANSFER for no answer; E-UNAVAILABLE for 404,
\ 410 and a status CURL:UNAVAILABLE? accepts; E-REJECTED for another 4xx;
\ E-RESPONSE as TOKEN. Each failed ask first logs one line tagged bearer,
\ never a 2xx answer's text. The caller wipes the vector (`0 VEC:RESIZE`)
\ when done.
: IDENTITY-TOKEN ( str str ^VEC:vector<u8> -- )
   {: o:str res:str dest:^ :}
   true o s" " res s" " [: ENTRY-FOR ;] LISTED
   BEARER-GRANT:OWN [: dest VEC:APPEND ;] HELD ;

\ As IDENTITY-TOKEN, for the user-assigned identity the client id names, kept
\ per client id too; E-OPERAND for an empty client id, before any ask.
: USER-IDENTITY-TOKEN ( str str str ^VEC:vector<u8> -- )
   {: o:str cid:str res:str dest:^ :}
   cid STR:LEN 0= if cid CLIENT-EMPTY then
   true o cid res s" " [: ENTRY-FOR ;] LISTED
   BEARER-GRANT:OWN [: dest VEC:APPEND ;] HELD ;

;package
