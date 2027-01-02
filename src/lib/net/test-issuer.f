\ test-issuer.f - a token issuer for tests on Habu's HTTP server, never a
\ production one: it answers on loopback as Entra v2 does, with OIDC discovery,
\ a JWK Set, an authorization endpoint and a token endpoint for client
\ credentials, On-Behalf-Of, the authorization code grant and the refresh
\ grant, and signs RS256 with JWS-FIXTURE's key under kid "test-issuer".
\ Issued tokens carry tid "test-tenant" for client credentials and codes.
\ An access token's aud is the id of the client stated with the App ID URI its
\ scope names, else that resource, and its azpacr is "0" for a public client,
\ "1" for one that sent its secret. A person's access token carries scp: the
\ text after the last `/` of each scope that is not OpenID Connect's, in
\ order, .default left out; a list naming none grants access_as_user, the one
\ permission each resource here exposes.
\ /authorize signs the person in at once as the login_hint's oid (a fixed one
\ without it; "denied" declines) and redirects with a code, a JWS the issuer
\ signed whose use is "code", which holds the request's redirect URI, PKCE
\ challenge (S256 only), nonce and scope for 600 s. The code grant redeems it
\ for a confidential client when the redirect URI matches and the verifier
\ hashes to the challenge, answering an access token, a refresh token and an
\ ID token carrying the nonce; a code may be redeemed again until it expires.
\ The code's access and refresh tokens name the person "Test Person".
\ A refresh token is a JWS the issuer signed whose aud is the client id and
\ jti random, so each is new; a refresh answers a new one for the same client,
\ oid, tid and name, its access token naming the person too, and rejects a
\ code. An On-Behalf-Of assertion's aud is the client id or the App ID URI
\ the client is stated with.
\ A client stated with an empty secret is public: it presents none, and at
\ /authorize and /token it may only refresh and has no codes.
\ An error /token or /authorize answers in its body carries Entra v2's
\ members: error, error_description (an AADSTS code and text from Entra's
\ published list, then the trace id, correlation id and timestamp),
\ error_codes, timestamp, trace_id and correlation_id, and suberror where
\ Entra gives one; the ids are random UUIDs, the timestamp the current UTC
\ second. A client's On-Behalf-Of request for a resource
\ WITHHOLD-CONSENT names, or WITHHOLD-FOR names for the assertion's oid, is
\ rejected invalid_grant, AADSTS65001, suberror consent_required, as Entra
\ does when no one, or not that person, has consented.
\ /oauth2/authorize and /oauth2/token are a plain RFC 6749 server for the code
\ grant with PKCE, no OpenID Connect: /oauth2/authorize takes /authorize's
\ request without openid or a nonce from any stated client, public ones
\ included, and /oauth2/token takes the code and refresh grants from any
\ stated client, redeeming a code as /token does but answering no ID token.
\ Their errors carry RFC 6749 5.2's error and error_description only.
\ REFRESHES counts the refresh grants received at either token path.
\ HOLD-REFRESHES makes each refresh grant from then on wait before it
\ answers; RELEASE-REFRESHES lets every waiting one answer and stops holding.
\ The host states its clients with CLIENT+ and the consents withheld with
\ WITHHOLD-CONSENT and WITHHOLD-FOR, and calls ROUTES before HTTP:START; MINT signs any
\ claims text, a refresh token's included. LIFE! sets the seconds each token minted from then on
\ lives, 3600 until set, while HTTP serves as well. FORGED! true makes each ID
\ token minted from then on carry a signature the key did not make, false
\ until set, while HTTP serves as well.
\ STORAGE CLASS. PROCESS-WIDE: the clients, set up by the first CLIENT+, and
\ the withheld consents, by the first WITHHOLD-CONSENT or WITHHOLD-FOR,
\ written before HTTP serves; the lifetime LIFE! writes; the flag FORGED!
\ writes; the fixture key's n and e, written at load; the refresh count, the
\ hold and the counts of held refreshes and of released ones not yet past it,
\ under REFRESH-LOCK, HOLD-REFRESHES and RELEASE-REFRESHES one at a time
\ under RELEASE-LOCK, and the semaphores GO and PASSED, which ROUTES makes
\ ready. TASK-LOCAL: a request's fields, whether it came to a plain path,
\ writer, claims and buffers, which a task's first request makes and its end
\ releases, the main thread's kept by the process.
\ https://learn.microsoft.com/entra/identity-platform/v2-oauth2-on-behalf-of-flow
\ https://learn.microsoft.com/entra/identity-platform/v2-oauth2-auth-code-flow

require src/lib/error.f
require src/lib/string.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/date.f
require src/lib/uuid.f
require src/lib/uuid-random.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/task.f
require src/lib/base64.f
require src/lib/json.f
require src/lib/utf8-scalar.f
require src/lib/crypto/evp.f
require src/lib/crypto/jws-fixture.f
require src/lib/crypto/jws.f
require src/lib/net/http.f
require src/lib/uri.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/write.f

package TEST-ISSUER
private
EXPORT HTTP:NOT-RUNNING

variable LIFE-S
3600 LIFE-S !
TYPED-VARIABLE FORGING bool
600 constant CODE-S                 \ an authorization code's lifetime
$20 constant DIGEST-BYTES           \ a SHA-256 digest
43 constant CHALLENGE-LEN           \ a digest in unpadded base64url

: KID$ ( -- str ) s" test-issuer" ;
: TENANT$ ( -- str ) s" test-tenant" ;

: VEC$ ( ^VEC:vector<u8> -- str ) VEC:BYTES ;
: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ The base64url text decoded into a new vector; decoded base64url is shorter
\ than its text.
: RAW ( str -- ^VEC:vector<u8> )
   {: text:str :}
   NEW-VEC {: v:^ :}
   text v text STR:LEN VEC:EXTEND-N BASE64:DECODE-URL {: n:n :}
   v n VEC:RESIZE-N v ;

\ The fixture key's n and e as unsigned big-endian bytes.
TYPED-VARIABLE MODULUS-VEC ^VEC:vector<u8>
TYPED-VARIABLE EXPONENT-VEC ^VEC:vector<u8>
JWS-FIXTURE:MODULUS$ RAW MODULUS-VEC !
JWS-FIXTURE:EXPONENT$ RAW EXPONENT-VEC !

\ The clients: each id's offset in CLIENTS, its secret and URI right after it.
TYPED-VARIABLE CLIENTS ^VEC:vector<u8>
variable CLIENT-COUNT
DYNAMIC-BUFFER CLIENT-AT n
DYNAMIC-BUFFER ID-LEN n
DYNAMIC-BUFFER SECRET-LEN n
DYNAMIC-BUFFER URI-LEN n

: ID$ ( n -- str )
   {: k:n :}
   CLIENTS @ VEC$ STR:DATA k CLIENT-AT @ + k ID-LEN @ >str ;

: SECRET$ ( n -- str )
   {: k:n :}
   CLIENTS @ VEC$ STR:DATA k CLIENT-AT @ + k ID-LEN @ +
   k SECRET-LEN @ >str ;

: URI$ ( n -- str )
   {: k:n :}
   CLIENTS @ VEC$ STR:DATA k CLIENT-AT @ + k ID-LEN @ + k SECRET-LEN @ +
   k URI-LEN @ >str ;

\ The index of the client of that id and secret, -1 for none.
: INDEX ( str str -- n )
   {: id:str secret:str :}
   CLIENT-COUNT @ 0 ?do
      i ID$ id STR:= i SECRET$ secret STR:= and if i unloop exit then
   loop -1 ;

\ A stated client of that id.
: KNOWN? ( str -- bool )
   {: id:str :}
   CLIENT-COUNT @ 0 ?do
      i ID$ id STR:= if true unloop exit then
   loop false ;

\ A stated client with a secret, which /authorize hands codes.
: CONFIDENTIAL? ( str -- bool )
   {: id:str :}
   CLIENT-COUNT @ 0 ?do
      i ID$ id STR:= i SECRET$ STR:LEN 0<> and if true unloop exit then
   loop false ;

\ The withheld consents: each client id's offset in HELD, its resource right
\ after it and the oid after that, empty for every person.
TYPED-VARIABLE HELD ^VEC:vector<u8>
variable HELD-COUNT
DYNAMIC-BUFFER HELD-AT n
DYNAMIC-BUFFER HELD-ID-LEN n
DYNAMIC-BUFFER HELD-RES-LEN n
DYNAMIC-BUFFER HELD-OID-LEN n

: HELD-ID$ ( n -- str )
   {: k:n :}
   HELD @ VEC$ STR:DATA k HELD-AT @ + k HELD-ID-LEN @ >str ;

: HELD-RES$ ( n -- str )
   {: k:n :}
   HELD @ VEC$ STR:DATA k HELD-AT @ + k HELD-ID-LEN @ +
   k HELD-RES-LEN @ >str ;

: HELD-OID$ ( n -- str )
   {: k:n :}
   HELD @ VEC$ STR:DATA k HELD-AT @ + k HELD-ID-LEN @ +
   k HELD-RES-LEN @ + k HELD-OID-LEN @ >str ;

\ A task's vectors, by index.
0 constant FORM                     \ the form's wanted values, decoded
1 constant NOTE                     \ a form name, decoded; then a redirect, digest, audience or error text
2 constant SCRATCH                  \ an assertion's or refresh token's decoded claims and signature
3 constant TOKEN                    \ the token issued
4 constant RENEWAL                  \ the refresh token issued
5 constant CLAIMED                  \ the claims of the token being issued, which the JSON writer fills
6 constant IDENTITY                 \ the ID token issued
7 constant VECS

\ The form fields /token reads and the query fields /authorize reads, by index.
0 constant CLIENT-ID
1 constant CLIENT-SECRET
2 constant GRANT-TYPE
3 constant SCOPE
4 constant ASSERTION
5 constant TOKEN-USE
6 constant REFRESH-TOKEN
7 constant AUTH-CODE
8 constant VERIFIER
9 constant REDIRECT-URI
10 constant RESPONSE-TYPE
11 constant CLIENT-STATE
12 constant NONCE
13 constant CHALLENGE
14 constant CHALLENGE-METHOD
15 constant LOGIN-HINT
16 constant FIELDS

VECS TASK:+USERS HEADS nullable<VEC:vector<u8>>
TASK:+USER WRITER JSON:writer
TASK:+USER PRESENTED JSON:value   \ the assertion's or refresh token's claims, parsed, in SCRATCH
FIELDS TASK:+USERS FIELD-AT n    \ a value's offset in FORM, -1 absent
FIELDS TASK:+USERS FIELD-LEN n
TASK:+USER PLAIN bool               \ the request came to /oauth2/authorize or /oauth2/token

: GIVE-BACK ( ^nullable<VEC:vector<u8>> -- )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE  NULLABLE:NONE cell ! ENDOF
   ;MATCH ;

: TASK-END ( -- ) VECS 0 ?do i HEADS GIVE-BACK loop ;

\ The task's vector n, made at its first use. The main thread has no end to
\ release at.
: VEC-OF ( n -- ^VEC:vector<u8> )
   HEADS {: cell:^ :}
   cell @ MATCH nullable
      none OF
         TASK:SELF-N 0<> if ['] TASK-END TASK:SELF TASK:AT-EXIT then
         NEW-VEC dup NULLABLE:SOME cell !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: CLAIMS ( -- ^VEC:vector<u8> ) CLAIMED VEC-OF ;
: CLAIMS$ ( -- str ) CLAIMS VEC$ ;


\ The first index of the byte at or after from, else the text's length.
: FIND ( str n n -- n )
   {: s:str from:n byte:n :}
   s STR:LEN from ?do
      s STR:DATA i + c@ byte = if i unloop exit then
   loop s STR:LEN ;

: NAME$ ( n -- str )
   {: k:n :}
   k CLIENT-ID = if s" client_id" exit then
   k CLIENT-SECRET = if s" client_secret" exit then
   k GRANT-TYPE = if s" grant_type" exit then
   k SCOPE = if s" scope" exit then
   k ASSERTION = if s" assertion" exit then
   k TOKEN-USE = if s" requested_token_use" exit then
   k REFRESH-TOKEN = if s" refresh_token" exit then
   k AUTH-CODE = if s" code" exit then
   k VERIFIER = if s" code_verifier" exit then
   k REDIRECT-URI = if s" redirect_uri" exit then
   k RESPONSE-TYPE = if s" response_type" exit then
   k CLIENT-STATE = if s" state" exit then
   k NONCE = if s" nonce" exit then
   k CHALLENGE = if s" code_challenge" exit then
   k CHALLENGE-METHOD = if s" code_challenge_method" exit then
   s" login_hint" ;

\ The field a decoded name is, else -1.
: WHICH ( str -- n )
   {: s:str :}
   FIELDS 0 ?do s i NAME$ STR:= if i unloop exit then loop -1 ;

\ One name=value pair, a wanted name's value decoded into FORM; false when the
\ form already holds that name (RFC 6749 3.1).
: PAIR ( str -- bool )
   {: p:str :}
   p 0 [char] = FIND {: eq:n :}
   NOTE VEC-OF 0 VEC:RESIZE
   p STR:DATA eq >str NOTE VEC-OF URI:FORM-DECODE+
   NOTE VEC-OF VEC$ WHICH {: k:n :}
   k 0< if true exit then
   k FIELD-AT @ 0< 0= if false exit then
   FORM VEC-OF VEC:COUNT {: at:n :}
   eq p STR:LEN < if
      p STR:DATA eq + 1+ p STR:LEN eq - 1- >str
      FORM VEC-OF URI:FORM-DECODE+
   then
   at k FIELD-AT !
   FORM VEC-OF VEC:COUNT at - k FIELD-LEN !
   true ;

\ False for a form naming a wanted field twice.
: FORM! ( str -- bool )
   {: b:str :}
   FORM VEC-OF 0 VEC:RESIZE
   FIELDS 0 ?do -1 i FIELD-AT ! loop
   0 begin dup b STR:LEN <= while
      {: from:n :}
      b from [char] & FIND {: end:n :}
      b STR:DATA from + end from - >str PAIR 0= if false exit then
      end 1+
   repeat drop true ;


\ A field's decoded value, borrowed from FORM; false when the form lacks it.
: FIELD$ ( n -- str bool )
   {: f:n :}
   f FIELD-AT @ {: at:n :}
   at 0< if s" " false exit then
   FORM VEC-OF VEC$ STR:DATA at + f FIELD-LEN @ >str true ;

: FIELD= ( n str -- bool )
   {: k:n w:str :}
   k FIELD$ 0= if drop false exit then
   w STR:= ;

\ Under CLIENT?: the client is a public one, its secret empty.
: PUBLIC? ( -- bool ) CLIENT-SECRET FIELD$ drop STR:LEN 0= ;

: OBO? ( -- bool )
   GRANT-TYPE s" urn:ietf:params:oauth:grant-type:jwt-bearer" FIELD=
   TOKEN-USE s" on_behalf_of" FIELD= and ;

\ A scope OpenID Connect defines, which names no resource.
: OIDC? ( str -- bool )
   {: s:str :}
   s s" openid" STR:= s s" offline_access" STR:= or
   s s" profile" STR:= or s s" email" STR:= or ;

\ The text before the last `/`, else the whole text.
: STEM ( str -- str )
   {: s:str :}
   s STR:LEN begin dup 0 > while
      1-
      dup s STR:DATA + c@ [char] / = if s STR:DATA swap >str exit then
   repeat drop s ;

\ The text after the last `/`, else the whole text.
: LEAF ( str -- str )
   {: s:str :}
   s STEM STR:LEN {: cut:n :}
   cut s STR:LEN = if s exit then
   s STR:DATA cut + 1+ s STR:LEN cut - 1- >str ;

\ The resource the first scope in the list that is not OIDC?'s names, as
\ STEM cuts it; false when there is none.
: RESOURCE ( str -- str bool )
   {: list:str :}
   0 begin {: start:n :}
      list $20 start STR:SPLIT-NEXT {: part:str next:n found:bool :}
      found 0= if s" " false exit then
      part STR:LEN 0<> part OIDC? 0= and if part STEM true exit then
      next
   again ;

\ The audience Entra v2 gives a resource: the id of the client stated with it
\ as App ID URI, else the resource itself.
: AUD$ ( str -- str )
   {: res:str :}
   res STR:LEN 0= if res exit then
   CLIENT-COUNT @ 0 ?do
      i URI$ res STR:= if i ID$ unloop exit then
   loop res ;

\ The audience of the resource the form's scope names; empty when it names
\ none.
: AUDIENCE$ ( -- str ) SCOPE FIELD$ drop RESOURCE drop AUD$ ;



\ Input's fault: a JSON reader code JSON:INPUT-FAULT? names, or malformed
\ base64url.
: MALFORMED? ( n -- bool )
   {: code:n :}
   code JSON:INPUT-FAULT?
   code E-BASE64-LAST >= code E-BASE64-FIRST <= and or ;

\ One step over untrusted text: malformed is false, any other throw passes.
: STEP ( [ bool -- bool ] -- bool )
   false swap catch {: ok code:n :}
   code 0= if ok exit then
   code MALFORMED? if false exit then
   code throw ;

\ Whether the member is a string equal to the text; false when the object
\ lacks it.
: MEMBER-IS? ( JSON:value str str -- bool )
   {: obj k:str w:str :}
   obj k JSON:FIND MATCH option
      none OF false ENDOF
      some OF w JSON:STRING= ENDOF
   ;MATCH ;

\ The withheld consent k covers the assertion's person: it names every
\ person, or the assertion's oid.
: PERSON? ( n -- bool )
   HELD-OID$ {: oid:str :}
   oid STR:LEN 0= if true exit then
   PRESENTED @ s" oid" oid MEMBER-IS? ;

\ Consent is withheld for the form's client, the audience its scope names
\ and the assertion's person; AUD$ makes an App ID URI and its client id one
\ resource.
: WITHHELD? ( -- bool )
   CLIENT-ID FIELD$ drop {: id:str :}
   AUDIENCE$ {: aud:str :}
   HELD-COUNT @ 0 ?do
      i HELD-ID$ id STR:=  i HELD-RES$ AUD$ aud STR:=  and
      i PERSON? and
      if true unloop exit then
   loop false ;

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

\ A string as sent, quotes and escapes included; false for another kind.
: STRING-TEXT ( JSON:value -- str bool )
   {: v :}
   v JSON:STRING? 0= if s" " false exit then
   v JSON:TEXT$ true ;

\ A string member as sent; false when it is absent or not a string.
: MEMBER-RAW ( JSON:value str -- str bool )
   JSON:FIND MATCH option
      none OF s" " false ENDOF
      some OF STRING-TEXT ENDOF
   ;MATCH ;


\ This server's URL with the path; borrowed from the task's SB.
: URL$ ( str -- str )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND SB$ ;

\ The first character of the third segment, the signature, changed to another
\ base64url character, so the signature decodes to bytes the key did not make.
: FLIPPED ( ^VEC:vector<u8> -- )
   VEC:BYTES {: t:str :}
   t t 0 [char] . FIND 1+ [char] . FIND 1+ {: at:n :}
   t STR:DATA at + {: c:^ :}
   c c@ [char] A = if [char] B else [char] A then >U8 c c! ;

\ MINT's JWS, its signature forged when the flag is true.
: JWS ( str ^VEC:vector<u8> bool -- str )
   {: claims:str v:^ forge:bool :}
   v 0 VEC:RESIZE
   claims KID$ JWS-FIXTURE:PEM$ v JWS:RS256+
   forge if v FLIPPED then
   v VEC$ ;

public

\ A compact JWS of the claims text, signed RS256 with the fixture key under the
\ issuer's kid, borrowed from the vector until its next write. Claims must not
\ lie in the vector.
: MINT ( str ^VEC:vector<u8> -- str ) false JWS ;

private

\ The claims, the signed text's length and the signature, both decoded into
\ SCRATCH; true for three segments and a modulus-wide signature.
: SPLIT ( str -- SPAN:span<u8> n SPAN:span<u8> bool )
   {: s:str :}
   SCRATCH VEC-OF {: v:^ :}
   v 0 VEC:RESIZE  v s STR:LEN VEC:ENSURE-N
   v VEC:SPAN {: room :}
   s 0 [char] . FIND {: d1:n :}
   s d1 1+ [char] . FIND {: d2:n :}
   d2 s STR:LEN = if room 0 room false exit then
   s d2 1+ [char] . FIND s STR:LEN <> if room 0 room false exit then
   s STR:DATA d1 + 1+ d2 d1 - 1- >str room BASE64:DECODE-URL {: cn:n :}
   room cn s STR:LEN cn - SPAN:SUB {: rest :}
   s STR:DATA d2 + 1+ s STR:LEN d2 - 1- >str
   rest BASE64:DECODE-URL {: sn:n :}
   room 0 cn SPAN:SUB d2 rest 0 sn SPAN:SUB sn MODULUS-VEC @ VEC:COUNT = ;

\ The claims' aud is the client id or, for an On-Behalf-Of assertion, the
\ client's App ID URI, as Entra accepts either.
: AUD? ( JSON:value n -- bool )
   {: c k:n :}
   c s" aud" CLIENT-ID FIELD$ drop MEMBER-IS? if true exit then
   k ASSERTION <> if false exit then
   CLIENT-ID FIELD$ drop CLIENT-SECRET FIELD$ drop INDEX {: at:n :}
   at 0< if false exit then
   at URI$ {: uri:str :}
   uri STR:LEN 0= if false exit then
   c s" aud" uri MEMBER-IS? ;

\ The token in the field, an assertion, a refresh token or a code, verifies
\ against the fixture key, and its claims are one object whose aud AUD?
\ accepts.
: SIGNED? ( n -- bool )
   {: k:n :}
   k FIELD$ 0= if drop false exit then {: t:str :}
   t SPLIT {: body signed:n sig ok:bool :}
   ok 0= if false exit then
   MODULUS-VEC @ VEC$ EXPONENT-VEC @ VEC$ CRYPTO:RS256-CHECK
   MODULUS-VEC @ VEC$ EXPONENT-VEC @ VEC$
   t STR:DATA signed >str sig SPAN:$ CRYPTO:RS256-VERIFY?
   0= if false exit then
   body SPAN:$ JSON:PARSE {: c :}
   c JSON:OBJECT? 0= if false exit then
   c PRESENTED !
   c k AUD? ;

\ The presented token's exp is later than now; false when it has none.
: CURRENT? ( -- bool )
   PRESENTED @ s" exp" MEMBER-INT 0= if drop false exit then
   epoch-seconds > ;

: VERIFIED? ( n -- bool ) SIGNED? if CURRENT? exit then false ;


\ The claims every issued token carries, for the audience; the writer is left
\ inside the object.
: AUD-OPEN ( str -- ^JSON:writer )
   {: aud:str :}
   epoch-seconds {: now:n :}
   WRITER CLAIMS JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" iss" s" " URL$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" aud" aud JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" azp" CLIENT-ID FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" azpacr" PUBLIC? if s" 0" else s" 1" then JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" iat" now JSON:WRITE-FIELD-INT JSON:WRITE-COMMA
   s" nbf" now JSON:WRITE-FIELD-INT JSON:WRITE-COMMA
   s" exp" now LIFE-S @ + JSON:WRITE-FIELD-INT ;

\ AUD-OPEN for the audience the scope names, else the client id.
: CLAIMS-OPEN ( -- ^JSON:writer )
   AUDIENCE$ dup STR:LEN 0= if drop CLIENT-ID FIELD$ drop then AUD-OPEN ;

: CLAIMS-CLOSE ( ^JSON:writer -- )
   JSON:WRITE-OBJECT-END JSON:CLOSE ;

\ The client acts as itself.
: CREDENTIALS ( -- )
   CLAIMS-OPEN
   JSON:WRITE-COMMA s" oid" CLIENT-ID FIELD$ drop JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" tid" TENANT$ JSON:WRITE-FIELD-S
   CLAIMS-CLOSE ;

\ The assertion's, refresh token's or code's claim from copied as sent under
\ the name, when it has one.
: COPIED-AS ( ^JSON:writer str str -- ^JSON:writer )
   {: k:str from:str :}
   PRESENTED @ from MEMBER-RAW 0= if drop exit then {: v:str :}
   JSON:WRITE-COMMA k v JSON:WRITE-FIELD-RAW ;

: COPIED ( ^JSON:writer str -- ^JSON:writer ) dup COPIED-AS ;

\ A person's permissions on the resource the scope list names, as scp.
: SCP ( ^JSON:writer str -- ^JSON:writer )
   {: list:str :}
   JSON:WRITE-COMMA s" scp" JSON:WRITE-KEY JSON:WRITE-STRING-START
   false 0 begin {: named:bool start:n :}
      list $20 start STR:SPLIT-NEXT {: part:str next:n found:bool :}
      found 0= if
         named 0= if s" access_as_user" JSON:WRITE-STRING-PART then
         JSON:WRITE-STRING-END exit
      then
      part LEAF {: leaf:str :}
      part STR:LEN 0<> part OIDC? 0= and leaf s" .default" STR:= 0= and if
         named if s"  " JSON:WRITE-STRING-PART then
         leaf JSON:WRITE-STRING-PART true
      else named then
      next
   again ;

\ The client acts for the user of the assertion or refresh token; the writer
\ is left inside the object.
: FOR-USER ( -- ^JSON:writer )
   CLAIMS-OPEN SCOPE FIELD$ drop SCP s" oid" COPIED s" tid" COPIED ;

: ON-BEHALF ( -- ) FOR-USER CLAIMS-CLOSE ;

UUID:TEXT-BYTES TASK:+USERS JTI u8

\ A new random UUID, borrowed from the task's JTI.
: JTI$ ( -- str )
   0 JTI UUID:TEXT-BYTES SPAN:MAKE UUID:RANDOM drop
   0 JTI UUID:TEXT-BYTES >str ;

\ The refresh token's claims: the client's, for the presented one's oid, tid
\ and name, and a jti.
: RENEWAL-CLAIMS ( -- )
   WRITER CLAIMS JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" aud" CLIENT-ID FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" exp" epoch-seconds LIFE-S @ + JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" jti" JTI$ JSON:WRITE-FIELD-S
   s" oid" COPIED s" tid" COPIED s" name" COPIED CLAIMS-CLOSE ;

: TOKEN-FIELDS ( ^JSON:writer -- ^JSON:writer )
   s" access_token" TOKEN VEC-OF VEC$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" token_type" s" Bearer" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" expires_in" LIFE-S @ JSON:WRITE-FIELD-INT ;

: ISSUED-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START TOKEN-FIELDS JSON:WRITE-OBJECT-END ;

: RENEWED-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START TOKEN-FIELDS JSON:WRITE-COMMA
   s" refresh_token" RENEWAL VEC-OF VEC$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

: SIGNED-IN-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START TOKEN-FIELDS JSON:WRITE-COMMA
   s" refresh_token" RENEWAL VEC-OF VEC$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" id_token" IDENTITY VEC-OF VEC$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

: MINTED ( n -- ) {: into:n :} CLAIMS$ into VEC-OF MINT drop ;

: ISSUE ( HTTP:response -- )
   TOKEN MINTED
   [: ISSUED-BODY ;] HTTP:JSON! ;

: RENEW ( HTTP:response -- )
   FOR-USER s" name" COPIED CLAIMS-CLOSE TOKEN MINTED
   RENEWAL-CLAIMS RENEWAL MINTED
   [: RENEWED-BODY ;] HTTP:JSON! ;

UUID:TEXT-BYTES 2 * DATE:TIME-LEN + constant STAMP-BYTES
10 constant T-AT                    \ where Entra writes a space, RFC 3339 a T

\ An error answer's trace id, correlation id and timestamp.
STAMP-BYTES TASK:+USERS STAMPS u8

: STAMP$ ( n n -- str )
   {: at:n len:n :}
   at STAMPS len >str ;

: TRACE$ ( -- str ) 0 UUID:TEXT-BYTES STAMP$ ;
: CORRELATION$ ( -- str ) UUID:TEXT-BYTES UUID:TEXT-BYTES STAMP$ ;
: TIMESTAMP$ ( -- str ) UUID:TEXT-BYTES 2 * DATE:TIME-LEN STAMP$ ;

\ New ids and the current second.
: STAMP ( -- )
   TRACE$ str> SPAN:MAKE UUID:RANDOM drop
   CORRELATION$ str> SPAN:MAKE UUID:RANDOM drop
   TIMESTAMP$ str> {: at:^ len:n :}
   epoch-seconds at len DATE:FORMAT-EPOCH-UTC drop
   $20 at T-AT + c! ;

: PART ( ^JSON:writer str -- ^JSON:writer ) JSON:WRITE-STRING-PART ;

: DESCRIBED ( ^JSON:writer n str -- ^JSON:writer )
   {: sts:n text:str :}
   s" error_description" JSON:WRITE-KEY JSON:WRITE-STRING-START
   SB-RESET s" AADSTS" SB-APPEND sts FMT:SB-U s" : " SB-APPEND
   SB$ PART text PART
   S\" \r\nTrace ID: " PART TRACE$ PART
   S\" \r\nCorrelation ID: " PART CORRELATION$ PART
   S\" \r\nTimestamp: " PART TIMESTAMP$ PART
   JSON:WRITE-STRING-END ;

: STAMPED ( ^JSON:writer -- ^JSON:writer )
   s" timestamp" TIMESTAMP$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" trace_id" TRACE$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" correlation_id" CORRELATION$ JSON:WRITE-FIELD-S ;

\ The suberror is empty for none.
: ERROR-BODY ( ^JSON:writer str n str str -- ^JSON:writer )
   {: why:str sts:n text:str sub:str :}
   JSON:WRITE-OBJECT-START
   s" error" why JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   sts text DESCRIBED JSON:WRITE-COMMA
   s" error_codes" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   sts JSON:WRITE-U JSON:WRITE-ARRAY-END JSON:WRITE-COMMA
   STAMPED
   sub STR:LEN 0<> if
      JSON:WRITE-COMMA s" suberror" sub JSON:WRITE-FIELD-S
   then
   JSON:WRITE-OBJECT-END ;

\ RFC 6749 5.2's members.
: PLAIN-ERROR-BODY ( ^JSON:writer str str -- ^JSON:writer )
   {: why:str text:str :}
   JSON:WRITE-OBJECT-START
   s" error" why JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" error_description" text JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

\ The status, error code, AADSTS code, its text and the suberror; a plain
\ path's answer carries the error code and the text alone.
: REJECT-SUBERROR ( HTTP:response n str n str str -- )
   {: answer:HTTP:response status:n why:str sts:n text:str sub:str :}
   answer status HTTP:STATUS!
   PLAIN @ if answer [: why text PLAIN-ERROR-BODY ;] HTTP:JSON! exit then
   STAMP
   answer [: why sts text sub ERROR-BODY ;] HTTP:JSON! ;

: REJECT ( HTTP:response n str n str -- ) s" " REJECT-SUBERROR ;

\ The AADSTS code and text from Entra's published list for each cause; the
\ nearest where it lists none for the exact cause.
: UNFORMATTED ( -- n str ) 90004 s" The request isn't properly formatted." ;
: REPEATED ( -- n str ) 9002313 s" Request is malformed or invalid." ;
: WRONG-SECRET ( -- n str ) 7000215 s" Invalid client secret is provided." ;
: PUBLIC-SECRET ( -- n str )
   700025 s" Client is public so neither 'client_assertion' nor 'client_secret' should be presented." ;
: UNSUPPORTED ( -- n str )
   70003 s" The app returned an unsupported grant type." ;
: SECRET-NEEDED ( -- n str )
   7000218 s" The request body must contain the following parameter: 'client_assertion' or 'client_secret'." ;
: BAD-SCOPE ( -- n str ) 70011 s" The scope requested by the app is invalid." ;
: BAD-REFRESH ( -- n str )
   70000 s" Authentication failed. The refresh token isn't valid." ;
: BAD-CODE ( -- n str ) 70000 s" Authentication failed." ;
: BAD-ASSERTION ( -- n str )
   50013 s" Assertion is invalid because of various reasons." ;
: EXPIRED ( -- n str )
   500133 s" Assertion isn't within its valid time range. Ensure that the access token isn't expired before using it for user assertion, or request a new token." ;
: NO-REPLY ( -- n str ) 900971 s" No reply address provided." ;
: WRONG-REPLY ( -- n str )
   50011 s" The reply address is missing, misconfigured, or doesn't match reply addresses configured for the app." ;
: UNPROVEN ( -- n str )
   501481 s" The Code_Verifier doesn't match the code_challenge supplied in the authorization request." ;
: NO-CLIENT ( -- n str )
   900144 s" The request body must contain the following parameter: 'client_id'." ;
: NO-REDIRECT ( -- n str )
   900144 s" The request body must contain the following parameter: 'redirect_uri'." ;
: UNKNOWN-APP ( -- n str )
   700016 s" The application wasn't found in the directory/tenant." ;

\ Entra's answer to On-Behalf-Of for a resource no one has consented to, its
\ text in NOTE.
: UNCONSENTED ( HTTP:response -- )
   NOTE VEC-OF {: answer:HTTP:response v:^ :}
   v 0 VEC:RESIZE
   s" The user or administrator has not consented to use the application with ID '" v VEC:APPEND
   CLIENT-ID FIELD$ drop v VEC:APPEND
   s" '. Send an interactive authorization request for this user and resource." v VEC:APPEND
   answer 400 s" invalid_grant" 65001 v VEC$ s" consent_required" REJECT-SUBERROR ;

: FORM-TYPE? ( HTTP:request -- bool )
   s" Content-Type" HTTP:HEADER-OF$ 0= if drop false exit then {: t:str :}
   t 0 [char] ; FIND {: end:n :}
   t STR:DATA end >str STR:TRIM s" application/x-www-form-urlencoded" STR:=CI ;

\ Whether the space-separated list holds the word.
: LISTS? ( str str -- bool )
   {: list:str w:str :}
   0 begin {: start:n :}
      list $20 start STR:SPLIT-NEXT {: part:str next:n found:bool :}
      found 0= if false exit then
      part w STR:= if true exit then
      next
   again ;

\ The presented token is an authorization code.
: CODE? ( -- bool ) PRESENTED @ s" use" s" code" MEMBER-IS? ;

\ The code grant's audience: AUD$ of the resource the code's scope names, else
\ the client id; borrowed from NOTE or the clients.
: GRANTED$ ( -- str )
   NOTE VEC-OF {: v:^ :}
   v 0 VEC:RESIZE
   PRESENTED @ s" scope" JSON:FIND MATCH option
      none OF ENDOF
      some OF v JSON:APPEND-STRING ENDOF
   ;MATCH
   v VEC$ RESOURCE if AUD$ exit then
   drop CLIENT-ID FIELD$ drop ;

\ The ID token's claims (OpenID Connect Core 2): the code's person, tenant and
\ nonce, for the client.
: IDENTITY-CLAIMS ( -- )
   epoch-seconds {: now:n :}
   WRITER CLAIMS JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" iss" s" " URL$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" aud" CLIENT-ID FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" iat" now JSON:WRITE-FIELD-INT JSON:WRITE-COMMA
   s" exp" now LIFE-S @ + JSON:WRITE-FIELD-INT
   s" sub" s" oid" COPIED-AS s" oid" COPIED s" tid" COPIED s" nonce" COPIED
   CLAIMS-CLOSE ;

\ The code's access and refresh tokens; GRANTED$ leaves the code's scope in
\ NOTE for SCP.
: PERSON-TOKENS ( -- )
   GRANTED$ AUD-OPEN NOTE VEC-OF VEC$ SCP
   s" oid" COPIED s" tid" COPIED s" name" COPIED CLAIMS-CLOSE TOKEN MINTED
   RENEWAL-CLAIMS RENEWAL MINTED ;

: SIGNED-IN ( HTTP:response -- )
   PERSON-TOKENS
   IDENTITY-CLAIMS CLAIMS$ IDENTITY VEC-OF FORGING @ JWS drop
   [: SIGNED-IN-BODY ;] HTTP:JSON! ;

\ A plain path's answer to a code (RFC 6749 4.1.4): no ID token.
: CODE-ISSUED ( HTTP:response -- )
   PERSON-TOKENS [: RENEWED-BODY ;] HTTP:JSON! ;

\ The code's code_challenge is the verifier's SHA-256 in unpadded base64url
\ (RFC 7636 4.6), worked out in NOTE.
: PROVEN? ( -- bool )
   VERIFIER FIELD$ 0= if drop false exit then {: verifier:str :}
   NOTE VEC-OF {: v:^ :}
   v SHA256-CTX-BYTES DIGEST-BYTES + CHALLENGE-LEN + VEC:RESIZE-N
   v VEC:SPAN SPAN:$ STR:DATA {: ctx :}
   ctx SHA256-CTX-BYTES + {: digest :}
   ctx verifier digest SHA256-IN
   digest DIGEST-BYTES >str
   v VEC:SPAN SHA256-CTX-BYTES DIGEST-BYTES + SPAN:SKIP BASE64:ENCODE-URL {: n:n :}
   PRESENTED @ s" code_challenge" digest DIGEST-BYTES + n >str MEMBER-IS? ;

\ The form's code may be redeemed (RFC 6749 4.1.3): the issuer's own code for
\ the client, unexpired, for the same redirect URI and proven by the verifier;
\ else the answer says which failed.
: REDEEMABLE? ( HTTP:response -- bool )
   {: answer:HTTP:response :}
   [: drop AUTH-CODE VERIFIED? ;] STEP 0= if answer 400 s" invalid_grant" BAD-CODE REJECT false exit then
   CODE? 0= if answer 400 s" invalid_grant" BAD-CODE REJECT false exit then
   REDIRECT-URI FIELD$ 0= if drop answer 400 s" invalid_request" NO-REDIRECT REJECT false exit then {: r:str :}
   PRESENTED @ s" redirect_uri" r MEMBER-IS? 0= if answer 400 s" invalid_grant" WRONG-REPLY REJECT false exit then
   PROVEN? 0= if answer 400 s" invalid_grant" UNPROVEN REJECT false exit then
   true ;

: REDEEM ( HTTP:response -- )
   {: answer:HTTP:response :}
   answer REDEEMABLE? if answer SIGNED-IN then ;

\ The form's refresh token renewed (RFC 6749 6) when it is the issuer's own
\ for the client, unexpired and no code.
: REFRESH ( HTTP:response -- )
   {: answer:HTTP:response :}
   [: drop REFRESH-TOKEN VERIFIED? ;] STEP 0= if answer 400 s" invalid_grant" BAD-REFRESH REJECT exit then
   CODE? if answer 400 s" invalid_grant" BAD-REFRESH REJECT exit then
   answer RENEW ;

\ Refreshes: REFRESH-COUNT, HOLDING, WAITING and OWED under REFRESH-LOCK.
\ RELEASE-LOCK makes HOLD-REFRESHES and RELEASE-REFRESHES one at a time and
\ RELEASE-REFRESHES returns once every refresh it released is past, so a
\ refresh held later never takes a GO post owed to an earlier one.
variable REFRESH-COUNT              \ refresh grants received
TYPED-VARIABLE HOLDING bool
variable WAITING                    \ held refreshes, each owed a GO post
variable OWED                       \ released refreshes not yet past
TASK:FACILITY REFRESH-LOCK
REFRESH-LOCK TASK:FACILITY-INIT
TASK:FACILITY RELEASE-LOCK
RELEASE-LOCK TASK:FACILITY-INIT
TASK:SEMAPHORE GO
TASK:SEMAPHORE PASSED               \ the last released refresh posts it

: REFRESH-LOCKED ( R [ R -- S ] -- S )
   REFRESH-LOCK TASK:GET [: REFRESH-LOCK TASK:RELEASE ;] finally ;

: RELEASE-LOCKED ( R [ R -- S ] -- S )
   RELEASE-LOCK TASK:GET [: RELEASE-LOCK TASK:RELEASE ;] finally ;

\ Under REFRESH-LOCK: the refresh grant received, counted; true for one that
\ must wait for a GO post.
: MUST-WAIT? ( -- bool )
   1 REFRESH-COUNT +!
   HOLDING @ dup if 1 WAITING +! then ;

\ Under REFRESH-LOCK: the refresh is past the hold, released by GO or not
\ held; the last one released posts PASSED.
: PAST ( bool -- )
   {: released:bool :}
   released 0= if exit then
   -1 OWED +!  OWED @ 0= if PASSED TASK:SIGNAL-SEM then ;

\ A refresh grant is counted, then waits here while refreshes are held.
: REFRESH-TURN ( -- )
   [: MUST-WAIT? ;] REFRESH-LOCKED {: held:bool :}
   held if GO TASK:WAIT-SEM then
   held [: PAST ;] REFRESH-LOCKED ;

\ Under REFRESH-LOCK: the hold ended, and the held refreshes, now owed a GO
\ post each.
: LET-GO ( -- n )
   false HOLDING !
   WAITING @ {: n:n :}
   n OWED !  0 WAITING !  n ;

: RELEASED ( -- )
   [: LET-GO ;] REFRESH-LOCKED {: n:n :}
   n 0 ?do GO TASK:SIGNAL-SEM loop
   n 0<> if PASSED TASK:WAIT-SEM then ;

\ The grant the form asks for, issued or rejected as Entra v2 answers; no
\ audience, or a scope that is not UTF-8 (claims are JSON text), no token
\ (RFC 6749 §5.2). A public client may only refresh. A code names its
\ audience in its own scope.
: GRANT ( HTTP:response -- )
   {: answer:HTTP:response :}
   GRANT-TYPE s" client_credentials" FIELD= {: credentials:bool :}
   GRANT-TYPE s" refresh_token" FIELD= {: refreshing:bool :}
   GRANT-TYPE s" authorization_code" FIELD= {: coding:bool :}
   credentials OBO? or refreshing or coding or 0= if answer 400 s" unsupported_grant_type" UNSUPPORTED REJECT exit then
   refreshing 0= PUBLIC? and if answer 401 s" invalid_client" SECRET-NEEDED REJECT exit then
   coding if answer REDEEM exit then
   AUDIENCE$ {: aud:str :}
   aud STR:LEN 0= SCOPE FIELD$ drop UTF8:VALID? 0= or if answer 400 s" invalid_scope" BAD-SCOPE REJECT exit then
   credentials if CREDENTIALS answer ISSUE exit then
   refreshing if answer REFRESH exit then
   [: drop ASSERTION SIGNED? ;] STEP 0= if answer 400 s" invalid_grant" BAD-ASSERTION REJECT exit then
   CURRENT? 0= if answer 400 s" invalid_grant" EXPIRED REJECT exit then
   WITHHELD? if answer UNCONSENTED exit then
   ON-BEHALF answer ISSUE ;

\ The grant a plain path's client asks for: the code or refresh grant, for any
\ stated client; a scope must be UTF-8, as claims are JSON text.
: PLAIN-GRANT ( HTTP:response -- )
   {: answer:HTTP:response :}
   GRANT-TYPE s" authorization_code" FIELD= if
      answer REDEEMABLE? if answer CODE-ISSUED then exit
   then
   GRANT-TYPE s" refresh_token" FIELD= 0= if answer 400 s" unsupported_grant_type" UNSUPPORTED REJECT exit then
   SCOPE FIELD$ drop UTF8:VALID? 0= if answer 400 s" invalid_scope" BAD-SCOPE REJECT exit then
   answer REFRESH ;

\ The form's client is stated with the secret it sent, a public client's
\ empty when it sent none; else the answer says which cause failed.
: CLIENT? ( HTTP:response -- bool )
   {: answer:HTTP:response :}
   CLIENT-ID FIELD$ 0= if drop answer 400 s" invalid_request" NO-CLIENT REJECT false exit then {: id:str :}
   id KNOWN? 0= if answer 400 s" unauthorized_client" UNKNOWN-APP REJECT false exit then
   CLIENT-SECRET FIELD$ drop {: secret:str :}
   id secret INDEX 0< 0= if true exit then
   secret STR:LEN 0= if answer 401 s" invalid_client" SECRET-NEEDED REJECT false exit then
   id CONFIDENTIAL? 0= if answer 401 s" invalid_client" PUBLIC-SECRET REJECT false exit then
   answer 401 s" invalid_client" WRONG-SECRET REJECT false ;

\ The request is a form from a stated client, a refresh grant's turn taken;
\ else the answer says which failed.
: ASKED? ( HTTP:request HTTP:response -- bool )
   {: asked:HTTP:request answer:HTTP:response :}
   asked FORM-TYPE? 0= if answer 400 s" invalid_request" UNFORMATTED REJECT false exit then
   asked HTTP:BODY$ FORM! 0= if answer 400 s" invalid_request" REPEATED REJECT false exit then
   answer CLIENT? 0= if false exit then
   GRANT-TYPE s" refresh_token" FIELD= if REFRESH-TURN then
   true ;

: TOKEN-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   false PLAIN !
   asked answer ASKED? if answer GRANT then ;

: PLAIN-TOKEN-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   true PLAIN !
   asked answer ASKED? if answer PLAIN-GRANT then ;

: MINT-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:BODY$ TOKEN VEC-OF MINT {: t:str :}
   answer s" Content-Type" s" text/plain" HTTP:HEADER!
   answer t HTTP:BODY! ;

\ An http or https URL with a host, of printable ASCII without a fragment, so
\ a Location header carries it as it is.
: REDIRECT? ( str -- bool )
   {: u:str :}
   u STR:LEN 0 ?do
      u STR:DATA i + c@ {: c:n :}
      c $21 < c $7E > or c [char] # = or if false unloop exit then
   loop
   false [: drop u URI:ORIGIN drop drop drop true ;] catch {: ok code:n :}
   code 0= if ok exit then
   code E-URI-HTTP = code E-URI-HOST = or if false exit then
   code throw ;

: URL-BYTE? ( n -- bool )
   {: c:n :}
   c [char] A >= c [char] Z <= and
   c [char] a >= c [char] z <= and or
   c [char] 0 >= c [char] 9 <= and or
   c [char] - = or c [char] _ = or ;

\ An S256 challenge: a digest in unpadded base64url.
: CHALLENGE? ( str -- bool )
   {: s:str :}
   s STR:LEN CHALLENGE-LEN <> if false exit then
   s STR:LEN 0 ?do s STR:DATA i + c@ URL-BYTE? 0= if false unloop exit then loop
   true ;

\ The field is present, not empty and UTF-8, as claims text needs.
: TEXT? ( n -- bool )
   FIELD$ 0= if drop false exit then {: s:str :}
   s STR:LEN 0<> s UTF8:VALID? and ;

\ The field is absent or UTF-8.
: TEXT-OR-NONE? ( n -- bool ) FIELD$ 0= if drop true exit then UTF8:VALID? ;

\ The error a query with a good client and redirect URI is sent back with,
\ else false (RFC 6749 4.1.2.1); a plain path asks for no openid scope or
\ nonce, and one sent goes into the code's claims, so must be UTF-8.
: FAULT ( -- str bool )
   RESPONSE-TYPE FIELD$ 0= if drop s" invalid_request" true exit then
   s" code" STR:= 0= if s" unsupported_response_type" true exit then
   SCOPE TEXT? 0= if s" invalid_request" true exit then
   PLAIN @ 0= if
      SCOPE FIELD$ drop s" openid" LISTS? 0= if s" invalid_request" true exit then
      NONCE TEXT? 0= if s" invalid_request" true exit then
   then
   CLIENT-STATE FIELD$ drop STR:LEN 0= if s" invalid_request" true exit then
   NONCE TEXT-OR-NONE? 0= if s" invalid_request" true exit then
   CHALLENGE FIELD$ drop CHALLENGE? 0= if s" invalid_request" true exit then
   CHALLENGE-METHOD s" S256" FIELD= 0= if s" invalid_request" true exit then
   LOGIN-HINT TEXT-OR-NONE? 0= if s" invalid_request" true exit then
   s" " false ;

\ The person signed in: the login hint, else a fixed oid.
: OID$ ( -- str )
   LOGIN-HINT FIELD$ {: h:str there:bool :}
   there h STR:LEN 0<> and if h exit then
   s" test-person" ;

\ NOTE as the redirect URI and the separator its query takes next.
: LOCATION ( -- )
   NOTE VEC-OF {: v:^ :}
   REDIRECT-URI FIELD$ drop {: r:str :}
   v 0 VEC:RESIZE
   r v VEC:APPEND
   r 0 [char] ? FIND r STR:LEN < if [char] & else [char] ? then >U8 v VEC:PUSH c! ;

\ name=value appended to NOTE, the value query-encoded; neither lies in NOTE.
: PARAM+ ( str str -- )
   {: k:str w:str :}
   NOTE VEC-OF {: v:^ :}
   k v VEC:APPEND
   [char] = v VEC:PUSH c!
   w v URI:QUERY-ENCODE ;

\ The request's state appended after `&`, when it has one.
: STATE+ ( -- )
   CLIENT-STATE FIELD$ 0= if drop exit then {: st:str :}
   [char] & NOTE VEC-OF VEC:PUSH c!
   s" state" st PARAM+ ;

: REDIRECT ( HTTP:response -- )
   {: answer:HTTP:response :}
   answer 302 HTTP:STATUS!
   answer s" Location" NOTE VEC-OF VEC$ HTTP:HEADER! ;

: SENT-BACK ( HTTP:response str -- )
   {: answer:HTTP:response why:str :}
   LOCATION s" error" why PARAM+ STATE+ answer REDIRECT ;

\ The code's claims: what redeeming it checks and what its answer carries.
: CODE-CLAIMS ( -- )
   WRITER CLAIMS JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" aud" CLIENT-ID FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" use" s" code" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" redirect_uri" REDIRECT-URI FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" code_challenge" CHALLENGE FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" nonce" NONCE FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" scope" SCOPE FIELD$ drop JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" oid" OID$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" name" s" Test Person" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" tid" TENANT$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" exp" epoch-seconds CODE-S + JSON:WRITE-FIELD-INT
   CLAIMS-CLOSE ;

\ The person signed in, sent back with a code minted into TOKEN.
: AUTHORIZED ( HTTP:response -- )
   {: answer:HTTP:response :}
   CODE-CLAIMS TOKEN MINTED
   LOCATION s" code" TOKEN VEC-OF VEC$ PARAM+ STATE+ answer REDIRECT ;

\ A sign-in request (RFC 6749 4.1.1; at /authorize, OpenID Connect Core
\ 3.1.2.1 too): an unknown client, a public one at /authorize, a bad or
\ missing redirect URI, or a field given twice is answered here; any other
\ fault is sent back to the redirect URI.
: SIGN-IN-ASKED ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:QUERY$ FORM! 0= if answer 400 s" invalid_request" REPEATED REJECT exit then
   CLIENT-ID FIELD$ 0= if drop answer 400 s" invalid_request" NO-CLIENT REJECT exit then
   PLAIN @ if KNOWN? else CONFIDENTIAL? then 0= if answer 400 s" unauthorized_client" UNKNOWN-APP REJECT exit then
   REDIRECT-URI FIELD$ 0= if drop answer 400 s" invalid_request" NO-REPLY REJECT exit then
   REDIRECT? 0= if answer 400 s" invalid_request" WRONG-REPLY REJECT exit then
   FAULT {: why:str bad:bool :}
   bad if answer why SENT-BACK exit then
   LOGIN-HINT s" denied" FIELD= if answer s" access_denied" SENT-BACK exit then
   answer AUTHORIZED ;

: AUTHORIZE-ROUTE ( HTTP:request HTTP:response -- ) false PLAIN ! SIGN-IN-ASKED ;
: PLAIN-AUTHORIZE-ROUTE ( HTTP:request HTTP:response -- ) true PLAIN ! SIGN-IN-ASKED ;

: DISCOVERY-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" issuer" s" " URL$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" authorization_endpoint" s" /authorize" URL$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" jwks_uri" s" /keys" URL$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" token_endpoint" s" /token" URL$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

: KEYS-BODY ( ^JSON:writer -- ^JSON:writer )
   KID$ JWS-FIXTURE:MODULUS$ JWS-FIXTURE:EXPONENT$ JWS:KEY-SET ;

\ The client, resource and oid copied as a withheld consent, an empty oid
\ covering every person.
: HOLD ( str str str -- )
   {: id:str res:str oid:str :}
   HELD-COUNT @ {: k:n :}
   k 0= if NEW-VEC HELD ! then
   k 1+ HELD-AT-RESERVE
   k 1+ HELD-ID-LEN-RESERVE
   k 1+ HELD-RES-LEN-RESERVE
   k 1+ HELD-OID-LEN-RESERVE
   HELD @ VEC:COUNT k HELD-AT !
   id STR:LEN k HELD-ID-LEN !
   res STR:LEN k HELD-RES-LEN !
   oid STR:LEN k HELD-OID-LEN !
   id HELD @ VEC:APPEND
   res HELD @ VEC:APPEND
   oid HELD @ VEC:APPEND
   k 1+ HELD-COUNT ! ;

public

\ Registers the issuer's routes on the HTTP server being set up.
: ROUTES ( -- )
   GO TASK:SEMAPHORE-DESTROY 0 GO TASK:SEMAPHORE-INIT
   PASSED TASK:SEMAPHORE-DESTROY 0 PASSED TASK:SEMAPHORE-INIT
   s" GET" s" /.well-known/openid-configuration" [: nip [: DISCOVERY-BODY ;] HTTP:JSON! ;] HTTP:ROUTE
   s" GET" s" /keys" [: nip [: KEYS-BODY ;] HTTP:JSON! ;] HTTP:ROUTE
   s" GET" s" /authorize" [: AUTHORIZE-ROUTE ;] HTTP:ROUTE
   s" POST" s" /token" [: TOKEN-ROUTE ;] HTTP:ROUTE
   s" GET" s" /oauth2/authorize" [: PLAIN-AUTHORIZE-ROUTE ;] HTTP:ROUTE
   s" POST" s" /oauth2/token" [: PLAIN-TOKEN-ROUTE ;] HTTP:ROUTE
   s" POST" s" /mint" [: MINT-ROUTE ;] HTTP:ROUTE ;

\ The seconds each token minted from then on lives, its exp and expires_in.
: LIFE! ( n -- ) LIFE-S ! ;

\ True makes each ID token minted from then on carry a signature the fixture
\ key did not make; false signs them again.
: FORGED! ( bool -- ) FORGING ! ;

\ The refresh grants from stated clients received at /token and
\ /oauth2/token since load; a held one counts when it arrives.
: REFRESHES ( -- n ) [: REFRESH-COUNT @ ;] REFRESH-LOCKED ;

\ From then on each refresh grant waits before it answers, until
\ RELEASE-REFRESHES; ROUTES first.
: HOLD-REFRESHES ( -- ) [: [: true HOLDING ! ;] REFRESH-LOCKED ;] RELEASE-LOCKED ;

\ Lets every held refresh grant answer and stops holding; returns once each
\ is past the hold.
: RELEASE-REFRESHES ( -- ) [: RELEASED ;] RELEASE-LOCKED ;

\ A client id, secret and App ID URI the token paths accept, copied; an empty
\ secret states a public client, which presents none and at /token may only
\ refresh, and an empty URI states none. E-HTTP-STATE while HTTP serves.
: CLIENT+ ( str str str -- )
   {: id:str secret:str uri:str :}
   s" TEST-ISSUER:CLIENT+" NOT-RUNNING
   CLIENT-COUNT @ {: k:n :}
   k 0= if NEW-VEC CLIENTS ! then
   k 1+ CLIENT-AT-RESERVE
   k 1+ ID-LEN-RESERVE
   k 1+ SECRET-LEN-RESERVE
   k 1+ URI-LEN-RESERVE
   CLIENTS @ VEC:COUNT k CLIENT-AT !
   id STR:LEN k ID-LEN !
   secret STR:LEN k SECRET-LEN !
   uri STR:LEN k URI-LEN !
   id CLIENTS @ VEC:APPEND
   secret CLIENTS @ VEC:APPEND
   uri CLIENTS @ VEC:APPEND
   k 1+ CLIENT-COUNT ! ;

\ A client id and a resource, an App ID URI or client id as a scope names it,
\ copied: from then on the client's On-Behalf-Of requests for the resource
\ are rejected for every person, as Entra rejects them when no one has
\ consented. E-HTTP-STATE while HTTP serves.
: WITHHOLD-CONSENT ( str str -- )
   s" TEST-ISSUER:WITHHOLD-CONSENT" NOT-RUNNING  s" " HOLD ;

\ A client id, a resource as WITHHOLD-CONSENT takes it and a person's oid,
\ copied: from then on the client's On-Behalf-Of requests for the resource
\ are rejected for that person only, whose assertion carries the oid, as
\ Entra rejects them when that person has not consented. An empty oid is
\ every person. E-HTTP-STATE while HTTP serves.
: WITHHOLD-FOR ( str str str -- )
   s" TEST-ISSUER:WITHHOLD-FOR" NOT-RUNNING  HOLD ;

;package
