\ test-issuer-test.f - TEST-ISSUER over a real loopback port: discovery, the key
\ set, client credentials verified against the served key, invalid_client for a
\ wrong or missing secret, for a public client asking for client credentials or
\ On-Behalf-Of and for one sending a secret, unauthorized_client for an unknown
\ client, unsupported_grant_type, invalid_request for a repeated field, a wrong
\ media type and a missing client_id, invalid_scope, On-Behalf-Of with a minted
\ assertion and its invalid_grant rejections, the AADSTS code for a confidential
\ client's wrong or missing secret, a public client's secret, an unknown or
\ missing client_id, a sign-in without client_id, a bad scope, an expired
\ assertion, withheld consent and a code without redirect_uri, Entra's members
\ in Entra's order, consent_required for a resource WITHHOLD-CONSENT names by
\ App ID URI and for one WITHHOLD-FOR names to its person only, a sign-in redirected with a code that redeems for an ID token with
\ the nonce and an access token naming the person, its refresh token refreshed
\ for another naming the person, invalid_request for a code without
\ redirect_uri, invalid_grant for a wrong verifier, another redirect URI and the
\ code as a refresh token, a declined sign-in sent back as access_denied, /mint
\ against MINT, and tools/test-issuer.f as a child process, its --withhold
\ consents for every person and for one.
\ The plain server: a public client's sign-in at /oauth2/authorize redeemed at
\ /oauth2/token without an ID token, a refresh there answering a new refresh
\ token REFRESHES counts, one held by HOLD-REFRESHES answering only after
\ RELEASE-REFRESHES, and /authorize still sending back one without openid.
\ BEARER's client against it: TOKEN before CLIENT!, a second ask on one task
\ opening no connection, for each grant admitted by ADMIT? with the caller's
\ claims, a 400 and a 401 rejection, the 400 leaving no byte of the longer
\ answer before it past the vector's count; REFRESH from a
\ public client admitted with the refresh token's oid, again with the new
\ refresh token it answered, an expired and a foreign refresh token rejected
\ with invalid_grant; REDEEM of a sign-in's code in a request to the issuer's
\ server answering the person's access token, a refresh token and expires_in,
\ a wrong nonce E-RESPONSE logged naming the check and a wrong verifier
\ E-REJECTED, an ID token FORGED! signs E-RESPONSE logged naming the check,
\ an ID token longer than a request head redeemed, and CLAIM$ false after
\ REDEEM on the task ADMIT? admitted; a closed port,
\ and on /token-fault the form's exact bytes, the answer's lifetime as a
\ number and as a digit string, and the answers TOKEN rejects: a 503, a 429
\ and a 302, a 2xx that is not JSON, one without access_token, one whose
\ access_token is not a string, one without expires_in, one naming a scope
\ logged at info and one naming none not logged, one whose expires_in
\ is a string not all digits, one whose expires_in is 0, and a 200 and a 503
\ past TOKEN-CAP, each leaving only zero bytes in the vector's storage;
\ REFRESH's form from a confidential and a public client, an answer without
\ refresh_token, an escaped refresh token decoded after an escaped token,
\ and a refresh_token that is not a string, E-RESPONSE logged for REFRESH
\ and ignored by TOKEN. CURRENT on /token-count: a token kept per
\ scope, asked again when it lasts LEEWAY-S or less, asked once for four tasks
\ at once, a failed ask's code thrown to the tasks waiting on it, and asked
\ again after a failed ask and after CLIENT!. CURRENT for a person: asked
\ once for ten calls with one assertion and scope, again for another scope
\ or assertion and after a failed ask, an idle person's stale token freed at
\ another person's first call, never one a call holds, and a lasting one kept.
\ IDENTITY-TOKEN on the IMDS route, which answers 400 unless the request
\ has Metadata: true, the api-version and the case's resource as sent:
\ a token appended after the vector's bytes and kept across CLIENT!, asked
\ again when it lasts LEEWAY-S or less, asked once for four tasks at once,
\ and a 404, a 410 and a 410 past TOKEN-CAP as E-UNAVAILABLE, a 400 as
\ E-REJECTED. USER-IDENTITY-TOKEN on the IMDS route: E-OPERAND for an empty
\ client id with no ask, asked once with the client id as client_id, and
\ asked again for a second client id and by IDENTITY-TOKEN, with no
\ client_id, a kept token never handed out for another identity.
\ Run: bin/hb --load src/lib/net/test-issuer-test.f

require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/string.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/base64.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/date.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/test/stderr.f
require src/lib/memory.f
require src/lib/json.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/engine-candidate.f
require src/lib/crypto/evp.f
require src/lib/crypto/jws-fixture.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/test-issuer.f
require src/lib/net/bearer.f
require src/lib/net/test-bearer.f
require src/lib/json/read.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/adt/result.f
require src/lib/uuid.f

\ White-box reads no public word answers, defined into TEST-ISSUER-TEST so
\ HTTP's and BEARER's public surfaces gain nothing.
package HTTP
: TEST-ISSUER-TEST:ACCEPTED ( -- n ) ACCEPTED-COUNT atomic@ ;
;package
package BEARER
: TEST-ISSUER-TEST:PERSONS ( -- n )
   0 NEWEST @ begin MATCH nullable
      none OF exit ENDOF
      some OF
         dup ENTRY-DIGEST$ STR:LEN 0<> if swap 1+ swap then
         ENTRY-NEXT @
      ENDOF
   ;MATCH again ;
: TEST-ISSUER-TEST:PERSON-ENTRIES ( -- n )
   [: TEST-ISSUER-TEST:PERSONS ;] LISTED ;
;package

package TEST-ISSUER-TEST
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
600 constant LIFE-S                 \ how far past now an assertion's exp lies
3600 constant ISSUED-S              \ an issued token's lifetime

TYPED-VARIABLE CFG HTTP:config

: SERVE-ON ( n -- )
   {: port:n :}
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

$2000 constant CAP
TYPED-VARIABLE BODY ^VEC:vector<u8>
TYPED-VARIABLE HEADS ^VEC:vector<u8>
: BUF ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
TYPED-VARIABLE CODE-BUF ^VEC:vector<u8>   BUF CODE-BUF !
TYPED-VARIABLE FORM ^VEC:vector<u8>       BUF FORM !
TYPED-VARIABLE TOKEN ^VEC:vector<u8>      BUF TOKEN !
TYPED-VARIABLE CLAIMS ^VEC:vector<u8>     BUF CLAIMS !
TYPED-VARIABLE HEAD ^VEC:vector<u8>       BUF HEAD !
TYPED-VARIABLE SIGNATURE ^VEC:vector<u8>  BUF SIGNATURE !
TYPED-VARIABLE MODULUS ^VEC:vector<u8>    BUF MODULUS !
TYPED-VARIABLE EXPONENT ^VEC:vector<u8>   BUF EXPONENT !
TYPED-VARIABLE KID ^VEC:vector<u8>        BUF KID !
TYPED-VARIABLE ASSERTION ^VEC:vector<u8>  BUF ASSERTION !
$100 BUFFER: LINE
variable LINE-U
variable CHILD-OUT                  \ the read end of the child's stdout, an fd number

TYPED-VARIABLE READER JSON:cursor
TYPED-VARIABLE MINTED ^VEC:vector<u8>
: MAKE-MINTED ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW MINTED ! ;
MAKE-MINTED

TYPED-VARIABLE ISSUER-URL ^VEC:vector<u8>  BUF ISSUER-URL !
TYPED-VARIABLE KEYS-URL ^VEC:vector<u8>    BUF KEYS-URL !
TYPED-VARIABLE ENDPOINT ^VEC:vector<u8>    BUF ENDPOINT !
TYPED-VARIABLE FAULT-URL ^VEC:vector<u8>   BUF FAULT-URL !
TYPED-VARIABLE COUNT-URL ^VEC:vector<u8>   BUF COUNT-URL !
variable PORT-KEPT                  \ the server's port, across its restart and stop
TYPED-VARIABLE AUTH ^VEC:vector<u8>        BUF AUTH !
TYPED-VARIABLE GOT-VEC ^VEC:vector<u8>
: GOT ( -- ^VEC:vector<u8> ) GOT-VEC @ ;
: GOT-NEW ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW GOT-VEC ! ;
GOT-NEW

\ Whether GOT's storage past its count holds only zero bytes. ENSURE to the
\ capacity moves nothing, and GOT keeps its count.
: GOT-ZEROED? ( -- bool )
   GOT {: v:^ :}
   v VEC:COUNT {: len:n :}
   v v VEC:CAP VEC:ENSURE-N
   v VEC:SPAN len SPAN:SKIP SPAN:$ {: s:str :}
   true s STR:LEN 0 ?do s STR:DATA i + c@ 0<> if drop false then loop
   v len VEC:RESIZE-N ;

\ /token-fault's answers, by FAULT-MODE.
0 constant ECHO                     \ keeps the form in POSTED and answers a token
1 constant BUSY
2 constant NOT-JSON
3 constant OVERSIZED
4 constant NOT-STRING
5 constant NO-LIFETIME
6 constant LIFETIME-STRING
7 constant LIFETIME-ZERO
8 constant LIMITED
9 constant NO-TOKEN
10 constant MOVED
11 constant BUSY-OVERSIZED
12 constant RENEWED                 \ an escaped token and an escaped refresh token
13 constant RENEWAL-NUMBER          \ a refresh_token that is a number
14 constant REPEATED                \ access_token named twice
15 constant LIFETIME-NOT-DIGITS
16 constant SCOPED                  \ a token answer naming the scope granted
91 constant PERSON-REFLECTED
variable FAULT-MODE
TYPED-VARIABLE POSTED ^VEC:vector<u8>  BUF POSTED !
$10001 constant PAST-CAP            \ one byte past BEARER's TOKEN-CAP
TYPED-VARIABLE OVERSIZE ^VEC:vector<u8>

: BODY$ ( -- str ) BODY @ VEC:BYTES ;
: TOKEN$ ( -- str ) TOKEN @ VEC:BYTES ;
: CLAIMS$ ( -- str ) CLAIMS @ VEC:BYTES ;
: ASSERTION$ ( -- str ) ASSERTION @ VEC:BYTES ;

\ The buffer's bytes replaced by the text.
: COPY ( str ^VEC:vector<u8> -- ) dup 0 VEC:RESIZE VEC:APPEND ;


\ A string member of an object text as sent, empty when absent.
: MEMBER$ ( str str -- str )
   {: t:str k:str :}
   READER t JSON:READ-INIT JSON:READ-NEXT drop
   k JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" " exit then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" " exit then
   JSON:READ-SPAN$ {: s:str :} JSON:READ-CLOSE s ;

\ An integer member of an object text, -1 when absent.
: MEMBER-INT ( str str -- n )
   {: t:str k:str :}
   READER t JSON:READ-INIT JSON:READ-NEXT drop
   k JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE -1 exit then
   JSON:READ-TOKEN JSON:T-INT <> if JSON:READ-CLOSE -1 exit then
   JSON:READ-INT {: v:n :} JSON:READ-CLOSE v ;

\ A string member of the body's first key, as sent.
: KEY$ ( str -- str )
   {: k:str :}
   READER BODY$ JSON:READ-INIT JSON:READ-NEXT drop
   s" keys" JSON:READ-FIND-KEY drop JSON:READ-NEXT drop
   k JSON:READ-FIND-KEY drop JSON:READ-SPAN$ {: s:str :} JSON:READ-CLOSE s ;


: OK ( CURL:status -- )
   MATCH CURL:status
      ok OF true ENDOF
      failed OF drop false ENDOF
   ;MATCH TTRUE ;

: URL ( str -- str )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND SB$ ;

: OPEN-AT ( str -- CURL:handle )
   {: url:str :}
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH {: h:CURL:handle :}
   h url CURL:URL! OK h ;

: OPEN ( str -- CURL:handle ) URL OPEN-AT ;

\ The response's status and its body in BODY; -1 for a body past CAP, -2 for
\ a failed transfer.
: FINISH ( CURL:handle -- n )
   {: h:CURL:handle :}
   BODY @ 0 VEC:RESIZE
   h CAP >LEN BODY @ CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH
   h CURL:CLEANUP ;

: GET ( str -- n ) OPEN FINISH ;

variable POSTED-AT                  \ the epoch second before POST's last request

\ The body posted to the URL with the media type; the body is copied by
\ libcurl.
: POST-AT ( str str str -- n )
   {: url:str type:str b:str :}
   url OPEN-AT {: h:CURL:handle :}
   h type CURL:HEADER+ OK
   h b CURL:BODY! OK
   epoch-seconds POSTED-AT !
   h FINISH ;

: POST ( str str str -- n )
   {: path:str type:str b:str :}
   path URL type b POST-AT ;

: FORM-TYPE ( -- str ) s" Content-Type: application/x-www-form-urlencoded" ;

: FORM-RESET ( -- ) FORM @ 0 VEC:RESIZE ;
: FORM+ ( str -- ) FORM @ VEC:APPEND ;
: FORM$ ( -- str ) FORM @ VEC:BYTES ;
: ASK ( -- n ) s" /token" FORM-TYPE FORM$ POST ;

\ The client's credentials, its secret percent-encoded.
: APP ( -- ) FORM-RESET s" client_id=app&client_secret=s3cr%26t%2B1" FORM+ ;
: CREDENTIALS ( -- ) APP s" &grant_type=client_credentials&scope=api%3A%2F%2Fup%2F.default" FORM+ ;

\ An On-Behalf-Of grant carrying the assertion, appended to the form.
: OBO-FORM ( -- )
   s" &grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer" FORM+
   s" &requested_token_use=on_behalf_of&assertion=" FORM+
   ASSERTION$ FORM+ ;

\ An On-Behalf-Of request carrying the assertion, without a scope.
: UNSCOPED ( -- ) APP OBO-FORM ;

: ON-BEHALF ( -- ) UNSCOPED s" &scope=api%3A%2F%2Fdown%2F.default" FORM+ ;

\ The body is an error answer with the code.
: REJECTED ( n n str -- )
   {: status:n want:n code:str :}
   BODY$ s" error" MEMBER$ code T$=
   status want T= ;

\ The error answer's error_codes as sent, empty when it has no such array.
: CODES$ ( -- str )
   READER BODY$ JSON:READ-INIT JSON:READ-NEXT drop
   s" error_codes" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" " exit then
   JSON:READ-TOKEN JSON:T-ARR <> if JSON:READ-CLOSE s" " exit then
   JSON:READ-VALUE-SPAN$ {: s:str :} JSON:READ-CLOSE s ;

\ The error answer's description, as sent, starts with the AADSTS code its
\ error_codes lists and ends in the trace id, correlation id and timestamp it
\ carries; the timestamp has a space where RFC 3339 has a T.
: SHAPED ( -- )
   BODY$ s" error_description" MEMBER$ {: d:str :}
   CODES$ {: codes:str :}
   codes s" [" STR:STARTS-WITH? dup TTRUE 0= if exit then
   SB-RESET s" AADSTS" SB-APPEND
   codes STR:DATA 1+ codes STR:LEN 2 - >str SB-APPEND s" : " SB-APPEND
   d SB$ STR:STARTS-WITH? TTRUE
   BODY$ s" trace_id" MEMBER$ {: trace:str :}
   BODY$ s" correlation_id" MEMBER$ {: corr:str :}
   BODY$ s" timestamp" MEMBER$ {: at:str :}
   trace UUID:LOWER? TTRUE  corr UUID:LOWER? TTRUE
   at STR:LEN DATE:TIME-LEN T=
   at STR:DATA 10 + c@ $20 T=
   SB-RESET S\" \\r\\nTrace ID: " SB-APPEND trace SB-APPEND
   S\" \\r\\nCorrelation ID: " SB-APPEND corr SB-APPEND
   S\" \\r\\nTimestamp: " SB-APPEND at SB-APPEND
   d SB$ STR:ENDS-WITH? TTRUE ;

\ "name":"value", the body's string member, appended to FORM.
: COPIED+ ( str -- )
   {: k:str :}
   S\" \"" FORM+ k FORM+ S\" \":\"" FORM+
   BODY$ k MEMBER$ FORM+ S\" \"" FORM+ ;

\ The body is Entra's members in Entra's order, rebuilt from the values it
\ carries, the suberror last when it is not empty.
: ORDERED ( str -- )
   {: sub:str :}
   FORM-RESET s" {" FORM+ s" error" COPIED+
   s" ," FORM+ s" error_description" COPIED+
   S\" ,\"error_codes\":" FORM+ CODES$ FORM+
   s" ," FORM+ s" timestamp" COPIED+
   s" ," FORM+ s" trace_id" COPIED+
   s" ," FORM+ s" correlation_id" COPIED+
   sub STR:LEN 0<> if
      S\" ,\"suberror\":\"" FORM+ sub FORM+ S\" \"" FORM+
   then
   s" }" FORM+ BODY$ FORM$ T$= ;


\ The index of the first dot at or after from, else the text's length.
: DOT ( str n -- n )
   {: s:str from:n :}
   s STR:LEN from ?do s STR:DATA i + c@ [char] . = if i unloop exit then loop s STR:LEN ;

\ The buffer's bytes replaced by the base64url text decoded, which is shorter
\ than the text.
: DECODED ( str ^VEC:vector<u8> -- )
   {: t:str v:^ :}
   v 0 VEC:RESIZE
   t v t STR:LEN VEC:EXTEND-N BASE64:DECODE-URL {: n:n :}
   v n VEC:RESIZE-N ;

\ The answer's token under the name copied; its header, claims and signature
\ decoded.
: ISSUED-AS ( str -- )
   BODY$ swap MEMBER$ TOKEN @ COPY
   TOKEN$ {: t:str :}
   t 0 DOT {: d1:n :}
   t d1 1+ DOT {: d2:n :}
   t STR:DATA d1 >str HEAD @ DECODED
   t STR:DATA d1 + 1+ d2 d1 - 1- >str CLAIMS @ DECODED
   t STR:DATA d2 + 1+ t STR:LEN d2 - 1- >str SIGNATURE @ DECODED ;

: ISSUED ( -- ) s" access_token" ISSUED-AS ;

\ The issued token verifies against the key /keys served.
: VERIFIES ( -- )
   TOKEN$ {: t:str :}
   t 0 DOT {: d1:n :}
   t d1 1+ DOT {: d2:n :}
   MODULUS @ VEC:BYTES EXPONENT @ VEC:BYTES t STR:DATA d2 >str
   SIGNATURE @ VEC:BYTES CRYPTO:RS256-VERIFY? TTRUE
   HEAD @ VEC:BYTES s" kid" MEMBER$ KID @ VEC:BYTES T$= ;

\ The answer is a 200 bearer token; the claims every issued token carries.
: ANSWERED ( n str -- )
   {: status:n aud:str :}
   status 200 T=
   BODY$ s" token_type" MEMBER$ s" Bearer" T$=
   BODY$ s" expires_in" MEMBER-INT ISSUED-S T=
   ISSUED VERIFIES
   CLAIMS$ s" iss" MEMBER$ s" " URL T$=
   CLAIMS$ s" aud" MEMBER$ aud T$=
   CLAIMS$ s" azp" MEMBER$ s" app" T$=
   CLAIMS$ s" iat" MEMBER-INT {: iat:n :}
   iat POSTED-AT @ >= TTRUE
   iat epoch-seconds <= TTRUE
   CLAIMS$ s" nbf" MEMBER-INT iat T=
   CLAIMS$ s" exp" MEMBER-INT iat ISSUED-S + T= ;

\ An assertion for the client and the person's oid, minted into ASSERTION.
: ASSERT-FOR ( str str n -- )
   {: aud:str oid:str exp:n :}
   SB-RESET S\" {\"aud\":\"" SB-APPEND aud SB-APPEND S\" \",\"exp\":" SB-APPEND
   exp FMT:SB-INT S\" ,\"oid\":\"" SB-APPEND oid SB-APPEND
   S\" \",\"tid\":\"tenant-1\"}" SB-APPEND
   SB$ MINTED @ TEST-ISSUER:MINT ASSERTION @ COPY ;

: ASSERT ( str n -- ) {: aud:str exp:n :} aud s" user-1" exp ASSERT-FOR ;

: LATER ( -- n ) epoch-seconds LIFE-S + ;

\ One signature byte changed, away from the last character's padding bits.
: FLIP ( -- )
   ASSERTION @ dup VEC:COUNT 10 - VEC:AT {: at:^ :}
   at c@ [char] A = if [char] B else [char] A then >U8 at c! ;


: DISCOVERY ( -- )
   s" discovery names the issuer, its key set and its endpoints" T-LABEL
   s" /.well-known/openid-configuration" GET 200 T=
   BODY$ s" issuer" MEMBER$ s" " URL T$=
   BODY$ s" authorization_endpoint" MEMBER$ s" /authorize" URL T$=
   BODY$ s" jwks_uri" MEMBER$ s" /keys" URL T$=
   BODY$ s" token_endpoint" MEMBER$ s" /token" URL T$= ;

\ The served key is kept for VERIFIES.
: KEYS ( -- )
   s" /keys holds the fixture's n and e under its kid" T-LABEL
   s" /keys" GET 200 T=
   s" n" KEY$ JWS-FIXTURE:MODULUS$ T$=
   s" e" KEY$ JWS-FIXTURE:EXPONENT$ T$=
   s" kid" KEY$ KID @ COPY
   s" n" KEY$ MODULUS @ DECODED
   s" e" KEY$ EXPONENT @ DECODED ;

: CLIENT-CREDENTIALS ( -- )
   s" client credentials issue a token signed with the served key" T-LABEL
   CREDENTIALS ASK s" app" ANSWERED
   CLAIMS$ s" oid" MEMBER$ s" app" T$=
   CLAIMS$ s" tid" MEMBER$ s" test-tenant" T$=
   s" a form media type in capitals with a charset is accepted" T-LABEL
   CREDENTIALS
   s" /token" s" Content-Type: Application/X-WWW-Form-URLEncoded ; charset=UTF-8" FORM$ POST
   s" app" ANSWERED ;

: CLIENTS ( -- )
   s" a wrong secret is invalid_client" T-LABEL
   FORM-RESET s" client_id=app&client_secret=s3cr&grant_type=client_credentials" FORM+
   ASK 401 s" invalid_client" REJECTED CODES$ s" [7000215]" T$=
   s" an unknown client is unauthorized_client" T-LABEL
   FORM-RESET s" client_id=other&client_secret=s3cr%26t%2B1&grant_type=client_credentials" FORM+
   ASK 400 s" unauthorized_client" REJECTED CODES$ s" [700016]" T$=
   s" a form without client_id is invalid_request" T-LABEL
   FORM-RESET s" client_secret=s3cr%26t%2B1&grant_type=client_credentials" FORM+
   ASK 400 s" invalid_request" REJECTED CODES$ s" [900144]" T$=
   s" a form's + is a space" T-LABEL
   FORM-RESET s" client_id=app&client_secret=s3cr%26t+1&grant_type=client_credentials" FORM+
   ASK 401 s" invalid_client" REJECTED CODES$ s" [7000215]" T$=
   s" a confidential client that leaves out its secret is invalid_client" T-LABEL
   FORM-RESET s" client_id=app&grant_type=client_credentials&scope=api%3A%2F%2Fup%2F.default" FORM+
   ASK 401 s" invalid_client" REJECTED CODES$ s" [7000218]" T$=
   s" a public client asking for client credentials is invalid_client" T-LABEL
   FORM-RESET s" client_id=cli&grant_type=client_credentials&scope=api%3A%2F%2Fup%2F.default" FORM+
   ASK 401 s" invalid_client" REJECTED
   s" a public client that sends a secret is invalid_client" T-LABEL
   FORM-RESET s" client_id=cli&client_secret=x&grant_type=client_credentials&scope=api%3A%2F%2Fup%2F.default" FORM+
   ASK 401 s" invalid_client" REJECTED CODES$ s" [700025]" T$= ;

\ The status and body are the scope rejection's.
: SCOPE-REJECTED ( n -- )
   400 s" invalid_scope" REJECTED CODES$ s" [70011]" T$= ;

: REQUESTS ( -- )
   s" an unknown grant is unsupported_grant_type" T-LABEL
   APP s" &grant_type=password" FORM+
   ASK 400 s" unsupported_grant_type" REJECTED
   s" a field given twice is invalid_request" T-LABEL
   CREDENTIALS s" &client_id=app" FORM+
   ASK 400 s" invalid_request" REJECTED
   s" a body that is not a form is invalid_request" T-LABEL
   CREDENTIALS s" /token" s" Content-Type: text/plain" FORM$ POST
   400 s" invalid_request" REJECTED
   s" a scope that names no audience is invalid_scope" T-LABEL
   APP s" &grant_type=client_credentials" FORM+
   ASK SCOPE-REJECTED
   APP s" &grant_type=client_credentials&scope=" FORM+
   ASK SCOPE-REJECTED
   APP s" &grant_type=client_credentials&scope=/.default" FORM+
   ASK SCOPE-REJECTED
   s" app" LATER ASSERT UNSCOPED ASK SCOPE-REJECTED
   s" a scope that is not UTF-8 is invalid_scope" T-LABEL
   APP s" &grant_type=client_credentials&scope=api%3A%2F%2Fup%2F.default%20%FF" FORM+
   ASK SCOPE-REJECTED ;

: OBO ( -- )
   s" On-Behalf-Of copies the assertion's oid and tid, though another resource is withheld from the client" T-LABEL
   s" app" LATER ASSERT ON-BEHALF ASK s" api://down" ANSWERED
   CLAIMS$ s" oid" MEMBER$ s" user-1" T$=
   CLAIMS$ s" tid" MEMBER$ s" tenant-1" T$=
   s" On-Behalf-Of for /.default grants access_as_user to the client that sent its secret" T-LABEL
   CLAIMS$ s" scp" MEMBER$ s" access_as_user" T$=
   CLAIMS$ s" azpacr" MEMBER$ s" 1" T$=
   s" On-Behalf-Of for a named scope grants it on the scope's resource" T-LABEL
   UNSCOPED s" &scope=api%3A%2F%2Fdown%2Fread" FORM+ ASK s" api://down" ANSWERED
   CLAIMS$ s" scp" MEMBER$ s" read" T$=
   s" an assertion with a changed signature is invalid_grant" T-LABEL
   s" app" LATER ASSERT FLIP ON-BEHALF ASK 400 s" invalid_grant" REJECTED
   s" its answer carries Entra's description, codes, timestamp and ids" T-LABEL
   SHAPED s" " ORDERED
   s" an assertion for another audience is invalid_grant" T-LABEL
   s" other" LATER ASSERT ON-BEHALF ASK 400 s" invalid_grant" REJECTED
   s" an expired assertion is invalid_grant" T-LABEL
   s" app" epoch-seconds 10 - ASSERT ON-BEHALF ASK 400 s" invalid_grant" REJECTED
   CODES$ s" [500133]" T$=
   s" a public client asking On-Behalf-Of is invalid_client" T-LABEL
   s" cli" LATER ASSERT
   FORM-RESET s" client_id=cli&grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer" FORM+
   s" &requested_token_use=on_behalf_of&scope=api%3A%2F%2Fdown%2F.default&assertion=" FORM+ ASSERTION$ FORM+
   ASK 401 s" invalid_client" REJECTED ;

: CONSENT ( -- )
   s" On-Behalf-Of for a resource withheld from the client is consent_required" T-LABEL
   s" app" LATER ASSERT UNSCOPED s" &scope=api%3A%2F%2Fheld%2F.default" FORM+
   ASK 400 s" invalid_grant" REJECTED
   CODES$ s" [65001]" T$=
   SHAPED s" consent_required" ORDERED
   s" On-Behalf-Of for a resource withheld from one person is consent_required for that person" T-LABEL
   s" app" s" user-2" LATER ASSERT-FOR
   UNSCOPED s" &scope=api%3A%2F%2Fone%2F.default" FORM+
   ASK 400 s" invalid_grant" REJECTED
   CODES$ s" [65001]" T$=
   SHAPED s" consent_required" ORDERED
   s" and served for another person" T-LABEL
   s" app" LATER ASSERT
   UNSCOPED s" &scope=api%3A%2F%2Fone%2F.default" FORM+
   ASK s" api://one" ANSWERED
   CLAIMS$ s" oid" MEMBER$ s" user-1" T$= ;

\ The URL's status, its body in BODY and its head in HEADS; -1 for a body
\ past CAP, -2 for a failed transfer. A redirect is not followed.
: GET-HEADED ( str -- n )
   OPEN-AT {: h:CURL:handle :}
   BODY @ 0 VEC:RESIZE
   HEADS @ 0 VEC:RESIZE
   h CAP >LEN BODY @ CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N h HEADS @ CURL:HEADERS ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH
   h CURL:CLEANUP ;

\ The offset just past the key's first copy in the text, else -1.
: AFTER ( str str -- n )
   {: t:str k:str :}
   t STR:LEN k STR:LEN - 1+ 0 max 0 ?do
      t STR:DATA i + k STR:LEN >str k STR:= if i k STR:LEN + unloop exit then
   loop -1 ;

\ The text up to the byte's first copy, else all of it.
: UPTO ( str n -- str )
   {: s:str c:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c = if s STR:DATA i >str unloop exit then loop s ;

\ The Location header's value in HEADS, empty without one.
: LOCATION$ ( -- str )
   HEADS @ VEC:BYTES {: hd:str :}
   hd s" Location: " AFTER {: at:n :}
   at 0< if s" " exit then
   hd STR:DATA at + hd STR:LEN at - >str 13 UPTO ;

\ The redirect's text after the key up to the next `&`, empty without it.
: SENT$ ( str -- str )
   {: k:str :}
   LOCATION$ {: l:str :}
   l k AFTER {: at:n :}
   at 0< if s" " exit then
   l STR:DATA at + l STR:LEN at - >str [char] & UPTO ;

: CODE$ ( -- str ) CODE-BUF @ VEC:BYTES ;
: BACK ( -- str ) s" http%3A%2F%2F127.0.0.1%3A9%2Fback" ;
: VERIFIER ( -- str ) s" dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk" ;

\ A sign-in for app as the person, with RFC 7636 Appendix B's challenge.
: SIGN-IN ( str -- n )
   {: hint:str :}
   FORM-RESET s" " URL FORM+
   s" /authorize?response_type=code&client_id=app&redirect_uri=" FORM+ BACK FORM+
   s" &scope=openid%20offline_access%20api%3A%2F%2Fup%2Fread&state=st-1&nonce=n-1" FORM+
   s" &code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM" FORM+
   s" &code_challenge_method=S256&login_hint=" FORM+ hint FORM+
   FORM$ GET-HEADED ;

: WRONG-VERIFIER ( -- str ) s" dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXX" ;

\ CODE$ redeemed by app with the redirect URI and the verifier.
: REDEEM ( str str -- n )
   {: back:str verifier:str :}
   APP s" &grant_type=authorization_code&code=" FORM+ CODE$ FORM+
   s" &redirect_uri=" FORM+ back FORM+ s" &code_verifier=" FORM+ verifier FORM+ ASK ;

: CODES ( -- )
   s" a sign-in redirects with a code and the state" T-LABEL
   s" user-7" SIGN-IN 302 T=
   LOCATION$ s" http://127.0.0.1:9/back?code=" STR:STARTS-WITH? TTRUE
   LOCATION$ s" &state=st-1" STR:ENDS-WITH? TTRUE
   s" ?code=" SENT$ CODE-BUF @ COPY
   s" the code and its verifier redeem for tokens and an ID token" T-LABEL
   BACK VERIFIER REDEEM s" app" ANSWERED
   CLAIMS$ s" oid" MEMBER$ s" user-7" T$=
   CLAIMS$ s" tid" MEMBER$ s" test-tenant" T$=
   CLAIMS$ s" name" MEMBER$ s" Test Person" T$=
   CLAIMS$ s" scp" MEMBER$ s" read" T$=
   BODY$ s" refresh_token" MEMBER$ STR:LEN 0 > TTRUE
   s" id_token" ISSUED-AS VERIFIES
   CLAIMS$ s" iss" MEMBER$ s" " URL T$=
   CLAIMS$ s" aud" MEMBER$ s" app" T$=
   CLAIMS$ s" nonce" MEMBER$ s" n-1" T$=
   CLAIMS$ s" sub" MEMBER$ s" user-7" T$=
   s" the code grant's access token for the client's own resource is an On-Behalf-Of assertion" T-LABEL
   BODY$ s" access_token" MEMBER$ ASSERTION @ COPY
   ON-BEHALF ASK s" api://down" ANSWERED
   s" the code grant's refresh token refreshes for an access token naming the person" T-LABEL
   BACK VERIFIER REDEEM 200 T=
   BODY$ s" refresh_token" MEMBER$ ASSERTION @ COPY
   APP s" &grant_type=refresh_token&scope=api%3A%2F%2Fup%2F.default&refresh_token=" FORM+
   ASSERTION$ FORM+ ASK s" app" ANSWERED
   CLAIMS$ s" oid" MEMBER$ s" user-7" T$=
   CLAIMS$ s" name" MEMBER$ s" Test Person" T$=
   s" a wrong code_verifier is invalid_grant" T-LABEL
   BACK WRONG-VERIFIER REDEEM
   400 s" invalid_grant" REJECTED
   s" a code redeemed without redirect_uri is invalid_request" T-LABEL
   APP s" &grant_type=authorization_code&code=" FORM+ CODE$ FORM+
   s" &code_verifier=" FORM+ VERIFIER FORM+
   ASK 400 s" invalid_request" REJECTED CODES$ s" [900144]" T$=
   s" another redirect_uri is invalid_grant" T-LABEL
   s" http%3A%2F%2F127.0.0.1%3A9%2Fother" VERIFIER REDEEM
   400 s" invalid_grant" REJECTED
   s" a code presented as a refresh token is invalid_grant" T-LABEL
   APP s" &grant_type=refresh_token&scope=api%3A%2F%2Fup%2F.default&refresh_token=" FORM+
   CODE$ FORM+ ASK 400 s" invalid_grant" REJECTED
   s" a declined sign-in is sent back as access_denied with the state" T-LABEL
   s" denied" SIGN-IN 302 T=
   LOCATION$ s" http://127.0.0.1:9/back?error=access_denied&state=st-1" T$=
   s" a sign-in without client_id is invalid_request" T-LABEL
   s" /authorize?response_type=code&redirect_uri=http%3A%2F%2F127.0.0.1%3A9%2Fback&state=st-1" GET
   400 s" invalid_request" REJECTED CODES$ s" [900144]" T$= ;

: MINTS ( -- )
   s" /mint answers MINT's token for the same claims" T-LABEL
   S\" {\"sub\":\"s-1\",\"n\":7}" {: c:str :}
   s" /mint" s" Content-Type: application/json" c POST 200 T=
   BODY$ c MINTED @ TEST-ISSUER:MINT T$= ;


: ISSUER$ ( -- str ) ISSUER-URL @ VEC:BYTES ;
: KEYS-URL$ ( -- str ) KEYS-URL @ VEC:BYTES ;
: ENDPOINT$ ( -- str ) ENDPOINT @ VEC:BYTES ;
: FAULT-URL$ ( -- str ) FAULT-URL @ VEC:BYTES ;
: COUNT-URL$ ( -- str ) COUNT-URL @ VEC:BYTES ;

\ The running server's port and URLs, kept for its restart and stop.
: ADDRESSES ( -- )
   HTTP:PORT PORT-KEPT !
   s" " URL ISSUER-URL @ COPY
   s" /keys" URL KEYS-URL @ COPY
   s" /token" URL ENDPOINT @ COPY
   s" /token-fault" URL FAULT-URL @ COPY
   s" /token-count" URL COUNT-URL @ COPY ;

\ A JSON token answer whose access_token runs past BEARER's TOKEN-CAP.
: OVERSIZE-FILL ( -- )
   BUF {: v:^ :}
   S\" {\"access_token\":\"" v VEC:APPEND
   [char] a v PAST-CAP 2 - v VEC:COUNT - VEC:EXTEND-N SPAN:FILL
   S\" \"}" v VEC:APPEND
   v OVERSIZE ! ;

OVERSIZE-FILL

\ The admitted caller's claim the body names, 404 when it has none.
: CLAIM-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   asked HTTP:BODY$ BEARER:CLAIM$ 0= if drop answer 404 HTTP:STATUS! exit then
   {: v:str :} answer v HTTP:BODY! ;

: FAULT-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   FAULT-MODE @ {: mode:n :}
   mode BUSY = if answer 503 HTTP:STATUS! exit then
   mode LIMITED = if answer 429 HTTP:STATUS! exit then
   mode PERSON-REFLECTED = if answer 400 HTTP:STATUS!
      answer S\" {\qerror\q:\qechoed-test-assertion\q,\qmessage\q:\qechoed-test-secret\q}" HTTP:BODY! exit then
   mode MOVED = if answer 302 HTTP:STATUS! exit then
   mode NO-TOKEN = if answer S\" {\"expires_in\":60}" HTTP:BODY! exit then
   mode NOT-JSON = if answer s" not json" HTTP:BODY! exit then
   mode REPEATED = if
      answer S\" {\"access_token\":\"t\",\"access_token\":\"u\",\"expires_in\":60}"
      HTTP:BODY! exit
   then
   mode OVERSIZED = if answer OVERSIZE @ VEC:BYTES HTTP:BODY! exit then
   mode BUSY-OVERSIZED = if answer 503 HTTP:STATUS! answer OVERSIZE @ VEC:BYTES HTTP:BODY! exit then
   mode NOT-STRING = if answer S\" {\"access_token\":1,\"expires_in\":60}" HTTP:BODY! exit then
   mode NO-LIFETIME = if answer S\" {\"access_token\":\"t\"}" HTTP:BODY! exit then
   mode LIFETIME-STRING = if answer S\" {\"access_token\":\"t\",\"expires_in\":\"3600\"}" HTTP:BODY! exit then
   mode LIFETIME-NOT-DIGITS = if answer S\" {\"access_token\":\"t\",\"expires_in\":\"36x\"}" HTTP:BODY! exit then
   mode LIFETIME-ZERO = if answer S\" {\"access_token\":\"t\",\"expires_in\":0}" HTTP:BODY! exit then
   mode RENEWED = if answer S\" {\"access_token\":\"fault\\/token\",\"expires_in\":60,\"refresh_token\":\"r\\/2\\u0041\"}" HTTP:BODY! exit then
   mode RENEWAL-NUMBER = if answer S\" {\"access_token\":\"t\",\"expires_in\":60,\"refresh_token\":1}" HTTP:BODY! exit then
   mode SCOPED = if answer S\" {\"access_token\":\"t\",\"expires_in\":60,\"scope\":\"a b\"}" HTTP:BODY! exit then
   asked HTTP:BODY$ POSTED @ COPY
   answer S\" {\"expires_in\":60,\"access_token\":\"fault\\/token\"}" HTTP:BODY! ;

\ /token-count's state: the POSTs answered or held, a HOLD that keeps answers
\ waiting, a FAIL that makes each a non-JSON 200, and the expires_in stated.
variable ASKS
variable HOLD
variable FAIL
variable LIFE
$10 constant REPLY-SLOTS
REPLY-SLOTS TYPED-BUFFER REPLIES ^VEC:vector<u8>
: REPLIES! ( -- ) REPLY-SLOTS 0 ?do BUF i REPLIES ! loop ;
REPLIES!

\ The text appended to the buffer.
: PUT ( ^VEC:vector<u8> str -- ^VEC:vector<u8> ) over VEC:APPEND ;

\ The answer for the count, in a slot of its own, so answers in flight at
\ once share no bytes.
: COUNTED ( n -- str )
   {: k:n :}
   k REPLY-SLOTS mod REPLIES @ dup 0 VEC:RESIZE
   S\" {\"expires_in\":" PUT  LIFE @ FMT:INT$ PUT
   S\" ,\"access_token\":\"t" PUT  k FMT:INT$ PUT  S\" \"}" PUT VEC:BYTES ;

: COUNT-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 ASKS atomic-add 1+ {: k:n :}
   [: HOLD atomic@ 0= ;] TEST-WAIT:POLL
   FAIL atomic@ 0<> if answer s" not json" HTTP:BODY! exit then
   answer k COUNTED HTTP:BODY! ;

\ The IMDS route's state: the tokens it has answered or holds, the resource
\ a case asks for, and the status it answers, 200 for a token.
variable IMDS-ASKS
variable IMDS-STATUS
200 IMDS-STATUS !
variable IMDS-OVERSIZED             \ while set, another status has a body past TOKEN-CAP
TYPED-VARIABLE RESOURCE ^VEC:vector<u8>  BUF RESOURCE !
: RESOURCE$ ( -- str ) RESOURCE @ VEC:BYTES ;
: RESOURCE! ( str -- ) RESOURCE @ COPY ;
variable CLIENT-SENT                \ the last admitted request's client_id presence, as bool>n
TYPED-VARIABLE CLIENT-BUF ^VEC:vector<u8>  BUF CLIENT-BUF !
: CLIENT-SENT$ ( -- str ) CLIENT-BUF @ VEC:BYTES ;

\ The token answer for the count, expires_in as a digit string as IMDS
\ sends it.
: IMDS-COUNTED ( n -- str )
   {: k:n :}
   k REPLY-SLOTS mod REPLIES @ dup 0 VEC:RESIZE
   S\" {\"access_token\":\"i" PUT  k FMT:INT$ PUT
   S\" \",\"expires_in\":\"" PUT  LIFE @ FMT:INT$ PUT  S\" \"}" PUT VEC:BYTES ;

\ Whether the query's parameter, decoded into the vector, is the text.
: PARAM-IS? ( HTTP:request str str ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request k:str want:str v:^ :}
   v 0 VEC:RESIZE
   asked k v HTTP:PARAM+ 0= if false exit then
   v VEC:BYTES want STR:= ;

: IMDS-ASKED? ( HTTP:request ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request v:^ :}
   asked s" Metadata" HTTP:HEADER-OF$ 0= if drop false exit then
   s" true" STR:= 0= if false exit then
   asked s" api-version" s" 2018-02-01" v PARAM-IS? 0= if false exit then
   asked s" resource" RESOURCE$ v PARAM-IS? ;

\ Records whether the request carried client_id, and its value decoded.
: CLIENT-SEEN ( HTTP:request ^VEC:vector<u8> -- )
   {: asked:HTTP:request v:^ :}
   v 0 VEC:RESIZE
   asked s" client_id" v HTTP:PARAM+ bool>n CLIENT-SENT !
   v VEC:BYTES CLIENT-BUF @ COPY ;

: IMDS-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   asked v IMDS-ASKED? {: ok:bool :}
   ok if asked v CLIENT-SEEN then
   v VEC:DELETE
   ok 0= if answer 400 HTTP:STATUS! exit then
   IMDS-STATUS @ {: status:n :}
   status 200 <> if
      answer status HTTP:STATUS!
      IMDS-OVERSIZED @ 0<> if answer OVERSIZE @ VEC:BYTES HTTP:BODY! then
      exit
   then
   1 IMDS-ASKS atomic-add 1+ {: k:n :}
   [: HOLD atomic@ 0= ;] TEST-WAIT:POLL
   answer k IMDS-COUNTED HTTP:BODY! ;

: AUTH+ ( str -- ) AUTH @ VEC:APPEND ;

\ The token presented to /claim, asking for the named claim: the status, the
\ claim in BODY.
: CLAIM ( str str -- n )
   {: t:str name:str :}
   AUTH @ 0 VEC:RESIZE s" Authorization: Bearer " AUTH+ t AUTH+
   s" /claim" OPEN {: h:CURL:handle :}
   h AUTH @ VEC:BYTES CURL:HEADER+ OK
   h s" Content-Type: text/plain" CURL:HEADER+ OK
   h name CURL:BODY! OK
   h FINISH ;

: UP ( -- str ) s" api://up/.default" ;
: OWN-TOKEN ( -- str n ) UP BEARER-GRANT:OWN GOT BEARER:TOKEN ;
: ZEN ( -- str ) s" api://zen/.default" ;
: FAULT-TOKEN ( -- str n )
   ZEN s" a.b-c_d~e" BEARER-GRANT:FOR-PERSON
   GOT BEARER:TOKEN ;
\ /token-fault answering as the mode makes TOKEN throw the code.
: FAULT-THROWS ( n n -- )
   {: mode:n code:n :}
   mode FAULT-MODE !
   [: FAULT-TOKEN drop drop ;] code TTHROWSQ ;

create LOG-PATH PATH-CAP allot      \ a case's stderr capture file
variable LOG-PATH-U
TYPED-VARIABLE LOG-B ^VEC:vector<u8>  \ the capture file's bytes, read back
$A constant LF

: LOG-PATH$ ( -- str ) LOG-PATH LOG-PATH-U @ >str ;

: LOG-INIT ( -- )
   s" test-issuer-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" LOG-PATH FS:JOIN-PATH LOG-PATH-U !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW LOG-B ! ;

\ The whole capture file, valid until the next read.
: LOG$ ( -- str )
   LOG-PATH$ FS:FILE-SIZE {: size:n :}
   LOG-B @ size VEC:RESIZE-N
   LOG-B @ VEC:BYTES {: dst:str :}
   LOG-PATH$ dst STR:DATA dst STR:LEN FS:READ-ALL size T=
   LOG-B @ VEC:BYTES ;

: LINES ( -- n )
   LOG$ {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ LF = if 1+ then loop ;

: CAPTURED ( [ -- ] -- )
   LOG-PATH$ STDERR:CAPTURE
   [: STDERR:;CAPTURE ;] finally ;

\ The text appended to FORM as a log line writes it, a backslash as \x5c.
: LOGGED+ ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + {: at:^ :}
      at c@ [char] \ = if s" \x5c" FORM+ else at 1 >str FORM+ then
   loop ;

\ The one captured line after its stamp, empty when the capture is shorter.
: LINE$ ( -- str )
   LOG$ {: s:str :}
   s STR:LEN DATE:TIME-LEN < if s STR:DATA 0 >str exit then
   s STR:DATA DATE:TIME-LEN + s STR:LEN DATE:TIME-LEN - >str ;

\ What /redeem's BEARER:REDEEM of CODE$ did: the code it threw, else the
\ access token in TOKEN, the refresh token's length and expires_in. WRONG
\ makes it send a wrong nonce (1) or a wrong verifier (2). CLAIMED holds
\ /admit-redeem's CLAIM$ flag after its REDEEM, as bool>n.
variable WRONG
variable CLAIMED
variable REDEEM-RC
TYPED-VARIABLE PERSONLESS bool         \ whether its text says no person was admitted
variable RENEWAL-U
variable LIFETIME

: NONCE$ ( -- str ) WRONG @ 1 = if s" n-2" else s" n-1" then ;
: VERIFIER$ ( -- str ) WRONG @ 2 = if WRONG-VERIFIER else VERIFIER then ;

: REDEEMED ( ^VEC:vector<u8> -- )
   {: v:^ :}
   CODE$ s" http://127.0.0.1:9/back" VERIFIER$ NONCE$ v BEARER:REDEEM
   LIFETIME !  STR:LEN RENEWAL-U !  TOKEN @ COPY ;

: REDEEM-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v REDEEMED ;] catch REDEEM-RC !
   v VEC:DELETE
   answer 200 HTTP:STATUS! ;

: REDEEM-ASKED ( -- ) s" /redeem" GET 200 T= ;

\ /redeem's REDEEM on the task of a request ADMIT? admitted, then CLAIM$.
: ADMIT-REDEEM-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then  asked answer REDEEM-ROUTE
   s" oid" BEARER:CLAIM$ bool>n CLAIMED ! drop ;

: REDEEMS ( -- )
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   s" REDEEM in a request answers the person's access token, a refresh token and expires_in" T-LABEL
   s" user-8" SIGN-IN 302 T=
   s" ?code=" SENT$ CODE-BUF @ COPY
   0 WRONG !  REDEEM-ASKED
   REDEEM-RC @ 0 T=  LIFETIME @ 0 > TTRUE  RENEWAL-U @ 0 > TTRUE
   TOKEN$ s" oid" CLAIM 200 T= BODY$ s" user-8" T$=
   s" a wrong nonce is E-RESPONSE, its one line naming the check" T-LABEL
   1 WRONG !  [: REDEEM-ASKED ;] CAPTURED
   REDEEM-RC @ BEARER:E-RESPONSE T=
   LINES 1 T=
   FORM-RESET s"  error bearer: token answer 200 has an id_token " FORM+
   S\" without the expected nonce\n" FORM+
   LINE$ FORM$ T$=
   s" a wrong verifier is E-REJECTED" T-LABEL
   2 WRONG !  [: REDEEM-ASKED ;] CAPTURED
   REDEEM-RC @ BEARER:E-REJECTED T= ;

: FORGED-REDEEM ( -- )
   s" an ID token its key did not sign is E-RESPONSE, its one line naming the check" T-LABEL
   true TEST-ISSUER:FORGED!
   0 WRONG !  [: REDEEM-ASKED ;] CAPTURED
   false TEST-ISSUER:FORGED!
   REDEEM-RC @ BEARER:E-RESPONSE T=
   LINES 1 T=
   FORM-RESET s"  error bearer: token answer 200 has an id_token " FORM+
   S\" without a valid RS256 signature\n" FORM+
   LINE$ FORM$ T$= ;

\ A person's oid the ID token carries twice, as sub and oid, whose two copies
\ in base64url alone run past a request head.
2800 constant HINT-LEN
HINT-LEN BUFFER: HINT
: HINT$ ( -- str ) HINT HINT-LEN >str ;

: LONG-REDEEM ( -- )
   s" an ID token longer than a request head is redeemed" T-LABEL
   HINT-LEN 2 * 4 * 3 / HTTP:HEAD-CAP > TTRUE
   [char] h HINT HINT-LEN SPAN:MAKE SPAN:FILL
   HINT$ SIGN-IN 302 T=
   s" ?code=" SENT$ CODE-BUF @ COPY
   0 WRONG !  REDEEM-ASKED
   REDEEM-RC @ 0 T=
   TOKEN$ s" oid" CLAIM 200 T= BODY$ HINT$ T$= ;

: ADMITTED-REDEEM ( -- )
   s" CLAIM$ after REDEEM on the task ADMIT? admitted answers false" T-LABEL
   s" user-8" SIGN-IN 302 T=
   s" ?code=" SENT$ CODE-BUF @ COPY
   0 WRONG !  1 CLAIMED !
   AUTH @ 0 VEC:RESIZE s" Authorization: Bearer " AUTH+ TOKEN$ AUTH+
   s" /admit-redeem" OPEN {: h:CURL:handle :}
   h AUTH @ VEC:BYTES CURL:HEADER+ OK
   h FINISH 200 T=
   REDEEM-RC @ 0 T=
   CLAIMED @ 0 T= ;

\ The admitted endpoint can exchange only its current person's token.
: PERSON-TOKEN-OF ( str ^VEC:vector<u8> -- str )
   {: which:str v:^ :}
   which s" foreign" STR:= if s" http://127.0.0.1:1/token"
   else which s" echo" STR:= if FAULT-URL$ else ENDPOINT$ then then
   s" app" s" s3cr&t+1" UP v BEARER:PERSON-TOKEN-AT drop ;

: PERSON-TOKEN-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   HEAP:WIPING 0 [type] u8 VEC:NEW {: v:^ :}
   [: answer [: asked HTTP:BODY$ v PERSON-TOKEN-OF swap VEC:APPEND ;] HTTP:BYTES! ;] catch {: code:n :}
   code REASON:TEXT$
   s" BEARER:PERSON-TOKEN-AT outside an admitted request of a person; "
   STR:STARTS-WITH? PERSONLESS !
   code REDEEM-RC !
   v VEC:DELETE
   answer 200 HTTP:STATUS! ;

: PERSON-TOKEN-ASK ( str str -- n ) {: token:str which:str :}
   AUTH @ 0 VEC:RESIZE s" Authorization: Bearer " AUTH+ token AUTH+
   s" /person-token" OPEN {: h:CURL:handle :}
   h AUTH @ VEC:BYTES CURL:HEADER+ OK
   h which CURL:BODY! OK
   h FINISH ;

: PERSON-TOKENS ( -- )
   s" a confidential person's exchange does not replace CLIENT!'s endpoint" T-LABEL
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   s" user-1" SIGN-IN 302 T=
   s" ?code=" SENT$ CODE-BUF @ COPY
   0 WRONG ! REDEEM-ASKED REDEEM-RC @ 0 T=
   TOKEN$ ASSERTION @ COPY
   ENDPOINT$ s" app" s" wrong" BEARER:CLIENT!
   ASSERTION$ s" same" PERSON-TOKEN-ASK 200 T=
   REDEEM-RC @ 0 T=
   BODY$ s" oid" CLAIM 200 T= BODY$ s" user-1" T$=
   [: OWN-TOKEN drop drop ;] BEARER:E-REJECTED TTHROWSQ
   s" the request must have a person, and its issuer's origin is the only target" T-LABEL
   ASSERTION$ s" foreign" PERSON-TOKEN-ASK 200 T=
   REDEEM-RC @ BEARER:E-OPERAND T=
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   OWN-TOKEN drop s" same" PERSON-TOKEN-ASK 200 T=
   REDEEM-RC @ E-HTTP-STATE T=
   PERSONLESS @ TTRUE
   s" a rejected exchange neither prints the reflected error nor reads its token" T-LABEL
   PERSON-REFLECTED FAULT-MODE ! [: ASSERTION$ s" echo" PERSON-TOKEN-ASK 200 T= ;] CAPTURED
   REDEEM-RC @ BEARER:E-REJECTED T=
   LINES 1 T=
   FORM-RESET s"  error bearer: delegated token request to " FORM+ FAULT-URL$ FORM+
   S\"  answered 400\n" FORM+ LINE$ FORM$ T$= ;

: ONE-CONNECTION ( -- )
   s" TOKEN's second ask on one task opens no connection" T-LABEL
   TEST-ISSUER-TEST:ACCEPTED {: before:n :}
   OWN-TOKEN ISSUED-S T= drop
   TEST-ISSUER-TEST:ACCEPTED {: first:n :}
   first before 1+ T=
   OWN-TOKEN ISSUED-S T= drop
   TEST-ISSUER-TEST:ACCEPTED first T= ;

: BEARER-GRANTS ( -- )
   s" TOKEN before CLIENT! is E-HTTP-STATE" T-LABEL
   [: OWN-TOKEN drop drop ;] E-HTTP-STATE TTHROWSQ
   E-HTTP-STATE REASON:TEXT$
   s" BEARER:TOKEN before BEARER:CLIENT!; state the client first" T$=
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   ONE-CONNECTION
   s" TOKEN's client credentials token is admitted, azp the client, for expires_in" T-LABEL
   OWN-TOKEN ISSUED-S T= s" azp" CLAIM 200 T=
   BODY$ s" app" T$=
   s" TOKEN for a person is admitted with the assertion's oid" T-LABEL
   s" app" LATER ASSERT
   UP ASSERTION$ BEARER-GRANT:FOR-PERSON GOT BEARER:TOKEN drop s" oid" CLAIM 200 T=
   BODY$ s" user-1" T$=
   s" a 400 is E-REJECTED, the vector holding the issuer's answer" T-LABEL
   [: UP s" a.b.c" BEARER-GRANT:FOR-PERSON
      GOT BEARER:TOKEN drop drop ;] BEARER:E-REJECTED TTHROWSQ
   GOT VEC:BYTES s" error" MEMBER$ s" invalid_grant" T$=
   s" it leaves no byte of the earlier answer past the vector's count" T-LABEL
   GOT-ZEROED? TTRUE
   s" a wrong secret is E-REJECTED, the vector holding the issuer's answer" T-LABEL
   ENDPOINT$ s" app" s" wrong" BEARER:CLIENT!
   [: [: OWN-TOKEN drop drop ;] BEARER:E-REJECTED TTHROWSQ ;] CAPTURED
   GOT VEC:BYTES s" error" MEMBER$ s" invalid_client" T$=
   s" a rejection logs the token URL, the issuer's status and answer once, tagged bearer" T-LABEL
   LINES 1 T=
   FORM-RESET S\"  error bearer: token request to " FORM+ ENDPOINT$ FORM+
   s"  answered 401: " FORM+
   GOT VEC:BYTES LOGGED+ S\" \n" FORM+
   LINE$ FORM$ T$=
   ENDPOINT$ s" cli" s" " BEARER:CLIENT!
   s" REFRESH from a public client is admitted with the refresh token's oid, for expires_in" T-LABEL
   s" cli" LATER ASSERT
   UP ASSERTION$ GOT BEARER:REFRESH ISSUED-S T= {: a:str r:str :}
   a s" oid" CLAIM 200 T= BODY$ s" user-1" T$=
   s" a public client's refreshed token has azpacr 0" T-LABEL
   a s" azpacr" CLAIM 200 T= BODY$ s" 0" T$=
   s" its new refresh token refreshes again" T-LABEL
   r ASSERTION$ T$<>
   r ASSERTION @ COPY
   ASSERTION$ STR:LEN 0 > TTRUE
   UP ASSERTION$ GOT BEARER:REFRESH ISSUED-S T= drop
   s" oid" CLAIM 200 T= BODY$ s" user-1" T$=
   s" an expired refresh token is E-REJECTED, the vector holding invalid_grant" T-LABEL
   s" cli" epoch-seconds 10 - ASSERT
   [: UP ASSERTION$ GOT BEARER:REFRESH drop drop drop ;] BEARER:E-REJECTED TTHROWSQ
   GOT VEC:BYTES s" error" MEMBER$ s" invalid_grant" T$=
   s" another client's refresh token is E-REJECTED, the vector holding invalid_grant" T-LABEL
   s" app" LATER ASSERT
   [: UP ASSERTION$ GOT BEARER:REFRESH drop drop drop ;] BEARER:E-REJECTED TTHROWSQ
   GOT VEC:BYTES s" error" MEMBER$ s" invalid_grant" T$= ;

: BEARER-FAULTS ( -- )
   FAULT-URL$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   s" TOKEN posts the On-Behalf-Of form percent-encoded and decodes the token and an expires_in sent before it" T-LABEL
   ECHO FAULT-MODE !
   FAULT-TOKEN 60 T= s" fault/token" T$=
   FORM-RESET
   s" grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer" FORM+
   s" &client_id=app&client_secret=s3cr%26t%2B1&assertion=a.b-c_d%7Ee" FORM+
   s" &scope=api%3A%2F%2Fzen%2F.default&requested_token_use=on_behalf_of" FORM+
   POSTED @ VEC:BYTES FORM$ T$=
   s" a 503 is E-UNAVAILABLE" T-LABEL
   BUSY BEARER:E-UNAVAILABLE FAULT-THROWS
   s" a 429 is E-UNAVAILABLE" T-LABEL
   LIMITED BEARER:E-UNAVAILABLE FAULT-THROWS
   s" a 302 is E-RESPONSE" T-LABEL
   MOVED BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 that is not JSON is E-RESPONSE" T-LABEL
   [: NOT-JSON BEARER:E-RESPONSE FAULT-THROWS ;] CAPTURED
   s" its line says the answer is not JSON" T-LABEL
   LINES 1 T=
   FORM-RESET s"  error bearer: token answer 200 is not JSON " FORM+
   S\" naming each member once\n" FORM+
   LINE$ FORM$ T$=
   s" a 200 naming access_token twice is E-RESPONSE" T-LABEL
   REPEATED BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 without access_token is E-RESPONSE" T-LABEL
   NO-TOKEN BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 whose access_token is not a string is E-RESPONSE" T-LABEL
   NOT-STRING BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 without expires_in is E-RESPONSE" T-LABEL
   [: NO-LIFETIME BEARER:E-RESPONSE FAULT-THROWS ;] CAPTURED
   s" its line names the status and the member, never the answer" T-LABEL
   LINES 1 T=
   FORM-RESET s"  error bearer: token answer 200 lacks " FORM+
   S\" a positive integer expires_in\n" FORM+
   LINE$ FORM$ T$=
   s" a 200 naming a scope logs one info line naming it, never the token" T-LABEL
   SCOPED FAULT-MODE !
   [: FAULT-TOKEN 60 T= s" t" T$= ;] CAPTURED
   LINES 1 T=
   FORM-RESET S\"  info bearer: token answer 200 grants scope: a b\n" FORM+
   LINE$ FORM$ T$=
   s" TOKEN reads an expires_in sent as a digit string, logging no line for an answer naming no scope" T-LABEL
   LIFETIME-STRING FAULT-MODE !
   [: FAULT-TOKEN 3600 T= s" t" T$= ;] CAPTURED
   LINES 0 T=
   s" a 200 whose expires_in is a string not all digits is E-RESPONSE" T-LABEL
   LIFETIME-NOT-DIGITS BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 whose expires_in is 0 is E-RESPONSE" T-LABEL
   LIFETIME-ZERO BEARER:E-RESPONSE FAULT-THROWS
   s" a 200 past TOKEN-CAP is E-RESPONSE" T-LABEL
   [: OVERSIZED BEARER:E-RESPONSE FAULT-THROWS ;] CAPTURED
   s" its one line names the status and TOKEN-CAP" T-LABEL
   LINES 1 T=
   FORM-RESET S\"  error bearer: token answer 200 past 65536 bytes\n" FORM+
   LINE$ FORM$ T$=
   s" it leaves no answer byte in the vector's storage" T-LABEL
   GOT-ZEROED? TTRUE
   s" a 503 past TOKEN-CAP is E-UNAVAILABLE" T-LABEL
   [: BUSY-OVERSIZED BEARER:E-UNAVAILABLE FAULT-THROWS ;] CAPTURED
   s" its one line names the status and TOKEN-CAP" T-LABEL
   LINES 1 T=
   FORM-RESET S\"  error bearer: token answer 503 past 65536 bytes\n" FORM+
   LINE$ FORM$ T$=
   s" it leaves no answer byte in the vector's storage" T-LABEL
   GOT-ZEROED? TTRUE
   s" REFRESH decodes the token, and an answer without refresh_token gives an empty one" T-LABEL
   ECHO FAULT-MODE !
   ZEN s" r.1-x" GOT BEARER:REFRESH 60 T= STR:LEN 0 T= s" fault/token" T$=
   s" REFRESH from a confidential client posts its secret in the refresh form" T-LABEL
   FORM-RESET s" grant_type=refresh_token&client_id=app&client_secret=s3cr%26t%2B1" FORM+
   s" &refresh_token=r.1-x&scope=api%3A%2F%2Fzen%2F.default" FORM+
   POSTED @ VEC:BYTES FORM$ T$=
   s" REFRESH decodes an escaped refresh token after an escaped token" T-LABEL
   RENEWED FAULT-MODE !
   ZEN s" r.1-x" GOT BEARER:REFRESH 60 T= s" r/2A" T$= s" fault/token" T$=
   s" a 200 whose refresh_token is not a string is E-RESPONSE, its one line naming the member" T-LABEL
   RENEWAL-NUMBER FAULT-MODE !
   [: [: ZEN s" r.1-x" GOT BEARER:REFRESH drop drop drop ;] BEARER:E-RESPONSE TTHROWSQ ;] CAPTURED
   LINES 1 T=
   FORM-RESET s"  error bearer: token answer 200 lacks " FORM+ S\" a refresh_token string\n" FORM+
   LINE$ FORM$ T$=
   s" TOKEN ignores a refresh_token that is not a string" T-LABEL
   FAULT-TOKEN 60 T= s" t" T$=
   ECHO FAULT-MODE !
   FAULT-URL$ s" cli" s" " BEARER:CLIENT!
   s" REFRESH from a public client posts no client_secret" T-LABEL
   ZEN s" r.1-x" GOT BEARER:REFRESH drop drop drop
   FORM-RESET s" grant_type=refresh_token&client_id=cli" FORM+
   s" &refresh_token=r.1-x&scope=api%3A%2F%2Fzen%2F.default" FORM+
   POSTED @ VEC:BYTES FORM$ T$= ;

8 constant ASKERS
4 constant AT-ONCE                  \ the tasks the asked-at-once cases run
\ The token text each asker ran on; slot ASKERS is the main task's.
ASKERS 1+ TYPED-BUFFER SEEN ^VEC:vector<u8>
ASKERS TYPED-BUFFER CAUGHT n        \ the code each waiter's CURRENT threw
ASKERS TYPED-BUFFER WHY ^VEC:vector<u8>  \ and the text it stated
: SLOTS! ( -- )
   ASKERS 1+ 0 ?do BUF i SEEN ! loop
   ASKERS 0 ?do BUF i WHY ! loop ;
SLOTS!
variable ENTERED                    \ the tasks that have begun their ask
TASK:MIN-STACK TASK:TASK ASKER-0
TASK:MIN-STACK TASK:TASK ASKER-1
TASK:MIN-STACK TASK:TASK ASKER-2
TASK:MIN-STACK TASK:TASK ASKER-3
TASK:MIN-STACK TASK:TASK ASKER-4
TASK:MIN-STACK TASK:TASK ASKER-5
TASK:MIN-STACK TASK:TASK ASKER-6
TASK:MIN-STACK TASK:TASK ASKER-7
ASKERS TYPED-BUFFER TASKS ^n

: TASKS! ( -- )
   ASKER-0 0 TASKS !  ASKER-1 1 TASKS !  ASKER-2 2 TASKS !
   ASKER-3 3 TASKS !  ASKER-4 4 TASKS !  ASKER-5 5 TASKS !
   ASKER-6 6 TASKS !  ASKER-7 7 TASKS ! ;
TASKS!

: SEEN$ ( n -- str ) SEEN @ VEC:BYTES ;

: SAW ( str n -- )
   {: t:str i:n :}
   t i SEEN @ COPY ;

: WHY$ ( n -- str ) WHY @ VEC:BYTES ;

\ CURRENT's token for the scope and grant, copied into slot i.
: GRANTED-INTO ( str BEARER:grant n -- )
   {: scope:str g i:n :}
   scope g [: i SAW ;] BEARER:CURRENT ;

: CURRENT-INTO ( str n -- )
   {: scope:str i:n :}
   scope BEARER-GRANT:OWN i GRANTED-INTO ;

: CURRENT$ ( str -- str ) ASKERS CURRENT-INTO ASKERS SEEN$ ;

: ASKING ( n -- ) LIFE ! 0 ASKS atomic! ;

: COUNT-CLIENT ( -- ) COUNT-URL$ s" app" s" s3cr&t+1" BEARER:CLIENT! ;
: KEPT ( -- str ) s" api://kept/.default" ;
: DUE ( -- str ) s" api://due/.default" ;
: SHARED ( -- str ) s" api://shared/.default" ;
: FAILING ( -- str ) s" api://failing/.default" ;

: ASKER ( n -- )
   {: i:n :}
   1 ENTERED atomic-add drop
   SHARED i CURRENT-INTO 0 TASK:RETURN ;

\ Catches its CURRENT's code and text in the slot its place in ENTERED gives
\ it.
: WAITER ( -- )
   1 ENTERED atomic-add {: i:n :}
   [: FAILING i CURRENT-INTO ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code i CAUGHT !
   t i WHY @ COPY
   0 TASK:RETURN ;

: JOINED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF throw ENDOF
   ;MATCH 0 T= ;

: ALL-JOINED ( n -- ) 0 ?do i TASKS @ JOINED loop ;

\ Waits until n tasks have begun their ask and the count has one.
: ALL-ASKING ( n ^n -- )
   {: n:n asks:^ :}
   [: ENTERED atomic@ n = asks atomic@ 1 >= and ;] TEST-WAIT:POLL ;

: ASKED-AT-ONCE ( -- )
   s" CURRENT from four tasks at once asks once, and each runs on its token" T-LABEL
   3600 ASKING  0 ENTERED atomic!  1 HOLD atomic!
   [: 0 ASKER ;] ASKER-0 TASK:ACTIVATE
   [: 1 ASKER ;] ASKER-1 TASK:ACTIVATE
   [: 2 ASKER ;] ASKER-2 TASK:ACTIVATE
   [: 3 ASKER ;] ASKER-3 TASK:ACTIVATE
   AT-ONCE ASKS ALL-ASKING
   0 HOLD atomic!
   AT-ONCE ALL-JOINED
   AT-ONCE 0 ?do i SEEN$ s" t1" T$= loop
   ASKS atomic@ 1 T= ;

: WAITED-ON-FAILURE ( -- )
   s" tasks that waited on a failed ask throw its code and text, asking no more"
   T-LABEL
   3600 ASKING  0 ENTERED atomic!  1 FAIL atomic!  1 HOLD atomic!
   ASKERS 0 ?do [: WAITER ;] i TASKS @ TASK:ACTIVATE loop
   ASKERS ASKS ALL-ASKING
   0 HOLD atomic!
   ASKERS ALL-JOINED
   ASKERS 0 ?do i CAUGHT @ BEARER:E-RESPONSE T= loop
   0 WHY$ STR:LEN 0<> TTRUE
   ASKERS 0 ?do i WHY$ 0 WHY$ T$= loop
   \ A task that reads the asks count only after the failed ask ended asks
   \ again, as a call begun after it: the count is bounded, not one.
   ASKS atomic@ ASKERS < TTRUE
   s" a CURRENT that begins after a failed ask asks again" T-LABEL
   0 FAIL atomic!  3600 ASKING
   FAILING CURRENT$ s" t1" T$=  ASKS atomic@ 1 T= ;

: BEARER-CURRENT ( -- )
   COUNT-CLIENT
   s" CURRENT keeps a scope's token while it lasts, asking once per scope" T-LABEL
   3600 ASKING
   KEPT CURRENT$ s" t1" T$=  KEPT CURRENT$ s" t1" T$=  ASKS atomic@ 1 T=
   s" api://other/.default" CURRENT$ s" t2" T$=  ASKS atomic@ 2 T=
   s" CLIENT! drops every kept token, so the next CURRENT asks" T-LABEL
   COUNT-CLIENT
   KEPT CURRENT$ s" t3" T$=  ASKS atomic@ 3 T=
   s" CURRENT asks again for a token that lasts LEEWAY-S or less" T-LABEL
   30 ASKING
   DUE CURRENT$ s" t1" T$=  DUE CURRENT$ s" t2" T$=
   ASKED-AT-ONCE
   WAITED-ON-FAILURE
   s" a failed ask throws TOKEN's code, and the next CURRENT asks again" T-LABEL
   FAULT-URL$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   BUSY FAULT-MODE !
   [: DUE CURRENT$ drop ;] BEARER:E-UNAVAILABLE TTHROWSQ
   ECHO FAULT-MODE !
   COUNT-CLIENT 30 ASKING
   DUE CURRENT$ s" t1" T$=  ASKS atomic@ 1 T= ;

\ CURRENT's token for the scope and the person the assertion names.
: PERSON$ ( str str -- str )
   {: scope:str a:str :}
   scope a BEARER-GRANT:FOR-PERSON
   ASKERS GRANTED-INTO  ASKERS SEEN$ ;

: ALICE ( -- str ) s" a.b.c" ;
: BOB ( -- str ) s" d.e.f" ;

: THREE-PEOPLE ( -- )
   KEPT s" p-0" PERSON$ drop
   KEPT s" p-1" PERSON$ drop
   KEPT s" p-2" PERSON$ drop ;

variable PARK                       \ keeps PARKER inside its CURRENT
variable PARKED                     \ PARKER is inside it

\ Holds p-0's entry inside its CURRENT while PARK is set.
: PARKER ( -- )
   KEPT s" p-0" BEARER-GRANT:FOR-PERSON
   [: drop 1 PARKED atomic!  [: PARK atomic@ 0= ;] TEST-WAIT:POLL ;]
   BEARER:CURRENT 0 TASK:RETURN ;

\ CLIENT! empties the earlier person entries' tokens, so each is stale.
: PERSON-FREED ( -- )
   s" an idle person's stale token is freed when another person's first call comes" T-LABEL
   COUNT-CLIENT  30 ASKING  THREE-PEOPLE
   TEST-ISSUER-TEST:PERSON-ENTRIES 1 T=
   s" a person's lasting token is kept" T-LABEL
   3600 ASKING  THREE-PEOPLE
   KEPT s" p-0" PERSON$ drop  ASKS atomic@ 3 T=
   TEST-ISSUER-TEST:PERSON-ENTRIES 3 T=
   s" a person's stale token a call holds is not freed" T-LABEL
   COUNT-CLIENT  30 ASKING
   1 PARK atomic!  0 PARKED atomic!
   [: PARKER ;] ASKER-0 TASK:ACTIVATE
   [: PARKED atomic@ 0<> ;] TEST-WAIT:POLL
   KEPT s" p-3" PERSON$ drop
   TEST-ISSUER-TEST:PERSON-ENTRIES 2 T=
   0 PARK atomic!  1 ALL-JOINED ;

: BEARER-PERSON ( -- )
   COUNT-CLIENT
   s" CURRENT for a person asks once for ten calls with one assertion and scope" T-LABEL
   3600 ASKING
   10 0 ?do KEPT ALICE PERSON$ s" t1" T$= loop  ASKS atomic@ 1 T=
   s" another scope or another assertion asks again" T-LABEL
   s" api://other/.default" ALICE PERSON$ s" t2" T$=  ASKS atomic@ 2 T=
   KEPT BOB PERSON$ s" t3" T$=  ASKS atomic@ 3 T=
   s" a failed exchange is not kept: the next call asks again" T-LABEL
   3600 ASKING  1 FAIL atomic!
   [: DUE ALICE PERSON$ drop ;] BEARER:E-RESPONSE TTHROWSQ
   0 FAIL atomic!
   DUE ALICE PERSON$ s" t2" T$=  ASKS atomic@ 2 T=
   PERSON-FREED ;

\ The IMDS origin: the test server's own.
: ORIGIN$ ( -- str ) ISSUER$ ;
: GOT$ ( -- str ) GOT VEC:BYTES ;
: IDENTITY ( -- ) ORIGIN$ RESOURCE$ GOT BEARER:IDENTITY-TOKEN ;
: IMDS-ASKING ( n -- ) LIFE ! 0 IMDS-ASKS atomic! ;

\ IDENTITY-TOKEN's token for the resource, copied into slot i.
: IMDS-ASKER ( n -- )
   {: i:n :}
   1 ENTERED atomic-add drop
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   ORIGIN$ RESOURCE$ v BEARER:IDENTITY-TOKEN
   v VEC:BYTES i SAW  v VEC:DELETE  0 TASK:RETURN ;

: IMDS-AT-ONCE ( -- )
   s" IDENTITY-TOKEN from four tasks at once asks once" T-LABEL
   s" https://storage.azure.com/" RESOURCE!
   3600 IMDS-ASKING  0 ENTERED atomic!  1 HOLD atomic!
   [: 0 IMDS-ASKER ;] ASKER-0 TASK:ACTIVATE
   [: 1 IMDS-ASKER ;] ASKER-1 TASK:ACTIVATE
   [: 2 IMDS-ASKER ;] ASKER-2 TASK:ACTIVATE
   [: 3 IMDS-ASKER ;] ASKER-3 TASK:ACTIVATE
   AT-ONCE IMDS-ASKS ALL-ASKING
   0 HOLD atomic!
   AT-ONCE ALL-JOINED
   AT-ONCE 0 ?do i SEEN$ s" i1" T$= loop
   IMDS-ASKS atomic@ 1 T= ;

\ IMDS answering the status makes IDENTITY-TOKEN throw the code.
: IMDS-THROWS ( n n -- )
   {: status:n code:n :}
   status IMDS-STATUS !
   [: IDENTITY ;] code TTHROWSQ ;

: BEARER-IDENTITY ( -- )
   s" IDENTITY-TOKEN appends the IMDS token after the vector's bytes" T-LABEL
   s" https://ossrdbms-aad.database.windows.net" RESOURCE!
   3600 IMDS-ASKING
   GOT 0 VEC:RESIZE  s" pw:" GOT VEC:APPEND
   IDENTITY GOT$ s" pw:i1" T$=  IMDS-ASKS atomic@ 1 T=
   s" a second IDENTITY-TOKEN asks nothing more" T-LABEL
   GOT 0 VEC:RESIZE  IDENTITY GOT$ s" i1" T$=  IMDS-ASKS atomic@ 1 T=
   s" CLIENT! keeps identity tokens" T-LABEL
   COUNT-CLIENT
   GOT 0 VEC:RESIZE  IDENTITY GOT$ s" i1" T$=  IMDS-ASKS atomic@ 1 T=
   s" IDENTITY-TOKEN asks again for a token that lasts LEEWAY-S or less" T-LABEL
   s" https://vault.azure.net/?a=1&b=2+3" RESOURCE!
   30 IMDS-ASKING
   GOT 0 VEC:RESIZE  IDENTITY GOT$ s" i1" T$=
   GOT 0 VEC:RESIZE  IDENTITY GOT$ s" i2" T$=
   IMDS-AT-ONCE
   s" https://management.azure.com/" RESOURCE!
   s" an IMDS 404 is E-UNAVAILABLE" T-LABEL
   404 BEARER:E-UNAVAILABLE IMDS-THROWS
   s" an IMDS 410 is E-UNAVAILABLE" T-LABEL
   410 BEARER:E-UNAVAILABLE IMDS-THROWS
   s" an IMDS 410 past TOKEN-CAP is E-UNAVAILABLE" T-LABEL
   1 IMDS-OVERSIZED !
   410 BEARER:E-UNAVAILABLE IMDS-THROWS
   0 IMDS-OVERSIZED !
   s" an IMDS 400 is E-REJECTED" T-LABEL
   400 BEARER:E-REJECTED IMDS-THROWS
   200 IMDS-STATUS !  GOT 0 VEC:RESIZE ;

\ Two user-assigned identities' client ids.
: CLIENT-A$ ( -- str ) s" 5f1c0e7a-3b2d-4c9e-8a61-0d7e2b4f9c13" ;
: CLIENT-B$ ( -- str ) s" a2d4f6e8-1b3c-4d5e-9f70-8c6b4a2e0d19" ;

\ USER-IDENTITY-TOKEN's token for the identity, appended to GOT.
: USER-IDENTITY ( str -- )
   {: cid:str :}
   ORIGIN$ cid RESOURCE$ GOT BEARER:USER-IDENTITY-TOKEN ;

: BEARER-USER-IDENTITY ( -- )
   s" https://api.botframework.com" RESOURCE!
   3600 IMDS-ASKING
   s" an empty client id is E-OPERAND and asks nothing" T-LABEL
   [: s" " USER-IDENTITY ;] BEARER:E-OPERAND TTHROWSQ  IMDS-ASKS atomic@ 0 T=
   s" USER-IDENTITY-TOKEN asks once with the identity's client_id" T-LABEL
   GOT 0 VEC:RESIZE  CLIENT-A$ USER-IDENTITY GOT$ s" i1" T$=
   IMDS-ASKS atomic@ 1 T=  CLIENT-SENT$ CLIENT-A$ T$=
   s" a token kept for one client id is not handed to a second" T-LABEL
   GOT 0 VEC:RESIZE  CLIENT-B$ USER-IDENTITY GOT$ s" i2" T$=
   IMDS-ASKS atomic@ 2 T=  CLIENT-SENT$ CLIENT-B$ T$=
   s" a user identity's kept token is not handed to IDENTITY-TOKEN" T-LABEL
   GOT 0 VEC:RESIZE  IDENTITY GOT$ s" i3" T$=
   IMDS-ASKS atomic@ 3 T=  CLIENT-SENT @ 0<> TFALSE
   GOT 0 VEC:RESIZE ;

\ Run once the server has stopped: its port is closed.
: BEARER-UNREACHED ( -- )
   s" an endpoint on a closed loopback port is E-TRANSFER" T-LABEL
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   [: OWN-TOKEN drop drop ;] BEARER:E-TRANSFER TTHROWSQ ;

8000001 constant PAST-CURL-INPUT          \ CURL_MAX_INPUT_LENGTH + 1

\ An endpoint of PAST-CURL-INPUT bytes; the caller releases it with
\ MEM:FREE-SPAN.
: LONG-URL ( -- SPAN:span<u8> )
   PAST-CURL-INPUT MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: url :}
   [char] a url SPAN:FILL
   s" http://127.0.0.1:1/" url SPAN:COPY
   url ;

: BEARER-LONG ( -- )
   s" an endpoint libcurl rejects is E-TRANSFER, logged with curl 43"
   T-LABEL
   LONG-URL {: url :}
   url SPAN:$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   [: [: OWN-TOKEN drop drop ;] BEARER:E-TRANSFER TTHROWSQ ;] CAPTURED
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!   \ CLIENT! borrows the URL
   url MEM:FREE-SPAN
   LINES 1 T=
   LINE$ s"  error bearer: token request failed: curl 43: " STR:STARTS-WITH? TTRUE ;


\ The child's stdout read as far as it has written; true once a line ended or
\ the pipe closed.
: LINE? ( -- bool )
   CHILD-OUT @ LINE LINE-U @ + $100 LINE-U @ - SPAN:MAKE read {: k:n :}
   k 0= if true exit then
   k 0 > if k LINE-U +! then
   LINE-U @ 0 > if LINE LINE-U @ + 1- c@ 10 = exit then
   false ;

\ The URL the issuer line names, empty when the child printed none.
: CHILD-URL ( -- str )
   LINE LINE-U @ >str s" issuer " STR:STARTS-WITH? TTRUE
   LINE-U @ 8 - {: u:n :}
   u 0 > if LINE 7 + u >str exit then
   s" " ;

\ The tool's client app asks the child at the URL On-Behalf-Of for the scope
\ with the assertion.
: CHILD-OBO ( str str -- n )
   {: url:str scope:str :}
   FORM-RESET s" client_id=app&client_secret=s3cret" FORM+
   OBO-FORM s" &scope=" FORM+ scope FORM+
   SB-RESET url SB-APPEND s" /token" SB-APPEND
   SB$ FORM-TYPE FORM$ POST-AT ;

\ The answer is Entra's consent_required.
: UNCONSENTED ( n -- )
   400 s" invalid_grant" REJECTED
   BODY$ s" suberror" MEMBER$ s" consent_required" T$= ;

\ The child withholds api://all from app for every person and api://held for
\ user-2 only.
: CHILD-CONSENTS ( str -- )
   {: url:str :}
   s" the tool's --withhold without an oid withholds for every person" T-LABEL
   s" app" LATER ASSERT
   url s" api%3A%2F%2Fall%2F.default" CHILD-OBO UNCONSENTED
   s" the tool's --withhold with an oid withholds for that person only" T-LABEL
   s" app" s" user-2" LATER ASSERT-FOR
   url s" api%3A%2F%2Fheld%2F.default" CHILD-OBO UNCONSENTED
   s" app" LATER ASSERT
   url s" api%3A%2F%2Fheld%2F.default" CHILD-OBO 200 T= ;

\ A process boundary is under test: the tool's command line, its issuer line,
\ its withheld consents and its exit when stdin ends.
: TOOL ( -- )
   s" the tool names its issuer, serves it and exits 0 when stdin ends" T-LABEL
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG
   s" tools/test-issuer.f" PROCESS:ARG
   s" --" PROCESS:ARG
   s" --client" PROCESS:ARG
   s" app" PROCESS:ARG
   s" s3cret" PROCESS:ARG
   s" --withhold" PROCESS:ARG
   s" app" PROCESS:ARG
   s" api://all" PROCESS:ARG
   s" --withhold" PROCESS:ARG
   s" app" PROCESS:ARG
   s" api://held" PROCESS:ARG
   s" user-2" PROCESS:ARG
   0 >FD in-r PROCESS:FD
   1 >FD out-w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   in-r FD>N close
   out-w FD>N close
   out-r PROCESS:NONBLOCK!
   out-r FD>N CHILD-OUT !
   0 LINE-U !
   [: LINE? ;] TEST-WAIT:POLL
   CHILD-URL {: url:str :}
   SB-RESET url SB-APPEND s" /.well-known/openid-configuration" SB-APPEND
   SB$ OPEN-AT FINISH 200 T=
   BODY$ s" issuer" MEMBER$ url T$=
   url CHILD-CONSENTS
   in-w FD>N close
   pid PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   out-r FD>N close ;


\ A sign-in for the public client cli at /oauth2/authorize, without openid or
\ a nonce, with RFC 7636 Appendix B's challenge.
: PLAIN-SIGN-IN ( -- n )
   FORM-RESET s" " URL FORM+
   s" /oauth2/authorize?response_type=code&client_id=cli&redirect_uri=" FORM+ BACK FORM+
   s" &scope=api%3A%2F%2Fup%2Fread&state=st-2" FORM+
   s" &code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM" FORM+
   s" &code_challenge_method=S256" FORM+
   FORM$ GET-HEADED ;

: PLAIN-ASK ( -- n ) s" /oauth2/token" FORM-TYPE FORM$ POST ;

\ cli's refresh at /oauth2/token of the refresh token in ASSERTION.
: PLAIN-REFRESH ( -- n )
   FORM-RESET s" client_id=cli&grant_type=refresh_token&refresh_token=" FORM+
   ASSERTION$ FORM+ PLAIN-ASK ;

variable PLAIN-STATUS               \ the held refresh's status, 0 until it answers

: PLAIN-REFRESHER ( -- ) PLAIN-REFRESH PLAIN-STATUS atomic! 0 TASK:RETURN ;

\ The answer's refresh token is new: not the one in ASSERTION, which it
\ replaces there.
: NEW-RENEWAL ( -- )
   BODY$ s" id_token" MEMBER$ s" " T$=
   BODY$ s" refresh_token" MEMBER$ {: r:str :}
   r STR:LEN 0 > TTRUE
   r ASSERTION$ STR:= TFALSE
   r ASSERTION @ COPY ;

: PLAIN-CODES ( -- )
   s" a public client's code at /oauth2/token answers tokens and no id_token" T-LABEL
   PLAIN-SIGN-IN 302 T=
   LOCATION$ s" http://127.0.0.1:9/back?code=" STR:STARTS-WITH? TTRUE
   LOCATION$ s" &state=st-2" STR:ENDS-WITH? TTRUE
   s" ?code=" SENT$ CODE-BUF @ COPY
   FORM-RESET s" client_id=cli&grant_type=authorization_code&code=" FORM+ CODE$ FORM+
   s" &redirect_uri=" FORM+ BACK FORM+ s" &code_verifier=" FORM+ VERIFIER FORM+
   PLAIN-ASK 200 T=
   BODY$ s" expires_in" MEMBER-INT ISSUED-S T=
   s" " ASSERTION @ COPY NEW-RENEWAL
   ISSUED VERIFIES
   CLAIMS$ s" oid" MEMBER$ s" test-person" T$=
   CLAIMS$ s" azp" MEMBER$ s" cli" T$=
   s" a refresh at /oauth2/token answers a new refresh token REFRESHES counts" T-LABEL
   TEST-ISSUER:REFRESHES {: before:n :}
   PLAIN-REFRESH 200 T=
   NEW-RENEWAL
   TEST-ISSUER:REFRESHES before 1+ T=
   s" a refresh held by HOLD-REFRESHES answers only after RELEASE-REFRESHES" T-LABEL
   TEST-ISSUER:HOLD-REFRESHES
   0 PLAIN-STATUS atomic!
   [: PLAIN-REFRESHER ;] ASKER-0 TASK:ACTIVATE
   [: TEST-ISSUER:REFRESHES before 2 + = ;] TEST-WAIT:POLL
   PLAIN-STATUS atomic@ 0 T=
   TEST-ISSUER:RELEASE-REFRESHES
   1 ALL-JOINED
   PLAIN-STATUS atomic@ 200 T=
   NEW-RENEWAL
   TEST-ISSUER:REFRESHES before 2 + T=
   s" a sign-in at /authorize without openid is still sent back invalid_request" T-LABEL
   FORM-RESET s" " URL FORM+
   s" /authorize?response_type=code&client_id=app&redirect_uri=" FORM+ BACK FORM+
   s" &scope=api%3A%2F%2Fup%2Fread&state=st-1&nonce=n-1" FORM+
   s" &code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM" FORM+
   s" &code_challenge_method=S256" FORM+
   FORM$ GET-HEADED 302 T=
   LOCATION$ s" http://127.0.0.1:9/back?error=invalid_request&state=st-1" T$= ;


\ BEARER:ISSUER! names this server's URL and is rejected while HTTP serves, so
\ the server starts once to take a port and serves again on it.
: SERVE-CASES ( -- )
   TEST-BEARER:NO-BOUNDS
   LOG-INIT
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW BODY !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HEADS !
   s" app" s" s3cr&t+1" s" api://up" TEST-ISSUER:CLIENT+
   s" held" s" h" s" api://held" TEST-ISSUER:CLIENT+
   s" cli" s" " s" " TEST-ISSUER:CLIENT+
   s" app" s" api://held" TEST-ISSUER:WITHHOLD-CONSENT
   s" app" s" api://one" s" user-2" TEST-ISSUER:WITHHOLD-FOR
   HTTP:ROUTES-RESET
   TEST-ISSUER:ROUTES
   s" POST" s" /claim" [: CLAIM-ROUTE ;] HTTP:ROUTE
   s" POST" s" /token-fault" [: FAULT-ROUTE ;] HTTP:ROUTE
   s" POST" s" /token-count" [: COUNT-ROUTE ;] HTTP:ROUTE
   s" GET" s" /metadata/identity/oauth2/token" [: IMDS-ROUTE ;] HTTP:ROUTE
   s" GET" s" /redeem" [: REDEEM-ROUTE ;] HTTP:ROUTE
   s" GET" s" /admit-redeem" [: ADMIT-REDEEM-ROUTE ;] HTTP:ROUTE
   s" POST" s" /person-token" [: PERSON-TOKEN-ROUTE ;] HTTP:ROUTE
   0 SERVE-ON
   ADDRESSES
   HTTP:STOP
   ISSUER$ s" app" KEYS-URL$ BEARER:ISSUER!
   PORT-KEPT @ SERVE-ON
   DISCOVERY KEYS CLIENT-CREDENTIALS CLIENTS REQUESTS OBO CONSENT CODES MINTS PLAIN-CODES
   BEARER-GRANTS PERSON-TOKENS REDEEMS FORGED-REDEEM LONG-REDEEM ADMITTED-REDEEM BEARER-CURRENT BEARER-PERSON BEARER-IDENTITY BEARER-USER-IDENTITY BEARER-FAULTS
   HTTP:STOP
   BEARER-UNREACHED BEARER-LONG
   TOOL ;

T-RESET
SERVE-CASES
T-REPORT

;package
