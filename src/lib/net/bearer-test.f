\ bearer-test.f - BEARER:ADMIT? over a real loopback port: ADMIT? before
\ ISSUER! and ISSUER! or METADATA! while serving, the 503 of a key set that
\ cannot be fetched and its logged line, key selection among an EC key, an encryption key and the
\ token's, the 401 challenges, plain and naming METADATA!'s URL, its scope or
\ both, a METADATA! URL holding a quote or CR LF or lacking the well-known
\ segment and a scope holding a quote or two spaces rejected, ISSUER!, CLIENT!
\ and METADATA! rejecting http but to a loopback IP literal, CLIENT! rejecting a
\ secret holding a control byte, the metadata route's body, malformed tokens,
\ alg none, crit and HS256, repeated member
\ names, aud, iss, exp and nbf, claim strings, CLAIM-HOLDS? on string, scope,
\ number and absent claims and an array holding nested values and an escape,
\ CLAIM-EACH on an array claim, one holding a number, a string claim, an
\ absent claim and outside a request,
\ CLAIM$ after the admitted request, CLAIM$ and CLAIM-HOLDS? in a task it
\ spawns, TOKEN$ in an admitted and a rejected request and outside one,
\ SESSION-OUTCOME, and ADMIT? under a raised head limit, admitting a token past
\ the default head limit,
\ EXPIRES in an admitted request, CLAIM$, CLAIM-HOLDS?, TOKEN$ and EXPIRES
\ after CALLER?'s 403, a kid the cached set lacks answered 503 after a failed
\ refetch and invalid after one that succeeded without it, the refetch
\ window, a cached kid answered while a fetch is in flight, an unknown kid and
\ an empty set waiting for that fetch, a waiter halted during that fetch
\ ending at once, a fetched
\ key set repeating a member rejected, logged and answered 503, while the
\ cached one stays, a fetched answer holding no keys array logged and
\ answered 503, a key whose
\ n is malformed and one that fails the key check each failing only a token
\ naming it, APP!'s
\ rejections, CALLER-KEY outside a request, and CALLER?, PERSON? and
\ CALLER-KEY for a person with no scope, a URI's and two stated, a listed app's
\ v2 and v1 tokens, and tokens of neither, and ISSUER! stated between
\ HTTP:BIND and START, naming the bound port's key set.
\ Run: bin/hb --load src/lib/net/bearer-test.f

require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/string.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/base64.f
require src/lib/json.f
require src/lib/crypto/evp.f
require src/lib/crypto/jws-fixture.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/bearer.f
require src/lib/net/test-bearer.f
require src/lib/reason.f
require src/lib/json/write.f
require src/lib/adt/result.f
require src/lib/time.f
require src/lib/arena.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/test/stderr.f

\ White-box words no public word provides, defined into BEARER-TEST so BEARER's
\ public surface gains nothing.
package BEARER
\ Under KEYS-LOCK: the tasks parked in AWAIT.
: BEARER-TEST:PARKED-N ( -- n )
   0 PARKED @ begin dup NULL-PTR <> while WAITER-NEXT @ swap 1+ swap repeat
   drop ;
: BEARER-TEST:WAITERS ( -- n ) [: BEARER-TEST:PARKED-N ;] LOCKED ;
\ Waits in AWAIT for the fetch in flight, as KEY's wait does.
: BEARER-TEST:AWAIT ( -- ) [: ROUND @ ;] LOCKED AWAIT ;
\ Holds the refetch window open while the quotation runs.
: BEARER-TEST:IN-WINDOW ( [ -- ] -- )
   [: KEYS-AT @ mono-ns 60000 TIME:NS-PER-MS * + KEYS-AT ! ;] LOCKED
   {: was:n :}
   [: was [: KEYS-AT ! ;] LOCKED ;] finally ;
\ Ages the last fetch by the refetch window, so the next lookup is due.
: BEARER-TEST:PAST-WINDOW ( -- )
   [: KEYS-AT @ REFETCH-MS TIME:NS-PER-MS * - KEYS-AT ! ;] LOCKED ;
: BEARER-TEST:ADMITTED-OUTCOME ( -- n ) ADMITTED ;
;package

package BEARER-TEST
private
EXPORT BEARER:SESSION-OUTCOME

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
1000 constant REFETCH-MS            \ BEARER's window between fetches
600 constant LIFE-S                 \ how far past now a current token's exp lies

TYPED-VARIABLE CFG HTTP:config

: CONFIG! ( n -- )
   {: port:n :}
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE ! ;

: SERVE-ON ( n -- )
   CONFIG! CFG HTTP:START ;

$1000 constant CAP
TYPED-VARIABLE BODY ^VEC:vector<u8>
TYPED-VARIABLE HEADS ^VEC:vector<u8>
TYPED-VARIABLE KEY-OUT ^VEC:vector<u8> \ what CALLER-ROUTE answers
TYPED-VARIABLE EACH-OUT ^VEC:vector<u8> \ what EACH-ROUTE answers
10 SPAN-BUFFER: HELD

$4000 constant TOKEN-CAP
TOKEN-CAP SPAN-BUFFER: TOKEN
variable TOKEN-U
TOKEN-CAP $40 + BUFFER: AUTH
variable AUTH-U

: TOKEN$ ( -- str ) TOKEN 0 TOKEN-U @ SPAN:SUB SPAN:$ ;

\ The three key sets /keys answers: SET-ONE at 0, SET-TWO at SET-CAP,
\ SET-THREE at twice SET-CAP.
$800 constant SET-CAP
SET-CAP 3 * SPAN-BUFFER: SETS
variable ONE-U
variable TWO-U
variable THREE-U

$40 constant URL-CAP
URL-CAP BUFFER: KEYS-URL
variable KEYS-URL-U
variable PORT

\ /keys answers 500 (0), SET-ONE (1), SET-TWO (2), SET-TWO once stalled (3),
\ SET-THREE (4) or an object without a keys member (5).
variable MODE
variable HITS                       \ /keys requests served
variable CLAIMED                    \ a claim or token was answered after CALLER?'s 403
variable TOKEN-HELD                 \ TOKEN$ answered true in a request ADMIT? rejected
variable SESSION-CODE               \ what SESSION-OUTCOME threw for TOKEN$
variable SESSION-ANSWER             \ what SESSION-OUTCOME answered for TOKEN$
variable SESSION-HELD               \ TOKEN$ answered true after it
variable EARLY-CODE                 \ what ADMIT? threw before ISSUER!
variable EARLY-SAID                 \ nonzero: that throw's text is ADMIT?'s
variable RELEASED                   \ the test lets the stalled /keys answer
TYPED-VARIABLE PENDING CURL:handle  \ the request ASKER sends
\ ASKER's body, apart from BODY, which the main task's requests fill while
\ ASKER's is stalled.
TYPED-VARIABLE ASKED-BODY ^VEC:vector<u8>
TASK:MIN-STACK TASK:TASK ASKER
\ WAITER sends WAITING while ASKER's fetch is stalled, its body apart from
\ BODY.
TYPED-VARIABLE WAITED-BODY ^VEC:vector<u8>
TYPED-VARIABLE WAITING CURL:handle
TASK:MIN-STACK TASK:TASK WAITER

: VECTORS ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW BODY !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HEADS !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW KEY-OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW EACH-OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ASKED-BODY !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WAITED-BODY ! ;

: BODY$ ( -- str ) BODY @ VEC:BYTES ;
TASK:MIN-STACK TASK:TASK CLAIMER

\ The bytes copied into the span at off; answers the offset past them.
: PUT ( str SPAN:span<u8> n -- n )
   {: s:str span off:n :}
   s STR:LEN {: u:n :}
   s STR:DATA span off u SPAN:SUB SPAN:$ STR:DATA u BYTE-COPY
   off u + ;


: SET+ ( str n -- n ) SETS swap PUT ;

: RSA-KEY+ ( str n -- n )
   {: kid:str off:n :}
   S\" {\"kty\":\"RSA\",\"kid\":\"" off SET+
   kid swap SET+
   S\" \",\"use\":\"sig\",\"alg\":\"RS256\",\"n\":\"" swap SET+
   JWS-FIXTURE:MODULUS$ swap SET+
   S\" \",\"e\":\"" swap SET+
   JWS-FIXTURE:EXPONENT$ swap SET+
   S\" \"}" swap SET+ ;

\ An EC key and an encryption key named a, whose n would not verify, then the
\ signing keys x (n not base64url), y (n 2^2048 - 1, factor 3) and a.
: SET-ONE-FILL ( -- )
   S\" {\"keys\":[{\"kty\":\"EC\",\"kid\":\"a\",\"crv\":\"P-256\",\"x\":\"AA\",\"y\":\"AA\"}," 0 SET+
   S\" {\"kty\":\"RSA\",\"kid\":\"a\",\"use\":\"enc\",\"n\":\"AQAB\",\"e\":\"AQAB\"}," swap SET+
   S\" {\"kty\":\"RSA\",\"kid\":\"x\",\"n\":\"A!\",\"e\":\"AQAB\"}," swap SET+
   S\" {\"kty\":\"RSA\",\"kid\":\"y\",\"n\":\"" swap SET+
   341 0 ?do s" _" swap SET+ loop
   S\" w\",\"e\":\"AQAB\"}," swap SET+
   s" a" swap RSA-KEY+
   s" ]}" swap SET+ ONE-U ! ;

: SET-TWO-FILL ( -- )
   S\" {\"keys\":[" SET-CAP SET+
   s" a" swap RSA-KEY+
   s" ," swap SET+
   s" b" swap RSA-KEY+
   s" ]}" swap SET+ SET-CAP - TWO-U ! ;

\ The signing key c in the first of two keys members, the second empty: a
\ reader keeping either copy fails REPEATED-SET.
: SET-THREE-FILL ( -- )
   S\" {\"keys\":[" SET-CAP 2 * SET+
   s" c" swap RSA-KEY+
   S\" ],\"keys\":[]}" swap SET+ SET-CAP 2 * - THREE-U ! ;

: SET-ONE$ ( -- str ) SETS 0 ONE-U @ SPAN:SUB SPAN:$ ;
: SET-TWO$ ( -- str ) SETS SET-CAP TWO-U @ SPAN:SUB SPAN:$ ;
: SET-THREE$ ( -- str ) SETS SET-CAP 2 * THREE-U @ SPAN:SUB SPAN:$ ;


: CLAIM ( ^JSON:writer str -- ^JSON:writer )
   {: name:str :}
   name BEARER:CLAIM$ {: v:str has:bool :}
   has if name v JSON:WRITE-FIELD-S exit then
   name JSON:WRITE-FIELD-NULL ;

: CLAIMS-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" azp" CLAIM JSON:WRITE-COMMA
   s" oid" CLAIM JSON:WRITE-COMMA
   s" tid" CLAIM
   JSON:WRITE-OBJECT-END ;

: AZP-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" azp" CLAIM JSON:WRITE-OBJECT-END ;

: GUARDED-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? if answer [: CLAIMS-BODY ;] HTTP:JSON! then ;

: TOKEN-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if
      BEARER:TOKEN$ nip bool>n TOKEN-HELD atomic! exit
   then
   BEARER:TOKEN$ {: t:str has:bool :}
   has if answer t HTTP:BODY! else answer s" none" HTTP:BODY! then ;

: SESSION-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   -1 [: drop asked TOKEN$ s" /session" SESSION-OUTCOME ;] catch {: outcome code:n :}
   code SESSION-CODE atomic!
   code 0= if
      outcome SESSION-ANSWER atomic!
      BEARER:TOKEN$ nip bool>n SESSION-HELD atomic!
   then
   answer s" checked" HTTP:BODY! ;

: EXPIRY-BODY ( ^JSON:writer -- ^JSON:writer )
   BEARER:EXPIRES drop JSON:WRITE-INT ;

: EXPIRY-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   BEARER:EXPIRES nip if answer [: EXPIRY-BODY ;] HTTP:JSON! exit then
   answer s" none" HTTP:BODY! ;

: PLAIN-ROUTE ( HTTP:request HTTP:response -- )
   nip [: AZP-BODY ;] HTTP:JSON! ;

: FLAG! ( bool n -- )
   {: at:n :}
   if [char] t else [char] f then >U8
   HELD at 1 SPAN:SUB SPAN:$ STR:DATA c! ;

: HELD! ( str str n -- )
   {: at:n :}
   BEARER:CLAIM-HOLDS? at FLAG! ;

: APP-1? ( str bool -- bool )
   if s" app-1" STR:= else drop false then ;

: ROLES-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   s" azp" BEARER:CLAIM$ {: azp:str found:bool :}
   s" roles" s" Areas.Read" 0 HELD!
   s" roles" s" Areas.Write" 1 HELD!
   s" azp" s" app-1" 2 HELD!
   s" tid" s" 7" 3 HELD!
   s" oid" s" o-1" 4 HELD!
   s" scp" s" b" 5 HELD!
   s" scp" s" c" 6 HELD!
   s" scp" s" d" 7 HELD!
   s" scp" s" a b" 8 HELD!
   azp found APP-1? 9 FLAG!
   answer HELD SPAN:$ HTTP:BODY! ;

\ Appends the element and a bar to EACH-OUT.
: EACH+ ( str -- )
   EACH-OUT @ {: out:^ :}
   out VEC:APPEND s" |" out VEC:APPEND ;

\ The claim's string elements, each with a bar after it, then a semicolon.
: EACHED ( str -- )
   [: EACH+ ;] BEARER:CLAIM-EACH
   s" ;" EACH-OUT @ VEC:APPEND ;

: EACH-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   EACH-OUT @ 0 VEC:RESIZE
   s" roles" EACHED s" azp" EACHED s" none" EACHED
   answer EACH-OUT @ VEC:BYTES HTTP:BODY! ;

: CLAIM-FLAG ( -- )
   s" azp" BEARER:CLAIM$ nip
   s" azp" s" app-1" BEARER:CLAIM-HOLDS? or bool>n TASK:RETURN ;

\ Answers CLAIMER's flag; a throw in CLAIMER answers 500.
: SPAWN-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? 0= if exit then
   ['] CLAIM-FLAG CLAIMER TASK:ACTIVATE
   CLAIMER TASK:JOIN MATCH result
      ok OF 0<> if answer s" true" HTTP:BODY! else answer s" false" HTTP:BODY! then ENDOF
      err OF throw ENDOF
   ;MATCH ;

: CLAIMED! ( -- )
   s" azp" BEARER:CLAIM$ nip
   s" azp" s" app-2" BEARER:CLAIM-HOLDS? or
   BEARER:TOKEN$ nip or BEARER:EXPIRES nip or
   bool>n CLAIMED atomic! ;

: CALLER-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:CALLER? 0= if CLAIMED! exit then
   KEY-OUT @ {: out:^ :}
   out 0 VEC:RESIZE
   BEARER:PERSON? if s" person " else s" app " then out VEC:APPEND
   out BEARER:CALLER-KEY
   answer out VEC:BYTES HTTP:BODY! ;

: STALL ( -- )
   [: RELEASED atomic@ 0<> ;] TEST-WAIT:POLL ;

: KEYS-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   1 HITS atomic-add drop
   MODE atomic@ 0= if answer 500 HTTP:STATUS! exit then
   MODE atomic@ 1 = if answer SET-ONE$ HTTP:BODY! exit then
   MODE atomic@ 4 = if answer SET-THREE$ HTTP:BODY! exit then
   MODE atomic@ 5 = if answer s" {}" HTTP:BODY! exit then
   MODE atomic@ 3 = if STALL then
   answer SET-TWO$ HTTP:BODY! ;

: EARLY-ROUTE ( HTTP:request HTTP:response -- )
   [: 2dup BEARER:ADMIT? drop ;] catch
   {: asked:HTTP:request answer:HTTP:response code:n :}
   code REASON:TEXT$
   s" BEARER:ADMIT? before BEARER:ISSUER!; state the issuer first" STR:=
   bool>n EARLY-SAID atomic!
   code EARLY-CODE atomic! ;


\ A setter's rejection throws: the case cannot make its request on that handle.
: OK ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF drop CURL:E-STATE throw ENDOF
   ;MATCH ;

: URL ( str -- str )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U
   path SB-APPEND SB$ ;

: OPEN ( str -- CURL:handle )
   {: path:str :}
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH {: h:CURL:handle :}
   h path URL CURL:URL! OK h ;

: ADD ( CURL:handle str -- CURL:handle )
   {: h:CURL:handle s:str :}
   h s CURL:HEADER+ OK h ;

: BEARING ( CURL:handle -- CURL:handle ) AUTH AUTH-U @ >str ADD ;

\ The response's status, its body in the emptied vector; -1 for a body past
\ CAP, -2 for a failed transfer.
: TAKEN ( CURL:handle ^VEC:vector<u8> -- n )
   {: h:CURL:handle v:^ :}
   v 0 VEC:RESIZE
   h CAP >LEN v CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH ;

: PERFORM ( CURL:handle -- n )
   {: h:CURL:handle :}
   HEADS @ 0 VEC:RESIZE
   h BODY @ TAKEN {: status:n :}
   status 0 > if h HEADS @ CURL:HEADERS then
   status ;

: FINISH ( CURL:handle -- n )
   {: h:CURL:handle :}
   h PERFORM h CURL:CLEANUP ;

: SEND ( -- n ) s" /claims" OPEN BEARING FINISH ;

: REJECTED ( n str -- )
   {: status:n want:str :}
   SB-RESET s" WWW-Authenticate: " SB-APPEND want SB-APPEND
   13 SB-APPEND-C 10 SB-APPEND-C
   HEADS @ VEC:BYTES SB$ STR:CONTAINS? TTRUE
   BODY @ VEC:COUNT 0 T=
   status 401 T= ;

: CHALLENGED ( n -- ) s" Bearer" REJECTED ;
: INVALID ( n -- ) S\" Bearer error=\"invalid_token\"" REJECTED ;
: NAMED ( n -- )
   S\" Bearer resource_metadata=\"https://bearer-test.example/.well-known/oauth-protected-resource\""
   REJECTED ;
: NAMED-INVALID ( n -- )
   S\" Bearer error=\"invalid_token\", resource_metadata=\"https://bearer-test.example/.well-known/oauth-protected-resource\""
   REJECTED ;
: BOTH ( n -- )
   S\" Bearer resource_metadata=\"https://bearer-test.example/.well-known/oauth-protected-resource/mcp\", scope=\"tender.read tender.write offline_access\""
   REJECTED ;
: BOTH-INVALID ( n -- )
   S\" Bearer error=\"invalid_token\", resource_metadata=\"https://bearer-test.example/.well-known/oauth-protected-resource/mcp\", scope=\"tender.read tender.write offline_access\""
   REJECTED ;
: SCOPED ( n -- ) S\" Bearer scope=\"tender.read tender.write offline_access\"" REJECTED ;
: SCOPED-INVALID ( n -- )
   S\" Bearer error=\"invalid_token\", scope=\"tender.read tender.write offline_access\"" REJECTED ;

: ANSWERED ( n str -- )
   {: status:n want:str :}
   BODY$ want T$=
   status 200 T= ;


: TOKEN+ ( str -- ) TOKEN TOKEN-U @ PUT TOKEN-U ! ;
: DOT+ ( -- ) s" ." TOKEN+ ;

: ENCODED+ ( str -- )
   TOKEN TOKEN-U @ TOKEN-CAP TOKEN-U @ - SPAN:SUB BASE64:ENCODE-URL
   TOKEN-U @ + TOKEN-U ! ;

: AUTHORIZE ( -- )
   s" Authorization: Bearer " {: p:str :}  p STR:LEN {: pu:n :}
   p STR:DATA AUTH pu BYTE-COPY
   TOKEN$ {: t:str :}  t STR:LEN {: tu:n :}
   t STR:DATA AUTH pu + tu BYTE-COPY
   pu tu + AUTH-U ! ;

: SIGNED ( str str -- )
   {: h:str c:str :}
   0 TOKEN-U !
   h ENCODED+ DOT+ c ENCODED+ ;

: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ The signature the quotation appends to a fresh vector, as the token's
\ third segment; the vector is deleted on every path.
: SIGNATURE+ ( [ ^VEC:vector<u8> -- ] -- ) {: sign :}
   NEW-VEC {: v:^ :}
   [: v sign execute  DOT+ v VEC:BYTES ENCODED+ ;]
   [: v VEC:DELETE ;] finally ;

: RS-SIGNS ( ^VEC:vector<u8> -- ) {: v:^ :}
   JWS-FIXTURE:PEM$ TOKEN$ v CRYPTO:RS256-SIGN ;

: HS-SIGNS ( ^VEC:vector<u8> -- ) {: v:^ :}
   JWS-FIXTURE:MODULUS$ TOKEN$ v CRYPTO:HMAC-SHA256 ;

: MINT ( str str -- ) SIGNED [: RS-SIGNS ;] SIGNATURE+ AUTHORIZE ;

: HS-MINT ( str str -- ) SIGNED [: HS-SIGNS ;] SIGNATURE+ AUTHORIZE ;

: UNSIGNED ( str str -- ) SIGNED DOT+ AUTHORIZE ;

: RAW-TOKEN ( str -- ) 0 TOKEN-U ! TOKEN+ AUTHORIZE ;

\ One signature byte changed, away from the last character's padding bits.
: FLIP ( -- )
   TOKEN$ {: t:str :}  t STR:DATA t STR:LEN + 10 - {: at :}
   at c@ [char] A = if [char] B else [char] A then >U8 at c!
   AUTHORIZE ;

: CLAIMS ( str n str -- str )
   {: pre:str exp:n post:str :}
   SB-RESET pre SB-APPEND exp FMT:SB-INT post SB-APPEND SB$ ;

: ISS-AUD ( -- str )
   S\" {\"iss\":\"https://issuer.test\",\"aud\":\"api://bearer-test\",\"exp\":" ;
: WHO ( -- str ) S\" ,\"azp\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" ;
: WANT-WHO ( -- str ) S\" {\"azp\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" ;
: LATER ( -- n ) epoch-seconds LIFE-S + ;
: CURRENT ( -- str ) ISS-AUD LATER WHO CLAIMS ;
: KID-A ( -- str ) S\" {\"alg\":\"RS256\",\"kid\":\"a\"}" ;
: KID-B ( -- str ) S\" {\"alg\":\"RS256\",\"kid\":\"b\"}" ;
: KID-C ( -- str ) S\" {\"alg\":\"RS256\",\"kid\":\"c\"}" ;
: KID-X ( -- str ) S\" {\"alg\":\"RS256\",\"kid\":\"x\"}" ;
: KID-Y ( -- str ) S\" {\"alg\":\"RS256\",\"kid\":\"y\"}" ;

create LOG-PATH PATH-CAP allot      \ a case's stderr capture file
variable LOG-PATH-U
$A constant LF

: LOG-PATH$ ( -- str ) LOG-PATH LOG-PATH-U @ >str ;

: LOG-INIT ( -- )
   s" bearer-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" LOG-PATH FS:JOIN-PATH LOG-PATH-U ! ;

: LINES ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ LF = if 1+ then loop ;

\ The line BEARER logs for a failed key set fetch, after its stamp, into SB:
\ HEAD+ starts it through the arm's text and TAIL+ ends it.
: FETCH-HEAD+ ( str -- )
   {: arm:str :}
   SB-RESET s"  error bearer: key set fetch from " SB-APPEND
   KEYS-URL KEYS-URL-U @ >str SB-APPEND  arm SB-APPEND ;

: FETCH-TAIL+ ( -- )
   s" ; tokens signed by a key not held are not admitted until a fetch"
   SB-APPEND  s"  succeeds; the first such token after " SB-APPEND
   REFETCH-MS FMT:SB-INT  s"  ms fetches again" SB-APPEND ;

: FETCH-LINE$ ( str -- str ) FETCH-HEAD+ FETCH-TAIL+ SB$ ;

\ The quotation run with fd 2 captured, which then holds one line, given to
\ the check.
: ONE-LOGGED ( [ -- ] [ str -- ] -- )
   {: run check :}
   ARENA:NEW {: a:^ :}
   run LOG-PATH$ a STDERR:CAPTURING {: code:n text:str :}
   code 0 T=
   text LINES 1 T=
   text check execute
   a ARENA:RELEASE ;

\ The quotation logs one line, a failed key set fetch's, the arm's text
\ directly before its tail.
: FETCH-LOGGED ( [ -- ] str -- )
   {: run arm:str :}
   run [: arm FETCH-LINE$ STR:CONTAINS? TTRUE ;] ONE-LOGGED ;

\ The text holds a failed key set fetch's head through the arm's text and the
\ name, and ends with its tail.
: CODED ( str str str -- )
   {: text:str arm:str name:str :}
   text arm FETCH-HEAD+ SB$ STR:CONTAINS? TTRUE
   text name STR:CONTAINS? TTRUE
   SB-RESET FETCH-TAIL+ LF SB-APPEND-C
   text SB$ STR:ENDS-WITH? TTRUE ;

\ The quotation logs one line, CODED for the arm and the name.
: FETCH-CODED ( [ -- ] str str -- )
   {: run arm:str name:str :}
   run [: arm name CODED ;] ONE-LOGGED ;

: EMPTY-503 ( n -- )
   {: status:n :}
   BODY @ VEC:COUNT 0 T=
   status 503 T= ;

: UNAVAILABLE ( -- )
   s" a key set that cannot be fetched answers an empty 503 and logs the fetch's status" T-LABEL
   0 MODE atomic!
   [: KID-A CURRENT MINT SEND EMPTY-503 ;] s"  answered 500" FETCH-LOGGED
   HITS atomic@ 1 T=
   s" an empty set inside the failed fetch's window answers 503 and fetches nothing" T-LABEL
   [: SEND 503 T= ;] BEARER-TEST:IN-WINDOW
   HITS atomic@ 1 T= ;

\ A token naming the malformed key x or the key y the check rejects throws in
\ its handler, which answers 500.
: ADMITTED ( -- )
   s" the signing key among an EC, an encryption, a malformed and a rejected key admits a current token" T-LABEL
   1 MODE atomic!
   BEARER-TEST:PAST-WINDOW
   KID-A CURRENT MINT SEND WANT-WHO ANSWERED
   HITS atomic@ 2 T=
   s" a token naming a key whose n is malformed answers 500" T-LABEL
   KID-X CURRENT MINT SEND 500 T=
   s" a token naming a key that fails the key check answers 500" T-LABEL
   KID-Y CURRENT MINT SEND 500 T=
   HITS atomic@ 2 T= ;

: UNKNOWN-KID ( -- )
   s" an unknown kid within the window is invalid and fetches nothing" T-LABEL
   2 MODE atomic!
   KID-B CURRENT MINT [: SEND INVALID ;] BEARER-TEST:IN-WINDOW
   HITS atomic@ 2 T= ;

\ ADMITTED's set, cached, lacks b: a token naming b, as one signed by a key the
\ issuer has rotated in, refetches the set past the window.
: ROTATED ( -- )
   s" a kid the cached set lacks answers 503 once its refetch fails" T-LABEL
   0 MODE atomic!
   BEARER-TEST:PAST-WINDOW
   [: KID-B CURRENT MINT SEND 503 T= ;] s"  answered 500" FETCH-LOGGED
   HITS atomic@ 3 T=
   s" that kid inside the failed fetch's window answers 503 and fetches nothing" T-LABEL
   [: SEND 503 T= ;] BEARER-TEST:IN-WINDOW
   HITS atomic@ 3 T=
   s" a kid the cached set lacks is invalid once a refetch succeeds without it" T-LABEL
   1 MODE atomic!
   BEARER-TEST:PAST-WINDOW
   SEND INVALID
   HITS atomic@ 4 T= ;

: NO-TOKEN ( -- )
   s" no Authorization challenges Bearer" T-LABEL
   s" /claims" OPEN FINISH CHALLENGED
   s" two Authorization headers challenge Bearer" T-LABEL
   KID-A CURRENT MINT
   s" /claims" OPEN BEARING BEARING FINISH CHALLENGED
   s" a Basic Authorization challenges Bearer" T-LABEL
   s" /claims" OPEN s" Authorization: Basic eDp5" ADD FINISH CHALLENGED ;

: MALFORMED ( -- )
   s" a token of one segment is invalid" T-LABEL
   s" e30" RAW-TOKEN SEND INVALID
   s" a token of two segments is invalid" T-LABEL
   s" e30.e30" RAW-TOKEN SEND INVALID
   s" a token of four segments is invalid" T-LABEL
   KID-A CURRENT MINT s" .e30" TOKEN+ AUTHORIZE SEND INVALID
   s" a segment that is not base64url is invalid" T-LABEL
   s" e3!.e30.e30" RAW-TOKEN SEND INVALID
   s" a header that is not an object is invalid" T-LABEL
   s" [1]" CURRENT MINT SEND INVALID
   s" claims that are not an object are invalid" T-LABEL
   KID-A s" []" MINT SEND INVALID
   s" claims that are not JSON are invalid" T-LABEL
   KID-A S\" {\"iss\"" MINT SEND INVALID ;

: SIGNATURES ( -- )
   s" a changed signature byte is invalid" T-LABEL
   KID-A CURRENT MINT FLIP SEND INVALID
   s" alg none is invalid" T-LABEL
   S\" {\"alg\":\"none\",\"kid\":\"a\"}" CURRENT UNSIGNED SEND INVALID
   s" alg none over a valid RS256 signature is invalid" T-LABEL
   S\" {\"alg\":\"none\",\"kid\":\"a\"}" CURRENT MINT SEND INVALID
   s" a header with crit is invalid" T-LABEL
   S\" {\"alg\":\"RS256\",\"kid\":\"a\",\"crit\":[\"urn:x\"],\"urn:x\":1}" CURRENT MINT
   SEND INVALID
   s" HS256 keyed with the public modulus is invalid" T-LABEL
   S\" {\"alg\":\"HS256\",\"kid\":\"a\"}" CURRENT HS-MINT SEND INVALID
   s" a header repeating kid is invalid" T-LABEL
   S\" {\"alg\":\"RS256\",\"kid\":\"a\",\"kid\":\"b\"}" CURRENT MINT SEND INVALID ;

: AUDIENCES ( -- )
   s" an aud array holding the audience is admitted" T-LABEL
   KID-A
   S\" {\"iss\":\"https://issuer.test\",\"aud\":[\"other\",\"api://bearer-test\"],\"exp\":"
   LATER WHO CLAIMS MINT SEND WANT-WHO ANSWERED
   s" an aud array without the audience is invalid" T-LABEL
   KID-A S\" {\"iss\":\"https://issuer.test\",\"aud\":[\"other\"],\"exp\":"
   LATER WHO CLAIMS MINT SEND INVALID
   s" an aud string holding the audience among other words is invalid" T-LABEL
   KID-A S\" {\"iss\":\"https://issuer.test\",\"aud\":\"api://bearer-test other\",\"exp\":"
   LATER WHO CLAIMS MINT SEND INVALID
   s" another aud is invalid" T-LABEL
   KID-A S\" {\"iss\":\"https://issuer.test\",\"aud\":\"other\",\"exp\":"
   LATER WHO CLAIMS MINT SEND INVALID
   s" another iss is invalid" T-LABEL
   KID-A S\" {\"iss\":\"https://other.test\",\"aud\":\"api://bearer-test\",\"exp\":"
   LATER WHO CLAIMS MINT SEND INVALID
   s" claims repeating iss are invalid" T-LABEL
   KID-A
   S\" {\"iss\":\"https://issuer.test\",\"iss\":\"https://other.test\",\"aud\":\"api://bearer-test\",\"exp\":"
   LATER WHO CLAIMS MINT SEND INVALID ;

\ exp a second inside the leeway, sent within one epoch second: the server's
\ now is the one the token was minted at.
: EDGE-TRY ( n -- n bool )
   drop epoch-seconds {: was:n :}
   KID-A ISS-AUD was 59 - WHO CLAIMS MINT SEND
   epoch-seconds was = ;

: TIMES ( -- )
   s" exp at the leeway's edge is invalid" T-LABEL
   KID-A ISS-AUD epoch-seconds 60 - WHO CLAIMS MINT SEND INVALID
   s" exp a second inside the leeway is admitted" T-LABEL
   0 [: EDGE-TRY ;] TEST-WAIT:POLL WANT-WHO ANSWERED
   s" nbf beyond the leeway is invalid" T-LABEL
   SB-RESET ISS-AUD SB-APPEND LATER FMT:SB-INT
   S\" ,\"nbf\":" SB-APPEND epoch-seconds 120 + FMT:SB-INT WHO SB-APPEND
   KID-A SB$ MINT SEND INVALID
   s" exp as a string is invalid" T-LABEL
   SB-RESET
   S\" {\"iss\":\"https://issuer.test\",\"aud\":\"api://bearer-test\",\"exp\":\"" SB-APPEND
   LATER FMT:SB-INT S\" \"" SB-APPEND WHO SB-APPEND
   KID-A SB$ MINT SEND INVALID ;

: STRINGS ( -- )
   s" an escaped claim string is answered decoded" T-LABEL
   KID-A ISS-AUD LATER
   S\" ,\"azp\":\"app-1\\\"x\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" CLAIMS MINT SEND
   S\" {\"azp\":\"app-1\\\"x\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" ANSWERED
   s" absent and non-string claims answer false" T-LABEL
   KID-A ISS-AUD LATER S\" ,\"azp\":\"app-1\",\"tid\":7}" CLAIMS MINT SEND
   S\" {\"azp\":\"app-1\",\"oid\":null,\"tid\":null}" ANSWERED ;

: HOLDINGS ( -- )
   s" CLAIM-HOLDS? finds a string as a claim, a word of a scope or an array element past nested values, decoded, and nothing else, and leaves CLAIM$'s answer" T-LABEL
   KID-A ISS-AUD LATER
   S\" ,\"azp\":\"app-1\",\"roles\":[{\"r\":\"Areas.Write\"},[\"Areas.Write\"],\"Areas\\u002eRead\"],\"tid\":7,\"scp\":\"a b c\"}"
   CLAIMS MINT s" /roles" OPEN BEARING FINISH s" tftffttfft" ANSWERED ;

: ROLES ( str -- str )
   {: roles:str :}
   SB-RESET ISS-AUD SB-APPEND LATER FMT:SB-INT
   S\" ,\"azp\":\"app-1\",\"roles\":" SB-APPEND
   roles SB-APPEND S\" }" SB-APPEND SB$ ;

: EACHES ( -- )
   s" CLAIM-EACH runs on each element of an array claim in order" T-LABEL
   KID-A S\" [\"a\",\"b c\",\"d\"]" ROLES MINT
   s" /each" OPEN BEARING FINISH s" a|b c|d|;;;" ANSWERED
   s" CLAIM-EACH skips an element that is no string" T-LABEL
   KID-A S\" [\"a\",1,\"b\"]" ROLES MINT
   s" /each" OPEN BEARING FINISH s" a|b|;;;" ANSWERED
   s" CLAIM-EACH outside a request runs nothing" T-LABEL
   EACH-OUT @ 0 VEC:RESIZE
   s" roles" EACHED EACH-OUT @ VEC:BYTES s" ;" T$= ;

\ The unguarded route on the admitted request's kept-alive connection, which
\ the same connection task serves.
: STALE-CLAIM ( -- )
   s" CLAIM$ after the admitted request answers false" T-LABEL
   KID-A CURRENT MINT
   s" /claims" OPEN BEARING {: h:CURL:handle :}
   h PERFORM WANT-WHO ANSWERED
   h s" /plain" URL CURL:URL! OK
   h PERFORM S\" {\"azp\":null}" ANSWERED
   h CURL:CLEANUP ;

: SPAWNED-CLAIM ( -- )
   s" CLAIM$ and CLAIM-HOLDS? in a task the admitted request spawns answer false" T-LABEL
   KID-A CURRENT MINT s" /spawn" OPEN BEARING FINISH s" false" ANSWERED ;

: PRESENTED-TOKEN ( -- )
   s" TOKEN$ answers the admitted request's token as presented" T-LABEL
   KID-A CURRENT MINT s" /token" OPEN BEARING FINISH TOKEN$ ANSWERED
   s" TOKEN$ in a request ADMIT? rejects answers false" T-LABEL
   1 TOKEN-HELD atomic!
   FLIP s" /token" OPEN BEARING FINISH INVALID
   TOKEN-HELD atomic@ 0 T=
   s" TOKEN$ outside a request answers false and an empty string" T-LABEL
   BEARER:TOKEN$ TFALSE STR:LEN 0 T= ;

\ WHO's claims after a pad claim of PAD-U bytes: a token holding them is past
\ 7 KiB.
$1C00 constant PAD-U
PAD-U $80 + SPAN-BUFFER: LONG-WHO
variable LONG-WHO-U

: LONG-WHO-FILL ( -- )
   S\" ,\"pad\":\"" LONG-WHO 0 PUT {: from:n :}
   [char] x LONG-WHO from PAD-U SPAN:SUB SPAN:FILL
   S\" \"" LONG-WHO from PAD-U + PUT {: rest:n :}
   WHO LONG-WHO rest PUT LONG-WHO-U ! ;

: LONG-WHO$ ( -- str ) LONG-WHO 0 LONG-WHO-U @ SPAN:SUB SPAN:$ ;

: LONG-MINT ( -- ) KID-A ISS-AUD LATER LONG-WHO$ CLAIMS MINT ;

: LONG-SESSION ( -- )
   s" SESSION-OUTCOME admits a token past 7 KiB, throws nothing and leaves TOKEN$ true" T-LABEL
   LONG-MINT
   TOKEN-U @ PAD-U > TTRUE
   -1 SESSION-CODE atomic!  -1 SESSION-ANSWER atomic!  0 SESSION-HELD atomic!
   s" /session" OPEN FINISH s" checked" ANSWERED
   SESSION-CODE atomic@ 0 T=
   SESSION-ANSWER atomic@ BEARER-TEST:ADMITTED-OUTCOME T=
   SESSION-HELD atomic@ 0<> TTRUE ;

\ The default head limit answers 431 before ADMIT? could read this header, so
\ the case has a start of its own, its head limit past the token.
: LONG-HEADER ( -- )
   HTTP:HEAD-CAP {: was:n :}
   TOKEN-CAP $1000 + HTTP:HEAD-CAP!
   PORT @ SERVE-ON
   s" ADMIT? admits a header token past 7 KiB and CLAIM$ answers its claims" T-LABEL
   LONG-MINT SEND WANT-WHO ANSWERED
   HTTP:STOP
   was HTTP:HEAD-CAP! ;

: EXPIRY ( -- )
   s" EXPIRES answers the admitted request's exp" T-LABEL
   LATER {: exp:n :}
   KID-A ISS-AUD exp WHO CLAIMS MINT
   s" /expiry" OPEN BEARING FINISH exp FMT:INT$ ANSWERED ;

: SENT ( CURL:handle ^VEC:vector<u8> -- n )
   {: h:CURL:handle v:^ :}
   h v TAKEN h CURL:CLEANUP ;

: ASK ( -- ) PENDING @ ASKED-BODY @ SENT TASK:RETURN ;

: WAIT-ASK ( -- ) WAITING @ WAITED-BODY @ SENT TASK:RETURN ;

\ Sends AUTH's request from WAITER and releases the stalled /keys once
\ BEARER counts it as a waiter or it has been answered.
: HOLD ( -- )
   s" /claims" OPEN BEARING WAITING !
   ['] WAIT-ASK WAITER TASK:ACTIVATE
   [: WAITER TASK:DONE? BEARER-TEST:WAITERS 0 > or ;] TEST-WAIT:POLL
   1 RELEASED atomic! ;

: ASKED ( -- )
   ASKER TASK:JOIN MATCH result
      ok OF 200 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   ASKED-BODY @ VEC:BYTES WANT-WHO T$= ;

: WAITED ( -- )
   WAITER TASK:JOIN MATCH result
      ok OF 200 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   WAITED-BODY @ VEC:BYTES WANT-WHO T$= ;

: WINDOW ( -- )
   s" a fetch in flight does not delay a cached kid" T-LABEL
   BEARER-TEST:PAST-WINDOW
   3 MODE atomic!
   KID-B CURRENT MINT s" /claims" OPEN BEARING PENDING !
   ['] ASK ASKER TASK:ACTIVATE
   [: HITS atomic@ 5 = ;] TEST-WAIT:POLL
   KID-A CURRENT MINT SEND WANT-WHO ANSWERED
   2 MODE atomic!                      \ a second fetch would answer set two at once
   KID-B CURRENT MINT HOLD
   s" past the window an unknown kid refetches and the new set admits it" T-LABEL
   ASKED
   s" an unknown kid sent while a fetch is in flight waits for it and is admitted" T-LABEL
   WAITED
   HITS atomic@ 5 T= ;

\ HALTEE waits for the stalled fetch until it is halted.
TASK:MIN-STACK TASK:TASK HALTEE

\ A task waiting for the fetch in flight, ASKER's stalled one, is halted: it
\ ends with no answer and leaves no waiter behind.
: HALTED-WAIT ( -- )
   s" a waiter halted while the fetch it waits for stalls ends at once" T-LABEL
   ['] BEARER-TEST:AWAIT HALTEE TASK:ACTIVATE
   [: BEARER-TEST:WAITERS 0 > ;] TEST-WAIT:POLL
   HALTEE TASK:HALT
   HALTEE TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH
   E-TASK-NO-RESULT T=
   BEARER-TEST:WAITERS 0 T= ;

\ ISSUER! has emptied the key set, as a new server process holds it.
: FRESH ( -- )
   0 RELEASED atomic!
   3 MODE atomic!
   KID-A CURRENT MINT s" /claims" OPEN BEARING PENDING !
   ['] ASK ASKER TASK:ACTIVATE
   [: HITS atomic@ 6 = ;] TEST-WAIT:POLL
   HALTED-WAIT
   KID-A CURRENT MINT HOLD
   s" with an empty set the first token's fetch admits it" T-LABEL
   ASKED
   s" with an empty set a token sent while that fetch is in flight waits and is admitted" T-LABEL
   WAITED
   HITS atomic@ 6 T= ;

\ SERVE-CASES states MCP$ and SCOPE$ for this run: challenges name both.
: REPEATED-SET ( -- )
   s" a fetched key set naming a member twice is not accepted, logged, and its kid answers 503" T-LABEL
   BEARER-TEST:PAST-WINDOW
   4 MODE atomic!
   [: KID-C CURRENT MINT SEND 503 T= ;]
   s" : answer not read as JSON: " s" JSON:E-MEMBER" FETCH-CODED
   HITS atomic@ 7 T=
   s" the cached key set stays after a fetched one is rejected" T-LABEL
   KID-A CURRENT MINT SEND WANT-WHO ANSWERED
   HITS atomic@ 7 T= ;

\ REPEATED-SET's set was rejected, so the cached set still lacks c.
: KEYS-ABSENT ( -- )
   s" a fetched answer holding no keys array is logged, and its kid answers 503"
   T-LABEL
   BEARER-TEST:PAST-WINDOW
   5 MODE atomic!
   [: KID-C CURRENT MINT SEND 503 T= ;]
   S\" : answer holds no \"keys\" array" FETCH-LOGGED
   HITS atomic@ 8 T= ;

: METADATA$ ( -- str ) s" https://bearer-test.example/.well-known/oauth-protected-resource" ;
: MCP$ ( -- str ) s" https://bearer-test.example/.well-known/oauth-protected-resource/mcp" ;
: REPLACED$ ( -- str ) s" https://replaced.test/.well-known/oauth-protected-resource" ;
: SCOPE$ ( -- str ) s" tender.read tender.write" ;
: OFFLINE$ ( -- str ) s" tender.read tender.write offline_access" ;

\ The issuer's current token with these claims more, sent to CALLER-ROUTE.
: CALL ( str -- n )
   {: more:str :}
   KID-A ISS-AUD LATER more CLAIMS MINT
   s" /caller" OPEN BEARING FINISH ;

: FORBIDDEN ( n -- )
   {: status:n :}
   BODY$ s" caller_rejected" STR:CONTAINS? TTRUE
   status 403 T= ;

: PERSON ( -- str ) s" person entra:t-1:o-1" ;
: APP ( -- str ) s" app app:t-1:app-1" ;

\ The text of the last E-HTTP-STATE is the span.
: STATE-SAID ( str -- ) E-HTTP-STATE REASON:TEXT$ swap T$= ;

\ The text of the last E-OPERAND is the span.
: SAID ( str -- ) BEARER:E-OPERAND REASON:TEXT$ swap T$= ;

: APP-CASES ( -- )
   s" APP! rejects an empty id" T-LABEL
   [: s" " BEARER:APP! ;] BEARER:E-OPERAND TTHROWSQ
   s" APP!'s id ``: expected bytes $21 to $7E, at least one, found nothing; state the app's client id"
   SAID
   s" APP! rejects an id with a space" T-LABEL
   [: s" app-1 app-2" BEARER:APP! ;] BEARER:E-OPERAND TTHROWSQ
   s" APP!'s id `app-1 app-2`: expected bytes $21 to $7E, at least one, found byte $20 at offset 5; state the app's client id alone"
   SAID
   s" CALLER-KEY outside a request throws E-HTTP-STATE" T-LABEL
   [: KEY-OUT @ BEARER:CALLER-KEY ;] E-HTTP-STATE TTHROWSQ
   s" BEARER:CALLER-KEY outside an admitted request of a person or a listed app; call it once BEARER:CALLER? answers true"
   STATE-SAID
   s" app-0" BEARER:APP!
   s" app-1" BEARER:APP! ;

\ With no scope stated.
: CALLERS ( -- )
   s" with no scope stated an scp makes a person" T-LABEL
   S\" ,\"azp\":\"app-2\",\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"any\"}" CALL
   PERSON ANSWERED
   s" no scp and a listed azp is that app" T-LABEL
   S\" ,\"azp\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" CALL APP ANSWERED
   s" a v1 token's appid is the other listed app" T-LABEL
   S\" ,\"appid\":\"app-0\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" CALL
   s" app app:t-1:app-0" ANSWERED
   s" no scp and an unlisted azp is forbidden" T-LABEL
   1 CLAIMED atomic!
   S\" ,\"azp\":\"app-2\",\"appid\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\"}" CALL
   FORBIDDEN
   s" CLAIM$, CLAIM-HOLDS?, TOKEN$ and EXPIRES after a 403 answer false" T-LABEL
   CLAIMED atomic@ 0 T=
   s" an empty oid or tid is forbidden" T-LABEL
   S\" ,\"azp\":\"app-2\",\"oid\":\"\",\"tid\":\"t-1\",\"scp\":\"any\"}" CALL FORBIDDEN
   S\" ,\"oid\":\"o-1\",\"tid\":\"\",\"scp\":\"any\"}" CALL FORBIDDEN
   S\" ,\"azp\":\"app-1\",\"oid\":\"o-1\"}" CALL FORBIDDEN
   s" a tid or oid that is no id is forbidden" T-LABEL
   S\" ,\"oid\":\" \",\"tid\":\"t-1\",\"scp\":\"any\"}" CALL FORBIDDEN
   S\" ,\"oid\":\"o-1\",\"tid\":\"t\\u0000\",\"scp\":\"any\"}" CALL FORBIDDEN
   S\" ,\"azp\":\"app-1\",\"tid\":\"t\xC3\xA9\"}" CALL FORBIDDEN
   s" an scp that is no string is neither kind's" T-LABEL
   S\" ,\"azp\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":[\"any\"]}" CALL
   FORBIDDEN
   s" CALLER? leaves a 401 to ADMIT?" T-LABEL
   s" /caller" OPEN FINISH CHALLENGED ;

: TWO-SCOPES ( -- )
   s" an scp holding both stated scopes among others is a person's" T-LABEL
   S\" ,\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"a tender.write tender.read b\"}" CALL
   PERSON ANSWERED
   s" an scp lacking one of two stated scopes is forbidden" T-LABEL
   S\" ,\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"tender.read\"}" CALL FORBIDDEN ;

: URI-SCOPE ( -- )
   s" an scp naming a URI scope's last part is a person's" T-LABEL
   S\" ,\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"access_as_user\"}" CALL
   PERSON ANSWERED
   s" a person's token whose scp lacks the scope is forbidden" T-LABEL
   S\" ,\"azp\":\"app-2\",\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"other\"}" CALL
   FORBIDDEN
   s" a listed app's token with an scp lacking the scope is forbidden" T-LABEL
   S\" ,\"azp\":\"app-1\",\"oid\":\"o-1\",\"tid\":\"t-1\",\"scp\":\"other\"}" CALL
   FORBIDDEN ;

: METADATA-SCOPE ( -- )
   s" with a URL and a scope no Authorization challenges Bearer naming both" T-LABEL
   s" /claims" OPEN FINISH BOTH
   s" with a URL and a scope a changed signature byte is invalid, naming both" T-LABEL
   KID-A CURRENT MINT FLIP SEND BOTH-INVALID
   s" the metadata route names the resource below the well-known segment, the issuer and the scopes" T-LABEL
   s" /.well-known/oauth-protected-resource/mcp" OPEN FINISH
   S\" {\"resource\":\"https://bearer-test.example/mcp\",\"authorization_servers\":[\"https://issuer.test\"],\"scopes_supported\":[\"tender.read\",\"tender.write\",\"offline_access\"]}"
   ANSWERED ;

: SCOPE-ONLY ( -- )
   s" with only a scope, which names offline_access, no Authorization challenges Bearer naming it once" T-LABEL
   s" /claims" OPEN FINISH SCOPED
   s" with only a scope a changed signature byte is invalid, naming the scope" T-LABEL
   KID-A CURRENT MINT FLIP SEND SCOPED-INVALID ;

: METADATA ( -- )
   s" with METADATA! no Authorization challenges Bearer naming the metadata" T-LABEL
   s" /claims" OPEN FINISH NAMED
   s" with METADATA! a changed signature byte is invalid, naming the metadata" T-LABEL
   KID-A CURRENT MINT FLIP SEND NAMED-INVALID
   s" the metadata route names the authority with no path, and no scopes_supported for an empty scope" T-LABEL
   s" /.well-known/oauth-protected-resource" OPEN FINISH
   S\" {\"resource\":\"https://bearer-test.example\",\"authorization_servers\":[\"https://issuer.test\"]}"
   ANSWERED ;

: NAMED-HOST$ ( -- str ) s" http://bearer-test.example/keys" ;
: LOCALHOST$ ( -- str ) s" http://localhost:8080/keys" ;
: V4$ ( -- str ) s" http://127.0.0.1:8080/keys" ;
: V6$ ( -- str ) s" http://[::1]:8080/keys" ;
: SECURE$ ( -- str ) s" https://bearer-test.example/keys" ;

: ISSUED-AT ( str -- )
   {: url:str :}
   s" https://issuer.test" s" api://bearer-test" url BEARER:ISSUER! ;

: CLIENT-AT ( str -- ) s" app" s" " BEARER:CLIENT! ;

\ Leaves ISSUER! and CLIENT! stating SECURE$.
: URL-CASES ( -- )
   s" ISSUER! rejects an http URL to a named host" T-LABEL
   [: NAMED-HOST$ ISSUED-AT ;] BEARER:E-OPERAND TTHROWSQ
   s" ISSUER!'s key set URL `http://bearer-test.example/keys`: expected https, or http to a loopback IP literal, found http to bearer-test.example; use https"
   SAID
   s" ISSUER! rejects http://localhost" T-LABEL
   [: LOCALHOST$ ISSUED-AT ;] BEARER:E-OPERAND TTHROWSQ
   s" ISSUER! rejects an http iss to a named host" T-LABEL
   [: s" http://bearer-test.example" s" api://bearer-test" SECURE$ BEARER:ISSUER! ;]
   BEARER:E-OPERAND TTHROWSQ
   s" ISSUER! passes URI's rejection of user information" T-LABEL
   [: s" http://127.0.0.1@evil.example/keys" ISSUED-AT ;] E-URI-HOST TTHROWSQ
   s" CLIENT! rejects an http URL to a named host" T-LABEL
   [: NAMED-HOST$ CLIENT-AT ;] BEARER:E-OPERAND TTHROWSQ
   s" CLIENT! rejects http://localhost" T-LABEL
   [: LOCALHOST$ CLIENT-AT ;] BEARER:E-OPERAND TTHROWSQ
   s" CLIENT! rejects a secret ending in a line end" T-LABEL
   [: SECURE$ s" app" s\" secret\n" BEARER:CLIENT! ;] BEARER:E-OPERAND TTHROWSQ
   s" CLIENT!'s client secret (hidden): expected bytes $20 to $7E, found (hidden) at offset 6; remove it, as the line end a pasted or piped value keeps"
   SAID
   s" ISSUER! and CLIENT! accept http to 127.0.0.1 and [::1], and https" T-LABEL
   V4$ ISSUED-AT V6$ ISSUED-AT SECURE$ ISSUED-AT
   V4$ CLIENT-AT V6$ CLIENT-AT SECURE$ CLIENT-AT ;

: METADATA-AT ( str -- ) SCOPE$ BEARER:METADATA! ;

: METADATA-ACCEPTS ( -- )
   s" METADATA! accepts http to 127.0.0.1 and [::1]" T-LABEL
   s" http://127.0.0.1:8080/.well-known/oauth-protected-resource" METADATA-AT
   s" http://[::1]:8080/.well-known/oauth-protected-resource/mcp" METADATA-AT ;

: METADATA-REJECTS ( -- )
   s" METADATA! rejects an http URL to a named host" T-LABEL
   [: s" http://bearer-test.example/.well-known/oauth-protected-resource" METADATA-AT ;]
   BEARER:E-OPERAND TTHROWSQ
   s" METADATA! rejects http://localhost" T-LABEL
   [: s" http://localhost:8080/.well-known/oauth-protected-resource" METADATA-AT ;]
   BEARER:E-OPERAND TTHROWSQ
   s" METADATA! rejects a URL without the well-known segment" T-LABEL
   [: s" https://bearer-test.example/mcp" METADATA-AT ;] BEARER:E-OPERAND TTHROWSQ
   s" METADATA!'s URL `https://bearer-test.example/mcp`: expected `/.well-known/oauth-protected-resource` right after the authority, found `/mcp`; insert it before the resource's path"
   SAID ;


: ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /early" [: EARLY-ROUTE ;] HTTP:ROUTE
   s" GET" s" /claims" [: GUARDED-ROUTE ;] HTTP:ROUTE
   s" GET" s" /caller" [: CALLER-ROUTE ;] HTTP:ROUTE
   s" GET" s" /plain" [: PLAIN-ROUTE ;] HTTP:ROUTE
   s" GET" s" /token" [: TOKEN-ROUTE ;] HTTP:ROUTE
   s" GET" s" /session" [: SESSION-ROUTE ;] HTTP:ROUTE
   s" GET" s" /expiry" [: EXPIRY-ROUTE ;] HTTP:ROUTE
   s" GET" s" /spawn" [: SPAWN-ROUTE ;] HTTP:ROUTE
   s" GET" s" /roles" [: ROLES-ROUTE ;] HTTP:ROUTE
   s" GET" s" /each" [: EACH-ROUTE ;] HTTP:ROUTE
   s" GET" s" /keys" [: KEYS-ROUTE ;] HTTP:ROUTE
   s" GET" s" /.well-known/oauth-protected-resource" [: BEARER:RESOURCE-METADATA ;] HTTP:ROUTE
   s" GET" s" /.well-known/oauth-protected-resource/mcp" [: BEARER:RESOURCE-METADATA ;]
   HTTP:ROUTE ;

\ KEYS-URL holds the URL of /keys on the port the server is bound to.
: KEEP-KEYS-URL ( -- )
   s" /keys" URL {: keys:str :}  keys STR:LEN {: u:n :}
   keys STR:DATA KEYS-URL u BYTE-COPY u KEYS-URL-U ! ;

: EARLY ( -- )
   0 SERVE-ON
   s" ADMIT? before ISSUER! throws E-HTTP-STATE" T-LABEL
   s" /early" OPEN FINISH drop
   EARLY-CODE atomic@ E-HTTP-STATE T=
   EARLY-SAID atomic@ 0<> TTRUE
   s" ISSUER! while HTTP serves throws E-HTTP-STATE" T-LABEL
   [: s" a" s" b" s" c" BEARER:ISSUER! ;] E-HTTP-STATE TTHROWSQ
   s" BEARER:ISSUER! while HTTP serves; call it before HTTP:START or after HTTP:STOP"
   STATE-SAID
   s" METADATA! while HTTP serves throws E-HTTP-STATE" T-LABEL
   [: METADATA$ SCOPE$ BEARER:METADATA! ;] E-HTTP-STATE TTHROWSQ
   s" BEARER:METADATA! while HTTP serves; call it before HTTP:START or after HTTP:STOP"
   STATE-SAID
   s" APP! while HTTP serves throws E-HTTP-STATE" T-LABEL
   [: s" app-2" BEARER:APP! ;] E-HTTP-STATE TTHROWSQ
   s" BEARER:APP! while HTTP serves; call it before HTTP:START or after HTTP:STOP"
   STATE-SAID
   HTTP:STOP ;

: ISSUE ( -- )
   s" https://issuer.test" s" api://bearer-test" KEYS-URL KEYS-URL-U @ >str
   BEARER:ISSUER! ;

\ BIND holds the port 0 chose before START, so ISSUER! names the server's own
\ key set between the two, with no second bind; later starts reuse the port.
: SERVE-CASES ( -- )
   TEST-BEARER:NO-BOUNDS
   VECTORS
   LOG-INIT
   SET-ONE-FILL SET-TWO-FILL SET-THREE-FILL LONG-WHO-FILL
   ROUTES
   EARLY
   0 CONFIG! CFG HTTP:BIND
   HTTP:PORT PORT !
   KEEP-KEYS-URL
   ISSUE
   \ Empty texts after a stated URL and scope restore the plain challenges,
   \ which CHALLENGED and INVALID assert.
   METADATA$ SCOPE$ BEARER:METADATA!
   s" " s" " BEARER:METADATA!
   APP-CASES
   CFG HTTP:START
   UNAVAILABLE ADMITTED UNKNOWN-KID ROTATED NO-TOKEN MALFORMED SIGNATURES AUDIENCES
   TIMES STRINGS HOLDINGS EACHES STALE-CLAIM SPAWNED-CLAIM PRESENTED-TOKEN
   LONG-SESSION
   EXPIRY
   WINDOW
   CALLERS
   HTTP:STOP
   LONG-HEADER
   URL-CASES
   ISSUE
   \ METADATA! is rejected while serving, so its challenges are immutable
   \ configuration for a server's run: each statement gets a start of its own.
   MCP$ SCOPE$ BEARER:METADATA!
   PORT @ SERVE-ON
   FRESH REPEATED-SET KEYS-ABSENT METADATA-SCOPE TWO-SCOPES
   HTTP:STOP
   s" " OFFLINE$ BEARER:METADATA!
   PORT @ SERVE-ON
   SCOPE-ONLY
   HTTP:STOP
   s" " s" api://bearer-test/access_as_user" BEARER:METADATA!
   PORT @ SERVE-ON
   URI-SCOPE
   HTTP:STOP
   METADATA-ACCEPTS
   \ The second statement replaces the first.
   REPLACED$ SCOPE$ BEARER:METADATA!
   METADATA$ s" " BEARER:METADATA!
   \ A rejected call installs neither of its texts: METADATA$'s challenges stay
   \ in force, as METADATA asserts.
   s" METADATA! with a quote in its URL throws E-OPERAND" T-LABEL
   [: s\" https://bearer-test.example/.well-known/oauth-protected-resource/\"x"
      SCOPE$ BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   s" METADATA! with CR LF in its URL throws E-OPERAND" T-LABEL
   [: s\" https://bearer-test.example/.well-known/oauth-protected-resource/\r\nX-Injected: 1"
      SCOPE$ BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   s" METADATA! with a brace in its URL throws E-OPERAND" T-LABEL
   [: s" https://bearer-test.example/.well-known/oauth-protected-resource/{x}"
      SCOPE$ BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   s" METADATA! with a byte above $7E in its URL throws E-OPERAND" T-LABEL
   [: s\" https://bearer-test.example/.well-known/oauth-protected-resource/\xFF"
      SCOPE$ BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   s" METADATA! with a quote in its scope throws E-OPERAND" T-LABEL
   [: REPLACED$ s\" tender.read \"x" BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   S\" METADATA!'s scope `tender.read \"x`: expected tokens of printable ASCII but quote and backslash, one space apart, found byte $22 at offset 12; remove it"
   SAID
   s" METADATA! with two spaces between scope tokens throws E-OPERAND" T-LABEL
   [: REPLACED$ s" tender.read  tender.write" BEARER:METADATA! ;] BEARER:E-OPERAND TTHROWSQ
   METADATA-REJECTS
   PORT @ SERVE-ON
   METADATA
   HTTP:STOP ;

T-RESET
SERVE-CASES
T-REPORT

;package
