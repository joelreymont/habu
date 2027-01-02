\ oauth-link-test.f - OAUTH-LINK over a real loopback port that also serves
\ WEB-SESSION and TEST-ISSUER, whose plain RFC 6749 paths are the outside
\ server and whose /authorize signs the browser in; the test is the browser:
\ CURL follows no redirect and sends each Cookie by hand. The link's token
\ endpoint is the test's own path, which passes each request to the plain
\ token path, or holds it and answers a status the case chose. AUTHORIZE with no
\ session is 401 signed_out, and an empty key or a target that does not start
\ with `/` is E-OPERAND; a signed-in AUTHORIZE redirects to the plain authorize
\ URL with the code flow, the public client, the redirect URI, the scope and
\ an S256 challenge, no nonce, setting `__Host-link-<challenge>` for 600 s;
\ the callback links the key and returns to the target, clearing the cookie,
\ and TOKEN answers linked with the access token of the account signed in at
\ the server. The link's file is `link-` and the key's SHA-256 in hex, its
\ owner's alone, and holds no token's bytes. A stale link is renewed once and
\ its new token answered again without a refresh, and a renewal keeps the
\ link's serial; two tasks asking an expired link while the refresh is held
\ share one refresh and its token; a link made again while its old renewal is
\ held answers a new serial and keeps the new account's token after the
\ release, and that renewal answered 503 leaves its asker and a task waiting on
\ it to renew the new link once. A refresh the server answers invalid_grant or
\ interaction_required is absent and removes the file; one answered 503 is
\ unavailable to the asker and to a task waiting on it, the link kept and
\ renewed once the server answers; DROP makes the key absent, serial 0, and
\ removes its file, and the key linked again answers a new serial.
\ DROP-REJECTED of a key with no link changes nothing; given the token of a
\ link since made again or renewed, or a held token gone stale, its renewal
\ in flight or not, it keeps the link and its file and asks the server
\ nothing; given the held link's fresh token it makes the key absent, after
\ START too, and removes its file. At the
\ callback a missing attempt cookie, a wrong verifier, a changed sealed part
\ and another session are 400 no_link, no session 401 signed_out, the server's
\ error 403 link_rejected after one log line, a code the server never made 400
\ link_failed and a token answer that is no JSON 502, each clearing the cookie,
\ and a 503 keeps it and links once the server answers. A refresh answered 401
\ invalid_client is unavailable and keeps the link. The captured log of a link,
\ its renewal, a code the server rejects, and a redeem and two refreshes
\ answered with errors that echo the request holds no access or refresh token,
\ code or verifier.
\ START before WEB-SESSION:START
\ and while serving is E-HTTP-STATE, and a redirect URI of another origin, an
\ empty client and an http token URL to a named host are E-OPERAND naming the
\ value. START again, as a restart does, answers a link's token under a new
\ serial, and a renewed link is renewed after it by the refresh token its
\ renewal was answered.
\ A renewal whose save fails throws FS's code; the next TOKEN saves the link
\ again, logging a save that fails too, and a renewal saves a link behind
\ before it asks, so a renewal after START presents the newest refresh token.
\ START under another key keeps a link's file and holds no link; START under
\ its own key holds it again.
\ Run: bin/hb --load src/lib/net/oauth-link-test.f

require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/stderr.f
require src/lib/test/wait.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/base64.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/reason.f
require src/lib/uri.f
require src/lib/crypto/sha256.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/task.f
require src/lib/net/http-arena.f
require src/lib/net/test-issuer.f
require src/lib/net/bearer.f
require src/lib/net/test-bearer.f
require src/lib/net/web-session.f
require src/lib/net/oauth-link.f

\ White-box words no public word provides, defined into OAUTH-LINK-TEST so
\ WEB-SESSION's public surface gains nothing.
package WEB-SESSION
EXPORT BEARER:WAITER-NEXT
\ Under TABLE-LOCK: the guards parked in PARKED-UNTIL.
: OAUTH-LINK-TEST:PARKED-N ( -- n )
   0 PARKED @ begin dup NULL-PTR <> while WAITER-NEXT @ swap 1+ swap repeat
   drop ;
: OAUTH-LINK-TEST:WAITERS ( -- n ) [: OAUTH-LINK-TEST:PARKED-N ;] TABLED ;
\ The link of the key, when held, asked for its tokens the seconds earlier.
: OAUTH-LINK-TEST:AGED ( str n -- )
   {: key:str secs:n :}
   construct kind link key HASHED [: LINK-OF @ MATCH nullable
      none OF ENDOF
      some OF 0 secs - swap SESSION-SINCE +! ENDOF
   ;MATCH ;] TABLED ;
;package

package OAUTH-LINK-TEST
private
EXPORT TEST-ISSUER:PLAIN-TOKEN-ROUTE
EXPORT BEARER:LEEWAY-S

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
43 constant SECRET-LEN

TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE SIGN-IN WEB-SESSION:config
TYPED-VARIABLE LINKING OAUTH-LINK:config
TYPED-VARIABLE WRONG OAUTH-LINK:config

: SERVE-ON ( n -- )
   {: port:n :}
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

$2000 constant CAP
TYPED-VARIABLE BODY ^VEC:vector<u8>
TYPED-VARIABLE HEADS ^VEC:vector<u8>
TYPED-VARIABLE KEPT ^VEC:vector<u8>   \ what a case keeps across its requests
TYPED-VARIABLE TEXT ^VEC:vector<u8>   \ a header line or URL a case composes
TYPED-VARIABLE GOT ^VEC:vector<u8>    \ the main thread's TOKEN answer
variable SERIAL                       \ the serial of its TOKEN-SERIAL answer
TYPED-VARIABLE FILE-B ^VEC:vector<u8> \ a file's bytes, read back
TYPED-VARIABLE NAMED ^VEC:vector<u8>  \ a link's file name
CAP BUFFER: CLAIMS
variable CLAIMS-U
TYPED-VARIABLE READER JSON:cursor

$80 constant URL-CAP
URL-CAP BUFFER: ISSUER-URL
variable ISSUER-URL-U
URL-CAP BUFFER: KEYS-URL
variable KEYS-URL-U
URL-CAP BUFFER: ENDPOINT
variable ENDPOINT-U
URL-CAP BUFFER: AUTHORIZE
variable AUTHORIZE-U
URL-CAP BUFFER: BACK
variable BACK-U
URL-CAP BUFFER: PLAIN-AUTH          \ the outside server's authorize URL
variable PLAIN-AUTH-U
URL-CAP BUFFER: LINK-TOKEN-URL      \ the link's token endpoint, LINK-TOKEN
variable LINK-TOKEN-URL-U
URL-CAP BUFFER: LINK-BACK           \ the link's redirect URI
variable LINK-BACK-U
variable PORT-KEPT                  \ the server's port, across its restart
SECRET-LEN BUFFER: SESSION-ID
SECRET-LEN BUFFER: OTHER-ID         \ a second session of the same browser
CAP BUFFER: CALLBACK-URL
variable CALLBACK-U
$40 BUFFER: SIGNIN-NAME-B
variable SIGNIN-NAME-U
SECRET-LEN BUFFER: VERIFIER
CAP BUFFER: LINK-STATE              \ a link's state, the challenge first
variable LINK-STATE-U
$40 BUFFER: LINK-NAME-B             \ its attempt cookie's name
variable LINK-NAME-U
CAP BUFFER: LINK-VALUE              \ its attempt cookie's value
variable LINK-VALUE-U
CAP BUFFER: CHANGED                 \ an attempt cookie's value, changed
variable CHANGED-U
URL-CAP BUFFER: KEY-ASKED           \ the key and target /link begins with
variable KEY-ASKED-U
URL-CAP BUFFER: TARGET-ASKED
variable TARGET-ASKED-U
CAP BUFFER: FIRST-TOKEN             \ a link's token, compared after START
variable FIRST-TOKEN-U
CAP BUFFER: ROTATED-FROM            \ the refresh token a renewal presented
variable ROTATED-FROM-U
create STORE-PATH PATH-CAP allot    \ the sessions' store, in the temp dir
variable STORE-PATH-U
create FILE-PATH PATH-CAP allot
variable FILE-PATH-U

: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: BODY$ ( -- str ) BODY @ VEC:BYTES ;
: GOT$ ( -- str ) GOT @ VEC:BYTES ;
: SESSION-ID$ ( -- str ) SESSION-ID SECRET-LEN >str ;
: OTHER-ID$ ( -- str ) OTHER-ID SECRET-LEN >str ;
: CALLBACK$ ( -- str ) CALLBACK-URL CALLBACK-U @ >str ;
: SIGNIN-NAME$ ( -- str ) SIGNIN-NAME-B SIGNIN-NAME-U @ >str ;
: VERIFIER$ ( -- str ) VERIFIER SECRET-LEN >str ;
: LINK-STATE$ ( -- str ) LINK-STATE LINK-STATE-U @ >str ;
: CHALLENGE$ ( -- str ) LINK-STATE SECRET-LEN >str ;
: LINK-NAME$ ( -- str ) LINK-NAME-B LINK-NAME-U @ >str ;
: LINK-VALUE$ ( -- str ) LINK-VALUE LINK-VALUE-U @ >str ;
: CHANGED$ ( -- str ) CHANGED CHANGED-U @ >str ;
: KEY-ASKED$ ( -- str ) KEY-ASKED KEY-ASKED-U @ >str ;
: TARGET-ASKED$ ( -- str ) TARGET-ASKED TARGET-ASKED-U @ >str ;
: FIRST-TOKEN$ ( -- str ) FIRST-TOKEN FIRST-TOKEN-U @ >str ;
: ROTATED-FROM$ ( -- str ) ROTATED-FROM ROTATED-FROM-U @ >str ;
: STORE$ ( -- str ) STORE-PATH STORE-PATH-U @ >str ;

\ The text copied into a buffer, answering its length.
: COPY ( str ^u8 -- n )
   {: s:str buf:^ :}
   s STR:DATA buf s STR:LEN BYTE-COPY s STR:LEN ;

: OK ( CURL:status -- )
   MATCH CURL:status
      ok OF true ENDOF
      failed OF drop false ENDOF
   ;MATCH TTRUE ;

: URL ( str -- str )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U
   path SB-APPEND SB$ ;

: ADDRESSES ( -- )
   HTTP:PORT PORT-KEPT !
   s" " URL ISSUER-URL COPY ISSUER-URL-U !
   s" /keys" URL KEYS-URL COPY KEYS-URL-U !
   s" /token" URL ENDPOINT COPY ENDPOINT-U !
   s" /authorize" URL AUTHORIZE COPY AUTHORIZE-U !
   s" /callback" URL BACK COPY BACK-U !
   s" /oauth2/authorize" URL PLAIN-AUTH COPY PLAIN-AUTH-U !
   s" /link-token" URL LINK-TOKEN-URL COPY LINK-TOKEN-URL-U !
   s" /link-callback" URL LINK-BACK COPY LINK-BACK-U ! ;

: ISSUER$ ( -- str ) ISSUER-URL ISSUER-URL-U @ >str ;
: KEYS-URL$ ( -- str ) KEYS-URL KEYS-URL-U @ >str ;
: ENDPOINT$ ( -- str ) ENDPOINT ENDPOINT-U @ >str ;
: AUTHORIZE$ ( -- str ) AUTHORIZE AUTHORIZE-U @ >str ;
: BACK$ ( -- str ) BACK BACK-U @ >str ;
: PLAIN-AUTH$ ( -- str ) PLAIN-AUTH PLAIN-AUTH-U @ >str ;
: LINK-TOKEN-URL$ ( -- str ) LINK-TOKEN-URL LINK-TOKEN-URL-U @ >str ;
: LINK-BACK$ ( -- str ) LINK-BACK LINK-BACK-U @ >str ;

: OPEN-AT ( str -- CURL:handle )
   {: url:str :}
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH {: h:CURL:handle :}
   h url CURL:URL! OK h ;

: ADD ( CURL:handle str -- CURL:handle )
   {: h:CURL:handle s:str :}
   h s CURL:HEADER+ OK h ;

\ The response's status, its body in BODY and its head in HEADS; -1 for a
\ body past CAP, -2 for a failed transfer. A redirect is not followed.
: FINISH ( CURL:handle -- n )
   {: h:CURL:handle :}
   BODY @ 0 VEC:RESIZE
   HEADS @ 0 VEC:RESIZE
   h CAP >LEN BODY @ CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N h HEADS @ CURL:HEADERS ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH
   h CURL:CLEANUP ;

: GET-AT ( str -- n ) OPEN-AT FINISH ;
: GET ( str -- n ) URL GET-AT ;

\ A Cookie header of the name and value.
: COOKIE ( str str -- str )
   {: name:str value:str :}
   TEXT @ 0 VEC:RESIZE
   s" Cookie: " TEXT @ VEC:APPEND  name TEXT @ VEC:APPEND
   [char] = TEXT @ VEC:PUSH c!  value TEXT @ VEC:APPEND
   TEXT @ VEC:BYTES ;

\ The path asked with the cookie of the session.
: ASKED-AS ( str str -- n )
   {: path:str id:str :}
   path URL OPEN-AT s" __Host-session" id COOKIE ADD FINISH ;

\ The offset just past the key's first copy in the text, else -1.
: AFTER ( str str -- n )
   {: t:str k:str :}
   t STR:LEN k STR:LEN - 1+ 0 max 0 ?do
      t STR:DATA i + k STR:LEN >str k STR:= if i k STR:LEN + unloop exit then
   loop -1 ;

: HOLDS? ( str str -- bool ) AFTER 0< 0= ;

\ The text up to the byte's first copy, else all of it.
: UPTO ( str n -- str )
   {: s:str c:n :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ c = if s STR:DATA i >str unloop exit then
   loop s ;

\ The text after the key up to the byte, empty without the key.
: VALUE-AFTER ( str str n -- str )
   {: t:str k:str c:n :}
   t k AFTER {: at:n :}
   at 0< if s" " exit then
   t STR:DATA at + t STR:LEN at - >str c UPTO ;

: HEAD-AFTER$ ( str -- str ) HEADS @ VEC:BYTES swap 13 VALUE-AFTER ;

: LOCATION$ ( -- str ) s" Location: " HEAD-AFTER$ ;

\ The Set-Cookie line setting the name, after `name=`.
: SET$ ( str -- str )
   {: name:str :}
   TEXT @ 0 VEC:RESIZE
   s" Set-Cookie: " TEXT @ VEC:APPEND  name TEXT @ VEC:APPEND
   [char] = TEXT @ VEC:PUSH c!
   TEXT @ VEC:BYTES HEAD-AFTER$ ;

\ The Location's query value of the key, up to the next `&`.
: SENT$ ( str -- str ) LOCATION$ swap [char] & VALUE-AFTER ;

: ATTEMPT-ATTRIBUTES ( -- str )
   s" ; Path=/; Max-Age=600; Secure; HttpOnly; SameSite=Lax" ;
: CLEARED$ ( -- str ) s" ; Path=/; Max-Age=0; Secure; HttpOnly; SameSite=Lax" ;

\ The Location followed as the account of the hint, the URL the server
\ redirects back to kept in CALLBACK-URL.
: AUTHORIZED ( str -- )
   {: hint:str :}
   TEXT @ 0 VEC:RESIZE
   LOCATION$ TEXT @ VEC:APPEND  s" &login_hint=" TEXT @ VEC:APPEND
   hint TEXT @ VEC:APPEND
   TEXT @ VEC:BYTES GET-AT 302 T=
   LOCATION$ CALLBACK-URL COPY CALLBACK-U ! ;

\ The browser signed in to WEB-SESSION, its session's id kept in the buffer.
: SIGNED-IN ( ^u8 -- )
   {: buf:^ :}
   s" /page" GET 302 T=
   SB-RESET s" __Host-signin-" SB-APPEND
   s" &state=" SENT$ STR:DATA SECRET-LEN >str SB-APPEND
   SB$ SIGNIN-NAME-B COPY SIGNIN-NAME-U !
   SIGNIN-NAME$ SET$ STR:DATA VERIFIER SECRET-LEN BYTE-COPY
   s" user-9" AUTHORIZED
   CALLBACK$ OPEN-AT SIGNIN-NAME$ VERIFIER$ COOKIE ADD FINISH 302 T=
   s" __Host-session" SET$ STR:DATA buf SECRET-LEN BYTE-COPY ;

: ANSWERED-AS ( n n str -- )
   {: got:n want:n code:str :}
   got want T=
   BODY$ code STR:STARTS-WITH? TTRUE ;

\ The page WEB-SESSION signs in from; it answers 200 once admitted.
TASK:+USER GIVEN nullable<VEC:vector<u8>>

: GIVE-BACK ( -- )
   GIVEN @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE GIVEN ! ;

\ The task's vector, made at its first use and given back as the task ends.
: GIVEN-VEC ( -- ^VEC:vector<u8> )
   GIVEN @ MATCH nullable
      none OF
         NEW-VEC dup NULLABLE:SOME GIVEN !
         [: GIVE-BACK ;] TASK:SELF TASK:AT-EXIT
      ENDOF
      some OF ENDOF
   ;MATCH ;

: PAGE-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer GIVEN-VEC WEB-SESSION:ADMIT-PAGE? 0= if exit then
   answer 200 HTTP:STATUS! ;

\ /link begins a link of KEY-ASKED returning to TARGET-ASKED; AUTHORIZE's throw
\ is kept in AUTHORIZE-CODE and answered 500.
variable AUTHORIZE-CODE

: LINK-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   [: KEY-ASKED$ TARGET-ASKED$ asked answer OAUTH-LINK:AUTHORIZE ;] catch
   {: code:n :}
   code AUTHORIZE-CODE atomic!
   code 0<> if answer 500 HTTP:STATUS! then ;

\ LINK-TOKEN: the plain token path while FAILING is 0; else, once RELEASED,
\ FAILING's status and ERRED's error, echoing the form as a server may.
variable SEEN
variable RELEASED
variable FAILING
CAP BUFFER: ERRED
variable ERRED-U
CAP BUFFER: PRESENTED
variable PRESENTED-U
CAP BUFFER: ECHO
variable ECHO-U

: PRESENTED$ ( -- str ) PRESENTED PRESENTED-U @ >str ;

: ECHO-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" error" ERRED ERRED-U @ >str JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" error_description" ECHO ECHO-U @ >str JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

: LINK-TOKEN ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:BODY$ {: form:str :}
   form s" refresh_token=" HOLDS? if
      form s" refresh_token=" [char] & VALUE-AFTER PRESENTED COPY PRESENTED-U !
   then
   FAILING atomic@ {: status:n :}
   status 0= if asked answer PLAIN-TOKEN-ROUTE exit then
   1 SEEN atomic-add drop
   [: RELEASED atomic@ 0<> ;] TEST-WAIT:POLL
   answer status HTTP:STATUS!
   ERRED-U @ 0= if exit then
   form ECHO COPY ECHO-U !
   answer [: ECHO-BODY ;] HTTP:JSON! ;

\ The token endpoint answers the status and the error named at once.
: FAIL-WITH ( str n -- )
   {: error:str status:n :}
   error ERRED COPY ERRED-U !
   status FAILING atomic!  0 SEEN atomic!  1 RELEASED atomic! ;
: ANSWERING ( -- ) 0 FAILING atomic! ;

: ROUTES ( -- )
   TEST-ISSUER:ROUTES
   s" GET" s" /page" [: PAGE-ROUTE ;] HTTP:ROUTE
   s" GET" s" /link" [: LINK-ROUTE ;] HTTP:ROUTE
   s" POST" s" /link-token" [: LINK-TOKEN ;] HTTP:ROUTE ;

1 constant LINKED
2 constant ABSENT
3 constant UNAVAILABLE

: LINK>N ( OAUTH-LINK:link -- n )
   MATCH OAUTH-LINK:link
      linked OF LINKED ENDOF
      absent OF ABSENT ENDOF
      unavailable OF UNAVAILABLE ENDOF
   ;MATCH ;

\ TOKEN of the key from the main thread, the token in GOT.
: TOKEN-OF ( str -- n ) GOT @ 0 VEC:RESIZE  GOT @ OAUTH-LINK:TOKEN LINK>N ;

\ TOKEN-SERIAL of the key from the main thread, the token in GOT, the serial
\ in SERIAL.
: SERIAL-OF ( str -- n )
   GOT @ 0 VEC:RESIZE  GOT @ OAUTH-LINK:TOKEN-SERIAL LINK>N
   swap SERIAL ! ;

\ The token's claims, decoded into CLAIMS.
: TOKEN-CLAIMS ( str -- )
   {: t:str :}
   t [char] . UPTO STR:LEN 1+ {: from:n :}
   t STR:DATA from + t STR:LEN from - >str [char] . UPTO {: c:str :}
   c CLAIMS CAP SPAN:MAKE BASE64:DECODE-URL CLAIMS-U ! ;

: CLAIMS$ ( -- str ) CLAIMS CLAIMS-U @ >str ;

: OID$ ( str -- str )
   TOKEN-CLAIMS
   READER CLAIMS$ JSON:READ-INIT JSON:READ-NEXT drop
   s" oid" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" " exit then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" " exit then
   JSON:READ-SPAN$ {: s:str :} JSON:READ-CLOSE s ;

\ The token's exp claim, -1 without one.
: EXP ( str -- n )
   TOKEN-CLAIMS
   READER CLAIMS$ JSON:READ-INIT JSON:READ-NEXT drop
   s" exp" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE -1 exit then
   JSON:READ-TOKEN JSON:T-INT <> if JSON:READ-CLOSE -1 exit then
   JSON:READ-INT {: v:n :} JSON:READ-CLOSE v ;

\ The path of the key's link file in the store.
: LINK-FILE ( str -- str )
   {: key:str :}
   NAMED @ 0 VEC:RESIZE
   s" link-" NAMED @ VEC:APPEND
   key NAMED @ SHA256:HEX+
   STORE$ NAMED @ VEC:BYTES FILE-PATH FS:JOIN-PATH FILE-PATH-U !
   FILE-PATH FILE-PATH-U @ >str ;

\ The file's bytes, read into FILE-B.
: READ-BACK ( str -- str )
   {: path:str :}
   path FS:FILE-SIZE {: size:n :}
   FILE-B @ size VEC:RESIZE-N
   FILE-B @ VEC:BYTES {: dst:str :}
   path dst STR:DATA dst STR:LEN FS:READ-ALL size T=
   FILE-B @ VEC:BYTES ;

create LOG-PATH PATH-CAP allot      \ a case's stderr capture file
variable LOG-PATH-U
$A constant LF

: LOG-PATH$ ( -- str ) LOG-PATH LOG-PATH-U @ >str ;

: LOG-INIT ( -- )
   s" oauth-link-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" LOG-PATH FS:JOIN-PATH LOG-PATH-U !
   dir s" sessions" STORE-PATH FS:JOIN-PATH STORE-PATH-U ! ;

\ Whether START is given another key than the one the links were saved under.
variable REKEY
: KEY$ ( -- str )
   REKEY @ if s" oauth-link-test-key-9876543210!!" exit then
   s" oauth-link-test-key-0123456789!!" ;

: LOG$ ( -- str ) LOG-PATH$ READ-BACK ;

: LINES ( -- n )
   LOG$ {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ LF = if 1+ then loop ;

: CAPTURED ( [ -- ] -- )
   LOG-PATH$ STDERR:CAPTURE
   [: STDERR:;CAPTURE ;] finally ;

: FOUND ( str -- ) BEARER:E-OPERAND REASON:TEXT$ swap STR:CONTAINS? TTRUE ;

\ The path's permission bits are the mode; Windows keeps none.
: MODE-IS ( str n -- )
   {: path:str mode:n :}
   HB-TARGET-WINDOWS? if exit then
   path FS:STAT-MODE $1FF and mode T= ;

: SESSION-START ( -- )
   AUTHORIZE$ SIGN-IN WEB--SESSION-CONFIG:AUTHORIZE !
   BACK$ SIGN-IN WEB--SESSION-CONFIG:REDIRECT !
   s" api://up/read" SIGN-IN WEB--SESSION-CONFIG:SCOPE !
   $7FFFFFFFFFFFFFFF >MS SIGN-IN WEB--SESSION-CONFIG:IDLE !
   STORE$ SIGN-IN WEB--SESSION-CONFIG:STORE !
   KEY$ SIGN-IN WEB--SESSION-CONFIG:KEY !
   SIGN-IN WEB-SESSION:START ;

\ The config of the link the cases make.
: LINK-SET ( ^OAUTH-LINK:config -- )
   {: c:^ :}
   PLAIN-AUTH$ c OAUTH--LINK-CONFIG:AUTHORIZE !
   LINK-TOKEN-URL$ c OAUTH--LINK-CONFIG:TOKEN !
   s" link" c OAUTH--LINK-CONFIG:CLIENT !
   LINK-BACK$ c OAUTH--LINK-CONFIG:REDIRECT !
   s" api://sap/write" c OAUTH--LINK-CONFIG:SCOPE ! ;

: LINK-START ( -- ) LINKING OAUTH-LINK:START ;
: WRONG-START ( -- ) WRONG OAUTH-LINK:START ;

: UNSTARTED ( -- )
   s" START before WEB-SESSION:START is E-HTTP-STATE" T-LABEL
   LINKING LINK-SET
   [: LINK-START ;] E-HTTP-STATE TTHROWSQ
   E-HTTP-STATE REASON:TEXT$
   s" OAUTH-LINK:START before WEB-SESSION:START; call WEB-SESSION:START first" T$= ;

: SETTINGS ( -- )
   s" a redirect URI of another origin is E-OPERAND naming it" T-LABEL
   WRONG LINK-SET
   s" http://127.0.0.1:1/link-callback" WRONG OAUTH--LINK-CONFIG:REDIRECT !
   [: WRONG-START ;] BEARER:E-OPERAND TTHROWSQ
   s" `http://127.0.0.1:1/link-callback`" FOUND
   s" an empty client is E-OPERAND naming the setting" T-LABEL
   WRONG LINK-SET
   s" " WRONG OAUTH--LINK-CONFIG:CLIENT !
   [: WRONG-START ;] BEARER:E-OPERAND TTHROWSQ
   s" client" FOUND
   s" an http token URL to a named host is E-OPERAND naming it" T-LABEL
   WRONG LINK-SET
   s" http://sap.example/token" WRONG OAUTH--LINK-CONFIG:TOKEN !
   [: WRONG-START ;] BEARER:E-OPERAND TTHROWSQ
   s" `http://sap.example/token`" FOUND ;

\ /link asked by the browser's session SESSION-ID for the key, to /done.
: BEGUN ( str -- n )
   KEY-ASKED COPY KEY-ASKED-U !
   s" /link" SESSION-ID$ ASKED-AS ;

\ The link's 302: its state kept in LINK-STATE, its attempt cookie's name and
\ value in LINK-NAME-B and LINK-VALUE.
: ATTEMPT-KEPT ( -- )
   s" state=" SENT$ {: st:str :}
   st STR:LEN SECRET-LEN > TTRUE
   st STR:DATA SECRET-LEN + c@ [char] . T=
   st LINK-STATE COPY LINK-STATE-U !
   SB-RESET s" __Host-link-" SB-APPEND CHALLENGE$ SB-APPEND
   SB$ LINK-NAME-B COPY LINK-NAME-U !
   LINK-NAME$ SET$ {: line:str :}
   line ATTEMPT-ATTRIBUTES STR:ENDS-WITH? TTRUE
   line STR:DATA line STR:LEN ATTEMPT-ATTRIBUTES STR:LEN - 0 max >str
   LINK-VALUE COPY LINK-VALUE-U ! ;

\ The callback asked with the session's cookie, none when the id is empty,
\ and the attempt cookie of the value.
: CALLED ( str str -- n )
   {: id:str value:str :}
   CALLBACK$ OPEN-AT {: h:CURL:handle :}
   id STR:LEN 0= if h LINK-NAME$ value COOKIE ADD FINISH exit then
   TEXT @ 0 VEC:RESIZE
   s" Cookie: __Host-session=" TEXT @ VEC:APPEND  id TEXT @ VEC:APPEND
   s" ; " TEXT @ VEC:APPEND  LINK-NAME$ TEXT @ VEC:APPEND
   [char] = TEXT @ VEC:PUSH c!  value TEXT @ VEC:APPEND
   h TEXT @ VEC:BYTES ADD FINISH ;

\ The key linked by SESSION-ID's browser as the account of the hint: the
\ callback's status.
: LINKED-AS ( str str -- n )
   {: key:str hint:str :}
   key BEGUN 302 T=  ATTEMPT-KEPT
   hint AUTHORIZED
   SESSION-ID$ LINK-VALUE$ CALLED ;

: LINK-CLEARED ( -- ) LINK-NAME$ SET$ CLEARED$ T$= ;

: AUTHORIZES ( -- )
   s" AUTHORIZE with no session is 401 signed_out" T-LABEL
   s" user:ana" KEY-ASKED COPY KEY-ASKED-U !
   s" /link" GET 401 s" signed_out" ANSWERED-AS
   s" AUTHORIZE with an empty key is E-OPERAND" T-LABEL
   s" " BEGUN 500 T=
   AUTHORIZE-CODE atomic@ BEARER:E-OPERAND T=
   s" AUTHORIZE with a target that does not start with / is E-OPERAND" T-LABEL
   s" https://evil.example/" TARGET-ASKED COPY TARGET-ASKED-U !
   s" user:ana" BEGUN 500 T=
   AUTHORIZE-CODE atomic@ BEARER:E-OPERAND T=
   s" /done" TARGET-ASKED COPY TARGET-ASKED-U ! ;

: LINKS ( -- )
   s" AUTHORIZE redirects to the server's sign-in: code, PKCE S256, no nonce"
   T-LABEL
   s" user:ana" BEGUN 302 T=
   LOCATION$ PLAIN-AUTH$ STR:STARTS-WITH? TTRUE
   LOCATION$ s" response_type=code" HOLDS? TTRUE
   LOCATION$ s" client_id=link" HOLDS? TTRUE
   LOCATION$ s" scope=api%3A%2F%2Fsap%2Fwrite" HOLDS? TTRUE
   LOCATION$ s" code_challenge=" HOLDS? TTRUE
   LOCATION$ s" code_challenge_method=S256" HOLDS? TTRUE
   LOCATION$ s" nonce=" HOLDS? TFALSE
   KEPT @ 0 VEC:RESIZE  s" redirect_uri=" KEPT @ VEC:APPEND
   LINK-BACK$ KEPT @ URI:QUERY-ENCODE
   LOCATION$ KEPT @ VEC:BYTES HOLDS? TTRUE
   s" its attempt cookie is __Host-link-<challenge> for 600 s" T-LABEL
   ATTEMPT-KEPT
   s" code_challenge=" SENT$ CHALLENGE$ T$=
   LINK-VALUE-U @ SECRET-LEN > TTRUE
   s" the callback links the key and returns to the target" T-LABEL
   s" sap-1" AUTHORIZED
   SESSION-ID$ LINK-VALUE$ CALLED 302 T=
   LOCATION$ s" /done" URL T$=
   LINK-CLEARED
   s" TOKEN answers the linked account's access token" T-LABEL
   s" user:ana" TOKEN-OF LINKED T=
   GOT$ OID$ s" sap-1" T$=
   GOT$ FIRST-TOKEN COPY FIRST-TOKEN-U !
   s" the link's file is link-<SHA-256 of the key>, its owner's alone" T-LABEL
   s" user:ana" LINK-FILE FS:FILE? TTRUE
   s" user:ana" LINK-FILE FS:MODE-PRIVATE-FILE MODE-IS
   s" the file holds no token's bytes" T-LABEL
   s" user:ana" LINK-FILE READ-BACK FIRST-TOKEN$ HOLDS? TFALSE ;

\ An attempt begun and authorized for the key: the callback asked with each
\ wrong cookie, then with the right one.
: UNPROVEN ( -- )
   s" a callback with no attempt cookie is 400 no_link" T-LABEL
   s" user:bea" BEGUN 302 T=  ATTEMPT-KEPT
   s" sap-1" AUTHORIZED
   CALLBACK$ OPEN-AT s" __Host-session" SESSION-ID$ COOKIE ADD FINISH
   400 s" no_link" ANSWERED-AS
   s" a wrong verifier is 400 no_link" T-LABEL
   LINK-VALUE$ CHANGED COPY CHANGED-U !
   SECRET-LEN 0 ?do [char] A CHANGED i + c! loop
   SESSION-ID$ CHANGED$ CALLED 400 s" no_link" ANSWERED-AS
   s" a changed sealed part is 400 no_link" T-LABEL
   LINK-VALUE$ CHANGED COPY CHANGED-U !
   CHANGED SECRET-LEN + 6 + {: at:^ :}
   at c@ [char] A = if [char] B else [char] A then >U8 at c!
   SESSION-ID$ CHANGED$ CALLED 400 s" no_link" ANSWERED-AS
   s" another session of the browser is 400 no_link" T-LABEL
   OTHER-ID$ LINK-VALUE$ CALLED 400 s" no_link" ANSWERED-AS
   s" no session is 401 signed_out" T-LABEL
   s" " LINK-VALUE$ CALLED 401 s" signed_out" ANSWERED-AS
   s" the attempt's own session and cookie link it" T-LABEL
   SESSION-ID$ LINK-VALUE$ CALLED 302 T=
   s" user:bea" TOKEN-OF LINKED T= ;

: DECLINED ( -- )
   s" the server's error is 403 link_rejected, logged, the cookie cleared"
   T-LABEL
   [: s" user:cid" s" denied" LINKED-AS 403 s" link_rejected" ANSWERED-AS ;]
   CAPTURED
   LINK-CLEARED
   LINES 1 T=
   s" user:cid" TOKEN-OF ABSENT T= ;

\ The kept attempt's callback URL with a code the server never made.
: FORGED ( -- )
   TEXT @ 0 VEC:RESIZE
   s" /link-callback?code=forged&state=" TEXT @ VEC:APPEND
   LINK-STATE$ TEXT @ VEC:APPEND
   TEXT @ VEC:BYTES URL CALLBACK-URL COPY CALLBACK-U ! ;

: UNREDEEMED ( -- )
   s" a code the server never made is 400 link_failed, the cookie cleared"
   T-LABEL
   s" user:dan" BEGUN 302 T=  ATTEMPT-KEPT
   FORGED
   SESSION-ID$ LINK-VALUE$ CALLED 400 s" link_failed" ANSWERED-AS
   LINK-CLEARED
   s" user:dan" TOKEN-OF ABSENT T= ;

: MALFORMED ( -- )
   s" a token answer that is no JSON is 502, the cookie cleared" T-LABEL
   s" " 200 FAIL-WITH
   s" user:eve" s" sap-1" LINKED-AS 502 T=
   ANSWERING
   LINK-CLEARED
   s" user:eve" TOKEN-OF ABSENT T= ;

: UNREACHED ( -- )
   s" a token endpoint answering 503 is 503, the attempt kept" T-LABEL
   s" " 503 FAIL-WITH
   s" user:fay" s" sap-1" LINKED-AS 503 T=
   ANSWERING
   LINK-NAME$ SET$ STR:LEN 0 T=
   s" the kept attempt links once the server answers" T-LABEL
   SESSION-ID$ LINK-VALUE$ CALLED 302 T=
   LINK-CLEARED
   s" user:fay" TOKEN-OF LINKED T= ;

: RENEWS ( -- )
   s" a stale link is renewed by its refresh token" T-LABEL
   30 TEST-ISSUER:LIFE!
   s" user:gus" s" sap-1" LINKED-AS 302 T=
   3600 TEST-ISSUER:LIFE!
   TEST-ISSUER:REFRESHES {: before:n :}
   s" user:gus" TOKEN-OF LINKED T=
   GOT$ EXP epoch-seconds - LEEWAY-S > TTRUE
   GOT$ OID$ s" sap-1" T$=
   KEPT @ 0 VEC:RESIZE  GOT$ KEPT @ VEC:APPEND
   s" the renewed link's token is answered again without a refresh" T-LABEL
   s" user:gus" SERIAL-OF LINKED T=
   GOT$ KEPT @ VEC:BYTES T$=
   TEST-ISSUER:REFRESHES before 1+ T=
   \ TEST-ISSUER answers the same access token within a second: the
   \ refresh count shows the renewal.
   s" a renewal keeps the link's serial" T-LABEL
   SERIAL @ {: kept:n :}
   s" user:uma" s" sap-1" LINKED-AS 302 T=
   s" user:gus" 3600 OAUTH-LINK-TEST:AGED
   s" user:gus" SERIAL-OF LINKED T=
   SERIAL @ kept T=
   PRESENTED$ ROTATED-FROM COPY ROTATED-FROM-U !
   TEST-ISSUER:REFRESHES before 2 + T= ;

\ ASKER asks TOKEN-SERIAL and WAITER TOKEN of ASK-KEY, their tokens apart from
\ GOT.
URL-CAP BUFFER: ASK-KEY
variable ASK-KEY-U
TYPED-VARIABLE ASKED-B ^VEC:vector<u8>
variable ASKED-SERIAL
TASK:MIN-STACK TASK:TASK ASKER
TYPED-VARIABLE WAITED-B ^VEC:vector<u8>
TASK:MIN-STACK TASK:TASK WAITER
variable BEFORE                     \ the server's refresh count before a case

: ASK-KEY$ ( -- str ) ASK-KEY ASK-KEY-U @ >str ;

: ASK ( -- )
   ASKED-B @ 0 VEC:RESIZE
   ASK-KEY$ ASKED-B @ OAUTH-LINK:TOKEN-SERIAL LINK>N
   swap ASKED-SERIAL !  TASK:RETURN ;

: WAIT-ASK ( -- )
   WAITED-B @ 0 VEC:RESIZE
   ASK-KEY$ WAITED-B @ OAUTH-LINK:TOKEN LINK>N TASK:RETURN ;

: JOINED ( ^n -- n )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF throw ENDOF
   ;MATCH ;

\ The key's link's token asked for 3600 s, its expires_in, earlier, so that it
\ has expired and its refresh token not; the key put in ASK-KEY.
: EXPIRED ( str -- )
   {: key:str :}
   key 3600 OAUTH-LINK-TEST:AGED
   key ASK-KEY COPY ASK-KEY-U ! ;

\ The key linked as the account of the hint, then EXPIRED.
: EXPIRED-LINKED ( str str -- )
   {: key:str hint:str :}
   key hint LINKED-AS 302 T=
   key EXPIRED ;

\ WAITER asks once ASKER's renewal is in flight, and is counted a waiter
\ before the renewal is let go.
: WAITER-COUNTED ( -- )
   ['] WAIT-ASK WAITER TASK:ACTIVATE
   [: WAITER TASK:DONE? OAUTH-LINK-TEST:WAITERS 0 > or ;] TEST-WAIT:POLL
   OAUTH-LINK-TEST:WAITERS 1 T= ;

: SHARED ( -- )
   s" two tasks asking an expired link share one refresh and its token"
   T-LABEL
   s" user:hal" s" sap-1" EXPIRED-LINKED
   TEST-ISSUER:REFRESHES BEFORE !
   TEST-ISSUER:HOLD-REFRESHES
   ['] ASK ASKER TASK:ACTIVATE
   [: TEST-ISSUER:REFRESHES BEFORE @ > ;] TEST-WAIT:POLL
   WAITER-COUNTED
   TEST-ISSUER:RELEASE-REFRESHES
   ASKER JOINED LINKED T=
   WAITER JOINED LINKED T=
   WAITED-B @ VEC:BYTES ASKED-B @ VEC:BYTES T$=
   s" the server saw one refresh" T-LABEL
   TEST-ISSUER:REFRESHES BEFORE @ 1+ T= ;

: RELINKED ( -- )
   s" a link made again while its old renewal is held answers the new account"
   T-LABEL
   s" user:ivy" s" sap-1" LINKED-AS 302 T=
   s" user:ivy" SERIAL-OF LINKED T=
   SERIAL @ {: old:n :}
   s" user:ivy" EXPIRED
   TEST-ISSUER:REFRESHES BEFORE !
   TEST-ISSUER:HOLD-REFRESHES
   ['] ASK ASKER TASK:ACTIVATE
   [: TEST-ISSUER:REFRESHES BEFORE @ > ;] TEST-WAIT:POLL
   s" user:ivy" s" sap-2" LINKED-AS 302 T=
   s" user:ivy" SERIAL-OF LINKED T=
   GOT$ OID$ s" sap-2" T$=
   s" the link made again answers a new serial" T-LABEL
   SERIAL @ old T<>
   KEPT @ 0 VEC:RESIZE  GOT$ KEPT @ VEC:APPEND
   s" the old renewal's end leaves the new link's token" T-LABEL
   TEST-ISSUER:RELEASE-REFRESHES
   s" the old renewal's asker answers by the new link" T-LABEL
   ASKER JOINED LINKED T=
   ASKED-B @ VEC:BYTES KEPT @ VEC:BYTES T$=
   ASKED-SERIAL @ SERIAL @ T=
   s" user:ivy" TOKEN-OF LINKED T=
   GOT$ KEPT @ VEC:BYTES T$= ;

\ The key linked again, expired, while WAITER's renewal is held, which then
\ answers 503: its asker and WAITER both look at the new link, renewed once.
: RELOOKED ( -- )
   s" the asker and waiter of a renewal of a link made again renew the new one"
   T-LABEL
   s" user:joy" s" sap-1" EXPIRED-LINKED
   TEST-ISSUER:REFRESHES BEFORE !
   0 ERRED-U !  503 FAILING atomic!  0 SEEN atomic!  0 RELEASED atomic!
   ['] ASK ASKER TASK:ACTIVATE
   [: SEEN atomic@ 0 > ;] TEST-WAIT:POLL
   WAITER-COUNTED
   ANSWERING
   s" user:joy" s" sap-2" LINKED-AS 302 T=
   s" user:joy" 3600 OAUTH-LINK-TEST:AGED
   1 RELEASED atomic!
   ASKER JOINED LINKED T=
   WAITER JOINED LINKED T=
   ASKED-B @ VEC:BYTES OID$ s" sap-2" T$=
   WAITED-B @ VEC:BYTES ASKED-B @ VEC:BYTES T$=
   s" user:joy" TOKEN-OF LINKED T=
   GOT$ ASKED-B @ VEC:BYTES T$=
   s" the new link was renewed once" T-LABEL
   SEEN atomic@ 1 T=
   TEST-ISSUER:REFRESHES BEFORE @ 1+ T= ;

: UNAVAILED ( -- )
   s" a refresh answered 503 is unavailable to the asker and its waiter"
   T-LABEL
   s" user:jon" s" sap-1" EXPIRED-LINKED
   0 ERRED-U !  503 FAILING atomic!  0 SEEN atomic!  0 RELEASED atomic!
   ['] ASK ASKER TASK:ACTIVATE
   [: SEEN atomic@ 0 > ;] TEST-WAIT:POLL
   WAITER-COUNTED
   1 RELEASED atomic!
   ASKER JOINED UNAVAILABLE T=
   WAITER JOINED UNAVAILABLE T=
   SEEN atomic@ 1 T=
   ANSWERING
   s" the link is kept and renewed once the server answers" T-LABEL
   s" user:jon" LINK-FILE FS:FILE? TTRUE
   s" user:jon" TOKEN-OF LINKED T= ;

: DROPS ( -- )
   s" DROP makes the key absent and removes its file" T-LABEL
   s" user:kim" s" sap-1" LINKED-AS 302 T=
   s" user:kim" SERIAL-OF LINKED T=
   SERIAL @ {: old:n :}
   s" user:kim" OAUTH-LINK:DROP
   s" user:kim" SERIAL-OF ABSENT T=
   SERIAL @ 0 T=
   s" user:kim" LINK-FILE FS:FILE? TFALSE
   s" a key dropped and linked again answers a new serial" T-LABEL
   s" user:kim" s" sap-1" LINKED-AS 302 T=
   s" user:kim" SERIAL-OF LINKED T=
   SERIAL @ old T<> ;

: INTERACTED ( -- )
   s" a refresh answered interaction_required is absent and removes the file"
   T-LABEL
   s" user:ola" s" sap-1" EXPIRED-LINKED
   s" interaction_required" 400 FAIL-WITH
   s" user:ola" TOKEN-OF ABSENT T=
   ANSWERING
   s" user:ola" LINK-FILE FS:FILE? TFALSE ;

CAP BUFFER: CODE-KEPT
variable CODE-KEPT-U
CAP BUFFER: RENEWED-FROM            \ the refresh token the log case renewed by
variable RENEWED-FROM-U

: CODE-KEPT$ ( -- str ) CODE-KEPT CODE-KEPT-U @ >str ;
: RENEWED-FROM$ ( -- str ) RENEWED-FROM RENEWED-FROM-U @ >str ;

\ A link renewed, its token in KEPT; a forged code; a redeem, its code and
\ verifier kept, and two refreshes, each answered with an echo of the form.
: LOG-FLOW ( -- )
   30 TEST-ISSUER:LIFE!
   s" user:lee" s" sap-1" LINKED-AS 302 T=
   3600 TEST-ISSUER:LIFE!
   s" user:lee" TOKEN-OF LINKED T=
   KEPT @ 0 VEC:RESIZE  GOT$ KEPT @ VEC:APPEND
   PRESENTED$ RENEWED-FROM COPY RENEWED-FROM-U !
   s" user:moe" BEGUN 302 T=  ATTEMPT-KEPT
   FORGED
   SESSION-ID$ LINK-VALUE$ CALLED 400 s" link_failed" ANSWERED-AS
   s" user:nan" BEGUN 302 T=  ATTEMPT-KEPT
   LINK-VALUE VERIFIER SECRET-LEN BYTE-COPY
   s" sap-3" AUTHORIZED
   CALLBACK$ s" code=" [char] & VALUE-AFTER CODE-KEPT COPY CODE-KEPT-U !
   s" invalid_grant" 400 FAIL-WITH
   SESSION-ID$ LINK-VALUE$ CALLED 400 s" link_failed" ANSWERED-AS
   ANSWERING
   s" a refresh answered 401 invalid_client is unavailable, link kept"
   T-LABEL
   s" user:lee" 3600 OAUTH-LINK-TEST:AGED
   s" invalid_client" 401 FAIL-WITH
   s" user:lee" TOKEN-OF UNAVAILABLE T=
   ANSWERING
   s" user:lee" LINK-FILE FS:FILE? TTRUE
   s" a refresh the server rejects is absent and removes the file" T-LABEL
   s" user:lee" 3600 OAUTH-LINK-TEST:AGED
   s" invalid_grant" 400 FAIL-WITH
   s" user:lee" TOKEN-OF ABSENT T=
   ANSWERING
   SEEN atomic@ 1 T=
   s" user:lee" LINK-FILE FS:FILE? TFALSE
   s" user:lee" TOKEN-OF ABSENT T= ;

: LOGGED ( -- )
   [: LOG-FLOW ;] CAPTURED
   s" the log holds no access or refresh token, code or verifier" T-LABEL
   CODE-KEPT-U @ 0 > TTRUE  PRESENTED-U @ 0 > TTRUE
   LOG$ CODE-KEPT$ HOLDS? TFALSE
   LOG$ VERIFIER$ HOLDS? TFALSE
   LOG$ KEPT @ VEC:BYTES HOLDS? TFALSE
   LOG$ RENEWED-FROM$ HOLDS? TFALSE
   LOG$ PRESENTED$ HOLDS? TFALSE ;

\ The serving server stopped and started again, as a restart starts it.
: RESTART ( -- )
   HTTP:STOP
   HTTP:ROUTES-RESET  ROUTES
   SESSION-START  LINK-START
   PORT-KEPT @ SERVE-ON ;

\ The key's link's current token kept in KEPT.
: TOKEN-KEPT ( str -- )
   TOKEN-OF LINKED T=
   KEPT @ 0 VEC:RESIZE  GOT$ KEPT @ VEC:APPEND ;

: KEPT$ ( -- str ) KEPT @ VEC:BYTES ;

: DROPS-REJECTED ( -- )
   s" DROP-REJECTED of a key with no link changes nothing" T-LABEL
   s" user:sam" s" sap-1" LINKED-AS 302 T=
   s" user:sam" TOKEN-KEPT
   s" user:tom" KEPT$ OAUTH-LINK:DROP-REJECTED
   s" user:tom" TOKEN-OF ABSENT T=
   s" user:tom" LINK-FILE FS:FILE? TFALSE
   s" user:sam" TOKEN-OF LINKED T=
   s" DROP-REJECTED of a replaced link's token keeps the new link" T-LABEL
   s" user:sam" s" sap-2" LINKED-AS 302 T=
   s" user:sam" KEPT$ OAUTH-LINK:DROP-REJECTED
   s" user:sam" TOKEN-OF LINKED T=
   GOT$ OID$ s" sap-2" T$=
   s" user:sam" LINK-FILE FS:FILE? TTRUE
   s" DROP-REJECTED of the held token removes the link and its file" T-LABEL
   s" user:sam" GOT$ OAUTH-LINK:DROP-REJECTED
   s" user:sam" TOKEN-OF ABSENT T=
   s" user:sam" LINK-FILE FS:FILE? TFALSE
   s" a link dropped by its token stays gone after START" T-LABEL
   RESTART
   s" user:sam" TOKEN-OF ABSENT T= ;

\ The renewal answers a longer life, so its token differs from the first even
\ within a second.
: RENEWED-KEPT ( -- )
   s" DROP-REJECTED of a renewed link's old token keeps the link" T-LABEL
   s" user:vic" s" sap-1" LINKED-AS 302 T=
   s" user:vic" TOKEN-KEPT
   s" user:vic" 3600 OAUTH-LINK-TEST:AGED
   7200 TEST-ISSUER:LIFE!
   s" user:vic" TOKEN-OF LINKED T=
   3600 TEST-ISSUER:LIFE!
   GOT$ KEPT$ STR:= TFALSE
   s" user:vic" KEPT$ OAUTH-LINK:DROP-REJECTED
   s" user:vic" TOKEN-OF LINKED T=
   s" user:vic" LINK-FILE FS:FILE? TTRUE ;

\ The key's link's token stale from now, and unexpired for LEEWAY-S more.
: STALED ( str -- ) 3600 LEEWAY-S - OAUTH-LINK-TEST:AGED ;

: STALE-KEPT ( -- )
   s" DROP-REJECTED of a stale held token keeps the link, asking nothing"
   T-LABEL
   s" user:wes" s" sap-1" LINKED-AS 302 T=
   s" user:wes" TOKEN-KEPT
   s" user:wes" STALED
   TEST-ISSUER:REFRESHES BEFORE !
   s" user:wes" KEPT$ OAUTH-LINK:DROP-REJECTED
   TEST-ISSUER:REFRESHES BEFORE @ T=
   s" user:wes" LINK-FILE FS:FILE? TTRUE
   s" the next TOKEN renews the link" T-LABEL
   s" user:wes" TOKEN-OF LINKED T=
   TEST-ISSUER:REFRESHES BEFORE @ 1+ T= ;

\ The renewal is held at the server while DROP-REJECTED runs.
: RENEWING-KEPT ( -- )
   s" DROP-REJECTED of a stale token under renewal keeps the link" T-LABEL
   s" user:xen" s" sap-1" LINKED-AS 302 T=
   s" user:xen" TOKEN-KEPT
   s" user:xen" STALED
   s" user:xen" ASK-KEY COPY ASK-KEY-U !
   TEST-ISSUER:REFRESHES BEFORE !
   TEST-ISSUER:HOLD-REFRESHES
   ['] ASK ASKER TASK:ACTIVATE
   [: TEST-ISSUER:REFRESHES BEFORE @ > ;] TEST-WAIT:POLL
   s" user:xen" KEPT$ OAUTH-LINK:DROP-REJECTED
   s" user:xen" LINK-FILE FS:FILE? TTRUE
   TEST-ISSUER:RELEASE-REFRESHES
   ASKER JOINED LINKED T=
   s" user:xen" TOKEN-OF LINKED T=
   TEST-ISSUER:REFRESHES BEFORE @ 1+ T= ;

: RESTARTED ( -- )
   s" START again answers a link's token under a new serial" T-LABEL
   s" user:ana" SERIAL-OF LINKED T=
   SERIAL @ {: old:n :}
   RESTART
   s" user:ana" SERIAL-OF LINKED T=
   GOT$ FIRST-TOKEN$ T$=
   SERIAL @ old T<>
   s" a renewed link is renewed after START by its renewal's refresh token"
   T-LABEL
   s" user:gus" 3600 OAUTH-LINK-TEST:AGED
   s" user:gus" TOKEN-OF LINKED T=
   PRESENTED$ STR:LEN 0 > TTRUE
   PRESENTED$ ROTATED-FROM$ STR:= TFALSE
   s" START under another key keeps a link's file and holds no link" T-LABEL
   true REKEY !  RESTART
   s" user:ana" TOKEN-OF ABSENT T=
   s" user:ana" LINK-FILE FS:FILE? TTRUE
   s" START under the link's own key holds it again" T-LABEL
   false REKEY !  RESTART
   s" user:ana" TOKEN-OF LINKED T=
   HTTP:STOP ;

\ Mode 0500 lets no file be made in the store.
: UNSAVED ( -- )
   HB-TARGET-WINDOWS? if exit then
   s" /" FS:OWN-DIR? if exit then
   s" a renewal whose save fails throws FS's code" T-LABEL
   s" user:pia" s" sap-1" LINKED-AS 302 T=
   s" user:pia" 3600 OAUTH-LINK-TEST:AGED
   STORE$ $140 FS:CHMOD-MODE
   [: [: s" user:pia" TOKEN-OF drop ;] E-FS-OPEN TTHROWSQ ;] CAPTURED
   KEPT @ 0 VEC:RESIZE  PRESENTED$ KEPT @ VEC:APPEND
   LOG$ s" , so the request fails: " STR:CONTAINS? TTRUE
   s" a later TOKEN whose save fails too is linked and logs it" T-LABEL
   TEST-ISSUER:REFRESHES {: before:n :}
   [: s" user:pia" TOKEN-OF LINKED T= ;] CAPTURED
   STORE$ FS:MODE-PRIVATE-DIR FS:CHMOD-MODE
   LOG$ s" , which stays a change behind until a later look saves it: "
   STR:CONTAINS? TTRUE
   LOG$ s" , so the request fails: " STR:CONTAINS? TFALSE
   s" the next TOKEN saves the renewed link again, renewing nothing" T-LABEL
   s" user:pia" TOKEN-OF LINKED T=
   TEST-ISSUER:REFRESHES before T=
   s" after START its renewal presents the failed save's new refresh token"
   T-LABEL
   RESTART
   s" user:pia" 3600 OAUTH-LINK-TEST:AGED
   s" user:pia" TOKEN-OF LINKED T=
   PRESENTED$ STR:LEN 0 > TTRUE
   PRESENTED$ KEPT @ VEC:BYTES STR:= TFALSE ;

\ Mode 0500 lets no file be made in the store; the token endpoint then
\ answers 503 to the renewal of the link behind.
: BEHIND-RENEWED ( -- )
   HB-TARGET-WINDOWS? if exit then
   s" /" FS:OWN-DIR? if exit then
   s" a renewal of a link behind saves it before it asks" T-LABEL
   s" user:rae" s" sap-1" LINKED-AS 302 T=
   s" user:rae" 3600 OAUTH-LINK-TEST:AGED
   STORE$ $140 FS:CHMOD-MODE
   [: [: s" user:rae" TOKEN-OF drop ;] E-FS-OPEN TTHROWSQ ;] CAPTURED
   STORE$ FS:MODE-PRIVATE-DIR FS:CHMOD-MODE
   KEPT @ 0 VEC:RESIZE  PRESENTED$ KEPT @ VEC:APPEND
   s" user:rae" 7200 OAUTH-LINK-TEST:AGED
   s" " 503 FAIL-WITH
   s" user:rae" TOKEN-OF UNAVAILABLE T=
   ANSWERING
   PRESENTED$ KEPT @ VEC:BYTES STR:= TFALSE
   KEPT @ 0 VEC:RESIZE  PRESENTED$ KEPT @ VEC:APPEND
   s" after START its renewal presents the newest refresh token" T-LABEL
   RESTART
   s" user:rae" 3600 OAUTH-LINK-TEST:AGED
   s" user:rae" TOKEN-OF LINKED T=
   PRESENTED$ KEPT @ VEC:BYTES T$= ;

\ ISSUER! names this server's URL and is rejected while HTTP serves, so the
\ server starts once to take a port and serves again on it.
: SERVE-CASES ( -- )
   TEST-BEARER:NO-BOUNDS
   LOG-INIT
   NEW-VEC BODY !  NEW-VEC HEADS !  NEW-VEC KEPT !  NEW-VEC TEXT !
   NEW-VEC GOT !  NEW-VEC FILE-B !  NEW-VEC NAMED !
   NEW-VEC ASKED-B !  NEW-VEC WAITED-B !
   s" /done" TARGET-ASKED COPY TARGET-ASKED-U !
   s" app" s" s3cr&t+1" s" " TEST-ISSUER:CLIENT+
   s" link" s" " s" " TEST-ISSUER:CLIENT+
   HTTP:ROUTES-RESET  ROUTES
   0 SERVE-ON
   ADDRESSES
   HTTP:STOP
   ISSUER$ s" api://up" KEYS-URL$ BEARER:ISSUER!
   ENDPOINT$ s" app" s" s3cr&t+1" BEARER:CLIENT!
   UNSTARTED
   SESSION-START
   SETTINGS
   LINK-START
   PORT-KEPT @ SERVE-ON
   s" START while serving is E-HTTP-STATE" T-LABEL
   [: LINK-START ;] E-HTTP-STATE TTHROWSQ
   E-HTTP-STATE REASON:TEXT$
   s" OAUTH-LINK:START while HTTP serves; call it before HTTP:START or after HTTP:STOP"
   T$=
   SESSION-ID SIGNED-IN  OTHER-ID SIGNED-IN
   AUTHORIZES LINKS UNPROVEN DECLINED UNREDEEMED MALFORMED UNREACHED RENEWS
   SHARED RELINKED RELOOKED UNAVAILED DROPS INTERACTED LOGGED
   UNSAVED BEHIND-RENEWED
   DROPS-REJECTED RENEWED-KEPT STALE-KEPT RENEWING-KEPT RESTARTED ;

T-RESET
SERVE-CASES
T-REPORT

;package
