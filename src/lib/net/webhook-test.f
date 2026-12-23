\ webhook-test.f - WEBHOOK's signature against the Standard Webhooks
\ specification's example, the bounds of a secret, the outcome of each HTTP
\ status class and of an echo that differs, and one whole VERIFY and DELIVER
\ against TEST-TLS-PEER's server on loopback, whose log shows the request.
\ PUBLIC-ONLY! refuses loopback, so those two run under PEER-RULE, and the
\ public words' calls to the same server never reach it.
\ While a call holds the main task, ANSWERER replies once the server's log
\ holds the whole request; a call that never reaches the server ends by its own
\ limit, and ANSWERER is then stopped.
\ Run: bin/hb --load src/lib/net/webhook-test.f </dev/null
HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/adt/option.f
require src/lib/base64.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/net/curl.f
require src/lib/net/test-tls-peer.f
require src/lib/net/webhook.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/vector.f

package WEBHOOK-TEST

EXPORT WEBHOOK:SIGNATURE+
EXPORT WEBHOOK:STATUS-OUTCOME
EXPORT WEBHOOK:ECHO-OUTCOME
EXPORT WEBHOOK:VERIFY-UNDER
EXPORT WEBHOOK:DELIVER-UNDER

: NEW-BYTES ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

\ A secret, a text built for one call, the peer's CA and its log as last read.
TYPED-VARIABLE SECRET ^VEC:vector<u8>
TYPED-VARIABLE TEXT ^VEC:vector<u8>
TYPED-VARIABLE PEER-CA ^VEC:vector<u8>
TYPED-VARIABLE PEER-LOG ^VEC:vector<u8>

: MADE ( -- )
   NEW-BYTES SECRET !  NEW-BYTES TEXT !
   NEW-BYTES PEER-CA !  NEW-BYTES PEER-LOG ! ;

: UNMADE ( -- )
   SECRET @ VEC:DELETE  TEXT @ VEC:DELETE
   PEER-CA @ VEC:DELETE  PEER-LOG @ VEC:DELETE ;

: SECRET$ ( -- str ) SECRET @ VEC:BYTES ;


\ The specification's example.
: EXAMPLE-KEY$ ( -- str ) s" MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw" ;

: SIGNED$ ( str str str -- str )
   {: id:str stamp:str body:str :}
   NEW-BYTES {: key:^ :}
   EXAMPLE-KEY$ key BASE64:DECODE+
   TEXT @ 0 VEC:RESIZE
   [: id stamp body key VEC:BYTES TEXT @ SIGNATURE+ ;]
   [: key VEC:DELETE ;] finally
   TEXT @ VEC:BYTES ;

: KNOWN-SIGNATURE ( -- )
   s" the Standard Webhooks example is signed as its specification says" T-LABEL
   s" msg_p5jXN8AQM9LWM0D4loKWxJek" s" 1614265330"
   s\" {\"test\": 2432232314}" SIGNED$
   s" v1,g0hM9SsE+OTPJTGt/tmIKtSyZlE3uFJELVlNIOLJ1OE=" T$= ;


\ How often a call asked its address rule, the first step of a request.
variable ASKED

: COUNTED-RULE ( CURL:handle -- CURL:status ) 1 ASKED +!  CURL:PUBLIC-ONLY! ;

: LOOPBACK$ ( -- str ) s" https://127.0.0.1:1/" ;

\ VERIFY and DELIVER throw E-KEY for the secret before they ask for a request.
: BAD-SECRET ( str -- )
   {: secret:str :}
   0 ASKED !
   [: LOOPBACK$ s" sub-1" secret [: COUNTED-RULE ;] VERIFY-UNDER drop ;]
   WEBHOOK:E-KEY TTHROWSQ
   [: s" {}" s" evt-1" s" sub-1" LOOPBACK$ secret [: COUNTED-RULE ;]
      DELIVER-UNDER 2drop ;]
   WEBHOOK:E-KEY TTHROWSQ
   ASKED @ 0 T= ;

: GOOD-SECRET ( str -- )
   {: secret:str :}
   0 ASKED !
   LOOPBACK$ s" sub-1" secret [: COUNTED-RULE ;] VERIFY-UNDER
   WEBHOOK:UNREACHABLE T=
   ASKED @ 1 T= ;

\ The secret of a key of n bytes.
: SIZED$ ( n -- str )
   {: n:n :}
   NEW-BYTES {: key:^ :}
   key n VEC:RESIZE-N
   SECRET @ {: v:^ :}
   v 0 VEC:RESIZE  s" whsec_" v VEC:APPEND
   key VEC:BYTES v BASE64:ENCODE+  key VEC:DELETE
   SECRET$ ;

: SECRETS ( -- )
   s" a key of 23 bytes is rejected" T-LABEL  23 SIZED$ BAD-SECRET
   s" a key of 24 bytes is taken" T-LABEL  24 SIZED$ GOOD-SECRET
   s" a key of 64 bytes is taken" T-LABEL  64 SIZED$ GOOD-SECRET
   s" a key of 65 bytes is rejected" T-LABEL  65 SIZED$ BAD-SECRET
   s" a secret without whsec_ is rejected" T-LABEL
   EXAMPLE-KEY$ BAD-SECRET
   s" wrong_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw" BAD-SECRET
   s" a secret that is no base64 is rejected" T-LABEL
   s" whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaS!" BAD-SECRET ;


: STATUSES ( -- )
   s" DELIVER's outcome of each status class" T-LABEL
   200 STATUS-OUTCOME WEBHOOK:ACCEPTED T=
   299 STATUS-OUTCOME WEBHOOK:ACCEPTED T=
   302 STATUS-OUTCOME WEBHOOK:REJECTED T=
   400 STATUS-OUTCOME WEBHOOK:REJECTED T=
   410 STATUS-OUTCOME WEBHOOK:GONE T=
   413 STATUS-OUTCOME WEBHOOK:TOO-LARGE T=
   408 STATUS-OUTCOME WEBHOOK:REFUSED T=
   429 STATUS-OUTCOME WEBHOOK:REFUSED T=
   500 STATUS-OUTCOME WEBHOOK:REFUSED T=
   599 STATUS-OUTCOME WEBHOOK:REFUSED T=
   0 STATUS-OUTCOME WEBHOOK:REFUSED T= ;

: ECHOES ( -- )
   s" a 2xx reply that echoes the challenge is verified" T-LABEL
   200 s\" {\"challenge\":\"abc\"}" s" abc" ECHO-OUTCOME WEBHOOK:VERIFIED T=
   s" an echo that differs, is no string, is absent or is no JSON fails" T-LABEL
   200 s\" {\"challenge\":\"abd\"}" s" abc" ECHO-OUTCOME
   WEBHOOK:CHALLENGE-FAILED T=
   200 s\" {\"challenge\":1}" s" abc" ECHO-OUTCOME WEBHOOK:CHALLENGE-FAILED T=
   200 s" {}" s" abc" ECHO-OUTCOME WEBHOOK:CHALLENGE-FAILED T=
   200 s" abc" s" abc" ECHO-OUTCOME WEBHOOK:CHALLENGE-FAILED T=
   s" the challenge echoed under a status that is no 2xx fails" T-LABEL
   302 s\" {\"challenge\":\"abc\"}" s" abc" ECHO-OUTCOME
   WEBHOOK:CHALLENGE-FAILED T= ;


: EXPECT-OK ( CURL:status -- )
   MATCH CURL:status ok OF true ENDOF failed OF drop false ENDOF ;MATCH TTRUE ;

\ Any address, the peer's CA trusted beside the default ones.
: PEER-RULE ( CURL:handle -- CURL:status )
   {: h:CURL:handle :}
   h PEER-CA @ VEC:BYTES CURL:CA! EXPECT-OK
   h CURL:HTTPS-DIRECT! ;

TYPED-VARIABLE PEER-URL ^VEC:vector<u8>

: URL$ ( -- str ) PEER-URL @ VEC:BYTES ;

: URL! ( -- )
   NEW-BYTES PEER-URL !
   s" https://localhost:" PEER-URL @ VEC:APPEND
   TEST-TLS-PEER:PORT FMT:INT$ PEER-URL @ VEC:APPEND
   s" /hook" PEER-URL @ VEC:APPEND ;

\ The peer's log from the byte FROM on, valid until the next read. The server
\ only appends to it, so every byte of the size read first is there.
variable FROM

: LOG-SIZE ( -- n ) s" server.log" TEST-TLS-PEER:IN-DIR FS:FILE-SIZE ;

: HEARD$ ( -- str )
   LOG-SIZE FROM @ - {: size:n :}
   PEER-LOG @ {: v:^ :}
   v size VEC:RESIZE-N
   s" server.log" TEST-TLS-PEER:IN-DIR FROM @ v VEC:BYTES STR:DATA size
   FS:READ-AT
   v VEC:BYTES ;

\ The text between the first of the opening text and the first of the closing
\ one after it, empty while either is missing.
: BETWEEN$ ( str str str -- str )
   {: s:str opening:str closing:str :}
   s opening STR:FIND-SUB MATCH option
      none OF s" " exit ENDOF
      some OF IDX>N opening STR:LEN + ENDOF
   ;MATCH {: at:n :}
   s closing at STR:FIND-SUB-FROM MATCH option
      none OF s" " ENDOF
      some OF IDX>N {: end:n :} s at end at - STR:SLICE ENDOF
   ;MATCH ;

\ The body's bytes but for the quote and brace each body of this test ends with.
: BODY-START$ ( -- str ) HEARD$ s\" \r\n\r\n" s\" \"}" BETWEEN$ ;

: HEADER$ ( str -- str )
   {: opening:str :} HEARD$ opening s\" \r\n" BETWEEN$ ;

: BODY-HEARD? ( -- bool ) BODY-START$ STR:LEN 0<> ;

: BODY-AWAITED ( -- ) [: BODY-HEARD? ;] TEST-WAIT:POLL ;

\ The verification's own challenge in a 200; 16 is the bytes around it.
: ECHO-ANSWERED ( -- )
   BODY-AWAITED
   HEARD$ s\" \"challenge\":\"" s\" \"}" BETWEEN$ {: c:str :}
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" HTTP/1.1 200 OK\r\nContent-Length: " v VEC:APPEND
   c STR:LEN 16 + FMT:INT$ v VEC:APPEND
   s\" \r\n\r\n{\"challenge\":\"" v VEC:APPEND  c v VEC:APPEND
   s\" \"}" v VEC:APPEND
   v VEC:BYTES TEST-TLS-PEER:SCRIPTED ;

: EVENT-ANSWERED ( -- )
   BODY-AWAITED
   s\" HTTP/1.1 204 No Content\r\n\r\n" TEST-TLS-PEER:SCRIPTED ;

$100000 TASK:TASK ANSWERER

\ The secret of the example's key.
: EXAMPLE$ ( -- str )
   SECRET @ {: v:^ :}
   v 0 VEC:RESIZE  s" whsec_" v VEC:APPEND  EXAMPLE-KEY$ v VEC:APPEND
   SECRET$ ;

\ The request in the log: its content type, subscription and timestamp, one of
\ this test's seconds, and the signature of its own id, timestamp and body.
: HEADERS-HEARD ( str n -- )
   {: body:str start:n :}
   s" the peer heard a JSON POST for the subscription" T-LABEL
   HEARD$ s\" POST /hook HTTP/1.1\r\n" STR:CONTAINS? TTRUE
   s\" \r\nContent-Type: " HEADER$ s" application/json" T$=
   s\" \r\nX-MCP-Subscription-Id: " HEADER$ s" sub-1" T$=
   s" its timestamp is the time of the call" T-LABEL
   s\" \r\nwebhook-timestamp: " HEADER$ STR:>NUMBER? MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH {: at:n :}
   at start >= TTRUE  at epoch-seconds <= TTRUE
   s" its signature is that of its id, timestamp and body" T-LABEL
   HEARD$ {: heard:str :}
   heard s\" \r\nwebhook-signature: " s\" \r\n" BETWEEN$
   heard s\" \r\nwebhook-id: " s\" \r\n" BETWEEN$
   heard s\" \r\nwebhook-timestamp: " s\" \r\n" BETWEEN$
   body SIGNED$ T$= ;

: ANSWERED ( [ -- ] -- )
   LOG-SIZE FROM !  ANSWERER TASK:ACTIVATE ;

: WHOLE-VERIFY ( -- )
   epoch-seconds {: start:n :}
   [: ECHO-ANSWERED ;] ANSWERED
   URL$ s" sub-1" EXAMPLE$ [: PEER-RULE ;] VERIFY-UNDER
   ANSWERER TASK:KILL
   s" VERIFY is verified by its challenge's echo" T-LABEL
   WEBHOOK:VERIFIED T=
   s" its webhook-id is msg_ and 43 characters" T-LABEL
   s\" \r\nwebhook-id: " HEADER$ {: id:str :}
   id s" msg_" STR:STARTS-WITH? TTRUE  id STR:LEN 47 T=
   s" its body carries a challenge alone" T-LABEL
   NEW-BYTES {: body:^ :}
   BODY-START$ body VEC:APPEND  s\" \"}" body VEC:APPEND
   body VEC:BYTES s\" {\"type\":\"verification\",\"challenge\":\""
   STR:STARTS-WITH? TTRUE
   body VEC:COUNT 81 T=
   s" its webhook-id and challenge are different random texts" T-LABEL
   body VEC:BYTES s\" \r\nwebhook-id: msg_" HEADER$ STR:CONTAINS? TFALSE
   body VEC:BYTES start HEADERS-HEARD
   body VEC:DELETE ;

: EVENT$ ( -- str )
   s\" {\"eventId\":\"evt_1\",\"data\":{ },\"name\":\"d\xC3\xA9\"}" ;

: WHOLE-DELIVER ( -- )
   epoch-seconds {: start:n :}
   [: EVENT-ANSWERED ;] ANSWERED
   EVENT$ s" evt_1" s" sub-1" URL$ EXAMPLE$ [: PEER-RULE ;] DELIVER-UNDER
   ANSWERER TASK:KILL
   s" DELIVER answered 204 is accepted" T-LABEL
   204 T=  WEBHOOK:ACCEPTED T=
   s" the peer heard the event's id and exact body" T-LABEL
   s\" \r\nwebhook-id: " HEADER$ s" evt_1" T$=
   HEARD$ EVENT$ STR:CONTAINS? TTRUE
   EVENT$ start HEADERS-HEARD ;

: UNREACHED ( -- )
   s" VERIFY of an address that is not public is unreachable" T-LABEL
   URL$ s" sub-1" EXAMPLE$ WEBHOOK:VERIFY WEBHOOK:UNREACHABLE T=
   s" DELIVER to an address that is not public is refused" T-LABEL
   EVENT$ s" evt_1" s" sub-1" URL$ EXAMPLE$ WEBHOOK:DELIVER
   0 T=  WEBHOOK:REFUSED T= ;

\ The server takes one connection at a time and logs ERROR for one whose
\ client distrusts its certificate, as the public words' would, so once the
\ two whole calls have ended its log holds every connection made before them.
: NOT-REACHED ( -- )
   TEST-TLS-PEER:UNSERVE  0 FROM !
   s" the public words' calls opened no connection to the peer" T-LABEL
   HEARD$ s\" \nERROR\n" STR:COUNT-SUB 0 T= ;

: PEER-CASES ( -- )
   TEST-TLS-PEER:CERTS
   s" ca.pem" TEST-TLS-PEER:IN-DIR PEER-CA @ FS:READ-FILE+ TTRUE
   TEST-TLS-PEER:SCRIPT-SERVE  URL!
   UNREACHED  WHOLE-VERIFY  WHOLE-DELIVER  NOT-REACHED
   PEER-URL @ VEC:DELETE ;

: PEER ( -- )
   s" habu-webhook" TEST-TLS-PEER:SCRATCH
   [: PEER-CASES ;] [: TEST-TLS-PEER:CLEAN ;] finally ;

public

: RUN ( -- )
   T-RESET
   MADE
   KNOWN-SIGNATURE SECRETS STATUSES ECHOES PEER
   UNMADE ;

;package

WEBHOOK-TEST:RUN
T-REPORT
