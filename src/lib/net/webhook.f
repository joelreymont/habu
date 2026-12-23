\ webhook.f - signed calls to a subscriber's webhook, as MCP Events makes them:
\ VERIFY proves the address with one POST of a fresh challenge, whose 2xx reply
\ must echo it, and DELIVER sends an event, one POST of its body. Each call is
\ signed as Standard Webhooks says: webhook-signature is `v1,` and the base64
\ HMAC-SHA-256 of `<webhook-id>.<webhook-timestamp>.<body>`, the body's exact
\ bytes, under the key a `whsec_` secret holds in base64.
\ An address is reached over HTTPS alone and only when it is public, trusting
\ libcurl's default CAs, and no redirect is followed. No log line and no error
\ text holds the secret, the address or a body.
\ STORAGE CLASS. None: a call's texts live for the call, its decoded key on the
\ wiping heap.

require src/lib/error.f
require src/lib/adt/option.f
require src/lib/base64.f
require src/lib/crypto/evp.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/log.f
require src/lib/memory.f
require src/lib/net/curl.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f

package WEBHOOK

private

-10360 constant E-FIRST
-10369 constant E-LAST

public

-10360 s" a webhook secret is not `whsec_` and the base64 of 24 to 64 bytes"
   ERROR:CODE E-KEY

private

\ The random bytes of a challenge and of a verification's webhook-id, the
\ libcurl code of a timeout (CURLE_OPERATION_TIMEDOUT), the whole request's
\ limit and the most of a reply kept.
32 constant RANDOM-BYTES
28 constant TIMEDOUT
10000 constant TIMEOUT-MS
4096 constant REPLY-LIMIT

\ The bounds of a decoded key.
24 constant KEY-MIN
64 constant KEY-MAX

: NEW-BYTES ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;


: BASE64-CODE? ( n -- bool )
   {: code:n :}
   code E-BASE64-FIRST <= code E-BASE64-LAST >= and ;


\ The bytes the base64 text holds, appended. BASE64's own rejection quotes a
\ byte of the text, so E-KEY takes its place.
: DECODED ( str ^VEC:vector<u8> -- )
   {: text:str key:^ :}
   [: [: text key BASE64:DECODE+ ;] REASON:HIDDEN ;] catch {: code:n :}
   code 0= if exit then
   code BASE64-CODE? if E-KEY throw then
   code throw ;


: PREFIX$ ( -- str ) s" whsec_" ;


\ The key the secret holds, appended to an empty vector; E-KEY for a secret
\ without the prefix, whose rest is no base64 or whose key is out of bounds.
: KEY+ ( str ^VEC:vector<u8> -- )
   {: secret:str key:^ :}
   secret PREFIX$ STR:STARTS-WITH? 0= if E-KEY throw then
   PREFIX$ STR:LEN {: at:n :}
   secret at secret STR:LEN at - STR:SLICE key DECODED
   key VEC:COUNT {: u:n :}
   u KEY-MIN < u KEY-MAX > or if E-KEY throw then ;


\ What is signed, `<id>.<stamp>.<body>`, appended.
: MESSAGE+ ( str str str ^VEC:vector<u8> -- )
   {: id:str stamp:str body:str m:^ :}
   id m VEC:APPEND  s" ." m VEC:APPEND
   stamp m VEC:APPEND  s" ." m VEC:APPEND
   body m VEC:APPEND ;


\ The webhook-signature of a call's id, timestamp and body under the key,
\ appended.
: SIGNATURE+ ( str str str str ^VEC:vector<u8> -- )
   {: id:str stamp:str body:str key:str v:^ :}
   NEW-BYTES {: m:^ :}
   [: id stamp body m MESSAGE+
      m VEC:COUNT  key m VEC:BYTES m CRYPTO:HMAC-SHA256
      s" v1," v VEC:APPEND
      m swap VEC:AT CRYPTO:MAC-BYTES >str v BASE64:ENCODE+ ;]
   [: m VEC:DELETE ;] finally ;


\ Whether a reader code is the reply's fault: a text that is no JSON value
\ or repeats a member's name.
: REPLY-FAULT? ( n -- bool )
   {: code:n :} code JSON:INPUT-FAULT? code JSON:E-MEMBER = or ;


\ Whether the value is an object whose challenge is a string holding the
\ challenge sent, compared in constant time.
: ECHOED? ( JSON:value str -- bool )
   {: v sent:str :}
   v JSON:OBJECT? 0= if false exit then
   v s" challenge" JSON:FIND MATCH option
      none OF false ENDOF
      some OF
         {: c :}
         c JSON:STRING? 0= if false exit then
         c [: sent CRYPTO:SAME? ;] JSON:WITH-STRING
      ENDOF
   ;MATCH ;


\ Whether the reply echoes the challenge sent (ECHOED?); a reply the
\ parser rejects does not.
: ANSWERED? ( str str -- bool )
   {: reply:str sent:str :}
   reply [: JSON:PARSE ;] catch {: code:n :}
   code 0<> if
      code REPLY-FAULT? 0= if code throw then
      drop false exit
   then
   sent ECHOED? ;

public

\ VERIFY's outcomes.
0 constant VERIFIED
1 constant TIMEOUT
2 constant UNREACHABLE
3 constant CHALLENGE-FAILED

\ DELIVER's outcomes.
4 constant ACCEPTED
5 constant GONE
6 constant TOO-LARGE
7 constant REFUSED
8 constant REJECTED

\ The MCP Events data.reason of a VERIFY outcome, empty for any other.
: REASON$ ( n -- str )
   {: outcome:n :}
   outcome TIMEOUT = if s" timeout" exit then
   outcome UNREACHABLE = if s" unreachable" exit then
   outcome CHALLENGE-FAILED = if s" challenge_failed" exit then
   s" " ;

private

\ DELIVER's outcome of a reply's HTTP status: 2xx ACCEPTED, 410 GONE, 413
\ TOO-LARGE; a transient refusal, 0 for no reply, 408, 429 or 5xx,
\ REFUSED; any other REJECTED.
: STATUS-OUTCOME ( n -- n )
   {: status:n :}
   status 200 >= status 299 <= and if ACCEPTED exit then
   status 410 = if GONE exit then
   status 413 = if TOO-LARGE exit then
   status 0= status 408 = or status 429 = or if REFUSED exit then
   status 500 >= status 599 <= and if REFUSED exit then
   REJECTED ;


\ VERIFY's outcome of a whole reply, of its HTTP status and bytes, to the
\ challenge sent: VERIFIED when the status is 2xx and the bytes are a JSON
\ object whose challenge is the one sent, else CHALLENGE-FAILED.
: ECHO-OUTCOME ( n str str -- n )
   {: status:n reply:str sent:str :}
   status 200 < status 299 > or if CHALLENGE-FAILED exit then
   reply sent ANSWERED? if VERIFIED exit then
   CHALLENGE-FAILED ;


\ An exchange's texts: VERIFY's challenge, the webhook-id, timestamp and
\ signature, the body sent, the decoded key, the line a header is built in and
\ the reply. A lent record is zero, so VECTORS-DELETED deletes only the vectors
\ VECTORS-MADE made.
STRUCTURE exchange DERIVE addr
   FIELD challenge ^VEC:vector<u8>
   FIELD id ^VEC:vector<u8>
   FIELD stamp ^VEC:vector<u8>
   FIELD signature ^VEC:vector<u8>
   FIELD body ^VEC:vector<u8>
   FIELD key ^VEC:vector<u8>
   FIELD line ^VEC:vector<u8>
   FIELD reply ^VEC:vector<u8>
;STRUCTURE

: VECTORS-MADE ( ^exchange -- )
   {: x:^ :}
   HEAP:WIPING VEC:NEW-BYTES x EXCHANGE-KEY !
   NEW-BYTES x EXCHANGE-CHALLENGE !  NEW-BYTES x EXCHANGE-ID !
   NEW-BYTES x EXCHANGE-STAMP !  NEW-BYTES x EXCHANGE-SIGNATURE !
   NEW-BYTES x EXCHANGE-BODY !  NEW-BYTES x EXCHANGE-LINE !
   NEW-BYTES x EXCHANGE-REPLY ! ;

: VECTORS-DELETED ( ^exchange -- )
   {: x:^ :}
   x EXCHANGE-KEY @ VEC:DELETE
   x EXCHANGE-CHALLENGE @ VEC:DELETE  x EXCHANGE-ID @ VEC:DELETE
   x EXCHANGE-STAMP @ VEC:DELETE  x EXCHANGE-SIGNATURE @ VEC:DELETE
   x EXCHANGE-BODY @ VEC:DELETE  x EXCHANGE-LINE @ VEC:DELETE
   x EXCHANGE-REPLY @ VEC:DELETE ;

: CHALLENGE$ ( ^exchange -- str ) EXCHANGE-CHALLENGE @ VEC:BYTES ;
: ID$ ( ^exchange -- str ) EXCHANGE-ID @ VEC:BYTES ;
: STAMP$ ( ^exchange -- str ) EXCHANGE-STAMP @ VEC:BYTES ;
: SIGNATURE$ ( ^exchange -- str ) EXCHANGE-SIGNATURE @ VEC:BYTES ;
: BODY$ ( ^exchange -- str ) EXCHANGE-BODY @ VEC:BYTES ;


\ Fresh random bytes, drawn into the line, appended in base64url.
: RANDOM-TEXT+ ( ^exchange ^VEC:vector<u8> -- )
   {: x:^ v:^ :}
   x EXCHANGE-LINE @ {: raw:^ :}
   RANDOM-BYTES raw CRYPTO:RANDOM+
   raw VEC:BYTES v BASE64:ENCODE-URL+  raw 0 VEC:RESIZE ;


\ A fresh webhook-id and challenge, then the body that carries the challenge.
: CHALLENGED ( ^exchange -- )
   {: x:^ :}
   s" msg_" x EXCHANGE-ID @ VEC:APPEND
   x x EXCHANGE-ID @ RANDOM-TEXT+
   x x EXCHANGE-CHALLENGE @ RANDOM-TEXT+
   x EXCHANGE-BODY @ {: body:^ :}
   s\" {\"type\":\"verification\",\"challenge\":\"" body VEC:APPEND
   x CHALLENGE$ body VEC:APPEND  s\" \"}" body VEC:APPEND ;


\ The timestamp, now, and the signature of the exchange's id and body.
: SIGNED ( ^exchange -- )
   {: x:^ :}
   epoch-seconds FMT:INT$ x EXCHANGE-STAMP @ VEC:APPEND
   x ID$ x STAMP$ x BODY$ x EXCHANGE-KEY @ VEC:BYTES
   x EXCHANGE-SIGNATURE @ SIGNATURE+ ;


: OK? ( CURL:status -- bool )
   MATCH CURL:status ok OF true ENDOF failed OF drop false ENDOF ;MATCH ;


\ The request's options on h, the address rule's first: false at the first
\ that CURL rejects.
: OPTIONS? ( CURL:handle str [ CURL:handle -- CURL:status ] -- bool )
   {: h:CURL:handle url:str rule :}
   h rule execute OK? 0= if false exit then
   h url CURL:URL! OK? 0= if false exit then
   h s" POST" str> CURL:METHOD! OK? 0= if false exit then
   h TIMEOUT-MS >MS CURL:TIMEOUT! OK? ;


\ The header `name: value` on h, built in the exchange's line.
: HEADER? ( CURL:handle ^exchange str str -- bool )
   {: h:CURL:handle x:^ name:str value:str :}
   x EXCHANGE-LINE @ {: line:^ :}
   line 0 VEC:RESIZE
   name line VEC:APPEND  s" : " line VEC:APPEND  value line VEC:APPEND
   h line VEC:BYTES CURL:HEADER+ OK? ;


\ The headers and the body on h: false at the first that CURL rejects.
: HEADERS? ( CURL:handle ^exchange str -- bool )
   {: h:CURL:handle x:^ sub:str :}
   h x s" Content-Type" s" application/json" HEADER?
   0= if false exit then
   h x s" webhook-id" x ID$ HEADER? 0= if false exit then
   h x s" webhook-timestamp" x STAMP$ HEADER? 0= if false exit then
   h x s" webhook-signature" x SIGNATURE$ HEADER? 0= if false exit then
   h x s" X-MCP-Subscription-Id" sub HEADER? 0= if false exit then
   h x BODY$ CURL:BODY! OK? ;


\ The outcome of a whole reply of the HTTP status (ECHO-OUTCOME).
: REPLY-OUTCOME ( n ^exchange -- n )
   {: status:n x:^ :}
   status x EXCHANGE-REPLY @ VEC:BYTES x CHALLENGE$ ECHO-OUTCOME ;


\ The outcome of the transfer and its HTTP status, 0 for none.
: OUTCOME ( CURL:fetch-result ^exchange -- n n )
   {: r:CURL:fetch-result x:^ :}
   r MATCH CURL:fetch-result
      response OF
         drop CURL:HTTP-STATUS>N {: status:n :}
         status x REPLY-OUTCOME status
      ENDOF
      truncated OF drop CURL:HTTP-STATUS>N CHALLENGE-FAILED swap ENDOF
      failed OF
         CURL:CODE>N TIMEDOUT = if TIMEOUT else UNREACHABLE then 0
      ENDOF
   ;MATCH ;


\ DELIVER's outcome of the transfer and its HTTP status, 0 for none.
: DELIVERY-OUTCOME ( CURL:fetch-result ^exchange -- n n )
   drop MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop CURL:HTTP-STATUS>N ENDOF
      failed OF drop 0 ENDOF
   ;MATCH
   dup STATUS-OUTCOME swap ;


\ The outcome of the signed POST on h under the address rule and its HTTP
\ status, 0 for none, as judge reads the transfer (OUTCOME, DELIVERY-OUTCOME);
\ a step CURL rejects is the unsent outcome.
: SENT ( CURL:handle ^exchange str str [ CURL:handle -- CURL:status ] n
   [ CURL:fetch-result ^exchange -- n n ] -- n n )
   {: h:CURL:handle x:^ url:str sub:str rule unsent:n judge :}
   h url rule OPTIONS? 0= if unsent 0 exit then
   h x sub HEADERS? 0= if unsent 0 exit then
   h REPLY-LIMIT >LEN x EXCHANGE-REPLY @ CURL:PERFORM x judge execute ;


\ SENT on a new handle, cleaned up after it, on a throw too.
: POSTED ( ^exchange str str [ CURL:handle -- CURL:status ] n
   [ CURL:fetch-result ^exchange -- n n ] -- n n )
   {: x:^ url:str sub:str rule unsent:n judge :}
   x SIGNED
   CURL:INIT MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop unsent 0 exit ENDOF
   ;MATCH {: h:CURL:handle :}
   [: h x url sub rule unsent judge SENT ;] [: h CURL:CLEANUP ;] finally ;


\ The verification on the lent record, its vectors deleted after it, on a
\ throw too.
: EXCHANGED ( str str str [ CURL:handle -- CURL:status ] ^exchange -- n n )
   {: url:str sub:str secret:str rule x:^ :}
   [: x VECTORS-MADE  secret x EXCHANGE-KEY @ KEY+  x CHALLENGED
      x url sub rule UNREACHABLE [: OUTCOME ;] POSTED ;]
   [: x VECTORS-DELETED ;] finally ;


\ The delivery on the lent record, its vectors deleted after it, on a
\ throw too.
: DELIVERED ( str str str str str [ CURL:handle -- CURL:status ] ^exchange
   -- n n )
   {: body:str id:str sub:str url:str secret:str rule x:^ :}
   [: x VECTORS-MADE  secret x EXCHANGE-KEY @ KEY+
      id x EXCHANGE-ID @ VEC:APPEND  body x EXCHANGE-BODY @ VEC:APPEND
      x url sub rule REFUSED [: DELIVERY-OUTCOME ;] POSTED ;]
   [: x VECTORS-DELETED ;] finally ;


: OUTCOME$ ( n -- str )
   dup VERIFIED = if drop s" verified" exit then
   REASON$ ;


\ A verification's line: at debug when verified, else at info, its reason
\ word the outcome.
: LOGGED ( n n n -- )
   {: outcome:n status:n start:n :}
   outcome VERIFIED = if LOG:DEBUG else LOG:INFO then
   s" webhook" LOG:LINE
   s" verify " LOG:TEXT+ outcome OUTCOME$ LOG:TEXT+
   s"  status " LOG:TEXT+ status LOG:INT+
   s"  in " LOG:TEXT+ mono-ns start - 1000000 / LOG:INT+
   s"  ms" LOG:TEXT+ LOG:;LINE ;


\ VERIFY and DELIVER under an address rule, which sets on the handle where it
\ may connect.
: VERIFY-UNDER ( str str str [ CURL:handle -- CURL:status ] -- n )
   {: url:str sub:str secret:str rule :}
   mono-ns {: start:n :}
   url sub secret rule [type] exchange [: EXCHANGED ;] MEM:WITH-RECORD
   {: outcome:n status:n :}
   outcome status start LOGGED
   outcome ;

: DELIVER-UNDER ( str str str str str [ CURL:handle -- CURL:status ] -- n n )
   [type] exchange [: DELIVERED ;] MEM:WITH-RECORD ;

public

\ The outcome of verifying the subscriber's URL for the subscription under the
\ secret: one POST of a fresh challenge, VERIFIED when a 2xx reply is a JSON
\ object whose challenge is the one sent. A transfer that timed out is TIMEOUT,
\ any other that failed UNREACHABLE, and every other reply CHALLENGE-FAILED.
\ Before anything is sent, a secret that is no `whsec_` key throws E-KEY, and
\ a URL that is empty or holds a 0 byte, or a subscription id that holds a 0
\ byte, CR or LF, throws CURL:E-OPERAND or E-FFI-NUL.
: VERIFY ( str str str -- n )
   {: url:str sub:str secret:str :}
   url sub secret [: CURL:PUBLIC-ONLY! ;] VERIFY-UNDER ;


\ The outcome of delivering an event's body, under its event id, to the
\ subscription's URL under its secret, and the reply's HTTP status, 0 for none:
\ one POST of the body's exact bytes, ACCEPTED for a 2xx status, GONE for 410,
\ TOO-LARGE for 413, REFUSED, worth another try, for 408, 429 or 5xx, and
\ REJECTED for any other. A transfer that failed or timed out, or that was kept
\ from an address that is not public, is REFUSED. Before anything is sent, a
\ secret that is no `whsec_` key throws E-KEY, and a URL that is empty or holds
\ a 0 byte, or an id that holds a 0 byte, CR or LF, throws CURL:E-OPERAND or
\ E-FFI-NUL.
: DELIVER ( str str str str str -- n n )
   {: body:str id:str sub:str url:str secret:str :}
   body id sub url secret [: CURL:PUBLIC-ONLY! ;] DELIVER-UNDER ;

;package
