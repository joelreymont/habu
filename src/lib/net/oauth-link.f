\ oauth-link.f - a host key linked to an account at an outside OAuth 2.0
\ server through the authorization code flow (RFC 6749 4.1, PKCE by RFC
\ 7636), begun by a person signed in through WEB-SESSION. A link is the
\ server's tokens for that account, kept under the key, which the host chooses:
\ a person's or a pre-defined user's. The host calls WEB-SESSION:START, fills a
\ config and calls START before HTTP:START, sends a browser to link a key with
\ AUTHORIZE from a route it guards, and asks the key's current access token
\ with TOKEN from any task, never during WEB-SESSION:START.
\ config: authorize, the server's authorization endpoint URL; token, its token
\ endpoint URL; client, the client id, a public client, which presents no
\ secret (RFC 6749 2.3.1); redirect, the URI the server sends the browser back
\ to, of WEB-SESSION's redirect URI's origin, since both attempt cookies are
\ __Host- cookies of it, whose path this server routes; scope, the scope
\ asked for, empty for none.
\ START ( ^config -- ) checks the texts as WEB-SESSION:START checks its own
\ and adds the GET route of the redirect URI's path, the callback. The texts
\ are borrowed and outlive the server, as literals do. E-HTTP-STATE while HTTP
\ serves or before WEB-SESSION:START; BEARER:E-OPERAND, or URI:ORIGIN's
\ rejection, for an authorize URL, token URL or redirect URI neither https nor
\ http to a loopback IP literal, an authorize URL or redirect URI holding a byte
\ outside $21..$7E, a redirect URI holding a query, fragment or brace or of
\ another origin than WEB-SESSION's, an authorize URL holding a fragment, a
\ client id that is empty or holds a byte outside $21..$7E, or a scope that is
\ not RFC 6749 3.3 scope tokens one space apart, each REASON:TEXT$ naming the
\ setting, its value and the fix; HTTP:E-ROUTE for a path a GET route already
\ covers. Each rejection leaves the previous config in force. START loads
\ nothing: WEB-SESSION:START reads the links' files.
\ AUTHORIZE ( str str HTTP:request HTTP:response -- ), a key and a target,
\ answers the 302 that sends the browser to the server's sign-in, its query
\ code, the client id, the redirect URI, the scope when not empty, as state a
\ fresh verifier's S256 challenge, `.` and the target in base64url, and that
\ challenge as code_challenge, no nonce; it sets the cookie
\ `__Host-link-<challenge>` for 600 seconds, holding the verifier, `.` and in
\ base64url the request's session's digest and the key, sealed by CRYPTO:SEAL
\ under WEB-SESSION's key with the cookie's name as additional data, and
\ clears all but the newest three such cookies the browser sent. It answers
\ 401 signed_out when the request's WEB-SESSION cookie names no held session;
\ BEARER:E-OPERAND for an empty key, a target that is not `/` then bytes
\ $21..$7E or whose state would pass WEB-SESSION's bound, or a key whose
\ cookie would pass the 4096 bytes RFC 6265 6.1 has every browser keep.
\ The callback first answers as WEB-SESSION:ADMIT? does: 403 origin_rejected,
\ 401 signed_out or 503. It takes a state only from the browser holding the
\ cookie of its challenge, whose verifier hashes to it and whose sealed part
\ opens and names the session the guard admitted, else 400 no_link. With the
\ server's error it clears the cookie and answers 403 link_rejected after one
\ log line; with a code it redeems it at the token URL with the verifier,
\ keeps the answer as the key's link in place of any held, saved in
\ WEB-SESSION's store, clears the cookie and sends the browser to the target; a
\ save that fails is logged and throws FS's code. It answers 400 link_failed
\ for E-REJECTED and 502 for E-RESPONSE or a token already stale with no
\ refresh token, each clearing the cookie, and 503 for E-TRANSFER and
\ E-UNAVAILABLE, keeping it.
\ TOKEN ( str ^VEC:vector<u8> -- link ): linked has appended the key's current
\ access token, renewed at the token URL when stale; absent: no link, a stale
\ link with no refresh token, or the server answered the renewal invalid_grant
\ or interaction_required, the link and its file then removed; unavailable: the
\ server gave no usable answer or another error, the link kept; both leave the
\ vector as it was. Parallel calls for one key share one renewal; once it ends,
\ a call whose link was dropped or made again meanwhile looks at the key again.
\ It throws FS's code, after one log line, for a link's file its own renewal
\ could not save, the vector then holding the token and the link the renewed
\ tokens, its file the old ones or, unsynced, the new: a later TOKEN for the key
\ saves it again before it answers or renews, and when that save fails too,
\ logs it and goes on. It throws FS's code too for a dropped link's file it
\ could not remove: one whose renewal was so answered, or a stale one with no
\ refresh token.
\ TOKEN-SERIAL ( str ^VEC:vector<u8> -- n link ) answers as TOKEN, n the
\ serial of the link whose token it appended when linked, else 0, which no
\ link has: a renewal keeps it; a new link, or a START, as at a restart,
\ replaces it with one no link of the process had before.
\ DROP ( str -- ) removes the key's link file, syncs the store and drops the
\ link; it throws FS's code as WEB-SESSION:END does, and never runs during
\ WEB-SESSION:START.
\ DROP-REJECTED ( str str -- ), a key and the access token the outside server
\ rejected, ends the key's link as DROP does when the link holds exactly that
\ token and the token is not stale, throws as DROP does, and never runs during
\ WEB-SESSION:START. It does nothing for a key with no link, for another
\ token, as after a renewal or a new link, or for the held one gone stale,
\ which the next TOKEN renews. A throw leaves the link dropped and its file
\ maybe standing, which DROP removes and this word asked again does not. It
\ asks the server nothing and waits for no renewal.
\ AUTHORIZE and the callback run on an HTTP connection's task.
\ STORAGE CLASS. PROCESS-WIDE: the config's borrowed texts, written before
\ HTTP serves. TASK-LOCAL: four vectors a task's first use makes and its end
\ releases, the main thread's kept by the process: a guard's token, then the
\ admitted session's digest; the text sealed or opened; the sealed bytes; and
\ a text composed or read; each cut to 0 however AUTHORIZE or the callback
\ ends.

require src/lib/string.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/base64.f
require src/lib/log.f
require src/lib/task.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/uri.f
require src/lib/crypto/evp.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/bearer.f
require src/lib/net/web-session.f

package OAUTH-LINK
private
EXPORT BEARER:SECURE
EXPORT BEARER:SETTING
EXPORT BEARER:LINK-CLIENT
EXPORT BEARER:REDEEM-AT
EXPORT HTTP:NOT-RUNNING
EXPORT WEB-SESSION:RAW-BYTES
EXPORT WEB-SESSION:SECRET-LEN
EXPORT WEB-SESSION:STATE-MOST
EXPORT WEB-SESSION:LINK-ATTEMPT-PREFIX
EXPORT WEB-SESSION:SESSION-NAME
EXPORT WEB-SESSION:SIGN-IN-KIND
EXPORT WEB-SESSION:LINK-KIND
EXPORT WEB-SESSION:KEY$
EXPORT WEB-SESSION:BACK$
EXPORT WEB-SESSION:ORIGIN-LEN
EXPORT WEB-SESSION:CALLBACK-PATH
EXPORT WEB-SESSION:CHECKED
EXPORT WEB-SESSION:PRINTABLE
EXPORT WEB-SESSION:LINK-SETTINGS!
EXPORT WEB-SESSION:MINE
EXPORT WEB-SESSION:GIVE-BACK
EXPORT WEB-SESSION:ANSWER
EXPORT WEB-SESSION:DIGEST
EXPORT WEB-SESSION:HASHED
EXPORT WEB-SESSION:DRAWN
EXPORT WEB-SESSION:CHALLENGE
EXPORT WEB-SESSION:CHALLENGE-OFF
EXPORT WEB-SESSION:CHALLENGE$
EXPORT WEB-SESSION:SECRET?
EXPORT WEB-SESSION:TARGET?
EXPORT WEB-SESSION:URL-LEN
EXPORT WEB-SESSION:TABLED
EXPORT WEB-SESSION:HELD?
EXPORT WEB-SESSION:HELD
EXPORT WEB-SESSION:GUARD-OF
EXPORT WEB-SESSION:GUARDED
EXPORT WEB-SESSION:GUARD-ANSWERED?
EXPORT WEB-SESSION:GUARD-ADMITTED?
EXPORT WEB-SESSION:GUARD-ABSENT?
EXPORT WEB-SESSION:GUARD-SERIAL
EXPORT WEB-SESSION:REVOKED
EXPORT WEB-SESSION:TOKEN-REVOKED
EXPORT WEB-SESSION:AUTHORIZE-URL
EXPORT WEB-SESSION:ATTEMPT-COOKIE
EXPORT WEB-SESSION:CLEARED
EXPORT WEB-SESSION:CLEARED-FIRST
EXPORT WEB-SESSION:STATE?
EXPORT WEB-SESSION:ATTEMPT-OF
EXPORT WEB-SESSION:PROVES?
EXPORT WEB-SESSION:DECODED+
EXPORT WEB-SESSION:RETURN-URL
EXPORT WEB-SESSION:FAILED
EXPORT WEB-SESSION:KEPT

public

STRUCTURE config DERIVE addr
   FIELD authorize str
   FIELD token str
   FIELD client str
   FIELD redirect str
   FIELD scope str
;STRUCTURE

ENUM link linked absent unavailable ;ENUM

private

TYPED-VARIABLE SETTINGS config SCRATCH-ONLY

: AUTHORIZE$ ( -- str ) SETTINGS OAUTH--LINK-CONFIG:AUTHORIZE @ ;
: CLIENT$ ( -- str ) SETTINGS OAUTH--LINK-CONFIG:CLIENT @ ;
: REDIRECT$ ( -- str ) SETTINGS OAUTH--LINK-CONFIG:REDIRECT @ ;
: SCOPE$ ( -- str ) SETTINGS OAUTH--LINK-CONFIG:SCOPE @ ;

\ RFC 6265 6.1: the bytes of a cookie's name, value and attributes every
\ browser keeps.
4096 constant COOKIE-MOST

TASK:+USER HOLD-CELL nullable<VEC:vector<u8>>
TASK:+USER PLAIN-CELL nullable<VEC:vector<u8>>
TASK:+USER SEALED-CELL nullable<VEC:vector<u8>>
TASK:+USER TEXT-CELL nullable<VEC:vector<u8>>

: TASK-END ( -- )
   HOLD-CELL GIVE-BACK  PLAIN-CELL GIVE-BACK  SEALED-CELL GIVE-BACK
   TEXT-CELL GIVE-BACK ;

\ The main thread has no end to release at.
: TASK-MINE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF
         TASK:SELF-N 0<> if ['] TASK-END TASK:SELF TASK:AT-EXIT then
      ENDOF
      some OF drop ENDOF
   ;MATCH
   cell MINE ;

: HOLD ( -- ^VEC:vector<u8> ) HOLD-CELL TASK-MINE ;
: PLAIN ( -- ^VEC:vector<u8> ) PLAIN-CELL TASK-MINE ;
: SEALED ( -- ^VEC:vector<u8> ) SEALED-CELL TASK-MINE ;
: TEXT ( -- ^VEC:vector<u8> ) TEXT-CELL TASK-MINE dup 0 VEC:RESIZE ;

: CUT ( -- )
   HOLD 0 VEC:RESIZE  PLAIN 0 VEC:RESIZE  SEALED 0 VEC:RESIZE  TEXT drop ;

\ E-OPERAND for an empty client id or one holding a byte outside $21..$7E.
: CLIENT-CHECKED ( str -- )
   {: id:str :}
   id s" OAUTH-LINK:START's client id" PRINTABLE
   id STR:LEN 0 > if exit then
   id s" OAUTH-LINK:START's client id" SETTING REASON:EXPECTED
   s" a client id" REASON:APPEND
   REASON:FIX s" give the id the server registered the client under"
   REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ E-OPERAND for a redirect URI of another origin than WEB-SESSION's.
: ORIGIN-CHECKED ( str -- )
   {: back:str :}
   BACK$ STR:DATA ORIGIN-LEN >str {: here:str :}
   back URI:REQUEST-TARGET$ STR:DATA back STR:DATA - {: o:n :}
   back STR:DATA o >str here STR:= if exit then
   back s" OAUTH-LINK:START's redirect URI" SETTING REASON:EXPECTED
   s" the origin of WEB-SESSION:START's redirect URI, " REASON:APPEND
   here REASON:APPEND
   REASON:FIX s" give a redirect URI of that origin" REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

: KEY-GIVEN ( str -- )
   STR:LEN 0 > if exit then
   REASON:OPEN s" OAUTH-LINK:AUTHORIZE's key: " REASON:APPEND
   REASON:EXPECTED s" at least one byte" REASON:APPEND
   REASON:FIX s" give the key the link is kept under" REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ E-OPERAND for a target the callback would not return to: one TARGET?
\ rejects, or whose state would pass STATE-MOST bytes.
: TARGET-CHECKED ( str -- )
   {: t:str :}
   t TARGET? t STR:LEN URL-LEN SECRET-LEN + 1+ STATE-MOST > 0= and if exit then
   t s" OAUTH-LINK:AUTHORIZE's target" SETTING REASON:EXPECTED
   s" `/` then bytes $21 to $7E, at most " REASON:APPEND
   STATE-MOST SECRET-LEN 1+ - 3 * 4 / FMT:INT$ REASON:APPEND
   s"  bytes" REASON:APPEND
   REASON:FIX s" give a path of this server" REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ E-OPERAND for a key of the length whose cookie would pass COOKIE-MOST.
: KEY-LONG ( n -- )
   {: k:n :}
   REASON:OPEN s" OAUTH-LINK:AUTHORIZE's key of " REASON:APPEND
   k FMT:INT$ REASON:APPEND s"  bytes: " REASON:APPEND
   REASON:EXPECTED s" a key whose attempt cookie fits 4096 bytes" REASON:APPEND
   REASON:FIX s" give a shorter key" REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ Whether the request's WEB-SESSION cookie names a held session; true has
\ appended its digest to PLAIN.
: SIGNED-IN? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked SESSION-NAME HTTP:COOKIE-OF$ 0= if drop false exit then
   {: id:str :}
   id SECRET? 0= if false exit then
   id HASHED {: d :}
   SIGN-IN-KIND d [: HELD? ;] TABLED 0= if false exit then
   d SPAN:$ PLAIN VEC:APPEND true ;

\ The attempt cookie's name for the challenge, in TEXT: the additional data
\ its sealed part is sealed under.
: COOKIE-NAME ( str -- str )
   {: c:str :}
   TEXT {: buf:^ :}
   LINK-ATTEMPT-PREFIX buf VEC:APPEND  c buf VEC:APPEND
   buf VEC:BYTES ;

\ The attempt cookie's value for the verifier and challenge, in TEXT: the
\ verifier, `.` and PLAIN sealed, in base64url.
: VALUE-OF ( str str -- str )
   {: v:str c:str :}
   KEY$ c COOKIE-NAME PLAIN VEC:BYTES SEALED CRYPTO:SEAL
   TEXT {: buf:^ :}
   v buf VEC:APPEND  [char] . buf VEC:PUSH c!
   SEALED VEC:BYTES {: s:str :}
   buf s STR:LEN URL-LEN VEC:EXTEND-N {: room :}
   s room BASE64:ENCODE-URL drop
   buf VEC:BYTES ;

\ The 302 to the server's sign-in for the key and target, with its attempt
\ cookie; 401 signed_out when the request's session is not held.
: AUTHORIZED ( str str HTTP:request HTTP:response -- )
   {: key:str t:str asked:HTTP:request answer:HTTP:response :}
   asked SIGNED-IN? 0= if
      answer 401 s" signed_out" s" no session is signed in" HTTP:ERROR! exit
   then
   key PLAIN VEC:APPEND
   DRAWN {: v:str :}
   v CHALLENGE-OFF CHALLENGE {: c:str :}
   LINK-ATTEMPT-PREFIX {: p:str :}
   p v c VALUE-OF c ATTEMPT-COOKIE {: cookie:str :}
   cookie STR:LEN COOKIE-MOST > if key STR:LEN KEY-LONG then
   answer 302 HTTP:STATUS!
   answer s" Set-Cookie" cookie HTTP:HEADER!
   TEXT {: buf:^ :}
   t buf VEC:APPEND
   buf AUTHORIZE$ CLIENT$ REDIRECT$ SCOPE$ c false AUTHORIZE-URL {: url:str :}
   answer s" Location" url HTTP:HEADER!
   asked answer p asked answer p 0 CLEARED-FIRST 3 - CLEARED-FIRST drop ;

: NO-LINK ( HTTP:response -- )
   400 s" no_link" s" this browser and session began no link of that state"
   HTTP:ERROR! ;

\ Whether the base64url sealed part opens under the key for the challenge's
\ cookie and names the session whose digest HOLD holds; true leaves that
\ digest and the key in PLAIN.
: OPENS? ( str str -- bool )
   {: s:str c:str :}
   SEALED {: buf:^ :}
   s buf VEC:APPEND
   0 s STR:LEN buf DECODED+
   buf VEC:BYTES {: all:str :}
   all STR:DATA s STR:LEN + all STR:LEN s STR:LEN - >str {: sealed:str :}
   [: KEY$ c COOKIE-NAME sealed PLAIN CRYPTO:OPEN ;] catch {: code:n :}
   code 0<> if
      code CRYPTO:E-OPEN = if false exit then
      code throw
   then
   PLAIN VEC:BYTES {: t:str :}
   t STR:LEN RAW-BYTES > 0= if false exit then
   t STR:DATA RAW-BYTES >str HOLD VEC:BYTES STR:= ;

: REJECTED-LINE ( -- )
   LOG:ERROR s" oauth-link" LOG:LINE
   s" the server answered a link with error " LOG:TEXT+
   TEXT-CELL TASK-MINE VEC:BYTES LOG:TEXT+ LOG:;LINE ;

\ The code redeemed at the link's client with the verifier and kept as the
\ link of the key whose digest the room holds, holding no lock, ANSWER cut to
\ 0 however it ends.
: REDEEMED ( str str -- )
   {: code:str v:str :}
   epoch-seconds {: since:n :}
   [: LINK-CLIENT code REDIRECT$ v ANSWER REDEEM-AT since LINK-KIND KEPT ;]
   [: ANSWER 0 VEC:RESIZE ;] finally ;

\ The callback of an attempt this browser and session proved, the cookie's
\ verifier given, PLAIN holding the session's digest and the key.
: RETURNED ( HTTP:request HTTP:response str -- )
   {: asked:HTTP:request answer:HTTP:response v:str :}
   CHALLENGE$ {: c:str :}
   LINK-ATTEMPT-PREFIX {: p:str :}
   asked s" error" TEXT HTTP:PARAM+ if
      REJECTED-LINE answer p c CLEARED
      answer 403 s" link_rejected" s" the server did not link the account"
      HTTP:ERROR! exit
   then
   PLAIN VEC:BYTES {: t:str :}
   t STR:DATA RAW-BYTES + t STR:LEN RAW-BYTES - >str HASHED drop
   TEXT {: buf:^ :}
   asked s" code" buf HTTP:PARAM+ drop
   buf VEC:BYTES {: code:str :}
   [: code v REDEEMED ;] catch {: rc:n :}
   rc 0= if
      answer p c CLEARED
      answer 302 HTTP:STATUS!
      answer s" Location" asked RETURN-URL HTTP:HEADER! exit
   then
   answer p c s" link_failed" s" the server rejected the link's code" rc
   FAILED ;

\ GUARDED leaves the admitted session's digest in DIGEST's room, copied to
\ HOLD before STATE? and PROVES? reuse the room.
: CALLED-BACK ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer HOLD GUARDED answer GUARD-ANSWERED? 0= if exit then
   HOLD {: held:^ :}
   held 0 VEC:RESIZE  DIGEST SPAN:$ held VEC:APPEND
   asked STATE? 0= if answer NO-LINK exit then
   asked LINK-ATTEMPT-PREFIX CHALLENGE$ ATTEMPT-OF 0= if
      drop answer NO-LINK exit
   then
   {: value:str :}
   value STR:LEN SECRET-LEN 1+ > 0= if answer NO-LINK exit then
   value STR:DATA SECRET-LEN + c@ [char] . <> if answer NO-LINK exit then
   value STR:DATA SECRET-LEN >str {: v:str :}
   value STR:DATA SECRET-LEN 1+ + value STR:LEN SECRET-LEN 1+ - >str {: s:str :}
   s CHALLENGE$ OPENS? 0= if answer NO-LINK exit then
   v CHALLENGE$ PROVES? 0= if answer NO-LINK exit then
   asked answer v RETURNED ;

\ The redirect URI's route: the server's answer to a link's attempt (RFC 6749
\ 4.1.2), taken only from the browser and session that began it.
: CALLBACK ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   [: asked answer CALLED-BACK ;] [: CUT ;] finally ;

public

: START ( ^config -- )
   {: cfg:^config :}
   s" OAUTH-LINK:START" NOT-RUNNING
   \ WEB-SESSION:START sets its key once its checks pass.
   KEY$ STR:LEN 0= if
      s" OAUTH-LINK:START before WEB-SESSION:START; call WEB-SESSION:START first"
      E-HTTP-STATE REASON:THROW
   then
   cfg OAUTH--LINK-CONFIG:AUTHORIZE @ {: url:str :}
   cfg OAUTH--LINK-CONFIG:TOKEN @ {: token:str :}
   cfg OAUTH--LINK-CONFIG:CLIENT @ {: client:str :}
   cfg OAUTH--LINK-CONFIG:REDIRECT @ {: back:str :}
   cfg OAUTH--LINK-CONFIG:SCOPE @ {: scope:str :}
   url s" OAUTH-LINK:START's authorize URL"
   back s" OAUTH-LINK:START's redirect URI"
   scope s" OAUTH-LINK:START's scope" CHECKED
   token s" OAUTH-LINK:START's token URL" SECURE
   client CLIENT-CHECKED
   back ORIGIN-CHECKED
   s" GET" back CALLBACK-PATH [: CALLBACK ;] HTTP:ROUTE
   token client scope LINK-SETTINGS!
   url SETTINGS OAUTH--LINK-CONFIG:AUTHORIZE !
   client SETTINGS OAUTH--LINK-CONFIG:CLIENT !
   back SETTINGS OAUTH--LINK-CONFIG:REDIRECT !
   scope SETTINGS OAUTH--LINK-CONFIG:SCOPE ! ;

: AUTHORIZE ( str str HTTP:request HTTP:response -- )
   {: key:str t:str asked:HTTP:request answer:HTTP:response :}
   key KEY-GIVEN  t TARGET-CHECKED
   [: key t asked answer AUTHORIZED ;] [: CUT ;] finally ;

: TOKEN-SERIAL ( str ^VEC:vector<u8> -- n link )
   {: key:str dest:^ :}
   key HASHED {: d :}
   LINK-KIND {: k :}
   k d dest [: HELD ;] TABLED k d dest GUARD-OF {: g :}
   g GUARD-SERIAL
   g GUARD-ADMITTED? if construct link linked exit then
   g GUARD-ABSENT? if construct link absent exit then
   construct link unavailable ;

: TOKEN ( str ^VEC:vector<u8> -- link ) TOKEN-SERIAL nip ;

: DROP-REJECTED ( str str -- )
   {: key:str t:str :}
   t LINK-KIND key HASHED TOKEN-REVOKED ;

\ Defined last: inside this package it names DROP in place of `drop`.
: DROP ( str -- ) HASHED LINK-KIND swap REVOKED ;

;package
