\ web-session.f - a person's browser signed in to Habu's HTTP server through
\ the OpenID Connect authorization code flow (RFC 6749 4.1, PKCE by RFC 7636,
\ OpenID Connect Core 3.1), held by a session cookie with the __Host- prefix
\ (RFC 6265bis 4.1.3.2). The host states BEARER:ISSUER! and BEARER:CLIENT! for
\ a confidential client, fills a config and calls START before HTTP:START, and
\ guards a route with `req res v WEB-SESSION:ADMIT? if ... then`, or a page with
\ ADMIT-PAGE?.
\ config: authorize, the issuer's authorization endpoint URL; redirect, the
\ URI the issuer sends the browser back to, an origin and a path, which this
\ server routes; scope, the scope of access asked for beside `openid
\ offline_access`, empty for none; idle, how long a session may go unused;
\ store, the directory that keeps the sessions across a restart; key, the 32
\ bytes their files are sealed under, the same at every start.
\ START ( ^config -- ) checks the texts as BEARER checks its own, makes the
\ store, its owner's alone, when it is absent and its parent stands, adds the
\ GET route of the redirect URI's path, the callback, then holds the sessions
\ the store's files hold in place of those it held. The config's texts are
\ borrowed and outlive the server, as literals do. E-HTTP-STATE while HTTP
\ serves, while a renewal asks or a request waits on one, or before
\ BEARER:ISSUER! and CLIENT!; BEARER:E-OPERAND, or
\ URI:ORIGIN's rejection, for an authorize URL or a redirect URI neither https
\ nor http to a loopback IP literal or holding a byte outside $21..$7E, a
\ redirect URI holding a query, fragment or brace, an authorize URL holding a
\ fragment, a scope that is not RFC 6749 3.3 scope tokens one space apart, an
\ idle under 1 ms, a key not 32 bytes, or a store that is no directory and
\ cannot be made, one another user owns or others may reach (Windows tells
\ neither) or one whose files' paths could pass PATH-CAP; each rejection's
\ REASON:TEXT$ names the setting, its value, of the key its length alone, and
\ the fix; HTTP:E-ROUTE for a path a GET route already covers, a second START's
\ on the same path included. Each rejection leaves the previous config and its
\ sessions in force; after HTTP:ROUTES-RESET a START adds the callback again.
\ It drops every held session and rewrites the settings, so no task may be
\ inside ADMIT?, ADMIT-PAGE?, or OAUTH-LINK:TOKEN, TOKEN-SERIAL, DROP or
\ DROP-REJECTED during START: HTTP:STOP ends the connection tasks' renewals and
\ waits, and a host stops its other callers first.
\ A sign-in's file that does not open under the key (another key, a changed
\ byte, a moved name), or a file of either kind that does not parse, is
\ removed, then logged in one line naming it and why, and START goes on; a
\ link's file that does not open is logged and kept, so a START under its own
\ key holds it again, a link of its key writes over it and its DROP removes
\ it; a `.tmp-` file, left by a save the process died
\ in, is removed; a file of another name is left alone; a failure to list,
\ read or remove a file, or to sync the store after them, throws FS's code,
\ the route added and the sessions read so far held: a host must not serve
\ after START throws, and a new process is the retry.
\ ADMIT? ( HTTP:request HTTP:response ^VEC:vector<u8> -- bool ): true leaves
\ the person's current access token as the vector's whole content and, when
\ BEARER would admit that token, admits the request as BEARER:ADMIT? does, so
\ BEARER:TOKEN$, CLAIM$ and CALLER-KEY answer for it, TOKEN$ from the vector,
\ which the caller leaves unchanged until the request is answered; it passes
\ BEARER's throw for a broken issuer key; false has answered 403 origin_rejected
\ for a request whose Origin is not the redirect URI's origin, 401 signed_out
\ for one with no session, or 503 when a stale session's renewal could not reach
\ the issuer or read its answer, or the renewal it waited for, another guard's,
\ left its token expired, or when BEARER's key set lacks the token's kid and its
\ last fetch failed, and leaves the vector empty; it throws FS's code, after one
\ log line, for a session's file its own renewal could not save, the session
\ held renewed, or for a dropped one's it could not remove. A later admission
\ or renewal saves that file again first; a save that fails there is logged and
\ the admission or renewal goes on.
\ ADMIT-PAGE? ( same -- bool ) guards a page alike, answering in place of
\ the 401 the 302 that sends the browser to the issuer to sign in.
\ END ( HTTP:request HTTP:response -- bool ): true has removed the session's
\ file, synced, dropped the cookie's session and added the Set-Cookie that
\ clears the cookie, status and body left to the route; false has answered 403
\ origin_rejected, as ADMIT? does, and kept both; for a file it could not
\ remove, or a removal, this or an earlier one, it could not sync, it throws
\ FS's code, which HTTP answers 500, after one log line, the session dropped and
\ the cookie kept, so END asked again removes and syncs it again.
\ All three run on an HTTP connection's task.
\ A sign-in: the 302 names a fresh verifier's S256 challenge as nonce and
\ code_challenge, and as state the challenge, `.` and the page's path and query
\ in base64url, and sets the cookie `__Host-signin-<challenge>` holding the
\ verifier for 600 seconds. The callback takes a state only from the browser
\ holding the cookie of its challenge whose verifier hashes to it, else 400
\ no_sign_in. With the issuer's error it clears the cookie and answers 403
\ sign_in_rejected after one log line; with a code it redeems it
\ (BEARER:REDEEM), and makes and saves a session, sets `__Host-session=<id>`
\ and sends the browser back to the page on success; a save that fails is
\ logged and throws FS's code, keeping no session; it answers 400
\ sign_in_failed for E-REJECTED and 502 for E-RESPONSE or a token already
\ stale with no refresh token, each clearing the cookie, and 503 for
\ E-TRANSFER and E-UNAVAILABLE, keeping it. A target that does not start
\ with `/` or holds a byte outside $21..$7E, or whose state would pass
\ STATE-MOST bytes, is `/`. A new attempt clears all but the newest three it
\ was sent, so a browser that waits for each page holds at most four; pages
\ loaded at once each add one of 101 bytes.
\ A session holds the SHA-256 of its id, never the id, the access and refresh
\ tokens, since, the epoch second before the ask, life, expires_in less
\ BEARER's LEEWAY-S, used, a mono-ns, renewal, settled or asking, round,
\ the renewals settled since it was made, serial, distinct for every record
\ linked since the process started, and file, current while its file holds its
\ last change, behind once a write of it failed. Stale is epoch-seconds >=
\ since + life. A make takes out any held record of its kind and digest
\ before it links its own: a link's name is reused when its key is linked
\ again, a sign-in's never.
\ The guard that finds a stale session settled makes it asking and renews
\ it by its refresh token (BEARER:REFRESH; a link's at the link's client)
\ holding no lock; the ask's end applies only to the record of the serial it
\ claimed, while that record is held: success replaces its tokens, the refresh
\ token when one is answered, and admits; E-REJECTED removes its file and
\ drops it, answered as none; E-TRANSFER, E-UNAVAILABLE and E-RESPONSE answer
\ 503 and keep it; however the ask ends, that record is settled again, and
\ every waiter woken. A renewer that finds its record dropped or replaced
\ looks at the name again as a new request does. A guard that finds a stale
\ session asking admits by its access token until since + expires_in; after,
\ it waits for that renewal and never renews that record: once its round is
\ over, a later record of the name is looked at as a new request does; else
\ the record is admitted while its token is unexpired, answered as none when
\ it was dropped, and 503 when it holds an expired token.
\ A settle wakes the parked waiters of every session: one whose record, by its
\ serial, and round of settles are unchanged waits on. So a wait lasts the
\ renewal's ask, which BEARER's token timeout bounds, and its save; a TASK:HALT
\ ends it at once. A stale session with no refresh token is dropped. A session
\ unused longer than idle is dropped by the guard that finds it, and every such
\ session at each callback that makes one; an asking session is dropped alike.
\ A link, a host key's record of an outside account's tokens, held and renewed
\ as a session is, is never idle, so no look or sweep drops it. OAUTH-LINK
\ makes links.
\ A session's file, in the store, is named by its digest in lowercase hex, a
\ link's by `link-` and that hex, and holds, sealed by CRYPTO:SEAL under the
\ key with that name as additional data, its since, life and the epoch second
\ of the save, eight bytes each, low first, the access token's length alike,
\ the access token and the refresh token. It is written whole to a new file,
\ synced and renamed over the old, its owner's alone, when the session is
\ made, when its renewal replaces its tokens and when a look admits it, or its
\ renewal asks, behind, and removed when the session is dropped or ended, or
\ when a make's save throws, which drops a held record of its name too. Only a
\ make or START, each under STORE-LOCK, links a record. A save takes
\ STORE-LOCK, then reads the session under TABLE-LOCK and writes only while it
\ is held; a drop takes the session out under TABLE-LOCK, then, under
\ STORE-LOCK, removes its file while no record of its name is held, and a
\ callback's sweep holds STORE-LOCK from before; END holds STORE-LOCK, removes
\ the file, then takes the session out under TABLE-LOCK, and E-REJECTED does
\ the same while the record of its serial is held: so a file holds its
\ session's last change, unless the session is behind, or is gone once the
\ session is dropped. A look that would admit a session behind, and a renewal
\ before its ask, first takes STORE-LOCK and saves it while it is still
\ behind, so parallel looks write it once, a restart reads the refresh token
\ the ask presents, and a look of a current one costs no lock more; a failed
\ save there is logged and the look admits, or the renewal asks, the session
\ still behind: only the request that changed it fails. No request writes the
\ disk otherwise. A session START reads was last used at its save: its idle
\ time counts from that epoch second; a running one keeps its used.
\ A removal syncs the store before it
\ ends, a sweep once for all its files, an absent file's only while the last
\ such sync failed, so a cookie nobody was given costs no disk flush; START
\ syncs it once its files are read, for the process before. One whose unlink or
\ sync fails is logged and, but for a sweep's or a failed sign-in's, thrown, its
\ session dropped all the same; START holds the session of a file left, a
\ sweep's idle.
\ Every header value written is base64url, a checked setting, a target the
\ rule above admits or a query value URI:QUERY-ENCODE wrote.
\ STORAGE CLASS. PROCESS-WIDE: the config's borrowed texts and a link's scope,
\ LINK-SCOPE, borrowed too, and SCOPE-ASKED, the scope composed from the
\ config's scope, in a vector its first write makes and the process keeps,
\ written before HTTP serves; the sessions, a heap list read and changed under
\ TABLE-LOCK, each session's renewal and round included, no pointer to one kept
\ across its release; PARKED, the waiting guards, each linked by a record its
\ wait owns, and LAST-SERIAL, under TABLE-LOCK; the store, a directory of one
\ file per session or link, written and removed under STORE-LOCK; under
\ STORE-LOCK, whether its last sync failed, the sessions a sweep took out,
\ until their files are removed, and a file's path and name in buffers and its
\ text and sealed bytes in vectors the first save or START makes and the
\ process keeps, the text cut to 0 however a save or read ends.
\ TASK-LOCAL: a scratch region; and three vectors a task's first use makes and
\ its end releases, the main thread's kept by the process: a text composed or
\ read, an ask's answer and the refresh token presented, the last two cut to 0
\ however the ask ends.

require src/lib/string.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/base64.f
require src/lib/log.f
require src/lib/task.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/entropy.f
require src/lib/uri.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/bearer.f
require src/lib/time.f
require src/lib/le.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/crypto/evp.f

package WEB-SESSION
private
EXPORT BEARER:SECURE
EXPORT BEARER:SCOPE-TOKENS
EXPORT BEARER:REDEEMABLE
EXPORT BEARER:LEEWAY-S
EXPORT BEARER:CLIENT-ID
EXPORT BEARER:PROCESS-CLIENT
EXPORT BEARER:LINK-CLIENT
EXPORT BEARER:CLIENT-SET
EXPORT BEARER:REFRESH-AT
EXPORT BEARER:SETTING
EXPORT BEARER:SESSION-OUTCOME
EXPORT BEARER:UNAVAILABLE
EXPORT BEARER:WOKEN
EXPORT BEARER:PARKED-UNTIL
EXPORT HTTP:COOKIE-NEXT
EXPORT HTTP:NOT-RUNNING

$20 constant RAW-BYTES              \ a secret's random bytes; a SHA-256 digest
43 constant SECRET-LEN              \ RAW-BYTES in unpadded base64url
48 constant SECRET-ROOM             \ SECRET-LEN rounded up to cells
$7B constant LBRACE
$7D constant RBRACE

public

STRUCTURE config DERIVE addr
   FIELD authorize str
   FIELD redirect str
   FIELD scope str
   FIELD idle ms
   FIELD store str
   FIELD key str
;STRUCTURE

private

TYPED-VARIABLE SETTINGS config SCRATCH-ONLY

: AUTHORIZE$ ( -- str ) SETTINGS WEB--SESSION-CONFIG:AUTHORIZE @ ;
: BACK$ ( -- str ) SETTINGS WEB--SESSION-CONFIG:REDIRECT @ ;
: STORE$ ( -- str ) SETTINGS WEB--SESSION-CONFIG:STORE @ ;
: KEY$ ( -- str ) SETTINGS WEB--SESSION-CONFIG:KEY @ ;

\ The scope a sign-in and its refresh ask for.
TYPED-VARIABLE SCOPE-ASKED nullable<VEC:vector<u8>> SCRATCH-ONLY

\ The scope a link's refresh asks for.
TYPED-VARIABLE LINK-SCOPE str SCRATCH-ONLY

: SIGNIN-PREFIX ( -- str ) s" __Host-signin-" ;
: LINK-ATTEMPT-PREFIX ( -- str ) s" __Host-link-" ;
: SESSION-NAME ( -- str ) s" __Host-session" ;
: LAX ( -- str ) s" ; Secure; HttpOnly; SameSite=Lax" ;

\ A sign-in's state: the challenge, `.` and the target.
$380 constant STATE-MOST

ENUM renewal settled asking ;ENUM

\ A held record's file: holding its last change, or behind it after a write
\ failed; marked under both locks.
ENUM file DERIVE eq current behind ;ENUM

\ A record's kind: a person's sign-in, or a host key's link to an outside
\ account.
ENUM kind DERIVE eq sign-in link ;ENUM

: SIGN-IN-KIND ( -- kind ) construct kind sign-in ;
: LINK-KIND ( -- kind ) construct kind link ;

STRUCTURE session DERIVE addr
   FIELD next nullable<session>
   FIELD kind kind
   BUFFER digest RAW-BYTES
   FIELD access nullable<VEC:vector<u8>>
   FIELD refresh nullable<VEC:vector<u8>>
   FIELD since n
   FIELD life n
   FIELD used n                     \ a mono-ns
   FIELD renewal renewal
   FIELD round n
   FIELD serial n
   FIELD file file
;STRUCTURE

TYPED-VARIABLE NEWEST nullable<session> SCRATCH-ONLY

\ Under TABLE-LOCK: the serial the last record linked took, 0 before any, so
\ no record's serial is 0.
TYPED-VARIABLE LAST-SERIAL n SCRATCH-ONLY

\ A look: its token given, its file current or behind; none held; one dropped,
\ idle or with no refresh token; stale, claimed; another's ask; expired after.
ENUM found
   VARIANT fresh FIELD serial n ;VARIANT
   VARIANT behind FIELD serial n ;VARIANT
   VARIANT absent ;VARIANT
   VARIANT dropped ;VARIANT
   VARIANT stale FIELD serial n ;VARIANT
   VARIANT renewing FIELD serial n FIELD round n ;VARIANT
   VARIANT expired ;VARIANT
;ENUM

\ A guard's answer: the session's token given; none held; the request's
\ Origin rejected; or a stale session's renewal not done.
ENUM guard
   VARIANT admitted FIELD serial n ;VARIANT
   VARIANT absent ;VARIANT
   VARIANT rejected ;VARIANT
   VARIANT unavailable ;VARIANT
;ENUM

\ Held to find, link, drop or read a session, never across an ask.
TASK:FACILITY TABLE-LOCK
TABLE-LOCK TASK:FACILITY-INIT

: TABLED ( R [ R -- S ] -- S )
   TABLE-LOCK TASK:GET [: TABLE-LOCK TASK:RELEASE ;] finally ;

\ Under TABLE-LOCK: the guards waiting in AWAIT for a renewal, the first
\ linked, NULL-PTR for none.
TYPED-VARIABLE PARKED ^BEARER:waiter SCRATCH-ONLY

\ Held to write or remove a session's file, never taken under TABLE-LOCK.
TASK:FACILITY STORE-LOCK
STORE-LOCK TASK:FACILITY-INIT

: STORED ( R [ R -- S ] -- S )
   STORE-LOCK TASK:GET [: STORE-LOCK TASK:RELEASE ;] finally ;

\ A task's scratch: SHA-256's context, a digest, random bytes, a secret
\ (a verifier or a session id), the state's challenge and one worked out.
0 constant CTX-OFF
SHA256-CTX-BYTES constant DIGEST-OFF
DIGEST-OFF RAW-BYTES + constant RAW-OFF
RAW-OFF RAW-BYTES + constant SECRET-OFF
SECRET-OFF SECRET-ROOM + constant CHALLENGE-OFF
CHALLENGE-OFF SECRET-ROOM + constant HASHED-OFF
HASHED-OFF SECRET-ROOM + constant SCRATCH-BYTES
SCRATCH-BYTES TASK:+USERS SCRATCH u8

: ROOM ( n n -- SPAN:span<u8> )
   {: off:n len:n :}
   0 SCRATCH SCRATCH-BYTES SPAN:MAKE off len SPAN:SUB ;

: ROOM$ ( n n -- str ) ROOM SPAN:$ ;

: SECRET$ ( -- str ) SECRET-OFF SECRET-LEN ROOM$ ;
: CHALLENGE$ ( -- str ) CHALLENGE-OFF SECRET-LEN ROOM$ ;
: DIGEST ( -- SPAN:span<u8> ) DIGEST-OFF RAW-BYTES ROOM ;

: EMPTY ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: MINE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF EMPTY dup NULLABLE:SOME cell ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ The task's vector for a text it composes or reads from the request.
TASK:+USER NOTE-CELL nullable<VEC:vector<u8>>

\ The task's vectors for an ask: the issuer's answer, and the copy of the
\ refresh token presented.
TASK:+USER ANSWER-CELL nullable<VEC:vector<u8>>
TASK:+USER RENEWAL-CELL nullable<VEC:vector<u8>>

: GIVE-BACK ( ^nullable<VEC:vector<u8>> -- )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE  NULLABLE:NONE cell ! ENDOF
   ;MATCH ;

: TASK-END ( -- )
   NOTE-CELL GIVE-BACK  ANSWER-CELL GIVE-BACK  RENEWAL-CELL GIVE-BACK ;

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

: NOTE ( -- ^VEC:vector<u8> ) NOTE-CELL TASK-MINE dup 0 VEC:RESIZE ;
: ANSWER ( -- ^VEC:vector<u8> ) ANSWER-CELL TASK-MINE ;
: RENEWAL ( -- ^VEC:vector<u8> ) RENEWAL-CELL TASK-MINE ;

\ The cell's eight bytes, low first.
: CELL-BYTES! ( n ^u8 -- )
   {: v:n at :}
   8 0 ?do v i 8 * rshift >U8 at i + c! loop ;

\ RAW-BYTES random bytes in unpadded base64url, into the secret's room.
: DRAWN ( -- str )
   RAW-OFF RAW-BYTES ROOM {: raw :}
   RAW-BYTES 8 / 0 ?do
      ENTROPY:RANDOM raw SPAN:$ STR:DATA i 8 * + CELL-BYTES!
   loop
   raw SPAN:$ SECRET-OFF SECRET-LEN ROOM BASE64:ENCODE-URL drop
   SECRET$ ;

\ The text's SHA-256, in the digest's room.
: HASHED ( str -- SPAN:span<u8> )
   {: t:str :}
   CTX-OFF SHA256-CTX-BYTES ROOM$ STR:DATA t DIGEST SPAN:$ STR:DATA SHA256-IN
   DIGEST ;

\ The text's S256 challenge (RFC 7636 4.2) into the room at the offset.
: CHALLENGE ( str n -- str )
   {: t:str off:n :}
   t HASHED SPAN:$ off SECRET-LEN ROOM BASE64:ENCODE-URL drop
   off SECRET-LEN ROOM$ ;

: URL-BYTE? ( n -- bool )
   {: c:n :}
   c [char] A >= c [char] Z <= and
   c [char] a >= c [char] z <= and or
   c [char] 0 >= c [char] 9 <= and or
   c [char] - = or c [char] _ = or ;

: URL-SAFE? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ URL-BYTE? 0= if false unloop exit then
   loop true ;

\ A verifier, a challenge or a session id as this module draws them.
: SECRET? ( str -- bool )
   {: s:str :}
   s STR:LEN SECRET-LEN <> if false exit then
   s URL-SAFE? ;

\ Unpadded base64url's length for n bytes, and the bytes of n characters.
: URL-LEN ( n -- n ) 4 * 2 + 3 / ;

: BYTES-LEN ( n -- n )
   {: u:n :}
   u 3 and {: k:n :}
   u 4 / 3 * k 0<> if k 1- + then ;

\ A target a sign-in returns to: `/`, then bytes $21 to $7E alone.
: TARGET? ( str -- bool )
   {: t:str :}
   t STR:LEN 0= if false exit then
   t STR:DATA c@ [char] / <> if false exit then
   t STR:LEN 0 ?do
      t STR:DATA i + c@ {: c:n :}
      c $21 < c $7E > or if false unloop exit then
   loop true ;

\ Where the redirect URI's path starts: its origin's length.
: ORIGIN-LEN ( -- n )
   BACK$ {: back:str :}
   back URI:REQUEST-TARGET$ STR:DATA back STR:DATA - ;

\ The redirect URI's path, which the callback is routed on; RFC 9112 sends
\ an empty one as `/`.
: CALLBACK-PATH ( str -- str )
   URI:REQUEST-TARGET$ {: p:str :}
   p STR:LEN 0= if s" /" exit then
   p ;

\ Under TABLE-LOCK: the session linked with a new serial.
: LINKED ( ^session -- )
   {: session:^ :}
   1 LAST-SERIAL +!  LAST-SERIAL @ session SESSION-SERIAL !
   NEWEST @ session SESSION-NEXT !
   session NULLABLE:SOME NEWEST ! ;

\ The token in the cell wiped and its vector deleted, if made.
: WIPED ( ^nullable<VEC:vector<u8>> -- )
   @ MATCH nullable
      none OF ENDOF
      some OF dup 0 VEC:RESIZE VEC:DELETE ENDOF
   ;MATCH ;

\ Frees a session, wiping its tokens.
: FREED ( ^session -- )
   {: session:^ :}
   session SESSION-ACCESS WIPED
   session SESSION-REFRESH WIPED
   HEAP:ALLOCATOR session ALLOC:DELETE ;

\ Under TABLE-LOCK: the session the cell links taken out and freed.
: UNLINKED ( ^nullable<session> ^session -- )
   {: link:^ session:^ :}
   session SESSION-NEXT @ link !
   session FREED ;

\ Under TABLE-LOCK: the cell after the link's session when that session is
\ not the record of the kind and digest and true, else the link and false.
: LINK-STEP ( ^nullable<session> kind SPAN:span<u8> -- ^nullable<session> bool )
   {: link:^ k:kind d :}
   link @ MATCH nullable
      none OF link false ENDOF
      some OF {: session:^ :}
         session SESSION-KIND @ k KIND-EQ
         session SESSION-DIGEST SPAN:$ d SPAN:$ STR:= and
         if link false else session SESSION-NEXT true then
      ENDOF
   ;MATCH ;

\ Under TABLE-LOCK: the cell linking the record of the kind and digest,
\ holding none when none is held.
: LINK-OF ( kind SPAN:span<u8> -- ^nullable<session> )
   {: k:kind d :}
   NEWEST begin k d LINK-STEP 0= until ;

\ Under TABLE-LOCK: the newest session dropped; false when none is held.
: DROP-NEWEST ( -- bool )
   NEWEST @ MATCH nullable
      none OF false ENDOF
      some OF NEWEST swap UNLINKED true ENDOF
   ;MATCH ;

: DROP-ALL ( -- )
   [: begin DROP-NEWEST 0= until ;] TABLED ;

\ A sign-in's file name is its digest in hex, a link's `link-` and that hex.
RAW-BYTES 2 * constant NAME-LEN
: LINK-PREFIX ( -- str ) s" link-" ;
$20 constant HEAD-BYTES             \ SINCE-AT to ACCESS-AT, a cell each
$20 constant KEY-BYTES              \ CRYPTO:SEAL's AES-256 key
255 constant NAME-MOST              \ NAME_MAX, the longest name in a directory

\ Under STORE-LOCK: a file's name and its length, its path, its text and its
\ sealed bytes.
LINK-PREFIX STR:LEN NAME-LEN + SCRATCH-BUFFER: NAME-BUF
TYPED-VARIABLE NAME-COUNT n SCRATCH-ONLY
PATH-CAP SCRATCH-BUFFER: PATH-BUF
TYPED-VARIABLE PLAIN-CELL nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE SEALED-CELL nullable<VEC:vector<u8>> SCRATCH-ONLY

: PLAIN ( -- ^VEC:vector<u8> ) PLAIN-CELL MINE ;
: SEALED ( -- ^VEC:vector<u8> ) SEALED-CELL MINE ;
: NAME$ ( -- str ) NAME-BUF NAME-COUNT @ >str ;

\ The store's file of the name, in PATH-BUF.
: PATH-OF ( str -- str )
   {: name:str :}
   STORE$ name PATH-BUF FS:JOIN-PATH {: u:n :}
   PATH-BUF u >str ;

: HEX-DIGIT ( n -- n )
   {: v:n :}
   v 10 < if v [char] 0 + exit then
   v 10 - [char] a + ;

\ The start of the kind's file name in NAME-BUF: its length.
: PREFIXED ( kind -- n )
   MATCH kind
      sign-in OF 0 ENDOF
      link OF LINK-PREFIX {: p:str :}
         p STR:LEN 0 ?do p STR:DATA i + c@ NAME-BUF i + c! loop
         p STR:LEN
      ENDOF
   ;MATCH ;

\ The file of the record of the kind and digest, its name in NAME-BUF.
: FILE-OF ( kind SPAN:span<u8> -- str )
   SPAN:$ {: k:kind d:str :}
   k PREFIXED {: at:n :}
   d STR:LEN 0 ?do
      d STR:DATA i + c@ {: b:n :}
      b 4 rshift HEX-DIGIT >U8 NAME-BUF at + i 2 * + c!
      b 15 and HEX-DIGIT >U8 NAME-BUF at + i 2 * 1+ + c!
   loop
   at NAME-LEN + NAME-COUNT !
   NAME$ PATH-OF ;

\ The number's eight bytes, low first, appended.
: NUMBER+ ( n ^VEC:vector<u8> -- )
   {: v:n buf:^ :}
   v buf 8 VEC:EXTEND SPAN:$ STR:DATA CELL-BYTES! ;

\ The session's text in PLAIN, now its save; under TABLE-LOCK unless the
\ session is this task's alone.
: TEXT-OF ( ^session -- )
   {: session:^ :}
   PLAIN {: buf:^ :}
   buf 0 VEC:RESIZE
   session SESSION-SINCE @ buf NUMBER+
   session SESSION-LIFE @ buf NUMBER+
   epoch-seconds buf NUMBER+
   session SESSION-ACCESS MINE VEC:BYTES {: a:str :}
   a STR:LEN buf NUMBER+
   a buf VEC:APPEND
   session SESSION-REFRESH MINE VEC:BYTES buf VEC:APPEND ;

: UNSAVED-LINE ( str n -- )
   {: name:str code:n :}
   LOG:ERROR s" web-session" LOG:LINE
   s" could not save the session file " LOG:TEXT+ name LOG:TEXT+
   s" , so the request fails: " LOG:TEXT+ code LOG:CODE+ LOG:;LINE ;

: BEHIND-LINE ( str n -- )
   {: name:str code:n :}
   LOG:ERROR s" web-session" LOG:LINE
   s" could not save the session file " LOG:TEXT+ name LOG:TEXT+
   s" , which stays a change behind until a later look saves it: " LOG:TEXT+
   code LOG:CODE+ LOG:;LINE ;

\ PLAIN sealed under the key, the name as additional data, over the file.
: SEALED-OVER ( str -- )
   {: path:str :}
   SEALED 0 VEC:RESIZE
   KEY$ NAME$ PLAIN VEC:BYTES SEALED CRYPTO:SEAL
   path SEALED VEC:BYTES FS:ATOMIC-WRITE-PRIVATE ;

\ Under STORE-LOCK: PLAIN written as the file of the record of the kind and
\ digest, its name in NAME-BUF, PLAIN cut to 0: the write's code, 0 for none.
: WRITTEN ( kind SPAN:span<u8> -- n )
   FILE-OF {: path:str :}
   [: path SEALED-OVER ;] catch
   PLAIN 0 VEC:RESIZE ;

\ Under TABLE-LOCK: the text of the record of the kind and digest in PLAIN,
\ true; false when none is held.
: HELD-TEXT? ( kind SPAN:span<u8> -- bool )
   LINK-OF @ MATCH nullable
      none OF false ENDOF
      some OF TEXT-OF true ENDOF
   ;MATCH ;

\ Under TABLE-LOCK: HELD-TEXT?'s answer while the record of the kind and
\ digest is behind; else false.
: BEHIND-TEXT? ( kind SPAN:span<u8> -- bool )
   LINK-OF @ MATCH nullable
      none OF false ENDOF
      some OF {: session:^ :}
         session SESSION-FILE @ construct file behind FILE-EQ
         dup if session TEXT-OF then
      ENDOF
   ;MATCH ;

\ Under TABLE-LOCK: the held record of the kind and digest, if any, marked.
: MARKED ( file kind SPAN:span<u8> -- )
   LINK-OF @ MATCH nullable
      none OF drop ENDOF
      some OF SESSION-FILE ! ENDOF
   ;MATCH ;

\ Under STORE-LOCK: the read's text WRITTEN and the held record marked by its
\ code, answered; RENEWED's tokens, put meanwhile, get their own SAVED after.
: SAVE-HELD ( kind SPAN:span<u8> [ kind SPAN:span<u8> -- bool ] -- n )
   {: k:kind d read :}
   k d read TABLED 0= if 0 exit then
   k d WRITTEN {: code:n :}
   code 0= if construct file current else construct file behind then
   k d [: MARKED ;] TABLED
   code ;

\ Under STORE-LOCK: a failed write logged and thrown on: the request that
\ changed the record fails.
: SAVING ( kind SPAN:span<u8> -- )
   [: HELD-TEXT? ;] SAVE-HELD {: code:n :}
   code 0= if exit then
   NAME$ code UNSAVED-LINE
   code throw ;

\ The file of the record of the kind and digest holding its last change, when
\ it is held.
: SAVED ( kind SPAN:span<u8> -- ) [: SAVING ;] STORED ;

\ Under STORE-LOCK: a failed write logged, the record still behind for a
\ later look to save.
: RESAVING ( kind SPAN:span<u8> -- )
   [: BEHIND-TEXT? ;] SAVE-HELD {: code:n :}
   code 0= if exit then
   NAME$ code BEHIND-LINE ;

\ SAVED while the record of the kind and digest is behind, so parallel looks
\ write it once.
: RESAVED ( kind SPAN:span<u8> -- ) [: RESAVING ;] STORED ;

: UNREMOVED-LINE ( str n -- )
   {: name:str errno:n :}
   LOG:ERROR s" web-session" LOG:LINE
   s" could not remove the dropped session's file " LOG:TEXT+ name LOG:TEXT+
   s" , which a restart may read again: " LOG:TEXT+
   errno FS:ERRNO$ LOG:TEXT+ LOG:;LINE ;

\ Under STORE-LOCK: whether the store's last sync failed or a file was removed
\ since it: a power loss may then bring back a file that is absent.
TYPED-VARIABLE UNSYNCED bool SCRATCH-ONLY

\ Under STORE-LOCK.
\ A directory sync that passes is taken to make every earlier change to that
\ directory durable, even after an earlier sync of it failed: journaling
\ filesystems such as ext4 and XFS abort their journal on a failed commit, so
\ later syncs fail too; POSIX does not promise it.
: STORE-SYNCED ( -- )
   true UNSYNCED !  STORE$ FS:SYNC-DIR  false UNSYNCED ! ;

\ Under STORE-LOCK: the file removed, its sync still to make, or absent.
: DELETED ( str -- )
   {: path:str :}
   [: path FS:REMOVE-FILE ;] catch {: code:n :}
   code 0= if true UNSYNCED ! exit then
   code E-FS-IO = FS:ERRNO FS:ENOENT = and 0= if code throw then ;

\ Under STORE-LOCK: every file DELETED or absent is so for good.
: DELETIONS-SYNCED ( -- ) UNSYNCED @ if STORE-SYNCED then ;

\ Under STORE-LOCK: the file removed, or absent, for good.
: REMOVED ( str -- ) DELETED DELETIONS-SYNCED ;

\ Under STORE-LOCK: the file of the record of the kind and digest REMOVED; a
\ failure, a read-only store's included, is logged and thrown on.
: UNFILED ( kind SPAN:span<u8> -- )
   FILE-OF {: path:str :}
   [: path REMOVED ;] catch {: code:n :}
   code 0= if exit then
   NAME$ FS:ERRNO UNREMOVED-LINE
   code throw ;

\ Under TABLE-LOCK: whether a record of the kind and digest is held.
: HELD? ( kind SPAN:span<u8> -- bool )
   LINK-OF @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ The file of the record of the kind and digest, dropped idle or stale,
\ removed while no record of its name is held: a make linked since owns it.
\ One a crash or a failure leaves, START reads back idle or stale.
: FORGOTTEN ( kind SPAN:span<u8> -- )
   {: k:kind d :}
   [: k d [: HELD? ;] TABLED 0= if k d UNFILED then ;] STORED ;

: STALE? ( ^session -- bool )
   {: session:^ :}
   epoch-seconds session SESSION-SINCE @ - session SESSION-LIFE @ >= ;

\ A sign-in unused longer than idle, compared without idle × NS-PER-MS,
\ which overflows; a link is never idle, so no look or sweep drops it.
: IDLE? ( ^session -- bool )
   {: session:^ :}
   session SESSION-KIND @ construct kind link KIND-EQ if false exit then
   mono-ns session SESSION-USED @ - 1- TIME:NS-PER-MS /
   SETTINGS WEB--SESSION-CONFIG:IDLE @ MS>N >= ;

\ Under TABLE-LOCK: the session used now and its access token appended to
\ the vector.
: USED ( ^session ^VEC:vector<u8> -- )
   {: session:^ dest:^ :}
   mono-ns session SESSION-USED !
   session SESSION-ACCESS MINE VEC:BYTES dest VEC:APPEND ;

\ Under TABLE-LOCK: the session USED: fresh, or behind while its file is.
: GIVEN ( ^session ^VEC:vector<u8> -- found )
   {: session:^ dest:^ :}
   session dest USED
   session SESSION-SERIAL @
   session SESSION-FILE @ MATCH file
      current OF construct found fresh ENDOF
      behind OF construct found behind ENDOF
   ;MATCH ;

\ Whether the access token is inside the expires_in it was answered with.
: UNEXPIRED? ( ^session -- bool )
   {: session:^ :}
   epoch-seconds session SESSION-SINCE @ - session SESSION-LIFE @ LEEWAY-S + < ;

\ Under TABLE-LOCK, a stale settled session the cell links: stale, its refresh
\ token copied into RENEWAL, then asking; dropped, with none.
: CLAIMED ( ^nullable<session> ^session -- found )
   {: link:^ session:^ :}
   session SESSION-REFRESH MINE VEC:COUNT 0= if
      link session UNLINKED construct found dropped exit
   then
   session SESSION-REFRESH MINE VEC:BYTES RENEWAL VEC:APPEND
   construct renewal asking session SESSION-RENEWAL !
   session SESSION-SERIAL @ construct found stale ;

\ Under TABLE-LOCK, a stale session another guard renews: GIVEN while unexpired;
\ after, renewing by its serial and round.
: WAITED ( ^session ^VEC:vector<u8> -- found )
   {: session:^ dest:^ :}
   session UNEXPIRED? 0= if
      session SESSION-SERIAL @ session SESSION-ROUND @ construct found renewing
      exit
   then
   session dest GIVEN ;

\ Under TABLE-LOCK, the record of the kind and digest: absent when none is
\ held, dropped when an idle one was; else the quotation's look at its link and
\ the record.
: LOOKED ( kind SPAN:span<u8> [ ^nullable<session> ^session -- found ]
   -- found )
   {: k:kind d look :}
   k d LINK-OF {: link:^ :}
   link @ MATCH nullable
      none OF construct found absent exit ENDOF
      some OF ENDOF
   ;MATCH {: session:^ :}
   session IDLE? if
      link session UNLINKED construct found dropped exit
   then
   link session look execute ;

\ Under TABLE-LOCK.
: LOOKED-AT ( ^nullable<session> ^session ^VEC:vector<u8> -- found )
   {: link:^ session:^ dest:^ :}
   session STALE? 0= if session dest GIVEN exit then
   session SESSION-RENEWAL @ MATCH renewal
      settled OF link session CLAIMED ENDOF
      asking OF session dest WAITED ENDOF
   ;MATCH ;

\ Under TABLE-LOCK.
: HELD ( kind SPAN:span<u8> ^VEC:vector<u8> -- found )
   {: k:kind d dest:^ :}
   k d [: dest LOOKED-AT ;] LOOKED ;

\ Under TABLE-LOCK: whether the record of the kind and digest of the serial has
\ settled since the round, or is gone: none held, or another serial's.
: ROUND-OVER? ( kind SPAN:span<u8> n n -- bool )
   {: k:kind d serial:n round:n :}
   k d LINK-OF @ MATCH nullable
      none OF true ENDOF
      some OF {: session:^ :}
         session SESSION-SERIAL @ serial <>  session SESSION-ROUND @ round <>  or
      ENDOF
   ;MATCH ;

\ Under TABLE-LOCK, after the renewal of the serial a guard waited for: a later
\ session as LOOKED-AT finds it; else GIVEN while unexpired, else expired.
: AWAITED ( n ^nullable<session> ^session ^VEC:vector<u8> -- found )
   {: serial:n link:^ session:^ dest:^ :}
   session SESSION-SERIAL @ serial <> if link session dest LOOKED-AT exit then
   session UNEXPIRED? 0= if construct found expired exit then
   session dest GIVEN ;

\ Parked until a TASK:HALT or the end of the round's renewal of the digest's
\ session of the serial, then that session as LOOKED and AWAITED find it.
: AWAIT ( kind SPAN:span<u8> n n ^VEC:vector<u8> -- found )
   {: k:kind d serial:n round:n dest:^ :}
   PARKED TABLE-LOCK [: k d serial round ROUND-OVER? ;] PARKED-UNTIL
   k d [: [: serial -rot dest AWAITED ;] LOOKED ;] TABLED ;

\ The vector's content replaced by the text, the old bytes wiped.
: REPLACED ( str ^VEC:vector<u8> -- )
   {: t:str v:^ :}
   v 0 VEC:RESIZE
   t v VEC:APPEND ;

\ Under TABLE-LOCK: REFRESH's tokens and expires_in, asked at since, put in
\ the record of the kind and digest, used now: admitted; absent when no record
\ of the serial is held.
: RENEWED ( str str n n n kind SPAN:span<u8> ^VEC:vector<u8> -- guard )
   {: a:str r:str secs:n since:n serial:n k:kind d dest:^ :}
   k d LINK-OF @ MATCH nullable
      none OF construct guard absent exit ENDOF
      some OF ENDOF
   ;MATCH {: session:^ :}
   session SESSION-SERIAL @ serial <> if construct guard absent exit then
   a session SESSION-ACCESS MINE REPLACED
   r STR:LEN 0 > if r session SESSION-REFRESH MINE REPLACED then
   since session SESSION-SINCE !
   secs LEEWAY-S - session SESSION-LIFE !
   session dest USED
   session SESSION-SERIAL @ construct guard admitted ;

\ Under TABLE-LOCK: the record of the kind and digest dropped when it is held.
: DROPPED ( kind SPAN:span<u8> -- )
   LINK-OF {: link:^ :}
   link @ MATCH nullable
      none OF ENDOF
      some OF link swap UNLINKED ENDOF
   ;MATCH ;

\ Under STORE-LOCK: the digest's session ended, its file removed first: a
\ process that ends between the two leaves START nothing. A failed removal
\ drops it, then throws.
: REVOKING ( kind SPAN:span<u8> -- )
   {: k:kind d :}
   [: k d UNFILED ;] [: k d [: DROPPED ;] TABLED ;] finally ;

: REVOKED ( kind SPAN:span<u8> -- ) [: REVOKING ;] STORED ;

\ Under TABLE-LOCK: whether the record of the kind and digest is held with
\ the serial.
: SERIAL-HELD? ( n kind SPAN:span<u8> -- bool )
   {: serial:n k:kind d :}
   k d LINK-OF @ MATCH nullable
      none OF false ENDOF
      some OF SESSION-SERIAL @ serial = ENDOF
   ;MATCH ;

\ The record of the serial ended as REVOKED does while it is held; else
\ nothing. Only a make or START, under STORE-LOCK, links a record, so the
\ record SERIAL-HELD? found is the one REVOKING drops, or gone.
: SERIAL-REVOKED ( n kind SPAN:span<u8> -- )
   {: serial:n k:kind d :}
   [: serial k d [: SERIAL-HELD? ;] TABLED if k d REVOKING then ;] STORED ;

\ Under TABLE-LOCK. It only looks: HELD would claim a stale record for a
\ renewal.
: TOKEN-HELD? ( str kind SPAN:span<u8> -- bool )
   {: t:str k:kind d :}
   k d LINK-OF @ MATCH nullable
      none OF false ENDOF
      some OF {: session:^ :}
         session STALE? if false exit then
         session SESSION-ACCESS MINE VEC:BYTES t CRYPTO:SAME?
      ENDOF
   ;MATCH ;

\ No record is linked between the look and the drop, as in SERIAL-REVOKED; one
\ renewed between them is dropped too: its token was rejected while fresh.
: TOKEN-REVOKED ( str kind SPAN:span<u8> -- )
   {: t:str k:kind d :}
   [: t k d [: TOKEN-HELD? ;] TABLED if k d REVOKING then ;] STORED ;

\ The scope asked for, raw.
: SCOPE$ ( -- str ) SCOPE-ASKED MINE VEC:BYTES ;

\ The scope a link's refresh asks for, raw.
: LINK-SCOPE$ ( -- str ) LINK-SCOPE @ ;

\ RENEWAL presented at the kind's client for its scope: REFRESH's answer.
: RENEWAL-ASKED ( kind -- str str n )
   MATCH kind
      sign-in OF SCOPE$ RENEWAL VEC:BYTES ANSWER BEARER:REFRESH ENDOF
      link OF
         LINK-CLIENT LINK-SCOPE$ RENEWAL VEC:BYTES ANSWER
         s" OAUTH-LINK:TOKEN's renewal" REFRESH-AT
      ENDOF
   ;MATCH ;

\ RENEWAL presented for the digest's session of the serial: RENEWED's answer,
\ the session saved when admitted; absent, the session of the serial dropped,
\ or unavailable, the session kept, by REFRESH's code.
: REFRESHED ( n kind SPAN:span<u8> ^VEC:vector<u8> -- guard )
   {: serial:n k:kind d dest:^ :}
   epoch-seconds {: since:n :}
   [: k RENEWAL-ASKED since serial k d dest [: RENEWED ;] TABLED ;] catch
   {: code:n :}
   code 0= if
      dup MATCH guard
         admitted OF drop k d SAVED ENDOF
         absent OF ENDOF
         rejected OF ENDOF
         unavailable OF ENDOF
      ;MATCH exit
   then
   drop
   code BEARER:E-REJECTED = if
      serial k d SERIAL-REVOKED construct guard absent exit
   then
   code BEARER:E-TRANSFER = code BEARER:E-UNAVAILABLE = or
   code BEARER:E-RESPONSE = or if construct guard unavailable exit then
   code throw ;

\ Under TABLE-LOCK: the session of the serial, when held, settled in its next
\ round; then WOKEN, whatever was found.
: SETTLED ( n kind SPAN:span<u8> -- )
   {: serial:n k:kind d :}
   k d LINK-OF @ MATCH nullable
      none OF ENDOF
      some OF {: session:^ :}
         session SESSION-SERIAL @ serial = if
            construct renewal settled session SESSION-RENEWAL !
            1 session SESSION-ROUND +!
         then
      ENDOF
   ;MATCH
   PARKED WOKEN ;

\ RESAVED, then REFRESHED's answer, holding no lock: the file then holds the
\ refresh token presented unless RESAVED's write failed. The clean-up makes no
\ vector, so it cannot throw: CLAIMED made RENEWAL, and an ask that threw before
\ making ANSWER leaves none to cut.
: RENEWAL-OF ( n kind SPAN:span<u8> ^VEC:vector<u8> -- guard )
   {: serial:n k:kind d dest:^ :}
   [: k d RESAVED serial k d dest REFRESHED ;]
   [: serial k d [: SETTLED ;] TABLED
      RENEWAL 0 VEC:RESIZE
      ANSWER-CELL @ MATCH nullable
         none OF ENDOF
         some OF 0 VEC:RESIZE ENDOF
      ;MATCH ;]
   finally ;

: GUARD-ADMITTED? ( guard -- bool )
   MATCH guard
      admitted OF drop true ENDOF
      rejected OF false ENDOF
      absent OF false ENDOF
      unavailable OF false ENDOF
   ;MATCH ;

: GUARD-SERIAL ( guard -- n )
   MATCH guard
      admitted OF ENDOF
      rejected OF 0 ENDOF
      absent OF 0 ENDOF
      unavailable OF 0 ENDOF
   ;MATCH ;

\ The answer to a look: behind, admitted once RESAVED; renewing, AWAIT's look;
\ stale, its renewal's answer, or a new look once the serial's record is gone.
: GUARD-OF ( found kind SPAN:span<u8> ^VEC:vector<u8> -- guard )
   {: f:found k:kind d dest:^ :}
   f MATCH found
      fresh OF construct guard admitted ENDOF
      behind OF k d RESAVED construct guard admitted ENDOF
      absent OF construct guard absent ENDOF
      dropped OF k d FORGOTTEN construct guard absent ENDOF
      stale OF {: serial:n :}
         serial k d dest RENEWAL-OF
         dup GUARD-ADMITTED? 0= if
            serial k d [: SERIAL-HELD? ;] TABLED 0= if
               drop k d dest [: HELD ;] TABLED k d dest RECURSE
            then
         then
      ENDOF
      renewing OF {: serial:n round:n :}
         k d serial round dest AWAIT k d dest RECURSE
      ENDOF
      expired OF construct guard unavailable ENDOF
   ;MATCH ;

\ The session of the request's cookie, its token appended when admitted, as
\ GUARD-OF answers HELD's look; absent for no cookie, a bad shape or unknown id.
: ADMISSION ( HTTP:request ^VEC:vector<u8> -- guard )
   {: asked:HTTP:request dest:^ :}
   asked SESSION-NAME HTTP:COOKIE-OF$ 0= if
      drop construct guard absent exit
   then
   {: id:str :}
   id SECRET? 0= if construct guard absent exit then
   id HASHED {: d :}
   construct kind sign-in {: k:kind :}
   k d dest [: HELD ;] TABLED k d dest GUARD-OF ;

\ Under STORE-LOCK: the sessions a sweep took out of the table, their files
\ still to remove.
TYPED-VARIABLE OUT nullable<session> SCRATCH-ONLY

\ Under both locks: the session the cell links moved to OUT.
: TAKEN-OUT ( ^nullable<session> ^session -- )
   {: link:^ session:^ :}
   session SESSION-NEXT @ link !
   OUT @ session SESSION-NEXT !
   session NULLABLE:SOME OUT ! ;

\ Under both locks: the link's session, when idle, taken out and the link
\ kept, else the cell after it; false at the list's end.
: SWEEP-STEP ( ^nullable<session> -- ^nullable<session> bool )
   {: link:^ :}
   link @ MATCH nullable
      none OF link false ENDOF
      some OF {: session:^ :}
         session IDLE? if link session TAKEN-OUT link
         else session SESSION-NEXT then true
      ENDOF
   ;MATCH ;

\ Under both locks: every idle session moved to OUT.
: SWEPT ( -- ) NEWEST begin SWEEP-STEP 0= until drop ;

\ Under STORE-LOCK: the file of the record of the kind and digest DELETED; one
\ that stays is logged: START holds it idle, a guard or sweep drops it.
: SWEPT-FILE ( kind SPAN:span<u8> -- )
   FILE-OF {: path:str :}
   [: path DELETED ;] catch 0= if exit then
   NAME$ FS:ERRNO UNREMOVED-LINE ;

\ Under STORE-LOCK: OUT's first session freed, its file DELETED; false for none.
: CLEAR-STEP ( -- bool )
   OUT @ MATCH nullable
      none OF false ENDOF
      some OF {: session:^ :}
         session SESSION-NEXT @ OUT !
         session SESSION-KIND @ session SESSION-DIGEST SWEPT-FILE
         session FREED true
      ENDOF
   ;MATCH ;

: UNSYNCED-LINE ( n -- )
   {: errno:n :}
   LOG:ERROR s" web-session" LOG:LINE
   s" could not sync the store " LOG:TEXT+ STORE$ LOG:TEXT+
   s"  after removing idle sessions' files, which a power loss may bring back: "
   LOG:TEXT+ errno FS:ERRNO$ LOG:TEXT+ LOG:;LINE ;

\ Under STORE-LOCK alone, so that no guard waits on the disk: every session of
\ OUT cleared, then one sync for all their files, none when OUT was empty. A
\ failed sync is logged: the next removal makes it again, and START holds idle
\ the session of a file a power loss brings back.
: CLEARED-OUT ( -- )
   CLEAR-STEP 0= if exit then
   begin CLEAR-STEP 0= until
   [: DELETIONS-SYNCED ;] catch 0= if exit then
   FS:ERRNO UNSYNCED-LINE ;

\ The session the request's cookie names ended, its file removed held or not:
\ one just dropped idle may still have it.
: ENDED ( HTTP:request -- )
   {: asked:HTTP:request :}
   asked SESSION-NAME HTTP:COOKIE-OF$ 0= if drop exit then
   {: id:str :}
   id SECRET? 0= if exit then
   construct kind sign-in id HASHED REVOKED ;

\ Whether the request's page, if it names one, is of the redirect URI's
\ origin. A browser sends one Origin; several name no one page.
: FROM-HERE? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" Origin" HTTP:HEADER-COUNT-OF {: count:n :}
   count 0= if true exit then
   count 1 > if false exit then
   asked s" Origin" HTTP:HEADER-OF$ drop {: o:str :}
   o URI:ORIGIN? 0= if false exit then
   o BACK$ URI:SAME-ORIGIN? ;

: ALLOWED? ( HTTP:request HTTP:response -- bool )
   {: asked:HTTP:request answer:HTTP:response :}
   asked FROM-HERE? if true exit then
   answer 403 s" origin_rejected" s" a page of this origin may not call"
   HTTP:ERROR! false ;

\ name=value after `&`, the value query-encoded.
: PARAM ( str str ^VEC:vector<u8> -- )
   {: k:str v:str buf:^ :}
   [char] & buf VEC:PUSH c!
   k buf VEC:APPEND
   [char] = buf VEC:PUSH c!
   v buf URI:QUERY-ENCODE ;

\ The request's path, then `?` and its query when it has one.
: TARGET+ ( HTTP:request ^VEC:vector<u8> -- )
   {: asked:HTTP:request buf:^ :}
   asked HTTP:PATH$ buf VEC:APPEND
   asked HTTP:QUERY$ {: q:str :}
   q STR:LEN 0 > if [char] ? buf VEC:PUSH c! q buf VEC:APPEND then ;

\ The target the request's page returns to, in the vector, `/` when its state
\ would pass STATE-MOST. HTTP admits only a target of `/`, then bytes $21 to $7E.
: RETURN-TO ( HTTP:request ^VEC:vector<u8> -- )
   {: asked:HTTP:request buf:^ :}
   asked buf TARGET+
   buf VEC:COUNT URL-LEN SECRET-LEN + 1+ STATE-MOST > 0= if exit then
   buf 0 VEC:RESIZE  s" /" buf VEC:APPEND ;

\ The authorization request's URL, of the authorize URL, client id, redirect
\ URI, scope, sent when not empty, and challenge, the nonce the challenge when
\ asked, in the vector, which holds the target alone before (RFC 6749 4.1.1,
\ RFC 7636 4.3, OpenID Connect Core 3.1.2.1).
: AUTHORIZE-URL ( ^VEC:vector<u8> str str str str str bool -- str )
   {: buf:^ url:str id:str back:str scope:str c:str nonce:bool :}
   buf VEC:COUNT {: t:n :}
   url buf VEC:APPEND
   url s" ?" STR:CONTAINS? if [char] & else [char] ? then >U8 buf VEC:PUSH c!
   s" response_type=code" buf VEC:APPEND
   s" client_id" id buf PARAM
   s" redirect_uri" back buf PARAM
   scope STR:LEN 0 > if s" scope" scope buf PARAM then
   s" &state=" buf VEC:APPEND  c buf VEC:APPEND  [char] . buf VEC:PUSH c!
   buf t URL-LEN VEC:EXTEND-N {: room :}
   buf VEC:BYTES STR:DATA t >str room BASE64:ENCODE-URL drop
   nonce if s" nonce" c buf PARAM then  s" code_challenge" c buf PARAM
   s" &code_challenge_method=S256" buf VEC:APPEND
   buf VEC:BYTES {: all:str :}
   all STR:DATA t + all STR:LEN t - >str ;

\ The attempt cookie of the prefix and challenge, holding the value, in the
\ task's vector.
: ATTEMPT-COOKIE ( str str str -- str )
   {: p:str v:str c:str :}
   NOTE {: buf:^ :}
   p buf VEC:APPEND  c buf VEC:APPEND
   [char] = buf VEC:PUSH c!  v buf VEC:APPEND
   s" ; Path=/; Max-Age=600" buf VEC:APPEND  LAX buf VEC:APPEND
   buf VEC:BYTES ;

\ The Set-Cookie that clears the attempt cookie of the prefix and challenge.
: CLEARED ( HTTP:response str str -- )
   {: answer:HTTP:response p:str c:str :}
   NOTE {: buf:^ :}
   p buf VEC:APPEND  c buf VEC:APPEND
   s" =; Path=/; Max-Age=0" buf VEC:APPEND  LAX buf VEC:APPEND
   answer s" Set-Cookie" buf VEC:BYTES HTTP:HEADER! ;

\ How many attempt cookies of the prefix the request's one Cookie header
\ holds, the first n, the oldest (RFC 6265 5.4), cleared; 0 without exactly one
\ Cookie header.
: CLEARED-FIRST ( HTTP:request HTTP:response str n -- n )
   {: asked:HTTP:request answer:HTTP:response prefix:str most:n :}
   asked s" cookie" HTTP:HEADER-COUNT-OF 1 <> if 0 exit then
   asked s" cookie" HTTP:HEADER-OF$ drop {: h:str :}
   prefix STR:LEN {: p:n :}
   0 0 begin {: held:n start:n :}
      h start COOKIE-NEXT {: name:str value:str next:n found:bool :}
      found 0= if held exit then
      name prefix STR:STARTS-WITH? if
         name STR:DATA p + name STR:LEN p - >str {: c:str :}
         c SECRET? if
            held most < if answer prefix c CLEARED then
            held 1+
         else held then
      else held then
      next
   again ;

\ The 302 that sends the browser to sign in, with its attempt cookie, the
\ request's attempt cookies but the newest three cleared.
: ATTEMPT ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   DRAWN {: v:str :}
   v CHALLENGE-OFF CHALLENGE {: c:str :}
   answer 302 HTTP:STATUS!
   NOTE {: buf:^ :}
   asked buf RETURN-TO
   buf AUTHORIZE$ PROCESS-CLIENT CLIENT-ID @ SPAN:$ BACK$ SCOPE$ c true
   AUTHORIZE-URL {: url:str :}
   answer s" Location" url HTTP:HEADER!
   SIGNIN-PREFIX {: p:str :}
   asked answer p asked answer p 0 CLEARED-FIRST 3 - CLEARED-FIRST drop
   answer s" Set-Cookie" p v c ATTEMPT-COOKIE HTTP:HEADER! ;

\ The guards' shared part, the vector emptied first: rejected when the
\ Origin check answered 403, else ADMISSION's answer.
: GUARDED ( HTTP:request HTTP:response ^VEC:vector<u8> -- guard )
   {: asked:HTTP:request answer:HTTP:response dest:^ :}
   dest 0 VEC:RESIZE
   asked answer ALLOWED? 0= if construct guard rejected exit then
   asked dest ADMISSION ;

: NO-SIGN-IN ( HTTP:response -- )
   400 s" no_sign_in" s" this browser started no sign-in of that state"
   HTTP:ERROR! ;

\ Whether the request's state is a challenge this module draws, `.` and more;
\ true copies the challenge into its room.
: STATE? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   NOTE {: buf:^ :}
   asked s" state" buf HTTP:PARAM+ 0= if false exit then
   buf VEC:BYTES {: s:str :}
   s STR:LEN SECRET-LEN > 0= if false exit then
   s STR:DATA SECRET-LEN + c@ [char] . <> if false exit then
   s STR:DATA SECRET-LEN >str {: c:str :}
   c SECRET? 0= if false exit then
   c CHALLENGE-OFF SECRET-LEN ROOM SPAN:COPY true ;

\ The value of the attempt cookie the prefix and challenge name.
: ATTEMPT-OF ( HTTP:request str str -- str bool )
   {: asked:HTTP:request p:str c:str :}
   NOTE {: buf:^ :}
   p buf VEC:APPEND  c buf VEC:APPEND
   asked buf VEC:BYTES HTTP:COOKIE-OF$ ;

\ Whether the attempt cookie's value is a verifier whose challenge is the
\ state's.
: PROVES? ( str str -- bool )
   {: value:str c:str :}
   value SECRET? 0= if false exit then
   value HASHED-OFF CHALLENGE c STR:= ;

\ The vector's base64url text at the offset, of the length, decoded and
\ appended; nothing for a text DECODE-URL rejects.
: DECODED+ ( n n ^VEC:vector<u8> -- )
   {: off:n len:n buf:^ :}
   buf VEC:BYTES STR:DATA off + len >str {: t:str :}
   t URL-SAFE? len 3 and 1 <> and 0= if exit then
   buf VEC:COUNT {: at:n :}
   buf len BYTES-LEN VEC:EXTEND-N {: room :}
   [: buf VEC:BYTES STR:DATA off + len >str room BASE64:DECODE-URL drop ;]
   catch {: code:n :}
   code 0= if exit then
   buf at VEC:RESIZE-N
   code E-BASE64-PAD <> if code throw then ;

\ The redirect URI's origin and the target after the request's state's `.`,
\ `/` when the rule rejects it, in the task's vector.
: RETURN-URL ( HTTP:request -- str )
   {: asked:HTTP:request :}
   NOTE {: buf:^ :}
   asked s" state" buf HTTP:PARAM+ drop
   buf VEC:COUNT {: k:n :}
   k STATE-MOST > if k else SECRET-LEN 1+ k min then {: from:n :}
   ORIGIN-LEN {: o:n :}
   BACK$ STR:DATA o >str buf VEC:APPEND
   from k from - buf DECODED+
   k o + {: at:n :}
   buf VEC:BYTES STR:DATA at + buf VEC:COUNT at - >str TARGET? 0= if
      buf at VEC:RESIZE-N  s" /" buf VEC:APPEND
   then
   buf VEC:BYTES {: all:str :}
   all STR:DATA k + all STR:LEN k - >str ;

\ The session cookie of the id in the secret's room.
: SESSION-COOKIE ( -- str )
   NOTE {: buf:^ :}
   SESSION-NAME buf VEC:APPEND  [char] = buf VEC:PUSH c!
   SECRET$ buf VEC:APPEND
   s" ; Path=/" buf VEC:APPEND  LAX buf VEC:APPEND
   buf VEC:BYTES ;

\ The Set-Cookie that clears the session cookie.
: SESSION-CLEARED ( -- str )
   NOTE {: buf:^ :}
   SESSION-NAME buf VEC:APPEND
   s" =; Path=/; Max-Age=0" buf VEC:APPEND  LAX buf VEC:APPEND
   buf VEC:BYTES ;

\ The query's error, in the task's vector, true when the issuer sent one.
: ISSUER-ERROR? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" error" NOTE HTTP:PARAM+ ;

: REJECTED-LINE ( -- )
   LOG:ERROR s" web-session" LOG:LINE
   s" the issuer answered a sign-in with error " LOG:TEXT+
   NOTE-CELL TASK-MINE VEC:BYTES LOG:TEXT+ LOG:;LINE ;

: STALE-LINE ( kind -- )
   {: k:kind :}
   LOG:ERROR s" web-session" LOG:LINE
   k MATCH kind
      sign-in OF s" a sign-in's" ENDOF
      link OF s" a link's" ENDOF
   ;MATCH LOG:TEXT+
   s"  access token is stale at once and has no refresh token"
   LOG:TEXT+ LOG:;LINE ;

\ The query's code, in the task's vector; empty without one, which the
\ issuer rejects.
: CODE$ ( HTTP:request -- str )
   {: asked:HTTP:request :}
   NOTE {: buf:^ :}
   asked s" code" buf HTTP:PARAM+ drop
   buf VEC:BYTES ;

\ Fills a session whose vectors are none: the kind, the digest's room, the
\ tokens and the times.
: FILLED ( str str n n kind ^session -- )
   {: a:str r:str since:n life:n k:kind session:^ :}
   k session SESSION-KIND !
   DIGEST SPAN:$ session SESSION-DIGEST SPAN:COPY
   a session SESSION-ACCESS MINE VEC:APPEND
   r session SESSION-REFRESH MINE VEC:APPEND
   since session SESSION-SINCE !  life session SESSION-LIFE !
   mono-ns session SESSION-USED ! ;

\ A record of the kind for the tokens; a throw leaves nothing allocated.
: MADE ( str str n n kind -- ^session )
   {: a:str r:str since:n life:n k:kind :}
   HEAP:ALLOCATOR [type] session ALLOC:NEW {: session:^ :}
   NULLABLE:NONE session SESSION-NEXT !
   NULLABLE:NONE session SESSION-ACCESS !
   NULLABLE:NONE session SESSION-REFRESH !
   construct renewal settled session SESSION-RENEWAL !
   construct file current session SESSION-FILE !
   [: a r since life k session FILLED ;] catch {: code:n :}
   code 0<> if session FREED code throw then
   session ;

\ Under STORE-LOCK. A write that throws may have put the file in place, so the
\ file is removed and a held record of the name dropped before the write's
\ throw goes on: nobody has the new record's cookie, and the old one's file is
\ gone. The held record of the name is dropped before the sweep, so OUT never holds one
\ whose file removal would take the new file.
: FILED ( ^session -- )
   {: session:^ :}
   session SESSION-KIND @ {: k:kind :}
   session SESSION-DIGEST {: d :}
   session TEXT-OF
   k d WRITTEN {: code:n :}
   code 0<> if
      NAME$ code UNSAVED-LINE
      [: k d REVOKING ;] catch drop
      code throw
   then
   [: k d DROPPED SWEPT session LINKED ;] TABLED
   CLEARED-OUT ;

\ A redeemed code's answer kept as a record of the kind, its digest the
\ room's, saved, then linked as the idle ones are dropped; E-RESPONSE for a
\ token stale at once with none to renew it; a save's throw frees the record.
: KEPT ( str str n n kind -- )
   {: a:str r:str secs:n since:n k:kind :}
   secs LEEWAY-S - {: life:n :}
   epoch-seconds since - life >= r STR:LEN 0= and if
      k STALE-LINE BEARER:E-RESPONSE throw
   then
   a r since life k MADE {: session:^ :}
   [: session [: FILED ;] STORED ;] catch {: code:n :}
   code 0<> if session FREED code throw then ;

0 constant SINCE-AT
8 constant LIFE-AT
16 constant SAVE-AT
24 constant ACCESS-AT

\ A lowercase hex digit's value, -1 for any other byte.
: NIBBLE ( n -- n )
   {: c:n :}
   c [char] 0 >= c [char] 9 <= and if c [char] 0 - exit then
   c [char] a >= c [char] f <= and if c [char] a - 10 + exit then
   -1 ;

\ Whether the name's last NAME-LEN bytes are lowercase hex digits.
: HEX-TAIL? ( str -- bool )
   {: s:str :}
   s STR:DATA s STR:LEN NAME-LEN - + {: h :}
   NAME-LEN 0 ?do
      h i + c@ NIBBLE 0< if false unloop exit then
   loop true ;

\ The kind of the record a file of the name holds, true: a sign-in's name is
\ NAME-LEN lowercase hex digits, a link's `link-` and those; else false.
: NAME? ( str -- kind bool )
   {: s:str :}
   s STR:LEN NAME-LEN = if construct kind sign-in s HEX-TAIL? exit then
   construct kind link
   s STR:LEN LINK-PREFIX STR:LEN NAME-LEN + <> if false exit then
   s LINK-PREFIX STR:STARTS-WITH? s HEX-TAIL? and ;

\ The digest of the name's hex, its last NAME-LEN bytes, in the digest's room.
: UNHEXED ( str -- )
   {: s:str :}
   s STR:DATA s STR:LEN NAME-LEN - + {: h :}
   DIGEST SPAN:$ STR:DATA {: at :}
   RAW-BYTES 0 ?do
      h i 2 * + c@ NIBBLE 4 lshift
      h i 2 * 1+ + c@ NIBBLE or >U8 at i + c!
   loop ;

: HEAD@ ( n -- n ) PLAIN VEC:BYTES STR:DATA + LE:U64@ ;

\ Whether PLAIN holds a session's text: the head, then an access token
\ inside it.
: PARSED? ( -- bool )
   PLAIN VEC:COUNT HEAD-BYTES - {: rest:n :}
   rest 0< if false exit then
   ACCESS-AT HEAD@ {: k:n :}
   k 0 >= k rest <= and ;

\ PLAIN's record of the kind, its digest the room's, last used at its save.
: RESTORED ( kind -- ^session )
   {: kd:kind :}
   PLAIN VEC:BYTES {: t:str :}
   ACCESS-AT HEAD@ {: k:n :}
   t STR:DATA HEAD-BYTES + {: at :}
   at k >str  at k +  t STR:LEN HEAD-BYTES - k - >str
   SINCE-AT HEAD@ LIFE-AT HEAD@ kd MADE {: session:^ :}
   epoch-seconds SAVE-AT HEAD@ - 0 max TIME:NS-PER-S * {: ago:n :}
   mono-ns ago - session SESSION-USED !
   session ;

\ Whether SEALED's bytes open into PLAIN under the key and the name.
: OPENED? ( str -- bool )
   {: name:str :}
   [: KEY$ name SEALED VEC:BYTES PLAIN CRYPTO:OPEN ;] catch {: code:n :}
   code 0= if true exit then
   code CRYPTO:E-OPEN <> if code throw then
   false ;

\ The file of the kind removed, then its log line naming it.
: DISCARDED ( kind str str str -- )
   {: k:kind path:str name:str why:str :}
   path FS:REMOVE-FILE
   LOG:WARN s" web-session" LOG:LINE
   s" removed the session file " LOG:TEXT+ name LOG:TEXT+
   s" : " LOG:TEXT+ why LOG:TEXT+
   k construct kind link KIND-EQ if
      s" ; its key is linked again"
   else
      s" ; its person signs in again"
   then LOG:TEXT+ LOG:;LINE ;

\ A link's file that does not open under the key, kept, then its log line.
: UNOPENED ( str -- )
   {: name:str :}
   LOG:WARN s" web-session" LOG:LINE
   s" kept the link file " LOG:TEXT+ name LOG:TEXT+
   s" : it does not open under the key" LOG:TEXT+ LOG:;LINE ;

\ Under STORE-LOCK: the file of the name read into a held record of the kind,
\ removed when it does not parse or a sign-in's does not open; nothing for one
\ gone since its listing.
: READ-IN ( kind str str -- )
   {: k:kind path:str name:str :}
   SEALED 0 VEC:RESIZE
   path SEALED FS:READ-FILE+ 0= if exit then
   name OPENED? 0= if
      k construct kind link KIND-EQ if name UNOPENED exit then
      k path name s" it does not open under the key" DISCARDED exit
   then
   PARSED? 0= if
      k path name s" it does not parse" DISCARDED exit
   then
   name UNHEXED
   k RESTORED {: session:^ :}
   [: session LINKED ;] TABLED ;

\ Whether the name is one FS:ATOMIC-WRITE-PRIVATE gives a file it has yet to
\ rename, which holds a session's tokens.
: UNRENAMED? ( str -- bool ) s" .tmp-" STR:STARTS-WITH? ;

\ Under STORE-LOCK: the store's regular file of the name, a session's read, one
\ a save left unrenamed removed; PLAIN cut to 0 however it ends.
: LOADED ( str -- )
   {: name:str :}
   name NAME? {: k:kind named:bool :}
   named name UNRENAMED? or 0= if exit then
   name PATH-OF {: path:str :}
   path FS:FILE? 0= if exit then
   name UNRENAMED? if path FS:REMOVE-FILE exit then
   [: k path name READ-IN ;] [: PLAIN 0 VEC:RESIZE ;] finally ;

\ Each session the store's files hold, linked, then the store synced: a removal
\ by this LOAD or an earlier process lasts.
: LOAD ( -- )
   [: STORE$ [: LOADED ;] FS-LIST:EACH  STORE-SYNCED ;] STORED ;

\ The code redeemed with the verifier for the challenge as nonce, holding no
\ lock, ANSWER cut to 0 however it ends.
: REDEEMED ( str str str -- )
   {: code:str v:str c:str :}
   epoch-seconds {: since:n :}
   [: code BACK$ v c ANSWER BEARER:REDEEM since SIGN-IN-KIND KEPT ;]
   [: ANSWER 0 VEC:RESIZE ;] finally ;

\ The browser sent back to the page its state names, signed in.
: SIGNED-IN ( HTTP:request HTTP:response str -- )
   {: asked:HTTP:request answer:HTTP:response c:str :}
   answer s" Set-Cookie" SESSION-COOKIE HTTP:HEADER!
   answer SIGNIN-PREFIX c CLEARED
   answer 302 HTTP:STATUS!
   answer s" Location" asked RETURN-URL HTTP:HEADER! ;

\ A failed redeem's answer, the attempt cookie of the prefix and challenge
\ cleared but for 503, E-REJECTED's the error and its text; a code no branch
\ names throws on.
: FAILED ( HTTP:response str str str str n -- )
   {: answer:HTTP:response p:str c:str error:str text:str rc:n :}
   rc BEARER:E-TRANSFER = rc BEARER:E-UNAVAILABLE = or if
      answer 503 HTTP:STATUS! exit
   then
   rc BEARER:E-REJECTED = if
      answer p c CLEARED
      answer 400 error text HTTP:ERROR! exit
   then
   rc BEARER:E-RESPONSE = if
      answer p c CLEARED answer 502 HTTP:STATUS! exit
   then
   rc throw ;

\ The callback of an attempt this browser proved, the cookie's verifier given.
: RETURNED ( HTTP:request HTTP:response str -- )
   {: asked:HTTP:request answer:HTTP:response value:str :}
   CHALLENGE$ {: c:str :}
   asked ISSUER-ERROR? if
      REJECTED-LINE answer SIGNIN-PREFIX c CLEARED
      answer 403 s" sign_in_rejected" s" the issuer did not sign the person in"
      HTTP:ERROR! exit
   then
   DRAWN HASHED drop
   asked CODE$ {: code:str :}
   [: code value c REDEEMED ;] catch {: rc:n :}
   rc 0= if asked answer c SIGNED-IN exit then
   answer SIGNIN-PREFIX c s" sign_in_failed"
   s" the issuer rejected the sign-in's code" rc FAILED ;

\ The redirect URI's route: the issuer's answer to an attempt (RFC 6749
\ 4.1.2), taken only from the browser whose cookie proves its state's challenge.
: CALLBACK ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked STATE? 0= if answer NO-SIGN-IN exit then
   asked SIGNIN-PREFIX CHALLENGE$ ATTEMPT-OF 0= if
      drop answer NO-SIGN-IN exit
   then
   {: value:str :}
   value CHALLENGE$ PROVES? 0= if answer NO-SIGN-IN exit then
   asked answer value RETURNED ;

: BRACE? ( n -- bool )
   {: c:n :}
   c LBRACE = c RBRACE = or ;

\ The fix for a byte BARE rejects.
: BARE-FIX ( n -- str )
   BRACE? if s" percent-encode it" exit then
   s" drop the query and the fragment" ;

\ E-OPERAND naming the redirect URI and its first `?`, `#` or brace, which
\ the callback's route would read as a named segment.
: BARE ( str str -- )
   {: back:str name:str :}
   back STR:LEN 0 ?do
      back STR:DATA i + c@ {: c:n :}
      c [char] ? = c [char] # = or c BRACE? or if
         back name SETTING REASON:EXPECTED
         s" an origin and a path, with no query, fragment or brace"
         REASON:APPEND
         c i REASON:FOUND-BYTE REASON:FIX c BARE-FIX REASON:APPEND
         BEARER:E-OPERAND REASON:STOP
      then
   loop ;

\ E-OPERAND naming the authorize URL and its `#`: AUTHORIZE-URL's query
\ would follow the fragment.
: UNFRAGMENTED ( str str -- )
   {: url:str name:str :}
   url STR:LEN 0 ?do
      url STR:DATA i + c@ [char] # = if
         url name SETTING REASON:EXPECTED
         s" a URL with no fragment" REASON:APPEND
         [char] # i REASON:FOUND-BYTE REASON:FIX
         s" drop the fragment" REASON:APPEND
         BEARER:E-OPERAND REASON:STOP
      then
   loop ;

\ RFC 3986 2: a URL holds bytes $21 to $7E only.
: PRINTABLE ( str str -- )
   {: url:str name:str :}
   url STR:LEN 0 ?do
      url STR:DATA i + c@ {: c:n :}
      c $21 < c $7E > or if
         url name SETTING REASON:EXPECTED s" bytes $21 to $7E" REASON:APPEND
         c i REASON:FOUND-BYTE REASON:FIX s" percent-encode it" REASON:APPEND
         BEARER:E-OPERAND REASON:STOP
      then
   loop ;

\ The authorize URL, redirect URI and scope checked, each rejection naming
\ the setting by the name after it.
: CHECKED ( str str str str str str -- )
   {: url:str url-name:str back:str back-name:str scope:str scope-name:str :}
   url url-name SECURE
   url url-name PRINTABLE
   url url-name UNFRAGMENTED
   back back-name SECURE
   back back-name PRINTABLE
   back back-name BARE
   scope scope-name SCOPE-TOKENS ;

\ E-OPERAND for an idle under 1 ms, which would make every session idle at
\ once.
: IDLE-CHECKED ( n -- )
   {: idle:n :}
   idle 0 > if exit then
   REASON:OPEN s" WEB-SESSION:START's idle " REASON:APPEND
   idle FMT:INT$ REASON:APPEND s"  ms: " REASON:APPEND
   REASON:EXPECTED s" at least 1 ms" REASON:APPEND
   REASON:FIX s" give how long a session may go unused, 1 ms or more"
   REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ E-OPERAND for a key not KEY-BYTES long, naming its length alone.
: KEY-CHECKED ( str -- )
   STR:LEN {: k:n :}
   k KEY-BYTES = if exit then
   REASON:OPEN s" WEB-SESSION:START's key of " REASON:APPEND
   k FMT:INT$ REASON:APPEND s"  bytes: " REASON:APPEND
   REASON:EXPECTED s" 32 bytes" REASON:APPEND
   REASON:FIX s" give 32 random bytes, the same at every start"
   REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ E-OPERAND naming the store, what was found and the fix.
: STORE-WRONG ( str str str -- )
   {: store:str found:str fix:str :}
   store s" WEB-SESSION:START's store" SETTING REASON:EXPECTED
   s" a directory this process's user owns and alone may reach, or a name "
   REASON:APPEND s" to make one by in a directory that stands" REASON:APPEND
   REASON:FOUND found REASON:APPEND
   REASON:FIX fix REASON:APPEND
   BEARER:E-OPERAND REASON:STOP ;

\ Whether the effective user owns the directory, `/.` following a link to it.
: OWN? ( str -- bool )
   {: store:str :}
   NOTE {: buf:^ :}
   store buf VEC:APPEND  s" /." buf VEC:APPEND
   buf VEC:BYTES FS:OWN-DIR? ;

\ E-OPERAND for a directory another user owns or others may reach. Windows
\ keeps no owner and no mode: a directory's answers every bit set.
: STORE-CHECKED ( str -- )
   {: store:str :}
   HB-TARGET-WINDOWS? if exit then
   store OWN? 0= if
      store s" a directory another user owns"
      s" name one of this process's user, or one to make" STORE-WRONG
   then
   store FS:STAT-MODE $3F and 0= if exit then
   store s" a directory others may reach" s" chmod 700 it" STORE-WRONG ;

\ The store, made its owner's alone when absent; E-OPERAND when it cannot
\ be made, fails STORE-CHECKED or a file's path in it could pass PATH-CAP.
: STORE-MADE ( str -- )
   {: store:str :}
   store STR:LEN 1+ NAME-MOST + PATH-CAP > if
      store s" a path too long for the names of its files"
      s" name a shorter path" STORE-WRONG
   then
   store FS:DIR? if store STORE-CHECKED exit then
   [: store FS:MODE-PRIVATE-DIR FS:MKDIR-MODE ;] catch {: code:n :}
   code 0= if exit then
   store FS:ERRNO FS:ERRNO$
   s" name a directory this process may write, or make its parent"
   STORE-WRONG ;

: SCOPE-COMPOSED ( str -- )
   {: s:str :}
   SCOPE-ASKED MINE {: buf:^ :}
   buf 0 VEC:RESIZE
   s STR:LEN 0 > if s buf VEC:APPEND s"  " buf VEC:APPEND then
   s" openid offline_access" buf VEC:APPEND ;

\ True unless BEARER's key set lacks the kid of the vector's token and its last
\ fetch failed: false has then answered 503 and emptied the vector. The text
\ names the word asking.
: TOKEN-CHECKED? ( HTTP:request HTTP:response ^VEC:vector<u8> str -- bool )
   {: asked:HTTP:request answer:HTTP:response dest:^ call:str :}
   asked dest VEC:BYTES call SESSION-OUTCOME
   UNAVAILABLE <> if true exit then
   dest 0 VEC:RESIZE
   answer 503 HTTP:STATUS! false ;

\ A guard's answer to the request: true when admitted; else false, having
\ answered 401 signed_out for none held and 503 for a renewal not done, the
\ Origin check's 403 already answered.
: GUARD-ANSWERED? ( guard HTTP:response -- bool )
   {: g:guard answer:HTTP:response :}
   g MATCH guard
      admitted OF drop true ENDOF
      rejected OF false ENDOF
      absent OF
         answer 401 s" signed_out" s" no session is signed in" HTTP:ERROR!
         false
      ENDOF
      unavailable OF answer 503 HTTP:STATUS! false ENDOF
   ;MATCH ;

: GUARD-ABSENT? ( guard -- bool )
   MATCH guard
      admitted OF drop false ENDOF
      rejected OF false ENDOF
      absent OF true ENDOF
      unavailable OF false ENDOF
   ;MATCH ;

\ The token endpoint URL, client id and scope a link record renews at, all
\ checked: a public client, which presents no secret (RFC 6749 2.3.1). The
\ texts are borrowed; written before HTTP serves, by OAUTH-LINK:START.
: LINK-SETTINGS! ( str str str -- )
   {: url:str id:str scope:str :}
   url id s" " LINK-CLIENT CLIENT-SET
   scope LINK-SCOPE ! ;

\ Under TABLE-LOCK: the cell after the link's session and true while that
\ session's renewal is settled; else the link and false.
: SETTLED-STEP ( ^nullable<session> -- ^nullable<session> bool )
   {: link:^ :}
   link @ MATCH nullable
      none OF link false ENDOF
      some OF {: session:^ :}
         session SESSION-RENEWAL @ MATCH renewal
            settled OF session SESSION-NEXT true ENDOF
            asking OF link false ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Under TABLE-LOCK: whether a held record's renewal asks or a task waits on one.
: ASKING? ( -- bool )
   PARKED @ NULL-PTR <> if true exit then
   NEWEST begin SETTLED-STEP 0= until @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

public

: START ( ^config -- )
   {: cfg:^config :}
   s" WEB-SESSION:START" NOT-RUNNING
   [: ASKING? ;] TABLED if
      REASON:OPEN
      s" WEB-SESSION:START while a renewal asks or a request waits on one; "
      REASON:APPEND
      s" stop every task inside ADMIT?, ADMIT-PAGE?, OAUTH-LINK:TOKEN "
      REASON:APPEND
      s" or OAUTH-LINK:TOKEN-SERIAL first" REASON:APPEND
      E-HTTP-STATE REASON:STOP
   then
   s" WEB-SESSION:START" REDEEMABLE
   cfg WEB--SESSION-CONFIG:AUTHORIZE @ {: url:str :}
   cfg WEB--SESSION-CONFIG:REDIRECT @ {: back:str :}
   cfg WEB--SESSION-CONFIG:SCOPE @ {: scope:str :}
   url s" WEB-SESSION:START's authorize URL"
   back s" WEB-SESSION:START's redirect URI"
   scope s" WEB-SESSION:START's scope" CHECKED
   cfg WEB--SESSION-CONFIG:IDLE @ MS>N IDLE-CHECKED
   cfg WEB--SESSION-CONFIG:KEY @ {: key:str :}
   key KEY-CHECKED
   cfg WEB--SESSION-CONFIG:STORE @ {: store:str :}
   store STORE-MADE
   s" GET" back CALLBACK-PATH [: CALLBACK ;] HTTP:ROUTE
   url SETTINGS WEB--SESSION-CONFIG:AUTHORIZE !
   back SETTINGS WEB--SESSION-CONFIG:REDIRECT !
   scope SCOPE-COMPOSED
   cfg WEB--SESSION-CONFIG:IDLE @ SETTINGS WEB--SESSION-CONFIG:IDLE !
   store SETTINGS WEB--SESSION-CONFIG:STORE !
   key SETTINGS WEB--SESSION-CONFIG:KEY !
   DROP-ALL LOAD ;

: ADMIT? ( HTTP:request HTTP:response ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request answer:HTTP:response dest:^ :}
   asked answer dest GUARDED answer GUARD-ANSWERED? 0= if false exit then
   asked answer dest s" WEB-SESSION:ADMIT?" TOKEN-CHECKED? ;

: ADMIT-PAGE? ( HTTP:request HTTP:response ^VEC:vector<u8> -- bool )
   {: asked:HTTP:request answer:HTTP:response dest:^ :}
   asked answer dest GUARDED
   MATCH guard
      admitted OF
         drop asked answer dest s" WEB-SESSION:ADMIT-PAGE?" TOKEN-CHECKED?
      ENDOF
      rejected OF false ENDOF
      absent OF asked answer ATTEMPT false ENDOF
      unavailable OF answer 503 HTTP:STATUS! false ENDOF
   ;MATCH ;

: END ( HTTP:request HTTP:response -- bool )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer ALLOWED? 0= if false exit then
   asked ENDED
   answer s" Set-Cookie" SESSION-CLEARED HTTP:HEADER! true ;

;package
