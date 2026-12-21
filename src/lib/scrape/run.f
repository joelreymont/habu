split-str
require src/lib/prelude.f
require src/lib/error.f
require src/lib/adt/option.f
require src/lib/arena.f
require src/lib/fsm.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/log.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/net/curl.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/time.f
require src/lib/uri.f
require src/lib/unicode/visible.f
require src/lib/utf8-lossy.f
require src/lib/utf8-scalar.f
require src/lib/scrape/address.f

\ scrape/run.f - a scraping run and the one way it speaks to a site. Package
\ CURL restricts every handle to http and https, so an address out of a site's
\ feed cannot reach the filesystem or another service through one.
\
\ STORAGE CLASS. CALLER-OWNED: a `run` record (RUN-OPEN, RUN-CLOSE) owns every
\ buffer, the handle and its session, the pace, the deadline, the note of the
\ last request and an arena. TASK-LOCAL: the current run, which IN-RUN binds
\ for its quotation; every other word here works on it. PROCESS-WIDE: the
\ HALT latch and the list of open runs HALT reaches, under HANDLE-LOCK.
\
\ A page and a document a fetcher parses land in different vectors, because a
\ fetcher fetches the documents of a tender while it still reads that tender's
\ page: one vector would let a document overwrite the page. A file lands in
\ the file its caller names (GET-FILE, POST-FILE), written as it arrives.
\
\ A run keeps a pace and waits a busy host out. Its spacing is the least time
\ between two of its requests, and a request its host answers 202, 408, 429 or
\ 5xx is made again after a pause that doubles, since a host that will not
\ answer now usually answers a moment later and names no moment to come back
\ at. A request that follows no redirect is "not now" too when its host
\ redirects it to the busy page the run declared (BUSY-AT!). Each request is
\ one machine (REQUEST): it waits out the pace, makes an attempt and pauses
\ before the next, a pause the run's deadline cuts short, and ends answered,
\ or with the host unavailable (E-UNAVAILABLE) when it still answers "not
\ now", or the network or the host still loses the transfer, after RETRY-MAX
\ attempts, at the run's deadline (E-DEADLINE), or stopped (E-STOPPED) once
\ HALT is asked. A request made once (PERFORM-ONCE) is never made again: any
\ status is its answer, and a transfer it lost is unavailable. A transfer this
\ side failed or ended is this side's fault (E-TRANSFER), one libcurl rejected
\ for any other reason the site's (E-FETCH). An address the URL escaper
\ refuses never enters the machine and is the feed's fault (E-FEED). A status
\ other than the one asked for is E-FETCH. Transfers ride the CURL loop
\ (CURL:LOOP-START), which the program starts.
package SCRAPE-RUN

private

\ SCRAPE-ADDRESS's private cuts, so a run splits an address as it does.
EXPORT SCRAPE-ADDRESS:COLON-BYTE
EXPORT SCRAPE-ADDRESS:SLASH-BYTE
EXPORT SCRAPE-ADDRESS:BEFORE-BYTE
EXPORT SCRAPE-ADDRESS:HOST-AT

-10250 constant E-FIRST
-10269 constant E-LAST

public

\ SCRAPE-RUN's block, -10250..-10269 (src/lib/error.f).
-10250 s" an input exceeds the fixed capacity set for it" ERROR:CODE E-CAPACITY
-10251 s" the platform answered a status other than the one asked for, or libcurl rejected its transfer" ERROR:CODE E-FETCH
-10252 s" the run reached its deadline with requests left to make" ERROR:CODE E-DEADLINE
-10253 s" a platform's feed is not the shape its adapter reads" ERROR:CODE E-FEED
-10254 s" the platform did not accept the account's sign-in" ERROR:CODE E-SIGNIN
-10255 s" a run added a session header or took a session with no session open, gave a session to a run holding one, or posted under a second content type in one session" ERROR:CODE E-SESSION
-10256 s" the platform rejected the request for a published document" ERROR:CODE E-REJECTED
-10257 s" the platform answered a request of this run with a refusal page of its own" ERROR:CODE E-DENIED
-10258 s" the network or the host the request went to still lost the transfer, or the host still answered 202, 408, 429 or 5xx, after the request's waits" ERROR:CODE E-UNAVAILABLE
-10259 s" the platform's listing changed while the run paged through it" ERROR:CODE E-POSITION
-10260 s" libcurl rejected this side's handle, option or transfer, or this side failed or ended a transfer" ERROR:CODE E-TRANSFER
-10261 s" a stop was asked while the run or its request went on" ERROR:CODE E-STOPPED

private

$400000 constant PAGE-BYTES       \ 4 MiB: one feed page or one tender's page
$2000000 constant DOC-CAP         \ 32 MiB: one document a fetcher parses
$10000 constant CHUNK-BYTES       \ 64 KiB: one read of a landing file's body
$200 constant NOTE-CAP            \ the request a diagnostic names
$100 constant FAULT-CAP           \ the words of the fault a failure names
$40 constant TAG-CAP              \ of them, the tag's

\ A page is a page, and a site that has not answered one in 30 s is not
\ answering this run, so a page carries a whole-transfer ceiling and no stall
\ test. A document is as large as its buyer published it and arrives as slowly
\ as its site serves it (Georgia: 3,240,357 bytes in 58.8 s, about 50 KB/s),
\ so it carries the stall test instead (CURL:LOW-SPEED!): ended only while it
\ stays under STALL-RATE for the run's silence (SILENCE!), STALL-SECONDS
\ unless the run states its own. Neither outlives the run's deadline
\ (WITHIN-DEADLINE).
$7530 constant REQUEST-MS         \ 30 s for one page
$400 constant STALL-RATE          \ 1024 bytes a second: a document under this ...
variable STALL-SECONDS            \ ... for this long has stopped arriving
30 STALL-SECONDS !
variable FIRST-PAUSE-MS           \ a request's first pause; each after it twice the last
1000 FIRST-PAUSE-MS !
TIME:FOREVER MS>N constant NO-CEILING   \ libcurl's none: the deadline alone bounds it

200 constant HTTP-OK
403 constant HTTP-FORBIDDEN       \ this client may not have that one thing
404 constant HTTP-MISSING         \ ... or the site has it no longer
410 constant HTTP-GONE            \ ... and says so of a thing it once published
202 constant HTTP-ACCEPTED        \ the site accepted the request but has no answer yet
401 constant HTTP-UNAUTHORIZED    \ the site knows no session of this client's
418 constant HTTP-TEAPOT          \ a firewall's refusal
1000000 constant NS-PER-MS
5 constant RETRY-MAX              \ attempts at one request before the host counts as unavailable
$100 constant TYPE-CAP            \ a POST's content-type line, a multipart boundary and all
$100 constant BUSY-CAP            \ the path of a host's busy page
$40 constant SERVER-CAP           \ 64 bytes of who answered
$3B constant PARAMETER-BYTE
$28 constant PAREN-BYTE
$09 constant TAB-BYTE


\ Where the next answer's body lands: a held vector and the most bytes it may
\ take, or the file at a path, which takes any number.
SUMTYPE target
   VARIANT held ^VEC:vector<u8> n ;VARIANT
   VARIANT landed str ;VARIANT
;SUMTYPE

public

\ One run. Every vector is made by the request that first needs it and freed
\ by RUN-CLOSE; `lines` is the open session's alone.
STRUCTURE run OPAQUE DERIVE addr
   FIELD page ^VEC:vector<u8>        \ the page an answer lands in
   FIELD doc ^VEC:vector<u8>         \ the document an answer lands in
   FIELD other-page ^VEC:vector<u8>  \ the two PAGES-KEPT puts by
   FIELD other-doc ^VEC:vector<u8>
   FIELD chunk ^VEC:vector<u8>       \ a landing file's read
   FIELD head ^VEC:vector<u8>        \ the header block of the answer that ended the last request
   FIELD try-head ^VEC:vector<u8>    \ ... and of an attempt's answer judged before it ends one
   FIELD sent ^VEC:vector<u8>        \ the address libcurl is given
   FIELD place ^VEC:vector<u8>       \ the host and path PLACE$ last named
   FIELD shown ^VEC:vector<u8>       \ the text SHOWN$ last made
   FIELD note ^VEC:vector<u8>        \ the last request's note (LAST-REQUEST$)
   FIELD fault ^VEC:vector<u8>       \ the last fault's words (LAST-FAULT$)
   FIELD answered ^VEC:vector<u8>    \ where an answer came from, when a redirect led elsewhere
   FIELD served ^VEC:vector<u8>      \ where the answer that ended the last request came from
   FIELD busy ^VEC:vector<u8>        \ the path of the host's busy page, empty for none
   FIELD line ^VEC:vector<u8>        \ the session's content-type line
   FIELD lines ^VEC:vector<u8>       \ the session's header lines, LF-ended; null with no session
   FIELD own-field ^VEC:vector<u8>   \ a header field the client reads for itself
   FIELD reply ^VEC:vector<u8>       \ what HEADER$, LOCATION$ and COOKIE$ last answered
   FIELD url ^VEC:vector<u8>         \ the address being built (URL+)
   FIELD form ^VEC:vector<u8>        \ the form body being built (FORM+FIELD)
   FIELD target target
   FIELD post-a ^u8                  \ the body of the request being made, if it carries one
   FIELD post-u n
   FIELD post-url-a ^u8              \ ... the address it goes to
   FIELD post-url-u n
   FIELD post-type-a ^u8             \ ... and the content-type line it declares
   FIELD post-type-u n
   FIELD post-status n
   FIELD post-on bool
   FIELD handle CURL:handle
   FIELD status n                    \ the status of the last attempt's answer
   FIELD session-on bool             \ one handle held open for its cookies
   FIELD no-redirect bool            \ the request being made follows no redirect
   FIELD type-on bool                \ the session's handle carries a content-type line
   FIELD refused n                   \ nonzero once the noted request is refused by its status
   FIELD failed-code n               \ libcurl's code for a transfer it gave up on, 0 for none
   FIELD last-end n                  \ when the last request ended, on the monotonic clock
   FIELD has-last bool
   FIELD asker ^n                    \ atomic: the task making the request, null between
   FIELD spacing n                   \ the least ms between two requests
   FIELD silence n                   \ the seconds a site may stay silent, 0 for STALL-SECONDS
   FIELD deadline-at n               \ when the run must have stopped asking, monotonic
   FIELD has-deadline bool
   FIELD arena ^ARENA:arena          \ KEEP$'s copies, freed as IN-RUN ends
   FIELD next ^u8                    \ the next open run (OPEN-RUNS)
;STRUCTURE

private

HEAP RUNS run
CAST: >RUN ( ^u8 -- ^run )
CAST: RUN>U8 ( ^run -- ^u8 )

\ The run IN-RUN bound on this task.
TASK:+USER CUR-RUN ^u8

: CUR ( -- ^run )   CUR-RUN @ >RUN ;

\ Every open run, linked through `next`, and the HALT latch.
TYPED-VARIABLE OPEN-RUNS ^u8 SCRATCH-ONLY
variable HALTED                          \ atomic: HALT asked and no RESUME since

\ Held while a run's handle is cleared, the list of open runs changes or
\ RESUME clears the latch, and while HALT reads them. Never taken nested.
TASK:FACILITY HANDLE-LOCK
HANDLE-LOCK TASK:FACILITY-INIT


\ The vector in the cell, made on its first use, with room for that many bytes.
: HELD-VEC ( ^^VEC:vector<u8> n -- ^VEC:vector<u8> ) {: cell:^ cap:n :}
   cell @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW cell ! then
   cell @ cap VEC:RESERVE-N
   cell @ ;

: VEC-GONE ( ^^VEC:vector<u8> -- ) {: cell:^ :}
   cell @ NULL-PTR = if exit then
   cell @ VEC:DELETE  NULL-PTR cell ! ;

: NOTE-V ( -- ^VEC:vector<u8> )    CUR RUN-NOTE NOTE-CAP HELD-VEC ;
: FAULT-V ( -- ^VEC:vector<u8> )   CUR RUN-FAULT FAULT-CAP HELD-VEC ;
: PAGE-BUF ( -- ^VEC:vector<u8> )  CUR RUN-PAGE PAGE-BYTES HELD-VEC ;
: DOC-BUF ( -- ^VEC:vector<u8> )   CUR RUN-DOC DOC-CAP HELD-VEC ;
: HEAD-BUF ( -- ^VEC:vector<u8> )  CUR RUN-HEAD 0 HELD-VEC ;
: BUSY-V ( -- ^VEC:vector<u8> )    CUR RUN-BUSY 0 HELD-VEC ;
: TYPE-V ( -- ^VEC:vector<u8> )    CUR RUN-LINE 0 HELD-VEC ;
: ANSWERED-V ( -- ^VEC:vector<u8> )   CUR RUN-ANSWERED 0 HELD-VEC ;
: SERVED-V ( -- ^VEC:vector<u8> )   CUR RUN-SERVED 0 HELD-VEC ;
: REPLY-V ( -- ^VEC:vector<u8> )   CUR RUN-REPLY 0 HELD-VEC ;
: GET-HANDLE ( -- ^CURL:handle )   CUR RUN-HANDLE ;

\ The run's chunk vector, CHUNK-BYTES long: each read is given all its bytes.
: CHUNK-BUF ( -- ^VEC:vector<u8> )
   CUR RUN-CHUNK CHUNK-BYTES HELD-VEC {: v:^ :}
   v CHUNK-BYTES VEC:RESIZE
   v ;


\ ---- the note of a request and the words of a fault ---------------------------

\ The text as a failure keeps it, so a store takes it whatever it quotes: each
\ control or format character and each line or paragraph separator as `U+` and
\ its number, and each byte that is no UTF-8 as `\xHH`. It holds until the
\ run's next SHOWN$, so the text is never SHOWN$'s own answer.
: SHOWN$ ( str -- str ) {: a:^ u:n :}
   CUR RUN-SHOWN 0 HELD-VEC {: v:^ :}
   v 0 VEC:RESIZE
   a u v UNICODE-VISIBLE:APPEND
   v VEC:BYTES ;


\ The request's note grown by the text, as SHOWN$ shows it. A diagnostic never
\ fails the run it is about, so what does not fit is left out.
: NOTE+ ( str -- ) SHOWN$ {: a:^ u:n :}
   NOTE-V {: v:^ :}
   v VEC:COUNT u + NOTE-CAP > if exit then
   a u v VEC:APPEND ;


: CUT-TO ( str n -- str ) {: a:^ u:n most:n :}
   a  a u most UTF8:FIT ;


\ The fault's words grown by a text SHOWN$ answered, cut between two
\ characters at FAULT-CAP so a failure that names them always fits.
: SHOWN-FAULT+ ( str -- )
   FAULT-CAP FAULT-V VEC:COUNT - CUT-TO FAULT-V VEC:APPEND ;

: FAULT+ ( str -- )   SHOWN$ SHOWN-FAULT+ ;


\ Both texts, the first cut to leave the second the room it needs, up to half
\ of what is left.
: FAULT-PAIR+ ( str str -- ) {: a:^ u:n ba:^ bu:n :}
   ba bu SHOWN$ nip {: shown:n :}
   FAULT-CAP FAULT-V VEC:COUNT - {: room:n :}
   a u SHOWN$  room  shown room 2 / min -  CUT-TO SHOWN-FAULT+
   ba bu FAULT+ ;


: FAULT-OPEN ( str -- ) {: ta:^ tu:n :}
   FAULT-V 0 VEC:RESIZE  ta tu SHOWN$ TAG-CAP CUT-TO SHOWN-FAULT+  s" : " FAULT+ ;


\ A fault's error line opened under the tag. Only text said with SAID+ or
\ SAID-INT+ joins the fault's words, so they never hold a secret or a page.
: FAULT-LINE ( str -- ) {: ta:^ tu:n :}
   ta tu FAULT-OPEN
   LOG:ERROR ta tu LOG:LINE ;

: SAID+ ( str -- ) {: a:^ u:n :}
   a u LOG:TEXT+  a u FAULT+ ;

: SAID-INT+ ( n -- ) {: v:n :}
   v LOG:INT+  v FMT:INT$ FAULT+ ;


\ A new note: no request, no refusal, no fault.
: NOTE-CLEAR ( -- )
   NOTE-V 0 VEC:RESIZE  0 CUR RUN-REFUSED !  FAULT-V 0 VEC:RESIZE ;

public

\ The request last asked for and how its last attempt ended - the HTTP status,
\ the host and path the answer came from when a redirect led elsewhere, or the
\ transfer that did not finish with libcurl's code - who answered a refusal,
\ and a handle or setting libcurl rejected since; empty before the run's first
\ request. It names the host and the path, never a path parameter or the
\ query, which may hold a session or a key, and never a cookie.
: LAST-REQUEST$ ( -- str )   NOTE-V VEC:BYTES ;


\ The last request as LAST-REQUEST$ names it when the site refused it by its
\ status, answered once. Empty when the site did not refuse it, or once answered.
: TAKE-REFUSAL$ ( -- str )
   CUR RUN-REFUSED @ 0= if s" " exit then
   0 CUR RUN-REFUSED !
   LAST-REQUEST$ ;


\ The words of the fault a fetcher found after the last request, as its line
\ says them before the request, cut at FAULT-CAP; empty when none.
: LAST-FAULT$ ( -- str )   FAULT-V VEC:BYTES ;

private

\ The end of a feed fault's line: the request, the next step and E-FEED.
: FEED-TAIL ( -- )
   s"  (" LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s" ), so the platform's answer changed: compare it with the platform's note and update its fetcher: " LOG:TEXT+
   E-FEED LOG:CODE+  LOG:;LINE
   E-FEED throw ;

public

\ A fault the fetcher found in what it read: the tag is the caller's file name,
\ what says the fault, never the page's text. Both are the fault's words
\ (LAST-FAULT$). Throws E-FEED.
: BAD-FEED ( str str -- ) {: ta:^ tu:n a:^ u:n :}
   ta tu FAULT-LINE  a u SAID+  FEED-TAIL ;


\ A sign-in the site did not accept: the tag and what the site answered, never
\ a password or the page's text, are the fault's words and the text E-SIGNIN
\ is thrown with. Nothing is logged: only the caller knows whose account it was.
: BAD-SIGNIN ( str str -- ) {: ta:^ tu:n a:^ u:n :}
   ta tu FAULT-OPEN  a u FAULT+
   LAST-FAULT$ E-SIGNIN REASON:THROW ;


\ A page that lacks a mark of the site's own: what lacks it, then the mark, on
\ BAD-FEED's line. Throws E-FEED.
: MARK-FEED ( str str str -- ) {: ta:^ tu:n a:^ u:n ma:^ mu:n :}
   ta tu FAULT-LINE  a u LOG:TEXT+  ma mu LOG:TEXT+
   a u ma mu FAULT-PAIR+  FEED-TAIL ;

private

\ A list that moved is tried again by itself, so it warns; any other is an error.
: FAIL-LEVEL ( n -- LOG:level ) {: code:n :}
   code E-POSITION = if LOG:WARN else LOG:ERROR then ;

public

\ A failure of the code the fetcher found in what the site answered: one line,
\ at the level, names the tag, what, the last request and the code. The tag
\ and what are the fault's words (LAST-FAULT$). Throws the code.
: FAIL-AT ( str str n LOG:level -- )
   {: ta:^ tu:n a:^ u:n code:n level:LOG:level :}
   ta tu FAULT-OPEN
   level ta tu LOG:LINE
   a u SAID+  s"  (" LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+  s" ): " LOG:TEXT+
   code LOG:CODE+  LOG:;LINE
   code throw ;

\ FAIL-AT at the code's level.
: FAIL ( str str n -- )   dup FAIL-LEVEL FAIL-AT ;


\ The text copied into the run's arena, good until IN-RUN's quotation ends.
: KEEP$ ( str -- str )   CUR RUN-ARENA @ ARENA:COPY ;


: HALTED? ( -- bool )   HALTED atomic@ 0<> ;

private


\ ---- what a diagnostic may say about an address -------------------------------

: SEGMENT+ ( str ^VEC:vector<u8> -- ) {: a:^ u:n v:^ :}
   s" /" v VEC:APPEND
   a u PARAMETER-BYTE BEFORE-BYTE v VEC:APPEND ;


\ What a diagnostic names of an address: its host and its path, each segment
\ up to its parameters, no query and no fragment, since any of them may carry
\ a session or a key. It holds until the run's next PLACE$.
: PLACE$ ( str -- str ) {: a:^ u:n :}
   a u HOST-AT {: from:n :}
   a from + u from - SCRAPE-ADDRESS:PATH-BYTES {: len:n :}
   CUR RUN-PLACE NOTE-CAP HELD-VEC {: v:^ :}
   v 0 VEC:RESIZE
   a from + len SLASH-BYTE [: v SEGMENT+ ;] STR:EACH-SPLIT
   v VEC:BYTES {: pa:^ pu:n :}
   pa 1 + pu 1 - ;


: NOTE-REQUEST ( str -- )
   NOTE-CLEAR  PLACE$ NOTE+ ;

: NOTE-STATUS ( n -- ) {: status:n :}
   s"  (HTTP " NOTE+ status FMT:INT$ NOTE+ s" )" NOTE+ ;

\ An answer a redirect brought from elsewhere than the request asked.
: NOTE-ANSWERED ( -- )
   ANSWERED-V VEC:COUNT 0= if exit then
   s" , answered from " NOTE+  ANSWERED-V VEC:BYTES NOTE+ ;

\ How an attempt that did not get its answer ended: libcurl's code, never 0,
\ or none when this side ended it.
: NOTE-TRANSFER ( -- )
   CUR RUN-FAILED-CODE @ {: rc:n :}
   rc 0= if s"  (the transfer did not finish)" NOTE+ exit then
   s"  (the transfer did not finish: curl " NOTE+ rc FMT:INT$ NOTE+ s" )" NOTE+ ;

: NOTE-TRUNCATED ( n n -- ) {: limit:n got:n :}
   s"  (the answer passed its limit of " NOTE+ limit FMT:INT$ NOTE+
   s"  B, cut after " NOTE+ got FMT:INT$ NOTE+ s"  B)" NOTE+ ;

\ A landing file that could not be written: its path, its size on disk and the
\ write's errno, set again in FS:ERRNO, which the size read may overwrite.
: NOTE-UNWRITTEN ( str n -- ) {: pa:^ pu:n errno:n :}
   s"  (landing " NOTE+ pa pu NOTE+ s"  failed with " NOTE+
   pa pu [: FS:FILE-SIZE ;] catch {: fault:n :}
   fault 0= if FMT:INT$ NOTE+ s"  B" NOTE+ else drop s" an unknown size" NOTE+ then
   s"  on disk: errno " NOTE+ errno FMT:INT$ NOTE+ s" )" NOTE+
   errno FS:CAUSE! ;

: NOTE-REJECTED ( -- )
   s"  (libcurl rejected this side's handle or setting: curl " NOTE+
   CUR RUN-FAILED-CODE @ FMT:INT$ NOTE+ s" )" NOTE+ ;

\ The open line's text for a request's failure: the note and the code.
: NOTED+ ( n -- ) {: code:n :}
   s" request " LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s" : " LOG:TEXT+  code LOG:CODE+  LOG:;LINE ;

: FAILED ( n -- )
   LOG:ERROR s" fetch" LOG:LINE  NOTED+ ;


\ ---- the handle a request is made on ------------------------------------------

\ The browser every request is made as: libcurl-impersonate's chrome154, so a
\ site's bot check sees Chrome's TLS ClientHello, HTTP/2 settings and lines.
: CHROME$ ( -- str )   s" chrome154" ;

: OPEN-HANDLE ( -- CURL:handle )
   CHROME$ CURL:IMPERSONATE-INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF
         CURL:CODE>N CUR RUN-FAILED-CODE ! NOTE-REJECTED
         E-TRANSFER FAILED  E-TRANSFER throw
      ENDOF
   ;MATCH ;


: LINES-GONE ( -- )   CUR RUN-LINES VEC-GONE ;


\ The run's handle cleared under the lock before it is cleaned up: the next
\ handle opened, in any task, may get the freed address back.
: CLOSE-HANDLE ( -- )
   GET-HANDLE @ {: h:CURL:handle :}
   HANDLE-LOCK TASK:GET
   CURL:EMPTY-HANDLE GET-HANDLE !
   HANDLE-LOCK TASK:RELEASE
   LINES-GONE
   h CURL:CLEANUP ;


: ACCEPTED ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF
         CURL:CODE>N CUR RUN-FAILED-CODE ! NOTE-REJECTED
         E-TRANSFER FAILED  E-TRANSFER throw
      ENDOF
   ;MATCH ;


: START-TRANSFER ( CURL:handle ^VEC:vector<u8> n -- ) {: h:CURL:handle v:^ limit:n :}
   v 0 VEC:RESIZE
   h limit >LEN v CURL:START ACCEPTED ;


\ A form posted once must not use a pooled connection: libcurl can resend its
\ POST if that connection closes after taking the body but before an answer.
: FRESH-CONNECTION ( -- )
   GET-HANDLE @ true CURL:FRESH-CONNECT! ACCEPTED ;


\ An answer held in a vector: its status and whether the site answered at all.
\ A truncated answer is a document this side does not have, E-CAPACITY. A HALT
\ asked before the START found no transfer to end, so it is ended here.
: HELD-BODY ( CURL:handle ^VEC:vector<u8> n -- n bool )
   {: h:CURL:handle v:^ limit:n :}
   h v limit START-TRANSFER
   HALTED? if h CURL:CANCEL then
   h CURL:AWAIT
   MATCH CURL:fetch-result
      response OF {: st:CURL:http-status got:len :}
         st CURL:HTTP-STATUS>N true ENDOF
      truncated OF {: st:CURL:http-status got:len :}
         limit got LEN>N NOTE-TRUNCATED
         E-CAPACITY FAILED  E-CAPACITY throw ENDOF
      failed OF CURL:CODE>N CUR RUN-FAILED-CODE ! 0 false ENDOF
   ;MATCH ;


\ A stream given up: cancelled and its end collected.
: DROP-STREAM ( CURL:handle ^VEC:vector<u8> -- ) {: h:CURL:handle buf:^ :}
   h CURL:CANCEL
   begin
      h buf VEC:BYTES >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF 2drop ENDOF
         response OF drop exit ENDOF
         failed OF drop exit ENDOF
      ;MATCH
   again ;


: WRITE-CHUNK ( fd str -- fd str ) {: file:fd da:^ du:n :}
   file da du FD:WRITE-FULL
   file da du ;


\ The stream written into the file chunk by chunk. A fault writing the file is
\ rethrown once the stream is given up, with the write's errno set again.
: RECEIVE ( CURL:handle fd ^VEC:vector<u8> -- n bool ) {: h:CURL:handle file:fd buf:^ :}
   begin
      h buf VEC:BYTES >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF
            LEN>N {: got:n :} drop
            file buf VEC:SPAN got SPAN:TAKE SPAN:$ [: WRITE-CHUNK ;] catch
            {: fault:n :} 2drop drop
            fault 0<> if
               FS:ERRNO {: errno:n :}
               h buf DROP-STREAM
               errno FS:CAUSE!  fault throw
            then
         ENDOF
         response OF CURL:HTTP-STATUS>N true exit ENDOF
         failed OF CURL:CODE>N CUR RUN-FAILED-CODE ! 0 false exit ENDOF
      ;MATCH
   again ;


\ The handle and the file are handed back beside the answer, so the caller's
\ catch keeps its stack's shape.
: STREAMED ( CURL:handle fd n bool -- CURL:handle fd n bool )
   2drop {: h:CURL:handle file:fd :}
   h CURL:STREAM-START ACCEPTED
   HALTED? if h CURL:CANCEL then
   h file CHUNK-BUF RECEIVE {: status:n answered:bool :}
   h file status answered ;


\ An answer landed in the file at the path, made anew by each attempt. The
\ file is closed however the attempt ended.
: LANDED-BODY ( CURL:handle str -- n bool ) {: h:CURL:handle p:^ pu:n :}
   p pu FS:EXISTS? if p pu FS:REMOVE-FILE then
   p pu FS:MODE-0644 FS:CREATE-NEW {: file:fd :}
   h file 0 false [: STREAMED ;] catch {: fault:n :}
   fault 0<> if
      fault E-FS-IO = if p pu FS:ERRNO NOTE-UNWRITTEN then
      2drop 2drop file FD>N FS:CLOSE-FD drop fault throw
   then
   {: status:n answered:bool :} 2drop
   file FD>N FS:CLOSE-FD 0< if E-FS-IO throw then
   status answered ;


: TAKE-BODY ( CURL:handle -- n bool ) {: h:CURL:handle :}
   CUR RUN-TARGET @
   MATCH target
      held OF {: v:^ limit:n :} h v limit HELD-BODY ENDOF
      landed OF {: p:^ pu:n :} h p pu LANDED-BODY ENDOF
   ;MATCH ;


: FETCH-BODY ( -- bool )
   GET-HANDLE @ TAKE-BODY swap CUR RUN-STATUS ! ;


: TARGET! ( target -- )   CUR RUN-TARGET ! ;

: PAGE-TARGET ( -- target )   PAGE-BUF PAGE-BYTES construct target held ;
: DOC-TARGET ( -- target )    DOC-BUF DOC-CAP construct target held ;
: FILE-TARGET ( str -- target )   construct target landed ;


: LINE-ADDED ( str -- ) {: a:^ u:n :}
   u 0= if exit then
   GET-HANDLE @ a u CURL:HEADER+ ACCEPTED ;

: LINES-ADDED ( str -- )
   $0A [: LINE-ADDED ;] STR:EACH-SPLIT ;


\ The lines every handle carries. One Accept line prefers JSON and admits what
\ a site publishes: ted.europa.eu answered eForms XML 406 to JSON alone. The
\ browser's `Cache-Control: max-age=0`, sent by Chrome only on a reload, is
\ removed: Cloudflare's bot check challenges a request carrying it.
: OWN-LINES$ ( -- str )
   S\" Accept: application/json, */*\nCache-Control:\n" ;

\ A header list belongs to the handle; a fresh handle declares no body yet.
: PREPARE-HANDLE ( -- )
   OWN-LINES$ LINES-ADDED
   false CUR RUN-TYPE-ON ! ;


\ ---- the header lines a session carries ----------------------------------------

\ A line can carry a credential, so its bytes are zeroed when they are freed.
: LINES-NEW ( -- ^VEC:vector<u8> )
   HEAP:WIPING 0 [type] u8 VEC:NEW ;

\ The session's handle keeping a visitor's cookies, in memory only.
: COOKIES-ON ( -- )
   GET-HANDLE @ s" " CURL:COOKIE-FILE! ACCEPTED ;

: LINE-END+ ( str ^VEC:vector<u8> -- ) {: a:^ u:n v:^ :}
   a u v VEC:APPEND  S\" \n" v VEC:APPEND ;

\ A header line's name: to the colon, or to the semicolon of one with no value.
: LINE-NAME$ ( str -- str )
   COLON-BYTE BEFORE-BYTE PARAMETER-BYTE BEFORE-BYTE ;

: LINE-KEPT ( str str ^VEC:vector<u8> -- ) {: ha:^ hu:n a:^ u:n v:^ :}
   hu 0= if exit then
   ha hu LINE-NAME$ a u LINE-NAME$ STR:=CI if exit then
   ha hu v LINE-END+ ;

\ The session's lines with this one in place of any of its name.
: LINES-WITH ( str -- ) {: a:^ u:n :}
   LINES-NEW {: v:^ :}
   [: CUR RUN-LINES @ VEC:BYTES $0A [: a u v LINE-KEPT ;] STR:EACH-SPLIT
      a u v LINE-END+ ;] catch {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   LINES-GONE
   v CUR RUN-LINES ! ;

\ A header list can only be appended to, so the handle is reset, which keeps
\ its cookies and connections, and given the session's lines alone.
: RELIST ( -- )
   GET-HANDLE @ CURL:RESET ACCEPTED
   COOKIES-ON
   CUR RUN-LINES @ VEC:BYTES LINES-ADDED ;

\ A line every later request of the session sends, in place of the one of its
\ name; the handle is given it first, so a line CURL refuses changes nothing.
: SET-LINE ( str -- ) {: a:^ u:n :}
   GET-HANDLE @ a u CURL:HEADER+ ACCEPTED
   CUR RUN-LINES @ VEC:COUNT u + 1+ {: appended:n :}
   a u LINES-WITH
   CUR RUN-LINES @ VEC:COUNT appended <> if RELIST then ;


: POST-BODY$ ( -- str )   CUR RUN-POST-A @ CUR RUN-POST-U @ ;
: POST-TARGET$ ( -- str )   CUR RUN-POST-URL-A @ CUR RUN-POST-URL-U @ ;
: POST-TYPE$ ( -- str )   CUR RUN-POST-TYPE-A @ CUR RUN-POST-TYPE-U @ ;


\ The body of one request. On a fresh handle a body selects POST; a session's
\ handle is reused after RESTORE-GET, so it needs the explicit verb. The body
\ is borrowed: every POST leaves the handle cleaned up or given an empty body
\ before it returns or throws (RESTORE-GET), so the caller's bytes outlive it.
: PREPARE-BODY ( -- )
   CUR RUN-POST-ON @ 0= if exit then
   GET-HANDLE @ {: h:CURL:handle :}
   CUR RUN-SESSION-ON @ 0= CUR RUN-POST-TYPE-U @ 0<> and if
      h POST-TYPE$ CURL:HEADER+ ACCEPTED
   then
   h POST-BODY$ CURL:BORROW-BODY! ACCEPTED
   CUR RUN-SESSION-ON @ if h s" POST" CURL:METHOD! ACCEPTED then ;


\ ---- the content type a session carries ----------------------------------------

\ Untyped, before the session's first typed POST, or typed, its handle carrying
\ one content-type line. A typed POST's line types an untyped session; the same
\ line adds nothing; another is refused, E-SESSION. An empty line declares none.
: SESSION-LINE$ ( -- str )   TYPE-V VEC:BYTES ;

: TYPE-SESSION ( str -- ) {: a:^ u:n :}
   a u SET-LINE
   TYPE-V 0 VEC:RESIZE  a u TYPE-V VEC:APPEND
   true CUR RUN-TYPE-ON ! ;

: TYPE-CLASH ( str -- ) {: a:^ u:n :}
   s" fetch" FAULT-LINE
   s" a session's POSTs carry one content type, but " SAID+
   s" this one carries `" SAID+  SESSION-LINE$ SAID+
   s" ` and a POST asked for `" SAID+  a u SAID+
   s" `, so it was not sent" SAID+  s" : " LOG:TEXT+
   E-SESSION LOG:CODE+  LOG:;LINE
   E-SESSION throw ;

: SESSION-TYPE ( str -- ) {: a:^ u:n :}
   CUR RUN-TYPE-ON @ 0= if
      u 0<> if a u TYPE-SESSION then exit
   then
   a u SESSION-LINE$ STR:= if exit then
   a u TYPE-CLASH ;

: TYPE-FITS ( str -- ) {: a:^ u:n :}
   u TYPE-CAP <= if exit then
   s" fetch" FAULT-LINE
   s" a POST's content-type line runs to " SAID+  u SAID-INT+
   s"  bytes, past its cap of " SAID+  TYPE-CAP SAID-INT+  s" : " LOG:TEXT+
   E-CAPACITY LOG:CODE+  LOG:;LINE
   E-CAPACITY throw ;


\ A page carries no stall test (zero removes it); a document the rate and the
\ run's silence.
: NO-STALL ( -- n n )   0 0 ;

: STALL ( -- n n )
   STALL-RATE
   CUR RUN-SILENCE @ dup 0 <= if drop STALL-SECONDS @ then ;


: URL-REFUSED ( n -- ) {: code:n :}
   s" fetch" FAULT-LINE
   s" the site's feed gave an address the URL escaper refuses" SAID+
   s" , request " LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s" , refused with " LOG:TEXT+  code LOG:CODE+
   s" , so compare the platform's answer with the platform's note and update its fetcher: " LOG:TEXT+
   E-FEED LOG:CODE+  LOG:;LINE
   E-FEED throw ;

: SENT-V ( -- ^VEC:vector<u8> )   CUR RUN-SENT 0 HELD-VEC ;

\ The address libcurl alone is given, escaped by the URL Standard's sets.
: ESCAPE-URL ( str -- ) {: a:^ u:n :}
   SENT-V {: v:^ :}
   v 0 VEC:RESIZE
   [: a u v URI:URL-ESCAPE+ ;] catch {: code:n :}
   code E-URI-HTTP =  code E-URI-HOST = or if code URL-REFUSED then
   code 0<> if code throw then ;

\ Every setting is made per request: one handle serves both kinds and many hosts.
: PREPARE-REQUEST ( n n n -- ) {: limit:n rate:n window:n :}
   GET-HANDLE @ {: h:CURL:handle :}
   h SENT-V VEC:BYTES CURL:URL! ACCEPTED
   h CUR RUN-NO-REDIRECT @ 0= CURL:FOLLOW! ACCEPTED
   h limit >MS CURL:TIMEOUT! ACCEPTED
   h rate window CURL:LOW-SPEED! ACCEPTED
   PREPARE-BODY ;

\ The handle a GET handle again once a POST is done, the borrowed body first.
: RESTORE-GET ( -- )
   false CUR RUN-POST-ON !
   CUR RUN-SESSION-ON @ 0= if exit then
   GET-HANDLE @ {: h:CURL:handle :}
   h s" " CURL:BORROW-BODY! ACCEPTED
   h s" GET" CURL:METHOD! ACCEPTED ;

\ The final answer's header block and the address it came from, after every
\ redirect, in place of those before.
: TAKE-HEADERS ( -- )
   HEAD-BUF 0 VEC:RESIZE
   GET-HANDLE @ HEAD-BUF CURL:HEADERS
   SERVED-V 0 VEC:RESIZE
   GET-HANDLE @ CURL:EFFECTIVE-URL$ SERVED-V VEC:APPEND ;


\ Whether the place with no path and the one with the path "/" are one.
: ROOTED-AS? ( str str -- bool ) {: a:^ u:n b:^ v:n :}
   v u 1+ <> if false exit then
   a u SLASH-BYTE STR:INDEX-OF MATCH option
      none OF ENDOF
      some OF drop false exit ENDOF
   ;MATCH
   b v s" /" STR:ENDS-WITH? 0= if false exit then
   a u b u STR:= ;

: SAME-PLACE? ( str str -- bool ) {: a:^ u:n b:^ v:n :}
   a u b v STR:= if true exit then
   a u b v ROOTED-AS? if true exit then
   b v a u ROOTED-AS? ;

\ Where the answer came from after every redirect, kept for the note when it is
\ elsewhere than the address given; a place past NOTE-CAP is not kept.
: KEEP-ANSWERED ( -- )
   GET-HANDLE @ CURL:EFFECTIVE-URL$ PLACE$ {: a:^ u:n :}
   u NOTE-CAP > if exit then
   ANSWERED-V {: v:^ :}
   v 0 VEC:RESIZE  a u v VEC:APPEND
   v VEC:BYTES  SENT-V VEC:BYTES PLACE$  SAME-PLACE? if v 0 VEC:RESIZE then ;

\ The answer the handle holds, its header block read aside.
: TRY-HEADERS$ ( -- str )
   CUR RUN-TRY-HEAD 0 HELD-VEC {: v:^ :}
   v 0 VEC:RESIZE
   GET-HANDLE @ v CURL:HEADERS
   v VEC:BYTES ;

\ The value of a block's field as the client reads it for itself.
: FIELD-OF$ ( str str -- str bool ) {: ba:^ bu:n na:^ nu:n :}
   CUR RUN-OWN-FIELD 0 HELD-VEC {: v:^ :}
   v 0 VEC:RESIZE
   ba bu na nu v CURL:FIELD-VALUES+ {: found:bool :}
   v VEC:BYTES found ;

: BUSY-PATH$ ( -- str )   BUSY-V VEC:BYTES ;

: NOTE-BUSY ( -- )
   s" , sent to the host's busy page " NOTE+ BUSY-PATH$ NOTE+ ;

\ Whether the answer, of this status, redirects a request that follows none to
\ the busy page the run declared.
: BUSY-REDIRECT? ( n -- bool ) {: status:n :}
   BUSY-V VEC:COUNT 0= if false exit then
   CUR RUN-NO-REDIRECT @ 0= if false exit then
   status 300 < status 400 >= or if false exit then
   TRY-HEADERS$ s" location" FIELD-OF$ 0= if 2drop false exit then
   SCRAPE-ADDRESS:TARGET-PATH$ BUSY-PATH$ STR:= ;

public

\ The statuses that mean "not that file": this client may not have it, or the
\ site has it no longer. A 401 is none, since a run whose session the site
\ stopped recognising would skip every tender it had left, and neither is a
\ 5xx, which the request waits out.
: REJECTED-STATUS? ( n -- bool ) {: status:n :}
   status HTTP-FORBIDDEN = if true exit then
   status HTTP-MISSING = if true exit then
   status HTTP-GONE = ;

private

: REFUSED-STATUS? ( n -- bool ) {: status:n :}
   status REJECTED-STATUS?
   status HTTP-UNAUTHORIZED = or  status HTTP-TEAPOT = or ;

: DIGIT-FROM ( str n -- n ) {: a:^ u:n from:n :}
   u from ?do a i + c@ STR:DIGIT? if i unloop exit then loop
   u ;

\ The most bytes, of the cap given, the note has room for beside that many.
: NOTE-LEFT ( n n -- n ) {: cap:n beside:n :}
   NOTE-CAP NOTE-V VEC:COUNT - beside -  cap min  0 max ;

\ The Server field up to its first comment or digit, which may name the one
\ machine of many that answered, as in `ECS (frb/67AB)`.
: NOTE-SERVER ( ^ARENA:arena -- ) {: ar:^ :}
   HEAD-BUF VEC:BYTES s" server" FIELD-OF$ drop
   PAREN-BYTE BEFORE-BYTE {: ha:^ hu:n :}
   ha  ha hu 0 DIGIT-FROM  STR:TRIM  ar UTF8-LOSSY:REPAIR {: a:^ u:n :}
   s" , server " {: la:^ lu:n :}
   a u  SERVER-CAP lu NOTE-LEFT  UTF8:FIT {: len:n :}
   len 0= if exit then
   la lu NOTE+  a len NOTE+ ;

\ The note of a request the status refuses: who answered.
: NOTE-REFUSAL ( n -- )
   REFUSED-STATUS? 0= if exit then
   1 CUR RUN-REFUSED !
   [: NOTE-SERVER ;] ARENA:WITH ;


\ ---- the pace one run keeps ------------------------------------------------------

: OUT-OF-TIME? ( -- bool )
   CUR RUN-HAS-DEADLINE @ 0= if false exit then
   CUR RUN-DEADLINE-AT @ TIME:LEFT MS>N 0= ;

\ A request's ceiling bounded by what the run has left; one with no ceiling of
\ its own is given what is left, or none when the run has no deadline. The two
\ combine as deadlines, so a never one stays the latest.
: WITHIN-DEADLINE ( n -- n ) {: limit:n :}
   CUR RUN-HAS-DEADLINE @ 0= if limit exit then
   limit >MS TIME:DEADLINE CUR RUN-DEADLINE-AT @ min TIME:LEFT MS>N ;

: MS-TO ( n -- n )
   TIME:MONO-NS - NS-PER-MS 1- + NS-PER-MS / ;

\ Parked until the monotonic instant, false, or until a HALT, true. A wake is
\ only a hint, so the latch is read again after each one.
: HALTED-BEFORE? ( n -- bool ) {: at:n :}
   begin
      HALTED? if true exit then
      at MS-TO dup 0 <= if drop false exit then
      >MS TASK:WAIT-MS drop
   again ;

\ The instant the run's spacing lets the next request start, 0 for none.
: PACE-END ( -- n )
   CUR RUN-SPACING @ 0 <= if 0 exit then
   CUR RUN-HAS-LAST @ 0= if 0 exit then
   CUR RUN-LAST-END @ CUR RUN-SPACING @ NS-PER-MS * + ;

\ The earlier of the monotonic instant and the run's deadline: a wait that
\ ends there never outlasts the run.
: BY-DEADLINE ( n -- n ) {: at:n :}
   CUR RUN-HAS-DEADLINE @ 0= if at exit then
   CUR RUN-DEADLINE-AT @ at min ;

\ "Not now" rather than "no": 202, 408, 429 and 5xx.
: NOT-NOW? ( n -- bool ) {: status:n :}
   status HTTP-ACCEPTED = if true exit then
   status CURL:>HTTP-STATUS CURL:UNAVAILABLE? ;


\ One request, from its first pace to its answer.
STRUCTURE request DERIVE addr
   FIELD url ^u8
   FIELD url-len n
   FIELD limit n
   FIELD rate n
   FIELD window n
   FIELD once bool
   FIELD tries n
   FIELD wait n
   FIELD status n
   FIELD busy bool
   FIELD began n
;STRUCTURE
CAST: >REQUEST ( ^u8 -- ^request )

: JUDGE-BUSY ( ^request -- ) {: r :}
   r REQUEST-ONCE @ if exit then
   CUR RUN-STATUS @ BUSY-REDIRECT? r REQUEST-BUSY ! ;

\ The header block is taken from an answer that ends the request; a "not now"
\ or busy answer leaves it as it was, so a span read from it stays whole
\ across the retries; a request that fails leaves it empty (ASK).
: TAKE-FINAL ( ^request -- ) {: r :}
   r REQUEST-ONCE @ if TAKE-HEADERS exit then
   CUR RUN-STATUS @ NOT-NOW? if exit then
   r REQUEST-BUSY @ if exit then
   TAKE-HEADERS ;

ENUM ask-phase pacing attempting pausing answered unavailable rejected broken deadline stopped ;ENUM
ENUM ask-event go late stop ;ENUM
ENUM try-end answered not-now lost rejected local late stop ;ENUM
ENUM pause-end go stop ;ENUM

: TRY-FETCH ( ^request -- bool ) {: r :}
   CUR RUN-SESSION-ON @ 0= if PREPARE-HANDLE then
   r REQUEST-LIMIT @ WITHIN-DEADLINE r REQUEST-RATE @ r REQUEST-WINDOW @ PREPARE-REQUEST
   r REQUEST-ONCE @ if FRESH-CONNECTION then
   FETCH-BODY dup if KEEP-ANSWERED r JUDGE-BUSY r TAKE-FINAL then ;

\ One attempt, answered with whether the site answered at all. Without a
\ session the handle is the attempt's own and cleaned up however it ended. A
\ fault is handed on as it is; libcurl's rejections and a truncated answer
\ were noted and logged where they were seen, so only another is logged here.
: ATTEMPT ( ^request -- bool ) {: r :}
   r REQUEST-URL @ r REQUEST-URL-LEN @ {: a:^ u:n :}
   0 CUR RUN-STATUS !
   0 CUR RUN-FAILED-CODE !
   ANSWERED-V 0 VEC:RESIZE
   a u NOTE-REQUEST
   CUR RUN-SESSION-ON @ 0= if OPEN-HANDLE GET-HANDLE ! then
   r false [: over TRY-FETCH nip ;] catch {: code:n :} nip {: got:bool :}
   CUR RUN-SESSION-ON @ 0= if CLOSE-HANDLE then
   TIME:MONO-NS CUR RUN-LAST-END !
   true CUR RUN-HAS-LAST !
   code 0<> if
      code E-TRANSFER <> code E-CAPACITY <> and if NOTE-TRANSFER code FAILED then
      code throw
   then
   got 0= if NOTE-TRANSFER false exit then
   CUR RUN-STATUS @ NOTE-STATUS
   NOTE-ANSWERED
   r REQUEST-BUSY @ if NOTE-BUSY then
   CUR RUN-STATUS @ r REQUEST-STATUS !
   true ;

\ The pace waited out unless a HALT ends it, and never past the run's
\ deadline; then the deadline read, which ends late a request whose pace the
\ deadline cut short.
: PACED ( ^request -- ask-event )
   drop PACE-END BY-DEADLINE HALTED-BEFORE? if construct ask-event stop exit then
   OUT-OF-TIME? if construct ask-event late exit then
   construct ask-event go ;

\ What an attempt came to. A transfer that did not finish under a HALT is the
\ stop; one this side failed or ended is local; then the deadline; then lost
\ for the network or the host; any other libcurl code is rejected.
: ATTEMPTED ( ^request -- try-end ) {: r :}
   r ATTEMPT 0= if
      HALTED? if construct try-end stop exit then
      CUR RUN-FAILED-CODE @ CURL:>CODE CURL:LOCAL? if construct try-end local exit then
      OUT-OF-TIME? if construct try-end late exit then
      CUR RUN-FAILED-CODE @ CURL:>CODE CURL:LOST? if construct try-end lost exit then
      construct try-end rejected exit
   then
   r REQUEST-ONCE @ if construct try-end answered exit then
   r REQUEST-STATUS @ NOT-NOW? if construct try-end not-now exit then
   r REQUEST-BUSY @ if construct try-end not-now exit then
   construct try-end answered ;

\ A pause the run's deadline cuts short, at debug, before it waits.
: CUT-PAUSE-LINE ( -- )
   LOG:DEBUG s" fetch" LOG:LINE
   s" request " LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s"  pausing until the run's deadline" LOG:TEXT+  LOG:;LINE ;

\ The pause waited out unless a HALT ends it, and never past the run's
\ deadline: a pause the deadline cuts short is logged (CUT-PAUSE-LINE) and
\ goes on to the pace, whose deadline read (PACED) ends the request late.
: ONWARD ( ^request -- pause-end )
   REQUEST-WAIT @ NS-PER-MS * TIME:MONO-NS + {: end:n :}
   end BY-DEADLINE {: at:n :}
   at end < if CUT-PAUSE-LINE then
   at HALTED-BEFORE? if construct pause-end stop exit then
   construct pause-end go ;

: SPEND-TRY ( ^request -- )
   dup REQUEST-TRIES @ 1- swap REQUEST-TRIES ! ;

: NEXT-TRY ( ^request -- ask-phase )
   REQUEST-TRIES @ 0 > if construct ask-phase pausing exit then
   construct ask-phase unavailable ;

: LONGER ( ^request -- ) {: r :}
   r REQUEST-WAIT @ 2 * r REQUEST-WAIT ! ;

\ An outage and a deadline warn, since a caller recovers from both by itself.
: OUTAGE ( ^request -- )
   drop LOG:WARN s" fetch" LOG:LINE  E-UNAVAILABLE NOTED+  E-UNAVAILABLE throw ;

: REJECTED ( ^request -- )
   drop E-FETCH FAILED  E-FETCH throw ;

: BROKEN ( ^request -- )
   drop E-TRANSFER FAILED  E-TRANSFER throw ;

: TIMED-OUT ( ^request -- )
   drop LOG:WARN s" fetch" LOG:LINE  E-DEADLINE NOTED+  E-DEADLINE throw ;

\ A stop is no failure: an info line with how long the request ran.
: STOPPED ( ^request -- ) {: r :}
   LOG:INFO s" fetch" LOG:LINE
   s" request " LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s"  stopped in " LOG:TEXT+
   TIME:MONO-NS r REQUEST-BEGAN @ - NS-PER-MS / LOG:INT+  s"  ms" LOG:TEXT+
   LOG:;LINE
   E-STOPPED throw ;

\ Each state has a line only for the inputs its SENSE answers.
FSM:DEFINE REQUEST ( ^request ) ask-phase ask-event
   IN pacing      PACED
      go        -          >attempting
      late      -          >deadline
      stop      -          >stopped
   IN attempting  ATTEMPTED ( try-end )
      answered  -          >answered
      not-now   SPEND-TRY  NEXT-TRY
      lost      SPEND-TRY  NEXT-TRY
      rejected  -          >rejected
      local     -          >broken
      late      -          >deadline
      stop      -          >stopped
   IN pausing     ONWARD ( pause-end )
      go        LONGER     >pacing
      stop      -          >stopped
   FINAL answered     -
   FINAL unavailable  OUTAGE
   FINAL rejected     REJECTED
   FINAL broken       BROKEN
   FINAL deadline     TIMED-OUT
   FINAL stopped      STOPPED
;DEFINE

\ A pending TASK:HALT is served first, so every request is a halt point. Then
\ the request is noted, so a deadline met pacing names it, and its address
\ escaped before its machine runs, so a refused one opens no handle.
: ASK ( str n n n bool ^u8 NUM:alloc-byte-len -- n )
   drop >REQUEST {: a:^ u:n limit:n rate:n window:n once:bool r :}
   0 TASK:HALT-UNWIND
   a u NOTE-REQUEST
   a u [: ESCAPE-URL ;] catch {: code:n :}
   code 0<> if HEAD-BUF 0 VEC:RESIZE code throw then
   a r REQUEST-URL ! u r REQUEST-URL-LEN !
   limit r REQUEST-LIMIT ! rate r REQUEST-RATE ! window r REQUEST-WINDOW !
   once r REQUEST-ONCE !
   once if 1 else RETRY-MAX then r REQUEST-TRIES !
   FIRST-PAUSE-MS @ r REQUEST-WAIT !
   0 r REQUEST-STATUS !
   false r REQUEST-BUSY !
   TIME:MONO-NS r REQUEST-BEGAN !
   \ Named while the machine runs, so HALT can wake it.
   TASK:SELF CUR RUN-ASKER atomic!
   r [: [: dup construct ask-phase pacing REQUEST ;]
         [: NULL-PTR CUR RUN-ASKER atomic! ;] finally ;] catch {: code:n :} drop
   code 0<> if HEAD-BUF 0 VEC:RESIZE code throw then
   r REQUEST-STATUS @ dup NOTE-REFUSAL ;

\ A request that carries a body is retried with it, so it is for a POST that
\ changes nothing on the site; a form that must not be repeated is PERFORM-ONCE's.
: PERFORM-REQUEST ( str n n n -- n )
   false REQUEST-BYTES MEM:BYTES-ALLOC-LEN [: ASK ;] MEM:WITH-BYTES ;

\ One attempt on a fresh connection, whatever status it is answered with.
: PERFORM-ONCE ( str n n n -- n )
   true REQUEST-BYTES MEM:BYTES-ALLOC-LEN [: ASK ;] MEM:WITH-BYTES ;

\ A document of no bytes is not a document: a site that answers one with 200
\ invented it. An empty answer and a refusal of that file are E-REJECTED.
: DOC-ANSWER$ ( n -- str ) {: status:n :}
   status REJECTED-STATUS? if E-REJECTED throw then
   status HTTP-OK <> if E-FETCH FAILED  E-FETCH throw then
   DOC-BUF VEC:COUNT 0= if E-REJECTED throw then
   DOC-BUF VEC:BYTES ;

: FILE-ANSWER ( n str -- ) {: status:n p:^ pu:n :}
   status REJECTED-STATUS? if E-REJECTED throw then
   status HTTP-OK <> if E-FETCH FAILED  E-FETCH throw then
   p pu FS:FILE-SIZE 0= if E-REJECTED throw then ;

: FETCH-WITHIN$ ( str n n -- str ) {: a:^ u:n rate:n window:n :}
   DOC-TARGET TARGET!
   a u NO-CEILING rate window PERFORM-REQUEST DOC-ANSWER$ ;

: ARM-POST ( str str str -- ) {: a:^ u:n ba:^ bu:n ta:^ tu:n :}
   a CUR RUN-POST-URL-A ! u CUR RUN-POST-URL-U !
   ba CUR RUN-POST-A ! bu CUR RUN-POST-U !
   ta CUR RUN-POST-TYPE-A ! tu CUR RUN-POST-TYPE-U !
   0 CUR RUN-POST-STATUS !
   true CUR RUN-POST-ON ! ;

: SEND-POST ( n n n -- n n n ) {: limit:n rate:n window:n :}
   POST-TARGET$ limit rate window PERFORM-REQUEST CUR RUN-POST-STATUS !
   limit rate window ;

: SEND-POST-ONCE ( n n n -- n n n ) {: limit:n rate:n window:n :}
   POST-TARGET$ limit rate window PERFORM-ONCE CUR RUN-POST-STATUS !
   limit rate window ;

\ One POST, the handle a GET handle again however it ended.
: POST-WITHIN ( str str str n n n -- n )
   {: a:^ u:n ba:^ bu:n ta:^ tu:n limit:n rate:n window:n :}
   a u ba bu ta tu ARM-POST
   limit rate window [: SEND-POST ;] catch {: code:n :}
   2drop drop
   RESTORE-GET
   code 0<> if code throw then
   CUR RUN-POST-STATUS @ ;

\ The fresh connection asked for one request set back off in a session.
: POOLED ( -- )
   CUR RUN-SESSION-ON @ 0= if exit then
   GET-HANDLE @ false CURL:FRESH-CONNECT! ACCEPTED ;

: POST-WITHIN-ONCE ( str str str n n n -- n )
   {: a:^ u:n ba:^ bu:n ta:^ tu:n limit:n rate:n window:n :}
   a u ba bu ta tu ARM-POST
   true CUR RUN-NO-REDIRECT !
   limit rate window [: SEND-POST-ONCE ;] catch {: code:n :}
   2drop drop
   false CUR RUN-NO-REDIRECT !
   RESTORE-GET
   POOLED
   code 0<> if code throw then
   CUR RUN-POST-STATUS @ ;


\ ---- the run, its pace and its stop ------------------------------------------

\ The run linked into the open runs or out of them, under the lock HALT reads them.
: LINKED ( ^run -- ) {: r :}
   HANDLE-LOCK TASK:GET
   OPEN-RUNS @ r RUN-NEXT !
   r RUN>U8 OPEN-RUNS !
   HANDLE-LOCK TASK:RELEASE ;

: UNLINK-FROM ( ^^u8 ^run -- ) {: r :}
   begin dup @ NULL-PTR <> while
      dup @ r RUN>U8 = if r RUN-NEXT @ swap ! exit then
      @ >RUN RUN-NEXT
   repeat drop ;

: UNLINKED ( ^run -- ) {: r :}
   HANDLE-LOCK TASK:GET
   OPEN-RUNS r UNLINK-FROM
   HANDLE-LOCK TASK:RELEASE ;

public

\ A run of none of the pace, deadline, session or note of another, on the
\ open runs HALT reaches: bound by one task at a time (IN-RUN) and closed by
\ its owner (RUN-CLOSE), in a cleanup where its task may be halted.
: RUN-OPEN ( -- ^run )
   RUNS-NEW {: r :}
   CURL:EMPTY-HANDLE r RUN-HANDLE !
   ARENA:NEW r RUN-ARENA !
   r LINKED
   r ;


\ The run bound as this task's current run while the quotation runs, and its
\ arena freed as the quotation ends, however it ends; the run bound before is
\ bound again.
: IN-RUN ( R ^run [ R -- S ] -- S ) {: r x :}
   CUR-RUN @ {: was:^ :}
   r RUN>U8 CUR-RUN !
   x [: r RUN-ARENA @ ARENA:RESET  was CUR-RUN ! ;] finally ;

private

: VECS-GONE ( ^run -- ) {: r :}
   r RUN-PAGE VEC-GONE  r RUN-DOC VEC-GONE
   r RUN-OTHER-PAGE VEC-GONE  r RUN-OTHER-DOC VEC-GONE
   r RUN-CHUNK VEC-GONE  r RUN-HEAD VEC-GONE  r RUN-TRY-HEAD VEC-GONE
   r RUN-SENT VEC-GONE  r RUN-PLACE VEC-GONE  r RUN-SHOWN VEC-GONE
   r RUN-NOTE VEC-GONE  r RUN-FAULT VEC-GONE  r RUN-ANSWERED VEC-GONE
   r RUN-SERVED VEC-GONE
   r RUN-BUSY VEC-GONE  r RUN-LINE VEC-GONE  r RUN-OWN-FIELD VEC-GONE
   r RUN-REPLY VEC-GONE  r RUN-URL VEC-GONE  r RUN-FORM VEC-GONE ;

: SESSION-CLOSE ( -- )
   CUR RUN-SESSION-ON @ 0= if exit then
   false CUR RUN-SESSION-ON !
   CLOSE-HANDLE ;

public

\ The run's session closed, its storage freed and the run off the open runs.
\ Called with the run bound by no task: inside its own IN-RUN, that IN-RUN's
\ end would reset the arena this frees.
: RUN-CLOSE ( ^run -- ) {: r :}
   r [: SESSION-CLOSE ;] IN-RUN
   r UNLINKED
   r VECS-GONE
   r RUN-ARENA @ ARENA:RELEASE
   r RUNS-RELEASE ;


\ A step's pacing: the least milliseconds between the run's requests; it
\ clears the deadline, the silence, the note and the busy page.
: PACING! ( n -- ) {: spacing:n :}
   spacing 0 max CUR RUN-SPACING !
   0 CUR RUN-SILENCE !
   NOTE-CLEAR
   false CUR RUN-POST-ON !
   false CUR RUN-NO-REDIRECT !
   BUSY-V 0 VEC:RESIZE
   false CUR RUN-HAS-DEADLINE ! ;

\ The milliseconds from now by which the run stops asking, set after PACING!;
\ a negative window sets a deadline that never passes.
: DEADLINE! ( n -- ) {: ms:n :}
   ms >MS TIME:DEADLINE CUR RUN-DEADLINE-AT !
   true CUR RUN-HAS-DEADLINE ! ;

\ The seconds the site may stay silent before a document is stalled, 0 for
\ STALL-SECONDS, set after PACING!.
: SILENCE! ( n -- )   CUR RUN-SILENCE ! ;

private

: SPARED ( n n -- ) {: code:n spared:n :}
   code 0= code spared = or if exit then
   code throw ;

\ The run's asking task woken and its transfer in flight ended; no transfer
\ answers E-STATE. Called under HANDLE-LOCK. The asker is read with atomic@
\ after HALT's store to the latch and before the handle, so a request is
\ either reached here or reads the latch itself (HALTED-BEFORE?, ATTEMPTED,
\ HELD-BODY, STREAMED).
: RUN-HALTED ( ^run -- ) {: r :}
   r RUN-ASKER atomic@ TASK:WAKE
   [: r RUN-HANDLE @ CURL:CANCEL ;] catch CURL:E-STATE SPARED ;

: EACH-HALTED ( -- )
   OPEN-RUNS @ begin dup NULL-PTR <> while
      >RUN dup RUN-HALTED RUN-NEXT @
   repeat drop ;

public

\ Every request of every open run but one whose address is refused ends
\ stopped (E-STOPPED) until RESUME: a pace or a pause ends at once, a transfer
\ in flight is given up, and a request begun after it makes no attempt. Any
\ task may call it.
: HALT ( -- )
   true HALTED atomic!
   HANDLE-LOCK TASK:GET
   [: HALTED? if EACH-HALTED then ;]
   [: HANDLE-LOCK TASK:RELEASE ;] finally ;

\ The latch cleared under the lock HALT walks under, so no walk that read the
\ latch set reaches a transfer asked after RESUME returns.
: RESUME ( -- )
   HANDLE-LOCK TASK:GET
   false HALTED atomic!
   HANDLE-LOCK TASK:RELEASE ;

\ The quotation run; once it returns, LAST-REQUEST$ and TAKE-REFUSAL$ answer
\ what they did before it. When it throws, the failed request stays named.
: LAST-REQUEST-KEPT ( [ -- ] -- ) {: x :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW CUR RUN-REFUSED @ {: v:^ refused:n :}
   [: LAST-REQUEST$ v VEC:APPEND  x execute
      NOTE-V 0 VEC:RESIZE  v VEC:BYTES NOTE+  refused CUR RUN-REFUSED ! ;]
   [: v VEC:DELETE ;] finally ;

private

: PAGES-SWAPPED ( -- )
   CUR {: r :}
   r RUN-PAGE @  r RUN-OTHER-PAGE @ r RUN-PAGE !  r RUN-OTHER-PAGE !
   r RUN-DOC @  r RUN-OTHER-DOC @ r RUN-DOC !  r RUN-OTHER-DOC ! ;

public

\ The quotation run with pages and documents in vectors of their own, so a
\ page its caller reads holds over the requests it makes. Never nested.
: PAGES-KEPT ( [ -- ] -- ) {: x :}
   PAGES-SWAPPED  x [: PAGES-SWAPPED ;] finally ;

private

\ Whether the code is one JSON's reading throws.
: JSON-CODE? ( n -- bool ) {: c:n :}
   c E-JSON-READ-MALFORMED =  c E-JSON-READ-STRING = or
   c E-JSON-READ-ESCAPE = or
   c E-JSON-READ-TRAILING = or  c E-JSON-READ-NUMBER = or
   c E-JSON-READ-EOF = or  c E-JSON-READ-COLON = or
   c E-JSON-READ-COMMA = or  c E-JSON-READ-STATE = or
   c JSON:E-MEMBER = or ;

public

\ A step that reads a site's JSON answer run: a code JSON's reading throws is
\ the answer changed, BAD-FEED under the tag; any other is thrown on.
: JSON-FEED ( str [ -- ] -- ) {: ta:^ tu:n body :}
   body catch {: code:n :}
   code JSON-CODE? if
      ta tu s" the answer is not the JSON the fetcher reads" BAD-FEED
   then
   code 0<> if code throw then ;


\ The run's session closed, if it holds one, its header lines with it.
EXPORT SESSION-CLOSE

\ A visitor's session: one handle held open for the run's requests, its
\ cookies in memory only. Opening twice starts a fresh one.
: SESSION-OPEN ( -- )
   SESSION-CLOSE
   OPEN-HANDLE GET-HANDLE !
   [: COOKIES-ON PREPARE-HANDLE
      LINES-NEW CUR RUN-LINES !
      OWN-LINES$ CUR RUN-LINES @ VEC:APPEND ;] catch {: code:n :}
   code 0<> if CLOSE-HANDLE code throw then
   true CUR RUN-SESSION-ON ! ;

: SESSION? ( -- bool )   CUR RUN-SESSION-ON @ ;

\ A session taken out of its run: its handle, content-type line and lines.
STRUCTURE session OPAQUE
   FIELD handle CURL:handle
   FIELD line ^VEC:vector<u8>
   FIELD lines ^VEC:vector<u8>
;STRUCTURE

private

: SESSION-FAULT ( str -- ) {: a:^ u:n :}
   s" fetch" FAULT-LINE  a u SAID+
   E-SESSION LOG:CODE+  LOG:;LINE
   E-SESSION throw ;

: DETACH ( -- )
   false CUR RUN-SESSION-ON !
   HANDLE-LOCK TASK:GET
   CURL:EMPTY-HANDLE GET-HANDLE !
   HANDLE-LOCK TASK:RELEASE
   NULL-PTR CUR RUN-LINES !
   false CUR RUN-TYPE-ON !
   TYPE-V 0 VEC:RESIZE ;

: ATTACH-TYPE ( str -- ) {: a:^ u:n :}
   TYPE-V 0 VEC:RESIZE  a u TYPE-V VEC:APPEND
   u 0<> CUR RUN-TYPE-ON ! ;

public

\ The run's open session lent out, to be given back to this run or another
\ (SESSION-GIVE). With no session open, E-SESSION.
: SESSION-TAKE ( -- session )
   CUR RUN-SESSION-ON @ 0= if
      s" a session taken with no session open: " SESSION-FAULT
   then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: line:^ :}
   CUR RUN-TYPE-ON @ if SESSION-LINE$ line VEC:APPEND then
   GET-HANDLE @ {: h:CURL:handle :}
   CUR RUN-LINES @ {: lines:^ :}
   DETACH
   h line lines SESSION-MAKE ;

\ A taken session opened in the run again. Given to a run that holds one,
\ E-SESSION, and the session stays the caller's.
: SESSION-GIVE ( session -- )
   SESSION-UNMAKE {: h:CURL:handle line:^ lines:^ :}
   CUR RUN-SESSION-ON @ if
      s" a session given to a run that holds one: " SESSION-FAULT
   then
   h GET-HANDLE !
   lines CUR RUN-LINES !
   line VEC:BYTES ATTACH-TYPE
   line VEC:DELETE
   true CUR RUN-SESSION-ON ! ;

\ The session's cookies appended as libcurl's Netscape lines. No session: E-SESSION.
: SESSION-COOKIES+ ( ^VEC:vector<u8> -- ) {: v:^ :}
   CUR RUN-SESSION-ON @ 0= if
      s" cookies read with no session open: " SESSION-FAULT
   then
   GET-HANDLE @ v CURL:COOKIES+ ACCEPTED ;

private

: COOKIE-RESTORED ( str -- ) {: a:^ u:n :}
   u 0= if exit then
   GET-HANDLE @ a u CURL:COOKIE+ ACCEPTED ;

public

\ Cookie lines as SESSION-COOKIES+ writes them loaded into the open session.
: SESSION-RESTORE ( str -- ) {: a:^ u:n :}
   CUR RUN-SESSION-ON @ 0= if
      s" cookies restored with no session open: " SESSION-FAULT
   then
   a u $0A [: COOKIE-RESTORED ;] STR:EACH-SPLIT ;


\ One GET of a site's page or feed, answered whole; anything but 200 is
\ E-FETCH. The page holds until the run's next page.
: GET$ ( str -- str ) {: a:^ u:n :}
   PAGE-TARGET TARGET!
   a u REQUEST-MS NO-STALL PERFORM-REQUEST HTTP-OK <> if
      E-FETCH FAILED  E-FETCH throw
   then
   PAGE-BUF VEC:BYTES ;

private

: BUSY-FITS ( str -- ) {: a:^ u:n :}
   u BUSY-CAP <= if exit then
   s" fetch" FAULT-LINE
   s" a host's busy page path runs to " SAID+  u SAID-INT+
   s"  bytes, past its cap of " SAID+  BUSY-CAP SAID-INT+  s" : " LOG:TEXT+
   E-CAPACITY LOG:CODE+  LOG:;LINE
   E-CAPACITY throw ;

public

\ The path of the page the run's host redirects a request to when it has
\ nothing to spare: a 3xx to it, given to a request that follows no redirect
\ and is not made once, is "not now". Empty declares none; PACING! clears it.
: BUSY-AT! ( str -- ) {: a:^ u:n :}
   a u BUSY-FITS
   BUSY-V 0 VEC:RESIZE  a u BUSY-V VEC:APPEND ;

\ GET$ following no redirect, answered with its status: any status but a busy
\ one is the answer; a 3xx names its target in LOCATION$.
: UNFOLLOWED$ ( str -- str n ) {: a:^ u:n :}
   PAGE-TARGET TARGET!
   true CUR RUN-NO-REDIRECT !
   [: a u REQUEST-MS NO-STALL PERFORM-REQUEST ;] catch {: code:n :}
   false CUR RUN-NO-REDIRECT !
   code 0<> if code throw then
   PAGE-BUF VEC:BYTES rot ;

\ UNFOLLOWED$ made once, for a link that changes the site.
: UNFOLLOWED-ONCE$ ( str -- str n ) {: a:^ u:n :}
   PAGE-TARGET TARGET!
   true CUR RUN-NO-REDIRECT !
   [: a u REQUEST-MS NO-STALL PERFORM-ONCE ;] catch {: code:n :}
   false CUR RUN-NO-REDIRECT !
   POOLED
   code 0<> if code throw then
   PAGE-BUF VEC:BYTES rot ;

\ A header line every later request of the run's session sends, in place of
\ the line of its name. With no session, E-SESSION.
: HEADER+ ( str -- ) {: a:^ u:n :}
   CUR RUN-SESSION-ON @ 0= if
      s" a session header added with no session open: " SESSION-FAULT
   then
   a u SET-LINE ;

private

: DECLARED ( str -- ) {: ta:^ tu:n :}
   ta tu TYPE-FITS
   CUR RUN-SESSION-ON @ if ta tu SESSION-TYPE then ;

public

\ One POST declared by the content-type line given whole, answered with a page
\ as GET$ answers one. It is retried, so it is for a POST that changes nothing.
: POST-TYPED$ ( str str str -- str )
   {: a:^ u:n ba:^ bu:n ta:^ tu:n :}
   ta tu DECLARED
   PAGE-TARGET TARGET!
   a u ba bu ta tu REQUEST-MS NO-STALL POST-WITHIN HTTP-OK <> if
      E-FETCH FAILED  E-FETCH throw
   then
   PAGE-BUF VEC:BYTES ;

: POST-JSON$ ( str str -- str )
   s" Content-Type: application/json" POST-TYPED$ ;

\ One POST that must not be sent twice, answered with the page and its status,
\ whatever the status: a fresh connection, no retry and no redirect.
: POST-TYPED-ONCE$ ( str str str -- str n )
   2dup DECLARED
   PAGE-TARGET TARGET!
   REQUEST-MS NO-STALL POST-WITHIN-ONCE
   PAGE-BUF VEC:BYTES rot ;

: POST-FORM-ONCE$ ( str str -- str n )
   s" " POST-TYPED-ONCE$ ;

\ The header block of the answer that ended the last request, empty when that
\ request failed; valid until the next request ends.
: HEADERS$ ( -- str )   HEAD-BUF VEC:BYTES ;

\ The value of that block's field, named without its colon in any case, a
\ field given twice joined by ", " as CURL:HEADER joins it, and whether the
\ block has it. It holds until the run's next HEADER$, LOCATION$ or COOKIE$.
: HEADER$ ( str -- str bool ) {: na:^ nu:n :}
   REPLY-V {: v:^ :}
   v 0 VEC:RESIZE
   HEADERS$ na nu v CURL:FIELD-VALUES+ {: found:bool :}
   v VEC:BYTES found ;

private

\ A reference the site gave that names no http(s) address, named up to its
\ query: an ERROR line, then E-FEED.
: REFERENCE-REFUSED ( n str -- ) {: code:n a:^ u:n :}
   s" fetch" FAULT-LINE
   s" the site gave a reference that names no http or https address: " SAID+
   a  a u SCRAPE-ADDRESS:PATH-BYTES  SAID+
   s" , request " LOG:TEXT+  LAST-REQUEST$ LOG:TEXT+
   s" , refused with " LOG:TEXT+  code LOG:CODE+
   s" , so compare the platform's answer with the platform's note and update its fetcher: " LOG:TEXT+
   E-FEED LOG:CODE+  LOG:;LINE
   E-FEED throw ;

\ Appends the address the reference names on the address the last answer came
\ from. The reference must not lie in the vector.
: FOLLOWED+ ( str ^VEC:vector<u8> -- ) {: a:^ u:n v:^ :}
   [: a u SERVED-V VEC:BYTES v SCRAPE-ADDRESS:JOINED+ ;] catch {: code:n :}
   code E-URI-HTTP =  code E-URI-HOST = or if code a u REFERENCE-REFUSED then
   code 0<> if code throw then ;

public

\ The last answer's Location, absolute, empty for none and E-FEED naming no
\ http(s) address; it holds until the run's next HEADER$, LOCATION$ or COOKIE$.
: LOCATION$ ( -- str )
   s" location" HEADER$ 0= if exit then KEEP$ {: ka:^ ku:n :}
   REPLY-V {: v:^ :}
   v 0 VEC:RESIZE
   ka ku v FOLLOWED+
   v VEC:BYTES ;

private

\ How far into a line the field after the tab at or after `at` starts.
: PAST-TAB ( str n -- n bool ) {: a:^ u:n at:n :}
   a at + u at - TAB-BYTE STR:INDEX-OF MATCH option
      none OF 0 false ENDOF
      some OF IDX>N at + 1+ true ENDOF
   ;MATCH ;

\ The value of a Netscape cookie line of that name: its sixth tab-separated
\ field is the name and its seventh the value.
: COOKIE-VALUE ( str str -- str bool ) {: a:^ u:n na:^ nu:n :}
   0 5 0 ?do
      a u rot PAST-TAB 0= if drop a 0 false unloop exit then
   loop {: at:n :}
   a at + u at - TAB-BYTE BEFORE-BYTE nip {: len:n :}
   a at + len na nu STR:= 0= if a 0 false exit then
   at len + 1+ {: from:n :}
   from u > if a 0 false exit then
   a from + u from - true ;

\ The value of the first line of the jar naming the cookie, into the reply.
: COOKIE-FOUND ( str str -- bool ) {: a:^ u:n na:^ nu:n :}
   REPLY-V {: v:^ :}
   v 0 VEC:RESIZE
   0 begin >r a u STR:LF r> STR:SPLIT-NEXT while
      {: la:^ lu:n at:n :}
      la lu na nu COOKIE-VALUE if v VEC:APPEND true exit then
      2drop at
   repeat
   drop 2drop false ;

public

\ The value of the open session's cookie of that name, and whether it holds
\ one. With no session open, E-SESSION. It holds until the run's next HEADER$,
\ LOCATION$ or COOKIE$.
: COOKIE$ ( str -- str bool ) {: na:^ nu:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: jar:^ :}
   [: jar SESSION-COOKIES+  jar VEC:BYTES na nu COOKIE-FOUND ;] catch {: code:n :}
   code 0<> if jar VEC:DELETE code throw then
   {: found:bool :}
   jar VEC:DELETE
   REPLY-V VEC:BYTES found ;


\ One GET of a document: the stall test and no ceiling of its own, its answer
\ judged by its status and its length (DOC-ANSWER$).
: GET-DOC$ ( str -- str ) {: a:^ u:n :}
   a u STALL FETCH-WITHIN$ ;

\ One POST answered with a document as GET-DOC$ answers one; retried.
: POST-DOC$ ( str str str -- str )
   {: a:^ u:n ba:^ bu:n ta:^ tu:n :}
   ta tu DECLARED
   DOC-TARGET TARGET!
   a u ba bu ta tu NO-CEILING STALL POST-WITHIN DOC-ANSWER$ ;

\ One GET of a file landed at the path as it arrives, judged as GET-DOC$ is.
\ What the path holds after a throw is the caller's to remove.
: GET-FILE ( str str -- ) {: a:^ u:n p:^ pu:n :}
   p pu FILE-TARGET TARGET!
   a u NO-CEILING STALL PERFORM-REQUEST
   p pu FILE-ANSWER ;

\ GET-FILE following no redirect, answering the status: a 3xx but a busy one
\ is answered, its body removed from the path; any other is judged.
: UNFOLLOWED-FILE ( str str -- n ) {: a:^ u:n p:^ pu:n :}
   p pu FILE-TARGET TARGET!
   true CUR RUN-NO-REDIRECT !
   [: a u NO-CEILING STALL PERFORM-REQUEST ;] catch {: code:n :}
   false CUR RUN-NO-REDIRECT !
   code 0<> if code throw then
   {: status:n :}
   status 300 >= status 400 < and if
      p pu FS:EXISTS? if p pu FS:REMOVE-FILE then
      status exit
   then
   status p pu FILE-ANSWER
   status ;

\ One POST landed at the path as GET-FILE lands one; retried.
: POST-FILE ( str str str str -- )
   {: a:^ u:n ba:^ bu:n ta:^ tu:n p:^ pu:n :}
   ta tu DECLARED
   p pu FILE-TARGET TARGET!
   a u ba bu ta tu NO-CEILING STALL POST-WITHIN
   p pu FILE-ANSWER ;

;package
