\ curl-test.f - focused tests for src/lib/net/curl.f over loopback HTTP. One
\ process holds both peers: a server task binds a TCP4 listener on a free
\ loopback port, publishes the port in a shared cell and accepts one connection
\ at a time while the main task drives CURL. It speaks HTTP/1, and cleartext
\ HTTP/2 to a client that opens with the HTTP/2 preface. A second listener is
\ never accepted on: the peer that never answers. Off Windows, HTTPS cases speak
\ to TEST-TLS-PEER's `openssl s_server` on loopback. HABU_NET_TESTS=1 adds
\ real HTTPS requests. A case that reads http_proxy, no_proxy or NO_PROXY runs in
\ a child engine of this file, `-- MODE PORT`, started with the environment it
\ needs, against this process's server on PORT. A stop case's child, off
\ Windows, waits in AWAIT on the listener that never answers until this
\ process sends it SIGTERM. On Linux the halted-lookup case's child runs in
\ namespaces of its own, under a resolver that never answers.
\ Run: bin/hb --load src/lib/net/curl-test.f
\
\ Failure hypotheses for incremental receive: the record's vector may move its
\ bytes while growing or expose binary/UTF-8 fragments; a short NEXT span may
\ duplicate, skip or overwrite bytes; completion may race a reader; a second
\ mode or foreign owner may collect the wrong record; cancel and HALT may strand
\ a parked reader or wake a dead TCB.

require src/lib/error.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/process-argv.f
require src/lib/signal.f
require src/lib/engine-candidate.f
require src/lib/reason.f
require src/lib/test/stop-child.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/be.f
require src/lib/memory.f                   \ the request body past 64 MiB
require src/lib/task.f
require test/host-threads.f
require src/lib/net/tcp4.f
require src/lib/net/udp4.f
require src/lib/net/datagram.f            \ a receive, which UDP4 lacks
require src/lib/os-socket.f
require src/lib/fd.f
require src/lib/net/curl.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/net/test-tls-peer.f [then]
require src/lib/arena.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/core/exit-status.f
require src/lib/test/stderr.f
require src/lib/test/fd-limit.f
require test/lookup-namespace.f
require src/lib/adt/result.f
require src/lib/time.f
require src/lib/pool.f

\ White-box: reopens CURL; CURL-TEST: words land in CURL-TEST, the rest in
\ CURL.
package CURL

\ The records CURL-RECS ever claimed.
: CURL-TEST:RECORDS ( -- n )
   CURL-RECS POOL:BOUNDS - ;


\ The bytes the handle's record's body vector holds, a count STREAM-BODY moves
\ outside CURL-LOCK after it stamps the piece; none once the body is freed,
\ which is under the lock.
: CURL-TEST:HELD ( CURL:handle -- n ) {: subject:CURL:handle :}
   subject HANDLE-CELL OWNED-INDEX {: idx:n :}
   CURL-LOCK TASK:GET
   idx REC RECORD-BODY @ 0= if 0 else idx REC BODY@ VEC:COUNT then
   CURL-LOCK TASK:RELEASE ;


\ Whether the transfer ended and waits for its owner to collect it.
: CURL-TEST:SETTLED? ( CURL:handle -- bool ) {: subject:CURL:handle :}
   subject HANDLE-CELL OWNED-INDEX REC-STATE@ STATE-DONE = ;


\ The handle's record, read on its owner's task.
: CURL-TEST:INDEX ( CURL:handle -- n )
   HANDLE-CELL OWNED-INDEX ;


\ Whether the record is abandoned, or the loop has already freed it.
: CURL-TEST:GONE? ( n -- bool )
   REC-STATE@ dup STATE-ABANDONED = swap STATE-FREE = or ;


: CURL-TEST:FREE? ( n -- bool )
   REC-STATE@ STATE-FREE = ;


\ Whether the record's halted owner waits in ABANDON for the loop to let go.
: CURL-TEST:LEAVING? ( n -- bool )
   REC-STATE@ STATE-LEAVING = ;


: LISTED-HERE? ( n -- bool )
   REC RECORD-LIST LIST-SLOT @ MATCH nullable
      none OF false ENDOF
      some OF FFI:>CELL OWN-FIRST FFI:>CELL = ENDOF
   ;MATCH ;


\ One step down the calling task's list: the count one more, this link and the
\ next, or -1 and two zeros when the record's back link or list is not this.
: OWNED-STEP ( n n n -- n n n ) {: count:n prev:n link:n :}
   link 1- {: idx:n :}
   idx REC RECORD-PREV @ prev =  idx LISTED-HERE?  and 0= if -1 0 0 exit then
   count 1+ link idx REC RECORD-NEXT @ ;


\ The records the calling task's list holds, read under CURL-LOCK, or -1 when
\ a link does not lead back.
: CURL-TEST:OWNED ( -- n )
   CURL-LOCK TASK:GET
   0 0 OWN-FIRST @
   begin dup 0<> while OWNED-STEP repeat
   2drop
   CURL-LOCK TASK:RELEASE ;


OPT-LONG 84 + constant OPT-HTTP-VERSION   \ CURLOPT_HTTP_VERSION
OPT-LONG 237 + constant OPT-PIPEWAIT      \ CURLOPT_PIPEWAIT
5 constant HTTP-2-PRIOR                   \ CURL_HTTP_VERSION_2_PRIOR_KNOWLEDGE

\ Cleartext HTTP/2 from the first byte, with no upgrade from HTTP/1.1.
: CURL-TEST:H2-PRIOR ( CURL:handle -- CURL:status ) {: subject:CURL:handle :}
   subject OPT-HTTP-VERSION HTTP-2-PRIOR SET-NUM-RAW CODE>STATUS ;


\ Keep the second request on the first connection while libcurl confirms that
\ it can multiplex. Otherwise a read of the peer's headers can lose the race
\ to opening a second connection that the peer will never accept.
: CURL-TEST:H2-PIPEWAIT ( CURL:handle -- CURL:status ) {: subject:CURL:handle :}
   subject OPT-PIPEWAIT 1 SET-NUM-RAW CODE>STATUS ;

\ The longest wait for a 100 before the body goes out.
: CURL-TEST:EXPECT-LONG ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-EXPECT-100-MS MAX-TIMEOUT SET-NUM-RAW CODE>STATUS ;


: CURL-TEST:EASY ( CURL:handle -- n )
   HANDLE-CELL ;

\ curl_easy_getinfo in the library curl.f opened, the one its handles are from.
: CURL-TEST:GETINFO ( n n ^u8 -- n ) LIBCURL:GETINFO-CELL ;


\ Whether FINISH published the response in the record at state.
: CURL-TEST:PUBLISHED? ( n -- bool )
   S.VALID STATE-FIELD CELL-VIEW atomic@ 0<> ;


: CURL-TEST:HOLD ( -- n ) STREAM-HOLD-BYTES ;


: CURL-TEST:DROP-AFTER ( -- n ) DEAD-SECONDS OS-SOCKET:DROP-AFTER ;


TYPED-VARIABLE PAUSE-HOOK [ -- ]

: HOOKED-STREAM ( ^u8 n n n -- n )
   STREAM-BODY dup WRITE-PAUSE <> if exit then
   ['] STREAM-BODY STREAM-WRITE-BODY !
   PAUSE-HOOK @ execute ;

\ The hook runs once, on the loop task inside curl_multi_perform, after the
\ first stream piece STREAM-PUT pauses.
: CURL-TEST:ON-PAUSE ( [ -- ] -- )
   PAUSE-HOOK !
   ['] HOOKED-STREAM STREAM-WRITE-BODY ! ;

: CURL-TEST:WAKE ( -- )
   MULTI-CELL atomic@ LIBCURL:MULTI-WAKEUP drop ;


TYPED-VARIABLE HEAD-HOOK [ -- ]

: HOOKED-DEBUG ( n n str n -- n ) {: raw:n kind:n piece:str easy:n :}
   raw kind piece easy DEBUG-SEEN drop
   kind HEADER-OUT = if
      ['] DEBUG-SEEN DEBUG-PIECE-BODY !
      HEAD-HOOK @ execute
   then 0 ;

\ The hook runs once, on the loop task inside curl_multi_perform, after the
\ first piece of a request's head goes out, until HEAD-OUT-OFF.
: CURL-TEST:ON-HEAD-OUT ( [ -- ] -- )
   HEAD-HOOK !
   ['] HOOKED-DEBUG DEBUG-PIECE-BODY ! ;

: CURL-TEST:HEAD-OUT-OFF ( -- )
   ['] DEBUG-SEEN DEBUG-PIECE-BODY ! ;


TYPED-VARIABLE CANCEL-HOOK [ -- ]
variable CANCEL-IDX

: CANCEL-DEBUG ( n n str n -- n ) {: raw:n kind:n piece:str easy:n :}
   raw kind piece easy DEBUG-SEEN drop
   CANCEL-IDX @ REC-STATE@ STATE-CANCEL = if
      ['] DEBUG-SEEN DEBUG-PIECE-BODY !
      CANCEL-HOOK @ execute
   then 0 ;

\ The hook runs once, on the loop task, at the first piece logged while record
\ idx is CANCEL, until HEAD-OUT-OFF: for a transfer whose connection stays
\ quiet, the "closing connection" curl_multi_remove_handle logs in CANCEL-RUN.
: CURL-TEST:ON-CANCEL-LOG ( n [ -- ] -- )
   CANCEL-HOOK ! CANCEL-IDX !
   ['] CANCEL-DEBUG DEBUG-PIECE-BODY ! ;


OPT-LONG 98 + constant OPT-BUFFER-SIZE    \ CURLOPT_BUFFERSIZE

\ libcurl's smallest receive buffer, so each body piece is at most 1024 bytes.
: CURL-TEST:SMALL-PIECES ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-BUFFER-SIZE 1024 SET-NUM-RAW CODE>STATUS ;


\ The next bytes of the handle's body in parts, as libcurl's read of room bytes
\ gets them; and the next read from the body's start again.
: CURL-TEST:READ-PARTS ( CURL:handle ^u8 n -- n )
   {: subject:CURL:handle dst:^ room:n :}
   dst room subject HANDLE-CELL STATE-GET TEXTS-READ ;

: CURL-TEST:REWIND-PARTS ( CURL:handle -- )
   {: subject:CURL:handle :}
   0 subject HANDLE-CELL STATE-GET TEXTS-FROM ;


$2600 constant SLOW-RATE                  \ bytes a second
TYPED-VARIABLE PIECE-HOOK [ -- ]

\ macOS's TRANSFER-SINK clears the cap at each start, so there it is set again
\ as the request goes out.
: SLOW-PREREQ ( n n n n n -- n )
   2drop 2drop {: easy:n :}
   easy REQUEST-START
   easy OPT-MAX-RECV SLOW-RATE SETOPT-NUM ;

: HOOKED-PIECE ( ^u8 n n n -- n ) PIECE-HOOK @ execute PIECE-BODY ;

\ Until FULL-SPEED, libcurl takes SLOW-RATE bytes of the handle's body a second,
\ and the hook runs on the transfer's task before each piece. On Linux and
\ Windows TRANSFER-SINK keeps the cap until CLEANUP, so it is set before the
\ transfer: set once the transfer has started, libcurl holds the first bytes
\ about a second although the server sent them at once.
: CURL-TEST:SLOW-SPEED ( CURL:handle [ -- ] -- CURL:status )
   PIECE-HOOK ! {: subject:CURL:handle :}
   ['] HOOKED-PIECE PIECE-WRITE-BODY !
   HB-TARGET-MACOS? if
      ['] SLOW-PREREQ PREREQ-BODY !
      CURL-STATUS:OK exit
   then
   subject OPT-MAX-RECV SLOW-RATE SET-NUM-RAW CODE>STATUS ;

: CURL-TEST:FULL-SPEED ( -- )
   ['] PIECE-BODY PIECE-WRITE-BODY !
   ['] PREREQ-SEEN PREREQ-BODY ! ;

\ Until FULL-SPEED, the hook runs on the transfer's task before each piece of
\ a body libcurl takes at its own speed.
: CURL-TEST:ON-PIECE ( [ -- ] -- )
   PIECE-HOOK !
   ['] HOOKED-PIECE PIECE-WRITE-BODY ! ;


\ Takes the HTTPS limit off an HTTPS-DIRECT! or PUBLIC-ONLY! handle; the
\ address check, if any, stays.
: CURL-TEST:HTTP-ADMIT ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-PROTOCOLS PROTO-WEB SET-NUM-RAW CODE>STATUS ;


\ Takes the address check and the HTTPS limit off a PUBLIC-ONLY! handle, so
\ it reaches the plain HTTP server on loopback with the rest still set.
: CURL-TEST:LOOPBACK-ADMIT ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-OPEN-SOCKET 0 SET-NUM-RAW
   [: subject OPT-PROTOCOLS PROTO-WEB SET-NUM-RAW ;] OK-THEN
   CODE>STATUS ;


\ Pinned class (Linux, Windows; curl.f's header says why): the rejection
\ count and the version check, which the system class has not.
HB-TARGET-MACOS? 0= [if]
variable V6-REJECTS                       \ the IPv6 addresses V6-REJECTED rejected

\ An IPv6 address is rejected as the check rejects one that is not public;
\ any other opens as SOCKET-MAKE opens it.
: V6-REJECTED ( n n ^u8 -- n ) {: easy:n purpose:n at :}
   at LE:U32@ OS-SOCKET:AF-INET6 = if
      1 V6-REJECTS +!
      easy CONNECTS-NOW 1+ easy STATE-GET STATE-REJECTED! -1 exit
   then
   easy purpose at SOCKET-MAKE ;

\ Until CHECK-RESTORE, every handle's opener rejects each IPv6 address as the
\ check does one that is not public, so localhost's ::1 is rejected and its
\ 127.0.0.1 connects.
: CURL-TEST:REJECT-V6 ( -- ) 0 V6-REJECTS ! ['] V6-REJECTED OPEN-SOCKET-BODY ! ;
: CURL-TEST:CHECK-RESTORE ( -- ) ['] SOCKET-MAKE OPEN-SOCKET-BODY ! ;
: CURL-TEST:V6-REJECTS ( -- n ) V6-REJECTS @ ;


: CURL-TEST:PINNED ( -- n ) PINNED ;

\ The version check of the opened libcurl's own record against pin.
: CURL-TEST:CHECK-AGAINST ( n -- ) GLOBAL-READY drop LIBCURL-CHECK ;
[then]


$800 constant PROTO-TFTP                  \ CURLPROTO_TFTP

\ TFTP alone, whose transfer libcurl makes over a UDP socket.
: CURL-TEST:TFTP-ADMIT ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-PROTOCOLS PROTO-TFTP SET-NUM-RAW CODE>STATUS ;


OPT-OBJECT 97 + constant OPT-CA-DIR       \ CURLOPT_CAPATH

\ No directory of CAs, as on a host whose libcurl reads a bundle alone.
: CURL-TEST:NO-CA-DIR ( CURL:handle -- CURL:status )
   {: subject:CURL:handle :}
   subject OPT-CA-DIR 0 SET-NUM-RAW CODE>STATUS ;


OPT-OBJECT 211 + constant OPT-DNS-SERVERS \ CURLOPT_DNS_SERVERS

\ The name server, host:port, a handle of a libcurl with c-ares asks.
: CURL-TEST:DNS-SERVER! ( CURL:handle str -- CURL:status )
   OPT-DNS-SERVERS swap SET-TEXT ;


\ The loop's end, run off the loop task. Safe only while every transfer has
\ ended: FAIL-ALL sets STOP-FLAG so the loop task exits; LOOP-LOCKED is read
\ only by callbacks on the loop task, and an ended stream is already out of the
\ multi handle, so none runs.
: CURL-TEST:FAIL-ALL ( -- ) FAIL-ALL ;

;package

package CURL-TEST

private
EXPORT CURL:BORROW-PARTS!

CAST: BLEN>N ( NUMBER:byte-len -- n )
CAST: N>BLEN ( n -- NUMBER:byte-len )

$100015 constant INFO-PRIVATE
$50002C constant INFO-SOCKET            \ CURLINFO_ACTIVESOCKET


$7F000001 constant LOOPBACK
$80 constant BACKLOG                    \ the concurrent case connects MANY-N times at once
$2000 constant BODY-CAP                 \ a fetch's limit, and the room BODY holds
$1000 constant REQ-CAP
$1000 constant RES-CAP
$20 constant NUM-CAP
8 constant DRAIN-TRIES                  \ reads that finish a connection the peer is closing
10 constant PAUSED-MS                   \ the limit a paused stream has outlasted
100 constant STALL-MS                   \ well under the stall path's forever
200 constant LATE-MS                    \ how long the late path holds its answer
$FE constant FILL-BYTE                  \ the sentinel NEXT must not write past a chunk
$300 constant DRIBBLE-U                 \ the dribble body, served whole but slowly
$3003 constant STREAM-U                \ forces several vector growths and short reads
$7F constant STREAM-CAP                 \ much shorter than the response
$40 constant DRIBBLE-STEP               \ bytes per timed write
100 constant DRIBBLE-GAP-MS
100 constant PIECE-GAP-MS               \ between /stream's first piece and its rest
DRIBBLE-GAP-MS 3 * constant CEILING-MS  \ several gaps in: a per-read limit never fires, a ceiling does
$61 constant DRIBBLE-BYTE               \ the body's filler, never the sentinel
8 constant TRICKLE-STEP                 \ the dribble's body in 96 short writes
2 constant TRICKLE-GAP-MS
1 constant LOW-RATE                     \ bytes a second, far under /stream-two's
1 constant LOW-SECONDS                  \ the shortest window libcurl measures
\ /stream-two's body: 2.5 s at SLOW-SPEED. A wrong rate ends it only after 2 s,
\ since libcurl first measures a rate, then times LOW-SECONDS under it.
STREAM-U 2 * constant TWO-U
\ One past the longest window LOW-SPEED! takes.
CURL:MAX-TIMEOUT 1000 / 1+ constant OVER-LONG
$4000001 constant HUGE-BODY-U           \ one past 64 MiB: a request body has no fixed cap
$200000 constant WAIT-BODY-U            \ 2 MiB: past 1 MiB libcurl asks for 100-continue
$4001000 constant HUGE-U                \ a page past 64 MiB: a reply has no fixed cap
$400000 constant BOUNDED-U              \ 4 MiB of it: four stream holds
$4000 constant PIECE-MOST               \ CURL_MAX_WRITE_SIZE, the most one piece holds
\ Past the 64 KiB the cut peer lets out unread, so libcurl 8.24 is still
\ sending the head when the peer resets it; under 128 KiB, as libcurl 8.5.0
\ (fixed later) sends a bodiless head's first piece and one 64 KiB buffer only.
$18000 constant CUT-U
251 constant HUGE-PERIOD                \ a prime period, so a shifted copy cannot match

create ROOT-BUF PATH-CAP allot
create FILE-BUF PATH-CAP allot
create JAR-BUF PATH-CAP allot
create ABSENT-BUF PATH-CAP allot        \ a Unix socket path nothing listens on
create BODY-BUF BODY-CAP allot          \ the second stream's bytes
create REQ-BUF REQ-CAP allot
create PLAIN-BUF REQ-CAP allot          \ the plain peer's, apart from the server task's
create RES-BUF RES-CAP allot
create JAR-TEXT-BUF RES-CAP allot
create NUM-BUF NUM-CAP allot
create DRIBBLE-BUF DRIBBLE-U allot
create STREAM-BUF STREAM-U allot
create STREAM-GOT STREAM-U allot
create STREAM-CHUNK STREAM-CAP allot
create STREAM-CHUNK-TWO STREAM-CAP allot
create RETRY-POLLS 16 allot             \ two pollfds: pooled socket and listener
create CAPTURE-BUF PATH-CAP allot       \ the path the rejected start's stderr goes to
create BORROWED-BUF 3 allot             \ FORM$'s length
TYPED-VARIABLE TEXTS-VEC ^VEC:vector<str>   \ BORROW-PARTS!'s texts
TYPED-VARIABLE CODED-VEC ^VEC:vector<bool>  \ ... and which are sent as base64
$40 constant PARTS-CAP
create PARTS-BUF PARTS-CAP allot        \ CODED-BODY$ as short reads give it
create ADDR-BUF 16 allot                \ an address's bytes, network order
$40 constant SOFT-LIMIT                 \ the descriptor limit the starved start sets
0 constant F-DUPFD                      \ the same number on Linux and macOS
1 constant F-GETFD                      \ answers FD_CLOEXEC, 1 on Linux and macOS, when set
SOFT-LIMIT TYPED-BUFFER FILLER n
variable FILLED                         \ FILLER's descriptors still open
variable SAVED-LIMIT                    \ the soft limit the run started with

: TEST-ALIGN8 ( -- )
   here FFI:>CELL 7 and 8 swap - 7 and allot ;

TEST-ALIGN8
\ CURLINFO_ACTIVESOCKET's curl_socket_t: a 64-bit SOCKET on Windows, a C
\ int elsewhere.
create SOCKET-CELL 8 allot
create OPTION-VAL 8 allot               \ getsockopt's int
create OPTION-LEN 8 allot               \ and its socklen_t
variable ROOT-U
variable FILE-U
variable JAR-U
variable REQ-U                          \ bytes read from the current request
variable HEAD-U                         \ bytes of its head, past the blank line
variable RES-U
variable NUM-N
variable SEND-COOKIE
variable SERVER-LISTENER
variable SERVER-PORT
variable SERVER-READY
variable SERVER-STOP
variable SERVER-DONE
variable SERVER-BAD
variable SERVER-ERRNO
variable SERVER-HITS
variable RETRY-POST-HITS
\ What the server read of /resent's last two POST bodies: length and sum.
variable RESENT-LEN
variable RESENT-SUM
variable FIRST-LEN
variable FIRST-SUM
variable RESET-NEXT                     \ how the resend's connection ends, 0 before
variable PROXY-CHALLENGES               \ 407s the credential cases' proxy sent
variable SILENT-LISTENER
variable SILENT-PORT
\ A UDP peer that hears, and answers only through TFTP-ANSWER.
variable QUIET-SOCKET
variable QUIET-PORT
create QUIET-FROM 16 allot              \ the sockaddr_in its last datagram came from
create QUIET-FROM-LEN 8 allot           \ and its socklen_t
variable CLOSED-LISTENER                \ opened only to learn a free port, then closed
variable CLOSED-PORT
variable PLAIN-LISTENER                 \ the one-shot peer that answers TLS with plain HTTP
variable PLAIN-PORT
variable GREETING-U                     \ the socks5 peer's greeting bytes, in PLAIN-BUF
variable DRIBBLE-ENDS                   \ dribbles served to the end or cut by the client
variable STREAM-ACK                     \ the peer may finish only after NEXT delivered
variable STREAM-DONE                    \ a /stream peer's last write is sent
variable STREAM-READ
variable LIMIT-SET                      \ the pause hook set the stream's limit
TYPED-VARIABLE SLOW-HANDLE CURL:handle
TYPED-VARIABLE SLOW-LIMIT [ CURL:handle -- CURL:status ]
variable TWO-TOOK                       \ CASE-STREAM-TWO's pass took an answer
variable H2-PAIR                        \ the next HTTP/2 peer answers two streams
variable H2-SEEN                        \ the paired peer read its first stream
variable H2-PAIRED                      \ ... and its second, on the same connection
2 TYPED-BUFFER TWO-READ n               \ body bytes each stream delivered
2 TYPED-BUFFER TWO-END n                \ 1 once that stream answered its end
variable LAST-STATUS
variable LAST-LEN
variable LAST-CODE
variable LAST-KIND
TYPED-VARIABLE HEADER-HANDLE CURL:handle
TYPED-VARIABLE GATE-HANDLE CURL:handle
variable GATE-CALLS                     \ the test gate's calls
variable GATE-STATUS                    \ the status it was last given
variable GATE-PASS                      \ what it answers, 0 to refuse
TYPED-VARIABLE HUGE-SENT nullable<u8> SCRATCH-ONLY  \ the huge body the server writes
TYPED-VARIABLE BODY-VEC ^VEC:vector<u8> \ the vector a fetch appends to
TYPED-VARIABLE HEADER-VEC ^VEC:vector<u8>

0 constant KIND-RESPONSE
1 constant KIND-TRUNCATED
2 constant KIND-FAILED

TASK:MIN-STACK TASK:TASK SERVER-TASK
TASK:MIN-STACK TASK:TASK PLAIN-TASK
TASK:MIN-STACK TASK:TASK GATE-TASK      \ the plain peer again, for PUBLIC-ONLY!


: ROOT$ ( -- str )       ROOT-BUF ROOT-U @ >str ;
: FILE$ ( -- str )       FILE-BUF FILE-U @ >str ;
: JAR$ ( -- str )        JAR-BUF JAR-U @ >str ;
: HELLO$ ( -- str )      S\" hello\n" ;
: PROXY-BODY$ ( -- str ) S\" proxy\n" ;
\ The proxy's CONNECT targets: one answered 407, one 502, one closed unanswered.
: TUNNEL-AUTH$ ( -- str )   s" auth.invalid:443" ;
: TUNNEL-GATEWAY$ ( -- str ) s" gateway.invalid:443" ;
: TUNNEL-CLOSED$ ( -- str ) s" closed.invalid:443" ;
\ The credential cases' CONNECT targets: one answered 407 Basic until a CONNECT
\ carries credentials, which is closed unanswered, one whose 407 is cut.
: TUNNEL-LOST$ ( -- str )   s" lost.invalid:443" ;
: TUNNEL-CUT$ ( -- str )    s" cut.invalid:443" ;
\ The credential cases' URLs: the proxy answers the first 200, the second 407
\ until a request carries credentials.
: PROXY-OPEN-URL$ ( -- str )      s" http://origin.invalid/open" ;
: PROXY-CHALLENGE-URL$ ( -- str ) s" http://origin.invalid/challenge" ;
: DECODED$ ( -- str )    S\" hello, decoded\n" ;
: UNCODED$ ( -- str )    S\" hello, plain\n" ;
\ DECODED$ as python3's gzip.compress(..., mtime=0) makes it.
: GZIPPED$ ( -- str )
   S\" \x1F\x8B\x08\x00\x00\x00\x00\x00\x02\x03\xCB\x48\xCD\xC9\xC9\xD7\x51\x48\x49\x4D\xCE\x4F\x49\x4D\xE1\x02\x00\xA1\x54\x86\xFC\x0F\x00\x00\x00" ;
: COOKIE-PAIR$ ( -- str ) s" probe=value1" ;
: NO-COOKIE$ ( -- str )  s" none" ;
: PATH-HELLO$ ( -- str ) s" /hello.txt" ;
: PATH-COOKIE$ ( -- str ) s" /cookie" ;
: PATH-STALL$ ( -- str ) s" /stall" ;
: PATH-LATE$ ( -- str ) s" /late" ;
: PATH-DRIBBLE$ ( -- str ) s" /dribble" ;
: PATH-TRICKLE$ ( -- str ) s" /trickle" ;
: PATH-HELD$ ( -- str ) s" /held" ;
: PATH-STREAM$ ( -- str ) s" /stream" ;
: PATH-STREAM-SHORT$ ( -- str ) s" /stream-short" ;
: PATH-STREAM-PAST$ ( -- str ) s" /stream-past" ;
: PATH-STREAM-TWO$ ( -- str ) s" /stream-two" ;
: PATH-HEADERS$ ( -- str ) s" /headers" ;
: PATH-HEADERS-B$ ( -- str ) s" /headers-b" ;
: PATH-RETRY-NOW$ ( -- str ) s" /retry-now" ;
: PATH-REDIRECT$ ( -- str ) s" /redirect" ;
: PATH-INTERIM$ ( -- str ) s" /interim" ;
: PATH-GATE-HELD$ ( -- str ) s" /gate-held" ;
: PATH-RETRY$ ( -- str ) s" /retry" ;
: PATH-ECHO$ ( -- str ) s" /echo" ;
: PATH-COUNT$ ( -- str ) s" /count" ;
: PATH-FOUND$ ( -- str ) s" /found" ;
: PATH-SEE-OTHER$ ( -- str ) s" /see-other" ;
: PATH-RESENT$ ( -- str ) s" /resent" ;
: PATH-TEMPORARY$ ( -- str ) s" /temporary" ;
: PATH-HUGE$ ( -- str ) s" /huge" ;
: PATH-BOUNDED$ ( -- str ) s" /bounded" ;
: PATH-CHUNKED$ ( -- str ) s" /chunked" ;
: PATH-BODIED-REDIRECT$ ( -- str ) s" /bodied-redirect" ;
: PATH-CUT-HEAD$ ( -- str ) s" /cut-head" ;
: PATH-CR-END$ ( -- str ) s" /cr-end" ;
: PATH-RESET$ ( -- str ) s" /reset" ;
: PATH-RESET-CLOSED$ ( -- str ) s" /reset-closed" ;
: PATH-FOLD-BLANK$ ( -- str ) s" /fold-blank" ;
: PATH-HINT-CUT$ ( -- str ) s" /hint-cut" ;
: PATH-BAD-CHUNK$ ( -- str ) s" /bad-chunk" ;
: PATH-CODED$ ( -- str ) s" /coded" ;
: PATH-EMPTY$ ( -- str ) s" /empty" ;
: PATH-MOVED-EMPTY$ ( -- str ) s" /moved-empty" ;
: PATH-CHAIN-A$ ( -- str ) s" /chain-a" ;
: PATH-CHAIN-B$ ( -- str ) s" /chain-b" ;
: PATH-SCOPED$ ( -- str ) s" /scoped/set" ;
: PATH-SCOPED-MOVED$ ( -- str ) s" /scoped/moved" ;
: PATH-INTO-SCOPED$ ( -- str ) s" /into-scoped" ;
: PATH-SCOPED-PRIME$ ( -- str ) s" /scoped/prime" ;
: PATH-SCOPED-CUT$ ( -- str ) s" /scoped/cut" ;
: PATH-TO-V6$ ( -- str ) s" /to-v6" ;
\ Read only between HUGE-ALLOC's store and HUGE-RELEASE.
: SENT-BYTES ( -- ^u8 )
   HUGE-SENT @ MATCH nullable
      none OF
         s" curl-test.f: the huge body was read while none was made"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH ;
: FORM$ ( -- str ) s" a=1" ;
: JSON$ ( -- str ) s" {}" ;
: HEADERS$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nCache-Control: max-age=60\r\nExpires: Wed, 21 Oct 2030 07:28:00 GMT\r\nAge: 7\r\nRetry-After: 9\r\nX-Duplicate: first\r\nX-Duplicate: second\r\nX-Fold: a\r\n b\r\n\tc\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" ;
\ HEADERS$ as the capture holds it, its obs-fold unfolded.
: UNFOLDED$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nCache-Control: max-age=60\r\nExpires: Wed, 21 Oct 2030 07:28:00 GMT\r\nAge: 7\r\nRetry-After: 9\r\nX-Duplicate: first\r\nX-Duplicate: second\r\nX-Fold: a b c\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" ;
: FOLD-BLANK$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nX-Fold: a  \r\n \r\n\t b\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" ;
: FOLD-JOINED$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nX-Fold: a b\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" ;
: HEADERS-B$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nX-Generation: two\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" ;
: RETRY-NOW$ ( -- str )
   S\" HTTP/1.0 200 OK\r\nretry-after: 0\r\nContent-Length: 3\r\nConnection: close\r\n\r\n" ;
: CR-END$ ( -- str )
   S\" HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\rX\r\n" ;
: CR-BODY$ ( -- str ) s" abc" ;
\ A 503 whose promised body never comes.
: GATE-HELD$ ( -- str )
   S\" HTTP/1.1 503 Service Unavailable\r\nContent-Length: 100\r\nRetry-After: 5\r\n\r\n" ;
: INTERIM-FINAL$ ( -- str )
   S\" HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nTrailer: Cache-Control\r\nConnection: close\r\n\r\n" ;
: BAD-CHUNK-HEAD$ ( -- str )
   S\" HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" ;
: DRIBBLE$ ( -- str ) DRIBBLE-BUF DRIBBLE-U >str ;


: DRIBBLE-FILL ( -- )
   DRIBBLE-U 0 do DRIBBLE-BYTE DRIBBLE-BUF i + c! loop ;


: STREAM-FILL ( -- )
   0 STREAM-BUF c!
   $E2 STREAM-BUF 1+ c!
   $82 STREAM-BUF 2 + c!
   $AC STREAM-BUF 3 + c!
   STREAM-U 4 do $78 STREAM-BUF i + c! loop ;


\ Header names are matched without case because HTTP does not fix it; the path
\ and the method are matched exactly because HTTP does.
: REQ-AT? ( str n -- bool ) {: needle:str at:n :}
   at needle STR:LEN + HEAD-U @ > if false exit then
   REQ-BUF at + needle STR:LEN >str needle STR:= ;


: REQ-AT-CI? ( str n -- bool ) {: needle:str at:n :}
   at needle STR:LEN + HEAD-U @ > if false exit then
   REQ-BUF at + needle STR:LEN >str needle STR:=CI ;


: REQ-HAS? ( str -- bool ) {: needle:str :}
   HEAD-U @ 0 ?do needle i REQ-AT? if true unloop exit then loop
   false ;


: REQ-HAS-CI? ( str -- bool ) {: needle:str :}
   HEAD-U @ 0 ?do needle i REQ-AT-CI? if true unloop exit then loop
   false ;


: BLANK-LINE$ ( -- str )
   S\" \r\n\r\n" ;


\ Index just past the blank line that ends the head, or zero while it is absent.
: HEAD-SCAN ( -- n )
   BLANK-LINE$ {: mark:str :}
   REQ-U @ {: u:n :}
   u mark STR:LEN < if 0 exit then
   u mark STR:LEN - 1+ 0 ?do
      REQ-BUF i + mark STR:LEN >str mark STR:=
      if i mark STR:LEN + unloop exit then
   loop 0 ;


: DELIM? ( n -- bool ) {: c:n :}
   c $20 = if true exit then
   c $0D = if true exit then
   c $0A = if true exit then
   false ;


: TOKEN-END ( n -- n ) {: at:n :}
   at begin dup HEAD-U @ < while
      dup REQ-BUF + c@ DELIM? if exit then
      1+
   repeat ;


: METHOD$ ( -- str )
   REQ-BUF 0 TOKEN-END >str ;


: PATH$ ( -- str )
   0 TOKEN-END 1+ {: at:n :}
   REQ-BUF at + at TOKEN-END at - >str ;


: METHOD-IS? ( str -- bool ) {: want:str :}
   METHOD$ want STR:= ;


: PATH-IS? ( str -- bool ) {: want:str :}
   PATH$ want STR:= ;


: RES-RESET ( -- )
   0 RES-U ! ;


: RES-C+ ( n -- ) {: c:n :}
   RES-U @ RES-CAP >= if E-STR-CAPACITY throw then
   c >U8 RES-BUF RES-U @ + c!
   RES-U @ 1+ RES-U ! ;


: RES+ ( str -- ) {: text:str :}
   RES-U @ text STR:LEN + RES-CAP > if E-STR-CAPACITY throw then
   text STR:DATA RES-BUF RES-U @ + text STR:LEN BYTE-COPY
   RES-U @ text STR:LEN + RES-U ! ;


: CRLF+ ( -- )
   $0D RES-C+ $0A RES-C+ ;


: NUM-BUILD ( n -- ) {: value:n :}    \ least significant digit first
   0 NUM-N !
   value begin dup 0 > while
      dup 10 mod $30 + >U8 NUM-BUF NUM-N @ + c!
      NUM-N @ 1+ NUM-N !
      10 /
   repeat drop ;


: RES-NUM ( n -- ) {: value:n :}
   value 0= if $30 RES-C+ exit then
   value NUM-BUILD
   NUM-N @ 0 ?do NUM-BUF NUM-N @ 1- i - + c@ RES-C+ loop ;


: STATUS-LINE ( str -- ) {: text:str :}
   s" HTTP/1.0 " RES+ text RES+ CRLF+ ;


: COOKIE-HEADER ( -- )
   SEND-COOKIE @ 0= if exit then
   s" Set-Cookie: " RES+ COOKIE-PAIR$ RES+ s" ; path=/" RES+ CRLF+ ;


\ Content-Length plus the close makes the body length unambiguous to the client
\ either way, which is what the exact-bytes assertions rest on.
: RESPOND ( str str -- ) {: text:str body:str :}
   RES-RESET
   text STATUS-LINE
   s" Content-Type: text/plain" RES+ CRLF+
   s" Content-Length: " RES+ body STR:LEN RES-NUM CRLF+
   COOKIE-HEADER
   s" Connection: close" RES+ CRLF+ CRLF+
   body RES+ ;


: RESPOND-EMPTY ( str -- ) {: text:str :}
   RES-RESET
   text STATUS-LINE
   s" Connection: close" RES+ CRLF+ CRLF+ ;


: SERVER-FAILED ( TCP4:errno -- )
   TCP4:ERRNO>N SERVER-ERRNO !
   1 SERVER-BAD +! ;


: SERVER-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF SERVER-FAILED ENDOF
   ;MATCH ;


\ Shutting down or closing a connection whose peer has already gone answers its
\ own errno; that is the peer's departure, not a fault of this server.
: PEER-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: LISTENER@ ( -- TCP4:listener )
   SERVER-LISTENER @ TCP4:>LISTENER ;


: REQ-CHUNK ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn REQ-BUF REQ-U @ + REQ-CAP REQ-U @ - TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N REQ-U @ + REQ-U ! true ENDOF
      closed OF drop false ENDOF
      failed OF SERVER-FAILED false ENDOF
   ;MATCH ;


: REQ-READ ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   0 REQ-U ! 0 HEAD-U !
   begin
      HEAD-SCAN dup 0 > if HEAD-U ! true exit then drop
      REQ-U @ REQ-CAP >= if false exit then
      conn REQ-CHUNK 0= if false exit then
   again ;


: BODY-READ ( TCP4:connection n -- bool ) {: conn:TCP4:connection want:n :}
   HEAD-U @ want + REQ-CAP > if false exit then
   REQ-U @ HEAD-U @ want + < if
      conn REQ-BUF REQ-U @ + HEAD-U @ want + REQ-U @ - TCP4:TRANSFER-BYTES TCP4:READ-EXACT
      MATCH TCP4:read-result
         data OF BLEN>N REQ-U @ + REQ-U ! ENDOF
         closed OF drop false exit ENDOF
         failed OF drop false exit ENDOF
      ;MATCH
   then
   true ;


\ The peer consumes the complete small POST body before it closes an already
\ reused connection without sending a response. A missing byte would turn the
\ close into a different failure, so check the exact payload before counting it.
: RETRY-BODY? ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   s" POST" METHOD-IS? 0= if false exit then
   PATH-RETRY$ PATH-IS? 0= if false exit then
   s" Content-Length: 3" REQ-HAS-CI? 0= if false exit then
   conn FORM$ STR:LEN BODY-READ 0= if false exit then
   REQ-BUF HEAD-U @ + FORM$ STR:LEN >str FORM$ STR:= ;


: RETRY-COUNT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn RETRY-BODY? if
      1 RETRY-POST-HITS atomic-add drop
   else
      1 SERVER-BAD +!
   then ;


: DRAIN-STEP ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn REQ-BUF REQ-CAP TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF drop true ENDOF
      closed OF drop false ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ Whatever the client already sent is read off before the descriptor goes, so
\ the close is a FIN and never a reset that would lose the response.
: DRAIN ( TCP4:connection -- ) {: conn:TCP4:connection :}
   DRAIN-TRIES 0 do conn DRAIN-STEP 0= if unloop exit then loop ;


: SEND-RESPONSE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


\ The client is answered nothing at all and the connection is held until the
\ client itself gives up: a cancel, a halt or a stall test is what ends it.
: SERVE-STALL ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


\ The head carries the WHOLE body's length, so nothing about this response is
\ chunked or short: only its bytes are late.
: DRIBBLE-HEAD ( -- )
   RES-RESET
   s" 200 OK" STATUS-LINE
   s" Content-Type: text/plain" RES+ CRLF+
   s" Content-Length: " RES+ DRIBBLE-U RES-NUM CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+ ;


\ A client that already gave up answers this write with its own errno, which is
\ its departure and not a fault of this server.
: DRIBBLE-STEP! ( TCP4:connection n n -- bool ) {: conn:TCP4:connection at:n step:n :}
   conn DRIBBLE-BUF at + step >str TCP4:WRITE
   MATCH TCP4:status
      ok OF true ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ Writes the body's first stop bytes, fewer when the client departs first.
: DRIBBLE-BODY ( TCP4:connection n n n -- )
   {: conn:TCP4:connection step:n gap:n stop:n :}
   0 begin dup stop < while
      gap >MS TASK:SLEEP
      dup conn swap step DRIBBLE-STEP! 0= if drop exit then
      step +
   repeat drop ;


\ DRIBBLE-ENDS moves only after the connection is closed, so once it has, the
\ client can receive nothing more from this dribble.
: SERVE-DRIBBLE ( TCP4:connection n n -- ) {: conn:TCP4:connection step:n gap:n :}
   DRIBBLE-HEAD
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   conn step gap DRIBBLE-U DRIBBLE-BODY
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS
   1 DRIBBLE-ENDS atomic-add drop ;


\ The trickle's last piece waits for the client to depart, so the transfer is
\ in flight until it does; DRIBBLE-ENDS moves after the close.
: SERVE-HELD ( TCP4:connection -- ) {: conn:TCP4:connection :}
   DRIBBLE-HEAD
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   conn TRICKLE-STEP TRICKLE-GAP-MS DRIBBLE-U TRICKLE-STEP - DRIBBLE-BODY
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS
   1 DRIBBLE-ENDS atomic-add drop ;


: STREAM-HEAD-U ( n -- ) {: u:n :}
   RES-RESET
   s" 200 OK" STATUS-LINE
   s" Content-Length: " RES+ u RES-NUM CRLF+
   s" X-Habu-Stream: held" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+ ;

: STREAM-HEAD ( -- ) STREAM-U STREAM-HEAD-U ;


\ Copies of STREAM-BUF that /stream-past sends first, past the stream hold.
CURL-TEST:HOLD STREAM-U / 1+ constant PAST-COPIES


: STREAM-WAIT-ACK ( -- )
   [: STREAM-ACK atomic@ 0 <> ;] TEST-WAIT:POLL ;


\ Every case that opens /stream waits here before it ends: a peer's later
\ STREAM-DONE store would otherwise meet the next case's reset.
: STREAM-SETTLED ( -- )
   [: STREAM-DONE atomic@ 1 = ;] TEST-WAIT:POLL ;


\ The body is n copies of STREAM-BUF, then STREAM-BUF held after its third byte.
: SERVE-STREAM ( TCP4:connection n -- )
   {: conn:TCP4:connection copies:n :}
   copies 1+ STREAM-U * STREAM-HEAD-U
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   copies 0 ?do conn STREAM-BUF STREAM-U >str TCP4:WRITE SERVER-STATUS loop
   conn STREAM-BUF 3 >str TCP4:WRITE SERVER-STATUS
   STREAM-WAIT-ACK
   conn STREAM-BUF 3 + STREAM-U 3 - >str TCP4:WRITE SERVER-STATUS
   1 STREAM-DONE atomic!
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


: SERVE-STREAM-SHORT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   STREAM-HEAD
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   conn STREAM-BUF 3 >str TCP4:WRITE SERVER-STATUS
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


\ The first u bytes of the huge body.
: SERVE-SENT ( TCP4:connection n -- ) {: conn:TCP4:connection u:n :}
   RES-RESET
   s" 200 OK" STATUS-LINE
   s" Content-Length: " RES+ u RES-NUM CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   conn SENT-BYTES u >str TCP4:WRITE SERVER-STATUS
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


: SERVE-CHUNKED ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" HTTP/1.1 200 OK" RES+ CRLF+
   s" Transfer-Encoding: chunked" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   s" 6" RES+ CRLF+ HELLO$ RES+ CRLF+
   s" 0" RES+ CRLF+ CRLF+
   conn SEND-RESPONSE ;


\ A status line and then the close, with no blank line ending the block.
: SERVE-CUT-HEAD ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" HTTP/1.1 200 OK" RES+ CRLF+
   conn SEND-RESPONSE ;


\ A complete 103 block and then the close, with no final response at all.
: SERVE-HINT-CUT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   S\" HTTP/1.1 103 Early Hints\r\nLink: </s>\r\n\r\n" RES+
   conn SEND-RESPONSE ;


\ The close before any status line.
: SERVE-EMPTY ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET conn SEND-RESPONSE ;


\ A final block, a three-byte chunk and a chunk size that is not hex, in one
\ write: libcurl reads them in one recv and fails the transfer in that turn.
: SERVE-BAD-CHUNK ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   BAD-CHUNK-HEAD$ RES+
   S\" 3\r\nabc\r\nzz\r\n" RES+
   conn SEND-RESPONSE ;


: SERVE-CR-END ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   CR-END$ RES+ CR-BODY$ RES+
   conn SEND-RESPONSE ;


: SERVE-FOLD-BLANK ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET FOLD-BLANK$ RES+ JSON$ RES+
   conn SEND-RESPONSE ;


: REQ-HOLDS? ( TCP4:connection n -- bool ) {: conn:TCP4:connection want:n :}
   want REQ-CAP > if false exit then
   begin REQ-U @ want < while
      conn REQ-CHUNK 0= if false exit then
   repeat true ;


: REQ-BE@ ( n n -- n ) {: at:n u:n :}
   0 u 0 ?do 8 lshift REQ-BUF at + i + c@ or loop ;


\ The HTTP/2 frame at `at` once REQ-BUF holds it whole: its stream id, type and
\ end. Its 9-byte header: length (3), type, flags, stream id (4, top bit clear).
: H2-FRAME ( TCP4:connection n -- n n n bool ) {: conn:TCP4:connection at:n :}
   conn at 9 + REQ-HOLDS? 0= if 0 0 0 false exit then
   at 3 REQ-BE@ {: len:n :}
   conn at 9 + len + REQ-HOLDS? 0= if 0 0 0 false exit then
   at 5 + 4 REQ-BE@ $7FFFFFFF and
   REQ-BUF at + 3 + c@
   at 9 + len +
   true ;


\ The stream of the first HEADERS frame (type 1) from `at`, and the offset
\ past it.
: H2-HEADERS ( TCP4:connection n -- n n bool ) {: conn:TCP4:connection at:n :}
   at
   begin
      conn swap H2-FRAME 0= if 2drop drop 0 0 false exit then
      swap 1 = if true exit then
      nip
   again ;


\ The request's HEADERS stream and the offset past it. REQ-READ took the
\ preface's first 18 bytes as a head whose method is PRI; its last 6 follow.
: H2-STREAM ( TCP4:connection -- n n bool ) {: conn:TCP4:connection :}
   HEAD-U @ {: at:n :}
   conn at 6 + REQ-HOLDS? 0= if 0 0 false exit then
   REQ-BUF at + 6 >str S\" SM\r\n\r\n" STR:=
   0= if 0 0 false exit then
   conn at 6 + H2-HEADERS ;


: RES-BE+ ( n n -- ) {: value:n u:n :}
   u 0 ?do value u 1- i - 8 * rshift $FF and RES-C+ loop ;


: H2-HEAD+ ( n n n n -- ) {: len:n type:n flags:n stream:n :}
   len 3 RES-BE+ type RES-C+ flags RES-C+ stream 4 RES-BE+ ;


: H2-SETTINGS+ ( -- )
   0 4 0 0 H2-HEAD+                              \ SETTINGS
   0 4 1 0 H2-HEAD+ ;                            \ SETTINGS with ACK


: H2-OK+ ( n -- ) {: stream:n :}
   1 1 4 stream H2-HEAD+ $88 RES-C+ ;             \ HEADERS: :status 200, HPACK index 8

: H2-BODY+ ( n -- ) {: stream:n :}
   HELLO$ STR:LEN 0 1 stream H2-HEAD+ HELLO$ RES+ ;  \ DATA with END_STREAM

: H2-HELLO+ ( n -- ) {: stream:n :}
   stream H2-OK+ stream H2-BODY+ ;

\ GOAWAY, no error, as Connection: close: without it the loop's next transfer
\ reuses this connection, which the server drains and closes unanswered.
: H2-GOAWAY+ ( n -- ) {: last:n :}
   8 7 0 0 H2-HEAD+ last 4 RES-BE+ 0 4 RES-BE+ ;


\ The first reply's headers confirm HTTP/2 to libcurl; its body and end wait
\ for the second stream's request, so both streams are still live together.
: SERVE-H2-PAIR ( TCP4:connection n n -- )
   {: conn:TCP4:connection stream:n end:n :}
   RES-RESET H2-SETTINGS+ stream H2-OK+
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS
   1 H2-SEEN atomic!
   conn end H2-HEADERS 0= if
      2drop 1 SERVER-BAD +! conn TCP4:CLOSE PEER-STATUS exit
   then
   drop {: second:n :}
   1 H2-PAIRED atomic!
   RES-RESET
   stream H2-BODY+ second H2-HELLO+ second H2-GOAWAY+
   conn SEND-RESPONSE ;


\ HELLO$ over cleartext HTTP/2 to a client with prior knowledge, for the HTTP/2
\ limit cases; under H2-PAIR, for two streams on one connection.
: SERVE-H2 ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn H2-STREAM 0= if 2drop conn TCP4:CLOSE PEER-STATUS exit then
   {: stream:n end:n :}
   H2-PAIR atomic@ 0<> if
      0 H2-PAIR atomic!
      conn stream end SERVE-H2-PAIR exit
   then
   RES-RESET H2-SETTINGS+ stream H2-HELLO+ stream H2-GOAWAY+
   conn SEND-RESPONSE ;


: SERVE-HELLO ( TCP4:connection -- ) {: conn:TCP4:connection :}
   s" If-Modified-Since:" REQ-HAS-CI? if
      s" 304 Not Modified" RESPOND-EMPTY
   else
      s" 200 OK" HELLO$ RESPOND
   then
   conn SEND-RESPONSE ;


\ HELLO$ after LATE-MS. A client whose limit ended it closes its side, which
\ ends the wait with no answer, since the serial server holds every later
\ request until this one ends; a write that fails is a departure past the wait,
\ not a fault of this server.
: SERVE-LATE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn LATE-MS >MS TCP4:READABLE-WITHIN?
   MATCH TCP4:ready-result
      ready OF conn TCP4:CLOSE PEER-STATUS exit ENDOF
      idle OF ENDOF
      failed OF SERVER-FAILED conn TCP4:CLOSE PEER-STATUS exit ENDOF
   ;MATCH
   s" 200 OK" HELLO$ RESPOND
   conn RES-BUF RES-U @ >str TCP4:WRITE PEER-STATUS
   conn TCP4:SENDING TCP4:SHUTDOWN PEER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


: COOKIE-SENT? ( -- bool )
   s" Cookie:" REQ-HAS-CI? 0= if false exit then
   COOKIE-PAIR$ REQ-HAS? ;


: COOKIE-BODY$ ( -- str )
   COOKIE-SENT? if COOKIE-PAIR$ exit then
   NO-COOKIE$ ;


: SERVE-COOKIE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   1 SEND-COOKIE !
   s" 200 OK" COOKIE-BODY$ RESPOND
   0 SEND-COOKIE !
   conn SEND-RESPONSE ;


: SERVE-SCOPED ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" 200 OK" STATUS-LINE
   s" Set-Cookie: " RES+ COOKIE-PAIR$ RES+ s" ; path=/scoped" RES+ CRLF+
   s" Set-Cookie: scoped=value2; path=/scoped" RES+ CRLF+
   s" Content-Length: 0" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   conn SEND-RESPONSE ;


: SERVE-MISSING ( TCP4:connection -- ) {: conn:TCP4:connection :}
   s" 404 Not Found" s" not found" RESPOND
   conn SEND-RESPONSE ;


: SERVE-HEADERS ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET HEADERS$ RES+ JSON$ RES+
   conn SEND-RESPONSE ;


: SERVE-HEADERS-B ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET HEADERS-B$ RES+ JSON$ RES+
   conn SEND-RESPONSE ;


: SERVE-RETRY-NOW ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET RETRY-NOW$ RES+ JSON$ RES+
   conn SEND-RESPONSE ;


: REDIRECT-RESPONSE ( -- )
   RES-RESET
   S\" HTTP/1.0 302 Found\r\nLocation: /headers\r\nCache-Control: no-store\r\nExpires: Thu, 01 Jan 1970 00:00:00 GMT\r\nX-Oversized: " RES+
   600 0 do $78 RES-C+ loop
   CRLF+
   s" Content-Length: 0" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+ ;


: SERVE-REDIRECT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   REDIRECT-RESPONSE conn SEND-RESPONSE ;


: SERVE-MOVED-TO ( TCP4:connection str str -- )
   {: conn:TCP4:connection text:str path:str :}
   RES-RESET
   text STATUS-LINE
   s" Location: " RES+ path RES+ CRLF+
   s" Content-Length: 0" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   conn SEND-RESPONSE ;


: SERVE-MOVED ( TCP4:connection str -- ) PATH-ECHO$ SERVE-MOVED-TO ;


\ A redirect to this server's port at ::1, where nothing listens.
: SERVE-TO-V6 ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" 302 Found" STATUS-LINE
   s" Location: http://[::1]:" RES+ SERVER-PORT @ RES-NUM s" /" RES+ CRLF+
   s" Content-Length: 0" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   conn SEND-RESPONSE ;


\ A redirect whose own body is longer than the limit its final answer fills.
: SERVE-BODIED-REDIRECT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" 302 Found" STATUS-LINE
   s" Location: " RES+ PATH-HELLO$ RES+ CRLF+
   s" Content-Length: 7" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   s" moved!!" RES+
   conn SEND-RESPONSE ;


: SERVE-ECHO ( TCP4:connection -- ) {: conn:TCP4:connection :}
   s" Content-Length: 3" REQ-HAS-CI? if
      conn FORM$ STR:LEN BODY-READ 0= if 1 SERVER-BAD +! then
   then
   1 SEND-COOKIE !
   s" 200 OK" REQ-BUF REQ-U @ >str RESPOND
   0 SEND-COOKIE !
   conn SEND-RESPONSE ;


: LENGTH-AT ( n -- n ) {: at:n :}
   REQ-BUF at + at TOKEN-END at - >str STR:>NUMBER?
   MATCH option
      some OF ENDOF
      none OF 1 SERVER-BAD +! 0 ENDOF
   ;MATCH ;


: DECLARED-LENGTH ( -- n )
   s" Content-Length: " {: name:str :}
   HEAD-U @ 0 ?do
      name i REQ-AT-CI? if i name STR:LEN + LENGTH-AT unloop exit then
   loop
   1 SERVER-BAD +! 0 ;


: SINK-CHUNK ( TCP4:connection n -- n ) {: conn:TCP4:connection most:n :}
   conn REQ-BUF most REQ-CAP min TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N ENDOF
      closed OF drop 0 ENDOF
      failed OF SERVER-FAILED 0 ENDOF
   ;MATCH ;


: BODY-COUNT ( TCP4:connection n -- n ) {: conn:TCP4:connection want:n :}
   REQ-U @ HEAD-U @ - want min
   begin dup want < while
      dup want swap - conn swap SINK-CHUNK
      dup 0= if drop exit then
      +
   repeat ;


\ Nothing is kept, so a body of any size fits.
: SERVE-COUNT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn DECLARED-LENGTH BODY-COUNT {: got:n :}
   SB-RESET got FMT:SB-U
   s" 200 OK" SB$ RESPOND
   conn SEND-RESPONSE ;


: SERVE-INTERIM ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   S\" HTTP/1.1 100 Continue\r\nX-Interim: one\r\n\r\nHTTP/1.1 103 Early Hints\r\nCache-Control: no-store\r\nRetry-After: 40\r\n\r\n" RES+
   INTERIM-FINAL$ RES+
   S\" 2\r\n{}\r\n0\r\nCache-Control: private\r\nX-Trailer: excluded\r\n\r\n" RES+
   conn SEND-RESPONSE ;


\ GATE-HELD$, then the connection is held until the client departs.
: SERVE-GATE-HELD ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn GATE-HELD$ TCP4:WRITE SERVER-STATUS
   conn DRAIN
   conn TCP4:CLOSE PEER-STATUS ;


\ Windows has no core poll: its peer asks each socket in turn.
HB-TARGET-WINDOWS? 0= [if]
\ A pollfd is an int descriptor, short events, then short returned events.
: RETRY-POLL-FD! ( fd ^u8 -- ) {: descriptor:fd slot:^ :}
   descriptor FD>N slot LE:U32!
   1 slot 4 + LE:U16!
   0 slot 6 + LE:U16! ;


\ Answer 1 only when the pooled socket is readable, 0 only when a fresh
\ connection is pending, and -1 on a fixture fault, counted in SERVER-BAD.
: RETRY-NEXT ( TCP4:connection -- n ) {: conn:TCP4:connection :}
   conn TCP4:CONNECTION-FD RETRY-POLLS RETRY-POLL-FD!
   LISTENER@ TCP4:LISTENER-FD RETRY-POLLS 8 + RETRY-POLL-FD!
   begin
      RETRY-POLLS 2 -1 poll
      {: result:n :}
      result 0 > if
         RETRY-POLLS 6 + LE:U16@ 1 and 0 <> if 1 exit then
         RETRY-POLLS 14 + LE:U16@ 1 and 0 <> if 0 exit then
         1 SERVER-BAD +! -1 exit
      then
      result 0 < if
         result negate 4 <> if
            result negate SERVER-ERRNO !
            1 SERVER-BAD +! -1 exit
         then
      then
   again ;
[then]
HB-TARGET-WINDOWS? [if]
\ 1 when ready, 0 when idle, -1 when the wait failed, its errno in SERVER-ERRNO.
: RETRY-READY ( TCP4:ready-result -- n )
   MATCH TCP4:ready-result
      ready OF 1 ENDOF
      idle OF 0 ENDOF
      failed OF TCP4:ERRNO>N SERVER-ERRNO ! -1 ENDOF
   ;MATCH ;

\ One round of RETRY-NEXT, asking the pooled socket and then the listener
\ without waiting: the answer and true once it has one.
: RETRY-ROUND ( TCP4:connection n -- TCP4:connection n bool )
   drop {: conn:TCP4:connection :}
   conn TCP4:READABLE? RETRY-READY {: pooled:n :}
   conn
   pooled 0 > if 1 true exit then
   LISTENER@ TCP4:PENDING? RETRY-READY {: fresh:n :}
   fresh 0 > if 0 true exit then
   pooled 0 < fresh 0 < or if 1 SERVER-BAD +! -1 true exit then
   0 false ;

\ The same answers, asking until one of them is ready.
: RETRY-NEXT ( TCP4:connection -- n )
   0 ['] RETRY-ROUND TEST-WAIT:POLL nip ;
[then]


\ A 200 that leaves the connection open for libcurl to pool.
: SEND-KEPT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   S\" HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok" RES+
   conn RES-BUF RES-U @ >str TCP4:WRITE SERVER-STATUS ;


\ SO_LINGER, on with no wait, makes a close reset the connection: struct
\ linger is two ints, two u_shorts on Windows, the first 1.
HB-TARGET-LINUX? [if] 13 constant SO-LINGER [then]
HB-TARGET-LINUX? 0= [if] $80 constant SO-LINGER [then]
HB-TARGET-WINDOWS? [if] 4 constant LINGER-BYTES [then]
HB-TARGET-WINDOWS? 0= [if] 8 constant LINGER-BYTES [then]
create LINGER-VAL 8 allot               \ the server task's struct linger

: RESET-CLOSE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   1 LINGER-VAL LE:U32!  0 LINGER-VAL 4 + LE:U32!
   conn TCP4:CONNECTION-FD FD>N OS-SOCKET:SOL-SOCKET SO-LINGER
   LINGER-VAL LINGER-BYTES >str OS-SOCKET:OPTION! 0 <> if 1 SERVER-BAD +! then
   conn TCP4:CLOSE PEER-STATUS ;


1 constant RESEND-RESET                 \ /reset resets the resend's connection
2 constant RESEND-CLOSE                 \ /reset-closed closes it unanswered

\ /reset answers its first request and keeps the connection pooled until the
\ next request reaches it, then resets it, and ends the request again on the
\ next connection, libcurl's resend, as resend says.
: SERVE-RESET ( TCP4:connection n -- ) {: conn:TCP4:connection resend:n :}
   RESET-NEXT @ {: pending:n :}
   pending 0<> if
      0 RESET-NEXT !
      pending RESEND-RESET = if conn RESET-CLOSE else conn TCP4:CLOSE PEER-STATUS then
      exit
   then
   conn SEND-KEPT
   conn RETRY-NEXT {: next:n :}
   next 1 = if
      1 SERVER-HITS atomic-add drop
      resend RESET-NEXT !
      conn RESET-CLOSE exit
   then
   conn TCP4:CLOSE PEER-STATUS
   next 0< if 1 SERVER-STOP atomic-add drop then ;


\ Keep the priming connection live until the POST reaches that socket or a
\ new connection reaches the listener. A reused POST is consumed and closed
\ without a response, allowing libcurl's retry; a fresh POST is accepted next.
: SERVE-RETRY-PRIME ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn SEND-KEPT
   conn RETRY-NEXT {: next:n :}
   next 1 = if
      conn REQ-READ if
         1 SERVER-HITS atomic-add drop
         conn RETRY-COUNT
      else
         1 SERVER-BAD +!
      then
   then
   conn TCP4:CLOSE PEER-STATUS
   next 0 < if 1 SERVER-STOP atomic-add drop then ;


: SERVE-RETRY-POST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn RETRY-COUNT
   s" 200 OK" s" ok" RESPOND
   conn SEND-RESPONSE ;


\ A body's sum, which its bytes and their order decide.
: SUM+ ( n str -- n ) {: b:str :}
   b STR:LEN 0 ?do 31 * b STR:DATA i + c@ + loop ;

\ Reads the request's whole declared body, of any size, into RESENT-LEN and
\ RESENT-SUM, the body before it into FIRST-LEN and FIRST-SUM.
: RESENT-BODY ( TCP4:connection -- ) {: conn:TCP4:connection :}
   DECLARED-LENGTH {: want:n :}
   RESENT-LEN @ FIRST-LEN !  RESENT-SUM @ FIRST-SUM !
   REQ-BUF HEAD-U @ + REQ-U @ HEAD-U @ - want min >str {: head:str :}
   0 head SUM+ RESENT-SUM !
   head STR:LEN
   begin dup want < while
      dup want swap - conn swap SINK-CHUNK {: k:n :}
      RESENT-SUM @ REQ-BUF k >str SUM+ RESENT-SUM !
      k 0= if RESENT-LEN ! exit then
      k +
   repeat RESENT-LEN ! ;

\ The first request is answered and its connection kept until the POST comes on
\ it, which is read whole and never answered: libcurl sends it again on a
\ connection of its own.
: SERVE-RESENT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   s" POST" METHOD-IS? if
      conn RESENT-BODY  s" 200 OK" s" ok" RESPOND  conn SEND-RESPONSE exit
   then
   conn SEND-KEPT
   conn RETRY-NEXT {: next:n :}
   next 1 = if conn REQ-READ if conn RESENT-BODY else 1 SERVER-BAD +! then then
   conn TCP4:CLOSE PEER-STATUS
   next 0 < if 1 SERVER-STOP atomic-add drop then ;


\ REQ-BUF keeps only the last bytes of a head longer than it.
: REQ-KEEP-TAIL ( -- )
   REQ-BUF REQ-CAP + 3 - REQ-BUF 3 BYTE-COPY
   3 REQ-U ! ;


\ Whether the rest of a head REQ-READ could not hold came whole.
: LONG-HEAD-READ ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   begin
      HEAD-SCAN 0 > if true exit then
      REQ-U @ REQ-CAP >= if REQ-KEEP-TAIL then
      conn REQ-CHUNK 0= if false exit then
   again ;


\ Whether the head REQ-READ could not hold opens with the cut request's line.
: CUT-RETRY? ( -- bool )
   REQ-U @ HEAD-U !
   s" GET" METHOD-IS? PATH-SCOPED-CUT$ PATH-IS? and ;


: SERVE-RETRIED ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn LONG-HEAD-READ 0= if conn TCP4:CLOSE PEER-STATUS exit then
   s" 200 OK" s" ok" RESPOND
   conn SEND-RESPONSE ;


create RECV-VAL 4 allot                 \ the server task's setsockopt int

\ Before the cut request, so it and SHRINK-SEND's buffer let at most 64 KiB of
\ the cut line out unread, whichever task runs first.
: SHRINK-RECEIVE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   $1000 RECV-VAL LE:U32!
   conn TCP4:CONNECTION-FD FD>N OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-RCVBUF
   RECV-VAL 4 >str OS-SOCKET:OPTION! 0 <> if 1 SERVER-BAD +! then ;


\ The prime's connection stays pooled until the cut request reaches it: one
\ piece of it is read and the rest reset. SERVE-ONE answers libcurl's retry.
: SERVE-CUT-PRIME ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn SHRINK-RECEIVE
   conn SEND-KEPT
   conn RETRY-NEXT {: next:n :}
   next 1 = if 0 REQ-U ! conn REQ-CHUNK drop then
   conn TCP4:CLOSE PEER-STATUS
   next 0< if 1 SERVER-STOP atomic-add drop then ;


: GZIP-ASKED? ( -- bool ) s" Accept-Encoding:" REQ-HAS-CI? ;


\ The plain answer differs from the decoded one, so a body shows which was sent.
: SERVE-CODED ( TCP4:connection -- ) {: conn:TCP4:connection :}
   GZIP-ASKED? if
      RES-RESET
      s" 200 OK" STATUS-LINE
      s" Content-Encoding: gzip" RES+ CRLF+
      s" Content-Length: " RES+ GZIPPED$ STR:LEN RES-NUM CRLF+
      s" Connection: close" RES+ CRLF+ CRLF+
      GZIPPED$ RES+
   else
      s" 200 OK" UNCODED$ RESPOND
   then
   conn SEND-RESPONSE ;


: SERVE-UNIMPLEMENTED ( TCP4:connection -- ) {: conn:TCP4:connection :}
   s" 501 Not Implemented" s" not implemented" RESPOND
   conn SEND-RESPONSE ;


: SEND-CHALLENGE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" 407 Proxy Authentication Required" STATUS-LINE
   s\" Proxy-Authenticate: Basic realm=\"x\"" RES+ CRLF+
   s" Content-Length: 0" RES+ CRLF+
   s" Connection: close" RES+ CRLF+ CRLF+
   conn SEND-RESPONSE ;


\ The proxy credentials the request carried: none, user:secret in Basic, or
\ other.
: PROXY-SEEN$ ( -- str )
   s" Proxy-Authorization:" REQ-HAS-CI? 0= if s" none" exit then
   s" Proxy-Authorization: Basic dXNlcjpzZWNyZXQ=" REQ-HAS? if s" basic" exit then
   s" other" ;


\ The body is PROXY-SEEN$. Under `challenge` a request without credentials is
\ answered 407 and counted.
: SERVE-PROXY-AUTH ( TCP4:connection bool -- )
   {: conn:TCP4:connection challenge:bool :}
   PROXY-SEEN$ {: seen:str :}
   challenge seen s" none" STR:= and if
      1 PROXY-CHALLENGES atomic-add drop
      conn SEND-CHALLENGE exit
   then
   s" 200 OK" seen RESPOND conn SEND-RESPONSE ;


\ A CONNECT without credentials is answered 407 Basic; one with them is closed
\ unanswered.
: SERVE-LOST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   PROXY-SEEN$ s" none" STR:= if conn SEND-CHALLENGE exit then
   conn TCP4:CLOSE PEER-STATUS ;


\ A 407's status line and challenge and then the close, with no blank line
\ ending the block.
: SERVE-CUT-CHALLENGE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES-RESET
   s" HTTP/1.1 407 Proxy Authentication Required" RES+ CRLF+
   s\" Proxy-Authenticate: Basic realm=\"x\"" RES+ CRLF+
   conn SEND-RESPONSE ;


: ROUTE ( TCP4:connection -- )
   {: conn:TCP4:connection :}
   s" PRI" METHOD-IS? if conn SERVE-H2 exit then
   s" CONNECT" METHOD-IS? if
      TUNNEL-AUTH$ PATH-IS? if
         s" 407 Proxy Authentication Required" s" " RESPOND conn SEND-RESPONSE exit
      then
      TUNNEL-GATEWAY$ PATH-IS? if
         s" 502 Bad Gateway" s" " RESPOND conn SEND-RESPONSE exit
      then
      TUNNEL-CLOSED$ PATH-IS? if conn TCP4:CLOSE PEER-STATUS exit then
      TUNNEL-LOST$ PATH-IS? if conn SERVE-LOST exit then
      TUNNEL-CUT$ PATH-IS? if conn SERVE-CUT-CHALLENGE exit then
   then
   PROXY-OPEN-URL$ PATH-IS? if conn false SERVE-PROXY-AUTH exit then
   PROXY-CHALLENGE-URL$ PATH-IS? if conn true SERVE-PROXY-AUTH exit then
   PATH$ s" http://" STR:STARTS-WITH? if
      s" 200 OK" PROXY-BODY$ RESPOND conn SEND-RESPONSE exit
   then
   PATH-RETRY$ PATH-IS? if
      s" POST" METHOD-IS? if conn SERVE-RETRY-POST else conn SERVE-RETRY-PRIME then
      exit
   then
   PATH-RESENT$ PATH-IS? if conn SERVE-RESENT exit then
   PATH-ECHO$ PATH-IS? if conn SERVE-ECHO exit then
   PATH-COUNT$ PATH-IS? if conn SERVE-COUNT exit then
   PATH-FOUND$ PATH-IS? if conn s" 302 Found" SERVE-MOVED exit then
   PATH-SEE-OTHER$ PATH-IS? if conn s" 303 See Other" SERVE-MOVED exit then
   PATH-TEMPORARY$ PATH-IS? if conn s" 307 Temporary Redirect" SERVE-MOVED exit then
   PATH-MOVED-EMPTY$ PATH-IS? if conn s" 302 Found" PATH-EMPTY$ SERVE-MOVED-TO exit then
   PATH-CHAIN-A$ PATH-IS? if conn s" 302 Found" PATH-CHAIN-B$ SERVE-MOVED-TO exit then
   PATH-CHAIN-B$ PATH-IS? if conn s" 302 Found" PATH-HELLO$ SERVE-MOVED-TO exit then
   PATH-SCOPED-MOVED$ PATH-IS? if conn s" 302 Found" PATH-SCOPED$ SERVE-MOVED-TO exit then
   PATH-INTO-SCOPED$ PATH-IS? if conn s" 302 Found" PATH-SCOPED-MOVED$ SERVE-MOVED-TO exit then
   PATH-TO-V6$ PATH-IS? if conn SERVE-TO-V6 exit then
   PATH-SCOPED$ PATH-IS? if conn SERVE-SCOPED exit then
   PATH-SCOPED-PRIME$ PATH-IS? if conn SERVE-CUT-PRIME exit then
   s" POST" METHOD-IS? if conn SERVE-UNIMPLEMENTED exit then
   s" DELETE" METHOD-IS? if conn SERVE-UNIMPLEMENTED exit then
   PATH-STALL$ PATH-IS? if conn SERVE-STALL exit then
   PATH-LATE$ PATH-IS? if conn SERVE-LATE exit then
   PATH-DRIBBLE$ PATH-IS? if conn DRIBBLE-STEP DRIBBLE-GAP-MS SERVE-DRIBBLE exit then
   PATH-TRICKLE$ PATH-IS? if conn TRICKLE-STEP TRICKLE-GAP-MS SERVE-DRIBBLE exit then
   PATH-HELD$ PATH-IS? if conn SERVE-HELD exit then
   PATH-STREAM$ PATH-IS? if conn 0 SERVE-STREAM exit then
   PATH-STREAM-PAST$ PATH-IS? if conn PAST-COPIES SERVE-STREAM exit then
   PATH-STREAM-TWO$ PATH-IS? if conn 1 SERVE-STREAM exit then
   PATH-STREAM-SHORT$ PATH-IS? if conn SERVE-STREAM-SHORT exit then
   PATH-HEADERS$ PATH-IS? if conn SERVE-HEADERS exit then
   PATH-HEADERS-B$ PATH-IS? if conn SERVE-HEADERS-B exit then
   PATH-RETRY-NOW$ PATH-IS? if conn SERVE-RETRY-NOW exit then
   PATH-REDIRECT$ PATH-IS? if conn SERVE-REDIRECT exit then
   PATH-INTERIM$ PATH-IS? if conn SERVE-INTERIM exit then
   PATH-GATE-HELD$ PATH-IS? if conn SERVE-GATE-HELD exit then
   PATH-HUGE$ PATH-IS? if conn HUGE-U SERVE-SENT exit then
   PATH-BOUNDED$ PATH-IS? if conn BOUNDED-U SERVE-SENT exit then
   PATH-CHUNKED$ PATH-IS? if conn SERVE-CHUNKED exit then
   PATH-CUT-HEAD$ PATH-IS? if conn SERVE-CUT-HEAD exit then
   PATH-CR-END$ PATH-IS? if conn SERVE-CR-END exit then
   PATH-RESET$ PATH-IS? if conn RESEND-RESET SERVE-RESET exit then
   PATH-RESET-CLOSED$ PATH-IS? if conn RESEND-CLOSE SERVE-RESET exit then
   PATH-FOLD-BLANK$ PATH-IS? if conn SERVE-FOLD-BLANK exit then
   PATH-HINT-CUT$ PATH-IS? if conn SERVE-HINT-CUT exit then
   PATH-EMPTY$ PATH-IS? if conn SERVE-EMPTY exit then
   PATH-BAD-CHUNK$ PATH-IS? if conn SERVE-BAD-CHUNK exit then
   PATH-BODIED-REDIRECT$ PATH-IS? if conn SERVE-BODIED-REDIRECT exit then
   PATH-HELLO$ PATH-IS? if conn SERVE-HELLO exit then
   PATH-COOKIE$ PATH-IS? if conn SERVE-COOKIE exit then
   PATH-CODED$ PATH-IS? if conn SERVE-CODED exit then
   conn SERVE-MISSING ;


\ The count moves atomically because a case reads it WHILE the server task is
\ serving: the cancel and halt cases wait for their own requests to arrive
\ before ending them. A cut request's retry, whose head REQ-BUF cannot hold,
\ is answered and not counted.
: SERVE-ONE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn REQ-READ if
      1 SERVER-HITS atomic-add drop
      conn ROUTE exit
   then
   CUT-RETRY? if conn SERVE-RETRIED exit then
   conn TCP4:CLOSE PEER-STATUS ;


\ The wakeup connection that ends the accept loop carries no request, so the
\ stop flag is read before anything is parsed.
: SERVE-ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   SERVER-STOP atomic@ 0 <> if conn TCP4:CLOSE PEER-STATUS exit then
   conn SERVE-ONE ;


: SERVE-LOOP ( -- )
   begin
      SERVER-STOP atomic@ 0 <> if exit then
      LISTENER@ TCP4:ACCEPT
      MATCH TCP4:accept-result
         accepted OF SERVE-ACCEPTED ENDOF
         failed OF SERVER-FAILED 1 SERVER-STOP atomic-add drop ENDOF
      ;MATCH
   again ;


: BIND-LOOPBACK ( ^n -- bool ) {: cell:^ :}
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N cell ! true ENDOF
      failed OF SERVER-FAILED false ENDOF
   ;MATCH ;


: PUBLISH-PORT ( ^n ^n -- bool ) {: lcell:^ pcell:^ :}
   lcell @ TCP4:>LISTENER TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N pcell ! TCP4:ADDRESS>N drop true ENDOF
      failed OF SERVER-FAILED false ENDOF
   ;MATCH ;


: LISTEN-LOOPBACK ( ^n ^n -- bool ) {: lcell:^ pcell:^ :}
   lcell BIND-LOOPBACK 0= if false exit then
   lcell @ TCP4:>LISTENER BACKLOG TCP4:LISTEN SERVER-STATUS
   SERVER-BAD @ 0 <> if false exit then
   lcell pcell PUBLISH-PORT ;


: SERVER-START ( -- bool )
   SERVER-LISTENER SERVER-PORT LISTEN-LOOPBACK ;


\ The port is published before readiness is, so a reader that sees ready sees a
\ listening socket and its port together.
: SERVER-WORK ( -- )
   SERVER-START 0= if 1 SERVER-STOP atomic-add drop then
   1 SERVER-READY atomic-add drop
   SERVE-LOOP
   1 SERVER-DONE atomic-add drop ;


: WAKE-SERVER ( -- )
   LOOPBACK TCP4:ADDRESS SERVER-PORT @ TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE PEER-STATUS ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: START-SERVER ( -- )
   ['] SERVER-WORK SERVER-TASK TASK:ACTIVATE
   SERVER-READY 1 SERVER-TASK TEST-WAIT:FOR-CELL ;


: END-SERVER ( -- )
   1 SERVER-STOP atomic-add drop
   WAKE-SERVER
   SERVER-DONE 1 SERVER-TASK TEST-WAIT:FOR-CELL
   SERVER-TASK TASK:KILL
   LISTENER@ TCP4:CLOSE-LISTENER SERVER-STATUS ;


\ A transfer that only its own ceiling can end is sent here, because that
\ ceiling can fire before the request is even sent - the scheduler may hold the
\ client that long - and the counting server must see only requests whose
\ arrival the test guarantees.
: OPEN-SILENT ( -- )
   s" a listener that never answers opens on loopback" T-LABEL
   SILENT-LISTENER SILENT-PORT LISTEN-LOOPBACK TTRUE ;


: CLOSE-SILENT ( -- )
   SILENT-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER SERVER-STATUS ;


: UNDER-ROOT ( str ^u8 -- n ) {: name:str dst:^ :}
   ROOT$ name dst FS:JOIN-PATH ;


: MAKE-ROOT ( -- )
   s" habu-curl" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA ROOT-BUF dir STR:LEN BYTE-COPY
   dir STR:LEN ROOT-U !
   s" hello.txt" FILE-BUF UNDER-ROOT FILE-U !
   s" cookies.txt" JAR-BUF UNDER-ROOT JAR-U ! ;


\ The only file on disk is the one the file:// case must NOT be able to read.
: WRITE-FIXTURES ( -- )
   FILE$ HELLO$ FS:WRITE-ALL ;


: FILE-URL$ ( -- str )
   SB-RESET
   s" file://" SB-APPEND
   FILE$ SB-APPEND
   SB$ ;


: SCHEME-URL ( str n str -- str )
   {: scheme:str port:n path:str :}
   SB-RESET
   scheme SB-APPEND
   s" ://127.0.0.1:" SB-APPEND
   port FMT:SB-U
   path SB-APPEND
   SB$ ;


: URL-AT ( n str -- str ) {: port:n path:str :}
   s" http" port path SCHEME-URL ;


: URL-FOR ( str -- str ) {: path:str :}
   SERVER-PORT @ path URL-AT ;


\ The origin the proxy cases name: an IPv4-mapped IPv6 literal is off the
\ loopback list, which holds 127.0.0.0/8 for IPv4 hosts and ::1 alone for IPv6,
\ yet libcurl's connection to it reaches the listener on 127.0.0.1 on Linux and
\ Windows alike. Winsock refuses a connection to 0.0.0.0, which Linux sends to
\ loopback.
: NAMED-HOST$ ( -- str ) s" ::ffff:127.0.0.1" ;


: NAMED-URL-FOR ( str -- str ) {: path:str :}
   SB-RESET
   s" http://[" SB-APPEND  NAMED-HOST$ SB-APPEND  s" ]:" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   path SB-APPEND
   SB$ ;


\ A loopback IP literal behind userinfo, whose credentials a proxy would see.
: USER-URL-FOR ( str -- str ) {: path:str :}
   SB-RESET
   s" http://u:p@127.0.0.1:" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   path SB-APPEND
   SB$ ;


: OPEN-HANDLE ( -- CURL:handle )
   CURL:INIT MATCH CURL:init-result
      ready OF ENDOF
      failed OF CURL:CODE>N drop CURL:E-STATE throw ENDOF
   ;MATCH ;


\ The browser target the impersonating cases name.
: CHROME$ ( -- str ) s" chrome154" ;


: OPEN-IMPERSONATING ( -- CURL:handle )
   CHROME$ CURL:IMPERSONATE-INIT MATCH CURL:init-result
      ready OF ENDOF
      failed OF CURL:CODE>N drop CURL:E-STATE throw ENDOF
   ;MATCH ;


: EXPECT-OK ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH ;


: RECORD-RESPONSE ( CURL:http-status len -- )
   LEN>N LAST-LEN !
   CURL:HTTP-STATUS>N LAST-STATUS !
   KIND-RESPONSE LAST-KIND ! ;


: RECORD-TRUNCATED ( CURL:http-status len -- )
   LEN>N LAST-LEN !
   CURL:HTTP-STATUS>N LAST-STATUS !
   KIND-TRUNCATED LAST-KIND ! ;


: RECORD-FAILED ( CURL:code -- )
   CURL:CODE>N LAST-CODE !
   KIND-FAILED LAST-KIND ! ;


: RECORD-RESULT ( CURL:fetch-result -- )
   MATCH CURL:fetch-result
      response OF RECORD-RESPONSE ENDOF
      truncated OF RECORD-TRUNCATED ENDOF
      failed OF RECORD-FAILED ENDOF
   ;MATCH ;


: BODY ( -- ^VEC:vector<u8> ) BODY-VEC @ ;


: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;


: BODY-EMPTY ( -- ) BODY 0 VEC:RESIZE ;


: RESULT-RESET ( -- )
   0 LAST-STATUS ! 0 LAST-LEN ! 0 LAST-CODE ! KIND-FAILED LAST-KIND !
   BODY-EMPTY ;


: PERFORM-BODY ( CURL:handle len -- CURL:fetch-result )
   {: subject:CURL:handle limit:len :}
   RESULT-RESET
   subject limit BODY CURL:PERFORM ;


: FETCH ( CURL:handle len -- )
   PERFORM-BODY RECORD-RESULT ;


: BODY$ ( -- str )
   BODY VEC:BYTES ;


: UNTOUCHED? ( -- bool )
   BODY VEC:COUNT 0= ;


: HEADER ( -- ^VEC:vector<u8> ) HEADER-VEC @ ;


: HEADER$ ( -- str )
   HEADER VEC:BYTES ;


: HEADER-COPY ( CURL:handle -- )
   HEADER 0 VEC:RESIZE
   HEADER CURL:HEADERS ;


: HEADER-EXACT ( CURL:handle str -- )
   {: subject:CURL:handle want:str :}
   subject HEADER-COPY
   HEADER$ want T$= ;


: HEADER-REJECTED ( CURL:handle -- ) {: subject:CURL:handle :}
   subject HEADER-HANDLE !
   HEADER VEC:COUNT {: before:n :}
   s" unavailable response headers leave the vector untouched" T-LABEL
   [: HEADER-HANDLE @ HEADER CURL:HEADERS ;] CURL:E-STATE TTHROWSQ
   [: HEADER-HANDLE @ s" x-absent" HEADER CURL:HEADER drop ;] CURL:E-STATE TTHROWSQ
   HEADER VEC:COUNT before T= ;


: TEXT-AT? ( str str n -- bool )
   {: text:str needle:str at:n :}
   at needle STR:LEN + text STR:LEN > if false exit then
   text STR:DATA at + needle STR:LEN >str needle STR:= ;


\ The jar is libcurl's Netscape format, where the name and the value are two
\ tab-separated fields, so each is looked for on its own. The jar is read into
\ its own buffer: REQ-BUF belongs to the server task.
: JAR-HAS? ( str -- bool ) {: needle:str :}
   JAR$ JAR-TEXT-BUF RES-CAP FS:READ-ALL {: u:n :}
   u 0 ?do
      JAR-TEXT-BUF u >str needle i TEXT-AT? if true unloop exit then
   loop
   false ;


: GET-READY ( str -- CURL:handle ) {: path:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! EXPECT-OK
   subject ;


\ Pinned class (Linux, Windows; curl.f's header says why): the pinned cases'.
HB-TARGET-MACOS? 0= [if]
\ GET-READY's handle, impersonating.
: IMPERSONATING-GET ( str -- CURL:handle ) {: path:str :}
   OPEN-IMPERSONATING {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! EXPECT-OK
   subject ;
[then]


: NAMED-READY ( str -- CURL:handle ) {: path:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path NAMED-URL-FOR CURL:URL! EXPECT-OK
   subject ;


: STALL-READY ( -- CURL:handle )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject SILENT-PORT @ PATH-STALL$ URL-AT CURL:URL! EXPECT-OK
   subject STALL-MS >MS CURL:TIMEOUT! EXPECT-OK
   subject ;


: PROXY-URL$ ( -- str )
   SERVER-PORT @ s" " URL-AT ;


\ An HTTP proxy receives the absolute URL; the same server returns a distinct
\ body for it, so the bytes identify which route libcurl actually used.
: PROXY-CASES ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   PATH-HELLO$ NAMED-READY {: other:CURL:handle :}
   subject s" " CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" an empty proxy overrides the environment and reaches the origin" T-LABEL
   BODY$ HELLO$ T$=
   other BODY-CAP >LEN FETCH
   other CURL:CLEANUP
   s" another handle still uses the proxy environment" T-LABEL
   BODY$ PROXY-BODY$ T$=
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" an explicit proxy routes the handle through the proxy" T-LABEL
   BODY$ PROXY-BODY$ T$=
   PATH-HELLO$ NAMED-READY {: gated:CURL:handle :}
   gated CURL:PUBLIC-ONLY! EXPECT-OK
   gated CURL-TEST:LOOPBACK-ADMIT EXPECT-OK
   gated BODY-CAP >LEN FETCH
   gated CURL:CLEANUP
   s" PUBLIC-ONLY! takes no proxy the environment names" T-LABEL
   BODY$ HELLO$ T$= ;


: LOOPBACK-FETCH ( CURL:handle -- ) {: subject:CURL:handle :}
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


: LOOPBACK-CASE ( -- )
   PATH-HELLO$ GET-READY LOOPBACK-FETCH
   s" a loopback IP literal is reached past every proxy" T-LABEL
   BODY$ HELLO$ T$=
   OPEN-HANDLE {: subject:CURL:handle :}
   subject PATH-HELLO$ USER-URL-FOR CURL:URL! EXPECT-OK
   subject LOOPBACK-FETCH
   s" a loopback IP literal behind userinfo is reached past every proxy" T-LABEL
   BODY$ HELLO$ T$=
   OPEN-HANDLE {: local:CURL:handle :}
   SB-RESET
   s" http://localhost:" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   PATH-HELLO$ SB-APPEND
   local SB$ CURL:URL! EXPECT-OK
   local LOOPBACK-FETCH
   s" localhost is reached past every proxy" T-LABEL
   BODY$ HELLO$ T$=
   PATH-HELLO$ GET-READY {: bare:CURL:handle :}
   bare s" " CURL:NO-PROXY! EXPECT-OK
   bare LOOPBACK-FETCH
   s" loopback stays direct under NO-PROXY! of nothing" T-LABEL
   BODY$ HELLO$ T$= ;


\ The proxy child's environment names no host, so only the caller's list
\ sends the named origin past the proxy.
: NO-PROXY-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject NAMED-HOST$ CURL:NO-PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a host NO-PROXY! names is reached directly" T-LABEL
   BODY$ HELLO$ T$= ;


\ The environment's no_proxy still holds beside the loopback list. Each case
\ runs in a child started with http_proxy set and the no_proxy it names.
: NAMED-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a host the environment's no_proxy names is reached directly" T-LABEL
   BODY$ HELLO$ T$= ;


\ The named child's no_proxy names the named origin, so the proxy's body shows
\ the caller's empty list holds in its place.
: OVERRIDE-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject s" " CURL:NO-PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" NO-PROXY! of nothing proxies a host no_proxy names" T-LABEL
   BODY$ PROXY-BODY$ T$=
   subject PATH-HELLO$ NAMED-URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" ... and still does after a second URL!" T-LABEL
   BODY$ PROXY-BODY$ T$=
   subject CURL:RESET EXPECT-OK
   subject PATH-HELLO$ NAMED-URL-FOR CURL:URL! EXPECT-OK
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" RESET drops NO-PROXY!'s list for the environment's" T-LABEL
   BODY$ HELLO$ T$= ;


: EVERY-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: every:CURL:handle :}
   every BODY-CAP >LEN FETCH
   every CURL:CLEANUP
   s" a no_proxy of * reaches every host directly" T-LABEL
   BODY$ HELLO$ T$= ;


: UPPER-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: upper:CURL:handle :}
   upper BODY-CAP >LEN FETCH
   upper CURL:CLEANUP
   s" an empty no_proxy defers to NO_PROXY, which names a host reached directly" T-LABEL
   BODY$ HELLO$ T$= ;


\ libcurl answers CURLE_COULDNT_RESOLVE_HOST for a Unix-socket proxy path that
\ does not fit sun_path, and a pool test's root leaves it no room: the socket
\ goes under the short HB_SOCK_TMP the pool gives, else under the root.
: ABSENT-DIR$ ( -- str )
   s" HB_SOCK_TMP" GETENV drop dup STR:LEN 0 > if exit then
   drop ROOT$ ;


\ The socket path as the proxy URL names it. libcurl 8.24.0 takes a Unix
\ proxy's socket path from the URL's path, which always starts with "/", so on
\ Windows the URL names the path without its drive, which Windows resolves on
\ the current drive.
: ABSENT-PATH$ ( -- str )
   ABSENT-DIR$ s" absent.sock" ABSENT-BUF FS:JOIN-PATH {: u:n :}
   ABSENT-BUF u >str {: path:str :}
   HB-TARGET-WINDOWS? 0= if path exit then
   path STR:LEN 2 < if path exit then
   path STR:DATA 1 + c@ [char] : <> if path exit then
   path STR:DATA 2 + path STR:LEN 2 - >str ;


\ The URL's host is off the loopback list, so the proxy is not bypassed.
: UNIX-PROXY-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   ABSENT-PATH$ {: path:str :}
   SB-RESET s" socks5h://localhost" SB-APPEND
   path SB-APPEND
   subject SB$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a Unix-socket proxy nothing listens on fails to connect" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 7 T=
   \ libcurl 8.24.0 says "over proxy PATH", 8.5.0 "localhostPATH".
   s" ... and its cause names the socket path" T-LABEL
   subject CURL:CAUSE$ path STR:CONTAINS? TTRUE
   subject CURL:CLEANUP ;


\ ---- a stop heard while the main thread waits in AWAIT -----------------------
\ A stop child, `-- MODE PORT`, catches stops, starts a transfer to PORT, the
\ parent's listener that never answers, and waits in AWAIT, where READY-TASK
\ writes `ready` once the main thread is parked.
\ `stop` answers SIGTERM by dying of it, `throw` by throwing HOOK-CODE with
\ HOOK-TEXT$, and `deaf` sets the same hook as `stop` but no PROCESS:STOP-FD.
-12345 constant HOOK-CODE
: HOOK-TEXT$ ( -- str ) s" curl-test: the hook's text" ;

: STOP-DIE ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF {: sig:n :} s" curl-test: signal" sig SIGNAL:DIE-OF ENDOF
      timeout OF ENDOF
   ;MATCH ;

: STOP-THROW ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF drop HOOK-TEXT$ HOOK-CODE REASON:THROW ENDOF
      timeout OF ENDOF
   ;MATCH ;

: STOP-HOOK ( str -- ) {: mode:str :}
   SIGNAL:CATCH-STOPS
   mode s" throw" STR:= if [: STOP-THROW ;] is PROCESS:STOP
   else [: STOP-DIE ;] is PROCESS:STOP then
   mode s" deaf" STR:= if exit then
   SIGNAL:FD FD>N PROCESS:STOP-FD ! ;

TASK:MIN-STACK TASK:TASK READY-TASK

\ `ready` once the main thread is parked in AWAIT.
: READY ( -- )
   TEST-WAIT:MAIN-PARKS
   1 s" ready" write drop
   0 TASK:RETURN ;

: READY-JOINED ( -- )
   READY-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH ;

\ The hook's throw leaves AWAIT with the record already free, so the loop
\ writes no more into the vector and LOOP-STOP finds nothing in flight.
: STOP-WAIT ( CURL:handle ^VEC:vector<u8> -- ) {: subject:CURL:handle v:^ :}
   subject BODY-CAP >LEN v CURL:START EXPECT-OK
   subject CURL-TEST:INDEX {: idx:n :}
   [: READY ;] READY-TASK TASK:ACTIVATE
   [: subject CURL:AWAIT drop ;] catch {: code:n :}
   code REASON:TEXT$ HOOK-TEXT$ STR:= {: told:bool :}
   READY-JOINED
   s" the hook's throw passes out of AWAIT" T-LABEL
   code HOOK-CODE T=
   s" ... with the text the hook stated" T-LABEL
   told TTRUE
   s" ... once the transfer is given up and its record free" T-LABEL
   idx CURL-TEST:FREE? TTRUE ;

\ `stop` transfers on an impersonating handle on Linux, so the poll that hears
\ the stop is POLL-JOINED's; `throw` and `deaf` transfer on a plain one,
\ POLL-ALONE's.
: STOP-SUBJECT ( str -- CURL:handle ) {: mode:str :}
   HB-TARGET-LINUX? mode s" stop" STR:= and if OPEN-IMPERSONATING exit then
   OPEN-HANDLE ;

: STOP-CHILD ( str -- ) {: mode:str :}
   mode STOP-HOOK
   mode STOP-SUBJECT {: subject:CURL:handle :}
   subject SERVER-PORT @ PATH-STALL$ URL-AT CURL:URL! EXPECT-OK
   NEW-VEC {: v:^ :}
   [: subject v STOP-WAIT ;] CURL:WITH-LOOP
   v VEC:DELETE
   subject CURL:CLEANUP ;

: STOP-MODE? ( str -- bool ) {: mode:str :}
   mode s" stop" STR:=  mode s" throw" STR:= or  mode s" deaf" STR:= or ;


\ The cases MODE names, in a child of this file.
: CHILD-CASES ( str -- ) {: mode:str :}
   mode s" proxy" STR:= if PROXY-CASES NO-PROXY-CASE UNIX-PROXY-CASE exit then
   mode s" named" STR:= if NAMED-CASE OVERRIDE-CASE exit then
   mode s" every" STR:= if EVERY-CASE exit then
   mode s" upper" STR:= if UPPER-CASE exit then
   s" curl-test: unknown mode" EXIT-STATUS:USAGE die ;


: RESULT-CODE ( result<n,n> -- n )
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;


\ Runs this file as `-- MODE PORT` with http_proxy naming the server; a
\ failing child's output is passed on.
: CHILD ( CMD:command str -- CMD:command ) {: mode:str :}
   s" --load" CMD:ARG+  s" src/lib/net/curl-test.f" CMD:ARG+
   s" --" CMD:ARG+  mode CMD:ARG+  SERVER-PORT @ FMT:INT$ CMD:ARG+
   s" http_proxy" PROXY-URL$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-RC RESULT-CODE
   {: rc:n :}
   rc 0<> if CMD:OUT$ type CMD:ERR$ type then
   s" a child's proxy cases pass" T-LABEL
   rc 0 T= ;


: PROXY-CHILD ( CMD:command -- CMD:command )
   s" no_proxy" CMD:UNSETENV  s" NO_PROXY" CMD:UNSETENV
   s" proxy" CHILD ;


: NAMED-CHILD ( CMD:command -- CMD:command )
   s" no_proxy" NAMED-HOST$ CMD:ENV+  s" NO_PROXY" CMD:UNSETENV
   s" named" CHILD ;


: EVERY-CHILD ( CMD:command -- CMD:command )
   s" no_proxy" s" *" CMD:ENV+  s" NO_PROXY" CMD:UNSETENV
   s" every" CHILD ;


\ Windows names environment variables without regard to case, so no_proxy and
\ NO_PROXY are one variable there and no child can hold both: TEST-PROXY
\ starts this child off Windows only.
: UPPER-CHILD ( CMD:command -- CMD:command )
   s" no_proxy" s" " CMD:ENV+  s" NO_PROXY" NAMED-HOST$ CMD:ENV+
   s" upper" CHILD ;


\ The routing cases tell the routes apart by the named origin's body, so it
\ must answer when reached directly.
: NAMED-DIRECT-CASE ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   subject s" " CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" the named origin answers when reached directly" T-LABEL
   LAST-CODE @ 0 T=
   BODY$ HELLO$ T$= ;


: TEST-PROXY ( -- )
   NAMED-DIRECT-CASE
   [: PROXY-CHILD ;] CMD:WITH-COMMAND
   LOOPBACK-CASE
   [: NAMED-CHILD ;] CMD:WITH-COMMAND
   [: EVERY-CHILD ;] CMD:WITH-COMMAND
   HB-TARGET-WINDOWS? 0= if [: UPPER-CHILD ;] CMD:WITH-COMMAND then ;


\ The stop child in mode, captured against the silent listener, its `ready` read.
: STOP-START ( str -- ) {: mode:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" src/lib/net/curl-test.f" PROC-ARGV+
   s" --" PROC-ARGV+  mode PROC-ARGV+  SILENT-PORT @ FMT:INT$ PROC-ARGV+
   TEST-STOP-CHILD:START ;

\ The child parks in AWAIT on a listener that never answers, so dying of the
\ signal within HANG-MS shows the signal ended it; how fast is no claim, the
\ host's load sets it.
: STOP-ENDS ( -- )
   s" stop" STOP-START
   TEST-STOP-CHILD:SEND-ENDS {: e:PROCESS:ending :}
   s" a SIGTERM ends a child parked in AWAIT of that signal" T-LABEL
   e TEST-STOP-CHILD:SIGNAL-OF SIGNAL:SIGTERM =
   dup TTRUE TEST-STOP-CHILD:SHOW
   e TEST-STOP-CHILD:END ;

\ The child's exit 0 after its own checks is the claim; the shutdown after
\ them is timed by HANG-MS alone.
: STOP-THROWS ( -- )
   s" throw" STOP-START
   TEST-STOP-CHILD:SEND-ENDS {: e:PROCESS:ending :}
   s" a hook that throws leaves AWAIT and the child's own checks pass" T-LABEL
   e TEST-STOP-CHILD:EXIT-OF 0 = dup TTRUE TEST-STOP-CHILD:SHOW
   e TEST-STOP-CHILD:END ;

\ BOUND-MS is the window watched for an ending that must not come: load only
\ makes the child slower to end, never quicker.
: STOP-DEAF ( -- )
   s" deaf" STOP-START
   TEST-STOP-CHILD:SEND {: e:PROCESS:ending :}
   s" a child that sets no STOP-FD still waits in AWAIT" T-LABEL
   e TEST-STOP-CHILD:TIMED-OUT? dup TTRUE TEST-STOP-CHILD:SHOW
   e TEST-STOP-CHILD:END ;

\ Off on Windows, where the loop's poll takes no STOP-FD and no SIGTERM is sent.
: TEST-STOP ( -- )
   HB-TARGET-WINDOWS? if exit then
   STOP-ENDS
   STOP-THROWS
   STOP-DEAF ;


: TEST-GET ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" GET answers 200 with the fixture's exact bytes" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;


\ A fresh handle's transfer opens its own connection; the hello peer answers
\ 200 at HTTP/1.0.
: TEST-CONNECTION ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" the transfer's connection, status, version, body bytes and first byte read back" T-LABEL
   BODY$ HELLO$ T$=
   subject CURL:CONNECTION-ID 0 >= TTRUE
   subject CURL:CONNECTS 1 T=
   subject CURL:SENT 0 > TTRUE
   subject CURL:RESPONSE-STATUS 200 T=
   subject CURL:HTTP-VERSION 1 T=
   subject CURL:RECEIVED HELLO$ STR:LEN T=
   subject CURL:FIRST-BYTE-US 0 > TTRUE
   subject CURL:CLEANUP ;


: TEST-MISSING ( -- )
   s" /nothing-here.txt" GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" an unknown path answers 404, not a transfer failure" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 404 T= ;


\ The server answers 304 only when it parsed the header out of the request, so
\ the status is the proof that HEADER+ reached the wire.
: TEST-HEADER ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject s" If-Modified-Since: Sat, 01 Jan 2050 00:00:00 GMT" CURL:HEADER+ EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a request header reaches the server and changes its answer" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 304 T=
   LAST-LEN @ 0 T= ;


: TEST-CODED ( -- )
   PATH-CODED$ GET-READY {: subject:CURL:handle :}
   subject CURL:COMPRESSED! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a COMPRESSED! handle offers gzip and its reply arrives decoded" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ DECODED$ T$=
   s" RECEIVED counts the coded bytes" T-LABEL
   subject CURL:RECEIVED GZIPPED$ STR:LEN T=
   subject CURL:CLEANUP
   PATH-CODED$ GET-READY {: plain:CURL:handle :}
   plain BODY-CAP >LEN FETCH
   plain CURL:CLEANUP
   s" a handle without COMPRESSED! offers no coding" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ UNCODED$ T$=
   HB-TARGET-LINUX? if
      OPEN-IMPERSONATING {: chrome:CURL:handle :}
      chrome PATH-CODED$ URL-FOR CURL:URL! EXPECT-OK
      chrome BODY-CAP >LEN FETCH
      chrome CURL:CLEANUP
      s" an impersonating handle decodes the coding its browser asks for" T-LABEL
      LAST-KIND @ KIND-RESPONSE T=
      BODY$ DECODED$ T$=
   then ;


\ BODY! copies the body, so its source is released before the transfer runs.
: POST-COUNT ( CURL:handle n -- ) {: subject:CURL:handle len:n :}
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: bytes :}
   subject bytes len >str CURL:BODY! EXPECT-OK
   bytes len MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


: COUNT-ANSWERED ( n -- ) {: want:n :}
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ STR:>NUMBER?
   MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH want T= ;


: TEST-HUGE-POST ( -- )
   PATH-COUNT$ GET-READY HUGE-BODY-U POST-COUNT
   s" a request body past 64 MiB reaches the server whole" T-LABEL
   HUGE-BODY-U COUNT-ANSWERED ;


\ The test server never sends 100, so unless BODY! takes the long wait off, the
\ transfer hangs; the case is printed first, so the hung run's output names it.
: TEST-NO-EXPECT-WAIT ( -- )
   s" a body past 1 MiB goes out with no 100-continue wait" T-LABEL
   T-LABEL.
   PATH-COUNT$ GET-READY {: subject:CURL:handle :}
   subject CURL-TEST:EXPECT-LONG EXPECT-OK
   subject WAIT-BODY-U POST-COUNT
   WAIT-BODY-U COUNT-ANSWERED ;


: TEST-METHOD ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject s" DELETE" str> CURL:METHOD! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a custom method reaches the server" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 501 T= ;


: ECHO-HAS? ( str -- bool ) {: needle:str :}
   LAST-LEN @ 0 ?do BODY$ needle i TEXT-AT? if true unloop exit then loop
   false ;


: ECHO-STARTS? ( str -- bool ) {: line:str :}
   BODY$ line STR:STARTS-WITH? ;


: FORM-TO ( CURL:handle str -- ) {: subject:CURL:handle path:str :}
   subject path URL-FOR CURL:URL! EXPECT-OK
   subject FORM$ CURL:BODY! EXPECT-OK ;


: ECHO-FETCH ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


: ECHO-COUNT ( str -- n ) {: needle:str :}
   0 LAST-LEN @ 0 ?do
      BODY$ needle i TEXT-AT? if 1+ then
   loop ;


: AGENT-SENT ( str -- ) {: line:str :}
   s" User-Agent:" ECHO-COUNT 1 T=
   line ECHO-HAS? TTRUE ;


\ The echo is the head the peer read, so one User-Agent line holding the last
\ name shows that AGENT! replaced the name before it.
: TEST-AGENT ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   subject s" one/1" CURL:AGENT! EXPECT-OK
   subject ECHO-FETCH
   s" AGENT! sends its name as the one User-Agent line" T-LABEL
   S\" User-Agent: one/1\r\n" AGENT-SENT
   subject s" two/2" CURL:AGENT! EXPECT-OK
   subject ECHO-FETCH
   s" AGENT! again replaces the name the handle sends" T-LABEL
   S\" User-Agent: two/2\r\n" AGENT-SENT
   s" a name holding an LF is rejected" T-LABEL
   [: subject S\" three/3\nX-B: 2" CURL:AGENT! EXPECT-OK ;]
   CURL:E-OPERAND TTHROWSQ
   s" an empty name is rejected" T-LABEL
   [: subject s" " CURL:AGENT! EXPECT-OK ;] CURL:E-OPERAND TTHROWSQ
   subject ECHO-FETCH
   s" a rejected name leaves the name before it" T-LABEL
   S\" User-Agent: two/2\r\n" AGENT-SENT
   subject s" User-Agent: four/4" CURL:HEADER+ EXPECT-OK
   subject ECHO-FETCH
   s" a HEADER+ User-Agent line is sent in place of the name" T-LABEL
   S\" User-Agent: four/4\r\n" AGENT-SENT
   subject CURL:CLEANUP ;


\ The echo ends with the bytes as the transfer found them, changed after the setter.
: TEST-BORROWED-POST ( -- )
   s" b=2" {: first:str :}
   first STR:DATA BORROWED-BUF first STR:LEN BYTE-COPY
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   subject BORROWED-BUF FORM$ STR:LEN >str CURL:BORROW-BODY! EXPECT-OK
   FORM$ STR:DATA BORROWED-BUF FORM$ STR:LEN BYTE-COPY
   subject ECHO-FETCH
   subject CURL:CLEANUP
   s" a borrowed body is sent as it is when the transfer runs" T-LABEL
   BODY$ FORM$ STR:ENDS-WITH? TTRUE ;


\ The texts of BORROW-PARTS!'s bodies here, one body at a time.
: TEXTS ( -- ^VEC:vector<str> )
   TEXTS-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] str VEC:NEW TEXTS-VEC ! then
   TEXTS-VEC @ ;

: CODED ( -- ^VEC:vector<bool> )
   CODED-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] bool VEC:NEW CODED-VEC ! then
   CODED-VEC @ ;

: NO-TEXTS ( -- ) TEXTS 0 VEC:RESIZE CODED 0 VEC:RESIZE ;

: TEXT+ ( str -- ) TEXTS VEC:PUSH ! false CODED VEC:PUSH ! ;

: CODED+ ( str -- ) TEXTS VEC:PUSH ! true CODED VEC:PUSH ! ;

\ BORROWED-BUF as a text a byte, an empty one among them.
: FORM-TEXTS ( -- )
   NO-TEXTS
   FORM$ STR:LEN 0 ?do
      BORROWED-BUF i + 1 >str TEXT+  s" " TEXT+
   loop ;

: PARTS-ECHO ( CURL:handle str -- ) {: subject:CURL:handle label:str :}
   subject ECHO-FETCH
   label T-LABEL
   s" POST /echo " ECHO-STARTS? TTRUE
   s" Content-Length: 3" ECHO-HAS? TTRUE
   BODY$ FORM$ STR:ENDS-WITH? TTRUE ;

: TEST-PARTS-POST ( -- )
   s" b=2" {: first:str :}
   first STR:DATA BORROWED-BUF first STR:LEN BYTE-COPY
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   FORM-TEXTS
   subject TEXTS CODED BORROW-PARTS! EXPECT-OK
   FORM$ STR:DATA BORROWED-BUF FORM$ STR:LEN BYTE-COPY
   subject s" a body in parts is its texts, sent as they are when the transfer runs"
   PARTS-ECHO
   subject s" the handle's next transfer sends the parts again" PARTS-ECHO
   subject CURL:CLEANUP ;

\ Texts of 3n, 3n+1, 3n+2 and no bytes sent as base64, among ones sent as they are.
: CODED-TEXTS ( -- )
   NO-TEXTS
   s" x=" TEXT+  s" hello" CODED+  s" &y=" TEXT+
   s" " CODED+  s" habu" CODED+  s" sixsix" CODED+  s" &" TEXT+ ;

: CODED-BODY$ ( -- str ) s" x=aGVsbG8=&y=aGFidQ==c2l4c2l4&" ;

: CODED-ECHO ( CURL:handle str -- ) {: subject:CURL:handle label:str :}
   subject ECHO-FETCH
   label T-LABEL
   s" Content-Length: 30" ECHO-HAS? TTRUE
   BODY$ CODED-BODY$ STR:ENDS-WITH? TTRUE ;

\ The body's bytes, read room at a time.
: PARTS-READ$ ( CURL:handle n -- str ) {: subject:CURL:handle room:n :}
   subject CURL-TEST:REWIND-PARTS
   0 begin {: have:n :}
      subject PARTS-BUF have + room CURL-TEST:READ-PARTS {: got:n :}
      have got +
      got 0<>
   while repeat {: u:n :}
   PARTS-BUF u >str ;

: TEST-CODED-PARTS ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   CODED-TEXTS
   subject TEXTS CODED BORROW-PARTS! EXPECT-OK
   subject s" a coded part is sent as its base64" CODED-ECHO
   subject s" the handle's next transfer codes it again" CODED-ECHO
   s" a read of any room goes on where the last ended" T-LABEL
   10 1 do subject i PARTS-READ$ CODED-BODY$ T$= loop
   subject CURL:CLEANUP ;


: NO-BODY-HEADERS ( -- )
   s" Content-Length:" ECHO-HAS? TFALSE
   s" Content-Type:" ECHO-HAS? TFALSE ;


\ Every request goes through one handle, so each echoed request shows the state
\ the earlier ones left on it. The first echo sets the probe cookie.
: TEST-REDIRECT-VERBS ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   subject s" " CURL:COOKIE-FILE! EXPECT-OK
   subject true CURL:FOLLOW! EXPECT-OK
   subject PATH-SEE-OTHER$ FORM-TO
   subject ECHO-FETCH
   s" a form POST follows 303 as GET without its body" T-LABEL
   s" GET /echo " ECHO-STARTS? TTRUE
   NO-BODY-HEADERS
   subject PATH-TEMPORARY$ FORM-TO
   subject ECHO-FETCH
   s" a form POST follows 307 as POST with its body" T-LABEL
   s" POST /echo " ECHO-STARTS? TTRUE
   s" Content-Length: 3" ECHO-HAS? TTRUE
   BODY$ FORM$ STR:ENDS-WITH? TTRUE
   subject PATH-FOUND$ FORM-TO
   subject s" POST" str> CURL:METHOD! EXPECT-OK
   subject ECHO-FETCH
   s" a METHOD! override is sent again on the request a 302 redirects" T-LABEL
   s" POST /echo " ECHO-STARTS? TTRUE
   subject PATH-ECHO$ URL-FOR CURL:URL! EXPECT-OK
   subject CURL:GET! EXPECT-OK
   subject ECHO-FETCH
   s" GET! drops the override and the body and keeps the cookie" T-LABEL
   s" GET /echo " ECHO-STARTS? TTRUE
   NO-BODY-HEADERS
   s" Cookie: probe=value1" ECHO-HAS? TTRUE
   subject CURL:CLEANUP ;


\ Sets the handle's body by the form the letter names and answers the body: p
\ BORROW-PARTS!, b BORROW-BODY!, c BODY!, else GET!'s none. No two are as long.
: BODY-FORM! ( CURL:handle n -- str ) {: subject:CURL:handle form:n :}
   form [char] p = if
      NO-TEXTS  s" par" TEXT+  s" ts=1" TEXT+
      subject TEXTS CODED BORROW-PARTS! EXPECT-OK  s" parts=1" exit
   then
   form [char] b = if subject s" b=22" CURL:BORROW-BODY! EXPECT-OK s" b=22" exit then
   form [char] c = if subject s" c=333" CURL:BODY! EXPECT-OK s" c=333" exit then
   subject CURL:GET! EXPECT-OK s" " ;

: FORM-ECHO ( str -- ) {: body:str :}
   body STR:LEN 0= if s" GET /echo " ECHO-STARTS? TTRUE NO-BODY-HEADERS exit then
   s" POST /echo " ECHO-STARTS? TTRUE
   s" Content-Length:" ECHO-COUNT 1 T=
   BODY$ body STR:ENDS-WITH? TTRUE
   BODY$ STR:DATA BODY$ STR:LEN body STR:LEN - >str S\" \r\n\r\n" STR:ENDS-WITH? TTRUE ;

\ Each form comes after each other one on the one handle, and a 307 has libcurl
\ rewind each body and send it a second time.
: TEST-BODY-FORMS ( -- )
   PATH-TEMPORARY$ GET-READY {: subject:CURL:handle :}
   subject true CURL:FOLLOW! EXPECT-OK
   s" pbpcpgbcbgcgp" {: forms:str :}
   s" a body set by one form leaves nothing of the form before it" T-LABEL
   forms STR:LEN 0 ?do
      subject forms STR:DATA i + c@ BODY-FORM! {: body:str :}
      subject ECHO-FETCH
      body FORM-ECHO
   loop
   subject CURL:CLEANUP ;


\ HEADER+ after RESET needs the private state record back, and the echo of
\ X-After without X-Reset shows it started a new list rather than the old one.
: TEST-RESET ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   subject s" X-Reset: 1" CURL:HEADER+ EXPECT-OK
   subject FORM$ CURL:BODY! EXPECT-OK
   subject s" text/plain" CURL:TYPE! EXPECT-OK
   subject s" PUT" str> CURL:METHOD! EXPECT-OK
   subject ECHO-FETCH
   subject CURL:RESET EXPECT-OK
   subject HEADER-REJECTED
   subject PATH-ECHO$ URL-FOR CURL:URL! EXPECT-OK
   subject s" X-After: 2" CURL:HEADER+ EXPECT-OK
   subject ECHO-FETCH
   s" RESET drops the earlier header, method, body and type" T-LABEL
   s" GET /echo " ECHO-STARTS? TTRUE
   s" X-Reset:" ECHO-HAS? TFALSE
   s" X-After: 2" ECHO-HAS? TTRUE
   NO-BODY-HEADERS
   subject FILE-URL$ CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" RESET restores INIT's rejection of a file:// URL" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 1 T=
   subject CURL:CLEANUP ;


\ The empty body's echo shows BODY? agrees with what the handle sends.
: TEST-BODY-SET ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   s" BODY? is false on a new handle" T-LABEL
   subject CURL:BODY? TFALSE
   subject FORM$ CURL:BODY! EXPECT-OK
   s" BODY? is true once BODY! set a body" T-LABEL
   subject CURL:BODY? TTRUE
   subject CURL:RESET EXPECT-OK
   s" BODY? is false after RESET" T-LABEL
   subject CURL:BODY? TFALSE
   subject PATH-ECHO$ URL-FOR CURL:URL! EXPECT-OK
   subject s" " CURL:BODY! EXPECT-OK
   s" BODY? is true once BODY! set an empty body, which is sent" T-LABEL
   subject CURL:BODY? TTRUE
   subject ECHO-FETCH
   s" POST /echo " ECHO-STARTS? TTRUE
   s" Content-Length: 0" ECHO-HAS? TTRUE
   subject CURL:GET! EXPECT-OK
   s" BODY? is false after GET!" T-LABEL
   subject CURL:BODY? TFALSE
   subject s" " CURL:BORROW-BODY! EXPECT-OK
   s" BODY? is true once BORROW-BODY! set an empty body" T-LABEL
   subject CURL:BODY? TTRUE
   subject CURL:CLEANUP ;


: KEEPALIVE-OPTION ( -- n ) HB-TARGET-LINUX? if 9 else 8 then ;


\ The socket of the handle's last connection while libcurl pools it, else -1.
: ACTIVE-SOCKET ( CURL:handle -- n ) {: subject:CURL:handle :}
   -1 SOCKET-CELL LE:U64!
   subject CURL-TEST:EASY INFO-SOCKET SOCKET-CELL CURL-TEST:GETINFO 0 T=
   HB-TARGET-WINDOWS? if SOCKET-CELL LE:U64@ exit then
   SOCKET-CELL LE:S32@ ;


: OPTION@ ( n n n -- n ) {: fd:n level:n name:n :}
   0 OPTION-VAL LE:U32!
   4 OPTION-LEN LE:U32!
   fd level name OPTION-VAL OPTION-LEN OS-SOCKET:OPTION@ 0 T=
   OPTION-VAL LE:S32@ ;


\ Darwin answers SO_KEEPALIVE's flag bit, Linux 1.
: LIMITED ( CURL:handle -- ) {: subject:CURL:handle :}
   subject ACTIVE-SOCKET {: fd:n :}
   fd 0 >= TTRUE
   fd OS-SOCKET:IPPROTO-TCP OS-SOCKET:DROP-OPTION OPTION@
   CURL-TEST:DROP-AFTER T=
   fd OS-SOCKET:SOL-SOCKET KEEPALIVE-OPTION OPTION@ 0 <> TTRUE ;


\ Windows has no fcntl to read a socket's close-on-exec mark.
HB-TARGET-WINDOWS? 0= [if]
: CLOSES-ON-EXEC ( CURL:handle -- ) {: subject:CURL:handle :}
   s" a CURL connection's socket closes on exec" T-LABEL
   subject ACTIVE-SOCKET F-GETFD 0 fcntl 1 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: CLOSES-ON-EXEC ( CURL:handle -- ) drop ;
[then]


: PRIME-FETCH ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   LAST-STATUS @ 200 T=
   BODY$ s" ok" T$= ;


\ The /retry peer holds each priming connection until another reaches its
\ listener; FRESH-CONNECT! gives RESET's check a socket RESET's options made.
: TEST-SOCKET-LIMIT ( -- )
   PATH-RETRY$ GET-READY {: subject:CURL:handle :}
   subject PRIME-FETCH
   s" INIT's pooled connection carries keepalive and the dead-peer limit" T-LABEL
   subject LIMITED
   subject CLOSES-ON-EXEC
   subject CURL:RESET EXPECT-OK
   subject PATH-RETRY$ URL-FOR CURL:URL! EXPECT-OK
   subject true CURL:FRESH-CONNECT! EXPECT-OK
   subject PRIME-FETCH
   s" RESET's pooled connection carries keepalive and the dead-peer limit" T-LABEL
   subject LIMITED
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a new connection releases the held one" T-LABEL
   BODY$ HELLO$ T$=
   subject CURL:CLEANUP ;


\ On port n, or a free one for 0.
: OPEN-QUIET-AT ( n -- ) {: port:n :}
   s" a quiet UDP peer binds on loopback" T-LABEL
   LOOPBACK UDP4:ADDRESS port UDP4:PORT UDP4:BIND
   MATCH UDP4:open-result
      opened OF UDP4:SOCKET>N QUIET-SOCKET ! true ENDOF
      failed OF UDP4:ERRNO>N drop false ENDOF
   ;MATCH TTRUE
   QUIET-SOCKET @ UDP4:>SOCKET UDP4:LOCAL
   MATCH UDP4:endpoint-result
      endpoint OF UDP4:PORT>N QUIET-PORT ! UDP4:ADDRESS>N drop true ENDOF
      failed OF UDP4:ERRNO>N drop false ENDOF
   ;MATCH TTRUE ;

: OPEN-QUIET ( -- ) 0 OPEN-QUIET-AT ;


: CLOSE-QUIET ( -- )
   QUIET-SOCKET @ UDP4:>SOCKET UDP4:CLOSE
   MATCH UDP4:status
      ok OF true ENDOF
      failed OF UDP4:ERRNO>N drop false ENDOF
   ;MATCH TTRUE ;


\ The quiet peer's next datagram, received without waiting, into BODY, its
\ sender into QUIET-FROM.
: QUIET-READ ( -- bool )
   BODY-EMPTY
   16 QUIET-FROM-LEN LE:U32!
   QUIET-SOCKET @ BODY BODY-CAP N>BLEN 0 >MS QUIET-FROM QUIET-FROM-LEN
   DATAGRAM:RECEIVE
   MATCH DATAGRAM:receive-result
      packet OF drop true ENDOF
      truncated OF drop false ENDOF
      timeout OF false ENDOF
      failed OF DATAGRAM:ERRNO>N drop false ENDOF
   ;MATCH ;


\ The transfer has no limit: it waits on its peer until the read request came,
\ then is cancelled. HEADER is its vector because QUIET-READ fills BODY.
: QUIET-HEARD ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN HEADER CURL:START EXPECT-OK
   [: QUIET-READ subject CURL-TEST:SETTLED? or ;] TEST-WAIT:POLL
   subject CURL:CANCEL
   subject CURL:AWAIT RECORD-RESULT ;


\ TFTP's UDP socket stands in for HTTP/3's: had OPEN-SOCKET failed it, libcurl
\ would send nothing and answer 7 at once, not 42 for the cancel.
: TEST-UDP-SOCKET ( -- )
   OPEN-QUIET
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" tftp" QUIET-PORT @ s" /x" SCHEME-URL CURL:URL! EXPECT-OK
   subject CURL-TEST:TFTP-ADMIT EXPECT-OK
   s" a UDP socket takes no dead-peer limit, so TFTP waits on its peer"
   T-LABEL T-LABEL.
   subject [: QUIET-HEARD ;] CURL:WITH-LOOP
   subject CURL:CLEANUP
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 42 T=
   s" the TFTP read request reaches the quiet peer" T-LABEL
   BODY$ s\" \x00\x01x\x00" STR:STARTS-WITH? TTRUE
   CLOSE-QUIET ;


\ The quiet peer's next datagram, or false once the transfer settled.
: QUIET-NEXT ( CURL:handle -- bool ) {: subject:CURL:handle :}
   [: QUIET-READ subject CURL-TEST:SETTLED? or ;] TEST-WAIT:POLL
   BODY VEC:COUNT 0<> ;


\ The one short DATA block that ends the file, to the last datagram's sender.
: TFTP-ANSWER ( -- )
   QUIET-SOCKET @ UDP4:>SOCKET LOOPBACK UDP4:ADDRESS
   QUIET-FROM 2 + BE:U16@ UDP4:PORT s\" \x00\x03\x00\x01tftp" UDP4:SEND
   MATCH UDP4:status
      ok OF ENDOF
      failed OF UDP4:ERRNO>N 0 T= ENDOF
   ;MATCH ;


\ The peer drops the first read request, answers the next and keeps in BODY
\ what came after its answer. libcurl sends its ACK before it ends the
\ transfer, so the peer waits for that datagram, not for the end.
: TFTP-RESENT ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN HEADER CURL:START EXPECT-OK
   subject QUIET-NEXT drop
   subject QUIET-NEXT if TFTP-ANSWER [: QUIET-READ ;] TEST-WAIT:POLL then
   subject CURL:AWAIT RECORD-RESULT ;


\ libcurl's TFTP sets no timer for its resend: only the loop's own wake while
\ a transfer runs sends a lost read request again. A 5 s limit makes libcurl
\ resend after one to three seconds, and ends the transfer, 28, if it never
\ does. libcurl acknowledging the data block shows the transfer got it.
: TEST-TFTP-RESEND ( -- )
   OPEN-QUIET
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" tftp" QUIET-PORT @ s" /x" SCHEME-URL CURL:URL! EXPECT-OK
   subject CURL-TEST:TFTP-ADMIT EXPECT-OK
   subject 5000 >MS CURL:TIMEOUT! EXPECT-OK
   s" a TFTP read request the peer drops is sent again" T-LABEL
   RESULT-RESET
   subject [: TFTP-RESENT ;] CURL:WITH-LOOP
   subject CURL:CLEANUP
   BODY$ s\" \x00\x04\x00\x01" T$=
   CLOSE-QUIET ;


\ First request: no cookie is sent, the server sets one, and CLEANUP writes it
\ to the jar.
: COOKIE-FIRST ( -- )
   PATH-COOKIE$ GET-READY {: subject:CURL:handle :}
   subject s" " CURL:COOKIE-FILE! EXPECT-OK
   subject JAR$ CURL:COOKIE-JAR! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" the first request carries no cookie and the server sets one" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ NO-COOKIE$ T$= ;


: COOKIE-SECOND ( -- )
   PATH-COOKIE$ GET-READY {: subject:CURL:handle :}
   subject JAR$ CURL:COOKIE-FILE! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" the cookie comes back on the second request through the jar" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ COOKIE-PAIR$ T$= ;


: TEST-COOKIES ( -- )
   COOKIE-FIRST
   JAR$ FS:FILE? TTRUE
   s" probe" JAR-HAS? TTRUE
   s" value1" JAR-HAS? TTRUE
   COOKIE-SECOND ;


: COOKIE-EXPORT ( ^VEC:vector<u8> -- ) {: v:^ :}
   PATH-COOKIE$ GET-READY {: subject:CURL:handle :}
   subject s" " CURL:COOKIE-FILE! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject v CURL:COOKIES+ EXPECT-OK
   subject CURL:CLEANUP ;


: COOKIE-GIVE ( CURL:handle str -- ) {: subject:CURL:handle line:str :}
   line STR:LEN 0= if exit then
   subject line CURL:COOKIE+ EXPECT-OK ;


\ The handle starts no cookie engine of its own: COOKIE+ starts it.
: COOKIE-IMPORT ( ^VEC:vector<u8> -- ) {: v:^ :}
   PATH-COOKIE$ GET-READY {: subject:CURL:handle :}
   v VEC:BYTES $0A [: subject swap COOKIE-GIVE ;] STR:EACH-SPLIT
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


: COOKIE-LINES ( ^VEC:vector<u8> -- ) {: v:^ :}
   v COOKIE-EXPORT
   s" COOKIES+ reads out the cookie a handle was served as a line" T-LABEL
   BODY$ NO-COOKIE$ T$=
   v VEC:BYTES s\" \tprobe\tvalue1\n" STR:ENDS-WITH? TTRUE
   v COOKIE-IMPORT
   s" COOKIE+ hands those lines to a handle that sends the cookie" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ COOKIE-PAIR$ T$= ;


: TEST-COOKIE-LINES ( -- )
   NEW-VEC {: v:^ :}
   [: v COOKIE-LINES ;] [: v VEC:DELETE ;] finally ;


: SCOPED-SENT ( CURL:handle str -- n ) {: subject:CURL:handle path:str :}
   subject path URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:SENT-COOKIES ;


\ /scoped/set sets two cookies for /scoped alone; /into-scoped moves to
\ /scoped/moved, which moves to /scoped/set: 0 cookies, then 2, then 2.
: TEST-SENT-COOKIES ( -- )
   PATH-SCOPED$ GET-READY {: subject:CURL:handle :}
   subject s" " CURL:COOKIE-FILE! EXPECT-OK
   subject true CURL:FOLLOW! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" SENT-COOKIES answers 0 where the jar's cookies' paths do not match" T-LABEL
   subject PATH-HELLO$ SCOPED-SENT 0 T=
   s" SENT-COOKIES answers each pair a request carried" T-LABEL
   subject PATH-SCOPED$ SCOPED-SENT 2 T=
   s" SENT-COOKIES answers the last request's count past redirects" T-LABEL
   subject PATH-INTO-SCOPED$ SCOPED-SENT 2 T=
   subject CURL:CLEANUP ;


: CUT-NAME$ ( -- str ) s" X-Cut: " ;


\ One header line of CUT-U bytes at p.
: CUT-FILL ( ^u8 -- ) {: p:^ :}
   CUT-NAME$ STR:DATA p CUT-NAME$ STR:LEN BYTE-COPY
   CUT-U CUT-NAME$ STR:LEN ?do $61 p i + c! loop ;


\ A send buffer far under the cut line, so the send is cut inside it.
: SHRINK-SEND ( CURL:handle -- ) {: subject:CURL:handle :}
   subject ACTIVE-SOCKET {: fd:n :}
   $1000 OPTION-VAL LE:U32!
   fd OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-SNDBUF OPTION-VAL 4 >str
   OS-SOCKET:OPTION! 0 T= ;


: CUT-FETCH ( CURL:handle ^u8 -- ) {: subject:CURL:handle line:^ :}
   subject line CUT-U >str CURL:HEADER+ EXPECT-OK
   subject PATH-SCOPED-CUT$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH ;


variable CUT-FD                         \ the pooled socket the cut request takes

\ Blocks until a receive on CUT-FD will not wait, or the wait fails.
: CUT-WAIT ( -- )
   begin
      CUT-FD @ FD:POLLIN TIME:FOREVER MS>N OS-SOCKET:POLL nip {: rc:n :}
      rc 0 > if exit then
      rc negate FD:EINTR# <> if exit then
   again ;


\ /scoped/prime pools a connection whose peer reads one piece of the next
\ request, which carries two cookies and the cut line, and resets the rest.
\ libcurl, 8.5.0 and 8.24 alike, retries a request on a pooled connection
\ whose reset a receive reports, but not one whose reset a send reports in the
\ perform state, and a perform round receives before it sends: the hook waits
\ after the head's first piece until the reset is there to receive, so the
\ retry always comes.
: CUT-CASE ( ^u8 -- ) {: line:^ :}
   PATH-SCOPED$ GET-READY {: subject:CURL:handle :}
   subject s" " CURL:COOKIE-FILE! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject PATH-SCOPED-PRIME$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject SHRINK-SEND
   subject ACTIVE-SOCKET CUT-FD !
   [: CUT-WAIT ;] CURL-TEST:ON-HEAD-OUT
   [: subject line CUT-FETCH ;] [: CURL-TEST:HEAD-OUT-OFF ;] finally
   s" a request cut on a pooled connection is retried and answered" T-LABEL
   LAST-STATUS @ 200 T=
   s" SENT-COOKIES answers a retried request's pairs alone" T-LABEL
   subject CURL:SENT-COOKIES 2 T=
   subject CURL:CLEANUP ;


: TEST-RETRIED-COOKIES ( -- )
   CUT-U MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: line:^ :}
   line CUT-FILL
   [: line CUT-CASE ;]
   [: line CUT-U MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;] finally ;


: HUGE-ALLOC ( -- ^u8 )
   HUGE-U MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop ;


: HUGE-FREE ( ^u8 -- )
   HUGE-U MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


: HUGE-RELEASE ( -- )
   HUGE-SENT @ MATCH nullable
      none OF ENDOF
      some OF HUGE-FREE ENDOF
   ;MATCH
   NULLABLE:NONE HUGE-SENT ! ;


\ The huge body's first u bytes.
: HUGE-FILL ( n -- ) {: u:n :}
   SENT-BYTES {: p :}
   u 0 do i HUGE-PERIOD mod >U8 p i + c! loop ;


: HUGE-PERFORM ( CURL:handle ^VEC:vector<u8> -- )
   {: subject:CURL:handle v:^ :}
   subject HUGE-U >LEN v CURL:PERFORM RECORD-RESULT
   subject CURL:CLEANUP
   s" PERFORM grows an empty vector to a whole reply past 64 MiB" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   LAST-LEN @ HUGE-U T=
   v VEC:COUNT HUGE-U T=
   v VEC:BYTES SENT-BYTES HUGE-U >str STR:= TTRUE ;


: HUGE-CASE ( -- )
   HUGE-ALLOC NULLABLE:SOME HUGE-SENT !
   HUGE-U HUGE-FILL
   RESULT-RESET
   PATH-HUGE$ GET-READY {: subject:CURL:handle :}
   NEW-VEC {: v:^ :}
   [: subject v HUGE-PERFORM ;] [: v VEC:DELETE ;] finally ;


: TEST-HUGE ( -- )
   [: HUGE-CASE ;] [: HUGE-RELEASE ;] finally ;


: TEST-RESPONSE-HEADERS ( -- )
   PATH-HEADERS$ GET-READY {: subject:CURL:handle :}
   subject HEADER-REJECTED
   subject BODY-CAP >LEN FETCH
   s" PERFORM retains the exact status-headed block and duplicate fields" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ JSON$ T$=
   subject UNFOLDED$ HEADER-EXACT
   subject FILE-URL$ CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 1 T=
   subject HEADER-REJECTED
   subject CURL:CLEANUP
   HEADER$ UNFOLDED$ T$= ;


: TEST-CUT-BODY-HEADERS ( -- )
   PATH-HEADERS$ GET-READY {: subject:CURL:handle :}
   subject 1 >LEN FETCH
   s" a truncated body leaves the header block whole" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-LEN @ 1 T=
   BODY$ JSON$ STR:DATA 1 >str T$=
   subject UNFOLDED$ HEADER-EXACT
   s" HEADERS appends the block after the vector's elements" T-LABEL
   subject HEADER CURL:HEADERS
   SB-RESET UNFOLDED$ SB-APPEND UNFOLDED$ SB-APPEND
   HEADER$ SB$ T$=
   subject CURL:CLEANUP ;


: TEST-HEADER-REDIRECT ( -- )
   PATH-REDIRECT$ GET-READY {: subject:CURL:handle :}
   subject true CURL:FOLLOW! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" FOLLOW selects only the final block past an oversized redirect" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ JSON$ T$=
   subject UNFOLDED$ HEADER-EXACT
   subject CURL:CLEANUP
   PATH-REDIRECT$ GET-READY {: direct:CURL:handle :}
   direct BODY-CAP >LEN FETCH
   LAST-STATUS @ 302 T=
   direct HEADER-COPY
   HEADER VEC:COUNT 600 > TTRUE
   HEADER$ S\" HTTP/1.0 302 Found\r\nLocation: /headers\r\nCache-Control: no-store\r\n" 0 TEXT-AT? TTRUE
   direct CURL:CLEANUP ;


: FIELD-READ ( CURL:handle str -- bool ) {: subject:CURL:handle name:str :}
   HEADER 0 VEC:RESIZE
   subject name HEADER CURL:HEADER ;


: TEST-HEADER-FIELD ( -- )
   PATH-HEADERS$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" HEADER reads a field in any case and joins repeated ones" T-LABEL
   subject s" cache-CONTROL" FIELD-READ TTRUE
   HEADER$ s" max-age=60" T$=
   subject s" x-duplicate" FIELD-READ TTRUE
   HEADER$ s" first, second" T$=
   s" HEADER joins an obs-fold's lines by one space" T-LABEL
   subject s" x-fold" FIELD-READ TTRUE
   HEADER$ s" a b c" T$=
   s" HEADER answers false for an absent field and leaves the vector untouched" T-LABEL
   subject s" x-duplicate" FIELD-READ drop
   subject s" x-absent" HEADER CURL:HEADER TFALSE
   HEADER$ s" first, second" T$=
   subject s" retry" HEADER CURL:HEADER TFALSE
   HEADER$ s" first, second" T$=
   subject CURL:CLEANUP
   PATH-REDIRECT$ GET-READY {: moved:CURL:handle :}
   moved true CURL:FOLLOW! EXPECT-OK
   moved BODY-CAP >LEN FETCH
   s" HEADER reads only the final block past a followed redirect" T-LABEL
   moved s" Cache-Control" FIELD-READ TTRUE
   HEADER$ s" max-age=60" T$=
   moved CURL:CLEANUP ;


: TEST-HEADER-INTERIM ( -- )
   PATH-INTERIM$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" 100 and 103 are superseded; chunked trailers do not extend the block" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ JSON$ T$=
   subject INTERIM-FINAL$ HEADER-EXACT
   s" RETRY-AFTER reads only the final block" T-LABEL
   subject CURL:RETRY-AFTER -1 T=
   subject CURL:CLEANUP ;


: TEST-TIMEOUT ( -- )
   STALL-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject HEADER-REJECTED
   subject CURL:CLEANUP
   s" a server that never answers ends as CURLE_OPERATION_TIMEDOUT" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TTRUE ;


: TEST-CUT-HEAD ( -- )
   PATH-CUT-HEAD$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" a reply cut inside its header block fails as CURLE_PARTIAL_FILE, lost" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 18 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TTRUE
   subject HEADER-REJECTED
   subject CURL:CLEANUP ;


: ENDED-AFTER ( str -- bool ) {: path:str :}
   path GET-READY {: subject:CURL:handle :}
   subject true CURL:FOLLOW! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:HEADERS-ENDED?
   subject CURL:CLEANUP ;


\ An HTTPS URL off the loopback list goes through the proxy's CONNECT, which
\ this server answers 404.
: TUNNEL-ENDED ( -- bool )
   OPEN-HANDLE {: subject:CURL:handle :}
   SB-RESET
   s" https://0.0.0.0:" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   subject SB$ CURL:URL! EXPECT-OK
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:HEADERS-ENDED?
   subject CURL:CLEANUP ;


: TEST-HEADERS-ENDED ( -- )
   s" a reply cut inside its header block did not end it" T-LABEL
   PATH-CUT-HEAD$ ENDED-AFTER TFALSE
   s" a reply cut after a 103 block sent no final block" T-LABEL
   PATH-HINT-CUT$ ENDED-AFTER TFALSE
   LAST-KIND @ KIND-FAILED T=
   s" a reply whose body was cut short ended its header block" T-LABEL
   PATH-STREAM-SHORT$ ENDED-AFTER TTRUE
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 18 T=
   s" a whole reply ended its header block" T-LABEL
   PATH-HELLO$ ENDED-AFTER TTRUE
   s" a redirect followed onto a close sent no final block" T-LABEL
   PATH-MOVED-EMPTY$ ENDED-AFTER TFALSE
   LAST-CODE @ 52 T=
   s" a proxy's answer to CONNECT is not the reply's block" T-LABEL
   TUNNEL-ENDED TFALSE
   LAST-KIND @ KIND-FAILED T= ;



\ /chain-a moves to /chain-b, which moves to /hello.txt.
: TEST-EFFECTIVE-URL ( -- )
   PATH-CHAIN-A$ GET-READY {: chain:CURL:handle :}
   s" EFFECTIVE-URL$ answers the URL! address before a transfer" T-LABEL
   chain CURL:EFFECTIVE-URL$ PATH-CHAIN-A$ URL-FOR T$=
   chain true CURL:FOLLOW! EXPECT-OK
   chain BODY-CAP >LEN FETCH
   s" EFFECTIVE-URL$ answers where a followed redirect chain ended" T-LABEL
   LAST-STATUS @ 200 T=
   chain CURL:EFFECTIVE-URL$ PATH-HELLO$ URL-FOR T$=
   chain CURL:CLEANUP
   PATH-HELLO$ GET-READY {: plain:CURL:handle :}
   plain BODY-CAP >LEN FETCH
   s" EFFECTIVE-URL$ answers a plain reply's own address" T-LABEL
   LAST-STATUS @ 200 T=
   plain CURL:EFFECTIVE-URL$ PATH-HELLO$ URL-FOR T$=
   plain CURL:CLEANUP
   PATH-CHAIN-A$ GET-READY {: direct:CURL:handle :}
   direct BODY-CAP >LEN FETCH
   s" EFFECTIVE-URL$ answers an unfollowed redirect's own address" T-LABEL
   LAST-STATUS @ 302 T=
   direct CURL:EFFECTIVE-URL$ PATH-CHAIN-A$ URL-FOR T$=
   direct CURL:CLEANUP ;


\ Pinned class (Linux, Windows; curl.f's header says why): libcurl 8.24's
\ header block rules, and the impersonating 8.23's beside them.
HB-TARGET-MACOS? 0= [if]
\ libcurl 8.24 refuses a header block a CR-led line ends; the impersonating
\ library, curl 8.23, reads the line as the block's end.
: TEST-CR-END ( -- )
   PATH-CR-END$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a header block ended by a CR-led line fails as CURLE_WEIRD_SERVER_REPLY" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 8 T=
   HB-TARGET-LINUX? if
      OPEN-IMPERSONATING {: chrome:CURL:handle :}
      chrome PATH-CR-END$ URL-FOR CURL:URL! EXPECT-OK
      chrome BODY-CAP >LEN FETCH
      s" an impersonating handle reads a CR-led line as its header block's end" T-LABEL
      LAST-KIND @ KIND-RESPONSE T=
      LAST-STATUS @ 200 T=
      BODY$ CR-BODY$ T$=
      chrome CR-END$ HEADER-EXACT
      chrome CURL:CLEANUP
   then ;


\ Both libraries join an obs-fold to its field line before the header callback.
: TEST-FOLD-BLANK ( -- )
   PATH-FOLD-BLANK$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" a blank obs-fold adds nothing and trailing blanks go" T-LABEL
   subject FOLD-JOINED$ HEADER-EXACT
   subject CURL:CLEANUP
   HB-TARGET-LINUX? if
      PATH-FOLD-BLANK$ IMPERSONATING-GET {: chrome:CURL:handle :}
      chrome BODY-CAP >LEN FETCH
      s" an impersonating handle joins an obs-fold as a plain one does" T-LABEL
      chrome FOLD-JOINED$ HEADER-EXACT
      chrome CURL:CLEANUP
   then ;
[then]
\ System class (macOS): the system libcurl's header block rules.
HB-TARGET-MACOS? [if]
: TEST-CR-END ( -- )
   PATH-CR-END$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" a header block ended by a CR-led line is a response, as libcurl reads it" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ CR-BODY$ T$=
   subject CR-END$ HEADER-EXACT
   subject CURL:CLEANUP ;


: TEST-FOLD-BLANK ( -- )
   PATH-FOLD-BLANK$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" a blank obs-fold adds nothing and trailing blanks go" T-LABEL
   subject FOLD-JOINED$ HEADER-EXACT
   subject CURL:CLEANUP ;
[then]


: CLOSED-HANDLE ( -- CURL:handle )
   s" a free loopback port is found and closed again" T-LABEL
   CLOSED-LISTENER CLOSED-PORT LISTEN-LOOPBACK TTRUE
   CLOSED-LISTENER @ TCP4:>LISTENER
   TCP4:CLOSE-LISTENER SERVER-STATUS
   OPEN-HANDLE {: subject:CURL:handle :}
   subject CLOSED-PORT @ PATH-HELLO$ URL-AT CURL:URL! EXPECT-OK
   subject ;


: TEST-REJECTED ( -- )
   CLOSED-HANDLE {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a port nobody listens on fails as CURLE_COULDNT_CONNECT, lost, not local" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 7 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TTRUE
   LAST-CODE @ CURL:>CODE CURL:LOCAL? TFALSE ;


\ libcurl resolves localhost itself, as ::1 and then 127.0.0.1; the listeners
\ here are on 127.0.0.1 only, so ::1 is refused first.
: LOCALHOST-READY ( n -- CURL:handle ) {: port:n :}
   OPEN-HANDLE {: subject:CURL:handle :}
   SB-RESET
   s" http://localhost:" SB-APPEND
   port FMT:SB-U
   s" /" SB-APPEND
   subject SB$ CURL:URL! EXPECT-OK
   subject ;


\ Whether libcurl's message names the port: 8.5 as ` port N `, 8.23 and 8.24
\ as `:N `.
: NAMES-PORT? ( str n -- bool ) {: cause:str port:n :}
   SB-RESET port FMT:SB-U s"  " SB-APPEND
   cause SB$ STR:CONTAINS? ;


\ Pinned class (Linux, Windows; curl.f's header says why): libcurl 8.24's
\ own errno, the resend's cause and the version check.
HB-TARGET-MACOS? 0= [if]
\ libcurl clears its errno as each transfer starts and keeps the last failing
\ socket call's. It times a stall only once connected, so no slow connect
\ ends the silent one.
: TEST-OS-ERRNO ( -- )
   SILENT-PORT @ LOCALHOST-READY {: silent:CURL:handle :}
   silent 1 LOW-SECONDS CURL:LOW-SPEED! EXPECT-OK
   silent TIME:FOREVER CURL:CONNECT-TIMEOUT! EXPECT-OK
   silent BODY-CAP >LEN FETCH
   s" a timeout after ::1 refused and 127.0.0.1 connected names ::1's errno 111" T-LABEL
   LAST-CODE @ 28 T=
   silent CURL:OS-ERRNO 111 T=
   silent CURL:CLEANUP
   s" a free loopback port is found and closed again" T-LABEL
   CLOSED-LISTENER CLOSED-PORT LISTEN-LOOPBACK TTRUE
   CLOSED-LISTENER @ TCP4:>LISTENER
   TCP4:CLOSE-LISTENER SERVER-STATUS
   CLOSED-PORT @ LOCALHOST-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" localhost refused at every address names errno 111" T-LABEL
   LAST-CODE @ 7 T=
   subject CURL:OS-ERRNO 111 T=
   s" its message names the port no address answered at" T-LABEL
   subject CURL:CAUSE$ CLOSED-PORT @ NAMES-PORT? TTRUE
   subject FILE-URL$ CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a later transfer on the handle that makes no socket names no errno" T-LABEL
   LAST-CODE @ 1 T=
   subject CURL:OS-ERRNO 0 T=
   s" nor the port of the transfer before it" T-LABEL
   subject CURL:CAUSE$ CLOSED-PORT @ NAMES-PORT? TFALSE
   subject CURL:CLEANUP ;


\ libcurl sends a request again on a new connection when its pooled one
\ resets before any reply; /reset resets both.
: TEST-RESEND-ERRNO ( -- )
   PATH-RESET$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" /reset answers its first request" T-LABEL
   LAST-STATUS @ 200 T=
   subject BODY-CAP >LEN FETCH
   s" a reset after libcurl's own resend fails as CURLE_RECV_ERROR, errno 104" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 56 T=
   subject CURL:CONNECTS 1 T=
   subject CURL:OS-ERRNO 104 T=
   subject CURL:CLEANUP ;


: RESEND-CAUSE ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   LAST-STATUS @ 200 T=
   subject BODY-CAP >LEN FETCH
   LAST-CODE @ 52 T=
   subject CURL:CONNECTS 1 T=
   subject CURL:CAUSE$ s" Empty reply" STR:CONTAINS? TTRUE
   subject CURL:CLEANUP ;


\ Both libraries clear a transfer's message as its resend connects, so the
\ message is the resend's, never the reset's that set it off.
: TEST-RESEND-CAUSE ( -- )
   s" a resend's own failure names its cause, not the reset before it" T-LABEL
   PATH-RESET-CLOSED$ GET-READY RESEND-CAUSE
   HB-TARGET-LINUX? if
      s" an impersonating handle's resend names its own cause too" T-LABEL
      PATH-RESET-CLOSED$ IMPERSONATING-GET RESEND-CAUSE
   then ;


\ The library opened against its own pin and against another, whose
\ E-VERSION names both versions.
: TEST-VERSION ( -- )
   s" the library opened is the version pinned" T-LABEL
   [: CURL-TEST:PINNED CURL-TEST:CHECK-AGAINST ;] catch 0 T=
   s" a library of another version than pinned throws E-VERSION naming both" T-LABEL
   [: $080500 CURL-TEST:CHECK-AGAINST ;] catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   code CURL:E-VERSION T=
   why s" libcurl 8.24.0 opened where 8.5.0 is pinned" STR:CONTAINS? TTRUE ;
[then]
\ System class (macOS): the errno curl.f marks and settles.
HB-TARGET-MACOS? [if]
\ libcurl keeps its errno across a handle's transfers and never clears it. It
\ times a stall only once connected, so no slow connect ends the silent one.
: TEST-OS-ERRNO ( -- )
   SILENT-PORT @ LOCALHOST-READY {: silent:CURL:handle :}
   silent 1 LOW-SECONDS CURL:LOW-SPEED! EXPECT-OK
   silent TIME:FOREVER CURL:CONNECT-TIMEOUT! EXPECT-OK
   silent BODY-CAP >LEN FETCH
   s" a timeout after ::1 refused and 127.0.0.1 connected names no errno" T-LABEL
   LAST-CODE @ 28 T=
   silent CURL:OS-ERRNO 0 T=
   silent CURL:CLEANUP
   s" a free loopback port is found and closed again" T-LABEL
   CLOSED-LISTENER CLOSED-PORT LISTEN-LOOPBACK TTRUE
   CLOSED-LISTENER @ TCP4:>LISTENER
   TCP4:CLOSE-LISTENER SERVER-STATUS
   CLOSED-PORT @ LOCALHOST-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" localhost refused at every address names errno 111" T-LABEL
   LAST-CODE @ 7 T=
   subject CURL:OS-ERRNO 111 T=
   s" its message names the port no address answered at" T-LABEL
   subject CURL:CAUSE$ CLOSED-PORT @ NAMES-PORT? TTRUE
   subject FILE-URL$ CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a later transfer on the handle that makes no socket names no errno" T-LABEL
   LAST-CODE @ 1 T=
   subject CURL:OS-ERRNO 0 T=
   s" nor the port of the transfer before it" T-LABEL
   subject CURL:CAUSE$ CLOSED-PORT @ NAMES-PORT? TFALSE
   subject CURL:CLEANUP ;
[then]


: TEST-MALFORMED ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" http://[" CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a malformed URL fails as CURLE_URL_MALFORMAT, neither lost nor local" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 3 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TFALSE
   LAST-CODE @ CURL:>CODE CURL:LOCAL? TFALSE
   s" success is neither lost nor local" T-LABEL
   0 CURL:>CODE CURL:LOST? TFALSE
   0 CURL:>CODE CURL:LOCAL? TFALSE ;


\ Pinned class (Linux, Windows; curl.f's header says why): libcurl 8.24's
\ codes for a refused tunnel, and REJECTED-RC's count of connections.
HB-TARGET-MACOS? 0= [if]
\ libcurl names a proxy it cannot read whole, its password included.
\ The handle's proxy is this server, named by host, which answers CONNECT to
\ the target as ROUTE says; each refusal fails the transfer with code.
: TUNNEL-VIA ( CURL:handle str str n -- )
   {: subject:CURL:handle target:str host:str code:n :}
   SB-RESET
   s" https://" SB-APPEND
   target SB-APPEND
   s" /" SB-APPEND
   subject SB$ CURL:URL! EXPECT-OK
   SB-RESET
   s" http://" SB-APPEND
   host SB-APPEND
   s" :" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   subject SB$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ code T=
   subject CURL:RESPONSE-STATUS 0 T= ;

: TUNNEL-FETCH ( CURL:handle str n -- ) {: subject:CURL:handle target:str code:n :}
   subject target s" 127.0.0.1" code TUNNEL-VIA ;


\ The proxy at localhost: the check rejected ::1, and 127.0.0.1 connected
\ and refused the tunnel, which is the proxy's failure and not the check's.
: TEST-TUNNEL-REJECTED ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   s" a refused tunnel after a rejected address is 7, not NOT-PUBLIC" T-LABEL
   CURL-TEST:REJECT-V6
   [: subject TUNNEL-AUTH$ s" localhost" 7 TUNNEL-VIA ;]
   [: CURL-TEST:CHECK-RESTORE ;] finally
   CURL-TEST:V6-REJECTS 0 > TTRUE
   subject CURL:CONNECTS 1 T=
   subject CURL:CONNECT-STATUS 407 T=
   subject CURL:CLEANUP ;


\ libcurl counts a transfer's connections across its redirects: the first hop
\ connected to 127.0.0.1, and the check rejected the ::1 its 302 named.
: TEST-REDIRECT-REJECTED ( -- )
   PATH-TO-V6$ GET-READY {: subject:CURL:handle :}
   subject true CURL:FOLLOW! EXPECT-OK
   CURL-TEST:REJECT-V6
   [: subject BODY-CAP >LEN FETCH ;]
   [: CURL-TEST:CHECK-RESTORE ;] finally
   s" a redirect to a rejected address after a connected hop is NOT-PUBLIC" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ CURL:NOT-PUBLIC CURL:CODE>N T=
   CURL-TEST:V6-REJECTS 0 > TTRUE
   subject CURL:CONNECTS 1 T=
   subject CURL:CLEANUP ;


\ One handle runs every case, so each answer is its last transfer's alone. A
\ refused CONNECT fails as CURLE_COULDNT_CONNECT, one closed unanswered as
\ CURLE_RECV_ERROR.
: TEST-CONNECT-STATUS ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject TUNNEL-AUTH$ 7 TUNNEL-FETCH
   s" CONNECT-STATUS answers a proxy's 407 to CONNECT" T-LABEL
   subject CURL:CONNECT-STATUS 407 T=
   subject TUNNEL-GATEWAY$ 7 TUNNEL-FETCH
   s" CONNECT-STATUS answers a proxy's 502 to CONNECT" T-LABEL
   subject CURL:CONNECT-STATUS 502 T=
   subject TUNNEL-CLOSED$ 56 TUNNEL-FETCH
   s" CONNECT-STATUS is 0 when the proxy closed CONNECT unanswered" T-LABEL
   subject CURL:CONNECT-STATUS 0 T=
   subject TUNNEL-AUTH$ 7 TUNNEL-FETCH
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" CONNECT-STATUS is 0 for a direct request" T-LABEL
   LAST-STATUS @ 200 T=
   subject CURL:CONNECT-STATUS 0 T=
   subject CURL:CLEANUP ;
[then]
\ System class (macOS): a code the system libcurl's version picks.
HB-TARGET-MACOS? [if]
\ libcurl names a proxy it cannot read whole, its password included.
\ The handle's proxy is this server, which answers CONNECT to the target as
\ ROUTE says; each refusal fails the transfer, with a code libcurl's version
\ picks (CURLE_RECV_ERROR in 8.5, CURLE_COULDNT_CONNECT in 8.23).
: TUNNEL-FETCH ( CURL:handle str -- ) {: subject:CURL:handle target:str :}
   SB-RESET
   s" https://" SB-APPEND
   target SB-APPEND
   s" /" SB-APPEND
   subject SB$ CURL:URL! EXPECT-OK
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   LAST-CODE @ 0<> TTRUE
   subject CURL:RESPONSE-STATUS 0 T= ;


\ One handle runs every case, so each answer is its last transfer's alone.
: TEST-CONNECT-STATUS ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject TUNNEL-AUTH$ TUNNEL-FETCH
   s" CONNECT-STATUS answers a proxy's 407 to CONNECT" T-LABEL
   subject CURL:CONNECT-STATUS 407 T=
   subject TUNNEL-GATEWAY$ TUNNEL-FETCH
   s" CONNECT-STATUS answers a proxy's 502 to CONNECT" T-LABEL
   subject CURL:CONNECT-STATUS 502 T=
   subject TUNNEL-CLOSED$ TUNNEL-FETCH
   s" CONNECT-STATUS is 0 when the proxy closed CONNECT unanswered" T-LABEL
   subject CURL:CONNECT-STATUS 0 T=
   subject TUNNEL-AUTH$ TUNNEL-FETCH
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" CONNECT-STATUS is 0 for a direct request" T-LABEL
   LAST-STATUS @ 200 T=
   subject CURL:CONNECT-STATUS 0 T=
   subject CURL:CLEANUP ;
[then]


\ Pinned class (Linux, Windows; curl.f's header says why): the handle's answer
\ is want, since the version check passed only a pinned library, which is
\ later than 8.7.0.
HB-TARGET-MACOS? 0= [if]
: USED-PROXY-IS ( CURL:handle bool -- ) {: subject:CURL:handle want:bool :}
   subject CURL:USED-PROXY? want if TTRUE else TFALSE then ;
[then]
\ System class (macOS): the handle's answer is want, or E-VERSION from a system
\ library older than 8.7.0, which has none.
HB-TARGET-MACOS? [if]
: USED-PROXY-IS ( CURL:handle bool -- ) {: subject:CURL:handle want:bool :}
   [: subject CURL:USED-PROXY? want if TTRUE else TFALSE then ;] catch
   {: code:n :}
   code 0<> if code CURL:E-VERSION T= then ;
[then]


\ One handle runs every case, so each answer is its last transfer's alone: the
\ named origin direct, then through the proxy, then loopback past the proxy
\ still set; the proxy's body tells each route.
: TEST-USED-PROXY ( -- )
   PATH-HELLO$ NAMED-READY {: subject:CURL:handle :}
   subject s" " CURL:PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" USED-PROXY? is false for a request with no proxy" T-LABEL
   BODY$ HELLO$ T$=
   subject false USED-PROXY-IS
   subject PROXY-URL$ CURL:PROXY! EXPECT-OK
   subject s" " CURL:NO-PROXY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" USED-PROXY? is true for a request the proxy carried" T-LABEL
   BODY$ PROXY-BODY$ T$=
   subject true USED-PROXY-IS
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" USED-PROXY? is false for loopback reached past PROXY!'s proxy" T-LABEL
   BODY$ HELLO$ T$=
   subject false USED-PROXY-IS
   subject CURL:CLEANUP ;


: TEST-PROXY-CAUSE ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" http://user:secret@proxy.invalid:99999999" CURL:PROXY! EXPECT-OK
   subject s" http://origin.invalid/" CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" an unreadable proxy's password is in no message" T-LABEL
   LAST-CODE @ 5 T=
   subject CURL:CAUSE$ s" " T$=
   subject CURL:CLEANUP ;


\ A proxy whose URL carries user:secret.
: CREDENTIAL-PROXY$ ( -- str )
   SB-RESET
   s" http://user:secret@127.0.0.1:" SB-APPEND
   SERVER-PORT @ FMT:SB-U
   SB$ ;


: PROXY-AUTH-FETCH ( str -- ) {: url:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject CREDENTIAL-PROXY$ CURL:PROXY! EXPECT-OK
   subject CURL:PROXY-AUTH-ANY! EXPECT-OK
   subject url CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


\ The 407 count shows that the challenged request carried no credentials.
: TEST-PROXY-AUTH ( -- )
   PROXY-OPEN-URL$ PROXY-AUTH-FETCH
   s" PROXY-AUTH-ANY! sends a proxy that never asks no credentials" T-LABEL
   LAST-STATUS @ 200 T=
   BODY$ s" none" T$=
   PROXY-CHALLENGES atomic@ {: before:n :}
   PROXY-CHALLENGE-URL$ PROXY-AUTH-FETCH
   s" PROXY-AUTH-ANY! sends Basic credentials once a proxy's 407 asks" T-LABEL
   LAST-STATUS @ 200 T=
   BODY$ s" basic" T$=
   PROXY-CHALLENGES atomic@ before - 1 T= ;


\ Pinned class (Linux, Windows; curl.f's header says why): the codes the pinned
\ libraries fail with and a version that answers PROXY-AUTH-USED.
HB-TARGET-MACOS? 0= [if]
\ A transfer to target through the credential proxy under PROXY-AUTH-ANY!
\ fails as CURLE_RECV_ERROR after the proxy's 407 to CONNECT.
: AUTH-TUNNEL ( CURL:handle str -- ) {: subject:CURL:handle target:str :}
   SB-RESET
   s" https://" SB-APPEND
   target SB-APPEND
   s" /" SB-APPEND
   subject SB$ CURL:URL! EXPECT-OK
   subject CREDENTIAL-PROXY$ CURL:PROXY! EXPECT-OK
   subject CURL:PROXY-AUTH-ANY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 56 T=
   subject CURL:CONNECT-STATUS 407 T= ;


\ The lost authenticated CONNECT and the cut 407 both fail 56 with
\ CONNECT-STATUS 407; PROXY-AUTH-USED answers 1, CURLAUTH_BASIC, for the
\ first, whose CONNECT sent Basic credentials, and 0 for the second, whose 407
\ answered a CONNECT without them. The first handle's direct fetch then shows
\ the answer is its last transfer's.
: TEST-PROXY-AUTH-USED ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   s" PROXY-AUTH-USED is Basic for an authenticated CONNECT lost after a 407" T-LABEL
   subject TUNNEL-LOST$ AUTH-TUNNEL
   subject CURL:PROXY-AUTH-USED 1 T=
   subject s" " CURL:PROXY! EXPECT-OK
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" PROXY-AUTH-USED is 0 for a request with no proxy" T-LABEL
   LAST-STATUS @ 200 T=
   subject CURL:PROXY-AUTH-USED 0 T=
   subject CURL:CLEANUP
   OPEN-HANDLE {: cut:CURL:handle :}
   s" PROXY-AUTH-USED is 0 for a 407 to CONNECT cut past its status line" T-LABEL
   cut TUNNEL-CUT$ AUTH-TUNNEL
   cut CURL:PROXY-AUTH-USED 0 T=
   cut CURL:CLEANUP ;
[then]


: RETHROW ( n -- ) dup 0= if drop exit then throw ;

: AWAIT-END ( ^n -- )
   [: dup TASK:DONE? ;] TEST-WAIT:POLL
   TASK:THROW@ RETHROW ;


\ want more bytes of the socks5 greeting, after those PLAIN-BUF holds.
: GREETING-READ ( TCP4:connection n -- bool ) {: conn:TCP4:connection want:n :}
   conn PLAIN-BUF GREETING-U @ + want TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF BLEN>N GREETING-U +! true ENDOF
      closed OF drop false ENDOF
      failed OF SERVER-FAILED false ENDOF
   ;MATCH ;


\ A socks5 peer reads the client's greeting, its version, method count and
\ methods, into PLAIN-BUF, and refuses every method offered.
: SOCKS-SERVE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 GREETING-U !
   conn 2 GREETING-READ if
      conn PLAIN-BUF 1 + c@ GREETING-READ if
         conn S\" \x05\xFF" TCP4:WRITE SERVER-STATUS
      then
   then
   conn TCP4:CLOSE PEER-STATUS ;


: SOCKS-ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   conn SOCKS-SERVE ;


: SOCKS-WORK ( -- )
   PLAIN-LISTENER @ TCP4:>LISTENER {: listener:TCP4:listener :}
   listener TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF SOCKS-ACCEPTED ENDOF
      failed OF SERVER-FAILED ENDOF
   ;MATCH
   listener TCP4:CLOSE-LISTENER SERVER-STATUS ;


\ socks5h, so the name goes to the proxy: under socks5 libcurl resolves
\ origin.invalid itself and fails before the greeting.
: SOCKS-PROXY$ ( -- str )
   SB-RESET
   s" socks5h://user:secret@127.0.0.1:" SB-APPEND
   PLAIN-PORT @ FMT:SB-U
   SB$ ;


\ One request through the socks5 peer, whose greeting lands in PLAIN-BUF.
: SOCKS-FETCH ( CURL:handle -- ) {: subject:CURL:handle :}
   s" a listener for the socks5 peer opens on loopback" T-LABEL
   PLAIN-LISTENER PLAIN-PORT LISTEN-LOOPBACK TTRUE
   ['] SOCKS-WORK PLAIN-TASK TASK:ACTIVATE
   subject SOCKS-PROXY$ CURL:PROXY! EXPECT-OK
   subject s" http://origin.invalid/" CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   PLAIN-TASK AWAIT-END PLAIN-TASK TASK:KILL ;


\ The greeting is version 5 and two methods, no authentication and
\ user/password, on a new handle and after RESET. By default libcurl on
\ Windows, built with SSPI, offers GSS-API, method 1, too, which DEFAULTS turns
\ off; the pinned Linux library has no GSS-API.
: TEST-SOCKS5-AUTH ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject SOCKS-FETCH
   s" a socks5 proxy with credentials is offered methods 0 and 2 alone" T-LABEL
   PLAIN-BUF GREETING-U @ >str S\" \x05\x02\x00\x02" T$=
   subject CURL:RESET EXPECT-OK
   subject SOCKS-FETCH
   subject CURL:CLEANUP
   s" ... and still after RESET" T-LABEL
   PLAIN-BUF GREETING-U @ >str S\" \x05\x02\x00\x02" T$= ;


: PLAIN-ANSWER$ ( -- str )
   S\" HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n" ;


\ The client hello is read before the answer goes, so the close that follows
\ leaves no unread bytes to turn it into a reset.
: PLAIN-SERVE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn PLAIN-BUF REQ-CAP TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF drop conn PLAIN-ANSWER$ TCP4:WRITE SERVER-STATUS ENDOF
      closed OF drop ENDOF
      failed OF SERVER-FAILED ENDOF
   ;MATCH
   conn TCP4:CLOSE PEER-STATUS ;


: PLAIN-ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   conn PLAIN-SERVE ;


: PLAIN-WORK ( -- )
   PLAIN-LISTENER @ TCP4:>LISTENER {: listener:TCP4:listener :}
   listener TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF PLAIN-ACCEPTED ENDOF
      failed OF SERVER-FAILED ENDOF
   ;MATCH
   listener TCP4:CLOSE-LISTENER SERVER-STATUS ;


\ libcurl gives 35 for a rejected TLS handshake, such as this plain HTTP answer, as
\ for one cut off; neither sent the request, so LOST? takes both.
: TEST-TLS-PLAIN ( -- )
   s" a listener for the plain peer opens on loopback" T-LABEL
   PLAIN-LISTENER PLAIN-PORT LISTEN-LOOPBACK TTRUE
   ['] PLAIN-WORK PLAIN-TASK TASK:ACTIVATE
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https" PLAIN-PORT @ s" /" SCHEME-URL CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   PLAIN-TASK AWAIT-END PLAIN-TASK TASK:KILL
   s" a plain HTTP answer to a TLS handshake fails as CURLE_SSL_CONNECT_ERROR, lost" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 35 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TTRUE
   LAST-CODE @ CURL:>CODE CURL:LOCAL? TFALSE ;


\ IPv4 as one number, IPv6 as its top and bottom 64 bits.
: V4 ( n -- str ) ADDR-BUF BE:U32! ADDR-BUF 4 >str ;

: V6 ( n n -- str ) {: hi:n lo:n :}
   hi ADDR-BUF BE:U64!  lo ADDR-BUF 8 + BE:U64!
   ADDR-BUF 16 >str ;

: V4-REFUSED ( n -- ) V4 CURL:PUBLIC-ADDRESS? TFALSE ;
: V4-ADMITTED ( n -- ) V4 CURL:PUBLIC-ADDRESS? TTRUE ;
: V6-REFUSED ( n n -- ) V6 CURL:PUBLIC-ADDRESS? TFALSE ;
: V6-ADMITTED ( n n -- ) V6 CURL:PUBLIC-ADDRESS? TTRUE ;


\ Each range's first and last address.
: V4-LOCAL ( -- )
   $00000000 V4-REFUSED  $00FFFFFF V4-REFUSED   \ 0/8
   $0A000000 V4-REFUSED  $0AFFFFFF V4-REFUSED   \ 10/8
   $64400000 V4-REFUSED  $647FFFFF V4-REFUSED   \ 100.64/10
   $7F000000 V4-REFUSED  $7FFFFFFF V4-REFUSED   \ 127/8
   $A9FE0000 V4-REFUSED  $A9FEFFFF V4-REFUSED   \ 169.254/16
   $AC100000 V4-REFUSED  $AC1FFFFF V4-REFUSED   \ 172.16/12
   $C0A80000 V4-REFUSED  $C0A8FFFF V4-REFUSED ; \ 192.168/16


: V4-SET-ASIDE ( -- )
   $C0000000 V4-REFUSED  $C00000FF V4-REFUSED   \ 192.0.0/24
   $C0000200 V4-REFUSED  $C00002FF V4-REFUSED   \ 192.0.2/24
   $C0586300 V4-REFUSED  $C05863FF V4-REFUSED   \ 192.88.99/24
   $C6120000 V4-REFUSED  $C613FFFF V4-REFUSED   \ 198.18/15
   $C6336400 V4-REFUSED  $C63364FF V4-REFUSED   \ 198.51.100/24
   $CB007100 V4-REFUSED  $CB0071FF V4-REFUSED   \ 203.0.113/24
   $E0000000 V4-REFUSED  $EFFFFFFF V4-REFUSED   \ 224/4
   $F0000000 V4-REFUSED  $FFFFFFFF V4-REFUSED ; \ 240/4, broadcast


\ The address on each side of every range, in order.
: V4-BESIDE ( -- )
   $01000000 V4-ADMITTED  $09FFFFFF V4-ADMITTED  $0B000000 V4-ADMITTED
   $643FFFFF V4-ADMITTED  $64800000 V4-ADMITTED  $7EFFFFFF V4-ADMITTED
   $80000000 V4-ADMITTED  $A9FDFFFF V4-ADMITTED  $A9FF0000 V4-ADMITTED
   $AC0FFFFF V4-ADMITTED  $AC200000 V4-ADMITTED  $BFFFFFFF V4-ADMITTED
   $C0000100 V4-ADMITTED  $C00001FF V4-ADMITTED  $C0000300 V4-ADMITTED
   $C05862FF V4-ADMITTED  $C0586400 V4-ADMITTED  $C0A7FFFF V4-ADMITTED
   $C0A90000 V4-ADMITTED  $C611FFFF V4-ADMITTED  $C6140000 V4-ADMITTED
   $C63363FF V4-ADMITTED  $C6336500 V4-ADMITTED  $CB0070FF V4-ADMITTED
   $CB007200 V4-ADMITTED  $DFFFFFFF V4-ADMITTED ;


\ Ranges outside 2000::/3, and the address on each side of 2000::/3.
: V6-OUTSIDE ( -- )
   0 0 V6-REFUSED  0 1 V6-REFUSED  $00FFFFFFFFFFFFFF -1 V6-REFUSED
   $0100000000000000 0 V6-REFUSED  $0100000000000000 -1 V6-REFUSED
   $0064FF9B00010000 0 V6-REFUSED  $0064FF9B0001FFFF -1 V6-REFUSED
   $1FFFFFFFFFFFFFFF -1 V6-REFUSED  $4000000000000000 0 V6-REFUSED
   $5F00000000000000 0 V6-REFUSED  $5F00FFFFFFFFFFFF -1 V6-REFUSED
   $FC00000000000000 0 V6-REFUSED  $FDFFFFFFFFFFFFFF -1 V6-REFUSED
   $FE80000000000000 0 V6-REFUSED  $FEBFFFFFFFFFFFFF -1 V6-REFUSED
   $FEC0000000000000 0 V6-REFUSED  $FEFFFFFFFFFFFFFF -1 V6-REFUSED
   $FF00000000000000 0 V6-REFUSED  -1 -1 V6-REFUSED ;


\ Ranges inside 2000::/3: 2001::/23 with Teredo's 2001::/32 and the
\ address past Teredo, 2001:db8::/32, 2002::/16 and 3fff::/20.
: V6-SET-ASIDE ( -- )
   $2001000000000000 0 V6-REFUSED  $200101FFFFFFFFFF -1 V6-REFUSED
   $20010000FFFFFFFF -1 V6-REFUSED  $2001000100000000 0 V6-REFUSED
   $20010DB800000000 0 V6-REFUSED  $20010DB8FFFFFFFF -1 V6-REFUSED
   $2002000000000000 0 V6-REFUSED  $2002FFFFFFFFFFFF -1 V6-REFUSED
   $3FFF000000000000 0 V6-REFUSED  $3FFF0FFFFFFFFFFF -1 V6-REFUSED ;


\ 2000::/3's first and last address, the address on each side of the
\ ranges inside it, and one public address.
: V6-BESIDE ( -- )
   $2000000000000000 0 V6-ADMITTED  $3FFFFFFFFFFFFFFF -1 V6-ADMITTED
   $2000FFFFFFFFFFFF -1 V6-ADMITTED  $2001020000000000 0 V6-ADMITTED
   $20010DB7FFFFFFFF -1 V6-ADMITTED  $20010DB900000000 0 V6-ADMITTED
   $2001FFFFFFFFFFFF -1 V6-ADMITTED  $2003000000000000 0 V6-ADMITTED
   $3FFEFFFFFFFFFFFF -1 V6-ADMITTED  $3FFF100000000000 0 V6-ADMITTED
   $2606470000000000 $1111 V6-ADMITTED ;


\ ::ffff:0:0/96 mapped: its first and last address, those on each side,
\ and over a private and a public IPv4 address.
: V6-MAPPED ( -- )
   0 $0000FFFF00000000 V6-REFUSED  0 $0000FFFFFFFFFFFF V6-REFUSED
   0 $0000FFFE08080808 V6-REFUSED  0 $0001000008080808 V6-REFUSED
   0 $0000FFFF0A000001 V6-REFUSED  0 $0000FFFF7F000001 V6-REFUSED
   0 $0000FFFF08080808 V6-ADMITTED ;


\ 64:ff9b::/96 NAT64 the same way, and ::a.b.c.d, which carries no address.
: V6-NAT64 ( -- )
   $0064FF9B00000000 0 V6-REFUSED  $0064FF9B00000000 $FFFFFFFF V6-REFUSED
   $0064FF9AFFFFFFFF -1 V6-REFUSED
   $0064FF9B00000000 $0000000108080808 V6-REFUSED
   $0064FF9B00000000 $0A000001 V6-REFUSED
   $0064FF9B00000000 $C0A80101 V6-REFUSED
   $0064FF9B00000000 $08080808 V6-ADMITTED
   0 $0A000001 V6-REFUSED  0 $08080808 V6-REFUSED ;


: TEST-PUBLIC-ADDRESS ( -- )
   s" no address of an IPv4 range that is not public is public" T-LABEL
   V4-LOCAL V4-SET-ASIDE
   s" the IPv4 addresses beside each range are public" T-LABEL
   V4-BESIDE
   s" no IPv6 address outside 2000::/3 is public" T-LABEL
   V6-OUTSIDE
   s" no address of a range set aside inside 2000::/3 is public" T-LABEL
   V6-SET-ASIDE
   s" the rest of 2000::/3 is public" T-LABEL
   V6-BESIDE
   s" a mapped address is as public as its IPv4 address" T-LABEL
   V6-MAPPED
   s" a NAT64 address is as public as its IPv4 address" T-LABEL
   V6-NAT64
   s" bytes of neither address length are not public" T-LABEL
   s" " CURL:PUBLIC-ADDRESS? TFALSE
   s" abcde" CURL:PUBLIC-ADDRESS? TFALSE ;


: PUBLIC-READY ( str -- CURL:handle ) {: url:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject url CURL:URL! EXPECT-OK
   subject CURL:PUBLIC-ONLY! EXPECT-OK
   subject ;


: PUBLIC-FETCH ( str -- ) PUBLIC-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


: GATE-URL ( str -- str ) {: host:str :}
   SB-RESET
   s" https://" SB-APPEND  host SB-APPEND  s" :" SB-APPEND
   PLAIN-PORT @ FMT:SB-U  s" /" SB-APPEND
   SB$ ;


: REFUSED-AS-NOT-PUBLIC ( -- )
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ CURL:NOT-PUBLIC CURL:CODE>N T=
   UNTOUCHED? TTRUE ;


\ The plain peer answers the first connection it accepts; this one sends
\ nothing, so a peer still waiting ends.
: GATE-WAKE ( -- )
   LOOPBACK TCP4:ADDRESS PLAIN-PORT @ TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE PEER-STATUS ENDOF
      failed OF drop ENDOF
   ;MATCH ;


\ The plain peer listens on the loopback port: a connection to it would end
\ as CURLE_SSL_CONNECT_ERROR, and only the check answers NOT-PUBLIC.
: PUBLIC-LOOPBACK ( -- )
   s" a listener for the plain peer opens on loopback again" T-LABEL
   PLAIN-LISTENER PLAIN-PORT LISTEN-LOOPBACK TTRUE
   ['] PLAIN-WORK GATE-TASK TASK:ACTIVATE
   s" 127.0.0.1" GATE-URL PUBLIC-FETCH
   s" PUBLIC-ONLY! refuses a loopback address before it connects" T-LABEL
   REFUSED-AS-NOT-PUBLIC
   s" localhost" GATE-URL PUBLIC-FETCH
   s" PUBLIC-ONLY! refuses a name that resolves to loopback" T-LABEL
   REFUSED-AS-NOT-PUBLIC
   s" [::1]" GATE-URL PUBLIC-FETCH
   s" PUBLIC-ONLY! refuses the IPv6 loopback address" T-LABEL
   REFUSED-AS-NOT-PUBLIC
   GATE-WAKE
   GATE-TASK AWAIT-END GATE-TASK TASK:KILL ;


\ FOLLOW! before PUBLIC-ONLY! asks for the redirect PUBLIC-ONLY! turns off.
: PUBLIC-REDIRECT ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject PATH-REDIRECT$ URL-FOR CURL:URL! EXPECT-OK
   subject true CURL:FOLLOW! EXPECT-OK
   subject CURL:PUBLIC-ONLY! EXPECT-OK
   subject CURL-TEST:LOOPBACK-ADMIT EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" PUBLIC-ONLY! follows no redirect" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 302 T= ;


: TEST-PUBLIC-ONLY ( -- )
   PATH-HELLO$ URL-FOR PUBLIC-FETCH
   s" PUBLIC-ONLY! rejects an http:// URL before anything opens" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 1 T=
   UNTOUCHED? TTRUE
   PUBLIC-LOOPBACK
   s" NOT-PUBLIC is neither lost nor local and has its own text" T-LABEL
   CURL:NOT-PUBLIC CURL:LOST? TFALSE
   CURL:NOT-PUBLIC CURL:LOCAL? TFALSE
   CURL:NOT-PUBLIC CURL:ERROR$ s" Address not public" T$=
   PUBLIC-REDIRECT ;


: NET-TESTS? ( -- bool )
   s" HABU_NET_TESTS" GETENV drop s" 1" STR:= ;


60 constant CURLE-UNVERIFIED            \ CURLE_PEER_FAILED_VERIFICATION

: PEER-REFUSED ( CURL:handle -- )
   BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ CURLE-UNVERIFIED T= ;


HB-TARGET-WINDOWS? 0= [if]
\ TEST-TLS-PEER's server on loopback, by the host's name or address.
: PEER-URL! ( CURL:handle str -- ) {: subject:CURL:handle host:str :}
   SB-RESET
   s" https://" SB-APPEND  host SB-APPEND
   s" :" SB-APPEND  TEST-TLS-PEER:PORT FMT:SB-U  s" /" SB-APPEND
   subject SB$ CURL:URL! EXPECT-OK ;


\ The handle under the CA in the scratch directory's file.
: PEER-CA! ( CURL:handle str -- ) {: subject:CURL:handle name:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   name TEST-TLS-PEER:IN-DIR v FS:READ-FILE+ TTRUE
   subject v VEC:BYTES CURL:CA! EXPECT-OK
   v VEC:DELETE ;


\ The peer trusted, under the CA it signs with.
: PEER-READY ( -- CURL:handle )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" localhost" PEER-URL!
   subject s" ca.pem" PEER-CA!
   subject ;


: PEER-ANSWERS ( CURL:handle -- )
   BODY-CAP >LEN FETCH
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


\ One handle throughout, so each answer is the last CA!'s alone.
: PEER-CA ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" localhost" PEER-URL!
   s" a server whose issuer the system's store lacks is refused" T-LABEL
   subject PEER-REFUSED
   s" CA! makes its issuer trusted" T-LABEL
   subject s" ca.pem" PEER-CA!  subject PEER-ANSWERS
   s" a server under CA! is refused by a name not its certificate's" T-LABEL
   subject s" 127.0.0.1" PEER-URL!  subject PEER-REFUSED
   subject s" localhost" PEER-URL!
   s" another CA! replaces the one before" T-LABEL
   subject s" other.pem" PEER-CA!  subject PEER-REFUSED
   subject s" ca.pem" PEER-CA!  subject PEER-ANSWERS
   s" an empty CA! takes the issuer away" T-LABEL
   subject s" " CURL:CA! EXPECT-OK  subject PEER-REFUSED
   subject CURL:CLEANUP ;


\ The handle under the proxy CA in the scratch directory's file.
: PEER-PROXY-CA! ( CURL:handle str -- ) {: subject:CURL:handle name:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   name TEST-TLS-PEER:IN-DIR v FS:READ-FILE+ TTRUE
   subject v VEC:BYTES CURL:PROXY-CA! EXPECT-OK
   v VEC:DELETE ;


\ The peer as an https:// proxy, by its certificate's name, for an http://
\ origin only a proxy reaches; s_server answers the forwarded GET itself.
\ NO-PROXY! of nothing keeps no_proxy and NO_PROXY from sending it direct.
: PEER-PROXY! ( CURL:handle -- ) {: subject:CURL:handle :}
   SB-RESET  s" https://localhost:" SB-APPEND  TEST-TLS-PEER:PORT FMT:SB-U
   subject SB$ CURL:PROXY! EXPECT-OK
   subject s" " CURL:NO-PROXY! EXPECT-OK
   subject PROXY-OPEN-URL$ CURL:URL! EXPECT-OK ;


\ One handle throughout, so each answer is the last PROXY-CA!'s alone.
: PEER-PROXY-CA ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject PEER-PROXY!
   s" an https proxy whose issuer the system's store lacks is refused" T-LABEL
   subject PEER-REFUSED
   s" CA! of the proxy's issuer leaves the proxy refused" T-LABEL
   subject s" ca.pem" PEER-CA!  subject PEER-REFUSED
   s" PROXY-CA! makes the proxy's issuer trusted" T-LABEL
   subject s" ca.pem" PEER-PROXY-CA!  subject PEER-ANSWERS
   s" an empty PROXY-CA! takes the proxy's issuer away" T-LABEL
   subject s" " CURL:PROXY-CA! EXPECT-OK  subject PEER-REFUSED
   subject CURL:CLEANUP ;


\ Without its directory of CAs libcurl has only the bundle CA! keeps.
: CA-KEEPS-STORE ( -- )
   PEER-READY {: subject:CURL:handle :}
   subject s" https://example.com/" CURL:URL! EXPECT-OK
   s" a public endpoint is trusted beside CA!'s certificates" T-LABEL
   subject PEER-ANSWERS
   subject CURL-TEST:NO-CA-DIR EXPECT-OK
   subject PEER-ANSWERS
   subject CURL:CLEANUP ;


: PEER-PUBLIC ( -- )
   PEER-READY {: subject:CURL:handle :}
   subject CURL:PUBLIC-ONLY! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" PUBLIC-ONLY! refuses the loopback TLS peer" T-LABEL
   REFUSED-AS-NOT-PUBLIC ;


: PEER-DIRECT ( -- )
   PEER-READY {: subject:CURL:handle :}
   subject CURL:HTTPS-DIRECT! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" HTTPS-DIRECT! reaches the loopback TLS peer" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


: IMPERSONATING-READY ( -- CURL:handle )
   OPEN-IMPERSONATING {: subject:CURL:handle :}
   subject s" localhost" PEER-URL!
   subject s" ca.pem" PEER-CA!
   subject ;


\ s_server's status page names the groups the ClientHello offered: OpenSSL
\ offers the ffdhe ones, a Chrome never does.
: FFDHE? ( str -- bool ) s" ffdhe" STR:CONTAINS? ;


\ s_server's status page lists the ClientHello's groups in order: BoringSSL's
\ own list and OpenSSL's start with x25519, a Chrome's with a GREASE value.
: X25519-FIRST? ( str -- bool ) s" Supported groups: x25519" STR:CONTAINS? ;


: PEER-200 ( CURL:fetch-result -- )
   RECORD-RESULT
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


\ An impersonating and a plain transfer in flight at once, on the loop. The
\ peer answers one connection at a time, so v has room for the whole answer:
\ a transfer whose block is full waits for its owner, here awaiting the other.
: PEER-PAIR ( CURL:handle CURL:handle ^VEC:vector<u8> -- )
   {: chrome:CURL:handle plain:CURL:handle v:^ :}
   RESULT-RESET
   chrome BODY-CAP >LEN BODY CURL:START EXPECT-OK
   plain BODY-CAP >LEN v CURL:START EXPECT-OK
   s" an impersonating transfer beside a plain one answers" T-LABEL
   chrome CURL:AWAIT PEER-200
   s" its ClientHello's groups start as a Chrome's" T-LABEL
   BODY$ X25519-FIRST? TFALSE
   s" the plain transfer beside it offers OpenSSL's groups" T-LABEL
   plain CURL:AWAIT PEER-200
   v VEC:BYTES FFDHE? TTRUE ;


\ Impersonating transfers in flight at once, past the descriptors the loop's
\ first ask has room for; each v has room for the whole answer, as in
\ PEER-PAIR. The last started is awaited first, the rest on the way back.
: PEER-MANY ( n -- ) {: left:n :}
   left 0= if exit then
   IMPERSONATING-READY {: subject:CURL:handle :}
   NEW-VEC {: v:^ :}
   v BODY-CAP VEC:RESERVE
   subject BODY-CAP >LEN v CURL:START EXPECT-OK
   left 1- RECURSE
   subject CURL:AWAIT PEER-200
   v VEC:DELETE
   subject CURL:CLEANUP ;


5000 constant HELLO-MS                  \ under the 9 s and more libcurl waits for a record

: QUIET-DNS$ ( -- str )
   SB-RESET s" 127.0.0.1:" SB-APPEND  QUIET-PORT @ FMT:SB-U  SB$ ;


\ libcurl knows localhost's addresses itself and asks the name server only for
\ its HTTPS record.
: PEER-QUIET-DNS ( -- )
   OPEN-QUIET
   IMPERSONATING-READY {: subject:CURL:handle :}
   subject QUIET-DNS$ CURL-TEST:DNS-SERVER! EXPECT-OK
   subject HELLO-MS >MS CURL:CONNECT-TIMEOUT! EXPECT-OK
   s" an impersonating handle's hello waits for no DNS HTTPS record" T-LABEL
   subject PEER-ANSWERS
   subject CURL:CLEANUP
   CLOSE-QUIET ;


: PEER-IMPERSONATE ( -- )
   s" an unknown browser target is libcurl's 43" T-LABEL
   s" no-such-browser" CURL:IMPERSONATE-INIT MATCH CURL:init-result
      ready OF CURL:CLEANUP 0 ENDOF
      failed OF CURL:CODE>N ENDOF
   ;MATCH 43 T=
   IMPERSONATING-READY {: chrome:CURL:handle :}
   PEER-READY {: plain:CURL:handle :}
   NEW-VEC {: v:^ :}
   v BODY-CAP VEC:RESERVE
   [: chrome plain v PEER-PAIR ;] CURL:WITH-LOOP
   v VEC:DELETE
   plain CURL:CLEANUP
   s" twelve impersonating transfers at once all answer" T-LABEL
   [: 12 PEER-MANY ;] CURL:WITH-LOOP
   s" after RESET the handle impersonates on this task too" T-LABEL
   chrome CURL:RESET EXPECT-OK
   chrome s" localhost" PEER-URL!
   chrome s" ca.pem" PEER-CA!
   RESULT-RESET
   chrome BODY-CAP >LEN BODY CURL:PERFORM PEER-200
   BODY$ X25519-FIRST? TFALSE
   chrome CURL:CLEANUP
   PEER-QUIET-DNS ;


: TEST-PEER ( -- )
   s" habu-curl-tls" TEST-TLS-PEER:SCRATCH
   [: TEST-TLS-PEER:CERTS  false TEST-TLS-PEER:WWW-SERVE
      PEER-PUBLIC PEER-DIRECT PEER-CA PEER-PROXY-CA
      HB-TARGET-LINUX? if PEER-IMPERSONATE then
      NET-TESTS? if CA-KEEPS-STORE then ;]
   [: TEST-TLS-PEER:CLEAN ;] finally ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-PEER ( -- ) ;
[then]


\ FOLLOW! before HTTPS-DIRECT! asks for the redirect HTTPS-DIRECT! turns off.
: TEST-HTTPS-DIRECT ( -- )
   OPEN-HANDLE {: plain:CURL:handle :}
   plain PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   plain CURL:HTTPS-DIRECT! EXPECT-OK
   plain BODY-CAP >LEN FETCH
   plain CURL:CLEANUP
   s" HTTPS-DIRECT! rejects an http:// URL before anything opens" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 1 T=
   UNTOUCHED? TTRUE
   OPEN-HANDLE {: subject:CURL:handle :}
   subject PATH-REDIRECT$ URL-FOR CURL:URL! EXPECT-OK
   subject true CURL:FOLLOW! EXPECT-OK
   subject CURL:HTTPS-DIRECT! EXPECT-OK
   subject CURL-TEST:HTTP-ADMIT EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" HTTPS-DIRECT! follows no redirect" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 302 T= ;


\ A client its ceiling ended can return while the serial server still drains
\ and closes that connection, so the next timed case waits for this answer: the
\ server answers a request made now only once it is done with every earlier one.
: SERVER-BARRIER ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" the serial server answers after a transfer its ceiling ended" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


\ The ceiling TIMEOUT! sets can also fire before the request is sent, when the
\ scheduler holds the client that long, so whether the request arrived is found
\ out after the barrier, not assumed.
: DRIBBLE-CEILING ( -- )
   SERVER-HITS atomic@ {: before:n :}
   PATH-DRIBBLE$ GET-READY {: subject:CURL:handle :}
   subject CEILING-MS >MS CURL:TIMEOUT! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a whole-transfer ceiling ends the dribble though it never stalled" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   SERVER-BARRIER
   SERVER-HITS atomic@ before - 1- {: arrived:n :}
   s" the dribble a ceiling ended reached the server at most once" T-LABEL
   arrived 1 <= TTRUE ;


\ The limit is set once the server has sent the whole body, so no byte comes
\ late within it.
: SLOW-PIECE ( -- )
   STREAM-ACK atomic@ 0<> if exit then
   1 STREAM-ACK atomic!
   STREAM-SETTLED
   SLOW-HANDLE @ SLOW-LIMIT @ execute EXPECT-OK ;


: SLOW-WHOLE ( -- )
   LAST-CODE @ 0 T=
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   LAST-LEN @ TWO-U T=
   STREAM-BUF STREAM-U >str {: half:str :}
   BODY$ half STR:STARTS-WITH? TTRUE
   BODY$ half STR:ENDS-WITH? TTRUE ;


: SLOW-FETCH ( [ CURL:handle -- CURL:status ] -- )
   SLOW-LIMIT !
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic!
   PATH-STREAM-TWO$ GET-READY SLOW-HANDLE !
   SLOW-HANDLE @ CURL-TEST:SMALL-PIECES EXPECT-OK
   SLOW-HANDLE @ [: SLOW-PIECE ;] CURL-TEST:SLOW-SPEED EXPECT-OK
   SLOW-HANDLE @ TWO-U >LEN FETCH
   CURL-TEST:FULL-SPEED
   SLOW-HANDLE @ CURL:CLEANUP
   SLOW-WHOLE ;


: SLOW-LOW-SPEED ( -- )
   s" a low-speed limit under a slow transfer's rate lets it finish whole"
   T-LABEL T-LABEL.
   [: LOW-RATE LOW-SECONDS CURL:LOW-SPEED! ;] SLOW-FETCH ;


: ELAPSED-MS ( n -- n ) {: started:n :}
   mono-ns started - TIME:NS-PER-MS / ;


\ libcurl times a limit on its own clock, so half the limit on this one shows
\ the limit, not an immediate failure, ended the transfer.
: LIMIT-REACHED? ( n n -- bool ) {: elapsed:n limit:n :}
   elapsed limit 2 / >= ;


\ A LOW-SPEED! window past any run, whose connect bound is the longest
\ LOW-SPEED! sets.
CURL:MAX-TIMEOUT 1000 / constant FAR-SECONDS


\ The stall path never moves a byte, so only the stall test can end the transfer.
: STALL-LOW-SPEED ( -- )
   PATH-STALL$ GET-READY {: subject:CURL:handle :}
   subject 1 LOW-SECONDS CURL:LOW-SPEED! EXPECT-OK
   mono-ns {: started:n :}
   subject BODY-CAP >LEN FETCH
   started ELAPSED-MS {: elapsed:n :}
   subject CURL:CLEANUP
   s" a stalled transfer ends under the low-speed limit alone" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   elapsed LOW-SECONDS 1000 * LIMIT-REACHED? TTRUE ;


\ https on the silent port: TCP completes but no reply ever ends the TLS
\ handshake, so only the connect-phase bound LOW-SPEED! sets can end it. The
\ bound set before it is far off, so libcurl's 300 s default cannot.
: STALL-CONNECT ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https" SILENT-PORT @ PATH-STALL$ SCHEME-URL CURL:URL! EXPECT-OK
   subject CURL:MAX-TIMEOUT >MS CURL:CONNECT-TIMEOUT! EXPECT-OK
   subject 1 LOW-SECONDS CURL:LOW-SPEED! EXPECT-OK
   mono-ns {: started:n :}
   subject BODY-CAP >LEN FETCH
   started ELAPSED-MS {: elapsed:n :}
   subject CURL:CLEANUP
   s" a stalled TLS handshake ends under the low-speed window" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   elapsed LOW-SECONDS 1000 * LIMIT-REACHED? TTRUE ;


100 constant CONNECT-BOUND-MS            \ under LATE-MS, so the late answer outlasts it

: LATE-ANSWERED ( -- )
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;


\ The same stalled handshake, bounded by CONNECT-TIMEOUT! alone: the FAR-SECONDS
\ bound under it keeps libcurl's 300 s default off.
: STALL-CONNECT-TIMEOUT ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https" SILENT-PORT @ PATH-STALL$ SCHEME-URL CURL:URL! EXPECT-OK
   subject 1 FAR-SECONDS CURL:LOW-SPEED! EXPECT-OK
   subject CONNECT-BOUND-MS >MS CURL:CONNECT-TIMEOUT! EXPECT-OK
   mono-ns {: started:n :}
   subject BODY-CAP >LEN FETCH
   started ELAPSED-MS {: elapsed:n :}
   subject CURL:CLEANUP
   s" a stalled TLS handshake ends under the connect bound" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   elapsed CONNECT-BOUND-MS LIMIT-REACHED? TTRUE
   PATH-LATE$ GET-READY {: late:CURL:handle :}
   late CONNECT-BOUND-MS >MS CURL:CONNECT-TIMEOUT! EXPECT-OK
   late BODY-CAP >LEN FETCH
   \ libcurl counts the bound in real time until the request goes out, so a
   \ starved client can be cut before it sends; only the sent count tells.
   late CURL:SENT {: sent:n :}
   late CURL:CLEANUP
   s" a connect that finished is answered whole past the bound; one the bound cut failed before its request" T-LABEL
   sent 0 > if
      LATE-ANSWERED
   else
      LAST-KIND @ KIND-FAILED T=
      LAST-CODE @ 28 T=
   then ;


: TEST-LOW-SPEED ( -- )
   DRIBBLE-CEILING
   SLOW-LOW-SPEED
   STALL-LOW-SPEED
   STALL-CONNECT
   STALL-CONNECT-TIMEOUT ;


: LATE-FETCH ( ms -- ) {: limit:ms :}
   PATH-LATE$ GET-READY {: subject:CURL:handle :}
   subject limit CURL:TIMEOUT! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP ;


: LATE-PASSED ( -- )
   0 >MS LATE-FETCH
   s" a limit of 0 ends the transfer at once, timed out" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T= ;


\ Linux alone shows which system call a thread is blocked in.
HB-TARGET-LINUX? [if]
10 constant HELD-MS                     \ past the 1 ms a passed window leaves a connect

\ The main thread waits inside its transfer, or AWAIT-END sleeps after it.
: PASS-ENDED ( -- )
   [: TEST-WAIT:MAIN-POLLING? TEST-WAIT:MAIN-ASLEEP? or ;] TEST-WAIT:POLL ;


\ A peer that never answers the handshake and cuts it only while libcurl waits
\ past the window. libcurl reads its clock before the socket, so the cut, code
\ 35, shows only in a transfer still held open by a longer bound.
: CUT-HELD ( -- )
   PASS-ENDED HELD-MS >MS TASK:SLEEP PASS-ENDED
   PLAIN-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER SERVER-STATUS ;


: TEST-CONNECT-WINDOW ( -- )
   s" a listener that holds a TLS handshake opens on loopback" T-LABEL
   PLAIN-LISTENER PLAIN-PORT LISTEN-LOOPBACK TTRUE
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https" PLAIN-PORT @ s" /" SCHEME-URL CURL:URL! EXPECT-OK
   subject 0 >MS CURL:CONNECT-TIMEOUT! EXPECT-OK
   ['] CUT-HELD PLAIN-TASK TASK:ACTIVATE
   subject BODY-CAP >LEN FETCH
   PLAIN-TASK AWAIT-END PLAIN-TASK TASK:KILL
   subject CURL:CLEANUP
   s" a connect bound of 0 ends an unfinished connect, timed out" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T= ;

[then]
HB-TARGET-LINUX? 0= [if]
: TEST-CONNECT-WINDOW ( -- ) ;
[then]


\ The transfer 0 ends may end before its request is sent, so how many arrived
\ is found after the barrier, as DRIBBLE-CEILING finds it.
: TEST-WINDOW ( -- )
   SERVER-HITS atomic@ {: before:n :}
   LATE-PASSED
   SERVER-BARRIER
   SERVER-HITS atomic@ before - 1- {: arrived:n :}
   arrived 1 <= TTRUE
   -1 >MS LATE-FETCH
   s" a negative limit sets none: the late answer completes" T-LABEL
   LATE-ANSWERED
   $80000000 >MS LATE-FETCH
   s" a window past $7FFFFFFF ms keeps its far limit" T-LABEL
   LATE-ANSWERED ;


: TEST-NO-URL ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject HEADER-REJECTED
   subject CURL:CLEANUP
   s" a handle with no URL fails and carries the curl code" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 0 T<> ;


: TEST-FILE-SCHEME ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject FILE-URL$ CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" a file:// URL is rejected and its bytes never reach the buffer" T-LABEL
   FILE$ FS:FILE? TTRUE
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 1 T=
   LAST-CODE @ CURL:>CODE CURL:LOST? TFALSE
   LAST-CODE @ CURL:>CODE CURL:ERROR$ s" Unsupported protocol" T$=
   UNTOUCHED? TTRUE ;


: NULL-HANDLE ( -- )
   CURL:EMPTY-HANDLE CURL:CLEANUP ;


: SPLIT-HEADER ( str -- )
   {: line:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject line CURL:HEADER+ EXPECT-OK
   subject CURL:CLEANUP ;


: EMBEDDED-NUL ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject S\" http://127.0.0.1\x00/evil" CURL:URL! EXPECT-OK
   subject CURL:CLEANUP ;


: LOW-SPEED-RATE ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject -1 LOW-SECONDS CURL:LOW-SPEED! EXPECT-OK
   subject CURL:CLEANUP ;


: LOW-SPEED-WINDOW ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject LOW-RATE OVER-LONG CURL:LOW-SPEED! EXPECT-OK
   subject CURL:CLEANUP ;


\ Zero in both values is libcurl's own spelling for "no stall test at all". The
\ largest window also bounds the connect, in milliseconds past an int's range.
: LOW-SPEED-PAIRS ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject 0 0 CURL:LOW-SPEED! EXPECT-OK
   subject LOW-RATE 30 CURL:LOW-SPEED! EXPECT-OK
   subject LOW-RATE OVER-LONG 1- CURL:LOW-SPEED! EXPECT-OK
   subject CURL:CLEANUP ;


: TEST-REJECTIONS ( -- )
   s" a handle that was never opened is rejected" T-LABEL
   [: NULL-HANDLE ;] CURL:E-STATE TTHROWSQ
   s" a NUL inside a URL is rejected, never silently cut" T-LABEL
   [: EMBEDDED-NUL ;] E-FFI-NUL TTHROWSQ
   s" a CR inside a header line is rejected, never sent as a line of its own" T-LABEL
   [: S\" X-A: 1\rX-B: 2" SPLIT-HEADER ;] CURL:E-OPERAND TTHROWSQ
   s" an LF inside a header line is rejected, never sent as a line of its own" T-LABEL
   [: S\" X-A: 1\nX-B: 2" SPLIT-HEADER ;] CURL:E-OPERAND TTHROWSQ
   s" a low-speed rate below zero is rejected" T-LABEL
   [: LOW-SPEED-RATE ;] CURL:E-OPERAND TTHROWSQ
   s" a low-speed window past the longest is rejected" T-LABEL
   [: LOW-SPEED-WINDOW ;] CURL:E-OPERAND TTHROWSQ
   s" a handle takes the disabling pair, a real one and the largest window" T-LABEL
   LOW-SPEED-PAIRS ;


$10001 constant PAST-TEXT                 \ a byte past 64 KiB: CURL sets no text limit of its own
8000001 constant PAST-CURL-INPUT          \ a byte past libcurl's CURL_MAX_INPUT_LENGTH
43 constant CURLE-BAD-ARGUMENT            \ CURLE_BAD_FUNCTION_ARGUMENT
$61 constant TEXT-BYTE

TEST-ALIGN8
TYPED-VARIABLE LONG-HANDLE CURL:handle
TYPED-VARIABLE LONG-BYTES str SCRATCH-ONLY
variable LONG-ANSWER

: LONG-TEXT ( -- str )
   LONG-BYTES @ ;

: LONG-OPEN ( n -- ) {: u:n :}
   OPEN-HANDLE LONG-HANDLE !
   u MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: p :}
   u 0 do TEXT-BYTE p i + c! loop
   p u >str LONG-BYTES ! ;

: LONG-CLOSE ( -- )
   LONG-HANDLE @ CURL:CLEANUP
   LONG-TEXT {: t:str :}
   t STR:DATA t STR:LEN MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

: LONG-SETTERS ( -- )
   LONG-HANDLE @ LONG-TEXT CURL:URL! EXPECT-OK
   LONG-HANDLE @ LONG-TEXT str> CURL:METHOD! EXPECT-OK
   LONG-HANDLE @ LONG-TEXT CURL:HEADER+ EXPECT-OK
   LONG-HANDLE @ LONG-TEXT CURL:PROXY! EXPECT-OK
   LONG-HANDLE @ LONG-TEXT CURL:COOKIE-FILE! EXPECT-OK
   LONG-HANDLE @ LONG-TEXT CURL:COOKIE-JAR! EXPECT-OK ;

: LONG-URL ( -- )
   LONG-HANDLE @ LONG-TEXT CURL:URL!
   MATCH CURL:status
      ok OF 0 ENDOF
      failed OF CURL:CODE>N ENDOF
   ;MATCH LONG-ANSWER ! ;

: TEST-LONG-TEXT ( -- )
   s" text options and a header line past 64 KiB are taken whole" T-LABEL
   PAST-TEXT LONG-OPEN
   ['] LONG-SETTERS catch
   LONG-CLOSE
   0 T=
   s" a URL past libcurl's input limit answers failed with its code, local" T-LABEL
   -1 LONG-ANSWER !
   PAST-CURL-INPUT LONG-OPEN
   ['] LONG-URL catch
   LONG-CLOSE
   0 T=
   LONG-ANSWER @ CURLE-BAD-ARGUMENT T=
   LONG-ANSWER @ CURL:>CODE CURL:LOCAL? TTRUE ;


\ No more: macOS caps listen queues at kern.ipc.somaxconn = 128; HTTP/1.1 connects per transfer
100 constant MANY-N                     \ the concurrent transfers of case one, past 32 + 64 records
$40 constant MANY-CAP                   \ each one's limit and room, far past the six-byte body
4 constant STALL-GROUP                  \ one stalled transfer and three healthy ones

MANY-N TYPED-BUFFER MANY-VECS ^VEC:vector<u8>

TEST-ALIGN8
variable DURING-THREADS
variable HALT-PARKED
variable HALT-RC
variable HALT-PASSED
variable HALT-IDX                       \ HALT-HANDLE's record, published by HALT-PARKED
variable PIECE-HELD                     \ the loop is held inside a piece
variable CLEANUP-HELD                   \ PIECE-HELD when the halted waiter's cleanup ran
variable REMOVE-HELD                    \ the loop is held inside a cancel's removal
variable SECOND-STARTED                 \ START returned while REMOVE-HELD
variable EARLY-MODE
variable DONE-COLLECTED
variable DONE-RC
variable DONE-SETTLED
variable OWNER-RC

8 BUFFER: DONE-STATE-CELL

MANY-N TYPED-BUFFER MANY-HANDLES CURL:handle
TYPED-VARIABLE COLD-HANDLE CURL:handle
TYPED-VARIABLE OWNER-HANDLE CURL:handle
TYPED-VARIABLE HALT-HANDLE CURL:handle
TYPED-VARIABLE EXIT-HANDLE CURL:handle
TYPED-VARIABLE DONE-HANDLE CURL:handle

TASK:MIN-STACK TASK:TASK OWNER-TASK
TASK:MIN-STACK TASK:TASK HALT-TASK
TASK:MIN-STACK TASK:TASK DONE-TASK


\ An abandoned record is given back by the loop and not by the task that left
\ it, so the stop is retried rather than asserted on the first try.
\ CURL:E-STATE answers both a busy record and a loop that is not live; every
\ STOP-LOOP caller started the loop, so here it means a record not yet free.
: STOPPED? ( -- bool )
   [: CURL:LOOP-STOP ;] catch {: code:n :}
   code 0= if true exit then
   code CURL:E-STATE <> if code throw then
   false ;


: STOP-LOOP ( -- )
   [: STOPPED? ;] TEST-WAIT:POLL ;


: WAIT-HIT ( n -- )
   SERVER-HITS swap 1+ SERVER-TASK TEST-WAIT:FOR-CELL ;


: THROWN ( ^n -- n )
   dup TASK:DONE? if TASK:THROW@ exit then drop 0 ;

\ Waits for HALT-TASK's hit or the end of HALT-TASK or the server; a short hit
\ rethrows the code a task ended with, else fails the assertion.
: HALT-HIT ( n -- )
   1+ [: dup SERVER-HITS atomic@ swap >=
         SERVER-TASK TASK:DONE? or HALT-TASK TASK:DONE? or ;]
      TEST-WAIT:POLL
   SERVER-HITS atomic@ swap >= dup 0= if
      HALT-TASK THROWN RETHROW
      SERVER-TASK THROWN RETHROW
   then
   s" the task's transfer reaches the server before the task ends"
   T-LABEL TTRUE ;


\ Recorded as FETCH records PERFORM's, so the two paths are compared field by
\ field and not by their spelling.
: AWAIT-ONE ( CURL:handle -- )
   CURL:AWAIT RECORD-RESULT ;


: DROP-FETCH ( CURL:fetch-result -- )
   MATCH CURL:fetch-result
      response OF 2drop ENDOF
      truncated OF 2drop ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: MULTI-FETCH ( CURL:handle len -- ) {: subject:CURL:handle capacity:len :}
   RESULT-RESET
   subject capacity BODY CURL:START EXPECT-OK
   subject AWAIT-ONE ;


: LIMIT-RUN ( CURL:handle n bool -- ) {: subject:CURL:handle capacity:n multi:bool :}
   multi if subject capacity >LEN MULTI-FETCH
   else subject capacity >LEN FETCH then
   subject CURL:CLEANUP ;


: LIMIT-FETCH ( str n bool -- ) {: path:str capacity:n multi:bool :}
   path GET-READY capacity multi LIMIT-RUN ;


: LIMIT-CASES ( bool -- ) {: multi:bool :}
   PATH-HELLO$ 7 multi LIMIT-FETCH
   s" a body shorter than its limit arrives whole" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ HELLO$ T$=
   BODY VEC:COUNT 6 T=
   PATH-HELLO$ 6 multi LIMIT-FETCH
   s" a body as long as its limit arrives whole" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ HELLO$ T$=
   BODY VEC:COUNT 6 T=
   PATH-HELLO$ 5 multi LIMIT-FETCH
   s" a Content-Length past the limit is cut at the limit" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 200 T=
   BODY$ s" hello" T$=
   BODY VEC:COUNT 5 T=
   PATH-CHUNKED$ 5 multi LIMIT-FETCH
   s" a chunked body past the limit is cut at the limit" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 200 T=
   BODY$ s" hello" T$=
   BODY VEC:COUNT 5 T=
   PATH-HELLO$ GET-READY {: whole:CURL:handle :}
   whole CURL-TEST:H2-PRIOR EXPECT-OK
   whole 7 multi LIMIT-RUN
   s" an HTTP/2 body shorter than its limit arrives whole" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   PATH-HELLO$ GET-READY {: past:CURL:handle :}
   past CURL-TEST:H2-PRIOR EXPECT-OK
   past 5 multi LIMIT-RUN
   s" an HTTP/2 body past the limit is cut at the limit" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 200 T=
   BODY$ s" hello" T$=
   BODY VEC:COUNT 5 T=
   PATH-HELLO$ 0 multi LIMIT-FETCH
   s" a limit of 0 truncates a body and appends nothing" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 200 T=
   LAST-LEN @ 0 T=
   UNTOUCHED? TTRUE
   PATH-FOUND$ 0 multi LIMIT-FETCH
   s" a limit of 0 takes an empty body as a response" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 302 T=
   LAST-LEN @ 0 T=
   PATH-BODIED-REDIRECT$ GET-READY {: moved:CURL:handle :}
   moved true CURL:FOLLOW! EXPECT-OK
   moved 6 multi LIMIT-RUN
   s" a followed redirect's body longer than the limit does not bound the answer" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   s" /nothing-here.txt" 3 multi LIMIT-FETCH
   s" an HTTP error past the limit is truncated with its status" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 404 T=
   BODY$ s" not" T$= ;


: TEST-LIMITS ( -- )
   false LIMIT-CASES ;


: STREAM-APPEND ( len -- ) {: u:len :}
   u LEN>N {: count:n :}
   STREAM-READ @ count + STREAM-U <= TTRUE
   STREAM-CHUNK STREAM-GOT STREAM-READ @ + count BYTE-COPY
   STREAM-READ @ count + STREAM-READ ! ;


: STREAM-FIRST ( CURL:handle -- ) {: subject:CURL:handle :}
   STREAM-CAP 0 do FILL-BYTE STREAM-CHUNK i + c! loop
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF
         swap CURL:HTTP-STATUS>N 200 T=
         dup LEN>N 3 T=
         STREAM-APPEND
      ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   STREAM-DONE atomic@ 0 T=
   STREAM-READ @ 3 T=
   STREAM-CHUNK 3 + c@ FILL-BYTE T= ;


: STREAM-REMAINING ( CURL:handle -- ) {: subject:CURL:handle :}
   begin
      subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF
            swap CURL:HTTP-STATUS>N 200 T=
            STREAM-APPEND true
         ENDOF
         response OF CURL:HTTP-STATUS>N 200 T= false ENDOF
         failed OF CURL:CODE>N 0 T= false ENDOF
      ;MATCH
   0= until ;


: STREAM-TERMINAL-AGAIN ( -- )
   OWNER-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT drop ;


\ The peer holds the connection after writing a NUL and two bytes of a UTF-8
\ scalar. NEXT must return those bytes before ACK allows the rest to be sent.
: CASE-STREAM-HELD ( -- )
   s" the first stream chunk arrives while the HTTP response is held" T-LABEL
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic! 0 STREAM-READ !
   PATH-STREAM$ GET-READY {: subject:CURL:handle :}
   subject OWNER-HANDLE !
   subject CURL:STREAM-START EXPECT-OK
   subject HEADER-REJECTED
   s" RESET rejects a handle whose transfer is in flight" T-LABEL
   [: OWNER-HANDLE @ CURL:RESET drop ;] CURL:E-STATE TTHROWSQ
   s" a second START on a handle in flight is rejected" T-LABEL
   [: OWNER-HANDLE @ CURL:STREAM-START drop ;] CURL:E-STATE TTHROWSQ
   [: CURL:LOOP-STOP ;] CURL:E-STATE TTHROWSQ
   subject STREAM-FIRST
   s" HEADERS answers a stream's final block while its body is held" T-LABEL
   STREAM-HEAD
   subject RES-BUF RES-U @ >str HEADER-EXACT
   STALL-READY {: other:CURL:handle :}
   other BODY-CAP >LEN BODY CURL:START EXPECT-OK
   other AWAIT-ONE
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   other CURL:CLEANUP
   1 STREAM-ACK atomic!
   subject STREAM-REMAINING
   STREAM-SETTLED
   STREAM-READ @ STREAM-U T=
   STREAM-GOT STREAM-U >str STREAM-BUF STREAM-U >str T$=
   STREAM-HEAD
   subject RES-BUF RES-U @ >str HEADER-EXACT
   [: STREAM-TERMINAL-AGAIN ;] CURL:E-STATE TTHROWSQ
   subject CURL:CLEANUP ;


\ The first chunk lies untaken when the peer sends the rest and closes, so
\ only the loop's wake at the end ends the second wait.
: CASE-STREAM-END-WAKE ( -- )
   s" a stream's owner is woken at its end with a chunk untaken" T-LABEL
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic! 0 STREAM-READ !
   PATH-STREAM$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
   begin subject CURL:NEXT-READY? 0= while TASK:WAIT repeat
   subject CURL:ENDED? TFALSE
   1 STREAM-ACK atomic!
   begin subject CURL:ENDED? 0= while TASK:WAIT repeat
   subject CURL:NEXT-TAKE
   MATCH CURL:chunk-result
      chunk OF swap CURL:HTTP-STATUS>N 200 T= STREAM-APPEND ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject STREAM-REMAINING
   STREAM-READ @ STREAM-U T=
   STREAM-SETTLED
   subject CURL:CLEANUP ;


\ The loop ends with an ended stream untaken; NEXT still answers its body and
\ then its response. The loop task has exited, so it is stopped and restarted.
: CASE-STREAM-ENDED-FAIL ( -- )
   s" a loop's end leaves an ended stream's body and response to NEXT" T-LABEL
   0 STREAM-READ !
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   begin subject CURL:ENDED? 0= while TASK:WAIT repeat
   CURL-TEST:FAIL-ALL
   subject STREAM-REMAINING
   STREAM-GOT STREAM-READ @ >str HELLO$ T$=
   CURL:LOOP-STOP
   subject CURL:CLEANUP
   CURL:LOOP-START ;


\ True once the loop holds all of /stream's body after its first three bytes.
: REST-HELD? ( CURL:handle -- CURL:handle bool )
   dup CURL-TEST:HELD STREAM-U 3 - >= ;


: PIECE-TAKE ( CURL:handle -- ) {: subject:CURL:handle :}
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF swap CURL:HTTP-STATUS>N 200 T= STREAM-APPEND ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH ;


: PIECE-NS-GONE ( -- ) OWNER-HANDLE @ CURL:PIECE-NS drop ;


\ /stream's first piece, then its rest PIECE-GAP-MS later, held a gap before
\ the take: the take answers when the loop received the rest, not its own time.
: CASE-PIECE-NS ( -- )
   s" PIECE-NS answers 0 before a stream's first take" T-LABEL
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic! 0 STREAM-READ !
   PATH-STREAM$ GET-READY {: subject:CURL:handle :}
   subject OWNER-HANDLE !
   subject CURL:STREAM-START EXPECT-OK
   subject CURL:PIECE-NS 0 T=
   subject STREAM-FIRST
   s" PIECE-NS answers when the loop received the take's piece" T-LABEL
   subject CURL:PIECE-NS {: first:n :}
   first 0 > TTRUE
   first TIME:MONO-NS <= TTRUE
   PIECE-GAP-MS >MS TASK:SLEEP
   TIME:MONO-NS {: acked:n :}
   1 STREAM-ACK atomic!
   subject [: REST-HELD? ;] TEST-WAIT:POLL drop
   TIME:MONO-NS {: held:n :}
   PIECE-GAP-MS >MS TASK:SLEEP
   TIME:MONO-NS {: asked:n :}
   subject PIECE-TAKE
   subject CURL:PIECE-NS {: second:n :}
   second acked >= TTRUE
   second held <= TTRUE
   second asked < TTRUE
   second first - PIECE-GAP-MS TIME:NS-PER-MS * >= TTRUE
   subject STREAM-REMAINING
   STREAM-READ @ STREAM-U T=
   s" PIECE-NS rejects a handle whose stream ended" T-LABEL
   [: PIECE-NS-GONE ;] CURL:E-STATE TTHROWSQ
   STREAM-SETTLED
   subject CURL:CLEANUP ;


: AWAIT-STREAM-REJECTED ( -- )
   OWNER-HANDLE @ CURL:AWAIT DROP-FETCH ;

: NEXT-WHOLE-REJECTED ( -- )
   OWNER-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT drop ;

: NEXT-ZERO-REJECTED ( -- )
   OWNER-HANDLE @ STREAM-CHUNK 0 >LEN CURL:NEXT drop ;

: OWNER-NEXT-WORK ( -- )
   [: NEXT-WHOLE-REJECTED ;] catch OWNER-RC ! ;


: CASE-STREAM-MODES ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject OWNER-HANDLE !
   subject CURL:STREAM-START EXPECT-OK
   s" AWAIT and a zero span reject a streaming transfer" T-LABEL
   [: AWAIT-STREAM-REJECTED ;] CURL:E-STATE TTHROWSQ
   [: NEXT-ZERO-REJECTED ;] CURL:E-OPERAND TTHROWSQ
   ['] OWNER-NEXT-WORK OWNER-TASK TASK:ACTIVATE
   OWNER-TASK AWAIT-END
   OWNER-TASK TASK:KILL
   OWNER-RC @ CURL:E-STATE T=
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF swap CURL:HTTP-STATUS>N 200 T= LEN>N HELLO$ STR:LEN T= ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF CURL:HTTP-STATUS>N 200 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject CURL:CLEANUP
   PATH-HELLO$ GET-READY {: whole:CURL:handle :}
   whole OWNER-HANDLE !
   whole BODY-CAP >LEN BODY CURL:START EXPECT-OK
   [: NEXT-WHOLE-REJECTED ;] CURL:E-STATE TTHROWSQ
   whole AWAIT-ONE
   LAST-KIND @ KIND-RESPONSE T=
   whole CURL:CLEANUP ;


: CASE-STREAM-HTTP-ERROR ( -- )
   s" an HTTP error streams its body and status" T-LABEL
   PATH-STALL$ GET-READY {: subject:CURL:handle :}
   subject s" /absent" URL-FOR CURL:URL! EXPECT-OK
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF
         swap CURL:HTTP-STATUS>N 404 T=
         dup LEN>N 9 T=
         STREAM-CHUNK swap LEN>N >str s" not found" T$=
      ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF CURL:HTTP-STATUS>N 404 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject CURL:CLEANUP ;


: CASE-STREAM-FAILURES ( -- )
   s" cancel and timeout settle a stream without a success terminal" T-LABEL
   PATH-STALL$ GET-READY {: subject:CURL:handle :}
   SERVER-HITS atomic@ {: before:n :}
   subject CURL:STREAM-START EXPECT-OK
   before WAIT-HIT
   subject CURL:CANCEL
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 42 T= ENDOF
   ;MATCH
   subject CURL:CLEANUP
   STALL-READY {: silent:CURL:handle :}
   silent CURL:STREAM-START EXPECT-OK
   silent STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 28 T= ENDOF
   ;MATCH
   silent CURL:CLEANUP ;


: CASE-STREAM-PARTIAL ( -- )
   s" a premature close delivers received bytes and then reports failure" T-LABEL
   PATH-STREAM-SHORT$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF
         swap CURL:HTTP-STATUS>N 200 T=
         dup LEN>N 3 T=
         STREAM-CHUNK swap LEN>N >str STREAM-BUF 3 >str T$=
      ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   STREAM-HEAD subject RES-BUF RES-U @ >str HEADER-EXACT
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF dup CURL:LOST? TTRUE CURL:CODE>N 18 T= ENDOF
   ;MATCH
   subject HEADER-REJECTED
   subject CURL:CLEANUP ;


\ The body bytes and the failure land in one curl_multi_perform, and REAP runs
\ before SERVICE-RECORDS, so the loop finishes the record before any chunk
\ publishes its headers: only STREAM-FINISH publishes them, armed or not.
: CASE-STREAM-BAD-CHUNK ( -- )
   s" a stream failed in the turn its body arrived keeps its final header block" T-LABEL
   PATH-BAD-CHUNK$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF
         swap CURL:HTTP-STATUS>N 200 T=
         dup LEN>N 3 T=
         STREAM-CHUNK swap LEN>N >str s" abc" T$=
      ENDOF
      response OF CURL:HTTP-STATUS>N 0 T= ENDOF
      failed OF CURL:CODE>N 0 T= ENDOF
   ;MATCH
   subject BAD-CHUNK-HEAD$ HEADER-EXACT
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 56 T= ENDOF
   ;MATCH
   subject HEADER-REJECTED
   subject CURL:CLEANUP ;


: CASE-STREAM-CUT-HEAD ( -- )
   s" a stream cut inside its header block ends failed as CURLE_PARTIAL_FILE" T-LABEL
   PATH-CUT-HEAD$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF dup CURL:LOST? TTRUE CURL:CODE>N 18 T= ENDOF
   ;MATCH
   subject HEADER-REJECTED
   subject CURL:CLEANUP ;


: CASE-MULTI-CUT-HEAD ( -- )
   PATH-CUT-HEAD$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   s" a started reply cut inside its header block fails as CURLE_PARTIAL_FILE" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 18 T=
   subject HEADER-REJECTED
   subject CURL:CLEANUP ;


: CASE-STREAM-HINT-CUT ( -- )
   PATH-HINT-CUT$ GET-READY {: subject:CURL:handle :}
   subject HEADER-HANDLE !
   subject CURL:STREAM-START EXPECT-OK
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
   [: HEADER-HANDLE @ CURL:NEXT-READY? ;] TEST-WAIT:POLL
   subject HEADER-REJECTED
   s" a stream cut after a 103 block fails as CURLE_GOT_NOTHING" T-LABEL
   subject CURL:NEXT-TAKE
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 52 T= ENDOF
   ;MATCH
   subject CURL:CLEANUP ;


$10000 constant BOUNDED-CAP
create BOUNDED-BUF BOUNDED-CAP allot
variable BOUNDED-READ
variable BOUNDED-BAD                     \ chunks that are not the body at their offset
variable BOUNDED-MOST                    \ the most bytes the body vector held after a NEXT

: BOUNDED-TAKE ( CURL:handle len -- ) {: subject:CURL:handle u:len :}
   u LEN>N {: count:n :}
   BOUNDED-READ @ count + BOUNDED-U <= if
      BOUNDED-BUF count >str
      SENT-BYTES BOUNDED-READ @ + count >str STR:= 0=
   else true then
   if 1 BOUNDED-BAD +! then
   BOUNDED-READ @ count + BOUNDED-READ !
   subject CURL-TEST:HELD BOUNDED-MOST @ max BOUNDED-MOST ! ;


: BOUNDED-DRAIN ( CURL:handle -- ) {: subject:CURL:handle :}
   begin
      subject BOUNDED-BUF BOUNDED-CAP >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF nip subject swap BOUNDED-TAKE true ENDOF
         response OF CURL:HTTP-STATUS>N LAST-STATUS ! false ENDOF
         failed OF CURL:CODE>N 0 T= false ENDOF
      ;MATCH
   0= until ;


\ The server writes far faster than NEXT takes: a loop that kept every untaken
\ byte would hold the whole body, a paused read the stream hold and one piece.
: BOUNDED-RUN ( -- )
   s" a streamed body holds only what NEXT has not taken" T-LABEL
   HUGE-ALLOC NULLABLE:SOME HUGE-SENT !
   BOUNDED-U HUGE-FILL
   0 BOUNDED-READ ! 0 BOUNDED-BAD ! 0 BOUNDED-MOST ! 0 LAST-STATUS !
   PATH-BOUNDED$ GET-READY {: subject:CURL:handle :}
   subject CURL:STREAM-START EXPECT-OK
   subject BOUNDED-DRAIN
   subject CURL:CLEANUP
   LAST-STATUS @ 200 T=
   BOUNDED-READ @ BOUNDED-U T=
   BOUNDED-BAD @ 0 T=
   BOUNDED-MOST @ CURL-TEST:HOLD PIECE-MOST + <= TTRUE ;


: CASE-STREAM-BOUNDED ( -- )
   [: BOUNDED-RUN ;] [: HUGE-RELEASE ;] finally ;


: TWO-CHUNK ( n -- ^u8 ) 0= if STREAM-CHUNK else STREAM-CHUNK-TWO then ;
: TWO-BODY ( n -- ^u8 ) 0= if STREAM-GOT else BODY-BUF then ;
: TWO-ROOM ( n -- n ) 0= if STREAM-U else STREAM-CAP then ;


: TWO-APPEND ( len n -- )
   {: u:len i:n :}
   u LEN>N {: count:n :}
   i TWO-READ @ count + i TWO-ROOM <= TTRUE
   i TWO-CHUNK i TWO-BODY i TWO-READ @ + count BYTE-COPY
   i TWO-READ @ count + i TWO-READ ! ;


: TWO-TAKE ( CURL:handle n -- bool )
   {: subject:CURL:handle i:n :}
   subject CURL:NEXT-TAKE
   MATCH CURL:chunk-result
      chunk OF
         swap CURL:HTTP-STATUS>N 200 T=
         i TWO-APPEND
         subject i TWO-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
         false
      ENDOF
      response OF CURL:HTTP-STATUS>N 200 T= true ENDOF
      failed OF CURL:CODE>N 0 T= true ENDOF
   ;MATCH ;


: TWO-STEP ( CURL:handle n -- )
   {: subject:CURL:handle i:n :}
   i TWO-END @ 0<> if exit then
   subject CURL:NEXT-READY? if
      1 TWO-TOOK !
      subject i TWO-TAKE if 1 i TWO-END ! then
   then ;


: READY-UNARMED ( -- )
   OWNER-HANDLE @ CURL:NEXT-READY? drop ;

: TAKE-UNARMED ( -- )
   OWNER-HANDLE @ CURL:NEXT-TAKE drop ;

: ARM-AGAIN ( -- )
   OWNER-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM ;


\ The server holds stream one's connection until STREAM-ACK and accepts no
\ other meanwhile, so stream two's read and stream one's next read both wait.
: CASE-STREAM-TWO ( -- )
   s" one task takes two armed streams as each answers" T-LABEL
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic! 0 STREAM-READ !
   0 0 TWO-READ ! 0 1 TWO-READ ! 0 0 TWO-END ! 0 1 TWO-END !
   PATH-STREAM$ GET-READY {: one:CURL:handle :}
   one CURL:STREAM-START EXPECT-OK
   one STREAM-FIRST
   STREAM-READ @ 0 TWO-READ !
   PATH-HELLO$ GET-READY {: two:CURL:handle :}
   two CURL:STREAM-START EXPECT-OK
   two 1 TWO-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
   two CURL:NEXT-READY? TFALSE
   one 0 TWO-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
   one CURL:NEXT-READY? TFALSE
   1 STREAM-ACK atomic!
   begin
      0 TWO-TOOK !
      one 0 TWO-STEP
      two 1 TWO-STEP
      TWO-TOOK @ 0= if TASK:WAIT then
      0 TWO-END @ 1 TWO-END @ and 0<>
   until
   STREAM-SETTLED
   0 TWO-READ @ STREAM-U T=
   0 TWO-BODY STREAM-U >str STREAM-BUF STREAM-U >str T$=
   1 TWO-BODY 1 TWO-READ @ >str HELLO$ T$=
   s" a stream is armed once and read only when armed" T-LABEL
   PATH-HELLO$ GET-READY {: three:CURL:handle :}
   three OWNER-HANDLE !
   three CURL:STREAM-START EXPECT-OK
   [: READY-UNARMED ;] CURL:E-STATE TTHROWSQ
   [: TAKE-UNARMED ;] CURL:E-STATE TTHROWSQ
   three 0 TWO-CHUNK STREAM-CAP >LEN CURL:NEXT-ARM
   [: ARM-AGAIN ;] CURL:E-STATE TTHROWSQ
   0 0 TWO-READ !
   begin three 0 TWO-TAKE until
   one CURL:CLEANUP
   two CURL:CLEANUP
   three CURL:CLEANUP ;


\ A consumed POST with no response on a reused keepalive connection can be
\ retried by libcurl. This control establishes the behavior the fresh option
\ needs to avoid on the host's libcurl.
: CASE-RETRY-DEFAULT ( -- )
   PATH-RETRY$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   s" the priming GET leaves a keepalive connection in libcurl's pool" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ s" ok" T$=
   subject s" a=1" CURL:BODY! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" a reused connection retries the consumed POST after no response" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   RETRY-POST-HITS atomic@ 2 T= ;


70000 constant RESENT-U
create RESENT-BUF RESENT-U allot

\ A body several of libcurl's reads take, in texts that end nowhere near one's end.
: RESENT-TEXTS ( -- n )
   NO-TEXTS
   RESENT-U 0 ?do i 251 mod >U8 RESENT-BUF i + c! loop
   RESENT-BUF 1 >str TEXT+
   RESENT-BUF 1+ 40000 >str TEXT+
   s" " TEXT+
   RESENT-BUF 40001 + RESENT-U 40001 - >str TEXT+
   0 RESENT-BUF RESENT-U >str SUM+ ;

\ libcurl sends a request again by itself while no reply byte came, so the
\ body's parts are read a second time, from the first's start.
: CASE-PARTS-RESENT ( -- )
   PATH-RESENT$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   RESENT-TEXTS {: sum:n :}
   subject TEXTS CODED BORROW-PARTS! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:UPLOADED {: sent:n :}
   subject CURL:CLEANUP
   s" a body in parts libcurl sends again is whole both times" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   FIRST-LEN @ RESENT-U T=
   FIRST-SUM @ sum T=
   RESENT-LEN @ RESENT-U T=
   RESENT-SUM @ sum T=
   sent RESENT-U T= ;


: CASE-RETRY-FRESH ( -- )
   PATH-RETRY$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   s" a second priming GET succeeds before forcing a new connection" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   subject true CURL:FRESH-CONNECT! EXPECT-OK
   subject s" a=1" CURL:BODY! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" a fresh connection sends the consumed-body POST only once" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   RETRY-POST-HITS atomic@ 3 T= ;


\ PUBLIC-ONLY!'s POST skips the retry peer's pooled connection for one the check refuses;
\ with FRESH-CONNECT! undone the pooled one carries it, and libcurl's resend is refused.
: CASE-PUBLIC-FRESH ( -- )
   PATH-RETRY$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   s" a third priming GET succeeds before PUBLIC-ONLY!" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   subject CURL:PUBLIC-ONLY! EXPECT-OK
   subject CURL-TEST:HTTP-ADMIT EXPECT-OK
   subject FORM$ CURL:BODY! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   s" PUBLIC-ONLY! sends nothing over a connection the check never saw" T-LABEL
   REFUSED-AS-NOT-PUBLIC
   RETRY-POST-HITS atomic@ 3 T=
   subject false CURL:FRESH-CONNECT! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" with FRESH-CONNECT! undone the pooled connection carries the POST" T-LABEL
   REFUSED-AS-NOT-PUBLIC
   RETRY-POST-HITS atomic@ 4 T= ;


: PARITY-LIMITS ( -- )
   true LIMIT-CASES ;


: ECHO-MULTI ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


\ One handle runs two typed POSTs, then a GET, so each echo shows what the
\ requests before it left on the handle; the last two go through START, the
\ path a multi transfer sends its headers on.
: TEST-TYPED-POST ( -- )
   PATH-ECHO$ GET-READY {: subject:CURL:handle :}
   subject s" X-Kept: 1" CURL:HEADER+ EXPECT-OK
   subject FORM$ CURL:BODY! EXPECT-OK
   subject s" text/plain" CURL:TYPE! EXPECT-OK
   subject ECHO-FETCH
   s" a typed POST sends its one Content-Type beside the HEADER+ line" T-LABEL
   s" POST /echo " ECHO-STARTS? TTRUE
   s" Content-Type:" ECHO-COUNT 1 T=
   S\" Content-Type: text/plain\r\n" ECHO-HAS? TTRUE
   S\" X-Kept: 1\r\n" ECHO-HAS? TTRUE
   subject s" application/json" CURL:TYPE! EXPECT-OK
   subject ECHO-MULTI
   s" a second typed POST sends only its own Content-Type" T-LABEL
   s" Content-Type:" ECHO-COUNT 1 T=
   S\" Content-Type: application/json\r\n" ECHO-HAS? TTRUE
   subject CURL:GET! EXPECT-OK
   subject ECHO-MULTI
   s" GET! drops the type with the body and keeps the HEADER+ line" T-LABEL
   s" GET /echo " ECHO-STARTS? TTRUE
   NO-BODY-HEADERS
   S\" X-Kept: 1\r\n" ECHO-HAS? TTRUE
   subject CURL:CLEANUP ;


: CASE-HEADER-REUSE ( -- )
   PATH-HEADERS$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject UNFOLDED$ HEADER-EXACT
   s" RETRY-AFTER answers the seconds the header names" T-LABEL
   subject CURL:RETRY-AFTER 9 T=
   subject PATH-HEADERS-B$ URL-FOR CURL:URL! EXPECT-OK
   BODY-EMPTY
   subject BODY-CAP >LEN BODY CURL:START EXPECT-OK
   subject HEADER-REJECTED
   subject AWAIT-ONE
   s" AWAIT publishes replacement headers only after collection" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ JSON$ T$=
   subject HEADERS-B$ HEADER-EXACT
   s" RETRY-AFTER answers -1 for a reply with no such header" T-LABEL
   subject CURL:RETRY-AFTER -1 T=
   subject PATH-HEADERS$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject UNFOLDED$ HEADER-EXACT
   subject CURL:CLEANUP ;


: CASE-RETRY-NOW ( -- )
   PATH-RETRY-NOW$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" RETRY-AFTER reads a failed transfer's reply that asks for now" T-LABEL
   LAST-CODE @ 18 T=
   subject CURL:RETRY-AFTER 0 T=
   subject CURL:CLEANUP ;


: HEADER-INDEPENDENT ( ^VEC:vector<u8> -- ) {: v:^ :}
   PATH-HEADERS$ GET-READY {: one:CURL:handle :}
   PATH-HEADERS-B$ GET-READY {: two:CURL:handle :}
   one BODY-CAP >LEN BODY CURL:START EXPECT-OK
   two BODY-CAP >LEN v CURL:START EXPECT-OK
   two AWAIT-ONE
   two HEADERS-B$ HEADER-EXACT
   one HEADER-REJECTED
   one AWAIT-ONE
   one UNFOLDED$ HEADER-EXACT
   two HEADERS-B$ HEADER-EXACT
   one CURL:CLEANUP
   two CURL:CLEANUP ;


: CASE-HEADER-INDEPENDENT ( -- )
   NEW-VEC {: v:^ :}
   [: v HEADER-INDEPENDENT ;] [: v VEC:DELETE ;] finally ;


: MANY-START ( n -- ) {: idx:n :}
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject idx MANY-HANDLES !
   NEW-VEC {: v:^ :}
   v MANY-CAP VEC:RESERVE
   v idx MANY-VECS !
   subject MANY-CAP >LEN v CURL:START EXPECT-OK ;


: MANY-CHECK ( n -- ) {: idx:n :}
   idx MANY-HANDLES @ {: subject:CURL:handle :}
   subject AWAIT-ONE
   subject CURL:CLEANUP
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   idx MANY-VECS @ {: v:^ :}
   v VEC:BYTES HELLO$ T$=
   v VEC:DELETE ;


: MANY-ROUND ( -- )
   MANY-N 0 ?do i MANY-START loop
   TEST-HOST:NEW-THREADS DURING-THREADS !
   MANY-N 0 ?do i MANY-CHECK loop ;


: CASE-MANY ( -- )
   MANY-ROUND
   s" a hundred transfers cost the CURL loop alone" T-LABEL
   DURING-THREADS @ 1 T=
   CURL-TEST:RECORDS {: grown:n :}
   MANY-ROUND
   s" a second round of a hundred transfers grows no record" T-LABEL
   CURL-TEST:RECORDS grown T=
   DURING-THREADS @ 1 T= ;


: CASE-STALLED ( -- )
   STALL-READY {: bad:CURL:handle :}
   RESULT-RESET
   bad BODY-CAP >LEN BODY CURL:START EXPECT-OK
   STALL-GROUP 1- 0 ?do i MANY-START loop
   bad AWAIT-ONE
   bad HEADER-REJECTED
   bad CURL:CLEANUP
   s" a stalled transfer ends as CURLE_OPERATION_TIMEDOUT and alone" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 28 T=
   STALL-GROUP 1- 0 ?do i MANY-CHECK loop ;


\ The server holds this path open and answers nothing, so the transfer is really
\ in flight when it is cancelled - the hit count is what says its request
\ arrived - and nothing but the cancel can end it.
: CASE-CANCEL ( -- )
   PATH-HEADERS$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   subject UNFOLDED$ HEADER-EXACT
   subject PATH-STALL$ URL-FOR CURL:URL! EXPECT-OK
   SERVER-HITS atomic@ {: before:n :}
   RESULT-RESET
   subject BODY-CAP >LEN BODY CURL:START EXPECT-OK
   before WAIT-HIT
   subject CURL:CANCEL
   subject AWAIT-ONE
   subject HEADER-REJECTED
   subject CURL:CLEANUP
   s" a cancelled transfer in flight ends as CURLE_ABORTED_BY_CALLBACK, local, not lost" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 42 T=
   LAST-CODE @ CURL:>CODE CURL:LOCAL? TTRUE
   LAST-CODE @ CURL:>CODE CURL:LOST? TFALSE ;


\ The hook cancels inside curl_multi_perform on the body's one piece, so libcurl
\ has ended the transfer when REAP meets the cancel.
: CASE-CANCEL-ENDED ( -- )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject OWNER-HANDLE !
   subject [: OWNER-HANDLE @ CURL:CANCEL ;] CURL-TEST:SLOW-SPEED EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   CURL-TEST:FULL-SPEED
   subject CURL:CLEANUP
   s" a cancel marked as the transfer ends wins over its response" T-LABEL
   LAST-KIND @ KIND-FAILED T=
   LAST-CODE @ 42 T= ;


: OWNER-WORK ( -- )
   [: OWNER-HANDLE @ CURL:AWAIT DROP-FETCH ;] catch OWNER-RC ! ;


: CASE-OWNER ( -- )
   0 OWNER-RC !
   PATH-HELLO$ GET-READY OWNER-HANDLE !
   RESULT-RESET
   OWNER-HANDLE @ BODY-CAP >LEN BODY CURL:START EXPECT-OK
   s" the loop does not stop while a transfer is in flight" T-LABEL
   [: CURL:LOOP-STOP ;] CURL:E-STATE TTHROWSQ
   ['] OWNER-WORK OWNER-TASK TASK:ACTIVATE
   OWNER-TASK AWAIT-END
   OWNER-TASK TASK:KILL
   s" a transfer is awaited by the task that started it, and once" T-LABEL
   OWNER-RC @ CURL:E-STATE T=
   OWNER-HANDLE @ AWAIT-ONE
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   [: OWNER-HANDLE @ CURL:AWAIT DROP-FETCH ;] CURL:E-STATE TTHROWSQ
   OWNER-HANDLE @ CURL:CLEANUP ;


: HALT-WORK ( -- )
   HALT-HANDLE @ BODY-CAP >LEN BODY CURL:START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 HALT-PARKED atomic!
   HALT-HANDLE @ CURL:AWAIT DROP-FETCH ;


\ A task halted while it waits ends at its PAUSE and abandons its record; the
\ loop gives that record back, which is what lets the loop stop afterwards. The
\ halt waits for the request to arrive, so the transfer is really in flight.
: CASE-HALTED ( -- )
   0 HALT-PARKED !
   0 HALT-RC !
   PATH-HEADERS$ GET-READY HALT-HANDLE !
   HALT-HANDLE @ BODY-CAP >LEN FETCH
   HALT-HANDLE @ UNFOLDED$ HEADER-EXACT
   HALT-HANDLE @ PATH-STALL$ URL-FOR CURL:URL! EXPECT-OK
   SERVER-HITS atomic@ {: before:n :}
   ['] HALT-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" a submitter halted in AWAIT ends and the loop stops after it" T-LABEL
   HALT-RC @ 0 T=
   STOP-LOOP
   HALT-HANDLE @ HEADER-REJECTED
   HALT-HANDLE @ CURL:CLEANUP ;


variable EXIT-BEGUN

: EXIT-FETCH ( -- )
   1 EXIT-BEGUN atomic!
   EXIT-HANDLE @ BODY-CAP >LEN BODY CURL:START EXPECT-OK
   EXIT-HANDLE @ AWAIT-ONE ;

: EXIT-WORK ( -- )
   [: HALT-WORK ;] [: EXIT-FETCH ;] finally ;


: CASE-HALTED-FETCH ( -- )
   0 HALT-PARKED !
   0 HALT-RC !
   0 EXIT-BEGUN !
   PATH-STALL$ GET-READY HALT-HANDLE !
   PATH-HELLO$ GET-READY EXIT-HANDLE !
   RESULT-RESET
   SERVER-HITS atomic@ {: before:n :}
   ['] EXIT-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   s" the stalled transfer is still parked at the halt" T-LABEL
   EXIT-BEGUN atomic@ 0 T=
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" a halted waiter's cleanup fetch answers and its parked transfer is given back" T-LABEL
   HALT-RC @ 0 T=
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   STOP-LOOP
   EXIT-HANDLE @ CURL:CLEANUP
   HALT-HANDLE @ CURL:CLEANUP ;


\ Waits for this task's halt without a PAUSE, which would serve it before AWAIT.
: WAIT-HALT ( -- )
   begin TASK:HALT-PENDING? 0= while TASK:WAIT repeat ;


: LATE-WORK ( -- )
   HALT-HANDLE @ BODY-CAP >LEN BODY CURL:START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 HALT-PARKED atomic!
   WAIT-HALT
   HALT-HANDLE @ CURL:AWAIT DROP-FETCH
   1 HALT-PASSED atomic! ;


\ A halt still pending when AWAIT begins gives the transfer up there and ends
\ the task at AWAIT's PAUSE; the stalled transfer never answers.
: CASE-HALTED-LATE ( -- )
   0 HALT-PARKED !
   0 HALT-RC !
   0 HALT-PASSED !
   PATH-STALL$ GET-READY HALT-HANDLE !
   SERVER-HITS atomic@ {: before:n :}
   ['] LATE-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" a task halted before its AWAIT gives the transfer up and ends there" T-LABEL
   HALT-RC @ 0 T=
   HALT-PASSED @ 0 T=
   STOP-LOOP
   HALT-HANDLE @ CURL:CLEANUP ;


: LEAVE-WAIT ( -- )
   HALT-HANDLE @ BODY-CAP >LEN BODY CURL:START
   MATCH CURL:status
      ok OF HALT-HANDLE @ CURL-TEST:INDEX HALT-IDX ! ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 HALT-PARKED atomic!
   HALT-HANDLE @ CURL:AWAIT DROP-FETCH ;

: LEAVE-WORK ( -- )
   [: LEAVE-WAIT ;] [: PIECE-HELD atomic@ CLEANUP-HELD ! ;] finally ;


\ On the loop task inside curl_multi_perform, before the transfer's first
\ piece: holds the loop there until the halted owner waits for it in ABANDON,
\ or has ended. Later pieces pass straight through.
: HELD-PIECE ( -- )
   CURL-TEST:FULL-SPEED
   1 PIECE-HELD atomic!
   [: HALT-TASK TASK:DONE?
      HALT-PARKED atomic@ 0<> if HALT-IDX @ CURL-TEST:LEAVING? or then ;]
   TEST-WAIT:POLL
   0 PIECE-HELD atomic! ;


\ The loop holds the held trickle's first piece while its waiter is halted, so
\ the transfer is in flight, and lets it go only once the waiter waits for the
\ loop or has ended. An ABANDON that returns before the loop lets go runs the
\ cleanup while the loop still holds the piece; a loop that writes for an owner
\ who gave the transfer up appends the piece. The wait for the server to see
\ the client go outlasts every read the loop could still make and the hook's
\ reads of HALT-TASK, so the kill comes after it.
: CASE-HALTED-VECTOR ( -- )
   0 HALT-PARKED !
   0 HALT-RC !
   0 PIECE-HELD !
   -1 CLEANUP-HELD !
   BODY-EMPTY
   PATH-HELD$ GET-READY HALT-HANDLE !
   DRIBBLE-ENDS atomic@ {: ends:n :}
   [: HELD-PIECE ;] CURL-TEST:ON-PIECE
   ['] LEAVE-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   [: PIECE-HELD atomic@ 0<> ;] TEST-WAIT:POLL
   s" a halted waiter's vector is its own again before its cleanups run"
   T-LABEL T-LABEL.
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   DRIBBLE-ENDS ends 1+ SERVER-TASK TEST-WAIT:FOR-CELL
   HALT-TASK TASK:KILL
   HALT-RC @ 0 T=
   CLEANUP-HELD @ 0 T=
   UNTOUCHED? TTRUE
   HALT-HANDLE @ CURL:CLEANUP
   s" the loop carries a transfer after a halted waiter let go"
   T-LABEL T-LABEL.
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;


: CANCELLED-WORK ( -- )
   LEAVE-WAIT
   1 HALT-PASSED atomic! ;


: SECOND-WORK ( -- )
   OWNER-HANDLE @ BODY-CAP >LEN BODY CURL:START EXPECT-OK
   1 SECOND-STARTED atomic!
   OWNER-HANDLE @ AWAIT-ONE ;


\ On the loop task inside CANCEL-RUN's curl_multi_remove_handle: holds the loop
\ there until another task's START has returned and the halted owner waits for
\ the loop in ABANDON, or has ended.
: REMOVE-HOLD ( -- )
   1 REMOVE-HELD atomic!
   [: SECOND-STARTED atomic@ 0<>
      HALT-TASK TASK:DONE? HALT-IDX @ CURL-TEST:LEAVING? or and ;]
   TEST-WAIT:POLL
   0 REMOVE-HELD atomic! ;


: REMOVE-HELD-RUN ( -- )
   HALT-HANDLE @ CURL:CANCEL
   [: REMOVE-HELD atomic@ 0<> ;] TEST-WAIT:POLL
   ['] SECOND-WORK OWNER-TASK TASK:ACTIVATE
   [: SECOND-STARTED atomic@ 0<> ;] TEST-WAIT:POLL
   REMOVE-HELD atomic@ 1 T=
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   OWNER-TASK AWAIT-END
   OWNER-TASK TASK:KILL ;


\ REMOVE-ONE lets CURL-LOCK go across curl_multi_remove_handle: with the loop
\ held there in a cancel of a stalled transfer, another task's START returns,
\ and the transfer's owner, halted meanwhile, leaves with no result.
: CASE-CANCEL-UNLOCKED ( -- )
   0 HALT-PARKED ! 0 HALT-RC ! 0 HALT-PASSED !
   0 REMOVE-HELD ! 0 SECOND-STARTED !
   PATH-STALL$ GET-READY HALT-HANDLE !
   PATH-HELLO$ GET-READY OWNER-HANDLE !
   RESULT-RESET
   SERVER-HITS atomic@ {: before:n :}
   ['] CANCELLED-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   s" START returns while the loop takes a cancelled handle out"
   T-LABEL T-LABEL.
   HALT-IDX @ [: REMOVE-HOLD ;] CURL-TEST:ON-CANCEL-LOG
   [: REMOVE-HELD-RUN ;] [: CURL-TEST:HEAD-OUT-OFF ;] finally
   s" a halted owner of a cancel being taken out gets no result" T-LABEL
   HALT-RC @ 0 T=
   HALT-PASSED @ 0 T=
   s" the transfer started while the loop took a handle out is answered" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   HALT-HANDLE @ CURL:CLEANUP
   OWNER-HANDLE @ CURL:CLEANUP ;


: HALT-STREAM-WORK ( -- )
   HALT-HANDLE @ CURL:STREAM-START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 HALT-PARKED atomic!
   HALT-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop ENDOF
      response OF drop ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: CANCEL-STREAM-WORK ( -- )
   HALT-HANDLE @ CURL:STREAM-START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 HALT-PARKED atomic!
   HALT-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop ENDOF
      response OF drop ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH ;


: CASE-CANCEL-STREAM-OTHER-TASK ( -- )
   0 HALT-PARKED ! 0 HALT-RC !
   PATH-STALL$ GET-READY HALT-HANDLE !
   SERVER-HITS atomic@ {: before:n :}
   ['] CANCEL-STREAM-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   HALT-HANDLE @ CURL:CANCEL
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" another task cancels the owner parked in NEXT" T-LABEL
   HALT-RC @ 42 T=
   HALT-HANDLE @ CURL:CLEANUP ;


: CASE-HALTED-STREAM ( -- )
   0 HALT-PARKED ! 0 HALT-RC !
   PATH-STALL$ GET-READY HALT-HANDLE !
   SERVER-HITS atomic@ {: before:n :}
   ['] HALT-STREAM-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" a task halted in NEXT abandons its stream and lets the loop stop" T-LABEL
   HALT-RC @ 0 T=
   STOP-LOOP
   HALT-HANDLE @ CURL:CLEANUP ;

variable DEFER-RETURNED

: DEFER-STREAM-WORK ( -- )
   HALT-HANDLE @ CURL:STREAM-START EXPECT-OK
   TASK:DEFER-ENTER
   1 HALT-PARKED atomic!
   HALT-HANDLE @ STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop ENDOF
      response OF drop ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 DEFER-RETURNED atomic!
   TASK:DEFER-LEAVE
   TASK:PAUSE ;

: CASE-DEFERRED-STREAM-HALT ( -- )
   0 HALT-PARKED ! 0 HALT-RC ! 0 DEFER-RETURNED !
   PATH-STALL$ GET-READY HALT-HANDLE !
   SERVER-HITS atomic@ {: before:n :}
   ['] DEFER-STREAM-WORK HALT-TASK TASK:ACTIVATE
   HALT-PARKED 1 HALT-TASK TEST-WAIT:FOR-CELL
   before HALT-HIT
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" deferred halt returns cancellation before abandoning NEXT" T-LABEL
   DEFER-RETURNED atomic@ 1 T=
   HALT-RC @ 42 T=
   STOP-LOOP
   HALT-HANDLE @ CURL:CLEANUP ;


: START-EARLY ( -- )
   EARLY-MODE @ if
      HALT-HANDLE @ CURL:STREAM-START EXPECT-OK
   else
      HALT-HANDLE @ BODY-CAP >LEN BODY CURL:START EXPECT-OK
   then ;


\ The request has reached the server when the throw ends the owner, so the
\ loop holds a live record that must not wake the dead owner.
: EARLY-WORK ( -- )
   SERVER-HITS atomic@ {: before:n :}
   START-EARLY
   before WAIT-HIT
   -12345 throw ;

: CASE-EARLY-EXIT ( n -- )
   EARLY-MODE !
   PATH-STALL$ GET-READY HALT-HANDLE !
   ['] EARLY-WORK HALT-TASK TASK:ACTIVATE
   HALT-TASK TASK:JOIN MATCH result
      ok OF drop false TTRUE ENDOF
      err OF -12345 T= ENDOF
   ;MATCH
   s" task exit releases an uncollected whole or streaming transfer" T-LABEL
   STOP-LOOP
   HALT-HANDLE @ CURL:CLEANUP ;


: CLEANUP-WORK ( -- ) HALT-HANDLE @ CURL:CLEANUP ;


: START-STALL ( -- )
   PATH-STALL$ GET-READY HALT-HANDLE !
   SERVER-HITS atomic@ {: before:n :}
   START-EARLY
   before WAIT-HIT ;


: CLEANUP-STOPS ( -- )
   s" CLEANUP gives up the caller's uncollected transfer" T-LABEL
   [: HALT-HANDLE @ CURL:CLEANUP ;] catch 0 T=
   s" the loop stops at once after the owner's CLEANUP" T-LABEL
   [: CURL:LOOP-STOP ;] catch 0 T= ;


: CASE-CLEANUP-OWNED ( n -- )
   EARLY-MODE !
   START-STALL
   CLEANUP-STOPS
   CURL:LOOP-START
   START-STALL
   ['] CLEANUP-WORK HALT-TASK TASK:ACTIVATE
   s" CLEANUP of a transfer another task started is rejected" T-LABEL
   HALT-TASK TASK:JOIN MATCH result
      ok OF drop false TTRUE ENDOF
      err OF CURL:E-STATE T= ENDOF
   ;MATCH
   CLEANUP-STOPS ;


\ Read the handle's existing libcurl private slot before START transfers it to
\ the loop, so that polling its record does not call libcurl on a busy handle.
: DONE-STATE ( CURL:handle -- n ) {: subject:CURL:handle :}
   subject CURL-TEST:EASY INFO-PRIVATE DONE-STATE-CELL CURL-TEST:GETINFO 0 T=
   DONE-STATE-CELL LE:U64@ ;


\ The wake that finds the response published leaves the record done, so the
\ halt meets a ready result.
: DONE-WORK ( -- )
   DONE-HANDLE @ DONE-STATE {: state:n :}
   DONE-HANDLE @ BODY-CAP >LEN BODY CURL:START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N DONE-RC ! ENDOF
   ;MATCH
   DONE-RC @ 0<> if 1 DONE-SETTLED atomic! exit then
   begin TASK:WAIT state CURL-TEST:PUBLISHED? until
   1 DONE-SETTLED atomic!
   WAIT-HALT
   DONE-HANDLE @ AWAIT-ONE
   1 DONE-COLLECTED atomic!
   TASK:PAUSE ;


: CASE-HALTED-DONE ( -- )
   0 DONE-SETTLED ! 0 DONE-COLLECTED ! 0 DONE-RC ! 0 LAST-STATUS !
   PATH-HEADERS$ GET-READY DONE-HANDLE !
   ['] DONE-WORK DONE-TASK TASK:ACTIVATE
   DONE-SETTLED 1 DONE-TASK TEST-WAIT:FOR-CELL
   DONE-TASK TASK:HALT
   DONE-TASK AWAIT-END
   DONE-TASK TASK:KILL
   s" a halted owner collects a completed transfer, then serves the halt" T-LABEL
   DONE-RC @ 0 T=
   DONE-COLLECTED atomic@ 1 T=
   LAST-STATUS @ 200 T=
   STOP-LOOP
   DONE-HANDLE @ CURL:CLEANUP ;


variable DONE-LATE                      \ a read of the ended stream not ready at once

\ Reads the ended stream in 2-byte reads, each answered as NEXT-ARM returns.
: DONE-READS ( -- )
   begin
      DONE-HANDLE @ STREAM-CHUNK 2 >LEN CURL:NEXT-ARM
      DONE-HANDLE @ CURL:NEXT-READY? 0= if 1 DONE-LATE ! then
      DONE-HANDLE @ CURL:NEXT-TAKE
      MATCH CURL:chunk-result
         chunk OF nip STREAM-APPEND false ENDOF
         response OF CURL:HTTP-STATUS>N LAST-STATUS ! true ENDOF
         failed OF CURL:CODE>N DONE-RC ! true ENDOF
      ;MATCH
   until ;

\ The stream ends untaken before the halt; the halted owner then reads it
\ whole and serves the halt after.
: STREAM-DONE-WORK ( -- )
   DONE-HANDLE @ CURL:STREAM-START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N DONE-RC ! ENDOF
   ;MATCH
   DONE-RC @ 0<> if 1 DONE-SETTLED atomic! exit then
   begin DONE-HANDLE @ CURL:ENDED? 0= while 1 >MS TASK:SLEEP repeat
   1 DONE-SETTLED atomic!
   WAIT-HALT
   DONE-READS
   1 DONE-COLLECTED atomic!
   TASK:PAUSE ;


: CASE-HALTED-STREAM-DONE ( -- )
   0 DONE-SETTLED ! 0 DONE-COLLECTED ! 0 DONE-RC ! 0 DONE-LATE !
   0 STREAM-READ ! 0 LAST-STATUS !
   PATH-HELLO$ GET-READY DONE-HANDLE !
   ['] STREAM-DONE-WORK DONE-TASK TASK:ACTIVATE
   DONE-SETTLED 1 DONE-TASK TEST-WAIT:FOR-CELL
   DONE-TASK TASK:HALT
   DONE-TASK AWAIT-END
   DONE-TASK TASK:KILL
   s" a halted owner reads an ended stream whole, each read ready at once" T-LABEL
   DONE-RC @ 0 T=
   DONE-COLLECTED atomic@ 1 T=
   DONE-LATE @ 0 T=
   LAST-STATUS @ 200 T=
   STREAM-GOT STREAM-READ @ >str HELLO$ T$=
   STOP-LOOP
   DONE-HANDLE @ CURL:CLEANUP ;


TEST-ALIGN8
variable PERFORM-RETURNED
variable HELLO-READ             \ the held peer has read the ClientHello

: PERFORM-WORK ( -- )
   1 HALT-PARKED atomic!
   HALT-HANDLE @ BODY-CAP >LEN BODY CURL:PERFORM DROP-FETCH
   1 PERFORM-RETURNED atomic!
   1 TASK:RETURN ;

\ No transfer timeout: on a peer that never answers only the halt ends PERFORM.
: PERFORM-READY ( CURL:handle -- ) {: subject:CURL:handle :}
   0 PERFORM-RETURNED ! 0 HALT-PARKED ! 0 HALT-RC ! 0 DEFER-RETURNED !
   subject HALT-HANDLE !
   subject TIME:FOREVER CURL:TIMEOUT! EXPECT-OK ;

\ Halts HALT-TASK in PERFORM-WORK and awaits its end with no deadline: the
\ halt's unwind ends it, storing no result, before PERFORM returns.
: HALTED-PERFORM ( str -- ) {: what:str :}
   HALT-TASK TASK:HALT
   HALT-TASK TASK:JOIN
   what T-LABEL
   MATCH result
      ok OF drop false TTRUE ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   PERFORM-RETURNED atomic@ 0 T=
   HALT-HANDLE @ CURL:CLEANUP ;

\ The request is at the stall path, which never answers, when the halt comes.
: CASE-HALTED-PERFORM ( -- )
   PATH-STALL$ GET-READY PERFORM-READY
   SERVER-HITS atomic@ {: before:n :}
   ['] PERFORM-WORK HALT-TASK TASK:ACTIVATE
   before HALT-HIT
   s" a task halted in PERFORM's wait for a reply ends by the halt's unwind"
   HALTED-PERFORM ;

\ Reads the ClientHello and answers nothing until the client closes.
: HELD-SERVE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   begin
      conn PLAIN-BUF REQ-CAP TCP4:TRANSFER-BYTES TCP4:READ
      MATCH TCP4:read-result
         data OF drop 1 HELLO-READ atomic! true ENDOF
         closed OF drop false ENDOF
         failed OF SERVER-FAILED false ENDOF
      ;MATCH
   0= until
   conn TCP4:CLOSE PEER-STATUS ;


: HELD-ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   conn HELD-SERVE ;


: HELD-WORK ( -- )
   PLAIN-LISTENER @ TCP4:>LISTENER {: listener:TCP4:listener :}
   listener TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF HELD-ACCEPTED ENDOF
      failed OF SERVER-FAILED ENDOF
   ;MATCH
   listener TCP4:CLOSE-LISTENER SERVER-STATUS ;


\ The halt comes once the held peer has the ClientHello, inside the handshake.
: CASE-HALTED-HANDSHAKE ( -- )
   0 HELLO-READ !
   s" a listener for the held peer opens on loopback" T-LABEL
   PLAIN-LISTENER PLAIN-PORT LISTEN-LOOPBACK TTRUE
   ['] HELD-WORK PLAIN-TASK TASK:ACTIVATE
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https" PLAIN-PORT @ s" /" SCHEME-URL CURL:URL! EXPECT-OK
   subject PERFORM-READY
   ['] PERFORM-WORK HALT-TASK TASK:ACTIVATE
   HELLO-READ 1 PLAIN-TASK TEST-WAIT:FOR-CELL
   s" a task halted in PERFORM's TLS handshake ends by the halt's unwind"
   HALTED-PERFORM
   PLAIN-TASK AWAIT-END PLAIN-TASK TASK:KILL ;

: DEFER-PERFORM-WORK ( -- )
   TASK:DEFER-ENTER
   1 HALT-PARKED atomic!
   HALT-HANDLE @ BODY-CAP >LEN BODY CURL:PERFORM
   MATCH CURL:fetch-result
      response OF 2drop ENDOF
      truncated OF 2drop ENDOF
      failed OF CURL:CODE>N HALT-RC ! ENDOF
   ;MATCH
   1 DEFER-RETURNED atomic!
   TASK:DEFER-LEAVE
   TASK:PAUSE ;

: CASE-DEFERRED-PERFORM-HALT ( -- )
   PATH-STALL$ GET-READY PERFORM-READY
   SERVER-HITS atomic@ {: before:n :}
   ['] DEFER-PERFORM-WORK HALT-TASK TASK:ACTIVATE
   before HALT-HIT
   HALT-TASK TASK:HALT
   HALT-TASK AWAIT-END
   HALT-TASK TASK:KILL
   s" a deferred halt ends PERFORM, which answers failed 42" T-LABEL
   DEFER-RETURNED atomic@ 1 T=
   HALT-RC @ 42 T=
   HALT-HANDLE @ CURL:CLEANUP ;


\ ---- a halt during a name lookup ---------------------------------------------
\ The lookup child, `-- lookup 0`, runs in LOOKUP-NAMESPACE's namespaces, where
\ the only nameserver is its quiet peer on 127.0.0.1, which hears each query and
\ answers none, so the lookup waits out the resolver's 30 s.

\ PERFORM-WORK's, into HEADER: QUIET-READ fills BODY.
: LOOKUP-WORK ( -- )
   1 HALT-PARKED atomic!
   HALT-HANDLE @ BODY-CAP >LEN HEADER CURL:PERFORM DROP-FETCH
   1 PERFORM-RETURNED atomic!
   1 TASK:RETURN ;

98 constant EADDRINUSE                 \ Linux's, where the lookup case runs

\ Whether the port of the quiet peer's last query is bound: glibc's resolver
\ holds the query's socket until its lookup ends. A bind that succeeds is closed.
: SENDER-HELD? ( -- bool )
   LOOPBACK UDP4:ADDRESS QUIET-FROM 2 + BE:U16@ UDP4:PORT UDP4:BIND
   MATCH UDP4:open-result
      opened OF UDP4:CLOSE
         MATCH UDP4:status
            ok OF ENDOF
            failed OF UDP4:ERRNO>N drop ENDOF
         ;MATCH false ENDOF
      failed OF UDP4:ERRNO>N EADDRINUSE = ENDOF
   ;MATCH ;

\ The halt comes once the quiet peer has heard the query, inside the lookup,
\ which no answer ends before the resolver's 30 s.
: LOOKUP-CHILD ( -- )
   NEW-VEC HEADER-VEC !
   LOOKUP-NAMESPACE:DNS-PORT OPEN-QUIET-AT
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" http://lookup.example/" CURL:URL! EXPECT-OK
   subject PERFORM-READY
   ['] LOOKUP-WORK HALT-TASK TASK:ACTIVATE
   [: QUIET-READ HALT-TASK TASK:DONE? or ;] TEST-WAIT:POLL
   HALT-TASK THROWN RETHROW
   s" the lookup's query reaches the quiet peer before the task ends" T-LABEL
   HALT-TASK TASK:DONE? TFALSE
   s" a task halted in PERFORM's name lookup ends by the halt's unwind"
   HALTED-PERFORM
   s" its CLEANUP leaves the lookup running, its query's socket open" T-LABEL
   SENDER-HELD? TTRUE
   CLOSE-QUIET
   HEADER VEC:DELETE ;

HB-TARGET-LINUX? [if]
: LOOKUP-ARGS ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" src/lib/net/curl-test.f" CMD:ARG+
   s" --" CMD:ARG+  s" lookup" CMD:ARG+  s" 0" CMD:ARG+ ;

: LOOKUP-NS ( CMD:command -- CMD:command )
   ['] LOOKUP-ARGS LOOKUP-NAMESPACE:RUN {: rc:n :}
   rc 0<> if CMD:OUT$ type CMD:ERR$ type then
   s" a task halted in a name lookup ends by the halt's unwind, CLEANUP included" T-LABEL
   CMD:OUT$ T-OK$ STR:CONTAINS? TTRUE
   rc 0 T= ;

: TEST-LOOKUP-HALT ( -- )
   LOOKUP-NAMESPACE:AVAILABLE? 0= if
      s" curl-test: the halted lookup case does not run: this host cannot make the namespaces (`unshare -rnm` fails)"
      type cr exit
   then
   [: LOOKUP-NS ;] CMD:WITH-COMMAND ;
[then]
HB-TARGET-LINUX? 0= [if]
\ Namespaces are Linux's: elsewhere the case does not run.
: TEST-LOOKUP-HALT ( -- ) ;
[then]


TEST-ALIGN8
\ 1: the ending task left a record, 2: the other holds two, 3: it collects them.
variable END-PHASE
variable END-RC           \ a START the two tasks made that failed
variable END-LEFT         \ the record the ending task left
variable END-OWNED        \ the ending task's listed records just before it ends
variable OTHER-FIRST      \ the record of the other task's first transfer
variable OTHER-OWNED      \ the other task's listed records after that end
variable OTHER-AFTER      \ and once it collected both

3 constant END-KEPT                       \ held, completed and cancelled
2 constant OTHER-KEPT                     \ held and completed
600000 constant KEEP-MS                   \ past the case: a cancel or abandon ends it

END-KEPT TYPED-BUFFER END-RECS n
END-KEPT TYPED-BUFFER END-HANDLES CURL:handle
OTHER-KEPT TYPED-BUFFER OTHER-HANDLES CURL:handle
OTHER-KEPT TYPED-BUFFER OTHER-CODES n

TASK:MIN-STACK TASK:TASK END-TASK
TASK:MIN-STACK TASK:TASK OTHER-TASK


\ The silent peer sends no byte, so these transfers share BODY.
: END-START ( CURL:handle -- )
   BODY-CAP >LEN BODY CURL:START
   MATCH CURL:status
      ok OF ENDOF
      failed OF CURL:CODE>N END-RC ! ENDOF
   ;MATCH ;


\ A stalled transfer held until its owner cancels or leaves it.
: HELD-READY ( -- CURL:handle )
   STALL-READY {: subject:CURL:handle :}
   subject KEEP-MS >MS CURL:TIMEOUT! EXPECT-OK
   subject ;


\ Waits on its owner's task until the transfer ended and waits to be collected.
: SETTLE-WAIT ( ^CURL:handle -- )
   [: dup @ CURL-TEST:SETTLED? ;] TEST-WAIT:POLL drop ;


: FAILED-CODE ( CURL:fetch-result -- n )
   MATCH CURL:fetch-result
      response OF 2drop -1 ENDOF
      truncated OF 2drop -1 ENDOF
      failed OF CURL:CODE>N ENDOF
   ;MATCH ;


\ Leaves one transfer, then ends holding one in flight, one completed and one
\ cancelled, each still uncollected.
: END-WORK ( -- )
   HELD-READY {: left:CURL:handle :}
   left END-START
   left CURL-TEST:INDEX END-LEFT !
   left CURL:CLEANUP
   1 END-PHASE atomic!
   [: END-PHASE atomic@ 2 >= ;] TEST-WAIT:POLL
   HELD-READY 0 END-HANDLES !
   0 END-HANDLES @ END-START
   STALL-READY 1 END-HANDLES !
   1 END-HANDLES @ END-START
   1 END-HANDLES SETTLE-WAIT
   HELD-READY 2 END-HANDLES !
   2 END-HANDLES @ END-START
   2 END-HANDLES @ CURL:CANCEL
   END-KEPT 0 ?do i END-HANDLES @ CURL-TEST:INDEX i END-RECS ! loop
   CURL-TEST:OWNED END-OWNED ! ;


\ Holds one transfer in flight and one completed across the other's end, then
\ collects both.
: OTHER-WORK ( -- )
   HELD-READY 0 OTHER-HANDLES !
   0 OTHER-HANDLES @ END-START
   0 OTHER-HANDLES @ CURL-TEST:INDEX OTHER-FIRST !
   STALL-READY 1 OTHER-HANDLES !
   1 OTHER-HANDLES @ END-START
   1 OTHER-HANDLES SETTLE-WAIT
   2 END-PHASE atomic!
   [: END-PHASE atomic@ 3 >= ;] TEST-WAIT:POLL
   CURL-TEST:OWNED OTHER-OWNED !
   0 OTHER-HANDLES @ CURL:CANCEL
   OTHER-KEPT 0 ?do
      i OTHER-HANDLES @ CURL:AWAIT FAILED-CODE i OTHER-CODES !
   loop
   CURL-TEST:OWNED OTHER-AFTER ! ;


: END-FREED? ( -- bool )
   END-KEPT 0 ?do i END-RECS @ CURL-TEST:FREE? 0= if false unloop exit then loop
   true ;


\ A task's end abandons the records it holds and no other: the record it left
\ before, now the other task's, and the other's second, live across the end.
: CASE-OWNER-END ( -- )
   0 END-PHASE ! 0 END-RC ! -1 END-OWNED ! -1 OTHER-OWNED ! -1 OTHER-AFTER !
   CURL:LOOP-START
   ['] END-WORK END-TASK TASK:ACTIVATE
   END-PHASE 1 END-TASK TEST-WAIT:FOR-CELL
   ['] OTHER-WORK OTHER-TASK TASK:ACTIVATE
   END-PHASE 2 OTHER-TASK TEST-WAIT:FOR-CELL
   END-TASK AWAIT-END
   END-TASK TASK:KILL
   s" a task lists the records it holds and not the one it left" T-LABEL
   END-RC @ 0 T=
   END-OWNED @ END-KEPT T=
   s" the record the task left carries the other task's transfer" T-LABEL
   OTHER-FIRST @ END-LEFT @ T=
   s" a task's end abandons each record it holds, which the loop frees" T-LABEL
   END-KEPT 0 ?do i END-RECS @ CURL-TEST:GONE? TTRUE loop
   [: END-FREED? ;] TEST-WAIT:POLL
   3 END-PHASE atomic!
   OTHER-TASK AWAIT-END
   OTHER-TASK TASK:KILL
   s" another task's records outlive that end and their owner collects them"
   T-LABEL
   END-RC @ 0 T=
   OTHER-OWNED @ OTHER-KEPT T=
   0 OTHER-CODES @ 42 T=
   1 OTHER-CODES @ 28 T=
   OTHER-AFTER @ 0 T=
   STOP-LOOP
   END-KEPT 0 ?do i END-HANDLES @ CURL:CLEANUP loop
   OTHER-KEPT 0 ?do i OTHER-HANDLES @ CURL:CLEANUP loop ;


: CASE-RESTART ( -- )
   CURL:LOOP-START
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" the loop starts again after a stop and carries a transfer" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   CURL:LOOP-STOP ;


\ Returns once STREAM-BODY has filled the hold and the server has sent the rest,
\ so none of its writes meets a reset; the pause may come after the return.
: STREAM-PAUSED ( CURL:handle -- ) {: subject:CURL:handle :}
   0 STREAM-ACK atomic! 0 STREAM-DONE atomic!
   subject OWNER-HANDLE !
   subject CURL:STREAM-START EXPECT-OK
   [: OWNER-HANDLE @ CURL-TEST:HELD CURL-TEST:HOLD >= ;] TEST-WAIT:POLL
   1 STREAM-ACK atomic!
   STREAM-SETTLED ;


\ Pinned class (Linux, Windows; curl.f's header says why): both libraries
\ run again unaided.
HB-TARGET-MACOS? 0= [if]
: STREAM-RESTART ( CURL:handle -- ) {: subject:CURL:handle :}
   subject STREAM-PAUSED
   subject CURL:CANCEL
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 42 T= ENDOF
   ;MATCH
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;


\ Both libraries let a handle whose transfer ended while paused run again.
: CASE-STREAM-RESTART ( -- )
   s" a handle cancelled while its stream was paused starts again" T-LABEL
   PATH-STREAM-PAST$ GET-READY STREAM-RESTART
   HB-TARGET-LINUX? if
      s" an impersonating handle cancelled while paused starts again" T-LABEL
      PATH-STREAM-PAST$ IMPERSONATING-GET STREAM-RESTART
   then ;
[then]
\ System class (macOS): curl.f's pause limit reset runs it again.
HB-TARGET-MACOS? [if]
: CASE-STREAM-RESTART ( -- )
   PATH-STREAM-PAST$ GET-READY {: subject:CURL:handle :}
   subject STREAM-PAUSED
   subject CURL:CANCEL
   subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
   MATCH CURL:chunk-result
      chunk OF 2drop false TTRUE ENDOF
      response OF drop false TTRUE ENDOF
      failed OF CURL:CODE>N 42 T= ENDOF
   ;MATCH
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" a handle cancelled while its stream was paused starts again" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;
[then]


: STREAM-CODE ( CURL:handle -- n ) {: subject:CURL:handle :}
   begin
      subject STREAM-CHUNK STREAM-CAP >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF 2drop true 0 ENDOF
         response OF drop false 0 ENDOF
         failed OF CURL:CODE>N false swap ENDOF
      ;MATCH
   swap while drop repeat ;


\ On the loop task: libcurl forbids using one handle from two threads at once.
: LIMIT-PIECE ( -- )
   OWNER-HANDLE @ PAUSED-MS >MS CURL:TIMEOUT! EXPECT-OK
   1 LIMIT-SET atomic! ;


\ Pinned class (Linux, Windows; curl.f's header says why): both libraries
\ run again unaided.
HB-TARGET-MACOS? 0= [if]
\ The limit is set at the pause, which nothing ends, and the loop is woken once
\ the stream is older than it: libcurl arms no timer for a limit set in flight.
\ The labels name the timeout and then the restart.
: STREAM-TIMEOUT-RESTART ( str str CURL:handle -- )
   {: timed:str again:str subject:CURL:handle :}
   timed T-LABEL T-LABEL.
   0 LIMIT-SET atomic!
   [: LIMIT-PIECE ;] CURL-TEST:ON-PAUSE
   subject STREAM-PAUSED
   [: LIMIT-SET atomic@ 1 = ;] TEST-WAIT:POLL
   PAUSED-MS >MS TASK:SLEEP
   CURL-TEST:WAKE
   [: OWNER-HANDLE @ CURL-TEST:SETTLED? ;] TEST-WAIT:POLL
   subject STREAM-CODE 28 T=
   again T-LABEL T-LABEL.
   subject TIME:FOREVER CURL:TIMEOUT! EXPECT-OK
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;


: CASE-STREAM-TIMEOUT-RESTART ( -- )
   s" a stream paused past its time limit fails as timed out"
   s" a handle timed out while its stream was paused starts again"
   PATH-STREAM-PAST$ GET-READY STREAM-TIMEOUT-RESTART
   HB-TARGET-LINUX? if
      s" an impersonating stream paused past its time limit fails as timed out"
      s" an impersonating handle timed out while paused starts again"
      PATH-STREAM-PAST$ IMPERSONATING-GET STREAM-TIMEOUT-RESTART
   then ;
[then]
\ System class (macOS): curl.f's pause limit reset runs it again.
HB-TARGET-MACOS? [if]
\ The limit is set at the pause, which nothing ends, and the loop is woken once
\ the stream is older than it: libcurl arms no timer for a limit set in flight.
: CASE-STREAM-TIMEOUT-RESTART ( -- )
   s" a stream paused past its time limit fails as timed out"
   T-LABEL T-LABEL.
   PATH-STREAM-PAST$ GET-READY {: subject:CURL:handle :}
   0 LIMIT-SET atomic!
   [: LIMIT-PIECE ;] CURL-TEST:ON-PAUSE
   subject STREAM-PAUSED
   [: LIMIT-SET atomic@ 1 = ;] TEST-WAIT:POLL
   PAUSED-MS >MS TASK:SLEEP
   CURL-TEST:WAKE
   [: OWNER-HANDLE @ CURL-TEST:SETTLED? ;] TEST-WAIT:POLL
   subject STREAM-CODE 28 T=
   s" a handle timed out while its stream was paused starts again"
   T-LABEL T-LABEL.
   subject TIME:FOREVER CURL:TIMEOUT! EXPECT-OK
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$= ;
[then]


: START-COLD ( -- )
   COLD-HANDLE @ BODY-CAP >LEN BODY CURL:START EXPECT-OK ;

: START-COLD-STREAM ( -- )
   COLD-HANDLE @ CURL:STREAM-START EXPECT-OK ;


\ Into an empty vector, each piece of the trickle the block cannot hold pauses
\ the transfer until AWAIT has grown it.
: VEC-PAUSED ( ^VEC:vector<u8> -- ) {: v:^ :}
   PATH-TRICKLE$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN v CURL:START EXPECT-OK
   subject AWAIT-ONE
   subject CURL:CLEANUP
   s" a body past the vector's room arrives whole through AWAIT's growth" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-LEN @ DRIBBLE-U T=
   v VEC:COUNT DRIBBLE-U T=
   v VEC:BYTES DRIBBLE$ T$= ;


: VEC-RESERVED ( ^VEC:vector<u8> -- ) {: v:^ :}
   v BODY-CAP VEC:RESERVE
   v VEC:BYTES STR:DATA {: block:^ :}
   PATH-TRICKLE$ GET-READY {: subject:CURL:handle :}
   subject BODY-CAP >LEN v CURL:START EXPECT-OK
   subject AWAIT-ONE
   subject CURL:CLEANUP
   s" a vector reserved to the limit before START keeps its block" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   v VEC:BYTES DRIBBLE$ T$=
   v VEC:BYTES STR:DATA block = TTRUE ;


\ START appends after what the vector holds; a limit of 0 appends nothing.
: VEC-NO-LIMIT ( ^VEC:vector<u8> -- ) {: v:^ :}
   s" x" v VEC:APPEND
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject 0 >LEN v CURL:START EXPECT-OK
   subject AWAIT-ONE
   subject CURL:CLEANUP
   s" a limit of 0 takes no body and leaves the vector as it was" T-LABEL
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-LEN @ 0 T=
   v VEC:BYTES s" x" T$= ;


\ Into an empty vector, the body's one piece waits for AWAIT's growth and is
\ handed back on the resume, where the limit cuts it.
: CUT-RESUMED ( ^VEC:vector<u8> bool -- ) {: v:^ h2:bool :}
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   h2 if subject CURL-TEST:H2-PRIOR EXPECT-OK then
   subject 5 >LEN v CURL:START EXPECT-OK
   subject AWAIT-ONE
   subject CURL:CLEANUP
   LAST-KIND @ KIND-TRUNCATED T=
   LAST-STATUS @ 200 T=
   LAST-LEN @ 5 T=
   v VEC:BYTES s" hello" T$= ;


: VEC-CUT-RESUMED ( ^VEC:vector<u8> -- )
   s" a limit cutting a resumed piece truncates the body" T-LABEL
   false CUT-RESUMED ;


: VEC-CUT-RESUMED-H2 ( ^VEC:vector<u8> -- )
   s" an HTTP/2 limit cutting a resumed piece truncates the body" T-LABEL
   true CUT-RESUMED ;


\ The heap's allocator, but a block grows to 4 bytes at most.
TYPED-VARIABLE TIGHT-ALLOCATOR ALLOC:allocator

: TIGHT-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   HEAP:ALLOCATOR len ALLOC:BYTES drop ;

: TIGHT-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   new 4 > if E-MEM-SIZE throw then
   HEAP:ALLOCATOR block old new ALLOC:RESIZE drop ;

: TIGHT-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   HEAP:ALLOCATOR p ALLOC:FREE ;

: TIGHT-FILL ( -- )
   TIGHT-ALLOCATOR BYTE-VIEW
   [: TIGHT-ALLOC ;] [: TIGHT-RESIZE ;] [: TIGHT-FREE ;]
   TIGHT-ALLOCATOR ALLOC:INIT ;

TIGHT-FILL


\ Its first block comes from TIGHT-ALLOC, so it is reserved before any piece.
: NEW-TIGHT ( -- ^VEC:vector<u8> )
   TIGHT-ALLOCATOR 0 [type] u8 VEC:NEW
   dup 4 VEC:RESERVE ;


\ A growth the allocator rejects leaves no record in flight: the handle starts
\ again.
: TIGHT-RUN ( ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: v:^ tight:^ :}
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject 7 >LEN tight CURL:START EXPECT-OK
   s" AWAIT throws the growth the allocator rejected" T-LABEL
   [: subject CURL:AWAIT DROP-FETCH ;] E-MEM-SIZE TTHROWSQ
   subject 7 >LEN v CURL:START EXPECT-OK
   subject AWAIT-ONE
   s" a handle whose AWAIT threw starts again" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   v VEC:BYTES HELLO$ T$=
   s" PERFORM throws the growth the allocator rejected" T-LABEL
   [: subject 7 >LEN tight CURL:PERFORM DROP-FETCH ;] E-MEM-SIZE TTHROWSQ
   subject CURL:CLEANUP ;


: VEC-REJECTED ( ^VEC:vector<u8> -- ) {: v:^ :}
   NEW-TIGHT {: tight:^ :}
   [: v tight TIGHT-RUN ;] [: tight VEC:DELETE ;] finally ;


: VEC-CASE ( [ ^VEC:vector<u8> -- ] -- ) {: body :}
   RESULT-RESET
   NEW-VEC {: v:^ :}
   [: v body execute ;] [: v VEC:DELETE ;] finally ;


: CASE-VECTORS ( -- )
   [: VEC-PAUSED ;] VEC-CASE
   [: VEC-RESERVED ;] VEC-CASE
   [: VEC-NO-LIMIT ;] VEC-CASE
   [: VEC-CUT-RESUMED ;] VEC-CASE
   [: VEC-CUT-RESUMED-H2 ;] VEC-CASE
   [: VEC-REJECTED ;] VEC-CASE ;


: H2-READY ( -- CURL:handle )
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject CURL-TEST:H2-PRIOR EXPECT-OK
   subject ;


\ The peer ends neither stream until both are open on its one connection.
: H2-SHARED ( ^VEC:vector<u8> -- ) {: v:^ :}
   v BODY-CAP VEC:RESERVE
   0 H2-SEEN atomic! 0 H2-PAIRED atomic! 1 H2-PAIR atomic!
   H2-READY {: one:CURL:handle :}
   one BODY-CAP >LEN BODY CURL:START EXPECT-OK
   [: H2-SEEN atomic@ 0<> ;] TEST-WAIT:POLL
   H2-READY {: two:CURL:handle :}
   two CURL-TEST:H2-PIPEWAIT EXPECT-OK
   two BODY-CAP >LEN v CURL:START EXPECT-OK
   [: H2-PAIRED atomic@ 0<> ;] TEST-WAIT:POLL
   one AWAIT-ONE
   s" two transfers on one HTTP/2 connection both answer" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ HELLO$ T$=
   two AWAIT-ONE
   LAST-KIND @ KIND-RESPONSE T=
   v VEC:BYTES HELLO$ T$=
   s" both name the HTTP/2 connection they shared" T-LABEL
   one CURL:CONNECTION-ID {: id:n :}
   id 0 >= TTRUE
   two CURL:CONNECTION-ID id T=
   one CURL:CLEANUP
   two CURL:CLEANUP ;


: CASE-H2-SHARED ( -- )
   [: H2-SHARED ;] VEC-CASE ;


\ The loop maps the check's refusal as PERFORM does; nobody listens on the
\ closed port, so a connection the check let through fails as 7.
: CASE-PUBLIC-ONLY ( -- )
   s" https" CLOSED-PORT @ s" /" SCHEME-URL PUBLIC-READY
   {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP
   s" START and AWAIT answer NOT-PUBLIC for a loopback address" T-LABEL
   REFUSED-AS-NOT-PUBLIC ;


: TEST-MULTI ( -- )
   PATH-HELLO$ GET-READY COLD-HANDLE !
   s" a transfer started before the loop is running is rejected" T-LABEL
   [: START-COLD ;] CURL:E-STATE TTHROWSQ
   [: START-COLD-STREAM ;] CURL:E-STATE TTHROWSQ
   COLD-HANDLE @ CURL:CLEANUP
   CURL:LOOP-START
   s" a second LOOP-START is rejected" T-LABEL
   [: CURL:LOOP-START ;] CURL:E-STATE TTHROWSQ
   CASE-PUBLIC-ONLY
   CASE-RETRY-DEFAULT
   CASE-PARTS-RESENT
   CASE-RETRY-FRESH
   CASE-PUBLIC-FRESH
   PARITY-LIMITS
   CASE-STREAM-RESTART
   CASE-STREAM-TIMEOUT-RESTART
   CASE-VECTORS
   CASE-STREAM-HELD
   CASE-STREAM-END-WAKE
   CASE-STREAM-ENDED-FAIL
   CASE-PIECE-NS
   CASE-STREAM-MODES
   CASE-STREAM-HTTP-ERROR
   CASE-STREAM-FAILURES
   CASE-STREAM-PARTIAL
   CASE-STREAM-BAD-CHUNK
   CASE-STREAM-CUT-HEAD
   CASE-MULTI-CUT-HEAD
   CASE-STREAM-HINT-CUT
   CASE-STREAM-BOUNDED
   CASE-STREAM-TWO
   CASE-H2-SHARED
   CASE-HEADER-REUSE
   TEST-TYPED-POST
   CASE-RETRY-NOW
   CASE-HEADER-INDEPENDENT
   CASE-MANY
   CASE-STALLED
   CASE-CANCEL
   CASE-CANCEL-ENDED
   CASE-OWNER
   CASE-HALTED-VECTOR
   CASE-CANCEL-UNLOCKED
   CASE-CANCEL-STREAM-OTHER-TASK
   CASE-HALTED-STREAM
   CURL:LOOP-START
   CASE-DEFERRED-STREAM-HALT
   CURL:LOOP-START
   CASE-HALTED
   CURL:LOOP-START
   CASE-HALTED-FETCH
   CURL:LOOP-START
   CASE-HALTED-LATE
   CURL:LOOP-START
   0 CASE-EARLY-EXIT
   CURL:LOOP-START
   1 CASE-EARLY-EXIT
   CURL:LOOP-START
   0 CASE-CLEANUP-OWNED
   CURL:LOOP-START
   1 CASE-CLEANUP-OWNED
   CURL:LOOP-START
   CASE-HALTED-DONE
   CURL:LOOP-START
   CASE-HALTED-STREAM-DONE
   CASE-HALTED-PERFORM
   CASE-HALTED-HANDSHAKE
   CASE-DEFERRED-PERFORM-HALT
   CASE-OWNER-END
   CASE-RESTART ;


: TEST-SERVER ( -- )
   s" the server task reported no fault" T-LABEL
   SERVER-BAD @ 0 T=
   SERVER-ERRNO @ 0 T= ;


: TEST-HTTPS ( -- )
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" https://example.com/" CURL:URL! EXPECT-OK
   subject true CURL:FOLLOW! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   subject CURL:CLEANUP
   s" HTTPS to a public endpoint succeeds over the system CA bundle" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   s" https://example.com/" PUBLIC-FETCH
   s" PUBLIC-ONLY! lets a public address through" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T= ;


: PUBLIC-REFUSED ( str -- ) {: url:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject url CURL:URL! EXPECT-OK
   subject PEER-REFUSED
   subject CURL:CLEANUP ;


\ An untrusted root and a name mismatch fail as unverified, 60, never as 35,
\ which LOST? reads as a lost exchange.
: TEST-UNVERIFIED ( -- )
   s" a public host under a root no store holds is refused as unverified" T-LABEL
   s" https://untrusted-root.badssl.com/" PUBLIC-REFUSED
   s" a public host's certificate for another name is refused as unverified" T-LABEL
   s" https://wrong.host.badssl.com/" PUBLIC-REFUSED
   s" a public host's expired certificate is refused as unverified" T-LABEL
   s" https://expired.badssl.com/" PUBLIC-REFUSED ;


\ Windows has no descriptor limit to starve.
HB-TARGET-WINDOWS? 0= [if]
\ Duplicates stdin until the limit rejects one: true when it did.
: FILL ( -- bool )
   0 FILLED !
   begin
      FILLED @ SOFT-LIMIT < while
      0 F-DUPFD 0 fcntl {: fd:n :}
      fd 0 < if true exit then
      fd FILLED @ FILLER !
      1 FILLED +!
   repeat
   false ;


: CLOSE-FILLERS ( -- )
   begin FILLED @ 0 > while
      -1 FILLED +!
      FILLED @ FILLER @ close
   repeat ;


: STARVED-START ( -- )
   SOFT-LIMIT FD-LIMIT:SOFT!
   [: FILL TTRUE CURL:LOOP-START ;]
   [: CLOSE-FILLERS [: SAVED-LIMIT @ FD-LIMIT:SOFT! ;] catch 0 T= ;] finally ;


\ Pinned class (Linux; curl.f's header says why): libcurl 8.24's failure.
HB-TARGET-MACOS? 0= [if]
\ With the descriptor table full, libcurl makes no wake socket for the multi
\ handle, the loop's first descriptor once an earlier test ran global init.
\ LOOP-START makes only the plain library's multi handle, and libcurl 8.24
\ fails curl_multi_init when its wake socket fails (multi.c:318), so
\ curl_multi_wakeup never answers 9 here.
: TEST-WAKE-REJECTED ( -- )
   FD-LIMIT:SOFT SAVED-LIMIT !
   s" stderr.txt" CAPTURE-BUF UNDER-ROOT {: u:n :}
   ARENA:NEW {: a:^ :}
   s" a failed wake is CURL:E-LOOP" T-LABEL
   [: STARVED-START ;] CAPTURE-BUF u >str a STDERR:CAPTURING
   {: text:str :}
   CURL:E-LOOP T=
   s" CURL logs the call that failed, its answer and the cause" T-LABEL
   text s"  error curl: the loop has no multi handle: curl_multi_init answered NULL, as a full descriptor table or no memory causes"
   STR:CONTAINS? TTRUE
   a ARENA:RELEASE ;
[then]
\ System class (macOS): the failure either call of the system libcurl
\ reports.
HB-TARGET-MACOS? [if]
\ With the descriptor table full, libcurl makes no wake socket for the multi
\ handle, the loop's first descriptor once an earlier test ran global init.
\ libcurl 8.5 says so at curl_multi_wakeup, 8.23 at curl_multi_init.
: TEST-WAKE-REJECTED ( -- )
   FD-LIMIT:SOFT SAVED-LIMIT !
   s" stderr.txt" CAPTURE-BUF UNDER-ROOT {: u:n :}
   ARENA:NEW {: a:^ :}
   s" a failed wake is CURL:E-LOOP" T-LABEL
   [: STARVED-START ;] CAPTURE-BUF u >str a STDERR:CAPTURING
   {: text:str :}
   CURL:E-LOOP T=
   s" CURL logs the call that failed, its answer and the cause" T-LABEL
   text s"  error curl: the loop cannot be woken: curl_multi_wakeup answered 9; 9 means libcurl made no wake socket for the multi handle, as a full descriptor table causes"
   STR:CONTAINS?
   text s"  error curl: the loop has no multi handle: curl_multi_init answered NULL, as a full descriptor table or no memory causes"
   STR:CONTAINS? or TTRUE
   a ARENA:RELEASE ;
[then]
[then]
HB-TARGET-WINDOWS? [if]
: TEST-WAKE-REJECTED ( -- ) ;
[then]


: LOOPS-FETCH ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN MULTI-FETCH
   subject CURL:CLEANUP ;


\ WITH-LOOP starts the CURL loop itself. E-OPERAND is a code it never throws.
: TEST-WITH-LOOP ( -- )
   PATH-HELLO$ GET-READY [: LOOPS-FETCH ;] CURL:WITH-LOOP
   s" WITH-LOOP carries a transfer to the server" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   BODY$ HELLO$ T$=
   s" WITH-LOOP stops the CURL loop when the step returns" T-LABEL
   [: CURL:LOOP-STOP ;] CURL:E-STATE TTHROWSQ
   s" a second WITH-LOOP runs a step and passes its throw on" T-LABEL
   [: [: CURL:E-OPERAND throw ;] CURL:WITH-LOOP ;] CURL:E-OPERAND TTHROWSQ
   s" the CURL loop is stopped after the step threw" T-LABEL
   [: CURL:LOOP-STOP ;] CURL:E-STATE TTHROWSQ
   s" WITH-LOOP passes a LOOP-STOP's throw on" T-LABEL
   [: [: CURL:LOOP-STOP ;] CURL:WITH-LOOP ;] CURL:E-STATE TTHROWSQ ;


: TRIED-ID ( CURL:handle -- ) {: subject:CURL:handle :}
   LAST-CODE @ 7 T=
   subject CURL:CONNECTION-ID 0 >= TTRUE ;


\ PERFORM, a loop and a restarted loop each number connections
\ from 0, so each step's id may equal the step's before.
: CLOSED-IDS ( CURL:handle -- ) {: subject:CURL:handle :}
   subject BODY-CAP >LEN FETCH
   s" a PERFORM to a closed port names the connection it tried" T-LABEL
   subject TRIED-ID
   subject BODY-CAP >LEN MULTI-FETCH
   s" a START after it on the same handle names its own" T-LABEL
   subject TRIED-ID
   CURL:LOOP-STOP
   CURL:LOOP-START
   subject BODY-CAP >LEN MULTI-FETCH
   s" a START on a restarted loop names its own" T-LABEL
   subject TRIED-ID
   subject s" http://[" CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" a PERFORM that opens no socket names no connection" T-LABEL
   LAST-CODE @ 3 T=
   subject CURL:CONNECTION-ID 0 < TTRUE ;


: TEST-CLOSED-ID ( -- )
   CLOSED-HANDLE {: subject:CURL:handle :}
   subject [: CLOSED-IDS ;] CURL:WITH-LOOP
   subject CURL:CLEANUP ;


\ The test gate: counts each call, keeps the status, appends the block.
: GATE-SEEN ( ^VEC:vector<u8> CURL:http-status str -- bool )
   {: v:^ status:CURL:http-status block:str :}
   1 GATE-CALLS +!
   status CURL:HTTP-STATUS>N GATE-STATUS !
   block v VEC:APPEND
   GATE-PASS @ 0<> ;


: GATE-ARM ( CURL:handle ^VEC:vector<u8> bool -- )
   {: subject:CURL:handle seen:^ pass:bool :}
   0 GATE-CALLS ! 0 GATE-STATUS !
   pass if 1 else 0 then GATE-PASS !
   seen 0 VEC:RESIZE
   subject [: GATE-SEEN ;] seen CURL:HEADER-GATE! EXPECT-OK ;


\ A gate that throws, as a caller's reading of the block might.
: GATE-FAULT ( ^VEC:vector<u8> CURL:http-status str -- bool )
   GATE-SEEN drop -12345 throw ;


\ Far past a loopback head, so only the gate can end the 503 well before it.
3000 constant GATE-TIMEOUT-MS


: CASE-GATE-REFUSED ( ^VEC:vector<u8> -- CURL:handle ) {: seen:^ :}
   PATH-GATE-HELD$ GET-READY {: subject:CURL:handle :}
   subject GATE-TIMEOUT-MS >MS CURL:TIMEOUT! EXPECT-OK
   subject seen false GATE-ARM
   mono-ns {: started:n :}
   subject BODY-CAP >LEN FETCH
   started ELAPSED-MS {: elapsed:n :}
   s" a gate refusing a 503 whose body never comes ends PERFORM at its head"
   T-LABEL
   elapsed GATE-TIMEOUT-MS 2 / < TTRUE
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 503 T=
   LAST-LEN @ 0 T=
   UNTOUCHED? TTRUE
   subject CURL:GATED? TTRUE
   GATE-CALLS @ 1 T=
   GATE-STATUS @ 503 T=
   seen VEC:BYTES GATE-HELD$ T$=
   s" a gated stop's headers read as an idle handle's" T-LABEL
   subject GATE-HELD$ HEADER-EXACT
   subject CURL:RESPONSE-STATUS 503 T=
   subject CURL:HEADERS-ENDED? TTRUE
   subject CURL:RETRY-AFTER 5 T=
   subject ;


\ On the refused case's handle, as a caller asking again after a refusal.
: CASE-GATE-PASSED ( CURL:handle ^VEC:vector<u8> -- )
   {: subject:CURL:handle seen:^ :}
   subject PATH-INTERIM$ URL-FOR CURL:URL! EXPECT-OK
   subject seen true GATE-ARM
   subject BODY-CAP >LEN FETCH
   s" a gate answering true leaves the reply whole and GATED? false" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ JSON$ T$=
   subject CURL:GATED? TFALSE
   s" the gate is asked once, with the final block, past 100 and 103" T-LABEL
   GATE-CALLS @ 1 T=
   GATE-STATUS @ 200 T=
   seen VEC:BYTES INTERIM-FINAL$ T$=
   subject CURL:CLEANUP ;


: CASE-GATE-THROWN ( ^VEC:vector<u8> -- ) {: seen:^ :}
   PATH-GATE-HELD$ GET-READY {: subject:CURL:handle :}
   subject GATE-TIMEOUT-MS >MS CURL:TIMEOUT! EXPECT-OK
   0 GATE-CALLS !
   seen 0 VEC:RESIZE
   subject [: GATE-FAULT ;] seen CURL:HEADER-GATE! EXPECT-OK
   s" PERFORM rethrows its gate's throw once the transfer ends" T-LABEL
   [: subject BODY-CAP >LEN FETCH ;] -12345 TTHROWSQ
   GATE-CALLS @ 1 T=
   UNTOUCHED? TTRUE
   subject CURL:CLEANUP ;


: CASE-GATE-RESET ( ^VEC:vector<u8> -- ) {: seen:^ :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject seen false GATE-ARM
   subject CURL:RESET EXPECT-OK
   subject PATH-HELLO$ URL-FOR CURL:URL! EXPECT-OK
   subject BODY-CAP >LEN FETCH
   s" RESET clears the gate" T-LABEL
   LAST-KIND @ KIND-RESPONSE T=
   LAST-STATUS @ 200 T=
   BODY$ HELLO$ T$=
   GATE-CALLS @ 0 T=
   subject CURL:GATED? TFALSE
   subject CURL:CLEANUP ;


: GATED-STARTS ( -- )
   s" START and STREAM-START refuse a gated handle with the loop running" T-LABEL
   [: GATE-HANDLE @ CURL:STREAM-START drop ;] CURL:E-STATE TTHROWSQ
   [: GATE-HANDLE @ BODY-CAP >LEN BODY CURL:START drop ;] CURL:E-STATE TTHROWSQ ;


: CASE-GATE-STREAM ( ^VEC:vector<u8> -- ) {: seen:^ :}
   PATH-HELLO$ GET-READY {: subject:CURL:handle :}
   subject seen true GATE-ARM
   subject GATE-HANDLE !
   [: GATED-STARTS ;] CURL:WITH-LOOP
   subject CURL:CLEANUP ;


: TEST-GATE ( -- )
   NEW-VEC {: seen:^ :}
   seen CASE-GATE-REFUSED seen CASE-GATE-PASSED
   seen CASE-GATE-THROWN
   seen CASE-GATE-RESET
   seen CASE-GATE-STREAM
   seen VEC:DELETE ;


: OPT-IN ( -- )
   NET-TESTS? 0= if exit then
   TEST-HTTPS
   TEST-UNVERIFIED ;


: PREPARE ( -- )
   NEW-VEC BODY-VEC !
   BODY BODY-CAP VEC:RESERVE
   NEW-VEC HEADER-VEC !
   MAKE-ROOT
   WRITE-FIXTURES
   DRIBBLE-FILL
   STREAM-FILL
   START-SERVER
   OPEN-SILENT ;


: TEARDOWN ( -- )
   BODY VEC:DELETE
   HEADER VEC:DELETE
   END-SERVER
   CLOSE-SILENT
   ROOT$ FS:REMOVE-TREE ;


: CHILD-RUN ( -- )
   1 SCRIPT-ARGV$ STR:>NUMBER?
   MATCH option
      some OF SERVER-PORT ! ENDOF
      none OF s" curl-test: PORT is not a number" EXIT-STATUS:USAGE die ENDOF
   ;MATCH
   0 SCRIPT-ARGV$ STOP-MODE? if 0 SCRIPT-ARGV$ STOP-CHILD exit then
   NEW-VEC BODY-VEC !
   MAKE-ROOT
   0 SCRIPT-ARGV$ s" lookup" STR:= if LOOKUP-CHILD else 0 SCRIPT-ARGV$ CHILD-CASES then
   BODY VEC:DELETE
   ROOT$ FS:REMOVE-TREE ;


public

\ Pinned class (Linux, Windows; curl.f's header says why): the pinned
\ cases.
HB-TARGET-MACOS? 0= [if]
: RUN ( -- )
   T-RESET
   SCRIPT-ARGC 0 > if CHILD-RUN T-REPORT exit then
   PREPARE
   TEST-PROXY
   TEST-STOP
   TEST-LOOKUP-HALT
   TEST-AGENT
   TEST-GET
   TEST-CONNECTION
   TEST-MISSING
   TEST-HEADER
   TEST-CODED
   TEST-HUGE-POST
   TEST-NO-EXPECT-WAIT
   TEST-BORROWED-POST
   TEST-PARTS-POST
   TEST-CODED-PARTS
   TEST-BODY-FORMS
   TEST-METHOD
   TEST-REDIRECT-VERBS
   TEST-RESET
   TEST-BODY-SET
   TEST-SOCKET-LIMIT
   TEST-UDP-SOCKET
   TEST-TFTP-RESEND
   TEST-COOKIES
   TEST-COOKIE-LINES
   TEST-SENT-COOKIES
   TEST-RETRIED-COOKIES
   TEST-LIMITS
   TEST-HUGE
   TEST-RESPONSE-HEADERS
   TEST-CUT-BODY-HEADERS
   TEST-HEADER-REDIRECT
   TEST-HEADER-FIELD
   TEST-HEADER-INTERIM
   TEST-GATE
   TEST-TIMEOUT
   TEST-CUT-HEAD
   TEST-HEADERS-ENDED
   TEST-EFFECTIVE-URL
   TEST-CR-END
   TEST-FOLD-BLANK
   TEST-REJECTED
   TEST-OS-ERRNO
   TEST-RESEND-ERRNO
   TEST-RESEND-CAUSE
   TEST-MALFORMED
   TEST-VERSION
   TEST-PROXY-CAUSE
   TEST-PROXY-AUTH
   TEST-SOCKS5-AUTH
   TEST-CONNECT-STATUS
   TEST-USED-PROXY
   TEST-PROXY-AUTH-USED
   TEST-TUNNEL-REJECTED
   TEST-REDIRECT-REJECTED
   TEST-TLS-PLAIN
   TEST-PUBLIC-ADDRESS
   TEST-PUBLIC-ONLY
   TEST-HTTPS-DIRECT
   TEST-PEER
   TEST-LOW-SPEED
   TEST-WINDOW
   TEST-CONNECT-WINDOW
   TEST-NO-URL
   TEST-FILE-SCHEME
   TEST-REJECTIONS
   TEST-LONG-TEXT
   TEST-HOST:SNAPSHOT
   TEST-MULTI
   TEST-WAKE-REJECTED
   TEST-WITH-LOOP
   TEST-CLOSED-ID
   OPT-IN
   TEARDOWN
   TEST-SERVER
   T-REPORT
   s" curl-test: ok" type cr ;
[then]
\ System class (macOS): the system class's cases.
HB-TARGET-MACOS? [if]
: RUN ( -- )
   T-RESET
   SCRIPT-ARGC 0 > if CHILD-RUN T-REPORT exit then
   PREPARE
   TEST-PROXY
   TEST-STOP
   TEST-AGENT
   TEST-GET
   TEST-CONNECTION
   TEST-MISSING
   TEST-HEADER
   TEST-CODED
   TEST-HUGE-POST
   TEST-NO-EXPECT-WAIT
   TEST-BORROWED-POST
   TEST-PARTS-POST
   TEST-CODED-PARTS
   TEST-BODY-FORMS
   TEST-METHOD
   TEST-REDIRECT-VERBS
   TEST-RESET
   TEST-BODY-SET
   TEST-SOCKET-LIMIT
   TEST-UDP-SOCKET
   TEST-TFTP-RESEND
   TEST-COOKIES
   TEST-COOKIE-LINES
   TEST-SENT-COOKIES
   TEST-RETRIED-COOKIES
   TEST-LIMITS
   TEST-HUGE
   TEST-RESPONSE-HEADERS
   TEST-CUT-BODY-HEADERS
   TEST-HEADER-REDIRECT
   TEST-HEADER-FIELD
   TEST-HEADER-INTERIM
   TEST-GATE
   TEST-TIMEOUT
   TEST-CUT-HEAD
   TEST-HEADERS-ENDED
   TEST-EFFECTIVE-URL
   TEST-CR-END
   TEST-FOLD-BLANK
   TEST-REJECTED
   TEST-OS-ERRNO
   TEST-MALFORMED
   TEST-PROXY-CAUSE
   TEST-PROXY-AUTH
   TEST-SOCKS5-AUTH
   TEST-CONNECT-STATUS
   TEST-USED-PROXY
   TEST-TLS-PLAIN
   TEST-PUBLIC-ADDRESS
   TEST-PUBLIC-ONLY
   TEST-HTTPS-DIRECT
   TEST-PEER
   TEST-LOW-SPEED
   TEST-WINDOW
   TEST-CONNECT-WINDOW
   TEST-NO-URL
   TEST-FILE-SCHEME
   TEST-REJECTIONS
   TEST-LONG-TEXT
   TEST-HOST:SNAPSHOT
   TEST-MULTI
   TEST-WAKE-REJECTED
   TEST-WITH-LOOP
   TEST-CLOSED-ID
   OPT-IN
   TEARDOWN
   TEST-SERVER
   T-REPORT
   s" curl-test: ok" type cr ;
[then]

;package

CURL-TEST:RUN
