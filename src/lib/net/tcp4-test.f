\ tcp4-test.f - a loopback TCP connection carries bytes both ways.
\ One process holds both peers: a listener task blocks in ACCEPT while the main
\ task connects, writes and reads back. Every timed wait runs in AIO.
\ Run: bin/hb --load src/lib/net/tcp4-test.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/memory.f
require src/lib/task.f
require test/host-threads.f
require src/lib/os-socket.f
require src/lib/os-file.f
require src/lib/fd.f
require src/lib/le.f
require src/lib/net/tcp4.f
require src/lib/time.f

package TCP4-TEST

CAST: BLEN>N ( NUMBER:byte-len -- n )

$7F000001 constant LOOPBACK
4 constant BACKLOG
$09 constant EBADF
$20 constant EPIPE
: ECONNRESET ( -- n ) HB-TARGET-MACOS? if 54 else $68 then ;
: ECONNREFUSED ( -- n ) HB-TARGET-MACOS? if 61 else $6F then ;
: EADDRINUSE ( -- n ) HB-TARGET-MACOS? if 48 else 98 then ;
$20 constant BUF-CAP

\ The lower bounds allow a scheduler's slack while still failing a wait that
\ did not happen at all.
$7FFFFFFF constant LONGEST-MS      \ the widest deadline TCP4's timed waits accept
100 constant IDLE-MS               \ what a silent peer and a quiet listener reach
50 constant PEER-MS                \ the peer's delay before it writes
40 constant LEAST-WAIT-MS          \ a ready answer still covered the peer's delay
90 constant LEAST-IDLE-MS          \ an idle answer waited out its deadline
20 constant SETTLE-MS              \ the armed task reaches its submission within this

\ The flood outgrows what loopback's send and receive buffers
\ hold together, so a peer that never reads must leave part of it unsent.
$1000000 constant FLOOD-BYTES
300 constant FILL-MS               \ the writer fills both buffers and blocks within this
90 constant LEAST-SLICE-MS         \ an empty slice waited out its wait for room
251 constant PATTERN-MOD           \ byte i of the flood is i mod 251
$4000 constant DRAIN-CAP
10 constant SIP-MS                 \ the sipping reader takes DRAIN-CAP bytes this often
8 constant SIP-SLICES              \ the slices timed against the sipping reader
$100000 constant LEAST-SPAN        \ the shortest span a timed slice is handed

create CLIENT-BUF BUF-CAP allot
create SERVER-BUF BUF-CAP allot
create DRAIN-BUF DRAIN-CAP allot

: TEST-ALIGN8 ( -- )
   here FFI:>CELL 7 and 8 swap - 7 and allot ;

TEST-ALIGN8
variable ECHO-DONE
variable ECHO-ARMED
variable ECHO-BAD
variable ECHO-PEER
variable ECHO-GOT
variable ECHO-ERRNO
variable ECHO-LISTENER
variable PROBE-LISTENER
variable PROBE-CONNECTION
variable PROBE-PORT
variable CLIENT-FD
variable PEER-FD
variable PARK-ARMED
variable PARK-DONE
variable PARK-READY
variable PARK-FD
variable DRAIN-DONE
variable DRAIN-GOT
variable DRAIN-WRONG
variable DRAIN-ENDED
variable WRITER-ARMED
variable WRITER-ENDED
variable SIPPED
variable SIP-STOP
variable PAIR-PEER
variable FRAME-TAKEN
PTR-VARIABLE FLOOD-PTR

TASK:MIN-STACK TASK:TASK ECHO-TASK
TASK:MIN-STACK TASK:TASK PEER-TASK
TASK:MIN-STACK TASK:TASK PARK-TASK
TASK:MIN-STACK TASK:TASK DRAIN-TASK
TASK:MIN-STACK TASK:TASK WRITER-TASK

: PING$ ( -- str )
   s" ping" ;

: CHAT$ ( -- str )
   s" hey" ;

: PING-BYTES ( -- n )
   PING$ STR:LEN ;

: CHAT-BYTES ( -- n )
   CHAT$ STR:LEN ;


: STATUS-ERRNO ( TCP4:status -- n )
   MATCH TCP4:status
      ok OF 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


: READY? ( TCP4:ready-result -- bool )
   MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF TCP4:ERRNO>N drop s" poll failed" T-FAIL-AS false ENDOF
   ;MATCH ;



: READ-DROP ( TCP4:read-result -- )
   MATCH TCP4:read-result
      data OF drop ENDOF
      closed OF drop ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: WANT-DATA ( TCP4:read-result n -- ) {: want:n :}
   MATCH TCP4:read-result
      data OF BLEN>N want T= ENDOF
      closed OF drop s" read: end of stream" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N drop s" read: failed" T-FAIL-AS ENDOF
   ;MATCH ;


: WANT-CLOSED ( TCP4:read-result -- )
   MATCH TCP4:read-result
      data OF drop s" read: unexpected data" T-FAIL-AS ENDOF
      closed OF BLEN>N 0 T= ENDOF
      failed OF TCP4:ERRNO>N drop s" read: failed" T-FAIL-AS ENDOF
   ;MATCH ;


: WANT-FAILED ( TCP4:read-result n -- ) {: want:n :}
   MATCH TCP4:read-result
      data OF drop s" read: unexpected data" T-FAIL-AS ENDOF
      closed OF drop s" read: unexpected end of stream" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N want T= ENDOF
   ;MATCH ;


\ One number per TRY-READ answer, so a task can hand it to the main thread: the
\ bytes of `data`, TRY-CLOSED for `closed` with no bytes, TRY-EMPTY for
\ `empty`, and TRY-FAILED for a failure or a `closed` that carried bytes.
-1 constant TRY-CLOSED
-2 constant TRY-EMPTY
-3 constant TRY-FAILED

: TRY-ANSWER ( TCP4:try-read-result -- n )
   MATCH TCP4:try-read-result
      data OF BLEN>N ENDOF
      closed OF BLEN>N 0= if TRY-CLOSED else TRY-FAILED then ENDOF
      empty OF TRY-EMPTY ENDOF
      failed OF TCP4:ERRNO>N drop TRY-FAILED ENDOF
   ;MATCH ;


\ The bytes a send slice moved; a slice expected to move some that did not
\ fails the case.
: MOVED-BYTES ( TCP4:slice-result -- n )
   MATCH TCP4:slice-result
      moved OF BLEN>N ENDOF
      empty OF s" slice: unexpectedly empty" T-FAIL-AS 0 ENDOF
      failed OF TCP4:ERRNO>N drop s" slice: failed" T-FAIL-AS 0 ENDOF
   ;MATCH ;


\ The bytes a queue count found; a count the OS rejected fails the case and
\ answers -1.
: QUEUED-BYTES ( TCP4:queue-result -- n )
   MATCH TCP4:queue-result
      queued OF BLEN>N ENDOF
      failed OF TCP4:ERRNO>N drop s" queue count failed" T-FAIL-AS -1 ENDOF
   ;MATCH ;


: QUEUE-ERRNO ( TCP4:queue-result -- n )
   MATCH TCP4:queue-result
      queued OF BLEN>N drop 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


: ACCEPT-FD ( TCP4:accept-result -- n )
   MATCH TCP4:accept-result
      accepted OF TCP4:PORT>N drop TCP4:ADDRESS>N drop TCP4:CONNECTION>N ENDOF
      failed OF TCP4:ERRNO>N drop s" accept failed" T-FAIL-AS -1 ENDOF
   ;MATCH ;


: ECHO-FAILED ( TCP4:errno -- )
   TCP4:ERRNO>N ECHO-ERRNO !
   1 ECHO-BAD +! ;


: ECHO-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF ECHO-FAILED ENDOF
   ;MATCH ;


\ The request is read whole, written back, and the stream half-closed so the
\ client's next read is the end of stream rather than a wait.
: ECHO-SERVE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn SERVER-BUF PING-BYTES TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF BLEN>N ECHO-GOT ! ENDOF
      closed OF drop 1 ECHO-BAD +! ENDOF
      failed OF ECHO-FAILED ENDOF
   ;MATCH
   conn SERVER-BUF ECHO-GOT @ >str TCP4:WRITE ECHO-STATUS
   conn TCP4:SENDING TCP4:SHUTDOWN ECHO-STATUS
   conn TCP4:CLOSE ECHO-STATUS ;


: ECHO-ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   peer TCP4:ADDRESS>N ECHO-PEER !
   peer-port TCP4:PORT>N 0= if 1 ECHO-BAD +! then
   conn ECHO-SERVE ;


\ ECHO-ARMED counts the acceptor in as it reaches its ACCEPT.
: ECHO-WORK ( -- )
   1 ECHO-ARMED atomic-add drop
   ECHO-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF ECHO-ACCEPTED ENDOF
      failed OF ECHO-FAILED ENDOF
   ;MATCH
   1 ECHO-DONE atomic-add drop ;


: ECHO-RESET ( -- )
   0 ECHO-DONE ! 0 ECHO-ARMED ! 0 ECHO-BAD ! 0 ECHO-PEER ! 0 ECHO-GOT ! 0 ECHO-ERRNO ! ;


: WAIT-DONE ( -- )
   begin ECHO-DONE atomic@ 0 > if exit then TASK:PAUSE again ;


\ The peer sleeps out its delay rather than yielding against a deadline: a
\ spinning peer would take a core away from the reader it is timing.
: PEER-WORK ( -- )
   PEER-MS >MS TASK:SLEEP
   PEER-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE ECHO-STATUS
   1 ECHO-DONE atomic-add drop ;


\ Writes the chat after PEER-MS and half-closes PEER-MS after that, so each READ
\ of the other end has something to wait for.
: LATE-WORK ( -- )
   PEER-WORK
   PEER-MS >MS TASK:SLEEP
   PEER-FD @ TCP4:>CONNECTION TCP4:SENDING TCP4:SHUTDOWN ECHO-STATUS ;


: ELAPSED-MS ( n -- n ) {: start:n :}
   mono-ns start - TIME:NS-PER-MS / ;


: AWAIT-END ( ^n -- )
   [: dup TASK:DONE? ;] TEST-WAIT:POLL drop ;


\ The parked wait answered idle, which its wait with no deadline never does.
0 constant PARK-EXPIRED

\ One number per answer, because the assertions belong to the main thread: 1
\ ready, PARK-EXPIRED idle, a failed wait's errno negated.
: PARK-ANSWER ( TCP4:ready-result -- n )
   MATCH TCP4:ready-result
      ready OF 1 ENDOF
      idle OF PARK-EXPIRED ENDOF
      failed OF TCP4:ERRNO>N negate ENDOF
   ;MATCH ;


\ Arms, then parks in the wait until the main thread's write reaches it.
: PARK-WORK ( -- )
   1 PARK-ARMED atomic-add drop
   PARK-FD @ TCP4:>CONNECTION TIME:FOREVER TCP4:READABLE-WITHIN? PARK-ANSWER PARK-READY !
   1 PARK-DONE atomic-add drop ;


\ AWAIT-PARKED returns once the park task is blocked in its wait, given
\ PARK-BASE as read before the task started.
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
: PARK-BASE ( -- n )
   TEST-WAIT:WAIT-BLOCKED ;

: AWAIT-PARKED ( n -- )
   1+ PARK-TASK TEST-WAIT:FOR-WAIT-BLOCKED ;
[then]
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or 0= [if]
\ No reader of the call a thread is blocked in: a sleep stands in for it.
: PARK-BASE ( -- n )
   0 ;

: AWAIT-PARKED ( n -- )
   drop SETTLE-MS >MS TASK:SLEEP ;
[then]


: DRAIN-CHECK ( n -- ) {: got:n :}
   got 0 ?do
      DRAIN-BUF i + c@ DRAIN-GOT @ i + PATTERN-MOD mod <> if 1 DRAIN-WRONG +! then
   loop
   got DRAIN-GOT +! ;


: DRAIN-STEP ( -- )
   PROBE-CONNECTION @ TCP4:>CONNECTION DRAIN-BUF DRAIN-CAP TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N DRAIN-CHECK ENDOF
      closed OF drop 1 DRAIN-ENDED ! ENDOF
      failed OF TCP4:ERRNO>N drop 1 DRAIN-ENDED ! ENDOF
   ;MATCH ;


: DRAIN-WORK ( -- )
   begin DRAIN-ENDED @ 0= while DRAIN-STEP repeat
   1 DRAIN-DONE atomic-add drop ;


\ The chat back for every read, sent at once (NODELAY): the acknowledgement of
\ what the read took rides on it instead of waiting out a delayed ACK, so the
\ room each read makes reaches the writer within SIP-MS. True once it is sent.
: SIP-ANSWER ( -- bool )
   PROBE-CONNECTION @ TCP4:>CONNECTION CHAT$ TCP4:WRITE
   STATUS-ERRNO 0= ;


\ One read of at most DRAIN-CAP bytes, counted in SIPPED and answered: false
\ once the stream has ended or failed.
: SIP-STEP ( -- bool )
   PROBE-CONNECTION @ TCP4:>CONNECTION DRAIN-BUF DRAIN-CAP TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N SIPPED atomic-add drop SIP-ANSWER ENDOF
      closed OF drop false ENDOF
      failed OF TCP4:ERRNO>N drop false ENDOF
   ;MATCH ;


: SIPPING? ( -- bool )
   SIP-STOP atomic@ 0<> if false exit then
   SIP-STEP ;


\ Takes DRAIN-CAP bytes every SIP-MS, far closer together than a send slice
\ lasts, until SIP-STOP is set or the stream ends.
: SIP-WORK ( -- )
   begin SIPPING? while SIP-MS >MS TASK:SLEEP repeat
   1 DRAIN-DONE atomic-add drop ;


: FILL-PATTERN ( str -- ) {: bytes:str :}
   bytes STR:LEN 0 ?do i PATTERN-MOD mod >U8 bytes STR:DATA i + c! loop ;


: FLOOD ( -- ^u8 )
   FLOOD-PTR @ ;


: FLOOD-OPEN ( -- )
   FLOOD-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: bytes :}
   bytes FLOOD-BYTES >str FILL-PATTERN
   bytes FLOOD-PTR ! ;


: FLOOD-CLOSE ( -- )
   FLOOD FLOOD-BYTES MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ Blocks in WRITE, because the peer never reads; WRITER-ENDED says it returned.
: WRITER-WORK ( -- )
   1 WRITER-ARMED atomic-add drop
   CLIENT-FD @ TCP4:>CONNECTION FLOOD FLOOD-BYTES >str TCP4:WRITE
   STATUS-ERRNO drop
   1 WRITER-ENDED atomic-add drop ;


: BIND-LISTENER ( -- n )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N ENDOF
      failed OF TCP4:ERRNO>N drop s" bind failed" T-FAIL-AS -1 ENDOF
   ;MATCH ;


: NEW-LISTENER ( -- n )
   BIND-LISTENER dup 0 >= TTRUE
   dup 0 >= if
      dup TCP4:>LISTENER BACKLOG TCP4:LISTEN STATUS-ERRNO 0 T=
   then ;


: LISTENER-PORT ( n -- n )
   TCP4:>LISTENER TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N swap TCP4:ADDRESS>N drop ENDOF
      failed OF TCP4:ERRNO>N drop s" local failed" T-FAIL-AS 0 ENDOF
   ;MATCH ;


: CONNECT-TO ( n -- n )
   LOOPBACK TCP4:ADDRESS swap TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CONNECTION>N ENDOF
      failed OF TCP4:ERRNO>N drop s" connect failed" T-FAIL-AS -1 ENDOF
   ;MATCH ;


\ One answer of a readiness retry: true once it is ready, or once the poll
\ failed, which fails the case once and ends the retries; false while idle.
: SETTLED? ( TCP4:ready-result -- bool )
   MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF TCP4:ERRNO>N drop s" poll failed" T-FAIL-AS true ENDOF
   ;MATCH ;


\ Waits with no deadline; a failed poll fails the case.
: PENDING-WITHIN ( n -- )
   TCP4:>LISTENER TIME:FOREVER TCP4:PENDING-WITHIN? SETTLED? TTRUE ;


: READABLE-WITHIN ( n -- )
   TCP4:>CONNECTION TIME:FOREVER TCP4:READABLE-WITHIN? SETTLED? TTRUE ;


\ Returns once a connection is pending on the listener.
: WAIT-PENDING ( n -- ) {: fd:n :}
   [: fd TCP4:>LISTENER TCP4:PENDING? SETTLED? ;] TEST-WAIT:POLL ;


\ Returns once the connection is readable.
: WAIT-READABLE ( n -- ) {: fd:n :}
   [: fd TCP4:>CONNECTION TCP4:READABLE? SETTLED? ;] TEST-WAIT:POLL ;


\ A loopback pair the timed cases share: the listener plus both ends of one
\ connection. The accept queue is reached through the listener wait parked on
\ the loop, so nothing here spins on the scheduler.
: OPEN-PAIR ( -- )
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   PROBE-LISTENER @ PENDING-WITHIN
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-FD dup 0 >= TTRUE
   PROBE-CONNECTION ! ;


: CLOSE-PAIR ( -- )
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: PROBE-UNREAD ( -- n )
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:UNREAD QUEUED-BYTES ;


\ Winsock reports no count of bytes written and not yet acknowledged.
HB-TARGET-WINDOWS? 0= [if]
: CLIENT-UNSENT ( -- n )
   CLIENT-FD @ TCP4:>CONNECTION TCP4:UNSENT QUEUED-BYTES ;


\ The bytes the shared pair's two queues hold between them, from client to
\ peer: unsent or unacknowledged, and unread; -1 when either count failed.
: PIPE-HELD ( -- n )
   CLIENT-UNSENT PROBE-UNREAD {: unsent:n unread:n :}
   unsent 0 < unread 0 < or if -1 exit then
   unsent unread + ;
[then]


\ True once the count answers the bytes wanted; false once it fails.
: COUNTS? ( [ -- n ] n -- bool ) {: count want:n :}
   false [: drop count execute dup want = swap 0 < over or ;]
   TEST-WAIT:POLL ;


\ Winsock reports no count of bytes written and not yet acknowledged.
HB-TARGET-WINDOWS? 0= [if]
: UNSENT-HELD ( n -- ) {: sent:n :}
   s" the writer's UNSENT and the peer's UNREAD hold every byte moved between them" T-LABEL
   [: PIPE-HELD ;] sent COUNTS? TTRUE ;

: UNSENT-ACKED ( -- )
   s" UNSENT empties once the peer acknowledges the bytes" T-LABEL
   [: CLIENT-UNSENT ;] 0 COUNTS? TTRUE ;

: UNSENT-CLOSED ( -- )
   s" and so does UNSENT" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION TCP4:UNSENT QUEUE-ERRNO EBADF T= ;
[then]
HB-TARGET-WINDOWS? [if]
: UNSENT-HELD ( n -- ) drop ;
: UNSENT-ACKED ( -- ) ;
: UNSENT-CLOSED ( -- ) ;
[then]


: BAD-PORT ( -- )
   $10000 TCP4:PORT drop ;


: BAD-ADDRESS ( -- )
   -1 TCP4:ADDRESS drop ;


: BAD-TRANSFER ( -- )
   -1 TCP4:TRANSFER-BYTES drop ;


: ZERO-REQUESTS ( -- )
   s" a zero-byte read, try-read or try-send answers at once, touching no descriptor" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF 0 TCP4:TRANSFER-BYTES TCP4:READ 0 WANT-DATA
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF 0 TCP4:TRANSFER-BYTES TCP4:TRY-READ TRY-ANSWER 0 T=
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF 0 >str TCP4:TRY-SEND MOVED-BYTES 0 T= ;


\ Operands are checked before the platform and before any descriptor is touched,
\ so these need no socket.
: T-OPERANDS ( -- )
   s" an out-of-range operand throws before any socket call" T-LABEL
   [: BAD-PORT ;] TCP4:E-OPERAND TTHROWSQ
   [: BAD-ADDRESS ;] TCP4:E-OPERAND TTHROWSQ
   [: BAD-TRANSFER ;] TCP4:E-OPERAND TTHROWSQ
   ZERO-REQUESTS ;


\ The waits do not park threads: one task waiting on a silent connection costs
\ its own thread, and nothing per wait. The snapshot follows OPEN-PAIR because
\ on Windows loading Winsock starts 2-3 OS loader threads; counting only thread
\ ids new since the snapshot also ignores pool threads that exit.
: T-PARKED-THREADS ( -- )
   s" a task parked in a wait costs no thread but its own" T-LABEL
   0 PARK-ARMED ! 0 PARK-DONE ! 0 PARK-READY !
   OPEN-PAIR
   TEST-HOST:SNAPSHOT
   PROBE-CONNECTION @ PARK-FD !
   PARK-BASE {: base:n :}
   ['] PARK-WORK PARK-TASK TASK:ACTIVATE
   PARK-ARMED 1 PARK-TASK TEST-WAIT:FOR-CELL
   base AWAIT-PARKED
   TEST-HOST:NEW-THREADS 1 T=
   s" and the peer's write answers that parked wait" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   PARK-DONE 1 PARK-TASK TEST-WAIT:FOR-CELL
   PARK-TASK TASK:KILL
   PARK-READY @ 1 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   CLOSE-PAIR ;


: ECHO-EXCHANGE ( -- )
   CLIENT-FD @ TCP4:>CONNECTION PING$ TCP4:WRITE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF PING-BYTES TCP4:TRANSFER-BYTES TCP4:READ-EXACT
      PING-BYTES WANT-DATA
   CLIENT-BUF PING-BYTES >str PING$ T$=
   s" the server's half-close is the client's end of stream" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ WANT-CLOSED
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T= ;


: ECHO-CHECK ( -- )
   s" the server task saw one loopback peer and the whole request" T-LABEL
   ECHO-BAD @ 0 T=
   ECHO-ERRNO @ 0 T=
   ECHO-GOT @ PING-BYTES T=
   ECHO-PEER @ LOOPBACK T= ;


: T-ECHO ( -- )
   s" a listener task accepts a loopback connection and echoes it" T-LABEL
   ECHO-RESET
   NEW-LISTENER ECHO-LISTENER !
   ECHO-LISTENER @ LISTENER-PORT dup 0 > TTRUE
   ['] ECHO-WORK ECHO-TASK TASK:ACTIVATE
   CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   ECHO-EXCHANGE
   WAIT-DONE
   ECHO-TASK TASK:KILL
   ECHO-CHECK
   ECHO-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ The server actively closes after replying; the client reads the reply and
\ EOF before closing. That leaves the server side in TIME_WAIT on Darwin.
: RESTART-EXCHANGE ( -- )
   PROBE-PORT @ CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-FD dup 0 >= TTRUE
   PROBE-CONNECTION !
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   PROBE-CONNECTION @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   CLIENT-BUF CHAT-BYTES >str CHAT$ T$=
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ WANT-CLOSED
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T= ;


: T-RESTART ( -- )
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT dup 0 > TTRUE PROBE-PORT !
   s" another bind against a live listener fails with EADDRINUSE" T-LABEL
   LOOPBACK TCP4:ADDRESS PROBE-PORT @ TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:CLOSE-LISTENER STATUS-ERRNO drop s" live listener allowed another bind" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N EADDRINUSE T= ENDOF
   ;MATCH
   RESTART-EXCHANGE
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T=
   s" a closed listener immediately rebinds its port after an active close" T-LABEL
   LOOPBACK TCP4:ADDRESS PROBE-PORT @ TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N ENDOF
      failed OF TCP4:ERRNO>N drop s" immediate rebind failed" T-FAIL-AS -1 ENDOF
   ;MATCH
   dup 0 < if drop exit then
   PROBE-LISTENER !
   PROBE-LISTENER @ TCP4:>LISTENER BACKLOG TCP4:LISTEN STATUS-ERRNO 0 T=
   s" the reopened listener carries another request and reply" T-LABEL
   RESTART-EXCHANGE
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: T-READINESS ( -- )
   s" an idle listener has nothing pending and an idle stream nothing to read" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:PENDING? READY? TFALSE
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   s" a waiting connection is pending, and a sent request readable" T-LABEL
   PROBE-LISTENER @ WAIT-PENDING
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-FD dup 0 >= TTRUE PROBE-CONNECTION !
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:READABLE? READY? TFALSE
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ WAIT-READABLE
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   s" a live stream half-closes in either direction and in both" T-LABEL
   \ Shut the live receive half before the peer's FIN can close it. Darwin
   \ correctly returns ENOTCONN for SHUT_RD after that FIN has arrived.
   CLIENT-FD @ TCP4:>CONNECTION TCP4:RECEIVING TCP4:SHUTDOWN STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:BOTH TCP4:SHUTDOWN STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: T-WAIT-DATA ( -- )
   s" a peer writing after 50 ms makes a timed wait ready" T-LABEL
   ECHO-RESET
   OPEN-PAIR
   CLIENT-FD @ PEER-FD !
   mono-ns {: start:n :}
   ['] PEER-WORK PEER-TASK TASK:ACTIVATE
   \ The widest deadline, so a wait the write does not end hangs rather than
   \ answering idle.
   PROBE-CONNECTION @ TCP4:>CONNECTION LONGEST-MS >MS TCP4:READABLE-WITHIN?
      SETTLED? TTRUE
   s" and that wait covered the peer's delay" T-LABEL
   start ELAPSED-MS LEAST-WAIT-MS >= TTRUE
   WAIT-DONE
   PEER-TASK TASK:KILL
   ECHO-BAD @ 0 T=
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   CLOSE-PAIR ;


: T-WAIT-IDLE ( -- )
   s" a silent peer answers idle after 100 ms" T-LABEL
   OPEN-PAIR
   mono-ns {: start:n :}
   PROBE-CONNECTION @ TCP4:>CONNECTION IDLE-MS >MS TCP4:READABLE-WITHIN? READY? TFALSE
   s" and that wait reached its deadline" T-LABEL
   start ELAPSED-MS LEAST-IDLE-MS >= TTRUE
   CLOSE-PAIR ;


: T-WAIT-CLOSED ( -- )
   s" a closed peer is ready, and reads as the end of stream" T-LABEL
   OPEN-PAIR
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ READABLE-WITHIN
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      WANT-CLOSED
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: T-WAIT-LISTENER ( -- )
   s" a quiet listener answers idle after 100 ms" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   mono-ns {: start:n :}
   PROBE-LISTENER @ TCP4:>LISTENER IDLE-MS >MS TCP4:PENDING-WITHIN? READY? TFALSE
   s" and that wait reached its deadline" T-LABEL
   start ELAPSED-MS LEAST-IDLE-MS >= TTRUE
   s" a pending connect makes the same listener ready" T-LABEL
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   PROBE-LISTENER @ PENDING-WITHIN
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-FD dup 0 >= TTRUE PROBE-CONNECTION !
   CLOSE-PAIR ;


\ A non-blocking listener, as an AIO wait leaves one on Windows
\ (WSAEventSelect) and as ADOPT may take one, answers accept EAGAIN while
\ nothing is queued: an ACCEPT that did not wait would be done within PEER-MS
\ of reaching it, before the connect, and the exchange is skipped.
: T-ACCEPT-NONBLOCKING ( -- )
   s" ACCEPT on a non-blocking listener waits for the next connection" T-LABEL
   ECHO-RESET
   NEW-LISTENER ECHO-LISTENER !
   ECHO-LISTENER @ TCP4:>LISTENER TCP4:LISTENER-FD FD>N OS-SOCKET:NONBLOCK
   ['] ECHO-WORK ECHO-TASK TASK:ACTIVATE
   ECHO-ARMED 1 ECHO-TASK TEST-WAIT:FOR-CELL
   PEER-MS >MS TASK:SLEEP
   ECHO-DONE atomic@ 0 T=
   ECHO-DONE atomic@ 0= if
      ECHO-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
      ECHO-EXCHANGE
      WAIT-DONE
   then
   ECHO-TASK TASK:KILL
   ECHO-CHECK
   ECHO-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ ACCEPT-FD, keeping the peer's port in PROBE-PORT.
: ACCEPT-PEER ( TCP4:accept-result -- n )
   MATCH TCP4:accept-result
      accepted OF TCP4:PORT>N PROBE-PORT ! TCP4:ADDRESS>N drop TCP4:CONNECTION>N ENDOF
      failed OF TCP4:ERRNO>N drop s" accept failed" T-FAIL-AS -1 ENDOF
   ;MATCH ;


\ The port is the client end of an open connection. A bound listener's port would
\ not do: BIND lets another socket that reuses addresses bind and listen there.
: T-REJECTED ( -- )
   s" connecting where nothing listens fails with ECONNREFUSED" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   PROBE-LISTENER @ PENDING-WITHIN
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-PEER dup 0 >= TTRUE
   PROBE-CONNECTION !
   LOOPBACK TCP4:ADDRESS PROBE-PORT @ TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE STATUS-ERRNO drop s" connect: unexpectedly opened" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N ECONNREFUSED T= ENDOF
   ;MATCH
   CLOSE-PAIR ;


\ The port CONNECTION-LOCAL answers for connection n, 0 when it fails.
: CONNECTION-PORT ( n -- n )
   TCP4:>CONNECTION TCP4:CONNECTION-LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N swap TCP4:ADDRESS>N drop ENDOF
      failed OF TCP4:ERRNO>N drop s" local failed" T-FAIL-AS 0 ENDOF
   ;MATCH ;


: T-CONNECTION-LOCAL ( -- )
   s" CONNECTION-LOCAL answers a connected end's nonzero port" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   CLIENT-FD @ CONNECTION-PORT 0<> TTRUE
   s" and the listener's accepted side sees it as its peer's" T-LABEL
   PROBE-LISTENER @ PENDING-WITHIN
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:ACCEPT ACCEPT-PEER dup 0 >= TTRUE
   PROBE-CONNECTION !
   CLIENT-FD @ CONNECTION-PORT PROBE-PORT @ T=
   CLOSE-PAIR ;


\ No socket is opened between the close and the read, so the descriptor number
\ cannot have been handed to another socket in between.
: T-READ-AFTER-CLOSE ( -- )
   s" a read through a closed connection fails with EBADF" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      EBADF WANT-FAILED
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ Every connection this module makes is non-blocking, and READ still blocks:
\ the accepted end waits out the late peer's delay for the chat, then for the
\ end of stream its half-close sends.
: T-READ-WAITS ( -- )
   s" a read waits for a peer that writes after 50 ms" T-LABEL
   ECHO-RESET
   OPEN-PAIR
   CLIENT-FD @ PEER-FD !
   mono-ns {: start:n :}
   ['] LATE-WORK PEER-TASK TASK:ACTIVATE
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      CHAT-BYTES WANT-DATA
   start ELAPSED-MS LEAST-WAIT-MS >= TTRUE
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   s" and then for the end of stream the peer's half-close sends" T-LABEL
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      WANT-CLOSED
   WAIT-DONE
   PEER-TASK TASK:KILL
   ECHO-BAD @ 0 T=
   CLOSE-PAIR ;


: T-TRY-READ ( -- )
   s" a TRY-READ of a stream with nothing sent answers empty" T-LABEL
   OPEN-PAIR
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:TRY-READ
      TRY-ANSWER TRY-EMPTY T=
   s" and once the peer has sent, data with its bytes" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ READABLE-WITHIN
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:TRY-READ
      TRY-ANSWER CHAT-BYTES T=
   SERVER-BUF CHAT-BYTES >str CHAT$ T$=
   s" and once the peer has closed, closed with zero bytes" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-CONNECTION @ READABLE-WITHIN
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:TRY-READ
      TRY-ANSWER TRY-CLOSED T=
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ WRITE still blocks until every byte is accepted, but in slices of
\ SEND-SLICE-MS with a TASK:PAUSE between them, so a halt ends a writer whose
\ peer stopped reading. A halt WRITE does not serve leaves the case waiting in
\ AWAIT-END.
: T-WRITE-HALTED ( -- )
   s" a task blocked in WRITE to a peer that never reads is still writing" T-LABEL
   0 WRITER-ARMED ! 0 WRITER-ENDED !
   OPEN-PAIR
   ['] WRITER-WORK WRITER-TASK TASK:ACTIVATE
   WRITER-ARMED 1 WRITER-TASK TEST-WAIT:FOR-CELL
   FILL-MS >MS TASK:SLEEP
   WRITER-TASK TASK:DONE? TFALSE
   s" and its halt ends it before WRITE returns" T-LABEL
   WRITER-TASK TASK:HALT
   WRITER-TASK AWAIT-END
   WRITER-ENDED @ 0 T=
   CLOSE-PAIR
   WRITER-TASK TASK:KILL ;


: T-SLICE-MOVED ( -- )
   s" a send slice to a reading peer moves at least one byte and at most the span" T-LABEL
   OPEN-PAIR
   0 DRAIN-DONE ! 0 DRAIN-GOT ! 0 DRAIN-WRONG ! 0 DRAIN-ENDED !
   ['] DRAIN-WORK DRAIN-TASK TASK:ACTIVATE
   CLIENT-FD @ TCP4:>CONNECTION FLOOD FLOOD-BYTES >str TCP4:SEND-SLICE
      MOVED-BYTES {: moved:n :}
   moved 0 > TTRUE
   moved FLOOD-BYTES <= TTRUE
   s" and exactly the bytes it moved arrive, in order" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION TCP4:SENDING TCP4:SHUTDOWN STATUS-ERRNO 0 T=
   DRAIN-DONE 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   DRAIN-TASK TASK:KILL
   DRAIN-GOT @ moved T=
   DRAIN-WRONG @ 0 T=
   CLOSE-PAIR ;


\ Sends of the flood by SEND to a peer that never reads until one answers empty:
\ the bytes they moved, and how long that one took, in ms, or -1 when a send
\ failed.
: EMPTY-SEND-MS ( [ TCP4:connection str -- TCP4:slice-result ] -- n n )
   {: send :}
   0
   begin {: sent:n :}
      mono-ns {: start:n :}
      CLIENT-FD @ TCP4:>CONNECTION FLOOD sent + FLOOD-BYTES sent - >str
         send execute
      MATCH TCP4:slice-result
         moved OF BLEN>N sent + ENDOF
         empty OF sent start ELAPSED-MS exit ENDOF
         failed OF TCP4:ERRNO>N drop s" send: failed" T-FAIL-AS sent -1 exit ENDOF
      ;MATCH
   again ;


\ The first slices fill both loopback buffers; then a slice waits SEND-SLICE-MS
\ for room, finds none and answers empty, rather than blocking for as long as
\ the peer stays silent.
: T-SLICE-EMPTY ( -- )
   s" a send slice to a full peer that never reads answers empty" T-LABEL
   OPEN-PAIR
   ['] TCP4:SEND-SLICE EMPTY-SEND-MS {: sent:n took:n :}
   took 0 >= TTRUE
   s" once it has waited out its wait for room" T-LABEL
   took LEAST-SLICE-MS >= TTRUE
   sent UNSENT-HELD
   CLOSE-PAIR ;


\ poll(2) reports room on a Linux unix stream socket only once three quarters of
\ its send buffer is free, while a send finds room once the peer has taken one
\ frame: a slice whose peer takes a frame during its wait for room still moves
\ it, with the send that ends the slice.
HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: SOCKET-PAIR socketpair ( n n n ^u8 -- i32 ) ;FUNCTION

1 constant AF-UNIX
4109 constant FRAME-BYTES          \ the frame the slice is handed and the peer takes
create PAIR-BUF 8 allot

\ Both ends of a unix stream pair: the sender's, non-blocking, and the peer's.
: UNIX-PAIR ( -- n n )
   AF-UNIX OS-SOCKET:STREAM-TYPE 0 PAIR-BUF SOCKET-PAIR 0 T=
   PAIR-BUF LE:S32@ dup OS-SOCKET:NONBLOCK
   PAIR-BUF 4 + LE:S32@ ;

\ Frames sent until one finds no room: the bytes they moved.
: FILL-FRAMES ( n -- n ) {: fd:n :}
   0
   begin {: sent:n :}
      fd TCP4:>CONNECTION FLOOD FRAME-BYTES >str TCP4:TRY-SEND
      MATCH TCP4:slice-result
         moved OF BLEN>N sent + ENDOF
         empty OF sent exit ENDOF
         failed OF TCP4:ERRNO>N drop s" fill: failed" T-FAIL-AS sent exit ENDOF
      ;MATCH
   again ;

\ Once the main thread waits in its slice's poll, takes one frame: FRAME-TAKEN
\ holds the bytes read, or -1.
: FRAME-WORK ( -- )
   [: TEST-WAIT:MAIN-POLLING? ;] TEST-WAIT:POLL
   PAIR-PEER @ TCP4:>CONNECTION DRAIN-BUF FRAME-BYTES TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF BLEN>N ENDOF
      closed OF drop -1 ENDOF
      failed OF drop -1 ENDOF
   ;MATCH FRAME-TAKEN !
   1 DRAIN-DONE atomic-add drop ;

: T-SLICE-WATERMARK ( -- )
   s" a send slice moves a frame the peer takes while it waits for room" T-LABEL
   UNIX-PAIR {: fd:n peer:n :}
   fd FILL-FRAMES 0 > TTRUE
   peer PAIR-PEER !  0 FRAME-TAKEN !  0 DRAIN-DONE !
   ['] FRAME-WORK DRAIN-TASK TASK:ACTIVATE
   fd TCP4:>CONNECTION FLOOD FRAME-BYTES >str TCP4:SEND-SLICE MOVED-BYTES
      FRAME-BYTES T=
   DRAIN-DONE 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   FRAME-TAKEN @ FRAME-BYTES T=
   fd TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   peer TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T= ;
[then]
HB-TARGET-LINUX? 0= [if]
: T-SLICE-WATERMARK ( -- ) ;
[then]


\ Up to SIP-SLICES slices of the flood to the sipping reader, starting after the
\ bytes already sent, each handed the rest and at least LEAST-SPAN: each moves
\ less than it was handed.
: SIPPED-SLICES ( n -- )
   0
   begin {: sent:n tries:n :}
      tries SIP-SLICES >= FLOOD-BYTES sent - LEAST-SPAN < or if exit then
      CLIENT-FD @ TCP4:>CONNECTION FLOOD sent + FLOOD-BYTES sent - >str
         TCP4:SEND-SLICE
      MATCH TCP4:slice-result
         moved OF BLEN>N dup FLOOD-BYTES sent - < TTRUE sent + ENDOF
         empty OF sent ENDOF
         failed OF TCP4:ERRNO>N drop s" slice: failed" T-FAIL-AS exit ENDOF
      ;MATCH
      tries 1+
   again ;


\ A reader that keeps taking bytes keeps making room, so no wait for room runs
\ out, yet a slice handed a long span still ends short of sending all of it.
: T-SLICE-SIPPED ( -- )
   s" the pipe is full with at least 1 MiB left before the sipping reader starts" T-LABEL
   OPEN-PAIR
   PROBE-CONNECTION @ TCP4:>CONNECTION true TCP4:NODELAY! STATUS-ERRNO 0 T=
   ['] TCP4:SEND-SLICE EMPTY-SEND-MS {: sent:n took:n :}
   took 0 >= TTRUE
   FLOOD-BYTES sent - LEAST-SPAN >= TTRUE
   0 SIPPED ! 0 SIP-STOP ! 0 DRAIN-DONE !
   ['] SIP-WORK DRAIN-TASK TASK:ACTIVATE
   SIPPED 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   s" and every slice, each handed 1 MiB or more, ends before sending all of it" T-LABEL
   sent SIPPED-SLICES
   1 SIP-STOP !
   CLIENT-FD @ TCP4:>CONNECTION TCP4:SENDING TCP4:SHUTDOWN STATUS-ERRNO 0 T=
   DRAIN-DONE 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   DRAIN-TASK TASK:KILL
   CLOSE-PAIR ;


\ A writer whose reader takes bytes every SIP-MS has slices that move some
\ rather than ones that end empty, and a halt still ends it before WRITE
\ returns: WRITE pauses after every slice that leaves bytes to send.
: T-WRITE-SIPPED ( -- )
   s" a task in WRITE to a reader taking bytes every 10 ms is still writing" T-LABEL
   0 WRITER-ARMED ! 0 WRITER-ENDED !
   OPEN-PAIR
   PROBE-CONNECTION @ TCP4:>CONNECTION true TCP4:NODELAY! STATUS-ERRNO 0 T=
   0 SIPPED ! 0 SIP-STOP ! 0 DRAIN-DONE !
   ['] SIP-WORK DRAIN-TASK TASK:ACTIVATE
   ['] WRITER-WORK WRITER-TASK TASK:ACTIVATE
   WRITER-ARMED 1 WRITER-TASK TEST-WAIT:FOR-CELL
   SIPPED 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   FILL-MS >MS TASK:SLEEP
   WRITER-TASK TASK:DONE? TFALSE
   s" and its halt ends it before WRITE returns" T-LABEL
   WRITER-TASK TASK:HALT
   WRITER-TASK AWAIT-END
   WRITER-ENDED @ 0 T=
   1 SIP-STOP !
   CLIENT-FD @ TCP4:>CONNECTION TCP4:SENDING TCP4:SHUTDOWN STATUS-ERRNO 0 T=
   DRAIN-DONE 1 DRAIN-TASK TEST-WAIT:FOR-CELL
   DRAIN-TASK TASK:KILL
   CLOSE-PAIR
   WRITER-TASK TASK:KILL ;


\ The peer reads DRAIN-CAP of the full pipe, then the writer TRY-SENDs the chat:
\ true once that moves some.
: MOVED-AFTER-READ? ( -- bool )
   PROBE-CONNECTION @ TCP4:>CONNECTION DRAIN-BUF DRAIN-CAP TCP4:TRANSFER-BYTES TCP4:READ
      READ-DROP
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:TRY-SEND
   MATCH TCP4:slice-result
      moved OF drop true ENDOF
      empty OF false ENDOF
      failed OF TCP4:ERRNO>N drop s" try-send: failed" T-FAIL-AS true ENDOF
   ;MATCH ;


\ Once both loopback buffers are full TRY-SEND answers empty. The room the
\ peer's reads make reaches the writer once the peer acknowledges them, so the
\ moved answer is polled for.
: T-TRY-SEND ( -- )
   s" a TRY-SEND to a full peer that never reads answers empty" T-LABEL
   OPEN-PAIR
   ['] TCP4:TRY-SEND EMPTY-SEND-MS nip {: took:n :}
   took 0 >= TTRUE
   s" and once the peer reads, TRY-SEND moves bytes again" T-LABEL
   [: MOVED-AFTER-READ? ;] TEST-WAIT:POLL
   CLOSE-PAIR ;


\ Slices of the chat, SETTLE-MS apart, until one fails: its errno.
: FAILED-SLICE-ERRNO ( -- n )
   begin
      CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:SEND-SLICE
      MATCH TCP4:slice-result
         moved OF drop ENDOF
         empty OF ENDOF
         failed OF TCP4:ERRNO>N exit ENDOF
      ;MATCH
      SETTLE-MS >MS TASK:SLEEP
   again ;


\ The peer closes with the chat unread, and the connection is reset: the next
\ slices fail with the errno the reset left, EPIPE or ECONNRESET.
: T-SLICE-FAILED ( -- )
   s" a send slice to a peer that closed and reset the connection fails" T-LABEL
   OPEN-PAIR
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:SEND-SLICE MOVED-BYTES
      CHAT-BYTES T=
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   FAILED-SLICE-ERRNO {: errno:n :}
   errno EPIPE = errno ECONNRESET = or TTRUE
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: T-ABORT ( -- )
   s" a peer's read after ABORT fails with ECONNRESET" T-LABEL
   OPEN-PAIR
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:ABORT STATUS-ERRNO 0 T=
   CLIENT-FD @ READABLE-WITHIN
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      ECONNRESET WANT-FAILED
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T=
   s" and after CLOSE is the end of the stream" T-LABEL
   OPEN-PAIR
   PROBE-CONNECTION @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ READABLE-WITHIN
   CLIENT-FD @ TCP4:>CONNECTION CLIENT-BUF BUF-CAP TCP4:TRANSFER-BYTES TCP4:READ
      WANT-CLOSED
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


: T-QUEUES ( -- )
   s" UNREAD counts the bytes a connection holds unread" T-LABEL
   OPEN-PAIR
   CLIENT-FD @ TCP4:>CONNECTION CHAT$ TCP4:WRITE STATUS-ERRNO 0 T=
   [: PROBE-UNREAD ;] CHAT-BYTES COUNTS? TTRUE
   PROBE-CONNECTION @ TCP4:>CONNECTION SERVER-BUF 1 TCP4:TRANSFER-BYTES TCP4:READ 1 WANT-DATA
   s" and a read takes what it read off the count" T-LABEL
   PROBE-UNREAD CHAT-BYTES 1- T=
   UNSENT-ACKED
   CLOSE-PAIR
   s" UNREAD fails with EBADF on a closed connection" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION TCP4:UNREAD QUEUE-ERRNO EBADF T=
   UNSENT-CLOSED ;


: T-NODELAY ( -- )
   s" NODELAY! answers ok on a connected socket, on and off" T-LABEL
   NEW-LISTENER PROBE-LISTENER !
   PROBE-LISTENER @ LISTENER-PORT CONNECT-TO dup 0 >= TTRUE CLIENT-FD !
   CLIENT-FD @ TCP4:>CONNECTION true TCP4:NODELAY! STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION false TCP4:NODELAY! STATUS-ERRNO 0 T=
   s" and fails with EBADF on a closed one" T-LABEL
   CLIENT-FD @ TCP4:>CONNECTION TCP4:CLOSE STATUS-ERRNO 0 T=
   CLIENT-FD @ TCP4:>CONNECTION true TCP4:NODELAY! STATUS-ERRNO EBADF T=
   PROBE-LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ ADOPT of descriptor n answers it unfit with the text.
: ADOPT-UNFIT ( n str -- ) {: fd:n want:str :}
   fd TCP4:ADOPT
   MATCH TCP4:adopt-result
      adopted OF
         TCP4:CLOSE-LISTENER STATUS-ERRNO drop
         s" adopt: unexpectedly adopted" T-FAIL-AS
      ENDOF
      unfit OF want T$= ENDOF
      failed OF TCP4:ERRNO>N drop s" adopt failed" T-FAIL-AS ENDOF
   ;MATCH ;


\ The closed descriptor is the bound socket's, before the pipe opens.
: T-ADOPT ( -- )
   s" ADOPT takes a listening socket as a listener" T-LABEL
   NEW-LISTENER {: fd:n :}
   fd TCP4:ADOPT
   MATCH TCP4:adopt-result
      adopted OF TCP4:LISTENER>N fd T= ENDOF
      unfit OF drop s" adopt: unfit" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N drop s" adopt failed" T-FAIL-AS ENDOF
   ;MATCH
   fd TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T=
   s" and names a bound socket, a closed fd and a pipe end unfit" T-LABEL
   BIND-LISTENER {: bound:n :}
   bound s" a socket that is not listening" ADOPT-UNFIT
   bound TCP4:>LISTENER TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T=
   bound s" a descriptor that is not open" ADOPT-UNFIT
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N s" a descriptor that is not a socket" ADOPT-UNFIT
   r FD>N OS-FILE:CLOSE  w FD>N OS-FILE:CLOSE ;


: RUN ( -- )
   T-RESET
   T-OPERANDS
   T-PARKED-THREADS
   T-ECHO
   T-RESTART
   T-READINESS
   T-WAIT-DATA
   T-WAIT-IDLE
   T-WAIT-CLOSED
   T-WAIT-LISTENER
   T-ACCEPT-NONBLOCKING
   T-REJECTED
   T-CONNECTION-LOCAL
   T-READ-AFTER-CLOSE
   T-READ-WAITS
   T-TRY-READ
   FLOOD-OPEN
   T-WRITE-HALTED
   T-SLICE-MOVED
   T-SLICE-EMPTY
   T-SLICE-WATERMARK
   T-SLICE-SIPPED
   T-WRITE-SIPPED
   T-TRY-SEND
   FLOOD-CLOSE
   T-SLICE-FAILED
   T-ABORT
   T-QUEUES
   T-NODELAY
   T-ADOPT
   T-REPORT
   s" tcp4-test: ok" type cr ;

RUN

;package
