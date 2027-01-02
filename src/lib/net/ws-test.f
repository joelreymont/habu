\ ws-test.f - RFC 6455 connections over a real loopback port: a Habu client on
\ TCP4 shakes hands with src/lib/net/ws.f inside an HTTP server and speaks frames
\ built and read with src/lib/net/ws-frame.f. One handler, NOTE, serves every
\ socket and logs each `closed` with its socket, and RECORD, in front of it,
\ also notes each call of its socket; every handler is defined before the
\ server starts.
\ Run: bin/hb --load src/lib/net/ws-test.f
\
\ Each frame the client sends or reads one at a time is one transcript line:
\ direction, opcode (`+` when more fragments follow), length, and the payload in
\ hex or, past HEX-MAX bytes, as the sum of its bytes. Pushes log no frame. The
\ transcript is compared whole with WANT$.

require src/lib/net/http-arena.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/ws-frame.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/reason.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/number/types.f
require src/lib/os-socket.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/ws.f
require src/lib/test/stderr.f
require src/lib/date.f
require src/lib/os-file.f
require src/lib/fmt.f
require src/lib/adt/result.f
require src/lib/time.f

\ ACCEPT-STALLED is ACCEPT with a stall run once the handshake holds its slot,
\ as a task the OS keeps off the processor would.
package WS
: WS-TEST:ACCEPT-STALLED ( HTTP:request HTTP:response [ socket n message -- ] n [ -- ] -- accepted )
   {: asked:HTTP:request answer:HTTP:response q arg:n stall :}
   LOCK TASK:GET
   UNSTARTED?
   LOCK TASK:RELEASE
   if E-WS-STATE throw then
   asked VERDICT {: status:n :}
   status 0 <> if answer status REJECT exit then
   RESERVE {: idx:n :}
   idx 0 < if answer 503 REJECT exit then
   stall execute
   asked answer q arg idx OPEN-SOCKET ;
\ WS's task halted, as STOP's kill halts it past its deadline; a stop's
\ sockets give up before that deadline, so only this leaves one idle.
: WS-TEST:HALT-TASK ( -- )
   WS-TASK TASK:HALT ;
: WS-TEST:LEFT ( -- n )
   LOCK TASK:GET
   LEFT @
   LOCK TASK:RELEASE ;
\ 1 while the socket's slot is in use and has a call queued or running,
\ else 0.
: WS-TEST:OUT ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx IN-USE? if idx CALL-STATE @ CALL-FREE <> bool>n else 0 then
   LOCK TASK:RELEASE ;
\ 1 while a handshake inside ACCEPT holds a slot, else 0.
: WS-TEST:RESERVED ( -- n )
   LOCK TASK:GET
   RESERVED? bool>n
   LOCK TASK:RELEASE ;
\ 1 from a stop's start until the next run's, else 0.
: WS-TEST:STOP-BEGUN ( -- n )
   LOCK TASK:GET
   RUNNING? 0= STOP-FLAG? or bool>n
   LOCK TASK:RELEASE ;
\ 1 while the handle names its slot's socket, else 0.
: WS-TEST:CURRENT ( socket -- n )
   SOCKET>N {: h:n :}
   LOCK TASK:GET
   h CURRENT? bool>n
   LOCK TASK:RELEASE ;
\ The bytes the socket's slot has queued and not yet written.
: WS-TEST:QUEUED ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx QUEUED
   LOCK TASK:RELEASE ;
\ The bytes the block of the socket's queue holds, and those of a queue's
\ first block.
: WS-TEST:QUEUE-CAP ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx OUT @ SPAN:LEN
   LOCK TASK:RELEASE ;
: WS-TEST:FIRST-CAP ( -- n ) TX-CAP ;
\ The mono-ns by which the socket's closing peer is to answer its close.
: WS-TEST:CLOSE-BY ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx CLOSE-BY @
   LOCK TASK:RELEASE ;
\ 1 once the socket's peer was seen to have acknowledged its close, else 0.
: WS-TEST:CLOSE-TAKEN ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx ACKED @ idx CLOSE-END @ >= bool>n
   LOCK TASK:RELEASE ;
\ 1 while the socket's read is not armed, else 0.
: WS-TEST:READ-HELD ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx READ-ARMED? 0= bool>n
   LOCK TASK:RELEASE ;
\ What is left of the close wait of a socket whose read is not armed, in ns;
\ and that many given it.
: WS-TEST:CLOSE-LEFT ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx CLOSE-LEFT @
   LOCK TASK:RELEASE ;
: WS-TEST:CLOSE-LEFT! ( n socket -- ) {: left:n sock:socket :}
   LOCK TASK:GET
   left sock SOCKET>N >SLOT CLOSE-LEFT !
   LOCK TASK:RELEASE ;
\ 1 once the socket's ping has gone unanswered for the run's pong, else 0.
: WS-TEST:SILENT ( socket -- n )
   SOCKET>N >SLOT {: idx:n :}
   LOCK TASK:GET
   idx IN-USE? if idx SILENT? bool>n else 0 then
   LOCK TASK:RELEASE ;
\ Which wait on a socket's peer has passed, under LOCK: the stall, the pong's,
\ the close's or none.
0 constant WS-TEST:NO-WAIT
1 constant WS-TEST:STALL-WAIT
2 constant WS-TEST:PONG-WAIT
3 constant WS-TEST:ANSWER-WAIT
: PASSED-WAIT ( n -- n ) {: idx:n :}
   idx STALLED? if WS-TEST:STALL-WAIT exit then
   idx SILENT? if WS-TEST:PONG-WAIT exit then
   idx UNANSWERED? if WS-TEST:ANSWER-WAIT exit then
   WS-TEST:NO-WAIT ;
: WS-TEST:PASSED ( socket -- n )
   SOCKET>N {: h:n :}
   LOCK TASK:GET
   h CURRENT? if h >SLOT PASSED-WAIT else WS-TEST:NO-WAIT then
   LOCK TASK:RELEASE ;
\ Under LOCK: each wait on the slot's peer began its whole length ago.
: AGE-WAITS ( n -- ) {: idx:n :}
   mono-ns STALL-NS @ - idx SINCE !
   mono-ns idx CLOSE-BY !
   idx PINGED @
   MATCH pinging
      none OF ENDOF
      queued OF drop ENDOF
      sent OF drop mono-ns PONG-NS @ - construct pinging sent idx PINGED ! ENDOF
   ;MATCH ;
\ The socket's wait on its peer passes now, and WS's task is to judge it;
\ answers which wait it was.
: WS-TEST:PASS ( socket -- n )
   SOCKET>N {: h:n :}
   LOCK TASK:GET
   h CURRENT? if h >SLOT dup AGE-WAITS PASSED-WAIT else WS-TEST:NO-WAIT then
   LOCK TASK:RELEASE
   POKE ;
\ 1 while a wait on the socket's peer runs, or once the socket is gone.
: WS-TEST:WAITED-ON ( socket -- n )
   SOCKET>N {: h:n :}
   LOCK TASK:GET
   h CURRENT? if
      h >SLOT {: idx:n :}
      idx QUEUED 0 >  idx PHASE @ PHASE-OPEN <> or
      idx PINGED @
      MATCH pinging
         none OF false ENDOF
         queued OF drop false ENDOF
         sent OF drop true ENDOF
      ;MATCH or bool>n
   else 1 then
   LOCK TASK:RELEASE ;
HB-TARGET-WINDOWS? 0= [if]
\ The bytes sent to the socket that its peer has not acknowledged, in WS's
\ queue or in the kernel; 0 once the socket is gone.
: WS-TEST:UNTAKEN ( socket -- n )
   SOCKET>N {: h:n :}
   LOCK TASK:GET
   h CURRENT? if
      h >SLOT LINK @ TCP4:UNSENT
      MATCH TCP4:queue-result
         queued OF BLEN>N ENDOF
         failed OF drop 0 ENDOF
      ;MATCH
      h >SLOT QUEUED +
   else 0 then
   LOCK TASK:RELEASE ;
[then]
\ The socket's connection, that one taking its place.
: WS-TEST:SWAP-LINK ( TCP4:connection socket -- TCP4:connection )
   SOCKET>N >SLOT {: conn:TCP4:connection idx:n :}
   LOCK TASK:GET
   idx LINK @
   conn idx LINK !
   LOCK TASK:RELEASE ;
\ WS's task takes every slot through its course again, as after a push, with
\ nothing queued.
: WS-TEST:WAKE ( -- ) POKE ;
: WS-TEST:PING ( -- ^n ) PING-NS ;
: WS-TEST:PONG ( -- ^n ) PONG-NS ;
: WS-TEST:STOP-MARGIN ( -- ^n ) STOP-MARGIN-MS ;
: WS-TEST:GOODBYE ( -- ^n ) GOODBYE-MS ;
: WS-TEST:STALL ( -- ^n ) STALL-NS ;
: WS-TEST:CLOSE-WAIT ( -- ^n ) CLOSE-WAIT-NS ;
;package

\ Reopens HTTP for the stop's grace and for the listener's descriptor, which
\ the fault case polls so its re-polls free none under Darwin's poll bound.
package HTTP
: WS-TEST:LISTEN-FD ( -- fd ) LISTENER@ TCP4:LISTENER-FD ;
: WS-TEST:STOP-GRACE ( -- ^n ) STOP-GRACE-MS ;
;package

package WS-TEST

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
10 constant POLL-MS
$5265C00 constant NO-DEADLINE-MS  \ a bound past any run: a day
$10000 constant PUSH-BYTES
10 constant PUSH-HEAD             \ a pushed frame's header: its length takes the 64-bit form
$200000 constant STALL-PUSH       \ what a stalled peer's socket queues: far past both ends' pinned buffers
$10 constant LONG-PARTS           \ a long frame is this many runs of PUSH-BYTES, each of its own byte
LONG-PARTS PUSH-BYTES * constant LONG-BYTES
4 constant FLOW-WAITS             \ the pushes that wait in FLOW-CASE, past both ends' buffers and STREAM-BUF
FLOW-WAITS 100 * constant FLOW-TURNS
$1000 constant PEER-RCVBUF       \ the stalled peer's receive buffer, fixed before it connects; macOS lo0 rounds it up
$1000 constant SERVER-SNDBUF     \ the stalled peer's server end's send buffer
$30000 constant SLOW-SNDBUF      \ a slow peer's server end's, which holds many of the peer's reads
$10 constant SOCKADDR-N          \ sockaddr_in
$200 constant CROWD               \ the sockets CROWD-CASE holds open at once, past SLOTS's first three chunks (448 entries)
$800 constant LOG-CAP             \ the sockets one run may close
8 constant STRAYS                 \ the wake pipe's two, the only ones a stale send's POKE writes, with room to spare
$12000 constant BUF-CAP           \ the longest frame a case sends or is sent, with its header
$11170 constant BIG               \ 70000 bytes: past the 16-bit length form
5000 constant BLAST-BYTES         \ one frame of a task that sends while another does
200 constant BLAST-N              \ the frames each of those two tasks sends
$50 constant PUSH-BYTE            \ 'P', what this task's frames are full of
$48 constant HANDLER-BYTE         \ 'H', what the handler's are
4000 constant BURST-PINGS         \ empty pings the client sends in one write
6 constant PING-FRAME             \ an empty masked ping: its header and mask key
BURST-PINGS PING-FRAME * constant VOLLEY-CAP
1000 constant BACKING-PINGS       \ 125-byte pings the kernel takes unread, whose pongs pass both ends' pinned buffers
$400 constant HEAD-CAP
$10000 constant STREAM-CAP        \ what one read takes of the server's stream
$3000 constant SCRIPT-CAP
$40 constant RAW-CAP
$10000 constant ERR-CAP           \ past a line for each of CROWD's sockets
$18 constant HEX-MAX              \ the longest payload a transcript line spells out
$37FA213D constant MASK-KEY       \ the masking key of RFC 6455 section 5.7's examples
1006 constant LOST                \ the status of a socket that ended with no close frame
$7FFFFFFF constant NO-FD          \ a descriptor number no process has open
9 constant EBADF
32 constant EPIPE
: ECONNRESET ( -- n ) HB-TARGET-MACOS? if 54 else 104 then ;
$1F4 constant SHORT-MS            \ a bound a case waits out, far under its other waits
13 constant CR
10 constant LF
32 constant SP
-9980 constant E-SILENT           \ this file's own fixture rejections, outside every lib block
-9981 constant E-HANDLER          \ the handler that is meant to throw
-9982 constant E-DIAL
-9983 constant E-PLATFORM          \ a target this file has no socket option values for

TYPED-VARIABLE SERVER-CFG HTTP:config

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK SERVER-CFG HTTP-CONFIG:ADDRESS !
   0 SERVER-CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS SERVER-CFG HTTP-CONFIG:IDLE !
   SERVER-CFG ;

CAST: BLEN>N ( NUMBER:byte-len -- n )
CAST: SOCK>N ( WS:socket -- n )

\ OS-SOCKET:ERRNO numbers a Winsock error as Linux's errno.
: ERRNO-INPROGRESS ( -- n )
   HB-TARGET-LINUX? HB-TARGET-WINDOWS? or if 115 exit then
   HB-TARGET-MACOS? if 36 exit then
   E-PLATFORM throw ;
$18 constant POLL-FAILED          \ POLLERR and POLLHUP

BUF-CAP SPAN-BUFFER: PATTERN
BUF-CAP SPAN-BUFFER: CLIENT-TX
BUF-CAP SPAN-BUFFER: CLIENT-RX
BLAST-BYTES SPAN-BUFFER: PUSH-BUF
BLAST-BYTES SPAN-BUFFER: HANDLER-BUF
VOLLEY-CAP SPAN-BUFFER: VOLLEY-BUF
2 SPAN-BUFFER: NOT-UTF8
WS:HEADER-MAX SPAN-BUFFER: RX-HEAD
HEAD-CAP SPAN-BUFFER: HEAD-BUF
STREAM-CAP SPAN-BUFFER: STREAM-BUF  \ what the client has read and not yet taken
HEAD-CAP SPAN-BUFFER: REQ-BUF
RAW-CAP SPAN-BUFFER: RAW-BUF
2 SPAN-BUFFER: STATUS-BUF
2 SPAN-BUFFER: HEX-PAIR
4 SPAN-BUFFER: OPT-VAL
SOCKADDR-N SPAN-BUFFER: PEER-SA  \ the server's address, for DIAL-SMALL's connect
SCRIPT-CAP SPAN-BUFFER: SCRIPT-BUF  \ the transcript this run captured
SCRIPT-CAP SPAN-BUFFER: WANT-BUF    \ the transcript this file expects
ERR-CAP SPAN-BUFFER: ERR-BUF        \ what WS wrote to stderr, read back
ERR-CAP SPAN-BUFFER: ERR-WANT       \ the lines this file expects there
$20 constant ID-CAP               \ room for one request id
ID-CAP SPAN-BUFFER: ID-BUF          \ the request id the last opening route read
variable SCRIPT-U
variable WANT-U
variable HEAD-U
variable ID-U
variable STREAM-AT
variable STREAM-U
variable REQ-U
variable RX-FIN
variable RX-LEN
variable RX-EOF
TYPED-VARIABLE RX-OP WS:opcode
variable REJECTED-WITH            \ the status the route was told its handshake was rejected with
variable STALLING                 \ set once the stalled handshake holds its slot
variable BAD-TEXT                 \ what the handler's send of text that is not UTF-8 threw
variable BAD-CODE                 \ what the handler's close under 1005 threw
variable LATE-SEND                \ what the handler's send behind its own close threw
variable SECOND-ACCEPT            \ what accepting one request twice threw
TYPED-VARIABLE SECOND-SAID bool   \ whether that throw's text names its state
variable HANDLER-STOP             \ what the handler's WS:STOP threw
variable GATE-READY               \ set once STOP-TASK waits at the gate
variable GATE-OPEN                \ set to let it through
variable PUSHED-N                 \ whole frames the client read from this task
variable HANDLER-N                \ and from the handler
variable TORN                     \ frames that were neither
variable PONGS                    \ whole pongs read of those the burst is owed
variable QUEUED-SAW               \ what the socket had queued when the handler of `queued` ran
LOG-CAP TYPED-BUFFER CLOSED-SOCK WS:socket  \ each socket that closed, in order
LOG-CAP TYPED-BUFFER CLOSED-CODE n          \ and the status it closed under
variable CLOSED-N                 \ entries logged; written last, under CLOSED-LOCK
8 constant CALL-CAP                \ the calls RECORD notes in one case
CALL-CAP TYPED-BUFFER CALL-KIND n \ each call RECORD's sockets got: 0 opened, 1 text, 2 binary, 3 closed
CALL-CAP TYPED-BUFFER CALL-ARG n  \ and the value it carried
CALL-CAP TYPED-BUFFER CALL-SOCK n \ its socket
CALL-CAP TYPED-BUFFER CALL-TASK n \ and the task it ran on
variable CALL-N                   \ entries noted; written last
TASK:FACILITY CLOSED-LOCK         \ several sockets' calls run at once
1 TYPED-BUFFER HELD WS:socket     \ the socket the route accepted last
1 TYPED-BUFFER NOTED WS:socket    \ the socket whose cue the handler is acting on
1 TYPED-BUFFER KEPT-REQUEST HTTP:request
1 TYPED-BUFFER KEPT-RESPONSE HTTP:response
1 TYPED-BUFFER WATCH WS:socket    \ the socket a case awaits the close of
1 TYPED-BUFFER PUSHED-TO WS:socket  \ the socket this task pushes to
variable CLOSE-GOAL               \ the count of logged closes a case awaits
variable BLOCKING                 \ set while the handler of `wait` waits on RELEASED
variable FIRST-DONE               \ set once that wait has ended
variable NEXT-SAW                 \ FIRST-DONE as the handler of `next` found it
4 TYPED-BUFFER WAITS-PASSED n     \ how often SLOW-STEP had each wait on a peer pass
TYPED-VARIABLE CFG WS:config      \ the config every WS:START here is given
variable THROW-ARMED              \ set while the next `closed` handler is to throw
variable HOLDING                  \ the handlers of `hold` waiting on UNHELD
variable CLOSE-SAW                \ HOLDING as the last `closed` handler found it
variable PROBING                  \ set while the handler of `brief` sends its probes
variable PROBE-END                \ what the probe that ended them threw
variable TASKS-ENDED              \ connection tasks COUNT-EXIT counted out since a case cleared it
variable LATE-READY               \ set once the route of `late` has accepted and waits on LATE-GO
variable PAUSED-READY             \ set once the route of `paused` has accepted
variable ERR-U
variable ERR-WANT-U
create STRAY-BUF PATH-CAP allot
variable STRAY-U
create ERR-PATH-BUF PATH-CAP allot
variable ERR-PATH-U
STRAYS TYPED-BUFFER STRAY-FD n    \ descriptors on one file, taking the numbers a stop gave back
CROWD TYPED-BUFFER CONNS TCP4:connection    \ the client connections a case holds open at once
TASK:SEMAPHORE ACCEPTED           \ the route has kept its outcome
variable ROUTE-CODE               \ what the route threw before it posted ACCEPTED
TASK:SEMAPHORE UNHELD             \ lets the handler of `hold` return
TASK:SEMAPHORE RELEASED           \ lets the handler of `wait` return
TASK:SEMAPHORE LATE-GO            \ lets the route of `late` return
TASK:MIN-STACK TASK:TASK STOP-TASK \ runs WS:STOP while this task answers a close

: DEFAULT-CFG ( -- ^WS:config )
   CFG WS:DEFAULTS
   CFG ;

\ Only what a case does ends its socket, and no client reads a ping.
: PING-LONG ( -- ^WS:config )
   DEFAULT-CFG
   NO-DEADLINE-MS >MS CFG WS-CONFIG:STALL !
   NO-DEADLINE-MS >MS CFG WS-CONFIG:PING ! ;

: STALL-SHORT ( -- ^WS:config )
   PING-LONG
   SHORT-MS >MS CFG WS-CONFIG:STALL ! ;

: PING-SHORT ( -- ^WS:config )
   DEFAULT-CFG
   SHORT-MS >MS CFG WS-CONFIG:PING !
   SHORT-MS >MS CFG WS-CONFIG:PONG ! ;

\ The cases that wait out a bound run on their own WS, with that bound short.
: RESTART ( ^WS:config -- )
   WS:STOP
   WS:START ;

\ WS's stop margin raised past any run, so a stop waits for WS's task and
\ every handler call, never for its deadline; answers the margin it replaced.
: UNHURRIED ( -- n )
   WS-TEST:STOP-MARGIN @
   NO-DEADLINE-MS WS-TEST:STOP-MARGIN ! ;

\ UNHURRIED, with WS's goodbye raised past any run too, so a stop gives up no
\ socket; answers the margin and the goodbye it replaced.
: PATIENT ( -- n n )
   UNHURRIED
   WS-TEST:GOODBYE @
   NO-DEADLINE-MS WS-TEST:GOODBYE ! ;

: HURRIED ( n n -- )
   WS-TEST:GOODBYE !
   WS-TEST:STOP-MARGIN ! ;

\ Whether the given mono-ns is the stop's deadline or more ago.
: PAST-DEADLINE? ( n -- bool ) {: began:n :}
   mono-ns began -
   WS-TEST:GOODBYE @ WS-TEST:STOP-MARGIN @ + TIME:NS-PER-MS * >= ;


\ The probe's first non-zero answer.
: AWAITED ( [ -- n ] -- n ) {: probe :}
   begin probe execute dup 0 = while
      drop POLL-MS >MS TASK:SLEEP
   repeat ;

: SCRIPT$ ( -- str )
   SCRIPT-BUF SCRIPT-U @ SPAN:TAKE SPAN:$ ;

: LOG ( str -- ) {: s:str :}
   s SCRIPT-BUF SCRIPT-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN SCRIPT-U +! ;

: LOG-C ( n -- ) {: c:n :}
   c >U8 SCRIPT-BUF SCRIPT-U @ SPAN:U8!
   1 SCRIPT-U +! ;

: LOG-LINE ( str -- )
   LOG LF LOG-C ;

: LOG-N ( n -- ) {: v:n :}
   v 10 >= if v 10 / RECURSE then
   v 10 mod [char] 0 + LOG-C ;

: LOG-HEX ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ HEX-PAIR SPAN:$ STR:DATA BYTE>HEX
      HEX-PAIR SPAN:$ LOG
   loop ;

: BYTE-SUM ( str -- n ) {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ + loop ;

: LOG-PAYLOAD ( str -- ) {: s:str :}
   s STR:LEN 0= if exit then
   SP LOG-C
   s STR:LEN HEX-MAX <= if s LOG-HEX exit then
   s" sum " LOG s BYTE-SUM LOG-N ;

: OP$ ( WS:opcode -- str )
   MATCH WS:opcode
      continuation OF s" continuation" ENDOF
      text OF s" text" ENDOF
      binary OF s" binary" ENDOF
      close OF s" close" ENDOF
      ping OF s" ping" ENDOF
      pong OF s" pong" ENDOF
   ;MATCH ;

: LOG-FRAME ( str bool WS:opcode str -- ) {: dir:str fin:bool op s:str :}
   dir LOG op OP$ LOG
   fin 0= if [char] + LOG-C then
   SP LOG-C s STR:LEN LOG-N s LOG-PAYLOAD LF LOG-C ;


: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;

: DIAL ( -- TCP4:connection )
   0 STREAM-AT ! 0 STREAM-U !
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop E-DIAL throw ENDOF
   ;MATCH ;

\ The server's address as sockaddr_in lays it out; macOS leads with its length.
: PEER-SA! ( -- )
   SOCKADDR-N 0 ?do 0 PEER-SA i SPAN:U8! loop
   HB-TARGET-MACOS? if SOCKADDR-N PEER-SA 0 SPAN:U8! 2 PEER-SA 1 SPAN:U8!
   else 2 PEER-SA 0 SPAN:U8! then
   HTTP:PORT {: port:n :}
   port 8 rshift >U8 PEER-SA 2 SPAN:U8!
   port >U8 PEER-SA 3 SPAN:U8!
   4 0 ?do LOOPBACK 3 i - 8 * rshift >U8 PEER-SA i 4 + SPAN:U8! loop ;

\ The socket is non-blocking, so its connect completes when POLL finds it
\ writable; an error or hang-up there is a failed connect.
: CONNECTED? ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn TCP4:CONNECTION-FD {: f:fd :}
   f FD>N PEER-SA SPAN:$ OS-SOCKET:CONNECT 0 = if true exit then
   OS-SOCKET:ERRNO ERRNO-INPROGRESS <> if false exit then
   f AIO:WRITABLE TIME:FOREVER AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF POLL-FAILED and 0= ENDOF
      timed-out OF false ENDOF
      rejected OF drop false ENDOF
   ;MATCH ;

\ Linux and macOS grow a loopback socket's buffers as traffic goes, and grown
\ ones take a whole push into the kernel, where no byte waits in WS's queue.
: SOCKET-OPT! ( n n n -- n )
   {: fd:n opt:n val:n :}
   4 0 ?do val i 8 * rshift >U8 OPT-VAL i SPAN:U8! loop
   fd OS-SOCKET:SOL-SOCKET opt OPT-VAL SPAN:$ OS-SOCKET:OPTION! ;

\ PEER-RCVBUF and the server end's send buffer, that many bytes, hold from the
\ first byte. The listener's accepted sockets copy its send buffer: every later
\ accept keeps it.
: DIAL-SIZED ( n -- TCP4:connection ) {: sndbuf:n :}
   0 STREAM-AT ! 0 STREAM-U !
   TCP4:SOCKET
   MATCH TCP4:socket-result
      opened OF ENDOF
      failed OF drop E-DIAL throw ENDOF
   ;MATCH {: conn:TCP4:connection :}
   conn TCP4:CONNECTION-FD FD>N OS-SOCKET:SO-RCVBUF PEER-RCVBUF SOCKET-OPT!
   0 <> if conn TCP4:CLOSE DROP-STATUS E-DIAL throw then
   WS-TEST:LISTEN-FD FD>N OS-SOCKET:SO-SNDBUF sndbuf SOCKET-OPT!
   0 <> if conn TCP4:CLOSE DROP-STATUS E-DIAL throw then
   PEER-SA!
   conn CONNECTED? 0= if conn TCP4:CLOSE DROP-STATUS E-DIAL throw then
   conn ;

: DIAL-SMALL ( -- TCP4:connection )
   SERVER-SNDBUF DIAL-SIZED ;

: SEND-RAW ( TCP4:connection str -- ) {: conn:TCP4:connection s:str :}
   conn s TCP4:WRITE DROP-STATUS ;

: AWAIT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn TCP4:CONNECTION-FD AIO:READABLE TIME:FOREVER AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;

: REFILL ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn AWAIT
   conn STREAM-BUF SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N ENDOF
      closed OF drop 0 ENDOF
      failed OF drop 0 ENDOF
   ;MATCH
   STREAM-U !
   0 STREAM-AT ! ;

: READ-SOME ( TCP4:connection SPAN:span<u8> -- n ) {: conn:TCP4:connection dst :}
   STREAM-AT @ STREAM-U @ >= if conn REFILL then
   STREAM-U @ STREAM-AT @ - dst SPAN:LEN min {: take:n :}
   STREAM-BUF STREAM-AT @ take SPAN:SUB SPAN:$ dst SPAN:COPY
   take STREAM-AT +!
   take ;

: READ-N ( TCP4:connection SPAN:span<u8> -- bool ) {: conn:TCP4:connection dst :}
   dst SPAN:LEN 0= if true exit then
   conn dst READ-SOME {: got:n :}
   got 0= if false exit then
   conn dst got SPAN:SKIP RECURSE ;

: HEAD$ ( -- str )
   HEAD-BUF HEAD-U @ SPAN:TAKE SPAN:$ ;

\ The response head and not a byte past it: frames may follow at once.
: READ-HEAD ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 HEAD-U !
   begin
      HEAD$ S\" \r\n\r\n" STR:ENDS-WITH? if exit then
      conn HEAD-BUF HEAD-U @ 1 SPAN:SUB READ-N 0= if exit then
      1 HEAD-U +!
   again ;

: REQ$ ( -- str )
   REQ-BUF REQ-U @ SPAN:TAKE SPAN:$ ;

: REQ+ ( str -- ) {: s:str :}
   s REQ-BUF REQ-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN REQ-U +! ;

: LINE+ ( str str -- ) {: name:str value:str :}
   name REQ+ s" : " REQ+ value REQ+ S\" \r\n" REQ+ ;

: REQ-BARE ( str str str -- ) {: method:str path:str version:str :}
   0 REQ-U !
   method REQ+ s"  " REQ+ path REQ+ s"  " REQ+ version REQ+ S\" \r\n" REQ+ ;

: HOST+ ( -- )
   s" Host" s" ws-test" LINE+ ;

: REQ-START ( str str -- ) {: method:str path:str :}
   method path s" HTTP/1.1" REQ-BARE
   HOST+ ;

: KEY$ ( -- str )
   s" dGhlIHNhbXBsZSBub25jZQ==" ;

: GOOD-LINES ( -- )
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+ ;

: REQ-OVER ( TCP4:connection -- TCP4:connection ) {: conn:TCP4:connection :}
   conn REQ$ SEND-RAW
   conn READ-HEAD
   conn ;

: REQ-SEND ( -- TCP4:connection )
   DIAL REQ-OVER ;

: UPGRADE-OVER ( TCP4:connection str -- TCP4:connection ) {: conn:TCP4:connection path:str :}
   s" GET" path REQ-START GOOD-LINES S\" \r\n" REQ+
   conn REQ-OVER
   HEAD$ s" HTTP/1.1 101 " STR:STARTS-WITH? TTRUE ;

: UPGRADE ( str -- TCP4:connection )
   DIAL swap UPGRADE-OVER ;

: FRAME$ ( bool WS:opcode str -- str ) {: fin:bool op s:str :}
   fin op s STR:LEN MASK-KEY WS-HEADER:MAKE WS-SENDER:CLIENT CLIENT-TX WS:ENCODE-HEADER {: size:n :}
   s CLIENT-TX size SPAN:SKIP SPAN:COPY
   MASK-KEY CLIENT-TX size s STR:LEN SPAN:SUB WS:MASK
   CLIENT-TX size s STR:LEN + SPAN:TAKE SPAN:$ ;

: SAY ( TCP4:connection bool WS:opcode str -- )
   {: conn:TCP4:connection fin:bool op s:str :}
   s" > " fin op s LOG-FRAME
   conn fin op s FRAME$ SEND-RAW ;

: NIBBLE ( n -- n ) {: c:n :}
   c [char] a >= if c [char] a - 10 + exit then
   c [char] 0 - ;

\ Bytes written in hex, two lowercase digits each.
: BYTES ( str -- str ) {: s:str :}
   s STR:LEN 2 / {: k:n :}
   k 0 ?do
      s STR:DATA i 2 * + c@ NIBBLE 4 lshift
      s STR:DATA i 2 * + 1+ c@ NIBBLE or >U8
      RAW-BUF i SPAN:U8!
   loop
   RAW-BUF k SPAN:TAKE SPAN:$ ;

: SAY-RAW ( TCP4:connection str -- ) {: conn:TCP4:connection s:str :}
   s" > raw " LOG s LOG-LINE
   conn s BYTES SEND-RAW ;

: STATUS$ ( n -- str ) {: code:n :}
   code 8 rshift >U8 STATUS-BUF 0 SPAN:U8!
   code >U8 STATUS-BUF 1 SPAN:U8!
   STATUS-BUF SPAN:$ ;

: KEEP-HEADER ( WS:header n -- bool ) {: h size:n :}
   h WS-HEADER:UNMAKE {: fin:bool op len:n key:n :}
   fin if 1 else 0 then RX-FIN !
   op RX-OP !
   len RX-LEN !
   true ;

\ True once the bytes held are a whole header; until then the count it needs.
: HEADER? ( n -- n bool ) {: held:n :}
   RX-HEAD SPAN:$ STR:DATA held >str
   WS-SENDER:SERVER BUF-CAP WS:DECODE-HEADER
   MATCH WS:decoded
      need OF false ENDOF
      frame OF KEEP-HEADER held swap ENDOF
   ;MATCH ;

: READ-HEADER ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn RX-HEAD 2 SPAN:TAKE READ-N 0= if false exit then
   2 HEADER? if drop true exit then {: size:n :}
   conn RX-HEAD 2 size 2 - SPAN:SUB READ-N 0= if false exit then
   size HEADER? nip ;

: NEXT-FRAME ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 RX-EOF ! 0 RX-LEN !
   conn READ-HEADER 0= if 1 RX-EOF ! exit then
   conn CLIENT-RX RX-LEN @ SPAN:TAKE READ-N 0= if 1 RX-EOF ! then ;

: RX$ ( -- str )
   CLIENT-RX RX-LEN @ SPAN:TAKE SPAN:$ ;

: HEARD ( -- )
   RX-EOF @ 0 <> if s" < end of stream" LOG-LINE exit then
   s" < " RX-FIN @ 0 <> RX-OP @ RX$ LOG-FRAME ;

: HEAR ( TCP4:connection -- )
   NEXT-FRAME HEARD ;

: PROBE-FRAME? ( -- bool )
   RX-EOF @ 0= RX-OP @ OP$ s" text" STR:= and ;

\ The probes the handler of `brief` sent are read past unlogged, since how
\ many it sent before the stop is the scheduler's; the frame after them is
\ heard.
: HEAR-PAST-PROBES ( TCP4:connection -- ) {: conn:TCP4:connection :}
   begin conn NEXT-FRAME PROBE-FRAME? 0= until
   HEARD ;

: GOT ( WS:opcode str -- ) {: op want:str :}
   RX-EOF @ 0 T=
   RX-FIN @ 1 T=
   RX-OP @ OP$ op OP$ T$=
   RX$ want T$= ;

: GOT-CLOSE ( n -- ) {: code:n :}
   WS-OPCODE:CLOSE code STATUS$ GOT ;

: GOT-END ( -- )
   RX-EOF @ 1 T= ;

\ The server ends the stream, which it does once the handler has returned.
: ENDS ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn HEAR GOT-END
   conn TCP4:CLOSE DROP-STATUS ;

\ ENDS, past a 1001 read unlogged: once a stop passes its deadline, its kill
\ may end WS's task before the 1001 is written.
: ENDS-PAST-AWAY ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn NEXT-FRAME
   RX-EOF @ 0= RX-OP @ OP$ s" close" STR:= and RX$ 1001 STATUS$ STR:= and
   if conn NEXT-FRAME then
   HEARD GOT-END
   conn TCP4:CLOSE DROP-STATUS ;

: EXCHANGE ( TCP4:connection WS:opcode str -- ) {: conn:TCP4:connection op s:str :}
   conn true op s SAY
   conn HEAR op s GOT ;

: FAREWELL ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn HEAR 1000 GOT-CLOSE
   conn ENDS ;

: SECTION ( str -- ) {: s:str :}
   s T-LABEL
   s" == " LOG s LOG-LINE ;

: PATTERN$ ( n -- str )
   PATTERN swap SPAN:TAKE SPAN:$ ;

: LOG-BYTES ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ dup CR = if drop else LOG-C then loop ;

: ID-NAME$ ( -- str )
   S\" \r\nRequest-Id: " ;

: FIRST-LINE ( str -- str ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ CR = if s STR:DATA i >str unloop exit then
   loop s ;

\ Where the head's Request-Id value starts, or -1.
: ID-AT ( -- n )
   HEAD$ ID-NAME$ STR:FIND-SUB
   MATCH option
      some OF {: at:idx :} at IDX>N ID-NAME$ STR:LEN + ENDOF
      none OF -1 ENDOF
   ;MATCH ;

: HEAD-FROM ( n -- str ) {: at:n :}
   HEAD$ STR:DATA at + HEAD$ STR:LEN at - >str ;

\ The head's Request-Id value, empty when it carries none.
: HEAD-ID$ ( -- str )
   ID-AT {: at:n :}
   at 0 < if s" " exit then
   at HEAD-FROM FIRST-LINE ;

\ The head without its CRs, a Request-Id value written <id>: the id names the
\ connection's task that read the handshake.
: LOG-HEAD ( -- )
   ID-AT {: at:n :}
   at 0 < if HEAD$ LOG-BYTES exit then
   HEAD$ STR:DATA at >str LOG-BYTES
   s" <id>" LOG
   at HEAD-ID$ STR:LEN + HEAD-FROM LOG-BYTES ;


: CLOSED-OF ( WS:socket -- n ) {: sock:WS:socket :}
   CLOSED-N atomic@ 0 ?do
      i CLOSED-SOCK @ SOCK>N sock SOCK>N = if i CLOSED-CODE @ unloop exit then
   loop
   0 ;

: WATCHED ( -- n )
   0 WATCH @ CLOSED-OF ;

: CLOSED-LOGGED ( n WS:socket -- ) {: code:n sock:WS:socket :}
   CLOSED-N @ {: k:n :}
   k LOG-CAP >= if E-SILENT throw then
   sock k CLOSED-SOCK !
   code k CLOSED-CODE !
   k 1+ CLOSED-N atomic! ;

: CLOSED-IN ( n WS:socket -- )
   CLOSED-LOCK TASK:GET
   [: CLOSED-LOGGED ;] [: CLOSED-LOCK TASK:RELEASE ;] finally ;

: SEND-BAD ( -- )
   0 NOTED @ NOT-UTF8 SPAN:$ WS:SEND-TEXT ;

: CLOSE-UNSENDABLE ( -- )
   0 NOTED @ 1005 WS:CLOSE ;

: SEND-LATE ( -- )
   0 NOTED @ s" late" WS:SEND-TEXT ;

\ The handler closes first: a status no frame may carry is rejected, a second
\ close is nothing new, and nothing is sent behind the close.
: CLOSE-FIRST ( WS:socket -- ) {: sock:WS:socket :}
   [: CLOSE-UNSENDABLE ;] catch BAD-CODE atomic!
   sock 1000 WS:CLOSE
   sock 1000 WS:CLOSE
   [: SEND-LATE ;] catch LATE-SEND atomic! ;

\ The handler's BLAST-N frames, sent while this task sends its own.
: BLAST ( WS:socket -- ) {: sock:WS:socket :}
   BLAST-N 0 ?do sock HANDLER-BUF SPAN:$ WS:SEND-BINARY loop ;

\ The handler holds its task until the case signals RELEASED, then answers
\ `waited`.
: BLOCK ( WS:socket -- ) {: sock:WS:socket :}
   1 BLOCKING atomic!
   RELEASED TASK:WAIT-SEM
   1 FIRST-DONE atomic!
   0 BLOCKING atomic!
   sock s" waited" WS:SEND-TEXT ;

\ The handler holds its task until the case signals UNHELD.
: HOLD ( -- )
   1 HOLDING atomic-add drop
   UNHELD TASK:WAIT-SEM
   -1 HOLDING atomic-add drop ;

: SEND-PROBE ( -- )
   0 NOTED @ s" ." WS:SEND-TEXT ;

\ The handler sends a probe every POLL-MS until one is rejected, as it is once
\ a stop has closed the socket, and returns: the stop's own close ends the
\ call, not a step the case takes.
: PROBE ( -- )
   1 PROBING atomic!
   begin [: SEND-PROBE ;] catch dup 0 = while
      drop POLL-MS >MS TASK:SLEEP
   repeat
   PROBE-END atomic!
   0 PROBING atomic! ;

: TEXT-IN ( str WS:socket -- ) {: s:str sock:WS:socket :}
   sock 0 NOTED !
   s s" throw" STR:= if E-HANDLER throw then
   s s" stop" STR:= if [: WS:STOP ;] catch HANDLER-STOP atomic! exit then
   s s" badtext" STR:= if [: SEND-BAD ;] catch BAD-TEXT atomic! exit then
   s s" go" STR:= if sock CLOSE-FIRST exit then
   s s" bye" STR:= if sock 4000 WS:CLOSE exit then
   s s" blast" STR:= if sock BLAST exit then
   s s" wait" STR:= if sock BLOCK exit then
   s s" hold" STR:= if HOLD exit then
   s s" brief" STR:= if PROBE exit then
   s s" next" STR:= if FIRST-DONE atomic@ NEXT-SAW atomic! then
   s s" queued" STR:= if sock WS-TEST:QUEUED QUEUED-SAW atomic! then
   sock s WS:SEND-TEXT ;

: BINARY-IN ( str WS:socket -- ) {: s:str sock:WS:socket :}
   sock s WS:SEND-BINARY ;

\ The file the cases below open on descriptors the stop gave back.
: STRAY$ ( -- str )
   STRAY-BUF STRAY-U @ >str ;

: THROW-IN-CLOSED ( -- )
   THROW-ARMED @ 0= if exit then
   0 THROW-ARMED !
   E-HANDLER throw ;

\ Every socket's handler, on the socket's task.
: NOTE ( WS:socket n WS:message -- ) {: sock:WS:socket arg:n msg :}
   msg
   MATCH WS:message
      opened OF ENDOF
      text OF sock TEXT-IN ENDOF
      binary OF sock BINARY-IN ENDOF
      closed OF
         HOLDING atomic@ CLOSE-SAW atomic!
         sock CLOSED-IN THROW-IN-CLOSED
      ENDOF
   ;MATCH ;

: KIND ( WS:message -- n )
   MATCH WS:message
      opened OF 0 ENDOF
      text OF drop 1 ENDOF
      binary OF drop 2 ENDOF
      closed OF drop 3 ENDOF
   ;MATCH ;

: CALL-NOTED ( WS:socket n WS:message -- ) {: sock:WS:socket arg:n msg :}
   CALL-N @ {: k:n :}
   k CALL-CAP >= if E-SILENT throw then
   msg KIND k CALL-KIND !
   arg k CALL-ARG !
   sock SOCK>N k CALL-SOCK !
   TASK:SELF-N k CALL-TASK !
   k 1+ CALL-N atomic! ;

\ NOTE, behind a note of the call, so `closed` is noted before NOTE logs it.
: RECORD ( WS:socket n WS:message -- ) {: sock:WS:socket arg:n msg :}
   CLOSED-LOCK TASK:GET
   sock arg msg [: CALL-NOTED ;] [: CLOSED-LOCK TASK:RELEASE ;] finally
   sock arg msg NOTE ;

: KEEP ( WS:accepted -- )
   MATCH WS:accepted
      open OF 0 HELD ! ENDOF
      rejected OF REJECTED-WITH ! ENDOF
   ;MATCH ;

\ A route posts ACCEPTED whether or not its body threw, so the case's wait
\ ends and AWAIT-ROUTE fails with the route's own error.
: ROUTED ( HTTP:request HTTP:response [ HTTP:request HTTP:response -- HTTP:request HTTP:response ] -- )
   catch nip nip ROUTE-CODE !
   ACCEPTED TASK:SIGNAL-SEM ;

\ The id the response is reported under, kept past its handler.
: NOTE-ID ( HTTP:response -- )
   HTTP:REQUEST-ID$ {: id:str :}
   id ID-BUF SPAN:COPY
   id STR:LEN ID-U ! ;

: ID$ ( -- str )
   ID-BUF ID-U @ SPAN:TAKE SPAN:$ ;

: OPEN ( HTTP:request HTTP:response -- )
   [: 2dup dup NOTE-ID [: NOTE ;] 0 WS:ACCEPT KEEP ;] ROUTED ;

: SEVEN ( HTTP:request HTTP:response -- )
   [: 2dup [: RECORD ;] 7 WS:ACCEPT KEEP ;] ROUTED ;

: ACCEPT-AGAIN ( -- )
   0 KEPT-REQUEST @ 0 KEPT-RESPONSE @ [: NOTE ;] 0 WS:ACCEPT KEEP ;

\ One request is one socket: a second accept of it is rejected, and the first
\ socket serves on.
: ACCEPT-TWICE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked 0 KEPT-REQUEST !
   answer 0 KEPT-RESPONSE !
   asked answer [: NOTE ;] 0 WS:ACCEPT KEEP
   [: ACCEPT-AGAIN ;] catch {: code:n :}
   code REASON:TEXT$ s" HTTP:TAKE-OVER after HTTP:TAKE-OVER; " STR:STARTS-WITH?
   SECOND-SAID !
   code SECOND-ACCEPT ! ;

: TWICE ( HTTP:request HTTP:response -- )
   [: 2dup ACCEPT-TWICE ;] ROUTED ;

\ Holds the handshake's slot until WS's task has left, which a stop waits for
\ before it waits for the handshake.
: STALL-HANDSHAKE ( -- )
   1 STALLING !
   [: WS-TEST:LEFT ;] AWAITED drop ;

: STALLED ( HTTP:request HTTP:response -- )
   [: 2dup [: NOTE ;] 0 [: STALL-HANDSHAKE ;] WS-TEST:ACCEPT-STALLED KEEP ;] ROUTED ;

\ The calling task, a connection's, counts itself into TASKS-ENDED as it
\ ends.
: COUNT-EXIT ( -- )
   [: 1 TASKS-ENDED atomic-add drop ;] TASK:SELF TASK:AT-EXIT ;

: COUNTED ( HTTP:request HTTP:response -- )
   COUNT-EXIT OPEN ;

: LATE-ACCEPT ( HTTP:request HTTP:response -- HTTP:request HTTP:response )
   2dup [: RECORD ;] 7 WS:ACCEPT KEEP
   1 LATE-READY atomic!
   LATE-GO TASK:WAIT-SEM ;

: PAUSED ( HTTP:request HTTP:response -- )
   [: NOTE ;] 0 WS:ACCEPT KEEP
   1 PAUSED-READY atomic!
   begin TASK:WAIT 0 TASK:HALT-UNWIND again ;

\ The route accepts and returns only once the case lets it, so the socket's
\ `opened` stays queued until then.
: LATE ( HTTP:request HTTP:response -- )
   COUNT-EXIT
   [: LATE-ACCEPT ;] ROUTED ;

: PLAIN ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" plain" HTTP:BODY! ;

: INSTALL-ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /ws" [: OPEN ;] HTTP:ROUTE
   s" POST" s" /ws" [: OPEN ;] HTTP:ROUTE
   s" GET" s" /twice" [: TWICE ;] HTTP:ROUTE
   s" GET" s" /seven" [: SEVEN ;] HTTP:ROUTE
   s" GET" s" /stall" [: STALLED ;] HTTP:ROUTE
   s" GET" s" /counted" [: COUNTED ;] HTTP:ROUTE
   s" GET" s" /late" [: LATE ;] HTTP:ROUTE
   s" GET" s" /paused" [: PAUSED ;] HTTP:ROUTE
   s" GET" s" /plain" [: PLAIN ;] HTTP:ROUTE ;


: CLOSED-WITH ( WS:socket n -- ) {: sock:WS:socket code:n :}
   sock 0 WATCH !
   [: WATCHED ;] AWAITED code T= ;

: FAILED ( TCP4:connection WS:socket n -- ) {: conn:TCP4:connection sock:WS:socket code:n :}
   conn HEAR code GOT-CLOSE
   conn ENDS
   sock code CLOSED-WITH ;

: AWAIT-ROUTE ( -- )
   ACCEPTED TASK:WAIT-SEM
   ROUTE-CODE @ {: code:n :}
   code 0<> if code throw then ;

: OPENED ( TCP4:connection -- TCP4:connection WS:socket )
   AWAIT-ROUTE
   0 HELD @ ;

: OPENS-OVER ( TCP4:connection -- TCP4:connection WS:socket )
   s" /ws" UPGRADE-OVER OPENED ;

: OPENS ( -- TCP4:connection WS:socket )
   DIAL OPENS-OVER ;

\ The body read behind the head is dropped with its connection.
: PLAIN-ONCE ( -- )
   s" GET" s" /plain" REQ-START
   s" Connection" s" close" LINE+
   S\" \r\n" REQ+
   REQ-SEND {: conn:TCP4:connection :}
   HEAD$ s" HTTP/1.1 200 OK" STR:STARTS-WITH? TTRUE
   conn TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U ! ;

\ RFC 6455 section 1.3's key and the accept value it names.
: HANDSHAKE-CASE ( -- )
   s" handshake" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   LOG-HEAD
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-STATUS
   conn ENDS
   sock LOST CLOSED-WITH
   s" the 101's Request-Id is the id its route read" T-LABEL
   HEAD-ID$ ID$ T$= ;

\ The status line a rejected handshake is answered with, and the status the
\ route was told it was rejected with: 0 when the server rejected the request
\ before any route ran.
: REJECTED ( str n -- ) {: label:str status:n :}
   label T-LABEL
   0 REJECTED-WITH !
   S\" \r\n" REQ+
   REQ-SEND {: conn:TCP4:connection :}
   status 0 <> if AWAIT-ROUTE then
   label LOG s" : " LOG HEAD$ FIRST-LINE LOG-LINE
   conn TCP4:CLOSE DROP-STATUS
   REJECTED-WITH @ status T= ;

\ Section 4.2.1's first two items: the handshake is an HTTP/1.1 GET carrying
\ one valid Host.
: REQUEST-REJECTIONS ( -- )
   s" POST" s" /ws" REQ-START GOOD-LINES
   s" POST" 400 REJECTED
   s" GET" s" /ws" s" HTTP/1.0" REQ-BARE HOST+ GOOD-LINES
   s" HTTP/1.0" 400 REJECTED
   s" GET" s" /ws" s" HTTP/1.1" REQ-BARE GOOD-LINES
   s" no Host" 0 REJECTED ;

: REJECTION-CASES ( -- )
   s" rejected handshakes" SECTION
   s" GET" s" /ws" REQ-START
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" no Upgrade" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" h2c" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" Upgrade to h2c" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" close" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" Connection without Upgrade" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" no key" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" s" dGhlIHNhbXBsZSBub25jZQ=" LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" a key of 23 characters" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" s" dGhlIHNhbXBsZSBub25jZQAA" LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" a key of 18 bytes" 400 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" s" dGhlIHNhbXBsZSBub25jZ!==" LINE+
   s" Sec-WebSocket-Version" s" 13" LINE+
   s" a key outside base64" 400 REJECTED
   s" GET" s" /ws" REQ-START GOOD-LINES
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" two keys" 400 REJECTED
   REQUEST-REJECTIONS
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" no version" 426 REJECTED
   s" GET" s" /ws" REQ-START
   s" Upgrade" s" websocket" LINE+
   s" Connection" s" Upgrade" LINE+
   s" Sec-WebSocket-Key" KEY$ LINE+
   s" Sec-WebSocket-Version" s" 12" LINE+
   s" version 12" 426 REJECTED
   s" a 426 names the version and the protocol" T-LABEL
   HEAD$ S\" \r\nSec-WebSocket-Version: 13\r\n" STR:CONTAINS? TTRUE
   HEAD$ S\" \r\nUpgrade: websocket\r\n" STR:CONTAINS? TTRUE ;

\ Header names and the two tokens are matched whatever their case, and the
\ Connection header is a list.
: TOLERANT-CASE ( -- )
   s" a handshake in another spelling" SECTION
   s" GET" s" /ws" REQ-START
   s" upgrade" s" WebSocket" LINE+
   s" connection" s" keep-alive, Upgrade" LINE+
   s" sec-websocket-key" KEY$ LINE+
   s" sec-websocket-version" s" 13" LINE+
   S\" \r\n" REQ+
   REQ-SEND OPENED drop {: conn:TCP4:connection :}
   HEAD$ s" HTTP/1.1 101 " STR:STARTS-WITH? TTRUE
   conn WS-OPCODE:TEXT s" ok" EXCHANGE
   conn FAREWELL ;

: ECHO-CASE ( -- )
   s" text and binary reach the handler" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn WS-OPCODE:TEXT s" hello" EXCHANGE
   conn WS-OPCODE:TEXT s" hello" STR:DATA 0 >str EXCHANGE
   conn WS-OPCODE:TEXT s" 68c3a96c6c6f20e282ac" BYTES EXCHANGE
   conn WS-OPCODE:BINARY 5 PATTERN$ EXCHANGE
   conn FAREWELL
   sock 1000 CLOSED-WITH ;

\ The handler's text that is not UTF-8 is rejected before a byte of it goes
\ out: the first frame the client hears is the echo of its next text.
: BAD-TEXT-CASE ( -- )
   s" text the server may not send" SECTION
   0 BAD-TEXT atomic!
   OPENS drop {: conn:TCP4:connection :}
   conn true WS-OPCODE:TEXT s" badtext" SAY
   conn WS-OPCODE:TEXT s" ok" EXCHANGE
   conn FAREWELL
   s" text that is not UTF-8 is rejected" T-LABEL
   BAD-TEXT atomic@ E-WS-TEXT T= ;

\ Each length form at its edges: 7 bits to 125, 16 bits from 126 to 65535, and
\ 64 bits past that.
: LENGTH-CASES ( -- )
   s" echo binary in each length form" SECTION
   OPENS drop {: conn:TCP4:connection :}
   conn WS-OPCODE:BINARY 125 PATTERN$ EXCHANGE
   conn WS-OPCODE:BINARY 126 PATTERN$ EXCHANGE
   conn WS-OPCODE:BINARY 65535 PATTERN$ EXCHANGE
   conn WS-OPCODE:BINARY 65536 PATTERN$ EXCHANGE
   conn WS-OPCODE:BINARY BIG PATTERN$ EXCHANGE
   conn FAREWELL ;

\ A message in fragments comes back as one frame: control frames pass between
\ the fragments, a fragment may be empty, and a scalar may straddle two.
: FRAGMENT-CASES ( -- )
   s" fragments" SECTION
   OPENS drop {: conn:TCP4:connection :}
   conn false WS-OPCODE:TEXT s" Hel" SAY
   conn false WS-OPCODE:CONTINUATION s" lo," SAY
   conn true WS-OPCODE:CONTINUATION s"  world" SAY
   conn HEAR WS-OPCODE:TEXT s" Hello, world" GOT
   conn false WS-OPCODE:BINARY s" 0102" BYTES SAY
   conn true WS-OPCODE:PING s" !" SAY
   conn HEAR WS-OPCODE:PONG s" !" GOT
   conn true WS-OPCODE:CONTINUATION s" 0304" BYTES SAY
   conn HEAR WS-OPCODE:BINARY s" 01020304" BYTES GOT
   conn false WS-OPCODE:TEXT s" c3" BYTES SAY
   conn true WS-OPCODE:CONTINUATION s" a9" BYTES SAY
   conn HEAR WS-OPCODE:TEXT s" c3a9" BYTES GOT
   conn false WS-OPCODE:TEXT s" hi" SAY
   conn true WS-OPCODE:CONTINUATION s" hi" STR:DATA 0 >str SAY
   conn HEAR WS-OPCODE:TEXT s" hi" GOT
   conn FAREWELL ;

\ A ping is answered with its own payload, to the 125 bytes a control frame may
\ carry, and a pong nobody asked for is let pass.
: PING-CASES ( -- )
   s" ping and pong" SECTION
   OPENS drop {: conn:TCP4:connection :}
   conn true WS-OPCODE:PING s" hb" SAY
   conn HEAR WS-OPCODE:PONG s" hb" GOT
   conn true WS-OPCODE:PING s" hb" STR:DATA 0 >str SAY
   conn HEAR WS-OPCODE:PONG s" hb" STR:DATA 0 >str GOT
   conn true WS-OPCODE:PING 125 PATTERN$ SAY
   conn HEAR WS-OPCODE:PONG 125 PATTERN$ GOT
   conn true WS-OPCODE:PONG s" x" SAY
   conn WS-OPCODE:TEXT s" ok" EXCHANGE
   conn FAREWELL ;

\ A client that does not wait for the 101: the first AT bytes of its frame ride
\ behind the request, where the HTTP server has already read them, and it
\ writes the rest once the 101 is in.
: EARLY ( str n -- ) {: s:str at:n :}
   s" GET" s" /ws" REQ-START GOOD-LINES S\" \r\n" REQ+
   s" > " true WS-OPCODE:TEXT s LOG-FRAME
   true WS-OPCODE:TEXT s FRAME$ {: f:str :}
   f STR:DATA at >str REQ+
   REQ-SEND OPENED drop {: conn:TCP4:connection :}
   HEAD$ s" HTTP/1.1 101 " STR:STARTS-WITH? TTRUE
   at f STR:LEN < if conn f STR:DATA at + f STR:LEN at - >str SEND-RAW then
   conn HEAR WS-OPCODE:TEXT s GOT
   conn FAREWELL ;

6 constant SHORT-HEAD              \ a masked header under 126 payload bytes: 2 bytes and the mask key

: EARLY-CASE ( -- )
   s" a frame behind the handshake" SECTION
   s" early" dup STR:LEN SHORT-HEAD + EARLY
   s" a frame whose payload the handshake cut" T-LABEL
   s" early payload" SHORT-HEAD 2 + EARLY
   s" a frame whose header the handshake cut" T-LABEL
   s" early header" 1 EARLY ;

: KIND$ ( n -- str ) {: kind:n :}
   kind 0= if s" opened" exit then
   kind 1 = if s" text" exit then
   kind 2 = if s" binary" exit then
   s" closed" ;

: LOG-RECORDED ( -- )
   CALL-N atomic@ 0 ?do
      s" handler " LOG i CALL-KIND @ KIND$ LOG
      SP LOG-C i CALL-ARG @ LOG-N LF LOG-C
   loop ;

\ The handler is called `opened` before the text the client sent behind its
\ request, and every call carries the value the route accepted with.
: FIRST-CALL-CASE ( -- )
   s" opened comes first, with the route's value" SECTION
   0 CALL-N atomic!
   s" GET" s" /seven" REQ-START GOOD-LINES S\" \r\n" REQ+
   s" > " true WS-OPCODE:TEXT s" first" LOG-FRAME
   true WS-OPCODE:TEXT s" first" FRAME$ REQ+
   REQ-SEND OPENED {: conn:TCP4:connection sock:WS:socket :}
   conn HEAR WS-OPCODE:TEXT s" first" GOT
   conn FAREWELL
   sock 1000 CLOSED-WITH
   LOG-RECORDED ;

\ The task the socket's first noted call ran on, 0 for none.
: FIRST-TASK ( WS:socket -- n ) {: sock:WS:socket :}
   CALL-N atomic@ 0 ?do
      i CALL-SOCK @ sock SOCK>N = if i CALL-TASK @ unloop exit then
   loop
   0 ;

\ How many of the socket's noted calls ran on that task.
: RAN-ON ( WS:socket n -- n ) {: sock:WS:socket t:n :}
   0
   CALL-N atomic@ 0 ?do
      i CALL-SOCK @ sock SOCK>N = i CALL-TASK @ t = and if 1+ then
   loop ;

\ A socket's `opened`, message and `closed` run on one task, and another
\ socket's on another.
: TASK-CASE ( -- )
   s" each socket's calls on a task of its own" SECTION
   0 CALL-N atomic!
   s" /seven" UPGRADE OPENED {: a:TCP4:connection sa:WS:socket :}
   s" /seven" UPGRADE OPENED {: b:TCP4:connection sb:WS:socket :}
   a WS-OPCODE:TEXT s" one" EXCHANGE
   b WS-OPCODE:TEXT s" two" EXCHANGE
   a FAREWELL
   b FAREWELL
   sa 1000 CLOSED-WITH
   sb 1000 CLOSED-WITH
   s" each socket's three calls on one task" T-LABEL
   sa FIRST-TASK {: ta:n :}
   sb FIRST-TASK {: tb:n :}
   sa ta RAN-ON 3 T=
   sb tb RAN-ON 3 T=
   s" the two sockets' calls on two tasks" T-LABEL
   ta tb <> TTRUE ;

: BREAKS ( str str n -- ) {: label:str s:str code:n :}
   label SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn s SAY-RAW
   conn sock code FAILED ;

\ What the codec rejects in a header, each from the fewest bytes that show it.
: HEADER-FAULTS ( -- )
   s" an unmasked frame" s" 810548656c6c6f" 1002 BREAKS
   s" a control frame past 125 bytes" s" 89fe" 1002 BREAKS
   s" a reserved bit" s" c180" 1002 BREAKS
   s" a reserved opcode" s" 8380" 1002 BREAKS
   s" a length in a longer form than it needs" s" 82fe007d" 1002 BREAKS
   s" a message one byte past the bound" s" 82ff0000000000100001" 1009 BREAKS ;

\ What only the connection can see: the order of the frames and what they say.
: MESSAGE-FAULTS ( -- )
   s" a continuation of nothing" s" 808037fa213d" 1002 BREAKS
   s" a new message inside another" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn false WS-OPCODE:TEXT s" a" SAY
   conn true WS-OPCODE:TEXT s" b" SAY
   conn sock 1002 FAILED
   s" text that is not UTF-8" SECTION
   OPENS {: bad:TCP4:connection bad-sock:WS:socket :}
   bad true WS-OPCODE:TEXT s" c328" BYTES SAY
   bad bad-sock 1007 FAILED
   s" fragments that are not UTF-8 together" SECTION
   OPENS {: split:TCP4:connection split-sock:WS:socket :}
   split false WS-OPCODE:TEXT s" c3" BYTES SAY
   split true WS-OPCODE:CONTINUATION s" 28" BYTES SAY
   split split-sock 1007 FAILED
   s" fragments one byte past the bound" SECTION
   OPENS {: long:TCP4:connection long-sock:WS:socket :}
   long false WS-OPCODE:BINARY BIG PATTERN$ SAY
   long s" 80ff00000000000eee9137fa213d" SAY-RAW
   long long-sock 1009 FAILED ;

\ A frame whose header is accepted and whose payload never comes: the client
\ ends its stream, so the handler is told 1006 where a rejected length would
\ have been 1009.
: BOUND-CASES ( -- )
   s" a message of exactly the bound" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn s" 82ff000000000010000037fa213d" SAY-RAW
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-STATUS
   conn ENDS
   sock LOST CLOSED-WITH
   s" fragments of exactly the bound" SECTION
   OPENS {: long:TCP4:connection long-sock:WS:socket :}
   long false WS-OPCODE:BINARY BIG PATTERN$ SAY
   long s" 80ff00000000000eee9037fa213d" SAY-RAW
   long TCP4:SENDING TCP4:SHUTDOWN DROP-STATUS
   long ENDS
   long-sock LOST CLOSED-WITH ;

\ A close frame's status comes back as it was sent when a frame may carry it,
\ and is a protocol error when none may; the handler is told the status the
\ server closed under.
: CLOSES-WITH ( n n -- ) {: code:n answer:n :}
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn true WS-OPCODE:CLOSE code STATUS$ SAY
   conn sock answer FAILED ;

: CLOSE-STATUS-CASES ( -- )
   s" close statuses a frame may carry" SECTION
   1000 1000 CLOSES-WITH
   1003 1003 CLOSES-WITH
   1007 1007 CLOSES-WITH
   1014 1014 CLOSES-WITH
   3000 3000 CLOSES-WITH
   4999 4999 CLOSES-WITH
   s" close statuses no frame may carry" SECTION
   999 1002 CLOSES-WITH
   1004 1002 CLOSES-WITH
   1005 1002 CLOSES-WITH
   1006 1002 CLOSES-WITH
   1015 1002 CLOSES-WITH
   2999 1002 CLOSES-WITH
   5000 1002 CLOSES-WITH ;

: CLOSE-CASES ( -- )
   s" a close with no status" SECTION
   OPENS {: bare:TCP4:connection bare-sock:WS:socket :}
   bare true WS-OPCODE:CLOSE s" x" STR:DATA 0 >str SAY
   bare HEAR WS-OPCODE:CLOSE s" x" STR:DATA 0 >str GOT
   bare ENDS
   bare-sock 1005 CLOSED-WITH
   s" a close with a reason" SECTION
   OPENS {: reason:TCP4:connection reason-sock:WS:socket :}
   reason true WS-OPCODE:CLOSE s" 03e9627965" BYTES SAY
   reason reason-sock 1001 FAILED
   s" a close with half a status" SECTION
   OPENS {: half:TCP4:connection half-sock:WS:socket :}
   half true WS-OPCODE:CLOSE s" 03" BYTES SAY
   half half-sock 1002 FAILED
   s" a close whose reason is not UTF-8" SECTION
   OPENS {: garbled:TCP4:connection garbled-sock:WS:socket :}
   garbled true WS-OPCODE:CLOSE s" 03e8c328" BYTES SAY
   garbled garbled-sock 1007 FAILED ;

\ The handler closes first: a ping the client sends before it answers the close
\ is still answered (section 5.5.2).
: SERVER-CLOSE-CASE ( -- )
   s" the server closes first" SECTION
   0 BAD-CODE atomic! 0 LATE-SEND atomic!
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn true WS-OPCODE:TEXT s" go" SAY
   conn HEAR 1000 GOT-CLOSE
   conn true WS-OPCODE:PING s" x" SAY
   conn HEAR WS-OPCODE:PONG s" x" GOT
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn ENDS
   s" the handler saw the client's close" T-LABEL
   sock 1000 CLOSED-WITH
   s" status 1005 is not one to send" T-LABEL
   BAD-CODE atomic@ E-WS-CODE T=
   s" nothing is sent behind a close" T-LABEL
   LATE-SEND atomic@ E-WS-CLOSED T= ;

: ALL-CLOSED ( -- n )
   CLOSED-N atomic@ CLOSE-GOAL @ >= if 1 else 0 then ;

: OPEN-ALL ( -- )
   CROWD 0 ?do OPENS drop i CONNS ! loop ;

: CLOSE-ALL ( -- )
   CLOSED-N @ CROWD + CLOSE-GOAL !
   CROWD 0 ?do i CONNS @ TCP4:CLOSE DROP-STATUS loop
   [: ALL-CLOSED ;] AWAITED drop ;

: TWICE-CASE ( -- )
   s" one request accepted twice" SECTION
   0 SECOND-ACCEPT !  false SECOND-SAID !
   s" /twice" UPGRADE OPENED {: conn:TCP4:connection sock:WS:socket :}
   conn WS-OPCODE:TEXT s" still here" EXCHANGE
   SECOND-ACCEPT @ HTTP:E-STATE T=
   SECOND-SAID @ TTRUE
   conn FAREWELL
   sock 1000 CLOSED-WITH
   s" the rejected accept keeps no slot" T-LABEL
   WS-TEST:RESERVED 0 T= ;

\ WS logs each handler fault and each lost socket on fd 2. While a case is
\ CAPTURED, fd 2 is a file, read back after it.
: ERR-PATH$ ( -- str )
   ERR-PATH-BUF ERR-PATH-U @ >str ;

: ERR$ ( -- str )
   ERR-BUF ERR-U @ SPAN:TAKE SPAN:$ ;

: ERR-WANT$ ( -- str )
   ERR-WANT ERR-WANT-U @ SPAN:TAKE SPAN:$ ;

: ERR-W ( str -- ) {: s:str :}
   s ERR-WANT ERR-WANT-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN ERR-WANT-U +! ;

: ERR-THROW ( n -- )
   FMT:SB-INT
   LF SB-APPEND-C
   SB$ ERR-W ;

\ The line WS logs after its stamp when this socket is lost, LOSS-END behind
\ its cause.
: LOSS-START ( WS:socket -- ) {: sock:WS:socket :}
   SB-RESET
   s"  warn ws: socket " SB-APPEND
   sock SOCK>N FMT:SB-U
   s"  lost: " SB-APPEND ;

: LOSS-END ( -- )
   LF SB-APPEND-C
   SB$ ERR-W ;

: LOSS-LINE ( WS:socket str -- ) {: sock:WS:socket cause:str :}
   sock LOSS-START
   cause SB-APPEND
   LOSS-END ;

\ LOSS-LINE, the cause ending with that many ms.
: BOUND-LINE ( WS:socket str n -- ) {: sock:WS:socket cause:str bound:n :}
   sock LOSS-START
   cause SB-APPEND
   bound FMT:SB-U
   s"  ms" SB-APPEND
   LOSS-END ;

\ LOSS-LINE, the cause a call the host rejected with that errno.
: ERRNO-LINE ( WS:socket str n -- ) {: sock:WS:socket cause:str e:n :}
   sock LOSS-START
   cause SB-APPEND
   s"  failed, errno " SB-APPEND
   e FMT:SB-U
   s" : " SB-APPEND
   e FS:ERRNO$ SB-APPEND
   LOSS-END ;

: HANG-UP-LINE ( WS:socket -- )
   s" its peer hung up without a close" LOSS-LINE ;

\ The line WS logs after its stamp when this socket's handler throws E-HANDLER.
: FAULT-LINE ( WS:socket -- )
   {: sock:WS:socket :}
   SB-RESET
   s"  error ws: socket " SB-APPEND
   sock SOCK>N FMT:SB-U
   s"  failed, throw " SB-APPEND
   E-HANDLER ERR-THROW ;


: ERR-READ ( -- )
   ERR-PATH$ ERR-BUF SPAN:$ str> FS:READ-ALL ERR-U ! ;


\ Drops each line's LOG stamp from what was read back, in place.
: UNSTAMP ( -- )
   0 0 ERR-U @ 0 ?do
      dup DATE:TIME-LEN >= if
         over ERR-BUF i SPAN:U8@ swap ERR-BUF swap SPAN:U8!
         swap 1+ swap
      then
      ERR-BUF i SPAN:U8@ LF = if drop 0 else 1+ then
   loop
   drop ERR-U ! ;

\ ERR$ is what the case had WS log.
: CAPTURED ( [ -- ] -- )
   ERR-PATH$ STDERR:CAPTURE
   [: STDERR:;CAPTURE ;] finally
   ERR-READ UNSTAMP
   ERR-PATH$ FS:REMOVE-FILE ;

\ The case has WS log the lines it puts in ERR-WANT$ and no other.
: LOGS ( [ -- ] -- )
   0 ERR-WANT-U !
   CAPTURED
   s" the lines logged" T-LABEL
   ERR$ ERR-WANT$ T$= ;


: THROWING ( -- )
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   sock FAULT-LINE
   conn true WS-OPCODE:TEXT s" throw" SAY
   conn sock 1011 FAILED
   s" a `closed` handler that throws" T-LABEL
   OPENS {: gone:TCP4:connection gone-sock:WS:socket :}
   gone-sock HANG-UP-LINE
   gone-sock FAULT-LINE
   1 THROW-ARMED !
   gone TCP4:CLOSE DROP-STATUS
   gone-sock LOST CLOSED-WITH
   s" its throw logged once its call has ended" T-LABEL
   [: gone-sock WS-TEST:OUT 0= bool>n ;] AWAITED drop ;

\ A handler that throws closes its socket under 1011, and one that throws on
\ `closed` has no socket left to close: each throw is one line on stderr with
\ the socket's handle and the code, the second behind the line of its loss.
: THROW-CASE ( -- )
   s" a throwing handler" SECTION
   [: THROWING ;] LOGS ;

\ A handler that blocks holds its own socket alone: another socket is answered
\ meanwhile, and the message sent behind the blocked one reaches the handler
\ only once that call has returned.
: BLOCK-CASE ( -- )
   s" a handler that blocks" SECTION
   OPENS drop {: a:TCP4:connection :}
   OPENS drop {: b:TCP4:connection :}
   0 BLOCKING atomic!
   0 FIRST-DONE atomic!
   -1 NEXT-SAW atomic!
   a true WS-OPCODE:TEXT s" wait" SAY
   [: BLOCKING atomic@ ;] AWAITED drop
   a true WS-OPCODE:TEXT s" next" SAY
   b WS-OPCODE:TEXT s" hi" EXCHANGE
   s" and while the other socket's handler blocks" T-LABEL
   BLOCKING atomic@ 1 T=
   FIRST-DONE atomic@ 0 T=
   RELEASED TASK:SIGNAL-SEM
   a HEAR WS-OPCODE:TEXT s" waited" GOT
   a HEAR WS-OPCODE:TEXT s" next" GOT
   s" and the message behind it only once that call returned" T-LABEL
   NEXT-SAW atomic@ 1 T=
   a FAREWELL
   b FAREWELL ;

: PUSH-CASE ( -- )
   s" a push from another task" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   sock s" pushed" WS:SEND-TEXT
   conn HEAR WS-OPCODE:TEXT s" pushed" GOT
   conn FAREWELL ;

: PUSH-ONE ( str -- str ) {: s:str :}
   0 PUSHED-TO @ s WS:SEND-BINARY
   s ;

\ That many PUSH-BYTES frames from this task to the socket; the code the first
\ rejected push threw, or 0 when all of them were queued.
: PUSHES ( WS:socket n -- n ) {: sock:WS:socket n:n :}
   sock 0 PUSHED-TO !
   n 0 ?do
      PATTERN PUSH-BYTES SPAN:TAKE SPAN:$ [: PUSH-ONE ;] catch {: code:n :} drop
      code 0 <> if code unloop exit then
   loop
   0 ;

: UNIFORM? ( str -- bool ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ s STR:DATA c@ <> if false unloop exit then
   loop
   true ;

: TALLY ( -- )
   RX$ {: r:str :}
   RX-EOF @ 0 <> r STR:LEN BLAST-BYTES <> or if 1 TORN +! exit then
   r UNIFORM? 0= if 1 TORN +! exit then
   r STR:DATA c@ PUSH-BYTE = if 1 PUSHED-N +! exit then
   r STR:DATA c@ HANDLER-BYTE = if 1 HANDLER-N +! exit then
   1 TORN +! ;

\ Each send queues its frame whole, so every frame the client reads is one of
\ the two tasks', whole, however their sends interleave.
: BOTH-CASE ( -- )
   s" two tasks sending at once" SECTION
   0 PUSHED-N ! 0 HANDLER-N ! 0 TORN !
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn true WS-OPCODE:TEXT s" blast" SAY
   BLAST-N 0 ?do sock PUSH-BUF SPAN:$ WS:SEND-BINARY loop
   BLAST-N 2 * 0 ?do conn NEXT-FRAME TALLY loop
   s" every frame of both tasks arrived whole" T-LABEL
   PUSHED-N @ BLAST-N T=
   HANDLER-N @ BLAST-N T=
   TORN @ 0 T=
   conn FAREWELL ;

: VOLLEY-FILL ( -- )
   true WS-OPCODE:PING PATTERN SPAN:$ STR:DATA 0 >str FRAME$ {: f:str :}
   BURST-PINGS 0 ?do f VOLLEY-BUF i f STR:LEN * SPAN:SKIP SPAN:COPY loop ;

: PONG-IN ( -- )
   RX-EOF @ 0 <> if exit then
   RX-OP @ OP$ s" pong" STR:= RX-LEN @ 0= and if 1 PONGS +! then ;

\ Pings that arrive many to a read are each answered: the client writes
\ BURST-PINGS of them at once and reads a pong for every one.
: BURST-CASE ( -- )
   s" a burst of pings" SECTION
   0 PONGS !
   OPENS drop {: conn:TCP4:connection :}
   VOLLEY-FILL
   conn VOLLEY-BUF SPAN:$ SEND-RAW
   BURST-PINGS 0 ?do conn NEXT-FRAME PONG-IN loop
   PONGS @ BURST-PINGS T=
   conn FAREWELL ;

\ A handle kept past its socket names nothing, even once its slot serves the
\ next socket: a send through it is rejected, a close through it is nothing
\ new, and the next socket hears only its own frames.
: HELD-CASE ( -- )
   s" a handle kept past its socket" SECTION
   OPENS {: held:TCP4:connection gone:WS:socket :}
   held FAREWELL
   gone 1000 CLOSED-WITH
   OPENS drop {: conn:TCP4:connection :}
   conn WS-OPCODE:TEXT s" mine" EXCHANGE
   gone 0 PUSHED-TO !
   s" a send through it is rejected" T-LABEL
   [: s" late" PUSH-ONE drop ;] E-WS-CLOSED TTHROWSQ
   s" and a close through it is nothing new" T-LABEL
   gone 1000 WS:CLOSE
   conn WS-OPCODE:TEXT s" only mine" EXCHANGE
   conn FAREWELL ;

\ Every byte the server sent before it ended the stream: what its kernel
\ took of the queue.
: DRAINED ( TCP4:connection -- n ) {: conn:TCP4:connection :}
   0 begin conn CLIENT-RX READ-SOME dup 0 > while + repeat drop ;

\ LOSS-LINE for a stall of SHORT-MS with that many bytes queued.
: STALL-LINE ( WS:socket n -- ) {: sock:WS:socket queued:n :}
   sock LOSS-START
   s" its peer took none of " SB-APPEND
   queued FMT:SB-U
   s"  queued bytes in " SB-APPEND
   SHORT-MS FMT:SB-U
   s"  ms" SB-APPEND
   LOSS-END ;

: STALL-LOSS ( -- )
   STALL-SHORT RESTART
   WS-TEST:STALL @ {: short:n :}
   NO-DEADLINE-MS TIME:NS-PER-MS * {: long:n :}
   long WS-TEST:STALL !
   DIAL-SMALL OPENS-OVER {: still:TCP4:connection stuck:WS:socket :}
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   stuck STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   conn WS-OPCODE:TEXT s" meanwhile" EXCHANGE
   short WS-TEST:STALL !
   WS-TEST:WAKE
   stuck LOST CLOSED-WITH
   long WS-TEST:STALL !
   STALL-PUSH PUSH-BYTES / PUSH-BYTES PUSH-HEAD + * {: pushed:n :}
   stuck pushed still DRAINED - STALL-LINE
   s" the other socket still talks and closes" T-LABEL
   conn WS-OPCODE:TEXT s" after" EXCHANGE
   conn FAREWELL
   still TCP4:CLOSE DROP-STATUS ;

\ A peer that takes no bytes loses its socket under 1006 once the config's
\ stall passes, while another still talks. That stall holds only while the
\ other is idle; the wake that shows it to WS's task queues nothing, since a
\ push accepted as the socket is lost would miss the count. The loss is one
\ warn line on stderr with the socket's handle and the bytes left queued: all
\ those pushed but what the peer read once the stream ended.
: STALL-CASE ( -- )
   s" a stalled peer" SECTION
   [: STALL-LOSS ;] LOGS ;

\ A peer that sends while it reads nothing: once the kernel leaves its
\ socket's queue unwritten, the socket's input waits, so the handler is handed
\ the text sent behind the pushes only once the client has read them all and
\ the queue is written out.
: UNREAD-CASE ( -- )
   s" a peer that sends but never reads" SECTION
   PING-LONG RESTART
   -1 QUEUED-SAW atomic!
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   sock STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   conn true WS-OPCODE:TEXT s" queued" SAY
   STALL-PUSH PUSH-BYTES / 0 ?do conn NEXT-FRAME loop
   conn HEAR WS-OPCODE:TEXT s" queued" GOT
   s" the handler had its text once the queue was written out" T-LABEL
   QUEUED-SAW atomic@ 0 T=
   conn FAREWELL ;

\ The lent LONG-BYTES filled and sent to the socket as one frame.
: LONG-FILL ( WS:socket ^u8 NUMBER:alloc-byte-len -- )
   drop LONG-BYTES SPAN:MAKE {: sock:WS:socket buf :}
   LONG-PARTS 0 ?do
      i >U8 buf i PUSH-BYTES * PUSH-BYTES SPAN:SUB SPAN:FILL
   loop
   sock buf SPAN:$ WS:SEND-BINARY ;

: LONG-OUT ( WS:socket -- )
   LONG-BYTES MEM:BYTES-ALLOC-LEN [: LONG-FILL ;] MEM:WITH-BYTES ;

\ Whether the next PUSH-BYTES the client reads are that run of a long frame.
: LONG-PART? ( TCP4:connection n -- bool ) {: conn:TCP4:connection part:n :}
   CLIENT-RX PUSH-BYTES SPAN:TAKE {: got :}
   conn got READ-N 0= if false exit then
   got 0 SPAN:U8@ part = got SPAN:$ UNIFORM? and ;

: LONG-HEAD-IN ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RX-HEAD PUSH-HEAD SPAN:TAKE {: head :}
   conn head READ-N TTRUE
   head SPAN:$ s" 827f0000000000100000" BYTES T$= ;

: LONG-IN ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn LONG-HEAD-IN
   LONG-PARTS 0 ?do conn i LONG-PART? TTRUE loop ;

\ A queue a long frame grew goes back to its first block once its peer has
\ read it all, and what is sent next arrives whole, past that block's size or
\ within it.
: LONG-CASE ( -- )
   s" a long frame's queue memory given back" SECTION
   PING-LONG RESTART
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   sock LONG-OUT
   s" the queue grew to hold the frame" T-LABEL
   sock WS-TEST:QUEUE-CAP LONG-BYTES >= TTRUE
   s" the frame arrives whole" T-LABEL
   conn LONG-IN
   s" the queue is back in its first block" T-LABEL
   sock WS-TEST:QUEUE-CAP WS-TEST:FIRST-CAP T=
   s" the frames after it arrive whole" T-LABEL
   sock BLAST-BYTES PATTERN$ WS:SEND-BINARY
   sock 10 PATTERN$ WS:SEND-BINARY
   conn NEXT-FRAME WS-OPCODE:BINARY BLAST-BYTES PATTERN$ GOT
   conn NEXT-FRAME WS-OPCODE:BINARY 10 PATTERN$ GOT
   conn FAREWELL ;

HB-TARGET-WINDOWS? 0= [if]
\ The peer reads one part of a long frame, and whichever wait on it runs then
\ passes: it is slower than every wait. WS's task has judged that wait before
\ the peer reads on, and had bytes newly acknowledged to judge it by.
: SLOW-STEP ( TCP4:connection WS:socket n -- )
   {: conn:TCP4:connection sock:WS:socket part:n :}
   sock WS-TEST:UNTAKEN {: before:n :}
   conn part LONG-PART? TTRUE
   before 0= if exit then
   [: sock WS-TEST:UNTAKEN before < bool>n ;] AWAITED drop
   [: sock WS-TEST:WAITED-ON ;] AWAITED drop
   1 sock WS-TEST:PASS WAITS-PASSED +!
   [: sock WS-TEST:PASSED 0= bool>n ;] AWAITED drop ;

: SLOW-IN ( TCP4:connection WS:socket -- )
   {: conn:TCP4:connection sock:WS:socket :}
   conn LONG-HEAD-IN
   LONG-PARTS 0 ?do conn sock i SLOW-STEP loop ;

\ A peer slower than its stall, its pong's wait and its close's reads a frame
\ past both ends' buffers whole. The ping sent once the kernel holds the frame
\ is behind it, and is answered; a close behind a second frame is answered too.
\ Every wait is a day but where a step has it pass.
: SLOW-CASE ( -- )
   s" a slow peer that reads on" T-LABEL
   4 0 ?do 0 i WAITS-PASSED ! loop
   NO-DEADLINE-MS TIME:NS-PER-MS * {: long:n :}
   PING-LONG RESTART
   long WS-TEST:PONG !
   long WS-TEST:CLOSE-WAIT !
   SLOW-SNDBUF DIAL-SIZED OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   [: sock WS-TEST:OUT 0= bool>n ;] AWAITED drop
   sock LONG-OUT
   [: sock WS-TEST:READ-HELD ;] AWAITED drop
   1 WS-TEST:PING !
   conn sock SLOW-IN
   long WS-TEST:PING !
   conn NEXT-FRAME WS-OPCODE:PING s" " GOT
   conn true WS-OPCODE:PONG s" " FRAME$ SEND-RAW
   conn true WS-OPCODE:TEXT s" after" FRAME$ SEND-RAW
   conn NEXT-FRAME WS-OPCODE:TEXT s" after" GOT
   sock LONG-OUT
   sock 1000 WS:CLOSE
   conn sock SLOW-IN
   conn NEXT-FRAME 1000 GOT-CLOSE
   conn true WS-OPCODE:CLOSE 1000 STATUS$ FRAME$ SEND-RAW
   conn NEXT-FRAME GOT-END
   conn TCP4:CLOSE DROP-STATUS
   sock 1000 CLOSED-WITH
   s" each wait passed while the peer read" T-LABEL
   WS-TEST:STALL-WAIT WAITS-PASSED @ 0 > TTRUE
   WS-TEST:PONG-WAIT WAITS-PASSED @ 0 > TTRUE
   WS-TEST:ANSWER-WAIT WAITS-PASSED @ 0 > TTRUE ;
[then]

\ Winsock tells nothing of what a peer acknowledged, so a slow one is lost.
HB-TARGET-WINDOWS? [if]
: SLOW-CASE ( -- ) ;
[then]

\ Frame n of FLOW-CASE, unlike each of the 255 before it.
: FLOW$ ( n -- str ) {: n:n :}
   PATTERN n $FF and PUSH-BYTES SPAN:SUB SPAN:$ ;

: FLOW-IN? ( TCP4:connection n -- bool ) {: conn:TCP4:connection n:n :}
   conn NEXT-FRAME
   RX-EOF @ 0= RX$ n FLOW$ STR:= and ;

\ FLOW-WAITS frames wait: one more is sent and the oldest, n, read. Whether it
\ came whole and the queue never emptied.
: FLOW-TURN ( TCP4:connection WS:socket n -- bool )
   {: conn:TCP4:connection sock:WS:socket n:n :}
   sock n FLOW-WAITS + FLOW$ WS:SEND-BINARY
   conn n FLOW-IN?
   sock WS-TEST:QUEUED 0 > and ;

\ A queue that never empties keeps a block in proportion to what waits in it,
\ however much has passed through.
: FLOW-CASE ( -- )
   s" a queue that never empties" SECTION
   PING-LONG RESTART
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   FLOW-WAITS 0 ?do sock i FLOW$ WS:SEND-BINARY loop
   s" each frame arrives whole and in order while more wait" T-LABEL
   FLOW-TURNS 0 ?do conn sock i FLOW-TURN TTRUE loop
   s" the block holds at most four times what waits" T-LABEL
   sock WS-TEST:QUEUE-CAP PUSH-BYTES PUSH-HEAD + FLOW-WAITS * 4 * <= TTRUE
   s" the frames left arrive whole and in order" T-LABEL
   FLOW-WAITS 0 ?do conn FLOW-TURNS i + FLOW-IN? TTRUE loop
   conn FAREWELL ;

\ A pong that arrives while the kernel leaves its socket's queue unwritten
\ waits unread past the pong's bound. Once the queue is written out the quiet
\ clock starts over, so the socket reads the pong and talks on. The ping is
\ made rare once it is heard, so no second one comes.
: HELD-PONG-CASE ( -- )
   s" a pong unread through a hold" SECTION
   PING-SHORT
   NO-DEADLINE-MS >MS CFG WS-CONFIG:PONG !
   NO-DEADLINE-MS >MS CFG WS-CONFIG:STALL !
   RESTART
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   conn HEAR WS-OPCODE:PING s" " GOT
   NO-DEADLINE-MS TIME:NS-PER-MS * WS-TEST:PING !
   sock STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   conn true WS-OPCODE:PONG s" " SAY
   SHORT-MS TIME:NS-PER-MS * WS-TEST:PONG !
   [: sock WS-TEST:SILENT ;] AWAITED drop
   STALL-PUSH PUSH-BYTES / 0 ?do conn NEXT-FRAME loop
   s" the socket talks on once its queue is written out" T-LABEL
   conn WS-OPCODE:TEXT s" after" EXCHANGE
   conn FAREWELL ;

: HANDLER-RESET ( -- )
   0 BLOCKING atomic!
   0 FIRST-DONE atomic!
   -1 NEXT-SAW atomic!
   0 HOLDING atomic! ;

: TEXT-OUT ( TCP4:connection str -- ) {: conn:TCP4:connection s:str :}
   conn true WS-OPCODE:TEXT s SAY ;

\ A peer that sends nothing and answers no ping is lost: it reads the ping,
\ then the end of the stream, and its handler is told `closed` 1006.
: SILENT-CASE ( -- )
   s" a peer that falls silent" SECTION
   PING-SHORT RESTART
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   sock LOST CLOSED-WITH
   sock s" its peer left a ping unanswered for " SHORT-MS BOUND-LINE
   conn HEAR WS-OPCODE:PING s" " GOT
   conn ENDS ;

HB-TARGET-WINDOWS? 0= [if]
\ The peer reads one more push, and its pong's wait passes once it has
\ acknowledged every byte sent; WS's task has judged that wait by then.
: READ-ON ( TCP4:connection WS:socket -- )
   {: conn:TCP4:connection sock:WS:socket :}
   sock s" more" WS:SEND-TEXT
   conn NEXT-FRAME WS-OPCODE:TEXT s" more" GOT
   [: sock WS-TEST:UNTAKEN 0= bool>n ;] AWAITED drop
   sock WS-TEST:PASS WS-TEST:PONG-WAIT T=
   [: sock WS-TEST:PASSED 0= bool>n ;] AWAITED drop ;

\ A peer that goes on reading pushes and answers no ping is lost: the pong's
\ wait starts over as it finds the ping acknowledged, and never for the push
\ acknowledged after it. A socket kept would be lost to the hang-up instead,
\ under another line.
: UNPONGED-CASE ( -- )
   s" a ping its peer reads past" T-LABEL
   PING-LONG
   NO-DEADLINE-MS >MS CFG WS-CONFIG:PONG !
   RESTART
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   sock s" its peer left a ping unanswered for " NO-DEADLINE-MS BOUND-LINE
   1 WS-TEST:PING !
   WS-TEST:WAKE
   conn NEXT-FRAME WS-OPCODE:PING s" " GOT
   2 0 ?do conn sock READ-ON loop
   conn TCP4:CLOSE DROP-STATUS
   sock LOST CLOSED-WITH ;
[then]

\ Winsock tells nothing of what a peer acknowledged, so no push renews a wait.
HB-TARGET-WINDOWS? [if]
: UNPONGED-CASE ( -- ) ;
[then]

\ The client closes with bytes of the server's unread, so its kernel resets
\ the connection.
: RESETS ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn AWAIT
   conn TCP4:CLOSE DROP-STATUS ;

\ A peer that resets its connection loses its socket at the server's read.
: RESET-CASE ( -- )
   s" a peer that resets" SECTION
   PING-LONG RESTART
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   sock s" unread" WS:SEND-TEXT
   conn RESETS
   sock LOST CLOSED-WITH
   sock s" its read" ECONNRESET ERRNO-LINE ;

\ A peer that closes under 1000 and resets before it is answered: the handler
\ is told 1000, and no loss is logged. Its call holds the close and the reset
\ unread, so the answer is written to a connection already reset.
: CLOSE-RESET-CASE ( -- )
   s" a peer that closes and resets" SECTION
   HANDLER-RESET
   PING-LONG RESTART
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn s" hold" TEXT-OUT
   [: HOLDING atomic@ ;] AWAITED drop
   sock s" unread" WS:SEND-TEXT
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn RESETS
   UNHELD TASK:SIGNAL-SEM
   sock 1000 CLOSED-WITH ;

\ The errno of the write logged so far: a reset leaves EPIPE or ECONNRESET.
: WRITE-ERRNO ( -- n )
   ERR-READ
   ERR$ s" errno 32: " STR:FIND-SUB
   MATCH option
      some OF drop EPIPE ENDOF
      none OF ECONNRESET ENDOF
   ;MATCH ;

\ With its handler's call out, the socket is only written: a peer that resets
\ behind a full queue loses it there, and it is logged at once, not again as
\ the call ends.
: UNWRITTEN-CASE ( -- )
   s" a peer that resets while a handler runs" SECTION
   HANDLER-RESET
   PING-LONG RESTART
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   conn s" hold" TEXT-OUT
   [: HOLDING atomic@ ;] AWAITED drop
   sock STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   conn RESETS
   [: sock WS-TEST:QUEUED 0= bool>n ;] AWAITED drop
   UNHELD TASK:SIGNAL-SEM
   sock LOST CLOSED-WITH
   sock s" its write" WRITE-ERRNO ERRNO-LINE ;

\ A poll the host rejects loses its socket: the slot is given a descriptor
\ that is not open, which the poll for the queued text then names.
: UNPOLLED-CASE ( -- )
   s" a poll the host rejects" SECTION
   PING-LONG RESTART
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   NO-FD TCP4:>CONNECTION sock WS-TEST:SWAP-LINK {: link:TCP4:connection :}
   sock s" unsent" WS:SEND-TEXT
   sock LOST CLOSED-WITH
   sock s" its poll" EBADF ERRNO-LINE
   link TCP4:CLOSE DROP-STATUS
   conn ENDS ;

\ A socket lost behind a stalled queue while its call is out is told `closed`
\ only once that call has ended, and leaves no call out. WS's one task answers
\ another socket after the loss, so a `closed` queued too soon is queued by the
\ end of that exchange.
: LOSS-CASE ( -- )
   s" a socket lost with a call out" SECTION
   HANDLER-RESET
   -1 CLOSE-SAW atomic!
   STALL-SHORT RESTART
   WS-TEST:STALL @ {: short:n :}
   NO-DEADLINE-MS TIME:NS-PER-MS * {: long:n :}
   long WS-TEST:STALL !
   DIAL-SMALL OPENS-OVER {: still:TCP4:connection stuck:WS:socket :}
   still s" hold" TEXT-OUT
   [: HOLDING atomic@ ;] AWAITED drop
   stuck STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   short WS-TEST:STALL !
   WS-TEST:WAKE
   stuck 0 WATCH !
   [: stuck WS-TEST:QUEUED 0= bool>n ;] AWAITED drop
   long WS-TEST:STALL !
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn WS-OPCODE:TEXT s" after" EXCHANGE
   s" no closed told while hold is out" T-LABEL
   WATCHED 0 T=
   CLOSE-SAW atomic@ -1 T=
   UNHELD TASK:SIGNAL-SEM
   stuck LOST CLOSED-WITH
   s" closed told once hold had ended" T-LABEL
   CLOSE-SAW atomic@ 0 T=
   s" no call out of the slot once every call ended" T-LABEL
   [: stuck WS-TEST:OUT 0= bool>n ;] AWAITED drop
   conn FAREWELL
   still TCP4:CLOSE DROP-STATUS ;

\ A peer that leaves the handler's close unanswered loses its socket under
\ 1006 once the close wait passes, however long the config's stall: the wait
\ is 5 s whatever the stall, and the case waits out a short one.
: CLOSE-WAIT-CASE ( -- )
   s" a close its peer leaves unanswered" SECTION
   PING-LONG RESTART
   s" the close wait is 5 s under a day's stall" T-LABEL
   WS-TEST:CLOSE-WAIT @ 5000 TIME:NS-PER-MS * T=
   SHORT-MS TIME:NS-PER-MS * {: short:n :}
   short WS-TEST:CLOSE-WAIT !
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   mono-ns {: began:n :}
   conn true WS-OPCODE:TEXT s" bye" SAY
   conn HEAR 4000 GOT-CLOSE
   sock LOST CLOSED-WITH
   mono-ns began - {: took:n :}
   sock s" its peer left a close unanswered for " SHORT-MS BOUND-LINE
   conn ENDS
   s" given up once the close wait passed" T-LABEL
   took short >= TTRUE ;

\ Whether the socket's closing peer has more than that many ns to answer.
: MORE-WAIT? ( WS:socket n -- bool ) {: sock:WS:socket wait:n :}
   sock WS-TEST:CLOSE-BY mono-ns - wait > ;

\ A text whose handler returns, then a ping, whose pong comes only once that
\ call has ended. Unlogged, since how many the peer sends is the scheduler's.
: CHAT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn true WS-OPCODE:TEXT s" go" FRAME$ SEND-RAW
   conn true WS-OPCODE:PING s" x" FRAME$ SEND-RAW
   conn NEXT-FRAME ;

\ A peer that goes on sending past the handler's close, never answering it,
\ loses its socket under 1006: the close wait starts over as it finds the close
\ acknowledged, and never for the pongs acknowledged after it. The wait is made
\ a day long from then on, so one given again would show.
: CHAT-CASE ( -- )
   s" a close its peer talks past" SECTION
   PING-LONG RESTART
   SHORT-MS TIME:NS-PER-MS * {: short:n :}
   short WS-TEST:CLOSE-WAIT !
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   mono-ns {: began:n :}
   conn true WS-OPCODE:TEXT s" bye" SAY
   conn HEAR 4000 GOT-CLOSE
   begin conn CHAT  RX-EOF @ sock WS-TEST:CLOSE-TAKEN or 0 <> until
   NO-DEADLINE-MS TIME:NS-PER-MS * WS-TEST:CLOSE-WAIT !
   begin RX-EOF @ 0 <> sock short MORE-WAIT? or 0= while conn CHAT repeat
   mono-ns began - {: took:n :}
   s" no message gave the peer its wait again" T-LABEL
   sock short MORE-WAIT? TFALSE
   GOT-END
   conn TCP4:CLOSE DROP-STATUS
   sock LOST CLOSED-WITH
   s" it had the whole wait" T-LABEL
   took short >= TTRUE ;

\ The close wait passes while the closing socket's read is not armed, and none
\ of it is spent. What is left is then made a day, so the peer's answer races
\ no bound.
: UNSPENT ( WS:socket -- ) {: sock:WS:socket :}
   WS-TEST:CLOSE-WAIT @ {: wait:n :}
   mono-ns wait + {: due:n :}
   [: mono-ns due >= bool>n ;] AWAITED drop
   s" none of the wait was spent" T-LABEL
   sock WS-TEST:CLOSE-LEFT wait T=
   NO-DEADLINE-MS TIME:NS-PER-MS * sock WS-TEST:CLOSE-LEFT! ;

\ A close queued behind a backlog its peer has not read waits for it: the
\ close wait passes while the peer reads nothing, and the socket stays open,
\ since that wait runs only once the close frame has been written. The peer
\ then reads the backlog and the close and answers it, and the socket ends
\ under the peer's answer.
: BACKLOG-CLOSE-CASE ( -- )
   s" a close behind a backlog its peer has not read" SECTION
   PING-LONG RESTART
   SHORT-MS TIME:NS-PER-MS * WS-TEST:CLOSE-WAIT !
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   sock STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   [: sock WS-TEST:OUT 0= bool>n ;] AWAITED drop
   [: sock WS-TEST:READ-HELD ;] AWAITED drop
   sock 1000 WS:CLOSE
   sock UNSPENT
   STALL-PUSH PUSH-BYTES / 0 ?do conn NEXT-FRAME loop
   conn HEAR 1000 GOT-CLOSE
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn ENDS
   s" the socket ended under the peer's answer" T-LABEL
   sock 1000 CLOSED-WITH ;

\ A closing peer that pings and reads no pong backs the queue up, and the wait
\ it had spent by then stays spent: once it has read every pong, its answer
\ ends the socket. The pings go unlogged, as their pongs do, and the wait is a
\ day, so the answer races no bound.
: PONGS-CLOSE-CASE ( -- )
   s" a close whose peer backs its pongs up" SECTION
   PING-LONG RESTART
   NO-DEADLINE-MS TIME:NS-PER-MS * {: wait:n :}
   wait WS-TEST:CLOSE-WAIT !
   DIAL-SMALL OPENS-OVER {: conn:TCP4:connection sock:WS:socket :}
   [: sock WS-TEST:OUT 0= bool>n ;] AWAITED drop
   sock 1000 WS:CLOSE
   conn HEAR 1000 GOT-CLOSE
   true WS-OPCODE:PING 125 PATTERN$ FRAME$ {: ping:str :}
   BACKING-PINGS 0 ?do conn ping SEND-RAW loop
   [: sock WS-TEST:READ-HELD ;] AWAITED drop
   s" the wait spent before the queue backed up stays spent" T-LABEL
   sock WS-TEST:CLOSE-LEFT wait < TTRUE
   BACKING-PINGS 0 ?do conn NEXT-FRAME loop
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn ENDS
   s" the socket ended under the peer's answer" T-LABEL
   sock 1000 CLOSED-WITH ;

\ A handler that runs longer than the close wait on a closing socket costs its
\ peer none of it: the peer answers once the call has ended, and the socket
\ ends under that answer.
: HELD-CLOSE-CASE ( -- )
   s" a close while a handler outlasts its wait" SECTION
   HANDLER-RESET
   PING-LONG RESTART
   SHORT-MS TIME:NS-PER-MS * WS-TEST:CLOSE-WAIT !
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn s" hold" TEXT-OUT
   [: HOLDING atomic@ ;] AWAITED drop
   sock 1000 WS:CLOSE
   conn HEAR 1000 GOT-CLOSE
   sock UNSPENT
   UNHELD TASK:SIGNAL-SEM
   [: sock WS-TEST:OUT 0= bool>n ;] AWAITED drop
   conn true WS-OPCODE:CLOSE 1000 STATUS$ SAY
   conn ENDS
   s" the socket ended under the peer's answer" T-LABEL
   sock 1000 CLOSED-WITH ;

\ CROWD sockets open at once: each is accepted, the first and the last
\ answer, and each handler is told `closed` once its peer has hung up, which
\ is logged once for each.
: CROWD-CASE ( -- )
   s" many sockets at once" SECTION
   OPEN-ALL
   0 CONNS @ WS-OPCODE:TEXT s" first" EXCHANGE
   CROWD 1- CONNS @ WS-OPCODE:TEXT s" last" EXCHANGE
   [: CLOSE-ALL ;] CAPTURED
   s" each hang-up logged once" T-LABEL
   ERR$ LF STR:COUNT-CHAR CROWD T= ;

\ WS:STOP sends 1001 to an open socket and tells its handler so before it
\ returns.
: STOP-CASE ( -- )
   s" a stop" SECTION
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   PATIENT {: margin:n goodbye:n :}
   WS:STOP
   margin goodbye HURRIED
   sock CLOSED-OF 1001 T=
   conn HEAR 1001 GOT-CLOSE
   conn ENDS ;

\ A stalled peer's socket, whose 1001 waits behind its queue, is given up once
\ the stop's goodbye passes, and its handler told the 1001 it was closed under
\ before STOP returns.
: STALLED-STOP-CASE ( -- )
   s" a stop with a stalled peer" SECTION
   PING-LONG WS:START
   DIAL-SMALL OPENS-OVER {: still:TCP4:connection stuck:WS:socket :}
   stuck STALL-PUSH PUSH-BYTES / PUSHES 0 T=
   UNHURRIED {: margin:n :}
   mono-ns {: began:n :}
   WS:STOP
   mono-ns began - {: took:n :}
   margin WS-TEST:STOP-MARGIN !
   s" the stalled peer's handler told 1001 before the stop returned" T-LABEL
   stuck CLOSED-OF 1001 T=
   s" given up once the goodbye passed" T-LABEL
   took WS-TEST:GOODBYE @ TIME:NS-PER-MS * >= TTRUE
   still TCP4:CLOSE DROP-STATUS ;

: SEND-STALE ( -- )
   0 HELD @ s" stale" WS:SEND-TEXT ;

: CLOSE-STALE ( -- )
   0 HELD @ 1000 WS:CLOSE ;

\ Once WS has stopped, a send through a socket kept from before the stop is
\ E-WS-CLOSED, a close through it leaves it as it is, and neither writes to a
\ descriptor the stop gave back, the wake pipe's among them, now another
\ file's.
: STALE-CASE ( -- )
   s" a send and a close after the stop" T-LABEL
   STRAY$ s" " FS:WRITE-ALL
   STRAYS 0 ?do STRAY$ FS:OPEN-APPEND-FD i STRAY-FD ! loop
   [: SEND-STALE ;] E-WS-CLOSED TTHROWSQ
   [: CLOSE-STALE ;] catch 0 T=
   STRAY$ FS:FILE-SIZE 0 T=
   STRAYS 0 ?do i STRAY-FD @ OS-FILE:CLOSE loop
   STRAY$ FS:REMOVE-FILE ;

\ With one idle socket open, WS:STOP returns once WS's task has given
\ everything back, the socket's handler told 1001.
: IDLE-STOP-CASE ( -- )
   s" a stop of an idle socket" T-LABEL
   PING-LONG WS:START
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   PATIENT {: margin:n goodbye:n :}
   WS:STOP
   margin goodbye HURRIED
   sock CLOSED-OF 1001 T=
   conn TCP4:CLOSE DROP-STATUS ;

: TASK-CODE ( -- n )
   STOP-TASK TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH ;

\ A stop leaves a socket that is already closing its own status: its peer
\ reads the 4000 the handler sent, never a 1001, and the answer it sends once
\ the stop has reached WS's task (an open socket's 1001 shows that) still
\ reaches the handler. WS:STOP runs on its own task while this one answers.
: CLOSING-STOP-CASE ( -- )
   s" a stop while a socket closes" SECTION
   PING-LONG WS:START
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   OPENS drop {: other:TCP4:connection :}
   conn true WS-OPCODE:TEXT s" bye" SAY
   conn HEAR 4000 GOT-CLOSE
   PATIENT {: margin:n goodbye:n :}
   [: WS:STOP 0 TASK:RETURN ;] STOP-TASK TASK:ACTIVATE
   other HEAR 1001 GOT-CLOSE
   conn true WS-OPCODE:CLOSE 4000 STATUS$ SAY
   conn ENDS
   other ENDS
   TASK-CODE 0 T=
   margin goodbye HURRIED
   s" the closing socket took its peer's answer" T-LABEL
   sock CLOSED-OF 4000 T= ;

\ WS started with one socket open and a handshake on /stall that holds a
\ slot: the open socket's connection, then the handshake's.
: HOLD-SLOT ( -- TCP4:connection TCP4:connection )
   PING-LONG WS:START
   OPENS drop {: first:TCP4:connection :}
   0 STALLING !
   0 REJECTED-WITH !
   s" GET" s" /stall" REQ-START GOOD-LINES S\" \r\n" REQ+
   DIAL {: conn:TCP4:connection :}
   conn REQ$ SEND-RAW
   [: STALLING @ ;] AWAITED drop
   first conn ;

\ A handshake that holds a slot until WS's task has left is answered 503 by
\ the stop, which waits for it, so it never joins the next run.
: STRAGGLER-CASE ( -- )
   s" a stop while a handshake holds its slot" T-LABEL
   HOLD-SLOT {: first:TCP4:connection conn:TCP4:connection :}
   WS:STOP
   DEFAULT-CFG WS:START
   AWAIT-ROUTE
   REJECTED-WITH @ 503 T=
   conn READ-HEAD
   HEAD$ s" HTTP/1.1 503 " STR:STARTS-WITH? TTRUE
   conn TCP4:CLOSE DROP-STATUS
   first TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U !
   WS:STOP ;

: STOP-ENDED ( -- n )
   STOP-TASK TASK:DONE? if 1 else 0 then ;

\ A second WS:STOP while the first waits for a handshake that holds its slot
\ is E-WS-STATE, and the first returns once that handshake is rejected. The
\ handshake waits for WS's task to leave, which only the stop's deadline ends.
: STOP-TWICE-CASE ( -- )
   s" a second stop while one runs" SECTION
   HOLD-SLOT {: first:TCP4:connection conn:TCP4:connection :}
   [: WS:STOP 0 TASK:RETURN ;] STOP-TASK TASK:ACTIVATE
   [: WS-TEST:STOP-BEGUN ;] AWAITED drop
   [: WS:STOP ;] E-WS-STATE TTHROWSQ
   AWAIT-ROUTE
   REJECTED-WITH @ 503 T=
   [: STOP-ENDED ;] AWAITED drop
   TASK-CODE 0 T=
   conn TCP4:CLOSE DROP-STATUS
   first TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U ! ;

: GATED-START ( -- )
   1 GATE-READY atomic!
   begin GATE-OPEN atomic@ 0 <> until
   [: CFG WS:START ;] catch TASK:RETURN ;

: START-RACE-CASE ( -- )
   s" two starts at once" T-LABEL
   0 GATE-READY atomic!
   0 GATE-OPEN atomic!
   DEFAULT-CFG drop
   [: GATED-START ;] STOP-TASK TASK:ACTIVATE
   [: GATE-READY atomic@ ;] AWAITED drop
   1 GATE-OPEN atomic!
   [: CFG WS:START ;] catch {: here:n :}
   [: STOP-ENDED ;] AWAITED drop
   TASK-CODE {: there:n :}
   here there max 0 T=
   here there min E-WS-STATE T=
   [: WS:STOP ;] catch 0 T= ;

\ A handler's WS:STOP, on its socket's task, waits out its bound for its own
\ call and returns: the stream ends once that call has returned and retired
\ its slot, so a new run starts and stops.
: HANDLER-STOP-CASE ( -- )
   s" a stop from a handler" SECTION
   -1 HANDLER-STOP atomic!
   PING-LONG WS:START
   OPENS drop {: conn:TCP4:connection :}
   mono-ns {: began:n :}
   conn true WS-OPCODE:TEXT s" stop" SAY
   conn ENDS-PAST-AWAY
   s" a handler's stop waited out its deadline" T-LABEL
   began PAST-DEADLINE? TTRUE
   s" a handler's stop returns" T-LABEL
   HANDLER-STOP atomic@ 0 T=
   [: DEFAULT-CFG WS:START ;] catch 0 T=
   [: WS:STOP ;] catch 0 T= ;

\ A stop while a handler call blocks returns at its deadline with that call
\ still out. A start is E-WS-STATE until that call returns, whose end closes
\ the socket and retires its slot, the handler untold; a start then succeeds.
: BLOCKED-STOP-CASE ( -- )
   s" a stop while a handler call blocks" SECTION
   0 HOLDING atomic!
   PING-LONG WS:START
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn true WS-OPCODE:TEXT s" hold" SAY
   [: HOLDING atomic@ ;] AWAITED drop
   mono-ns {: began:n :}
   WS:STOP
   s" a stop past a blocked call waited out its deadline" T-LABEL
   began PAST-DEADLINE? TTRUE
   s" a start while that call is out" T-LABEL
   [: DEFAULT-CFG WS:START ;] E-WS-STATE TTHROWSQ
   s" a handshake after that start answered 503" T-LABEL
   0 REJECTED-WITH !
   s" GET" s" /ws" REQ-START GOOD-LINES S\" \r\n" REQ+
   REQ-SEND {: asked:TCP4:connection :}
   AWAIT-ROUTE
   REJECTED-WITH @ 503 T=
   HEAD$ s" HTTP/1.1 503 " STR:STARTS-WITH? TTRUE
   asked TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U !
   UNHELD TASK:SIGNAL-SEM
   conn ENDS-PAST-AWAY
   s" a start once that call has retired its slot" T-LABEL
   sock CLOSED-OF 0 T=
   [: DEFAULT-CFG WS:START ;] catch 0 T=
   [: WS:STOP ;] catch 0 T= ;

\ A stop while a handler call runs briefly: the stop closes the socket under
\ 1001, which ends the call, and the handler is told `closed`, under that
\ 1001, after the call has returned. WS:STOP runs on its own task while this
\ one reads.
: BRIEF-STOP-CASE ( -- )
   s" a stop while a handler call runs briefly" SECTION
   0 PROBING atomic!
   0 PROBE-END atomic!
   PING-LONG WS:START
   OPENS {: conn:TCP4:connection sock:WS:socket :}
   conn true WS-OPCODE:TEXT s" brief" SAY
   [: PROBING atomic@ ;] AWAITED drop
   PATIENT {: margin:n goodbye:n :}
   [: WS:STOP 0 TASK:RETURN ;] STOP-TASK TASK:ACTIVATE
   conn HEAR-PAST-PROBES 1001 GOT-CLOSE
   conn ENDS
   [: STOP-ENDED ;] AWAITED drop
   TASK-CODE 0 T=
   margin goodbye HURRIED
   s" the call returned once the stop closed its socket" T-LABEL
   PROBE-END atomic@ E-WS-CLOSED T=
   s" the handler told `closed` after its call" T-LABEL
   sock CLOSED-OF 1001 T= ;

\ WS's task ending under an idle socket retires the socket's slot and wakes
\ its task, which ends at once, its handler untold, while the server serves
\ on. A stop then finds WS's task gone.
: TASK-END-CASE ( -- )
   s" WS's task ended under an idle socket" SECTION
   0 TASKS-ENDED atomic!
   CLOSED-N atomic@ {: told:n :}
   PING-LONG WS:START
   s" /counted" UPGRADE OPENED drop {: conn:TCP4:connection :}
   WS-TEST:HALT-TASK
   conn ENDS
   s" the idle socket's task ended, its handler untold" T-LABEL
   [: TASKS-ENDED atomic@ ;] AWAITED 1 T=
   CLOSED-N atomic@ told T=
   WS:STOP ;

\ A stop's deadline drops an `opened` still queued behind its route. The client
\ reads its 101 first, since the deadline's kill could leave that unwritten.
: DROPPED-CALL-CASE ( -- )
   s" a stop that drops a queued call" SECTION
   0 TASKS-ENDED atomic!
   0 CALL-N atomic!
   0 LATE-READY atomic!
   PING-LONG WS:START
   s" /late" UPGRADE {: conn:TCP4:connection :}
   [: LATE-READY atomic@ ;] AWAITED drop
   mono-ns {: began:n :}
   WS:STOP
   s" the stop waited out its deadline" T-LABEL
   began PAST-DEADLINE? TTRUE
   s" the queued call dropped and its slot retired" T-LABEL
   0 HELD @ WS-TEST:CURRENT 0 T=
   LATE-GO TASK:SIGNAL-SEM
   AWAIT-ROUTE
   conn ENDS-PAST-AWAY
   s" the socket's task ended, its call never run" T-LABEL
   [: TASKS-ENDED atomic@ ;] AWAITED 1 T=
   CALL-N atomic@ 0 T= ;

\ The server's stop while WS runs ends an open socket's task at the stop,
\ unkilled; it loses the socket, its handler untold, and WS's task retires
\ its slot: WS:STOP then has no socket to wait for and sends no 1001. The
\ server starts again after it.
: HTTP-STOP-CASE ( -- )
   s" the server's stop under an open socket" SECTION
   0 TASKS-ENDED atomic!
   CLOSED-N atomic@ {: told:n :}
   PING-LONG WS:START
   s" /counted" UPGRADE OPENED {: conn:TCP4:connection sock:WS:socket :}
   HTTP:STOP
   s" the socket's task ended at the stop, unkilled" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   s" WS:STOP had no socket to wait for" T-LABEL
   [: sock WS-TEST:CURRENT 0= bool>n ;] AWAITED drop
   sock s" its connection's task ended" LOSS-LINE
   UNHURRIED {: margin:n :}
   WS:STOP
   margin WS-TEST:STOP-MARGIN !
   conn ENDS
   s" the socket's task ended, its handler untold" T-LABEL
   TASKS-ENDED atomic@ 1 T=
   CLOSED-N atomic@ told T=
   SERVER-CONFIG HTTP:START ;

\ A handshake before WS's first start is E-WS-STATE in its route.
: UNSTARTED-CASE ( -- )
   s" a handshake before WS starts" T-LABEL
   s" GET" s" /ws" REQ-START GOOD-LINES S\" \r\n" REQ+
   REQ-SEND {: conn:TCP4:connection :}
   [: AWAIT-ROUTE ;] E-WS-STATE TTHROWSQ
   conn TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U ! ;

\ A handshake once WS:STOP has returned, while the server still serves, is
\ answered 503 and its route told `rejected`.
: STOPPED-CASE ( -- )
   s" a handshake once WS has stopped" T-LABEL
   0 REJECTED-WITH !
   s" GET" s" /ws" REQ-START GOOD-LINES S\" \r\n" REQ+
   REQ-SEND {: conn:TCP4:connection :}
   AWAIT-ROUTE
   REJECTED-WITH @ 503 T=
   HEAD$ s" HTTP/1.1 503 " STR:STARTS-WITH? TTRUE
   conn TCP4:CLOSE DROP-STATUS
   0 STREAM-AT ! 0 STREAM-U ! ;

\ The server's kill of a route paused after its accept gives the slot up, so
\ WS:STOP has no socket to wait for.
: KILLED-ROUTE-CASE ( -- )
   s" the server's kill of a route that accepted" SECTION
   0 PAUSED-READY atomic!
   PING-LONG WS:START
   s" GET" s" /paused" REQ-START GOOD-LINES S\" \r\n" REQ+
   DIAL {: conn:TCP4:connection :}
   conn REQ$ SEND-RAW
   [: PAUSED-READY atomic@ ;] AWAITED drop
   WS-TEST:STOP-GRACE @ {: grace:n :}
   0 WS-TEST:STOP-GRACE !
   HTTP:STOP
   grace WS-TEST:STOP-GRACE !
   s" the paused route killed past the stop's bound" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   s" WS:STOP had no socket to wait for" T-LABEL
   [: 0 HELD @ WS-TEST:CURRENT 0= bool>n ;] AWAITED drop
   UNHURRIED {: margin:n :}
   WS:STOP
   margin WS-TEST:STOP-MARGIN !
   conn TCP4:CLOSE DROP-STATUS
   SERVER-CONFIG HTTP:START ;


: WANT$ ( -- str )
   WANT-BUF WANT-U @ SPAN:TAKE SPAN:$ ;

: W ( str -- ) {: s:str :}
   s WANT-BUF WANT-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN WANT-U +!
   LF WANT-BUF WANT-U @ SPAN:U8!
   1 WANT-U +! ;

: W-FAREWELL ( -- )
   s" > close 2 03e8" W
   s" < close 2 03e8" W
   s" < end of stream" W ;

: W-FAILED ( str -- )
   W
   s" < end of stream" W ;

: WANT-TRANSCRIPT ( -- )
   0 WANT-U !
   s" == many sockets at once" W
   s" > text 5 6669727374" W
   s" < text 5 6669727374" W
   s" > text 4 6c617374" W
   s" < text 4 6c617374" W
   s" == handshake" W
   s" HTTP/1.1 101 Switching Protocols" W
   s" Upgrade: websocket" W
   s" Connection: Upgrade" W
   s" Request-Id: <id>" W
   s" Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" W
   s" " W
   s" < end of stream" W
   s" == rejected handshakes" W
   s" no Upgrade: HTTP/1.1 400 Bad Request" W
   s" Upgrade to h2c: HTTP/1.1 400 Bad Request" W
   s" Connection without Upgrade: HTTP/1.1 400 Bad Request" W
   s" no key: HTTP/1.1 400 Bad Request" W
   s" a key of 23 characters: HTTP/1.1 400 Bad Request" W
   s" a key of 18 bytes: HTTP/1.1 400 Bad Request" W
   s" a key outside base64: HTTP/1.1 400 Bad Request" W
   s" two keys: HTTP/1.1 400 Bad Request" W
   s" POST: HTTP/1.1 400 Bad Request" W
   s" HTTP/1.0: HTTP/1.1 400 Bad Request" W
   s" no Host: HTTP/1.1 400 Bad Request" W
   s" no version: HTTP/1.1 426 Upgrade Required" W
   s" version 12: HTTP/1.1 426 Upgrade Required" W
   s" == a handshake in another spelling" W
   s" > text 2 6f6b" W
   s" < text 2 6f6b" W
   W-FAREWELL
   s" == text and binary reach the handler" W
   s" > text 5 68656c6c6f" W
   s" < text 5 68656c6c6f" W
   s" > text 0" W
   s" < text 0" W
   s" > text 10 68c3a96c6c6f20e282ac" W
   s" < text 10 68c3a96c6c6f20e282ac" W
   s" > binary 5 0726456483" W
   s" < binary 5 0726456483" W
   W-FAREWELL
   s" == text the server may not send" W
   s" > text 7 62616474657874" W
   s" > text 2 6f6b" W
   s" < text 2 6f6b" W
   W-FAREWELL
   s" == echo binary in each length form" W
   s" > binary 125 sum 16101" W
   s" < binary 125 sum 16101" W
   s" > binary 126 sum 16143" W
   s" < binary 126 sum 16143" W
   s" > binary 65535 sum 8355608" W
   s" < binary 65535 sum 8355608" W
   s" > binary 65536 sum 8355840" W
   s" < binary 65536 sum 8355840" W
   s" > binary 70000 sum 8925000" W
   s" < binary 70000 sum 8925000" W
   W-FAREWELL
   s" == fragments" W
   s" > text+ 3 48656c" W
   s" > continuation+ 3 6c6f2c" W
   s" > continuation 6 20776f726c64" W
   s" < text 12 48656c6c6f2c20776f726c64" W
   s" > binary+ 2 0102" W
   s" > ping 1 21" W
   s" < pong 1 21" W
   s" > continuation 2 0304" W
   s" < binary 4 01020304" W
   s" > text+ 1 c3" W
   s" > continuation 1 a9" W
   s" < text 2 c3a9" W
   s" > text+ 2 6869" W
   s" > continuation 0" W
   s" < text 2 6869" W
   W-FAREWELL
   s" == ping and pong" W
   s" > ping 2 6862" W
   s" < pong 2 6862" W
   s" > ping 0" W
   s" < pong 0" W
   s" > ping 125 sum 16101" W
   s" < pong 125 sum 16101" W
   s" > pong 1 78" W
   s" > text 2 6f6b" W
   s" < text 2 6f6b" W
   W-FAREWELL
   s" == a frame behind the handshake" W
   s" > text 5 6561726c79" W
   s" < text 5 6561726c79" W
   W-FAREWELL
   s" > text 13 6561726c79207061796c6f6164" W
   s" < text 13 6561726c79207061796c6f6164" W
   W-FAREWELL
   s" > text 12 6561726c7920686561646572" W
   s" < text 12 6561726c7920686561646572" W
   W-FAREWELL
   s" == opened comes first, with the route's value" W
   s" > text 5 6669727374" W
   s" < text 5 6669727374" W
   W-FAREWELL
   s" handler opened 7" W
   s" handler text 7" W
   s" handler closed 7" W
   s" == each socket's calls on a task of its own" W
   s" > text 3 6f6e65" W
   s" < text 3 6f6e65" W
   s" > text 3 74776f" W
   s" < text 3 74776f" W
   W-FAREWELL
   W-FAREWELL
   s" == an unmasked frame" W
   s" > raw 810548656c6c6f" W
   s" < close 2 03ea" W-FAILED
   s" == a control frame past 125 bytes" W
   s" > raw 89fe" W
   s" < close 2 03ea" W-FAILED
   s" == a reserved bit" W
   s" > raw c180" W
   s" < close 2 03ea" W-FAILED
   s" == a reserved opcode" W
   s" > raw 8380" W
   s" < close 2 03ea" W-FAILED
   s" == a length in a longer form than it needs" W
   s" > raw 82fe007d" W
   s" < close 2 03ea" W-FAILED
   s" == a message one byte past the bound" W
   s" > raw 82ff0000000000100001" W
   s" < close 2 03f1" W-FAILED
   s" == a continuation of nothing" W
   s" > raw 808037fa213d" W
   s" < close 2 03ea" W-FAILED
   s" == a new message inside another" W
   s" > text+ 1 61" W
   s" > text 1 62" W
   s" < close 2 03ea" W-FAILED
   s" == text that is not UTF-8" W
   s" > text 2 c328" W
   s" < close 2 03ef" W-FAILED
   s" == fragments that are not UTF-8 together" W
   s" > text+ 1 c3" W
   s" > continuation 1 28" W
   s" < close 2 03ef" W-FAILED
   s" == fragments one byte past the bound" W
   s" > binary+ 70000 sum 8925000" W
   s" > raw 80ff00000000000eee9137fa213d" W
   s" < close 2 03f1" W-FAILED
   s" == a message of exactly the bound" W
   s" > raw 82ff000000000010000037fa213d" W
   s" < end of stream" W
   s" == fragments of exactly the bound" W
   s" > binary+ 70000 sum 8925000" W
   s" > raw 80ff00000000000eee9037fa213d" W
   s" < end of stream" W
   s" == close statuses a frame may carry" W
   s" > close 2 03e8" W
   s" < close 2 03e8" W-FAILED
   s" > close 2 03eb" W
   s" < close 2 03eb" W-FAILED
   s" > close 2 03ef" W
   s" < close 2 03ef" W-FAILED
   s" > close 2 03f6" W
   s" < close 2 03f6" W-FAILED
   s" > close 2 0bb8" W
   s" < close 2 0bb8" W-FAILED
   s" > close 2 1387" W
   s" < close 2 1387" W-FAILED
   s" == close statuses no frame may carry" W
   s" > close 2 03e7" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 03ec" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 03ed" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 03ee" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 03f7" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 0bb7" W
   s" < close 2 03ea" W-FAILED
   s" > close 2 1388" W
   s" < close 2 03ea" W-FAILED
   s" == a close with no status" W
   s" > close 0" W
   s" < close 0" W-FAILED
   s" == a close with a reason" W
   s" > close 5 03e9627965" W
   s" < close 2 03e9" W-FAILED
   s" == a close with half a status" W
   s" > close 1 03" W
   s" < close 2 03ea" W-FAILED
   s" == a close whose reason is not UTF-8" W
   s" > close 4 03e8c328" W
   s" < close 2 03ef" W-FAILED
   s" == the server closes first" W
   s" > text 2 676f" W
   s" < close 2 03e8" W
   s" > ping 1 78" W
   s" < pong 1 78" W
   s" > close 2 03e8" W
   s" < end of stream" W
   s" == one request accepted twice" W
   s" > text 10 7374696c6c2068657265" W
   s" < text 10 7374696c6c2068657265" W
   W-FAREWELL
   s" == a throwing handler" W
   s" > text 5 7468726f77" W
   s" < close 2 03f3" W-FAILED
   s" == a handler that blocks" W
   s" > text 4 77616974" W
   s" > text 4 6e657874" W
   s" > text 2 6869" W
   s" < text 2 6869" W
   s" < text 6 776169746564" W
   s" < text 4 6e657874" W
   W-FAREWELL
   W-FAREWELL
   s" == a push from another task" W
   s" < text 6 707573686564" W
   W-FAREWELL
   s" == two tasks sending at once" W
   s" > text 5 626c617374" W
   W-FAREWELL
   s" == a burst of pings" W
   W-FAREWELL
   s" == a handle kept past its socket" W
   W-FAREWELL
   s" > text 4 6d696e65" W
   s" < text 4 6d696e65" W
   s" > text 9 6f6e6c79206d696e65" W
   s" < text 9 6f6e6c79206d696e65" W
   W-FAREWELL
   s" == a stalled peer" W
   s" > text 9 6d65616e7768696c65" W
   s" < text 9 6d65616e7768696c65" W
   s" > text 5 6166746572" W
   s" < text 5 6166746572" W
   W-FAREWELL
   s" == a peer that sends but never reads" W
   s" > text 6 717565756564" W
   s" < text 6 717565756564" W
   W-FAREWELL
   s" == a long frame's queue memory given back" W
   W-FAREWELL
   s" == a queue that never empties" W
   W-FAREWELL
   s" == a pong unread through a hold" W
   s" < ping 0" W
   s" > pong 0" W
   s" > text 5 6166746572" W
   s" < text 5 6166746572" W
   W-FAREWELL
   s" == a peer that falls silent" W
   s" < ping 0" W
   s" < end of stream" W
   s" == a peer that resets" W
   s" == a peer that closes and resets" W
   s" > text 4 686f6c64" W
   s" > close 2 03e8" W
   s" == a peer that resets while a handler runs" W
   s" > text 4 686f6c64" W
   s" == a poll the host rejects" W
   s" < end of stream" W
   s" == a socket lost with a call out" W
   s" > text 4 686f6c64" W
   s" > text 5 6166746572" W
   s" < text 5 6166746572" W
   W-FAREWELL
   s" == a close its peer leaves unanswered" W
   s" > text 3 627965" W
   s" < close 2 0fa0" W
   s" < end of stream" W
   s" == a close its peer talks past" W
   s" > text 3 627965" W
   s" < close 2 0fa0" W
   s" == a close behind a backlog its peer has not read" W
   s" < close 2 03e8" W
   s" > close 2 03e8" W
   s" < end of stream" W
   s" == a close whose peer backs its pongs up" W
   s" < close 2 03e8" W
   s" > close 2 03e8" W
   s" < end of stream" W
   s" == a close while a handler outlasts its wait" W
   s" > text 4 686f6c64" W
   s" < close 2 03e8" W
   s" > close 2 03e8" W
   s" < end of stream" W
   s" == a stop" W
   s" < close 2 03e9" W-FAILED
   s" == a stop with a stalled peer" W
   s" == a stop while a socket closes" W
   s" > text 3 627965" W
   s" < close 2 0fa0" W
   s" < close 2 03e9" W
   s" > close 2 0fa0" W
   s" < end of stream" W
   s" < end of stream" W
   s" == a second stop while one runs" W
   s" == a stop from a handler" W
   s" > text 4 73746f70" W
   s" < end of stream" W
   s" == a stop while a handler call blocks" W
   s" > text 4 686f6c64" W
   s" < end of stream" W
   s" == a stop while a handler call runs briefly" W
   s" > text 5 6272696566" W
   s" < close 2 03e9" W
   s" < end of stream" W
   s" == WS's task ended under an idle socket" W
   s" < end of stream" W
   s" == a stop that drops a queued call" W
   s" < end of stream" W
   s" == the server's stop under an open socket" W
   s" < end of stream" W
   s" == the server's kill of a route that accepted" W ;

\ The transcript this run captured, compared whole with the one this file
\ expects.
: TRANSCRIPT-CASE ( -- )
   s" the transcript" T-LABEL
   WANT-TRANSCRIPT
   SCRIPT$ WANT$ T$= ;


\ Each run's own files, so runs in one tree share none.
: PATHS-MAKE ( -- )
   s" ws-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stray.txt" STRAY-BUF FS:JOIN-PATH STRAY-U !
   dir s" stderr.txt" ERR-PATH-BUF FS:JOIN-PATH ERR-PATH-U ! ;

: FILL-BUFFERS ( -- )
   BUF-CAP 0 ?do i 31 * 7 + >U8 PATTERN i SPAN:U8! loop
   PUSH-BYTE PUSH-BUF SPAN:FILL
   HANDLER-BYTE HANDLER-BUF SPAN:FILL
   $C3 NOT-UTF8 0 SPAN:U8!
   $28 NOT-UTF8 1 SPAN:U8! ;

: CASES ( -- )
   CROWD-CASE
   HANDSHAKE-CASE REJECTION-CASES TOLERANT-CASE
   ECHO-CASE BAD-TEXT-CASE LENGTH-CASES FRAGMENT-CASES PING-CASES EARLY-CASE
   FIRST-CALL-CASE TASK-CASE
   HEADER-FAULTS MESSAGE-FAULTS BOUND-CASES
   CLOSE-STATUS-CASES [: CLOSE-CASES ;] LOGS [: SERVER-CLOSE-CASE ;] LOGS
   TWICE-CASE THROW-CASE
   BLOCK-CASE PUSH-CASE BOTH-CASE BURST-CASE HELD-CASE STALL-CASE
   UNREAD-CASE LONG-CASE [: SLOW-CASE ;] LOGS FLOW-CASE HELD-PONG-CASE
   [: SILENT-CASE ;] LOGS [: RESET-CASE ;] LOGS
   [: CLOSE-RESET-CASE ;] LOGS [: UNWRITTEN-CASE ;] LOGS
   [: UNPONGED-CASE ;] LOGS [: UNPOLLED-CASE ;] LOGS
   LOSS-CASE [: CLOSE-WAIT-CASE ;] LOGS CHAT-CASE BACKLOG-CLOSE-CASE
   PONGS-CLOSE-CASE HELD-CLOSE-CASE ;

public

\ WS stops before the server, and the server's stop kills no task: every
\ socket's task has ended.
: RUN ( -- )
   T-RESET
   0 SCRIPT-U !
   0 CLOSED-N !
   CLOSED-LOCK TASK:FACILITY-INIT
   FILL-BUFFERS
   PATHS-MAKE
   0 ACCEPTED TASK:SEMAPHORE-INIT
   0 UNHELD TASK:SEMAPHORE-INIT
   0 RELEASED TASK:SEMAPHORE-INIT
   0 LATE-GO TASK:SEMAPHORE-INIT
   INSTALL-ROUTES
   SERVER-CONFIG HTTP:START
   UNSTARTED-CASE
   PING-LONG WS:START
   CASES
   PING-LONG RESTART
   [: STOP-CASE ;] LOGS STALE-CASE [: STALLED-STOP-CASE ;] LOGS
   IDLE-STOP-CASE [: CLOSING-STOP-CASE ;] LOGS
   STRAGGLER-CASE STOP-TWICE-CASE START-RACE-CASE HANDLER-STOP-CASE
   BLOCKED-STOP-CASE BRIEF-STOP-CASE
   TASK-END-CASE DROPPED-CALL-CASE [: HTTP-STOP-CASE ;] LOGS KILLED-ROUTE-CASE
   STOPPED-CASE
   HTTP:STOP
   s" every handler returned" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   ACCEPTED TASK:SEMAPHORE-DESTROY
   UNHELD TASK:SEMAPHORE-DESTROY
   RELEASED TASK:SEMAPHORE-DESTROY
   LATE-GO TASK:SEMAPHORE-DESTROY
   TRANSCRIPT-CASE ;

;package

WS-TEST:RUN
T-REPORT
