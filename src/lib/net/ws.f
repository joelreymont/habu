\ ws.f - RFC 6455 WebSocket connections on the HTTP/1.1 server.
\ ACCEPT takes a route handler's connection (HTTP:TAKE-OVER) for WS's one task,
\ the only reader and writer of every socket, which waits on one AIO group: a
\ readiness poll per socket and one on a wake pipe, none with a deadline, and
\ one timer, due when the first socket is to give up, be pinged or be lost.
\ Every handler call runs on the connection's task once its route handler has
\ returned, and carries the value ACCEPT was given. A socket has one call out
\ at a time, in order: `opened` first, so whatever the handler does there
\ precedes every message, and `closed` last. A peer gone without a word is
\ found by ping (config). STOP waits for handler calls at most GOODBYE-MS and
\ STOP-MARGIN-MS: a call it leaves running retires the slot as it ends, and
\ START is E-WS-STATE until then.
\ STORAGE CLASS. PROCESS-WIDE: the slots, a POOL of one entry per socket;
\ the handshake's scratch is TASK-LOCAL.

require src/lib/error.f
require src/lib/string.f
require src/lib/log.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/fs.f
require src/lib/span.f
require src/lib/task.f
require src/lib/adt/nullable.f
require src/lib/pool.f
require src/lib/aio.f
require src/lib/utf8-scalar.f
require src/lib/base64.f
require src/lib/crypto/sha1.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/ws-frame.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/time.f

package WS
public

\ One accepted connection: its slot's handle, so a handle kept past its socket
\ names no later one.
NEWTYPE socket

\ What a handler is handed, with the socket and the value ACCEPT was given:
\ first, once, that the socket has opened; then each whole text or binary
\ message as one str, its bytes BORROWED until the handler returns; and
\ last, once, that the socket has closed, unless a STOP passes its bound
\ first (STOP), with its status: the close frame's, 1005 when it carried
\ none, 1006 when the stream ended without one (section 7.1.5). Once the
\ connection's task ends, as HTTP:STOP ends it, the socket is lost and its
\ handler told nothing more. Each socket lost while open, or while this end's
\ close awaits the peer's, is one LOG warning, tag ws, `socket <handle> lost:
\ <cause>`. One already closed, by its peer's close, by a fault or by STOP,
\ writes none, though it reports 1006 when its last frames could not be
\ written, and neither does one a STOP gives up on, nor one still open when
\ WS's task fails, which is one line for them all.
\ A handler runs on the task of the connection that ACCEPTed the socket and
\ may block: each of the socket's calls waits for the one before. Its throw is
\ one LOG line, tag ws, `socket <handle> failed, throw <code> <name>: <text>`,
\ name and text when the code is declared, and a throw on `opened` or a
\ message also closes the socket under 1011. A peer that breaks the protocol
\ fails the connection: 1002 for a frame the codec rejects or one out of
\ order, 1007 for text that is not UTF-8, 1009 for a message past MESSAGE-MAX.
\ A ping is answered with a pong even once this end has sent its close.
ENUM message
   VARIANT opened ;VARIANT
   VARIANT text FIELD chars str ;VARIANT
   VARIANT binary FIELD bytes str ;VARIANT
   VARIANT closed FIELD status n ;VARIANT
;ENUM

\ What ACCEPT answers: the socket of a handshake that passed, or the HTTP
\ status, 400, 426 or 503, a rejected one is answered with once the handler
\ returns.
ENUM accepted
   VARIANT open FIELD sock socket ;VARIANT
   VARIANT rejected FIELD status n ;VARIANT
;ENUM

$100000 constant MESSAGE-MAX

\ How a WS run is bounded; WS:START reads it once. A socket maps REGION-BYTES,
\ its queue's first TX-CAP among them, and an input of at least RX-CAP, takes
\ a heap block in proportion to what waits while its queue holds more, and
\ costs one AIO record, its poll, beside the task's two, the wake's and the
\ timer's, and one descriptor, beside the run's four, its waker's pipe and
\ its task's queue's two.
\ An open socket from which no byte has arrived for ping ms is pinged, and
\ lost under 1006 once pong ms more pass with none, counted from when the
\ ping left the queue for the kernel. The count runs only while its read is
\ armed: bytes sent while the socket's call is out are not read until it
\ ends, nor bytes sent while the kernel has no room for the socket's queue
\ until the queue is written, so TCP holds the peer back and that time says
\ nothing of it. Bytes written say nothing of it either, since this end's
\ kernel takes them for a vanished peer too.
\ stall is how many ms a peer may take no byte of a waiting queue before its
\ socket closes under 1006. A peer that leaves this end's close unanswered
\ for 5 s, whatever the stall, loses its socket under 1006 too. Those 5 s run
\ from the close, counting only while the read is armed, whatever the peer
\ sends meanwhile; while bytes are queued, the stall bounds the peer instead.
\ The kernel may hold megabytes a slow peer is still reading, so each of these
\ three waits starts over if, as one ends, the peer has acknowledged bytes
\ since one last did, except on Windows, which does not tell. The pong's and
\ the close's do so only until the peer has acknowledged the ping or the close
\ itself, so a peer that takes what follows and never answers is lost. A
\ vanished peer is lost within twice the wait.
STRUCTURE config DERIVE addr
   FIELD ping ms
   FIELD pong ms
   FIELD stall ms
;STRUCTURE

private

EXPORT HTTP:AFTER-TAKE!

CAST: >SOCKET ( n -- socket )
CAST: SOCKET>N ( socket -- n )
CAST: BLEN>N ( NUMBER:byte-len -- n )

\ The numbers the wake's wait and the timer's carry in WAITERS; a slot's wait
\ carries its index.
-1 constant WAKE-WAIT
-2 constant TIMER-WAIT

\ Every change of phase is made under LOCK.
1 constant PHASE-OPEN             \ frames go both ways
2 constant PHASE-CLOSING          \ this end has sent its close frame and awaits the peer's
3 constant PHASE-CLOSED           \ the status is final; the socket ends once its queue is written
4 constant PHASE-RESERVED         \ ACCEPT is filling the slot

\ A slot's delivery, read and written only under LOCK, by ACCEPT, by WS's
\ task, by STOP and by the socket's task, which runs its calls. The socket is
\ free (no socket); opening, its `opened` queued or running, with nothing
\ parsed or read; taking, its frames read and parsed while its call is free
\ (READING?); or closing, its `closed` queued or running. The slot's one call
\ is free, queued or running and holds the message it is handed, a
\ message's bytes in the slot's one MESSAGE-MAX buffer. Inputs: read (task: a
\ whole message), finish (task: the phase closed, no call out), taken and
\ ended (the socket's task: a call starts; it ends, ok or failed), dropped
\ (STOP gives up on a queued call), left (the task has left) and abandoned
\ (the socket's task ends while the slot is its own: the socket is lost).
\   free     ACCEPT    opening, `opened` queued before the task sees the slot
\                      (OPEN-CALL)
\   opening  taken     the call queued -> running
\   opening  ended     taking, the call free; failed also shuts under 1011;
\                      with the task left: closed, free (LEFT-OFF)
\   opening  dropped   free
\   taking   read      the call queued with the message (DELIVER)
\   taking   taken     the call queued -> running
\   taking   ended     the call free; failed shuts under 1011; with the task
\                      left: closed, free (LEFT-OFF)
\   taking   dropped   closed, free, since the task has left
\   taking   finish    closing, `closed` queued (FINISH); with the socket's
\                      task ended, free
\   taking   left      with the call free: closed, free (CLEANUP); else the
\                      call's end or STOP's drop retires the slot
\   closing  taken     the call queued -> running
\   closing  ended     free
\   closing  dropped   free
\   any      abandoned a queued `closed` dropped: free; a queued `opened`
\                      or message dropped: taking, the call free; with the
\                      task left: closed, free (LEFT-OFF)
\ No other pairing arrives. A queue wakes the socket's task under the same
\ LOCK hold, and the task, as it ends, names itself no more in a slot still
\ its own under LOCK (ABANDON), so no wake reaches a task that has ended.
0 constant DELIVERY-FREE
1 constant DELIVERY-OPENING
2 constant DELIVERY-TAKING
3 constant DELIVERY-CLOSING
0 constant CALL-FREE
1 constant CALL-QUEUED
2 constant CALL-RUNNING

\ Close statuses (section 7.4.1).
1001 constant STATUS-AWAY         \ WS is stopping
1005 constant STATUS-NONE         \ reported for a close frame that carried no status; never sent
1006 constant STATUS-LOST         \ reported for a stream that ended with no close frame; never sent
1011 constant STATUS-INTERNAL

\ A handle is its slot's POOL handle: the slot's number in the low 32 bits
\ and the generation OPEN gave the entry above them. An entry whose
\ generations run out is spent, never claimed again, so no two sockets share
\ a handle.
$FFFFFFFF constant SLOT-MASK

variable GOODBYE-MS               \ how long a stop waits for the 1001 frames to be written
$C8 GOODBYE-MS !
variable STOP-MARGIN-MS           \ scheduling slack over GOODBYE-MS
$C8 STOP-MARGIN-MS !

5000 constant CLOSE-WAIT-MS        \ how long a closing socket's peer has to answer its close

\ The run's config's ping, pong and stall, and CLOSE-WAIT-MS, in ns, set by
\ SET-UP before its task starts.
SCRATCH-VARIABLE PING-NS
SCRATCH-VARIABLE PONG-NS
SCRATCH-VARIABLE STALL-NS
SCRATCH-VARIABLE CLOSE-WAIT-NS
$100000 constant TASK-STACK
$8000000000000000 constant UNASKED \ a slot's ACKED until it is first asked: below every count
$18 constant NONCE-CHARS          \ sixteen bytes in base64
$10 constant NONCE-BYTES
$18 constant NONCE-CAP            \ what 24 characters can decode to, to the cell
$1C constant ACCEPT-CHARS         \ a twenty-byte digest in base64
$4000 constant RX-CAP             \ the most one read takes
$1000 constant TX-CAP             \ a queue's first block

\ One socket's mapping: its message buffer, then a tail of a control frame's
\ payload, the header being read, the digest behind the accept value, and the
\ queue's first block; the offsets are the tail's.
$80 constant CONTROL-CAP          \ 125 bytes, to the cell
$10 constant HEAD-CAP             \ HEADER-MAX bytes, to the cell
0 constant CONTROL-OFF
CONTROL-OFF CONTROL-CAP + constant HEAD-OFF
HEAD-OFF HEAD-CAP + constant CTX-OFF
CTX-OFF SHA1:CTX-BYTES + constant DIGEST-OFF
DIGEST-OFF SHA1:DIGEST-BYTES + constant OUT-OFF
OUT-OFF TX-CAP + constant TAIL-BYTES
MESSAGE-MAX TAIL-BYTES + constant REGION-BYTES

\ Where a spell's ping is: none yet; queued, with that many bytes of the
\ queue, its own included, still to be written before it has left; or sent,
\ its pong awaited since that time. Zero-filled storage reads as none.
ENUM pinging
   VARIANT none ;VARIANT
   VARIANT queued FIELD ahead n ;VARIANT
   VARIANT sent FIELD at n ;VARIANT
;ENUM

\ Whether the kernel takes the queue: flowing, or backed once a write leaves
\ bytes of it unwritten, until a write empties it (WRITTEN) or the queue is
\ dropped (CLEAR-OUT); appends leave it as it is. A slot is backed only while
\ its queue holds bytes. Read and written under LOCK once the slot is
\ published; zero-filled storage reads as flowing.
ENUM flow flowing backed ;ENUM

\ The slots: one entry each of SLOTS, claimed and opened by RESERVE and
\ retired and given back by VACATE, both under LOCK, so under LOCK a number
\ is in use (IN-USE?) exactly while it holds a socket, reserved or published.
\ Entries never move, so a task may keep a slot's number across a release of
\ LOCK. The scans walk every number POOL:BOUNDS spans and read only the
\ slots in use. A socket's message buffer, scratch and queue's first block
\ are one mapping (REGION) and its input another. ACCEPT makes them and they
\ are given back as the socket ends.
STRUCTURE slot DERIVE addr
   FIELD link TCP4:connection
   FIELD handler [ socket n message -- ]
   FIELD handler-arg n                  \ the value ACCEPT was given, passed to every call
   FIELD runner nullable<n>             \ the socket's task; none once it has ended
   FIELD region SPAN:span<u8>
   FIELD in SPAN:span<u8>               \ bytes read and not yet parsed
   FIELD in-at n
   FIELD in-u n
   FIELD out SPAN:span<u8>              \ the outgoing queue, in its first block (OUT-BUF) or a longer one
   FIELD out-at n                       \ its first byte not yet written
   FIELD out-u n                        \ its bytes queued
   FIELD flow flow                      \ whether the kernel left it unwritten
   FIELD since n                        \ when the queue last moved or was first filled, or the stall started over
   FIELD sent n                         \ bytes of this socket's queue the kernel has taken
   FIELD acked n                        \ how many of them the peer had acknowledged when last asked; below 0 while it owes that of an earlier response
   FIELD ping-end n                     \ what SENT is once the spell's ping is written
   FIELD close-end n                    \ what SENT is once this end's close frame is written
   FIELD close-by n                     \ when a CLOSE gives up on the peer's answer, while the read is armed
   FIELD close-left n                   \ what is left of the peer's close wait, in ns, while it is not
   FIELD heard n                        \ when the quiet spell began: bytes read or read armed
   FIELD pinged pinging                 \ where that spell's ping is
   FIELD handle n                       \ the socket's handle, which OPEN answered
   FIELD phase n
   FIELD status n                       \ the status a closed socket reports
   FIELD ticket AIO:ticket
   FIELD armed n                        \ the mask TICKET polls for; 0 when no poll is in the group
   FIELD head-u n                       \ header bytes held of the frame being read
   FIELD head-want n                    \ header bytes to hold before decoding again
   FIELD head-done n                    \ set once the header is decoded
   FIELD f-fin n
   FIELD f-wire n                       \ the frame's opcode, as on the wire
   FIELD f-len n
   FIELD f-key n
   FIELD pay-u n                        \ payload bytes of it read
   FIELD failing n                      \ the status a faulty frame closes under
   FIELD msg-u n                        \ bytes of the message being reassembled
   FIELD msg-wire n                     \ its opcode; 0 while there is none
   FIELD delivery n                     \ DELIVERY-FREE, -OPENING, -TAKING or -CLOSING
   FIELD call-state n                   \ CALL-FREE, CALL-QUEUED or CALL-RUNNING
   FIELD call-msg message               \ what the call is handed
;STRUCTURE

TYPED-VARIABLE SLOTS POOL:pool<slot> SCRATCH-ONLY

: SLOT-OF ( n -- ^slot )
   SLOTS swap POOL:AT ;

\ Each column of the slot a number names.
: LINK ( n -- ^TCP4:connection ) SLOT-OF SLOT-LINK ;
: HANDLER ( n -- ^[ socket n message -- ] ) SLOT-OF SLOT-HANDLER ;
: HANDLER-ARG ( n -- ^n ) SLOT-OF SLOT-HANDLER-ARG ;
: RUNNER ( n -- ^nullable<n> ) SLOT-OF SLOT-RUNNER ;
: REGION ( n -- ^SPAN:span<u8> ) SLOT-OF SLOT-REGION ;
: IN ( n -- ^SPAN:span<u8> ) SLOT-OF SLOT-IN ;
: IN-AT ( n -- ^n ) SLOT-OF SLOT-IN-AT ;
: IN-U ( n -- ^n ) SLOT-OF SLOT-IN-U ;
: OUT ( n -- ^SPAN:span<u8> ) SLOT-OF SLOT-OUT ;
: OUT-AT ( n -- ^n ) SLOT-OF SLOT-OUT-AT ;
: OUT-U ( n -- ^n ) SLOT-OF SLOT-OUT-U ;
: FLOW ( n -- ^flow ) SLOT-OF SLOT-FLOW ;
: SINCE ( n -- ^n ) SLOT-OF SLOT-SINCE ;
: SENT ( n -- ^n ) SLOT-OF SLOT-SENT ;
: ACKED ( n -- ^n ) SLOT-OF SLOT-ACKED ;
: PING-END ( n -- ^n ) SLOT-OF SLOT-PING-END ;
: CLOSE-END ( n -- ^n ) SLOT-OF SLOT-CLOSE-END ;
: CLOSE-BY ( n -- ^n ) SLOT-OF SLOT-CLOSE-BY ;
: CLOSE-LEFT ( n -- ^n ) SLOT-OF SLOT-CLOSE-LEFT ;
: HEARD ( n -- ^n ) SLOT-OF SLOT-HEARD ;
: PINGED ( n -- ^pinging ) SLOT-OF SLOT-PINGED ;
: PHASE ( n -- ^n ) SLOT-OF SLOT-PHASE ;
: STATUS ( n -- ^n ) SLOT-OF SLOT-STATUS ;
: TICKET ( n -- ^AIO:ticket ) SLOT-OF SLOT-TICKET ;
: ARMED ( n -- ^n ) SLOT-OF SLOT-ARMED ;
: HEAD-U ( n -- ^n ) SLOT-OF SLOT-HEAD-U ;
: HEAD-WANT ( n -- ^n ) SLOT-OF SLOT-HEAD-WANT ;
: HEAD-DONE ( n -- ^n ) SLOT-OF SLOT-HEAD-DONE ;
: F-FIN ( n -- ^n ) SLOT-OF SLOT-F-FIN ;
: F-WIRE ( n -- ^n ) SLOT-OF SLOT-F-WIRE ;
: F-LEN ( n -- ^n ) SLOT-OF SLOT-F-LEN ;
: F-KEY ( n -- ^n ) SLOT-OF SLOT-F-KEY ;
: PAY-U ( n -- ^n ) SLOT-OF SLOT-PAY-U ;
: FAILING ( n -- ^n ) SLOT-OF SLOT-FAILING ;
: MSG-U ( n -- ^n ) SLOT-OF SLOT-MSG-U ;
: MSG-WIRE ( n -- ^n ) SLOT-OF SLOT-MSG-WIRE ;
: DELIVERY ( n -- ^n ) SLOT-OF SLOT-DELIVERY ;
: CALL-STATE ( n -- ^n ) SLOT-OF SLOT-CALL-STATE ;
: CALL-MSG ( n -- ^message ) SLOT-OF SLOT-CALL-MSG ;

\ Under LOCK: the number names a slot RESERVE claimed and VACATE has not
\ given back. Every other number POOL:BOUNDS spans is free or spent, so the
\ scans read only these.
: IN-USE? ( n -- bool )
   SLOTS swap POOL:OPEN? ;


\ The handshake's scratch, the task's own.
TASK:+USER KEY-AT ^u8                 \ Sec-WebSocket-Key as it was sent
TASK:+USER KEY-U n
NONCE-CAP TASK:+USERS NONCE-SPACE u8

\ Whether the socket's task's running call failed, as it has until the
\ handler returns with no throw, so a call a halt cuts short is a failed one.
TASK:+USER CALL-FAILED bool

\ The handle of the socket the task opened, which its end gives up.
TASK:+USER OWN-HANDLE n

TASK:FACILITY LOCK
TASK-STACK TASK:TASK WS-TASK
AIO:GROUP WAITERS
\ The task's own: its one timer, in WAITERS under TIMER-WAIT, and when that
\ fires, 0 while none is outstanding.
TYPED-VARIABLE TIMER AIO:ticket SCRATCH-ONLY
SCRATCH-VARIABLE TIMER-DUE
1 TYPED-BUFFER STOPPER ^n SCRATCH-ONLY   \ the task STOP waits in
TYPED-VARIABLE WAKER AIO:waker SCRATCH-ONLY \ the wake pipe the task is poked through
SCRATCH-VARIABLE PIPED                      \ set while the wake pipe is open; under LOCK
SCRATCH-VARIABLE STOPPING                   \ set by STOP; under LOCK
SCRATCH-VARIABLE STOP-AT                    \ when the task gives up on the 1001 frames; 0 until it saw the stop
SCRATCH-VARIABLE LEFT                       \ set under LOCK once the task has given everything back

\ WS's run, under LOCK: idle, its zero, before the first START or after one
\ that threw; starting, claimed by a START that has not yet activated the
\ task; running, from then until the end of STOP; stopped, from then until a
\ START claims it.
ENUM run idle starting running stopped ;ENUM
TYPED-VARIABLE RUN run SCRATCH-ONLY

\ How a read toward a frame went: the bytes are all held, the input ran out
\ first, or the frame breaks the protocol.
ENUM progress through late fault ;ENUM

\ No task is live while this file loads, so the lock is made ready here; it is
\ never destroyed.
LOCK TASK:FACILITY-INIT


: >SLOT ( n -- n )
   SLOT-MASK and ;


: HANDLE ( n -- n )
   SLOT-OF SLOT-HANDLE @ ;


\ Under LOCK: the slot holds a published socket.
: PHASE-SET? ( n -- bool ) {: idx:n :}
   idx IN-USE? 0= if false exit then
   idx PHASE @ PHASE-RESERVED <> ;


\ A handle names its slot's socket while the slot has not been retired since
\ the socket opened and holds it published.
: CURRENT? ( n -- bool ) {: h:n :}
   SLOTS h POOL:FIND
   MATCH nullable
      none OF false ENDOF
      some OF drop h >SLOT PHASE-SET? ENDOF
   ;MATCH ;


\ Each narrows a slot's mapping (REGION), made by FILL and given back by VACATE.

: MSG-BUF ( n -- SPAN:span<u8> )
   REGION @ MESSAGE-MAX SPAN:TAKE ;


: TAIL ( n -- SPAN:span<u8> )
   REGION @ MESSAGE-MAX SPAN:SKIP ;


: CONTROL-BUF ( n -- SPAN:span<u8> )
   TAIL CONTROL-OFF CONTROL-CAP SPAN:SUB ;


: HEAD-BUF ( n -- SPAN:span<u8> )
   TAIL HEAD-OFF HEAD-CAP SPAN:SUB ;


: CTX-BUF ( n -- SPAN:span<u8> )
   TAIL CTX-OFF SHA1:CTX-BYTES SPAN:SUB ;


: DIGEST-BUF ( n -- SPAN:span<u8> )
   TAIL DIGEST-OFF SHA1:DIGEST-BYTES SPAN:SUB ;


: OUT-BUF ( n -- SPAN:span<u8> )
   TAIL OUT-OFF TX-CAP SPAN:SUB ;


: NONCE-BUF ( -- SPAN:span<u8> )
   0 NONCE-SPACE NONCE-CAP SPAN:MAKE ;


: NEW-SPAN ( n -- SPAN:span<u8> )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN ;


: DROP-SPAN ( SPAN:span<u8> -- SPAN:span<u8> ) {: s :}
   s MEM:FREE-SPAN
   s 0 SPAN:TAKE ;


: NEW-BLOCK ( n -- SPAN:span<u8> )
   HEAP:ALLOCATOR swap ALLOC:BYTES SPAN:MAKE ;


: FREE-BLOCK ( SPAN:span<u8> -- ) {: s :}
   HEAP:ALLOCATOR s SPAN:$ STR:DATA ALLOC:FREE ;


\ Once STOP has closed the pipe a poke writes nothing, since its descriptor
\ may name another file by then.
: POKE ( -- )
   LOCK TASK:GET
   PIPED @ 0 <> if WAKER AIO:WAKE then
   LOCK TASK:RELEASE ;


: WAKE-ARM ( -- )
   WAKER AIO:WAKER-POLL {: t:AIO:ticket :}
   t WAKE-WAIT WAITERS AIO:GROUP+ ;


: OUTCOME-DROP ( AIO:outcome -- )
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


\ A ticket the task no longer wants leaves the group and is awaited here, its
\ outcome read past, so the group never holds two tickets for one socket or
\ two timers. A poll is level-triggered: readiness it reported is reported
\ again to the next.
: UNWAIT ( AIO:ticket -- ) {: t:AIO:ticket :}
   t WAITERS AIO:GROUP-
   t AIO:CANCEL
   t AIO:AWAIT OUTCOME-DROP ;


: QUEUED ( n -- n ) {: idx:n :}
   idx OUT-U @ idx OUT-AT @ - ;


\ The queue in its first block again and a longer one freed. Nothing is
\ allocated, so it cannot fail.
: FIRST-OUT ( n -- ) {: idx:n :}
   idx OUT @ SPAN:LEN TX-CAP <= if exit then
   idx OUT @ FREE-BLOCK
   idx OUT-BUF idx OUT ! ;


\ The queue's waiting bytes moved to that block's start. It may be the block
\ they are in, since SPAN:COPY copies upward.
: SETTLE-OUT ( n SPAN:span<u8> -- ) {: idx:n dst :}
   idx QUEUED {: live:n :}
   idx OUT @ idx OUT-AT @ live SPAN:SUB SPAN:$ dst SPAN:COPY
   0 idx OUT-AT !
   live idx OUT-U ! ;


\ The length of a block for that many waiting bytes and more: always past
\ TX-CAP, by which FIRST-OUT tells a longer block from the first.
: BLOCK-LEN ( n n -- n ) {: live:n more:n :}
   live 2 * live more + max TX-CAP 2 * max ;


\ Room for that many more bytes behind the queue. A full block is used again
\ from its start while its length suits what waits; else a new one takes its
\ place, longer or shorter. A block is at least twice the bytes it starts
\ with, so those copied here are at most twice those queued since the last
\ copy.
: ROOM ( n n -- ) {: idx:n more:n :}
   idx OUT @ SPAN:LEN {: cap:n :}
   idx OUT-U @ more + cap <= if exit then
   idx QUEUED more BLOCK-LEN {: want:n :}
   want cap <= cap want 2 * <= and if idx idx OUT @ SETTLE-OUT exit then
   want NEW-BLOCK {: fresh :}
   idx fresh SETTLE-OUT
   idx FIRST-OUT
   fresh idx OUT ! ;


: QUEUE ( n str -- ) {: idx:n s:str :}
   idx QUEUED 0= if mono-ns idx SINCE ! then
   idx s STR:LEN ROOM
   s idx OUT @ idx OUT-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN idx OUT-U +! ;


: HEADER-OUT ( n opcode n -- ) {: idx:n op u:n :}
   idx QUEUED 0= if mono-ns idx SINCE ! then
   idx HEAD-CAP u + ROOM
   true op u 0 WS-HEADER:MAKE WS-SENDER:SERVER idx OUT @ idx OUT-U @ SPAN:SKIP ENCODE-HEADER
   idx OUT-U +! ;


: FRAME-OUT ( n opcode str -- ) {: idx:n op s:str :}
   idx op s STR:LEN HEADER-OUT
   idx s QUEUE ;


: CLOSE-OUT ( n n -- ) {: idx:n code:n :}
   code STATUS-LOST = if exit then
   code STATUS-NONE = if 0 else CODE-BYTES then {: u:n :}
   idx WS-OPCODE:CLOSE u HEADER-OUT
   u 0= if exit then
   code >CLOSE-CODE idx OUT @ idx OUT-U @ SPAN:SKIP CLOSE-CODE!
   u idx OUT-U +! ;


\ Under LOCK, or before ADOPT publishes the slot (FILL): the queue made,
\ dropped or written out is empty, so the slot is flowing and the queue is
\ back in its first block.
: CLEAR-OUT ( n -- ) {: idx:n :}
   idx FIRST-OUT
   0 idx OUT-AT !
   0 idx OUT-U !
   construct flow flowing idx FLOW ! ;


\ The socket ends under 1006 with its queue dropped; the task finishes it.
: LOST ( n -- ) {: idx:n :}
   STATUS-LOST idx STATUS !
   PHASE-CLOSED idx PHASE !
   idx CLEAR-OUT ;

\ The sections below run with LOCK held, given back by UNLOCK however they end.

: UNLOCK ( -- )
   LOCK TASK:RELEASE ;

\ Whether the slot's socket takes a frame of this opcode: an open one takes any,
\ and one that has sent its close still owes control frames, the pong a ping
\ asks for (section 5.5.2), though no more data (section 5.5.1).
: TAKES? ( n opcode -- bool ) {: idx:n op :}
   idx PHASE @ {: phase:n :}
   phase PHASE-OPEN = if true exit then
   phase PHASE-CLOSING = op CONTROL? and ;


: SHIP ( n n str -- n ) {: h:n wire:n s:str :}
   h CURRENT? 0= if 0 exit then
   h >SLOT {: idx:n :}
   idx wire WIRE>OPCODE TAKES? 0= if 0 exit then
   idx wire WIRE>OPCODE s FRAME-OUT
   1 ;


: SEND ( n n str -- ) {: h:n wire:n s:str :}
   LOCK TASK:GET
   h wire s [: SHIP ;] [: UNLOCK ;] finally {: got:n :}
   POKE
   got 0= if E-WS-CLOSED throw then ;


\ Under LOCK: the slot's frames may be read and parsed: it is taking and no
\ call is out.
: READING? ( n -- bool ) {: idx:n :}
   idx DELIVERY @ DELIVERY-TAKING <> if false exit then
   idx CALL-STATE @ CALL-FREE = ;


\ Under LOCK: the slot's read is armed: no call is out and no queue backed.
: READ-ARMED? ( n -- bool ) {: idx:n :}
   idx READING? 0= if false exit then
   idx FLOW @
   MATCH flow
      flowing OF true ENDOF
      backed OF false ENDOF
   ;MATCH ;


\ Under LOCK, as the wait is given or the read may be armed again: once it is
\ armed, a closing socket's peer has what is left of its wait from now.
: EXTEND-CLOSE ( n -- ) {: idx:n :}
   idx PHASE @ PHASE-CLOSING <> if exit then
   idx READ-ARMED? 0= if exit then
   mono-ns idx CLOSE-LEFT @ + idx CLOSE-BY ! ;


\ Under LOCK, before what stops the read being armed, a call queued or a queue
\ backed: what is left of a closing peer's wait is kept for EXTEND-CLOSE. One
\ already stopped keeps what it has.
: READ-OFF ( n -- ) {: idx:n :}
   idx PHASE @ PHASE-CLOSING <> if exit then
   idx READ-ARMED? 0= if exit then
   idx CLOSE-BY @ mono-ns - idx CLOSE-LEFT ! ;


\ The socket moves toward its end under that status. An open one sends the
\ close frame the status calls for. By the phase asked for: closing, an open
\ socket awaits the peer's close; closed, a socket not closed already reports
\ the status.
: SHUT ( n n n -- ) {: idx:n code:n after:n :}
   idx PHASE @ {: phase:n :}
   phase PHASE-OPEN = if idx code CLOSE-OUT then
   phase PHASE-CLOSED = if exit then
   after PHASE-CLOSING = if
      phase PHASE-OPEN <> if exit then
      PHASE-CLOSING idx PHASE !
      idx SENT @ idx QUEUED + idx CLOSE-END !
      CLOSE-WAIT-NS @ idx CLOSE-LEFT !
      idx EXTEND-CLOSE exit
   then
   code idx STATUS !
   PHASE-CLOSED idx PHASE ! ;


: LOCKED-SHUT ( n n n -- ) {: idx:n code:n after:n :}
   LOCK TASK:GET
   idx code after [: SHUT ;] [: UNLOCK ;] finally ;


\ A ping with that many bytes still to be written before it has left; one
\ with none has left now.
: PING-AHEAD ( n -- pinging ) {: ahead:n :}
   ahead 0 > if ahead construct pinging queued exit then
   mono-ns construct pinging sent ;


\ Under LOCK: the queue moved by that many bytes, which may carry the spell's
\ ping to the kernel.
: MOVED ( n n -- ) {: idx:n u:n :}
   u idx OUT-AT +!
   u idx SENT +!
   mono-ns idx SINCE !
   idx PINGED @
   MATCH pinging
      none OF ENDOF
      queued OF u - PING-AHEAD idx PINGED ! ENDOF
      sent OF drop ENDOF
   ;MATCH ;


\ Under LOCK: the quiet clock starts again, and the spell has no ping.
: HEARD-NOW ( n -- ) {: idx:n :}
   mono-ns idx HEARD !
   construct pinging none idx PINGED ! ;


\ Under LOCK, after a call's end or a backed queue's, each of which may arm the
\ read again: the quiet clock starts over, and a closing peer's wait goes on
\ from what was left of it.
: READ-AGAIN ( n -- ) {: idx:n :}
   idx EXTEND-CLOSE
   idx HEARD-NOW ;


\ Under LOCK: the queue is written out. A backed slot's input waited for it.
: WRITTEN ( n -- ) {: idx:n :}
   idx FLOW @
   idx CLEAR-OUT
   MATCH flow
      flowing OF ENDOF
      backed OF idx READ-AGAIN ENDOF
   ;MATCH ;


\ Under LOCK: the kernel left bytes of the queue unwritten.
: BACK-UP ( n -- ) {: idx:n :}
   idx READ-OFF
   construct flow backed idx FLOW ! ;


\ Under LOCK: what the kernel takes of the queue is written; bytes it leaves
\ make the slot backed.
: FLUSH ( n -- TCP4:status ) {: idx:n :}
   idx QUEUED 0= if TCP4-STATUS:OK exit then
   idx LINK @ idx OUT @ idx OUT-AT @ idx QUEUED SPAN:SUB SPAN:$ TCP4:TRY-SEND
   MATCH TCP4:slice-result
      moved OF BLEN>N idx swap MOVED ENDOF
      empty OF ENDOF
      failed OF TCP4-STATUS:FAILED exit ENDOF
   ;MATCH
   idx QUEUED 0= if idx WRITTEN else idx BACK-UP then
   TCP4-STATUS:OK ;


\ Appenders may move the queue's block, so it is written under the lock.
: LOCKED-FLUSH ( n -- TCP4:status ) {: idx:n :}
   LOCK TASK:GET
   idx [: FLUSH ;] [: UNLOCK ;] finally ;


\ Under LOCK: the stall's wait has ended.
: STALLED? ( n -- bool ) {: idx:n :}
   idx QUEUED 0 > mono-ns idx SINCE @ - STALL-NS @ >= and ;


\ Under LOCK: a closing peer's wait to answer has ended. That wait applies
\ only once the queue is written out: until then the stall bounds the peer.
: UNANSWERED? ( n -- bool ) {: idx:n :}
   idx QUEUED 0= idx PHASE @ PHASE-CLOSING = and mono-ns idx CLOSE-BY @ >= and ;


\ The earliest moment the socket may give up, or 0 when nothing bounds it.
\ Under LOCK.
: DUE ( n -- n ) {: idx:n :}
   0
   idx QUEUED 0 > if drop idx SINCE @ STALL-NS @ + then
   idx QUEUED 0= idx PHASE @ PHASE-CLOSING = and if
      idx CLOSE-BY @ over 0= if nip else min then
   then
   STOP-AT @ 0 <> if STOP-AT @ over 0= if nip else min then then ;


\ When an open socket's ping is due, or once the ping has left the queue,
\ when the socket is lost; 0 for one not open or whose ping is still queued,
\ since the stall rule (STALLED?) bounds a queue that stops moving. Under
\ LOCK, while its read is armed.
: QUIET-DUE ( n -- n ) {: idx:n :}
   idx PHASE @ PHASE-OPEN <> if 0 exit then
   idx PINGED @
   MATCH pinging
      none OF PING-NS @ idx HEARD @ + ENDOF
      queued OF drop 0 ENDOF
      sent OF PONG-NS @ + ENDOF
   ;MATCH ;


\ A due, 0 being none, has come.
: PASSED? ( n -- bool ) {: due:n :}
   due 0 <> mono-ns due >= and ;


\ A stop's deadline has passed.
: STOP-PASSED? ( -- bool )
   STOP-AT @ PASSED? ;


\ Under LOCK: the spell has no ping yet.
: UNPINGED? ( n -- bool )
   PINGED @
   MATCH pinging
      none OF true ENDOF
      queued OF drop false ENDOF
      sent OF drop false ENDOF
   ;MATCH ;


\ Under LOCK: an open socket quiet for the run's ping is pinged, once a
\ spell. A ping behind queued bytes leaves once FLUSH has written them
\ (MOVED); one on an empty queue goes on the task's next pass, so it counts
\ as left at once.
: PROBE ( n -- ) {: idx:n :}
   idx UNPINGED? 0= if exit then
   idx QUIET-DUE PASSED? 0= if exit then
   idx QUEUED {: before:n :}
   idx WS-OPCODE:PING 0 HEADER-OUT
   idx SENT @ idx QUEUED + idx PING-END !
   before 0 > if idx QUEUED else 0 then PING-AHEAD idx PINGED ! ;


\ Under LOCK: the wait for the ping's pong has ended.
: SILENT? ( n -- bool ) {: idx:n :}
   idx PINGED @
   MATCH pinging
      none OF false ENDOF
      queued OF drop false ENDOF
      sent OF drop idx QUIET-DUE PASSED? ENDOF
   ;MATCH ;


HB-TARGET-WINDOWS? [if]
\ Winsock does not tell what a peer has acknowledged, so no wait starts over.
: PROGRESS ( n -- ) drop ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ Under LOCK: how many of the bytes written the peer has acknowledged; those
\ last seen when the host rejects the question.
: ACKED-NOW ( n -- n ) {: idx:n :}
   idx LINK @ TCP4:UNSENT
   MATCH TCP4:queue-result
      queued OF BLEN>N idx SENT @ swap - ENDOF
      failed OF drop idx ACKED @ ENDOF
   ;MATCH ;


\ Under LOCK: the pong is awaited from now, if one is, unless the peer had
\ acknowledged the ping by the count last seen.
: RENEW-PONG ( n n -- ) {: idx:n seen:n :}
   seen idx PING-END @ >= if exit then
   idx PINGED @
   MATCH pinging
      none OF ENDOF
      queued OF drop ENDOF
      sent OF drop mono-ns construct pinging sent idx PINGED ! ENDOF
   ;MATCH ;


\ Under LOCK: a closing peer has its whole wait again, unless it had
\ acknowledged the close by the count last seen.
: RENEW-CLOSE ( n n -- ) {: idx:n seen:n :}
   idx PHASE @ PHASE-CLOSING <> if exit then
   seen idx CLOSE-END @ >= if exit then
   CLOSE-WAIT-NS @ idx CLOSE-LEFT !
   idx EXTEND-CLOSE ;


\ Under LOCK: the waits on the peer start over if it has acknowledged more
\ than when last asked, but for the answer to a ping or a close it had already
\ acknowledged. They start over together, so none that ends next finds the
\ progress already counted for another.
: PROGRESS ( n -- ) {: idx:n :}
   idx ACKED @ {: seen:n :}
   idx ACKED-NOW {: acked:n :}
   acked seen <= if exit then
   acked idx ACKED !
   mono-ns idx SINCE !
   idx seen RENEW-PONG
   idx seen RENEW-CLOSE ;
[then]


\ Under LOCK: that wait on the peer has ended and did not start over. Only an
\ ended wait asks the kernel, so a peer that keeps up costs no system call.
: EXPIRED? ( n [ n -- bool ] -- bool ) {: idx:n ended? :}
   idx ended? execute 0= if false exit then
   idx PROGRESS
   idx ended? execute ;


\ The earlier of two dues, 0 being none.
: SOONER ( n n -- n ) {: a:n b:n :}
   a 0= if b exit then
   b 0= if a exit then
   a b min ;


\ DUE, or QUIET-DUE when that comes first, for a slot whose read is armed.
: READY-DUE ( n -- n ) {: idx:n :}
   idx DUE idx QUIET-DUE SOONER ;


: DISARM ( n -- ) {: idx:n :}
   idx ARMED @ 0= if exit then
   0 idx ARMED !
   idx TICKET @ UNWAIT ;


: REPORT-FAULT ( n n -- )
   {: idx:n code:n :}
   LOG:ERROR s" ws" LOG:LINE
   s" socket " LOG:TEXT+  idx HANDLE LOG:INT+
   s"  failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


\ Why a live socket is lost, as its line says; each errno is the failed call's.
ENUM loss
   VARIANT hung-up ;VARIANT
   VARIANT unread FIELD errno n ;VARIANT
   VARIANT unwritten FIELD errno n ;VARIANT
   VARIANT unpolled FIELD errno n ;VARIANT
   VARIANT stalled FIELD queued n ;VARIANT
   VARIANT unanswered-ping ;VARIANT
   VARIANT unanswered-close ;VARIANT
   VARIANT task-ended ;VARIANT
;ENUM


: ERRNO+ ( n str -- ) {: e:n call:str :}
   call LOG:TEXT+
   s"  failed, errno " LOG:TEXT+  e LOG:INT+
   s" : " LOG:TEXT+  e FS:ERRNO$ LOG:TEXT+ ;


: BOUND+ ( n -- ) {: ns:n :}
   ns TIME:NS-PER-MS / LOG:INT+  s"  ms" LOG:TEXT+ ;


: STALL+ ( n -- ) {: queued:n :}
   s" its peer took none of " LOG:TEXT+  queued LOG:INT+
   s"  queued bytes in " LOG:TEXT+  STALL-NS @ BOUND+ ;


: CAUSE+ ( loss -- )
   MATCH loss
      hung-up OF s" its peer hung up without a close" LOG:TEXT+ ENDOF
      unread OF s" its read" ERRNO+ ENDOF
      unwritten OF s" its write" ERRNO+ ENDOF
      unpolled OF s" its poll" ERRNO+ ENDOF
      stalled OF STALL+ ENDOF
      unanswered-ping OF
         s" its peer left a ping unanswered for " LOG:TEXT+  PONG-NS @ BOUND+
      ENDOF
      unanswered-close OF
         s" its peer left a close unanswered for " LOG:TEXT+  CLOSE-WAIT-NS @ BOUND+
      ENDOF
      task-ended OF s" its connection's task ended" LOG:TEXT+ ENDOF
   ;MATCH ;


\ That handle's live socket is lost. Not under LOCK, since the line's write
\ waits for LOG's.
: REPORT-LOSS ( n loss -- ) {: h:n why :}
   LOG:WARN s" ws" LOG:LINE
   s" socket " LOG:TEXT+  h LOG:INT+
   s"  lost: " LOG:TEXT+  why CAUSE+
   LOG:;LINE ;


: CLEAR-SLOT ( n -- ) {: idx:n :}
   DELIVERY-FREE idx DELIVERY !
   CALL-FREE idx CALL-STATE !
   0 idx ARMED !
   idx CLEAR-OUT
   idx OUT @ 0 SPAN:TAKE idx OUT !
   idx REGION @ DROP-SPAN idx REGION !
   idx IN @ DROP-SPAN idx IN ! ;

\ Under LOCK: the slot free, its handles stale and its entry back in SLOTS.
\ No task enters a slot by POOL:USE, so the RETIRE's own use is the last.
: VACATE ( n -- ) {: idx:n :}
   SLOTS idx HANDLE [: drop ;] [: ;] [: drop idx CLEAR-SLOT ;] POOL:RETIRE ;


: CLOSE-SHUT ( n n -- ) {: h:n code:n :}
   h CURRENT? 0= if exit then
   h >SLOT code PHASE-CLOSING SHUT ;


: LOCKED-READING? ( n -- bool ) {: idx:n :}
   LOCK TASK:GET
   idx READING?
   UNLOCK ;


\ Under LOCK, at the end of `opened`: the slot is taking.
: CALL-OFF ( n -- ) {: idx:n :}
   idx DELIVERY @ DELIVERY-OPENING <> if exit then
   DELIVERY-TAKING idx DELIVERY ! ;


\ Under LOCK, once the task has left (CLEANUP), which would serve the socket
\ no more: the call's end closes it and retires the slot.
: LEFT-OFF ( n -- ) {: idx:n :}
   idx LINK @ TCP4:CLOSE drop
   idx VACATE ;


\ Under LOCK: `opened` or a message call ended, or was dropped. A failed call
\ closes the socket under 1011.
: MESSAGE-ENDED ( n bool -- ) {: idx:n failed:bool :}
   CALL-FREE idx CALL-STATE !
   idx CALL-OFF
   LEFT @ 0 <> if idx LEFT-OFF exit then
   failed if idx STATUS-INTERNAL PHASE-CLOSED SHUT then
   idx READ-AGAIN ;


\ Under LOCK: the end of `closed` retires the slot, and any other is
\ MESSAGE-ENDED's.
: END-CALL ( n bool -- ) {: idx:n failed:bool :}
   idx DELIVERY @ DELIVERY-CLOSING = if idx VACATE exit then
   idx failed MESSAGE-ENDED ;


\ Under LOCK, on the socket's task: its call ended, and a STOP waiting for
\ calls is told.
: CALL-ENDED ( n bool -- ) {: idx:n failed:bool :}
   idx failed END-CALL
   STOPPING @ 0 <> if 0 STOPPER @ TASK:WAKE then ;


\ RUN-CALL's cleanup, however the call ended: the slot moves on under LOCK
\ and the task is poked to serve it.
: CALL-DONE ( n -- ) {: idx:n :}
   LOCK TASK:GET
   idx CALL-FAILED @ [: CALL-ENDED ;] [: UNLOCK ;] finally
   POKE ;


: HANDLE-CALL ( [ socket n message -- ] n message n -- )
   {: q arg:n msg h:n :}
   [: h >SOCKET arg msg q execute ;] catch {: code:n :}
   code 0 <> if h >SLOT code REPORT-FAULT exit then
   false CALL-FAILED ! ;


\ The call taken, on the socket's task. A halt that cuts it short, as
\ HTTP:STOP's does, still ends it, since a halt unwinds through `finally`.
: RUN-CALL ( [ socket n message -- ] n message n -- )
   {: q arg:n msg h:n :}
   true CALL-FAILED !
   [: q arg msg h HANDLE-CALL ;] [: h >SLOT CALL-DONE ;] finally ;


\ Under LOCK: the slot's call is queued with that message.
: CALL! ( n message -- ) {: idx:n msg :}
   idx READ-OFF
   msg idx CALL-MSG !
   CALL-QUEUED idx CALL-STATE ! ;


\ Under LOCK: the call queued, and the socket's task woken to run it; false,
\ with nothing queued, once that task has ended (ABANDON).
: QUEUE-CALL ( n message -- bool ) {: idx:n msg :}
   idx RUNNER @
   MATCH nullable
      none OF false ENDOF
      some OF idx msg CALL! TASK:WAKE true ENDOF
   ;MATCH ;


\ Under LOCK: `closed`, with the socket's status, is queued, or the slot
\ retired once the socket's task has ended.
: TAKE-CLOSED ( n -- ) {: idx:n :}
   idx idx STATUS @ WS-MESSAGE:CLOSED QUEUE-CALL
   if DELIVERY-CLOSING idx DELIVERY ! else idx VACATE then ;


\ The phase is closed. Only once the slot is taking with no call out, which
\ only the task leaves, is the connection closed and `closed` queued, whose
\ end retires the slot.
: FINISH ( n -- ) {: idx:n :}
   idx LOCKED-READING? 0= if exit then
   idx DISARM
   idx LINK @ TCP4:CLOSE drop
   LOCK TASK:GET
   idx TAKE-CLOSED
   UNLOCK ;


: LIVE? ( n -- bool ) {: idx:n :}
   idx PHASE @ {: phase:n :}
   phase PHASE-OPEN = phase PHASE-CLOSING = or ;


\ The socket ends under 1006; true when it was live until now.
: END-LOST ( n -- bool ) {: idx:n :}
   LOCK TASK:GET
   idx LIVE?
   idx LOST
   UNLOCK ;


\ The socket ends under 1006, logged as a loss unless it was already closed.
: LOSE ( n loss -- ) {: idx:n why :}
   idx END-LOST if idx HANDLE why REPORT-LOSS then
   idx FINISH ;


\ A stop ends the socket, which is no loss.
: GIVE-UP ( n -- ) {: idx:n :}
   idx END-LOST drop
   idx FINISH ;


: PULL ( n SPAN:span<u8> -- n ) {: idx:n dst :}
   dst SPAN:LEN idx IN-U @ min {: take:n :}
   idx IN @ idx IN-AT @ take SPAN:SUB SPAN:$ dst SPAN:COPY
   take idx IN-AT +!
   take negate idx IN-U +!
   take ;


: THROUGH? ( progress -- bool )
   MATCH progress
      through OF true ENDOF
      late OF false ENDOF
      fault OF false ENDOF
   ;MATCH ;


: FRAME-RESET ( n -- ) {: idx:n :}
   0 idx HEAD-U !
   2 idx HEAD-WANT !
   0 idx HEAD-DONE !
   0 idx PAY-U ! ;


: KEEP-FRAME ( header n n -- ) {: h size:n idx:n :}
   h WS-HEADER:UNMAKE {: fin:bool op len:n key:n :}
   fin if 1 else 0 then idx F-FIN !
   op OPCODE>WIRE idx F-WIRE !
   len idx F-LEN !
   key idx F-KEY !
   1 idx HEAD-DONE ! ;


\ The codec throws what breaks the protocol, so this runs under a catch.
: DECODE-HELD ( n -- n ) {: idx:n :}
   idx HEAD-BUF SPAN:$ STR:DATA idx HEAD-U @ >str
   WS-SENDER:CLIENT MESSAGE-MAX DECODE-HEADER
   MATCH decoded
      need OF idx HEAD-WANT ! ENDOF
      frame OF idx KEEP-FRAME ENDOF
   ;MATCH
   idx ;


: FRAME-FAULT? ( n -- bool ) {: code:n :}
   code E-WS-RSV <= code E-WS-MASK >= and ;


: CONTROL-FRAME? ( n -- bool )
   F-WIRE @ WIRE>OPCODE CONTROL? ;


\ 0 for a frame that may come now, else the status it fails with. A message's
\ first frame names its kind and the rest continue it (section 5.4), and a
\ message has MESSAGE-MAX bytes of room.
: ORDER-STATUS ( n -- n ) {: idx:n :}
   idx CONTROL-FRAME? if 0 exit then
   idx F-WIRE @ 0= idx MSG-WIRE @ 0 <> xor if CLOSE-PROTOCOL CLOSE-CODE>N exit then
   idx MSG-U @ idx F-LEN @ + MESSAGE-MAX > if CLOSE-TOO-BIG CLOSE-CODE>N exit then
   0 ;


\ 0 while the header bytes held break no rule, else the status they fail with.
\ A throw that is not a frame's fault is not this word's to answer.
: HEADER-STATUS ( n -- n ) {: idx:n :}
   idx [: DECODE-HELD ;] catch {: code:n :} drop
   code 0 <> if
      code FRAME-FAULT? 0= if code throw then
      code E-WS-TOO-BIG = if CLOSE-TOO-BIG CLOSE-CODE>N exit then
      CLOSE-PROTOCOL CLOSE-CODE>N exit
   then
   idx HEAD-DONE @ 0= if 0 exit then
   idx ORDER-STATUS ;


\ The header is decoded after every pull, so a fault shows in the fewest bytes
\ and a header the input cut short is taken up where it stopped.
: READ-HEADER ( n -- progress ) {: idx:n :}
   begin
      idx HEAD-DONE @ 0 <> if construct progress through exit then
      idx idx HEAD-BUF idx HEAD-U @ idx HEAD-WANT @ idx HEAD-U @ - SPAN:SUB PULL
      {: got:n :}
      got 0= if construct progress late exit then
      got idx HEAD-U +!
      idx HEADER-STATUS {: status:n :}
      status 0 <> if status idx FAILING ! construct progress fault exit then
   again ;


: PAYLOAD ( n -- SPAN:span<u8> ) {: idx:n :}
   idx CONTROL-FRAME? if idx CONTROL-BUF idx F-LEN @ SPAN:TAKE exit then
   idx MSG-BUF idx MSG-U @ idx F-LEN @ SPAN:SUB ;


: READ-PAYLOAD ( n -- progress ) {: idx:n :}
   idx PAY-U @ idx F-LEN @ < if
      idx idx PAYLOAD idx PAY-U @ SPAN:SKIP PULL idx PAY-U +!
   then
   idx PAY-U @ idx F-LEN @ >= if construct progress through exit then
   construct progress late ;


\ The payload is unmasked in one piece, so the key starts at its first byte.
: FRAME-IN ( n -- progress ) {: idx:n :}
   idx READ-HEADER {: head:progress :}
   head THROUGH? 0= if head exit then
   idx READ-PAYLOAD {: body:progress :}
   body THROUGH? 0= if body exit then
   idx F-KEY @ idx PAYLOAD MASK
   construct progress through ;


: MESSAGE$ ( n -- str ) {: idx:n :}
   idx MSG-BUF idx MSG-U @ SPAN:TAKE SPAN:$ ;


: TEXT? ( n -- bool )
   WS-OPCODE:TEXT OPCODE>WIRE = ;


: DELIVER ( n -- ) {: idx:n :}
   idx MESSAGE$
   idx MSG-WIRE @ TEXT? if WS-MESSAGE:TEXT else WS-MESSAGE:BINARY then {: msg :}
   0 idx MSG-U !
   0 idx MSG-WIRE !
   LOCK TASK:GET
   idx msg QUEUE-CALL drop
   UNLOCK ;


\ Text is checked whole, because a scalar may straddle two fragments.
: DATA-IN ( n -- ) {: idx:n :}
   idx F-LEN @ idx MSG-U +!
   idx F-WIRE @ 0 <> if idx F-WIRE @ idx MSG-WIRE ! then
   idx F-FIN @ 0= if exit then
   idx MSG-WIRE @ TEXT? if
      idx MESSAGE$ UTF8:VALID? 0= if idx CLOSE-INVALID-DATA CLOSE-CODE>N PHASE-CLOSED LOCKED-SHUT exit then
   then
   idx DELIVER ;


: PING-IN ( n -- ) {: idx:n :}
   idx HANDLE WS-OPCODE:PONG OPCODE>WIRE idx CONTROL-BUF idx F-LEN @ SPAN:TAKE SPAN:$
   LOCK TASK:GET
   [: SHIP ;] [: UNLOCK ;] finally drop ;


\ The statuses a close frame may carry (section 7.4): those RFC 6455 and the
\ registry define, 1000 to 1014 without the three that are never sent, and the
\ ranges left to libraries and applications, 3000 to 4999.
: WIRE-STATUS? ( n -- bool ) {: code:n :}
   code 3000 >= code 4999 <= and if true exit then
   code 1000 < code 1014 > or if false exit then
   code 1004 < code 1006 > or ;


\ The status the close frame in hand closes the socket under: the one it
\ carries, 1005 when it carries none, and the fault's own status when the
\ payload is half a status, a status no frame may carry, or a reason that is
\ not UTF-8.
: CLOSE-STATUS ( n -- n ) {: idx:n :}
   idx F-LEN @ {: u:n :}
   u 0= if STATUS-NONE exit then
   u CODE-BYTES < if CLOSE-PROTOCOL CLOSE-CODE>N exit then
   idx CONTROL-BUF SPAN:$ STR:DATA CODE-BYTES >str BE@ {: code:n :}
   code WIRE-STATUS? 0= if CLOSE-PROTOCOL CLOSE-CODE>N exit then
   idx CONTROL-BUF CODE-BYTES u CODE-BYTES - SPAN:SUB SPAN:$ UTF8:VALID? 0= if CLOSE-INVALID-DATA CLOSE-CODE>N exit then
   code ;


: TURN ( n -- ) {: idx:n :}
   idx F-WIRE @ WIRE>OPCODE
   MATCH opcode
      continuation OF idx DATA-IN ENDOF
      text OF idx DATA-IN ENDOF
      binary OF idx DATA-IN ENDOF
      close OF idx idx CLOSE-STATUS PHASE-CLOSED LOCKED-SHUT ENDOF
      ping OF idx PING-IN ENDOF
      pong OF ENDOF
   ;MATCH
   idx FRAME-RESET ;


\ The parse ends once a call is out, and takes up again from IN-AT once the
\ read is armed again.
: PARSE ( n -- ) {: idx:n :}
   begin
      idx LOCKED-READING? 0= if exit then
      idx LIVE? 0= if 0 idx IN-U ! exit then
      idx FRAME-IN
      MATCH progress
         through OF idx TURN ENDOF
         late OF exit ENDOF
         fault OF idx idx FAILING @ PHASE-CLOSED LOCKED-SHUT ENDOF
      ;MATCH
   again ;


\ The peer hung up: a closed socket keeps the status it closed under, its
\ unwritten queue dropped; any other is lost.
: HUNG-UP ( n -- ) {: idx:n :}
   LOCK TASK:GET
   idx LIVE? dup if idx LOST else idx CLEAR-OUT then
   UNLOCK
   if idx HANDLE construct loss hung-up REPORT-LOSS then
   idx FINISH ;


: INPUT ( n -- ) {: idx:n :}
   idx LINK @ idx IN @ RX-CAP SPAN:TAKE SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF
         BLEN>N idx IN-U ! 0 idx IN-AT !
         LOCK TASK:GET idx HEARD-NOW UNLOCK
         idx PARSE
      ENDOF
      empty OF ENDOF
      closed OF drop idx HUNG-UP ENDOF
      failed OF TCP4:ERRNO>N construct loss unread idx swap LOSE ENDOF
   ;MATCH ;


: STOP-FLAG? ( -- bool )
   STOPPING @ 0 <> ;


: RUNNING? ( -- bool )
   RUN @
   MATCH run
      idle OF false ENDOF
      starting OF false ENDOF
      running OF true ENDOF
      stopped OF false ENDOF
   ;MATCH ;


\ Under LOCK.
: UNSTARTED? ( -- bool )
   RUN @
   MATCH run
      idle OF true ENDOF
      starting OF true ENDOF
      running OF false ENDOF
      stopped OF false ENDOF
   ;MATCH ;


: WANTED ( n -- n ) {: idx:n :}
   idx QUEUED 0 > if AIO:READABLE AIO:WRITABLE or exit then
   AIO:READABLE ;


\ A socket's poll carries no deadline, so it costs one AIO record: the task's
\ one timer bounds it (BOUND).
: ARM ( n n -- ) {: idx:n mask:n :}
   idx LINK @ TCP4:CONNECTION-FD mask TIME:FOREVER AIO:POLL {: t:AIO:ticket :}
   t idx WAITERS AIO:GROUP+
   t idx TICKET !
   mask idx ARMED ! ;


: TIMER-ARM ( n -- ) {: due:n :}
   due TIME:LEFT AIO:TIMEOUT {: t:AIO:ticket :}
   t TIMER-WAIT WAITERS AIO:GROUP+
   t TIMER !
   due TIMER-DUE ! ;


\ The timer fires by that due, 0 for none: one outstanding for a later due is
\ cancelled first, so at most one is.
: BOUND ( n -- ) {: due:n :}
   due 0= if exit then
   TIMER-DUE @ {: at:n :}
   at 0 <> if
      at due <= if exit then
      TIMER @ UNWAIT
      0 TIMER-DUE !
   then
   due TIMER-ARM ;


\ What SYNC does next with a slot: nothing, since it holds no socket the task
\ serves; parse the bytes read once that many queued bytes are written; lose a
\ socket for that cause; end one a stop gives up on, or one closed with its
\ queue written; arm nothing while its handler call runs; or poll for that
\ mask, with no deadline, the task's timer bounding the wait by that due.
ENUM course
   VARIANT vacant ;VARIANT
   VARIANT unparsed FIELD queued n ;VARIANT
   VARIANT losing FIELD why loss ;VARIANT
   VARIANT given-up ;VARIANT
   VARIANT spent ;VARIANT
   VARIANT held ;VARIANT
   VARIANT waiting FIELD mask n FIELD due n ;VARIANT
;ENUM


\ Under LOCK: an open socket a stop has reached is closed under 1001.
: AWAY ( n -- ) {: idx:n :}
   STOP-AT @ 0 <> idx PHASE @ PHASE-OPEN = and if idx STATUS-AWAY PHASE-CLOSED SHUT then ;


\ The course of a slot whose read is not armed, under LOCK: its queue is
\ written, and lost when it gives up, as a reading slot's is, but nothing is
\ read or parsed.
: HELD ( n -- course ) {: idx:n :}
   idx AWAY
   idx [: STALLED? ;] EXPIRED? if idx QUEUED construct loss stalled construct course losing exit then
   idx QUEUED 0 > STOP-PASSED? and if construct course given-up exit then
   idx QUEUED 0= if construct course held exit then
   AIO:WRITABLE idx DUE construct course waiting ;


\ The slot's course, under LOCK: its phase first, since LINK, IN and HANDLER
\ are the task's to read only once the slot is published, then whether its
\ read is armed.
\ Bytes held unparsed, the ones that rode behind the handshake or behind a
\ message handed on, come next, since no poll reports them. A socket closed
\ with its queue written is spent before it may give up, so a stop's deadline
\ that passed during a call leaves its 1001 the status.
: COURSE ( n -- course ) {: idx:n :}
   idx PHASE-SET? 0= if construct course vacant exit then
   idx READ-ARMED? 0= if idx HELD exit then
   idx IN-U @ 0 > if idx QUEUED construct course unparsed exit then
   idx AWAY
   idx PROBE
   idx PHASE @ PHASE-CLOSED = idx QUEUED 0= and if construct course spent exit then
   idx [: STALLED? ;] EXPIRED? if idx QUEUED construct loss stalled construct course losing exit then
   idx [: UNANSWERED? ;] EXPIRED? if construct loss unanswered-close construct course losing exit then
   idx [: SILENT? ;] EXPIRED? if construct loss unanswered-ping construct course losing exit then
   STOP-PASSED? if construct course given-up exit then
   idx WANTED idx READY-DUE construct course waiting ;


: LOCKED-COURSE ( n -- course )
   LOCK TASK:GET
   [: COURSE ;] [: UNLOCK ;] finally ;


\ A poll is replaced only for another mask: it carries no deadline, since the
\ task's one timer bounds every poll.
: REARM ( n n -- ) {: idx:n mask:n :}
   idx ARMED @ mask = if exit then
   idx DISARM
   idx mask ARM ;


\ What the kernel takes of the queue is written; false when the write failed,
\ which loses the socket.
: WRITTEN? ( n -- bool ) {: idx:n :}
   idx LOCKED-FLUSH
   MATCH TCP4:status
      ok OF true ENDOF
      failed OF TCP4:ERRNO>N construct loss unwritten idx swap LOSE false ENDOF
   ;MATCH ;


\ The slot taken through its course; the due its wait is bounded by, 0 for
\ none. Bytes held unparsed wait while the course finds the queue holding
\ bytes: it is written first, and the next course holds them once the kernel
\ leaves it unwritten. Bytes queued after the course ride ahead of the parse,
\ since only a backed queue holds input.
: SYNC ( n -- n ) {: idx:n :}
   begin
      idx LOCKED-COURSE
      MATCH course
         vacant OF 0 exit ENDOF
         unparsed OF
            0 > if idx WRITTEN? 0= if 0 exit then else idx PARSE then
         ENDOF
         losing OF idx swap LOSE 0 exit ENDOF
         given-up OF idx GIVE-UP 0 exit ENDOF
         spent OF idx FINISH 0 exit ENDOF
         held OF idx DISARM 0 exit ENDOF
         waiting OF swap idx swap REARM exit ENDOF
      ;MATCH
   again ;


\ The numbers every claim so far has answered, as a loop takes them.
: CLAIMED ( -- n n )
   LOCK TASK:GET
   SLOTS POOL:BOUNDS
   UNLOCK ;


\ Every slot taken through its course, and the timer bounding the earliest
\ due among them.
: SYNC-ALL ( -- )
   0 CLAIMED ?do i SYNC SOONER loop BOUND ;


\ The timer fired, so none is outstanding: the slots now due give up, are
\ pinged or are lost, and the timer is armed for the next due.
: FIRED ( -- )
   0 TIMER-DUE !
   SYNC-ALL ;


\ The poll's readiness: room is written to, and anything else is read, which
\ is how an end of stream or an error is learnt, while the slot's read is
\ armed: a queue that holds bytes is written first, and one the kernel leaves
\ unwritten holds the input back. Linux reports a TCP hang-up or error with
\ POLLOUT, so a held slot's write-only poll fails its write and is lost
\ instead of polled again.
: READY ( n n -- ) {: idx:n rev:n :}
   rev AIO:WRITABLE and 0 <> if idx WRITTEN? 0= if exit then then
   rev AIO:WRITABLE invert and 0= if exit then
   LOCK TASK:GET
   idx READING? idx QUEUED idx FLOW @
   UNLOCK {: reading:bool queued:n f:flow :}
   reading 0= if exit then
   queued 0 > if
      f
      MATCH flow
         flowing OF ENDOF
         backed OF exit ENDOF
      ;MATCH
      idx WRITTEN? 0= if exit then
      LOCK TASK:GET idx FLOW @ UNLOCK
      MATCH flow
         flowing OF ENDOF
         backed OF exit ENDOF
      ;MATCH
   then
   idx INPUT ;


\ A poll carries no deadline, so it never times out; the timer bounds the due
\ SYNC answers.
: POLLED ( n AIO:outcome -- ) {: idx:n out :}
   0 idx ARMED !
   out
   MATCH AIO:outcome
      ready OF idx swap READY ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF construct loss unpolled idx swap LOSE ENDOF
   ;MATCH
   idx SYNC BOUND ;


\ The wake stays armed until SERVE leaves, so an ACCEPT that ends while WS
\ is stopping is still heard.
: WOKEN ( -- )
   WAKER AIO:WOKE
   STOP-FLAG? STOP-AT @ 0= and if mono-ns GOODBYE-MS @ TIME:NS-PER-MS * + STOP-AT ! then
   WAKE-ARM
   SYNC-ALL ;


: ANSWER ( n AIO:outcome -- ) {: wait:n out :}
   wait WAKE-WAIT = if out OUTCOME-DROP WOKEN exit then
   wait TIMER-WAIT = if out OUTCOME-DROP FIRED exit then
   wait out POLLED ;


: ANY-SET? ( -- bool )
   LOCK TASK:GET
   false
   SLOTS POOL:BOUNDS ?do i IN-USE? if drop true leave then loop
   LOCK TASK:RELEASE ;


\ Under LOCK: a slot that holds a socket and no handler call is closed and
\ retired, and its task, waiting for a call, is woken to find it retired.
: DISCARD ( n -- ) {: idx:n :}
   idx PHASE-SET? 0= if exit then
   idx READING? 0= if exit then
   idx RUNNER @ {: runner :}
   idx LINK @ TCP4:CLOSE drop
   idx VACATE
   runner
   MATCH nullable
      none OF ENDOF
      some OF TASK:WAKE ENDOF
   ;MATCH ;


\ LEFT is set first, so an ACCEPT has either published its socket for this
\ scan to close or finds LEFT and takes nothing, and a socket's handler call
\ that ends after it closes and retires its slot (LEFT-OFF).
\ AIO's cleanup, registered after this one at the task's first submission,
\ runs first: no ticket is left in WAITERS and no timer outstanding.
: CLEANUP ( -- )
   0 TIMER-DUE !
   LOCK TASK:GET
   1 LEFT !
   SLOTS POOL:BOUNDS
   LOCK TASK:RELEASE
   ?do
      LOCK TASK:GET
      i [: DISCARD ;] [: UNLOCK ;] finally
   loop
   0 STOPPER @ TASK:WAKE ;


\ Each wait ends at a socket's poll, the wake or the timer: the polls carry no
\ deadline, and the task's one timer bounds them. A stop that has emptied
\ every slot ends it.
: SERVING ( -- )
   WAKE-ARM
   SYNC-ALL
   begin
      STOP-AT @ 0 <> ANY-SET? 0= and if exit then
      WAITERS AIO:AWAIT-ANY ANSWER
   again ;


: REPORT-END ( n -- )
   {: code:n :}
   LOG:ERROR s" ws" LOG:LINE
   s" task failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


\ WS's task. A throw from its loop, such as memory the task cannot get, is
\ reported and rethrown, so TASK:THROW@ keeps it and CLEANUP closes every
\ socket: each handshake is then 503 until STOP and START. A halt passes the
\ catch unreported.
: SERVE ( -- )
   [: SERVING ;] catch {: code:n :}
   code 0= if exit then
   code REPORT-END
   code throw ;


: SOLE ( HTTP:request str -- str bool ) {: asked:HTTP:request name:str :}
   asked name HTTP:HEADER-COUNT-OF 1 <> if name STR:DATA 0 >str false exit then
   asked name HTTP:HEADER-OF$ ;


: LISTS? ( HTTP:request str str -- bool )
   {: asked:HTTP:request name:str token:str :}
   asked name SOLE {: v:str found:bool :}
   found 0= if false exit then
   v token HTTP:LIST-HAS? ;


: DECODE-NONCE ( -- n )
   KEY-AT @ KEY-U @ >str NONCE-BUF BASE64:DECODE ;


\ The key is the base64 of sixteen bytes (section 4.2.1), and is kept as it
\ was sent for the accept value. A throw that is not base64's own rejection is
\ not this word's to answer.
: KEY-OK? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" sec-websocket-key" SOLE {: v:str found:bool :}
   found 0= if false exit then
   v STR:LEN NONCE-CHARS <> if false exit then
   v STR:DATA KEY-AT !
   v STR:LEN KEY-U !
   [: DECODE-NONCE ;] catch {: got code:n :}
   code 0= if got NONCE-BYTES = exit then
   code E-BASE64-FIRST > code E-BASE64-LAST < or if code throw then
   false ;


\ An HTTP/1.1 GET (section 4.2.1, item 1). Item 2, exactly one valid Host, the
\ server checks before any handler runs.
: GET-OK? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked HTTP:METHOD$ s" GET" STR:= 0= if false exit then
   asked HTTP:VERSION$ s" HTTP/1.1" STR:= ;


\ 0 for an opening handshake this server accepts, else the HTTP status that
\ rejects it: 426 when all that is wrong is the version (section 4.4).
: VERDICT ( HTTP:request -- n ) {: asked:HTTP:request :}
   asked GET-OK? 0= if 400 exit then
   asked s" upgrade" s" websocket" LISTS? 0= if 400 exit then
   asked s" connection" s" upgrade" LISTS? 0= if 400 exit then
   asked KEY-OK? 0= if 400 exit then
   asked s" sec-websocket-version" SOLE {: v:str found:bool :}
   found 0= if 426 exit then
   v s" 13" STR:= 0= if 426 exit then
   0 ;


: REJECT ( HTTP:response n -- accepted ) {: answer:HTTP:response status:n :}
   status 503 = if
      answer 503 s" websocket_unavailable" s" this server is not accepting WebSockets now" HTTP:ERROR!
      503 WS-ACCEPTED:REJECTED exit
   then
   status 426 = if
      answer s" Upgrade" s" websocket" HTTP:HEADER!
      answer s" Sec-WebSocket-Version" s" 13" HTTP:HEADER!
      answer 426 s" upgrade_required" s" this server speaks WebSocket version 13" HTTP:ERROR!
      426 WS-ACCEPTED:REJECTED exit
   then
   answer 400 s" bad_handshake" s" the request is not a WebSocket opening handshake" HTTP:ERROR!
   400 WS-ACCEPTED:REJECTED ;


: GUID$ ( -- str )
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11" ;


\ The accept value (section 4.2.2), behind the queue.
: ACCEPT-VALUE ( n -- ) {: idx:n :}
   idx CTX-BUF SHA1:START
   idx CTX-BUF KEY-AT @ KEY-U @ >str SHA1:FEED
   idx CTX-BUF GUID$ SHA1:FEED
   idx CTX-BUF SHA1:FINISH idx DIGEST-BUF SHA1:DIGEST!
   idx ACCEPT-CHARS ROOM
   idx DIGEST-BUF SPAN:$ idx OUT @ idx OUT-U @ SPAN:SKIP BASE64:ENCODE idx OUT-U +! ;


\ The 101 answer, first in the queue, its Request-Id the id given. No
\ subprotocol or extension is negotiated, and it carries no header line the
\ handler added to the response.
: SWITCHING ( n str -- ) {: idx:n id:str :}
   idx S\" HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n" QUEUE
   idx S\" Connection: Upgrade\r\nRequest-Id: " QUEUE
   idx id QUEUE
   idx S\" \r\nSec-WebSocket-Accept: " QUEUE
   idx ACCEPT-VALUE
   idx S\" \r\n\r\n" QUEUE ;


\ Under LOCK: a slot claimed for a handshake and opened at once, so its handle
\ is known before ADOPT publishes it; the scans' numbers reach it.
: CLAIM ( -- n )
   SLOTS [type] slot POOL:CLAIM {: idx:n :}
   SLOTS idx POOL:OPEN idx SLOT-OF SLOT-HANDLE !
   PHASE-RESERVED idx PHASE !
   idx ;


\ A reserved slot, or -1 while WS is not running, is stopping or its task has
\ given everything back. A claim SLOTS rejects throws.
: RESERVE ( -- n )
   LOCK TASK:GET
   [: RUNNING? STOP-FLAG? 0= and LEFT @ 0= and if CLAIM else -1 then ;]
   [: UNLOCK ;] finally ;


\ Memory that fails throws with what was made before it in the slot, for
\ GIVE-BACK to give back.
: FILL ( n -- ) {: idx:n :}
   REGION-BYTES NEW-SPAN idx REGION !
   idx OUT-BUF idx OUT !
   idx CLEAR-OUT
   0 idx SENT !
   UNASKED idx ACKED !
   idx FRAME-RESET
   0 idx MSG-U !
   0 idx MSG-WIRE ! ;


: FILL-INPUT ( n str -- n str ) {: idx:n early:str :}
   RX-CAP early STR:LEN max NEW-SPAN idx IN !
   early idx IN @ SPAN:COPY
   0 idx IN-AT !
   early STR:LEN idx IN-U !
   idx early ;


\ Under LOCK: the request's connection taken into the slot and the socket
\ published to the task, open with the 101 queued. An input mapping that fails
\ closes the connection before the throw goes on, so nothing holds it.
: TAKE ( HTTP:request n -- HTTP:request n ) {: asked:HTTP:request idx:n :}
   asked HTTP:TAKE-OVER {: conn:TCP4:connection early:str :}
   idx early [: FILL-INPUT ;] catch {: code:n :} drop drop
   code 0 <> if conn TCP4:CLOSE drop code throw then
   conn idx LINK !
   PHASE-OPEN idx PHASE !
   asked idx ;


\ Under LOCK: takes the connection unless WS is stopping or its task has given
\ everything back, when nobody would serve the socket; true when none taken.
: ADOPT ( HTTP:request n -- bool ) {: asked:HTTP:request idx:n :}
   STOP-FLAG? LEFT @ 0 <> or if true exit then
   asked idx TAKE 2drop
   false ;


: PREPARE ( n str -- n ) {: idx:n id:str :}
   idx FILL
   idx id SWITCHING
   idx ;


\ A slot RESERVE gave out, retired; a STOP waiting for it is told, and the
\ task is poked, since a stopping task ends only once it sees no slot set.
: GIVE-BACK ( n -- )
   LOCK TASK:GET
   VACATE
   STOPPING @ 0 <> if 0 STOPPER @ TASK:WAKE then
   LOCK TASK:RELEASE
   POKE ;


\ What a socket's task found under LOCK: its slot retired; a queued call,
\ now running, with the slot's handler, value and message copied; or nothing.
ENUM turn
   VARIANT retired ;VARIANT
   VARIANT call FIELD q [ socket n message -- ] FIELD arg n FIELD msg message ;VARIANT
   VARIANT idle ;VARIANT
;ENUM


\ Under LOCK: the turn of the task of the socket that handle names.
: NEXT-TURN ( n -- turn ) {: h:n :}
   h CURRENT? 0= if construct turn retired exit then
   h >SLOT {: idx:n :}
   idx CALL-STATE @ CALL-QUEUED <> if construct turn idle exit then
   CALL-RUNNING idx CALL-STATE !
   idx HANDLER @ idx HANDLER-ARG @ idx CALL-MSG @ construct turn call ;


\ The socket's calls in order until its slot is retired, after `closed`, or
\ until it would wait once the server is stopping. A wake comes with each
\ call queued, and the turn is read again after every wait, so none is lost.
: TURNS ( n -- ) {: h:n :}
   begin
      LOCK TASK:GET
      h [: NEXT-TURN ;] [: UNLOCK ;] finally
      MATCH turn
         retired OF exit ENDOF
         call OF h RUN-CALL ENDOF
         idle OF
            HTTP:STOPPING? if exit then
            TASK:WAIT 0 TASK:HALT-UNWIND
         ENDOF
      ;MATCH
   again ;


\ Under LOCK, as the socket's task ends: a slot still its own names no task
\ from here on, so no wake reaches it. Its socket is lost, as a peer's loss
\ loses it, and a call still queued dropped, as DROP-QUEUED drops one; WS's
\ task, poked, closes it and retires the slot, or, once that task has left,
\ the slot is retired here (LEFT-OFF). True when a live socket is lost, not
\ when a stop or the end of WS's task was ending it.
: ABANDON ( n -- bool ) {: h:n :}
   h CURRENT? 0= if false exit then
   h >SLOT {: idx:n :}
   NULLABLE:NONE idx RUNNER !
   idx LIVE? dup if idx LOST then
   STOP-FLAG? LEFT @ 0 <> or 0= and
   idx CALL-STATE @ CALL-FREE <> if idx false CALL-ENDED exit then
   LEFT @ 0 <> if idx LEFT-OFF then ;


: LOCKED-ABANDON ( n -- ) {: h:n :}
   LOCK TASK:GET
   h [: ABANDON ;] [: UNLOCK ;] finally
   POKE
   if h construct loss task-ended REPORT-LOSS then ;


\ The socket's task gives its slot up when it ends, however it ends and
\ before its first turn too: OPEN-SOCKET registers ABANDON on the task's end.
: ABANDON-AT-END ( n -- )
   OWN-HANDLE !
   [: OWN-HANDLE @ LOCKED-ABANDON ;] TASK:SELF TASK:AT-EXIT ;


\ Under LOCK, connection taken: `opened` is queued, for the calling task to
\ run once its route handler has returned, before WS's task sees the slot.
: OPEN-CALL ( [ socket n message -- ] n n -- ) {: q arg:n idx:n :}
   q idx HANDLER !
   arg idx HANDLER-ARG !
   TASK:SELF NULLABLE:SOME idx RUNNER !
   idx WS-MESSAGE:OPENED CALL!
   DELIVERY-OPENING idx DELIVERY ! ;


\ The reserved slot becomes the request's socket, its calls run on this task
\ once the route handler has returned (HTTP:AFTER-TAKE!), or, when WS began
\ stopping since RESERVE, is given back and the request rejected with 503. A
\ throw, from a request already taken or memory it cannot get, gives the slot
\ back before it goes on, so no slot stays reserved and no connection open.
: OPEN-SOCKET ( HTTP:request HTTP:response [ socket n message -- ] n n -- accepted )
   {: asked:HTTP:request answer:HTTP:response q arg:n idx:n :}
   idx HANDLE {: h:n :}
   idx [: answer HTTP:REQUEST-ID$ PREPARE  h ABANDON-AT-END ;] catch
   {: failed:n :} drop
   failed 0 <> if idx GIVE-BACK failed throw then
   LOCK TASK:GET
   [: asked idx ADOPT dup 0= if q arg idx OPEN-CALL then ;] catch
   {: gone err:n :}
   LOCK TASK:RELEASE
   err 0<> if idx GIVE-BACK err throw then
   gone if idx GIVE-BACK answer 503 REJECT exit then
   POKE
   h [: TURNS ;] asked AFTER-TAKE!
   h >SOCKET WS-ACCEPTED:OPEN ;


: PIPE-OPEN ( -- )
   WAKER AIO:WAKER-OPEN
   LOCK TASK:GET
   1 PIPED !
   LOCK TASK:RELEASE ;


\ No poke writes to the pipe once it is closed.
: PIPE-CLOSE ( -- )
   LOCK TASK:GET
   0 PIPED !
   LOCK TASK:RELEASE
   WAKER AIO:WAKER-CLOSE ;


\ When STOP gives up waiting for WS's task and the handler calls.
: STOP-DEADLINE ( -- n )
   GOODBYE-MS @ STOP-MARGIN-MS @ + TIME:NS-PER-MS * mono-ns + ;


\ CLEANUP's hint wakes this, or the deadline ends it; the other hints a stop
\ gets are read past.
: AWAIT-LEFT ( n -- ) {: deadline:n :}
   begin LEFT @ 0 <> if exit then deadline TASK:WAIT-UNTIL 0= until ;


\ Under LOCK: a handshake inside ACCEPT holds a slot.
: RESERVED? ( -- bool )
   false
   SLOTS POOL:BOUNDS ?do
      i IN-USE? if
         i PHASE @ PHASE-RESERVED = if drop true leave then
      then
   loop ;


\ Under LOCK: a slot's call is queued or running.
: CALLING? ( -- bool )
   false
   SLOTS POOL:BOUNDS ?do
      i IN-USE? if
         i CALL-STATE @ CALL-FREE <> if drop true leave then
      then
   loop ;


\ Under LOCK, at one reading of the clock: what STOP still waits for, a
\ handshake inside ACCEPT whatever the time, and a handler call out before
\ the deadline.
: UNGIVEN ( n -- bool bool ) {: deadline:n :}
   RESERVED?
   mono-ns deadline < CALLING? and ;


\ Each handshake inside ACCEPT finds WS stopping and gives its slot back, so
\ none fills a slot once STOP has returned and a START may begin a run.
\ Each handler call ends, retiring its slot once WS's task has left, or is
\ still out at the deadline: a running one holds START off until it ends
\ (CLAIM-START), and STOP drops a queued one (DROP-QUEUED). Only a handshake
\ makes the wait unbounded, ended by GIVE-BACK's hint; a call's wait is
\ bounded by the deadline, so one that passes after UNGIVEN read the clock is
\ a wait of zero.
: AWAIT-GIVEN ( n -- ) {: deadline:n :}
   begin
      LOCK TASK:GET
      deadline UNGIVEN
      LOCK TASK:RELEASE
      swap if drop TASK:WAIT else
         0= if exit then
         deadline TASK:WAIT-UNTIL drop
      then
   again ;


\ Under LOCK, once the task has left: each call still queued is dropped and
\ its slot retired, its connection closed unless FINISH has closed it. The
\ socket's task, woken when the call was queued, finds its slot retired and
\ ends.
: DROP-QUEUED ( -- )
   SLOTS POOL:BOUNDS ?do
      i IN-USE? if
         i CALL-STATE @ CALL-QUEUED = if i false END-CALL then
      then
   loop ;


\ Under LOCK: the end of STOP, with no stopper left to tell.
: STOPPED ( -- )
   DROP-QUEUED
   0 STOPPING !
   construct run stopped RUN ! ;


\ Under LOCK: this task takes the stop, or false on WS's own task, which STOP
\ joins, outside a run or while START still starts it, or when another STOP
\ holds it.
: CLAIM-STOP ( -- bool )
   TASK:SELF WS-TASK = if false exit then
   RUNNING? 0= STOP-FLAG? or if false exit then
   TASK:SELF 0 STOPPER !
   1 STOPPING !
   true ;


\ START's part under LOCK: the config's bounds and the stop's state set for
\ the new run.
: SET-UP ( ^config -- ) {: cfg:^ :}
   cfg WS-CONFIG:PING @ MS>N TIME:NS-PER-MS * PING-NS !
   cfg WS-CONFIG:PONG @ MS>N TIME:NS-PER-MS * PONG-NS !
   cfg WS-CONFIG:STALL @ MS>N TIME:NS-PER-MS * STALL-NS !
   CLOSE-WAIT-MS TIME:NS-PER-MS * CLOSE-WAIT-NS !
   0 STOPPING !
   0 STOP-AT !
   0 LEFT ! ;


\ Under LOCK: this START claims the run, or false while one starts or WS
\ runs, or when a handler call from an earlier run is still out, so a run
\ holds only its own sockets; no slot then has a call queued or running.
: CLAIM-START ( -- bool )
   CALLING? if false exit then
   RUN @
   MATCH run
      idle OF construct run starting RUN ! true ENDOF
      starting OF false ENDOF
      running OF false ENDOF
      stopped OF construct run starting RUN ! true ENDOF
   ;MATCH ;


\ Under LOCK: the run START claimed is running once its task is activated, or
\ idle again when START threw first.
: SETTLE ( n -- ) {: code:n :}
   code 0= if construct run running RUN ! else RUN-IDLE RUN ! then ;


\ CLEANUP is owed from activation, so a task that throws before SERVE still
\ closes what ACCEPT opened, and a registration that fails fails START.
: ACTIVATE-TASK ( -- )
   [: CLEANUP ;] WS-TASK TASK:AT-EXIT
   [: SERVE ;] WS-TASK TASK:ACTIVATE ;


: LAUNCH ( ^config -- ^config ) {: cfg:^ :}
   LOCK TASK:GET
   cfg [: SET-UP ;] [: UNLOCK ;] finally
   TASK:SELF 0 STOPPER !
   PIPE-OPEN
   [: ACTIVATE-TASK ;] catch {: code:n :}
   code 0 <> if PIPE-CLOSE code throw then
   cfg ;


public

\ Ping, pong and stall.
: DEFAULTS ( ^config -- ) {: cfg:^ :}
   30000 >MS cfg WS-CONFIG:PING !
   10000 >MS cfg WS-CONFIG:PONG !
   5000 >MS cfg WS-CONFIG:STALL ! ;


\ While WS runs, or while a handler call an earlier STOP left running is
\ still out, it is E-WS-STATE.
: START ( ^config -- ) {: cfg:^ :}
   LOCK TASK:GET
   CLAIM-START
   LOCK TASK:RELEASE
   0= if E-WS-STATE throw then
   cfg [: LAUNCH ;] catch {: code:n :} drop
   LOCK TASK:GET
   code SETTLE
   LOCK TASK:RELEASE
   code 0 <> if code throw then ;


\ Sends status 1001 to every open socket, closes each once its frames are
\ written or within GOODBYE-MS, tells each handler `closed` once the call it
\ has out, if any, has returned, and joins the task. A socket already
\ closing gets no 1001: it stays closing, and its handler is told its peer's
\ answer, or 1006 once it gives up. STOP waits for WS's task and the handler
\ calls at most GOODBYE-MS and STOP-MARGIN-MS, kills the task if it has not
\ left by then, and returns. A call still running then ends later: its end
\ closes the socket and retires its slot, telling the handler nothing more,
\ and START is E-WS-STATE until it has. A call still queued then is dropped
\ and never runs (DROP-QUEUED). Called inside a handler call, STOP waits out
\ its bound for that call, then returns. A handshake inside ACCEPT is answered
\ 503 and STOP waits for it, however long its task takes to get there. Outside a run or while START still starts it,
\ while another STOP runs, or on WS's own task, it is E-WS-STATE.
: STOP ( -- )
   LOCK TASK:GET
   CLAIM-STOP
   LOCK TASK:RELEASE
   0= if E-WS-STATE throw then
   STOP-DEADLINE {: deadline:n :}
   POKE
   deadline AWAIT-LEFT
   WS-TASK TASK:KILL
   deadline AWAIT-GIVEN
   PIPE-CLOSE
   LOCK TASK:GET
   [: STOPPED ;] [: UNLOCK ;] finally ;


\ Inside a route handler: the request is checked as an opening handshake, that
\ is an HTTP/1.1 GET whose Upgrade names websocket, whose Connection names
\ Upgrade, whose Sec-WebSocket-Key is the base64 of sixteen bytes and whose
\ Sec-WebSocket-Version is 13, each of those four arriving once; the server
\ rejects an HTTP/1.1 request without exactly one valid Host before any handler
\ runs. A handshake that passes takes the connection from the server and `open`
\ carries the socket; WS's task answers 101, and once the route handler has
\ returned, this connection's task calls the handler with the socket, n and
\ `opened`, then every message and, once, `closed`, short of a STOP that
\ passes its bound or this task's end (message), each call with n, so
\ whatever the handler does for `opened`, such as recording the socket under
\ n, precedes every message. A peer gone without a close is found by ping
\ (config). A handshake that does not pass is answered 400, or 426 naming
\ version 13, and one while WS is stopping, after its task has ended or once
\ a STOP has ended its run, 503, through the response once the route handler
\ returns, and `rejected` carries that status: no socket exists for it, and n
\ is not kept. Origin is the route handler's to check before it accepts.
\ Before the first START, while a START still starts WS or after one that
\ threw starting it, it is E-WS-STATE.
: ACCEPT ( HTTP:request HTTP:response [ socket n &message -- ] n -- accepted )
   {: asked:HTTP:request answer:HTTP:response q arg:n :}
   LOCK TASK:GET
   UNSTARTED?
   LOCK TASK:RELEASE
   if E-WS-STATE throw then
   asked VERDICT {: status:n :}
   status 0 <> if answer status REJECT exit then
   RESERVE {: idx:n :}
   idx 0 < if answer 503 REJECT exit then
   asked answer q arg idx OPEN-SOCKET ;


\ SEND-TEXT, SEND-BINARY and CLOSE may be called from any task, the handler
\ included: each appends whole frames to the socket's queue under LOCK and pokes
\ the wake pipe, so a sender never waits for the peer. No frame is refused for
\ its own size or for what is queued before it. A send on a socket closing,
\ closed or gone is E-WS-CLOSED, and text that is not UTF-8 is E-WS-TEXT
\ before anything is queued (section 5.6).
: SEND-TEXT ( socket str -- ) {: sock s:str :}
   s UTF8:VALID? 0= if E-WS-TEXT throw then
   sock SOCKET>N WS-OPCODE:TEXT OPCODE>WIRE s SEND ;


: SEND-BINARY ( socket str -- ) {: sock s:str :}
   sock SOCKET>N WS-OPCODE:BINARY OPCODE>WIRE s SEND ;


\ Starts the closing handshake under that status, from any task: the close
\ frame is queued, nothing may be sent behind it, and the handler goes on
\ receiving until the peer's close arrives, or for the 5 s the config's doc
\ counts. A socket already closing or closed, or gone, is left as it is. A
\ status no frame may carry is E-WS-CODE.
: CLOSE ( socket n -- ) {: sock code:n :}
   code WIRE-STATUS? 0= if E-WS-CODE throw then
   sock SOCKET>N {: h:n :}
   LOCK TASK:GET
   h code [: CLOSE-SHUT ;] [: UNLOCK ;] finally
   POKE ;

;package
