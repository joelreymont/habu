\ tcp4.f - IPv4 stream sockets through OS-SOCKET's calls; no protocol,
\ framing, name resolution or connection policy. Every connection this
\ module makes is non-blocking.
\ STORAGE CLASS. TASK-LOCAL: the endpoint storage is three task-local slots; the
\ payload spans the transfers take are caller-owned.
require src/lib/error.f
require src/lib/type/deftype.f
require src/lib/adt/option.f
require src/lib/number/types.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/le.f
require src/lib/fd.f
require src/lib/os-socket.f
require src/lib/time.f

package TCP4
public

DEFTYPE ADDRESS
DEFTYPE PORT
DEFTYPE LISTENER
DEFTYPE CONNECTION
DEFTYPE ERRNO

ENUM direction receiving sending both ;ENUM

SUMTYPE bind-result
   VARIANT bound listener ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE adopt-result
   VARIANT adopted listener ;VARIANT
   VARIANT unfit str ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE connect-result
   VARIANT connected connection ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE accept-result
   VARIANT accepted connection address port ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

\ Why an ACCEPT failed, as >ACCEPT-FAULT classifies its errno. `aborted`: the
\ pending connection failed before accept took it, so the next one may succeed
\ at once. `starved`: the process or the system is out of descriptors, buffers
\ or memory, which a closed descriptor or freed memory may relieve. `broken`:
\ anything else, such as a listener that is no longer a listening socket.
ENUM accept-fault aborted starved broken ;ENUM

SUMTYPE endpoint-result
   VARIANT endpoint address port ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE status
   VARIANT ok ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

\ One transfer's outcome. `closed` carries the bytes delivered into the caller's
\ buffer before the peer's end of stream, which READ-EXACT reports as a partial;
\ it and a zero-byte request are the only ways a transfer answers zero bytes.
SUMTYPE read-result
   VARIANT data NUMBER:byte-len ;VARIANT
   VARIANT closed NUMBER:byte-len ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE try-read-result
   VARIANT data NUMBER:byte-len ;VARIANT
   VARIANT closed NUMBER:byte-len ;VARIANT
   VARIANT empty ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE ready-result
   VARIANT ready ;VARIANT
   VARIANT idle ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

\ One send slice's outcome. `moved` carries the bytes the OS accepted, at least
\ one and no more than the span; `empty` says there was no room, for SEND-SLICE
\ even once a wait of SEND-SLICE-MS for some had ended; `failed` carries the
\ errno.
ENUM slice-result
   VARIANT moved FIELD sent NUMBER:byte-len ;VARIANT
   VARIANT empty ;VARIANT
   VARIANT failed FIELD cause errno ;VARIANT
;ENUM

\ A socket that exists but is connected to nothing yet. It is a `connection`
\ because that is what it becomes and what closes it; until something connects
\ it, reading or writing it is the OS's ENOTCONN.
SUMTYPE socket-result
   VARIANT opened connection ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

\ How many bytes one of a connection's two queues holds, as the OS counts them.
SUMTYPE queue-result
   VARIANT queued NUMBER:byte-len ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

E-TCP4-OPERAND constant E-OPERAND
E-TCP4-RESULT constant E-RESULT

\ The longest a send slice waits for room. A slice returns within this and two
\ sends that never wait, so this is also how long WRITE goes between looks at a
\ halt while the peer takes nothing.
100 constant SEND-SLICE-MS

private

EXPORT OS-SOCKET:RESET-AT-CLOSE

$10 constant SOCKADDR-BYTES
$FFFF constant MAX-PORT
$FFFFFFFF constant MAX-ADDRESS
$7FFFF000 constant MAX-TRANSFER    \ Linux transfers at most this many bytes per call.
$19 constant POLL-DONE             \ POLLIN|POLLERR|POLLHUP: a read will not block.
$01 constant POLLIN                \ a receive will not block, on both.
$04 constant POLLOUT               \ a send will not block, on both.
\ Linux raises POLLHUP on a peer's FIN only once this end has shut too, and
\ POLLRDHUP only when asked for; macOS raises POLLHUP only through POLLIN's read filter.
: HANG-EVENTS ( -- n ) HB-TARGET-LINUX? if $2001 else $01 then ;   \ POLLIN, with POLLRDHUP on Linux.
: HANG-BITS ( -- n ) HB-TARGET-LINUX? if $2038 else $38 then ;   \ POLLERR|POLLHUP|POLLNVAL, with POLLRDHUP on Linux.
$7FFFFFFFFFFFFFFF constant NO-DEADLINE   \ a mono-ns deadline that never passes.
1 constant SOCK-STREAM
\ Errno values the same on macOS and Linux (asm-generic/errno-base.h).
9 constant EBADF
12 constant ENOMEM
23 constant ENFILE
24 constant EMFILE

\ Endpoint storage is per task: a $10 sockaddr_in, a $04 socklen_t and the
\ $08 bytes a socket option is set from, raw bytes the kernel reads and
\ fills. Calls must not nest within one task; readers sharing a connection
\ coordinate themselves.
$10 TASK:+USERS SOCKADDR-SLOT u8
4 TASK:+USERS ADDRLEN-SLOT u8
8 TASK:+USERS OPTION-SLOT u8
: SOCKADDR ( -- ^u8 ) 0 SOCKADDR-SLOT ;
: ADDRLEN ( -- ^u8 ) 0 ADDRLEN-SLOT ;
: OPTION ( -- ^u8 ) 0 OPTION-SLOT ;

CAST: BLEN>N ( NUMBER:byte-len -- n )
\ Each caller has shown the cell nonnegative.
CAST: N>BLEN ( n -- NUMBER:byte-len )


: WITHIN-RANGE ( n n n -- ) {: value:n minimum:n maximum:n :}
   value minimum < value maximum > or if E-OPERAND throw then ;


: LENGTH ( n -- NUMBER:byte-len )
   NUMBER:BYTE-LEN MATCH option
      none OF E-OPERAND throw ENDOF
      some OF ENDOF
   ;MATCH ;


: BE16! ( n ^u8 -- ) {: value:n target :}
   value 8 rshift >U8 target c! value >U8 target $01 + c! ;


: BE16@ ( ^u8 -- n ) {: source :}
   source c@ 8 lshift source $01 + c@ or ;


: BE32! ( n ^u8 -- ) {: value:n target :}
   value 16 rshift target BE16! value target $02 + BE16! ;


: BE32@ ( ^u8 -- n ) {: source :}
   source BE16@ 16 lshift source $02 + BE16@ or ;


: CLEAR-ENDPOINT ( -- )
   SOCKADDR-BYTES 0 do 0 SOCKADDR i + c! loop ;


: ENDPOINT! ( address port -- ) {: address:address port:port :}
   CLEAR-ENDPOINT
   2 SOCKADDR-BYTES SOCKADDR OS-SOCKET:FAMILY!
   port PORT>N SOCKADDR $02 + BE16!
   address ADDRESS>N SOCKADDR $04 + BE32! ;


: ENDPOINT-OUTPUT ( -- )
   CLEAR-ENDPOINT SOCKADDR-BYTES ADDRLEN LE:U32! ;


: ENDPOINT@ ( -- address port )
   SOCKADDR $04 + BE32@ >ADDRESS SOCKADDR $02 + BE16@ >PORT ;


: SHUT-CODE ( direction -- n )
   MATCH direction
      receiving OF OS-SOCKET:SHUT-RD ENDOF
      sending OF OS-SOCKET:SHUT-WR ENDOF
      both OF OS-SOCKET:SHUT-RDWR ENDOF
   ;MATCH ;


: LAST-ERROR ( -- errno )
   OS-SOCKET:ERRNO >ERRNO ;


: INTERRUPTED? ( errno -- bool )
   ERRNO>N FD:EINTR# = ;


: WOULD-BLOCK? ( errno -- bool )
   ERRNO>N FD:EAGAIN# = ;


: SOCKET-RAW ( -- n )
   2 OS-SOCKET:STREAM-TYPE 0 OS-SOCKET:SOCKET ;


: BIND-RAW ( n -- n ) {: fd:n :}
   fd SOCKADDR SOCKADDR-BYTES >str OS-SOCKET:BIND ;


: LISTEN-OPTION-RAW ( n -- n ) {: fd:n :}
   1 OPTION LE:U32!
   fd OS-SOCKET:SOL-SOCKET OS-SOCKET:LISTEN-OPTION OPTION 4 >str
   OS-SOCKET:OPTION! ;


: LISTEN-RAW ( n n -- n )
   OS-SOCKET:LISTEN ;


: ACCEPT-RAW ( n -- n ) {: fd:n :}
   fd SOCKADDR ADDRLEN OS-SOCKET:ACCEPT ;


: CONNECT-RAW ( n -- n ) {: fd:n :}
   fd SOCKADDR SOCKADDR-BYTES >str OS-SOCKET:CONNECT ;


: LOCAL-RAW ( n -- n ) {: fd:n :}
   fd SOCKADDR ADDRLEN OS-SOCKET:LOCAL-NAME ;


: RECEIVE-RAW ( n str -- n ) {: fd:n bytes:str :}
   fd bytes STR:DATA bytes STR:LEN 0 OS-SOCKET:RECEIVE ;


HB-TARGET-WINDOWS? 0= [if]
: SEND-RAW ( n str -- n ) {: fd:n bytes:str :}
   fd bytes OS-SOCKET:MSG-NOSIGNAL OS-SOCKET:SEND ;
[then]
\ Winsock takes a whole non-blocking send whatever SO_SNDBUF holds, so
\ each send offers it SO_SNDBUF bytes at most; an SO_SNDBUF of 0, no
\ buffer, caps nothing.
HB-TARGET-WINDOWS? [if]
: SEND-BUFFER ( n -- n ) {: fd:n :}
   4 ADDRLEN LE:U32!
   fd OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-SNDBUF OPTION ADDRLEN
   OS-SOCKET:OPTION@ dup 0 < if exit then
   drop OPTION LE:U32@ ;

: SEND-RAW ( n str -- n ) {: fd:n bytes:str :}
   fd SEND-BUFFER dup 0 < if exit then {: cap:n :}
   bytes STR:LEN {: len:n :}
   cap 0<> if len cap min else len then {: most:n :}
   fd bytes STR:DATA most >str
   OS-SOCKET:MSG-NOSIGNAL OS-SOCKET:SEND ;
[then]


: SHUTDOWN-RAW ( n n -- n )
   OS-SOCKET:SHUTDOWN ;


: CLOSE-RAW ( n -- n )
   dup >FD AIO:FORGET OS-SOCKET:CLOSE ;


: BIND-FAILED ( n -- bind-result ) {: fd:n :}
   LAST-ERROR fd CLOSE-RAW drop TCP4-BIND--RESULT:FAILED ;


\ The SOL_SOCKET option's int into OPTION.
: OPTION-RAW ( n n -- n ) {: fd:n name:n :}
   4 ADDRLEN LE:U32!
   fd OS-SOCKET:SOL-SOCKET name OPTION ADDRLEN OS-SOCKET:OPTION@ ;


\ The family of the sockaddr in SOCKADDR: a u8 after macOS's length byte.
: FAMILY@ ( -- n )
   HB-TARGET-MACOS? if SOCKADDR 1+ c@ exit then
   SOCKADDR LE:U16@ ;


: UNFIT ( str -- adopt-result )
   TCP4-ADOPT--RESULT:UNFIT ;


\ A failed first look at the descriptor, as ADOPT answers it.
: UNOPENED ( -- adopt-result )
   LAST-ERROR {: cause:errno :}
   cause ERRNO>N EBADF = if s" a descriptor that is not open" UNFIT exit then
   cause ERRNO>N OS-SOCKET:ENOTSOCK = if
      s" a descriptor that is not a socket" UNFIT exit
   then
   cause TCP4-ADOPT--RESULT:FAILED ;


: ADOPT-IPV4 ( n -- adopt-result ) {: fd:n :}
   ENDPOINT-OUTPUT fd LOCAL-RAW 0 < if
      LAST-ERROR TCP4-ADOPT--RESULT:FAILED exit
   then
   FAMILY@ 2 <> if s" a socket that is not IPv4" UNFIT exit then
   fd >FD FD:FD-CLOEXEC!
   fd >LISTENER TCP4-ADOPT--RESULT:ADOPTED ;


: RC>STATUS ( n -- status )
   0 < if LAST-ERROR TCP4-STATUS:FAILED else TCP4-STATUS:OK then ;


: QUEUED ( n -- queue-result )
   0 < if LAST-ERROR TCP4-QUEUE--RESULT:FAILED exit then
   OPTION LE:U32@ N>BLEN TCP4-QUEUE--RESULT:QUEUED ;


\ POLLERR and POLLHUP both mean a read returns at once, with the end of stream or
\ the error as its answer, so they are readiness and not a failure.
: REVENTS>READY ( n -- ready-result )
   POLL-DONE and 0 <> if TCP4-READY--RESULT:READY exit then
   TCP4-READY--RESULT:IDLE ;


\ The deadline is the poll's own, so a signal does not cut the wait short; a
\ zero timeout still answers `ready` for a descriptor already ready.
: WAIT-READY ( n ms -- ready-result ) {: fd:n timeout:ms :}
   fd >FD AIO:READABLE timeout AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF REVENTS>READY ENDOF
      timed-out OF TCP4-READY--RESULT:IDLE ENDOF
      rejected OF >ERRNO TCP4-READY--RESULT:FAILED ENDOF
   ;MATCH ;


\ Blocks until a receive on the descriptor will not wait - there is data, the
\ end of stream, or an error the receive reports - which is `ok`. A signal
\ restarts the wait; any other rejection is `failed` with its errno.
: DATA-READY ( n -- status ) {: fd:n :}
   begin
      fd POLLIN TIME:FOREVER MS>N OS-SOCKET:POLL nip {: rc:n :}
      rc 0 >= if TCP4-STATUS:OK exit then
      rc negate FD:EINTR# <> if rc negate >ERRNO TCP4-STATUS:FAILED exit then
   again ;


\ A stream read of zero bytes is the peer's orderly end of stream, never an
\ empty message, so a zero-byte request answers `data` at once without one.
: TRY-CHUNK ( n str -- try-read-result ) {: fd:n bytes:str :}
   bytes STR:LEN 0= if 0 N>BLEN TCP4-TRY--READ--RESULT:DATA exit then
   begin
      fd bytes RECEIVE-RAW dup 0 > if N>BLEN TCP4-TRY--READ--RESULT:DATA exit then
      0= if 0 N>BLEN TCP4-TRY--READ--RESULT:CLOSED exit then
      LAST-ERROR dup WOULD-BLOCK? if drop TCP4-TRY--READ--RESULT:EMPTY exit then
      dup INTERRUPTED? 0= if TCP4-TRY--READ--RESULT:FAILED exit then drop
   again ;


\ One receive, tried again after a wait for data while there is nothing to
\ receive yet, so a read on a non-blocking connection still blocks until the
\ stream answers.
: READ-CHUNK ( n str -- read-result ) {: fd:n bytes:str :}
   begin
      fd bytes TRY-CHUNK
      MATCH try-read-result
         data OF TCP4-READ--RESULT:DATA exit ENDOF
         closed OF TCP4-READ--RESULT:CLOSED exit ENDOF
         empty OF ENDOF
         failed OF TCP4-READ--RESULT:FAILED exit ENDOF
      ;MATCH
      fd DATA-READY
      MATCH status
         ok OF ENDOF
         failed OF TCP4-READ--RESULT:FAILED exit ENDOF
      ;MATCH
   again ;


: EXACT-STEP ( n connection ^u8 NUMBER:byte-len -- read-result )
   {: got:n conn:connection bytes want:NUMBER:byte-len :}
   conn CONNECTION>N bytes got + want BLEN>N got - >str READ-CHUNK ;


\ One send that never waits: `moved`, `empty` when there was no room, or
\ `failed`. A zero-byte request is `moved` with none, at once. An interrupt
\ retries it until the mono-ns deadline has passed and is `empty` after that,
\ so no retry carries a slice past it; NO-DEADLINE retries every interrupt.
: SEND-BY ( n str n -- slice-result ) {: fd:n bytes:str deadline:n :}
   bytes STR:LEN 0= if 0 N>BLEN TCP4-SLICE--RESULT:MOVED exit then
   begin
      fd bytes SEND-RAW
      dup 0 >= if N>BLEN TCP4-SLICE--RESULT:MOVED exit then drop
      LAST-ERROR dup WOULD-BLOCK? if drop TCP4-SLICE--RESULT:EMPTY exit then
      dup INTERRUPTED? 0= if TCP4-SLICE--RESULT:FAILED exit then drop
      mono-ns deadline > if TCP4-SLICE--RESULT:EMPTY exit then
   again ;


: SEND-SPAN ( n -- n )
   MAX-TRANSFER min ;


\ Blocks until a send on the descriptor will not wait - there is room, or an
\ error the send reports - which is `ready`, or the mono-ns deadline passes,
\ `idle`. A signal restarts the wait with what is left of it, so none stretches
\ it; any other rejection is `failed` with its errno.
: ROOM-BY ( n n -- ready-result ) {: fd:n deadline:n :}
   begin
      fd POLLOUT deadline TIME:LEFT MS>N OS-SOCKET:POLL nip {: rc:n :}
      rc 0 > if TCP4-READY--RESULT:READY exit then
      rc 0= if TCP4-READY--RESULT:IDLE exit then
      rc negate FD:EINTR# <> if rc negate >ERRNO TCP4-READY--RESULT:FAILED exit then
      deadline mono-ns <= if TCP4-READY--RESULT:IDLE exit then
   again ;


: AFTER-ROOM ( n str n -- slice-result ) {: fd:n bytes:str deadline:n :}
   fd deadline ROOM-BY
   MATCH ready-result
      ready OF fd bytes deadline SEND-BY ENDOF
      idle OF fd bytes deadline SEND-BY ENDOF
      failed OF TCP4-SLICE--RESULT:FAILED ENDOF
   ;MATCH ;


: ACCEPT-LOOP ( n -- accept-result ) {: fd:n :}
   begin
      ENDPOINT-OUTPUT fd ACCEPT-RAW dup 0 >= if
         >CONNECTION ENDPOINT@ TCP4-ACCEPT--RESULT:ACCEPTED exit
      then drop
      LAST-ERROR dup WOULD-BLOCK? if
         drop fd TIME:FOREVER WAIT-READY
         MATCH ready-result
            ready OF ENDOF
            idle OF ENDOF
            failed OF TCP4-ACCEPT--RESULT:FAILED exit ENDOF
         ;MATCH
      else
         dup INTERRUPTED? 0= if TCP4-ACCEPT--RESULT:FAILED exit then drop
      then
   again ;


\ An errno Linux's accept(2) passes on from the pending connection, not the
\ listener, and says to treat like EAGAIN and retry, by its Linux number
\ (asm-generic/errno.h), which names another errno on macOS: ENONET 64, EPROTO
\ 71, ENOPROTOOPT 92, EOPNOTSUPP 95, ENETDOWN 100, ENETUNREACH 101, EHOSTDOWN
\ 112, EHOSTUNREACH 113.
: LINUX-PENDING? ( n -- bool ) {: code:n :}
   code 64 = code 71 = or code 92 = or code 95 = or
   code 100 = or code 101 = or code 112 = or code 113 = or ;


: ACCEPT-ABORTED? ( n -- bool ) {: code:n :}
   code OS-SOCKET:ECONNABORTED = if true exit then
   HB-TARGET-LINUX? if code LINUX-PENDING? exit then
   false ;


: ACCEPT-STARVED? ( n -- bool ) {: code:n :}
   code EMFILE = code ENFILE = or
   code OS-SOCKET:ENOBUFS = or code ENOMEM = or ;


\ The address and port descriptor n's own end is bound to (getsockname).
: LOCAL-ENDPOINT ( n -- endpoint-result )
   ENDPOINT-OUTPUT
   LOCAL-RAW 0 < if LAST-ERROR TCP4-ENDPOINT--RESULT:FAILED
   else ENDPOINT@ TCP4-ENDPOINT--RESULT:ENDPOINT then ;


public


\ A numeric IPv4 address, e.g. $7F000001 for 127.0.0.1. Address zero binds every
\ local IPv4 interface.
: ADDRESS ( n -- address )
   dup 0 MAX-ADDRESS WITHIN-RANGE >ADDRESS ;


: PORT ( n -- port )
   dup 0 MAX-PORT WITHIN-RANGE >PORT ;


\ A span's length for the reads below.
: TRANSFER-BYTES ( n -- NUMBER:byte-len )
   LENGTH ;


: RECEIVING ( -- direction )
   construct direction receiving ;


: SENDING ( -- direction )
   construct direction sending ;


: BOTH ( -- direction )
   construct direction both ;


\ BIND returns an owned listener; the caller closes it exactly once. Port zero
\ asks the OS for an ephemeral port, which LOCAL then reports. A listener
\ starts blocking; on Windows an AIO wait on it (PENDING?, PENDING-WITHIN?, a
\ poll of LISTENER-FD) leaves it non-blocking, as WSAEventSelect leaves every
\ socket it selects, and ACCEPT waits whatever the mode.
: BIND ( address port -- bind-result )
   ENDPOINT! SOCKET-RAW dup 0 < if drop LAST-ERROR TCP4-BIND--RESULT:FAILED exit then
   {: fd:n :}
   fd LISTEN-OPTION-RAW 0 < if fd BIND-FAILED exit then
   fd BIND-RAW 0 < if fd BIND-FAILED exit then
   fd >LISTENER TCP4-BIND--RESULT:BOUND ;


\ The listening IPv4 stream socket open on descriptor n, as a listener the
\ caller owns, close-on-exec; `unfit` names what n is instead.
: ADOPT ( n -- adopt-result ) {: fd:n :}
   fd OS-SOCKET:SO-TYPE OPTION-RAW 0 < if UNOPENED exit then
   OPTION LE:U32@ SOCK-STREAM <> if
      s" a socket that is not a stream" UNFIT exit
   then
   fd OS-SOCKET:SO-ACCEPTCONN OPTION-RAW 0 < if
      LAST-ERROR TCP4-ADOPT--RESULT:FAILED exit
   then
   OPTION LE:U32@ 0= if s" a socket that is not listening" UNFIT exit then
   fd ADOPT-IPV4 ;


: LISTEN ( listener n -- status ) {: lis:listener backlog:n :}
   lis LISTENER>N backlog LISTEN-RAW RC>STATUS ;


: LOCAL ( listener -- endpoint-result )
   LISTENER>N LOCAL-ENDPOINT ;


\ The connection's own end: for one CONNECT made, the port the OS chose, which
\ the listener's ACCEPT answers as the peer's.
: CONNECTION-LOCAL ( connection -- endpoint-result )
   CONNECTION>N LOCAL-ENDPOINT ;


\ Blocks until a connection arrives, whatever the listener's mode: on a
\ non-blocking listener, such as one an AIO wait has selected on Windows, it
\ waits in the task's AIO queue. The accepted connection is owned by the
\ caller and closed separately from the listener.
: ACCEPT ( listener -- accept-result )
   LISTENER>N ACCEPT-LOOP ;


: >ACCEPT-FAULT ( errno -- accept-fault )
   ERRNO>N {: code:n :}
   code ACCEPT-ABORTED? if construct accept-fault aborted exit then
   code ACCEPT-STARVED? if construct accept-fault starved exit then
   construct accept-fault broken ;


\ Blocks until the handshake completes or the OS fails it. An interrupted
\ CONNECT is `failed` with EINTR and its socket closed, because Linux goes on
\ completing that connection asynchronously. The connection turns non-blocking
\ only once connected, so the connect itself still blocks and answers the
\ rejection.
: CONNECT ( address port -- connect-result )
   ENDPOINT! SOCKET-RAW dup 0 < if drop LAST-ERROR TCP4-CONNECT--RESULT:FAILED exit then
   {: fd:n :}
   fd CONNECT-RAW 0 < if LAST-ERROR fd CLOSE-RAW drop TCP4-CONNECT--RESULT:FAILED exit then
   fd OS-SOCKET:NONBLOCK
   fd >CONNECTION TCP4-CONNECT--RESULT:CONNECTED ;


\ One partial read of up to capacity bytes, waiting in poll(2) on the task's own
\ thread, with no AIO or deadline, until the stream answers. The caller owns
\ the writable span. `closed` carries zero bytes.
: READ ( connection ^u8 NUMBER:byte-len -- read-result )
   {: conn:connection bytes capacity:NUMBER:byte-len :}
   conn CONNECTION>N bytes capacity BLEN>N >str READ-CHUNK ;


\ One receive of up to capacity bytes that never waits: `empty` when the stream
\ has nothing to answer yet, so one task can serve many connections from its own
\ readiness loop even where the OS reports readiness spuriously, as Linux may.
\ The caller owns the writable span. `closed` carries zero bytes. The connection
\ must be non-blocking.
: TRY-READ ( connection ^u8 NUMBER:byte-len -- try-read-result )
   {: conn:connection bytes capacity:NUMBER:byte-len :}
   conn CONNECTION>N bytes capacity BLEN>N >str TRY-CHUNK ;


\ Blocks until the whole span is filled. An end of stream before that is
\ `closed` carrying the bytes already written into the span.
: READ-EXACT ( connection ^u8 NUMBER:byte-len -- read-result )
   {: conn:connection bytes want:NUMBER:byte-len :}
   0
   begin
      dup want BLEN>N < 0= if drop want TCP4-READ--RESULT:DATA exit then
      dup conn bytes want EXACT-STEP
      MATCH read-result
         data OF BLEN>N + ENDOF
         closed OF drop N>BLEN TCP4-READ--RESULT:CLOSED exit ENDOF
         failed OF swap drop TCP4-READ--RESULT:FAILED exit ENDOF
      ;MATCH
   again ;


\ Part of the span, within SEND-SLICE-MS and two sends that never wait, whatever
\ the peer does: a send; when it finds no room, a wait of SEND-SLICE-MS at most
\ for some, then one more send, made whether or not the wait saw room, as
\ poll(2) reports room later than a send finds it (a Linux unix stream socket
\ only once three quarters of its send buffer is free). `moved` carries the
\ bytes the OS took, at most what one call moves of a longer span; `empty` says
\ the last send found no room; `failed` carries the errno. An interrupt retries
\ a send or the rest of the wait, never past the slice. The bound holds on every
\ connection this module makes (ACCEPT, CONNECT, SOCKET), each non-blocking.
\ >CONNECTION sets no flag, so on a descriptor made elsewhere it holds once the
\ descriptor's owner has set O_NONBLOCK; a send on a blocking one waits in the
\ kernel for as long as the peer takes. Nothing here pauses or weighs a bound;
\ a caller writing a span in slices does both between them.
: SEND-SLICE ( connection str -- slice-result )
   {: conn:connection bytes:str :}
   bytes STR:LEN SEND-SPAN {: span:n :}
   conn CONNECTION>N {: fd:n :}
   mono-ns SEND-SLICE-MS TIME:NS-PER-MS * + {: deadline:n :}
   fd bytes STR:DATA span >str deadline SEND-BY
   MATCH slice-result
      moved OF TCP4-SLICE--RESULT:MOVED ENDOF
      empty OF fd bytes STR:DATA span >str deadline AFTER-ROOM ENDOF
      failed OF TCP4-SLICE--RESULT:FAILED ENDOF
   ;MATCH ;


\ One send of the span's first MAX-TRANSFER bytes at most that never waits:
\ `moved` carries the bytes the OS took, `empty` says there was no room, and
\ `failed` carries the errno. The connection must be non-blocking.
: TRY-SEND ( connection str -- slice-result )
   {: conn:connection bytes:str :}
   bytes STR:LEN SEND-SPAN {: span:n :}
   conn CONNECTION>N bytes STR:DATA span >str NO-DEADLINE SEND-BY ;


\ Blocks until every byte is accepted by the OS, which is not delivery. A failed
\ write may have transmitted part of the span; the stream is then unusable.
\ Every send slice that leaves bytes to send ends in a TASK:PAUSE, where a halt
\ ends the task, whether it moved some or none: a peer that takes a few bytes in
\ every slice holds the write for as long as it reads, but not past a halt.
: WRITE ( connection str -- status )
   {: conn:connection bytes:str :}
   0
   begin {: sent:n :}
      conn bytes STR:DATA sent + bytes STR:LEN sent - >str SEND-SLICE
      MATCH slice-result
         moved OF BLEN>N sent + ENDOF
         empty OF sent ENDOF
         failed OF TCP4-STATUS:FAILED exit ENDOF
      ;MATCH
      dup bytes STR:LEN >= if drop TCP4-STATUS:OK exit then
      TASK:PAUSE
   again ;


\ Turns Nagle's algorithm off (true) or back on (false), so a small send leaves
\ at once instead of waiting for the previous segment's acknowledgement.
: NODELAY! ( connection bool -- status ) {: conn:connection on:bool :}
   on if 1 else 0 then OPTION LE:U32!
   conn CONNECTION>N OS-SOCKET:IPPROTO-TCP OS-SOCKET:TCP-NODELAY OPTION 4 >str
   OS-SOCKET:OPTION! RC>STATUS ;


: UNREAD ( connection -- queue-result )
   CONNECTION>N {: fd:n :}
   fd OS-SOCKET:FIONREAD OPTION OS-SOCKET:QUEUED QUEUED ;


\ Winsock reports no count of bytes written and not yet acknowledged.
HB-TARGET-WINDOWS? 0= [if]
\ The bytes this end has written that the connection still holds, unsent or
\ sent and not yet acknowledged: Darwin's SO_NWRITE, Linux's SIOCOUTQ.
: UNSENT ( connection -- queue-result )
   CONNECTION>N {: fd:n :}
   HB-TARGET-MACOS? if
      4 ADDRLEN LE:U32!
      fd OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-NWRITE OPTION ADDRLEN
      OS-SOCKET:OPTION@ QUEUED exit
   then
   fd OS-SOCKET:SIOCOUTQ OPTION OS-SOCKET:QUEUED QUEUED ;
[then]


\ Answers whether a READ would return at once. `ready` includes the end of
\ stream and a failed connection, whose answers the following READ reports.
: READABLE? ( connection -- ready-result )
   CONNECTION>N 0 >MS WAIT-READY ;


\ True once the peer has closed its side of the connection or the connection
\ has failed, whatever it left unread. One poll that never waits; it takes no byte.
: HUNG-UP? ( connection -- bool )
   CONNECTION>N {: fd:n :}
   begin
      fd HANG-EVENTS 0 OS-SOCKET:POLL {: revents:n rc:n :}
      rc 0 > if revents HANG-BITS and 0<> exit then
      rc 0= if false exit then
      rc negate FD:EINTR# <> if E-RESULT throw then
   again ;


\ Waits in the task's own AIO queue until the stream would answer a READ or
\ the deadline passes, which is `idle`: at ms 0 it checks once, at a negative
\ ms it waits with no deadline.
: READABLE-WITHIN? ( connection ms -- ready-result )
   {: conn:connection timeout:ms :}
   conn CONNECTION>N timeout WAIT-READY ;


: PENDING? ( listener -- ready-result )
   LISTENER>N 0 >MS WAIT-READY ;


\ The same wait for an arriving connection: `ready` means ACCEPT answers at
\ once, `idle` that the deadline passed with the queue still empty; at ms 0 it
\ checks once, at a negative ms it parks with no deadline.
: PENDING-WITHIN? ( listener ms -- ready-result )
   {: lis:listener timeout:ms :}
   lis LISTENER>N timeout WAIT-READY ;


\ Half-closes the stream in one or both directions; the descriptor stays open
\ until CLOSE. Shutting down sending sends the peer the end of stream.
: SHUTDOWN ( connection direction -- status ) {: conn:connection how:direction :}
   conn CONNECTION>N how SHUT-CODE SHUTDOWN-RAW RC>STATUS ;


\ The caller closes each handle once and never reuses it, even after an
\ interrupted close: Linux releases the descriptor before reporting the error.
\ Descriptors are process resources: close them and stop concurrent use before
\ image capture.
: CLOSE ( connection -- status )
   CONNECTION>N CLOSE-RAW RC>STATUS ;


\ RFC 9293's ABORT: closes the connection, a handle as CLOSE takes it, with a
\ reset. What was not yet delivered is discarded, and the peer's next read fails
\ where after CLOSE it finds the end of the stream. A rejected request for the
\ reset is the status answered, and the connection is closed without one. A unix
\ socket has no reset: there it closes as CLOSE does.
: ABORT ( connection -- status ) {: conn:connection :}
   conn CONNECTION>N OPTION RESET-AT-CLOSE RC>STATUS {: asked:status :}
   conn CLOSE {: closed:status :}
   asked MATCH status
      ok OF closed ENDOF
      failed OF TCP4-STATUS:FAILED ENDOF
   ;MATCH ;


: CLOSE-LISTENER ( listener -- status )
   LISTENER>N CLOSE-RAW RC>STATUS ;

\ The descriptor under a listener or a connection, for a readiness or completion
\ loop. A descriptor read out still belongs to its handle; CLOSE or
\ CLOSE-LISTENER ends it.
: LISTENER-FD ( listener -- fd )
   LISTENER>N >FD ;

: CONNECTION-FD ( connection -- fd )
   CONNECTION>N >FD ;

\ A fresh AF_INET stream socket, bound to nothing and connected to nothing, with
\ the flags this module's own BIND and CONNECT ask for, and non-blocking like
\ every connection this module makes. The caller owns it and closes it with
\ CLOSE.
: SOCKET ( -- socket-result )
   SOCKET-RAW dup 0 < if drop LAST-ERROR TCP4-SOCKET--RESULT:FAILED exit then
   dup OS-SOCKET:NONBLOCK >CONNECTION TCP4-SOCKET--RESULT:OPENED ;

;package
