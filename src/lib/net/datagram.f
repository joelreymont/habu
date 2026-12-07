\ datagram.f - datagram sockets of any address family, on Linux, macOS and
\ Windows, through OS-SOCKET's calls. A socket is close-on-exec and, off
\ Windows, blocking; a receive try never blocks, and RECEIVE waits between
\ tries in AIO.
\ RECEIVE's timeout: zero or a negative one makes one try and never reaches
\ AIO; TIME:FOREVER waits without end; any other is the milliseconds the call
\ may wait in all.
\ STORAGE CLASS. TASK-LOCAL off Linux: two 4-byte TASK:+USERS slots hold
\ getsockopt's answer and its length; none on Linux. The vector and the
\ address buffers are caller-owned.
require src/lib/error.f
require src/lib/memory.f
require src/lib/type/deftype.f
require src/lib/num-types.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/le.f
require src/lib/fd.f
require src/lib/vector.f
require src/lib/os-socket.f
require src/lib/time.f

-9240 constant E-DATAGRAM-FIRST
-9249 constant E-DATAGRAM-LAST

package DATAGRAM
public

DEFTYPE ERRNO

SUMTYPE open-result
   VARIANT opened n ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE status
   VARIANT ok ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE receive-result
   VARIANT packet NUM:byte-len ;VARIANT
   VARIANT truncated NUM:byte-len ;VARIANT
   VARIANT timeout ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

-9240 s" a socket call or a wait answered a result it cannot give"
   ERROR:CODE E-RESULT

private

CAST: BLEN>N ( NUM:byte-len -- n )
\ Each caller has shown the cell nonnegative.
CAST: N>BLEN ( n -- NUM:byte-len )

: LAST-ERROR ( -- errno )
   OS-SOCKET:ERRNO >ERRNO ;


HB-TARGET-LINUX? [if]
: PREPARE ( n -- n )
   drop 0 ;

\ MSG_TRUNC: a truncated datagram answers its own length.
: RECEIVE-FLAGS ( -- n )
   OS-SOCKET:MSG-TRUNC OS-SOCKET:MSG-DONTWAIT or ;

\ Receives into n new elements, then keeps only the bytes written.
: TRY ( n ^VEC:vector<u8> n ^u8 ^u8 -- n errno )
   {: fd:n v:^ most:n from from-len :}
   v VEC:COUNT {: old:n :}
   fd v most VEC:EXTEND SPAN:$ RECEIVE-FLAGS from from-len
   OS-SOCKET:RECEIVE-FROM
   LAST-ERROR {: got:n error:errno :}
   v old got 0 max most min + VEC:RESIZE
   got error ;
[then]


HB-TARGET-LINUX? 0= [if]
\ getsockopt's int answer and its socklen_t.
4 TASK:+USERS VALUE-SLOT u8
4 TASK:+USERS LEN-SLOT u8
: OPTION-VALUE ( -- ^u8 ) 0 VALUE-SLOT ;
: OPTION-LEN ( -- ^u8 ) 0 LEN-SLOT ;

\ SO_RCVBUF: the largest datagram the socket can queue.
: PREPARE ( n -- n ) {: fd:n :}
   4 OPTION-LEN LE:U32!
   fd OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-RCVBUF OPTION-VALUE OPTION-LEN
   OS-SOCKET:OPTION@ ;

\ Reads the whole datagram, as BSD's recvfrom answers only the bytes copied and
\ Winsock's EMSGSIZE. The room is reserved first, so the append cannot throw.
: TRY ( n ^VEC:vector<u8> n ^u8 ^u8 -- n errno )
   {: fd:n v:^ most:n from from-len :}
   v  v VEC:COUNT most +  VEC:RESERVE
   OPTION-VALUE LE:U32@ {: size:n :}
   size MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES {: buf:^ extent:NUM:alloc-byte-len :}
   fd buf size >str OS-SOCKET:MSG-DONTWAIT from from-len
   OS-SOCKET:RECEIVE-FROM {: got:n :}
   LAST-ERROR {: error:errno :}
   got 0 >= if buf got most min >str v VEC:APPEND then
   buf extent MEM:RELEASE-BYTES
   got error ;
[then]


: RETRY? ( errno -- bool )
   ERRNO>N dup FD:EINTR# = swap FD:EAGAIN# = or ;


\ What a RECEIVE given timeout ms and started at start ns may still wait, 0
\ once it has passed, as a negative one has.
: LEFT ( ms n -- ms ) {: timeout:ms start:n :}
   timeout MS>N 0 < if 0 >MS exit then
   timeout MS>N mono-ns start - TIME:NS-PER-MS / -
   dup 0 < if drop 0 then >MS ;


: WAIT-READABLE ( n ms -- AIO:readiness ) {: fd:n left:ms :}
   fd >FD AIO:READABLE left AIO:WAIT-READY ;


: RECEIVED ( n NUM:byte-len -- receive-result ) {: got:n most:NUM:byte-len :}
   got most BLEN>N > if
      got N>BLEN DATAGRAM-RECEIVE--RESULT:TRUNCATED
   else
      got N>BLEN DATAGRAM-RECEIVE--RESULT:PACKET
   then ;


: BOUND ( str n -- open-result ) {: sockaddr:str fd:n :}
   fd sockaddr OS-SOCKET:BIND 0 < if
      LAST-ERROR fd OS-SOCKET:CLOSE drop DATAGRAM-OPEN--RESULT:FAILED
   else fd DATAGRAM-OPEN--RESULT:OPENED then ;


\ Waits until socket n may send; `failed` when poll cannot wait.
: ROOM ( n -- status ) {: fd:n :}
   fd FD:POLLOUT TIME:FOREVER MS>N OS-SOCKET:POLL nip {: rc:n :}
   rc 0 < if rc negate >ERRNO DATAGRAM-STATUS:FAILED exit then
   DATAGRAM-STATUS:OK ;


public


\ An unbound socket of that address family; the caller closes it exactly once.
: OPEN ( n -- open-result ) {: family:n :}
   family OS-SOCKET:DATAGRAM-TYPE 0 OS-SOCKET:SOCKET {: fd:n :}
   fd 0 < if LAST-ERROR DATAGRAM-OPEN--RESULT:FAILED exit then
   fd DATAGRAM-OPEN--RESULT:OPENED ;


\ A socket of that family bound to the sockaddr of that length.
: BIND ( n str -- open-result ) {: family:n sockaddr:str :}
   family OPEN MATCH DATAGRAM:open-result
      opened OF sockaddr swap BOUND ENDOF
      failed OF DATAGRAM-OPEN--RESULT:FAILED ENDOF
   ;MATCH ;


\ Success means the OS accepted the whole datagram, not that it arrived.
\ Windows' socket is non-blocking: its EAGAIN waits for room and sends again.
: SEND ( n str str -- status )
   {: fd:n sockaddr:str bytes:str :}
   begin
      fd bytes 0 sockaddr OS-SOCKET:SEND-TO 0 >= if
         DATAGRAM-STATUS:OK exit
      then
      LAST-ERROR dup ERRNO>N FD:EAGAIN# <> HB-TARGET-WINDOWS? 0= or if
         DATAGRAM-STATUS:FAILED exit
      then
      drop fd ROOM MATCH status
         ok OF ENDOF
         failed OF DATAGRAM-STATUS:FAILED exit ENDOF
      ;MATCH
   again ;


\ Appends at most n bytes of one datagram; `truncated` carries the
\ datagram's own length. On timeout, failure or a throw COUNT is as it was.
\ The cell from-len enters as from's size; NULL-PTR for from and from-len
\ wants no sender.
: RECEIVE ( n ^VEC:vector<u8> NUM:byte-len ms ^u8 ^u8 -- receive-result )
   {: fd:n v:^ most:NUM:byte-len timeout:ms from from-len :}
   fd PREPARE 0 < if LAST-ERROR DATAGRAM-RECEIVE--RESULT:FAILED exit then
   mono-ns {: start:n :}
   begin
      fd v most BLEN>N from from-len TRY {: got:n error:errno :}
      got 0 >= if got most RECEIVED exit then
      error dup RETRY? 0= if DATAGRAM-RECEIVE--RESULT:FAILED exit then drop
      timeout start LEFT dup MS>N 0= if drop DATAGRAM-RECEIVE--RESULT:TIMEOUT exit then
      fd swap WAIT-READABLE
      MATCH AIO:readiness
         ready OF drop ENDOF
         timed-out OF DATAGRAM-RECEIVE--RESULT:TIMEOUT exit ENDOF
         rejected OF >ERRNO DATAGRAM-RECEIVE--RESULT:FAILED exit ENDOF
      ;MATCH
   again ;


\ On Linux, close consumes the descriptor even if interrupted: never retry it.
: CLOSE ( n -- status )
   dup >FD AIO:FORGET
   OS-SOCKET:CLOSE 0 < if LAST-ERROR DATAGRAM-STATUS:FAILED else DATAGRAM-STATUS:OK then ;


;package
