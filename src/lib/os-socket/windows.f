\ os-socket/windows.f - OS-SOCKET on Windows: Winsock's calls from ws2_32.dll
\ and the numbers they take. Each call answers as its POSIX twin does: a
\ negative number on failure, its cause in ERRNO as a Linux errno number. A
\ socket is the SOCKET Winsock answers. A closed socket answers EBADF, as on
\ POSIX, and a handle that is no socket ENOTSOCK (CLOSED-AS-BADF).

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/os-file.f

package OS-SOCKET
public

1 constant STREAM-TYPE
2 constant DATAGRAM-TYPE
23 constant AF-INET6               \ socket's family for IPv6.
0 constant MSG-NOSIGNAL            \ Winsock raises no SIGPIPE.
0 constant MSG-DONTWAIT
0 constant MSG-TRUNC
\ Linux's numbers, which ERRNO answers.
103 constant ECONNABORTED
105 constant ENOBUFS
88 constant ENOTSOCK
6 constant IPPROTO-TCP
1 constant TCP-NODELAY
5 constant DROP-OPTION             \ TCP_MAXRT: how long unacked data waits.
\ DROP-OPTION's value for n seconds, which TCP_MAXRT counts.
: DROP-AFTER ( n -- n ) ;
$FFFF constant SOL-SOCKET
\ The SOL_SOCKET option a listener sets to 1 before BIND:
\ SO_EXCLUSIVEADDRUSE, as SO_REUSEADDR would let another program bind
\ the same port.
-5 constant LISTEN-OPTION
$1008 constant SO-TYPE             \ the socket's type, 1 for a stream.
$2 constant SO-ACCEPTCONN          \ nonzero once the socket listens.
$1001 constant SO-SNDBUF
$1002 constant SO-RCVBUF
$4004667F constant FIONREAD        \ bytes received and not yet read.
0 constant SHUT-RD
1 constant SHUT-WR
2 constant SHUT-RDWR

LIBRARY ws2_32.dll

\ Raw: a failure over sockets none of which is open stays WSAENOTSOCK.
FUNCTION: WSA-POLL WSAPoll ( ^u8 n n -- i32 ) ;FUNCTION

\ A WSAPOLLFD: the SOCKET, then short events and short revents.
16 constant POLLFD-BYTES
8 constant EVENTS-OFF
10 constant REVENTS-OFF

private

$0202 constant VERSION             \ Winsock 2.2.
\ WSA_FLAG_OVERLAPPED | WSA_FLAG_NO_HANDLE_INHERIT.
$81 constant SOCKET-FLAGS
$8004667E constant FIONBIO
$9800000C constant UDP-CONNRESET     \ SIO_UDP_CONNRESET.
\ winerror.h's codes.
10009 constant WSAEBADF
10038 constant WSAENOTSOCK
10035 constant WSAEWOULDBLOCK
10036 constant WSAEINPROGRESS
10053 constant WSAECONNABORTED
10054 constant WSAECONNRESET
\ WSAPoll's bits.
$100 constant RDNORM
$200 constant RDBAND
$10 constant WRNORM
$1 constant WSA-ERR
$2 constant WSA-HUP
$4 constant WSA-NVAL
$7FFFFFFF constant MAX-POLL-MS     \ WSAPoll's timeout is an int of ms.
\ WSAEventSelect's network events.
1 constant FD-READ
2 constant FD-WRITE
8 constant FD-ACCEPT
16 constant FD-CONNECT
32 constant FD-CLOSE

\ WSADATA, x64's 408 bytes, which WSAStartup fills and nothing reads.
408 SCRATCH-BUFFER: WSA-DATA
SCRATCH-VARIABLE STARTED
POLLFD-BYTES TASK:+USERS POLLFD-ROW u8
\ The u_long FIONBIO reads, or WSAIoctl's DWORD in, then its DWORD out.
8 TASK:+USERS ARG-ROW u8
: POLLFD ( -- ^u8 ) 0 POLLFD-ROW ;
: ARG ( -- ^u8 ) 0 ARG-ROW ;
: ARG-OUT ( -- ^u8 ) 4 ARG-ROW ;

LIBRARY ws2_32.dll
\ Winsock answers an int, a transfer's count included. The public words of
\ the same names make these calls, through CHECKED.
FUNCTION: BIND-CALL bind ( n str -- i32 ) ;FUNCTION
FUNCTION: LISTEN-CALL listen ( n n -- i32 ) ;FUNCTION
FUNCTION: SEND-CALL send ( n str n -- i32 ) ;FUNCTION
FUNCTION: SEND-TO-CALL sendto ( n str n str -- i32 ) ;FUNCTION
FUNCTION: RECEIVE-CALL recv ( n ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: RECEIVE-FROM-CALL recvfrom ( n str n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: SHUTDOWN-CALL shutdown ( n n -- i32 ) ;FUNCTION
FUNCTION: CLOSE-CALL closesocket ( n -- i32 ) ;FUNCTION
FUNCTION: OPTION!-CALL setsockopt ( n n n str -- i32 ) ;FUNCTION
FUNCTION: OPTION@-CALL getsockopt ( n n n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LOCAL-NAME-CALL getsockname ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: SELECT-EVENTS-CALL WSAEventSelect ( n n n -- i32 ) ;FUNCTION
FUNCTION: STARTUP WSAStartup ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SOCKET-CALL WSASocketW ( n n n n n n -- n ) ;FUNCTION
FUNCTION: ACCEPT-CALL accept ( n ^u8 ^u8 -- n ) ;FUNCTION
FUNCTION: CONNECT-CALL connect ( n str -- i32 ) ;FUNCTION
FUNCTION: IOCTL ioctlsocket ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: WSA-IOCTL WSAIoctl ( n n ^u8 n n n ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: LAST-ERROR WSAGetLastError ( -- i32 ) ;FUNCTION
FUNCTION: SET-ERROR WSASetLastError ( n -- ) ;FUNCTION
LIBRARY KERNEL32.dll
FUNCTION: HANDLE-INFO GetHandleInformation ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION

\ Two tasks may both start Winsock: WSAStartup counts its calls.
: START ( -- )
   STARTED atomic@ 0<> if exit then
   VERSION WSA-DATA STARTUP 0= if 1 STARTED atomic! then ;

: RENAME-ERROR ( n n -- ) {: from:n into:n :}
   LAST-ERROR from = if into SET-ERROR then ;

\ After a failed call on socket n: a closed socket answers EBADF, as on
\ POSIX. Winsock answers WSAENOTSOCK for a closed socket and for a handle
\ that is no socket alike; GetHandleInformation fails only on the closed
\ one. It overwrites the thread's last error, which is set again.
: CLOSED-AS-BADF ( n -- ) {: sock:n :}
   LAST-ERROR WSAENOTSOCK <> if exit then
   sock ARG HANDLE-INFO 0= if WSAEBADF else WSAENOTSOCK then SET-ERROR ;

\ A call's result on socket n, through CLOSED-AS-BADF when it failed.
: CHECKED ( n n -- n ) {: rc:n sock:n :}
   rc 0 < if sock CLOSED-AS-BADF then
   rc ;

\ Turns SIO_UDP_CONNRESET off, which cannot fail on an open UDP socket.
: UDP-RESET-OFF ( n -- ) {: sock:n :}
   0 ARG LE:U32!
   sock UDP-CONNRESET ARG 4 0 0 ARG-OUT 0 0 WSA-IOCTL drop ;

\ acc with bit into set when bits has bit from.
: MAP-BIT ( n n n n -- n ) {: acc bits from into :}
   bits from and 0<> if acc into or else acc then ;

public

\ Winsock's calls, each answering EBADF on a closed socket (CLOSED-AS-BADF).
: BIND ( n str -- n ) {: sock:n addr:str :}
   sock addr BIND-CALL sock CHECKED ;
: LISTEN ( n n -- n ) {: sock:n backlog:n :}
   sock backlog LISTEN-CALL sock CHECKED ;
: SEND ( n str n -- n ) {: sock:n bytes:str flags:n :}
   sock bytes flags SEND-CALL sock CHECKED ;
: SEND-TO ( n str n str -- n ) {: sock:n bytes:str flags:n addr:str :}
   sock bytes flags addr SEND-TO-CALL sock CHECKED ;
: RECEIVE ( n ^u8 n n -- n ) {: sock:n buf:^u8 len:n flags:n :}
   sock buf len flags RECEIVE-CALL sock CHECKED ;
: RECEIVE-FROM ( n str n ^u8 ^u8 -- n )
   {: sock:n bytes:str flags:n addr:^u8 addr-len:^u8 :}
   sock bytes flags addr addr-len RECEIVE-FROM-CALL sock CHECKED ;
: SHUTDOWN ( n n -- n ) {: sock:n how:n :}
   sock how SHUTDOWN-CALL sock CHECKED ;
: CLOSE ( n -- n ) {: sock:n :}
   sock CLOSE-CALL sock CHECKED ;
: OPTION! ( n n n str -- n ) {: sock:n level:n name:n value:str :}
   sock level name value OPTION!-CALL sock CHECKED ;
: OPTION@ ( n n n ^u8 ^u8 -- n )
   {: sock:n level:n name:n value:^u8 len:^u8 :}
   sock level name value len OPTION@-CALL sock CHECKED ;
: LOCAL-NAME ( n ^u8 ^u8 -- n ) {: sock:n addr:^u8 len:^u8 :}
   sock addr len LOCAL-NAME-CALL sock CHECKED ;
: SELECT-EVENTS ( n n n -- n ) {: sock:n event:n events:n :}
   sock event events SELECT-EVENTS-CALL sock CHECKED ;

\ poll(2)'s events as WSAPoll's: it rejects POLLERR, POLLHUP and POLLNVAL,
\ which it answers unasked.
: >WSA-EVENTS ( n -- n ) {: events:n :}
   0 events FD:POLLIN RDNORM MAP-BIT
   events FD:POLLOUT WRNORM MAP-BIT ;

\ WSAPoll's revents as poll(2)'s.
: >REVENTS ( n -- n ) {: wsa:n :}
   0 wsa RDNORM RDBAND or FD:POLLIN MAP-BIT
   wsa WRNORM FD:POLLOUT MAP-BIT
   wsa WSA-ERR FD:POLLERR MAP-BIT
   wsa WSA-HUP FD:POLLHUP MAP-BIT
   wsa WSA-NVAL FD:POLLNVAL MAP-BIT ;

\ poll(2)'s events as the network events WSAEventSelect waits for.
: >NETWORK-EVENTS ( n -- n ) {: events:n :}
   0 events FD:POLLIN FD-READ FD-ACCEPT or FD-CLOSE or MAP-BIT
   events FD:POLLOUT FD-WRITE FD-CONNECT or FD-CLOSE or MAP-BIT ;

\ ioctlsocket for FIONREAD's count into a u_long.
: QUEUED ( n n ^u8 -- n ) {: sock:n cmd:n count:^u8 :}
   sock cmd count IOCTL sock CHECKED ;

\ Marks socket n non-blocking; FIONBIO cannot fail on an open socket.
\ OS-FILE:NONBLOCK! would mark a row only OS-FILE:CLOSE drops, which a
\ socket never reaches.
: NONBLOCK ( n -- )
   1 ARG LE:U32!  FIONBIO ARG IOCTL drop ;

\ Winsock has no MSG_DONTWAIT, so a datagram socket is non-blocking. Unless
\ SIO_UDP_CONNRESET is off, a send to a closed port fails the next recvfrom.
: SOCKET ( n n n -- n )
   {: family:n kind:n protocol:n :}
   START
   family kind protocol 0 0 SOCKET-FLAGS SOCKET-CALL {: sock:n :}
   kind DATAGRAM-TYPE = sock 0 >= and if
      sock NONBLOCK  sock UDP-RESET-OFF
   then
   sock ;

\ The accepted socket inherits the listener's event selection, cleared here.
\ A queued connection its client reset answers ECONNABORTED, as on POSIX.
: ACCEPT ( n ^u8 ^u8 -- n ) {: sock:n addr:^u8 len:^u8 :}
   sock addr len ACCEPT-CALL sock CHECKED {: conn:n :}
   conn 0 < if WSAECONNRESET WSAECONNABORTED RENAME-ERROR conn exit then
   conn OS-FILE:CLOEXEC! drop
   conn 0 0 SELECT-EVENTS-CALL drop
   conn NONBLOCK conn ;

\ A non-blocking connect under way fails with WSAEWOULDBLOCK, where POSIX's
\ answers EINPROGRESS.
: CONNECT ( n str -- n ) {: sock:n addr:str :}
   sock addr CONNECT-CALL sock CHECKED {: rc:n :}
   rc 0 < if WSAEWOULDBLOCK WSAEINPROGRESS RENAME-ERROR then
   rc ;

\ Writes the header of a sockaddr of family n and length n: Windows' u16
\ family, as Linux's.
: FAMILY! ( n n ^u8 -- ) nip LE:U16! ;

\ Winsock's WSAE code (winerror.h) as Linux's errno number, 0 as 0; a code
\ with no twin is EIO.
: >ERRNO ( n -- n )
   case
      0 of 0 endof
      10004 of 4 endof         10009 of 9 endof
      10013 of 13 endof        10014 of 14 endof
      10022 of 22 endof        10024 of 24 endof
      10035 of 11 endof        10036 of 115 endof
      10037 of 114 endof       10038 of 88 endof
      10040 of 90 endof        10047 of 97 endof
      10048 of 98 endof        10049 of 99 endof
      10050 of 100 endof       10051 of 101 endof
      10053 of 103 endof       10054 of 104 endof
      10055 of 105 endof       10056 of 106 endof
      10057 of 107 endof       10058 of 32 endof
      10060 of 110 endof       10061 of 111 endof
      10065 of 113 endof
      5 swap
   endcase ;

\ The errno of the calling thread's last failed socket call.
: ERRNO ( -- n ) LAST-ERROR >ERRNO ;

private
$80 constant SO-LINGER

\ Has the socket's close send a reset: a struct linger, two u_shorts, on for 0
\ seconds, in the 4 bytes at addr. The setsockopt's answer.
: RESET-AT-CLOSE ( n ^u8 -- n )
   {: fd:n addr :}
   1 addr LE:U16!  0 addr 2 + LE:U16!
   fd SOL-SOCKET SO-LINGER addr 4 >str OPTION! ;

\ WSAPoll's count as POLL answers it.
: POLLED ( n -- n n )
   {: count:n :}
   count 0 < if 0 ERRNO negate exit then
   count 1 = if POLLFD REVENTS-OFF + LE:U16@ >REVENTS else 0 then count ;

public
\ WSAPoll of socket n for poll(2)'s events n, waiting at most n ms: a negative
\ window waits without end, as WSAPoll's -1, 0 checks once, and a longer one
\ than MAX-POLL-MS waits in parts. A count or an error ends it. Its revents, 0
\ unless the count is 1, then the count, 0 on timeout, or -errno.
: POLL ( n n n -- n n )
   {: sock:n events:n timeout:n :}
   sock POLLFD LE:U64!
   events >WSA-EVENTS POLLFD EVENTS-OFF + LE:U16!
   0 POLLFD REVENTS-OFF + LE:U16!
   timeout 0 < if POLLFD 1 -1 WSA-POLL POLLED exit then
   timeout begin {: left:n :}
      POLLFD 1 left MAX-POLL-MS min WSA-POLL {: count:n :}
      count 0<> left MAX-POLL-MS <= or if count POLLED exit then
      left MAX-POLL-MS -
   again ;

;package
