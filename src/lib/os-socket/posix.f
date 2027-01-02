\ os-socket/posix.f - OS-SOCKET on macOS and Linux: libc's socket calls and
\ the host numbers they take. Each call answers as libc's does: a negative
\ number on failure, its cause in ERRNO.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/os-file.f

package OS-SOCKET
public

\ socket(2)'s type for a stream or a datagram socket, with SOCK_CLOEXEC on
\ Linux.
: STREAM-TYPE ( -- n ) HB-TARGET-LINUX? if $80001 else 1 then ;
: DATAGRAM-TYPE ( -- n ) HB-TARGET-LINUX? if $80002 else 2 then ;
: AF-INET6 ( -- n ) HB-TARGET-LINUX? if 10 else 30 then ;   \ socket(2)'s family for IPv6.
: MSG-NOSIGNAL ( -- n ) HB-TARGET-LINUX? if $4000 else $80000 then ;   \ A write to a closed peer never signals.
: MSG-DONTWAIT ( -- n ) HB-TARGET-LINUX? if $40 else $80 then ;
: MSG-TRUNC ( -- n ) HB-TARGET-LINUX? if $20 else $10 then ;
\ Errno values from the macOS SDK's usr/include/sys/errno.h and Linux's
\ include/uapi/asm-generic/errno.h.
: ECONNABORTED ( -- n ) HB-TARGET-LINUX? if 103 else 53 then ;
: ENOBUFS ( -- n ) HB-TARGET-LINUX? if 105 else 55 then ;
: ENOTSOCK ( -- n ) HB-TARGET-LINUX? if 88 else 38 then ;
6 constant IPPROTO-TCP
1 constant TCP-NODELAY
\ TCP_USER_TIMEOUT, macOS's TCP_RXT_CONNDROPTIME: how long unacked data waits.
: DROP-OPTION ( -- n ) HB-TARGET-LINUX? if 18 else $80 then ;
\ DROP-OPTION's value for n seconds: Linux counts milliseconds, macOS seconds.
: DROP-AFTER ( n -- n ) HB-TARGET-LINUX? if 1000 * then ;
: SOL-SOCKET ( -- n ) HB-TARGET-LINUX? if 1 else $FFFF then ;
\ The SOL_SOCKET option a listener sets to 1 before BIND: SO_REUSEADDR,
\ which lets it rebind a port another socket left in TIME_WAIT.
: LISTEN-OPTION ( -- n ) HB-TARGET-LINUX? if 2 else 4 then ;
: SO-TYPE ( -- n ) HB-TARGET-LINUX? if 3 else $1008 then ;   \ the socket's type, 1 for a stream.
: SO-ACCEPTCONN ( -- n ) HB-TARGET-LINUX? if 30 else $2 then ;   \ nonzero once the socket listens.
: SO-SNDBUF ( -- n ) HB-TARGET-LINUX? if 7 else $1001 then ;
: SO-RCVBUF ( -- n ) HB-TARGET-LINUX? if 8 else $1002 then ;
: FIONREAD ( -- n ) HB-TARGET-LINUX? if $541B else $4004667F then ;   \ bytes received and not yet read.
$5411 constant SIOCOUTQ            \ Linux: bytes written and not yet acknowledged.
$1024 constant SO-NWRITE           \ Darwin's count of SIOCOUTQ, a socket option rather than an ioctl.
0 constant SHUT-RD
1 constant SHUT-WR
2 constant SHUT-RDWR

\ RTLD_DEFAULT borrows process symbols; the native executable already needs
\ libc, so no library reference is acquired or retained here.
PROCESS-SYMBOLS

FUNCTION: BIND bind ( n str -- i32 ) ;FUNCTION
FUNCTION: LISTEN listen ( n n -- i32 ) ;FUNCTION
FUNCTION: CONNECT connect ( n str -- i32 ) ;FUNCTION
FUNCTION: SEND send ( n str n -- n ) ;FUNCTION
FUNCTION: SEND-TO sendto ( n str n str -- n ) ;FUNCTION
FUNCTION: RECEIVE recv ( n ^u8 n n -- n ) ;FUNCTION
FUNCTION: RECEIVE-FROM recvfrom ( n str n ^u8 ^u8 -- n ) ;FUNCTION
FUNCTION: SHUTDOWN shutdown ( n n -- i32 ) ;FUNCTION
FUNCTION: CLOSE close ( n -- i32 ) ;FUNCTION
FUNCTION: OPTION! setsockopt ( n n n str -- i32 ) ;FUNCTION
FUNCTION: OPTION@ getsockopt ( n n n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LOCAL-NAME getsockname ( n ^u8 ^u8 -- i32 ) ;FUNCTION

\ ioctl(2) for a count of one of the socket's queues (FIONREAD, SIOCOUTQ) into
\ an int. Its third argument is variadic: Darwin passes it on the stack.
FUNCTION: QUEUED ioctl ( n n ^u8 -- i32 )
   2 VARIADIC
;FUNCTION

private
: SO-LINGER ( -- n ) HB-TARGET-LINUX? if 13 else $1080 then ;   \ macOS's SO_LINGER_SEC: its SO_LINGER counts ticks.

\ Has the socket's close send a reset: a struct linger, two ints, on for 0
\ seconds, in the 8 bytes at addr. The setsockopt's answer.
: RESET-AT-CLOSE ( n ^u8 -- n )
   {: fd:n addr :}
   1 addr LE:U32!  0 addr 4 + LE:U32!
   fd SOL-SOCKET SO-LINGER addr 8 >str OPTION! ;

$80000 constant SOCK-CLOEXEC       \ Linux's: socket(2)'s type flag for a socket no child inherits.
$80800 constant ACCEPT-FLAGS       \ SOCK_CLOEXEC | SOCK_NONBLOCK on the accepted connection.
TASK:+USER POLLFD-SLOT FD:pollfd

PROCESS-SYMBOLS

FUNCTION: SOCKET-CALL socket ( n n n -- i32 ) ;FUNCTION
FUNCTION: ACCEPT-CALL accept ( n ^u8 ^u8 -- i32 ) ;FUNCTION
\ Linux's alone: accept with SOCK_ flags for the new socket.
FUNCTION: ACCEPT4-CALL accept4 ( n ^u8 ^u8 n -- i32 ) ;FUNCTION

public

\ Marks socket n non-blocking; fcntl cannot fail on an open socket, nor does
\ F_SETFD in SOCKET and ACCEPT.
: NONBLOCK ( n -- ) true OS-FILE:NONBLOCK! drop ;

: SOCKET ( n n n -- n ) {: family:n type:n protocol:n :}
   HB-TARGET-LINUX? if family type SOCK-CLOEXEC or protocol SOCKET-CALL exit then
   family type protocol SOCKET-CALL {: fd:n :}
   fd 0 >= if fd OS-FILE:CLOEXEC! drop then
   fd ;

: ACCEPT ( n ^u8 ^u8 -- n )
   HB-TARGET-LINUX? if ACCEPT-FLAGS ACCEPT4-CALL exit then
   ACCEPT-CALL {: connection:n :}
   connection 0 < if connection exit then
   connection OS-FILE:CLOEXEC! drop
   connection NONBLOCK connection ;

\ Writes the header of a sockaddr of family n and length n: Linux's u16 family,
\ or macOS's u8 length, then u8 family.
: FAMILY! ( n n ^u8 -- )
   {: family:n length:n addr :}
   HB-TARGET-LINUX? if family addr LE:U16! exit then
   length >U8 addr c! family >U8 addr 1+ c! ;

\ The errno of the calling thread's last failed socket call.
: ERRNO ( -- n ) FFI:ERRNO ;

\ A socket error code as ERRNO numbers it: libc's own.
: >ERRNO ( n -- n ) ;

\ poll(2) of socket n for events n within n ms: its revents (0 unless the count
\ is 1), then the count, 0 on timeout, or -errno.
: POLL ( n n n -- n n )
   {: fd:n events:n timeout:n :}
   fd >FD events FD:>POLLFD POLLFD-SLOT !
   POLLFD-SLOT BYTE-VIEW 1 timeout OS-FILE:POLL {: count:n :}
   count 1 = if POLLFD-SLOT @ FD:REVENTS else 0 then count ;

;package
