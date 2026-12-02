\ os-socket/posix.f - OS-SOCKET on macOS and Linux: libc's socket calls and
\ the host numbers they take. Each call answers as libc's does: a negative
\ number on failure, its cause in ERRNO.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f

package OS-SOCKET
public

\ socket(2)'s type for a stream or a datagram socket, with SOCK_CLOEXEC on
\ Linux.
: STREAM-TYPE ( -- n ) HB-TARGET-LINUX? if $80001 else 1 then ;
: DATAGRAM-TYPE ( -- n ) HB-TARGET-LINUX? if $80002 else 2 then ;
$80800 constant ACCEPT-FLAGS       \ SOCK_CLOEXEC | SOCK_NONBLOCK on the accepted connection.
: MSG-NOSIGNAL ( -- n ) HB-TARGET-LINUX? if $4000 else $80000 then ;   \ A write to a closed peer never signals.
: MSG-DONTWAIT ( -- n ) HB-TARGET-LINUX? if $40 else $80 then ;
: MSG-TRUNC ( -- n ) HB-TARGET-LINUX? if $20 else $10 then ;
\ Errno values from the macOS SDK's usr/include/sys/errno.h and Linux's
\ include/uapi/asm-generic/errno.h.
: ECONNABORTED ( -- n ) HB-TARGET-LINUX? if 103 else 53 then ;
: ENOBUFS ( -- n ) HB-TARGET-LINUX? if 105 else 55 then ;
6 constant IPPROTO-TCP
1 constant TCP-NODELAY
: SOL-SOCKET ( -- n ) HB-TARGET-LINUX? if 1 else $FFFF then ;
: SO-REUSEADDR ( -- n ) HB-TARGET-LINUX? if 2 else 4 then ;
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

FUNCTION: SOCKET socket ( n n n -- i32 ) ;FUNCTION
FUNCTION: BIND bind ( n str -- i32 ) ;FUNCTION
FUNCTION: LISTEN listen ( n n -- i32 ) ;FUNCTION
FUNCTION: ACCEPT accept ( n ^u8 ^u8 -- i32 ) ;FUNCTION
\ Linux's alone: accept with SOCK_ flags for the new socket.
FUNCTION: ACCEPT4 accept4 ( n ^u8 ^u8 n -- i32 ) ;FUNCTION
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

;package
