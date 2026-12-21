\ unix.f - unix-domain stream sockets at a path, package UNIX, as TCP4's
\ handles: TCP4's LISTEN, ACCEPT, READ, WRITE and CLOSE take what BIND and
\ CONNECT answer; ACCEPT's address and port mean nothing here, and NODELAY!
\ answers `failed`. A path is a file, never an abstract name; BIND fails
\ EADDRINUSE on any file at the path, and closing leaves the file. Windows
\ binds and connects; it has no peer credentials, so PEER-UID there answers
\ `failed` EOPNOTSUPP.
\ A path sun_path cannot hold is `failed` ENAMETOOLONG, one holding a NUL
\ `failed` EINVAL, and an empty one `failed` ENOENT.
\ STORAGE CLASS. TASK-LOCAL: the socket address, which UDP writes too, and
\ the peer credentials with their length are TASK:+USERS slots.
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/le.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/os-socket.f
require src/lib/net/tcp4.f

package UNIX
public

SUMTYPE uid-result
   VARIANT uid n ;VARIANT
   VARIANT failed TCP4:errno ;VARIANT
;SUMTYPE

private

1 constant AF-UNIX
2 constant ENOENT                  \ on Linux, macOS and Windows' ERRNO.
22 constant EINVAL                 \ on Linux, macOS and Windows' ERRNO.
95 constant EOPNOTSUPP             \ Linux's, which Windows' ERRNO answers.
115 constant EINPROGRESS           \ Windows' ERRNO for WSAEWOULDBLOCK.


HB-TARGET-MACOS? 0= [if]
\ sockaddr_un: a u16 sun_family, then sun_path, on Linux and Windows.
110 constant SOCKADDR-BYTES
\ Linux's struct ucred: u32 pid, uid and gid.
12 constant CRED-BYTES
[then]


HB-TARGET-MACOS? [if]
\ sockaddr_un: a u8 sun_len, a u8 sun_family, then sun_path.
106 constant SOCKADDR-BYTES
\ struct xucred: u32 cr_version and cr_uid, a short, 16 u32 cr_groups.
76 constant CRED-BYTES
[then]

\ Linux's, and Windows' ERRNO's, or macOS's.
: ENAMETOOLONG ( -- n ) HB-TARGET-MACOS? if 63 else 36 then ;
: EADDRINUSE ( -- n ) HB-TARGET-MACOS? if 48 else 98 then ;
: ECONNREFUSED ( -- n ) HB-TARGET-MACOS? if 61 else 111 then ;

\ Linux's uid in a ucred the peer stated no credentials for.
$FFFFFFFF constant NO-UID

\ getsockopt's level and name: SOL_SOCKET's SO_PEERCRED on Linux,
\ SOL_LOCAL's LOCAL_PEERCRED on macOS. Both put the uid at byte 4.
: CRED-LEVEL ( -- n )
   HB-TARGET-LINUX? if OS-SOCKET:SOL-SOCKET else 0 then ;
: CRED-NAME ( -- n ) HB-TARGET-LINUX? if 17 else 1 then ;

: HEADER! ( n ^u8 -- ) AF-UNIX -rot OS-SOCKET:FAMILY! ;


SOCKADDR-BYTES TASK:+USERS ADDRESS-SLOT u8
: SOCKADDR ( -- ^u8 ) 0 ADDRESS-SLOT ;
CRED-BYTES TASK:+USERS CRED-SLOT u8
4 TASK:+USERS CRED-LEN-SLOT u8


\ sun_path from byte skip on.
: PATH-SPAN ( n -- SPAN:span<u8> ) {: skip:n :}
   SOCKADDR 2 + skip + SOCKADDR-BYTES 2 - skip - SPAN:MAKE ;


\ A C string; the length counts its NUL.
: PATH! ( str -- n ) {: name:str :}
   name 0 PATH-SPAN FFI:CSTR drop name STR:LEN 3 + ;


: ADDRESS ( str -- str )
   PATH! dup SOCKADDR HEADER! SOCKADDR swap >str ;


: LAST-ERROR ( -- TCP4:errno )
   OS-SOCKET:ERRNO TCP4:>ERRNO ;


\ sun_path holds the path and its NUL.
: FITS? ( str -- bool )
   STR:LEN SOCKADDR-BYTES 3 - <= ;


: NUL? ( str -- bool ) {: path:str :}
   path STR:LEN 0 ?do
      path STR:DATA i + c@ 0= if unloop true exit then
   loop false ;


\ The errno a path answers before any socket call, 0 for none. An empty
\ path would be Linux's abstract name of no bytes.
: PATH-ERRNO ( str -- n ) {: path:str :}
   path STR:LEN 0= if ENOENT exit then
   path FITS? 0= if ENAMETOOLONG exit then
   path NUL? if EINVAL exit then
   0 ;


: SOCKET-RAW ( -- n )
   AF-UNIX OS-SOCKET:STREAM-TYPE 0 OS-SOCKET:SOCKET ;


: DISCARD ( n -- )
   TCP4:>CONNECTION TCP4:CLOSE drop ;


: BIND-FD ( n str -- TCP4:bind-result ) {: fd:n addr:str :}
   fd addr OS-SOCKET:BIND 0 < if
      LAST-ERROR fd DISCARD TCP4-BIND--RESULT:FAILED exit
   then
   fd TCP4:>LISTENER TCP4-BIND--RESULT:BOUND ;


\ Winsock's would-block on a connect is the full queue Linux's EAGAIN is.
: CONNECT-ERROR ( -- TCP4:errno )
   OS-SOCKET:ERRNO {: e:n :}
   HB-TARGET-WINDOWS? e EINPROGRESS = and if FD:EAGAIN# TCP4:>ERRNO exit then
   e TCP4:>ERRNO ;


: CONNECT-FD ( n str -- TCP4:connect-result ) {: fd:n addr:str :}
   fd OS-SOCKET:NONBLOCK
   fd addr OS-SOCKET:CONNECT 0 < if
      CONNECT-ERROR fd DISCARD TCP4-CONNECT--RESULT:FAILED exit
   then
   fd TCP4:>CONNECTION TCP4-CONNECT--RESULT:CONNECTED ;


: CRED-RAW ( n -- n ) {: fd:n :}
   CRED-BYTES 0 CRED-LEN-SLOT LE:U32!
   fd CRED-LEVEL CRED-NAME 0 CRED-SLOT 0 CRED-LEN-SLOT
   OS-SOCKET:OPTION@ ;


\ The uid getsockopt wrote, `failed` EINVAL for a short answer or none.
: CRED-UID ( -- uid-result )
   0 CRED-LEN-SLOT LE:U32@ CRED-BYTES <> if
      EINVAL TCP4:>ERRNO UNIX-UID--RESULT:FAILED exit
   then
   4 CRED-SLOT LE:U32@ dup NO-UID = if
      drop EINVAL TCP4:>ERRNO UNIX-UID--RESULT:FAILED exit
   then
   UNIX-UID--RESULT:UID ;


public


\ A socket bound at the path, which TCP4:LISTEN makes a listener; the caller
\ closes it with TCP4:CLOSE-LISTENER exactly once.
: BIND ( str -- TCP4:bind-result ) {: path:str :}
   path PATH-ERRNO {: code:n :}
   code 0<> if code TCP4:>ERRNO TCP4-BIND--RESULT:FAILED exit then
   path ADDRESS {: addr:str :}
   SOCKET-RAW dup 0 < if
      drop LAST-ERROR TCP4-BIND--RESULT:FAILED exit
   then
   addr BIND-FD ;


\ Never waits: a listener whose queue is full answers `failed` at once,
\ EAGAIN on Linux and Windows, ECONNREFUSED on macOS. The connection is
\ non-blocking, as TCP4:CONNECT's; the caller closes it with TCP4:CLOSE
\ exactly once.
: CONNECT ( str -- TCP4:connect-result ) {: path:str :}
   path PATH-ERRNO {: code:n :}
   code 0<> if code TCP4:>ERRNO TCP4-CONNECT--RESULT:FAILED exit then
   path ADDRESS {: addr:str :}
   SOCKET-RAW dup 0 < if
      drop LAST-ERROR TCP4-CONNECT--RESULT:FAILED exit
   then
   addr CONNECT-FD ;


\ The effective uid of the peer's process when it connected, or, for a
\ connection CONNECT made, when the listener's owner called listen.
: PEER-UID ( TCP4:connection -- uid-result )
   HB-TARGET-WINDOWS? if
      drop EOPNOTSUPP TCP4:>ERRNO UNIX-UID--RESULT:FAILED exit
   then
   TCP4:CONNECTION>N CRED-RAW 0 < if
      LAST-ERROR UNIX-UID--RESULT:FAILED exit
   then
   CRED-UID ;


;package
