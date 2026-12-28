\ udp.f - unix-domain datagram sockets named by a path or, on Linux, an
\ abstract name written @name. Linux and macOS; Windows has no unix-domain
\ datagram socket, so OPEN there fails. CLOSE does not remove a path's
\ socket file.
\ A name sun_path cannot hold throws E-SPAN-CAPACITY.
\ STORAGE CLASS. TASK-LOCAL: the socket address is UNIX's TASK:+USERS slot;
\ the payload and the vector are caller-owned.
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/type/deftype.f
require src/lib/number/types.f
require src/lib/task.f
require src/lib/vector.f
require src/lib/net/datagram.f
require src/lib/os-socket.f
require src/lib/net/unix.f

package UDP
public

DEFTYPE SOCKET
DEFTYPE ERRNO

SUMTYPE open-result
   VARIANT opened socket ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE status
   VARIANT ok ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

SUMTYPE receive-result
   VARIANT packet NUMBER:byte-len ;VARIANT
   VARIANT truncated NUMBER:byte-len ;VARIANT
   VARIANT timeout ;VARIANT
   VARIANT failed errno ;VARIANT
;SUMTYPE

private

EXPORT UNIX:AF-UNIX
EXPORT UNIX:HEADER!
EXPORT UNIX:SOCKADDR
EXPORT UNIX:PATH-SPAN
EXPORT UNIX:PATH!

$40 constant AT-SIGN


\ A NUL, then the name after its @, and no NUL that the length counts: Linux
\ reads an abstract name, macOS answers ENOENT.
: ABSTRACT! ( str -- n ) {: name:str :}
   name STR:DATA 1+ name STR:LEN 1- >str {: tail:str :}
   1 PATH-SPAN {: room :}
   tail STR:LEN room SPAN:LEN > if E-SPAN-CAPACITY throw then
   tail room SPAN:COPY
   0 SOCKADDR 2 + c! name STR:LEN 2 + ;


: NAME! ( str -- n ) {: name:str :}
   name STR:LEN 0= if 2 exit then
   name STR:DATA c@ AT-SIGN = if name ABSTRACT! exit then
   name PATH! ;


\ Answers the address length; the empty name is the header alone.
: ADDRESS! ( str -- n )
   NAME! dup SOCKADDR HEADER! ;


: >OPEN-RESULT ( DATAGRAM:open-result -- open-result )
   MATCH DATAGRAM:open-result
      opened OF >SOCKET UDP-OPEN--RESULT:OPENED ENDOF
      failed OF DATAGRAM:ERRNO>N >ERRNO UDP-OPEN--RESULT:FAILED ENDOF
   ;MATCH ;


: >STATUS ( DATAGRAM:status -- status )
   MATCH DATAGRAM:status
      ok OF UDP-STATUS:OK ENDOF
      failed OF DATAGRAM:ERRNO>N >ERRNO UDP-STATUS:FAILED ENDOF
   ;MATCH ;


: >RECEIVE-RESULT ( DATAGRAM:receive-result -- receive-result )
   MATCH DATAGRAM:receive-result
      packet OF UDP-RECEIVE--RESULT:PACKET ENDOF
      truncated OF UDP-RECEIVE--RESULT:TRUNCATED ENDOF
      timeout OF UDP-RECEIVE--RESULT:TIMEOUT ENDOF
      failed OF DATAGRAM:ERRNO>N >ERRNO UDP-RECEIVE--RESULT:FAILED ENDOF
   ;MATCH ;


public


\ An unbound socket for sending; the caller closes it exactly once.
: OPEN ( -- open-result )
   AF-UNIX DATAGRAM:OPEN >OPEN-RESULT ;


\ A socket bound at the name; the caller closes it exactly once. A path
\ another socket file holds answers `failed` EADDRINUSE.
: BIND ( str -- open-result )
   ADDRESS! {: length:n :}
   AF-UNIX SOCKADDR length >str DATAGRAM:BIND >OPEN-RESULT ;


\ Sends the payload to the name. On Linux it waits while the receiver's
\ queue is full; macOS answers `failed` ENOBUFS.
: SEND ( socket str str -- status )
   {: socket:socket name:str bytes:str :}
   name ADDRESS! {: addrlen:n :}
   socket SOCKET>N SOCKADDR addrlen >str bytes DATAGRAM:SEND >STATUS ;


\ Appends at most n bytes of one datagram; `truncated` carries the
\ datagram's own length. On timeout or failure COUNT is as it was. Timeout
\ 0 makes one try, a negative one waits with no deadline.
: RECEIVE ( socket ^VEC:vector<u8> NUMBER:byte-len ms -- receive-result )
   {: socket:socket v:^ most:NUMBER:byte-len timeout:ms :}
   socket SOCKET>N v most timeout NULL-PTR NULL-PTR
   DATAGRAM:RECEIVE >RECEIVE-RESULT ;


: CLOSE ( socket -- status )
   SOCKET>N DATAGRAM:CLOSE >STATUS ;


;package
