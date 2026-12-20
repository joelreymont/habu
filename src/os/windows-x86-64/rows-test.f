\ E2E of the core `write` and `read` rows on the handles Habu makes: loopback
\ sockets, which Winsock opens for overlapped I/O, and a synchronous file. A
\ windows-x86-64 program: build it and run its MAIN by hand; it runs in no
\ suite. Fails on: 16 bytes `write`s through a connected client socket or an
\ accepted one not arriving whole at the other end; 16 bytes sent to a socket
\ not read whole by `read`; a second `write` to a synchronous file not landing
\ at the position the first left; `read` of a handle closed just before not
\ answering -1 with errno EBADF.
HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/ffi-abi.f
require src/lib/os-file.f
require src/lib/os-socket.f
require src/lib/span.f
require src/lib/string.f
require src/lib/le.f
require src/lib/net/tcp4.f
require src/lib/codegen.f
require src/lib/test/assert.f

package ROWS-TEST
private

LIBRARY ws2_32.dll
FUNCTION: IOCTL-SOCKET ioctlsocket ( n n ^u8 -- i32 ) ;FUNCTION

$7F000001 constant LOOPBACK
$8004667E constant FIONBIO
TYPED-VARIABLE LISTENER TCP4:listener
TYPED-VARIABLE CLIENT TCP4:connection
TYPED-VARIABLE PEER TCP4:connection
64 SCRATCH-BUFFER: RBUF
4 SCRATCH-BUFFER: ARGB
variable HAVE
CODEGEN:BUFFER TEST-ROOT
CODEGEN:BUFFER TEST-PATH

: SIXTEEN ( -- str ) s" 0123456789abcdef" ;

: FAIL ( -- ) s" rows-test: a socket setup call failed" 1 die ;

: LISTEN-PORT ( -- n )
   LISTENER @ TCP4:LOCAL MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N nip ENDOF
      failed OF drop FAIL ENDOF
   ;MATCH ;

: OPEN-PAIR ( -- )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND MATCH TCP4:bind-result
      bound OF LISTENER ! ENDOF
      failed OF drop FAIL ENDOF
   ;MATCH
   LISTENER @ 4 TCP4:LISTEN MATCH TCP4:status
      ok OF ENDOF
      failed OF drop FAIL ENDOF
   ;MATCH
   LOOPBACK TCP4:ADDRESS LISTEN-PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF CLIENT ! ENDOF
      failed OF drop FAIL ENDOF
   ;MATCH
   LISTENER @ TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF drop drop PEER ! ENDOF
      failed OF drop FAIL ENDOF
   ;MATCH ;

: CLOSE-PAIR ( -- )
   CLIENT @ TCP4:CLOSE drop  PEER @ TCP4:CLOSE drop
   LISTENER @ TCP4:CLOSE-LISTENER drop ;

: SOCK ( TCP4:connection -- n ) TCP4:CONNECTION-FD FD>N ;

\ TCP4 makes its connections non-blocking; a blocking one waits for bytes.
: BLOCKING ( n -- ) {: h :}
   0 ARGB LE:U32!
   h FIONBIO ARGB IOCTL-SOCKET 0 T= ;

\ The bytes the socket receives until n have come or it fails or ends.
: RECEIVED ( n n -- str ) {: h want :}
   0 HAVE !
   begin HAVE @ want < while
      h RBUF HAVE @ + want HAVE @ - 0 OS-SOCKET:RECEIVE {: got :}
      got 1 < if RBUF HAVE @ >str exit then
      got HAVE +!
   repeat
   RBUF HAVE @ >str ;

\ Whether `write` of SIXTEEN through the handle answered 16; a failed one
\ leaves nothing to wait for at the other end.
: WROTE? ( n -- bool ) SIXTEEN write dup 16 T= 16 = ;

\ `write` of SIXTEEN through `from` arrives whole at `to`.
: WRITE-ARRIVES ( n n -- ) {: from to :}
   to BLOCKING
   from WROTE? if to 16 RECEIVED SIXTEEN T-STR= TTRUE then ;

: TEST-CLIENT-WRITE ( -- )
   s" write through a connected client socket arrives whole" T-LABEL
   CLIENT @ SOCK PEER @ SOCK WRITE-ARRIVES ;

: TEST-ACCEPTED-WRITE ( -- )
   s" write through an accepted socket arrives whole" T-LABEL
   PEER @ SOCK CLIENT @ SOCK WRITE-ARRIVES ;

\ A blocking peer, so `read` waits for bytes still in flight.
: TEST-SOCKET-READ ( -- )
   s" read on a socket reads 16 bytes sent to it" T-LABEL
   PEER @ SOCK BLOCKING
   CLIENT @ SOCK SIXTEEN 0 OS-SOCKET:SEND 16 T=
   PEER @ SOCK RBUF 16 SPAN:MAKE read 16 T=
   RBUF 16 >str SIXTEEN T-STR= TTRUE ;

: TEST-SOCKETS ( -- )
   OPEN-PAIR
   [: TEST-CLIENT-WRITE TEST-ACCEPTED-WRITE TEST-SOCKET-READ ;]
   [: CLOSE-PAIR ;] finally ;

\ The scratch folder's file f, borrowed until the next PATH$.
: PATH$ ( -- str )
   TEST-PATH CODEGEN:RESET
   TEST-ROOT CODEGEN:CONTENTS TEST-PATH CODEGEN:APPEND-STRING
   s" \f" TEST-PATH CODEGEN:APPEND-STRING
   TEST-PATH CODEGEN:CONTENTS ;

\ Two writes to a fresh synchronous file: the second lands after the first.
: TEST-FILE ( -- )
   s" a second write to a synchronous file lands at its position" T-LABEL
   PATH$ {: path:str :}
   path $1B6 FS:CREATE-NEW FD>N {: h :}
   h s" 0123" write 4 T=
   h s" 4567" write 4 T=
   h OS-FILE:CLOSE
   path RBUF 64 FS:READ-ALL {: got :}
   RBUF got >str s" 01234567" T-STR= TTRUE ;

\ ReadFile of a closed handle fails with ERROR_INVALID_HANDLE, which `read`
\ answers as POSIX read does.
: TEST-CLOSED-READ ( -- )
   s" read of a handle closed just before is -1 with errno EBADF" T-LABEL
   PATH$ FS:OPEN-APPEND-FD {: h :}
   h OS-FILE:CLOSE
   h RBUF 16 SPAN:MAKE read -1 T=
   FS:ERRNO FS:EBADF T= ;

global
: MAIN ( -- )
   T-RESET
   s" habu-rows" FS:MKTEMP-DIR {: root:str :}
   TEST-ROOT CODEGEN:RESET root TEST-ROOT CODEGEN:APPEND-STRING
   [: TEST-SOCKETS TEST-FILE TEST-CLOSED-READ ;]
   [: TEST-ROOT CODEGEN:CONTENTS FS:REMOVE-TREE ;] finally
   T-REPORT ;
private
;package
