\ unix-test.f - unix-domain stream sockets bound in the pool's short
\ HB_SOCK_TMP, else under TMPDIR: one task binds, connects, accepts and
\ carries bytes both ways, since a connect completes once the listener's
\ queue takes it.
\ Run: bin/hb --load src/lib/net/unix-test.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/num-types.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/ffi-abi.f
require src/os/env-base.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/lib/time.f

package UNIX-TEST
private
EXPORT UNIX:SOCKADDR-BYTES

$40 constant BUF-CAP
4 constant BACKLOG
$80 constant LONG-CAP
$7F000001 constant LOOPBACK
2 constant ENOENT
22 constant EINVAL
95 constant EOPNOTSUPP             \ Linux's, which Windows' ERRNO answers.
: EAGAIN ( -- n ) HB-TARGET-MACOS? if 35 else 11 then ;
: ECONNREFUSED ( -- n ) HB-TARGET-MACOS? if 61 else 111 then ;
\ What a connect to a full accept queue answers.
: QUEUE-FULL ( -- n ) HB-TARGET-MACOS? if ECONNREFUSED else EAGAIN then ;
1000 constant FULL-MS              \ the longest a refused connect may take
: EADDRINUSE ( -- n ) HB-TARGET-MACOS? if 48 else 98 then ;
: ENAMETOOLONG ( -- n ) HB-TARGET-MACOS? if 63 else 36 then ;

create BUF BUF-CAP allot
create LONG LONG-CAP allot
create DIR PATH-CAP allot   variable DIR-U
create PATH PATH-CAP allot   variable PATH-U

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PATH$ ( -- str ) PATH PATH-U @ >str ;

: PATH! ( str -- ) {: name:str :}
   DIR$ name PATH FS:JOIN-PATH PATH-U ! ;


\ ---- result inspectors -------------------------------------------------------

: OK? ( TCP4:status -- )
   MATCH TCP4:status
      ok OF true TTRUE ENDOF
      failed OF TCP4:ERRNO>N 0 T= ENDOF
   ;MATCH ;


: LISTENER-OF ( TCP4:bind-result -- TCP4:listener )
   MATCH TCP4:bind-result
      bound OF ENDOF
      failed OF TCP4:ERRNO>N 0 T= -1 TCP4:>LISTENER ENDOF
   ;MATCH ;


: CONNECTION-OF ( TCP4:connect-result -- TCP4:connection )
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF TCP4:ERRNO>N 0 T= -1 TCP4:>CONNECTION ENDOF
   ;MATCH ;


: ACCEPTED ( TCP4:accept-result -- TCP4:connection )
   MATCH TCP4:accept-result
      accepted OF 2drop ENDOF
      failed OF TCP4:ERRNO>N 0 T= -1 TCP4:>CONNECTION ENDOF
   ;MATCH ;


: BIND-ERRNO ( TCP4:bind-result -- n )
   MATCH TCP4:bind-result
      bound OF TCP4:CLOSE-LISTENER drop 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


: CONNECT-ERRNO ( TCP4:connect-result -- n )
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE drop 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


: UID-ERRNO ( UNIX:uid-result -- n )
   MATCH UNIX:uid-result
      uid OF drop s" peer uid: unexpectedly answered" T-FAIL-AS 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


HB-TARGET-WINDOWS? 0= [if]
\ OS-FILE's own is private to a sealed package.
PROCESS-SYMBOLS
FUNCTION: GETEUID geteuid ( -- u32 ) ;FUNCTION

: WANT-OWN-UID ( UNIX:uid-result -- )
   MATCH UNIX:uid-result
      uid OF GETEUID T= ENDOF
      failed OF TCP4:ERRNO>N 0 T= ENDOF
   ;MATCH ;
[then]


HB-TARGET-WINDOWS? [if]
: WANT-OWN-UID ( UNIX:uid-result -- )
   UID-ERRNO EOPNOTSUPP T= ;
[then]


\ A TCP connection has no peer credentials: Linux answers its ucred with
\ no uid, macOS rejects SOL_LOCAL on it.
: WANT-NO-UID ( UNIX:uid-result -- )
   UID-ERRNO {: e:n :}
   HB-TARGET-LINUX? if e EINVAL T= exit then
   HB-TARGET-WINDOWS? if e EOPNOTSUPP T= exit then
   e 0 > TTRUE ;


: PORT-OF ( TCP4:endpoint-result -- TCP4:port )
   MATCH TCP4:endpoint-result
      endpoint OF nip ENDOF
      failed OF TCP4:ERRNO>N 0 T= 0 TCP4:>PORT ENDOF
   ;MATCH ;


\ ---- transfers ---------------------------------------------------------------

: SEND ( TCP4:connection str -- ) TCP4:WRITE OK? ;


\ Reads exactly the bytes of str and compares them with it.
: RECEIVE ( TCP4:connection str -- ) {: conn:TCP4:connection want:str :}
   conn BUF want STR:LEN TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop BUF want STR:LEN >str want T$= ENDOF
      closed OF drop s" read: closed early" T-FAIL-AS ENDOF
      failed OF TCP4:ERRNO>N 0 T= ENDOF
   ;MATCH ;


\ ---- cases -------------------------------------------------------------------

: T-BOTH-WAYS ( -- )
   s" a connection to a bound path carries bytes both ways" T-LABEL
   s" unix-pair" PATH!
   PATH$ UNIX:BIND LISTENER-OF {: lis:TCP4:listener :}
   lis BACKLOG TCP4:LISTEN OK?
   PATH$ UNIX:CONNECT CONNECTION-OF {: client:TCP4:connection :}
   lis TCP4:ACCEPT ACCEPTED {: server:TCP4:connection :}
   client s" ping" SEND  server s" ping" RECEIVE
   server s" pong!" SEND  client s" pong!" RECEIVE
   s" and the accepted connection's peer is this process's uid" T-LABEL
   server UNIX:PEER-UID WANT-OWN-UID
   s" and so is the connecting one's" T-LABEL
   client UNIX:PEER-UID WANT-OWN-UID
   client TCP4:CLOSE OK?  server TCP4:CLOSE OK?
   lis TCP4:CLOSE-LISTENER OK?
   s" and closing leaves the socket file" T-LABEL
   PATH$ FS:EXISTS? TTRUE
   PATH$ FS:REMOVE-FILE ;


: T-IN-USE ( -- )
   s" binding a path a file holds answers EADDRINUSE" T-LABEL
   s" unix-held" PATH!
   PATH$ s" x" FS:WRITE-ALL
   PATH$ UNIX:BIND BIND-ERRNO EADDRINUSE T=
   s" and leaves the file" T-LABEL
   PATH$ BUF BUF-CAP FS:READ-ALL {: n:n :}
   BUF n >str s" x" T$=
   PATH$ FS:REMOVE-FILE ;


: T-MISSING ( -- )
   s" connecting to a path no file holds answers ENOENT" T-LABEL
   s" unix-missing" PATH!
   PATH$ UNIX:CONNECT CONNECT-ERRNO ENOENT T= ;


: T-EMPTY ( -- )
   s" an empty path answers ENOENT and binds no abstract name" T-LABEL
   s" " UNIX:PATH-ERRNO ENOENT T=
   s" " UNIX:BIND BIND-ERRNO ENOENT T=
   s" " UNIX:CONNECT CONNECT-ERRNO ENOENT T= ;


: T-FULL ( -- )
   s" at backlog 0 the first connect is queued" T-LABEL
   s" unix-full" PATH!
   PATH$ UNIX:BIND LISTENER-OF {: lis:TCP4:listener :}
   lis 0 TCP4:LISTEN OK?
   PATH$ UNIX:CONNECT CONNECTION-OF {: first:TCP4:connection :}
   s" and the second answers failed at once, never waiting" T-LABEL
   mono-ns {: start:n :}
   PATH$ UNIX:CONNECT CONNECT-ERRNO QUEUE-FULL T=
   mono-ns start - TIME:NS-PER-MS / FULL-MS < TTRUE
   first TCP4:CLOSE OK?
   lis TCP4:CLOSE-LISTENER OK?
   PATH$ FS:REMOVE-FILE ;


: T-TCP-PEER ( -- )
   s" a TCP connection's peer uid answers failed" T-LABEL
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND LISTENER-OF
   {: lis:TCP4:listener :}
   lis BACKLOG TCP4:LISTEN OK?
   lis TCP4:LOCAL PORT-OF {: port:TCP4:port :}
   LOOPBACK TCP4:ADDRESS port TCP4:CONNECT CONNECTION-OF
   {: client:TCP4:connection :}
   lis TCP4:ACCEPT ACCEPTED {: server:TCP4:connection :}
   server UNIX:PEER-UID WANT-NO-UID
   client TCP4:CLOSE OK?  server TCP4:CLOSE OK?
   lis TCP4:CLOSE-LISTENER OK? ;


\ The path DIR$/aaa... of n bytes in all, into PATH.
: LONG-PATH! ( n -- ) {: n:n :}
   n DIR$ STR:LEN - 1- {: k:n :}
   $61 LONG k SPAN:MAKE SPAN:FILL
   LONG k >str PATH!
   PATH$ STR:LEN n T= ;


\ sun_path holds SOCKADDR-BYTES - 3 path bytes and the NUL.
: T-LONG ( -- )
   s" a path that fills sun_path binds" T-LABEL
   SOCKADDR-BYTES 3 - LONG-PATH!
   PATH$ UNIX:PATH-ERRNO 0 T=
   PATH$ UNIX:BIND BIND-ERRNO 0 T=
   PATH$ FS:REMOVE-FILE
   s" one byte longer answers ENAMETOOLONG to PATH-ERRNO, BIND and CONNECT" T-LABEL
   SOCKADDR-BYTES 2 - LONG-PATH!
   PATH$ UNIX:PATH-ERRNO ENAMETOOLONG T=
   PATH$ UNIX:BIND BIND-ERRNO ENAMETOOLONG T=
   PATH$ UNIX:CONNECT CONNECT-ERRNO ENAMETOOLONG T=
   s" and made no file" T-LABEL
   PATH$ FS:EXISTS? TFALSE ;


: T-NUL ( -- )
   s" a path holding a NUL answers EINVAL to PATH-ERRNO, BIND and CONNECT" T-LABEL
   s\" unix\znul" UNIX:PATH-ERRNO EINVAL T=
   s\" unix\znul" UNIX:BIND BIND-ERRNO EINVAL T=
   s\" unix\znul" UNIX:CONNECT CONNECT-ERRNO EINVAL T= ;


: DIR! ( str -- ) {: s:str :}
   s STR:DATA DIR s STR:LEN BYTE-COPY s STR:LEN DIR-U ! ;


\ A gate test's TMPDIR leaves sun_path no room; HB_SOCK_TMP is short.
: SETUP ( -- )
   FS:CLEANUP-RESET
   s" HB_SOCK_TMP" GETENV drop dup STR:LEN 0 > if DIR! exit then
   drop s" habu-unix" FS:MKTEMP-DIR DIR!
   DIR$ FS:CLEANUP-TREE+ ;


: RUN ( -- )
   T-RESET
   SETUP
   T-BOTH-WAYS
   T-IN-USE
   T-MISSING
   T-EMPTY
   T-FULL
   T-TCP-PEER
   T-LONG
   T-NUL
   FS:CLEANUP-RUN
   T-REPORT
   s" unix-test: ok" type cr ;

RUN

;package
