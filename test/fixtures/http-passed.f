\ http-passed.f - src/lib/net/http-test.f's child engine, run with a socket
\ placed as its descriptor 3 and LISTEN_PID and LISTEN_FDS set: HTTP:START on
\ 127.0.0.1 and the port HTTP_PASSED_PORT names, serving GET /passed. With
\ HTTP_PASSED_QUEUED set, it waits until its handler has run for the request
\ queued before it started, stops, sends a request of its own while stopped,
\ starts again and reads that answer; else it reads the answer to one request
\ of its own. A failed check exits 1 with why; a rejected START is uncaught.
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/time.f
require src/lib/number/types.f
require src/os/env-base.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f

package HTTP-PASSED

$7F000001 constant LOOPBACK
$1000 constant ANSWER-CAP
ANSWER-CAP BUFFER: ANSWER-BUF

TYPED-VARIABLE CFG HTTP:config
TASK:SEMAPHORE ANSWERED

CAST: BLEN>N ( NUMBER:byte-len -- n )

: PASSED ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" passed" HTTP:BODY!
   ANSWERED TASK:SIGNAL-SEM ;

: PORT ( -- n )
   s" HTTP_PASSED_PORT" GETENV drop STR:>NUMBER? MATCH option
      none OF s" HTTP_PASSED_PORT is not a number" 1 die ENDOF
      some OF ENDOF
   ;MATCH ;

: QUEUED? ( -- bool )
   s" HTTP_PASSED_QUEUED" GETENV drop STR:LEN 0<> ;

: SERVE ( -- )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   PORT CFG HTTP-CONFIG:PORT !
   10000 >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

\ A connection to the port with the whole request written.
: ASK ( n -- TCP4:connection ) {: port:n :}
   LOOPBACK TCP4:ADDRESS port TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop s" the connect was rejected" 1 die ENDOF
   ;MATCH {: conn:TCP4:connection :}
   conn s\" GET /passed HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   TCP4:WRITE MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" the request's write failed" 1 die ENDOF
   ;MATCH
   conn ;

\ The bytes read into ANSWER-BUF past n, and whether more may follow.
: READ-MORE ( TCP4:connection n -- n bool ) {: conn:TCP4:connection got:n :}
   conn ANSWER-BUF got + ANSWER-CAP got - TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N got + true ENDOF
      closed OF BLEN>N got + false ENDOF
      failed OF drop s" the answer's read failed" 1 die ENDOF
   ;MATCH ;

\ The whole answer, up to the server's close.
: ANSWER ( TCP4:connection -- str ) {: conn:TCP4:connection :}
   0 begin
      dup ANSWER-CAP >= if s" the answer is too long" 1 die then
      conn swap READ-MORE
   0= until
   ANSWER-BUF swap >str
   conn TCP4:CLOSE MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" the connection's close failed" 1 die ENDOF
   ;MATCH ;

: ANSWERED? ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn ANSWER {: got:str :}
   got s" HTTP/1.1 200 OK" STR:STARTS-WITH?
   got s" passed" STR:ENDS-WITH? and if exit then
   got type cr  s" the answer is not the route's" 1 die ;

: RESTART ( -- )
   ANSWERED TASK:WAIT-SEM
   HTTP:STOP
   PORT ASK {: conn:TCP4:connection :}
   CFG HTTP:START
   conn ANSWERED? ;

: MAIN ( -- )
   0 ANSWERED TASK:SEMAPHORE-INIT
   s" GET" s" /passed" [: PASSED ;] HTTP:ROUTE
   SERVE
   QUEUED? if RESTART else HTTP:PORT ASK ANSWERED? then
   HTTP:STOP ;

MAIN

;package
