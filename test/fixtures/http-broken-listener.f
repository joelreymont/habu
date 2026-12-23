\ http-broken-listener.f - test/http-accept-starved.f's child engine: a listener
\ whose accept breaks, its listening socket shut down, so the process logs the
\ error line and exits with EXIT-STATUS:SYSTEM. A failed check exits 1 with why.
require src/lib/time.f
require src/lib/task.f
require src/lib/net/tcp4.f
require src/lib/os-socket.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/fd-limit.f

package HTTP-BROKEN-LISTENER

$7F000001 constant LOOPBACK

TYPED-VARIABLE CFG HTTP:config
TASK:SEMAPHORE NEVER          \ never signalled: only the process end ends its wait

: SERVE ( -- )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   10000 >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

\ Whether descriptor n is bound to the server's port.
: ON-PORT? ( n -- bool )
   TCP4:>CONNECTION TCP4:CONNECTION-LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N HTTP:PORT = nip ENDOF
      failed OF drop false ENDOF
   ;MATCH ;

\ The listening socket: no connection is made, so it is the one descriptor
\ bound to the server's port.
: LISTEN-FD ( -- n )
   3 begin
      dup FD-LIMIT:SOFT < while
      dup ON-PORT? if exit then
      1+
   repeat
   drop s" no descriptor is bound to the server's port" 1 die ;

: MAIN ( -- )
   0 NEVER TASK:SEMAPHORE-INIT
   SERVE
   LISTEN-FD OS-SOCKET:SHUT-RDWR OS-SOCKET:SHUTDOWN
   0<> if s" the listening socket was not shut down" 1 die then
   NEVER TASK:WAIT-SEM
   s" the listener outlived its broken accept" 1 die ;

MAIN

;package
