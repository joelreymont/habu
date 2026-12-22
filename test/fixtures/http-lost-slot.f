\ http-lost-slot.f - test/http-accept-starved.f's child engine: a starved
\ accept whose spare frees no slot the next accept can take. START runs with one
\ placeholder descriptor held, so every descriptor START opens, the spare
\ included, is above it. The soft limit then drops to just above the
\ placeholder, the placeholder closes and a connection takes its slot: the
\ listener's accept fails for want of a descriptor, giving up the spare frees
\ none below the limit, and the accept fails again, so the process logs the
\ error line and exits with EXIT-STATUS:SYSTEM. A failed check exits 1 with why.
require src/lib/time.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/fd-limit.f

package HTTP-LOST-SLOT

$7F000001 constant LOOPBACK
0 constant F-DUPFD

TYPED-VARIABLE CFG HTTP:config

: SERVE ( -- )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   10000 >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

\ The lowest free descriptor, held.
: HOLD ( -- n )
   0 F-DUPFD 0 fcntl {: held:n :}
   held 0 < if s" no descriptor to hold" 1 die then
   held ;

: CONNECT ( -- TCP4:connection )
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop s" the connect was rejected" 1 die ENDOF
   ;MATCH ;

\ The process ends before the connection is readable, else this wait hangs. Its
\ queue is made first, so the wait needs no descriptor.
: MAIN ( -- )
   TASK:QUEUE drop
   HOLD {: held:n :}
   SERVE
   held 1+ FD-LIMIT:SOFT!
   held close
   CONNECT TIME:FOREVER TCP4:READABLE-WITHIN?
   MATCH TCP4:ready-result
      ready OF ENDOF
      idle OF ENDOF
      failed OF drop ENDOF
   ;MATCH
   s" the starved connection was answered" 1 die ;

MAIN

;package
