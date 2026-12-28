\ httpc-lookup-child.f - test/httpc-lookup-test.f runs this program in a
\ user, network and mount namespace whose hosts come from files, then from
\ the one nameserver on 127.0.0.1, tried once for 30 s. This program holds
\ that nameserver: a UDP socket on port 53 that keeps each query until the
\ program answers it NXDOMAIN. A SEND to a name the files lack waits for the
\ lookup at most its 2000 ms deadline and fails `timeout`; once answered, the
\ lookup it left gives back its descriptors, and a later SEND reaps it.
HB-TARGET-LINUX? ?TARGET
require src/lib/string.f
require src/lib/le.f
require src/lib/be.f
require src/lib/number/types.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/time.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/test/eval.f
require src/lib/net/datagram.f
require src/lib/net/udp4.f
require src/lib/net/httpc.f
require test/lookup-namespace.f

package HTTPC-LOOKUP-CHILD
private

2000 constant DEADLINE-MS
\ How long past its deadline SEND may return: the lookup task's start and
\ the wake of SEND's poll.
500 constant LATE-MS
$10000 constant ROOM-CAP
64 constant SPAN-CAP
512 constant QUERY-CAP                  \ RFC 1035's largest UDP message
$7F000001 constant LOOPBACK
16 constant SOCKADDR-IN                 \ a query's sender
1 constant F-GETFD
64 constant FD-SCAN                     \ above every descriptor this holds

CAST: N>BLEN ( n -- NUMBER:byte-len )

create ROOM ROOM-CAP allot
create SPAN SPAN-CAP allot
create FROM SOCKADDR-IN allot
create FROM-LEN 4 allot
variable SINK
TYPED-VARIABLE LINK HTTPC:conn
TYPED-VARIABLE QUERY ^VEC:vector<u8>

: OPEN-FDS ( -- n )
   0 FD-SCAN 0 do i F-GETFD 0 fcntl 0 >= if 1+ then loop ;

: BIND-SINK ( -- bool )
   LOOPBACK UDP4:ADDRESS LOOKUP-NAMESPACE:DNS-PORT UDP4:PORT UDP4:BIND
   MATCH UDP4:open-result
      opened OF UDP4:SOCKET>N SINK ! true ENDOF
      failed OF UDP4:ERRNO>N drop false ENDOF
   ;MATCH ;

\ The next query held, without waiting, its sender in FROM.
: QUERY? ( -- bool )
   QUERY @ 0 VEC:RESIZE
   SOCKADDR-IN FROM-LEN LE:U32!
   SINK @ QUERY @ QUERY-CAP N>BLEN 0 >MS FROM FROM-LEN DATAGRAM:RECEIVE
   MATCH DATAGRAM:receive-result
      packet OF drop true ENDOF
      truncated OF drop false ENDOF
      timeout OF false ENDOF
      failed OF DATAGRAM:ERRNO>N drop false ENDOF
   ;MATCH ;

\ The query as its answer: a response, recursion available, NXDOMAIN.
: NXDOMAIN ( -- )
   QUERY @ VEC:BYTES STR:DATA {: q:^u8 :}
   q 2 + c@ $80 or >U8 q 2 + c!
   $83 q 3 + c! ;

: ANSWER ( -- )
   NXDOMAIN
   SINK @ UDP4:>SOCKET LOOPBACK UDP4:ADDRESS
   FROM 2 + BE:U16@ UDP4:PORT QUERY @ VEC:BYTES UDP4:SEND
   MATCH UDP4:status
      ok OF ENDOF
      failed OF UDP4:ERRNO>N drop ENDOF
   ;MATCH ;

: ANSWER-ALL ( -- ) begin QUERY? while ANSWER repeat ;

\ One SEND on a fresh conn to the origin, with both deadlines DEADLINE-MS,
\ and the NEXT after it, which fails.
: SEND-TO ( str -- HTTPC:chunk-result ) {: o:str :}
   LINK o s" " ROOM ROOM-CAP HTTPC:OPEN TTRUE
   LINK s" GET" s" /" HTTPC:REQUEST
   LINK DEADLINE-MS DEADLINE-MS HTTPC:DEADLINES!
   LINK s" " HTTPC:SEND
   LINK SPAN SPAN-CAP >LEN HTTPC:NEXT ;

: FAULT-IS ( HTTPC:chunk-result HTTPC:fault -- ) {: f:HTTPC:fault :}
   MATCH HTTPC:chunk-result
      chunk OF 2drop false ENDOF
      response OF drop false ENDOF
      failed OF HTTPC:FAULT$ f HTTPC:FAULT$ T$= true ENDOF
   ;MATCH TTRUE ;

: DROP-RESULT ( HTTPC:chunk-result -- )
   MATCH HTTPC:chunk-result
      chunk OF 2drop ENDOF
      response OF drop ENDOF
      failed OF drop ENDOF
   ;MATCH ;

\ task-test.f's probe: a task variable's claim, E-TASK-USER while any task is
\ live, else 0 with LIVE made. No task but a lookup's runs here.
: PROBE ( -- n ) s" TASK:+USER LIVE n" TEST-EVAL:RC ;

: TEST-LOOKUP ( -- )
   OPEN-FDS {: fds:n :}
   TIME:MONO-NS {: started:n :}
   s" http://unresolvable.example" SEND-TO
   started TIME:ELAPSED-MS {: took:n :}
   s" a lookup that outlasts the deadline fails `timeout`" T-LABEL
   HTTPC-FAULT:TIMEOUT FAULT-IS
   s" SEND returns within LATE-MS of its deadline" T-LABEL
   took DEADLINE-MS LATE-MS + < TTRUE
   LINK HTTPC:CLOSE
   s" the lookup left keeps its task live" T-LABEL
   PROBE E-TASK-USER T=
   [: ANSWER-ALL s" http://127.0.0.1:1" SEND-TO DROP-RESULT LINK HTTPC:CLOSE
      PROBE 0= ;] TEST-WAIT:POLL
   [: ANSWER-ALL OPEN-FDS fds = ;] TEST-WAIT:POLL
   s" the lookup left gives back its descriptors once answered" T-LABEL
   OPEN-FDS fds T=
   s" a SEND to 127.0.0.1 dials, which nothing takes" T-LABEL
   s" http://127.0.0.1:1" SEND-TO HTTPC-FAULT:CONNECT FAULT-IS
   LINK HTTPC:CLOSE ;

public

: RUN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW QUERY !
   s" the nameserver binds 127.0.0.1:53" T-LABEL
   BIND-SINK dup TTRUE if TEST-LOOKUP then
   T-REPORT ;

;package

HTTPC-LOOKUP-CHILD:RUN
