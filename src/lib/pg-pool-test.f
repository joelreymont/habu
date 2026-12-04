\ pg-pool-test.f - PG's pool against a live PostgreSQL server.
\ test/db/pg-cluster.f runs this file with the cluster's conninfo as its one
\ script argument. Roles with a CONNECTION LIMIT make the server reject a
\ borrower's connect with 53300, the limit a pool waits on.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/test-fsm.f
require src/lib/adt/result.f
require src/lib/pg.f
require src/lib/pg-pool.f

\ A case acts once its waiter is queued, which no public word answers.
package PG
global
: PG-POOL-TEST-QUEUED? ( pool -- bool ) ROW WAITING? ;
;package

package PG-POOL-TEST

using PG

TYPED-VARIABLE ONE-INFO ^VEC:vector<u8>   \ conninfo of a role limited to 1
TYPED-VARIABLE ONE PG:pool
TYPED-VARIABLE BOUNDED PG:pool           \ the superuser's, its setup bounding each
TYPED-VARIABLE CASE-POOL PG:pool          \ the pool a case's waiter borrows from
variable ATTEMPTS                         \ connects the pools made
variable REFUSALS                         \ of those, the ones the server rejected
variable SETUPS
variable FIRST-PID                        \ backend of the case's first borrow
variable SEEN-PID                         \ backend the waiter's body ran on, 0 none
variable HOLDING                          \ 1 once the holder's body runs
TYPED-VARIABLE SEEN-IDLE bool             \ the waiter's connection was IDLE?

TASK:MIN-STACK TASK:TASK SERVED-WAITER
TASK:MIN-STACK TASK:TASK DIRTY-WAITER
TASK:MIN-STACK TASK:TASK SLEEPER
TASK:MIN-STACK TASK:TASK SLEEP-WAITER
TASK:MIN-STACK TASK:TASK HALTED-WAITER
TASK:MIN-STACK TASK:TASK CLOSED-WAITER


: SUPER ( -- PG:connection )
   0 SCRIPT-ARGV$ s" " CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr E-CONNECT throw ENDOF
   ;MATCH ;

: SQL ( PG:connection str -- ) [: ;] WITH-RESULT ;

: ROLES ( -- )
   SUPER {: c :}
   c s" drop role if exists habu_pool_one" SQL
   c s" create role habu_pool_one login connection limit 1" SQL
   c PG:CLOSE ;

: INFO ( str -- ^VEC:vector<u8> ) {: role:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   0 SCRIPT-ARGV$ v VEC:APPEND
   s"  user=" v VEC:APPEND
   role v VEC:APPEND
   v ;

: COUNTED ( PG:connect-result -- PG:connect-result )
   1 ATTEMPTS atomic-add drop
   MATCH PG:connect-result
      connected OF PG-CONNECT--RESULT:CONNECTED ENDOF
      rejected OF 1 REFUSALS atomic-add drop PG-CONNECT--RESULT:REJECTED ENDOF
   ;MATCH ;

: ONE-CONNECT ( -- PG:connect-result )
   ONE-INFO @ VEC:BYTES s" " CONNECT COUNTED ;

: SET-UP ( PG:connection -- ) drop 1 SETUPS atomic-add drop ;

: PID ( PG:connection -- n )
   s" select pg_backend_pid()" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;

: RESET ( -- )
   0 ATTEMPTS ! 0 REFUSALS ! 0 SETUPS ! 0 FIRST-PID ! 0 SEEN-PID !
   0 HOLDING !  false SEEN-IDLE ! ;

: QUEUED ( ^n -- ) {: t:^ :}
   begin
      CASE-POOL @ PG-POOL-TEST-QUEUED? t TASK:DONE? or 0=
   while TASK:PAUSE repeat ;

: WAITER ( -- )
   CASE-POOL @ [: dup IDLE? SEEN-IDLE ! PID SEEN-PID ! ;] WITH-CONNECTION
   0 TASK:RETURN ;

: JOINED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH ;

: JOINED-ERR ( ^n n -- ) {: code:n :}
   TASK:JOIN MATCH result
      ok OF drop false TTRUE ENDOF
      err OF code T= ENDOF
   ;MATCH ;


\ The waiter is rejected 53300 while the first borrow holds the role's one
\ connection, and runs on that connection once it returns.
: SERVED-BODY ( PG:connection -- )
   PID FIRST-PID !
   [: WAITER ;] SERVED-WAITER TASK:ACTIVATE
   SERVED-WAITER QUEUED ;

: SERVED-CASES ( -- )
   s" a refused borrower waits and is served at the first's return" T-LABEL
   RESET ONE @ CASE-POOL !
   ONE @ [: SERVED-BODY ;] WITH-CONNECTION
   SERVED-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   ATTEMPTS @ 2 T=
   REFUSALS @ 1 T=
   SETUPS @ 1 T= ;


\ The connection goes back inside its transaction, so the waiter resets it
\ and runs on the same backend: the role's one connection is never closed.
: DIRTY-BODY ( PG:connection -- ) {: c :}
   c PID FIRST-PID !
   c s" begin" SQL
   [: WAITER ;] DIRTY-WAITER TASK:ACTIVATE
   DIRTY-WAITER QUEUED ;

: DIRTY-CASES ( -- )
   s" a return inside a transaction is reset for the waiter" T-LABEL
   RESET ONE @ CASE-POOL !
   ONE @ [: DIRTY-BODY ;] WITH-CONNECTION
   DIRTY-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   SEEN-IDLE @ TTRUE
   ATTEMPTS @ 1 T=
   REFUSALS @ 1 T=
   SETUPS @ 1 T= ;


\ The holder's task is halted in its statement's wait, so its connection goes
\ back with the statement in flight. The waiter cancels it, resets the session
\ and runs on the same backend; reconnecting would meet 53300 while the old
\ backend still runs its statement, with no connection left to wait for.
: SLEEPER-BODY ( PG:connection -- ) {: c :}
   c PID FIRST-PID !
   1 HOLDING !
   c s" select pg_sleep(10)" SQL ;

: SLEEPING ( -- )
   ONE @ [: SLEEPER-BODY ;] WITH-CONNECTION 0 TASK:RETURN ;

: SLEEP-CASES ( -- )
   s" a halted holder's statement is cancelled and its connection reset" T-LABEL
   RESET ONE @ CASE-POOL !
   [: SLEEPING ;] SLEEPER TASK:ACTIVATE
   begin HOLDING @ 0= while TASK:PAUSE repeat
   [: WAITER ;] SLEEP-WAITER TASK:ACTIVATE
   SLEEP-WAITER QUEUED
   SLEEPER TASK:HALT
   SLEEPER E-TASK-NO-RESULT JOINED-ERR
   SLEEP-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   SEEN-IDLE @ TTRUE
   ATTEMPTS @ 1 T=
   REFUSALS @ 1 T=
   SETUPS @ 1 T= ;


: HALTED-BODY ( PG:connection -- )
   PID FIRST-PID !
   [: WAITER ;] HALTED-WAITER TASK:ACTIVATE
   HALTED-WAITER QUEUED
   HALTED-WAITER TASK:HALT
   HALTED-WAITER E-TASK-NO-RESULT JOINED-ERR
   CASE-POOL @ PG-POOL-TEST-QUEUED? TFALSE ;

: HALTED-CASES ( -- )
   s" a halted waiter leaves the queue" T-LABEL
   RESET ONE @ CASE-POOL !
   ONE @ [: HALTED-BODY ;] WITH-CONNECTION
   SEEN-PID @ 0 T=
   ONE @ [: PID ;] WITH-CONNECTION FIRST-PID @ T=
   ATTEMPTS @ 1 T= ;


: CLOSED-BODY ( PG:connection -- )
   drop
   [: WAITER ;] CLOSED-WAITER TASK:ACTIVATE
   CLOSED-WAITER QUEUED
   ONE @ POOL-CLOSE ;

: CLOSED-CASES ( -- )
   s" POOL-CLOSE gives a waiter E-HANDLE" T-LABEL
   RESET ONE @ CASE-POOL !
   ONE @ [: CLOSED-BODY ;] WITH-CONNECTION
   CLOSED-WAITER E-HANDLE JOINED-ERR
   SEEN-PID @ 0 T= ;


\ The setup's bound; a body's own ends with its borrow.
7000 constant SETUP-MS
5000 constant BODY-MS

: SUPER-CONNECT ( -- PG:connect-result ) 0 SCRIPT-ARGV$ s" " CONNECT ;

: BOUND-SET-UP ( PG:connection -- ) SETUP-MS >MS DEADLINE! ;

: BOUND-MS ( PG:connection -- n ) DEADLINE@ MS>N ;

: REBOUND-BODY ( PG:connection -- ) {: c :}
   c PID FIRST-PID !
   c BOUND-MS SETUP-MS T=
   c BODY-MS >MS DEADLINE! ;

: BOUND-CASES ( -- )
   s" a body's DEADLINE! bound ends with its borrow" T-LABEL
   RESET
   [: SUPER-CONNECT ;] [: BOUND-SET-UP ;] POOL-OPEN BOUNDED !
   BOUNDED @ [: REBOUND-BODY ;] WITH-CONNECTION
   BOUNDED @ [: dup PID SEEN-PID ! BOUND-MS ;] WITH-CONNECTION
   SETUP-MS T=
   SEEN-PID @ FIRST-PID @ T=
   BOUNDED @ POOL-CLOSE ;


\ The BORROW-MACHINE table is spec/PgPoolTable.tla whole, so the table
\ spec/PgPoolFollows.tla ties to the model spec/PgPool.tla is the code's.
: TABLE-CASES ( -- )
   s" BORROW-MACHINE is the table spec/PgPoolTable.tla holds" T-LABEL
   s" src/lib/pg-pool.f" s" BORROW-MACHINE" s" PgPool" TEST-FSM:TABLE-IS-MODEL ;


: MAIN ( -- )
   SCRIPT-ARGC 1 <> if
      s" pg-pool-test: no conninfo argument; test/db/pg-cluster.f runs this file" EXIT-STATUS:USAGE die
   then
   TABLE-CASES
   ROLES
   s" habu_pool_one" INFO ONE-INFO !
   [: ONE-CONNECT ;] [: SET-UP ;] POOL-OPEN ONE !
   SERVED-CASES
   DIRTY-CASES
   SLEEP-CASES
   HALTED-CASES
   CLOSED-CASES
   BOUND-CASES ;

T-RESET
MAIN
T-REPORT

;using
;package
