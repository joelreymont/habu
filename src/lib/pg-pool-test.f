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
TYPED-VARIABLE CASE-POOL PG:pool          \ the pool a case's waiter borrows from
variable ATTEMPTS                         \ connects the pools made
variable REFUSALS                         \ of those, the ones the server rejected
variable SETUPS
variable FIRST-PID                        \ backend of the case's first borrow
variable SEEN-PID                         \ backend the waiter's body ran on, 0 none
TYPED-VARIABLE SEEN-IDLE bool             \ the waiter's connection was IDLE?

TASK:MIN-STACK TASK:TASK SERVED-WAITER
TASK:MIN-STACK TASK:TASK DIRTY-WAITER
TASK:MIN-STACK TASK:TASK SLEEPER
TASK:MIN-STACK TASK:TASK SLEEP-WAITER
TASK:MIN-STACK TASK:TASK HALTED-WAITER
TASK:MIN-STACK TASK:TASK HALT-TAKER


: SUPER ( -- PG:connection )
   0 SCRIPT-ARGV$ s" " CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr E-CONNECT throw ENDOF
   ;MATCH ;

: SQL ( PG:connection str -- ) [: ;] WITH-RESULT ;

: ROLES ( -- )
   SUPER {: c :}
   c s" drop table if exists habu_pool_lock" SQL
   c s" drop role if exists habu_pool_one" SQL
   c s" create role habu_pool_one login connection limit 1" SQL
   c s" drop role if exists habu_pool_two" SQL
   c s" create role habu_pool_two login connection limit 1" SQL
   c s" create table habu_pool_lock (id int)" SQL
   c s" insert into habu_pool_lock values (1)" SQL
   c s" grant select, update on habu_pool_lock to habu_pool_one" SQL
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
   false SEEN-IDLE ! ;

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
\ Only the cancel ends the sleep.
: SLEEPER-BODY ( PG:connection -- ) {: c :}
   c PID FIRST-PID !
   c s" select pg_sleep(3600)" SQL ;

: SLEEPING ( -- )
   ONE @ [: SLEEPER-BODY ;] WITH-CONNECTION 0 TASK:RETURN ;

\ 0 while FIRST-PID is unset, so the wait covers the sleeper's start too.
: SLEEPS? ( PG:connection -- bool ) {: c :}
   c PARAMS c FIRST-PID @ INT+
   c s" select count(*) from pg_stat_activity where pid=$1 and wait_event='PgSleep'"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT 1 = ;

: AWAIT-SLEEP ( -- )
   SUPER {: c :}
   begin c SLEEPS? 0= while TASK:PAUSE repeat
   c PG:CLOSE ;

TYPED-VARIABLE TWO-INFO ^VEC:vector<u8>   \ conninfo of a second role limited to 1
variable SETUP-SLEEPS                     \ 1 while the next setup sleeps
TASK:MIN-STACK TASK:TASK SETUP-SLEEPER
TASK:MIN-STACK TASK:TASK SETUP-WAITER

: TWO-CONNECT ( -- PG:connect-result )
   TWO-INFO @ VEC:BYTES s" " CONNECT COUNTED ;

\ The first setup records its backend and sleeps until a cancel.
: SLEEPY-SET-UP ( PG:connection -- ) {: c :}
   1 SETUPS atomic-add drop
   SETUP-SLEEPS @ 0= if exit then
   0 SETUP-SLEEPS !
   c PID FIRST-PID !
   c s" select pg_sleep(3600)" SQL ;

: SETUP-SLEEPING ( -- )
   CASE-POOL @ [: drop ;] WITH-CONNECTION 0 TASK:RETURN ;

\ The borrower is halted in its new connection's setup: the connection goes
\ to the waiter marked, which cancels the sleep and runs on that backend.
: SETUP-HALT-CASES ( -- )
   s" a borrower halted in its setup gives the connection back marked" T-LABEL
   RESET 1 SETUP-SLEEPS !
   [: TWO-CONNECT ;] [: SLEEPY-SET-UP ;] POOL-OPEN CASE-POOL !
   [: SETUP-SLEEPING ;] SETUP-SLEEPER TASK:ACTIVATE
   AWAIT-SLEEP
   [: WAITER ;] SETUP-WAITER TASK:ACTIVATE
   SETUP-WAITER QUEUED
   SETUP-SLEEPER TASK:HALT
   SETUP-SLEEPER E-TASK-NO-RESULT JOINED-ERR
   SETUP-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   ATTEMPTS @ 2 T=
   SETUPS @ 2 T=
   CASE-POOL @ POOL-CLOSE ;

: SLEEP-CASES ( -- )
   s" a halted holder's connection is cancelled and reset" T-LABEL
   RESET ONE @ CASE-POOL !
   [: SLEEPING ;] SLEEPER TASK:ACTIVATE
   AWAIT-SLEEP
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


\ The body ends inside its transaction, holding the row's lock, with nobody
\ waiting: kept idle, the connection would hold the lock and the update hang.
: LOCK-BODY ( PG:connection -- ) {: c :}
   c s" begin" SQL
   c s" select id from habu_pool_lock for update" SQL ;

: LOCK-CASES ( -- )
   s" a borrow ended in a transaction, nobody waiting, frees its locks" T-LABEL
   RESET
   ONE @ [: LOCK-BODY ;] WITH-CONNECTION
   SUPER {: c :}
   c s" update habu_pool_lock set id = 2" SQL
   c s" select id from habu_pool_lock" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT
   2 T=
   c PG:CLOSE ;


\ The taker borrows the idle connection with its halt pending, which no PAUSE
\ has served: a halt under the pool's facility would hang the next borrow.
: TAKER ( -- )
   begin TASK:HALTED? until
   ONE @ [: drop ;] WITH-CONNECTION
   TASK:PAUSE
   0 TASK:RETURN ;

: HALT-IDLE-CASES ( -- )
   s" a borrow with a halt pending leaves the pool usable" T-LABEL
   RESET
   ONE @ [: PID FIRST-PID ! ;] WITH-CONNECTION
   [: TAKER ;] HALT-TAKER TASK:ACTIVATE
   HALT-TAKER TASK:HALT
   HALT-TAKER E-TASK-NO-RESULT JOINED-ERR
   ONE @ [: PID ;] WITH-CONNECTION FIRST-PID @ T=
   ATTEMPTS @ 0 T= ;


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
   s" habu_pool_two" INFO TWO-INFO !
   [: ONE-CONNECT ;] [: SET-UP ;] POOL-OPEN ONE !
   SERVED-CASES
   DIRTY-CASES
   SLEEP-CASES
   HALTED-CASES
   HALT-IDLE-CASES
   LOCK-CASES
   SETUP-HALT-CASES
   ONE @ POOL-CLOSE ;

T-RESET
MAIN
T-REPORT

;using
;package
