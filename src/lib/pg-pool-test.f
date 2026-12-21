\ pg-pool-test.f - PG's pool against a live PostgreSQL server.
\ test/db/pg-cluster.f runs this file in the run's database on the host's
\ server, with that database's conninfo as its one script argument. Roles with a CONNECTION LIMIT make the server reject a
\ borrower's connect with 53300, the limit a pool waits on.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/test-fsm.f
require src/lib/adt/result.f
require src/lib/pg.f
require src/lib/pg-pool.f

\ A case acts once its waiters are queued, which no public word answers.
package PG

: WAITERS ( ^party-rec -- n )
   LAST-WAITER {: last:^ :}
   0 last begin
      BORROW-NEXT @ swap 1 + swap
   dup last = until drop ;

: ALL-WAITERS ( ^pool-rec -- n )
   POOL-REC-LAST @ MATCH nullable
      none OF 0 exit ENDOF
      some OF ENDOF
   ;MATCH {: last:^ :}
   0 last begin
      PARTY-REC-NEXT @ dup WAITERS {: y:^ n:n :} n + y
   dup last = until drop ;

global
: PG-POOL-TEST-QUEUED? ( pool -- bool ) REC WAITING? ;
: PG-POOL-TEST-WAITERS ( pool -- n )
   REC dup LOCK dup ALL-WAITERS swap UNLOCK ;
: PG-POOL-TEST-ROOM-MS ( -- n ) ROOM-MAX-MS ;

\ The reaper's next due, read under the pool's lock once ms have passed in it,
\ as a reaper whose SHED ran long reads it.
: PG-POOL-TEST-DUE-AFTER ( pool n -- n ) {: pl:pool ms:n :}
   pl REC {: p:^ :}
   p LOCK
   ms >MS TASK:SLEEP
   p NEXT-DUE
   p UNLOCK ;
;package

package PG-POOL-TEST

using PG

TYPED-VARIABLE ONE-INFO ^VEC:vector<u8>   \ conninfo of the case's role, limited to 1
TYPED-VARIABLE SLOW-INFO ^VEC:vector<u8>  \ conninfo naming SLOW's sessions
TYPED-VARIABLE SLOW PG:pool               \ its setup sleeps while SLOWING is 1
variable SLOWING
TYPED-VARIABLE CASE-POOL PG:pool          \ the pool a case's waiter borrows from
variable ATTEMPTS                         \ connects the pools made
variable REFUSALS                         \ of those, the ones the server rejected
variable SETUPS
variable FIRST-PID                        \ backend of the case's first borrow
variable SEEN-PID                         \ backend the waiter's body ran on, 0 none
TYPED-VARIABLE SEEN-IDLE bool             \ the waiter's connection was IDLE?
TYPED-VARIABLE KEPT PG:connection          \ the connection a body kept past its borrow

TASK:MIN-STACK TASK:TASK SERVED-WAITER
TASK:MIN-STACK TASK:TASK DIRTY-WAITER
TASK:MIN-STACK TASK:TASK SLEEPER
TASK:MIN-STACK TASK:TASK SLEEP-WAITER
TASK:MIN-STACK TASK:TASK HALTED-WAITER
TASK:MIN-STACK TASK:TASK HALT-TAKER
TASK:MIN-STACK TASK:TASK LONE-SLEEPER
TASK:MIN-STACK TASK:TASK SETTING-UP


\ A connection outside any pool, the quotation's, which waits for room as a
\ pool's borrow does.
: CLIENT ( [ -- PG:connect-result ] -- PG:connection )
   CONNECT-WAITING MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr E-CONNECT throw ENDOF
   ;MATCH ;

: SUPER ( -- PG:connection ) [: 0 SCRIPT-ARGV$ s" " CONNECT ;] CLIENT ;

: SQL ( PG:connection str -- ) [: ;] WITH-RESULT ;

\ Role names start with the run's database, roles being the server's. A
\ session holds its role's room past its close: each limited case has its own.
TYPED-VARIABLE DB-NAME ^VEC:vector<u8>

: DB-NAME! ( PG:connection -- ) {: c :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   c s" select current_database()"
   [: 0 >ROW 0 >COL TEXT$ v VEC:APPEND ;] WITH-RESULT
   v DB-NAME ! ;

: ROLE+ ( str ^VEC:vector<u8> -- ) {: tail:str v:^ :}
   DB-NAME @ VEC:BYTES v VEC:APPEND
   tail v VEC:APPEND ;

: ROLE-SQL ( PG:connection str str -- ) {: c head:str tail:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   head v VEC:APPEND
   tail v ROLE+
   c v VEC:BYTES SQL
   v VEC:DELETE ;

: ROLES ( -- )
   SUPER {: c :}
   c DB-NAME!
   c s" create role " s" _served login connection limit 1" ROLE-SQL
   c s" create role " s" _known login connection limit 1" ROLE-SQL
   c s" create role " s" _dirty login connection limit 1" ROLE-SQL
   c s" create role " s" _sleep login connection limit 1" ROLE-SQL
   c s" create role " s" _quit login connection limit 1" ROLE-SQL
   c s" create role " s" _turn login connection limit 1" ROLE-SQL
   c s" create role " s" _turnhalt login connection limit 1" ROLE-SQL
   c s" create role " s" _haltidle login connection limit 1" ROLE-SQL
   c s" create role " s" _lock login connection limit 1" ROLE-SQL
   c s" create role " s" _lone login connection limit 1" ROLE-SQL
   c s" create role " s" _kept login connection limit 1" ROLE-SQL
   c s" create role " s" _two login connection limit 1" ROLE-SQL
   c s" create role " s" _full login connection limit 1" ROLE-SQL
   c s" create role " s" _halted login connection limit 1" ROLE-SQL
   c s" create role " s" _waiting login connection limit 1" ROLE-SQL
   c s" create role " s" _freed login connection limit 2" ROLE-SQL
   c s" create role " s" _freedhalt login connection limit 2" ROLE-SQL
   c s" create table habu_pool_lock (id int)" SQL
   c s" insert into habu_pool_lock values (1)" SQL
   c s" grant select, update on habu_pool_lock to " s" _lock" ROLE-SQL
   c PG:CLOSE ;

: INFO ( str -- ^VEC:vector<u8> ) {: more:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   0 SCRIPT-ARGV$ v VEC:APPEND
   s"  " v VEC:APPEND
   more v VEC:APPEND
   v ;

: ROLE-INFO ( str -- ^VEC:vector<u8> )
   s" user=" INFO tuck ROLE+ ;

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

\ Opens a fresh pool, CASE-POOL, of the case's role, named by its
\ tail.
: CASE-OPEN ( str -- )
   ROLE-INFO ONE-INFO !
   [: ONE-CONNECT ;] [: SET-UP ;] 0 POOL-OPEN CASE-POOL ! ;

\ Closes the case's pool, with nothing lent.
: CASE-CLOSE ( -- )
   CASE-POOL @ POOL-CLOSE
   ONE-INFO @ VEC:DELETE ;

: QUEUED ( ^n -- ) {: t:^ :}
   [: CASE-POOL @ PG-POOL-TEST-QUEUED? t TASK:DONE? or ;]
   TEST-WAIT:POLL ;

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


\ The waiter, refused 53300 while the first borrow holds the role's one
\ connection, runs on it once it returns: two connects, one refused, one setup.
: SERVED-BODY ( PG:connection -- )
   PID FIRST-PID !
   [: WAITER ;] SERVED-WAITER TASK:ACTIVATE
   SERVED-WAITER QUEUED ;

: SERVED-CASES ( -- )
   s" a refused borrower waits and is served at the first's return" T-LABEL
   RESET s" _served" CASE-OPEN
   CASE-POOL @ [: SERVED-BODY ;] WITH-CONNECTION
   SERVED-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   ATTEMPTS @ 2 T=
   REFUSALS @ 1 T=
   SETUPS @ 1 T=
   CASE-CLOSE ;


\ Borrowers come one at a time, nobody queued, each served by the last's
\ return, the pool holding the role's room: a refusal per ROOM-MAX-MS at most.
20 constant ROOM-K

STRUCTURE holder DERIVE addr
   FIELD task ^n
   FIELD go n                               \ atomic, 1 once it may return
   FIELD held n                             \ atomic, 1 once its body runs
;STRUCTURE

: HOLDS? ( ^holder -- bool ) HOLDER-HELD atomic@ 0<> ;

: HOLDER-BODY ( ^holder -- ) {: h:^ :}
   CASE-POOL @ [: drop 1 h HOLDER-HELD atomic!
      [: h HOLDER-GO atomic@ 0<> ;] TEST-WAIT:POLL ;] WITH-CONNECTION
   0 TASK:RETURN ;

\ Starts a borrower of CASE-POOL whose body holds the connection until its go.
: HOLDER-START ( -- ^holder )
   HEAP:ALLOCATOR [type] holder ALLOC:NEW {: h:^ :}
   0 h HOLDER-GO !  0 h HOLDER-HELD !
   TASK:MIN-STACK TASK:NEW h HOLDER-TASK !
   h [: HOLDER-BODY ;] h HOLDER-TASK @ TASK:ACTIVATE-WITH
   h ;

: HOLDER-END ( ^holder -- ) {: h:^ :}
   1 h HOLDER-GO atomic!
   h HOLDER-TASK @ JOINED
   h HOLDER-TASK @ TASK:FREE
   HEAP:ALLOCATOR h ALLOC:DELETE ;

\ Waits until the borrower holds the connection or its task ended.
: SETTLED ( ^holder -- ) {: h:^ :}
   [: h HOLDS? h HOLDER-TASK @ TASK:DONE? or ;] TEST-WAIT:POLL
   h HOLDS? TTRUE ;

\ The next borrower queues, refused or not, before the holder returns.
: NEXT-HOLDER ( ^holder -- ^holder ) {: prev:^ :}
   HOLDER-START {: h:^ :}
   [: CASE-POOL @ PG-POOL-TEST-WAITERS 1 = h HOLDER-TASK @ TASK:DONE? or ;]
   TEST-WAIT:POLL
   prev HOLDER-END
   h SETTLED
   h ;

\ A REFUSALS over the bound fails as `expected <bound> got <REFUSALS>`.
: KNOWN-FULL-CASES ( -- )
   s" a pool holding its role's whole room asks it again at most once a second" T-LABEL
   RESET s" _known" CASE-OPEN
   TIME:MONO-NS {: t0:n :}
   HOLDER-START dup SETTLED
   ROOM-K 0 ?do NEXT-HOLDER loop
   1 t0 TIME:ELAPSED-MS PG-POOL-TEST-ROOM-MS / + {: bound:n :}
   REFUSALS @ dup bound min T=
   TIME:MONO-NS {: t1:n :}
   [: t1 TIME:ELAPSED-MS PG-POOL-TEST-ROOM-MS > ;] TEST-WAIT:POLL
   REFUSALS @ {: n:n :}
   NEXT-HOLDER
   REFUSALS @ n 1 + T=
   HOLDER-END
   CASE-CLOSE ;


\ The connection goes back inside its transaction, so the waiter, refused
\ once, resets it and runs on the same backend, never closed: one setup.
: DIRTY-BODY ( PG:connection -- ) {: c :}
   RESET
   c PID FIRST-PID !
   c s" begin" SQL
   [: WAITER ;] DIRTY-WAITER TASK:ACTIVATE
   DIRTY-WAITER QUEUED ;

: DIRTY-CASES ( -- )
   s" a return inside a transaction is reset for the waiter" T-LABEL
   s" _dirty" CASE-OPEN
   CASE-POOL @ [: DIRTY-BODY ;] WITH-CONNECTION
   DIRTY-WAITER JOINED
   SEEN-PID @ FIRST-PID @ T=
   SEEN-IDLE @ TTRUE
   ATTEMPTS @ 1 T=
   REFUSALS @ 1 T=
   SETUPS @ 1 T=
   CASE-CLOSE ;


\ The halted holder's connection goes back mid-statement; the waiter cancels
\ and resets it on the same backend, as a reconnect meets 53300 while it runs.
: SLEEPER-BODY ( PG:connection -- ) {: c :}
   RESET
   c PID FIRST-PID !
   c s" select pg_sleep(3600)" SQL ;

: SLEEPING ( -- )
   CASE-POOL @ [: SLEEPER-BODY ;] WITH-CONNECTION 0 TASK:RETURN ;

\ 0 while FIRST-PID is unset, so the wait covers the sleeper's start too.
: SLEEPS? ( PG:connection -- bool ) {: c :}
   c PARAMS c FIRST-PID @ INT+
   c s" select count(*) from pg_stat_activity where pid=$1 and wait_event='PgSleep'"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT 1 = ;

: AWAIT-SLEEP ( -- )
   SUPER {: c :}
   [: c SLEEPS? ;] TEST-WAIT:POLL
   c PG:CLOSE ;

TYPED-VARIABLE TWO-INFO ^VEC:vector<u8>   \ conninfo of SETUP-HALT-CASES' role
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
   s" _two" ROLE-INFO TWO-INFO !
   [: TWO-CONNECT ;] [: SLEEPY-SET-UP ;] 0 POOL-OPEN CASE-POOL !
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
   CASE-POOL @ POOL-CLOSE
   TWO-INFO @ VEC:DELETE ;

: SLEEP-CASES ( -- )
   s" a halted holder's connection is cancelled and reset" T-LABEL
   s" _sleep" CASE-OPEN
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
   SETUPS @ 1 T=
   CASE-CLOSE ;


\ It counts from the first borrow's hold: the halted waiter's refused
\ connect; the next borrow takes the idle connection.
: HALTED-BODY ( PG:connection -- )
   RESET
   PID FIRST-PID !
   [: WAITER ;] HALTED-WAITER TASK:ACTIVATE
   HALTED-WAITER QUEUED
   HALTED-WAITER TASK:HALT
   HALTED-WAITER E-TASK-NO-RESULT JOINED-ERR
   CASE-POOL @ PG-POOL-TEST-QUEUED? TFALSE ;

: HALTED-CASES ( -- )
   s" a halted waiter leaves the queue" T-LABEL
   s" _quit" CASE-OPEN
   CASE-POOL @ [: HALTED-BODY ;] WITH-CONNECTION
   SEEN-PID @ 0 T=
   CASE-POOL @ [: PID ;] WITH-CONNECTION FIRST-PID @ T=
   ATTEMPTS @ 1 T=
   CASE-CLOSE ;


\ The body ends inside its transaction, holding the row's lock, with nobody
\ waiting: kept idle, the connection would hold the lock and the update hang.
: LOCK-BODY ( PG:connection -- ) {: c :}
   c s" begin" SQL
   c s" select id from habu_pool_lock for update" SQL ;

: LOCK-CASES ( -- )
   s" a borrow ended in a transaction, nobody waiting, frees its locks" T-LABEL
   RESET s" _lock" CASE-OPEN
   CASE-POOL @ [: LOCK-BODY ;] WITH-CONNECTION
   SUPER {: c :}
   c s" update habu_pool_lock set id = 2" SQL
   c s" select id from habu_pool_lock" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT
   2 T=
   c PG:CLOSE
   CASE-CLOSE ;


\ The taker borrows the idle connection with its halt pending, unserved: a
\ halt under the pool's facility would hang the next borrow; WAIT serves none.
: TAKER ( -- )
   begin TASK:HALTED? 0= while TASK:WAIT repeat
   CASE-POOL @ [: drop ;] WITH-CONNECTION
   TASK:PAUSE
   0 TASK:RETURN ;

: HALT-IDLE-CASES ( -- )
   s" a borrow with a halt pending leaves the pool usable" T-LABEL
   s" _haltidle" CASE-OPEN
   CASE-POOL @ [: RESET PID FIRST-PID ! ;] WITH-CONNECTION
   [: TAKER ;] HALT-TAKER TASK:ACTIVATE
   HALT-TAKER TASK:HALT
   HALT-TAKER E-TASK-NO-RESULT JOINED-ERR
   CASE-POOL @ [: PID ;] WITH-CONNECTION FIRST-PID @ T=
   ATTEMPTS @ 0 T=
   CASE-CLOSE ;


\ The holder is halted in its statement, nobody waiting, so the pool drops
\ it; the next borrower, refused 53300 meanwhile, waits for the drain's end.
: LONE-SLEEPING ( -- )
   CASE-POOL @ [: dup PID FIRST-PID ! s" select pg_sleep(3600)" SQL ;]
   WITH-CONNECTION
   0 TASK:RETURN ;

: BORROWED ( pool -- n ) [: [: drop ;] WITH-CONNECTION ;] catch ;

: LONE-CASES ( -- )
   s" a halted holder's room, nobody waiting, goes to the next borrower" T-LABEL
   RESET s" _lone" CASE-OPEN
   [: LONE-SLEEPING ;] LONE-SLEEPER TASK:ACTIVATE
   AWAIT-SLEEP
   LONE-SLEEPER TASK:HALT
   LONE-SLEEPER E-TASK-NO-RESULT JOINED-ERR
   CASE-POOL @ BORROWED 0 T=
   CASE-CLOSE ;


: PID-GONE? ( PG:connection -- bool ) {: c :}
   c PARAMS c FIRST-PID @ INT+
   c s" select count(*) from pg_stat_activity where pid=$1"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT 0= ;

\ Waits until FIRST-PID's session has ended. One that never ends hangs here,
\ so the case is printed first: the hung run's output ends with its name.
: AWAIT-GONE ( -- )
   T-LABEL.
   SUPER {: c :}
   [: c PID-GONE? ;] TEST-WAIT:POLL
   c PG:CLOSE ;


\ A borrower halted in its setup leaves no session behind: once its drain
\ ends, the next borrow's session is the only one SLOW's conninfo names.
: SLOW-CONNECT ( -- PG:connect-result )
   SLOW-INFO @ VEC:BYTES s" " CONNECT ;

: SLOW-SET-UP ( PG:connection -- ) {: c :}
   SLOWING @ 0= if exit then
   c PID FIRST-PID !
   c s" select pg_sleep(3600)" SQL ;

: SESSIONS ( PG:connection -- n )
   s" select count(*) from pg_stat_activity where application_name = 'habu_pool_slow' and datname = current_database()"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;

: SLOW-ALONE? ( -- bool ) SLOW @ [: SESSIONS ;] WITH-CONNECTION 1 = ;

: SETUP-CASES ( -- )
   s" a borrower halted in its setup, nobody waiting, leaves no session" T-LABEL
   RESET 1 SLOWING !
   s" application_name=habu_pool_slow" INFO SLOW-INFO !
   [: SLOW-CONNECT ;] [: SLOW-SET-UP ;] 0 POOL-OPEN SLOW !
   [: SLOW @ [: drop ;] WITH-CONNECTION 0 TASK:RETURN ;]
   SETTING-UP TASK:ACTIVATE
   AWAIT-SLEEP
   SETTING-UP TASK:HALT
   SETTING-UP E-TASK-NO-RESULT JOINED-ERR
   0 SLOWING !
   AWAIT-GONE
   SLOW-ALONE? TTRUE
   SLOW @ POOL-CLOSE
   SLOW-INFO @ VEC:DELETE ;


\ The holder reads none of its large result, so it is halted with the session
\ blocked in ClientWrite, nobody borrowing: only a drain that reads ends it.
TASK:MIN-STACK TASK:TASK STREAMER

: STREAMING ( -- )
   CASE-POOL @ [: dup PID FIRST-PID !
      s" select repeat('x', 1000) from generate_series(1, 10000000)" SEND
      begin TASK:WAIT 0 TASK:HALT-UNWIND again ;]
   WITH-CONNECTION ;

: WRITE-BLOCKED? ( PG:connection -- bool ) {: c :}
   c PARAMS c FIRST-PID @ INT+
   c s" select count(*) from pg_stat_activity where pid=$1 and wait_event='ClientWrite'"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT 1 = ;

: STREAM-BODY ( PG:connection -- ) {: c :}
   [: STREAMING ;] STREAMER TASK:ACTIVATE
   [: c WRITE-BLOCKED? STREAMER TASK:DONE? or ;]
   TEST-WAIT:POLL ;

\ A pool of the script's own conninfo, its idle bound in ms.
: SUPER-POOL ( n -- PG:pool ) {: bound:n :}
   [: 0 SCRIPT-ARGV$ s" " CONNECT ;] [: drop ;] bound POOL-OPEN ;

: STREAM-HALTED ( -- )
   RESET
   0 SUPER-POOL CASE-POOL !
   CASE-POOL @ [: STREAM-BODY ;] WITH-CONNECTION
   STREAMER TASK:HALT
   STREAMER E-TASK-NO-RESULT JOINED-ERR ;

: DRAIN-CASES ( -- )
   s" a dropped session's output is read, nobody borrowing, so it ends" T-LABEL
   STREAM-HALTED
   AWAIT-GONE
   CASE-POOL @ POOL-CLOSE ;

: CLOSE-DRAIN-CASES ( -- )
   s" a pool closed while a drain reads ends the dropped session" T-LABEL
   STREAM-HALTED
   CASE-POOL @ POOL-CLOSE
   AWAIT-GONE ;


\ Once its borrow ends, a connection the body kept is no task's: closing it
\ throws, and the pool lends it again.
: KEPT-CASES ( -- )
   s" a connection kept past its borrow cannot be closed by its body" T-LABEL
   s" _kept" CASE-OPEN
   CASE-POOL @ [: KEPT ! ;] WITH-CONNECTION
   [: KEPT @ PG:CLOSE ;] PG:E-HANDLE TTHROWSQ
   CASE-POOL @ [: PID ;] WITH-CONNECTION 0 > TTRUE
   CASE-CLOSE ;


500 constant IDLE-MS                      \ the idle bound a case waits out
$7FFFFFFF constant FAR-IDLE-MS            \ 24 days: nothing idle ages in a case

: LENT-PID ( -- n ) CASE-POOL @ [: PID ;] WITH-CONNECTION ;

\ A connection given back within the bound is lent again.
: IDLE-KEPT-CASES ( -- )
   s" a connection idle within the pool's bound is lent again" T-LABEL
   FAR-IDLE-MS SUPER-POOL CASE-POOL !
   LENT-PID LENT-PID T=
   CASE-POOL @ POOL-CLOSE ;

\ One left idle past it is closed with nobody borrowing or returning, and
\ its session ends.
: IDLE-CLOSED-CASES ( -- )
   s" a connection idle past the pool's bound is closed, nobody borrowing" T-LABEL
   IDLE-MS SUPER-POOL CASE-POOL !
   LENT-PID FIRST-PID !
   AWAIT-GONE
   CASE-POOL @ POOL-CLOSE ;

\ One that outlived the bound before the reaper read its due is due at once,
\ never at a deadline that does not pass.
: IDLE-OVERDUE-CASES ( -- )
   s" a connection idle past the bound when the reaper looks is due at once" T-LABEL
   IDLE-MS SUPER-POOL CASE-POOL !
   LENT-PID FIRST-PID !
   CASE-POOL @ IDLE-MS 2 * PG-POOL-TEST-DUE-AFTER mono-ns <= TTRUE
   CASE-POOL @ POOL-CLOSE ;

: IDLE-CASES ( -- )
   IDLE-KEPT-CASES
   IDLE-CLOSED-CASES
   IDLE-OVERDUE-CASES ;


\ Borrowers that ask at once with nothing idle: the pool connects one at a
\ time, each connect's end telling the next waiter, until all hold at once.
8 constant BURST-N
variable IN-FLIGHT                        \ connects under way
variable OVERLAPS                         \ connects begun while one was under way
variable HOLDING                          \ burst borrowers holding

\ The yield gives the other borrowers time to ask while this connect runs.
: FLIGHT-CONNECT ( -- PG:connect-result )
   1 IN-FLIGHT atomic-add 0<> if 1 OVERLAPS atomic-add drop then
   TASK:PAUSE
   0 SCRIPT-ARGV$ s" " CONNECT COUNTED
   -1 IN-FLIGHT atomic-add drop ;

: HOLD-ALL ( PG:connection -- )
   drop 1 HOLDING atomic-add drop
   [: HOLDING atomic@ BURST-N >= ;] TEST-WAIT:POLL ;

: BURSTER ( -- )
   CASE-POOL @ [: HOLD-ALL ;] WITH-CONNECTION 0 TASK:RETURN ;

: BURST-START ( ^VEC:vector<^n> -- ) {: v:^ :}
   BURST-N 0 ?do
      TASK:MIN-STACK TASK:NEW {: t:^ :}
      t v VEC:PUSH !
      [: BURSTER ;] t TASK:ACTIVATE
   loop ;

: BURST-JOIN ( ^VEC:vector<^n> -- ) {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT @ {: t:^ :}
      t JOINED  t TASK:FREE
   loop ;

: BURST-CASES ( -- )
   s" borrowers asking at once with nothing idle connect one at a time" T-LABEL
   RESET 0 IN-FLIGHT ! 0 OVERLAPS ! 0 HOLDING !
   [: FLIGHT-CONNECT ;] [: drop ;] 0 POOL-OPEN CASE-POOL !
   HEAP:ALLOCATOR 0 [type] ^n VEC:NEW {: v:^ :}
   v BURST-START
   v BURST-JOIN
   v VEC:DELETE
   OVERLAPS @ 0 T=
   ATTEMPTS @ BURST-N T=
   CASE-POOL @ POOL-CLOSE ;


TASK:MIN-STACK TASK:TASK FAIL-DIALER
TASK:MIN-STACK TASK:TASK FAIL-WAITER
TYPED-VARIABLE NONE-INFO ^VEC:vector<u8>  \ conninfo of a role that does not exist
variable DIALS                            \ connects FAIL-CONNECT began

\ The first connect is rejected once a borrower waits behind it.
: FAIL-CONNECT ( -- PG:connect-result )
   1 DIALS atomic-add 0<> if 0 SCRIPT-ARGV$ s" " CONNECT COUNTED exit then
   [: CASE-POOL @ PG-POOL-TEST-QUEUED? ;] TEST-WAIT:POLL
   NONE-INFO @ VEC:BYTES s" " CONNECT COUNTED ;

: FAIL-CASES ( -- )
   s" a failed connect tells the borrower waiting behind it to connect" T-LABEL
   RESET 0 DIALS !
   s" user=habu_pool_none" INFO NONE-INFO !
   [: FAIL-CONNECT ;] [: drop ;] 0 POOL-OPEN CASE-POOL !
   [: CASE-POOL @ [: drop ;] WITH-CONNECTION 0 TASK:RETURN ;] FAIL-DIALER TASK:ACTIVATE
   [: DIALS atomic@ 0<> ;] TEST-WAIT:POLL
   [: WAITER ;] FAIL-WAITER TASK:ACTIVATE
   FAIL-DIALER E-CONNECT JOINED-ERR
   FAIL-WAITER JOINED
   SEEN-PID @ 0 > TTRUE
   ATTEMPTS @ 2 T=
   NONE-INFO @ VEC:DELETE
   CASE-POOL @ POOL-CLOSE ;


\ Another client holds the role's one connection, so the server refuses the
\ pool's connect 53300 while the pool holds none of its own to wait for.
TYPED-VARIABLE FULL-INFO ^VEC:vector<u8>  \ conninfo of the case's own role
TASK:MIN-STACK TASK:TASK CROWDED-WAITER
TASK:MIN-STACK TASK:TASK CROWDED-HALTED
TASK:MIN-STACK TASK:TASK CROWDED-NEXT

: FULL-CONNECT ( -- PG:connect-result )
   FULL-INFO @ VEC:BYTES s" " CONNECT COUNTED ;

: FULL-POOL ( -- PG:pool ) [: FULL-CONNECT ;] [: drop ;] 0 POOL-OPEN ;

: AWAIT-REFUSAL ( -- ) [: REFUSALS atomic@ 0 > ;] TEST-WAIT:POLL ;

\ The client holding the role's one connection.
: CROWD ( str -- PG:connection )
   ROLE-INFO FULL-INFO !
   [: FULL-INFO @ VEC:BYTES s" " CONNECT ;] CLIENT ;

: UNCROWD ( -- )
   CASE-POOL @ POOL-CLOSE
   FULL-INFO @ VEC:DELETE ;

\ The borrower waits for room and connects once the other client leaves.
: CROWDED-CASES ( -- )
   s" a borrower refused with no connection of its own connects once room frees" T-LABEL
   RESET
   s" _full" CROWD {: c :}
   FULL-POOL CASE-POOL !
   [: WAITER ;] CROWDED-WAITER TASK:ACTIVATE
   AWAIT-REFUSAL
   c PG:CLOSE
   CROWDED-WAITER JOINED
   SEEN-PID @ 0 > TTRUE
   UNCROWD ;

\ A borrower halted while it waits for room passes the pool's one connect to
\ the borrower queued behind it, which connects once the other client leaves.
: CROWDED-HALT-CASES ( -- )
   s" a borrower halted waiting for room passes the connect on" T-LABEL
   RESET
   s" _halted" CROWD {: c :}
   FULL-POOL CASE-POOL !
   [: WAITER ;] CROWDED-HALTED TASK:ACTIVATE
   AWAIT-REFUSAL
   [: WAITER ;] CROWDED-NEXT TASK:ACTIVATE
   CROWDED-NEXT QUEUED
   CROWDED-HALTED TASK:HALT
   CROWDED-HALTED E-TASK-NO-RESULT JOINED-ERR
   c PG:CLOSE
   CROWDED-NEXT JOINED
   SEEN-PID @ 0 > TTRUE
   UNCROWD ;


\ The pool holds one of the role's two connections and another client the
\ other, so a borrower's connect is refused `full` and the room is known full.
TASK:MIN-STACK TASK:TASK FREED-WAITER
TASK:MIN-STACK TASK:TASK FREED-HEAD
TASK:MIN-STACK TASK:TASK FREED-NEXT

: WAITERS= ( n -- ) {: n:n :}
   [: CASE-POOL @ PG-POOL-TEST-WAITERS n = ;] TEST-WAIT:POLL ;

\ The bound, three ROOM-MAX-MS, allows the server one more `full`.
: SERVED-SOON ( ^n -- ) {: t:^ :}
   TIME:MONO-NS {: t0:n :}
   [: t TASK:DONE? t0 TIME:ELAPSED-MS PG-POOL-TEST-ROOM-MS 3 * > or ;]
   TEST-WAIT:POLL
   t TASK:DONE? TTRUE ;

\ A, refused `full`, takes h1's return; room another client frees then reaches
\ FREED-WAITER, the new head, while A holds.
: FREED-CASES ( -- )
   s" a waiter behind a room known full is served by room another client frees" T-LABEL
   RESET
   s" _freed" CROWD {: c :}
   FULL-POOL CASE-POOL !
   HOLDER-START {: h1:^ :}
   h1 SETTLED
   HOLDER-START {: a:^ :}
   AWAIT-REFUSAL
   1 WAITERS=
   [: WAITER ;] FREED-WAITER TASK:ACTIVATE
   2 WAITERS=
   h1 HOLDER-END
   a SETTLED
   c PG:CLOSE
   FREED-WAITER SERVED-SOON
   a HOLDER-END
   FREED-WAITER JOINED
   SEEN-PID @ 0 > TTRUE
   UNCROWD ;

\ The head waiter leaves halted; room another client frees reaches the next,
\ FREED-NEXT, while h1 holds.
: FREED-HALT-CASES ( -- )
   s" a waiter behind a halted head is served by room another client frees" T-LABEL
   RESET
   s" _freedhalt" CROWD {: c :}
   FULL-POOL CASE-POOL !
   HOLDER-START {: h1:^ :}
   h1 SETTLED
   [: WAITER ;] FREED-HEAD TASK:ACTIVATE
   AWAIT-REFUSAL
   1 WAITERS=
   [: WAITER ;] FREED-NEXT TASK:ACTIVATE
   2 WAITERS=
   FREED-HEAD TASK:HALT
   FREED-HEAD E-TASK-NO-RESULT JOINED-ERR
   c PG:CLOSE
   FREED-NEXT SERVED-SOON
   h1 HOLDER-END
   FREED-NEXT JOINED
   UNCROWD ;


\ A connection kept outside any pool; SEEN-PID is its backend.
TASK:MIN-STACK TASK:TASK ROOM-WAITER

: ROOM-WAITING ( -- )
   [: FULL-CONNECT ;] CONNECT-WAITING MATCH PG:connect-result
      connected OF dup PID SEEN-PID ! PG:CLOSE ENDOF
      rejected OF drop ENDOF
   ;MATCH
   0 TASK:RETURN ;

: ROOM-CASES ( -- )
   s" a connect outside a pool waits for room and connects once it frees" T-LABEL
   RESET
   s" _waiting" CROWD {: c :}
   [: ROOM-WAITING ;] ROOM-WAITER TASK:ACTIVATE
   AWAIT-REFUSAL
   c PG:CLOSE
   ROOM-WAITER JOINED
   SEEN-PID @ 0 > TTRUE
   ATTEMPTS @ REFUSALS @ 1 + T=
   FULL-INFO @ VEC:DELETE ;

\ A rejection other than 53300, a role the server lacks, is the answer.
: ROOM-REJECTED-CASES ( -- )
   s" a connect outside a pool answers another rejection at once" T-LABEL
   RESET
   s" _absent" ROLE-INFO FULL-INFO !
   [: FULL-CONNECT ;] CONNECT-WAITING MATCH PG:connect-result
      connected OF PG:CLOSE false TTRUE ENDOF
      rejected OF drop ENDOF
   ;MATCH
   ATTEMPTS @ 1 T=
   REFUSALS @ 1 T=
   FULL-INFO @ VEC:DELETE ;


\ A borrower of a turn case: the name its body writes down, its task and
\ whether the case halted it.
STRUCTURE asker DERIVE addr
   FIELD name str
   FIELD task ^n
   FIELD halted bool
;STRUCTURE

TYPED-VARIABLE ASKERS ^VEC:vector<^asker> \ the case's borrowers as they asked
TYPED-VARIABLE ORDER ^VEC:vector<u8>      \ their names as they were served
TYPED-VARIABLE PARTY-A PG:party
TYPED-VARIABLE PARTY-B PG:party

\ The role's one connection lets one body run at a time.
: NOTED ( ^asker -- ) ASKER-NAME @ ORDER @ VEC:APPEND ;

: ASK-A ( ^asker -- ) {: w:^ :}
   PARTY-A @ [: drop w NOTED ;] WITH-CONNECTION-OF 0 TASK:RETURN ;
: ASK-B ( ^asker -- ) {: w:^ :}
   PARTY-B @ [: drop w NOTED ;] WITH-CONNECTION-OF 0 TASK:RETURN ;
: ASK-ALONE ( ^asker -- ) {: w:^ :}
   CASE-POOL @ [: drop w NOTED ;] WITH-CONNECTION 0 TASK:RETURN ;

: ASKER-NEW ( str -- ^asker ) {: name:str :}
   HEAP:ALLOCATOR [type] asker ALLOC:NEW {: w:^ :}
   name w ASKER-NAME !
   TASK:MIN-STACK TASK:NEW w ASKER-TASK !
   w ASKERS @ VEC:PUSH !
   w ;

\ Starts a borrower and waits until it is queued.
: ASKS ( str [ ^asker -- ] -- ) {: name:str body :}
   name ASKER-NEW {: w:^ :}
   CASE-POOL @ PG-POOL-TEST-WAITERS {: n:n :}
   w body w ASKER-TASK @ TASK:ACTIVATE-WITH
   [: CASE-POOL @ PG-POOL-TEST-WAITERS n > w ASKER-TASK @ TASK:DONE? or ;]
   TEST-WAIT:POLL ;

\ Halts the case's nth borrower, from 0, and waits until it ended.
: HALTS ( n -- )
   ASKERS @ swap VEC:AT @ {: w:^ :}
   true w ASKER-HALTED !
   w ASKER-TASK @ TASK:HALT
   [: w ASKER-TASK @ TASK:DONE? ;] TEST-WAIT:POLL ;

: ASKER-END ( ^asker -- ) {: w:^ :}
   w ASKER-TASK @ {: t:^ :}
   w ASKER-HALTED @ if t E-TASK-NO-RESULT JOINED-ERR else t JOINED then
   t TASK:FREE
   HEAP:ALLOCATOR w ALLOC:DELETE ;

: TURNS-OPEN ( str -- )
   RESET CASE-OPEN
   CASE-POOL @ PARTY-OPEN PARTY-A !
   CASE-POOL @ PARTY-OPEN PARTY-B !
   HEAP:ALLOCATOR VEC:NEW-BYTES ORDER !
   HEAP:ALLOCATOR 0 [type] ^asker VEC:NEW ASKERS ! ;

\ Ends the case: its borrowers were served in the order given.
: TURNS-CLOSE ( str -- )
   ASKERS @ {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT @ ASKER-END loop
   v VEC:DELETE
   ORDER @ VEC:BYTES T$=
   ORDER @ VEC:DELETE
   PARTY-A @ PARTY-CLOSE
   PARTY-B @ PARTY-CLOSE
   CASE-CLOSE ;

: TURNS-ASK ( -- )
   s" a1 " [: ASK-A ;] ASKS
   s" a2 " [: ASK-A ;] ASKS
   s" a3 " [: ASK-A ;] ASKS
   s" w " [: ASK-ALONE ;] ASKS
   s" b1 " [: ASK-B ;] ASKS
   s" b2 " [: ASK-B ;] ASKS ;

: TURN-CASES ( -- )
   s" waiting parties are served one borrow each in turn" T-LABEL
   s" _turn" TURNS-OPEN
   CASE-POOL @ [: drop TURNS-ASK ;] WITH-CONNECTION
   s" a1 w b1 a2 b2 a3 " TURNS-CLOSE ;

\ The halts take waiters inside, first and last in a party, emptying the
\ line's head, a party inside it and its last; b3 and v join after.
: TURNS-HALT ( -- )
   TURNS-ASK
   s" x " [: ASK-ALONE ;] ASKS
   1 HALTS  0 HALTS  3 HALTS  5 HALTS  6 HALTS  2 HALTS
   s" b3 " [: ASK-B ;] ASKS
   s" v " [: ASK-ALONE ;] ASKS ;

: TURN-HALT-CASES ( -- )
   s" halted waiters leave the rest served in turn" T-LABEL
   s" _turnhalt" TURNS-OPEN
   CASE-POOL @ [: drop TURNS-HALT ;] WITH-CONNECTION
   s" b1 v b3 " TURNS-CLOSE ;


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
   SERVED-CASES
   KNOWN-FULL-CASES
   DIRTY-CASES
   SLEEP-CASES
   HALTED-CASES
   TURN-CASES
   TURN-HALT-CASES
   HALT-IDLE-CASES
   LOCK-CASES
   SETUP-HALT-CASES
   LONE-CASES
   DRAIN-CASES
   CLOSE-DRAIN-CASES
   KEPT-CASES
   IDLE-CASES
   BURST-CASES
   FAIL-CASES
   CROWDED-CASES
   CROWDED-HALT-CASES
   FREED-CASES
   FREED-HALT-CASES
   ROOM-CASES
   ROOM-REJECTED-CASES
   SETUP-CASES ;

T-RESET
MAIN
T-REPORT

;using
;package
