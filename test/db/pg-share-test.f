\ pg-share-test.f - runs of test/db/pg-cluster.f side by side on the host's one
\ server: a run's end leaves the database and roles of a run whose session still
\ marks it, and drops a SIGKILLed run's database and its own, and every role
\ under their prefixes. A drop target in use, and a session holding the lock
\ every end once shared, hold no end past its bounds: the end names the
\ database it left and a later end drops it.
\
\ Harness A runs a case that makes a role under its run's prefix and then waits
\ on an advisory lock this test holds in the `postgres` database; harness B runs
\ a case that passes. A's database outlives B's end. Once A's harness and case
\ engine are SIGKILLed and the lock is released, B's next run, with this test
\ holding the old shared lock and, in a transaction, a lock on A's database,
\ drops A's role and names A's database left; B's run after the transaction
\ drops A's database.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/engine-candidate.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/time.f
require src/lib/pg.f
require src/lib/pg-pool.f
require src/lib/pg-rows.f

package PG-SHARE-TEST

TYPED-VARIABLE CONN PG:connection
\ This session's backend pid: the lock's key and the tag of A's case session.
variable KEY
variable A-PID
TYPED-VARIABLE A-LIVE bool           \ A is spawned and not yet reaped
false A-LIVE !
variable CASE-PID

PATH-CAP BUFFER: DIR            variable DIR-U
PATH-CAP BUFFER: HOLD           variable HOLD-U
PATH-CAP BUFFER: PASS           variable PASS-U
\ pg_current_xact_id's at most 20 digits bound a run's name.
$40 constant NAME-CAP
NAME-CAP BUFFER: NAME           variable NAME-U

: DIR$ ( -- str )   DIR DIR-U @ >str ;
: HOLD$ ( -- str )  HOLD HOLD-U @ >str ;
: PASS$ ( -- str )  PASS PASS-U @ >str ;
: NAME$ ( -- str )  NAME NAME-U @ >str ;


\ This connect and the cases' wait for room as a pool's borrow does.
: CONNECT ( -- )
   [: s" service=habu-test" s" " PG:CONNECT ;] PG:CONNECT-WAITING
   MATCH PG:connect-result
      connected OF CONN ! ENDOF
      rejected OF
         type cr
         s" pg-share-test: `habu-test` in ~/.pg_service.conf names the host's PostgreSQL server"
         EXIT-STATUS:FAILURE die
      ENDOF
   ;MATCH ;

: KEY-QUERY ( str -- ) {: sql:str :}
   CONN @ PG:PARAMS
   CONN @ KEY @ PG:INT+
   CONN @ sql [: ;] PG:QUERY ;

: LOCK ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select pg_backend_pid()" PG:ONE-INT KEY !
   s" select pg_advisory_lock($1)" KEY-QUERY ;

: UNLOCK ( -- )   s" select pg_advisory_unlock($1)" KEY-QUERY ;


\ A's case: a session in its run's database makes a role under the run's
\ prefix, then a session in `postgres` waits on the lock this session holds.
\ Both carry application_name pg_share_<KEY>_<the case engine's pid>.
$800 constant TEXT-CAP
TEXT-CAP BUFFER: TEXT           variable TEXT-U
: TEXT+ ( str -- )  TEXT TEXT-CAP TEXT-U BUF-APPEND ;
: KEY+ ( -- )  SB-RESET KEY @ FMT:SB-INT SB$ TEXT+ ;

: TAG+ ( str -- ) {: conn:str :}
   s"    " TEXT+ conn TEXT+ s"  @ PG:PARAMS " TEXT+ conn TEXT+ s\"  @ getpid PG:INT+\n   " TEXT+
   conn TEXT+ s\"  @ s\" select set_config('application_name', 'pg_share_" TEXT+
   KEY+ s\" _' || $1, false)\" [: ;] PG:QUERY\n" TEXT+ ;

: HOLD-TEXT ( -- str )
   TEXT-U BUF-RESET
   s\" require src/lib/pg.f\nrequire src/lib/pg-pool.f\nrequire src/lib/pg-rows.f\npackage PG-SHARE-HOLD\n" TEXT+
   s\" TYPED-VARIABLE CONN PG:connection\nTYPED-VARIABLE WAITER PG:connection\n" TEXT+
   s\" : OPEN ( [ -- PG:connect-result ] -- PG:connection )\n   PG:CONNECT-WAITING MATCH PG:connect-result\n" TEXT+
   s\"       connected OF ENDOF\n      rejected OF drop PG:E-CONNECT throw ENDOF\n   ;MATCH ;\n" TEXT+
   s\" : MAIN ( -- )\n   [: 0 SCRIPT-ARGV$ s\" \" PG:CONNECT ;] OPEN CONN !\n" TEXT+
   s\"    [: s\" service=habu-test\" s\" \" PG:CONNECT ;] OPEN WAITER !\n" TEXT+
   s" CONN" TAG+
   s" WAITER" TAG+
   s\"    CONN @ PG:PARAMS\n" TEXT+
   s\"    CONN @ s\" do $$ begin execute format('create role %I', current_database() || '_share'); end $$\" PG:EXEC\n" TEXT+
   s\"    WAITER @ PG:PARAMS\n   WAITER @ s\" select pg_advisory_lock(" TEXT+
   KEY+ s\" )\" [: ;] PG:QUERY\n" TEXT+
   s\"    WAITER @ PG:CLOSE\n   CONN @ PG:CLOSE ;\nMAIN\n;package\n" TEXT+
   TEXT TEXT-U @ >str ;

\ B's case comments its run's database and a role it makes under the run's
\ prefix with pg_share_<KEY>, which B-LEFT counts.
: PASS-TEXT ( -- str )
   TEXT-U BUF-RESET
   s\" require src/lib/pg.f\nrequire src/lib/pg-pool.f\nrequire src/lib/pg-rows.f\npackage PG-SHARE-PASS\n" TEXT+
   s\" TYPED-VARIABLE CONN PG:connection\n" TEXT+
   s\" : MAIN ( -- )\n   [: 0 SCRIPT-ARGV$ s\" \" PG:CONNECT ;] PG:CONNECT-WAITING\n" TEXT+
   s\"    MATCH PG:connect-result\n" TEXT+
   s\"       connected OF CONN ! ENDOF\n      rejected OF drop PG:E-CONNECT throw ENDOF\n" TEXT+
   s\"    ;MATCH\n   CONN @ PG:PARAMS\n   CONN @ s\" do $$ begin " TEXT+
   s" execute format('comment on database %I is %L', current_database(), 'pg_share_" TEXT+
   KEY+ s" '); execute format('create role %I', current_database() || '_share');" TEXT+
   s"  execute format('comment on role %I is %L', current_database() || '_share', 'pg_share_" TEXT+
   KEY+ s\" '); end $$\" PG:EXEC\n   CONN @ PG:CLOSE ;\nMAIN\n;package\n" TEXT+
   TEXT TEXT-U @ >str ;

: PATH! ( str ^u8 ^len -- ) {: s:str buf:^ count:^len :}
   count BUF-RESET
   s buf PATH-CAP count BUF-APPEND ;

: SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-pg-share" FS:MKTEMP-DIR DIR DIR-U PATH!
   DIR$ FS:CLEANUP-TREE+
   DIR$ s" hold.f" HOLD FS:JOIN-PATH HOLD-U !
   DIR$ s" pass.f" PASS FS:JOIN-PATH PASS-U !
   HOLD$ HOLD-TEXT FS:WRITE-ALL
   PASS$ PASS-TEXT FS:WRITE-ALL ;


: HARNESS ( str -- PROCESS:request ) {: case:str :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG s" test/db/pg-cluster.f" PROCESS:ARG
   s" --" PROCESS:ARG case PROCESS:ARG ;

: START-A ( -- )
   HOLD$ HARNESS PROCESS:SPAWN PID>N A-PID !
   true A-LIVE ! ;

: RUN-B ( -- n )
   PASS$ HARNESS
   PROCESS-STDIO:NULL PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   nip nip PROCESS:STATUS>RC RC>N ;

\ B's run with its stdout kept in OUT and then shown, and how long it took.
$4000 constant OUT-CAP
OUT-CAP BUFFER: OUT             variable OUT-U
: OUT$ ( -- str )  OUT OUT-U @ >str ;
variable B-MS

: RUN-B-OUT ( -- n )
   TIME:MONO-NS {: start:n :}
   PASS$ HARNESS
   PROCESS-STDIO:NULL OUT OUT-CAP SPAN:MAKE PROCESS-STDIO:PIPE PROCESS-STDIO:INHERIT
   PROCESS:RUN
   start TIME:ELAPSED-MS B-MS !
   nip swap LEN>N OUT-U !
   OUT$ type
   PROCESS:STATUS>RC RC>N ;

\ A's case engine is not this process's child; init reaps it.
: KILL-A ( -- )
   A-PID @ >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop
   CASE-PID @ >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop
   A-PID @ >PID PROCESS:WAIT drop
   false A-LIVE ! ;

\ A catches SIGTERM: its own end then drops its database.
: STOP-A ( -- )
   A-LIVE @ 0= if exit then
   A-PID @ >PID PROCESS:END-TREE
   A-PID @ >PID PROCESS:WAIT drop
   false A-LIVE ! ;


: HOLD! ( PG:result -- PG:result )
   0 0 PG:AT$ {: s:str :}
   NAME-U BUF-RESET
   s NAME NAME-CAP NAME-U BUF-APPEND
   0 1 PG:AT-INT CASE-PID ! ;

\ True once A's case waits on the lock, naming A's run and the case engine's
\ pid, or once A has ended.
: HOLD-WAITS? ( -- bool )
   A-PID @ >PID PROCESS:WAIT-PROBE if false A-LIVE ! true exit then
   CONN @ PG:PARAMS
   CONN @ KEY @ PG:INT+
   CONN @ s" select coalesce(max(d.datname), ''), coalesce(max(substring(w.application_name from '[0-9]+$')), '0') from pg_stat_activity w join pg_stat_activity d on d.application_name = w.application_name and d.pid <> w.pid where starts_with(w.application_name, 'pg_share_' || $1::text || '_') and w.wait_event_type = 'Lock'"
   [: HOLD! ;] PG:QUERY
   NAME-U @ 0 > ;

: NAME-COUNT ( str -- n ) {: sql:str :}
   CONN @ PG:PARAMS
   CONN @ NAME$ PG:TEXT+
   CONN @ sql PG:ONE-INT ;

: DATABASES ( -- n )
   s" select count(*) from pg_database where datname = $1" NAME-COUNT ;

: ROLES ( -- n )
   s" select count(*) from pg_roles where starts_with(rolname, $1::text || '_')" NAME-COUNT ;

\ B's runs' databases and roles that B's case commented.
: B-LEFT ( -- n )
   CONN @ PG:PARAMS
   CONN @ KEY @ PG:INT+
   CONN @ s" select (select count(*) from pg_database d where shobj_description(d.oid, 'pg_database') = 'pg_share_' || $1::text) + (select count(*) from pg_roles r where shobj_description(r.oid, 'pg_authid') = 'pg_share_' || $1::text)"
   PG:ONE-INT ;

\ A's harness session, which marks A's run. A transaction keeps the
\ pg_stat_activity it read first, and BOUNDED polls inside IN-USE's: the
\ snapshot is cleared before each count.
: SESSIONS ( -- n )
   CONN @ PG:PARAMS
   CONN @ s" select 0 from pg_stat_clear_snapshot()" PG:ONE-INT drop
   s" select count(*) from pg_stat_activity where application_name = $1" NAME-COUNT ;


\ The lock every run's end took before each drop until ends took none.
: OLD-HELD? ( -- bool )
   CONN @ PG:PARAMS
   CONN @ s" select pg_try_advisory_lock(hashtext('habu_test'), 0)::int" PG:ONE-INT 0<> ;

: OLD-RELEASE ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select pg_advisory_unlock(hashtext('habu_test'), 0)::int" PG:ONE-INT drop ;

\ In this session's transaction, the lock a comment takes on A's database
\ until the transaction ends, which a drop of it waits for.
: IN-USE ( -- )
   TEXT-U BUF-RESET
   s" comment on database " TEXT+ NAME$ TEXT+ s"  is null" TEXT+
   CONN @ PG:PARAMS
   CONN @ TEXT TEXT-U @ >str PG:EXEC ;

: NAMES-A-LEFT ( -- n )
   TEXT-U BUF-RESET
   s" pg-cluster: left " TEXT+ NAME$ TEXT+ s"  for a later sweep" TEXT+
   OUT$ TEXT TEXT-U @ >str STR:COUNT-SUB ;

\ A's database a drop waits on, and the old shared lock held: B's end waits
\ out its 5 s lock bound once, well within its 30 s statement bound.
: BOUNDED ( -- )
   IN-USE
   KILL-A
   UNLOCK
   [: SESSIONS 0= ;] TEST-WAIT:POLL
   s" harness B passes with A's database in use and the old lock held" T-LABEL
   RUN-B-OUT 0 T=
   s" B's run ends within its end's statement bound" T-LABEL
   B-MS @ 30000 < TTRUE
   s" B's end names A's database left for a later sweep" T-LABEL
   NAMES-A-LEFT 1 T=
   s" B's end drops its own database and role" T-LABEL
   B-LEFT 0 T=
   s" B's end leaves A's database in use" T-LABEL
   DATABASES 1 T=
   s" B's end drops every role under the killed run's prefix" T-LABEL
   ROLES 0 T= ;

: BODY ( -- )
   START-A
   [: HOLD-WAITS? ;] TEST-WAIT:POLL
   s" harness A's case waits on the lock" T-LABEL
   NAME-U @ 0 > TTRUE
   NAME-U @ 0= if exit then
   s" harness B passes while A runs" T-LABEL
   RUN-B 0 T=
   s" B's end drops its own database and role" T-LABEL
   B-LEFT 0 T=
   s" B's end leaves A's database" T-LABEL
   DATABASES 1 T=
   s" B's end leaves the role A's case made" T-LABEL
   ROLES 1 T=
   [: OLD-HELD? ;] TEST-WAIT:POLL
   CONN @ [: BOUNDED ;] PG:WITH-TRANSACTION
   OLD-RELEASE
   s" harness B passes once A's database is free" T-LABEL
   RUN-B 0 T=
   s" B's end drops its own database and role" T-LABEL
   B-LEFT 0 T=
   s" B's end drops the killed run's database" T-LABEL
   DATABASES 0 T=
   s" B's end drops every role under the killed run's prefix" T-LABEL
   ROLES 0 T= ;

: MAIN ( -- )
   T-RESET
   CONNECT
   LOCK
   [: SETUP BODY ;] [: STOP-A CONN @ PG:CLOSE ;] finally
   T-REPORT ;

MAIN

;package
