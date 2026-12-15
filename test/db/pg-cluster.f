\ pg-cluster.f - case files, the script arguments before a second `--` or
\ CASE$'s list when there are none, run one after another in one database the
\ run makes on the host's PostgreSQL server, which `habu-test` in
\ ~/.pg_service.conf names (docs/bootstrap.md "Requirements").
\
\     bin/hb --load test/db/pg-cluster.f [-- case.f ... [-- arg ...]]
\
\ One session, open from start to end, names the run: its application_name,
\ habu_test_<its transaction id>, is the database the run makes and the
\ prefix of each role a case makes. Each case file runs in a child engine
\ given that database's conninfo, then the arguments after the second `--`;
\ the first to fail ends the run. Every way out - a pass, a failure, a throw,
\ a caught SIGTERM, SIGINT or SIGHUP - ends on that session (END): it drops
\ its own database and roles, then sweeps those of dead runs, databases
\ before the roles that may own what is in them, then closes. A run is dead
\ once no session marks it, or only a session that began over a day ago:
\ a SIGKILLed run's database and roles go at the next run's end. END takes
\ no lock: a drop is `if exists`, so of two ends that pick the same name
\ one drops it and the other finds it gone or names it left.
\
\ Every drop runs under the session's lock_timeout and statement_timeout, so no
\ end waits without bound on a session another run or the server holds. Each
\ drop ends one of drop-end's states: dropped; left, named on stdout for a
\ later sweep, when the server rejected it (a lock outlasting the lock bound
\ among them); or stopped, when the server cancelled it at the statement bound,
\ which may leave the database invalid for a later drop. A stopped drop ends
\ END's drops, so a server that finishes none costs one bound.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/signal.f
require src/lib/engine-candidate.f
require src/lib/pg.f
require src/lib/pg-pool.f
require src/lib/pg-rows.f

package PG-CLUSTER

\ A statement or conninfo around the run's name, which pg_current_xact_id's
\ at most 20 digits bound.
$100 constant TEXT-CAP
TEXT-CAP BUFFER: NAME           variable NAME-U
TEXT-CAP BUFFER: CONNINFO       variable CONNINFO-U
TEXT-CAP BUFFER: STMT           variable STMT-U
PATH-CAP BUFFER: ENGINE         variable ENGINE-U
TYPED-VARIABLE CONN PG:connection

: NAME$ ( -- str )      NAME NAME-U @ >str ;
: CONNINFO$ ( -- str )  CONNINFO CONNINFO-U @ >str ;
: CONNINFO+ ( str -- )  CONNINFO TEXT-CAP CONNINFO-U BUF-APPEND ;
: STMT$ ( -- str )      STMT STMT-U @ >str ;
: STMT+ ( str -- )      STMT TEXT-CAP STMT-U BUF-APPEND ;
: ENGINE$ ( -- str )    ENGINE ENGINE-U @ >str ;

: EXITED-0? ( PROCESS:ending str -- bool )
   {: what:str :}
   MATCH PROCESS:ending
      exited OF
         s" pg-cluster: " type what type
         dup 0= if drop s"  ok" type cr true exit then
         s"  exited " type FMT:.INT
      ENDOF
      signaled OF
         s" pg-cluster: " type what type
         s"  died of signal " type FMT:.INT
      ENDOF
      timeout OF
         s" pg-cluster " type what type s" : a deadline expired" type
      ENDOF
   ;MATCH
   cr false ;

: SAY-THROW ( str n -- ) {: what:str code:n :}
   code 0= if exit then
   s" pg-cluster: " type what type s"  threw " type code FMT:.INT cr ;


\ Waits for room as a pool's borrow does.
: CONNECT ( -- )
   [: s" service=habu-test" s" " PG:CONNECT ;] PG:CONNECT-WAITING
   MATCH PG:connect-result
      connected OF CONN ! ENDOF
      rejected OF
         type cr
         s\" pg-cluster: `habu-test` in ~/.pg_service.conf names the host's PostgreSQL server (docs/bootstrap.md \"Requirements\")"
         EXIT-STATUS:FAILURE die
      ENDOF
   ;MATCH ;

: ON-CONN ( str -- ) {: s:str :}
   CONN @ PG:PARAMS
   CONN @ s PG:EXEC ;

: NAME! ( PG:result -- PG:result )
   0 0 PG:AT$ {: s:str :}
   NAME-U BUF-RESET
   s NAME TEXT-CAP NAME-U BUF-APPEND ;

\ The session keeps the name until it closes.
: MARK ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select set_config('application_name', 'habu_test_' || pg_current_xact_id(), false)"
   [: NAME! ;] PG:QUERY
   CONNINFO-U BUF-RESET
   s" service=habu-test dbname=" CONNINFO+ NAME$ CONNINFO+ ;

: MAKE ( -- )
   STMT-U BUF-RESET
   s" create database " STMT+ NAME$ STMT+
   s"  template template0 encoding 'UTF8' locale 'C'" STMT+
   STMT$ ON-CONN ;

\ The name of the target a drop removes, which a drop left names.
TEXT-CAP BUFFER: CUR            variable CUR-U
: CUR$ ( -- str )   CUR CUR-U @ >str ;

ENUM drop-end dropped left stopped ;ENUM

: STOPPED? ( drop-end -- bool )
   MATCH drop-end
      dropped OF false ENDOF
      left OF false ENDOF
      stopped OF true ENDOF
   ;MATCH ;

\ 57014 is the server's cancel at the statement bound.
: SAY-LEFT ( str str -- drop-end ) {: state:str msg:str :}
   s" pg-cluster: left " type CUR$ type s"  for a later sweep: " type
   state type s" : " type msg type cr
   state s" 57014" STR:= if construct drop-end stopped exit then
   construct drop-end left ;

: DROP-END ( PG:result -- drop-end PG:result )
   PG:OUTCOME MATCH PG:outcome
      ok OF construct drop-end dropped ENDOF
      rows OF PG:E-QUERY throw ENDOF
      failed OF SAY-LEFT ENDOF
   ;MATCH swap ;

\ Whether END may go on: false once STMT's drop of CUR was stopped.
: DROP-ON ( -- bool )
   CONN @ PG:PARAMS
   CONN @ STMT$ [: DROP-END ;] PG:WITH-RESULT STOPPED? 0= ;

: CUR! ( str -- ) {: s:str :}
   CUR-U BUF-RESET
   s CUR TEXT-CAP CUR-U BUF-APPEND ;

\ The target the query answers after CUR, to CUR and its drop to STMT.
: NEXT! ( PG:result -- bool PG:result )
   0 0 PG:AT?$ {: s:str some:bool :}
   some 0= if false swap exit then
   s CUR!
   STMT-U BUF-RESET 0 1 PG:AT$ STMT+
   true swap ;

\ The query answers one row: the first target named after $1 in name order and
\ its drop, or nulls.
: NEXT ( str -- bool ) {: sql:str :}
   CONN @ PG:PARAMS
   CONN @ CUR$ PG:TEXT+
   CONN @ sql [: NEXT! ;] PG:QUERY ;

\ Drops each target the query names in turn; false once one was stopped.
: DROPS ( str -- bool ) {: sql:str :}
   CUR-U BUF-RESET
   begin sql NEXT while
      DROP-ON 0= if false exit then
   repeat
   true ;

: OWN-DB ( -- bool )
   NAME$ CUR!
   STMT-U BUF-RESET
   s" drop database if exists " STMT+ NAME$ STMT+ s"  with (force)" STMT+
   DROP-ON ;

: OWN-ROLES ( -- str )
   s" select t.n, t.s from (select) one left join lateral (select r.rolname::text n, format('drop role if exists %I', r.rolname) s from pg_roles r where starts_with(r.rolname, current_setting('application_name') || '_') and r.rolname > $1::name order by r.rolname limit 1) t on true" ;

: DEAD-DBS ( -- str )
   s" select t.n, t.s from (select) one left join lateral (select d.datname::text n, format('drop database if exists %I with (force)', d.datname) s from pg_database d where d.datname ~ '^habu_test_[0-9]+$' and d.datname > $1::name and not exists (select from pg_stat_activity a where a.application_name = d.datname and a.backend_start > now() - interval '1 day') order by d.datname limit 1) t on true" ;

: DEAD-ROLES ( -- str )
   s" select t.n, t.s from (select) one left join lateral (select r.rolname::text n, format('drop role if exists %I', r.rolname) s from pg_roles r where r.rolname ~ '^habu_test_[0-9]+_' and r.rolname > $1::name and not exists (select from pg_stat_activity a where a.application_name = substring(r.rolname from '^habu_test_[0-9]+') and a.backend_start > now() - interval '1 day') order by r.rolname limit 1) t on true" ;

: BOUND ( -- )
   s" set lock_timeout = '5s'" ON-CONN
   s" set statement_timeout = '30s'" ON-CONN ;

: SWEEP ( -- )
   OWN-DB 0= if exit then
   OWN-ROLES DROPS 0= if exit then
   DEAD-DBS DROPS 0= if exit then
   DEAD-ROLES DROPS drop ;

: END ( -- )
   BOUND SWEEP
   CONN @ PG:CLOSE ;


: DIE-IF-ASKED ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF s" pg-cluster: signal" swap SIGNAL:DIE-OF ENDOF
      timeout OF ENDOF
   ;MATCH ;

\ PROCESS:STOP. The case engine's tree goes first: DIE-OF would leave it to
\ init. A step that throws is named and the answer goes on.
: ANSWER ( -- )
   SIGNAL:PENDING? 0= if exit then
   s" case engine kill" [: PROCESS:KILL-CAPTURE ;] catch SAY-THROW
   s" end" [: END ;] catch SAY-THROW
   DIE-IF-ASKED ;

: CATCH-STOPS ( -- )
   SIGNAL:CATCH-STOPS
   SIGNAL:FD FD>N PROCESS:STOP-FD !
   [: ANSWER ;] is PROCESS:STOP ;


\ ENGINE-CANDIDATE:PATH$ dies on a bad HABU_UNDER_TEST, and a die skips the
\ end, so it is taken before the run's database exists.
: ENGINE! ( -- )
   ENGINE-U BUF-RESET
   ENGINE-CANDIDATE:PATH$ ENGINE PATH-CAP ENGINE-U BUF-APPEND ;

\ The index of the second `--` among the script arguments, or SCRIPT-ARGC.
: SEP ( -- n )
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ s" --" STR:= if i unloop exit then
   loop
   SCRIPT-ARGC ;

\ The engine's stdout and stderr are this process's, so its report reaches the
\ row's log as it runs.
: RUN-FILE ( str -- bool ) {: file:str :}
   ENGINE$ PROCESS:NEW
   s" --load" PROCESS:ARG file PROCESS:ARG
   s" --" PROCESS:ARG CONNINFO$ PROCESS:ARG
   SCRIPT-ARGC SEP 1+ ?do i SCRIPT-ARGV$ PROCESS:ARG loop
   PROCESS-STDIO:NULL PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   nip nip PROCESS:STATUS>ENDING file EXITED-0? ;

: CASE-N ( -- n )
   SEP 0= if 6 exit then
   SEP ;

: CASE$ ( n -- str ) {: i:n :}
   SEP 0 > if i SCRIPT-ARGV$ exit then
   i 0= if s" src/lib/pg-test.f" exit then
   i 1 = if s" src/lib/pg-pool-test.f" exit then
   i 2 = if s" src/lib/pg-rows-test.f" exit then
   i 3 = if s" src/lib/sparql/runtime-test.f" exit then
   i 4 = if s" src/lib/sparql-test.f" exit then
   s" test/sparql/w3c-test.f" ;

\ The answer is the last file run and whether it passed.
: CASES ( -- str bool )
   CASE-N 1- 0 ?do
      i CASE$ dup RUN-FILE 0= if false unloop exit then drop
   loop
   CASE-N 1- CASE$ dup RUN-FILE ;

\ A signal caught after the last capture's poll is answered once the end has run.
\ The stops are caught once connected: a stop while CONNECT waits for room,
\ with no database made, ends the run at once.
: MAIN ( -- )
   ENGINE!
   CONNECT
   CATCH-STOPS
   MARK
   [: MAKE CASES ;] [: END DIE-IF-ASKED ;] finally {: what:str passed:bool :}
   passed if exit then
   s" pg-cluster: " type what type s"  failed" type cr
   s" " EXIT-STATUS:FAILURE die ;

MAIN

;package
