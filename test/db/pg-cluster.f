\ pg-cluster.f - case files, the script arguments or CASE$'s list when there
\ are none, run one after another in one database the run makes on the host's
\ PostgreSQL server, which `habu-test` in ~/.pg_service.conf names
\ (docs/bootstrap.md "Requirements").
\
\     bin/hb --load test/db/pg-cluster.f [-- case.f ...]
\
\ One session, open from start to end, names the run: its application_name,
\ habu_test_<its transaction id>, is the database the run makes and the prefix
\ of each role a case makes. Each case file runs in a child engine given that
\ database's conninfo; the first to fail ends the run. Every way out - a pass, a
\ failure, a throw, a caught SIGTERM, SIGINT or SIGHUP - ends on that session
\ under one advisory lock: it drops each habu_test_ database and each role under
\ a habu_test_ prefix that no other session's application_name marks, its own
\ and those of killed runs, then closes. A SIGKILLed run's database and roles go
\ at the next run's end.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/signal.f
require src/lib/engine-candidate.f
require src/lib/pg.f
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


: CONNECT ( -- )
   s" service=habu-test" s" " PG:CONNECT MATCH PG:connect-result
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

: STMT! ( PG:result -- bool PG:result )
   0 0 PG:AT?$ {: s:str some:bool :}
   some if STMT-U BUF-RESET s STMT+ then
   some swap ;

\ The next drop, databases before the roles that may own what is in them.
: NEXT-DROP ( -- bool )
   CONN @ PG:PARAMS
   CONN @ s" select coalesce((select format('drop database %I with (force)', d.datname) from pg_database d where d.datname ~ '^habu_test_[0-9]+$' and not exists (select from pg_stat_activity a where a.pid <> pg_backend_pid() and a.application_name = d.datname) limit 1), (select format('drop role %I', r.rolname) from pg_roles r where r.rolname ~ '^habu_test_[0-9]+_' and not exists (select from pg_stat_activity a where a.pid <> pg_backend_pid() and a.application_name = substring(r.rolname from '^habu_test_[0-9]+')) limit 1))"
   [: STMT! ;] PG:QUERY ;

\ The lock keeps two ends from dropping the same name; it goes with the session.
: END ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select pg_advisory_lock(hashtext('habu_test'), 0)" [: ;] PG:QUERY
   begin NEXT-DROP while STMT$ ON-CONN repeat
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

\ The engine's stdout and stderr are this process's, so its report reaches the
\ row's log as it runs.
: RUN-FILE ( str -- bool ) {: file:str :}
   ENGINE$ PROCESS:NEW
   s" --load" PROCESS:ARG file PROCESS:ARG
   s" --" PROCESS:ARG CONNINFO$ PROCESS:ARG
   PROCESS-STDIO:NULL PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   nip nip PROCESS:STATUS>ENDING file EXITED-0? ;

: CASE-N ( -- n )
   SCRIPT-ARGC 0= if 6 exit then
   SCRIPT-ARGC ;

: CASE$ ( n -- str ) {: i:n :}
   SCRIPT-ARGC 0 > if i SCRIPT-ARGV$ exit then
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
: MAIN ( -- )
   CATCH-STOPS
   ENGINE!
   CONNECT
   MARK
   [: MAKE CASES ;] [: END DIE-IF-ASKED ;] finally {: what:str passed:bool :}
   passed if exit then
   s" pg-cluster: " type what type s"  failed" type cr
   s" " EXIT-STATUS:FAILURE die ;

MAIN

;package
