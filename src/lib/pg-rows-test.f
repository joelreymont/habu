\ pg-rows-test.f - package PG's row readers and statements against a live
\ PostgreSQL server.
\
\ test/db/pg-cluster.f starts a private cluster and runs this file, after
\ src/lib/pg-test.f, with the cluster's conninfo as its one script argument:
\
\     bin/hb --load test/db/pg-cluster.f
\
\ Loaded without the argument, the file dies naming the harness. There is no
\ skip. The main task reads records whose spans must outlive their result's
\ scope, every NULL arm and every rejection, and runs EXEC and QUERY with the
\ rejection text each leaves; two worker tasks then read at the same time and
\ each must keep its own bytes and rejection text, and a third worker is one
\ reader past the declaration, whose EXEC must send nothing.
\
\ Both sides are connected at once. The second reads only while the first holds
\ its record, and each looks at its bytes again only after both have read: with
\ one arena between them the second read would have copied its name over the
\ first's.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/string.f
require src/lib/task.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/test-fsm.f
require src/lib/pg.f
require src/lib/pg-rows.f
require src/lib/adt/result.f

package PG-TEST

4 constant CONNECTIONS            \ the most this file holds at once
64 constant RESULTS               \ live results across every connection
3 constant READERS                \ the main task and two workers
\ More reads than RESULTS, so a rejection that left its result behind would
\ end in PG:E-CAPACITY before the loop does.
70 constant OVER-RESULTS
$5000 constant LONG-TEXT          \ a text longer than an arena's first chunk

TYPED-VARIABLE CONN PG:connection


: CONNINFO$ ( -- str )
   0 SCRIPT-ARGV$ ;


: OPEN ( str -- PG:connection )
   CONNECTIONS RESULTS PG:CONFIGURE
   s" " PG:CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF drop PG:E-CONNECT throw ENDOF
   ;MATCH ;

: PERSON-SQL$ ( -- str )
   s" select id, name, nick, score, boss, active from person where id = $1" ;


: RUN ( str -- ) {: s:str :}
   CONN @ PG:PARAMS
   CONN @ s [: ;] PG:WITH-RESULT ;


: SEED ( -- )
   s" create table person (id bigint primary key, name text not null, nick text, score float8, boss bigint, active boolean not null)" RUN
   s" insert into person values (1, 'Ada', 'ada', 0.5, null, true), (2, 'Grace', null, null, 1, false)" RUN ;


: NAMES-ROW ( PG:result -- str str bool PG:result )
   1 PG:COL-TEXT swap
   2 PG:COL-TEXT? {: k:str given:bool :}
   k swap given swap ;


: NAMES-OF ( PG:connection n -- str str bool )
   PERSON-SQL$ [: NAMES-ROW ;] PG:BY-ID ;


: CHURNED ( str str bool PG:result -- PG:result )
   >r {: n:str k:str given:bool :}
   s" name after clear" T-LABEL
   n s" Ada" T$=
   s" nick after clear" T-LABEL
   k s" ada" T$=
   given TTRUE
   r> ;


\ BY-ID's scope has cleared the result before the spans are read. A second
\ result of the same shape is held while they are compared, so a span still
\ pointing into the freed one would read that result's bytes.
: OUTLIVES-CASES ( -- )
   CONN @ 1 NAMES-OF
   CONN @ PG:PARAMS
   CONN @ s" select 1::bigint, 'Zed', 'zed', 0.25::float8, null::bigint, false"
   [: CHURNED ;] PG:WITH-RESULT ;


: ON-PERSON ( n [ PG:result -- PG:result ] -- ) {: id:n body :}
   CONN @ id PERSON-SQL$ body PG:BY-ID ;


: ADA-ROW ( PG:result -- PG:result )
   0 PG:COL-INT 1 T=
   1 PG:COL-TEXT s" Ada" T$=
   2 PG:COL-TEXT? TTRUE s" ada" T$=
   3 PG:COL-REAL 0.5 f= TTRUE
   s" a NULL reference reads as zero" T-LABEL
   4 PG:COL-ID 0 T=
   5 PG:COL-BOOL TTRUE ;


: ADA-CASES ( -- )
   1 [: ADA-ROW ;] ON-PERSON ;


: GRACE-ROW ( PG:result -- PG:result )
   s" a NULL nullable text is empty and false" T-LABEL
   2 PG:COL-TEXT? TFALSE STR:LEN 0 T=
   s" a NULL real is zero" T-LABEL
   3 PG:COL-REAL 0.0 f= TTRUE
   4 PG:COL-ID 1 T=
   5 PG:COL-BOOL TFALSE ;


\ Each rejection throws out of its own scope, which clears the result.
: NULL-TEXT ( -- )
   2 [: 2 PG:COL-TEXT drop ;] ON-PERSON ;

: NULL-BOOL ( -- )
   2 [: 2 PG:COL-BOOL drop ;] ON-PERSON ;

: NULL-INT ( -- )
   2 [: 3 PG:COL-INT drop ;] ON-PERSON ;


: GRACE-CASES ( -- )
   2 [: GRACE-ROW ;] ON-PERSON
   s" COL-TEXT rejects NULL" T-LABEL
   [: NULL-TEXT ;] PG:E-ROW TTHROWSQ
   s" COL-BOOL rejects NULL" T-LABEL
   [: NULL-BOOL ;] PG:E-ROW TTHROWSQ
   s" COL-INT of NULL is PG's rejection" T-LABEL
   [: NULL-INT ;] PG:E-TYPE TTHROWSQ ;


: PAGE-ROWS ( PG:result -- PG:result )
   PG:ROWS-OR-THROW
   2 0 PG:AT-INT 3 T=
   0 1 PG:AT-BOOL TFALSE
   1 1 PG:AT-BOOL TTRUE
   0 2 PG:AT$ s" v1" T$=
   2 2 PG:AT?$ TTRUE s" v3" T$=
   s" a NULL cell in place is empty and false" T-LABEL
   1 2 PG:AT?$ TFALSE STR:LEN 0 T= ;


: PAGE-CASES ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select i, i % 2 = 0, case when i = 2 then null else 'v' || i end from generate_series(1, 3) i"
   [: PAGE-ROWS ;] PG:WITH-RESULT
   CONN @ PG:PARAMS
   CONN @ s" select count(*) from person" PG:ONE-INT 2 T= ;


: LONG-SQL$ ( -- str )
   s" select $1::int, 'head', repeat('a', $1::int), repeat('b', 3 * $1::int)" ;


: LONG-ROW ( PG:result -- str str str PG:result )
   1 PG:COL-TEXT swap
   2 PG:COL-TEXT swap
   3 PG:COL-TEXT swap ;


\ The short text stays in the arena's first chunk while each long one chains
\ another.
: LONG-CHURNED ( str str str PG:result -- PG:result )
   >r {: h:str a:str b:str :}
   s" a short text beside long ones" T-LABEL
   h s" head" T$=
   s" a text longer than the first chunk reads whole" T-LABEL
   r> 0 2 PG:AT$ a T$=
   a STR:LEN LONG-TEXT T=
   s" a text of several chunks reads whole" T-LABEL
   0 3 PG:AT$ b T$=
   b STR:LEN LONG-TEXT 3 * T= ;


: LONG-READ ( -- )
   CONN @ LONG-TEXT LONG-SQL$ [: LONG-ROW ;] PG:BY-ID
   CONN @ PG:PARAMS
   CONN @ LONG-TEXT PG:INT+
   CONN @ LONG-SQL$ [: LONG-CHURNED ;] PG:WITH-RESULT ;


\ The second read gives up the first one's chunks and chains its own.
: LONG-CASES ( -- )
   LONG-READ
   LONG-READ ;


: EACH-REJECTS ( [ -- ] n -- ) {: q want:n :}
   OVER-RESULTS 0 ?do q want TTHROWSQ loop ;


: NO-SUCH ( -- )
   CONN @ 99 NAMES-OF drop drop drop ;


: REJECTED-QUERY ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select nothing from nowhere" [: PG:ROWS-OR-THROW ;] PG:WITH-RESULT ;


: NO-ROWS-COMMAND ( -- )
   CONN @ PG:PARAMS
   CONN @ s" update person set nick = nick where id = 99" [: PG:ROWS-OR-THROW ;] PG:WITH-RESULT ;


: NULL-COUNT ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select null::int" PG:ONE-INT drop ;


: EMPTY-COUNT ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select 1 where false" PG:ONE-INT drop ;


\ A binary bool is the one byte 01, which a text read would take for false.
: BINARY-BOOL ( -- )
   CONN @ PG:PARAMS
   CONN @ PG:BINARY-RESULT
   CONN @ s" select true" [: 0 PG:COL-BOOL drop ;] PG:WITH-RESULT ;


\ The decoder throws inside BY-ID's scope, which still clears the result.
: BAD-DECODE ( -- )
   CONN @ 1 PERSON-SQL$
   [: 1 PG:COL-BOOL swap ;] PG:BY-ID drop ;


: REJECTION-CASES ( -- )
   s" E-ROW on no row" T-LABEL
   [: NO-SUCH ;] PG:E-ROW EACH-REJECTS
   s" E-QUERY on a rejected query" T-LABEL
   [: REJECTED-QUERY ;] PG:E-QUERY EACH-REJECTS
   s" E-QUERY on a command with no rows" T-LABEL
   [: NO-ROWS-COMMAND ;] PG:E-QUERY EACH-REJECTS
   s" ONE-INT rejects a NULL" T-LABEL
   [: NULL-COUNT ;] PG:E-ROW EACH-REJECTS
   s" ONE-INT rejects an empty result" T-LABEL
   [: EMPTY-COUNT ;] PG:E-ROW EACH-REJECTS
   s" a decoder's rejection inside BY-ID" T-LABEL
   [: BAD-DECODE ;] PG:E-ROW EACH-REJECTS
   s" COL-BOOL of a binary column is PG's E-TYPE" T-LABEL
   [: BINARY-BOOL ;] PG:E-TYPE EACH-REJECTS ;


: REJECTION-NAMES ( str -- ) {: s:str :}
   PG:REJECTED$ s" 42P01: " STR:STARTS-WITH? TTRUE
   PG:REJECTED$ s STR:CONTAINS? TTRUE ;


: NO-REJECTION ( -- )
   PG:REJECTED$ STR:LEN 0 T= ;


: EXEC-ON ( str -- ) {: s:str :}
   CONN @ PG:PARAMS
   CONN @ s PG:EXEC ;


\ Ada's id is taken: the server's DETAIL names the key's value.
: DUPLICATE-ADA ( -- )
   s" insert into person (id, name, active) values (1, 'Ada', true)" EXEC-ON ;


: QUERY-ON ( str -- ) {: s:str :}
   CONN @ PG:PARAMS
   CONN @ s [: ;] PG:QUERY ;


\ Answers the row count and the last row's value, asserted once QUERY returns,
\ so a QUERY that never ran its body fails the case.
: GENERATED-ROWS ( PG:result -- n n PG:result )
   PG:ROWS COUNT>N {: rows:n :}
   2 0 PG:AT-INT rows swap rot ;


: BY-ID-MISSING ( -- )
   CONN @ 1 s" select name from by_id_missing_q where id = $1" [: ;] PG:BY-ID ;


: ONE-INT-MISSING ( -- )
   CONN @ PG:PARAMS
   CONN @ s" select count(*) from one_int_missing_q" PG:ONE-INT drop ;


: STATEMENT-CASES ( -- )
   s" EXEC of a rejected statement" T-LABEL
   [: s" insert into exec_missing_q values (1)" EXEC-ON ;] PG:E-QUERY TTHROWSQ
   s" EXEC's rejection text" T-LABEL
   s" exec_missing_q" REJECTION-NAMES
   s" a rejection's text is the primary message, without the DETAIL" T-LABEL
   [: DUPLICATE-ADA ;] PG:E-QUERY TTHROWSQ
   PG:REJECTED$
   S\" 23505: duplicate key value violates unique constraint \qperson_pkey\q"
   T$=
   s" EXEC of DDL" T-LABEL
   [: s" create table gadget (id bigint)" EXEC-ON ;] 0 TTHROWSQ
   s" a successful EXEC empties the rejection text" T-LABEL
   NO-REJECTION
   s" EXEC of a statement answering rows" T-LABEL
   [: s" select 1" EXEC-ON ;] PG:E-QUERY TTHROWSQ
   NO-REJECTION
   s" QUERY of a rejected statement" T-LABEL
   [: s" select * from query_missing_q" QUERY-ON ;] PG:E-QUERY TTHROWSQ
   s" QUERY's rejection text" T-LABEL
   s" query_missing_q" REJECTION-NAMES
   s" QUERY's body sees the rows" T-LABEL
   CONN @ PG:PARAMS
   CONN @ s" select i * 10 from generate_series(1, 3) i" [: GENERATED-ROWS ;] PG:QUERY
   30 T= 3 T=
   s" a successful QUERY empties the rejection text" T-LABEL
   NO-REJECTION
   s" QUERY of a command answering no rows" T-LABEL
   [: s" update person set nick = nick where id = 99" QUERY-ON ;] PG:E-QUERY TTHROWSQ
   s" BY-ID's rejection text" T-LABEL
   [: BY-ID-MISSING ;] PG:E-QUERY TTHROWSQ
   s" by_id_missing_q" REJECTION-NAMES
   s" ONE-INT's rejection text" T-LABEL
   [: ONE-INT-MISSING ;] PG:E-QUERY TTHROWSQ
   s" one_int_missing_q" REJECTION-NAMES
   s" ROWS-OR-THROW's rejection text" T-LABEL
   [: REJECTED-QUERY ;] PG:E-QUERY TTHROWSQ
   s" nowhere" REJECTION-NAMES ;


TYPED-VARIABLE LOST-A PG:connection
TYPED-VARIABLE LOST-B PG:connection
TYPED-VARIABLE LOST-C PG:connection
10000 constant END-MS


: OPEN-AB ( -- )
   CONNINFO$ OPEN LOST-A !
   CONNINFO$ OPEN LOST-B ! ;

: CLOSE-LOST ( -- )
   LOST-A @ PG:LIVE? if LOST-A @ PG:CLOSE then
   LOST-B @ PG:LIVE? if LOST-B @ PG:CLOSE then
   LOST-C @ PG:LIVE? if LOST-C @ PG:CLOSE then ;


: A-PID ( -- n )
   LOST-A @ PG:PARAMS
   LOST-A @ s" select pg_backend_pid()" PG:ONE-INT ;


: ENDED-ONE ( PG:result -- PG:result )
   0 0 PG:AT-INT 1 T= ;

\ The two-argument form answers once the backend has exited.
: END-A ( n -- ) {: pid:n :}
   LOST-B @ PG:PARAMS
   LOST-B @ pid PG:INT+
   LOST-B @ END-MS PG:INT+
   LOST-B @ s" select pg_terminate_backend($1, $2)::int" [: ENDED-ONE ;]
   PG:WITH-RESULT ;


: ON-A ( -- )
   LOST-A @ PG:PARAMS
   LOST-A @ s" select 1" PG:ONE-INT drop ;

: TRY-A ( -- n )
   [: ON-A ;] catch ;


: SELECT-ON ( PG:connection -- )
   dup PG:PARAMS
   s" select 1" [: ;] PG:WITH-RESULT ;

: LOSE-A ( -- n )
   [: LOST-A @ SELECT-ON ;] catch ;

: SELECT-B ( -- )
   LOST-B @ SELECT-ON ;


: REJECT-ON ( PG:connection -- )
   dup PG:PARAMS
   s" insert into lost_missing_q values (1)" PG:EXEC ;

: REJECT-A ( -- n )
   [: LOST-A @ REJECT-ON ;] catch ;

: REJECT-B ( -- n )
   [: LOST-B @ REJECT-ON ;] catch ;


: A-ENDED ( -- )
   PG:REJECTED$ s" terminating connection due to administrator command"
   STR:CONTAINS? TTRUE ;


: LOST-CASES ( -- )
   s" a backend ended from another connection" T-LABEL
   OPEN-AB
   A-PID END-A
   s" a statement on an ended backend" T-LABEL
   TRY-A PG:E-EXEC T=
   s" a lost connection keeps libpq's text" T-LABEL
   A-ENDED
   LOST-A @ PG:LIVE? TFALSE
   CLOSE-LOST ;


: LOSS-AFTER-REJECTION ( -- )
   s" a loss after a rejection answers the loss" T-LABEL
   OPEN-AB
   A-PID END-A
   REJECT-B PG:E-QUERY T=
   LOSE-A PG:E-EXEC T=
   A-ENDED
   s" another operation's start empties a loss" T-LABEL
   [: SELECT-B ;] 0 TTHROWSQ
   NO-REJECTION
   CLOSE-LOST ;


\ B's end of A is sent first, since a later send empties A's rejection text, and
\ waits on C's lock until A's rejection has answered; AWAIT starts no operation.
: C-LOCKS ( -- )
   CONNINFO$ OPEN LOST-C !
   LOST-C @ PG:PARAMS
   LOST-C @ s" select pg_advisory_lock(7)" [: ;] PG:WITH-RESULT ;

: SEND-END ( n -- ) {: pid:n :}
   LOST-B @ PG:PARAMS
   LOST-B @ pid PG:INT+
   LOST-B @ END-MS PG:INT+
   LOST-B @
   s" select pg_terminate_backend($1, $2)::int from pg_advisory_lock(7)"
   PG:SEND ;

: AWAITED ( PG:connection -- PG:result )
   PG:AWAIT MATCH PG:progress
      completed OF ENDOF
      connected OF drop PG:E-EXEC throw ENDOF
      waiting OF 2drop PG:E-EXEC throw ENDOF
      rejected OF drop PG:E-EXEC throw ENDOF
   ;MATCH ;

: AWAIT-END ( -- )
   LOST-B @ AWAITED ENDED-ONE PG:CLEAR ;

: AWAIT-A ( -- )
   LOST-A @ AWAITED PG:CLEAR ;

: SEND-A ( str -- ) {: s:str :}
   LOST-A @ PG:PARAMS
   LOST-A @ s PG:SEND ;

: REJECT-END ( PG:connection -- PG:connection )
   A-PID C-LOCKS SEND-END
   REJECT-A {: code:n :}
   LOST-C @ PG:CLOSE
   AWAIT-END
   code 0<> if code throw then ;

: REJECT-IN-TX ( -- )
   LOST-A @ dup [: REJECT-END ;] PG:WITH-TRANSACTION drop ;

: ROLLBACK-LOST ( -- )
   s" a lost ROLLBACK keeps the body's rejection" T-LABEL
   OPEN-AB
   [: REJECT-IN-TX ;] PG:E-QUERY TTHROWSQ
   s" lost_missing_q" REJECTION-NAMES
   LOST-A @ PG:LIVE? TFALSE
   CLOSE-LOST ;


\ The ROLLBACK on B under the body's E-EXEC is itself an operation's start.
: LOSE-END ( PG:connection -- PG:connection )
   A-PID END-A
   LOSE-A {: code:n :}
   code 0<> if code throw then ;

: LOSE-IN-TX ( -- )
   LOST-B @ dup [: LOSE-END ;] PG:WITH-TRANSACTION drop ;

: ROLLBACK-KEEPS ( -- )
   s" a ROLLBACK keeps the body's loss" T-LABEL
   OPEN-AB
   [: LOSE-IN-TX ;] PG:E-EXEC TTHROWSQ
   A-ENDED
   LOST-B @ PG:LIVE? TTRUE
   CLOSE-LOST ;


: ON-A-EXEC ( str -- ) {: s:str :}
   LOST-A @ PG:PARAMS
   LOST-A @ s PG:EXEC ;

: DUPLICATE-ON-A ( -- )
   s" insert into detail_t values ('detail-key'), ('detail-key')" ON-A-EXEC ;

\ A's last statement is rejected with a DETAIL naming the key, then A's backend
\ ends while A is idle.
: DETAIL-THEN-END ( -- )
   OPEN-AB
   A-PID {: pid:n :}
   s" create temp table detail_t (k text primary key)" ON-A-EXEC
   [: DUPLICATE-ON-A ;] PG:E-QUERY TTHROWSQ
   pid END-A ;

: IDLE-LOSS-TEXT ( -- )
   LOST-A @ PG:LIVE? TFALSE
   PG:REJECTED$
   s" FATAL:  terminating connection due to administrator command"
   T$= ;

: ENDED-LOSS ( -- )
   s" ENDED? answers its own loss, with no earlier rejection" T-LABEL
   DETAIL-THEN-END
   LOST-A @ PG:ENDED? TTRUE
   IDLE-LOSS-TEXT
   CLOSE-LOST ;

: A-NOTIFIED ( -- )
   LOST-A @ END-MS >MS PG:NOTIFIED? drop ;

: NOTIFIED-LOSS ( -- )
   s" NOTIFIED? answers its own loss, with no earlier rejection" T-LABEL
   DETAIL-THEN-END
   [: A-NOTIFIED ;] PG:E-EXEC TTHROWSQ
   IDLE-LOSS-TEXT
   CLOSE-LOST ;

: A-NOTIFIED-NOW ( -- )
   LOST-A @ 0 >MS PG:NOTIFIED? drop ;

: NOTIFIED-NOW-LOSS ( -- )
   s" NOTIFIED? of no wait answers a loss that has arrived" T-LABEL
   DETAIL-THEN-END
   [: A-NOTIFIED-NOW ;] PG:E-EXEC TTHROWSQ
   IDLE-LOSS-TEXT
   CLOSE-LOST ;


\ Returns once A's whole answer is sent, before anything else A's backend sends.
: A-ANSWERED ( n -- ) {: pid:n :}
   [:
      LOST-B @ PG:PARAMS
      LOST-B @ pid PG:INT+
      LOST-B @
      s" select count(*) from pg_stat_activity where pid = $1 and state = 'idle' and query = 'select 41'"
      PG:ONE-INT 0<>
   ;] TEST-WAIT:POLL ;

: ANSWERED-THEN-END ( -- )
   OPEN-AB
   A-PID {: pid:n :}
   s" select 41" SEND-A
   pid A-ANSWERED
   pid END-A ;

: ANSWERED-LOSS ( -- )
   s" a completed AWAIT keeps no FATAL that followed its answer" T-LABEL
   ANSWERED-THEN-END
   [: AWAIT-A ;] 0 TTHROWSQ
   NO-REJECTION
   CLOSE-LOST
   s" a completed AWAIT adds no FATAL to an earlier rejection" T-LABEL
   ANSWERED-THEN-END
   REJECT-B PG:E-QUERY T=
   [: AWAIT-A ;] 0 TTHROWSQ
   PG:REJECTED$ S\" 42P01: relation \qlost_missing_q\q does not exist" T$=
   CLOSE-LOST ;


: A-UNSTAGED ( -- )
   LOST-A @ s" select 1" [: ;] PG:WITH-RESULT ;

: STALE-HANDLE ( -- )
   OPEN-AB
   LOST-A @ PG:CLOSE
   s" a statement on a closed connection empties the rejection text" T-LABEL
   REJECT-B PG:E-QUERY T=
   [: A-UNSTAGED ;] PG:E-HANDLE TTHROWSQ
   NO-REJECTION
   s" BY-ID on a closed connection empties the rejection text" T-LABEL
   REJECT-B PG:E-QUERY T=
   [: LOST-A @ 1 PERSON-SQL$ [: ;] PG:BY-ID ;] PG:E-HANDLE TTHROWSQ
   NO-REJECTION
   CLOSE-LOST ;


: ROWS-AFTER ( PG:result -- PG:result )
   REJECT-B PG:E-QUERY T=
   PG:ROWS-OR-THROW ;

: FIRST-AFTER ( PG:result -- PG:result )
   REJECT-B PG:E-QUERY T=
   PG:FIRST-ROW ;

: ROWS-OF-OK ( -- )
   LOST-A @ PG:PARAMS
   LOST-A @ s" create temp table rows_ok_t (x int)" [: ROWS-AFTER ;]
   PG:WITH-RESULT ;

: FIRST-OF-NONE ( -- )
   LOST-A @ PG:PARAMS
   LOST-A @ s" select 1 where false" [: FIRST-AFTER ;] PG:WITH-RESULT ;

: TEXTLESS-FAILURES ( -- )
   OPEN-AB
   s" ROWS-OR-THROW of no rows empties a nested rejection's text" T-LABEL
   [: ROWS-OF-OK ;] PG:E-QUERY TTHROWSQ
   NO-REJECTION
   s" FIRST-ROW of no row empties a nested rejection's text" T-LABEL
   [: FIRST-OF-NONE ;] PG:E-ROW TTHROWSQ
   NO-REJECTION
   CLOSE-LOST ;


\ Two equal keys, checked when COMMIT runs.
: DUPLICATE-KEYS ( -- )
   s" insert into dup_t values (1), (1)" RUN ;

: FAIL-QUIETLY ( -- )
   [: s" insert into tx_missing_q values (1)" EXEC-ON ;] PG:E-QUERY TTHROWSQ ;

: COMMIT-REJECTED ( -- )
   s" a rejected COMMIT answers its own text" T-LABEL
   s" create temp table dup_t (x int unique deferrable initially deferred)" RUN
   [: CONN @ REJECT-ON ;] PG:E-QUERY TTHROWSQ
   [: CONN @ [: DUPLICATE-KEYS ;] PG:WITH-TRANSACTION ;] PG:E-EXEC TTHROWSQ
   PG:REJECTED$
   S\" 23505: duplicate key value violates unique constraint \qdup_t_x_key\q"
   T$=
   s" a COMMIT of a failed transaction keeps the rejected statement's text" T-LABEL
   [: CONN @ [: FAIL-QUIETLY ;] PG:WITH-TRANSACTION ;]
   PG:E-EXEC TTHROWSQ
   s" tx_missing_q" REJECTION-NAMES ;


: REJECTED-THEN ( [ -- ] -- )
   REJECT-B PG:E-QUERY T=
   execute
   NO-REJECTION ;

: SUCCESS-EMPTIES ( -- )
   OPEN-AB
   s" a successful WITH-RESULT empties the rejection text" T-LABEL
   [: SELECT-B ;] REJECTED-THEN
   s" a false ENDED? empties the rejection text" T-LABEL
   [: LOST-B @ PG:ENDED? TFALSE ;] REJECTED-THEN
   s" a committed transaction empties the rejection text" T-LABEL
   [: LOST-B @ [: ;] PG:WITH-TRANSACTION ;] REJECTED-THEN
   CLOSE-LOST ;


: DECLARATION-CASES ( -- )
   s" the same reader count again is harmless" T-LABEL
   [: READERS PG:CONFIGURE-READERS ;] 0 TTHROWSQ
   s" a different reader count" T-LABEL
   [: READERS 1 + PG:CONFIGURE-READERS ;] PG:E-CAPACITY TTHROWSQ ;


2 TYPED-BUFFER SIDE-CONN PG:connection
2 TYPED-BUFFER SIDE-ARRIVED n
2 TYPED-BUFFER SIDE-KEPT n
2 TYPED-BUFFER SIDE-CODE n
TYPED-VARIABLE THIRD-CONN PG:connection
variable SIDE-REJECTED
variable THIRD-CODE
variable THIRD-EXEC-CODE
variable THIRD-FAIL
variable ARRIVED
variable FINISHED
TASK:MIN-STACK TASK:TASK SIDE-A
TASK:MIN-STACK TASK:TASK SIDE-B
TASK:MIN-STACK TASK:TASK THIRD-TASK


: NAME-ROW ( PG:result -- str PG:result )
   1 PG:COL-TEXT swap ;


: NAME-OF ( PG:connection n -- str )
   PERSON-SQL$ [: NAME-ROW ;] PG:BY-ID ;


: SIDE-NAME$ ( n -- str )
   0= if s" Ada" exit then
   s" Grace" ;


: ARRIVE ( n -- ) {: k:n :}
   k SIDE-ARRIVED @ 0= if
      1 k SIDE-ARRIVED !
      1 ARRIVED atomic-add drop
   then ;


: SIDE-MISSING ( n -- ) {: k:n :}
   k SIDE-CONN @ PG:PARAMS
   k SIDE-CONN @ s" drop table side_missing_q" PG:EXEC ;


: SIDE ( n -- ) {: k:n :}
   CONNINFO$ OPEN k SIDE-CONN !
   k 0<> if begin ARRIVED atomic@ 1 < while TASK:PAUSE repeat then
   k SIDE-CONN @ k 1 + NAME-OF {: name:str :}
   k 0= if
      [: 0 SIDE-MISSING ;] catch PG:E-QUERY =
      PG:REJECTED$ s" side_missing_q" STR:CONTAINS? and
      if 1 else 0 then SIDE-REJECTED !
   then
   k ARRIVE
   begin ARRIVED atomic@ 2 < while TASK:PAUSE repeat
   name k SIDE-NAME$ STR:= if 1 else 0 then k SIDE-KEPT !
   k SIDE-CONN @ PG:CLOSE ;


\ A side that throws still arrives, so the other side never waits forever.
: SIDE-A-WORK ( -- )
   [: 0 SIDE ;] catch 0 SIDE-CODE !
   0 ARRIVE
   1 FINISHED atomic-add drop ;


: SIDE-B-WORK ( -- )
   [: 1 SIDE ;] catch 1 SIDE-CODE !
   1 ARRIVE
   1 FINISHED atomic-add drop ;


: THIRD-READ ( -- )
   THIRD-CONN @ 1 NAME-OF drop ;


: THIRD-DDL ( -- )
   THIRD-CONN @ PG:PARAMS
   THIRD-CONN @ s" create table third_ddl_q (id bigint)" PG:EXEC ;


: THIRD-SIDE ( -- )
   CONNINFO$ OPEN THIRD-CONN !
   [: THIRD-READ ;] catch THIRD-CODE !
   [: THIRD-DDL ;] catch THIRD-EXEC-CODE !
   THIRD-CONN @ PG:CLOSE ;


: THIRD-WORK ( -- )
   [: THIRD-SIDE ;] catch THIRD-FAIL !
   1 FINISHED atomic-add drop ;


: AWAIT-FINISHED ( n -- ) {: want:n :}
   begin FINISHED atomic@ want < while TASK:PAUSE repeat ;


: TASK-CASES ( -- )
   [: s" select * from main_missing_q" QUERY-ON ;] PG:E-QUERY TTHROWSQ
   0 SIDE-REJECTED !
   0 ARRIVED ! 0 FINISHED !
   2 0 ?do 0 i SIDE-ARRIVED ! 0 i SIDE-KEPT ! 0 i SIDE-CODE ! loop
   ['] SIDE-A-WORK SIDE-A TASK:ACTIVATE
   ['] SIDE-B-WORK SIDE-B TASK:ACTIVATE
   2 AWAIT-FINISHED
   SIDE-A TASK:KILL
   SIDE-B TASK:KILL
   0 SIDE-CODE @ 0 T=
   1 SIDE-CODE @ 0 T=
   s" the first reader kept its bytes" T-LABEL
   0 SIDE-KEPT @ 1 T=
   s" the second reader kept its bytes" T-LABEL
   1 SIDE-KEPT @ 1 T=
   s" a worker's rejection text is its own" T-LABEL
   SIDE-REJECTED @ 1 T=
   s" a worker's rejection leaves the main task's text" T-LABEL
   s" main_missing_q" REJECTION-NAMES
   \ Both workers keep their rows; a third task is one reader too many.
   ['] THIRD-WORK THIRD-TASK TASK:ACTIVATE
   3 AWAIT-FINISHED
   THIRD-TASK TASK:KILL
   THIRD-FAIL @ 0 T=
   s" E-READERS past the declared readers" T-LABEL
   THIRD-CODE @ PG:E-READERS T=
   s" EXEC past the declared readers sends nothing" T-LABEL
   THIRD-EXEC-CODE @ PG:E-READERS T=
   CONN @ PG:PARAMS
   CONN @ s" select count(*) from pg_tables where tablename = 'third_ddl_q'" PG:ONE-INT 0 T= ;


-77 constant COPY-THROW
$10000 constant PIECE-LEN         \ the most a sending body answers at once
100000 constant BIG-ROWS          \ about 110 bytes each in CSV

variable COPY-N                   \ the rows a WITH-COPY-OUT body has taken
variable PIECE-AT                 \ the bytes a sending body has answered


: WITH-BYTES ( [ ^VEC:vector<u8> -- ] -- ) {: body :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}
   [: v body execute ;] [: v VEC:DELETE ;] finally ;


: CSV-LINE$ ( n -- str ) {: i:n :}
   i 0= if S\" id,note\n" exit then
   i 1 = if S\" 1,plain\n" exit then
   i 2 = if S\" 2,\qa,b \q\qq\q\q\nline\q\n" exit then
   S\" 3,last\n" ;


: KEEP-LINE ( str ^VEC:vector<u8> -- ) {: s:str v :}
   s COPY-N @ CSV-LINE$ T$=
   1 COPY-N +!
   s v VEC:APPEND ;


: KEEP-ROW ( str ^VEC:vector<u8> -- )
   VEC:APPEND
   1 COPY-N +! ;


: NEXT-PIECE ( ^VEC:vector<u8> -- str bool ) {: v :}
   v VEC:BYTES {: all:str :}
   PIECE-AT @ {: at:n :}
   at all STR:LEN >= if s" " false exit then
   all STR:LEN at - PIECE-LEN min {: u:n :}
   at u + PIECE-AT !
   all STR:DATA at + u >str true ;


: SEND-ALL ( str ^VEC:vector<u8> -- ) {: s:str v :}
   0 PIECE-AT !
   CONN @ s [: v NEXT-PIECE ;] PG:WITH-COPY-IN ;


: SEND-TEXT ( str str -- ) {: sql:str data:str :}
   [: dup data swap VEC:APPEND sql swap SEND-ALL ;] WITH-BYTES ;


: COUNT-OF ( str -- n ) {: s:str :}
   CONN @ PG:PARAMS
   CONN @ s PG:ONE-INT ;


: CSV-IN$ ( -- str )
   s" copy copy_dst from stdin (format csv, header match)" ;


: CSV-CASES ( ^VEC:vector<u8> -- ) {: v :}
   s" create temp table copy_src (id int, note text)" RUN
   S\" insert into copy_src values (1, 'plain'), (2, 'a,b \qq\q' || chr(10) || 'line'), (3, 'last')" RUN
   s" create temp table copy_dst (id int, note text)" RUN
   s" a table copies out as CSV, its header and each row one line" T-LABEL
   0 COPY-N !
   CONN @ s" copy (select * from copy_src order by id) to stdout (format csv, header)"
   [: v KEEP-LINE ;] PG:WITH-COPY-OUT
   COPY-N @ 4 T=
   s" the same bytes copy back in with HEADER MATCH" T-LABEL
   CSV-IN$ v SEND-ALL
   s" select count(*) from copy_dst" COUNT-OF 3 T=
   s" select count(*) from copy_dst join copy_src using (id, note)" COUNT-OF 3 T= ;


: BAD-LINE ( -- )
   CSV-IN$ S\" id,note\nx,bad\n" SEND-TEXT ;


: THROWING-PIECE ( -- str bool )
   PIECE-AT @ 0<> if
      s" the sending body stated this" COPY-THROW REASON:THROW
   then
   1 PIECE-AT !
   S\" id,note\n9,sent\n" true ;


: THROWN-COPY ( -- )
   0 PIECE-AT !
   CONN @ CSV-IN$ [: THROWING-PIECE ;] PG:WITH-COPY-IN ;


: FAILED-COPY-CASES ( -- )
   s" a CSV line the server rejects is E-QUERY with its text" T-LABEL
   [: BAD-LINE ;] PG:E-QUERY TTHROWSQ
   PG:REJECTED$ s" 22P02: " STR:STARTS-WITH? TTRUE
   s" the connection is usable after the rejected copy" T-LABEL
   s" select count(*) from copy_dst" COUNT-OF 3 T=
   s" a throw out of the sending body aborts the copy and goes on" T-LABEL
   [: THROWN-COPY ;] COPY-THROW TTHROWSQ
   COPY-THROW REASON:TEXT$ s" the sending body stated this" T$=
   s" the connection is usable after the aborted copy, which added nothing" T-LABEL
   s" select count(*) from copy_dst" COUNT-OF 3 T= ;


: THROWING-ROW ( str -- )
   drop s" the receiving body stated this" COPY-THROW REASON:THROW ;

: COUNT-ROW ( str -- )   drop 1 COPY-N +! ;

: DROP-ROW ( str -- )   drop ;

: NO-PIECE ( -- str bool )   s" " false ;


\ Many rows are left to drop after the first.
: OUT-THROWN ( -- )
   CONN @ s" copy (select i from generate_series(1, 100000) i) to stdout"
   [: THROWING-ROW ;] PG:WITH-COPY-OUT ;


\ The failure comes at the last row, after the rows before it reach the body.
: OUT-FAILED ( -- )
   0 COPY-N !
   CONN @ s" copy (select 1 / (10000 - i) from generate_series(1, 10000) i) to stdout"
   [: COUNT-ROW ;] PG:WITH-COPY-OUT ;


: OUT-FAILURE-CASES ( -- )
   s" a throw out of the receiving body drops the rows left and goes on" T-LABEL
   [: OUT-THROWN ;] COPY-THROW TTHROWSQ
   COPY-THROW REASON:TEXT$ s" the receiving body stated this" T$=
   s" the connection is usable after the dropped rows" T-LABEL
   s" select count(*) from copy_src" COUNT-OF 3 T=
   s" a copy out the server fails midway is E-QUERY with its text" T-LABEL
   [: OUT-FAILED ;] PG:E-QUERY TTHROWSQ
   COPY-N @ 0 > TTRUE
   PG:REJECTED$ s" 22012: " STR:STARTS-WITH? TTRUE
   s" the connection is usable after the failed copy out" T-LABEL
   s" select count(*) from copy_src" COUNT-OF 3 T= ;


: STAGED-COPY-CASES ( -- )
   s" a copy drops the parameters staged before it" T-LABEL
   CONN @ PG:PARAMS
   CONN @ s" kept" PG:TEXT+
   0 COPY-N !
   CONN @ s" copy (select 1) to stdout" [: COUNT-ROW ;] PG:WITH-COPY-OUT
   COPY-N @ 1 T= ;


\ B ends A's backend in the body's first turn, so aborting the copy is lost.
: ENDING-PIECE ( n -- str bool )
   END-A s" the body threw after the loss" COPY-THROW REASON:THROW ;

: LOST-COPY ( n -- ) {: pid:n :}
   LOST-A @ s" copy copy_lost from stdin (format csv)"
   [: pid ENDING-PIECE ;] PG:WITH-COPY-IN ;


: LOST-COPY-CASES ( -- )
   s" a loss while aborting a body's throw keeps the throw and closes" T-LABEL
   OPEN-AB
   LOST-A @ dup PG:PARAMS
   s" create temp table copy_lost (i int)" PG:EXEC
   A-PID {: pid:n :}
   [: pid LOST-COPY ;] COPY-THROW TTHROWSQ
   COPY-THROW REASON:TEXT$ s" the body threw after the loss" T$=
   LOST-A @ PG:LIVE? TFALSE
   CLOSE-LOST ;


TASK:MIN-STACK TASK:TASK HALT-TASK
1 TYPED-BUFFER HALT-CONN PG:connection
TYPED-VARIABLE HALT-LIVE bool
variable HALT-ASKED               \ the pieces the halting body was asked for
1000 constant HALT-PIECES         \ the pieces it answers unless halted


\ The second piece's few bytes go out without a wait, so only the copy's own
\ halt point can serve the halt it asks for before the third.
: HALTING-PIECE ( -- str bool )
   1 HALT-ASKED +!
   HALT-ASKED @ 2 = if HALT-TASK TASK:HALT then
   HALT-ASKED @ HALT-PIECES > if s" " false exit then
   S\" 1,x\n" true ;


: HALT-CLEAN ( -- )
   0 HALT-CONN @ PG:LIVE? dup HALT-LIVE !
   if 0 HALT-CONN @ PG:CLOSE then ;


: HALT-COPY ( -- )
   CONNINFO$ OPEN 0 HALT-CONN !
   0 HALT-CONN @ s" copy copy_halt from stdin (format csv)"
   [: HALTING-PIECE ;] PG:WITH-COPY-IN
   0 TASK:RETURN ;


: HALT-CASES ( -- )
   s" create table copy_halt (i int, t text)" RUN
   s" a sending body that halts its task ends the copy at the next piece" T-LABEL
   0 HALT-ASKED !
   ['] HALT-CLEAN HALT-TASK TASK:AT-EXIT
   ['] HALT-COPY HALT-TASK TASK:ACTIVATE
   HALT-TASK TASK:JOIN MATCH result
      ok OF drop PG:E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   HALT-ASKED @ 2 T=
   s" the halt leaves the connection to the task's cleanup, which closes it" T-LABEL
   HALT-LIVE @ TTRUE
   0 HALT-CONN @ PG:LIVE? TFALSE
   s" select count(*) from copy_halt" COUNT-OF 0 T= ;


: IN-GIVEN-OUT ( -- )
   CONN @ CSV-IN$ [: DROP-ROW ;] PG:WITH-COPY-OUT ;

: OUT-GIVEN-IN ( -- )
   CONN @ s" copy copy_src to stdout" [: NO-PIECE ;] PG:WITH-COPY-IN ;

: SELECT-GIVEN-OUT ( -- )
   CONN @ s" select 1" [: DROP-ROW ;] PG:WITH-COPY-OUT ;


: NO-OUT$ ( -- str )   s" the statement starts no COPY TO STDOUT" ;


: MISFIT-CASES ( -- )
   s" a COPY FROM STDIN given WITH-COPY-OUT is E-QUERY" T-LABEL
   [: IN-GIVEN-OUT ;] PG:E-QUERY TTHROWSQ
   PG:REJECTED$ NO-OUT$ T$=
   s" a COPY TO STDOUT given WITH-COPY-IN is E-QUERY" T-LABEL
   [: OUT-GIVEN-IN ;] PG:E-QUERY TTHROWSQ
   PG:REJECTED$ s" the statement starts no COPY FROM STDIN" T$=
   s" a statement that is no COPY is E-QUERY" T-LABEL
   [: SELECT-GIVEN-OUT ;] PG:E-QUERY TTHROWSQ
   PG:REJECTED$ NO-OUT$ T$=
   s" the connection is usable after each" T-LABEL
   s" select count(*) from copy_dst" COUNT-OF 3 T= ;


: BIG-SUM$ ( -- str )
   s" select ((select md5(string_agg(i || ',' || t, ';' order by i)) from copy_big) = (select md5(string_agg(i || ',' || t, ';' order by i)) from copy_big2))::int" ;


: BIG-ROUND-TRIP ( ^VEC:vector<u8> -- ) {: v :}
   s" ten megabytes copy out a row at a time" T-LABEL
   0 COPY-N !
   CONN @ s" copy copy_big to stdout (format csv)" [: v KEEP-ROW ;]
   PG:WITH-COPY-OUT
   COPY-N @ BIG-ROWS T=
   s" and back in, the same rows" T-LABEL
   s" copy copy_big2 from stdin (format csv)" v SEND-ALL
   s" select count(*) from copy_big2" COUNT-OF BIG-ROWS T=
   BIG-SUM$ COUNT-OF 1 T= ;


: BIG-CASES ( -- )
   s" create temp table copy_big as select i, md5(i::text) || repeat('x', 70) as t from generate_series(1, 100000) i" RUN
   s" create temp table copy_big2 (i int, t text)" RUN
   [: BIG-ROUND-TRIP ;] WITH-BYTES ;


7 constant BIN-FIELDS             \ copy_bin's columns
4 constant BIN-ROWS
$110000 constant JSON-LONG        \ the long jsonb's x's: over 1 MB, so pieces split it


: BIN-TABLE$ ( -- str )
   s" create temp table copy_bin (id uuid, b bytea, i4 int4, i8 int8, ok bool, t text, j jsonb)" ;

\ By i8, the null tuple first: the order they are encoded in.
: BIN-READ$ ( -- str )
   s" select id, b, i4, i8, ok, t, j from copy_bin order by i8 nulls first" ;


\ {"k": "xx...x"}, as jsonb's text output writes it back.
: LONG-JSON ( ^VEC:vector<u8> -- ) {: v :}
   S\" {\"k\": \"" v VEC:APPEND
   v JSON-LONG VEC:EXTEND SPAN:$ STR:DATA {: p :}
   JSON-LONG 0 do $78 p i + c! loop
   S\" \"}" v VEC:APPEND ;


: NULL-TUPLE ( ^VEC:vector<u8> -- ) {: v :}
   v BIN-FIELDS PG:COPY-TUPLE
   BIN-FIELDS 0 do v PG:COPY-NULL+ loop ;

: MIN-TUPLE ( ^VEC:vector<u8> -- ) {: v :}
   v BIN-FIELDS PG:COPY-TUPLE
   v S\" \x00\x11\x22\x33\x44\x55\x66\x77\x88\x99\xAA\xBB\xCC\xDD\xEE\xFF" PG:COPY-BYTES+
   v S\" \x00\xFF\x0A" PG:COPY-BYTES+
   v 2147483647 PG:COPY-INT4+
   v STR:MIN-I64 PG:COPY-INT8+
   v true PG:COPY-BOOL+
   v s" plain" PG:COPY-BYTES+
   v s\" {\"a\": [1, 2]}" PG:COPY-JSONB+ ;

: LONG-TUPLE ( ^VEC:vector<u8> str -- ) {: v json:str :}
   v BIN-FIELDS PG:COPY-TUPLE
   v S\" \xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF" PG:COPY-BYTES+
   v s" " PG:COPY-BYTES+
   v 0 PG:COPY-INT4+
   v 0 PG:COPY-INT8+
   v false PG:COPY-BOOL+
   v s" " PG:COPY-BYTES+
   v json PG:COPY-JSONB+ ;

: MAX-TUPLE ( ^VEC:vector<u8> -- ) {: v :}
   v BIN-FIELDS PG:COPY-TUPLE
   v S\" \x0F\x1E\x2D\x3C\x4B\x5A\x69\x78\x87\x96\xA5\xB4\xC3\xD2\xE1\xF0" PG:COPY-BYTES+
   v S\" \x7F" PG:COPY-BYTES+
   v -2147483648 PG:COPY-INT4+
   v STR:MAX-I64 PG:COPY-INT8+
   v false PG:COPY-BOOL+
   v s" Grüße" PG:COPY-BYTES+
   v s" []" PG:COPY-JSONB+ ;


: BIN-ENCODE ( ^VEC:vector<u8> str -- ) {: v json:str :}
   v PG:COPY-HEADER
   v NULL-TUPLE
   v MIN-TUPLE
   v json LONG-TUPLE
   v MAX-TUPLE
   v PG:COPY-TRAILER ;


\ The field at tuple at, column col, read as text, is want.
: SEE ( PG:result n n str -- PG:result ) {: at:n col:n want:str :}
   at col PG:AT?$ TTRUE want T$= ;

: SEE-NULLS ( PG:result -- PG:result )
   BIN-FIELDS 0 do 0 i PG:AT?$ TFALSE drop loop ;

: SEE-MIN ( PG:result -- PG:result )
   1 0 s" 00112233-4455-6677-8899-aabbccddeeff" SEE
   1 1 s" \x00ff0a" SEE
   1 2 s" 2147483647" SEE
   1 3 s" -9223372036854775808" SEE
   1 4 s" t" SEE
   1 5 s" plain" SEE
   1 6 s\" {\"a\": [1, 2]}" SEE ;

: SEE-LONG ( PG:result str -- PG:result ) {: json:str :}
   2 0 s" ffffffff-ffff-ffff-ffff-ffffffffffff" SEE
   2 1 s" \x" SEE
   2 2 s" 0" SEE
   2 3 s" 0" SEE
   2 4 s" f" SEE
   2 5 s" " SEE
   2 6 json SEE ;

: SEE-MAX ( PG:result -- PG:result )
   3 0 s" 0f1e2d3c-4b5a-6978-8796-a5b4c3d2e1f0" SEE
   3 1 s" \x7f" SEE
   3 2 s" -2147483648" SEE
   3 3 s" 9223372036854775807" SEE
   3 4 s" f" SEE
   3 5 s" Grüße" SEE
   3 6 s" []" SEE ;

: SEE-BIN ( str PG:result -- PG:result )
   swap {: json:str :}
   PG:ROWS COUNT>N BIN-ROWS T=
   SEE-NULLS SEE-MIN json SEE-LONG SEE-MAX ;


: BIN-REJECTS ( ^VEC:vector<u8> -- ) {: v :}
   s" an int4 outside int4's range is E-INT4 and appends nothing" T-LABEL
   v VEC:COUNT {: held:n :}
   [: v 2147483648 PG:COPY-INT4+ ;] PG:E-INT4 TTHROWSQ
   [: v -2147483649 PG:COPY-INT4+ ;] PG:E-INT4 TTHROWSQ
   v VEC:COUNT held T= ;


: BIN-ROUND-TRIP ( str ^VEC:vector<u8> -- ) {: json:str v :}
   BIN-TABLE$ RUN
   v json BIN-ENCODE
   v BIN-REJECTS
   s" binary COPY tuples sent in 64 KB pieces read back value for value" T-LABEL
   s" copy copy_bin from stdin (format binary)" v SEND-ALL
   CONN @ PG:PARAMS
   json CONN @ BIN-READ$ [: SEE-BIN ;] PG:QUERY ;


: BIN-JSON ( ^VEC:vector<u8> -- ) {: j :}
   j LONG-JSON
   j VEC:BYTES {: json:str :}
   [: json swap BIN-ROUND-TRIP ;] WITH-BYTES ;


2 constant WHOLE-FIELDS           \ copy_whole's columns
64 constant WHOLE-ROWS
$9000 constant WHOLE-TEXT         \ row 0's text: 64 rows are over 2 MB
$200000 constant TWO-PIECES       \ two of PG:COPY-IN's 1 MB pieces


: WHOLE-IN$ ( -- str )
   s" copy copy_whole from stdin (format binary)" ;

: WHOLE-COUNT$ ( -- str )
   s" select count(*) from copy_whole" ;


\ Row's text: WHOLE-TEXT + row bytes, each the letter row picks.
: WHOLE-TEXT$ ( ^VEC:vector<u8> n -- str ) {: t row:n :}
   t 0 VEC:RESIZE
   row 26 mod $61 + {: ch:n :}
   t WHOLE-TEXT row + VEC:EXTEND SPAN:$ {: s:str :}
   s STR:LEN 0 ?do ch s STR:DATA i + c! loop
   s ;

\ Tuples grow by a byte each, so the pieces end inside tuples.
: WHOLE-TUPLE ( ^VEC:vector<u8> ^VEC:vector<u8> n -- ) {: v t row:n :}
   v WHOLE-FIELDS PG:COPY-TUPLE
   v row PG:COPY-INT8+
   v t row WHOLE-TEXT$ PG:COPY-BYTES+ ;

: WHOLE-ENCODE ( ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: v t :}
   v PG:COPY-HEADER
   WHOLE-ROWS 0 do v t i WHOLE-TUPLE loop
   v PG:COPY-TRAILER ;


: SEE-WHOLE ( ^VEC:vector<u8> PG:result -- PG:result )
   swap {: t :}
   PG:ROWS COUNT>N WHOLE-ROWS T=
   WHOLE-ROWS 0 do
      i 0 PG:AT-INT i T=
      i 1 PG:AT$ t i WHOLE-TEXT$ T$=
   loop ;


: WHOLE-EMPTY ( ^VEC:vector<u8> -- ) {: v :}
   s" binary COPY data of no tuple held whole writes no row" T-LABEL
   v PG:COPY-HEADER
   v PG:COPY-TRAILER
   CONN @ WHOLE-IN$ v VEC:BYTES PG:COPY-IN
   WHOLE-COUNT$ COUNT-OF 0 T= ;


: WHOLE-ROUND-TRIP ( ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: v t :}
   s" binary COPY data held whole, over two pieces, reads back row for row" T-LABEL
   v 0 VEC:RESIZE
   v t WHOLE-ENCODE
   v VEC:COUNT TWO-PIECES > TTRUE
   CONN @ WHOLE-IN$ v VEC:BYTES PG:COPY-IN
   CONN @ PG:PARAMS
   t CONN @ s" select n, t from copy_whole order by n" [: SEE-WHOLE ;] PG:QUERY ;


: WHOLE-CASES ( ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: v t :}
   s" create temp table copy_whole (n int8, t text)" RUN
   v WHOLE-EMPTY
   v t WHOLE-ROUND-TRIP ;

: WHOLE-COPY ( ^VEC:vector<u8> -- ) {: v :}
   [: v swap WHOLE-CASES ;] WITH-BYTES ;


2 constant LEN-FIELDS             \ copy_len's columns
7 constant LEN-SPLIT              \ where the field's bytes break into two pieces
5 constant LEN-PIECES             \ LEN-PIECE's calls: four pieces, then none
1073741824 constant OVER-FIELD    \ a byte over PostgreSQL's largest value
variable LEN-STEP                 \ the pieces LEN-PIECE has answered


: LEN-TEXT$ ( -- str )   s" hello, world" ;

: LEN-IN$ ( -- str )
   s" copy copy_len from stdin (format binary)" ;


\ The vector's bytes, which end at the field's length; the field's bytes
\ in two pieces; then the trailer in the emptied vector.
: LEN-PIECE ( ^VEC:vector<u8> -- str bool ) {: v :}
   LEN-STEP @ {: step:n :}
   1 LEN-STEP +!
   LEN-TEXT$ {: text:str :}
   step 0= if v VEC:BYTES true exit then
   step 1 = if text 0 LEN-SPLIT STR:SLICE true exit then
   step 2 = if text LEN-SPLIT text STR:LEN LEN-SPLIT - STR:SLICE true exit then
   step 3 = if
      v 0 VEC:RESIZE
      v PG:COPY-TRAILER
      v VEC:BYTES true exit
   then
   s" " false ;


: LEN-ENCODE ( ^VEC:vector<u8> -- ) {: v :}
   v PG:COPY-HEADER
   v LEN-FIELDS PG:COPY-TUPLE
   v 1 PG:COPY-INT8+
   v LEN-TEXT$ STR:LEN PG:COPY-LEN+ ;


: LEN-REJECTS ( ^VEC:vector<u8> -- ) {: v :}
   s" a field's length over 1073741823 bytes is E-FIELD and appends nothing" T-LABEL
   v VEC:COUNT {: held:n :}
   [: v OVER-FIELD PG:COPY-LEN+ ;] PG:E-FIELD TTHROWSQ
   v VEC:COUNT held T= ;


: SEE-LEN ( PG:result -- PG:result )
   PG:ROWS COUNT>N 1 T=
   0 0 PG:AT-INT 1 T=
   0 1 PG:AT$ LEN-TEXT$ T$= ;


: LEN-ROUND-TRIP ( ^VEC:vector<u8> -- ) {: v :}
   s" create temp table copy_len (n int8, t text)" RUN
   v LEN-ENCODE
   v LEN-REJECTS
   s" a field's length appended alone, its bytes answered in two pieces, reads back" T-LABEL
   0 LEN-STEP !
   CONN @ LEN-IN$ [: v LEN-PIECE ;] PG:WITH-COPY-IN
   LEN-STEP @ LEN-PIECES T=
   CONN @ PG:PARAMS
   CONN @ s" select n, t from copy_len" [: SEE-LEN ;] PG:QUERY ;


: COPY-CASES ( -- )
   [: CSV-CASES ;] WITH-BYTES
   FAILED-COPY-CASES
   OUT-FAILURE-CASES
   STAGED-COPY-CASES
   LOST-COPY-CASES
   HALT-CASES
   MISFIT-CASES
   BIG-CASES
   [: BIN-JSON ;] WITH-BYTES
   [: WHOLE-COPY ;] WITH-BYTES
   [: LEN-ROUND-TRIP ;] WITH-BYTES ;


: SESSION ( -- )
   CONNINFO$ OPEN CONN !
   SEED
   OUTLIVES-CASES
   ADA-CASES
   GRACE-CASES
   PAGE-CASES
   LONG-CASES
   REJECTION-CASES
   STATEMENT-CASES
   LOST-CASES
   LOSS-AFTER-REJECTION
   ROLLBACK-LOST
   ROLLBACK-KEEPS
   ENDED-LOSS
   NOTIFIED-LOSS
   NOTIFIED-NOW-LOSS
   ANSWERED-LOSS
   STALE-HANDLE
   TEXTLESS-FAILURES
   COMMIT-REJECTED
   SUCCESS-EMPTIES
   COPY-CASES
   DECLARATION-CASES
   TASK-CASES
   CONN @ PG:CLOSE ;


\ The COPY-EXCHANGE table is spec/CopyExchangeTable.tla whole, so the table
\ spec/CopyExchangeFollows.tla ties to the model spec/CopyExchange.tla is the
\ code's.
: TABLE-CASES ( -- )
   s" COPY-EXCHANGE is the table spec/CopyExchangeTable.tla holds" T-LABEL
   s" src/lib/pg-rows.f" s" COPY-EXCHANGE" s" CopyExchange"
   TEST-FSM:TABLE-IS-MODEL ;


: MAIN ( -- )
   SCRIPT-ARGC 1 <> if
      s" pg-rows-test: no conninfo argument; test/db/pg-cluster.f runs this file"
      EXIT-STATUS:USAGE die
   then
   TABLE-CASES
   s" a read before the declaration" T-LABEL
   [: PG:READ-RESET ;] PG:E-READERS TTHROWSQ
   s" a declaration of no readers" T-LABEL
   [: 0 PG:CONFIGURE-READERS ;] PG:E-CAPACITY TTHROWSQ
   READERS PG:CONFIGURE-READERS
   SESSION ;

T-RESET
MAIN
T-REPORT

;package
