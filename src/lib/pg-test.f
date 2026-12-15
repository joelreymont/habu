\ pg-test.f - package PG against a live PostgreSQL server.
\ test/db/pg-cluster.f runs this file in the run's database on the host's
\ server, with that database's conninfo as its one script argument; the suite
\ runs it through that harness (`bin/hb --load test/db/pg-cluster.f`). Loaded
\ without the argument, the file dies naming the harness; there is no skip.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/memory.f
require src/lib/fmt.f
require src/lib/process.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/net/tcp4.f
require src/lib/byte-buffer.f
require src/lib/be.f
require src/lib/ieee754.f
require src/lib/string.f
require src/lib/span.f
require src/lib/date.f
require src/lib/fs.f
require src/lib/test-fsm.f
require src/lib/fs-mutate.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/test/stderr.f
require src/lib/pg.f
require src/lib/pg-pool.f
require src/lib/pg-parameter.f
require src/lib/pg-rows.f
require src/lib/adt/result.f
require src/lib/time.f
require src/lib/pool.f

\ White-box: reopens PG; PG-TEST: words land in PG-TEST, the rest in PG.
package PG

\ The free stack's length, given the end of its pool's BOUNDS: claim until a
\ claim answers a fresh entry, at or past end, then give every claim back.
: FREE-ENTRIES ( n [ -- n ] [ n -- ] -- n ) {: end:n claim give :}
   claim execute {: entry:n :}
   entry end >= if entry give execute 0 exit then
   end claim give RECURSE 1+
   entry give execute ;

\ The entries of CONNS in use, read while no other task claims or gives back.
: PG-TEST:CONNS-IN-USE ( -- n )
   CONNS POOL:BOUNDS {: end:n start:n :}
   end [: CONNS [type] conn-entry POOL:CLAIM ;] [: CONNS swap POOL:RELEASE ;]
   FREE-ENTRIES {: free:n :}
   end start - free - ;

\ The entries of RESULTS in use, read while no other task claims or gives back.
: PG-TEST:RESULTS-IN-USE ( -- n )
   RESULTS POOL:BOUNDS {: end:n start:n :}
   end [: RESULTS [type] res-entry POOL:CLAIM ;] [: RESULTS swap POOL:RELEASE ;]
   FREE-ENTRIES {: free:n :}
   end start - free - ;

\ WITH-RESULT's wait and scope, for a statement SEND sent earlier.
: PG-TEST:WITH-SENT ( connection [ PG:result -- PG:result ] -- )
   {: handle:connection body :}
   handle CONN-SLOT {: slot:n :}
   slot slot OP-DEADLINE WAIT-QUERY body RESULT-SCOPE ;

\ AWAIT's step, which never waits: the attempt's or the pending operation's
\ progress, or `waiting` with the descriptor and event mask it needs.
: PG-TEST:POLL-ONCE ( connection -- progress )
   CONN-SLOT POLL-SLOT ;

\ WITH-SCRIPT's send without its wait, so the owner holds a pending script.
: PG-TEST:SEND-SCRIPT ( connection str -- ) {: handle:connection s:str :}
   handle OP-SLOT s SCRIPT-START ;

\ The reset a pool gives a connection a failure left mid-session.
: PG-TEST:RESET ( connection -- )   RESET-SESSION ;

\ The names the session's map let go whose Close has not yet read COMMAND_OK.
: PG-TEST:STALE-COUNT ( connection -- n )
   CONN-SLOT CONN-STALE @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;

\ CANCEL's interval between requests, which WAKE-CASES stretches.
: PG-TEST:CANCEL-REPEAT-MS ( -- ^n )   CANCEL-REPEAT-MS ;

;package

package PG-TEST

EXPORT PG:E-COLUMN
EXPORT PG:E-TYPE
EXPORT PG:E-CLEARED
EXPORT PG:E-CAPACITY
EXPORT PG:E-STATEMENT

TYPED-VARIABLE POLL-FD n

: READY? ( fd n -- bool ) {: socket:fd events:n :}
   events 32 lshift socket FD>N $FFFFFFFF and or POLL-FD !
   POLL-FD 1 0 poll {: count:n :}
   count 0 < if PG:E-EXEC throw then
   count 0 > ;

using PG

-77 constant BOOM
20 constant CONNECTIONS

CONNECTIONS TYPED-BUFFER HELD-CONNS PG:connection

0 constant TAG-OK
1 constant TAG-ROWS
2 constant TAG-FAILED


: CONNINFO$ ( -- str )
   0 SCRIPT-ARGV$ ;


\ The quotation's connection, made again after each 53300 as a pool's
\ borrow is: the server's room is every client's, so others' load delays a
\ case and never fails it.
: OPEN-WAITING ( [ -- PG:connect-result ] -- PG:connection )
   CONNECT-WAITING MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr E-CONNECT throw ENDOF
   ;MATCH ;


: OPEN ( -- PG:connection )
   [: CONNINFO$ s" " CONNECT ;] OPEN-WAITING ;


: OUTCOME-TAG ( PG:result -- PG:result n )
   OUTCOME MATCH PG:outcome
      ok OF TAG-OK ENDOF
      rows OF TAG-ROWS ENDOF
      failed OF 2drop TAG-FAILED ENDOF
   ;MATCH ;


: FAILED-SQLSTATE$ ( PG:result -- PG:result str )
   OUTCOME MATCH PG:outcome
      ok OF s" <ok>" ENDOF
      rows OF s" <rows>" ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: FAILED-MESSAGE$ ( PG:result -- PG:result str )
   OUTCOME MATCH PG:outcome
      ok OF s" " ENDOF
      rows OF s" " ENDOF
      failed OF nip ENDOF
   ;MATCH ;


: EXEC-TAG ( PG:connection str -- n )
   [: OUTCOME-TAG swap ;] WITH-RESULT ;


: EXEC-OK ( PG:connection str -- )
   EXEC-TAG TAG-OK T= ;


\ A connection to port 1 fails before any protocol runs, so the arm carries
\ libpq's own message and no connection is left behind.
: PORT-REJECTED$ ( -- str )
   s" host=127.0.0.1 port=1 dbname=none user=none" s" " CONNECT
   MATCH PG:connect-result
      connected OF PG:CLOSE s" " ENDOF
      rejected OF ENDOF
   ;MATCH ;


: ENDS-LF? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:DATA s STR:LEN 1- + c@ STR:LF = ;


: CLOSE-KEEP ( PG:connection -- PG:connection )
   dup PG:CLOSE ;


: AWAIT-REJECTED ( str -- )
   s" " CONNECT-START {: rejected :}
   rejected PG:AWAIT MATCH PG:progress
      rejected OF drop true ENDOF
      connected OF PG:CLOSE false ENDOF
      waiting OF 2drop false ENDOF
      completed OF CLEAR false ENDOF
   ;MATCH TTRUE
   rejected PG:LIVE? TFALSE
   rejected [: CLOSE-KEEP ;] catch {: stale code:n :}
   code E-HANDLE T= ;


: CONNECT-NUL ( -- )
   S\" host=127.0.0.1 port=1\x00 dbname=none" s" "
   CONNECT-START PG:CLOSE ;


: PASSWORD-NUL ( -- )
   s" host=127.0.0.1 port=1 dbname=none" S\" pw\x00x"
   CONNECT-START PG:CLOSE ;


: CONNECT-TEXT-CASES ( -- )
   CONNS-IN-USE {: before:n :}
   s" rejected connection text releases its claimed slot" T-LABEL
   CONNECTIONS 1+ 0 ?do [: CONNECT-NUL ;] E-FFI-NUL TTHROWSQ loop
   CONNS-IN-USE before T=
   s" a rejected password releases its claimed slot" T-LABEL
   CONNECTIONS 1+ 0 ?do [: PASSWORD-NUL ;] E-FFI-NUL TTHROWSQ loop
   CONNS-IN-USE before T=
   OPEN PG:CLOSE ;


: CONNECT-CASES ( -- )
   PORT-REJECTED$ {: p:str :}
   p STR:LEN 0 > TTRUE
   p ENDS-LF? TFALSE
   s" an attempt on a closed port is rejected by AWAIT" T-LABEL
   s" host=127.0.0.1 port=1 dbname=none user=none" AWAIT-REJECTED ;


\ The options a conninfo states come first, then the client check, which wins
\ over their own.
: OPTIONS-CASES ( -- )
   s" a conninfo's options are kept and the client check wins over theirs" T-LABEL
   SB-RESET CONNINFO$ SB-APPEND
   s"  options='-c work_mem=7MB -c client_connection_check_interval=5s'"
   SB-APPEND
   [: SB$ s" " CONNECT ;] OPEN-WAITING {: c :}
   c s" show work_mem" [: 0 >ROW 0 >COL TEXT$ s" 7MB" T$= ;] WITH-RESULT
   c s" show client_connection_check_interval"
   [: 0 >ROW 0 >COL TEXT$ s" 1s" T$= ;] WITH-RESULT
   c PG:CLOSE ;


\ The server rejects a missing database after the protocol starts, so the
\ text is the server's and grows with the name.
: MISSING-DB ( str -- PG:connect-result )
   {: name:str :}
   SB-RESET CONNINFO$ SB-APPEND s"  dbname=" SB-APPEND name SB-APPEND
   [: SB$ s" " CONNECT ;] CONNECT-WAITING ;

: REJECTED$ ( PG:connect-result -- str )
   MATCH PG:connect-result
      connected OF PG:CLOSE E-CONNECT throw ENDOF
      rejected OF ENDOF
   ;MATCH ;


variable LONG-REJECTED-U
TASK:MIN-STACK TASK:TASK LONG-REJECTED-WORKER

: LONG-REJECTED ( -- )
   s" pgtest_rejected_with_a_much_longer_missing_database_name_xyz" MISSING-DB
   REJECTED$ STR:LEN LONG-REJECTED-U !
   0 TASK:RETURN ;


\ The second rejection claims the slot the first freed, the lowest free one, as
\ no other slot frees between them.
: REJECTION-TEXT-CASES ( -- )
   s" a rejection's text survives a longer rejection in another task" T-LABEL
   s" pgtest_rejected" MISSING-DB REJECTED$ {: r:str :}
   r STR:LEN 0 > TTRUE
   r ENDS-LF? TFALSE
   r STR:LEN MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES {: copy:^ cu :}
   r STR:DATA copy r STR:LEN BYTE-COPY
   0 LONG-REJECTED-U !
   ['] LONG-REJECTED LONG-REJECTED-WORKER TASK:ACTIVATE
   LONG-REJECTED-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   LONG-REJECTED-U @ r STR:LEN > TTRUE
   r copy r STR:LEN >str T$=
   copy cu MEM:RELEASE-BYTES ;


\ An invalid integer port makes libpq reject the attempt in
\ PQconnectStartParams, before any AWAIT or socket operation.
: BAD-PORT-CONNINFO$ ( -- str )
   s" hostaddr=127.0.0.1 port=not-a-port dbname=none user=none" ;


: EARLY-REJECTION-CASES ( -- )
   s" a connection libpq rejects at once answers its text" T-LABEL
   BAD-PORT-CONNINFO$ s" " CONNECT REJECTED$ STR:LEN 0 > TTRUE
   s" an attempt libpq rejects at once is rejected by AWAIT" T-LABEL
   BAD-PORT-CONNINFO$ AWAIT-REJECTED ;


: MALFORMED-CASES ( -- )
   s" a conninfo libpq cannot parse throws E-CONNECT" T-LABEL
   [: s" postgresql://u:SECRETPW%zz@127.0.0.1:1/db" s" " CONNECT-START
      PG:CLOSE ;]
   E-CONNECT TTHROWSQ ;


: CAPACITY-CASES ( -- )
   s" a closed connection's handle stays stale when its slot opens again" T-LABEL
   CONNECTIONS 0 ?do OPEN i HELD-CONNS ! loop
   0 HELD-CONNS @ {: stale :}
   stale PG:CLOSE
   stale PG:LIVE? TFALSE
   OPEN 0 HELD-CONNS !
   stale PG:LIVE? TFALSE
   0 HELD-CONNS @ PG:LIVE? TTRUE
   CONNECTIONS 0 ?do
      i HELD-CONNS @ {: c :}
      c s" select 42" [: 0 >ROW 0 >COL INT 42 T= ;] WITH-RESULT
      c PG:CLOSE
   loop ;


\ An attempt libpq rejects at once keeps its entry until closed, so the attempts
\ grow CONNS past its first chunk with no server connection.
120 constant ATTEMPTS-HELD
ATTEMPTS-HELD TYPED-BUFFER HELD-ATTEMPTS PG:connection

: GROWTH-CASES ( -- )
   s" a connection opens past a chunk of records, earlier handles intact" T-LABEL
   ATTEMPTS-HELD 0 ?do
      BAD-PORT-CONNINFO$ s" " CONNECT-START i HELD-ATTEMPTS !
   loop
   OPEN {: c :}
   c s" select 42" [: 0 >ROW 0 >COL INT 42 T= ;] WITH-RESULT
   0 HELD-ATTEMPTS @ PG:LIVE? TTRUE
   c PG:CLOSE
   ATTEMPTS-HELD 0 ?do i HELD-ATTEMPTS @ PG:CLOSE loop ;


\ A cleanup that takes no arguments reaches its connection through an identity
\ held in a cell. Nothing else is open here, so the next OPEN reuses the
\ closed connection's slot under a new generation.
TYPED-VARIABLE HELD-ID n

: HELD-EXEC ( -- )
   HELD-ID @ PG:OF-ID s" select 1" [: ;] WITH-RESULT ;


: IDENTITY-CASES ( -- )
   s" a held identity names its connection until the slot is reused" T-LABEL
   OPEN {: c :}
   c PG:ID HELD-ID !
   HELD-ID @ PG:OF-ID {: held :}
   held s" select 1" EXEC-TAG TAG-ROWS T=
   held IDLE? TTRUE
   c PG:CLOSE
   HELD-ID @ PG:OF-ID PG:LIVE? TFALSE
   ['] HELD-EXEC E-HANDLE TTHROWSQ
   OPEN {: fresh :}
   HELD-ID @ PG:OF-ID PG:LIVE? TFALSE
   fresh PG:LIVE? TTRUE
   fresh s" select 1" EXEC-TAG TAG-ROWS T=
   fresh PG:CLOSE
   s" a connection's server process id is the one it reads" T-LABEL
   OPEN {: c :}
   c PG:BACKEND-PID
   c s" select pg_backend_pid()" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT T=
   c PG:CLOSE ;


\ pg_prepared_statements lists a session's named statements, never the unnamed
\ one WITH-RESULT sends.
: PREPARED-COUNT ( PG:connection -- n )
   s" select count(*) from pg_prepared_statements"
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;


\ PROGRESS-CASES's one task advances both connections, so no progress call
\ there may wait: a waiting call would keep that task from releasing the lock.
: AWAIT-READY ( fd n -- ) [: 2dup READY? ;] TEST-WAIT:POLL 2drop ;

: POLL-RESULT ( PG:connection -- PG:connect-result ) {: c :}
   begin
      c POLL-ONCE MATCH PG:progress
         waiting OF AWAIT-READY ENDOF
         connected OF PG-CONNECT--RESULT:CONNECTED exit ENDOF
         rejected OF PG-CONNECT--RESULT:REJECTED exit ENDOF
         completed OF CLEAR E-CONNECT throw ENDOF
      ;MATCH
      TASK:PAUSE
   again ;

: POLL-CONNECTED ( PG:connection -- PG:connection )
   POLL-RESULT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF drop E-CONNECT throw ENDOF
   ;MATCH ;

: OPEN-POLL ( -- PG:connection )
   [: CONNINFO$ s" " CONNECT-START POLL-RESULT ;] OPEN-WAITING ;

: RESULT-POLL ( PG:connection -- PG:result ) {: c :}
   begin
      c POLL-ONCE MATCH PG:progress
         waiting OF AWAIT-READY ENDOF
         completed OF exit ENDOF
         connected OF drop E-EXEC throw ENDOF
         rejected OF drop E-EXEC throw ENDOF
      ;MATCH
      TASK:PAUSE
   again ;

: POLL-EXEC ( PG:connection str -- PG:result ) {: c s:str :}
   c s SEND c RESULT-POLL ;

: SEND-SELECT ( PG:connection -- PG:connection )
   dup s" select 1" SEND ;

: PROGRESS-CASES ( -- )
   s" one task releases a lock another query is waiting for" T-LABEL
   OPEN-POLL {: holder :}
   OPEN-POLL {: waiter :}
   holder s" select pg_advisory_lock(987654)" POLL-EXEC CLEAR
   waiter s" select pg_advisory_lock(987654)" SEND
   waiter POLL-ONCE MATCH PG:progress
      waiting OF 2drop true ENDOF
      completed OF CLEAR false ENDOF
      connected OF drop false ENDOF
      rejected OF drop false ENDOF
   ;MATCH TTRUE
   waiter [: SEND-SELECT ;] catch {: held code:n :}
   code E-STATEMENT T=
   holder s" select pg_advisory_unlock(987654)::int" POLL-EXEC
   0 >ROW 0 >COL INT 1 T= CLEAR
   waiter RESULT-POLL OUTCOME-TAG TAG-ROWS T= CLEAR
   s" a close with a query in flight gives back its result" T-LABEL
   RESULTS-IN-USE {: before:n :}
   holder s" select pg_advisory_lock(987654)" SEND
   holder PG:CLOSE
   RESULTS-IN-USE before T=
   waiter s" select pg_advisory_unlock(987654)::int" POLL-EXEC CLEAR
   waiter PG:CLOSE ;

\ More live results than RESULTS' first two chunks hold.
300 constant RESULTS-HELD

: HOLD-RESULTS ( PG:connection n -- PG:connection ) {: c k:n :}
   k 0= if c exit then
   c s" select 7" POLL-EXEC c k 1- RECURSE swap
   0 >ROW 0 >COL INT 7 T= CLEAR ;

\ What a pipeline's body was handed, in order: each result's origin, its
\ statement's digit or S for the Sync, then o, r or f for its outcome. A
\ peer's frontend messages are recorded here by type as well.
16 constant SEEN-CAP
create SEEN-BUF SEEN-CAP allot
variable SEEN-U

: SEEN-RESET ( -- )   0 SEEN-U ! ;

: SEEN-C+ ( n -- ) {: ch:n :}
   SEEN-U @ 1 + SEEN-CAP > if E-CAPACITY throw then
   ch >U8 SEEN-BUF BYTE-VIEW SEEN-U @ + c!
   SEEN-U @ 1 + SEEN-U ! ;

: SEEN$ ( -- str )   SEEN-BUF BYTE-VIEW SEEN-U @ >str ;

: TAG-CHAR ( n -- n ) {: tag:n :}
   tag TAG-OK = if $6F exit then
   tag TAG-ROWS = if $72 exit then
   $66 ;

: SEEN ( PG:origin PG:result -- PG:result )
   swap MATCH PG:origin
      statement OF $30 + SEEN-C+ ENDOF
      sync OF $53 SEEN-C+ ENDOF
   ;MATCH
   OUTCOME-TAG TAG-CHAR SEEN-C+ ;

: STATEMENTS ( -- ^VEC:vector<PG:statement> )
   HEAP:ALLOCATOR 0 [type] PG:statement VEC:NEW ;

: NO-PARAMETERS ( -- ^VEC:vector<PG:parameter> )
   HEAP:ALLOCATOR 0 [type] PG:parameter VEC:NEW ;

: SQL+ ( ^VEC:vector<PG:statement> str -- ) {: v s:str :}
   s NO-PARAMETERS PG-STATEMENT:MAKE v VEC:PUSH ! ;

\ A statement with the one parameter $1.
: SQL1+ ( ^VEC:vector<PG:statement> str u32 option<str> -- )
   {: v s:str oid:u32 value:option<str> :}
   NO-PARAMETERS {: params :}
   oid value PG-PARAMETER:MAKE params VEC:PUSH !
   s params PG-STATEMENT:MAKE v VEC:PUSH ! ;

\ A parameter's value: NULL, or text.
: NULL-VALUE ( -- option<str> )   OPTION:NONE ;
: TEXT-VALUE ( str -- option<str> )   OPTION:SOME ;

: FREE-STATEMENTS ( ^VEC:vector<PG:statement> -- ) {: v :}
   v VEC:COUNT 0 ?do v i VEC:AT @ PG-STATEMENT:UNMAKE nip VEC:DELETE loop
   v VEC:DELETE ;

: THREE-SELECTS ( -- ^VEC:vector<PG:statement> )
   STATEMENTS {: v :}
   v s" select 1" SQL+
   v s" select 2" SQL+
   v s" select 3" SQL+
   v ;

: PIPE-RUN ( PG:connection ^VEC:vector<PG:statement> -- )
   SEEN-RESET [: SEEN ;] WITH-PIPELINE ;

: RESULT-CAPACITY-CASES ( -- )
   s" results held across several of RESULTS' chunks stay readable" T-LABEL
   RESULTS-IN-USE {: before:n :}
   OPEN-POLL RESULTS-HELD HOLD-RESULTS
   s" held results are all given back" T-LABEL
   RESULTS-IN-USE before T=
   PG:CLOSE ;


: DDL-CASES ( PG:connection -- PG:connection ) {: c :}
   c s" set client_min_messages = warning" EXEC-OK
   c s" drop table if exists pqt" EXEC-OK
   c s" create table pqt (id int primary key, label text, note text)" EXEC-OK
   c ;


: INSERT-ROW ( PG:connection n str -- ) {: c id:n ls:str :}
   c PARAMS
   c id INT+
   c ls TEXT+
   c NULL+
   c s" insert into pqt (id, label, note) values ($1, $2, $3)"
   [: OUTCOME-TAG TAG-OK T= AFFECTED COUNT>N 1 T= ;] WITH-RESULT ;


: SELECTED ( PG:result -- PG:result )
   OUTCOME-TAG TAG-ROWS T=
   ROWS COUNT>N 1 T=
   COLS COUNT>N 3 T=
   0 >ROW 0 >COL INT 1 T=
   0 >ROW 1 >COL TEXT$ s" one" T$=
   0 >ROW 1 >COL NULL? TFALSE
   0 >ROW 2 >COL NULL? TTRUE ;


: SELECT-CASES ( PG:connection -- PG:connection ) {: c :}
   c PARAMS
   c 1 INT+
   c s" select id, label, note from pqt where id = $1" [: SELECTED ;] WITH-RESULT
   c ;


: PARAM-CASES ( PG:connection -- PG:connection ) {: c :}
   c 1 s" one" INSERT-ROW
   c 2 s" two" INSERT-ROW
   c SELECT-CASES ;


: NUL-LEADING ( PG:connection -- PG:connection )
   dup S\" \x00A" TEXT+ ;

: NUL-EMBEDDED ( PG:connection -- PG:connection )
   dup S\" A\x00B" TEXT+ ;

: NUL-TRAILING ( PG:connection -- PG:connection )
   dup S\" A\x00" TEXT+ ;

: TEXT-BOUNDARY-CASES ( PG:connection -- PG:connection )
   {: c :}
   s" text parameters reject NUL without losing staged parameters" T-LABEL
   c PARAMS
   c s" kept" TEXT+
   c [: NUL-LEADING ;] catch {: stale-lead lead-code:n :}
   lead-code E-FFI-NUL T=
   c [: NUL-EMBEDDED ;] catch {: stale-mid mid-code:n :}
   mid-code E-FFI-NUL T=
   c [: NUL-TRAILING ;] catch {: stale-tail tail-code:n :}
   tail-code E-FFI-NUL T=
   c s" select $1::text" [: 0 >ROW 0 >COL TEXT$ s" kept" T$= ;] WITH-RESULT
   s" empty and UTF-8 text parameters round trip exactly" T-LABEL
   c PARAMS
   c s" " TEXT+
   c S\" \xc3\xa9A" TEXT+
   c s" select $1::text, $2::text"
   [: 0 >ROW 0 >COL TEXT$ s" " T$= 0 >ROW 1 >COL TEXT$ S\" \xc3\xa9A" T$= ;] WITH-RESULT
   c ;


3 BUFFER: HEX-BYTES
5 BUFFER: FIVE-BYTES
36 BUFFER: REAL-PAIR
700 constant FLOAT4-OID                   \ real, from pg_type.dat

: HEX-BYTES! ( -- )
   0 HEX-BYTES c!  $FF HEX-BYTES 1 + c!  $10 HEX-BYTES 2 + c! ;


\ PostgreSQL's array binary form of {1.5,-2}: ndim, has-null, element type,
\ length, lower bound, then each element's length and IEEE-754 binary32 bits.
: REAL-PAIR! ( -- )
   1 REAL-PAIR BE:U32!
   0 REAL-PAIR 4 + BE:U32!
   FLOAT4-OID REAL-PAIR 8 + BE:U32!
   2 REAL-PAIR 12 + BE:U32!
   1 REAL-PAIR 16 + BE:U32!
   4 REAL-PAIR 20 + BE:U32!
   $3FC00000 REAL-PAIR 24 + BE:U32!
   4 REAL-PAIR 28 + BE:U32!
   $C0000000 REAL-PAIR 32 + BE:U32! ;


: HEX-ANSWER ( PG:result -- PG:result )
   0 >ROW 0 >COL TEXT$ s" 00ff10" T$= ;


\ One past a C int's largest length; reading it would run past HEX-BYTES.
: HUGE-BINARY ( PG:connection -- PG:connection )
   dup HEX-BYTES $80000000 >str BINARY+ ;


: BINARY-CASES ( PG:connection -- PG:connection )
   {: c :}
   HEX-BYTES! REAL-PAIR!
   s" a binary parameter's bytes arrive exactly" T-LABEL
   c PARAMS
   c HEX-BYTES 3 >str BINARY+
   c s" select encode($1::bytea, 'hex')" [: HEX-ANSWER ;] WITH-RESULT
   s" a binary real[] arrives in PostgreSQL's array binary form" T-LABEL
   c PARAMS
   c REAL-PAIR 36 >str BINARY+
   c s" select array_to_string($1::real[], ',')"
   [: 0 >ROW 0 >COL TEXT$ s" 1.5,-2" T$= ;] WITH-RESULT
   s" text and binary parameters share one statement" T-LABEL
   c PARAMS
   c s" ab" TEXT+
   c FIVE-BYTES 5 >str BINARY+
   c s" select $1::text || ':' || length($2::bytea)"
   [: 0 >ROW 0 >COL TEXT$ s" ab:5" T$= ;] WITH-RESULT
   s" a typed parameter needs no cast or use" T-LABEL
   c PARAMS
   c s" unused" 25 TYPED+
   c s\" {\"a\":1}" 3802 TYPED+
   c 1 INT+
   c s" select ($2->>'a')::int + $3"
   [: 0 >ROW 0 >COL TEXT$ s" 2" T$= ;] WITH-RESULT
   s" typed and binary parameters share one statement" T-LABEL
   c PARAMS
   c s" unused" 25 TYPED+
   c FIVE-BYTES 5 >str BINARY+
   c s\" {\"a\":1}" 3802 TYPED+
   c 1 INT+
   c s" select (($3->>'a')::int + $4 + length($2::bytea))::text"
   [: 0 >ROW 0 >COL TEXT$ s" 7" T$= ;] WITH-RESULT
   s" an empty binary parameter is zero bytes, not NULL" T-LABEL
   c PARAMS
   c HEX-BYTES 0 >str BINARY+
   c s" select length($1::bytea)"
   [: 0 >ROW 0 >COL TEXT$ s" 0" T$= ;] WITH-RESULT
   s" BINARY+ rejects a length past a C int and keeps what is staged" T-LABEL
   c PARAMS
   c s" kept" TEXT+
   c [: HUGE-BINARY ;] catch {: stale-huge huge-code:n :}
   huge-code E-CAPACITY T=
   c s" select $1::text" [: 0 >ROW 0 >COL TEXT$ s" kept" T$= ;] WITH-RESULT
   c ;


: BITS-ANSWER ( str PG:result -- PG:result )
   swap {: want:str :}
   0 PG:>ROW 0 PG:>COL PG:TEXT$ want T$= ;


\ want is the float's bits in hex. float8send takes only a float8, so its
\ untyped $1 is read in a float8 context.
: F64-CASE ( PG:connection r str -- PG:connection )
   {: c value:r want:str :}
   c PG:PARAMS
   c value PG:F64+
   want c s" select encode(float8send($1::float8), 'hex')" [: BITS-ANSWER ;] PG:WITH-RESULT
   c PG:PARAMS
   c value PG:F64+
   want c s" select encode(float8send($1), 'hex')" [: BITS-ANSWER ;] PG:WITH-RESULT
   c ;


: F64-CASES ( PG:connection -- PG:connection )
   s" F64+ binds 1e-400's nearest double, +0.0, by its bits" T-LABEL
   0 IEEE754:BITS>F64 s" 0000000000000000" F64-CASE
   s" F64+ binds the smallest subnormal by its bits" T-LABEL
   1 IEEE754:BITS>F64 s" 0000000000000001" F64-CASE
   s" F64+ binds 1.5 by its bits" T-LABEL
   1.5 s" 3ff8000000000000" F64-CASE
   s" F64+ binds -0.0 by its bits" T-LABEL
   -0.0 s" 8000000000000000" F64-CASE
   s" F64+ binds a quiet NaN by its bits" T-LABEL
   $7FF8000000000000 IEEE754:BITS>F64 s" 7ff8000000000000" F64-CASE
   s" F64+ binds +inf by its bits" T-LABEL
   $7FF0000000000000 IEEE754:BITS>F64 s" 7ff0000000000000" F64-CASE
   s" F64+ binds -inf by its bits" T-LABEL
   $FFF0000000000000 IEEE754:BITS>F64 s" fff0000000000000" F64-CASE ;


256 BUFFER: EVERY-BYTE

: EVERY-BYTE! ( -- )
   256 0 ?do i >U8 EVERY-BYTE i + c! loop ;


\ The bytea 00 01 .. ff, built by the server; a text; and the int4 whose
\ binary form is the bytes "1234", which a text parse would read as digits.
: EVERY-BYTE-SQL$ ( -- str )
   s" select decode(string_agg(lpad(to_hex(g), 2, '0'), '' order by g), 'hex'), 'kept'::text, 825373492 from generate_series(0, 255) g" ;


: BINARY-ANSWER ( PG:result -- PG:result )
   0 >ROW 0 >COL TEXT$ EVERY-BYTE 256 >str T$=
   0 >ROW 1 >COL TEXT$ s" kept" T$=
   0 >ROW 2 >COL INT drop ;


: READ-BINARY ( PG:connection -- PG:connection )
   dup BINARY-RESULT
   dup EVERY-BYTE-SQL$ [: BINARY-ANSWER ;] WITH-RESULT ;


: BINARY-RESULT-CASES ( PG:connection -- PG:connection )
   {: c :}
   EVERY-BYTE!
   s" a binary result gives a bytea's and a text's bytes; INT of it is E-TYPE" T-LABEL
   c PARAMS
   c [: READ-BINARY ;] catch {: stale-bin bin-code:n :}
   bin-code E-TYPE T=
   s" the query after a binary result is text again" T-LABEL
   c s" select 1234" [: 0 >ROW 0 >COL INT 1234 T= ;] WITH-RESULT
   s" PARAMS after a call rejected before its send leaves no binary form staged" T-LABEL
   c BINARY-RESULT
   c [: dup S\" select 1\x00" [: ;] WITH-RESULT ;] catch
   {: stale-unsent unsent-code:n :}
   unsent-code E-FFI-NUL T=
   c PARAMS
   c s" select 1234" [: 0 >ROW 0 >COL INT 1234 T= ;] WITH-RESULT
   c ;


\ Checked against the message the server builds: six KiB of two-byte characters,
\ then a longer message the connection's copy must grow past the first to hold.
: RAISED-SAME ( PG:connection str str -- PG:connection )
   {: c same:str ms:str :}
   c PARAMS
   c ms TEXT+
   c same
   [: OUTCOME-TAG TAG-ROWS T= 0 >ROW 0 >COL TEXT$ s" t" T$= ;] WITH-RESULT
   c ;


: RAISED-BODY ( PG:connection str PG:result -- PG:connection PG:result )
   FAILED-SQLSTATE$ s" P0001" T$=
   FAILED-MESSAGE$ swap >r
   RAISED-SAME r> ;


: RAISED-WHOLE ( PG:connection str str -- PG:connection )
   {: c raise:str same:str :}
   c PARAMS
   c same c raise [: RAISED-BODY ;] WITH-RESULT ;


: LONG-MESSAGE-CASES ( PG:connection -- PG:connection )
   s" a server message past one KiB arrives whole and goes back as text" T-LABEL
   s" do $$ begin raise exception '%', 'x' || repeat(chr(233), 3000); end $$"
   s" select $1::text = ('x' || repeat(chr(233), 3000))"
   RAISED-WHOLE
   s" a longer message after it grows the copy and arrives whole" T-LABEL
   s" do $$ begin raise exception '%', repeat('yz', 50000); end $$"
   s" select $1::text = repeat('yz', 50000)"
   RAISED-WHOLE ;


\ A failed span is the result's own bytes, so a failing statement inside the
\ body on the same connection leaves it as it was. The two messages have one
\ length, so a copy the connection shared would show the inner bytes.
: INNER-FAILS ( PG:connection -- PG:connection )
   dup s" do $$ begin raise exception 'inner message'; end $$"
   [: FAILED-MESSAGE$ s" inner message" T$= ;] WITH-RESULT ;


: NESTED-SPAN-BODY ( PG:connection PG:result -- PG:connection PG:result )
   FAILED-MESSAGE$ swap >r
   swap INNER-FAILS swap
   s" outer message" T$=
   r> ;


: NESTED-SPAN-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a failed span survives a nested failing statement on its connection" T-LABEL
   c c s" do $$ begin raise exception 'outer message'; end $$"
   [: NESTED-SPAN-BODY ;] WITH-RESULT ;


\ A deferred constraint fails the COMMIT, not the insert, with a message longer
\ than any the copy has held (this runs before LONG-MESSAGE-CASES). The
\ transaction verb's rejection is E-EXEC, not an OUTCOME, so a `failed` span held
\ from before stays mapped and unchanged.
: DEFERRED-INSERT ( PG:connection -- PG:connection )
   dup s" insert into held_t values (1)" EXEC-OK ;


: DEFERRED-RUN ( PG:connection -- PG:connection )
   dup [: DEFERRED-INSERT ;] WITH-TRANSACTION ;


: DEFERRED-FAILS ( PG:connection -- PG:connection ) {: c :}
   c [: DEFERRED-RUN ;] catch {: stale code:n :}
   code E-EXEC T=
   c ;


: HELD-SPAN-BODY ( PG:connection PG:result -- PG:connection PG:result )
   FAILED-MESSAGE$ swap >r
   swap DEFERRED-FAILS swap
   s" short" T$=
   r> ;


: REPORT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a failed span is the server's primary message" T-LABEL
   c s" create function report_f() returns int language plpgsql as $$ begin raise exception 'm' using detail = 'd', hint = 'h'; end $$" EXEC-OK
   c s" select report_f()"
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" P0001" T$=
      FAILED-MESSAGE$ s" m" T$= ;] WITH-RESULT
   s" a failure raised with a DETAIL answers its text" T-LABEL
   c s" select report_f()"
   [: OUTCOME-TAG TAG-FAILED T= DETAIL$ s" d" T$= ;] WITH-RESULT
   s" a failure raised without a DETAIL has an empty one" T-LABEL
   c s" do $$ begin raise exception 'm'; end $$"
   [: OUTCOME-TAG TAG-FAILED T= DETAIL$ s" " T$= CONSTRAINT$ s" " T$= ;] WITH-RESULT
   s" a failure raised with a CONSTRAINT answers its text whole" T-LABEL
   c s\" do $$ begin raise exception 'm' using constraint = 'a rule''s sentence, longer than the sixty-three bytes of a name'; end $$"
   [: OUTCOME-TAG TAG-FAILED T=
      CONSTRAINT$ s" a rule's sentence, longer than the sixty-three bytes of a name" T$= ;] WITH-RESULT
   s" a declared constraint's failure answers its name" T-LABEL
   c s" create temp table report_t (x int constraint report_x_positive check (x > 0))" EXEC-OK
   c s" insert into report_t values (0)"
   [: OUTCOME-TAG TAG-FAILED T= CONSTRAINT$ s" report_x_positive" T$= ;] WITH-RESULT
   s" a comment-only statement is ok" T-LABEL
   c s" -- only a comment" [: OUTCOME-TAG TAG-OK T= ;] WITH-RESULT
   c ;


: CONTEXT-HOLDS ( PG:result -- PG:result )
   OUTCOME-TAG TAG-FAILED T=
   FAILED-SQLSTATE$ s" 21000" T$=
   CONTEXT$ s" PL/pgSQL function" STR:CONTAINS? TTRUE
   CONTEXT$ s" report_ctx_f" STR:CONTAINS? TTRUE ;


: CONTEXT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a function's failure names the function in its CONTEXT" T-LABEL
   c s" create function report_ctx_f() returns int language plpgsql as $$ declare n int; begin n := (select x from (values (1), (2)) v(x)); return n; end $$" EXEC-OK
   c s" select report_ctx_f()" [: CONTEXT-HOLDS ;] WITH-RESULT
   s" a plain statement's failure has an empty CONTEXT" T-LABEL
   c s" select (select x from (values (1), (2)) v(x))"
   [: OUTCOME-TAG TAG-FAILED T= CONTEXT$ s" " T$= ;] WITH-RESULT
   c ;


: HELD-SPAN-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a failed COMMIT leaves a held failed span as it was" T-LABEL
   c s" create table held_t (x int)" EXEC-OK
   c s" create function held_f() returns trigger language plpgsql as $$ begin raise exception '%', repeat('z', 100000); end $$" EXEC-OK
   c s" create constraint trigger held_tg after insert on held_t deferrable initially deferred for each row execute function held_f()" EXEC-OK
   c c s" do $$ begin raise exception 'short'; end $$" [: HELD-SPAN-BODY ;] WITH-RESULT ;


: SCALAR ( PG:connection str -- n )
   [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;


: BACKEND-COUNT ( PG:connection n str -- n )
   {: c pid:n sql:str :}
   c PARAMS c pid INT+
   c sql [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;

: LOCKED? ( PG:connection n -- bool )
   s" select count(*) from pg_stat_activity where pid=$1 and wait_event_type='Lock'"
   BACKEND-COUNT 1 = ;

: HELD-FAIL ( str -- )
   T-NEXT T-FAIL
   s" assert: the held statement returned before its backend waited: " type
   type cr ;

\ The held statement returned while its case waited on its backend: the case
\ fails with the server's text.
: HELD-RETURNED ( PG:result -- )
   OUTCOME-TAG TAG-FAILED = if FAILED-MESSAGE$ else s" it succeeded" then
   HELD-FAIL CLEAR ;

\ Waits until q answers that the backend of held, which this task owns, waits as
\ its case needs; held's statement returning first ends the case with E-EXEC.
: AWAIT-HELD ( PG:connection [ -- bool ] -- ) {: held q :}
   [: held POLL-ONCE MATCH PG:progress
         waiting OF 2drop q execute ENDOF
         completed OF HELD-RETURNED E-EXEC throw ENDOF
         connected OF drop E-EXEC throw ENDOF
         rejected OF drop E-EXEC throw ENDOF
      ;MATCH ;] TEST-WAIT:POLL ;

: AWAIT-HELD-LOCK ( PG:connection PG:connection n -- ) {: held c pid:n :}
   held [: c pid LOCKED? ;] AWAIT-HELD ;

\ A task waiting on the backend of a statement another task owns cannot read
\ that connection, so the owner hands it the statement's end. HELD-END is
\ PENDING, which a case stores before its owner sends, until the waiter sees
\ its condition (PASSED) or the owner sees the statement return (SUCCEEDED, or
\ FAILED with the server's text, which END-TEXT holds before the store);
\ whichever comes first stays.
0 constant HELD-PENDING
1 constant HELD-PASSED
2 constant HELD-SUCCEEDED
3 constant HELD-FAILED
variable HELD-END
$400 constant END-TEXT-CAP
END-TEXT-CAP BUFFER: END-TEXT
variable END-TEXT-U

: HELD-RESET ( -- )   HELD-PENDING HELD-END atomic! ;

: END-TEXT! ( str -- ) {: s:str :}
   s STR:LEN END-TEXT-CAP min {: n:n :}
   s STR:DATA END-TEXT n BYTE-COPY
   n END-TEXT-U ! ;

: END-TEXT$ ( -- str )   END-TEXT END-TEXT-U @ >str ;

\ The owner's statement returned: its end goes to a waiter not yet passed.
: HAND-HELD ( PG:result -- PG:result )
   HELD-END atomic@ HELD-PENDING <> if exit then
   OUTCOME-TAG TAG-FAILED = if
      FAILED-MESSAGE$ END-TEXT! HELD-FAILED
   else HELD-SUCCEEDED then
   HELD-PENDING swap HELD-END atomic-cas drop ;

: HELD-TAKE ( PG:result -- )   HAND-HELD CLEAR ;

\ The owner's look at its held statement, which take gets once it returned.
: HELD-ENDED? ( PG:connection [ PG:result -- ] -- bool ) {: c take :}
   c POLL-ONCE MATCH PG:progress
      waiting OF 2drop false ENDOF
      completed OF take execute true ENDOF
      connected OF drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;

\ The waiter's condition holds: HELD-END as the waiter's claim leaves it.
: PASS-HELD ( -- n )
   HELD-PENDING HELD-PASSED HELD-END atomic-cas
   dup HELD-PENDING = if drop HELD-PASSED then ;

: HANDED? ( n -- bool ) {: end:n :}
   end HELD-PENDING = if false exit then
   end HELD-PASSED = if true exit then
   end HELD-FAILED = if END-TEXT$ else s" it succeeded" then
   HELD-FAIL E-EXEC throw ;

\ Waits until q answers that the backend of a statement another task owns
\ waits as its case needs; the owner handing the statement's end first ends
\ the case with E-EXEC.
: AWAIT-HANDED ( [ -- bool ] -- ) {: q :}
   [: q execute if PASS-HELD else HELD-END atomic@ then HANDED? ;]
   TEST-WAIT:POLL ;

: AWAIT-LOCK ( PG:connection n -- )
   {: c pid:n :}
   [: c pid LOCKED? ;] AWAIT-HANDED ;

: GONE? ( PG:connection n -- bool )
   s" select count(*) from pg_stat_activity where pid=$1" BACKEND-COUNT 0= ;

: AWAIT-GONE ( PG:connection n -- )
   {: c pid:n :}
   [: c pid GONE? ;] TEST-WAIT:POLL ;

: BACKEND ( PG:connection -- n )
   s" select pg_backend_pid()" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;


: ELAPSED-MS ( n -- n )
   mono-ns swap - TIME:NS-PER-MS / ;


\ The backend checks for its client every second while its statement runs, so
\ one whose client closed is gone within this; one that never checks runs on.
3000 constant CHECKED-MS

\ True once backend pid is gone, false when it is still there after ms.
: GONE-WITHIN? ( PG:connection n n -- bool ) {: c pid:n ms:n :}
   mono-ns {: started:n :}
   [: c pid GONE? started ELAPSED-MS ms >= or ;] TEST-WAIT:POLL
   c pid GONE? ;

\ A connection a failed case left open, closed so the run goes on.
: CLOSE-LEFT ( PG:connection -- ) {: c :}
   c PG:LIVE? if c PG:CLOSE then ;


200 constant BOUND-MS
\ A bound no run of this file reaches, so work inside it completes however
\ loaded the machine.
60000 constant ROOMY-MS

\ Runs with pqtdeadline locked by another connection, so the insert waits on
\ the lock until a deadline ends the wait.
: LOCKED-INSERT ( PG:connection -- PG:connection )
   dup s" insert into pqtdeadline values (1)" [: ;] WITH-RESULT ;

\ The bound is set after BEGIN, so only the insert in the body can expire.
: TX-EXPIRY ( PG:connection -- PG:connection )
   dup [: dup BOUND-MS >MS DEADLINE! LOCKED-INSERT ;] WITH-TRANSACTION ;

\ Two rows of 200 kB, each 150 ms apart: every wait for the next bytes is
\ shorter than BOUND-MS, the whole statement longer.
: SPLIT-WAITS ( PG:connection -- PG:connection )
   dup s" select repeat($$x$$, 200000), pg_sleep(0.15) from generate_series(1,2)"
   [: ;] WITH-RESULT ;

\ The lock holds the insert, so only the deadline ends the wait; one that
\ never fired would hang the case.
: EXPIRY ( PG:connection -- PG:connection ) {: c :}
   mono-ns {: started:n :}
   c [: LOCKED-INSERT ;] catch {: stale code:n :}
   started ELAPSED-MS {: took:n :}
   code E-DEADLINE T=
   took BOUND-MS >= TTRUE
   c PG:LIVE? TFALSE
   c ;

: ENDLESS-RESULT ( PG:connection -- PG:connection )
   dup s" select pg_sleep('infinity')" [: ;] WITH-RESULT ;

\ The reply cannot be there at the one poll a passed bound makes, so the
\ operation expires; a wait for the reply would never end. The expiry's close
\ comes before the backend may have read the statement, and the backend still
\ ends.
: PASSED-EXPIRY ( PG:connection n -- ) {: w bound:n :}
   OPEN {: c :}
   c BACKEND {: pid:n :}
   c bound >MS DEADLINE!
   c DEADLINE@ MS>N bound T=
   c [: ENDLESS-RESULT ;] catch {: stale code:n :}
   code E-DEADLINE T=
   c PG:LIVE? TFALSE
   w pid CHECKED-MS GONE-WITHIN? TTRUE
   c CLOSE-LEFT ;

\ Each connection meant to expire gets BOUND-MS right before the operation
\ meant to expire and runs every other operation with no bound, so only that
\ operation can end on the deadline.
: DEADLINE-CASES ( -- )
   OPEN {: w :}
   \ A backend's view of pg_stat_activity holds for its transaction, so a
   \ connection outside w's transactions waits for a backend to go.
   OPEN {: g :}
   w s" drop table if exists pqtdeadline" EXEC-OK
   w s" create table pqtdeadline (id int)" EXEC-OK
   s" a wait past its deadline throws and closes the connection" T-LABEL
   OPEN {: c :}
   c BACKEND {: c-pid:n :}
   w s" begin" EXEC-OK
   w s" lock table pqtdeadline in exclusive mode" EXEC-OK
   c BOUND-MS >MS DEADLINE!
   c EXPIRY drop
   \ The expiry sends no cancel, so only the backend's check for its client
   \ ends the insert while w holds the lock.
   s" the server ends the statement an expiry closed" T-LABEL
   g c-pid CHECKED-MS GONE-WITHIN? TTRUE
   c CLOSE-LEFT
   w s" rollback" EXEC-OK
   w s" select count(*) from pqtdeadline" SCALAR 0 T=
   s" one bound covers every wait of an operation" T-LABEL
   OPEN {: whole :}
   whole BOUND-MS >MS DEADLINE!
   whole [: SPLIT-WAITS ;] catch {: stale-whole whole-code:n :}
   whole-code E-DEADLINE T=
   whole PG:LIVE? TFALSE
   whole CLOSE-LEFT
   s" an expiry inside a transaction body closes the connection" T-LABEL
   OPEN {: t :}
   t BACKEND {: tx-pid:n :}
   w s" begin" EXEC-OK
   w s" lock table pqtdeadline in exclusive mode" EXEC-OK
   t [: TX-EXPIRY ;] catch {: stale-tx tx-code:n :}
   tx-code E-DEADLINE T=
   t PG:LIVE? TFALSE
   g tx-pid CHECKED-MS GONE-WITHIN? TTRUE
   t CLOSE-LEFT
   g PG:CLOSE
   w s" rollback" EXEC-OK
   w s" select count(*) from pqtdeadline" SCALAR 0 T=
   OPEN {: u :}
   u s" select 1" EXEC-TAG TAG-ROWS T=
   u IDLE? TTRUE
   u PG:CLOSE
   s" a bound reads back as last set, TIME:FOREVER when none" T-LABEL
   OPEN {: d :}
   d DEADLINE@ MS>N TIME:FOREVER MS>N T=
   d ROOMY-MS >MS DEADLINE!
   d DEADLINE@ MS>N ROOMY-MS T=
   d TIME:FOREVER DEADLINE!
   d DEADLINE@ MS>N TIME:FOREVER MS>N T=
   s" work inside its deadline, or with none, completes" T-LABEL
   d ROOMY-MS >MS DEADLINE!
   d s" select pg_sleep(0.3)" EXEC-TAG TAG-ROWS T=
   d BOUND-MS >MS DEADLINE!
   d TIME:FOREVER DEADLINE!
   d s" select pg_sleep(0.3)" EXEC-TAG TAG-ROWS T=
   d PG:LIVE? TTRUE
   s" a bound past one poll's widest window is kept" T-LABEL
   d $80000000 >MS DEADLINE!
   d DEADLINE@ MS>N $80000000 T=
   d s" select 1" EXEC-TAG TAG-ROWS T=
   d PG:CLOSE
   s" a bound of 0 or less has passed: an operation polls once and expires" T-LABEL
   w -1 PASSED-EXPIRY
   w 0 PASSED-EXPIRY
   w s" drop table pqtdeadline" EXEC-OK
   w PG:CLOSE ;


: TX-BODY ( PG:connection -- PG:connection )
   dup s" insert into pqt (id, label, note) values (900, 'rolled', null)"
   [: OUTCOME-TAG TAG-OK T= ;] WITH-RESULT
   BOOM throw ;


: TX-RUN ( PG:connection -- PG:connection )
   dup [: TX-BODY ;] WITH-TRANSACTION ;


: COUNT-ID ( PG:connection n -- n ) {: c id:n :}
   c PARAMS
   c id INT+
   c s" select count(*) from pqt where id = $1" [: 0 >ROW 0 >COL INT swap ;] WITH-RESULT ;


: ROLLBACK-CASES ( PG:connection -- PG:connection ) {: c :}
   c [: TX-RUN ;] catch {: stale code:n :}
   code BOOM T=
   c 900 COUNT-ID 0 T=
   c ;


\ The parameters are built before the transaction opens, so BEGIN must leave
\ the pending list alone.
: COMMIT-BODY ( PG:connection -- PG:connection )
   dup IDLE? TFALSE
   dup s" insert into pqt (id, label, note) values ($1, $2, null)"
   [: OUTCOME-TAG TAG-OK T= ;] WITH-RESULT ;


: COMMIT-CASES ( PG:connection -- PG:connection ) {: c :}
   c PARAMS
   c 901 INT+
   c s" kept" TEXT+
   c [: c COMMIT-BODY drop ;] WITH-TRANSACTION
   c IDLE? TTRUE
   c s" begin" EXEC-OK
   c IDLE? TFALSE
   c s" rollback" EXEC-OK
   c 901 COUNT-ID 1 T=
   c PARAMS
   c 901 INT+
   c s" select label from pqt where id = $1"
   [: 0 >ROW 0 >COL TEXT$ s" kept" T$= ;] WITH-RESULT
   c ;


: COUNTED-BODY ( PG:connection -- n )
   dup s" insert into pqt (id, label, note) values (902, 'counted', null)"
   EXEC-OK
   902 COUNT-ID ;


: ANSWER-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a transaction's body answers a value read inside it" T-LABEL
   c [: c COUNTED-BODY ;] WITH-TRANSACTION 1 T=
   c IDLE? TTRUE
   c 902 COUNT-ID 1 T=
   c ;


: SOFT-FAIL-BODY ( PG:connection -- PG:connection )
   dup s" insert into pqt (id, label, note) values (970, 'soft', null)"
   EXEC-OK
   dup s" select 1/0" EXEC-TAG TAG-FAILED T= ;


: SOFT-FAIL-RUN ( PG:connection -- PG:connection )
   dup [: SOFT-FAIL-BODY ;] WITH-TRANSACTION ;


: SOFT-FAIL-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a body that returns after a failed statement rolls back with E-EXEC" T-LABEL
   c [: SOFT-FAIL-RUN ;] catch {: stale code:n :}
   code E-EXEC T=
   c IDLE? TTRUE
   c 970 COUNT-ID 0 T=
   c ;


: OWN-END-BODY ( PG:connection -- PG:connection )
   dup s" insert into pqt (id, label, note) values (973, 'ended', null)"
   EXEC-OK
   dup s" rollback" EXEC-OK ;


: OWN-END-RUN ( PG:connection -- PG:connection )
   dup [: OWN-END-BODY ;] WITH-TRANSACTION ;


: OWN-END-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a body that ended its own transaction throws E-EXEC" T-LABEL
   c [: OWN-END-RUN ;] catch {: stale code:n :}
   code E-EXEC T=
   c IDLE? TTRUE
   c 973 COUNT-ID 0 T=
   c ;


: PLAIN-ROLLBACK-CASES ( PG:connection -- PG:connection ) {: c :}
   s" ROLLBACK ends a transaction plain begin text opened" T-LABEL
   c s" begin" EXEC-OK
   c s" insert into pqt (id, label, note) values (974, 'plain', null)"
   EXEC-OK
   c s" select 1/0" EXEC-TAG TAG-FAILED T=
   c ROLLBACK
   c PG:LIVE? TTRUE
   c IDLE? TTRUE
   c 974 COUNT-ID 0 T=
   s" ROLLBACK leaves a connecting connection open" T-LABEL
   CONNINFO$ s" " CONNECT-START {: p :}
   p ROLLBACK
   p PG:LIVE? dup TTRUE if p PG:CLOSE then
   c ;


1 TYPED-BUFFER REOPENED PG:connection

: REOPEN-BODY ( PG:connection -- PG:connection )
   dup PG:CLOSE
   OPEN dup 0 REOPENED !
   s" begin" EXEC-OK ;


: REOPEN-RUN ( PG:connection -- PG:connection )
   dup [: REOPEN-BODY ;] WITH-TRANSACTION ;


: REOPEN-THROW-BODY ( PG:connection -- PG:connection ) REOPEN-BODY BOOM throw ;


: REOPEN-THROW-RUN ( PG:connection -- PG:connection )
   dup [: REOPEN-THROW-BODY ;] WITH-TRANSACTION ;


: PENDING-BODY ( PG:connection -- PG:connection )
   dup s" select pg_sleep(5)" SEND
   BOOM throw ;


: PENDING-RUN ( PG:connection -- PG:connection )
   dup [: PENDING-BODY ;] WITH-TRANSACTION ;


: LEFT-BODY-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a body that closed its connection commits nothing on the slot's next one" T-LABEL
   OPEN {: t :}
   t [: REOPEN-RUN ;] catch {: stale-reopen reopen-code:n :}
   reopen-code E-HANDLE T=
   0 REOPENED @ {: u :}
   u IDLE? TFALSE
   u s" rollback" EXEC-OK
   u PG:CLOSE
   s" a body that closed its connection and threw rolls back nothing on the slot's next one" T-LABEL
   OPEN {: w :}
   w [: REOPEN-THROW-RUN ;] catch {: stale-throw throw-code:n :}
   throw-code BOOM T=
   0 REOPENED @ {: v :}
   v IDLE? TFALSE
   v s" rollback" EXEC-OK
   v PG:CLOSE
   s" a failed rollback closes the connection and the body's throw stands" T-LABEL
   OPEN {: p :}
   p [: PENDING-RUN ;] catch {: stale-pending pending-code:n :}
   pending-code BOOM T=
   p PG:LIVE? TFALSE
   c ;


: UNIQUE-CASES ( PG:connection -- PG:connection ) {: c :}
   c PARAMS
   c s" insert into pqt (id, label, note) values (1, 'duplicate', null)"
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" 23505" T$=
      FAILED-MESSAGE$ STR:LEN 0 > TTRUE ;] WITH-RESULT
   c ;


: READ-BAD-COLUMN ( PG:connection -- PG:connection )
   dup s" select id from pqt where id = 1"
   [: OUTCOME-TAG TAG-ROWS T= 0 >ROW 99 >COL TEXT$ drop ;] WITH-RESULT ;


: READ-BAD-ROW ( PG:connection -- PG:connection )
   dup s" select id from pqt where id = 1" [: 99 >ROW 0 >COL TEXT$ drop ;] WITH-RESULT ;


: BAD-COLUMN-CASES ( PG:connection -- PG:connection ) {: c :}
   c PARAMS
   c [: READ-BAD-COLUMN ;] catch {: stale-col code:n :}
   code E-COLUMN T=
   c [: READ-BAD-ROW ;] catch {: stale-row row-code:n :}
   row-code E-COLUMN T=
   c ;


\ An empty text reaches the server as an empty query.
: EXEC-EMPTY ( PG:connection -- )
   s" " [: OUTCOME-TAG TAG-OK T= ;] WITH-RESULT ;


: EXEC-NUL ( PG:connection -- PG:connection )
   dup S\" select $1::text\x00; select 2" [: ;] WITH-RESULT ;


: STATEMENT-BOUNDARY-CASES ( PG:connection -- PG:connection )
   {: c :}
   s" statements reject NUL before libpq" T-LABEL
   c PARAMS
   c s" kept" TEXT+
   c [: EXEC-NUL ;] catch {: stale-sql sql-code:n :}
   sql-code E-FFI-NUL T=
   c s" select $1::text" [: 0 >ROW 0 >COL TEXT$ s" kept" T$= ;] WITH-RESULT
   c ;


: EMPTY-STATEMENT-CASES ( PG:connection -- PG:connection ) {: c :}
   c EXEC-EMPTY
   c ;


: THROW-BODY ( PG:connection -- PG:connection )
   dup s" select 1" [: BOOM throw ;] WITH-RESULT ;


: INNER-THROW ( PG:connection -- PG:connection )
   dup s" select 2" [: BOOM throw ;] WITH-RESULT ;


: INNER-CAUGHT ( PG:connection -- PG:connection ) {: c :}
   c [: INNER-THROW ;] catch {: stale code:n :}
   code BOOM T=
   c ;


: NESTED-BODY ( PG:connection PG:result -- PG:connection PG:result )
   swap
   dup s" select 2" [: 0 >ROW 0 >COL INT 2 T= ;] WITH-RESULT
   INNER-CAUGHT
   swap
   0 >ROW 0 >COL INT 1 T= ;


: NESTED-RUN ( PG:connection -- PG:connection )
   dup s" select 1" [: NESTED-BODY ;] WITH-RESULT ;


: HAND-OUTER ( PG:connection PG:result -- PG:connection PG:result )
   swap dup s" select 2" [: rot ;] WITH-RESULT ;


: OUTER-HANDED ( PG:connection -- PG:connection )
   dup s" select 1" [: HAND-OUTER ;] WITH-RESULT ;


\ CLEAR rejects the body's own token, before the body could hand back another.
variable CLEAR-RETURNED

: SWAP-TOKEN ( PG:connection PG:result -- PG:connection PG:result )
   swap dup s" select 3" POLL-EXEC
   rot CLEAR
   1 CLEAR-RETURNED ! ;


: CLEAR-SCOPED ( PG:connection -- PG:connection )
   dup s" select 1" [: SWAP-TOKEN ;] WITH-RESULT ;


: SCOPE-CASES ( PG:connection -- PG:connection ) {: c :}
   RESULTS-IN-USE {: before:n :}
   s" a body's throw passes out of its scope" T-LABEL
   c [: THROW-BODY ;] catch nip BOOM T=
   s" nested scopes each retire their own result, an inner throw included" T-LABEL
   c NESTED-RUN drop
   s" an inner body handing back the outer token is E-HANDLE and both retire" T-LABEL
   c [: OUTER-HANDED ;] catch nip E-HANDLE T=
   s" scopes that throw, nest or hand back give back every result" T-LABEL
   RESULTS-IN-USE before T=
   c s" select 5" [: 0 >ROW 0 >COL INT 5 T= ;] WITH-RESULT
   s" CLEAR of a scope's token is E-HANDLE" T-LABEL
   0 CLEAR-RETURNED !
   OPEN {: own :}
   own [: CLEAR-SCOPED ;] catch {: stale-own own-code:n :}
   own-code E-HANDLE T=
   CLEAR-RETURNED @ 0 T=
   own PG:CLOSE
   c ;


\ The call arena is sized to the call: a parameter or statement past any fixed
\ buffer round-trips. Only connections, results and the parameter count are bounded.
$32000 constant BIG-LEN                   \ 204800 bytes of parameter text
create BIG-BUF BIG-LEN allot

$80000 constant STMT-CAP                  \ holds the BIND-MAX-parameter statement
create STMT-BUF STMT-CAP allot
variable STMT-U

1500 constant BIG-ROWS
8192 constant OLD-STATEMENT-CAP           \ a statement past 8 KiB still runs
65535 constant BIND-MAX                   \ a Bind message counts its parameters in 16 bits
2147385345 constant BIND-SUM              \ 0 + 1 + ... + BIND-MAX - 1


: BIG$ ( -- str )
   BIG-BUF BYTE-VIEW BIG-LEN >str ;


: FILL-BIG ( -- )
   BIG-LEN 0 ?do $41 i 26 mod + >U8 BIG-BUF BYTE-VIEW i + c! loop ;


: BIG-TEXT-CASES ( PG:connection -- PG:connection ) {: c :}
   FILL-BIG
   c s" create table pqtbig (id int primary key, body text)" EXEC-OK
   c PARAMS
   c 1 INT+
   c BIG$ TEXT+
   c s" insert into pqtbig (id, body) values ($1, $2)" EXEC-OK
   c PARAMS
   c 1 INT+
   c s" select body, length(body) from pqtbig where id = $1"
   [: OUTCOME-TAG TAG-ROWS T=
      0 >ROW 1 >COL INT BIG-LEN T=
      0 >ROW 0 >COL TEXT$ BIG$ T$= ;] WITH-RESULT
   c ;


: STMT-RESET ( -- )
   0 STMT-U ! ;


: STMT+ ( str -- ) {: s:str :}
   STMT-U @ s STR:LEN + STMT-CAP > if E-CAPACITY throw then
   s STR:DATA STMT-BUF BYTE-VIEW STMT-U @ + s STR:LEN BYTE-COPY
   STMT-U @ s STR:LEN + STMT-U ! ;


: STMT-C+ ( n -- ) {: ch:n :}
   STMT-U @ 1 + STMT-CAP > if E-CAPACITY throw then
   ch >U8 STMT-BUF BYTE-VIEW STMT-U @ + c!
   STMT-U @ 1 + STMT-U ! ;


: STMT-N+ ( n -- ) {: v:n :}
   v 10 < if v $30 + STMT-C+ exit then
   v 10 / RECURSE
   v 10 mod $30 + STMT-C+ ;


: STMT$ ( -- str )
   STMT-BUF BYTE-VIEW STMT-U @ >str ;


: BIG-VALUES ( -- )
   STMT-RESET
   s" insert into pqtrow (id) values " STMT+
   BIG-ROWS 0 ?do
      i 0 > if s" ," STMT+ then
      s" (" STMT+ i STMT-N+ s" )" STMT+
   loop ;


: BIG-STATEMENT-CASES ( PG:connection -- PG:connection ) {: c :}
   c s" create table pqtrow (id int primary key)" EXEC-OK
   BIG-VALUES
   STMT$ STR:LEN OLD-STATEMENT-CAP > TTRUE
   c PARAMS
   c STMT$ [: OUTCOME-TAG TAG-OK T= AFFECTED COUNT>N BIG-ROWS T= ;] WITH-RESULT
   c ;


: WIDE-STATEMENT ( -- )
   STMT-RESET
   s" select (select sum(v::int) from unnest(a) v) from (select array[" STMT+
   BIND-MAX 0 ?do
      i 0 > if s" ," STMT+ then
      s" $" STMT+ i 1 + STMT-N+
   loop
   s" ] as a) w" STMT+ ;


: BIND-WIDE ( PG:connection -- PG:connection )
   dup PARAMS
   BIND-MAX 0 ?do dup i INT+ loop ;


: BIND-PAST-MAX ( PG:connection -- PG:connection )
   dup 0 INT+ ;


\ The sum reads every value back, so an offset lost as the list grows shows.
: PARAM-COUNT-CASES ( PG:connection -- PG:connection ) {: c :}
   WIDE-STATEMENT
   c BIND-WIDE drop
   s" a 65536th parameter is rejected and leaves the 65535 to run" T-LABEL
   c [: BIND-PAST-MAX ;] catch {: stale-param code:n :}
   code E-CAPACITY T=
   c STMT$
   [: 0 >ROW 0 >COL INT BIND-SUM T= ;] WITH-RESULT
   c ;


\ A text length is compared with the arena's room, never added to its fill. One
\ staged parameter is enough for a length near the maximum cell to wrap that sum
\ back under the capacity, and the copy then runs past the arena.
: ADD-HUGE-TEXT ( PG:connection -- PG:connection )
   dup PARAMS
   dup s" kept" TEXT+
   dup BIG$ STR:DATA MEM-MAX-N 1- >str TEXT+ ;


\ With nothing staged the fill is zero and the same length wraps no sum: the
\ arena asks for a MEM-MAX-N-byte mapping, and the mapping is what fails.
: ADD-LONE-HUGE-TEXT ( PG:connection -- PG:connection )
   dup PARAMS
   dup BIG$ STR:DATA MEM-MAX-N 1- >str TEXT+ ;


: PARAM-LENGTH-CASES ( PG:connection -- PG:connection ) {: c :}
   s" TEXT+ rejects a length that would wrap the arena fill" T-LABEL
   c [: ADD-HUGE-TEXT ;] catch {: stale-param code:n :}
   code E-CAPACITY T=
   s" TEXT+ of that length on an empty list fails in the allocator" T-LABEL
   c [: ADD-LONE-HUGE-TEXT ;] catch {: stale-lone lone-code:n :}
   lone-code E-MEM-MAP T=
   c PARAMS
   c ;


\ WITH-SCRIPT is the only path that takes more than one statement; WITH-RESULT
\ rides the extended protocol, where a second command is 42601.
: MULTI-VIA-EXEC-CASES ( PG:connection -- PG:connection ) {: c :}
   c PARAMS
   c s" select 1; select 2"
   [: OUTCOME-TAG TAG-FAILED T= FAILED-SQLSTATE$ s" 42601" T$= ;] WITH-RESULT
   c ;


: SCRIPT-EMPTY ( PG:connection -- )
   s" " [: OUTCOME-TAG TAG-OK T= ;] WITH-SCRIPT ;


: SCRIPT-OK-CASES ( PG:connection -- PG:connection ) {: c :}
   c s" drop table if exists pqtscript; create table pqtscript (id int); insert into pqtscript values (7)"
   [: OUTCOME-TAG TAG-OK T= AFFECTED COUNT>N 1 T= ;] WITH-SCRIPT
   c PARAMS
   c s" select count(*) from pqtscript" [: 0 >ROW 0 >COL INT 1 T= ;] WITH-RESULT
   s" an empty script is an empty query, ok" T-LABEL
   c SCRIPT-EMPTY
   c ;


: SCRIPT-FAIL-CASES ( PG:connection -- PG:connection ) {: c :}
   c s" insert into pqtscript values (8); insert into pqtnosuch values (1)"
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" 42P01" T$=
      FAILED-MESSAGE$ STR:LEN 0 > TTRUE ;] WITH-SCRIPT
   c PARAMS
   c s" select count(*) from pqtscript where id = 8" [: 0 >ROW 0 >COL INT 0 T= ;] WITH-RESULT
   c ;


: SCRIPT-BODY ( PG:connection -- PG:connection )
   dup s" insert into pqtscript values (9); insert into pqtscript values (10)"
   [: OUTCOME-TAG TAG-OK T= ;] WITH-SCRIPT
   BOOM throw ;


: SCRIPT-TX-RUN ( PG:connection -- PG:connection )
   dup [: SCRIPT-BODY ;] WITH-TRANSACTION ;


: SCRIPT-TX-CASES ( PG:connection -- PG:connection ) {: c :}
   c [: SCRIPT-TX-RUN ;] catch {: stale-tx code:n :}
   code BOOM T=
   c PARAMS
   c s" select count(*) from pqtscript where id in (9, 10)"
   [: 0 >ROW 0 >COL INT 0 T= ;] WITH-RESULT
   c ;


: SCRIPT-AFTER-STAGED ( PG:connection -- )
   s" select 1" [: 0 >ROW 0 >COL INT 1 T= ;] WITH-SCRIPT ;


: SCRIPT-STAGED-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a script drops parameters staged and never sent" T-LABEL
   c PARAMS
   c 1 INT+
   c SCRIPT-AFTER-STAGED
   c ;


: SELECT-ONE ( PG:connection -- )
   s" select 1" [: 0 >ROW 0 >COL INT 1 T= ;] WITH-RESULT ;


\ COPY TO STDOUT fails with PG's own spans although the server completed it.
: COPY-OUT-FAILS ( PG:connection str -- )
   {: c s:str :}
   c s
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" 0A000" T$=
      FAILED-MESSAGE$ s" COPY is not supported" T$= ;] WITH-RESULT
   c SELECT-ONE ;


\ 200000 rows take more than one read of the socket.
: COPY-CASES ( PG:connection -- PG:connection ) {: c :}
   s" COPY TO STDOUT of one row fails" T-LABEL
   c s" copy (select 1) to stdout" COPY-OUT-FAILS
   s" COPY TO STDOUT of 200000 rows fails" T-LABEL
   c s" copy (select generate_series(1,200000)) to stdout" COPY-OUT-FAILS
   s" COPY FROM STDIN fails with the server's report of PG's rejection" T-LABEL
   c s" create temp table pqtcopy (id int)" EXEC-OK
   c s" copy pqtcopy from stdin"
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" 57014" T$=
      FAILED-MESSAGE$ s" COPY from stdin failed: COPY is not supported" STR:CONTAINS? TTRUE ;]
   WITH-RESULT
   c SELECT-ONE
   s" A COPY TO STDOUT the server fails midway is the server's failure" T-LABEL
   c s" copy (select 1/(x-1) from generate_series(0,2) x) to stdout"
   [: OUTCOME-TAG TAG-FAILED T= FAILED-SQLSTATE$ s" 22012" T$= ;] WITH-RESULT
   c SELECT-ONE
   s" A script's error after its COPY TO STDOUT is the outcome" T-LABEL
   c s" copy (select 1) to stdout; select 1/0"
   [: OUTCOME-TAG TAG-FAILED T= FAILED-SQLSTATE$ s" 22012" T$= ;] WITH-SCRIPT
   c SELECT-ONE
   s" A script's statements after its COPY TO STDOUT run and stand" T-LABEL
   c s" copy (select 1) to stdout; insert into pqtcopy values (1); select 1"
   [: OUTCOME-TAG TAG-FAILED T=
      FAILED-SQLSTATE$ s" 0A000" T$=
      FAILED-MESSAGE$ s" COPY is not supported" T$= ;] WITH-SCRIPT
   c s" select count(*) from pqtcopy" [: 0 >ROW 0 >COL INT 1 T= ;] WITH-RESULT
   c ;


\ CLOSE clears the results its connection holds, so no PGresult is orphaned
\ and the body's token is then E-CLEARED; the scope still gives back its entry.
: CLOSE-UNDER ( PG:connection -- PG:connection )
   dup dup s" select 1" [: swap PG:CLOSE ROWS drop ;] WITH-RESULT ;


: CLOSE-CLEARS-CASES ( -- )
   s" a close in the body clears its token and leaves the slot to the scope" T-LABEL
   RESULTS-IN-USE {: before:n :}
   OPEN {: c :}
   c PARAMS
   c [: CLOSE-UNDER ;] catch {: stale code:n :}
   code E-CLEARED T=
   c PG:LIVE? TFALSE
   s" a close in the body and its scope give back every result" T-LABEL
   RESULTS-IN-USE before T= ;


\ A backend terminating its own session may fail the terminating query or the
\ next query. Either path leaves no connection for owner cleanup to close.
: END-SESSION ( PG:connection -- PG:connection )
   dup s" select pg_terminate_backend(pg_backend_pid())" [: ;] WITH-RESULT ;

: PROBE-SESSION ( PG:connection -- PG:connection )
   dup s" select 1" [: ;] WITH-RESULT ;

: LOST-CONNECTION-CASES ( -- )
   s" a session the server ends throws E-LOST and leaves no live connection" T-LABEL
   OPEN {: c :}
   c [: END-SESSION ;] catch {: held code:n :}
   code 0= if
      c [: PROBE-SESSION ;] catch {: again probe-code:n :}
      probe-code E-LOST T=
   else
      code E-LOST T=
   then
   c PG:LIVE? TFALSE ;


\ A handle laundered into shared typed storage still belongs to the task that
\ made it. The worker presents the main task's connection and is rejected
\ before any libpq call.
1 TYPED-BUFFER SHARED-CONN PG:connection
variable FOREIGN-CODE
variable FOREIGN-DONE
TASK:MIN-STACK TASK:TASK FOREIGN-WORKER


: FOREIGN-USE ( -- )
   0 SHARED-CONN @ PG:LIVE? drop ;


: FOREIGN-WORK ( -- )
   [: FOREIGN-USE ;] catch FOREIGN-CODE !
   1 FOREIGN-DONE atomic-add drop ;


: OWNER-CASES ( PG:connection -- PG:connection ) {: c :}
   c 0 SHARED-CONN !
   0 FOREIGN-CODE !
   0 FOREIGN-DONE !
   ['] FOREIGN-WORK FOREIGN-WORKER TASK:ACTIVATE
   [: FOREIGN-DONE atomic@ 0 > ;] TEST-WAIT:POLL
   FOREIGN-WORKER TASK:KILL
   FOREIGN-CODE @ E-HANDLE T=
   c ;


\ The task owns the returned CONNECT-START handle. Its AT-EXIT callback must
\ close a live attempt and leave a rejected one, already retired, alone.
1 TYPED-BUFFER EXIT-CONN PG:connection
TYPED-VARIABLE EXIT-LIVE bool
variable EXIT-STARTED
variable EXIT-BACKEND
variable EXIT-RELEASE
TASK:MIN-STACK TASK:TASK EXIT-WORKER

: EXIT-CLEAN ( -- )
   0 EXIT-CONN @ PG:LIVE? dup EXIT-LIVE !
   if 0 EXIT-CONN @ PG:CLOSE then ;

: EXIT-OPEN ( -- )
   CONNINFO$ s" " CONNECT-START 0 EXIT-CONN !
   0 TASK:RETURN ;

: EXIT-REJECTED ( -- )
   s" host=127.0.0.1 port=1 dbname=none user=none" s" "
   CONNECT-START 0 EXIT-CONN !
   0 EXIT-CONN @ PG:AWAIT MATCH PG:progress
      rejected OF drop ENDOF
      connected OF PG:CLOSE E-CONNECT throw ENDOF
      waiting OF 2drop E-CONNECT throw ENDOF
      completed OF CLEAR E-CONNECT throw ENDOF
   ;MATCH
   0 TASK:RETURN ;

: AWAIT-RESULT ( PG:connection -- PG:connect-result )
   PG:AWAIT MATCH PG:progress
      connected OF PG-CONNECT--RESULT:CONNECTED ENDOF
      rejected OF PG-CONNECT--RESULT:REJECTED ENDOF
      waiting OF 2drop E-CONNECT throw ENDOF
      completed OF CLEAR E-CONNECT throw ENDOF
   ;MATCH ;

: EXIT-ATTEMPT ( -- PG:connect-result )
   CONNINFO$ s" " CONNECT-START 0 EXIT-CONN !
   0 EXIT-CONN @ AWAIT-RESULT ;

: EXIT-SEND ( -- )
   [: EXIT-ATTEMPT ;] OPEN-WAITING drop
   0 EXIT-CONN @ s" select pg_backend_pid()"
   [: 0 >ROW 0 >COL INT EXIT-BACKEND atomic! ;] WITH-RESULT
   0 EXIT-CONN @ s" update pqtcancel set value=1 where id=1" SEND
   1 EXIT-STARTED atomic! ;

: EXIT-HALT ( -- )
   EXIT-SEND
   0 EXIT-CONN @ PG:AWAIT MATCH PG:progress
      completed OF HELD-TAKE ENDOF
      connected OF drop E-EXEC throw ENDOF
      waiting OF 2drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH
   0 TASK:RETURN ;

: EXIT-THROW ( -- )
   EXIT-SEND
   [: EXIT-RELEASE atomic@ 0<> if true else 0 EXIT-CONN @ ['] HELD-TAKE HELD-ENDED? then ;]
   TEST-WAIT:POLL
   BOOM throw ;

: EXIT-JOIN ( -- )
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH ;

: AWAIT-STARTED ( -- )
   EXIT-STARTED 1 EXIT-WORKER TEST-WAIT:FOR-CELL ;

: EXIT-CASES ( -- )
   ['] EXIT-CLEAN EXIT-WORKER TASK:AT-EXIT
   ['] EXIT-OPEN EXIT-WORKER TASK:ACTIVATE
   EXIT-JOIN
   EXIT-LIVE @ TTRUE
   0 EXIT-CONN @ PG:LIVE? TFALSE
   ['] EXIT-REJECTED EXIT-WORKER TASK:ACTIVATE
   EXIT-JOIN
   EXIT-LIVE @ TFALSE
   0 EXIT-CONN @ PG:LIVE? TFALSE ;

: CANCEL-CASES ( PG:connection -- PG:connection )
   {: c :}
   s" halt cancels a blocked write without cancelling another connection" T-LABEL
   c s" drop table if exists pqtcancel" EXEC-OK
   c s" create table pqtcancel (id int primary key, value int)" EXEC-OK
   c s" insert into pqtcancel values (1,0),(2,0)" EXEC-OK
   OPEN {: holder :}
   OPEN {: peer :}
   peer BACKEND {: peer-pid:n :}
   holder s" begin" EXEC-OK
   holder s" select * from pqtcancel for update" [: ;] WITH-RESULT
   peer s" update pqtcancel set value=1 where id=2" SEND
   peer c peer-pid AWAIT-HELD-LOCK
   0 EXIT-STARTED !
   HELD-RESET
   ['] EXIT-HALT EXIT-WORKER TASK:ACTIVATE
   AWAIT-STARTED
   c EXIT-BACKEND atomic@ AWAIT-LOCK
   EXIT-WORKER TASK:HALT
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   EXIT-LIVE @ TTRUE
   0 EXIT-CONN @ PG:LIVE? TFALSE
   c EXIT-BACKEND atomic@ AWAIT-GONE
   c peer-pid LOCKED? TTRUE
   holder s" rollback" EXEC-OK
   peer PG:AWAIT MATCH PG:progress
      completed OF OUTCOME-TAG TAG-OK T= CLEAR ENDOF
      connected OF PG:CLOSE E-EXEC throw ENDOF
      waiting OF 2drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH
   c s" select value from pqtcancel order by id"
   [: 0 >ROW 0 >COL INT 0 T= 1 >ROW 0 >COL INT 1 T= ;] WITH-RESULT
   holder s" begin" EXEC-OK
   holder s" select * from pqtcancel for update" [: ;] WITH-RESULT
   s" a statement timeout returns its SQL error and leaves the connection usable" T-LABEL
   \ The failure takes the local setting back, so only the blocked update runs
   \ under it.
   peer s" begin" EXEC-OK
   peer s" set local statement_timeout='20ms'" EXEC-OK
   peer s" update pqtcancel set value=2 where id=1"
   [: OUTCOME-TAG TAG-FAILED T= FAILED-SQLSTATE$ s" 57014" T$= ;] WITH-RESULT
   peer PG:LIVE? TTRUE
   peer s" rollback" EXEC-OK
   s" direct close cancels a pending blocked write" T-LABEL
   peer s" update pqtcancel set value=2 where id=1" SEND
   peer c peer-pid AWAIT-HELD-LOCK
   peer PG:CLOSE
   c peer-pid AWAIT-GONE
   holder s" rollback" EXEC-OK
   s" pending close cleanup preserves the task body's exception" T-LABEL
   holder s" begin" EXEC-OK
   holder s" select * from pqtcancel for update" [: ;] WITH-RESULT
   0 EXIT-STARTED !
   0 EXIT-RELEASE !
   HELD-RESET
   ['] EXIT-THROW EXIT-WORKER TASK:ACTIVATE
   AWAIT-STARTED
   c EXIT-BACKEND atomic@ AWAIT-LOCK
   1 EXIT-RELEASE atomic!
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF BOOM T= ENDOF
   ;MATCH
   c EXIT-BACKEND atomic@ AWAIT-GONE
   holder s" rollback" EXEC-OK
   holder PG:CLOSE
   c s" select value from pqtcancel where id=1" [: 0 >ROW 0 >COL INT 0 T= ;] WITH-RESULT
   c ;


\ The worker cancels each round's sleep through one cancel object, the second
\ after PQcancelReset, once CROSS-ROUND names the round and its backend sleeps.
1 TYPED-BUFFER CROSS-CONN PG:connection
variable CROSS-BACKEND
variable CROSS-READY
variable CROSS-ROUND
TASK:MIN-STACK TASK:TASK CROSS-WORKER
2 constant CROSS-ROUNDS

\ Only a cancel or its backend's end ends it, so a lost cancel hangs the test.
: ENDLESS-SLEEP$ ( -- str )
   s" select pg_sleep('infinity')" ;

: SLEEPING? ( PG:connection n -- bool )
   s" select count(*) from pg_stat_activity where pid=$1 and wait_event='PgSleep'"
   BACKEND-COUNT 1 = ;

\ Round k has come: the backend may show round k-1's sleep after its cancel.
: ROUND-COME? ( n -- n bool )
   dup CROSS-ROUND atomic@ <= ;

\ Round k's statement sleeps, which a cancel needs, or the owner has left it.
: ROUND-SLEEPS? ( PG:connection n -- PG:connection n bool )
   {: w k:n :}
   w k
   CROSS-ROUND atomic@ k > if true exit then
   w CROSS-BACKEND atomic@ SLEEPING? ;

: ROUND-CANCEL ( PG:connection n -- PG:connection )
   ['] ROUND-COME? TEST-WAIT:POLL
   ['] ROUND-SLEEPS? TEST-WAIT:POLL {: k:n :}
   0 CROSS-CONN @ k 1 = if TIME:FOREVER else ROOMY-MS >MS then PG:CANCEL ;

: CROSS-CANCEL ( -- )
   OPEN
   1 CROSS-READY atomic!
   CROSS-ROUNDS 1+ 1 ?do i ROUND-CANCEL loop
   PG:CLOSE
   0 TASK:RETURN ;

: CROSS-JOIN ( -- )
   CROSS-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH ;

\ Round k: the worker's cancel fails the owner's sleep.
: CROSS-SLEEP ( PG:connection n -- )
   {: c k:n :}
   k CROSS-ROUND atomic!
   c ENDLESS-SLEEP$
   [: OUTCOME-TAG TAG-FAILED T= FAILED-SQLSTATE$ s" 57014" T$= ;] WITH-RESULT ;

: CROSS-CANCEL-CASES ( -- )
   s" a cancel from another task fails the owner's statement with 57014" T-LABEL
   OPEN {: c :}
   c 0 CROSS-CONN !
   c BACKEND CROSS-BACKEND atomic!
   0 CROSS-READY atomic!
   0 CROSS-ROUND atomic!
   ['] CROSS-CANCEL CROSS-WORKER TASK:ACTIVATE
   CROSS-READY 1 CROSS-WORKER TEST-WAIT:FOR-CELL
   c 1 CROSS-SLEEP
   s" a second cancel through the same cancel object fails the next statement" T-LABEL
   c 2 CROSS-SLEEP
   CROSS-ROUNDS 1+ CROSS-ROUND atomic!
   CROSS-JOIN
   s" the cancelled statement's connection stays usable" T-LABEL
   c s" select 1" EXEC-TAG TAG-ROWS T=
   s" a cancel with no statement pending or after close does nothing" T-LABEL
   c TIME:FOREVER PG:CANCEL
   c s" select 1" EXEC-TAG TAG-ROWS T=
   c PG:CLOSE
   c TIME:FOREVER PG:CANCEL ;


: UNREAD-BODY ( PG:connection -- PG:connection )
   dup s" insert into pqt (id, label, note) values (971, 'unread', null)"
   EXEC-OK
   dup s" select 1" SEND ;


: UNREAD-RUN ( PG:connection -- PG:connection )
   dup [: UNREAD-BODY ;] WITH-TRANSACTION ;


\ The backend of a connection wrongly left open never goes, so it is closed.
: UNREAD-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a body that returns with a statement pending commits nothing" T-LABEL
   OPEN {: p :}
   p BACKEND {: pid:n :}
   p [: UNREAD-RUN ;] catch {: stale code:n :}
   code E-STATEMENT T=
   p PG:LIVE? dup TFALSE if p PG:CLOSE then
   c pid AWAIT-GONE
   c 971 COUNT-ID 0 T=
   c ;


\ Marks the worker started and parks until its halt is asked; the PAUSE serves
\ it, so the halt unwinds from here.
: AWAIT-HALT ( -- )
   1 EXIT-STARTED atomic!
   begin TASK:HALTED? 0= while TASK:WAIT repeat
   TASK:PAUSE ;

: TX-PAUSE ( -- )
   0 EXIT-CONN @
   s" insert into pqt (id, label, note) values (972, 'halted', null)"
   EXEC-OK
   AWAIT-HALT ;


: TX-PAUSED ( -- )
   OPEN dup 0 EXIT-CONN !
   dup BACKEND EXIT-BACKEND atomic!
   [: TX-PAUSE ;] WITH-TRANSACTION ;


: TX-HALT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a halt inside a transaction leaves its connection to its owner" T-LABEL
   0 EXIT-STARTED !
   ['] TX-PAUSED EXIT-WORKER TASK:ACTIVATE
   AWAIT-STARTED
   EXIT-WORKER TASK:HALT
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   EXIT-LIVE @ TTRUE
   c EXIT-BACKEND atomic@ AWAIT-GONE
   c 972 COUNT-ID 0 T=
   c ;


\ The statements a worker's pipeline runs; the test makes and frees them.
TYPED-VARIABLE WORKER-PIPE ^VEC:vector<PG:statement>

\ A worker opens its own connection: another task's is E-HANDLE.
: WORKER-OPEN ( -- PG:connection )
   OPEN dup 0 EXIT-CONN !
   dup BACKEND EXIT-BACKEND atomic! ;

: SLEEP-PIPE ( -- )
   WORKER-OPEN
   1 EXIT-STARTED atomic!
   WORKER-PIPE @ SEEN-RESET [: HAND-HELD SEEN ;] WITH-PIPELINE
   0 TASK:RETURN ;

: SECOND? ( PG:origin -- bool )
   MATCH PG:origin
      statement OF 1 = ENDOF
      sync OF false ENDOF
   ;MATCH ;

: PAUSE-AT-SECOND ( PG:origin PG:result -- PG:result )
   swap SECOND? if AWAIT-HALT then ;

: BODY-PAUSE-PIPE ( -- )
   WORKER-OPEN WORKER-PIPE @ [: PAUSE-AT-SECOND ;] WITH-PIPELINE
   0 TASK:RETURN ;

: HALTED-JOIN ( -- )
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH ;

: AWAIT-SLEEP ( PG:connection n -- ) {: c pid:n :}
   [: c pid SLEEPING? ;] AWAIT-HANDED ;

\ pg_terminate_backend's own wait has no unbounded timeout, so the backend's
\ exit is awaited in pg_stat_activity.
: TERMINATE ( PG:connection n -- )
   {: c pid:n :}
   c PARAMS c pid INT+
   c s" select pg_terminate_backend($1)"
   [: OUTCOME-TAG TAG-ROWS T= 0 >ROW 0 >COL TEXT$ s" t" T$= ;] WITH-RESULT
   c pid AWAIT-GONE ;

\ The halt comes while the first statement sleeps, so the pipeline drains; the
\ sleep outlasts the join and the closed connection and is left to TERMINATE.
: PIPE-HALT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a halt while a pipeline drains closes its connection under a running statement" T-LABEL
   RESULTS-IN-USE {: before:n :}
   STATEMENTS {: v :}
   v ENDLESS-SLEEP$ SQL+
   v s" select 1" SQL+
   v s" select 2" SQL+
   v WORKER-PIPE !
   0 EXIT-STARTED !
   true EXIT-LIVE !
   HELD-RESET
   ['] SLEEP-PIPE EXIT-WORKER TASK:ACTIVATE
   AWAIT-STARTED
   c EXIT-BACKEND atomic@ AWAIT-SLEEP
   EXIT-WORKER TASK:HALT
   HALTED-JOIN
   EXIT-LIVE @ TFALSE
   0 EXIT-CONN @ PG:LIVE? TFALSE
   c EXIT-BACKEND atomic@ TERMINATE
   v FREE-STATEMENTS
   s" a pipeline halted while it drains gives back every result" T-LABEL
   RESULTS-IN-USE before T=
   c ;

\ The task's own cleanup closes the connection the body left synchronized.
: BODY-HALT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a halt in a pipeline's body clears the results not handed over" T-LABEL
   RESULTS-IN-USE {: before:n :}
   THREE-SELECTS {: v :}
   v WORKER-PIPE !
   0 EXIT-STARTED !
   false EXIT-LIVE !
   ['] BODY-PAUSE-PIPE EXIT-WORKER TASK:ACTIVATE
   AWAIT-STARTED
   EXIT-WORKER TASK:HALT
   HALTED-JOIN
   v FREE-STATEMENTS
   EXIT-LIVE @ TTRUE
   RESULTS-IN-USE before T=
   c ;

: CANCEL-SLEEP ( -- )
   OPEN {: w :}
   1 CROSS-READY atomic!
   w CROSS-BACKEND atomic@ AWAIT-SLEEP
   0 CROSS-CONN @ TIME:FOREVER PG:CANCEL
   w PG:CLOSE
   0 TASK:RETURN ;

\ The end goes to the worker last, so its report follows this task's asserts.
: SEEN-CANCELLED ( PG:origin PG:result -- PG:result )
   SEEN FAILED-SQLSTATE$ s" 57014" T$= HAND-HELD ;

\ The worker cancels once the second statement sleeps.
: PIPE-CANCEL-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a cancel from another task fails a pipeline's sleeping statement" T-LABEL
   c s" create temp table pipe_c (x int)" EXEC-OK
   STATEMENTS {: v :}
   v s" select 1" SQL+
   v ENDLESS-SLEEP$ SQL+
   v s" insert into pipe_c values (1)" SQL+
   c 0 CROSS-CONN !
   c BACKEND CROSS-BACKEND atomic!
   0 CROSS-READY atomic!
   HELD-RESET
   ['] CANCEL-SLEEP CROSS-WORKER TASK:ACTIVATE
   CROSS-READY 1 CROSS-WORKER TEST-WAIT:FOR-CELL
   SEEN-RESET
   c v [: SEEN-CANCELLED ;] WITH-PIPELINE
   CROSS-JOIN
   v FREE-STATEMENTS
   SEEN$ s" 1f" T$=
   s" the statement after a cancelled one takes no effect" T-LABEL
   c s" select count(*)::int from pipe_c" SCALAR 0 T=
   s" a cancelled pipeline's connection takes a new statement" T-LABEL
   c s" select 1" EXEC-TAG TAG-ROWS T=
   c ;


$7F000001 constant LOOPBACK
variable LISTENER-PORT
TASK:MIN-STACK TASK:TASK SILENT-WORKER

\ The server at LISTENER-PORT is the test itself, which answers no SSL or GSS
\ request, so libpq sends neither.
: LISTENER-CONNINFO$ ( -- str )
   SB-RESET s" hostaddr=127.0.0.1 dbname=none user=none sslmode=disable gssencmode=disable port=" SB-APPEND
   LISTENER-PORT @ FMT:SB-U
   SB$ ;

\ A server that never answers: the kernel completes the handshake from the
\ listen backlog, so libpq sends its first packet and waits for a reply.
: SILENT-CONNECT ( -- )
   LISTENER-CONNINFO$ s" " CONNECT MATCH PG:connect-result
      connected OF PG:CLOSE ENDOF
      rejected OF drop ENDOF
   ;MATCH
   0 TASK:RETURN ;

: STATUS-ERRNO ( TCP4:status -- n )
   MATCH TCP4:status
      ok OF 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;

: LISTENER ( -- TCP4:listener )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND MATCH TCP4:bind-result
      bound OF ENDOF
      failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
   ;MATCH
   dup 1 TCP4:LISTEN STATUS-ERRNO 0 T=
   dup TCP4:LOCAL MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N LISTENER-PORT ! drop ENDOF
      failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
   ;MATCH ;

\ A queued connection is libpq's socket, so the attempt holds its slot and its
\ next PAUSE is its AIO wait. A worker that ended first leaves its code to the join.
: AWAIT-QUEUED ( TCP4:listener -- ) {: lis :}
   [: SILENT-WORKER TASK:DONE? if true else
         lis TCP4:PENDING? MATCH TCP4:ready-result
            ready OF true ENDOF
            idle OF false ENDOF
            failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
         ;MATCH
      then ;] TEST-WAIT:POLL ;

: AWAIT-SILENT-DONE ( -- )
   [: SILENT-WORKER TASK:DONE? ;] TEST-WAIT:POLL ;

\ A halt observed at PAUSE stores no result, so the join answers
\ E-TASK-NO-RESULT. The last OPEN needs the slot the halted attempt held.
: HALT-CONNECT-CASES ( -- )
   s" halt ends a connect the server never answers and frees its slot" T-LABEL
   LISTENER {: lis :}
   ['] SILENT-CONNECT SILENT-WORKER TASK:ACTIVATE
   lis AWAIT-QUEUED
   SILENT-WORKER TASK:HALT
   AWAIT-SILENT-DONE
   SILENT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   CONNECTIONS 1- 0 ?do OPEN i HELD-CONNS ! loop
   [: OPEN PG:CLOSE ;] catch 0 T=
   CONNECTIONS 1- 0 ?do i HELD-CONNS @ PG:CLOSE loop
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ A peer's replies: AuthenticationOk and ReadyForQuery, then a message whose
\ length is under the four bytes of the length itself.
20 BUFFER: PEER-BYTES
15 constant STARTUP-LEN

: FILL-PEER ( -- )
   $52 PEER-BYTES c!  8 PEER-BYTES 4 + c!
   $5A PEER-BYTES 9 + c!  5 PEER-BYTES 13 + c!  $49 PEER-BYTES 14 + c!
   $43 PEER-BYTES STARTUP-LEN + c! ;

: ACCEPT-PEER ( TCP4:listener -- TCP4:connection ) {: lis :}
   [: lis TCP4:PENDING? MATCH TCP4:ready-result
         ready OF true ENDOF
         idle OF false ENDOF
         failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
      ;MATCH ;] TEST-WAIT:POLL
   lis TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF TCP4:PORT>N drop TCP4:ADDRESS>N drop ENDOF
      failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
   ;MATCH ;

: PEER-WRITE ( TCP4:connection str -- ) {: peer s:str :}
   peer s TCP4:WRITE STATUS-ERRNO 0 T= ;

\ libpq drops a connection whose reply breaks the protocol and answers the
\ query with an error result of its own.
: BROKEN-REPLY-CASES ( -- )
   FILL-PEER
   CONNS-IN-USE RESULTS-IN-USE {: conns:n results:n :}
   LISTENER {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer PEER-BYTES STARTUP-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c s" select 1" SEND
   s" CANCEL does nothing on a connection whose server sent no cancel key" T-LABEL
   c TIME:FOREVER PG:CANCEL
   s" a reply that breaks the protocol ends its query with E-LOST and libpq's text" T-LABEL
   peer PEER-BYTES STARTUP-LEN + 5 >str PEER-WRITE
   [: c RESULT-POLL CLEAR ;] E-LOST TTHROWSQ
   PG:REJECTED$
   s\" lost synchronization with server: got message type \qC\q, length 0" T$=
   c PG:LIVE? TFALSE
   s" a query whose reply broke the protocol gives back its connection and result" T-LABEL
   CONNS-IN-USE conns T=
   RESULTS-IN-USE results T=
   peer TCP4:CLOSE STATUS-ERRNO 0 T=
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ A peer's replies with a cancel key: AuthenticationOk, BackendKeyData with
\ process id 1 and key 1, and ReadyForQuery.
28 constant KEYED-LEN
KEYED-LEN BUFFER: KEYED-BYTES

: FILL-KEYED ( -- )
   $52 KEYED-BYTES c!  8 KEYED-BYTES 4 + c!
   $4B KEYED-BYTES 9 + c!  12 KEYED-BYTES 13 + c!
   1 KEYED-BYTES 17 + c!  1 KEYED-BYTES 21 + c!
   $5A KEYED-BYTES 22 + c!  5 KEYED-BYTES 26 + c!
   $49 KEYED-BYTES 27 + c! ;

: STILL-WAITING? ( PG:connection -- bool )
   POLL-ONCE MATCH PG:progress
      waiting OF 2drop true ENDOF
      completed OF CLEAR false ENDOF
      connected OF drop false ENDOF
      rejected OF drop false ENDOF
   ;MATCH ;

1 TYPED-BUFFER SILENT-CONN PG:connection

: UNBOUNDED-CANCEL ( -- )
   0 SILENT-CONN @ TIME:FOREVER PG:CANCEL
   0 TASK:RETURN ;

\ A cancel object the halted cancel kept would make the next CANCEL do nothing.
: HALT-CANCEL ( TCP4:listener -- ) {: lis :}
   ['] UNBOUNDED-CANCEL SILENT-WORKER TASK:ACTIVATE
   lis AWAIT-QUEUED
   SILENT-WORKER TASK:HALT
   AWAIT-SILENT-DONE
   SILENT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH ;

\ The cancel's own connection waits in the listen backlog, which the test
\ never accepts, so only CANCEL's bound or a halt ends its wait for the server.
: SILENT-CANCEL-CASES ( -- )
   FILL-KEYED
   LISTENER {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c s" select 1" SEND
   s" a halt during CANCEL's wait gives its cancel object back" T-LABEL
   c 0 SILENT-CONN !
   lis HALT-CANCEL
   s" a cancel the server never answers ends at its bound with E-DEADLINE" T-LABEL
   mono-ns {: started:n :}
   [: c BOUND-MS >MS PG:CANCEL ;] E-DEADLINE TTHROWSQ
   started ELAPSED-MS BOUND-MS >= TTRUE
   c STILL-WAITING? TTRUE
   s" a bound of 0 or less has passed: CANCEL polls once and expires" T-LABEL
   [: c -1 >MS PG:CANCEL ;] E-DEADLINE TTHROWSQ
   [: c 0 >MS PG:CANCEL ;] E-DEADLINE TTHROWSQ
   c STILL-WAITING? TTRUE
   \ CLOSE's cancel would wait on the silent server.
   c PG:ABANDON
   peer TCP4:CLOSE STATUS-ERRNO 0 T=
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


20000 constant WIDE-U

\ Wider than libpq's 16 kB first buffer, so a wait comes between its two reads,
\ and narrower than the socket holds.
: WIDE-ROW$ ( -- str )   s" select repeat('x', 20000)" ;

\ An idle server that waits to read has sent the whole reply.
: REPLIED? ( PG:connection n -- bool )
   s" select count(*) from pg_stat_activity where pid=$1 and query like 'select repeat%' and state='idle' and wait_event='ClientRead'"
   BACKEND-COUNT 1 = ;

\ A connection whose statement's whole reply is on its socket, none of it read.
: OPEN-REPLIED ( PG:connection -- PG:connection ) {: w :}
   OPEN {: c :}
   c BACKEND {: pid:n :}
   c WIDE-ROW$ SEND
   [: w pid REPLIED? ;] TEST-WAIT:POLL
   c ;

: READY-PAST ( PG:connection n -- ) {: w bound:n :}
   w OPEN-REPLIED {: c :}
   c bound >MS DEADLINE!
   [: c [: 0 >ROW 0 >COL TEXT$ STR:LEN WIDE-U T= ;] WITH-SENT ;] 0 TTHROWSQ
   c PG:CLOSE ;

: READY-PAST-CASES ( -- )
   OPEN {: w :}
   s" one read leaves a wide reply unfinished, so its operation waits" T-LABEL
   w OPEN-REPLIED {: c :}
   c STILL-WAITING? TTRUE
   c PG:CLOSE
   s" a reply ready at a passed bound's one poll is the operation's result" T-LABEL
   w 0 READY-PAST
   w -1 READY-PAST
   w PG:CLOSE ;


64 constant STARTUP-CAP
STARTUP-CAP BUFFER: STARTUP-BYTES

: READ-PEER ( TCP4:connection ^u8 n -- ) {: peer bytes len:n :}
   peer bytes len TCP4:TRANSFER-BYTES TCP4:READ-EXACT MATCH TCP4:read-result
      data OF drop ENDOF
      closed OF drop E-EXEC throw ENDOF
      failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
   ;MATCH ;


16 constant CANCEL-LEN
80877102 constant CANCEL-CODE    \ a CancelRequest's request code

: HOLDING-CANCEL ( -- )
   0 SILENT-CONN @ ROOMY-MS >MS PG:CANCEL
   0 TASK:RETURN ;

\ True once a cancel's connection waits to be accepted, false once the worker
\ has ended: a dispatch ends only when the test closes its connection.
: CANCEL-QUEUED? ( TCP4:listener -- bool )
   AWAIT-QUEUED SILENT-WORKER TASK:DONE? 0= ;

: CLOSE-PEER ( TCP4:connection -- )
   TCP4:CLOSE STATUS-ERRNO 0 T= ;

\ Accepts a cancel's connection and reads its CancelRequest.
: READ-CANCEL ( TCP4:listener -- TCP4:connection )
   ACCEPT-PEER {: req :}
   req STARTUP-BYTES CANCEL-LEN READ-PEER
   STARTUP-BYTES BE:U32@ CANCEL-LEN T=
   STARTUP-BYTES 4 + BE:U32@ CANCEL-CODE T=
   req ;

\ Accepts a cancel's connection, reads its CancelRequest and closes it.
: TAKE-CANCEL ( TCP4:listener -- )
   READ-CANCEL CLOSE-PEER ;

\ An ErrorResponse of SQLSTATE 57014, then ReadyForQuery.
: CANCELLED$ ( -- str )
   s\" E\x00\x00\x00\x19SERROR\x00C57014\x00Mstop\x00\x00Z\x00\x00\x00\x05I" ;

: HOLD-JOIN ( -- )
   SILENT-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

\ The peer closes the first CancelRequest with no effect and fails the statement
\ on the second, served only once the owner has read that and sent its next.
: DROPPED-CANCEL-CASES ( -- )
   FILL-KEYED
   LISTENER {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c s" select 1" SEND
   c 0 SILENT-CONN !
   s" a cancel the server drops is sent again until its statement ends" T-LABEL
   ['] HOLDING-CANCEL SILENT-WORKER TASK:ACTIVATE
   lis CANCEL-QUEUED? TTRUE
   lis TAKE-CANCEL
   lis CANCEL-QUEUED? TTRUE
   peer CANCELLED$ PEER-WRITE
   c RESULT-POLL OUTCOME-TAG TAG-FAILED T=
   FAILED-SQLSTATE$ s" 57014" T$= CLEAR
   s" a hold ends with its statement and spares the owner's next" T-LABEL
   c s" select 1" SEND
   lis TAKE-CANCEL
   lis CANCEL-QUEUED? TFALSE
   HOLD-JOIN
   c PG:ABANDON
   peer CLOSE-PEER
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

: SILENT-JOIN ( -- )
   SILENT-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH ;

\ The owner's side: a statement sent, then CLOSE.
: CLOSE-SENT ( -- )
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   c POLL-CONNECTED drop
   c s" select 1" SEND
   c PG:CLOSE
   0 TASK:RETURN ;

\ Fails the statement before the second cancel's connection closes, so that
\ dispatch returns with the result sent; any later cancel is taken until the
\ owner has closed.
: ANSWER-CANCEL ( TCP4:listener TCP4:connection -- ) {: lis peer :}
   lis READ-CANCEL {: req :}
   peer CANCELLED$ PEER-WRITE
   req CLOSE-PEER
   begin lis CANCEL-QUEUED? while lis TAKE-CANCEL repeat ;

\ The peer drops the first CancelRequest, as PostgreSQL drops one that reaches
\ the backend before it has read its statement, which then runs on.
: LOST-CANCEL-CASES ( -- )
   s" CLOSE sends its cancel again until the statement has ended" T-LABEL
   FILL-KEYED
   CONNS-IN-USE {: conns:n :}
   LISTENER {: lis :}
   ['] CLOSE-SENT SILENT-WORKER TASK:ACTIVATE
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   lis TAKE-CANCEL
   lis CANCEL-QUEUED? dup TTRUE if lis peer ANSWER-CANCEL then
   SILENT-JOIN
   CONNS-IN-USE conns T=
   peer CLOSE-PEER
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

\ A pending statement's socket, which stays the connection's for its life.
: PENDING-SOCKET ( PG:connection -- fd )
   POLL-ONCE MATCH PG:progress
      waiting OF drop ENDOF
      completed OF CLEAR E-EXEC throw ENDOF
      connected OF drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;

\ The second statement's notice makes the server send the first one's result
\ before the sleep.
: SENT-THEN-SLEEP$ ( -- str )
   STMT-RESET
   s" select 1; do $$ begin raise notice 'n'; end $$; " STMT+
   ENDLESS-SLEEP$ STMT+
   STMT$ ;

: OWN-CANCEL-CASES ( -- )
   s" the owner's own CANCEL returns once its statement's result has arrived" T-LABEL
   OPEN {: c :}
   c ENDLESS-SLEEP$ SEND
   c PENDING-SOCKET {: socket:fd :}
   c TIME:FOREVER PG:CANCEL
   c RESULT-POLL OUTCOME-TAG TAG-FAILED T=
   FAILED-SQLSTATE$ s" 57014" T$= CLEAR
   c s" select 1" EXEC-TAG TAG-ROWS T=
   s" the owner's CANCEL stops a script whose first result has arrived" T-LABEL
   c SENT-THEN-SLEEP$ SEND-SCRIPT
   socket AIO:READABLE AWAIT-READY
   c TIME:FOREVER PG:CANCEL
   c RESULT-POLL OUTCOME-TAG TAG-FAILED T=
   FAILED-SQLSTATE$ s" 57014" T$= CLEAR
   c PG:CLOSE ;


variable WAKE-READ-AT
variable WAKE-READ-TAG
variable WAKE-SENT
TASK:MIN-STACK TASK:TASK WAKE-WORKER

\ A 10 s interval parts a CANCEL the read wakes from one left to its interval.
10000 constant WAKE-REPEAT-MS
WAKE-REPEAT-MS 2 / constant WAKE-MS

: WAKE-TAKE ( PG:result -- )
   mono-ns WAKE-READ-AT atomic!
   HAND-HELD OUTCOME-TAG WAKE-READ-TAG atomic! CLEAR ;

\ The owner sends, then reads its cancelled statement once the main thread's
\ CANCEL has parked; until the main thread sees it sleep, it reads a
\ statement that returned at once.
: WAKE-READ ( -- )
   OPEN {: c :}
   c 0 CROSS-CONN !
   c BACKEND CROSS-BACKEND atomic!
   c ENDLESS-SLEEP$ SEND
   1 WAKE-SENT atomic!
   [: HELD-END atomic@ HELD-PASSED = if true else c ['] WAKE-TAKE HELD-ENDED? then ;]
   TEST-WAIT:POLL
   WAKE-READ-AT atomic@ 0= if TEST-WAIT:MAIN-PARKS c RESULT-POLL WAKE-TAKE then
   c PG:CLOSE
   0 TASK:RETURN ;

: WAKE-CASE ( -- )
   s" the owner's read of its cancelled statement wakes the parked CANCEL" T-LABEL
   0 WAKE-SENT atomic!
   0 WAKE-READ-AT atomic!
   HELD-RESET
   ['] WAKE-READ WAKE-WORKER TASK:ACTIVATE
   WAKE-SENT 1 WAKE-WORKER TEST-WAIT:FOR-CELL
   OPEN {: w :}
   [: w CROSS-BACKEND atomic@ SLEEPING? ;] AWAIT-HANDED
   w PG:CLOSE
   0 CROSS-CONN @ TIME:FOREVER PG:CANCEL
   mono-ns {: cancelled:n :}
   WAKE-WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   WAKE-READ-TAG atomic@ TAG-FAILED T=
   cancelled WAKE-READ-AT atomic@ - TIME:NS-PER-MS /
   WAKE-MS < TTRUE ;

\ The handler holds the cancelled statement's result a second, so it arrives
\ after the owner's own CANCEL has dispatched and parked.
: HELD-SLEEP$ ( -- str )
   s" do $$ begin perform pg_sleep('infinity'); exception when query_canceled then perform pg_sleep(1); raise; end $$" ;

: OWN-WAKE-CASE ( -- )
   s" the owner's own CANCEL returns once its socket brings the result" T-LABEL
   OPEN {: c :}
   c BACKEND {: pid:n :}
   c HELD-SLEEP$ SEND
   OPEN {: w :}
   c [: w pid SLEEPING? ;] AWAIT-HELD
   w PG:CLOSE
   mono-ns {: began:n :}
   c TIME:FOREVER PG:CANCEL
   began ELAPSED-MS WAKE-MS < TTRUE
   c RESULT-POLL OUTCOME-TAG TAG-FAILED T=
   FAILED-SQLSTATE$ s" 57014" T$= CLEAR
   c PG:CLOSE ;

: WAKE-CASES ( -- )
   CANCEL-REPEAT-MS @ {: was:n :}
   WAKE-REPEAT-MS CANCEL-REPEAT-MS !
   [: WAKE-CASE OWN-WAKE-CASE ;] [: was CANCEL-REPEAT-MS ! ;] finally ;


256 constant PIPE-MSG-CAP
PIPE-MSG-CAP BUFFER: PIPE-MSG

\ A frontend message's type, its body read and dropped.
: PEER-MESSAGE ( TCP4:connection -- n ) {: peer :}
   peer PIPE-MSG 5 READ-PEER
   PIPE-MSG c@ {: kind:n :}
   PIPE-MSG 1 + BE:U32@ 4 - {: len:n :}
   len PIPE-MSG-CAP > if E-CAPACITY throw then
   len 0 > if peer PIPE-MSG len READ-PEER then
   kind ;

: SKIP-STARTUP ( TCP4:connection -- ) {: peer :}
   peer PIPE-MSG 4 READ-PEER
   PIPE-MSG BE:U32@ 4 - {: len:n :}
   len PIPE-MSG-CAP > if E-CAPACITY throw then
   peer PIPE-MSG len READ-PEER ;

\ Records the type of every message after the startup packet up to Terminate.
: PEER-KINDS ( TCP4:connection -- ) {: peer :}
   peer SKIP-STARTUP
   SEEN-RESET
   begin peer PEER-MESSAGE dup SEEN-C+ $58 = until ;

\ The peer answers nothing after the handshake, so the pipeline ends at its
\ deadline and closes the connection, whose Terminate ends what the peer reads.
: PIPE-PEER-CASES ( -- )
   s" a pipeline sends every statement, then one Sync and no Flush" T-LABEL
   FILL-KEYED
   LISTENER {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c BOUND-MS >MS DEADLINE!
   STATEMENTS {: v :}
   v s" select 1" SQL+
   v s" select 2" SQL+
   [: c v PIPE-RUN ;] E-DEADLINE TTHROWSQ
   v FREE-STATEMENTS
   s" a pipeline cut before its Sync's result closes the connection" T-LABEL
   c PG:LIVE? TFALSE
   peer PEER-KINDS
   SEEN$ s" PBDEPBDESX" T$=
   peer CLOSE-PEER
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

1 TYPED-BUFFER PIPE-PEER TCP4:connection

\ The peer reads a pipeline up to its Sync, then closes with every result
\ outstanding.
: CLOSE-AT-SYNC ( -- )
   0 PIPE-PEER @ {: peer :}
   peer SKIP-STARTUP
   begin peer PEER-MESSAGE $53 = until
   peer TCP4:CLOSE STATUS-ERRNO TASK:RETURN ;

: PEER-CONNECTED ( TCP4:listener -- PG:connection TCP4:connection )
   {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c peer ;

\ libpq writes a pipeline's queued messages once they pass 64 KiB.
65536 constant PIPE-FLUSH-BYTES

\ A statement libpq writes at its send, before any Sync.
: LONG-SELECT$ ( -- str )
   STMT-RESET
   s" select 1 -- " STMT+
   PIPE-FLUSH-BYTES 0 ?do $78 STMT-C+ loop
   STMT$ ;

\ libpq takes its first write to a closed peer as sent and fails the next: a
\ long statement's own flush, and a pipeline's second long statement.
: SEND-LONG ( PG:connection -- PG:connection )
   dup LONG-SELECT$ SEND ;

: FAILED-SEND-CASES ( -- )
   s" a failed send throws E-LOST and closes the connection" T-LABEL
   FILL-KEYED
   LISTENER {: lis :}
   lis PEER-CONNECTED {: c peer :}
   peer CLOSE-PEER
   RESULTS-IN-USE {: before:n :}
   c [: SEND-LONG ;] catch {: held code:n :}
   code E-LOST T=
   c PG:LIVE? TFALSE
   s" a failed send gives back its result" T-LABEL
   RESULTS-IN-USE before T=
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

\ Wider than the loopback socket holds while its peer reads nothing, so libpq
\ still holds the statement's tail when CLOSE runs.
16777216 constant UNSENT-U
TYPED-VARIABLE UNSENT-SQL ^VEC:vector<u8>

: UNSENT! ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" select 1 -- " v VEC:APPEND
   STMT-RESET
   PIPE-FLUSH-BYTES 0 ?do $78 STMT-C+ loop
   UNSENT-U PIPE-FLUSH-BYTES / 0 ?do STMT$ v VEC:APPEND loop
   v UNSENT-SQL ! ;

\ The owner's side: a statement libpq cannot finish sending, then CLOSE.
: CLOSE-UNSENT ( -- )
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   c POLL-CONNECTED drop
   c UNSENT-SQL @ VEC:BYTES SEND
   c PG:CLOSE
   0 TASK:RETURN ;

65536 constant SINK-CAP
SINK-CAP BUFFER: SINK-BYTES

\ The bytes the peer reads up to the end of the stream.
: READ-TO-END ( TCP4:connection -- n ) {: peer :}
   0 begin
      peer SINK-BYTES SINK-CAP TCP4:TRANSFER-BYTES TCP4:READ
      MATCH TCP4:read-result
         data OF BUF:BLEN>N + false ENDOF
         closed OF BUF:BLEN>N + true ENDOF
         failed OF TCP4:ERRNO>N drop E-EXEC throw ENDOF
      ;MATCH
   until ;

\ The peer reads nothing until CLOSE has ended. Reading the connection would
\ send libpq's rest of the statement, which a backend would then run.
: UNSENT-CANCEL-CASES ( -- )
   s" CLOSE cuts off a statement libpq has not finished sending" T-LABEL
   FILL-KEYED UNSENT!
   LISTENER {: lis :}
   ['] CLOSE-UNSENT SILENT-WORKER TASK:ACTIVATE
   lis ACCEPT-PEER {: peer :}
   peer KEYED-BYTES KEYED-LEN >str PEER-WRITE
   lis TAKE-CANCEL
   lis CANCEL-QUEUED? dup TFALSE if lis peer ANSWER-CANCEL then
   SILENT-JOIN
   peer SKIP-STARTUP
   peer PIPE-MSG 5 READ-PEER
   PIPE-MSG c@ $50 T=
   PIPE-MSG 1 + BE:U32@ 4 - {: len:n :}
   peer READ-TO-END len < TTRUE
   peer CLOSE-PEER
   UNSENT-SQL @ VEC:DELETE
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

: PIPE-LOST-CASES ( -- )
   FILL-KEYED
   LISTENER {: lis :}
   s" a pipeline whose peer closes with three results outstanding is E-LOST" T-LABEL
   RESULTS-IN-USE {: before:n :}
   lis PEER-CONNECTED {: c peer :}
   peer 0 PIPE-PEER !
   ['] CLOSE-AT-SYNC SILENT-WORKER TASK:ACTIVATE
   THREE-SELECTS {: v :}
   [: c v PIPE-RUN ;] E-LOST TTHROWSQ
   SILENT-JOIN
   v FREE-STATEMENTS
   SEEN$ s" " T$=
   c PG:LIVE? TFALSE
   s" a pipeline its peer cut gives back every result" T-LABEL
   RESULTS-IN-USE before T=
   s" a send failing before the Sync is E-LOST" T-LABEL
   lis PEER-CONNECTED {: d cut :}
   cut CLOSE-PEER
   LONG-SELECT$ {: long:str :}
   STATEMENTS {: w :}
   w long SQL+
   w long SQL+
   w s" select 3" SQL+
   [: d w PIPE-RUN ;] E-LOST TTHROWSQ
   w FREE-STATEMENTS
   d PG:LIVE? TFALSE
   s" a pipeline whose send failed gives back every result" T-LABEL
   RESULTS-IN-USE before T=
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;

: ROLLBACK-HELD ( -- )
   LISTENER-CONNINFO$ s" " CONNECT MATCH PG:connect-result
      connected OF dup 0 EXIT-CONN ! ROLLBACK ENDOF
      rejected OF drop E-CONNECT throw ENDOF
   ;MATCH
   0 TASK:RETURN ;

\ ROLLBACK sends its bytes only after its entry tests, so a halt after the first
\ byte arrives lands in its wait.
: ROLLBACK-HALT-CASES ( -- )
   s" a halt while ROLLBACK waits leaves its connection to its owner" T-LABEL
   FILL-PEER
   \ ReadyForQuery's status T puts the session inside a transaction.
   $54 PEER-BYTES 14 + c!
   LISTENER {: lis :}
   ['] ROLLBACK-HELD EXIT-WORKER TASK:ACTIVATE
   lis ACCEPT-PEER {: peer :}
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T=
   peer SKIP-STARTUP
   peer PEER-BYTES STARTUP-LEN >str PEER-WRITE
   peer STARTUP-BYTES 1 READ-PEER
   EXIT-WORKER TASK:HALT
   EXIT-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF drop ENDOF
   ;MATCH
   EXIT-LIVE @ TTRUE
   peer TCP4:CLOSE STATUS-ERRNO 0 T= ;


\ libpq can build no cancel without the key, so CLOSE must not try one.
: KEYLESS-CLOSE-CASES ( -- )
   s" CLOSE with a statement in flight sends no cancel where no cancel key came" T-LABEL
   FILL-PEER
   CONNS-IN-USE {: conns:n :}
   LISTENER {: lis :}
   LISTENER-CONNINFO$ s" " CONNECT-START {: c :}
   lis ACCEPT-PEER {: peer :}
   peer PEER-BYTES STARTUP-LEN >str PEER-WRITE
   c POLL-CONNECTED drop
   c s" select 1" SEND
   [: c PG:CLOSE ;] catch 0 T=
   CONNS-IN-USE conns T=
   peer CLOSE-PEER
   lis TCP4:CLOSE-LISTENER STATUS-ERRNO 0 T= ;


\ CLOSE frees an unscoped token's slot at once, so the next query takes it and
\ only the generation tells the stale token from the live result there. A CLEAR
\ that returned would have cleared that live result.
: CLEAR-REUSED ( PG:connection PG:connection -- PG:connection PG:connection )
   {: gone other :}
   gone s" select 1" POLL-EXEC
   gone PG:CLOSE
   other s" select 2" POLL-EXEC
   swap CLEAR
   1 CLEAR-RETURNED !
   CLEAR
   gone other ;


: REUSE-CASES ( -- )
   OPEN {: fresh :}
   s" a stale token is E-CLEARED after a later query reuses its slot" T-LABEL
   0 CLEAR-RETURNED !
   OPEN fresh [: CLEAR-REUSED ;] catch {: gone kept code:n :}
   code E-CLEARED T=
   CLEAR-RETURNED @ 0 T=
   fresh PG:CLOSE ;


: NOTIFY-NOW ( PG:connection -- PG:connection )
   dup 0 >MS NOTIFIED? drop ;

: NOTIFY-LONG ( PG:connection -- PG:connection )
   dup TIME:FOREVER NOTIFIED? drop ;

: NOTIFY-IN-TX ( PG:connection -- PG:connection )
   dup [: NOTIFY-NOW ;] WITH-TRANSACTION ;

: REJECTS ( PG:connection [ PG:connection -- PG:connection ] n -- )
   {: c body want:n :}
   c body catch {: stale code:n :}
   code want T= ;

\ The worker waits on its own connection, which its cleanup closes. It answers
\ only after the wait, so a halt inside the wait leaves it no result.
1 TYPED-BUFFER NOTE-CONN PG:connection
variable NOTE-STARTED
TASK:MIN-STACK TASK:TASK NOTE-WORKER

: NOTE-CLEAN ( -- )
   0 NOTE-CONN @ PG:LIVE? if 0 NOTE-CONN @ PG:CLOSE then ;

: NOTE-WAIT ( -- )
   OPEN dup 0 NOTE-CONN !
   dup s" listen pqtnote" EXEC-OK
   1 NOTE-STARTED atomic!
   TIME:FOREVER NOTIFIED? drop
   0 TASK:RETURN ;


: NOTE-HALT-CASES ( -- )
   s" a halt ends a task waiting for a notification" T-LABEL
   0 NOTE-STARTED !
   ['] NOTE-CLEAN NOTE-WORKER TASK:AT-EXIT
   ['] NOTE-WAIT NOTE-WORKER TASK:ACTIVATE
   NOTE-STARTED 1 NOTE-WORKER TEST-WAIT:FOR-CELL
   NOTE-WORKER TASK:HALT
   NOTE-WORKER TASK:JOIN MATCH result
      ok OF drop E-EXEC throw ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   0 NOTE-CONN @ PG:LIVE? TFALSE ;

create PATH-BUF PATH-CAP allot          \ the stderr capture file's path
variable PATH-U

: PATH$ ( -- str )  PATH-BUF PATH-U @ >str ;

: PATH-MAKE ( -- )
   s" pg-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" PATH-BUF FS:JOIN-PATH PATH-U ! ;



\ A listening session receives its own NOTIFY before the statement's
\ ReadyForQuery, so libpq holds it when the statement returns. Both of b's
\ notifications commit in one implicit transaction, so the listener's backend
\ sends them together and one wait sees both.
: NOTIFY-CASES ( -- )
   OPEN {: a :}
   OPEN {: b :}
   a s" listen pqtnote" EXEC-OK
   s" a wait of 0 ms takes a notification libpq already holds" T-LABEL
   a s" notify pqtnote, 'self'" EXEC-OK
   a 0 >MS NOTIFIED? TTRUE
   s" a wait of 0 ms with nothing sent answers false" T-LABEL
   a 0 >MS NOTIFIED? TFALSE
   s" a negative wait reads only what has arrived, as 0 does" T-LABEL
   a s" notify pqtnote, 'self'" EXEC-OK
   a -1 >MS NOTIFIED? TTRUE
   a -1 >MS NOTIFIED? TFALSE
   s" a wait without end answers a notification committed later" T-LABEL
   mono-ns {: sent:n :}
   b s" select pg_notify('pqtnote', 'late') from pg_sleep(0.1)" SEND
   a TIME:FOREVER NOTIFIED? TTRUE
   sent ELAPSED-MS 100 >= TTRUE
   b RESULT-POLL CLEAR
   s" a notification ends a wait bound past one poll's, which takes every one queued" T-LABEL
   b s" notify pqtnote, 'one'; notify pqtnote, 'two'"
   [: OUTCOME-TAG TAG-OK T= ;] WITH-SCRIPT
   a TIME:FOREVER NOTIFIED? TTRUE
   a 0 >MS NOTIFIED? TFALSE
   s" a wait with nothing sent answers false once its time is up" T-LABEL
   mono-ns {: idle:n :}
   a BOUND-MS >MS NOTIFIED? TFALSE
   idle ELAPSED-MS BOUND-MS >= TTRUE
   s" a wait in a transaction, failed or not, or with a statement pending is rejected" T-LABEL
   a [: NOTIFY-IN-TX ;] E-TRANSACTION REJECTS
   a IDLE? TTRUE
   a s" begin" EXEC-OK
   a [: NOTIFY-NOW ;] E-TRANSACTION REJECTS
   a s" select 1/0" EXEC-TAG TAG-FAILED T=
   a [: NOTIFY-NOW ;] E-TRANSACTION REJECTS
   a s" rollback" EXEC-OK
   a s" select 1" SEND
   a [: NOTIFY-NOW ;] E-STATEMENT REJECTS
   a RESULT-POLL CLEAR
   a PG:LIVE? TTRUE
   s" a wait on a lost connection closes it and is E-LOST" T-LABEL
   b a BACKEND TERMINATE
   a [: NOTIFY-LONG ;] E-LOST REJECTS
   a PG:LIVE? TFALSE
   s" a wait on a closed connection is rejected" T-LABEL
   b PG:CLOSE
   b [: NOTIFY-NOW ;] E-HANDLE REJECTS
   NOTE-HALT-CASES ;


$100 constant HEARD-CAP
HEARD-CAP BUFFER: HEARD
variable HEARD-U

: HEARD+ ( str -- ) {: s:str :}
   HEARD-U @ s STR:LEN + HEARD-CAP > if E-CAPACITY throw then
   s STR:DATA HEARD HEARD-U @ + s STR:LEN BYTE-COPY
   HEARD-U @ s STR:LEN + HEARD-U ! ;

\ Each pair lands as `channel=payload;`.
: HEAR ( str str -- ) {: cs:str ps:str :}
   cs HEARD+ s" =" HEARD+ ps HEARD+ s" ;" HEARD+ ;

\ b's three notifications commit in one implicit transaction, so a's backend
\ sends them together and one wait takes all three.
: NOTIFIED-CASES ( -- )
   OPEN {: a :}
   OPEN {: b :}
   a s" listen pqtjob" EXEC-OK
   a s" listen pqtview" EXEC-OK
   s" NOTIFIED hands each channel and payload over in order" T-LABEL
   0 HEARD-U !
   b s" notify pqtjob, '17'; notify pqtview, 'p2'; notify pqtjob, ''"
   [: OUTCOME-TAG TAG-OK T= ;] WITH-SCRIPT
   a TIME:FOREVER [: HEAR ;] NOTIFIED TTRUE
   HEARD HEARD-U @ >str s" pqtjob=17;pqtview=p2;pqtjob=;" T$=
   a PG:CLOSE
   b PG:CLOSE ;


: ENDED-NOW ( PG:connection -- PG:connection )
   dup ENDED? drop ;

\ b's lock keeps a's statement pending, which gives a's socket; b's notify then
\ arrives there with a idle, so ENDED? is the read that takes it.
: ENDED-CASES ( -- )
   OPEN {: a :}
   OPEN {: b :}
   s" an idle open connection has not ended and runs a statement" T-LABEL
   a ENDED? TFALSE
   a s" select 1" EXEC-TAG TAG-ROWS T=
   s" a pending connection is rejected" T-LABEL
   b s" select pg_advisory_lock(987655)" EXEC-TAG TAG-ROWS T=
   a s" select pg_advisory_xact_lock(987655)" SEND
   a PENDING-SOCKET {: socket:fd :}
   a [: ENDED-NOW ;] E-STATEMENT REJECTS
   b s" select pg_advisory_unlock(987655)" EXEC-TAG TAG-ROWS T=
   a RESULT-POLL OUTCOME-TAG TAG-ROWS T= CLEAR
   s" a notification ENDED? reads stays for NOTIFIED?" T-LABEL
   a s" listen pqtended" EXEC-OK
   b s" notify pqtended" EXEC-OK
   socket AIO:READABLE AWAIT-READY
   a ENDED? TFALSE
   a 0 >MS NOTIFIED? TTRUE
   s" a connection the server ended has ended and is closed" T-LABEL
   b a BACKEND TERMINATE
   \ The backend leaves pg_stat_activity before its socket closes.
   [: a ENDED? ;] TEST-WAIT:POLL
   a PG:LIVE? TFALSE
   b PG:CLOSE ;


variable ALL-LINES
variable BARE-LINES
variable WARN-LINES


\ The whole file read into v, valid until v's next read.
: FILE$ ( ^VEC:vector<u8> -- str ) {: v:^ :}
   PATH$ FS:FILE-SIZE {: size:n :}
   v 0 VEC:RESIZE
   v size VEC:ENSURE-N
   v VEC:BYTES {: buf:str :}
   PATH$ buf STR:DATA buf STR:LEN FS:READ-ALL size T=
   v VEC:BYTES ;


\ libpq's default notice processor writes the message as is.
: BARE? ( str -- bool ) {: s:str :}
   s s" FATAL:" STR:STARTS-WITH?
   s s" NOTICE:" STR:STARTS-WITH? or
   s s" WARNING:" STR:STARTS-WITH? or ;


: PG-WARN? ( str -- bool ) {: s:str :}
   s STR:LEN DATE:TIME-LEN < if false exit then
   s STR:DATA DATE:TIME-LEN + s STR:LEN DATE:TIME-LEN - >str s"  warn pg: WARNING:  w" STR:= ;


: LINE-COUNT ( str -- ) {: s:str :}
   s STR:LEN 0= if exit then
   1 ALL-LINES +!
   s BARE? if 1 BARE-LINES +! then
   s PG-WARN? if 1 WARN-LINES +! then ;


: LINES-COUNT ( str -- ) {: at:str :}
   0 ALL-LINES !  0 BARE-LINES !  0 WARN-LINES !
   0 begin
      at swap STR:LF swap STR:SPLIT-NEXT
   while
      >r LINE-COUNT r>
   repeat
   drop drop ;


: RAISES ( PG:connection -- )
   s" DO $$ BEGIN RAISE NOTICE 'n'; RAISE INFO 'i'; RAISE WARNING 'w'; END $$"
   EXEC-OK ;


\ The terminated backend's FATAL reaches a while it is idle, so the wait's
\ PQnotifies hands it to libpq's notice processor.
: NOTICE-CASES ( -- )
   OPEN {: a :}
   OPEN {: b :}
   s" a FATAL read while idle is no line" T-LABEL
   b a BACKEND TERMINATE
   PATH-MAKE
   PATH$ STDERR:CAPTURE
   [: a [: NOTIFY-LONG ;] E-LOST REJECTS  b RAISES ;]
   [: STDERR:;CAPTURE ;] finally
   a PG:LIVE? TFALSE
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v FILE$ LINES-COUNT ;] [: v VEC:DELETE ;] finally
   BARE-LINES @ 0 T=
   s" a WARNING is one warn line; NOTICE and INFO add none" T-LABEL
   WARN-LINES @ 1 T=
   ALL-LINES @ 1 T=
   b PG:CLOSE ;


: ABANDON-KEEP ( PG:connection -- PG:connection )
   dup PG:ABANDON ;


\ ABANDON sends no cancel, so only the closed socket can end the insert while w
\ holds the lock; g, outside w's transaction, sees the backend go.
: ABANDON-CASES ( -- )
   s" a blocked statement whose client closed ends while the lock is held" T-LABEL
   OPEN {: w :}
   OPEN {: g :}
   w s" drop table if exists pqtabandon" EXEC-OK
   w s" create table pqtabandon (id int)" EXEC-OK
   w s" begin" EXEC-OK
   w s" lock table pqtabandon in exclusive mode" EXEC-OK
   OPEN {: c :}
   c BACKEND {: backend:n :}
   c s" insert into pqtabandon values (1)" SEND
   c g backend AWAIT-HELD-LOCK
   c PG:ABANDON
   c PG:LIVE? TFALSE
   g backend CHECKED-MS GONE-WITHIN? TTRUE
   w s" rollback" EXEC-OK
   w s" select count(*) from pqtabandon" [: 0 >ROW 0 >COL INT 0 T= ;] WITH-RESULT
   w s" drop table pqtabandon" EXEC-OK
   s" abandon of a closed handle is E-HANDLE" T-LABEL
   c [: ABANDON-KEEP ;] catch {: stale code:n :}
   code E-HANDLE T=
   g PG:CLOSE
   w PG:CLOSE ;


\ The role the password cases sign in as, <database>_pw: a role is the
\ server's, so the run's database names it.
TYPED-VARIABLE PW-ROLE ^VEC:vector<u8>

: PW-ROLE! ( PG:connection -- ) {: c :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   c s" select current_database()"
   [: 0 >ROW 0 >COL TEXT$ v VEC:APPEND ;] WITH-RESULT
   s" _pw" v VEC:APPEND
   v PW-ROLE ! ;


\ Longer than a fresh call arena, so staging it grows the arena, and a
\ space every 13 bytes, which a conninfo value would have to quote.
5000 constant PW-LEN
PW-LEN BUFFER: PW-RIGHT

: PW-BYTE ( n -- u8 )
   13 mod dup 12 = if drop $20 else $61 + then >U8 ;

: PW-RIGHT! ( -- )
   PW-LEN 0 ?do i PW-BYTE PW-RIGHT i + c! loop ;

PW-RIGHT!

: PW-RIGHT$ ( -- str )   PW-RIGHT PW-LEN >str ;
: PW-WRONG$ ( -- str )   s" pgtest-pw-wrong" ;


: SIGNED-IN? ( PG:connect-result -- bool )
   MATCH PG:connect-result
      connected OF PG:CLOSE true ENDOF
      rejected OF drop false ENDOF
   ;MATCH ;


: PW-CONNINFO+ ( -- )
   SB-RESET CONNINFO$ SB-APPEND s"  user=" SB-APPEND PW-ROLE @ VEC:BYTES SB-APPEND ;


: PW-CONNINFO$ ( -- str )
   PW-CONNINFO+ SB$ ;


: PW-HELD$ ( -- str )
   PW-CONNINFO+ s"  password=" SB-APPEND PW-WRONG$ SB-APPEND SB$ ;


\ The statement holds the whole password, past the string builder's room.
: ROLE-SQL ( ^VEC:vector<u8> -- ) {: v :}
   s" create role " v VEC:APPEND
   PW-ROLE @ VEC:BYTES v VEC:APPEND
   s"  login password '" v VEC:APPEND
   PW-RIGHT$ v VEC:APPEND
   s" '" v VEC:APPEND ;


: CREATE-ROLE ( PG:connection -- ) {: c :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}
   v ROLE-SQL
   [: c v VEC:BYTES EXEC-OK ;] [: v VEC:DELETE ;] finally ;


: PASSWORD-CASES ( PG:connection -- PG:connection ) {: c :}
   c PW-ROLE!
   c CREATE-ROLE
   s" a password argument signs in to a role that needs one" T-LABEL
   [: PW-CONNINFO$ PW-RIGHT$ CONNECT ;] CONNECT-WAITING SIGNED-IN? TTRUE
   s" a password argument overrides the one the conninfo holds" T-LABEL
   [: PW-HELD$ PW-RIGHT$ CONNECT ;] CONNECT-WAITING SIGNED-IN? TTRUE
   s" a wrong password argument is rejected and its text omits it" T-LABEL
   [: PW-CONNINFO$ PW-WRONG$ CONNECT ;] CONNECT-WAITING REJECTED$
   PW-WRONG$ STR:CONTAINS? TFALSE
   PW-ROLE @ VEC:DELETE
   c ;


\ Runs v held in c's session, statements unused for over ms closed.
: PREPARED-RUN ( PG:connection ^VEC:vector<PG:statement> n -- ) {: c v ms:n :}
   SEEN-RESET c v ms >MS [: SEEN ;] WITH-PREPARED-PIPELINE ;

: HELD-TEXT ( PG:connection str -- n ) {: c sql:str :}
   c PARAMS
   c sql TEXT+
   c s" select count(*)::int from pg_prepared_statements where statement = $1"
   SCALAR ;

\ pg_sleep outlasts a sweep's 0 ms by the clock's millisecond.
: IDLE-MS ( PG:connection -- )
   s" do $$ begin perform pg_sleep(0.01); end $$" EXEC-OK ;

: PREPARED-USE-CASES ( -- )
   s" a prepared pipeline holds each text once and plans it on every run" T-LABEL
   OPEN {: c :}
   STATEMENTS {: v :}
   v s" select $1::int + 1" 0 s" 4" TEXT-VALUE SQL1+
   v s" select 2" SQL+
   3 0 ?do c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r1r" T$= loop
   v FREE-STATEMENTS
   c PREPARED-COUNT 2 T=
   c s" select count(*)::int from pg_prepared_statements where generic_plans + custom_plans = 3"
   SCALAR 2 T=
   s" none is held after the session's reset, and a prepared pipeline holds it again" T-LABEL
   c RESET
   c PREPARED-COUNT 0 T=
   STATEMENTS {: w :}
   w s" select 2" SQL+
   c w 0 PREPARED-RUN SEEN$ s" 0r" T$=
   w FREE-STATEMENTS
   c PREPARED-COUNT 1 T=
   c PG:CLOSE
   s" two equal new texts in one flight share a name" T-LABEL
   OPEN {: d :}
   STATEMENTS {: u :}
   u s" select 7" SQL+
   u s" select 7" SQL+
   d u 0 PREPARED-RUN SEEN$ s" 0r1r" T$=
   u FREE-STATEMENTS
   d PREPARED-COUNT 1 T=
   d PG:CLOSE ;

\ The flight of the rejected text answers as WITH-PIPELINE's: the first two
\ statements run, the third is skipped and its Parse with it.
: REJECT-THREE ( -- ^VEC:vector<PG:statement> )
   STATEMENTS {: v :}
   v s" select 1" SQL+
   v s" select * from pqtnosuch" SQL+
   v s" select 3" SQL+
   v ;

: PREPARED-REJECT-CASES ( -- )
   s" a rejected Parse fails its statement as WITH-PIPELINE does and holds nothing" T-LABEL
   OPEN {: c :}
   REJECT-THREE {: v :}
   c v PIPE-RUN SEEN$ s" 1f" T$=
   c v 0 PREPARED-RUN SEEN$ s" 1f" T$=
   v FREE-STATEMENTS
   c PREPARED-COUNT 1 T=
   c s" select 1" HELD-TEXT 1 T=
   s" a statement whose Parse was skipped is parsed in a later flight" T-LABEL
   STATEMENTS {: w :}
   w s" select 3" SQL+
   c w 0 PREPARED-RUN SEEN$ s" 0r" T$=
   w FREE-STATEMENTS
   c PG:CLOSE ;

: PREPARED-SWEEP-CASES ( -- )
   s" a flight closes no text it binds" T-LABEL
   OPEN {: c :}
   STATEMENTS {: a :}
   a s" select 11" SQL+
   c a 0 PREPARED-RUN
   c IDLE-MS
   STATEMENTS {: b :}
   b s" select 11" SQL+
   b s" select 12" SQL+
   c b 0 PREPARED-RUN SEEN$ s" 0r1r" T$=
   c PREPARED-COUNT 2 T=
   s" a flight with a new Parse closes the statements unused for over ms" T-LABEL
   c IDLE-MS
   STATEMENTS {: d :}
   d s" select 13" SQL+
   c d 0 PREPARED-RUN SEEN$ s" 0r" T$=
   c PREPARED-COUNT 1 T=
   c s" select 13" HELD-TEXT 1 T=
   s" a closed text is parsed again" T-LABEL
   c b 0 PREPARED-RUN SEEN$ s" 0r1r" T$=
   c s" select 11" HELD-TEXT 1 T=
   s" a flight with no new Parse closes nothing" T-LABEL
   c PREPARED-COUNT {: held:n :}
   c IDLE-MS
   c a 0 PREPARED-RUN
   c PREPARED-COUNT held T=
   a FREE-STATEMENTS  b FREE-STATEMENTS  d FREE-STATEMENTS
   c PG:CLOSE ;

: PREPARED-HAND-CASES ( -- )
   s" each Parse a flight stages sweeps two held statements" T-LABEL
   OPEN {: c :}
   STATEMENTS {: a :}
   a s" select 41" SQL+  a s" select 42" SQL+  a s" select 43" SQL+
   a s" select 44" SQL+  a s" select 45" SQL+
   c a 0 PREPARED-RUN SEEN$ s" 0r1r2r3r4r" T$=
   c IDLE-MS
   STATEMENTS {: b :}
   b s" select 46" SQL+  b s" select 47" SQL+
   c b 0 PREPARED-RUN SEEN$ s" 0r1r" T$=
   c PREPARED-COUNT 3 T=
   a FREE-STATEMENTS  b FREE-STATEMENTS
   c PG:CLOSE ;


\ The name numbers the session gave, counted by the greatest one the server
\ holds.
: NAMES-GIVEN ( PG:connection -- n )
   s" select coalesce(max(substr(name, 3)::int), 0) from pg_prepared_statements"
   SCALAR ;

: PREPARED-SHARE-CASES ( -- )
   s" a flight of many statements sharing new texts parses each text once" T-LABEL
   OPEN {: c :}
   STATEMENTS {: v :}
   v s" select 21" SQL+
   v s" select 22" SQL+
   v s" select $1::int + 1" 0 s" 4" TEXT-VALUE SQL1+
   v s" select 21" SQL+
   v s" select 22" SQL+
   v s" select $1::int + 1" 0 s" 4" TEXT-VALUE SQL1+
   v s" select 21" SQL+
   v s" select 22" SQL+
   c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r1r2r3r4r5r6r7r" T$=
   v FREE-STATEMENTS
   c PREPARED-COUNT 3 T=
   c NAMES-GIVEN 3 T=
   c PG:CLOSE ;

: PREPARED-STALE-CASES ( -- )
   s" a held statement DEALLOCATE removed fails one flight, then parses again" T-LABEL
   OPEN {: c :}
   STATEMENTS {: v :}
   v s" select 31" SQL+
   c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   c s" deallocate all" EXEC-OK
   c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0f" T$=
   c PG-TEST:STALE-COUNT 1 T=
   c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   s" the name DEALLOCATE removed gets its Close" T-LABEL
   c PG-TEST:STALE-COUNT 0 T=
   c s" select 31" HELD-TEXT 1 T=
   v FREE-STATEMENTS
   s" a held statement whose Execute fails is parsed again on next use" T-LABEL
   STATEMENTS {: d :}
   d s" select 10 / $1::int" 0 s" 2" TEXT-VALUE SQL1+
   c d TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   STATEMENTS {: z :}
   z s" select 10 / $1::int" 0 s" 0" TEXT-VALUE SQL1+
   c z TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0f" T$=
   c PG-TEST:STALE-COUNT 1 T=
   c d TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   c PG-TEST:STALE-COUNT 0 T=
   c PREPARED-COUNT 2 T=
   c s" select 10 / $1::int" HELD-TEXT 1 T=
   s" a stale name outlasts a flight that leaves before its Close is read" T-LABEL
   c z TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0f" T$=
   STATEMENTS {: h :}
   h s" select $1::text" 0 BIG$ STR:DATA MEM-MAX-N 1- >str TEXT-VALUE SQL1+
   [: c h TIME:FOREVER MS>N PREPARED-RUN ;] E-CAPACITY TTHROWSQ
   c PG-TEST:STALE-COUNT 1 T=
   c d TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   c PG-TEST:STALE-COUNT 0 T=
   d FREE-STATEMENTS  z FREE-STATEMENTS  h FREE-STATEMENTS
   c PG:CLOSE ;

\ SEEN, then the first letter of the type the row names.
: TYPE-SEEN ( PG:origin PG:result -- PG:result )
   SEEN  0 >ROW 0 >COL TEXT$ STR:DATA c@ SEEN-C+ ;

: PREPARED-TYPE-CASES ( -- )
   s" one text with two parameter types is two held statements, each of its type" T-LABEL
   OPEN {: c :}
   STATEMENTS {: v :}
   v s" select pg_typeof($1)::text" 23 s" 4" TEXT-VALUE SQL1+
   v s" select pg_typeof($1)::text" 25 s" 4" TEXT-VALUE SQL1+
   2 0 ?do
      SEEN-RESET c v TIME:FOREVER [: TYPE-SEEN ;] WITH-PREPARED-PIPELINE
      SEEN$ s" 0ri1rt" T$=
   loop
   v FREE-STATEMENTS
   c PREPARED-COUNT 2 T=
   c s" select pg_typeof($1)::text" HELD-TEXT 2 T=
   c PG:CLOSE
   s" a prepared flight with no statements sends nothing, not even a stale Close" T-LABEL
   OPEN {: d :}
   d s" create temp table kt (a int)" EXEC-OK
   STATEMENTS {: w :}
   w s" select * from kt" SQL+
   d w TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   d s" alter table kt add column b int" EXEC-OK
   d w TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0f" T$=
   STATEMENTS {: e :}
   d e TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" " T$=
   d PREPARED-COUNT 1 T=
   s" the next prepared flight with statements closes the stale name" T-LABEL
   d w TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   d PREPARED-COUNT 1 T=
   w FREE-STATEMENTS  e FREE-STATEMENTS
   d PG:CLOSE ;

: SEEN-ABORTED ( PG:origin PG:result -- PG:result )
   SEEN  FAILED-SQLSTATE$ s" 25P02" T$= ;

: PREPARED-ABORT-CASES ( -- )
   s" a Parse in a failed transaction holds nothing; after ROLLBACK it parses again" T-LABEL
   OPEN {: c :}
   STATEMENTS {: a :}
   a s" begin" SQL+
   a s" select 1 / 0" SQL+
   c a PIPE-RUN SEEN$ s" 1f" T$=
   a FREE-STATEMENTS
   STATEMENTS {: v :}
   v s" select 51" SQL+
   SEEN-RESET c v TIME:FOREVER [: SEEN-ABORTED ;] WITH-PREPARED-PIPELINE
   SEEN$ s" 0f" T$=
   c s" rollback" EXEC-OK
   c PREPARED-COUNT 0 T=
   c v TIME:FOREVER MS>N PREPARED-RUN SEEN$ s" 0r" T$=
   c s" select 51" HELD-TEXT 1 T=
   v FREE-STATEMENTS
   c PG:CLOSE ;


\ The skipped COMMIT leaves the transaction open and aborted.
: PIPE-ABORT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a pipeline hands over only its first failure, at its statement" T-LABEL
   c s" create temp table pipe_t (x int)" EXEC-OK
   STATEMENTS {: v :}
   v s" begin" SQL+
   v s" insert into pipe_t values (1 / 0)" SQL+
   v s" insert into pipe_t values (2)" SQL+
   v s" commit" SQL+
   c v PIPE-RUN
   v FREE-STATEMENTS
   SEEN$ s" 1f" T$=
   s" a pipeline's failed transaction takes a ROLLBACK, then a statement" T-LABEL
   c s" rollback" EXEC-OK
   c s" select count(*)::int from pipe_t" SCALAR 0 T=
   s" a pipeline that succeeds hands over every result in order" T-LABEL
   STATEMENTS {: w :}
   w s" insert into pipe_t values ($1)" 0 s" 3" TEXT-VALUE SQL1+
   w s" insert into pipe_t values ($1)" 23 NULL-VALUE SQL1+
   w s" select x from pipe_t" SQL+
   c w PIPE-RUN
   w FREE-STATEMENTS
   SEEN$ s" 0o1o2r" T$=
   c s" select count(*)::int from pipe_t where x = 3" SCALAR 1 T=
   c s" select count(*)::int from pipe_t where x is null" SCALAR 1 T=
   c ;


: PIPE-EMPTY-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a pipeline's empty and comment-only statements fail nothing" T-LABEL
   c s" create temp table pipe_e (x int)" EXEC-OK
   STATEMENTS {: v :}
   v s" insert into pipe_e values (1)" SQL+
   v s" -- nothing" SQL+
   v s" " SQL+
   v s" insert into pipe_e values (2)" SQL+
   c v PIPE-RUN
   v FREE-STATEMENTS
   SEEN$ s" 0o1o2o3o" T$=
   c s" select count(*)::int from pipe_e" SCALAR 2 T=
   c ;

: SEEN-UNIQUE ( PG:origin PG:result -- PG:result )
   SEEN
   FAILED-SQLSTATE$ s" 23505" T$=
   CONSTRAINT$ s" pipe_d_once" T$= ;


: PIPE-COMMIT-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a deferred constraint fails a pipeline's COMMIT, at its index" T-LABEL
   c s" create temp table pipe_d (x int constraint pipe_d_once unique deferrable initially deferred)" EXEC-OK
   STATEMENTS {: v :}
   v s" begin" SQL+
   v s" insert into pipe_d values (1)" SQL+
   v s" insert into pipe_d values (1)" SQL+
   v s" commit" SQL+
   SEEN-RESET
   c v [: SEEN-UNIQUE ;] WITH-PIPELINE
   v FREE-STATEMENTS
   SEEN$ s" 3f" T$=
   s" an implicit commit's failure is the Sync's" T-LABEL
   STATEMENTS {: w :}
   w s" insert into pipe_d values (2)" SQL+
   w s" insert into pipe_d values (2)" SQL+
   SEEN-RESET
   c w [: SEEN-UNIQUE ;] WITH-PIPELINE
   w FREE-STATEMENTS
   SEEN$ s" Sf" T$=
   c s" select count(*)::int from pipe_d" SCALAR 0 T=
   c ;


: PIPE-NUL-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a parameter libpq cannot take sends no statement" T-LABEL
   c s" create temp sequence pipe_n" EXEC-OK
   STATEMENTS {: v :}
   v s" select nextval('pipe_n')" SQL+
   v s" select $1::text" 0 S\" a\x00b" TEXT-VALUE SQL1+
   [: c v PIPE-RUN ;] E-FFI-NUL TTHROWSQ
   v FREE-STATEMENTS
   c s" select nextval('pipe_n')::int" SCALAR 1 T=
   c ;


: PIPE-COPY-CASES ( -- )
   RESULTS-IN-USE {: before:n :}
   s" a COPY in a pipeline is E-EXEC and closes the connection" T-LABEL
   OPEN {: c :}
   STATEMENTS {: v :}
   v s" copy (select 1) to stdout" SQL+
   [: c v PIPE-RUN ;] E-EXEC TTHROWSQ
   PG:REJECTED$ s" 0A000: COPY is not supported" T$=
   v FREE-STATEMENTS
   c PG:LIVE? TFALSE
   s" a COPY FROM STDIN after a statement in a pipeline is E-EXEC and closes the connection" T-LABEL
   OPEN {: d :}
   d s" create temp table pipe_copy (i int)" EXEC-OK
   STATEMENTS {: w :}
   w s" select 1" SQL+
   w s" copy pipe_copy from stdin" SQL+
   [: d w PIPE-RUN ;] E-EXEC TTHROWSQ
   w FREE-STATEMENTS
   d PG:LIVE? TFALSE
   s" a pipeline's COPY gives back every result" T-LABEL
   RESULTS-IN-USE before T= ;


: ONE-SEEN ( PG:origin PG:result -- PG:result )
   0 >ROW 0 >COL INT 1 T= SEEN ;

: STAGED-DROP-CASES ( PG:connection -- PG:connection ) {: c :}
   s" a pipeline drops the parameters and result form a rejection left staged" T-LABEL
   c PARAMS
   c s" kept" TEXT+
   c BINARY-RESULT
   [: c NUL-EMBEDDED drop ;] E-FFI-NUL TTHROWSQ
   STATEMENTS {: v :}
   v s" select 1" SQL+
   SEEN-RESET
   c v [: ONE-SEEN ;] WITH-PIPELINE
   v FREE-STATEMENTS
   SEEN$ s" 0r" T$=
   c s" select 1" SCALAR 1 T=
   c ;


: SERVER-CASES ( -- )
   OPEN
   DDL-CASES
   PASSWORD-CASES
   PIPE-ABORT-CASES
   PIPE-EMPTY-CASES
   PIPE-COMMIT-CASES
   PIPE-NUL-CASES
   PIPE-COPY-CASES
   STAGED-DROP-CASES
   PARAM-CASES
   TEXT-BOUNDARY-CASES
   BINARY-CASES
   F64-CASES
   BINARY-RESULT-CASES
   HELD-SPAN-CASES
   LONG-MESSAGE-CASES
   NESTED-SPAN-CASES
   REPORT-CASES
   CONTEXT-CASES
   ROLLBACK-CASES
   COMMIT-CASES
   ANSWER-CASES
   SOFT-FAIL-CASES
   OWN-END-CASES
   PLAIN-ROLLBACK-CASES
   LEFT-BODY-CASES
   UNIQUE-CASES
   BAD-COLUMN-CASES
   EMPTY-STATEMENT-CASES
   STATEMENT-BOUNDARY-CASES
   BIG-TEXT-CASES
   BIG-STATEMENT-CASES
   PARAM-COUNT-CASES
   PARAM-LENGTH-CASES
   MULTI-VIA-EXEC-CASES
   SCRIPT-OK-CASES
   SCRIPT-FAIL-CASES
   SCRIPT-TX-CASES
   SCRIPT-STAGED-CASES
   COPY-CASES
   SCOPE-CASES
   OWNER-CASES
   EXIT-CASES
   CANCEL-CASES
   CROSS-CANCEL-CASES
   UNREAD-CASES
   TX-HALT-CASES
   PIPE-HALT-CASES
   BODY-HALT-CASES
   PIPE-CANCEL-CASES
   ROLLBACK-HALT-CASES
   LOST-CONNECTION-CASES
   DEADLINE-CASES
   NOTIFY-CASES
   NOTIFIED-CASES
   ENDED-CASES
   NOTICE-CASES
   ABANDON-CASES
   PG:CLOSE
   CLOSE-CLEARS-CASES
   REUSE-CASES ;


\ A role's CONNECTION LIMIT answers 53300 for that role alone, so the case
\ makes a full room without filling the server every client shares.
TYPED-VARIABLE ROOM-INFO ^VEC:vector<u8>  \ conninfo of the case's role
variable ROOM-REFUSED                     \ rejections the role's opens met
variable ROOM-PID                         \ backend of the waiter's open
TASK:MIN-STACK TASK:TASK ROOM-WAITER

: ROOM-INFO! ( PG:connection -- ) {: c :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: role:^ :}
   c s" select current_database() || '_room'"
   [: 0 >ROW 0 >COL TEXT$ role VEC:APPEND ;] WITH-RESULT
   HEAP:ALLOCATOR VEC:NEW-BYTES {: sql:^ :}
   s" create role " sql VEC:APPEND
   role VEC:BYTES sql VEC:APPEND
   s"  login connection limit 1" sql VEC:APPEND
   c sql VEC:BYTES EXEC-OK
   sql VEC:DELETE
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   CONNINFO$ v VEC:APPEND
   s"  user=" v VEC:APPEND
   role VEC:BYTES v VEC:APPEND
   role VEC:DELETE
   v ROOM-INFO ! ;

: ROOM-CONNECT ( -- PG:connect-result )
   ROOM-INFO @ VEC:BYTES s" " CONNECT MATCH PG:connect-result
      connected OF PG-CONNECT--RESULT:CONNECTED ENDOF
      rejected OF 1 ROOM-REFUSED atomic-add drop PG-CONNECT--RESULT:REJECTED ENDOF
   ;MATCH ;

: ROOM-OPEN ( -- )
   [: ROOM-CONNECT ;] OPEN-WAITING {: c :}
   c BACKEND ROOM-PID !
   c PG:CLOSE
   0 TASK:RETURN ;

: ROOM-CASES ( -- )
   s" an open waits through a 53300 and opens once its holder closes" T-LABEL
   OPEN {: c :}
   c ROOM-INFO!
   c PG:CLOSE
   [: ROOM-CONNECT ;] OPEN-WAITING {: holder :}
   0 ROOM-REFUSED !  0 ROOM-PID !
   ['] ROOM-OPEN ROOM-WAITER TASK:ACTIVATE
   [: ROOM-REFUSED @ 0 > ;] TEST-WAIT:POLL
   holder PG:CLOSE
   ROOM-WAITER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   ROOM-PID @ 0 > TTRUE
   ROOM-INFO @ VEC:DELETE ;


\ The EXCHANGE table is spec/PgTable.tla whole, so the table
\ spec/PgFollows.tla ties to the model spec/Pg.tla is the code's; DRAIN-PIPE
\ is spec/PgPipeTable.tla, which spec/PgPipeFollows.tla ties to PgPipe.tla.
: TABLE-CASES ( -- )
   s" EXCHANGE is the table spec/PgTable.tla holds" T-LABEL
   s" src/lib/pg.f" s" EXCHANGE" s" Pg" TEST-FSM:TABLE-IS-MODEL
   s" DRAIN-PIPE is the table spec/PgPipeTable.tla holds" T-LABEL
   s" src/lib/pg.f" s" DRAIN-PIPE" s" PgPipe" TEST-FSM:TABLE-IS-MODEL ;


: MAIN ( -- )
   SCRIPT-ARGC 1 <> if
      s" pg-test: no conninfo argument; test/db/pg-cluster.f runs this file" EXIT-STATUS:USAGE die
   then
   TABLE-CASES
   PROGRESS-CASES
   RESULT-CAPACITY-CASES
   CONNECT-CASES OPTIONS-CASES ROOM-CASES
   REJECTION-TEXT-CASES EARLY-REJECTION-CASES MALFORMED-CASES
   CONNECT-TEXT-CASES CAPACITY-CASES GROWTH-CASES IDENTITY-CASES
   PREPARED-USE-CASES PREPARED-REJECT-CASES PREPARED-SWEEP-CASES
   PREPARED-HAND-CASES PREPARED-SHARE-CASES PREPARED-STALE-CASES
   PREPARED-TYPE-CASES PREPARED-ABORT-CASES
   HALT-CONNECT-CASES BROKEN-REPLY-CASES SILENT-CANCEL-CASES
   READY-PAST-CASES
   DROPPED-CANCEL-CASES LOST-CANCEL-CASES UNSENT-CANCEL-CASES OWN-CANCEL-CASES WAKE-CASES PIPE-PEER-CASES FAILED-SEND-CASES
   PIPE-LOST-CASES KEYLESS-CLOSE-CASES
   SERVER-CASES ;

T-RESET
MAIN
T-REPORT

;using
;package
