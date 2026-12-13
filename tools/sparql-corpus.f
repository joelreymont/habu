\ sparql-corpus.f - the SPARQL corpus, test/sparql/corpus/, compiled with
\ this tree's SPARQL:COMPILE into one JSONL set, with no server, and what
\ this tree changes against such a set, measured on a server.
\
\     bin/hb --load tools/sparql-corpus.f > SET
\     bin/hb --load test/db/pg-cluster.f -- tools/sparql-corpus.f -- SET [grown]
\
\ Run from the tree's root. Each NAME.rq there compiles over the corpus's
\ store, store.json, and the keys `{}`. The compile form prints one line
\ per statement, in byte order of name:
\     {"name":NAME,"q":Q,"sql":SQL,"params":[[OID,TEXT],...]}
\ or, where SPARQL:PARSE or SPARQL:COMPILE rejects it,
\     {"name":NAME,"q":Q,"rejected":MESSAGE}
\ NAME is the file's name without `.rq`, Q the first 16 hex digits of the
\ SHA-256 of its bytes, OID a parameter's type OID and TEXT its text, null
\ for NULL.
\
\ The measure form's arguments are pg-cluster's conninfo, SET, the
\ compile form's set from a reference tree, and `grown` where wanted:
\ SET is the base side, this tree's compile the new. One session first
\ reads current_database() and stops with a message unless it starts with
\ `habu_test_`, as the databases pg-cluster.f makes do: the tool writes
\ only such a database.
\ The session then opens a counter of its backend's
\ retired user-mode instructions on one CPU PMU, the backend pinned to
\ that PMU's CPUs where the host has a PMU per class of cores, and prints
\ `pid N` on stderr first, N the backend's pid. On-CPU time moves by a
\ tenth between runs on a loaded host and nearly doubles from one class
\ of cores to the other; the instructions a statement retires move with
\ neither. A counter the
\ kernel does not permit, or a failed pin, stops the run with its
\ message. The session then loads src/lib/sparql/runtime.sql,
\ test/sparql/corpus/fixture.sql and, where `grown`, grow.sql beside it,
\ vacuums and analyzes them, so autovacuum changes no page's visibility
\ or statistic mid-run, and sets
\ statement_timeout to 20 s and max_parallel_workers_per_gather to 0. A
\ name's statement is sent only where both sides compiled, their Q are
\ equal and their SQL or parameters differ: three executions per side,
\ base and new alternating, each after `NAME base` or `NAME new` on
\ stderr.
\ Counter: an execution runs BEGIN and a select of
\ pg_stat_get_xact_tuples_returned for every table and index of schema f
\ (a table's seq_tup_read, an index's idx_tup_read; idx_tup_fetch misses
\ index-only scans), reads the counter, runs the statement, reads the
\ counter again, then runs the select again and ROLLBACK. The counts are
\ the session's unflushed ones, which hold earlier transactions' too, so
\ a table's rows are the second select's count less the first's, its own
\ and its indexes'. rows is their sum over the tables, ins the least of a
\ side's executions, and the answer the SHA-256 of the result's head, its
\ boolean and its bindings sorted as JSON texts, or of the result's text
\ where it is not a SPARQL results JSON text.
\ Guard: a statement whose SQL nests more than 8 EXISTS, each counted by
\ the parentheses it opens outside quoted text, is sent only where its
\ family, the name less its `-K` suffix of digits K, is flat on that
\ side; else it is held, never sent. A family is flat on a side where
\ that side's FAMILY-4 and FAMILY-8, the new side's compiled from the
\ corpus and the base side's read from SET, each plan under EXPLAIN
\ (VERBOSE) and their plans' texts hold as many SubPlan ids referenced
\ more than once. A member absent, rejected or failing to plan leaves its
\ family not flat. Each family is planned once per side and run, and
\ `FAMILY base|new subplans=N4:N8` goes to stderr, `-` for a member
\ not planned, after a failed plan's SQLSTATE and message.
\ Outcome: a side's is the machine SIDE-OUTCOME, which FEED moves by one
\ input: the compile's (absent, rejected, compiled), the guard's (held,
\ passed), an execution's (ran) or a failed execution's class (timeout,
\ SQLSTATE 57014, else failed; its SQLSTATE and message go to stderr). A
\ side is sent only while cleared or ran. Compile and guard inputs come
\ before a side's first execution.
\ Criterion: a name is ok where the answers are equal, rows new <= base and
\ ins new <= base x 1.10; worse where any of those fails, base ran and new
\ did not, or new is held or rejected where base is not; unjudged where
\ base did not run, a side is absent or the Q differ, so nothing is sent.
\ Each name sent or judged prints
\     NAME VERDICT rows=B:N ins=B:N answer=same|differs
\ a side's outcome in place of a number it lacks, `-` where it compiled
\ but was not sent, answer `-` where a side did not run, then
\ `  TABLE=B:N` per table whose rows differ. The
\ last line is `ok=N worse=N unjudged=N held=N`, held counting the names a
\ side held. Any worse exits failure.

HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fd.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/adt/option.f
require src/lib/crypto/sha256.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/jsonl.f
require src/lib/pg.f
require src/lib/pg-parameter.f
require src/lib/sparql.f
require src/lib/sparql/store.f
require src/lib/perf.f
require src/lib/fsm.f

package SPARQL-CORPUS
private

: DIR$ ( -- str ) s" test/sparql/corpus/" ;
: STORE$ ( -- str ) s" test/sparql/corpus/store.json" ;
: SUFFIX$ ( -- str ) s" .rq" ;
: KEYS$ ( -- str ) s" {}" ;
10 constant NEWLINE
32 constant BLANK
16 constant DIGEST-DIGITS

: UNREAD ( str -- )
   s" sparql-corpus: cannot read " type type cr
   s" " EXIT-STATUS:NOINPUT die ;

: SLURP ( str ^ARENA:arena -- str )
   {: path:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   path text FS:READ-FILE+ 0= if path UNREAD then
   text VEC:BYTES ;

: PATH ( str ^ARENA:arena -- str )
   {: file:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   DIR$ out VEC:APPEND file out VEC:APPEND out VEC:BYTES ;

: DIGEST ( str ^ARENA:arena -- str )
   {: text:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: hex:^ :}
   text hex SHA256:HEX+
   hex VEC:BYTES STR:DATA DIGEST-DIGITS >str ;

: KEPT ( str ^ARENA:arena -- str )
   {: text:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   text out VEC:APPEND out VEC:BYTES ;

\ ---- a side

\ A statement as one tree has it: text is its SQL where it compiled, else
\ the rejection; seen marks a base side the new tree also holds.
STRUCTURE side DERIVE addr
   FIELD name str
   FIELD q str
   FIELD present bool
   FIELD compiled bool
   FIELD text str
   FIELD params ^VEC:vector<PG:parameter>
   FIELD seen bool
;STRUCTURE

: SIDE-INIT ( ^side ^ARENA:arena -- )
   {: s:^ a:^ :}
   s" " s SIDE-NAME !  s" " s SIDE-Q !  s" " s SIDE-TEXT !
   false s SIDE-PRESENT !  false s SIDE-COMPILED !  false s SIDE-SEEN !
   a ARENA:ALLOCATOR 0 [type] PG:parameter VEC:NEW s SIDE-PARAMS ! ;

: NEW-SIDE ( ^ARENA:arena -- ^side )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] side ALLOC:NEW {: s:^ :}
   s a SIDE-INIT s ;

\ ---- a line

: MEMBER ( ^JSON:writer str -- ^JSON:writer )
   {: w:^ k:str :}
   w JSON:WRITE-COMMA k JSON:WRITE-KEY ;

: STEM ( str -- str )
   {: file:str :}
   file 0 file STR:LEN SUFFIX$ STR:LEN - STR:SLICE ;

: OPENED ( ^side ^ARENA:arena -- ^JSON:writer )
   {: s:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR [type] JSON:writer ALLOC:NEW out JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" name" MEMBER s SIDE-NAME @ JSON:WRITE-STRING
   s" q" MEMBER s SIDE-Q @ JSON:WRITE-STRING ;

: CLOSED ( ^JSON:writer -- )
   JSON:WRITE-OBJECT-END JSON:WRITTEN$ type cr ;

: PARAM ( ^JSON:writer ^PG:parameter -- )
   {: w:^ p:^ :}
   p @ PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
   w JSON:WRITE-COMMA JSON:WRITE-ARRAY-START
   oid JSON:WRITE-U JSON:WRITE-COMMA
   value MATCH option
      none OF JSON:WRITE-NULL ENDOF
      some OF JSON:WRITE-STRING ENDOF
   ;MATCH
   JSON:WRITE-ARRAY-END drop ;

: COMPILED ( ^JSON:writer ^side -- ^JSON:writer )
   {: w:^ s:^ :}
   s SIDE-PARAMS @ {: params:^ :}
   w s" sql" MEMBER s SIDE-TEXT @ JSON:WRITE-STRING
   s" params" MEMBER JSON:WRITE-ARRAY-START
   params VEC:COUNT 0 ?do dup params i VEC:AT PARAM loop
   JSON:WRITE-ARRAY-END ;

: REJECTED ( ^JSON:writer ^side -- ^JSON:writer )
   {: w:^ s:^ :}
   w s" rejected" MEMBER s SIDE-TEXT @ JSON:WRITE-STRING ;

\ ---- a statement

\ Whether PARSE and COMPILE accepted the text.
: TRANSLATED ( str ^SPARQL:store ^VEC:vector<u8> ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> ^ARENA:arena -- bool bool )
   {: text:str store:^ msg:^ sql:^ params:^ a:^ :}
   a ARENA:ALLOCATOR [type] bool ALLOC:NEW {: ok:^ :}
   false ok !
   text msg [: drop ;]
   [: store KEYS$ sql params SPARQL:COMPILE ok ! ;] SPARQL:PARSE
   ok @ ;

\ PARSE writes its rejection into msg, COMPILE its SQL or its own
\ rejection into sql.
: TRANSLATE ( str ^SPARQL:store ^side ^ARENA:arena -- )
   {: text:str store:^ s:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: msg:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: sql:^ :}
   text store msg sql s SIDE-PARAMS @ a TRANSLATED
   {: parsed:bool ok:bool :}
   ok s SIDE-COMPILED !
   parsed if sql else msg then VEC:BYTES s SIDE-TEXT ! ;

: COMPILE-FILE ( str ^SPARQL:store ^ARENA:arena -- ^side )
   {: file:str store:^ a:^ :}
   file a PATH a SLURP {: text:str :}
   a NEW-SIDE {: s:^ :}
   true s SIDE-PRESENT !
   file STEM s SIDE-NAME !  text a DIGEST s SIDE-Q !
   text store s a TRANSLATE s ;

: STATEMENT ( str ^SPARQL:store ^ARENA:arena -- )
   {: file:str store:^ a:^ :}
   file store a COMPILE-FILE {: s:^ :}
   s a OPENED
   s SIDE-COMPILED @ if s COMPILED else s REJECTED then
   CLOSED ;

: CORPUS? ( str -- bool ) SUFFIX$ STR:ENDS-WITH? ;

: SIZE ( str ^n -- )
   {: name:str total:^ :}
   name STR:LEN 1+ total +! ;

: NAMES ( ^ARENA:arena -- str )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: total:^ :}
   0 total !
   DIR$ [: total SIZE ;] FS-LIST:EACH
   a total @ ARENA:ALLOC {: buf:^ cap:n :}
   DIR$ buf cap FS-LIST:NAMES {: len:n :}
   buf len >str ;

: CORPUS-FILE ( str ^SPARQL:store -- )
   {: name:str store:^ :}
   name CORPUS? 0= if exit then
   [: name store rot STATEMENT ;] ARENA:WITH ;

: CORPUS-IN ( ^ARENA:arena -- )
   {: a:^ :}
   STORE$ a SLURP a SPARQL:READ-STORE {: store:^ :}
   a NAMES NEWLINE [: store CORPUS-FILE ;] STR:EACH-SPLIT ;

\ ---- the base set

: STRING-OF ( JSON:value str ^ARENA:arena -- str )
   {: v:JSON:value key:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   v key JSON:GET out JSON:APPEND-STRING out VEC:BYTES ;

: ITEM ( JSON:value str -- JSON:value )
   {: v:JSON:value at:str :}
   v at JSON:AT MATCH option
      none OF
         v s" a parameter [OID, TEXT]"
         s" write each parameter as [OID, TEXT or null]" JSON:REJECT
      ENDOF
      some OF ENDOF
   ;MATCH ;

: VALUE-OF ( JSON:value ^ARENA:arena -- option<str> )
   {: v:JSON:value a:^ :}
   v JSON:NULL? if OPTION:NONE exit then
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   v out JSON:APPEND-STRING out VEC:BYTES OPTION:SOME ;

: BASE-PARAM ( JSON:value ^VEC:vector<PG:parameter> ^ARENA:arena -- )
   {: p:JSON:value params:^ a:^ :}
   p s" /0" ITEM {: o:JSON:value :}
   o JSON:>N {: oid:n :}
   oid 0 < oid $FFFFFFFF > or if
      o s" a parameter's OID" s" write each OID as a PostgreSQL type OID, 0 to 4294967295" JSON:REJECT
   then
   p s" /1" ITEM a VALUE-OF {: value:option<str> :}
   oid >U32 value PG-PARAMETER:MAKE params VEC:PUSH ! ;

: BASE-COMPILED ( JSON:value ^side ^ARENA:arena -- )
   {: v:JSON:value s:^ a:^ :}
   true s SIDE-COMPILED !
   v s" sql" a STRING-OF s SIDE-TEXT !
   v s" params" JSON:GET [: s SIDE-PARAMS @ a BASE-PARAM ;] JSON:EACH ;

: BASE-LINE ( str ^VEC:vector<side> ^ARENA:arena -- )
   {: line:str base:^ a:^ :}
   line JSON:PARSE {: v:JSON:value :}
   base VEC:PUSH {: s:^ :}
   s a SIDE-INIT  true s SIDE-PRESENT !
   v s" name" a STRING-OF s SIDE-NAME !
   v s" q" a STRING-OF s SIDE-Q !
   v s" sql" JSON:MEMBER? if v s a BASE-COMPILED exit then
   v s" rejected" a STRING-OF s SIDE-TEXT ! ;

: BASE-SET ( str ^ARENA:arena -- ^VEC:vector<side> )
   {: path:str a:^ :}
   path a SLURP {: text:str :}
   a ARENA:ALLOCATOR 0 [type] side VEC:NEW {: base:^ :}
   0 begin text swap JSONL:SPLIT-LINE while
      >r base a BASE-LINE r>
   repeat 2drop base ;

: NAMED? ( ^side str -- bool )
   {: s:^ name:str :} s SIDE-NAME @ name STR:= ;

\ The base side named the name, or an absent one.
: BASE-NAMED ( str ^VEC:vector<side> ^ARENA:arena -- ^side )
   {: name:str base:^ a:^ :}
   base VEC:COUNT 0 ?do
      base i VEC:AT dup name NAMED? if unloop exit then drop
   loop
   a NEW-SIDE ;

\ The base side named the name, marked seen, or an absent one.
: BASE-OF ( str ^VEC:vector<side> ^ARENA:arena -- ^side )
   BASE-NAMED true over SIDE-SEEN ! ;

\ ---- the server

TYPED-VARIABLE CONN PG:connection

: FAIL ( str n -- )
   {: why:str status:n :}
   s" sparql-corpus: " type why type cr  s" " status die ;

: ERR ( str -- ) FD:STDERR swap FD:WRITE-FULL ;

: CONNECT ( -- )
   0 SCRIPT-ARGV$ s" " PG:CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr PG:E-CONNECT throw ENDOF
   ;MATCH CONN ! ;

: SQL-FAILED ( str str -- )
   type cr type cr s" a statement failed" EXIT-STATUS:FAILURE FAIL ;

: CHECKED ( PG:result -- PG:result )
   PG:OUTCOME MATCH PG:outcome
      ok OF ENDOF
      rows OF ENDOF
      failed OF SQL-FAILED ENDOF
   ;MATCH ;

: SCRIPT ( ^ARENA:arena str -- )
   {: a:^ path:str :}
   path a SLURP {: text:str :}
   CONN @ text [: CHECKED ;] PG:WITH-SCRIPT ;

: PREFIX$ ( -- str ) s" habu_test_" ;

: NAME-OF ( PG:result ^VEC:vector<u8> -- PG:result )
   {: out:^ :}
   CHECKED 0 PG:>ROW 0 PG:>COL PG:TEXT$ out VEC:APPEND ;

: FOREIGN ( str -- )
   {: name:str :}
   s" sparql-corpus: database " type name type
   s"  is not one test/db/pg-cluster.f made; measure through it" type cr
   s" " EXIT-STATUS:USAGE die ;

: OWN-DATABASE ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   CONN @ PG:PARAMS
   CONN @ s" SELECT current_database()" [: out NAME-OF ;] PG:WITH-RESULT
   out VEC:BYTES {: name:str :}
   name PREFIX$ STR:STARTS-WITH? 0= if name FOREIGN then ;

\ One statement with no parameter, which must not fail.
: PLAIN ( str -- )
   {: sql:str :}
   CONN @ PG:PARAMS CONN @ sql [: CHECKED ;] PG:WITH-RESULT ;

\ Each table of schema f, its rows the count of its own and its indexes'.
: COUNTS-SQL$ ( -- str )
   s" SELECT c.relname, (pg_stat_get_xact_tuples_returned(c.oid) + coalesce((SELECT sum(pg_stat_get_xact_tuples_returned(i.indexrelid)) FROM pg_index AS i WHERE i.indrelid = c.oid), 0))::bigint FROM pg_class AS c WHERE c.relnamespace = 'f'::regnamespace AND c.relkind IN ('r', 'p') ORDER BY c.relname" ;

: TABLE-NAMES ( PG:result ^VEC:vector<str> ^ARENA:arena
      -- PG:result )
   {: tables:^ a:^ :}
   CHECKED PG:ROWS COUNT>N 0 ?do
      i PG:>ROW 0 PG:>COL PG:TEXT$ a KEPT tables VEC:PUSH !
   loop ;

: TABLES ( ^ARENA:arena -- ^VEC:vector<str> )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] str VEC:NEW {: tables:^ :}
   CONN @ PG:PARAMS
   CONN @ COUNTS-SQL$ [: tables a TABLE-NAMES ;] PG:WITH-RESULT
   tables ;

\ Opens the backend's counter, pinning it; the counter's fd.
: COUNTER ( ^ARENA:arena -- n )
   {: a:^ :}
   CONN @ PG:BACKEND-PID a PERF:PIN-COUNTER {: fd:n :}
   s" pid " ERR CONN @ PG:BACKEND-PID FMT:INT$ ERR s\" \n" ERR
   fd ;

\ ---- an execution

ENUM outcome DERIVE eq DERIVE name
   unsent cleared ran rejected held timeout failed absent
;ENUM

ENUM side-input DERIVE eq
   absent rejected compiled held passed ran timeout failed
;ENUM

: FED ( side-input -- side-input ) ;
: OUT-OF-TURN ( side-input -- )
   drop s" an outcome input out of turn" EXIT-STATUS:INTERNAL FAIL ;

FSM:DEFINE SIDE-OUTCOME ( side-input ) outcome side-input
   IN unsent  FED
      absent    -            >absent
      rejected  -            >rejected
      compiled  -            >unsent
      held      -            >held
      passed    -            >cleared
      ran       OUT-OF-TURN  >unsent
      timeout   OUT-OF-TURN  >unsent
      failed    OUT-OF-TURN  >unsent
   IN cleared  FED
      absent    OUT-OF-TURN  >cleared
      rejected  OUT-OF-TURN  >cleared
      compiled  OUT-OF-TURN  >cleared
      held      OUT-OF-TURN  >cleared
      passed    OUT-OF-TURN  >cleared
      ran       -            >ran
      timeout   -            >timeout
      failed    -            >failed
   IN ran  FED
      absent    OUT-OF-TURN  >ran
      rejected  OUT-OF-TURN  >ran
      compiled  OUT-OF-TURN  >ran
      held      OUT-OF-TURN  >ran
      passed    OUT-OF-TURN  >ran
      ran       -            >ran
      timeout   -            >timeout
      failed    -            >failed
   FINAL rejected  OUT-OF-TURN
   FINAL held  OUT-OF-TURN
   FINAL timeout  OUT-OF-TURN
   FINAL failed  OUT-OF-TURN
   FINAL absent  OUT-OF-TURN
;DEFINE

ENUM verdict DERIVE eq DERIVE name ok worse unjudged ;ENUM

\ A side's executions: ins the least, rows, counts and answer the first's.
STRUCTURE trial DERIVE addr
   FIELD outcome outcome
   FIELD runs n
   FIELD ins n
   FIELD rows n
   FIELD counts ^VEC:vector<n>
   FIELD answer str
;STRUCTURE

: FEED ( ^trial side-input -- )
   {: t:^ in:side-input :}
   in t TRIAL-OUTCOME @ SIDE-OUTCOME-STEP drop t TRIAL-OUTCOME ! ;

: COMPILE-INPUT ( ^side -- side-input )
   {: s:^ :}
   s SIDE-PRESENT @ 0= if construct side-input absent exit then
   s SIDE-COMPILED @ 0= if construct side-input rejected exit then
   construct side-input compiled ;

: NEW-TRIAL ( ^side ^ARENA:arena -- ^trial )
   {: s:^ a:^ :}
   a ARENA:ALLOCATOR [type] trial ALLOC:NEW {: t:^ :}
   construct outcome unsent t TRIAL-OUTCOME !
   0 t TRIAL-RUNS !  0 t TRIAL-INS !  0 t TRIAL-ROWS !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW t TRIAL-COUNTS !
   s" " t TRIAL-ANSWER !
   t s COMPILE-INPUT FEED  t ;

: IS? ( ^trial outcome -- bool )
   {: t:^ o:outcome :}
   t TRIAL-OUTCOME @ o OUTCOME-EQ ;

: BEFORE? ( n n ^VEC:vector<str> -- bool )
   {: x:n y:n texts:^ :}
   texts x VEC:AT @ texts y VEC:AT @ STR:< ;

: LINE+ ( str ^VEC:vector<u8> -- )
   {: text:str out:^ :}
   text out VEC:APPEND s\" \n" out VEC:APPEND ;

\ The bindings' texts, each with its LF, in byte order.
: BINDINGS+ ( JSON:value ^VEC:vector<u8> ^ARENA:arena -- )
   {: v:JSON:value out:^ a:^ :}
   a ARENA:ALLOCATOR 0 [type] str VEC:NEW {: texts:^ :}
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: order:^ :}
   v [: JSON:TEXT$ texts VEC:PUSH ! ;] JSON:EACH
   texts VEC:COUNT 0 ?do i order VEC:PUSH ! loop
   order VEC:COUNT 0= if exit then
   order 0 VEC:AT order VEC:COUNT [: texts BEFORE? ;] SORT:SORT!
   order VEC:COUNT 0 ?do
      texts order i VEC:AT @ VEC:AT @ out LINE+
   loop ;

: RESULT+ ( str ^VEC:vector<u8> ^ARENA:arena -- )
   {: text:str out:^ a:^ :}
   text JSON:PARSE {: v:JSON:value :}
   v s" head" JSON:GET JSON:TEXT$ out LINE+
   v s" boolean" JSON:FIND MATCH option
      none OF ENDOF
      some OF JSON:TEXT$ out LINE+ ENDOF
   ;MATCH
   v s" results" JSON:FIND MATCH option
      none OF ENDOF
      some OF s" bindings" JSON:GET out a BINDINGS+ ENDOF
   ;MATCH ;

: ANSWER ( str ^ARENA:arena -- str )
   {: text:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   text STR:LEN 0= if s" " a DIGEST exit then
   [: text out a RESULT+ ;] catch {: code:n :}
   code 0<> if
      code JSON:INPUT-FAULT? 0= if code throw then
      text a DIGEST exit
   then
   out VEC:BYTES a DIGEST ;

: TIMEOUT? ( str -- bool ) s" 57014" STR:= ;

\ The input a failed execution is, its SQLSTATE and message on stderr.
: FAILED ( str str -- side-input )
   {: state:str msg:str :}
   state ERR s"  " ERR msg ERR s\" \n" ERR
   state TIMEOUT? if construct side-input timeout exit then
   construct side-input failed ;

\ The statement's one JSON text, its answer kept on the first run; the
\ input the execution is.
: ANSWERED ( side-input PG:origin PG:result ^trial ^ARENA:arena
      -- side-input PG:result )
   {: t:^ a:^ :}
   nip >r {: in:side-input :} r>
   PG:OUTCOME MATCH PG:outcome
      ok OF in ENDOF
      rows OF
         t TRIAL-RUNS @ 0= if
            PG:ROWS COUNT>N 0= if s" " else
               0 PG:>ROW 0 PG:>COL PG:TEXT$
            then a ANSWER t TRIAL-ANSWER !
         then
         in
      ENDOF
      failed OF FAILED ENDOF
   ;MATCH swap ;

: COUNTED ( PG:result ^VEC:vector<n> -- PG:result )
   {: counts:^ :}
   CHECKED PG:ROWS COUNT>N 0 ?do
      i PG:>ROW 1 PG:>COL PG:INT counts VEC:PUSH !
   loop ;

: TOTAL ( ^VEC:vector<n> -- n )
   {: counts:^ :}
   0 counts VEC:COUNT 0 ?do counts i VEC:AT @ + loop ;

: COUNTS@ ( ^ARENA:arena -- ^VEC:vector<n> )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: counts:^ :}
   CONN @ PG:PARAMS
   CONN @ COUNTS-SQL$ [: counts COUNTED ;] PG:WITH-RESULT
   counts ;

\ Takes the earlier counts from the later.
: LESS ( ^VEC:vector<n> ^VEC:vector<n> -- )
   {: earlier:^ later:^ :}
   later VEC:COUNT 0 ?do
      later i VEC:AT dup @ earlier i VEC:AT @ - swap !
   loop ;

\ The run's counts since the earlier ones, kept with their sum on the
\ first run.
: COUNTS ( ^VEC:vector<n> ^trial ^ARENA:arena -- )
   {: earlier:^ t:^ a:^ :}
   a COUNTS@ {: counts:^ :}
   earlier counts LESS
   t TRIAL-RUNS @ 0<> if exit then
   counts t TRIAL-COUNTS !  counts TOTAL t TRIAL-ROWS ! ;

\ A pipeline of the one statement, which sends each parameter's OID, a
\ NULL's too.
: SENT ( ^side ^trial ^ARENA:arena -- side-input )
   {: s:^ t:^ a:^ :}
   a ARENA:ALLOCATOR 0 [type] PG:statement VEC:NEW {: v:^ :}
   s SIDE-TEXT @ s SIDE-PARAMS @ PG-STATEMENT:MAKE v VEC:PUSH !
   construct side-input ran
   CONN @ v [: t a ANSWERED ;] PG:WITH-PIPELINE ;

: INS-SPENT ( ^trial n -- )
   {: t:^ spent:n :}
   t TRIAL-RUNS @ 0= spent t TRIAL-INS @ < or if
      spent t TRIAL-INS !
   then
   1 t TRIAL-RUNS +! ;

: LIVE? ( ^trial -- bool )
   {: t:^ :} t OUTCOME-CLEARED IS? t OUTCOME-RAN IS? or ;

\ One execution of the side's statement, the label naming the side and
\ counter the fd of the backend's counter.
: EXECUTE-ONE ( ^side ^trial str n ^ARENA:arena -- )
   {: s:^ t:^ label:str counter:n a:^ :}
   s SIDE-NAME @ ERR s"  " ERR label ERR s\" \n" ERR
   s" BEGIN" PLAIN
   a COUNTS@ {: earlier:^ :}
   counter a PERF:COUNTED {: before:n :}
   s t a SENT {: in:side-input :}
   counter a PERF:COUNTED before - {: spent:n :}
   in construct side-input ran SIDE-INPUT-EQ {: good:bool :}
   good if earlier t a COUNTS then
   s" ROLLBACK" PLAIN
   t in FEED
   good if t spent INS-SPENT then ;

\ ---- the guard

: EXISTS$ ( -- str ) s" EXISTS" ;
8 constant EXISTS-LIMIT         \ deeper needs a flat family

\ A scan of SQL for its deepest EXISTS nesting.
STRUCTURE scan DERIVE addr
   FIELD quote n                \ the open quote's byte, 0 outside quotes
   FIELD depth n                \ the parentheses open
   FIELD pending bool           \ an EXISTS read, its parenthesis not
   FIELD deepest n
   FIELD opens ^VEC:vector<n>   \ the depth at each open EXISTS's `(`
;STRUCTURE

: WORD-BYTE? ( n -- bool ) dup STR:ALNUM? swap [char] _ = or ;

: BYTE ( str n -- n ) {: s:str at:n :} s STR:DATA at + c@ ;

\ Whether EXISTS, a whole word, starts at the position.
: EXISTS-AT? ( str n -- bool )
   {: sql:str at:n :}
   at EXISTS$ STR:LEN + {: end:n :}
   end sql STR:LEN > if false exit then
   at 0 > if sql at 1- BYTE WORD-BYTE? if false exit then then
   end sql STR:LEN < if sql end BYTE WORD-BYTE? if false exit then then
   sql at EXISTS$ STR:LEN STR:SLICE EXISTS$ STR:=CI ;

: PAREN-OPEN ( ^scan -- )
   {: sc:^ :}
   1 sc SCAN-DEPTH +!
   sc SCAN-PENDING @ 0= if exit then
   false sc SCAN-PENDING !
   sc SCAN-OPENS @ {: opens:^ :}
   sc SCAN-DEPTH @ opens VEC:PUSH !
   opens VEC:COUNT sc SCAN-DEEPEST @ max sc SCAN-DEEPEST ! ;

: PAREN-CLOSE ( ^scan -- )
   {: sc:^ :}
   sc SCAN-OPENS @ {: opens:^ :}
   opens VEC:COUNT {: k:n :}
   k 0 > if
      opens k 1- VEC:AT @ sc SCAN-DEPTH @ = if opens k 1- VEC:RESIZE-N then
   then
   -1 sc SCAN-DEPTH +! ;

\ Whether quoting takes the byte: it opens, closes or is inside quotes.
: QUOTED? ( n ^scan -- bool )
   {: c:n sc:^ :}
   sc SCAN-QUOTE @ {: q:n :}
   q 0<> if c q = if 0 sc SCAN-QUOTE ! then true exit then
   c [char] ' = c [char] " = or if c sc SCAN-QUOTE ! true exit then
   false ;

\ Reads the byte or the EXISTS at the position; the position after it.
: STEP ( str n ^scan -- n )
   {: sql:str at:n sc:^ :}
   sql at BYTE {: c:n :}
   c sc QUOTED? if at 1+ exit then
   c [char] ( = if sc PAREN-OPEN at 1+ exit then
   c [char] ) = if sc PAREN-CLOSE at 1+ exit then
   sql at EXISTS-AT? if
      true sc SCAN-PENDING ! at EXISTS$ STR:LEN + exit
   then
   c BLANK > if false sc SCAN-PENDING ! then
   at 1+ ;

: NESTING ( str ^ARENA:arena -- n )
   {: sql:str a:^ :}
   a ARENA:ALLOCATOR [type] scan ALLOC:NEW {: sc:^ :}
   0 sc SCAN-QUOTE !  0 sc SCAN-DEPTH !  0 sc SCAN-DEEPEST !
   false sc SCAN-PENDING !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW sc SCAN-OPENS !
   0 begin dup sql STR:LEN < while sql swap sc STEP repeat drop
   sc SCAN-DEEPEST @ ;

\ ---- a name

\ Whether a family's plans are flat on one side.
STRUCTURE family DERIVE addr
   FIELD name str
   FIELD flat bool
;STRUCTURE

STRUCTURE measure DERIVE addr
   FIELD store ^SPARQL:store
   FIELD base ^VEC:vector<side>
   FIELD tables ^VEC:vector<str>   \ schema f's, in the counts' order
   FIELD counter n                 \ the fd of the backend's counter
   FIELD run ^ARENA:arena          \ holds what outlives a name
   FIELD base-families ^VEC:vector<family>
   FIELD new-families ^VEC:vector<family>
   FIELD ok n
   FIELD worse n
   FIELD unjudged n
   FIELD held n
;STRUCTURE

\ ---- the family

4 constant NEAR-DEPTH           \ the member compared with EXISTS-LIMIT's

: SUBPLAN$ ( -- str ) s" SubPlan " ;

\ The position where the name's last digits start.
: DIGITS-FROM ( str -- n )
   {: name:str :}
   name STR:LEN
   begin dup 0 > while
      name over 1- BYTE STR:DIGIT? 0= if exit then
      1-
   repeat ;

\ The name less its `-K` suffix, K digits, and whether it has one.
: FAMILY-OF ( str -- str bool )
   {: name:str :}
   name DIGITS-FROM {: at:n :}
   at name STR:LEN = at 2 < or if name false exit then
   name at 1- BYTE [char] - <> if name false exit then
   name 0 at 1- STR:SLICE true ;

: MEMBER-NAME ( str n ^ARENA:arena -- str )
   {: fam:str depth:n a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   fam out VEC:APPEND s" -" out VEC:APPEND
   depth FMT:INT$ out VEC:APPEND out VEC:BYTES ;

\ The new side's member, compiled from the corpus, or an absent one.
: NEW-MEMBER ( str ^measure ^ARENA:arena -- ^side )
   {: name:str m:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   name out VEC:APPEND SUFFIX$ out VEC:APPEND
   out VEC:BYTES {: file:str :}
   file a PATH FS:FILE? 0= if a NEW-SIDE exit then
   file m MEASURE-STORE @ a COMPILE-FILE ;

: MEMBER-SIDE ( str bool ^measure ^ARENA:arena -- ^side )
   {: name:str new:bool m:^ a:^ :}
   new if name m a NEW-MEMBER exit then
   name m MEASURE-BASE @ a BASE-NAMED ;

\ The id read from the position and the position after its digits.
: ID-AT ( str n -- n n )
   {: t:str at:n :}
   0 at begin dup t STR:LEN < if t over BYTE STR:DIGIT? else false then
   while
      t over BYTE STR:DIGIT-VALUE rot 10 * + swap 1+
   repeat ;

: REFERENCE ( n ^VEC:vector<n> -- )
   {: id:n refs:^ :}
   begin refs VEC:COUNT id <= while 0 refs VEC:PUSH ! repeat
   1 refs id VEC:AT +! ;

\ Counts the reference at the position, unless the line is only
\ `SubPlan K`, the head of that SubPlan's node; the position after it.
: REF+ ( str n ^VEC:vector<n> -- n )
   {: t:str at:n refs:^ :}
   at SUBPLAN$ STR:LEN + {: from:n :}
   t from ID-AT {: id:n end:n :}
   end from = if end exit then
   at 0= end t STR:LEN = and if end exit then
   id refs REFERENCE end ;

: NEXT-REF ( str n -- n bool )
   {: t:str from:n :}
   t SUBPLAN$ from STR:FIND-SUB-FROM MATCH option
      none OF 0 false ENDOF
      some OF IDX>N true ENDOF
   ;MATCH ;

: REFS+ ( str ^VEC:vector<n> -- )
   {: line:str refs:^ :}
   line STR:TRIM {: t:str :}
   0 begin t swap NEXT-REF while t swap refs REF+ repeat drop ;

: REUSED ( ^VEC:vector<n> -- n )
   {: refs:^ :}
   0 refs VEC:COUNT 0 ?do refs i VEC:AT @ 1 > if 1+ then loop ;

\ The SubPlan ids the plan's lines reference more than once.
: SUBPLANS ( PG:result ^ARENA:arena -- PG:result n )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: refs:^ :}
   PG:ROWS COUNT>N 0 ?do
      i PG:>ROW 0 PG:>COL PG:TEXT$ refs REFS+
   loop
   refs REUSED ;

: PLAN-READ ( n bool PG:origin PG:result ^ARENA:arena
      -- n bool PG:result )
   {: a:^ :}
   nip >r 2drop r>
   PG:OUTCOME MATCH PG:outcome
      ok OF 0 false ENDOF
      rows OF a SUBPLANS true ENDOF
      failed OF FAILED drop 0 false ENDOF
   ;MATCH rot ;

\ The side's SubPlans referenced more than once, false where it did not
\ compile or failed to plan.
: PLANNED ( ^side ^ARENA:arena -- n bool )
   {: s:^ a:^ :}
   s SIDE-COMPILED @ 0= if 0 false exit then
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: sql:^ :}
   s" EXPLAIN (VERBOSE) " sql VEC:APPEND s SIDE-TEXT @ sql VEC:APPEND
   a ARENA:ALLOCATOR 0 [type] PG:statement VEC:NEW {: v:^ :}
   sql VEC:BYTES s SIDE-PARAMS @ PG-STATEMENT:MAKE v VEC:PUSH !
   0 false CONN @ v [: a PLAN-READ ;] PG:WITH-PIPELINE ;

: MEMBER-PLANNED ( str n bool ^measure ^ARENA:arena -- n bool )
   {: fam:str depth:n new:bool m:^ a:^ :}
   fam depth a MEMBER-NAME new m a MEMBER-SIDE a PLANNED ;

: SIDE$ ( bool -- str ) if s" new" else s" base" then ;

: PLAN+ ( n bool -- )
   if FMT:INT$ ERR else drop s" -" ERR then ;

: FLATNESS ( str bool ^measure ^ARENA:arena -- bool )
   {: fam:str new:bool m:^ a:^ :}
   fam NEAR-DEPTH new m a MEMBER-PLANNED {: near:n near?:bool :}
   fam EXISTS-LIMIT new m a MEMBER-PLANNED {: far:n far?:bool :}
   fam ERR s"  " ERR new SIDE$ ERR s"  subplans=" ERR
   near near? PLAN+ s" :" ERR far far? PLAN+ s\" \n" ERR
   near? far? and near far = and ;

: FAMILIES ( bool ^measure -- ^VEC:vector<family> )
   {: new:bool m:^ :}
   new if m MEASURE-NEW-FAMILIES @ else m MEASURE-BASE-FAMILIES @ then ;

\ The family's flatness and whether it is known.
: KNOWN ( str ^VEC:vector<family> -- bool bool )
   {: fam:str fs:^ :}
   fs VEC:COUNT 0 ?do
      fs i VEC:AT dup FAMILY-NAME @ fam STR:= if
         FAMILY-FLAT @ true unloop exit
      then drop
   loop
   false false ;

\ Whether the family is flat on the side, planned once per run.
: FLAT? ( str bool ^measure ^ARENA:arena -- bool )
   {: fam:str new:bool m:^ a:^ :}
   new m FAMILIES {: fs:^ :}
   fam fs KNOWN if exit then drop
   fam new m a FLATNESS {: flat:bool :}
   fs VEC:PUSH {: f:^ :}
   fam m MEASURE-RUN @ KEPT f FAMILY-NAME !  flat f FAMILY-FLAT !
   flat ;

: RELEASED? ( ^side bool ^measure ^ARENA:arena -- bool )
   {: s:^ new:bool m:^ a:^ :}
   s SIDE-TEXT @ a NESTING EXISTS-LIMIT <= if true exit then
   s SIDE-NAME @ FAMILY-OF 0= if drop false exit then
   new m a FLAT? ;

: GUARD ( ^side ^trial bool ^measure ^ARENA:arena -- )
   {: s:^ t:^ new:bool m:^ a:^ :}
   s new m a RELEASED? if
      construct side-input passed
   else
      construct side-input held
   then t swap FEED ;

3 constant RUNS                 \ executions per side

: SAME-VALUE? ( option<str> option<str> -- bool )
   {: x:option<str> y:option<str> :}
   x MATCH option
      none OF y MATCH option
         none OF true ENDOF
         some OF drop false ENDOF
      ;MATCH ENDOF
      some OF {: t:str :} y MATCH option
         none OF false ENDOF
         some OF t STR:= ENDOF
      ;MATCH ENDOF
   ;MATCH ;

: PARAM= ( ^PG:parameter ^PG:parameter -- bool )
   {: p:^ r:^ :}
   p @ PG-PARAMETER:UNMAKE {: po:u32 pv:option<str> :}
   r @ PG-PARAMETER:UNMAKE {: ro:u32 rv:option<str> :}
   po ro = pv rv SAME-VALUE? and ;

: PARAMS= ( ^side ^side -- bool )
   {: b:^ n:^ :}
   b SIDE-PARAMS @ n SIDE-PARAMS @ {: bp:^ np:^ :}
   bp VEC:COUNT np VEC:COUNT <> if false exit then
   bp VEC:COUNT 0 ?do
      bp i VEC:AT np i VEC:AT PARAM= 0= if false unloop exit then
   loop true ;

: SAME? ( ^side ^side -- bool )
   {: b:^ n:^ :}
   b SIDE-TEXT @ n SIDE-TEXT @ STR:= b n PARAMS= and ;

: Q= ( ^side ^side -- bool )
   {: b:^ n:^ :} b SIDE-Q @ n SIDE-Q @ STR:= ;

: PRESENT? ( ^side ^side -- bool )
   {: b:^ n:^ :} b SIDE-PRESENT @ n SIDE-PRESENT @ and ;

: SENDS? ( ^side ^side -- bool )
   {: b:^ n:^ :}
   b SIDE-COMPILED @ n SIDE-COMPILED @ and 0= if false exit then
   b n Q= 0= if false exit then
   b n SAME? 0= ;

\ Whether the name is judged: a side absent, the Q differ, one side
\ compiled, or the statement sent.
: JUDGED? ( ^side ^side -- bool )
   {: b:^ n:^ :}
   b n PRESENT? 0= if true exit then
   b n Q= 0= if true exit then
   b SIDE-COMPILED @ n SIDE-COMPILED @ {: bc:bool nc:bool :}
   bc 0= nc 0= and if false exit then
   bc nc and 0= if true exit then
   b n SENDS? ;

: RAN? ( ^trial -- bool ) OUTCOME-RAN IS? ;

: STOPPED? ( ^trial -- bool )
   {: t:^ :} t OUTCOME-HELD IS? t OUTCOME-REJECTED IS? or ;

: BOTH-RAN ( ^trial ^trial -- verdict )
   {: bt:^ nt:^ :}
   bt TRIAL-ANSWER @ nt TRIAL-ANSWER @ STR:=
   nt TRIAL-ROWS @ bt TRIAL-ROWS @ <= and
   nt TRIAL-INS @ 10 * bt TRIAL-INS @ 11 * <= and
   if VERDICT-OK else VERDICT-WORSE then ;

: VERDICT-OF ( ^side ^side ^trial ^trial -- verdict )
   {: b:^ n:^ bt:^ nt:^ :}
   b n PRESENT? 0= if VERDICT-UNJUDGED exit then
   b n Q= 0= if VERDICT-UNJUDGED exit then
   nt STOPPED? bt STOPPED? 0= and if VERDICT-WORSE exit then
   bt RAN? 0= if VERDICT-UNJUDGED exit then
   nt RAN? 0= if VERDICT-WORSE exit then
   bt nt BOTH-RAN ;

: TALLY ( verdict ^trial ^trial ^measure -- )
   {: v:verdict bt:^ nt:^ m:^ :}
   v VERDICT-OK VERDICT-EQ if 1 m MEASURE-OK +! then
   v VERDICT-WORSE VERDICT-EQ if 1 m MEASURE-WORSE +! then
   v VERDICT-UNJUDGED VERDICT-EQ if 1 m MEASURE-UNJUDGED +! then
   bt OUTCOME-HELD IS? nt OUTCOME-HELD IS? or if
      1 m MEASURE-HELD +!
   then ;

: FIGURE+ ( ^trial n ^VEC:vector<u8> -- )
   {: t:^ v:n out:^ :}
   t RAN? if v FMT:INT$ out VEC:APPEND exit then
   t OUTCOME-UNSENT IS? if s" -" out VEC:APPEND exit then
   t TRIAL-OUTCOME @ OUTCOME-NAME$ out VEC:APPEND ;

: PAIR+ ( str ^trial ^trial [ ^trial -- n ] ^VEC:vector<u8> -- )
   {: key:str bt:^ nt:^ get out:^ :}
   s"  " out VEC:APPEND key out VEC:APPEND s" =" out VEC:APPEND
   bt bt get execute out FIGURE+
   s" :" out VEC:APPEND
   nt nt get execute out FIGURE+ ;

: ANSWER$ ( ^trial ^trial -- str )
   {: bt:^ nt:^ :}
   bt RAN? nt RAN? and 0= if s" -" exit then
   bt TRIAL-ANSWER @ nt TRIAL-ANSWER @ STR:=
   if s" same" else s" differs" then ;

: TABLE-LINE ( str n n -- )
   {: table:str base:n new:n :}
   base new = if exit then
   s"   " type table type s" =" type
   base FMT:.INT s" :" type new FMT:.INT cr ;

: TABLE-LINES ( ^trial ^trial ^VEC:vector<str> -- )
   {: bt:^ nt:^ tables:^ :}
   bt RAN? nt RAN? and 0= if exit then
   bt TRIAL-COUNTS @ nt TRIAL-COUNTS @ {: bc:^ nc:^ :}
   tables VEC:COUNT 0 ?do
      tables i VEC:AT @ bc i VEC:AT @ nc i VEC:AT @ TABLE-LINE
   loop ;

: REPORT ( str ^trial ^trial verdict ^VEC:vector<str> ^ARENA:arena
      -- )
   {: name:str bt:^ nt:^ v:verdict tables:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   name out VEC:APPEND s"  " out VEC:APPEND
   v VERDICT-NAME$ out VEC:APPEND
   s" rows" bt nt [: TRIAL-ROWS @ ;] out PAIR+
   s" ins" bt nt [: TRIAL-INS @ ;] out PAIR+
   s"  answer=" out VEC:APPEND bt nt ANSWER$ out VEC:APPEND
   out VEC:BYTES type cr
   bt nt tables TABLE-LINES ;

: RUN-SIDE ( ^side ^trial str ^measure ^ARENA:arena -- )
   {: s:^ t:^ label:str m:^ a:^ :}
   t LIVE? 0= if exit then
   s t label m MEASURE-COUNTER @ a EXECUTE-ONE ;

: TRIALS ( ^side ^side ^trial ^trial ^measure ^ARENA:arena -- )
   {: b:^ n:^ bt:^ nt:^ m:^ a:^ :}
   b bt false m a GUARD  n nt true m a GUARD
   RUNS 0 ?do
      b bt s" base" m a RUN-SIDE
      n nt s" new" m a RUN-SIDE
   loop ;

: JUDGE ( str ^side ^side ^measure ^ARENA:arena -- )
   {: name:str b:^ n:^ m:^ a:^ :}
   b n JUDGED? 0= if exit then
   b a NEW-TRIAL n a NEW-TRIAL {: bt:^ nt:^ :}
   b n SENDS? if b n bt nt m a TRIALS then
   b n bt nt VERDICT-OF {: v:verdict :}
   v bt nt m TALLY
   name bt nt v m MEASURE-TABLES @ a REPORT ;

: NAME-MEASURED ( str ^measure ^ARENA:arena -- )
   {: file:str m:^ a:^ :}
   file m MEASURE-STORE @ a COMPILE-FILE {: n:^ :}
   n SIDE-NAME @ m MEASURE-BASE @ a BASE-OF {: b:^ :}
   n SIDE-NAME @ b n m a JUDGE ;

: MEASURE-FILE ( str ^measure -- )
   {: name:str m:^ :}
   name CORPUS? 0= if exit then
   [: name m rot NAME-MEASURED ;] ARENA:WITH ;

: ABSENT-NEW ( ^side ^measure ^ARENA:arena -- )
   {: s:^ m:^ a:^ :}
   s SIDE-NAME @ s a NEW-SIDE m a JUDGE ;

: BASE-ONLY ( ^side ^measure -- )
   {: s:^ m:^ :}
   s SIDE-SEEN @ if exit then
   [: s m rot ABSENT-NEW ;] ARENA:WITH ;

: GROWN? ( -- bool )
   SCRIPT-ARGC 3 = if 2 SCRIPT-ARGV$ s" grown" STR:= else false then ;

: SETUP ( ^measure ^ARENA:arena -- )
   {: m:^ a:^ :}
   a COUNTER m MEASURE-COUNTER !
   a s" src/lib/sparql/runtime.sql" SCRIPT
   a s" test/sparql/corpus/fixture.sql" SCRIPT
   GROWN? if a s" test/sparql/corpus/grow.sql" SCRIPT then
   s" VACUUM (ANALYZE)" PLAIN
   s" SET statement_timeout = '20s'" PLAIN
   s" SET max_parallel_workers_per_gather = 0" PLAIN
   a TABLES m MEASURE-TABLES ! ;

: COUNT+ ( str n -- ) {: key:str v:n :} key type s" =" type v FMT:.INT ;

: TALLIES ( ^measure -- )
   {: m:^ :}
   s" ok" m MEASURE-OK @ COUNT+ space
   s" worse" m MEASURE-WORSE @ COUNT+ space
   s" unjudged" m MEASURE-UNJUDGED @ COUNT+ space
   s" held" m MEASURE-HELD @ COUNT+ cr
   m MEASURE-WORSE @ 0 > if s" " EXIT-STATUS:FAILURE die then ;

: MEASURE-IN ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] measure ALLOC:NEW {: m:^ :}
   0 m MEASURE-OK !  0 m MEASURE-WORSE !
   0 m MEASURE-UNJUDGED !  0 m MEASURE-HELD !
   a m MEASURE-RUN !
   a ARENA:ALLOCATOR 0 [type] family VEC:NEW m MEASURE-BASE-FAMILIES !
   a ARENA:ALLOCATOR 0 [type] family VEC:NEW m MEASURE-NEW-FAMILIES !
   STORE$ a SLURP a SPARQL:READ-STORE m MEASURE-STORE !
   1 SCRIPT-ARGV$ a BASE-SET m MEASURE-BASE !
   CONNECT a OWN-DATABASE m a SETUP
   a NAMES NEWLINE [: m MEASURE-FILE ;] STR:EACH-SPLIT
   m MEASURE-BASE @ {: base:^ :}
   base VEC:COUNT 0 ?do base i VEC:AT m BASE-ONLY loop
   CONN @ PG:CLOSE
   m TALLIES ;

public

: MAIN ( -- )
   SCRIPT-ARGC 0= if [: CORPUS-IN ;] ARENA:WITH exit then
   SCRIPT-ARGC 2 = GROWN? or if [: MEASURE-IN ;] ARENA:WITH exit then
   s" usage: bin/hb --load tools/sparql-corpus.f, or bin/hb --load test/db/pg-cluster.f -- tools/sparql-corpus.f -- SET [grown]"
   EXIT-STATUS:USAGE die ;

;package

SPARQL-CORPUS:MAIN
