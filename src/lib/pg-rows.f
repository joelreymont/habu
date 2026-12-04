\ pg-rows.f - package PG's statements and row readers.
\ Before the first read or query: `n PG:CONFIGURE-READERS` once for the tasks
\ that read rows or run queries. Span lifetimes: above NO-TASK.
\ STORAGE CLASS. TASK-LOCAL arenas, one row per reading task;
\ the declared reader count is PROCESS-WIDE.

require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/f64-text.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/fsm.f
require src/lib/pg.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/be.f
require src/lib/adt/result.f

\ PG's row readers: -9320..-9329. Minted
\ here, beside the words that throw them (docs/forth-card.md § 6). A reader
\ declaration out of range or changed is E-CAPACITY, PG's own code.
-9320 constant E-DB-FIRST
-9329 constant E-DB-LAST

package PG

public

-9321 s" the server rejected a query, a statement answered no rows where rows were read, rows where EXEC expects none, or no copy where a copy word expects one"
   ERROR:CODE E-QUERY
-9322 s" the query answered no row, or a column its reader cannot read" ERROR:CODE E-ROW
-9323 s" more tasks read rows or run queries than the declared readers" ERROR:CODE E-READERS
-9324 s" an int4 COPY field outside -2147483648..2147483647: give a value in that range, or an int8 column and COPY-INT8+"
   ERROR:CODE E-INT4
-9325 s" a COPY field over PostgreSQL's 1073741823-byte limit: give a shorter value, or split it across rows"
   ERROR:CODE E-FIELD

private

$4000 constant READ-CAP           \ an arena's first chunk, and the least a later one maps
$74 constant TRUE-BYTE            \ PostgreSQL renders a boolean as 't' or 'f'

\ A record outlives the result it was read from, so every span it carries is
\ copied into the reading task's own arena first, and the result's scope clears
\ the result before the record is returned. A server reads rows from many tasks
\ at once: one shared arena would let another task's copy overwrite a span
\ between its lookup and its use. A record's spans are valid until the task
\ that read them reads again (READ-RESET, which BY-ID runs), and no longer.
\ COL- readers copy; AT readers answer libpq's bytes in place.
\
\ A row is taken on a task's first read or query and stays that
\ task's: a TCB is declared once (TASK:TASK) and reused for every body that runs
\ on it, so the rows are bounded by the tasks the image declares and never by
\ the jobs that pass through them. An untaken row costs a few cells; its bytes
\ are mapped only when its task first reads.
\
\ An arena is a chain of chunks, newest first. A record holds pointers into
\ them, so a chunk never moves: a span the newest cannot hold maps another of
\ READ-CAP bytes or of the span's own length behind it, whichever is larger,
\ whose header names the chunk before. The first chunk's header names none.
0 constant NO-TASK                \ a row no task has taken; also the main task's TCB
0 constant MAIN-ARENA             \ the arena of the main task, which has no TCB
1 constant FIRST-CLAIMED          \ the rows tasks take, MAIN-ARENA being taken already

SCRATCH-VARIABLE READER-N         \ the declared rows, zero until CONFIGURE-READERS

STRUCTURE chunk DERIVE addr
   FIELD prev ^u8
   FIELD prev-len n
;STRUCTURE

CAST: >CHUNK ( ^u8 -- ^chunk )

CHUNK-CELLS cells constant HEADER-BYTES

DYNAMIC-BUFFER READ-CHUNK SPAN:span<u8>   \ the newest chunk, empty until the first read
DYNAMIC-BUFFER READ-TASK n
DYNAMIC-BUFFER READ-USED n                \ the newest chunk's bytes taken, its header among them


\ The scan may pass rows another task takes while it runs: only this task ever
\ takes this task's row.
: MY-ARENA ( -- n )
   READER-N @ {: readers:n :}
   readers 0= if E-READERS throw then
   TASK:SELF-N {: me:n :}
   me NO-TASK = if MAIN-ARENA exit then
   readers FIRST-CLAIMED ?do
      i READ-TASK @ me = if i unloop exit then
      NO-TASK me i READ-TASK atomic-cas NO-TASK = if i unloop exit then
   loop
   E-READERS throw ;


: CHUNK+ ( n n -- ) {: at:n len:n :}
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: fresh :}
   at READ-CHUNK @ SPAN:$ {: before:str :}
   fresh SPAN:$ STR:DATA >CHUNK {: c :}
   before STR:DATA c CHUNK-PREV !
   before STR:LEN c CHUNK-PREV-LEN !
   fresh at READ-CHUNK !
   HEADER-BYTES at READ-USED ! ;


\ False when row at's newest chunk is its first.
: POP-CHUNK? ( n -- bool ) {: at:n :}
   at READ-CHUNK @ {: newest :}
   newest SPAN:$ STR:DATA >CHUNK {: c :}
   c CHUNK-PREV-LEN @ 0= if false exit then
   c CHUNK-PREV @ c CHUNK-PREV-LEN @ SPAN:MAKE at READ-CHUNK !
   newest MEM:FREE-SPAN
   true ;


: TRIM ( n -- ) {: at:n :}
   begin at POP-CHUNK? 0= until ;


\ The newest chunk of row at, with room for u more bytes. A row's first chunk
\ is mapped here on its first read, by the only task that ever asks for it -
\ so the map needs no lock, and main's row is mapped the same way as a
\ worker's. Its bytes live until the process ends.
: ROOM ( n n -- SPAN:span<u8> ) {: at:n u:n :}
   at READ-CHUNK @ SPAN:LEN 0= if at READ-CAP CHUNK+ then
   at READ-USED @ u + at READ-CHUNK @ SPAN:LEN > if
      at READ-CAP u HEADER-BYTES + max CHUNK+
   then
   at READ-CHUNK @ ;


: ARENA+ ( str -- str ) {: s:str :}
   MY-ARENA {: at:n :}
   at s STR:LEN ROOM {: chunk :}
   at READ-USED @ {: used:n :}
   s chunk used SPAN:SKIP SPAN:COPY
   used s STR:LEN + at READ-USED !
   chunk used s STR:LEN SPAN:SUB SPAN:$ ;


: REJECTED ( str str -- )
   KEEP-FAILED
   E-QUERY throw ;


: TAKE-READER ( -- )
   MY-ARENA drop ;


\ E-TYPE on a column BINARY-RESULT made binary, INT's check, for the readers
\ that parse a cell's text: a binary bool's 01 would read as false.
: NOT-BINARY ( PG:result row col -- PG:result ) {: r:row c:col :}
   PEEK r c CELL-AT {: slot:n ri:n ci:n :}
   slot ci BINARY-COLUMN? if E-TYPE throw then ;


: CELL$ ( PG:result n -- PG:result str ) {: c:n :}
   0 >ROW c >COL NULL? if E-ROW throw then
   0 >ROW c >COL TEXT$ ;


: BOOL$ ( str -- bool ) {: s:str :}
   s STR:LEN 1 <> if E-ROW throw then
   s STR:DATA c@ TRUE-BYTE = ;

public

\ Declares how many tasks read rows or run queries, the main task among them,
\ and maps the table of their rows. Like CONFIGURE it is one decision for the
\ process: repeating the same count is harmless, a different one is E-CAPACITY.
\ A read or query before it is E-READERS, and so is one from one task
\ more than the count.
: CONFIGURE-READERS ( n -- ) {: readers:n :}
   readers 1 < if E-CAPACITY throw then
   READER-N @ {: had:n :}
   had readers = if exit then
   had 0<> if E-CAPACITY throw then
   readers READ-CHUNK-RESERVE
   readers READ-TASK-RESERVE
   readers READ-USED-RESERVE
   readers READER-N ! ;


\ Starts a read on this task: the spans of its previous read are given up, and
\ every chunk they took but the first.
: READ-RESET ( -- )
   MY-ARENA {: at:n :}
   at READ-CHUNK @ SPAN:LEN 0<> if at TRIM then
   HEADER-BYTES at READ-USED ! ;


\ A result that answered rows, or E-QUERY. It runs inside the caller's result
\ scope, after the statement ran, so the caller takes the task's reader row
\ first (READ-RESET): an undeclared task would be E-READERS only once the
\ server had acted.
: ROWS-OR-THROW ( PG:result -- PG:result )
   TAKE-READER
   OUTCOME MATCH outcome
      ok OF OP-START E-QUERY throw ENDOF
      rows OF ENDOF
      failed OF REJECTED ENDOF
   ;MATCH ;


\ A reader answers the row it was asked for or a named failure; it never
\ invents fields for an id that names nothing. Like ROWS-OR-THROW, it runs once
\ the statement ran, so the task's reader row is taken first.
: FIRST-ROW ( PG:result -- PG:result )
   ROWS-OR-THROW
   ROWS COUNT>N 0= if OP-START E-ROW throw then ;


\ The text of the task's last operation's failure, empty when it left none, valid
\ until the task's next operation or failure; CLOSE, ABANDON and a column reader
\ leave it.
: REJECTED$ ( -- str )
   REJECTED-TEXT @ NULL-PTR = if s" " exit then
   REJECTED-TEXT @ VEC:BYTES ;

private

: RUN-FIRST ( R [ R PG:result -- S PG:result ] PG:result -- S PG:result )
   FIRST-ROW swap execute ;

: RUN-ROWS ( R [ R PG:result -- S PG:result ] PG:result -- S PG:result )
   ROWS-OR-THROW swap execute ;

: NO-ROWS ( PG:result -- PG:result )
   OUTCOME MATCH outcome
      ok OF ENDOF
      rows OF E-QUERY throw ENDOF
      failed OF REJECTED ENDOF
   ;MATCH ;

public


\ A statement that answers no rows, run on the parameters the caller staged:
\ DDL, or a command without RETURNING. Rows answered, even none, are E-QUERY.
\ The task's reader row is taken before the statement is sent, so an undeclared
\ task sends nothing.
: EXEC ( PG:connection str -- )
   OP-START
   TAKE-READER
   [: NO-ROWS ;] WITH-RESULT ;


\ A statement that answers rows, run on the parameters the caller staged. The
\ body runs on the result, whatever its row count, inside the result's scope,
\ which clears it when the body returns or throws.
: QUERY ( R PG:connection str [ R PG:result -- S PG:result ] -- S )
   {: c s:str body :}
   OP-START
   READ-RESET
   body c s [: RUN-ROWS ;] WITH-RESULT ;


\ One parameter, one row: the read of a row by its identity. The body runs on
\ the result once its first row is there; the scope clears the result when
\ the body returns or throws.
: BY-ID ( R PG:connection n str [ R PG:result -- S PG:result ] -- S )
   {: c id:n s:str body :}
   OP-START
   READ-RESET
   c PARAMS
   c id INT+
   body c s [: RUN-FIRST ;] WITH-RESULT ;


\ The first row's columns, copied into the task's arena.

\ SQL NULL is E-ROW; COL-TEXT? is the nullable reader.
: COL-TEXT ( PG:result n -- PG:result str )
   CELL$ ARENA+ ;


\ A nullable text: false means SQL NULL, and the span is then empty.
: COL-TEXT? ( PG:result n -- PG:result str bool ) {: c:n :}
   0 >ROW c >COL NULL? if s" " ARENA+ false exit then
   c COL-TEXT true ;


\ SQL NULL is E-TYPE; COL-ID is the nullable reader.
: COL-INT ( PG:result n -- PG:result n ) {: c:n :}
   0 >ROW c >COL INT ;


\ A number with a fraction. The server renders it as text, so this is where it
\ becomes one again; SQL NULL is zero, a binary column E-TYPE.
: COL-REAL ( PG:result n -- PG:result r ) {: c:n :}
   0 >ROW c >COL NOT-BINARY
   0 >ROW c >COL NULL? if 0.0 exit then
   c CELL$ F64-TEXT:PARSE MATCH result
      ok OF ENDOF
      err OF drop E-ROW throw ENDOF
   ;MATCH ;


\ A nullable reference: SQL NULL is zero, which an identity column
\ never holds; a binary column is E-TYPE.
: COL-ID ( PG:result n -- PG:result n ) {: c:n :}
   0 >ROW c >COL NOT-BINARY
   0 >ROW c >COL NULL? if 0 exit then
   c COL-INT ;


\ SQL NULL is E-ROW, a binary column E-TYPE.
: COL-BOOL ( PG:result n -- PG:result bool ) {: c:n :}
   0 >ROW c >COL NOT-BINARY
   c CELL$ BOOL$ ;


\ These answer libpq's own bytes, valid until the result's scope ends: a page
\ of rows is read inside its scope, and nothing is copied.

: AT$ ( PG:result n n -- PG:result str ) {: at:n col:n :}
   at >ROW col >COL TEXT$ ;


: AT?$ ( PG:result n n -- PG:result str bool ) {: at:n col:n :}
   at >ROW col >COL NULL? if s" " false exit then
   at col AT$ true ;


: AT-INT ( PG:result n n -- PG:result n ) {: at:n col:n :}
   at >ROW col >COL INT ;


\ A binary column is E-TYPE.
: AT-BOOL ( PG:result n n -- PG:result bool ) {: at:n col:n :}
   at >ROW col >COL NOT-BINARY
   at col AT$ BOOL$ ;

private

\ A binary column is E-TYPE, as INT's is; a NULL or a fraction stays ONE-INT's
\ E-ROW.
: FIRST-INT ( PG:result -- n PG:result )
   FIRST-ROW
   0 >ROW 0 >COL NOT-BINARY
   0 0 AT$ STR:>NUMBER? MATCH option
      none OF E-ROW throw ENDOF
      some OF ENDOF
   ;MATCH swap ;

public


\ The one integer a count or an aggregate answers, run in its own scope on
\ the parameters the caller staged. A NULL, a fraction or no row is E-ROW; a
\ result BINARY-RESULT made binary is E-TYPE.
\ Like EXEC, it takes the task's reader row before the statement is sent.
: ONE-INT ( PG:connection str -- n )
   OP-START
   TAKE-READER
   [: FIRST-INT ;] WITH-RESULT ;

private

: COPY-SEND ( n str -- ) {: slot:n s:str :}
   slot RESET-STAGED
   slot s EXEC-START ;


\ The reason the server's copy-in failure names when a body throws.
: COPY-ABORT-Z ( -- str )   S\" the sending program threw\z" ;


: COPY-WAIT ( n n n -- ) {: slot:n events:n deadline:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot CONN-LOST then
   socket >FD events slot deadline WAIT-OR-ABANDON
   slot CONN-PG@ LIB-CONSUME-INPUT 0= if slot CONN-LOST then ;


\ PQputCopyData answers 1 queued, 0 when libpq could not make room, -1 a
\ failure.
: PUT-DATA ( n str -- bool ) {: slot:n data:str :}
   slot CONN-PG@ data LIB-PUT-COPY-DATA {: put:n :}
   put 0 < if slot CONN-LOST then
   put 0<> ;


\ PQflush answers 0 sent, 1 more to send, -1 a failure. Input is read while it
\ waits, as libpq asks, so a server writing meanwhile cannot stall it.
: FLUSH-ALL ( n n -- ) {: slot:n deadline:n :}
   begin slot CONN-PG@ LIB-FLUSH dup 0 > while
      drop slot AIO:READABLE AIO:WRITABLE or deadline COPY-WAIT
   repeat
   0 < if slot CONN-LOST then ;


: FIRST-RESULT ( n n -- ^u8 ) {: slot:n deadline:n :}
   begin slot ['] CONN-LOST RESULT-EVENTS dup 0<> while
      slot swap deadline COPY-WAIT
   repeat drop
   slot CONN-PG@ LIB-GET-RESULT {: pg :}
   pg NULL-ADDR? if slot CONN-LOST then
   pg ;


\ Each piece is flushed before the next is asked for, so libpq holds at most one;
\ a piece refused again after the flush finds libpq out of memory.
: PUT-PIECE ( str n n -- ) {: data:str slot:n deadline:n :}
   slot data PUT-DATA 0= if
      slot deadline FLUSH-ALL
      slot data PUT-DATA 0= if slot CONN-LOST then
   then
   slot deadline FLUSH-ALL ;


\ why is NULL to end the copy, else the NUL-ended reason the server aborts it with.
: PUT-END ( n n ^u8 -- ) {: slot:n deadline:n why :}
   slot CONN-PG@ why LIB-PUT-COPY-END {: ended:n :}
   ended 0 < if slot CONN-LOST then
   ended 0= if
      slot deadline FLUSH-ALL
      slot CONN-PG@ why LIB-PUT-COPY-END 1 <> if slot CONN-LOST then
   then ;


\ COPY-EXCHANGE's states, and what each state's step finds: `lost` is a throw
\ out of the step.
ENUM copy-state starting copying refusing finishing settling
   turn done rejected rethrown abandoned closed ;ENUM
ENUM open-event wanted failed other lost ;ENUM
ENUM copy-event ready done threw lost ;ENUM
ENUM end-event ok failed lost ;ENUM
ENUM clear-event cleared lost ;ENUM


\ One copy: what COPY-EXCHANGE reads, and what the body's turns leave for it.
STRUCTURE copy DERIVE addr
   FIELD handle connection
   FIELD deadline n
   FIELD want n                   \ the first result's status that starts it
   FIELD code n                   \ a lost step's throw, for THROW-CLOSED
   FIELD text ^VEC:vector<u8>     \ the text it stated, NULL-PTR for none
   FIELD row str                  \ libpq's, until the body's turn frees it
   FIELD piece str                \ the body's last answer, sent next
   FIELD more bool                \ false once the body answered false
   FIELD turn bool                \ COPY-EXCHANGE rests for the body's turn
;STRUCTURE


: COPY-OUT? ( ^copy -- bool )   COPY-WANT @ PGRES-COPY-OUT = ;


\ The body may close the connection, so each step looks its slot up.
: COPY-SLOT ( ^copy -- n )   COPY-HANDLE @ CONN-SLOT ;


: WAIT-READ ( ^copy -- ) {: c :}
   c COPY-SLOT AIO:READABLE c COPY-DEADLINE @ COPY-WAIT ;


\ Keeps n, a code just caught, with a copy of its text in place of any kept.
: KEEP-LOST ( ^copy n -- ) {: c code:n :}
   code c COPY-CODE !
   c COPY-TEXT @ VEC:DELETE
   code REASON:KEEP c COPY-TEXT ! ;


\ DRAIN-STEP's answer is dropped: the next state's WAIT-QUERY polls afresh.
: FIRST-STATUS ( ^copy -- open-event ) {: c :}
   c COPY-SLOT {: slot:n :}
   slot c COPY-DEADLINE @ FIRST-RESULT {: pg :}
   pg LIB-RESULT-STATUS {: status:n :}
   status c COPY-WANT @ = if
      pg LIB-CLEAR  construct exchange-event copy slot MOVE-EXCHANGE
      construct open-event wanted exit
   then
   pg slot DRAIN-STEP drop
   status PGRES-FATAL-ERROR = if construct open-event failed exit then
   construct open-event other ;


: STARTING-STEP ( ^copy -- open-event ) {: c :}
   [: c FIRST-STATUS ;] catch {: rc:n :}
   rc 0<> if drop c rc KEEP-LOST construct open-event lost exit then ;


: HOLD-ROW ( ^copy n n -- ) {: c slot:n got:n :}
   slot COPY-ROW-CELL @ got >str c COPY-ROW ! ;


: READ-ROW ( ^copy -- copy-event ) {: c :}
   c COPY-SLOT {: slot:n :}
   begin slot NEXT-COPY-ROW dup 0= while drop c WAIT-READ repeat
   {: got:n :}
   got 0 > if c slot got HOLD-ROW construct copy-event ready exit then
   got -1 = if construct copy-event done exit then
   slot CONN-LOST ;


: SEND-PIECE ( ^copy -- copy-event ) {: c :}
   c COPY-SLOT {: slot:n :}
   c COPY-DEADLINE @ {: deadline:n :}
   c COPY-MORE @ 0= if
      slot deadline NULL-ARG PUT-END construct copy-event done exit
   then
   c COPY-PIECE @ slot deadline PUT-PIECE
   construct copy-event ready ;


: COPY-NEXT ( ^copy -- copy-event ) {: c :}
   c COPY-OUT? if c READ-ROW exit then
   c SEND-PIECE ;


: COPYING-STEP ( ^copy -- copy-event ) {: c :}
   c COPY-CODE @ 0<> if construct copy-event threw exit then
   [: c COPY-NEXT ;] catch {: rc:n :}
   rc 0<> if drop c rc KEEP-LOST construct copy-event lost exit then ;


: ABORT-IN ( ^copy -- ) {: c :}
   c COPY-SLOT c COPY-DEADLINE @ COPY-ABORT-Z STR:DATA PUT-END ;


: NO-COPY$ ( ^copy -- str )
   COPY-OUT? if s" the statement starts no COPY TO STDOUT" exit then
   s" the statement starts no COPY FROM STDIN" ;


: KEEP-REFUSAL ( ^copy -- clear-event ) {: c :}
   c COPY-SLOT c COPY-DEADLINE @ WAIT-QUERY
   [: s" " c NO-COPY$ KEEP-FAILED ;] RESULT-SCOPE
   construct clear-event cleared ;


: REFUSING-STEP ( ^copy -- clear-event ) {: c :}
   [: c KEEP-REFUSAL ;] catch {: rc:n :}
   rc 0<> if drop c rc KEEP-LOST construct clear-event lost exit then ;


\ A failure is kept for REJECTED$.
: END-OF ( PG:result -- end-event PG:result )
   OUTCOME MATCH outcome
      ok OF construct end-event ok ENDOF
      rows OF construct end-event failed ENDOF
      failed OF KEEP-FAILED construct end-event failed ENDOF
   ;MATCH swap ;


: KEEP-OUTCOME ( ^copy -- end-event ) {: c :}
   c COPY-SLOT c COPY-DEADLINE @ WAIT-QUERY [: END-OF ;] RESULT-SCOPE ;


: FINISHING-STEP ( ^copy -- end-event ) {: c :}
   [: c KEEP-OUTCOME ;] catch {: rc:n :}
   rc 0<> if drop c rc KEEP-LOST construct end-event lost exit then ;


\ A copy in is aborted first; the wait drops the rows a copy out has left.
: CLEAR-FINAL ( ^copy -- clear-event ) {: c :}
   c COPY-OUT? 0= if c ABORT-IN then
   c COPY-SLOT c COPY-DEADLINE @ WAIT-QUERY RESULT-SLOT CLEAR-SLOT
   construct clear-event cleared ;


: SETTLING-STEP ( ^copy -- clear-event ) {: c :}
   [: c CLEAR-FINAL ;] catch {: rc:n :}
   rc 0<> if drop c rc KEEP-LOST construct clear-event lost exit then ;


: TAKE-TURN ( ^copy -- )   true swap COPY-TURN ! ;

: THROW-QUERY ( ^copy -- )   drop E-QUERY throw ;

\ No state says where a step's throw left the exchange, so a connection
\ the throw did not close is closed.
: ABANDON-LIVE ( ^copy -- ) {: c :}
   c COPY-HANDLE @ LIVE? if c COPY-SLOT ABANDON-SLOT then ;

: THROW-CLOSED ( ^copy -- ) {: c :}
   c ABANDON-LIVE
   c COPY-TEXT @  NULL-PTR c COPY-TEXT !
   c COPY-CODE @ REASON:THROW-KEPT ;


\ Every action is in a step, so that a throw out of one is an input.
FSM:DEFINE COPY-EXCHANGE ( ^copy ) copy-state copy-event
   IN starting  STARTING-STEP ( open-event )
      wanted  -  >copying
      failed  -  >finishing
      other   -  >refusing
      lost    -  >closed
   IN copying  COPYING-STEP
      ready  -  >turn
      done   -  >finishing
      threw  -  >settling
      lost   -  >closed
   IN refusing  REFUSING-STEP ( clear-event )
      cleared  -  >rejected
      lost     -  >closed
   IN finishing  FINISHING-STEP ( end-event )
      ok      -  >done
      failed  -  >rejected
      lost    -  >closed
   IN settling  SETTLING-STEP ( clear-event )
      cleared  -  >rethrown
      lost     -  >abandoned
   FINAL turn       TAKE-TURN
   FINAL done       -
   FINAL rejected   THROW-QUERY
   FINAL rethrown   -
   FINAL abandoned  ABANDON-LIVE
   FINAL closed     THROW-CLOSED
;DEFINE


\ The record holds no body, which would outlive the locals a caller's body
\ reads, so the turns run here, between runs of the machine.
: TURNS ( ^copy [ -- ] -- ) {: c take :}
   c construct copy-state starting COPY-EXCHANGE
   begin c COPY-TURN @ while
      false c COPY-TURN !
      take catch {: rc:n :}
      rc c COPY-CODE !
      c construct copy-state copying COPY-EXCHANGE
      rc 0<> if rc throw then
   repeat ;


\ The text a lost step kept is freed however the copy ends.
: RUN-TURNS ( ^copy [ -- ] -- ) {: c take :}
   [: c take TURNS ;] [: c COPY-TEXT @ VEC:DELETE ;] finally ;


\ The empty first piece makes a copy in's first step send nothing and hand
\ the body its turn.
: OPEN-COPY ( ^copy connection n str -- )
   {: c handle:connection want:n s:str :}
   handle OP-SLOT {: slot:n :}
   handle c COPY-HANDLE !
   slot OP-DEADLINE c COPY-DEADLINE !
   want c COPY-WANT !
   s" " c COPY-PIECE !
   true c COPY-MORE !
   slot s COPY-SEND ;


: HAND-ROW ( ^copy [ str -- ] -- ) {: c body :}
   c COPY-ROW @ {: row:str :}
   [: row body execute ;] [: row STR:DATA LIB-FREEMEM ;] finally ;


: CHECK-PIECE ( str bool -- str bool ) {: s:str more:bool :}
   s STR:LEN BINARY-MAX > if E-CAPACITY throw then
   s more ;


\ A halt is served before each piece, as libpq may take every piece without a
\ wait that would serve it.
: ASK-PIECE ( ^copy [ -- str bool ] -- ) {: c body :}
   0 TASK:HALT-UNWIND
   body execute CHECK-PIECE
   c COPY-MORE !
   c COPY-PIECE ! ;


: RUN-COPY-OUT ( ^copy connection str [ str -- ] -- )
   {: c handle:connection s:str body :}
   c handle PGRES-COPY-OUT s OPEN-COPY
   c [: c body HAND-ROW ;] RUN-TURNS ;


: RUN-COPY-IN ( ^copy connection str [ -- str bool ] -- )
   {: c handle:connection s:str body :}
   c handle PGRES-COPY-IN s OPEN-COPY
   c [: c body ASK-PIECE ;] RUN-TURNS ;


public


\ The copy words run one COPY with no parameters, dropping a list staged and
\ never sent; a rejection, or a statement that starts no copy of their
\ direction and so runs to its end, is E-QUERY.

\ WITH-COPY-OUT hands the body each row, valid until it returns; after a throw
\ out of the body the rows left are read and dropped, leaving the connection idle.
: WITH-COPY-OUT ( connection str [ str -- ] -- )
   {: handle:connection s:str body :}
   [type] copy [: handle s body RUN-COPY-OUT ;] MEM:WITH-RECORD ;


\ WITH-COPY-IN sends each str the body answers, which need not end at a row, until
\ it answers false; a throw out of the body has the server roll the copy back.
: WITH-COPY-IN ( connection str [ -- str bool ] -- )
   {: handle:connection s:str body :}
   [type] copy [: handle s body RUN-COPY-IN ;] MEM:WITH-RECORD ;


private

\ The most COPY-IN sends in one piece: each piece is one PQputCopyData
\ call, so this bounds what libpq buffers at once.
1048576 constant PIECE-MAX          \ 1 MB

\ The data's next piece from the offset the cell holds, moving it past
\ the piece; false once every byte is sent.
: NEXT-PIECE ( str ^n -- str bool ) {: data:str at:^ :}
   at @ {: from:n :}
   data STR:LEN from - PIECE-MAX min {: len:n :}
   from len + at !
   data from len STR:SLICE  len 0 > ;

: SEND-PIECES ( ^n connection str str -- )
   {: at:^ handle:connection s:str data:str :}
   handle s [: data at NEXT-PIECE ;] WITH-COPY-IN ;

public


\ COPY-IN sends data held whole as the copy's, through WITH-COPY-IN in
\ pieces of at most PIECE-MAX bytes, which need not end at a row; empty
\ data sends no piece. It answers nothing: a copy writes every row it is
\ sent or none.
: COPY-IN ( connection str str -- )
   {: handle:connection s:str data:str :}
   [type] n [: handle s data SEND-PIECES ;] MEM:WITH-RECORD ;


private

-2147483648 constant INT4-MIN
2147483647 constant INT4-MAX
-1 constant NULL-LEN              \ a field's length that says NULL
1073741823 constant FIELD-MAX     \ PostgreSQL's largest value, 1 GB less 1

\ n bytes appended, zero, and where they start.
: GROW ( ^VEC:vector<u8> n -- ^u8 )   VEC:EXTEND SPAN:$ STR:DATA ;

: INT16+ ( ^VEC:vector<u8> n -- ) {: v value:n :}
   value v 2 GROW BE:U16! ;

: INT32+ ( ^VEC:vector<u8> n -- ) {: v value:n :}
   value v 4 GROW BE:U32! ;

: INT64+ ( ^VEC:vector<u8> n -- ) {: v value:n :}
   value v 8 GROW BE:U64! ;

public


\ PostgreSQL's binary COPY format, which `copy ... from stdin (format binary)`
\ reads: COPY-HEADER, then for each tuple COPY-TUPLE and its fields in column
\ order, then COPY-TRAILER. Each word appends to the caller's vector, and each
\ field is the binary form of its column's type, network order. The caller
\ answers the vector's bytes to WITH-COPY-IN in pieces of any size, which
\ need not end at a tuple, emptying it (VEC:RESIZE to 0) between pieces, or
\ gives them to COPY-IN once they are whole. A large field need not be
\ copied into the vector: COPY-LEN+ appends its length alone, and the caller
\ answers its bytes after the vector's, in pieces of any size.
: COPY-HEADER ( ^VEC:vector<u8> -- ) {: v :}
   S\" PGCOPY\n\xFF\r\n\x00" v VEC:APPEND
   v 0 INT32+                     \ flags: no OIDs
   v 0 INT32+ ;                   \ no header extension

\ A tuple of n fields begins.
: COPY-TUPLE ( ^VEC:vector<u8> n -- )   INT16+ ;

: COPY-NULL+ ( ^VEC:vector<u8> -- )   NULL-LEN INT32+ ;

\ A field of len bytes, whose bytes the caller appends or answers after it:
\ its length alone. One over FIELD-MAX bytes is E-FIELD, appending nothing.
: COPY-LEN+ ( ^VEC:vector<u8> n -- ) {: v len:n :}
   len FIELD-MAX > if E-FIELD throw then
   v len INT32+ ;

\ The bytes as given: text, bytea, a uuid's 16 bytes, or any binary form the
\ caller made. One over FIELD-MAX bytes is E-FIELD, appending nothing.
: COPY-BYTES+ ( ^VEC:vector<u8> str -- ) {: v s:str :}
   v s STR:LEN COPY-LEN+
   s v VEC:APPEND ;

: COPY-INT4+ ( ^VEC:vector<u8> n -- ) {: v value:n :}
   value INT4-MIN <  value INT4-MAX >  or if E-INT4 throw then
   v 4 INT32+
   v value INT32+ ;

: COPY-INT8+ ( ^VEC:vector<u8> n -- ) {: v value:n :}
   v 8 INT32+
   v value INT64+ ;

: COPY-BOOL+ ( ^VEC:vector<u8> bool -- ) {: v flag:bool :}
   v 1 INT32+
   flag if 1 else 0 then v 1 GROW c! ;

\ The JSON text after jsonb's version byte, 1; a field over FIELD-MAX bytes
\ is E-FIELD, appending nothing.
: COPY-JSONB+ ( ^VEC:vector<u8> str -- ) {: v s:str :}
   v s STR:LEN 1 + COPY-LEN+
   1 v 1 GROW c!
   s v VEC:APPEND ;

: COPY-TRAILER ( ^VEC:vector<u8> -- )   -1 INT16+ ;

;package
