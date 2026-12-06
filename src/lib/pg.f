\ pg.f - PostgreSQL over libpq, bound through the FFI FUNCTION: declarer;
\ src/lib/pg-rows.f reopens PG with OPEN, EXEC, QUERY and the row readers, and
\ with WITH-COPY-OUT and WITH-COPY-IN, which stream a COPY's data out of and into
\ the server.
\ A connection handle and a linear PG:result token name a slot in a process-wide
\ registry that grows as connections and results open, holding the libpq
\ pointer, the owning task and a generation: a stale handle is E-CLEARED,
\ another task's E-HANDLE (docs/design.md "Models taken from other Forths"). A
\ task that needs two databases opens two.
\ A transport failure libpq reports closes the connection and throws E-LOST.
\ PG:REJECTED$ (src/lib/pg-rows.f) answers the text of the task's last
\ operation's failure.
\ A libpq notice is one LOG line tagged pg, its level read from the message's
\ leading word: ERROR and a severity PG does not know at error level, WARNING at
\ warn level, FATAL and PANIC, which end the connection and whose text reaches
\ the caller, at debug level. NOTICE, INFO, DEBUG and LOG notices are dropped.
\
\ Each connection stages a call in one OS mapping, its arena, sized to the call
\ being built: the statement bytes, every parameter with its NUL and the
\ value, length, format and type arrays libpq reads, with no fixed ceiling. The
\ arena is released the moment libpq returns, and by the next PARAMS and CLOSE.
\ Parameters are recorded as offsets, never pointers, so growing the arena may
\ move it without invalidating anything staged.
\
\ CONNECT-START, SEND and POLL let one task drive many connections: the caller
\ owns readiness and deadlines (libpq ignores connect_timeout while polling),
\ registers the descriptor each POLL answers afresh, and uses a Unix socket or
\ a numeric hostaddr so DNS cannot block startup. POLL advances an attempt to
\ connected or rejected; CLOSE abandons it at any earlier point. CONNECT and the
\ WITH- scopes wait through AIO:AWAIT. One operation may be pending per
\ connection, as the EXCHANGE table keeps; a send copies its statement and
\ parameters. A SQL
\ rejection is the result's `failed` outcome with SQLSTATE and message, and
\ DETAIL$ and CONSTRAINT$ read its DETAIL and its constraint name. A
\ TASK:HALT ends a wait and leaves the connection to the task's own cleanup:
\ CLOSE, or ABANDON under a halt. A failed wait outside a COPY, on a connection
\ libpq still holds, and a halt in WITH-TRANSACTION's body leave it open,
\ marked for a reset (LEAVE-OPEN), its statement running on until its owner's
\ CLOSE cancels it. Each WITH- word runs one operation and the body over its
\ result, WITH-PIPELINE over each result it hands over, then clears it whether
\ the body returns or throws; the body hands the token back. The token does not
\ survive a throw out of the body, so the scope keeps its packed handle in the
\ running task's SCOPE-HEAD cell, where the cleanup reads it. A nested scope
\ saves the cell in RES-OUTER under its own slot and its cleanup puts it back,
\ so each cleanup retires its own result. Zero is no scope: a packed handle is
\ at least one HANDLE-STRIDE.
\ A close under the body leaves the token E-CLEARED; a halted task unwinds its
\ open result scopes through their `finally` at TASK:PAUSE, as a throw does.

require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/be.f
require src/lib/ieee754.f
require src/lib/span.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/type/deftype.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fork-child.f
require src/lib/ffi-callback.f
require src/lib/log.f
require src/lib/fsm.f
require src/lib/time.f

-9250 constant E-PG-FIRST
-9259 constant E-PG-LAST
\ That block is full, so PG's later codes take a second, separately named
\ region.
-9560 constant E-PG-GROWTH-FIRST
-9569 constant E-PG-GROWTH-LAST

package PG

public

-9250 s" the server rejected the conninfo, or libpq could not build a connection"
   ERROR:CODE E-CONNECT
-9251 s" readiness failure, no result, a COPY in a pipeline, rejected transaction verb or failed cancel"
   ERROR:CODE E-EXEC
-9252 s" a row or column index outside the result" ERROR:CODE E-COLUMN
-9253 s" a column read as a type its bytes are not, including an integer read of NULL, or an integer, real or bool read of a binary column"
   ERROR:CODE E-TYPE
-9254 s" a result used after CLEAR or its connection's close" ERROR:CODE E-CLEARED
-9255 s" a WITH-TRANSACTION, NOTIFIED? or NOTIFIED inside a transaction on the same connection"
   ERROR:CODE E-TRANSACTION
-9256 s" a handle another task owns or an image restore invalidated, a scope's token cleared or not handed back"
   ERROR:CODE E-HANDLE
-9257 s" a parameter past PostgreSQL's 65535, a value or copy piece longer than a C int, or a declaration out of range or changed after use"
   ERROR:CODE E-CAPACITY
-9259 s" an empty statement name, a poll with nothing pending, or an operation while the connection connects or another is pending"
   ERROR:CODE E-STATEMENT
-9560 s" a wait past its bound: the connection's DEADLINE! bound, which closed it only in a COPY or a pipeline, or CANCEL's, which left it open with the request perhaps sent"
   ERROR:CODE E-DEADLINE
-9561 s" a DEADLINE! or CANCEL bound outside 0..WAIT-MAX ms, or a negative NOTIFIED? or NOTIFIED wait"
   ERROR:CODE E-BOUND
-9562 s" the connection closed under the operation: libpq reported it lost or answered out of a pipeline's order, or the server ended the session"
   ERROR:CODE E-LOST

NEWTYPE connection
DEFLINEAR PG:result

DEFTYPE ROW
DEFTYPE COL

SUMTYPE connect-result
   VARIANT connected connection ;VARIANT
   VARIANT rejected str ;VARIANT
;SUMTYPE

\ The failure strings are the SQLSTATE and the server's primary message, or
\ libpq's report for a failure libpq made, in the result's own bytes, or
\ FAILED-SPANS' static text: each lives at least as long as TEXT$. An empty
\ statement, or one of only blanks or a comment, is `ok`: PostgreSQL counts
\ its empty query as no error.
SUMTYPE outcome
   VARIANT ok ;VARIANT
   VARIANT rows ;VARIANT
   VARIANT failed str str ;VARIANT
;SUMTYPE

\ A dispatcher registers the waiting descriptor and event mask with its own
\ loop, then calls POLL again. No progress step waits for socket readiness.
SUMTYPE progress
   VARIANT waiting fd n ;VARIANT
   VARIANT connected connection ;VARIANT
   VARIANT completed PG:result ;VARIANT
   VARIANT rejected str ;VARIANT
;SUMTYPE

\ Where a pipeline's result comes from: a statement, by its index, or the
\ Sync, for a failure no statement reports, as an implicit commit's.
ENUM origin
   VARIANT statement FIELD index n ;VARIANT
   VARIANT sync ;VARIANT
;ENUM

\ A pipeline statement's parameter: its pg_type OID, 0 to have PostgreSQL
\ infer it, and its text, none for NULL.
STRUCTURE parameter FIELD oid u32 FIELD value option<str> ;STRUCTURE

\ A pipeline statement: its SQL and its parameters, $1 first.
STRUCTURE statement
   FIELD sql str
   FIELD parameters ^VEC:vector<parameter>
;STRUCTURE

private

CAST: >CONNECTION ( n -- connection )
CAST: CONNECTION>N ( connection -- n )
LINEAR: N>RESULT ( n -- PG:result )
LINEAR: RESULT>N ( PG:result -- n )

\ libpq facts, read off /usr/include/libpq-fe.h and postgres_ext.h.
0 constant PGRES-POLLING-FAILED           \ PostgresPollingStatusType
1 constant PGRES-POLLING-READING
2 constant PGRES-POLLING-WRITING
3 constant PGRES-POLLING-OK
1 constant CONNECTION-BAD
0 constant TRANS-IDLE                     \ PGTransactionStatusType
2 constant TRANS-INTRANS
3 constant TRANS-INERROR
1 constant ERRORS-DEFAULT                 \ PGVerbosity
2 constant ERRORS-VERBOSE                 \ PGVerbosity: a report states its SQLSTATE
0 constant PGRES-EMPTY-QUERY              \ ExecStatusType
1 constant PGRES-COMMAND-OK
2 constant PGRES-TUPLES-OK
3 constant PGRES-COPY-OUT
4 constant PGRES-COPY-IN
7 constant PGRES-FATAL-ERROR
8 constant PGRES-COPY-BOTH
10 constant PGRES-PIPELINE-SYNC
11 constant PGRES-PIPELINE-ABORTED
$43 constant PG-DIAG-SQLSTATE             \ 'C'
$4D constant PG-DIAG-MESSAGE-PRIMARY      \ 'M'
$44 constant PG-DIAG-MESSAGE-DETAIL       \ 'D'
$6E constant PG-DIAG-CONSTRAINT-NAME      \ 'n'
0 constant NOTIFY-RELNAME                 \ PGnotify.relname's cell, libpq-fe.h
2 constant NOTIFY-EXTRA                   \ PGnotify.extra's cell, libpq-fe.h: past the C int be_pid, padded to a cell
0 constant OPTION-KEYWORD                 \ PQconninfoOption.keyword's cell, libpq-fe.h
3 constant OPTION-VAL                     \ PQconninfoOption.val's cell, libpq-fe.h
7 constant OPTION-CELLS                   \ a PQconninfoOption: six pointers and a C int, padded to a cell
0 constant TEXT-RESULT                    \ PQexecParams resultFormat
1 constant BINARY-FORMAT                  \ resultFormat and PQfformat: binary

$10 constant VERB-CAP                     \ BEGIN / COMMIT / ROLLBACK, this module's own
$1000 constant ARENA-MIN                  \ smallest call arena worth mapping
$100000000 constant HANDLE-STRIDE         \ low 32 bits name the registry slot
$7FFFFFFF constant GENERATION-MAX         \ positive signed handle, high 31 bits
$FFFFFFFFFFFFFFF8 constant CELL-MASK      \ round an arena offset up to a cell
-1 constant NO-OFFSET                     \ a NULL parameter has no arena bytes
0 constant NO-TYPE                        \ PostgreSQL infers the parameter's type
-1 constant TEXT-LEN                      \ a text or NULL parameter: format 0
$7FFFFFFF constant BINARY-MAX             \ libpq takes a value's or a copy piece's length as a C int
4 constant INT-BYTES                      \ a C int's size
8 constant F64-LEN                        \ float8's binary form
\ libpq's TCP liveness settings. A link that drops without a word otherwise
\ gives its socket no event until the OS's keepalive, about two hours idle.
10 constant IDLE-S                        \ keepalives_idle: idle s before the first probe
5 constant PROBE-S                        \ keepalives_interval: s between unanswered probes
3 constant PROBES                         \ keepalives_count: unanswered probes that end the link without tcp_user_timeout; Windows ignores it
30000 constant USER-TIMEOUT-MS            \ tcp_user_timeout, Linux only: ms the peer may go unheard while data or a probe is out
7 constant LOGIN-N                        \ the four liveness settings, dbname, password and the NULL ending each array
-1 constant NO-CONN                       \ RES-CONN of a free or half-claimed slot
-1 constant NO-OWNER                      \ CONN-OWNER of a connection no task holds
-1 constant NO-RES                        \ a pipeline statement's result slot once handed over
1 constant CANCEL-BUSY                    \ CONN-CANCEL's bit: a task dispatches through it
-1 constant CANCEL-RACED                  \ a CONN-CANCEL swap another task's change beat
10 constant DEC-BASE
$30 constant DIGIT-ZERO
0 constant NO-DEADLINE                    \ an operation on a connection with no bound
$7FFFFFFF constant WAIT-MAX               \ the longest one NOTIFIED? or NOTIFIED poll waits, in ms; BOUND>N's largest bound
65535 constant PARAM-MAX                  \ a Bind message counts its parameters in 16 bits
\ CANCEL's interval between requests: PostgreSQL drops a cancel that reaches a
\ backend still reading its command.
100 constant CANCEL-REPEAT-MS

\ The registry: connection and result records in chunks that never move, so a
\ record's address holds while other tasks claim records and add chunks. A
\ chunk is its link (the next chunk as a number, 0 ends the chain), then its
\ records; slot k is record k mod N of the chain's chunk k / N. A chain only
\ grows, and a free record is claimed again. The cells are scratch, so a
\ program starts with no chunk.
SCRATCH-VARIABLE CONN-CHUNKS
SCRATCH-VARIABLE CONN-TAIL
SCRATCH-VARIABLE CONN-CAPACITY             \ records in the chain, after its link
SCRATCH-VARIABLE RES-CHUNKS
SCRATCH-VARIABLE RES-TAIL
SCRATCH-VARIABLE RESULT-CAPACITY
$4000 constant REG-CHUNK-BYTES             \ one chunk's mapping: the growth unit, not a cap

\ A staged parameter: its arena offset, TEXT-LEN or its binary length, and
\ its pg_type OID or NO-TYPE.
STRUCTURE param DERIVE addr FIELD off n FIELD len n FIELD type n ;STRUCTURE

CAST: >PARAM ( ^u8 -- ^param )

\ A connection's record. `pending` is the result slot of the statement in
\ flight; `armed` counts the statements the connection has armed, which tells
\ CANCEL its statement from the owner's next. `exchange` is the exchange's tag:
\ another task's CANCEL reads it, so it is read and written atomically, and
\ NOTICE reads it through the address libpq hands it; a zeroed record reads
\ `closed`. `cancel` is the PGcancelConn CANCEL dispatches through, never the
\ PGconn, 0 when there is none; CANCEL-BUSY marks a dispatch, which libpq's
\ aligned allocations never set. `dirty` is nonzero while the connection must
\ be reset before its next use (DIRTY!), until RESET-SESSION or its close.
STRUCTURE conn-row DERIVE addr
   FIELD pg ^u8
   FIELD gen n
   FIELD live n
   FIELD owner n
   FIELD tx n
   FIELD param-n n
   FIELD arena ^u8
   FIELD arena-cap n
   FIELD arena-u n
   FIELD last-result ^u8
   FIELD pending n
   FIELD armed n
   FIELD exchange n
   FIELD params ^param
   FIELD param-cap n
   FIELD bound n
   FIELD copy-row ^u8
   FIELD cancel n
   FIELD result-format n
   FIELD dirty n
   BUFFER verb VERB-CAP
;STRUCTURE

STRUCTURE res-row DERIVE addr
   FIELD pg ^u8
   FIELD gen n
   FIELD live n
   FIELD owner n
   FIELD conn n
   FIELD outer n
   FIELD scoped n
   FIELD rows n
   FIELD cols n
;STRUCTURE

REG-CHUNK-BYTES CELL - CONN-ROW-BYTES / constant CONN-CHUNK-N
REG-CHUNK-BYTES CELL - RES-ROW-BYTES / constant RES-CHUNK-N

CAST: N>CONN-ROW ( n -- ^conn-row )
CAST: N>RES-ROW ( n -- ^res-row )
CAST: N>LINK ( n -- ^n )

: CHUNK-NEXT ( n -- n ) N>LINK atomic@ ;

: NTH-CHUNK ( n n -- n ) {: k:n :}
   k 0 ?do CHUNK-NEXT loop ;

: CONN-ROW-IN ( n n -- ^conn-row ) {: c:n i:n :}
   c CELL + i CONN-ROW-BYTES * + N>CONN-ROW ;

: RES-ROW-IN ( n n -- ^res-row ) {: c:n i:n :}
   c CELL + i RES-ROW-BYTES * + N>RES-ROW ;

\ A slot's record; the slot is below its chain's capacity.
: CONN-ROW ( n -- ^conn-row ) {: slot:n :}
   CONN-CHUNKS atomic@ slot CONN-CHUNK-N / NTH-CHUNK
   slot CONN-CHUNK-N mod CONN-ROW-IN ;

: RES-ROW ( n -- ^res-row ) {: slot:n :}
   RES-CHUNKS atomic@ slot RES-CHUNK-N / NTH-CHUNK
   slot RES-CHUNK-N mod RES-ROW-IN ;

: CONN-PG ( n -- ^^u8 ) CONN-ROW CONN-ROW-PG ;
: CONN-GEN ( n -- ^n ) CONN-ROW CONN-ROW-GEN ;
: CONN-LIVE ( n -- ^n ) CONN-ROW CONN-ROW-LIVE ;
: CONN-OWNER ( n -- ^n ) CONN-ROW CONN-ROW-OWNER ;
: CONN-TX ( n -- ^n ) CONN-ROW CONN-ROW-TX ;
: CONN-PARAM-N ( n -- ^n ) CONN-ROW CONN-ROW-PARAM-N ;
: CONN-ARENA ( n -- ^^u8 ) CONN-ROW CONN-ROW-ARENA ;
: CONN-ARENA-CAP ( n -- ^n ) CONN-ROW CONN-ROW-ARENA-CAP ;
: CONN-ARENA-U ( n -- ^n ) CONN-ROW CONN-ROW-ARENA-U ;
: CONN-LAST-RESULT ( n -- ^^u8 ) CONN-ROW CONN-ROW-LAST-RESULT ;
: CONN-PENDING ( n -- ^n ) CONN-ROW CONN-ROW-PENDING ;
: CONN-ARMED ( n -- ^n ) CONN-ROW CONN-ROW-ARMED ;
: CONN-EXCHANGE ( n -- ^n ) CONN-ROW CONN-ROW-EXCHANGE ;
: CONN-PARAMS ( n -- ^^param ) CONN-ROW CONN-ROW-PARAMS ;
: CONN-PARAM-CAP ( n -- ^n ) CONN-ROW CONN-ROW-PARAM-CAP ;
: CONN-BOUND ( n -- ^n ) CONN-ROW CONN-ROW-BOUND ;
: CONN-COPY-ROW ( n -- ^^u8 ) CONN-ROW CONN-ROW-COPY-ROW ;
: CONN-CANCEL ( n -- ^n ) CONN-ROW CONN-ROW-CANCEL ;
: CONN-RESULT-FORMAT ( n -- ^n ) CONN-ROW CONN-ROW-RESULT-FORMAT ;
: CONN-DIRTY ( n -- ^n ) CONN-ROW CONN-ROW-DIRTY ;

: RES-PG ( n -- ^^u8 ) RES-ROW RES-ROW-PG ;
: RES-GEN ( n -- ^n ) RES-ROW RES-ROW-GEN ;
: RES-LIVE ( n -- ^n ) RES-ROW RES-ROW-LIVE ;
: RES-OWNER ( n -- ^n ) RES-ROW RES-ROW-OWNER ;
: RES-CONN ( n -- ^n ) RES-ROW RES-ROW-CONN ;
: RES-OUTER ( n -- ^n ) RES-ROW RES-ROW-OUTER ;
: RES-SCOPED ( n -- ^n ) RES-ROW RES-ROW-SCOPED ;
: RES-ROWS ( n -- ^n ) RES-ROW RES-ROW-ROWS ;
: RES-COLS ( n -- ^n ) RES-ROW RES-ROW-COLS ;

variable GENERATION
SCRATCH-VARIABLE GROW-MUTEX
\ The packed handle of the running task's innermost result scope.
TASK:+USER SCOPE-HEAD n
\ The packed handle of the attempt CONNECT waits on, 0 when none. Its cleanup
\ is a quotation, which cannot read CONNECT's locals.
TASK:+USER CONNECT-HEAD n
\ The task's record: its last operation's failure text, no bytes when that
\ operation has none, null until the task's first.
TASK:+USER REJECTED-TEXT ^VEC:vector<u8>
\ Nonzero while ROLLBACK's statement runs: nothing then changes REJECTED-TEXT,
\ so it stays as the failure being rolled back left it.
TASK:+USER REJECTED-HOLD n
\ The SQLSTATE of the task's last connect the server rejected, its five bytes
\ little-endian in a cell; 0 for none, or for a rejection libpq made.
TASK:+USER REJECTED-STATE n

: CONN-CAP ( -- n ) CONN-CAPACITY atomic@ ;
: RESULT-CAP ( -- n ) RESULT-CAPACITY atomic@ ;


\ Every pointer is `^u8`, passed back or read at the width libpq states.
HB-TARGET-WINDOWS? [if] LIBRARY libpq.dll [then]
HB-TARGET-WINDOWS? 0= [if] VERSIONED-LIBRARY pq 5 [then]

FUNCTION: LIB-CONNECT-START-PARAMS PQconnectStartParams
   ( ^u8 ^u8 n -- ^u8 ) ;FUNCTION
FUNCTION: LIB-CONNINFO-PARSE PQconninfoParse ( ^u8 ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-CONNINFO-FREE PQconninfoFree ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-CONNECT-POLL PQconnectPoll ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-STATUS PQstatus ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-TRANSACTION-STATUS PQtransactionStatus ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-SET-NONBLOCKING PQsetnonblocking ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-SOCKET PQsocket ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-ERROR-MESSAGE PQerrorMessage ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-FINISH PQfinish ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-SET-ERROR-VERBOSITY PQsetErrorVerbosity ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-SET-NOTICE-PROCESSOR PQsetNoticeProcessor
   ( ^u8 n ^u8 -- n ) ;FUNCTION
FUNCTION: LIB-CANCEL-CREATE PQcancelCreate ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-CANCEL-BLOCKING PQcancelBlocking ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CANCEL-START PQcancelStart ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CANCEL-POLL PQcancelPoll ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CANCEL-SOCKET PQcancelSocket ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CANCEL-FINISH PQcancelFinish ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-CANCEL-RESET PQcancelReset ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-CANCEL-STATUS PQcancelStatus ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CANCEL-ERROR-MESSAGE PQcancelErrorMessage ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-SEND-QUERY PQsendQuery ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-QUERY-PARAMS PQsendQueryParams
   ( ^u8 ^u8 n ^u8 ^u8 ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-ENTER-PIPELINE PQenterPipelineMode ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-EXIT-PIPELINE PQexitPipelineMode ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-PIPELINE-SYNC PQpipelineSync ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-PREPARE PQsendPrepare
   ( ^u8 ^u8 ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-QUERY-PREPARED PQsendQueryPrepared
   ( ^u8 ^u8 n ^u8 ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-DESCRIBE-PREPARED PQsendDescribePrepared
   ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-FLUSH PQflush ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CONSUME-INPUT PQconsumeInput ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-IS-BUSY PQisBusy ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-GET-RESULT PQgetResult ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-RESULT-STATUS PQresultStatus ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-RESULT-ERROR-FIELD PQresultErrorField ( ^u8 n -- ^u8 ) ;FUNCTION
FUNCTION: LIB-RESULT-ERROR-MESSAGE PQresultErrorMessage ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-NTUPLES PQntuples ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-NFIELDS PQnfields ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-FNAME PQfname ( ^u8 n -- ^u8 ) ;FUNCTION
FUNCTION: LIB-FTYPE PQftype ( ^u8 n -- u32 ) ;FUNCTION
FUNCTION: LIB-FTABLE PQftable ( ^u8 n -- u32 ) ;FUNCTION
FUNCTION: LIB-FTABLECOL PQftablecol ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-FFORMAT PQfformat ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-GETVALUE PQgetvalue ( ^u8 n n -- ^u8 ) ;FUNCTION
FUNCTION: LIB-GETISNULL PQgetisnull ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: LIB-GETLENGTH PQgetlength ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: LIB-CLEAR PQclear ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-CMD-TUPLES PQcmdTuples ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-NOTIFIES PQnotifies ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-FREEMEM PQfreemem ( ^u8 -- ) ;FUNCTION
FUNCTION: LIB-PUT-COPY-END PQputCopyEnd ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-GET-COPY-DATA PQgetCopyData ( ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-PUT-COPY-DATA PQputCopyData ( ^u8 str -- i32 ) ;FUNCTION


: NULL-ARG ( -- ^u8 )
   NULL-PTR BYTE-VIEW ;


: NULL-ADDR? ( ^u8 -- bool ) {: p :}
   p FFI:>CELL 0= ;


\ libpq gives its strings no extent: each ends at its NUL.
: CSTR$ ( ^u8 -- str )
   dup ZLEN >str ;


: CONN-CHECK ( n -- ) {: slot:n :}
   slot 0 < if E-HANDLE throw then
   slot CONN-CAP >= if E-HANDLE throw then ;


: CONN-PG-CELL ( n -- ^^u8 ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-PG ;


: CONN-PG@ ( n -- ^u8 )   CONN-PG-CELL @ ;
: CONN-PG! ( ^u8 n -- ) {: p slot:n :}   p slot CONN-PG-CELL ! ;

: ARENA-CELL ( n -- ^^u8 ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-ARENA ;

: PARAMS-CELL ( n -- ^^param ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-PARAMS ;

: DRAIN-LAST-CELL ( n -- ^^u8 ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-LAST-RESULT ;

: DRAIN-LAST@ ( n -- ^u8 )   DRAIN-LAST-CELL @ ;
: DRAIN-LAST! ( ^u8 n -- ) {: p slot:n :}   p slot DRAIN-LAST-CELL ! ;

\ PQgetCopyData's char** out-parameter: the row libpq allocated.
: COPY-ROW-CELL ( n -- ^^u8 ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-COPY-ROW ;

: PENDING@ ( n -- n ) CONN-PENDING @ ;
: PENDING! ( n n -- ) CONN-PENDING ! ;


\ A connection's exchange. `starting`: an attempt libpq has not polled, which
\ waits for writable readiness first; `copying`: a copy scope's COPY has begun,
\ its body's turns between waits; `closed`: the slot holds no connection, a
\ lost one included.
ENUM exchange DERIVE eq DERIVE tag
   closed starting connecting idle pending copying ;ENUM
\ EXCHANGE's inputs, each made by the word that moves the exchange: `unsent`
\ is a send libpq rejected, `done` a statement's last result read.
ENUM exchange-event open poll connected send unsent copy done close ;ENUM

\ EXCHANGE's SENSE: the step's input is the event it is given.
: EVENT ( exchange-event -- exchange-event ) ;
: OUT-OF-TURN ( exchange-event -- ) drop E-STATEMENT throw ;

\ No OUT-OF-TURN line runs: IDLE-CHECK and POLL-SLOT test the exchange first;
\ open moves a slot just claimed free, so closed; unsent and copy follow send.
FSM:DEFINE EXCHANGE ( exchange-event ) exchange exchange-event
   IN closed  EVENT
      open       -            >starting
      poll       OUT-OF-TURN  >closed
      connected  OUT-OF-TURN  >closed
      send       OUT-OF-TURN  >closed
      unsent     OUT-OF-TURN  >closed
      copy       OUT-OF-TURN  >closed
      done       OUT-OF-TURN  >closed
      close      -            >closed
   IN starting  EVENT
      open       OUT-OF-TURN  >starting
      poll       -            >connecting
      connected  OUT-OF-TURN  >starting
      send       OUT-OF-TURN  >starting
      unsent     OUT-OF-TURN  >starting
      copy       OUT-OF-TURN  >starting
      done       OUT-OF-TURN  >starting
      close      -            >closed
   IN connecting  EVENT
      open       OUT-OF-TURN  >connecting
      poll       OUT-OF-TURN  >connecting
      connected  -            >idle
      send       OUT-OF-TURN  >connecting
      unsent     OUT-OF-TURN  >connecting
      copy       OUT-OF-TURN  >connecting
      done       OUT-OF-TURN  >connecting
      close      -            >closed
   IN idle  EVENT
      open       OUT-OF-TURN  >idle
      poll       OUT-OF-TURN  >idle
      connected  OUT-OF-TURN  >idle
      send       -            >pending
      unsent     OUT-OF-TURN  >idle
      copy       OUT-OF-TURN  >idle
      done       OUT-OF-TURN  >idle
      close      -            >closed
   IN pending  EVENT
      open       OUT-OF-TURN  >pending
      poll       OUT-OF-TURN  >pending
      connected  OUT-OF-TURN  >pending
      send       OUT-OF-TURN  >pending
      unsent     -            >idle
      copy       -            >copying
      done       -            >idle
      close      -            >closed
   IN copying  EVENT
      open       OUT-OF-TURN  >copying
      poll       OUT-OF-TURN  >copying
      connected  OUT-OF-TURN  >copying
      send       OUT-OF-TURN  >copying
      unsent     OUT-OF-TURN  >copying
      copy       OUT-OF-TURN  >copying
      done       -            >idle
      close      -            >closed
;DEFINE


: EXCHANGE@ ( n -- exchange ) CONN-EXCHANGE atomic@ EXCHANGE-TAG> ;

: EXCHANGE? ( n exchange -- bool ) swap EXCHANGE@ EXCHANGE-EQ ;

: MOVE-EXCHANGE ( exchange-event n -- ) {: e:exchange-event slot:n :}
   e slot EXCHANGE@ EXCHANGE-STEP drop
   EXCHANGE-TAG slot CONN-EXCHANGE atomic! ;

\ A statement sent whose last result has not been read.
: IN-FLIGHT? ( exchange -- bool )
   MATCH exchange
      closed OF false ENDOF
      starting OF false ENDOF
      connecting OF false ENDOF
      idle OF false ENDOF
      pending OF true ENDOF
      copying OF true ENDOF
   ;MATCH ;

: CONNECTING? ( exchange -- bool )
   MATCH exchange
      closed OF false ENDOF
      starting OF true ENDOF
      connecting OF true ENDOF
      idle OF false ENDOF
      pending OF false ENDOF
      copying OF false ENDOF
   ;MATCH ;

: IDLE-CHECK ( n -- ) {: slot:n :}
   slot construct exchange idle EXCHANGE? 0= if E-STATEMENT throw then ;


: ARENA-BASE ( n -- ^u8 )   ARENA-CELL @ ;
: ARENA-BASE! ( ^u8 n -- ) {: p slot:n :}   p slot ARENA-CELL ! ;
: PARAMS@ ( n -- ^param )   PARAMS-CELL @ ;
: PARAMS! ( ^param n -- ) {: p slot:n :}   p slot PARAMS-CELL ! ;

\ The generation publishes the slot's owner: written with release after the
\ owner and read with acquire before it, so a reader that sees a generation
\ sees the owner stored with it.
: CONN-GEN@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-GEN atomic@ ;
: CONN-GEN! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-GEN atomic! ;
: CONN-LIVE-CELL ( n -- ^n ) {: slot:n :}   slot CONN-CHECK slot CONN-LIVE ;
: CONN-LIVE@ ( n -- n )   CONN-LIVE-CELL atomic@ ;
: CONN-LIVE! ( n n -- ) {: v:n slot:n :}   v slot CONN-LIVE-CELL atomic! ;
: CONN-OWNER@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-OWNER @ ;
: CONN-OWNER! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-OWNER ! ;
: CONN-TX@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-TX @ ;
: CONN-TX! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-TX ! ;
: PARAM-N@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-PARAM-N @ ;
: PARAM-N! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-PARAM-N ! ;
: ARENA-CAP@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-ARENA-CAP @ ;
: ARENA-CAP! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-ARENA-CAP ! ;
: ARENA-U@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-ARENA-U @ ;
: ARENA-U! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-ARENA-U ! ;
: PARAM-CAP@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-PARAM-CAP @ ;
: PARAM-CAP! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-PARAM-CAP ! ;
: BOUND@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-BOUND @ ;
: DIRTY@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-DIRTY @ ;
: DIRTY! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-DIRTY ! ;
: BOUND! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-BOUND ! ;
: FORMAT@ ( n -- n ) {: slot:n :}   slot CONN-CHECK slot CONN-RESULT-FORMAT @ ;
: FORMAT! ( n n -- ) {: v:n slot:n :}   slot CONN-CHECK v slot CONN-RESULT-FORMAT ! ;

: VERB-BUF ( n -- ^u8 ) {: slot:n :}
   slot CONN-CHECK slot CONN-ROW CONN-ROW-VERB SPAN:$ STR:DATA ;

: PARAM-CHECK ( n n -- ) {: slot:n idx:n :}
   idx 0 < if E-CAPACITY throw then
   idx slot PARAM-CAP@ >= if E-CAPACITY throw then ;


: PARAM-REC ( n n -- ^param ) {: slot:n idx:n :}
   slot idx PARAM-CHECK
   slot PARAMS@ idx PARAM-AT ;


: RES-CHECK ( n -- ) {: slot:n :}
   slot 0 < if E-HANDLE throw then
   slot RESULT-CAP >= if E-HANDLE throw then ;


: RES-PG-CELL ( n -- ^^u8 ) {: slot:n :}
   slot RES-CHECK
   slot RES-PG ;


: RES-PG@ ( n -- ^u8 )   RES-PG-CELL @ ;

\ A PGresult never changes once made, so its row and column counts are read
\ here, once, into the slot beside it; a cleared slot (NULL) counts none.
: RES-PG! ( ^u8 n -- ) {: p slot:n :}
   p slot RES-PG-CELL !
   p NULL-ADDR? if
      0 slot RES-ROWS !
      0 slot RES-COLS !
   else
      p LIB-NTUPLES slot RES-ROWS !
      p LIB-NFIELDS slot RES-COLS !
   then ;

: RES-ROWS@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-ROWS @ ;
: RES-COLS@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-COLS @ ;

: RES-GEN@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-GEN @ ;
: RES-GEN! ( n n -- ) {: v:n slot:n :}   slot RES-CHECK v slot RES-GEN ! ;
: RES-LIVE-CELL ( n -- ^n ) {: slot:n :}   slot RES-CHECK slot RES-LIVE ;
: RES-LIVE@ ( n -- n )   RES-LIVE-CELL atomic@ ;
: RES-LIVE! ( n n -- ) {: v:n slot:n :}   v slot RES-LIVE-CELL atomic! ;
: RES-OWNER@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-OWNER @ ;
: RES-OWNER! ( n n -- ) {: v:n slot:n :}   slot RES-CHECK v slot RES-OWNER ! ;
: RES-CONN@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-CONN @ ;
: RES-CONN! ( n n -- ) {: v:n slot:n :}   slot RES-CHECK v slot RES-CONN ! ;
: RES-OUTER@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-OUTER @ ;
: RES-OUTER! ( n n -- ) {: v:n slot:n :}   slot RES-CHECK v slot RES-OUTER ! ;
: RES-SCOPED@ ( n -- n ) {: slot:n :}   slot RES-CHECK slot RES-SCOPED @ ;
: RES-SCOPED! ( n n -- ) {: v:n slot:n :}   slot RES-CHECK v slot RES-SCOPED ! ;


: ALLOC-ARENA ( n -- ^u8 )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop ;


: RELEASE-ARENA ( ^u8 n -- )
   MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


: LARGER ( n n -- n )
   2dup < if nip else drop then ;


\ Doubling, floored at ARENA-MIN and raised to whatever this call needs, so a
\ statement built byte by byte costs a bounded number of mappings. An
\ overflowing double falls through to `want`, which the allocation checks.
: ARENA-FIT ( n n -- n ) {: have:n want:n :}
   have 2 * ARENA-MIN LARGER want LARGER ;


: ARENA-RELEASE ( n -- ) {: slot:n :}
   slot ARENA-BASE {: base :}
   base NULL-ADDR? 0= if base slot ARENA-CAP@ RELEASE-ARENA then
   NULL-ARG slot ARENA-BASE!
   0 slot ARENA-CAP!
   0 slot ARENA-U! ;


: ARENA-MOVE ( n n -- ) {: slot:n cap:n :}
   cap ALLOC-ARENA {: fresh :}
   slot ARENA-BASE {: base :}
   base NULL-ADDR? 0= if
      base fresh slot ARENA-U@ BYTE-COPY
      base slot ARENA-CAP@ RELEASE-ARENA
   then
   fresh slot ARENA-BASE!
   cap slot ARENA-CAP! ;


\ The bytes wanted are compared with the room left, and with what a cell can
\ still count, before they join the fill: added first, a length near the maximum
\ cell wraps the sum under the capacity and the arena is never grown.
: ARENA-ENSURE ( n n -- ) {: slot:n extra:n :}
   extra 0 < if E-CAPACITY throw then
   extra slot ARENA-CAP@ slot ARENA-U@ - <= if exit then
   extra MEM-MAX-N slot ARENA-U@ - > if E-CAPACITY throw then
   slot slot ARENA-CAP@ slot ARENA-U@ extra + ARENA-FIT ARENA-MOVE ;


: ARENA-BYTE+ ( n n -- ) {: c:n slot:n :}
   slot 1 ARENA-ENSURE
   c slot ARENA-BASE slot ARENA-U@ + c!
   slot ARENA-U@ 1 + slot ARENA-U! ;


\ Reserve first: an impossible length must fail without reading source bytes.
: ARENA-CSTR ( str n -- n )
   {: s:str slot:n :}
   s STR:LEN 0 < if E-CAPACITY throw then
   s STR:LEN FFI:CSTR-ROOM {: room:n :}
   slot room ARENA-ENSURE
   slot ARENA-U@ {: off:n :}
   s slot ARENA-BASE off + room SPAN:MAKE FFI:CSTR drop
   off room + slot ARENA-U!
   off ;


: ARENA-BYTES ( str n -- n )
   {: s:str slot:n :}
   slot s STR:LEN ARENA-ENSURE
   slot ARENA-U@ {: off:n :}
   s STR:DATA slot ARENA-BASE off + s STR:LEN BYTE-COPY
   off s STR:LEN + slot ARENA-U!
   off ;


: ARENA-U64 ( n n -- n ) {: value:n slot:n :}
   slot F64-LEN ARENA-ENSURE
   slot ARENA-U@ {: off:n :}
   value slot ARENA-BASE off + BE:U64!
   off F64-LEN + slot ARENA-U!
   off ;


\ len unwritten bytes at the arena's next cell-aligned offset, which they end;
\ that offset. The caller fills them.
: ARENA-ALIGNED ( n n -- n )
   {: len:n slot:n :}
   slot ARENA-U@ CELL 1 - + CELL-MASK and {: off:n :}
   off len + {: end:n :}
   slot end slot ARENA-U@ - ARENA-ENSURE
   end slot ARENA-U!
   off ;


: ARENA-DIGITS ( n n -- ) {: value:n slot:n :}
   value DEC-BASE < if
      value DIGIT-ZERO + slot ARENA-BYTE+ exit
   then
   value DEC-BASE / slot RECURSE
   value DEC-BASE mod DIGIT-ZERO + slot ARENA-BYTE+ ;


\ STR:MIN-I64 has no positive magnitude, so its digits come from the canonical
\ table rather than a negate that would overflow.
: ARENA-MIN-I64 ( n -- ) {: slot:n :}
   STR:MINUS slot ARENA-BYTE+
   slot STR:I64-DIGITS ARENA-ENSURE
   STR:MIN-I64$ slot ARENA-BASE slot ARENA-U@ + STR:I64-DIGITS BYTE-COPY
   slot ARENA-U@ STR:I64-DIGITS + slot ARENA-U! ;


: ARENA-INT ( n n -- n ) {: value:n slot:n :}
   slot ARENA-U@ {: off:n :}
   value STR:MIN-I64 = if
      slot ARENA-MIN-I64
   else
      value 0 < if STR:MINUS slot ARENA-BYTE+ then
      value 0 < if value negate else value then slot ARENA-DIGITS
   then
   0 slot ARENA-BYTE+
   off ;


\ What a call stages: the parameters and BINARY-RESULT's form.
: RESET-STAGED ( n -- ) {: slot:n :}
   TEXT-RESULT slot FORMAT!
   0 slot PARAM-N!
   slot ARENA-RELEASE ;


: RECS-LEN ( n -- NUM:alloc-byte-len )
   PARAM-BYTES * MEM:BYTES-ALLOC-LEN ;


\ The record mapping outlives CLOSE and goes with the registry.
: PARAMS-RELEASE ( n -- )
   {: slot:n :}
   slot PARAM-CAP@ {: cap:n :}
   cap 0<> if slot PARAMS@ BYTE-VIEW cap RECS-LEN MEM:RELEASE-BYTES then
   NULL-PTR slot PARAMS!
   0 slot PARAM-CAP! ;


: PARAM-GROW ( n n -- )
   {: slot:n cap:n :}
   cap RECS-LEN MEM:ALLOC-BYTES drop >PARAM {: recs:^param :}
   slot PARAM-N@ {: used:n :}
   used 0 > if
      slot PARAMS@ BYTE-VIEW recs BYTE-VIEW used PARAM-BYTES * BYTE-COPY
   then
   slot PARAMS-RELEASE
   recs slot PARAMS!
   cap slot PARAM-CAP! ;


: PARAM-ROOM ( n -- ) {: slot:n :}
   slot PARAM-N@ {: used:n :}
   used PARAM-MAX >= if E-CAPACITY throw then
   used slot PARAM-CAP@ < if exit then
   slot slot PARAM-CAP@ PARAM-BYTES * used 1 + PARAM-BYTES * ARENA-FIT
   PARAM-BYTES / PARAM-GROW ;


: PARAM-OFF+ ( n n n n -- )
   {: off:n len:n oid:n slot:n :}
   slot PARAM-N@ {: idx:n :}
   slot idx PARAM-REC {: rec:^param :}
   off rec PARAM-OFF !
   len rec PARAM-LEN !
   oid rec PARAM-TYPE !
   idx 1 + slot PARAM-N! ;


: ARENA-ARG ( n n -- ^u8 )
   {: slot:n off:n :}
   off NO-OFFSET = if NULL-ARG exit then
   slot ARENA-BASE off + ;


: PARAM-PTR ( n n -- ^u8 )
   {: slot:n idx:n :}
   slot slot idx PARAM-REC PARAM-OFF @ ARENA-ARG ;


: FILL-PARAM-ARRAY ( n n -- ) {: slot:n off:n :}
   slot ARENA-BASE off + {: arr :}
   slot PARAM-N@ 0 ?do
      slot i PARAM-PTR arr i ptr-field !
   loop ;


\ A binary parameter's length and format 1; a text or NULL one's 0 and 0.
: FORMAT-PAIR ( n -- n n )
   dup TEXT-LEN = if drop 0 0 else 1 then ;


: FILL-LENS-FORMATS ( n n n -- )
   {: slot:n lens:n fmts:n :}
   slot ARENA-BASE {: base :}
   slot PARAM-N@ 0 ?do
      slot i PARAM-REC PARAM-LEN @ FORMAT-PAIR
      base fmts + i INT-BYTES * + LE:U32!
      base lens + i INT-BYTES * + LE:U32!
   loop ;


: BINARY? ( n -- bool )
   {: slot:n :}
   slot PARAM-N@ 0 ?do
      slot i PARAM-REC PARAM-LEN @ TEXT-LEN <> if true unloop exit then
   loop
   false ;


: TYPED? ( n -- bool )
   {: slot:n :}
   slot PARAM-N@ 0 ?do
      slot i PARAM-REC PARAM-TYPE @ NO-TYPE <> if true unloop exit then
   loop
   false ;


: FILL-TYPES ( n n -- )
   {: slot:n types:n :}
   slot ARENA-BASE types + {: arr :}
   slot PARAM-N@ 0 ?do
      slot i PARAM-REC PARAM-TYPE @  arr i INT-BYTES * + LE:U32!
   loop ;


: WRITTEN ( n bool -- n ) {: off:n kept:bool :}
   kept if off else NO-OFFSET then ;


\ The pointer array, then C int lengths and formats if a parameter is binary and
\ u32 OIDs if one is typed, else NO-OFFSET; appended last, at the final base.
: PARAM-ARRAY ( n -- n n n n )
   {: slot:n :}
   slot PARAM-N@ INT-BYTES * {: ints:n :}
   slot BINARY? {: binary:bool :}
   slot TYPED? {: typed:bool :}
   slot PARAM-N@ cells {: ptrs:n :}
   binary if ints 2 * else 0 then {: lenfmt:n :}
   typed if ints else 0 then {: oids:n :}
   ptrs lenfmt + oids + slot ARENA-ALIGNED {: off:n :}
   off ptrs + {: lens:n :}
   lens ints + {: fmts:n :}
   lens lenfmt + {: types:n :}
   slot off FILL-PARAM-ARRAY
   binary if slot lens fmts FILL-LENS-FORMATS then
   typed if slot types FILL-TYPES then
   off lens binary WRITTEN fmts binary WRITTEN types typed WRITTEN ;


: PACK-HANDLE ( n n -- n ) {: gen:n slot:n :}
   gen HANDLE-STRIDE * slot + ;


: HANDLE-SLOT ( n -- n ) {: handle:n :}
   handle HANDLE-STRIDE mod ;


: HANDLE-GEN ( n -- n ) {: handle:n :}
   handle HANDLE-STRIDE / ;


\ A process-wide generation survives registry release, so allocating the same
\ slot after a release cannot revive an earlier handle.
: NEXT-GENERATION ( -- n )
   1 GENERATION atomic-add 1+ dup GENERATION-MAX > if E-CAPACITY throw then ;

: BUMP-CONN-GEN ( n -- ) {: slot:n :}
   NEXT-GENERATION slot CONN-GEN! ;


: BUMP-RES-GEN ( n -- ) {: slot:n :}
   NEXT-GENERATION slot RES-GEN! ;


\ Generation 0 marks a slot no handle names: free, or claimed and not yet
\ opened. OF-ID can build any raw cell, so a handle below one stride is rejected.
: CONN-SLOT ( connection -- n ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw HANDLE-STRIDE < if E-HANDLE throw then
   raw HANDLE-SLOT {: slot:n :}
   slot CONN-LIVE@ 0= if E-HANDLE throw then
   slot CONN-GEN@ raw HANDLE-GEN <> if E-HANDLE throw then
   slot CONN-OWNER@ TASK:SELF-N <> if E-HANDLE throw then
   slot ;


\ The slot a handle names while its connection lives, whatever task owns it;
\ NO-CONN for a closed connection or a handle no CONNECT-START made.
: NAMED-SLOT ( connection -- n ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw HANDLE-STRIDE < if NO-CONN exit then
   raw HANDLE-SLOT {: slot:n :}
   slot CONN-CAP >= if NO-CONN exit then
   slot CONN-LIVE@ 0= if NO-CONN exit then
   slot CONN-GEN@ raw HANDLE-GEN <> if NO-CONN exit then
   slot ;


\ A scoped result whose connection closed keeps its slot, with no PGresult,
\ until its scope ends. The slot it answers has passed RES-CHECK, so a word
\ given it reads the registry unchecked.
: RESULT-SLOT ( n -- n ) {: raw:n :}
   raw 0 < if E-HANDLE throw then
   raw HANDLE-SLOT {: slot:n :}
   slot RES-CHECK
   slot RES-LIVE atomic@ 0= if E-CLEARED throw then
   slot RES-GEN @ raw HANDLE-GEN <> if E-CLEARED throw then
   slot RES-OWNER @ TASK:SELF-N <> if E-HANDLE throw then
   slot RES-PG @ NULL-ADDR? if E-CLEARED throw then
   slot ;


\ The registry is shared by every task, so a slot is claimed by winning the
\ compare-and-swap on its live cell, never by a read-then-write a second task
\ could interleave with. The claim is what publishes the slot as taken; the
\ owner fills the rest afterwards; until it sets the generation no handle
\ matches the slot. With every record taken the claimer adds a chunk; two
\ claimers adding at once add two.
: CLAIM-CONN-IN ( n n -- n ) {: c:n base:n :}
   CONN-CHUNK-N 0 ?do
      0 1 c i CONN-ROW-IN CONN-ROW-LIVE atomic-cas 0= if
         base i + unloop exit
      then
   loop
   -1 ;


: CLAIM-RES-IN ( n n -- n ) {: c:n base:n :}
   RES-CHUNK-N 0 ?do
      0 1 c i RES-ROW-IN RES-ROW-LIVE atomic-cas 0= if
         base i + unloop exit
      then
   loop
   -1 ;


: GROW-LOCK ( -- ) begin 0 1 GROW-MUTEX atomic-cas 0= until ;
: GROW-UNLOCK ( -- ) 0 GROW-MUTEX atomic! ;


\ A just-forked child frees the lock first: it inherits a growth another task
\ was in, so its own would wait for ever.
: REGISTER-CHILD-RESET ( -- )
   [: GROW-UNLOCK ;] FORK-CHILD:REGISTER ;
REGISTER-CHILD-RESET


\ A chunk's mapping is zero-filled: its records read free.
: NEW-CHUNK ( -- n )
   REG-CHUNK-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop FFI:>CELL ;


\ Links chunk c at the tail under the lock, mapped outside it; the capacity
\ grows after the link, so a slot below it always reaches its chunk.
: CONN-GROW ( -- )
   NEW-CHUNK {: c:n :}
   GROW-LOCK
   CONN-TAIL @ 0= if c CONN-CHUNKS atomic! else c CONN-TAIL @ N>LINK atomic! then
   c CONN-TAIL !
   CONN-CAP CONN-CHUNK-N + CONN-CAPACITY atomic!
   GROW-UNLOCK ;


\ A free result record reads NO-CONN before its chunk is linked.
: RES-GROW ( -- )
   NEW-CHUNK {: c:n :}
   RES-CHUNK-N 0 ?do NO-CONN c i RES-ROW-IN RES-ROW-CONN ! loop
   GROW-LOCK
   RES-TAIL @ 0= if c RES-CHUNKS atomic! else c RES-TAIL @ N>LINK atomic! then
   c RES-TAIL !
   RESULT-CAP RES-CHUNK-N + RESULT-CAPACITY atomic!
   GROW-UNLOCK ;


: CLAIM-CONN-SLOT ( -- n )
   begin
      CONN-CHUNKS atomic@ 0
      begin over 0<> while
         2dup CLAIM-CONN-IN dup 0 >= if nip nip exit then drop
         CONN-CHUNK-N + swap CHUNK-NEXT swap
      repeat
      2drop CONN-GROW
   again ;


: CLAIM-RES-SLOT ( -- n )
   begin
      RES-CHUNKS atomic@ 0
      begin over 0<> while
         2dup CLAIM-RES-IN dup 0 >= if nip nip exit then drop
         RES-CHUNK-N + swap CHUNK-NEXT swap
      repeat
      2drop RES-GROW
   again ;


: FIELD$ ( ^u8 -- str ) {: p :}
   p NULL-ADDR? if NULL-ARG 0 >str exit then
   p CSTR$ ;


: -TRAILING-LF ( str -- str )
   {: s:str :}
   s STR:LEN 0 > if s STR:DATA s STR:LEN 1- + c@ STR:LF = if s STR:DATA s STR:LEN 1- >str exit then then
   s ;


\ Logs once why a cancel object failed, in libpq's words.
: CANCEL-FAILED ( ^u8 LOG:level -- ) {: cancel level :}
   level s" pg" LOG:LINE
   cancel LIB-CANCEL-ERROR-MESSAGE FIELD$ -TRAILING-LF LOG:TEXT+
   LOG:;LINE ;


\ libpq 17+ gives the cancel the connection's encryption and timeout options. A
\ failure is logged with libpq's reason.
: DISPATCH-CANCEL ( ^u8 -- ^u8 )
   dup LIB-CANCEL-BLOCKING 0= if dup LOG:ERROR CANCEL-FAILED E-EXEC throw then ;


CAST: N>CANCEL ( n -- ^u8 )

: CANCEL-CELL ( n -- ^n ) {: slot:n :}
   slot CONN-CHECK
   slot CONN-CANCEL ;


\ One attempt to mark the object busy: its address, 0 when there is none or a
\ task already dispatches through it, CANCEL-RACED when the cell changed.
: CANCEL-TRY ( ^n -- n ) {: cell :}
   cell atomic@ {: held:n :}
   held 0= if 0 exit then
   held CANCEL-BUSY and 0<> if 0 exit then
   held held CANCEL-BUSY or cell atomic-cas held <> if CANCEL-RACED exit then
   held ;


\ Takes the object for one dispatch, which makes the taker its only user.
: CANCEL-TAKE ( n -- n )
   CANCEL-CELL {: cell :}
   begin cell CANCEL-TRY dup CANCEL-RACED = while drop repeat ;


\ Ends a dispatch, readying the object for the next. It goes back to the cell
\ unless the owner finished the slot meanwhile, which left the free to this task.
: CANCEL-GIVE ( n n -- ) {: held:n slot:n :}
   held N>CANCEL LIB-CANCEL-RESET
   held CANCEL-BUSY or {: busy:n :}
   busy held slot CANCEL-CELL atomic-cas busy = if exit then
   held N>CANCEL LIB-CANCEL-FINISH ;


\ One attempt to empty the cell: what it held, or CANCEL-RACED.
: CANCEL-CLEAR ( ^n -- n ) {: cell :}
   cell atomic@ {: held:n :}
   held 0 cell atomic-cas held <> if CANCEL-RACED exit then
   held ;


\ The owner, as the slot finishes: frees the object, or leaves it to the task
\ dispatching through it.
: CANCEL-DROP ( n -- )
   CANCEL-CELL {: cell :}
   begin cell CANCEL-CLEAR dup CANCEL-RACED = while drop repeat
   {: held:n :}
   held 0= if exit then
   held CANCEL-BUSY and 0<> if exit then
   held N>CANCEL LIB-CANCEL-FINISH ;


\ PQfinish alone lets a pending statement run on after the client exits.
: CANCEL-PENDING ( n -- n )
   {: slot:n :}
   slot EXCHANGE@ IN-FLIGHT? 0= if slot exit then
   \ PQcancelCreate needs the open socket, which a CONNECTION_BAD one has lost.
   slot CONN-PG@ LIB-STATUS CONNECTION-BAD = if slot exit then
   slot CONN-PG@ LIB-CANCEL-CREATE {: cancel :}
   cancel NULL-ADDR? if E-EXEC throw then
   cancel ['] DISPATCH-CANCEL catch {: held code:n :}
   cancel LIB-CANCEL-FINISH
   code 0<> if code throw then
   slot ;


\ The owner is stored before the generation a handle must match (CONN-GEN!), so
\ no handle matches the slot while the previous owner still stands.
: OPEN-CONN-SLOT ( n -- ) {: slot:n :}
   TASK:SELF-N slot CONN-OWNER!
   slot BUMP-CONN-GEN
   NULL-ARG slot DRAIN-LAST!
   0 slot CONN-TX!
   0 slot BOUND!
   0 slot DIRTY!
   slot RESET-STAGED ;


: CONN-HANDLE ( n -- connection ) {: slot:n :}
   slot CONN-GEN@ slot PACK-HANDLE >CONNECTION ;


: RETIRE-CONN-SLOT ( n -- ) {: slot:n :}
   slot ARENA-RELEASE
   NULL-ARG slot CONN-PG!
   NULL-ARG slot DRAIN-LAST!
   construct exchange-event close slot MOVE-EXCHANGE
   0 slot CONN-GEN!
   0 slot CONN-TX!
   0 slot CONN-LIVE! ;


: FILL-RES-SLOT ( ^u8 n n -- n ) {: pg conn:n slot:n :}
   pg slot RES-PG!
   slot BUMP-RES-GEN
   TASK:SELF-N slot RES-OWNER!
   conn slot RES-CONN!
   slot RES-GEN@ slot PACK-HANDLE ;


\ The owning connection is unset BEFORE the slot is published as free, so a
\ concurrent CLOSE scanning for its own results can never match a slot another
\ task has just claimed but not yet filled. NO-CONN is what a free or
\ half-claimed slot reads, which is why the registry starts that way.
: RETIRE-RES-SLOT ( n -- ) {: slot:n :}
   NULL-ARG slot RES-PG!
   0 slot RES-GEN!
   NO-CONN slot RES-CONN!
   0 slot RES-OUTER!
   0 slot RES-SCOPED!
   0 slot RES-LIVE! ;


\ A scoped slot is retired only by its scope, which keeps the task's chain of
\ open scopes sound: a close under the body frees the PGresult and leaves the
\ slot to the scope, where every later read is E-CLEARED.
: DETACH-RES-SLOT ( n -- ) {: slot:n :}
   slot RES-PG@ LIB-CLEAR
   NULL-ARG slot RES-PG!
   NO-CONN slot RES-CONN! ;


\ A pending statement gets no cancel here: CLOSE-SLOT sends one first; ABANDON
\ never does, nor does ABANDON-SLOT on a bounded connection. A CANCEL another
\ task is sending goes on to its end, and that task frees the cancel object.
: FINISH-SLOT ( n -- )
   {: slot:n :}
   RESULT-CAP 0 ?do
      i RES-LIVE@ 0<> i RES-CONN@ slot = and if
         i RES-SCOPED@ 0<> if
            i DETACH-RES-SLOT
         else
            i RES-PG@ LIB-CLEAR
            i RETIRE-RES-SLOT
         then
      then
   loop
   slot DRAIN-LAST@ NULL-ADDR? 0= if slot DRAIN-LAST@ LIB-CLEAR then
   slot CANCEL-DROP
   slot CONN-PG@ LIB-FINISH
   slot RETIRE-CONN-SLOT ;


: CLOSE-SLOT ( n -- n )
   {: slot:n :}
   slot ['] CANCEL-PENDING catch nip {: code:n :}
   slot FINISH-SLOT
   code ;


\ A close the caller did not ask for, made under another failure that stays
\ primary. A bounded connection gets no native cancel, which could block on an
\ unreachable server past the bound.
: ABANDON-SLOT ( n -- )
   {: slot:n :}
   slot BOUND@ 0<> if slot FINISH-SLOT exit then
   slot CLOSE-SLOT drop ;


\ libpq builds a notice in a PQExpBuffer, which never grows past INT_MAX bytes,
\ so its NUL lies below this.
$7FFFFFFF constant NOTICE-MAX


: NOTICE-LEN ( ^u8 -- n ) {: p :}
   0 begin
      dup NOTICE-MAX < if p over + c@ 0<> else false then
   while 1 + repeat ;


: NOTICE-DROPPED? ( str -- bool ) {: s:str :}
   s s" NOTICE:" STR:STARTS-WITH?
   s s" INFO:" STR:STARTS-WITH? or
   s s" DEBUG:" STR:STARTS-WITH? or
   s s" LOG:" STR:STARTS-WITH? or ;


\ Empties the record, unless held. Every word that starts an exchange but CLOSE
\ runs it before it can throw; COMMIT first checks its handle and transaction.
: OP-START ( -- )
   0 REJECTED-STATE !
   REJECTED-HOLD @ 0<> if exit then
   REJECTED-TEXT @ NULL-PTR = if exit then
   REJECTED-TEXT @ 0 VEC:RESIZE ;

: OP-SLOT ( connection -- n )   OP-START CONN-SLOT ;


: REJECTED-DISPOSE ( -- )
   REJECTED-TEXT @ VEC:DELETE  NULL-PTR REJECTED-TEXT ! ;

: REJECTED-REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: REJECTED-DISPOSE ;] TASK:SELF TASK:AT-EXIT ;

\ The main task has no exit chain: its vector lasts the process, held in user
\ cells no build carries. Elsewhere a rejected registration releases the vector,
\ so a live vector always has its release armed.
: REJECTED-OPEN ( -- )
   REJECTED-TEXT @ NULL-PTR <> if exit then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW REJECTED-TEXT !
   [: REJECTED-REGISTER ;] catch {: code:n :}
   code 0<> if REJECTED-TEXT @ VEC:DELETE  NULL-PTR REJECTED-TEXT !  code throw then ;

\ Appends a line to the record.
: REJECTED+ ( str -- ) {: s:str :}
   REJECTED-HOLD @ 0<> if exit then
   s STR:LEN 0= if exit then
   REJECTED-OPEN
   REJECTED-TEXT @ {: v:^ :}
   v  v VEC:COUNT s STR:LEN + 1+  VEC:RESERVE
   v VEC:COUNT 0<> if STR:LF v VEC:PUSH c! then
   s v VEC:APPEND ;


: ENDING? ( str -- bool ) {: s:str :}
   s s" FATAL:" STR:STARTS-WITH?
   s s" PANIC:" STR:STARTS-WITH? or ;

: NOTICE-LEVEL ( str -- LOG:level ) {: s:str :}
   s ENDING? if LOG:DEBUG exit then
   s s" WARNING:" STR:STARTS-WITH? if LOG:WARN exit then
   LOG:ERROR ;

\ libpq's PQnoticeProcessor: arg is the slot's exchange cell, and the message
\ is libpq's for the call, which comes only inside a call a task makes.
: NOTICE-LOG ( ^u8 ^u8 -- )
   {: cell msg :}
   msg NULL-ADDR? if exit then
   msg dup NOTICE-LEN >str -TRAILING-LF {: m:str :}
   m NOTICE-DROPPED? if exit then
   m NOTICE-LEVEL s" pg" LOG:LINE  m LOG:TEXT+  LOG:;LINE
   m ENDING? 0= if exit then
   cell CELL-VIEW @ EXCHANGE-TAG> IN-FLIGHT? 0= if m REJECTED+ then ;

CALLBACK: NOTICE ( ^u8 ^u8 -- ) ;CALLBACK
' NOTICE-LOG NOTICE-BODY !


\ PQresultErrorMessage ends with a newline, is empty for an empty query, and
\ holds the connection's message for a result libpq made without the server.
: ERROR-MESSAGE$ ( ^u8 -- str )
   LIB-RESULT-ERROR-MESSAGE FIELD$ -TRAILING-LF ;


\ The primary message leaves out DETAIL, HINT and CONTEXT, which may hold a
\ key's values. A result libpq made without the server has no fields.
: REPORT$ ( ^u8 -- str ) {: res :}
   res PG-DIAG-MESSAGE-PRIMARY LIB-RESULT-ERROR-FIELD {: p :}
   p NULL-ADDR? if res ERROR-MESSAGE$ exit then
   p CSTR$ ;


: COPY-REJECTION-Z ( -- str )   S\" COPY is not supported\z" ;
: COPY-REJECTION$ ( -- str )   COPY-REJECTION-Z {: z:str :} z STR:DATA z STR:LEN 1- >str ;


\ A COPY_OUT result, kept for a COPY TO STDOUT (KEEP-RESULT), has no server
\ report: its spans are feature_not_supported's SQLSTATE and COPY-REJECTION$.
: FAILED-SPANS ( ^u8 -- str str ) {: res :}
   res LIB-RESULT-STATUS PGRES-COPY-OUT = if s" 0A000" COPY-REJECTION$ exit then
   res PG-DIAG-SQLSTATE LIB-RESULT-ERROR-FIELD FIELD$
   res REPORT$ ;


\ The record's vector, opened and emptied for the text a failure keeps.
: REJECTED-NEW ( -- ^VEC:vector<u8> )
   REJECTED-OPEN
   REJECTED-TEXT @ 0 VEC:RESIZE
   REJECTED-TEXT @ ;


\ A failure's SQLSTATE, empty when libpq made the failure, and message. Room
\ for the whole text is reserved first: a throw leaves the record empty.
: KEEP-FAILED ( str str -- ) {: ss:str ms:str :}
   REJECTED-HOLD @ 0<> if exit then
   REJECTED-NEW {: v:^ :}
   v ss STR:LEN ms STR:LEN + 2 + VEC:RESERVE
   ss STR:LEN 0<> if
      ss v VEC:APPEND
      s" : " v VEC:APPEND
   then
   ms v VEC:APPEND ;


: MESSAGE$ ( n -- str )
   CONN-PG@ LIB-ERROR-MESSAGE FIELD$ ;


\ A verbose report puts a server's SQLSTATE between its severity's ":  " and
\ ": "; the last one in a text is its last attempt's.
: STATE-BYTE? ( u8 -- bool ) {: c:u8 :}
   c $30 >= c $39 <= and  c $41 >= c $5A <= and  or ;

: STATE-AT ( str n -- n ) {: s:str at:n :}
   at 10 + s STR:LEN > if 0 exit then
   s STR:DATA at + {: p :}
   p c@ $3A <> p 1 + c@ $20 <> or p 2 + c@ $20 <> or if 0 exit then
   p 8 + c@ $3A <> p 9 + c@ $20 <> or if 0 exit then
   0  5 0 ?do
      p 3 + i + c@ dup STATE-BYTE? 0= if 2drop 0 unloop exit then
      i 8 * lshift or
   loop ;

: SQLSTATE-IN ( str -- n ) {: s:str :}
   0  s STR:LEN 0 ?do
      s i STATE-AT dup 0<> if nip else drop then
   loop ;


\ PQerrorMessage points into the PGconn FINISH-SLOT finishes, so the text is
\ copied first; a copy that throws still closes the slot.
: KEEP-REJECTION ( n -- n )
   {: slot:n :}
   slot MESSAGE$ -TRAILING-LF REJECTED-NEW VEC:APPEND
   slot ;

: CONNECT-REJECTED ( n -- progress ) {: slot:n :}
   slot ['] KEEP-REJECTION catch nip {: code:n :}
   slot CLOSE-SLOT drop
   code 0<> if code throw then
   REJECTED-TEXT @ VEC:BYTES SQLSTATE-IN REJECTED-STATE !
   REJECTED-TEXT @ VEC:BYTES PG-PROGRESS:REJECTED ;


: KEEP-LOSS ( n -- n )
   REJECTED-HOLD @ 0<> if exit then
   KEEP-REJECTION ;


\ A transport failure libpq reported.
: CONN-LOST ( n -- )
   {: slot:n :}
   slot ['] KEEP-LOSS catch nip {: code:n :}
   slot ABANDON-SLOT
   code 0<> if code throw then
   E-LOST throw ;


\ PQerrorMessage past its first u bytes, all of it when libpq has replaced it.
: MESSAGE-PAST$ ( n n -- str ) {: slot:n u:n :}
   slot MESSAGE$ {: m:str :}
   m STR:LEN u < if 0 else u then {: from:n :}
   m STR:DATA from +  m STR:LEN from -  >str ;


: RECORDED? ( -- bool )
   REJECTED-TEXT @ NULL-PTR = if false exit then
   REJECTED-TEXT @ VEC:COUNT 0<> ;


\ True when a read with nothing in flight ends the connection, which it closes.
\ The record is empty on entry: its caller ran OP-START, and text in it after
\ PQisBusy is the FATAL or PANIC NOTICE-LOG kept.
\ libpq appends to its message until the next send; PQisBusy parses either.
: IDLE-LOST? ( n -- bool ) {: slot:n :}
   slot MESSAGE$ STR:LEN {: u:n :}
   slot CONN-PG@ LIB-CONSUME-INPUT 0<>
   slot CONN-PG@ LIB-STATUS CONNECTION-BAD <> and
   slot CONN-PG@ LIB-IS-BUSY drop
   RECORDED? 0= and if false exit then
   [: slot u MESSAGE-PAST$ -TRAILING-LF REJECTED+ ;]
   [: slot ABANDON-SLOT ;] finally
   true ;


: WAITING ( n n -- progress ) {: slot:n events:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot CONN-LOST then
   socket >FD events PG-PROGRESS:WAITING ;


\ PQcancelCreate answers NULL when it cannot allocate, which fails the connect;
\ an object it cannot complete (no cancel key, no memory) is logged, not kept.
: CANCEL-MAKE ( n -- ) {: slot:n :}
   slot CONN-PG@ LIB-CANCEL-CREATE {: cancel :}
   cancel NULL-ADDR? if slot FINISH-SLOT E-CONNECT throw then
   cancel LIB-CANCEL-STATUS CONNECTION-BAD = if
      cancel LOG:WARN CANCEL-FAILED
      cancel LIB-CANCEL-FINISH
      exit
   then
   cancel FFI:>CELL slot CANCEL-CELL atomic! ;


: POLL-CONNECT ( n -- progress ) {: slot:n :}
   \ libpq requires writable readiness before the first PQconnectPoll too.
   slot construct exchange starting EXCHANGE? if
      slot CONN-PG@ LIB-STATUS CONNECTION-BAD = if
         slot CONNECT-REJECTED exit
      then
      construct exchange-event poll slot MOVE-EXCHANGE
      slot AIO:WRITABLE WAITING exit
   then
   slot CONN-PG@ LIB-CONNECT-POLL {: status:n :}
   status PGRES-POLLING-READING = if slot AIO:READABLE WAITING exit then
   status PGRES-POLLING-WRITING = if slot AIO:WRITABLE WAITING exit then
   status PGRES-POLLING-OK = if
      slot CONN-PG@ ERRORS-DEFAULT LIB-SET-ERROR-VERBOSITY drop
      slot CANCEL-MAKE
      construct exchange-event connected slot MOVE-EXCHANGE
      slot CONN-HANDLE PG-PROGRESS:CONNECTED exit
   then
   slot CONNECT-REJECTED ;


\ Each send arms before libpq's send, so a CANCEL from another task finds the
\ statement while it is sent. The count rises before the move to `pending`, so
\ a task reading the exchange then the count reads this statement's count or
\ later.
: ARM-QUERY ( n n -- ) {: slot:n res:n :}
   slot res RES-CONN!
   slot CONN-ARMED atomic@ 1+ slot CONN-ARMED atomic!
   res slot PENDING!
   construct exchange-event send slot MOVE-EXCHANGE
   NULL-ARG slot DRAIN-LAST! ;


: QUERY-DONE ( n -- progress ) {: slot:n :}
   slot PENDING@ {: res:n :}
   slot DRAIN-LAST@ {: pg :}
   pg NULL-ADDR? if slot CONN-LOST then
   NULL-ARG slot DRAIN-LAST!
   construct exchange-event done slot MOVE-EXCHANGE
   pg slot res FILL-RES-SLOT N>RESULT PG-PROGRESS:COMPLETED ;


\ A COPY_OUT result stays the query's last unless an error result follows it,
\ so FAILED-SPANS' 0A000 and COPY-REJECTION$ mean the server ran the whole query.
: KEEP-RESULT ( ^u8 n -- ) {: pg slot:n :}
   slot DRAIN-LAST@ {: previous :}
   previous NULL-ADDR? 0= if
      previous LIB-RESULT-STATUS PGRES-COPY-OUT =
      pg LIB-RESULT-STATUS PGRES-FATAL-ERROR <> and if pg LIB-CLEAR exit then
      previous LIB-CLEAR
   then
   pg slot DRAIN-LAST! ;


\ PQputCopyEnd answers 1 sent or queued, -1 a hard error, 0 a full buffer that
\ leaves libpq in COPY_IN to be ended again; the next poll flushes either way.
: END-COPY-IN ( ^u8 n -- n ) {: pg slot:n :}
   pg LIB-CLEAR
   slot CONN-PG@ COPY-REJECTION-Z STR:DATA LIB-PUT-COPY-END 0 < if slot CONN-LOST then
   AIO:READABLE AIO:WRITABLE or ;


\ PQgetCopyData without blocking: a row's length, 0 when no whole row has
\ arrived, -1 at the copy's end, -2 on a failure.
: NEXT-COPY-ROW ( n -- n ) {: slot:n :}
   slot CONN-PG@ slot COPY-ROW-CELL BYTE-VIEW 1 LIB-GET-COPY-DATA ;

: FREE-COPY-ROW ( n -- ) COPY-ROW-CELL @ LIB-FREEMEM ;


\ Reads and frees the copy's rows: true at its end, false when the next row
\ has not arrived.
: SKIP-COPY-ROWS ( n -- bool ) {: slot:n :}
   begin slot NEXT-COPY-ROW dup 0 > while
      drop slot FREE-COPY-ROW
   repeat
   {: got:n :}
   got 0= if false exit then
   got -1 <> if slot CONN-LOST then
   true ;


: SKIP-COPY-OUT ( ^u8 n -- n ) {: pg slot:n :}
   pg slot KEEP-RESULT
   slot SKIP-COPY-ROWS if 0 exit then
   AIO:READABLE ;


\ Events to wait for, or 0 to drain on. PQgetResult answers a new COPY result
\ per call and never NULL until the copy ends, so a COPY status ends the copy.
: DRAIN-STEP ( ^u8 n -- n ) {: pg slot:n :}
   pg LIB-RESULT-STATUS {: status:n :}
   status PGRES-COPY-IN = status PGRES-COPY-BOTH = or if pg slot END-COPY-IN exit then
   status PGRES-COPY-OUT = if pg slot SKIP-COPY-OUT exit then
   pg slot KEEP-RESULT
   0 ;


\ The events to wait for before PQgetResult, 0 once it cannot block.
: RESULT-EVENTS ( n [ n -- ] -- n ) {: slot:n lost :}
   slot CONN-PG@ LIB-FLUSH {: flushing:n :}
   flushing 0 < if slot lost execute then
   flushing 0<> if AIO:READABLE AIO:WRITABLE or exit then
   slot CONN-PG@ LIB-IS-BUSY 0<> if AIO:READABLE exit then
   0 ;


\ Drains only while PQisBusy promises PQgetResult cannot block; the result
\ DRAIN-STEP keeps survives across progress calls until QUERY-DONE takes it.
: POLL-QUERY ( n -- progress ) {: slot:n :}
   slot CONN-PG@ LIB-CONSUME-INPUT 0= if
      slot CONN-LOST
   then
   slot ['] CONN-LOST RESULT-EVENTS {: before:n :}
   before 0<> if slot before WAITING exit then
   begin
      slot CONN-PG@ LIB-GET-RESULT {: pg :}
      pg NULL-ADDR? if slot QUERY-DONE exit then
      pg slot DRAIN-STEP {: events:n :}
      events 0<> if slot events WAITING exit then
      \ No flush here: PQflush answers -1 once libpq has dropped the connection.
      slot CONN-PG@ LIB-IS-BUSY 0<> if slot AIO:READABLE WAITING exit then
   again ;


: POLL-SLOT ( n -- progress ) {: slot:n :}
   slot EXCHANGE@ CONNECTING? if slot POLL-CONNECT exit then
   slot EXCHANGE@ IN-FLIGHT? 0= if E-STATEMENT throw then
   slot POLL-QUERY ;


: BOUND>N ( ms -- n )
   MS>N {: v:n :}
   v 0 < v WAIT-MAX > or if E-BOUND throw then
   v ;


\ The deadline a bound of that many ms sets from now; 0 sets none.
: DEADLINE-AFTER ( n -- n )
   {: bound:n :}
   bound 0= if NO-DEADLINE exit then
   mono-ns bound TIME:NS-PER-MS * + ;


\ An operation's deadline on the monotonic clock, fixed when it starts so one
\ bound covers every wait the operation makes.
: OP-DEADLINE ( n -- n )
   BOUND@ DEADLINE-AFTER ;


\ The milliseconds left before a deadline, rounded up so a poll cannot end
\ before it; 0 once it has passed.
: LEFT-MS ( n -- n )
   {: deadline:n :}
   deadline mono-ns - {: left:n :}
   left 0 <= if 0 exit then
   left TIME:NS-PER-MS 1- + TIME:NS-PER-MS / ;


: REMAINING ( n -- ms )
   {: deadline:n :}
   deadline NO-DEADLINE = if -1 >MS exit then
   deadline LEFT-MS {: left:n :}
   left 0= if E-DEADLINE throw then
   left >MS ;


\ Only the convenience words wait. A dispatcher consumes progress directly.
: WAIT-EVENT ( fd n n -- fd n n )
   {: socket:fd events:n deadline:n :}
   socket events deadline REMAINING AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop deadline REMAINING drop ENDOF
      timed-out OF deadline NO-DEADLINE = if E-EXEC else E-DEADLINE then throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH
   socket events deadline ;


\ Leaves a live connection mid-session for its owner, marked for a reset.
: LEAVE-OPEN ( n -- ) 1 swap DIRTY! ;


\ A failed wait leaves the protocol mid-exchange. A connection still connecting
\ closes; any other is left open (LEAVE-OPEN). One libpq reports bad has no
\ socket, so WAITING closed it before any wait began.
: WAIT-FAILED ( n -- ) {: slot:n :}
   slot EXCHANGE@ CONNECTING? if slot ABANDON-SLOT exit then
   slot LEAVE-OPEN ;


: WAIT-OR-ABANDON ( fd n n n -- )
   {: socket:fd events:n slot:n deadline:n :}
   socket events deadline [: WAIT-EVENT ;] catch {: code:n :}
   2drop drop   \ WAIT-EVENT's cells, stale after a caught throw
   code 0<> if slot WAIT-FAILED OP-START code throw then ;


: WAIT-PROGRESS ( n n -- progress )
   {: slot:n deadline:n :}
   begin
      slot POLL-SLOT MATCH progress
         waiting OF
            slot deadline WAIT-OR-ABANDON
         ENDOF
         connected OF PG-PROGRESS:CONNECTED exit ENDOF
         completed OF PG-PROGRESS:COMPLETED exit ENDOF
         rejected OF PG-PROGRESS:REJECTED exit ENDOF
      ;MATCH
   again ;


: WAIT-QUERY ( n n -- n )
   WAIT-PROGRESS MATCH progress
      completed OF RESULT>N ENDOF
      connected OF drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
      waiting OF 2drop E-EXEC throw ENDOF
   ;MATCH ;


\ libpq NUL-ends a notification's channel and payload.
: NOTIFY-TEXT ( ^u8 n -- str ) {: note idx:n :}
   note idx ptr-field @ CSTR$ ;


: HAND-NOTIFY ( ^u8 [ str str -- ] -- )
   {: note act :}
   [: note NOTIFY-RELNAME NOTIFY-TEXT
      note NOTIFY-EXTRA NOTIFY-TEXT act execute ;]
   [: note LIB-FREEMEM ;] finally ;


\ libpq hands each parsed notification over to its caller, who frees it.
: FREE-NOTIFIES ( n -- ) {: slot:n :}
   begin slot CONN-PG@ LIB-NOTIFIES dup NULL-ADDR? 0= while
      LIB-FREEMEM
   repeat
   drop ;


\ The cleanup frees what a throw from act left queued; after a whole pass
\ libpq holds none, so it frees nothing.
: DRAIN-NOTIFIES ( n [ str str -- ] -- bool )
   {: slot:n act :}
   [: false
      begin slot CONN-PG@ LIB-NOTIFIES dup NULL-ADDR? 0= while
         act HAND-NOTIFY drop true
      repeat
      drop ;]
   [: slot FREE-NOTIFIES ;] finally ;


: TAKE-NOTIFIES ( n [ str str -- ] -- bool )
   {: slot:n act :}
   slot IDLE-LOST? if E-LOST throw then
   slot act DRAIN-NOTIFIES ;


\ No protocol state is in flight, so a failed wait leaves the connection open.
: READABLE-WITHIN ( n n -- bool ) {: slot:n limit:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot IDLE-LOST? drop E-LOST throw then
   socket >FD AIO:READABLE limit >MS AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop true ENDOF
      timed-out OF false ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;


\ Readable bytes need not hold a notification (a notice, a parameter status, a
\ partial message), so the wait goes on until one arrives or the deadline.
: NOTIFY-WAIT ( n n [ str str -- ] -- bool )
   {: slot:n deadline:n act :}
   begin deadline LEFT-MS WAIT-MAX min dup 0 > while
      slot swap READABLE-WITHIN if
         slot act TAKE-NOTIFIES if true exit then
      then
   repeat
   drop false ;


\ The result slot is claimed BEFORE libpq runs, so a full registry rejects
\ without ever leaving a PGresult nobody can clear.
: CLAIM-STATEMENT ( n -- n n n n n )
   {: slot:n :}
   slot PARAM-ARRAY CLAIM-RES-SLOT ;


\ A send libpq rejected is a transport failure: the connection goes with it.
: SEND-FAILED ( n n -- ) {: slot:n res:n :}
   construct exchange-event unsent slot MOVE-EXCHANGE
   res RETIRE-RES-SLOT
   slot CONN-LOST ;


: EXEC-START ( n str -- )
   {: slot:n s:str :}
   slot IDLE-CHECK
   s slot ARENA-CSTR {: sql-off:n :}
   slot CLAIM-STATEMENT {: arr-off:n lens-off:n fmts-off:n types-off:n res:n :}
   slot ARENA-BASE {: base :}
   slot res ARM-QUERY
   slot CONN-PG@ base sql-off + slot PARAM-N@ slot types-off ARENA-ARG
   base arr-off +
   slot lens-off ARENA-ARG slot fmts-off ARENA-ARG
   slot FORMAT@ LIB-SEND-QUERY-PARAMS {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   slot RESET-STAGED ;


: PREPARED-START ( n str -- )
   {: slot:n s:str :}
   slot IDLE-CHECK
   s STR:LEN 0 <= if E-STATEMENT throw then
   s slot ARENA-CSTR {: name-off:n :}
   slot CLAIM-STATEMENT nip {: arr-off:n lens-off:n fmts-off:n res:n :}
   slot ARENA-BASE {: base :}
   slot res ARM-QUERY
   slot CONN-PG@ base name-off + slot PARAM-N@ base arr-off +
   slot lens-off ARENA-ARG slot fmts-off ARENA-ARG
   slot FORMAT@ LIB-SEND-QUERY-PREPARED {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   slot RESET-STAGED ;


\ The empty name is the unnamed statement, which only DESCRIBE sends.
: PREPARE-SEND ( n str str -- )
   {: slot:n ns:str ss:str :}
   slot IDLE-CHECK
   ns slot ARENA-CSTR {: name-off:n :}
   ss slot ARENA-CSTR {: sql-off:n :}
   CLAIM-RES-SLOT {: res:n :}
   slot ARENA-BASE {: base :}
   slot res ARM-QUERY
   slot CONN-PG@ base name-off + base sql-off + 0 NULL-ARG LIB-SEND-PREPARE {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   slot RESET-STAGED ;


: PREPARE-START ( n str str -- )
   {: slot:n ns:str ss:str :}
   ns STR:LEN 0 <= if E-STATEMENT throw then
   slot ns ss PREPARE-SEND ;


: DESCRIBE-START ( n -- )
   {: slot:n :}
   slot IDLE-CHECK
   s" " slot ARENA-CSTR {: name-off:n :}
   CLAIM-RES-SLOT {: res:n :}
   slot res ARM-QUERY
   slot CONN-PG@ slot ARENA-BASE name-off + LIB-SEND-DESCRIBE-PREPARED {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   slot RESET-STAGED ;


: SCRIPT-START ( n str -- ) {: slot:n s:str :}
   slot IDLE-CHECK
   slot RESET-STAGED
   s slot ARENA-CSTR {: off:n :}
   CLAIM-RES-SLOT {: res:n :}
   slot res ARM-QUERY
   slot CONN-PG@ slot ARENA-BASE off + LIB-SEND-QUERY {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   slot RESET-STAGED ;


: RESULT-STATUS ( n -- n ) {: slot:n :}
   slot RES-PG@ LIB-RESULT-STATUS ;


: CLEAR-SLOT ( n -- ) {: slot:n :}
   slot RES-PG@ LIB-CLEAR
   slot RETIRE-RES-SLOT ;


\ BEGIN, COMMIT and ROLLBACK run from a per-connection buffer, never the arena,
\ so parameters staged before WITH-TRANSACTION survive into its body.
: VERB-TEXT! ( n str -- ^u8 )
   {: slot:n s:str :}
   s STR:LEN VERB-CAP 1 - > if E-CAPACITY throw then
   s slot VERB-BUF VERB-CAP SPAN:MAKE FFI:CSTR ;


: SEND-VERB ( n str -- n )
   {: slot:n s:str :}
   OP-START
   slot OP-DEADLINE {: deadline:n :}
   slot IDLE-CHECK
   slot s VERB-TEXT! {: sql :}
   CLAIM-RES-SLOT {: res:n :}
   slot res ARM-QUERY
   slot CONN-PG@ sql 0 NULL-ARG NULL-ARG NULL-ARG NULL-ARG TEXT-RESULT
   LIB-SEND-QUERY-PARAMS {: sent:n :}
   sent 0= if slot res SEND-FAILED then
   deadline ;


\ A transaction verb must succeed or the caller's framing is a lie, so a server
\ rejection is E-EXEC rather than an outcome the caller could ignore.
: WAIT-VERB ( n n -- )
   {: slot:n deadline:n :}
   slot deadline WAIT-QUERY RESULT-SLOT {: res:n :}
   res RESULT-STATUS {: status:n :}
   status PGRES-COMMAND-OK <> if
      [: res RES-PG@ FAILED-SPANS KEEP-FAILED ;]
      [: res CLEAR-SLOT ;] finally
      E-EXEC throw
   then
   res CLEAR-SLOT ;


: VERB ( n str -- ) {: slot:n s:str :}
   slot s SEND-VERB {: deadline:n :}
   slot deadline WAIT-VERB ;


: BEGIN-TX ( n -- ) {: slot:n :}
   slot s" BEGIN" VERB
   1 slot CONN-TX! ;


\ PostgreSQL answers COMMIT of no or a failed transaction with no error; E-EXEC
\ here leaves the record.
: COMMIT-TX ( n -- ) {: slot:n :}
   slot CONN-PG@ LIB-TRANSACTION-STATUS {: status:n :}
   status TRANS-IDLE = status TRANS-INERROR = or if E-EXEC throw then
   slot s" COMMIT" SEND-VERB {: deadline:n :}
   slot deadline WAIT-VERB ;


: ROLLBACK-TX ( n -- ) {: slot:n :}
   0 slot CONN-TX!
   slot s" ROLLBACK" VERB ;


\ The slot is RESULT-SLOT's answer, so its fields are read unchecked.
: CELL-AT ( n row col -- n n n ) {: slot:n r:row c:col :}
   r ROW>N {: ri:n :}
   c COL>N {: ci:n :}
   ri 0 < if E-COLUMN throw then
   ci 0 < if E-COLUMN throw then
   ri slot RES-ROWS @ >= if E-COLUMN throw then
   ci slot RES-COLS @ >= if E-COLUMN throw then
   slot ri ci ;


\ The cell CELL-AT answered, its slot read without checking it again.
: VALUE$ ( n n n -- str ) {: slot:n ri:n ci:n :}
   slot RES-PG @ {: res :}
   res ri ci LIB-GETVALUE
   res ri ci LIB-GETLENGTH >str ;


\ The cell CELL-AT answered, its slot read without checking it again.
: CELL-NULL? ( n n n -- bool ) {: slot:n ri:n ci:n :}
   slot RES-PG @ ri ci LIB-GETISNULL 0 <> ;


\ The slot is RESULT-SLOT's answer, so its fields are read unchecked.
: BINARY-COLUMN? ( n n -- bool ) {: slot:n ci:n :}
   slot RES-PG @ ci LIB-FFORMAT BINARY-FORMAT = ;


\ The slot is RESULT-SLOT's answer, so its fields are read unchecked.
: COLUMN-AT ( n col -- ^u8 n )
   {: slot:n c:col :}
   slot RES-PG @ {: res :}
   c COL>N {: ci:n :}
   ci 0 < if E-COLUMN throw then
   ci slot RES-COLS @ >= if E-COLUMN throw then
   res ci ;


: CMD-COUNT ( n -- n ) {: slot:n :}
   slot RES-PG@ LIB-CMD-TUPLES CSTR$ {: t:str :}
   t STR:LEN 0= if 0 exit then
   t STR:>NUMBER? MATCH option
      none OF E-TYPE throw ENDOF
      some OF ENDOF
   ;MATCH ;


: CLASSIFY ( n -- outcome ) {: res:n :}
   res RESULT-STATUS {: status:n :}
   status PGRES-COMMAND-OK = if PG-OUTCOME:OK exit then
   status PGRES-EMPTY-QUERY = if PG-OUTCOME:OK exit then
   status PGRES-TUPLES-OK = if PG-OUTCOME:ROWS exit then
   res RES-PG@ FAILED-SPANS PG-OUTCOME:FAILED ;


: SCOPE-ENTER ( n -- n ) {: raw:n :}
   raw HANDLE-SLOT {: slot:n :}
   SCOPE-HEAD @ slot RES-OUTER!
   1 slot RES-SCOPED!
   raw SCOPE-HEAD !
   raw ;


\ PQclear of the NULL a close under the body left is a no-op.
: SCOPE-LEAVE ( -- )
   SCOPE-HEAD @ {: raw:n :}
   raw 0= if exit then
   raw HANDLE-SLOT {: slot:n :}
   slot RES-OUTER@ SCOPE-HEAD !
   slot RES-PG@ LIB-CLEAR
   slot RETIRE-RES-SLOT ;


: RUN-SCOPED ( R PG:result [ R PG:result -- S PG:result ] -- S )
   execute RESULT>N SCOPE-HEAD @ <> if E-HANDLE throw then ;


: RESULT-SCOPE ( R n [ R PG:result -- S PG:result ] -- S ) {: raw:n body :}
   raw SCOPE-ENTER N>RESULT body [: RUN-SCOPED ;] [: SCOPE-LEAVE ;] finally ;


: PEEK ( PG:result -- PG:result n )
   RESULT>N dup RESULT-SLOT swap N>RESULT swap ;


\ libpq's parse message can quote the conninfo's values, a password
\ among them, so a null message pointer asks it to build none.
: PARSE-CONNINFO ( ^u8 -- ^u8 )
   NULL-ARG LIB-CONNINFO-PARSE {: opts :}
   opts NULL-ADDR? if E-CONNECT throw then
   opts ;


\ The new arena starts at offset zero, so the staging helper can preserve its
\ catch input row.
: STAGE-CONNINFO ( str n -- str n ) {: s:str slot:n :}
   s slot ARENA-CSTR drop
   slot ARENA-BASE PARSE-CONNINFO LIB-CONNINFO-FREE
   s slot ;


\ A keyword and its decimal value, staged as C strings; their offsets.
: STAGE-SETTING ( str n n -- n n )
   {: key:str value:n slot:n :}
   key slot ARENA-CSTR value slot ARENA-INT ;


\ The idx'th keyword and value of the login arrays at off, from offsets.
: LOGIN-PAIR! ( n n n n n -- )
   {: slot:n off:n idx:n key:n val:n :}
   slot ARENA-BASE {: base :}
   base key + base off + idx ptr-field !
   base val + base off + LOGIN-N cells + idx ptr-field ! ;


: LOGIN-END! ( n n -- )
   {: slot:n off:n :}
   slot ARENA-BASE off + {: keys :}
   NULL-ARG keys LOGIN-N 1 - ptr-field !
   NULL-ARG keys LOGIN-N cells + LOGIN-N 1 - ptr-field ! ;


\ The login arrays' cell-aligned offset, the arena grown to end with them.
: LOGIN-RESERVE ( n -- n )
   {: slot:n :}
   LOGIN-N 2 * cells slot ARENA-ALIGNED ;


\ PQconnectStartParams's keyword and value arrays end the arena, written after
\ its last growth, as PARAM-ARRAY's are; the conninfo stays at offset zero.
\ The liveness settings come before dbname, so a conninfo that states one
\ overrides it; the password comes after, so it overrides the conninfo's.
: STAGE-LOGIN ( str n -- str n ) {: s:str slot:n :}
   s" keepalives_idle" IDLE-S slot STAGE-SETTING {: k0:n v0:n :}
   s" keepalives_interval" PROBE-S slot STAGE-SETTING
   {: k1:n v1:n :}
   s" keepalives_count" PROBES slot STAGE-SETTING {: k2:n v2:n :}
   s" tcp_user_timeout" USER-TIMEOUT-MS slot STAGE-SETTING
   {: k3:n v3:n :}
   s" dbname" slot ARENA-CSTR {: db:n :}
   s" password" slot ARENA-CSTR {: key:n :}
   s slot ARENA-CSTR {: pw:n :}
   slot LOGIN-RESERVE {: off:n :}
   slot off 0 k0 v0 LOGIN-PAIR!
   slot off 1 k1 v1 LOGIN-PAIR!
   slot off 2 k2 v2 LOGIN-PAIR!
   slot off 3 k3 v3 LOGIN-PAIR!
   slot off 4 db 0 LOGIN-PAIR!
   slot off 5 key pw LOGIN-PAIR!
   slot off LOGIN-END!
   s slot ;


: LOGIN-ARRAYS ( n -- ^u8 ^u8 ) {: slot:n :}
   slot ARENA-BASE slot ARENA-U@ + {: end :}
   end LOGIN-N 2 * cells - end LOGIN-N cells - ;


: STAGE ( str n [ str n -- str n ] -- )
   {: s:str slot:n step :}
   s slot step catch {: code:n :}
   drop drop
   code 0<> if slot RETIRE-CONN-SLOT code throw then ;


: OPTION-FIELD ( ^u8 n n -- ^u8 ) {: opts idx:n cell:n :}
   opts idx OPTION-CELLS * cell + ptr-field @ ;


\ libpq ends the option array with a null keyword.
: OPTION-COUNT ( ^u8 -- n ) {: opts :}
   0 begin
      opts over OPTION-KEYWORD OPTION-FIELD NULL-ADDR? 0=
   while 1+ repeat ;


\ An option libpq gave no value is skipped.
: OPTION-PAIR ( R ^u8 n [ R str str -- R ] -- R )
   {: opts idx:n act :}
   opts idx OPTION-VAL OPTION-FIELD {: val :}
   val NULL-ADDR? if exit then
   opts idx OPTION-KEYWORD OPTION-FIELD CSTR$
   val CSTR$ act execute ;


: EACH-OPTION ( R ^u8 [ R str str -- R ] -- R ) {: opts act :}
   opts OPTION-COUNT 0 ?do opts i act OPTION-PAIR loop ;


: PARSE-EACH ( R ^u8 [ R str str -- R ] -- R ) {: cs act :}
   cs PARSE-CONNINFO {: opts :}
   [: opts act EACH-OPTION ;] [: opts LIB-CONNINFO-FREE ;] finally ;


public

\ act gets each keyword libpq's parse of s gives a value, in libpq's
\ order, with the value libpq keeps; both live only during the call.
\ A conninfo libpq cannot parse throws E-CONNECT and keeps no text.
: CONNINFO-EACH ( R str [ R str str -- R ] -- R ) {: s:str act :}
   s s STR:LEN FFI:CSTR-ROOM MEM:BYTES-ALLOC-LEN
   [: MEM:ALLOCATION>SPAN FFI:CSTR act PARSE-EACH ;] MEM:WITH-BYTES ;


\ CONFIGURE bounds nothing: the registry grows as connections and results open.
: CONFIGURE ( n n -- ) 2drop ;

\ CONNECT-START hands back an attempt owned by the calling task. An attempt
\ libpq rejects at once is rejected at the first POLL or AWAIT. A rejection's
\ text, like a result's report, has no final newline; it is PG:REJECTED$'s, so
\ it stays readable until the same task's next operation or failure.
\ A conninfo libpq cannot parse throws E-CONNECT and keeps no text.
\ The password never goes through that parse. An empty one is ignored,
\ leaving the conninfo's or libpq's default; any other overrides both.
\ Over TCP a dead link is found within about 30 s on Linux, an idle one within
\ about a minute elsewhere; liveness settings the conninfo itself states win.
: CONNECT-START ( str str -- connection )
   {: s:str ps:str :}
   OP-START
   NOTICE TASK:CALLER-CONTEXT FFI-CB:ENTRY {: proc:n :}
   CLAIM-CONN-SLOT {: slot:n :}
   slot OPEN-CONN-SLOT
   s slot [: STAGE-CONNINFO ;] STAGE
   ps slot [: STAGE-LOGIN ;] STAGE
   slot LOGIN-ARRAYS 1 LIB-CONNECT-START-PARAMS {: pg :}
   slot ARENA-RELEASE
   pg NULL-ADDR? if slot RETIRE-CONN-SLOT E-CONNECT throw then
   \ PQconnectStartParams reads nothing: no notice comes before the processor.
   pg proc slot CONN-EXCHANGE BYTE-VIEW LIB-SET-NOTICE-PROCESSOR drop
   pg slot CONN-PG!
   \ Verbose while connecting, so a rejection's text states its SQLSTATE.
   pg ERRORS-VERBOSE LIB-SET-ERROR-VERBOSITY drop
   pg LIB-STATUS CONNECTION-BAD <> if
      pg 1 LIB-SET-NONBLOCKING 0<> if
         slot ABANDON-SLOT
         E-CONNECT throw
      then
   then
   construct exchange-event open slot MOVE-EXCHANGE
   slot CONN-HANDLE ;


: POLL ( connection -- progress )
   CONN-SLOT POLL-SLOT ;


: AWAIT ( connection -- progress )
   CONN-SLOT NO-DEADLINE WAIT-PROGRESS ;


\ A task retaining a CONNECT-START handle may need to clean it up after AWAIT
\ or POLL retired it internally. Check the registry before reading a slot: a
\ slot past its capacity has no record.
: LIVE? ( connection -- bool ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw HANDLE-STRIDE < if false exit then
   raw HANDLE-SLOT {: slot:n :}
   slot CONN-CAP >= if false exit then
   slot CONN-LIVE@ 0= if false exit then
   slot CONN-GEN@ raw HANDLE-GEN <> if false exit then
   slot CONN-OWNER@ TASK:SELF-N <> if E-HANDLE throw then
   true ;


private

: AWAIT-ATTEMPT ( connection -- progress )
   AWAIT 0 CONNECT-HEAD ! ;


\ CONNECT-HEAD is still set when a halt or a throw ended the wait, and no caller
\ holds the attempt. A failed wait has already abandoned it, which LIVE? answers.
: FINISH-ATTEMPT ( -- )
   CONNECT-HEAD @ {: raw:n :}
   raw 0= if exit then
   0 CONNECT-HEAD !
   raw >CONNECTION {: handle:connection :}
   handle LIVE? if handle CONN-SLOT FINISH-SLOT then ;

public


\ A TASK:HALT of the waiting task ends the attempt at once, sending nothing, and
\ frees its slot; the join answers as for any halt.
: CONNECT ( str str -- connect-result )
   CONNECT-START dup CONNECTION>N CONNECT-HEAD !
   [: AWAIT-ATTEMPT ;] [: FINISH-ATTEMPT ;] finally MATCH progress
      connected OF PG-CONNECT--RESULT:CONNECTED ENDOF
      rejected OF PG-CONNECT--RESULT:REJECTED ENDOF
      waiting OF 2drop E-CONNECT throw ENDOF
      completed OF RESULT>N RESULT-SLOT CLEAR-SLOT E-CONNECT throw ENDOF
   ;MATCH ;


\ ID answers a connection's identity as a plain cell, so a cleanup that takes no
\ arguments can keep it in per-task memory. A closed connection's identity
\ resolves to a handle LIVE? answers false for and every verb rejects.
: ID ( connection -- n )   CONNECTION>N ;
: OF-ID ( n -- connection )   >CONNECTION ;


\ IDLE? is libpq's own view of the session, so it covers a transaction opened
\ by plain BEGIN text as well as WITH-TRANSACTION. It is false while a command
\ is in flight, inside a transaction block and after a failed statement there.
: IDLE? ( connection -- bool )
   CONN-SLOT CONN-PG@ LIB-TRANSACTION-STATUS TRANS-IDLE = ;


\ True when what has arrived ends the connection, which it then closes; it never
\ waits and leaves notifications it reads for NOTIFIED? or NOTIFIED.
: ENDED? ( connection -- bool )
   OP-SLOT {: slot:n :}
   slot IDLE-CHECK
   begin slot 0 READABLE-WITHIN while
      slot IDLE-LOST? if true exit then
   repeat
   false ;


\ CLOSE cancels pending SQL, clears owned results and retires the handle even
\ when dispatch failed. The cancel may block up to the connection's
\ connect_timeout (with none set, PG imposes no deadline) and cannot undo SQL
\ already completed; idle and connecting handles send none. An explicit close
\ reports a dispatch failure after cleanup; an internal close during AWAIT keeps
\ the original wait/transport exception.
: CLOSE ( connection -- ) {: handle:connection :}
   handle CONN-SLOT {: slot:n :}
   slot [: CANCEL-PENDING drop ;] [: slot FINISH-SLOT ;] finally ;


\ ABANDON closes without the cancel and without waiting on the network: the
\ pending statement, if any, runs on the server to its end or its
\ statement_timeout. For a cleanup under HALT or a failure that must not
\ wait on the server, whatever the connection's bound.
: ABANDON ( connection -- )
   CONN-SLOT FINISH-SLOT ;


private

\ What the cancel's next poll waits for, 0 once the server has closed it.
: CANCEL-NEXT ( ^u8 -- n ) {: cancel :}
   cancel LIB-CANCEL-POLL {: status:n :}
   status PGRES-POLLING-READING = if AIO:READABLE exit then
   status PGRES-POLLING-WRITING = if AIO:WRITABLE exit then
   status PGRES-POLLING-OK <> if
      cancel LOG:ERROR CANCEL-FAILED E-EXEC throw
   then
   0 ;


\ Waits on the cancel's socket, which may change between polls.
: CANCEL-WAIT ( ^u8 n n -- ) {: cancel events:n deadline:n :}
   cancel LIB-CANCEL-SOCKET {: socket:n :}
   socket 0 < if cancel LOG:ERROR CANCEL-FAILED E-EXEC throw then
   socket >FD events deadline WAIT-EVENT 2drop drop ;


\ Drives a started cancel to its end. libpq asks for writable readiness before
\ the first poll.
: CANCEL-DRIVE ( ^u8 n -- ) {: cancel deadline:n :}
   AIO:WRITABLE
   begin dup 0<> while
      cancel swap deadline CANCEL-WAIT
      cancel CANCEL-NEXT
   repeat drop ;


\ Starts the cancel and drives it to its end or the deadline.
: DISPATCH-BOUNDED ( ^u8 n -- ) {: cancel deadline:n :}
   cancel LIB-CANCEL-START 0= if
      cancel LOG:ERROR CANCEL-FAILED E-EXEC throw
   then
   cancel deadline CANCEL-DRIVE ;


\ CANCEL's hold on its statement. `ended`: that statement is no longer the one
\ pending, or for the owner's own CANCEL its result has arrived; `past-bound`:
\ E-DEADLINE. A dispatching step throws E-EXEC for a failed dispatch and
\ E-DEADLINE for a wait past the bound.
SUMTYPE hold
   VARIANT dispatching ;VARIANT
   VARIANT parked ;VARIANT
   VARIANT ended ;VARIANT
   VARIANT past-bound ;VARIANT
;SUMTYPE


\ The statement is still the one pending: the connection is the same one, a
\ statement is pending and none has been armed since the count n.
: SAME-PENDING? ( connection n n -- bool )
   {: handle:connection slot:n armed:n :}
   handle NAMED-SLOT slot <> if false exit then
   slot EXCHANGE@ IN-FLIGHT? 0= if false exit then
   slot CONN-ARMED atomic@ armed = ;


\ The owner's read ends another task's hold; the owner's own CANCEL, which
\ holds that read off, ends once the result has arrived and reads none of it.
: HELD-ENDED? ( connection n n bool -- bool )
   {: handle:connection slot:n armed:n own:bool :}
   handle slot armed SAME-PENDING? 0= if true exit then
   own if
      slot CONN-PG@ LIB-CONSUME-INPUT 0= if slot CONN-LOST then
      slot CONN-PG@ LIB-IS-BUSY 0= exit
   then
   false ;


\ PQcancelStart takes an object made or reset since its last dispatch.
: DISPATCH-STEP ( connection n n bool n n -- hold )
   {: handle:connection slot:n armed:n own:bool held:n deadline:n :}
   held N>CANCEL LIB-CANCEL-RESET
   held N>CANCEL deadline DISPATCH-BOUNDED
   handle slot armed own HELD-ENDED? if HOLD-ENDED exit then
   HOLD-PARKED ;


\ The next dispatch's time: CANCEL-REPEAT-MS from now, or the deadline first.
: NEXT-DISPATCH ( n -- n ) {: deadline:n :}
   mono-ns CANCEL-REPEAT-MS TIME:NS-PER-MS * + {: next:n :}
   deadline NO-DEADLINE = if next exit then
   next deadline min ;


\ A hint wakes the park early and it parks again; a halt ends the task here.
: PARK ( n -- ) {: at:n :}
   begin at TASK:WAIT-UNTIL while 0 TASK:HALT-UNWIND repeat ;


: PASSED? ( n -- bool ) {: deadline:n :}
   deadline NO-DEADLINE = if false exit then
   deadline LEFT-MS 0= ;


: PARK-STEP ( connection n n bool n -- hold )
   {: handle:connection slot:n armed:n own:bool deadline:n :}
   deadline NEXT-DISPATCH PARK
   handle slot armed own HELD-ENDED? if HOLD-ENDED exit then
   deadline PASSED? if HOLD-PAST-BOUND exit then
   HOLD-DISPATCHING ;


\ The slot may have been reopened since CANCEL named it, and an owner's result
\ already arrived may be a script's first, so only SAME-PENDING? decides.
: HOLD-STATEMENT ( connection n n bool n n -- )
   {: handle:connection slot:n armed:n own:bool held:n deadline:n :}
   handle slot armed SAME-PENDING? if HOLD-DISPATCHING else HOLD-ENDED then
   begin
      MATCH hold
         dispatching OF
            handle slot armed own held deadline DISPATCH-STEP
         ENDOF
         parked OF handle slot armed own deadline PARK-STEP ENDOF
         ended OF exit ENDOF
         past-bound OF E-DEADLINE throw ENDOF
      ;MATCH
   again ;

public


\ CANCEL asks the server to stop the statement pending, or being sent, on a
\ connection when it is called, from any task, the owner's or another: with
\ none pending, the connection connecting or closed, its cancel object not
\ made at connect (logged then), or another task's cancel of it under way, it
\ does nothing. Otherwise it holds until that statement ends, sending the
\ request again every CANCEL-REPEAT-MS while the statement is pending, and the
\ owner's statement fails with SQLSTATE 57014 unless it ends first; the
\ connection stays usable. A WITH-PIPELINE is one such statement from its
\ first send to its Sync's result: a request the server ignores between
\ statements is sent again, and the server skips every statement after the
\ one that fails. The owner's own CANCEL sends its first request, then
\ holds until the statement's first result has arrived, a script's first
\ statement's, which it leaves to the owner's next read; it closes a connection
\ lost meanwhile and throws E-LOST, as that read would. It keeps the cancel
\ object the owner made at connect for the whole hold and dispatches through
\ it, never through the owner's PGconn, giving it back on every exit, a halt's
\ unwind included.
\ It waits in the calling task through AIO and TASK:WAIT-UNTIL, never blocking
\ its thread: ms bounds the whole hold from when CANCEL starts, 0 sets no bound
\ and one outside 0..WAIT-MAX ms is E-BOUND. Past the bound it throws
\ E-DEADLINE. It cannot undo a statement the server already completed, and a
\ cancel that crosses the statement's end may stop the owner's next one. A
\ failed dispatch throws E-EXEC; either throw leaves the connection open, and a
\ request already sent may still stop its statement.
: CANCEL ( connection ms -- ) {: handle:connection bound:ms :}
   bound BOUND>N DEADLINE-AFTER {: deadline:n :}
   handle NAMED-SLOT {: slot:n :}
   slot NO-CONN = if exit then
   slot CANCEL-TAKE {: held:n :}
   held 0= if exit then
   slot CONN-ARMED atomic@ {: armed:n :}
   slot CONN-OWNER@ TASK:SELF-N = {: own:bool :}
   [: handle slot armed own held deadline HOLD-STATEMENT ;]
   [: held slot CANCEL-GIVE ;] finally ;


\ Empties the list (TEXT+, TYPED+, INT+, NULL+, BINARY+ and F64+ append $1, $2,
\ ...) and sets the result form to text; an unsent call taking them keeps both.
: PARAMS ( connection -- )
   CONN-SLOT dup IDLE-CHECK RESET-STAGED ;


\ BINARY-RESULT, staged after PARAMS as TEXT+ is, makes the connection's next
\ SEND, SEND-PREPARED, WITH-RESULT or WITH-PREPARED ask for its result in
\ binary form. PARAMS, every send that goes out and every word that drops a
\ staged list set the form back to text; a transaction's verbs leave it
\ staged. TEXT$ then gives each value's binary form: a bytea's bytes and a
\ text's bytes as they are, an integer's big-endian bytes. INT and
\ pg-rows.f's typed readers of it are E-TYPE.
: BINARY-RESULT ( connection -- )
   CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   BINARY-FORMAT slot FORMAT! ;


\ Stages the text as a parameter of pg_type OID n (25 text, 3802 jsonb): a
\ sent statement need not cast or use it; a prepared one keeps its types.
: TYPED+ ( connection str n -- )
   {: handle:connection s:str oid:n :}
   handle CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot PARAM-ROOM
   s slot ARENA-CSTR TEXT-LEN oid slot PARAM-OFF+ ;


: TEXT+ ( connection str -- )   NO-TYPE TYPED+ ;


: INT+ ( connection n -- ) {: handle:connection value:n :}
   handle CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot PARAM-ROOM
   value slot ARENA-INT TEXT-LEN NO-TYPE slot PARAM-OFF+ ;


: NULL+ ( connection -- ) {: handle:connection :}
   handle CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot PARAM-ROOM
   NO-OFFSET TEXT-LEN NO-TYPE slot PARAM-OFF+ ;


\ The bytes are the binary form of the type PostgreSQL infers from a cast or
\ the statement's context; u = 0 is an empty value, not NULL.
: BINARY+ ( connection str -- )
   {: handle:connection s:str :}
   handle CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot PARAM-ROOM
   s STR:LEN BINARY-MAX > if E-CAPACITY throw then
   s slot ARENA-BYTES s STR:LEN NO-TYPE slot PARAM-OFF+ ;


\ The float's IEEE 754 bits, big-endian: float8's binary form, which a
\ `$n::float8` or a float8 context reads exactly, NaN and the infinities too.
: F64+ ( connection r -- ) {: handle:connection value:r :}
   handle CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot PARAM-ROOM
   value IEEE754:F64>BITS slot ARENA-U64 F64-LEN NO-TYPE slot PARAM-OFF+ ;


: SEND ( connection str -- ) {: handle:connection s:str :}
   handle OP-SLOT s EXEC-START ;


: SEND-SCRIPT ( connection str -- ) {: handle:connection s:str :}
   handle OP-SLOT s SCRIPT-START ;


: SEND-PREPARE ( connection str str -- )
   {: handle:connection ns:str ss:str :}
   handle OP-SLOT ns ss PREPARE-START ;


: SEND-PREPARED ( connection str -- ) {: handle:connection s:str :}
   handle OP-SLOT s PREPARED-START ;


\ A COPY sent here fails: FROM STDIN with the server's 57014; TO STDOUT with 0A000
\ and the report "COPY is not supported" though its whole script ran and stands.

\ WITH-RESULT runs exactly one statement on the extended protocol.
: WITH-RESULT ( R connection str [ R PG:result -- S PG:result ] -- S )
   {: handle:connection s:str body :}
   handle OP-SLOT {: slot:n :}
   slot OP-DEADLINE {: deadline:n :}
   slot s EXEC-START
   slot deadline WAIT-QUERY body RESULT-SCOPE ;


private

\ A pipeline statement staged in the arena, by offsets: its text, the first
\ of its parameters in the pipe's offsets, its pointer and type arrays, and
\ the result slot reserved for it, NO-RES once handed to the body.
STRUCTURE staged DERIVE addr
   FIELD sql n
   FIELD count n
   FIELD first n
   FIELD ptrs n
   FIELD oids n
   FIELD res n
;STRUCTURE

\ `preparing` until pipeline mode is asked for, `piped` until the Sync's result
\ has come and pipeline mode is left, `synced` while results are handed over.
ENUM pipe-phase preparing piped synced ;ENUM

\ One pipeline. `head` is the statement whose results are read next; `failed`
\ the first failure's statement, the count for the Sync's, or NO-FAILURE.
STRUCTURE pipe DERIVE addr
   FIELD handle connection
   FIELD slot n
   FIELD deadline n
   FIELD staged ^VEC:vector<staged>
   FIELD offsets ^VEC:vector<n>
   FIELD head n
   FIELD failed n
   FIELD phase pipe-phase
;STRUCTURE

-1 constant NO-FAILURE


: PIPE-ENTRY ( ^pipe n -- ^staged ) {: p idx:n :}
   p PIPE-STAGED @ idx VEC:AT ;

: PIPE-COUNT ( ^pipe -- n )   PIPE-STAGED @ VEC:COUNT ;


\ Every slot is claimed before any statement is staged or sent.
: PIPE-RESERVE ( ^pipe n -- ) {: p k:n :}
   HEAP:ALLOCATOR k [type] staged VEC:NEW p PIPE-STAGED !
   k 0 ?do NO-RES p i PIPE-ENTRY STAGED-RES ! loop
   k 0 ?do CLAIM-RES-SLOT p i PIPE-ENTRY STAGED-RES ! loop ;


: PARAM-TOTAL ( ^VEC:vector<statement> -- n ) {: v :}
   0 v VEC:COUNT 0 ?do
      v i VEC:AT @ PG-STATEMENT:UNMAKE nip VEC:COUNT +
   loop ;


: STAGE-VALUE ( option<str> n -- n ) {: value:option<str> slot:n :}
   value MATCH option
      none OF NO-OFFSET ENDOF
      some OF slot ARENA-CSTR ENDOF
   ;MATCH ;


\ The OID goes into the type array at once; the text's offset waits in the
\ pipe's offsets for FILL-PTRS, since a later stage may move the arena.
: STAGE-PARAM ( ^pipe ^staged n parameter -- )
   {: p st j:n prm:parameter :}
   p PIPE-SLOT @ {: slot:n :}
   prm PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
   oid slot ARENA-BASE st STAGED-OIDS @ + j INT-BYTES * + LE:U32!
   value slot STAGE-VALUE
   p PIPE-OFFSETS @ st STAGED-FIRST @ j + VEC:AT ! ;


\ Stages statement idx, whose parameters start at first in the offsets;
\ answers where the next statement's start.
: STAGE-ONE ( ^pipe n n statement -- n )
   {: p first:n idx:n s:statement :}
   p PIPE-SLOT @ {: slot:n :}
   s PG-STATEMENT:UNMAKE {: sql:str params :}
   params VEC:COUNT {: k:n :}
   k PARAM-MAX > if E-CAPACITY throw then
   p idx PIPE-ENTRY {: st :}
   sql slot ARENA-CSTR st STAGED-SQL !
   k st STAGED-COUNT !
   first st STAGED-FIRST !
   k cells slot ARENA-ALIGNED st STAGED-PTRS !
   k INT-BYTES * slot ARENA-ALIGNED st STAGED-OIDS !
   k 0 ?do p st i params i VEC:AT @ STAGE-PARAM loop
   first k + ;


: PIPE-STAGE ( ^pipe ^VEC:vector<statement> -- ) {: p v :}
   v PARAM-TOTAL {: total:n :}
   HEAP:ALLOCATOR total [type] n VEC:NEW p PIPE-OFFSETS !
   0 v VEC:COUNT 0 ?do p swap i v i VEC:AT @ STAGE-ONE loop
   drop ;


\ The record names the connection only once its arena is the pipe's.
: PIPE-OPEN ( ^pipe connection ^VEC:vector<statement> -- )
   {: p handle:connection v :}
   handle OP-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot RESET-STAGED
   slot OP-DEADLINE p PIPE-DEADLINE !
   slot p PIPE-SLOT !
   handle p PIPE-HANDLE !
   p v VEC:COUNT PIPE-RESERVE
   p v PIPE-STAGE ;


\ The arena has its final base once every statement is staged.
: FILL-PTRS ( ^pipe ^staged -- ) {: p st :}
   p PIPE-SLOT @ {: slot:n :}
   slot ARENA-BASE st STAGED-PTRS @ + {: arr :}
   st STAGED-COUNT @ 0 ?do
      slot p PIPE-OFFSETS @ st STAGED-FIRST @ i + VEC:AT @ ARENA-ARG
      arr i ptr-field !
   loop ;


\ libpq lost the pipeline or answered out of step. PIPE-END closes the
\ connection, so libpq's text is kept first.
: PIPE-LOST ( n -- )   KEEP-LOSS drop E-LOST throw ;


\ An array's address, NULL for a statement with no parameters.
: ARRAY-ARG ( n n n -- ^u8 ) {: slot:n off:n k:n :}
   k 0= if NULL-ARG exit then
   slot ARENA-BASE off + ;


: SEND-ONE ( ^pipe ^staged -- ) {: p st :}
   p PIPE-SLOT @ {: slot:n :}
   st STAGED-COUNT @ {: k:n :}
   slot CONN-PG@ slot ARENA-BASE st STAGED-SQL @ + k
   slot st STAGED-OIDS @ k ARRAY-ARG
   slot st STAGED-PTRS @ k ARRAY-ARG
   NULL-ARG NULL-ARG TEXT-RESULT LIB-SEND-QUERY-PARAMS
   0= if slot PIPE-LOST then ;


\ Arms as ARM-QUERY does, so a CANCEL finds the pipeline while it is sent;
\ its result slots are the pipe's, so no RES-CONN names the connection.
: PIPE-ARM ( n -- ) {: slot:n :}
   slot CONN-ARMED atomic@ 1+ slot CONN-ARMED atomic!
   construct exchange-event send slot MOVE-EXCHANGE
   NULL-ARG slot DRAIN-LAST! ;


\ Every statement goes out behind the others and one Sync, with no Flush.
: PIPE-SEND ( ^pipe -- ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   p PIPE-COUNT 0 ?do p p i PIPE-ENTRY FILL-PTRS loop
   construct pipe-phase piped p PIPE-PHASE !
   slot CONN-PG@ LIB-ENTER-PIPELINE 0= if slot PIPE-LOST then
   slot PIPE-ARM
   p PIPE-COUNT 0 ?do p p i PIPE-ENTRY SEND-ONE loop
   slot CONN-PG@ LIB-PIPELINE-SYNC 0= if slot PIPE-LOST then
   slot ARENA-RELEASE ;


\ The pipeline's deadline bounds the wait; PIPE-END closes the connection a
\ failed wait leaves.
: PIPE-WAIT ( ^pipe n -- ) {: p events:n :}
   p PIPE-SLOT @ {: slot:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot PIPE-LOST then
   socket >FD events p PIPE-DEADLINE @ WAIT-EVENT 2drop drop ;


: PIPE-READY ( ^pipe -- ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   begin
      slot CONN-PG@ LIB-CONSUME-INPUT 0= if slot PIPE-LOST then
      slot ['] PIPE-LOST RESULT-EVENTS dup 0<>
   while
      p swap PIPE-WAIT
   repeat
   drop ;


\ The drain's states: `reading` a statement's results, `skipping` a statement
\ the server skipped, `syncing` once every statement has ended, `failing`
\ after a failure the Sync reported, `synced` once the Sync's result came.
ENUM drain reading skipping syncing failing synced ;ENUM
\ PQgetResult's answers: `kept` a result DRAIN-LAST holds, `aborted`
\ PGRES_PIPELINE_ABORTED, `ended` the NULL after a statement's results or a
\ failure the Sync reported, `sync` PGRES_PIPELINE_SYNC.
ENUM drain-event kept aborted ended sync ;ENUM


\ A NULL from a connection libpq dropped ends no statement.
: ENDED ( n -- drain-event ) {: slot:n :}
   slot CONN-PG@ LIB-STATUS CONNECTION-BAD = if slot PIPE-LOST then
   construct drain-event ended ;


\ DRAIN's SENSE: PQgetResult's next answer, once it cannot block.
: NEXT-ANSWER ( ^pipe -- drain-event ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   p PIPE-READY
   slot CONN-PG@ LIB-GET-RESULT {: pg :}
   pg NULL-ADDR? if slot ENDED exit then
   pg LIB-RESULT-STATUS {: status:n :}
   status PGRES-PIPELINE-SYNC = if
      pg LIB-CLEAR construct drain-event sync exit
   then
   status PGRES-PIPELINE-ABORTED = if
      pg LIB-CLEAR construct drain-event aborted exit
   then
   status PGRES-COPY-IN = status PGRES-COPY-OUT = or
   status PGRES-COPY-BOTH = or if
      pg LIB-CLEAR  s" 0A000" COPY-REJECTION$ KEEP-FAILED  E-EXEC throw
   then
   pg slot KEEP-RESULT
   construct drain-event kept ;


: ERROR? ( ^u8 -- bool )   LIB-RESULT-STATUS PGRES-FATAL-ERROR = ;


\ The statement's result moves from DRAIN-LAST to its reserved slot.
: STORE ( ^pipe -- ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   slot DRAIN-LAST@ {: pg :}
   pg NULL-ADDR? if slot PIPE-LOST then
   NULL-ARG slot DRAIN-LAST!
   p PIPE-HEAD @ {: h:n :}
   pg p h PIPE-ENTRY STAGED-RES @ RES-PG!
   pg ERROR? p PIPE-FAILED @ NO-FAILURE = and if
      h p PIPE-FAILED !
   then
   h 1+ p PIPE-HEAD ! ;


: SKIP ( ^pipe -- )   PIPE-HEAD 1 swap +! ;


: NEXT-HEAD ( ^pipe -- drain ) {: p :}
   p PIPE-HEAD @ p PIPE-COUNT < if construct drain reading exit then
   construct drain syncing ;


\ Every statement succeeded, so their results give way to the Sync's
\ failure, which takes the last statement's slot.
: SYNC-FAILED ( ^pipe -- ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   slot DRAIN-LAST@ {: pg :}
   NULL-ARG slot DRAIN-LAST!
   p p PIPE-COUNT 1- PIPE-ENTRY STAGED-RES @ {: res:n :}
   res RES-PG@ LIB-CLEAR
   pg res RES-PG!
   p PIPE-COUNT p PIPE-FAILED ! ;


: OUT-OF-STEP ( ^pipe -- )   PIPE-SLOT @ PIPE-LOST ;


: LEAVE-PIPELINE ( ^pipe -- ) {: p :}
   p PIPE-SLOT @ {: slot:n :}
   slot CONN-PG@ LIB-EXIT-PIPELINE 0= if slot PIPE-LOST then
   construct exchange-event done slot MOVE-EXCHANGE
   construct pipe-phase synced p PIPE-PHASE ! ;


\ OUT-OF-STEP runs only when libpq answers against its own pipeline order.
FSM:DEFINE DRAIN-PIPE ( ^pipe ) drain drain-event
   IN reading  NEXT-ANSWER
      kept     -            >reading
      aborted  -            >skipping
      ended    STORE        NEXT-HEAD
      sync     OUT-OF-STEP  >reading
   IN skipping  NEXT-ANSWER
      kept     OUT-OF-STEP  >skipping
      aborted  OUT-OF-STEP  >skipping
      ended    SKIP         NEXT-HEAD
      sync     OUT-OF-STEP  >skipping
   IN syncing  NEXT-ANSWER
      kept     -            >failing
      aborted  OUT-OF-STEP  >syncing
      ended    OUT-OF-STEP  >syncing
      sync     -            >synced
   IN failing  NEXT-ANSWER
      kept     OUT-OF-STEP  >failing
      aborted  OUT-OF-STEP  >failing
      ended    -            >failing
      sync     SYNC-FAILED  >synced
   FINAL synced  LEAVE-PIPELINE
;DEFINE


\ The slot's result goes to a scope of its own, which retires it.
: HAND ( R ^pipe n origin [ R origin PG:result -- R PG:result ] -- R )
   {: p idx:n o:origin body :}
   p idx PIPE-ENTRY {: st :}
   st STAGED-RES @ {: res:n :}
   res RES-PG@ p PIPE-HANDLE @ NAMED-SLOT res FILL-RES-SLOT {: raw:n :}
   NO-RES st STAGED-RES !
   raw [: o swap body execute ;] RESULT-SCOPE ;


: DELIVER ( R ^pipe [ R origin PG:result -- R PG:result ] -- R )
   {: p body :}
   p PIPE-COUNT {: k:n :}
   p PIPE-FAILED @ {: failed:n :}
   failed k = if p k 1- PG-ORIGIN:SYNC body HAND exit then
   failed NO-FAILURE <> if
      p failed failed PG-ORIGIN:STATEMENT body HAND exit
   then
   k 0 ?do p i i PG-ORIGIN:STATEMENT body HAND loop ;


: RETIRE-RESERVED ( ^pipe -- ) {: p :}
   p PIPE-STAGED @ NULL-PTR = if exit then
   p PIPE-COUNT 0 ?do
      p i PIPE-ENTRY STAGED-RES @ {: res:n :}
      res NO-RES <> if res CLEAR-SLOT then
   loop ;


\ `piped` closes the connection with no cancel, which would wait on the server.
: PIPE-END ( ^pipe -- ) {: p :}
   p PIPE-HANDLE @ LIVE? if
      p PIPE-SLOT @ {: slot:n :}
      p PIPE-PHASE @ MATCH pipe-phase
         preparing OF slot ARENA-RELEASE ENDOF
         piped OF slot FINISH-SLOT ENDOF
         synced OF ENDOF
      ;MATCH
   then
   p RETIRE-RESERVED
   p PIPE-STAGED @ VEC:DELETE
   p PIPE-OFFSETS @ VEC:DELETE ;


: RUN-PIPE
   ( R ^pipe connection ^VEC:vector<statement>
     [ R origin PG:result -- R PG:result ] -- R )
   {: p handle:connection v body :}
   NO-FAILURE p PIPE-FAILED !
   [: p handle v PIPE-OPEN
      p PIPE-COUNT 0<> if
         p PIPE-SEND
         p p NEXT-HEAD DRAIN-PIPE
         p body DELIVER
      then ;]
   [: p PIPE-END ;] finally ;

public


\ WITH-PIPELINE runs the statements in order in libpq's pipeline mode, text
\ in and out, behind one Sync: after an error PostgreSQL skips every later
\ statement up to the Sync, which commits an implicit transaction and leaves
\ an explicit one open, aborted after an error; an empty statement, or one
\ of only blanks or a comment, is no error. A result is reserved for every
\ statement first: short capacity, a parameter libpq cannot take or more than
\ 65535 in a statement throw before anything is sent; no statements send
\ nothing. Parameters staged on the connection and never sent are dropped.
\ Once the Sync's result has come and pipeline mode is left, the body runs on
\ each statement's result in order, or only on the first error, a
\ statement's or one the Sync reported, as a deferred constraint at an
\ implicit commit. The connection's DEADLINE! bound covers the whole
\ exchange. A throw after the first send, a lost connection or the deadline
\ before the Sync's result closes the connection, sending no cancel and
\ waiting for nothing, a lost connection with E-LOST; a throw while statements
\ are only staged leaves it open.
\ A COPY statement closes the connection, E-EXEC with REJECTED$ naming 0A000:
\ libpq hands its COPY result in pipeline mode though it does not allow COPY
\ there. The statements around a COPY TO STDOUT may still run and commit.
: WITH-PIPELINE
   ( R connection ^VEC:vector<statement>
     [ R origin PG:result -- R PG:result ] -- R )
   {: handle:connection v body :}
   [type] pipe [: handle v body RUN-PIPE ;] MEM:WITH-RECORD ;


\ WITH-SCRIPT runs several statements on the simple-query protocol, the only one
\ that takes them; parameters staged and never sent are dropped.

\ The script is one implicit transaction: a failure rolls it back, stops it and
\ is the outcome, else the last result is, or a COPY TO STDOUT's.
: WITH-SCRIPT ( R connection str [ R PG:result -- S PG:result ] -- S )
   {: handle:connection s:str body :}
   handle OP-SLOT {: slot:n :}
   slot OP-DEADLINE {: deadline:n :}
   slot s SCRIPT-START
   slot deadline WAIT-QUERY body RESULT-SCOPE ;


: WITH-PREPARE ( R connection str str [ R PG:result -- S PG:result ] -- S )
   {: handle:connection ns:str ss:str body :}
   handle OP-SLOT {: slot:n :}
   slot OP-DEADLINE {: deadline:n :}
   slot ns ss PREPARE-START
   slot deadline WAIT-QUERY body RESULT-SCOPE ;


: WITH-PREPARED ( R connection str [ R PG:result -- S PG:result ] -- S )
   {: handle:connection s:str body :}
   handle OP-SLOT {: slot:n :}
   slot OP-DEADLINE {: deadline:n :}
   slot s PREPARED-START
   slot deadline WAIT-QUERY body RESULT-SCOPE ;


\ WITH-DESCRIPTION prepares a text as the unnamed statement and describes it
\ without running it: the result answers COLS, NAME$ and OID and has no rows. A
\ rejected prepare is the body's result, with its `failed` outcome. A list
\ staged and never sent is dropped.
: WITH-DESCRIPTION ( R connection str [ R PG:result -- S PG:result ] -- S )
   {: handle:connection s:str body :}
   handle OP-SLOT {: slot:n :}
   slot OP-DEADLINE {: deadline:n :}
   slot RESET-STAGED
   slot s" " s PREPARE-SEND
   slot deadline WAIT-QUERY {: prepared:n :}
   prepared RESULT-SLOT {: res:n :}
   res RESULT-STATUS PGRES-COMMAND-OK <> if
      prepared body RESULT-SCOPE
   else
      res CLEAR-SLOT
      slot DESCRIBE-START
      slot deadline WAIT-QUERY body RESULT-SCOPE
   then ;


\ DEADLINE! bounds every later WITH- scope's operation and transaction verb on
\ the connection: each operation's whole wait ends that many milliseconds after
\ it starts; one in flight keeps the deadline it started with. 0, the default,
\ sets no bound; a bound outside 0..$7FFFFFFF ms is E-BOUND. CONNECT, AWAIT,
\ NOTIFIED? and NOTIFIED are not bounded. On expiry the operation throws
\ E-DEADLINE and, but in a COPY, the connection stays open, marked for a reset
\ (LEAVE-OPEN), its statement running on until the owner's CLOSE cancels it.
\ While the bound is nonzero, every close but an explicit CLOSE - a transport
\ failure, a failed ROLLBACK, a lost COPY step - finishes it without the
\ cancel, as ABANDON does, since a cancel to an unreachable server would
\ stretch the bound; the primary exception stands.
: DEADLINE! ( connection ms -- )
   {: handle:connection bound:ms :}
   handle CONN-SLOT {: slot:n :}
   bound BOUND>N slot BOUND! ;


: DEADLINE@ ( connection -- ms )
   {: handle:connection :}
   handle CONN-SLOT BOUND@ >MS ;


private

: WAIT-NOTIFIES ( connection ms [ str str -- ] -- bool )
   {: handle:connection timeout:ms act :}
   handle OP-SLOT {: slot:n :}
   timeout MS>N {: limit:n :}
   limit 0 < if E-BOUND throw then
   slot IDLE-CHECK
   slot CONN-PG@ LIB-TRANSACTION-STATUS {: status:n :}
   status TRANS-INTRANS = status TRANS-INERROR = or if E-TRANSACTION throw then
   mono-ns {: now:n :}
   MEM-MAX-N {: latest:n :}
   limit latest now - TIME:NS-PER-MS / > if latest else now limit TIME:NS-PER-MS * + then
   {: deadline:n :}
   slot act TAKE-NOTIFIES if true exit then
   slot deadline act NOTIFY-WAIT ;


: FORGET-NOTE ( str str -- ) drop drop ;

public


\ NOTIFIED? waits up to ms for a notification on a connection that ran LISTEN;
\ 0 reads only what has arrived, including what libpq queued during earlier
\ operations. It takes every notification queued, so one answer covers several
\ NOTIFYs, and keeps neither channel nor payload. It waits through AIO:AWAIT,
\ so it ends at a TASK:HALT. A connecting or pending
\ connection is E-STATEMENT; one inside a transaction, which holds
\ notifications back until it ends, is E-TRANSACTION; a negative ms is E-BOUND.
\ A failed read closes the connection and throws E-LOST; a readiness wait AIO
\ rejects throws E-EXEC, or AIO's own code, and leaves it open.
: NOTIFIED? ( connection ms -- bool )
   [: FORGET-NOTE ;] WAIT-NOTIFIES ;


\ NOTIFIED waits as NOTIFIED? does, with its errors, then hands act each
\ notification it took, in arrival order: the channel's bytes and the
\ payload's, borrowed for the call. Each is freed as act returns or throws;
\ after a throw the rest are freed unread and the throw goes on. It answers
\ true when any arrived.
: NOTIFIED ( connection ms [ str str -- ] -- bool )
   WAIT-NOTIFIES ;


private

\ A ROLLBACK that threw or whose wait a halt ended: a halted task's, or one a
\ failed wait left open (LEAVE-OPEN), stays open and marked; any other closes.
: ROLLBACK-FAILED ( n -- ) {: slot:n :}
   TASK:HALTED? if slot LEAVE-OPEN exit then
   slot DIRTY@ 0<> if exit then
   slot ABANDON-SLOT ;


public

\ Ends the open transaction, keeping the failure's text; throws only E-HANDLE.
\ Under a halt, or on a connection a failed wait left open, it sends nothing
\ and marks it (LEAVE-OPEN): any statement runs on until the owner's CLOSE
\ cancels it. Any other failed ROLLBACK closes it.
: ROLLBACK ( connection -- )
   {: handle:connection :}
   handle LIVE? 0= if exit then
   handle CONN-SLOT {: slot:n :}
   slot EXCHANGE@ CONNECTING? if exit then
   handle IDLE? if 0 slot CONN-TX! exit then
   TASK:HALTED? if slot LEAVE-OPEN exit then
   slot DIRTY@ 0<> if exit then
   1 REJECTED-HOLD !
   \ The hold still set marks a ROLLBACK that threw or whose wait a halt ended.
   slot [: [: dup ROLLBACK-TX 0 REJECTED-HOLD ! ;] catch 2drop ;]
   [: REJECTED-HOLD @ 0 REJECTED-HOLD ! 0<> handle LIVE? and if
         slot ROLLBACK-FAILED
      then ;] finally ;


\ Commits when the body returns; its throw goes on after ROLLBACK. Nested is
\ E-TRANSACTION.
: WITH-TRANSACTION ( R connection [ R -- S ] -- S )
   {: handle:connection body :}
   handle OP-SLOT {: slot:n :}
   \ PostgreSQL ignores a nested BEGIN, so an inner COMMIT would end this one.
   slot CONN-TX@ 0 <> if E-TRANSACTION throw then
   slot BEGIN-TX
   \ The body may close the connection and let another CONNECT take its slot.
   [: body execute handle CONN-SLOT COMMIT-TX ;]
   [: handle ROLLBACK ;] finally ;


private

\ Makes a connection left mid-session what a new one is, waiting with no
\ bound; a throw leaves the connection, open or closed, to the caller.
: RESET-SESSION ( connection -- ) {: handle:connection :}
   handle CONN-SLOT {: slot:n :}
   0 slot DIRTY!
   0 slot BOUND!
   slot construct exchange copying EXCHANGE? if E-STATEMENT throw then
   slot EXCHANGE@ IN-FLIGHT? if
      handle 0 >MS CANCEL
      slot NO-DEADLINE WAIT-QUERY RESULT-SLOT CLEAR-SLOT
   then
   handle ROLLBACK
   handle LIVE? 0= if E-EXEC throw then
   handle IDLE? 0= if E-EXEC throw then
   slot s" DISCARD ALL" VERB
   0 slot CONN-TX!
   slot RESET-STAGED ;


public

: OUTCOME ( PG:result -- PG:result outcome )
   PEEK CLASSIFY ;


\ A failure's DETAIL, in the result's bytes; empty when it has none or libpq
\ made the result. It may hold a key's values: decide on it, never log it.
: DETAIL$ ( PG:result -- PG:result str )
   PEEK RES-PG@ PG-DIAG-MESSAGE-DETAIL LIB-RESULT-ERROR-FIELD FIELD$ ;


\ A failure's constraint name, in the result's bytes: a declared constraint's
\ name, or any text a function raised with USING CONSTRAINT; empty when it
\ has none or libpq made the result.
: CONSTRAINT$ ( PG:result -- PG:result str )
   PEEK RES-PG@ PG-DIAG-CONSTRAINT-NAME LIB-RESULT-ERROR-FIELD FIELD$ ;


: ROWS ( PG:result -- PG:result count )
   PEEK RES-ROWS@ >COUNT ;


: COLS ( PG:result -- PG:result count )
   PEEK RES-COLS@ >COUNT ;


: AFFECTED ( PG:result -- PG:result count )
   PEEK CMD-COUNT >COUNT ;


: NAME$ ( PG:result col -- PG:result str ) {: c:col :}
   PEEK c COLUMN-AT LIB-FNAME {: p :}
   p NULL-ADDR? if E-COLUMN throw then
   p CSTR$ ;


\ The column's type OID, as pg_type numbers it.
: OID ( PG:result col -- PG:result u32 ) {: c:col :}
   PEEK c COLUMN-AT LIB-FTYPE ;


\ The OID of the column's source table; 0 unless it is a plain table column.
: TABLE ( PG:result col -- PG:result u32 ) {: c:col :}
   PEEK c COLUMN-AT LIB-FTABLE ;


\ The column's attnum in its TABLE; 0 unless it is a plain table column.
: TABLE-COL ( PG:result col -- PG:result n ) {: c:col :}
   PEEK c COLUMN-AT LIB-FTABLECOL ;


\ The span, like NAME$, is libpq's bytes in the result, valid until the scope
\ ends (CLEAR for a progress token) or the connection closes; a body copies it.
: TEXT$ ( PG:result row col -- PG:result str ) {: r:row c:col :}
   PEEK r c CELL-AT VALUE$ ;


: NULL? ( PG:result row col -- PG:result bool ) {: r:row c:col :}
   PEEK r c CELL-AT CELL-NULL? ;


\ A NULL is E-TYPE, and so is a column BINARY-RESULT made binary: its bytes
\ could parse as digits, as an int4's 825373492 reads 1234.
: INT ( PG:result row col -- PG:result n ) {: r:row c:col :}
   PEEK r c CELL-AT {: slot:n ri:n ci:n :}
   slot ci BINARY-COLUMN? if E-TYPE throw then
   slot ri ci CELL-NULL? if E-TYPE throw then
   slot ri ci VALUE$ STR:>NUMBER? MATCH option
      none OF E-TYPE throw ENDOF
      some OF ENDOF
   ;MATCH ;


\ CLEAR consumes the `completed` token POLL or AWAIT answered. A scope's token
\ goes back to its scope, which clears it; CLEAR of one is E-HANDLE.
: CLEAR ( PG:result -- )
   RESULT>N RESULT-SLOT {: slot:n :}
   slot RES-SCOPED@ 0<> if E-HANDLE throw then
   slot CLEAR-SLOT ;

;package
