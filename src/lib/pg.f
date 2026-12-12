\ pg.f - PostgreSQL over libpq, bound through the FFI FUNCTION: declarer;
\ src/lib/pg-rows.f reopens PG with EXEC, QUERY and the row readers, and with
\ WITH-COPY-OUT and WITH-COPY-IN, which stream a COPY's data out of and into the
\ server.
\ A connection handle and a linear PG:result token are handles of entries in
\ two POOL pools, CONNS and RESULTS, each entry holding the libpq pointer and
\ the owning task. A stale token is E-CLEARED; a stale connection handle, and
\ another task's handle or token, are E-HANDLE, save to LIVE?, which answers
\ false for a stale handle, and CANCEL, which takes any
\ (docs/design.md "Models taken from other Forths"). A task that needs two
\ databases opens two.
\ A transport failure libpq reports closes the connection and throws E-LOST.
\ Every session ends a statement whose client is gone within about a second
\ (CONNECT-START).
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
\ CONNECT-START and SEND return at once and AWAIT waits for what they started:
\ the caller owns deadlines (libpq ignores connect_timeout while polling) and
\ uses a Unix socket or a numeric hostaddr so DNS cannot block startup. AWAIT
\ answers an attempt connected or rejected; CLOSE abandons it at any earlier
\ point. AWAIT, CONNECT and the WITH- scopes wait through AIO:AWAIT. One
\ operation may be pending per connection, as the EXCHANGE table keeps; a send
\ copies its statement and parameters. A SQL rejection is the result's `failed`
\ outcome with SQLSTATE and message, and DETAIL$, CONTEXT$ and CONSTRAINT$ read
\ its DETAIL, its CONTEXT and its constraint name. A TASK:HALT ends a wait and
\ leaves the connection to the task's own cleanup: CLOSE, or ABANDON under a
\ halt. A wait past the connection's DEADLINE! bound, in any operation, closes
\ the connection with no cancel, so LIVE? answers false and the server ends its
\ statement within the check interval. Any other failed wait outside a COPY or
\ a pipeline, on a connection libpq still holds, and a halt in
\ WITH-TRANSACTION's body leave it open, marked for a reset (LEAVE-OPEN), its
\ statement running on until its owner's CLOSE cancels it.
\ Each WITH- word runs one operation and the body over its result,
\ WITH-PIPELINE over each result it hands over, then clears it whether the body
\ returns or throws; the body hands the token back. The token does not survive
\ a throw out of the body, so the scope keeps its handle in the running task's
\ SCOPE-HEAD cell, where the cleanup reads it. A nested scope saves the cell in
\ RES-OUTER under its own entry and its cleanup puts it back, so each cleanup
\ retires its own result. Zero is no scope: a POOL handle's generation is odd,
\ so the handle is at least 2^32.
\ A close under the body leaves the token E-CLEARED; a halted task unwinds its
\ open result scopes through their `finally` at TASK:PAUSE, as a throw does.
\
\ WITH-PREPARED-PIPELINE runs a pipeline as WITH-PIPELINE does and shows its
\ body what WITH-PIPELINE would, but for the one failure of a held statement
\ gone stale (below). It holds each statement, its text and its parameters'
\ types, in the session under a name of its own: a text the session does not
\ hold goes out as Parse, then Bind and Execute, a held one as Bind and Execute
\ only, all behind the one Sync. A rejected Parse is its statement's failure,
\ at the caller's index, and holds nothing; a later statement of the flight
\ with the same new text binds the first one's name. A flight examines two
\ held statements at a hand for each Parse it stages and sends, at its front,
\ a Close of each unused for over ms.
\ A session's statement is unheld, parsing, held, closing or stale. Unheld
\ becomes parsing as its Parse is sent; parsing becomes held when the Parse
\ reads COMMAND_OK and unheld when it fails or is skipped. Held becomes
\ closing as a sweep's Close is sent and unheld once the Close reads
\ COMMAND_OK. Held becomes stale when its Bind or Execute reads an error in
\ any flight, whatever removed or changed it on the server (DEALLOCATE,
\ DISCARD, a result type changed under its plan): it leaves the map, so its
\ text parses again under a new name, and its name joins the session's stale
\ names. Every later prepared flight with statements sends a Close of each
\ stale name at its front, and the name leaves once its Close reads COMMAND_OK;
\ PostgreSQL's Close of a name it does not hold is no error. An entry moves to
\ parsing or closing only once the pipe is piped, so a flight that leaves while
\ preparing leaves the map as it was; the flight stamps its uses before it
\ sweeps, so it never closes a text it binds. A flight that leaves while piped
\ closes the connection, and a synced one settles every Parse, Bind and Close
\ before its body runs, so at rest the map holds only statements the server
\ holds or has dropped behind the session (DEALLOCATE, DISCARD), and the map
\ with the stale names every one it holds. The session's
\ reset and its close make every statement unheld and drop the stale names.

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
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/map-core.f
require src/lib/map.f
require src/lib/vector.f
require src/lib/pool.f
require src/lib/ffi-callback.f
require src/lib/log.f
require src/lib/fsm.f
require src/lib/time.f
require src/lib/pg-parameter.f

-9250 constant E-PG-FIRST
-9259 constant E-PG-LAST
\ That block is full, so PG's later codes take a second, separately named
\ region.
-9560 constant E-PG-GROWTH-FIRST
-9569 constant E-PG-GROWTH-LAST

package PG

public

-9250 s" the server rejected the conninfo or libpq could not build a connection"
   ERROR:CODE E-CONNECT
-9251 s" readiness failure, no result, a COPY in a pipeline, rejected transaction verb or failed cancel"
   ERROR:CODE E-EXEC
-9255 s" a WITH-TRANSACTION, NOTIFIED? or NOTIFIED inside a transaction on the same connection"
   ERROR:CODE E-TRANSACTION
-9256 s" a handle another task owns or an image restore invalidated, a scope's token cleared or not handed back"
   ERROR:CODE E-HANDLE
-9560 s" a wait past its bound: the connection's DEADLINE! bound, which closed the connection, or CANCEL's, which left it open with the request perhaps sent"
   ERROR:CODE E-DEADLINE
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

\ No progress step waits for socket readiness: it answers `waiting` with the
\ descriptor and event mask, which AWAIT waits on and never answers.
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

\ A pipeline statement: its SQL and its parameters, $1 first.
STRUCTURE statement
   FIELD sql str
   FIELD parameters ^VEC:vector<parameter>
;STRUCTURE

private

-9252 s" a row or column index outside the result" ERROR:CODE E-COLUMN
-9253 s" a column read as a type its bytes are not, including an integer read of NULL, or an integer or bool read of a binary column"
   ERROR:CODE E-TYPE
-9254 s" a result used after CLEAR or its connection's close" ERROR:CODE E-CLEARED
-9257 s" a parameter past PostgreSQL's 65535, a value or copy piece longer than a C int, or a declaration out of range or changed after use"
   ERROR:CODE E-CAPACITY
-9259 s" an AWAIT with nothing pending, or an operation while the connection connects or another is pending"
   ERROR:CODE E-STATEMENT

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
$57 constant PG-DIAG-CONTEXT              \ 'W'
$6E constant PG-DIAG-CONSTRAINT-NAME      \ 'n'
0 constant NOTIFY-RELNAME                 \ PGnotify.relname's cell, libpq-fe.h
2 constant NOTIFY-EXTRA                   \ PGnotify.extra's cell, libpq-fe.h: past the C int be_pid, padded to a cell
0 constant TEXT-RESULT                    \ PQexecParams resultFormat
1 constant BINARY-FORMAT                  \ resultFormat and PQfformat: binary

$10 constant VERB-CAP                     \ BEGIN / COMMIT / ROLLBACK, this module's own
$1000 constant ARENA-MIN                  \ smallest call arena worth mapping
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
1000 constant CHECK-MS                    \ client_connection_check_interval: ms between a running statement's checks that its client is there
7 constant OPTION-CELLS                   \ a PQconninfoOption's cells, libpq-fe.h: six pointers, then the C int dispsize padded to a cell
3 constant OPTION-VAL                     \ PQconninfoOption.val's cell
8 constant LOGIN-N                        \ the four liveness settings, dbname, options, password and the NULL ending each array
-1 constant NO-CONN                       \ no connection, where a connection handle goes
-1 constant NO-OWNER                      \ CONN-OWNER of a connection no task holds
-1 constant NO-RES                        \ a pipeline statement's result slot once handed over
1 constant CANCEL-BUSY                    \ CONN-CANCEL's bit: a task dispatches through it
-1 constant CANCEL-RACED                  \ a CONN-CANCEL swap another task's change beat
1 constant CANCELLER-BIT                  \ set in every holder name: the main thread's TCB is null, and 0 is no holder
10 constant DEC-BASE
$30 constant DIGIT-ZERO
MEM-MAX-N constant NO-DEADLINE            \ an operation with no bound: no clock reaches it
65535 constant PARAM-MAX                  \ a Bind message counts its parameters in 16 bits
\ The interval between CANCEL's requests and between CLOSE's: PostgreSQL drops
\ a cancel that reaches a backend still reading its command.
variable CANCEL-REPEAT-MS
100 CANCEL-REPEAT-MS !

\ A staged parameter: its arena offset, TEXT-LEN or its binary length, and
\ its pg_type OID or NO-TYPE.
STRUCTURE param DERIVE addr FIELD off n FIELD len n FIELD type n ;STRUCTURE

\ A statement the session holds: its key, whose bytes the map's key shares, its
\ number, and its last use, a MONO-NS reading.
STRUCTURE held-entry DERIVE addr FIELD key str FIELD num n FIELD used n ;STRUCTURE

\ A connection's record. `pending` is the result slot of the statement in
\ flight; `armed` counts the statements the connection has armed, which tells
\ CANCEL its statement from the owner's next. `exchange` is the exchange's tag:
\ another task's CANCEL reads it, so it is read and written atomically, and
\ NOTICE reads it through the address libpq hands it; a zeroed record reads
\ `closed`. `cancel` is the connect's cancel-rec, 0 when there is none;
\ CANCEL-BUSY marks a dispatch through it, which the heap's aligned allocations
\ never set. `dirty` is nonzero while the connection must
\ be reset before its next use (DIRTY!), until RESET-SESSION or its close.
\ `prepared` is the MAP from each statement the session holds to its place in
\ `held`, null until the session's first Parse and after PREPARED-FREE; a
\ rejected Parse can leave it empty. `named` counts the names the session has
\ given, so none is given twice, and `hand` is the place in `held` a prepared
\ pipeline's sweep examines next. `stale` holds the numbers of the names the
\ server may hold that the map no longer does, each closed by a later prepared
\ pipeline.
STRUCTURE conn-entry DERIVE addr
   FIELD pg ^u8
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
   FIELD params nullable<VEC:vector<param>>
   FIELD bound n
   FIELD copy-row ^u8
   FIELD cancel n
   FIELD result-format n
   FIELD dirty n
   FIELD prepared ^n
   FIELD held nullable<VEC:vector<held-entry>>
   FIELD named n
   FIELD hand n
   FIELD stale nullable<VEC:vector<n>>
   BUFFER verb VERB-CAP
;STRUCTURE

\ `cancel`: the PGcancelConn CANCEL dispatches through, never the PGconn.
\ `holder`: SELF-NAME of the task that took it, which alone writes it, else 0.
STRUCTURE cancel-rec DERIVE addr
   FIELD cancel ^u8
   FIELD holder n
;STRUCTURE

\ `handle` is the handle POOL:OPEN answered, by which FINISH-SLOT retires it.
STRUCTURE res-entry DERIVE addr
   FIELD pg ^u8
   FIELD owner n
   FIELD conn n
   FIELD outer n
   FIELD scoped n
   FIELD rows n
   FIELD cols n
   FIELD handle n
;STRUCTURE

\ The connection and result records, each an entry of its pool, named by the
\ number POOL:CLAIM answered until its POOL:OPEN and by its handle from then on.
TYPED-VARIABLE CONNS POOL:pool<conn-entry> SCRATCH-ONLY
TYPED-VARIABLE RESULTS POOL:pool<res-entry> SCRATCH-ONLY

: CONN-ENTRY ( n -- ^conn-entry )   CONNS swap POOL:AT ;
: RES-ENTRY ( n -- ^res-entry )   RESULTS swap POOL:AT ;

: CONN-PG ( n -- ^^u8 ) CONN-ENTRY CONN-ENTRY-PG ;
: CONN-OWNER ( n -- ^n ) CONN-ENTRY CONN-ENTRY-OWNER ;
: CONN-TX ( n -- ^n ) CONN-ENTRY CONN-ENTRY-TX ;
: CONN-PARAM-N ( n -- ^n ) CONN-ENTRY CONN-ENTRY-PARAM-N ;
: CONN-ARENA ( n -- ^^u8 ) CONN-ENTRY CONN-ENTRY-ARENA ;
: CONN-ARENA-CAP ( n -- ^n ) CONN-ENTRY CONN-ENTRY-ARENA-CAP ;
: CONN-ARENA-U ( n -- ^n ) CONN-ENTRY CONN-ENTRY-ARENA-U ;
: CONN-LAST-RESULT ( n -- ^^u8 ) CONN-ENTRY CONN-ENTRY-LAST-RESULT ;
: CONN-PENDING ( n -- ^n ) CONN-ENTRY CONN-ENTRY-PENDING ;
: CONN-ARMED ( n -- ^n ) CONN-ENTRY CONN-ENTRY-ARMED ;
: CONN-EXCHANGE ( n -- ^n ) CONN-ENTRY CONN-ENTRY-EXCHANGE ;
: CONN-PARAMS ( n -- ^nullable<VEC:vector<param>> )
   CONN-ENTRY CONN-ENTRY-PARAMS ;
: CONN-BOUND ( n -- ^n ) CONN-ENTRY CONN-ENTRY-BOUND ;
: CONN-COPY-ROW ( n -- ^^u8 ) CONN-ENTRY CONN-ENTRY-COPY-ROW ;
: CONN-CANCEL ( n -- ^n ) CONN-ENTRY CONN-ENTRY-CANCEL ;
: CONN-RESULT-FORMAT ( n -- ^n ) CONN-ENTRY CONN-ENTRY-RESULT-FORMAT ;
: CONN-DIRTY ( n -- ^n ) CONN-ENTRY CONN-ENTRY-DIRTY ;
: CONN-PREPARED ( n -- ^^n ) CONN-ENTRY CONN-ENTRY-PREPARED ;
: CONN-HELD ( n -- ^nullable<VEC:vector<held-entry>> ) CONN-ENTRY CONN-ENTRY-HELD ;
: CONN-NAMED ( n -- ^n ) CONN-ENTRY CONN-ENTRY-NAMED ;
: CONN-HAND ( n -- ^n ) CONN-ENTRY CONN-ENTRY-HAND ;
: CONN-STALE ( n -- ^nullable<VEC:vector<n>> ) CONN-ENTRY CONN-ENTRY-STALE ;

: RES-PG ( n -- ^^u8 ) RES-ENTRY RES-ENTRY-PG ;
: RES-OWNER ( n -- ^n ) RES-ENTRY RES-ENTRY-OWNER ;
: RES-CONN ( n -- ^n ) RES-ENTRY RES-ENTRY-CONN ;
: RES-OUTER ( n -- ^n ) RES-ENTRY RES-ENTRY-OUTER ;
: RES-SCOPED ( n -- ^n ) RES-ENTRY RES-ENTRY-SCOPED ;
: RES-ROWS ( n -- ^n ) RES-ENTRY RES-ENTRY-ROWS ;
: RES-COLS ( n -- ^n ) RES-ENTRY RES-ENTRY-COLS ;
: RES-HANDLE ( n -- ^n ) RES-ENTRY RES-ENTRY-HANDLE ;

\ The handle of the running task's innermost result scope.
TASK:+USER SCOPE-HEAD n
\ The handle of the attempt CONNECT waits on, 0 when none. Its cleanup
\ is a quotation, which cannot read CONNECT's locals.
TASK:+USER CONNECT-HEAD n
\ The task's record: its last operation's failure text, no bytes when that
\ operation has none, none until the task's first.
TASK:+USER REJECTED-TEXT nullable<VEC:vector<u8>>
\ Nonzero while ROLLBACK's statement runs: nothing then changes REJECTED-TEXT,
\ so it stays as the failure being rolled back left it.
TASK:+USER REJECTED-HOLD n
\ The SQLSTATE of the task's last connect the server rejected, its five bytes
\ little-endian in a cell; 0 for none, or for a rejection libpq made.
TASK:+USER REJECTED-STATE n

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
FUNCTION: LIB-BACKEND-PID PQbackendPID ( ^u8 -- i32 ) ;FUNCTION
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
FUNCTION: LIB-SEND-PREPARE PQsendPrepare
   ( ^u8 ^u8 ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-QUERY-PREPARED PQsendQueryPrepared
   ( ^u8 ^u8 n ^u8 ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LIB-SEND-CLOSE-PREPARED PQsendClosePrepared ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-ENTER-PIPELINE PQenterPipelineMode ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-EXIT-PIPELINE PQexitPipelineMode ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-PIPELINE-SYNC PQpipelineSync ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-FLUSH PQflush ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-CONSUME-INPUT PQconsumeInput ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-IS-BUSY PQisBusy ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-GET-RESULT PQgetResult ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-RESULT-STATUS PQresultStatus ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-RESULT-ERROR-FIELD PQresultErrorField ( ^u8 n -- ^u8 ) ;FUNCTION
FUNCTION: LIB-RESULT-ERROR-MESSAGE PQresultErrorMessage ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: LIB-NTUPLES PQntuples ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: LIB-NFIELDS PQnfields ( ^u8 -- i32 ) ;FUNCTION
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


: CONN-PG@ ( n -- ^u8 )   CONN-PG @ ;
: CONN-PG! ( ^u8 n -- ) {: p slot:n :}   p slot CONN-PG ! ;

: DRAIN-LAST@ ( n -- ^u8 )   CONN-LAST-RESULT @ ;
: DRAIN-LAST! ( ^u8 n -- ) {: p slot:n :}   p slot CONN-LAST-RESULT ! ;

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

CAST: N>TASK ( n -- ^n )
CAST: N>CANCEL-REC ( n -- ^cancel-rec )

\ The holder of the record a cancel cell holds, CANCEL-BUSY masked.
: HOLDER ( n -- ^n ) CANCEL-BUSY invert and N>CANCEL-REC CANCEL-REC-HOLDER ;

\ Hints the holder of the record the slot's cell holds now that the statement
\ may have ended; a holder read before its clear may hint a task past CANCEL.
: WAKE-CANCELLER ( n -- ) {: slot:n :}
   slot CONN-CANCEL atomic@ {: held:n :}
   held 0= if exit then
   held HOLDER atomic@ {: name:n :}
   name 0= if exit then
   name CANCELLER-BIT invert and N>TASK TASK:WAKE ;

\ A move out of flight hints the slot's CANCEL: this stores the exchange before
\ it reads the name and CANCEL names itself before it reads the exchange.
: MOVE-EXCHANGE ( exchange-event n -- ) {: e:exchange-event slot:n :}
   slot EXCHANGE@ IN-FLIGHT? {: was:bool :}
   e slot EXCHANGE@ EXCHANGE-STEP drop
   EXCHANGE-TAG slot CONN-EXCHANGE atomic!
   was 0= if exit then
   slot EXCHANGE@ IN-FLIGHT? if exit then
   slot WAKE-CANCELLER ;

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


: ARENA-BASE ( n -- ^u8 )   CONN-ARENA @ ;
: ARENA-BASE! ( ^u8 n -- ) {: p slot:n :}   p slot CONN-ARENA ! ;

: CONN-OWNER@ ( n -- n ) {: slot:n :}   slot CONN-OWNER @ ;
: CONN-OWNER! ( n n -- ) {: v:n slot:n :}   v slot CONN-OWNER ! ;
: CONN-TX@ ( n -- n ) {: slot:n :}   slot CONN-TX @ ;
: CONN-TX! ( n n -- ) {: v:n slot:n :}   v slot CONN-TX ! ;
: PARAM-N@ ( n -- n ) {: slot:n :}   slot CONN-PARAM-N @ ;
: PARAM-N! ( n n -- ) {: v:n slot:n :}   v slot CONN-PARAM-N ! ;
: ARENA-CAP@ ( n -- n ) {: slot:n :}   slot CONN-ARENA-CAP @ ;
: ARENA-CAP! ( n n -- ) {: v:n slot:n :}   v slot CONN-ARENA-CAP ! ;
: ARENA-U@ ( n -- n ) {: slot:n :}   slot CONN-ARENA-U @ ;
: ARENA-U! ( n n -- ) {: v:n slot:n :}   v slot CONN-ARENA-U ! ;
: BOUND@ ( n -- n ) {: slot:n :}   slot CONN-BOUND @ ;
: DIRTY@ ( n -- n ) {: slot:n :}   slot CONN-DIRTY @ ;
: DIRTY! ( n n -- ) {: v:n slot:n :}   v slot CONN-DIRTY ! ;
: BOUND! ( n n -- ) {: v:n slot:n :}   v slot CONN-BOUND ! ;
: FORMAT@ ( n -- n ) {: slot:n :}   slot CONN-RESULT-FORMAT @ ;
: FORMAT! ( n n -- ) {: v:n slot:n :}   v slot CONN-RESULT-FORMAT ! ;

: VERB-BUF ( n -- ^u8 ) {: slot:n :}
   slot CONN-ENTRY CONN-ENTRY-VERB SPAN:$ STR:DATA ;

\ The slot's parameter records, made at the first read; the entry's next
\ connection reuses them.
: PARAM-VEC ( n -- ^VEC:vector<param> ) {: slot:n :}
   slot CONN-PARAMS @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] param VEC:NEW
   dup NULLABLE:SOME slot CONN-PARAMS ! ;

: PARAM-CHECK ( n n -- ) {: slot:n idx:n :}
   idx 0 < if E-CAPACITY throw then
   idx slot PARAM-VEC VEC:COUNT >= if E-CAPACITY throw then ;


: PARAM-REC ( n n -- ^param ) {: slot:n idx:n :}
   slot idx PARAM-CHECK
   slot PARAM-VEC idx VEC:AT ;


: RES-PG-CELL ( n -- ^^u8 ) {: slot:n :}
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

: RES-ROWS@ ( n -- n ) {: slot:n :}   slot RES-ROWS @ ;
: RES-COLS@ ( n -- n ) {: slot:n :}   slot RES-COLS @ ;

: RES-OWNER@ ( n -- n ) {: slot:n :}   slot RES-OWNER @ ;
: RES-OWNER! ( n n -- ) {: v:n slot:n :}   v slot RES-OWNER ! ;
: RES-CONN@ ( n -- n ) {: slot:n :}   slot RES-CONN @ ;
: RES-CONN! ( n n -- ) {: v:n slot:n :}   v slot RES-CONN ! ;
: RES-OUTER@ ( n -- n ) {: slot:n :}   slot RES-OUTER @ ;
: RES-OUTER! ( n n -- ) {: v:n slot:n :}   v slot RES-OUTER ! ;
: RES-SCOPED@ ( n -- n ) {: slot:n :}   slot RES-SCOPED @ ;
: RES-SCOPED! ( n n -- ) {: v:n slot:n :}   v slot RES-SCOPED ! ;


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
   c >U8 slot ARENA-BASE slot ARENA-U@ + c!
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


: PARAM-ROOM ( n -- ) {: slot:n :}
   slot PARAM-N@ {: used:n :}
   used PARAM-MAX >= if E-CAPACITY throw then
   slot PARAM-VEC used 1 + VEC:ENSURE ;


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


: CONN-FOUND? ( n -- bool ) {: raw:n :}
   CONNS raw POOL:FIND MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;


\ The owner is stored before POOL:OPEN publishes the entry, so a found entry
\ shows its owner.
: CONN-SLOT ( connection -- n ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw CONN-FOUND? 0= if E-HANDLE throw then
   raw CONN-OWNER@ TASK:SELF-N <> if E-HANDLE throw then
   raw ;


\ The handle while its connection lives, whatever task owns it; NO-CONN for a
\ closed connection or a handle no CONNECT-START made.
: NAMED-SLOT ( connection -- n ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw CONN-FOUND? 0= if NO-CONN exit then
   raw ;


\ The entry of a result handle the running task owns, found once, so a cell
\ read checks the handle and reads the entry through one lookup. A scoped
\ result whose connection closed keeps its entry, with no PGresult, until its
\ scope ends.
: RESULT-ENTRY ( n -- ^res-entry ) {: raw:n :}
   raw 0 < if E-HANDLE throw then
   RESULTS raw POOL:FIND MATCH nullable
      none OF E-CLEARED throw ENDOF
      some OF ENDOF
   ;MATCH {: e :}
   e RES-ENTRY-OWNER @ TASK:SELF-N <> if E-HANDLE throw then
   e RES-ENTRY-PG @ NULL-ADDR? if E-CLEARED throw then
   e ;


\ The handle RESULT-ENTRY checked, for the words that take the handle.
: RESULT-SLOT ( n -- n ) {: raw:n :}
   raw RESULT-ENTRY drop
   raw ;


: CLAIM-CONN-SLOT ( -- n )   CONNS [type] conn-entry POOL:CLAIM ;
: CLAIM-RES-SLOT ( -- n )   RESULTS [type] res-entry POOL:CLAIM ;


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


\ The PGcancelConn of a cell's record, CANCEL-BUSY clear.
: N>CANCEL ( n -- ^u8 ) N>CANCEL-REC CANCEL-REC-CANCEL @ ;


\ Frees a record CANCEL-TRY or CANCEL-CLEAR answered, with its object.
: CANCEL-FREE ( n -- ) {: held:n :}
   held N>CANCEL LIB-CANCEL-FINISH
   HEAP:ALLOCATOR held N>CANCEL-REC ALLOC:DELETE ;


: CANCEL-CELL ( n -- ^n ) {: slot:n :}
   slot CONN-CANCEL ;


\ One attempt to mark the record busy: its address, 0 when there is none or a
\ task already dispatches through it, CANCEL-RACED when the cell changed.
: CANCEL-TRY ( ^n -- n ) {: cell :}
   cell atomic@ {: held:n :}
   held 0= if 0 exit then
   held CANCEL-BUSY and 0<> if 0 exit then
   held held CANCEL-BUSY or cell atomic-cas held <> if CANCEL-RACED exit then
   held ;


\ Takes the record for one dispatch, which makes the taker its only user.
: CANCEL-TAKE ( n -- n )
   CANCEL-CELL {: cell :}
   begin cell CANCEL-TRY dup CANCEL-RACED = while drop repeat ;


\ The calling task's name in a record's holder.
: SELF-NAME ( -- n )   TASK:SELF-N CANCELLER-BIT or ;


\ Ends a dispatch, readying the object for the next. The record goes back to the
\ cell unless the owner finished the slot meanwhile, which left the free to this task.
: CANCEL-GIVE ( n n -- ) {: held:n slot:n :}
   held N>CANCEL LIB-CANCEL-RESET
   held CANCEL-BUSY or {: busy:n :}
   busy held slot CANCEL-CELL atomic-cas busy = if exit then
   held CANCEL-FREE ;


\ One attempt to empty the cell: what it held, or CANCEL-RACED.
: CANCEL-CLEAR ( ^n -- n ) {: cell :}
   cell atomic@ {: held:n :}
   held 0 cell atomic-cas held <> if CANCEL-RACED exit then
   held ;


\ The owner, as the slot finishes: frees the record, or leaves it to the task
\ dispatching through it.
: CANCEL-DROP ( n -- )
   CANCEL-CELL {: cell :}
   begin cell CANCEL-CLEAR dup CANCEL-RACED = while drop repeat
   {: held:n :}
   held 0= if exit then
   held CANCEL-BUSY and 0<> if exit then
   held CANCEL-FREE ;


\ Whether the exchange has ended, its results read and cleared: libpq has lost
\ the connection or read its last result, or a COPY began, whose transfer the
\ close itself cuts off.
: EXCHANGE-ENDED? ( ^u8 -- bool ) {: pg :}
   pg LIB-CONSUME-INPUT 0= if true exit then
   begin pg LIB-IS-BUSY 0= while
      pg LIB-GET-RESULT {: res :}
      res NULL-ADDR? if true exit then
      res LIB-RESULT-STATUS {: status:n :}
      res LIB-CLEAR
      status PGRES-COPY-IN = status PGRES-COPY-OUT = or
      status PGRES-COPY-BOTH = or if true exit then
   repeat
   pg LIB-STATUS CONNECTION-BAD = ;


\ Reads what the server sends until the exchange has ended or CANCEL-REPEAT-MS
\ has passed.
: ENDED-WITHIN? ( n -- bool ) {: slot:n :}
   slot CONN-PG@ {: pg :}
   mono-ns CANCEL-REPEAT-MS @ TIME:NS-PER-MS * + {: at:n :}
   begin
      pg EXCHANGE-ENDED? if true exit then
      pg LIB-SOCKET {: socket:n :}
      socket 0 < if true exit then
      socket >FD AIO:READABLE at TIME:LEFT AIO:WAIT-READY
      MATCH AIO:readiness
         ready OF drop ENDOF
         timed-out OF ENDOF
         rejected OF drop E-EXEC throw ENDOF
      ;MATCH
   at mono-ns <= until
   pg EXCHANGE-ENDED? ;


\ PostgreSQL drops a cancel that reaches the backend before it has read its
\ statement, which then runs on, so the cancel goes again each
\ CANCEL-REPEAT-MS until the exchange has ended. A statement libpq has not
\ finished sending gets one cancel: reading the connection would send the
\ rest, and the close cuts it off instead, the backend ending at end of file.
: CANCEL-HOLD ( ^u8 n -- ) {: cancel slot:n :}
   slot CONN-PG@ LIB-FLUSH 0= {: sent:bool :}
   begin
      cancel DISPATCH-CANCEL LIB-CANCEL-RESET
      sent 0= if exit then
      slot ENDED-WITHIN?
   until ;


\ PQfinish alone lets a pending statement run on until its backend next checks
\ for its client. A
\ connection whose server sent no cancel key gets no cancel attempt, as with
\ CANCEL: CANCEL-MAKE kept no object in its cell, and only CANCEL-DROP, which
\ the close runs after this, empties a cell that held one.
: CANCEL-PENDING ( n -- n )
   {: slot:n :}
   slot EXCHANGE@ IN-FLIGHT? 0= if slot exit then
   slot CANCEL-CELL atomic@ 0= if slot exit then
   \ PQcancelCreate needs the open socket, which a CONNECTION_BAD one has lost.
   slot CONN-PG@ LIB-STATUS CONNECTION-BAD = if slot exit then
   slot CONN-PG@ LIB-CANCEL-CREATE {: cancel :}
   cancel NULL-ADDR? if E-EXEC throw then
   [: cancel slot CANCEL-HOLD ;] [: cancel LIB-CANCEL-FINISH ;] finally
   slot ;


\ A key the session's map owns: heap bytes of its own.
: FREE-KEY ( str -- )   STR:DATA HEAP:ALLOCATOR swap ALLOC:FREE ;


: FREE-TABLE ( ^VEC:vector<held-entry> -- ) {: t :}
   t VEC:COUNT 0 ?do t i VEC:AT HELD-ENTRY-KEY @ FREE-KEY loop
   t VEC:DELETE ;


\ The session holds no prepared statement: its map, table, keys and stale
\ names are freed.
: PREPARED-FREE ( n -- ) {: slot:n :}
   0 slot CONN-NAMED !
   0 slot CONN-HAND !
   slot CONN-STALE @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE slot CONN-STALE !
   slot CONN-HELD @ MATCH nullable
      none OF ENDOF
      some OF FREE-TABLE ENDOF
   ;MATCH
   NULLABLE:NONE slot CONN-HELD !
   slot CONN-PREPARED {: mp:^ :}
   mp @ {: m:^ :}
   m NULL-PTR = if exit then
   HEAP:ALLOCATOR m BYTE-VIEW ALLOC:FREE
   NULL-PTR mp ! ;


\ CONNECT-START opens the entry once its PGconn is stored.
: FILL-CONN-SLOT ( n -- ) {: slot:n :}
   TASK:SELF-N slot CONN-OWNER!
   NULL-ARG slot DRAIN-LAST!
   0 slot CONN-TX!
   TIME:FOREVER MS>N slot BOUND!
   0 slot DIRTY!
   slot RESET-STAGED ;


\ A released entry's exchange reads `closed`, as a fresh entry's zero does,
\ and it holds no statement map, so the next connection's session starts with
\ none. The move out of flight comes before the cell empties, so its hint reads
\ the holder of the record the cell still holds.
: VACATE-CONN ( n -- ) {: slot:n :}
   slot ARENA-RELEASE
   slot PREPARED-FREE
   NULL-ARG slot CONN-PG!
   NULL-ARG slot DRAIN-LAST!
   construct exchange-event close slot MOVE-EXCHANGE
   slot CANCEL-DROP
   0 slot CONN-TX! ;


\ PG enters no entry by POOL:USE, so a retire's own use is the last: POOL gives
\ the entry back when the hit ends.
: RETIRE-CONN-SLOT ( n -- ) {: slot:n :}
   CONNS slot [: drop slot VACATE-CONN ;] [: ;] [: drop ;] POOL:RETIRE ;


\ Gives back a claimed entry never opened.
: RELEASE-CONN-SLOT ( n -- ) {: slot:n :}
   slot VACATE-CONN
   CONNS slot POOL:RELEASE ;


\ Opens a claimed entry once its PGresult, owner and connection are stored.
: FILL-RES-SLOT ( ^u8 n n -- n ) {: pg conn:n slot:n :}
   pg slot RES-PG!
   TASK:SELF-N slot RES-OWNER!
   conn slot RES-CONN!
   RESULTS slot POOL:OPEN {: h:n :}
   h slot RES-HANDLE !
   h ;


\ The owning connection is unset before the entry goes back to RESULTS, so a
\ CLOSE scanning for its own results never matches an entry another task has
\ claimed and not yet filled; a fresh entry's zero names no handle either.
: VACATE-RES ( n -- ) {: slot:n :}
   NULL-ARG slot RES-PG!
   NO-CONN slot RES-CONN!
   0 slot RES-OUTER!
   0 slot RES-SCOPED! ;


: RETIRE-RES-SLOT ( n -- ) {: slot:n :}
   RESULTS slot [: drop slot VACATE-RES ;] [: ;] [: drop ;] POOL:RETIRE ;


\ Gives back a claimed entry never opened.
: RELEASE-RES-SLOT ( n -- ) {: slot:n :}
   slot VACATE-RES
   RESULTS slot POOL:RELEASE ;


\ A scoped slot is retired only by its scope, which keeps the task's chain of
\ open scopes sound: a close under the body frees the PGresult and leaves the
\ slot to the scope, where every later read is E-CLEARED.
: DETACH-RES-SLOT ( n -- ) {: slot:n :}
   slot RES-PG@ LIB-CLEAR
   NULL-ARG slot RES-PG!
   NO-CONN slot RES-CONN! ;


\ A result of a closing connection: an open one is detached when scoped, else
\ cleared and retired; the one claimed for the statement in flight, never
\ opened, is given back.
: DROP-RESULT ( n -- ) {: n:n :}
   RESULTS n POOL:OPEN? 0= if n RELEASE-RES-SLOT exit then
   n RES-SCOPED@ 0<> if n DETACH-RES-SLOT exit then
   n RES-PG@ LIB-CLEAR
   n RES-HANDLE @ RETIRE-RES-SLOT ;


\ A pending statement gets no cancel here: CLOSE-SLOT cancels it first; ABANDON
\ never does, nor does ABANDON-SLOT on a bounded connection. A CANCEL another
\ task is sending goes on to its end, and that task frees the cancel object.
: FINISH-SLOT ( n -- )
   {: slot:n :}
   RESULTS POOL:BOUNDS ?do
      i RES-CONN@ slot = if i DROP-RESULT then
   loop
   slot DRAIN-LAST@ NULL-ADDR? 0= if slot DRAIN-LAST@ LIB-CLEAR then
   slot CONN-PG@ LIB-FINISH
   slot RETIRE-CONN-SLOT ;


: CLOSE-SLOT ( n -- n )
   {: slot:n :}
   slot [: ['] CANCEL-PENDING catch nip ;] [: slot FINISH-SLOT ;] finally ;


\ A close the caller did not ask for, made under another failure that stays
\ primary. A bounded connection gets no native cancel, which could block on an
\ unreachable server past the bound.
: ABANDON-SLOT ( n -- )
   {: slot:n :}
   slot BOUND@ >MS TIME:DEADLINE NO-DEADLINE <> if slot FINISH-SLOT exit then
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
   REJECTED-TEXT @ MATCH nullable
      none OF ENDOF
      some OF 0 VEC:RESIZE ENDOF
   ;MATCH ;

: OP-SLOT ( connection -- n )   OP-START CONN-SLOT ;


: REJECTED-DISPOSE ( -- )
   REJECTED-TEXT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE REJECTED-TEXT ! ;

: REJECTED-REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: REJECTED-DISPOSE ;] TASK:SELF TASK:AT-EXIT ;

\ The record's vector, made at its first read. The main task has no exit
\ chain: its vector lasts the process, held in user cells no build carries.
\ Elsewhere a rejected registration releases the vector, so a live vector
\ always has its release armed.
: REJECTED-VEC ( -- ^VEC:vector<u8> )
   REJECTED-TEXT @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v NULLABLE:SOME REJECTED-TEXT !
   [: REJECTED-REGISTER ;] catch {: code:n :}
   code 0<> if REJECTED-DISPOSE code throw then
   v ;

\ Appends a line to the record.
: REJECTED+ ( str -- ) {: s:str :}
   REJECTED-HOLD @ 0<> if exit then
   s STR:LEN 0= if exit then
   REJECTED-VEC {: v:^ :}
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
   REJECTED-VEC dup 0 VEC:RESIZE ;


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
   REJECTED-VEC VEC:BYTES SQLSTATE-IN REJECTED-STATE !
   REJECTED-VEC VEC:BYTES PG-PROGRESS:REJECTED ;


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
   REJECTED-TEXT @ MATCH nullable
      none OF false ENDOF
      some OF VEC:COUNT 0<> ENDOF
   ;MATCH ;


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
   HEAP:ALLOCATOR [type] cancel-rec ALLOC:NEW {: rec:^ :}
   slot CONN-PG@ LIB-CANCEL-CREATE {: cancel :}
   cancel NULL-ADDR? if
      HEAP:ALLOCATOR rec ALLOC:DELETE
      slot FINISH-SLOT E-CONNECT throw
   then
   cancel LIB-CANCEL-STATUS CONNECTION-BAD = if
      cancel LOG:WARN CANCEL-FAILED
      cancel LIB-CANCEL-FINISH
      HEAP:ALLOCATOR rec ALLOC:DELETE
      exit
   then
   cancel rec CANCEL-REC-CANCEL !
   rec FFI:>CELL slot CANCEL-CELL atomic! ;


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
      slot >CONNECTION PG-PROGRESS:CONNECTED exit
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
\ arrived, -1 at the copy's end, -2 on a failure. Its char** out-parameter
\ takes the row libpq allocated.
: NEXT-COPY-ROW ( n -- n ) {: slot:n :}
   slot CONN-PG@ slot CONN-COPY-ROW BYTE-VIEW 1 LIB-GET-COPY-DATA ;

: FREE-COPY-ROW ( n -- ) CONN-COPY-ROW @ LIB-FREEMEM ;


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
      \ A reply that breaks the protocol is an error result on a connection
      \ libpq has dropped; another PQgetResult would add to its message.
      slot CONN-PG@ LIB-STATUS CONNECTION-BAD = if slot CONN-LOST then
      slot CONN-PG@ LIB-IS-BUSY 0<> if slot AIO:READABLE WAITING exit then
   again ;


: POLL-SLOT ( n -- progress ) {: slot:n :}
   slot EXCHANGE@ CONNECTING? if slot POLL-CONNECT exit then
   slot EXCHANGE@ IN-FLIGHT? 0= if E-STATEMENT throw then
   slot POLL-QUERY ;


\ An operation's deadline on the monotonic clock, fixed when it starts so one
\ bound covers every wait the operation makes.
: OP-DEADLINE ( n -- n )
   BOUND@ >MS TIME:DEADLINE ;


: PASSED? ( n -- bool ) mono-ns <= ;


\ The flag says the operation has waited before: only its first wait may look
\ at a passed deadline, so a socket that stays ready cannot outlast the bound.
: WAIT-EVENT ( fd n n bool -- fd n n bool )
   {: socket:fd events:n deadline:n waited:bool :}
   waited deadline PASSED? and if E-DEADLINE throw then
   socket events deadline TIME:LEFT AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF deadline NO-DEADLINE = if E-EXEC else E-DEADLINE then throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH
   socket events deadline waited ;


\ Leaves a live connection mid-session for its owner, marked for a reset.
: LEAVE-OPEN ( n -- ) 1 swap DIRTY! ;


\ A failed wait leaves the protocol mid-exchange, its throw code n. A connection
\ still connecting closes; a wait past the connection's bound closes it with no
\ cancel, and the server ends the statement within the check interval; any
\ other, a halt included, is left open (LEAVE-OPEN). One libpq reports bad has
\ no socket, so WAITING closed it before any wait began.
: WAIT-FAILED ( n n -- ) {: slot:n code:n :}
   slot EXCHANGE@ CONNECTING? if slot ABANDON-SLOT exit then
   code E-DEADLINE = if slot FINISH-SLOT exit then
   slot LEAVE-OPEN ;


: WAIT-OR-ABANDON ( bool fd n n n -- )
   {: waited:bool socket:fd events:n slot:n deadline:n :}
   socket events deadline waited [: WAIT-EVENT ;] catch {: code:n :}
   2drop 2drop   \ WAIT-EVENT's cells, stale after a caught throw
   code 0<> if slot code WAIT-FAILED OP-START code throw then ;


\ Takes and answers whether the operation has waited.
: WAIT-PROGRESS ( bool n n -- bool progress )
   {: slot:n deadline:n :}
   begin
      slot POLL-SLOT MATCH progress
         waiting OF
            slot deadline WAIT-OR-ABANDON true
         ENDOF
         connected OF PG-PROGRESS:CONNECTED exit ENDOF
         completed OF PG-PROGRESS:COMPLETED exit ENDOF
         rejected OF PG-PROGRESS:REJECTED exit ENDOF
      ;MATCH
   again ;


\ One of an operation's several results, the flag as WAIT-PROGRESS's.
: WAIT-RESULT ( bool n n -- bool n )
   WAIT-PROGRESS MATCH progress
      completed OF RESULT>N ENDOF
      connected OF drop E-EXEC throw ENDOF
      rejected OF drop E-EXEC throw ENDOF
      waiting OF 2drop E-EXEC throw ENDOF
   ;MATCH ;


\ An operation's only result.
: WAIT-QUERY ( n n -- n )
   {: slot:n deadline:n :}
   false slot deadline WAIT-RESULT nip ;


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
: READABLE-WITHIN ( n ms -- bool )
   {: slot:n limit:ms :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot IDLE-LOST? drop E-LOST throw then
   socket >FD AIO:READABLE limit AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop true ENDOF
      timed-out OF false ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;


\ Readable bytes need not hold a notification (a notice, a parameter status, a
\ partial message), so the wait goes on until one arrives or the deadline.
: NOTIFY-WAIT ( n n [ str str -- ] -- bool )
   {: slot:n deadline:n act :}
   begin
      slot deadline TIME:LEFT READABLE-WITHIN if
         slot act TAKE-NOTIFIES if true exit then
      then
      deadline PASSED?
   until false ;


\ The result entry is claimed before libpq runs, so a claim that throws leaves
\ no PGresult nobody can clear.
: CLAIM-STATEMENT ( n -- n n n n n )
   {: slot:n :}
   slot PARAM-ARRAY CLAIM-RES-SLOT ;


\ A send libpq rejected is a transport failure: the connection goes with it,
\ and its close gives back the result entry ARM-QUERY tied to it.
: SEND-FAILED ( n -- ) {: slot:n :}
   construct exchange-event unsent slot MOVE-EXCHANGE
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
   sent 0= if slot SEND-FAILED then
   slot RESET-STAGED ;


: SCRIPT-START ( n str -- ) {: slot:n s:str :}
   slot IDLE-CHECK
   slot RESET-STAGED
   s slot ARENA-CSTR {: off:n :}
   CLAIM-RES-SLOT {: res:n :}
   slot res ARM-QUERY
   slot CONN-PG@ slot ARENA-BASE off + LIB-SEND-QUERY {: sent:n :}
   sent 0= if slot SEND-FAILED then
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
   sent 0= if slot SEND-FAILED then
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


: CELL-AT ( ^res-entry row col -- ^res-entry n n ) {: e r:row c:col :}
   r ROW>N {: ri:n :}
   c COL>N {: ci:n :}
   ri 0 < if E-COLUMN throw then
   ci 0 < if E-COLUMN throw then
   ri e RES-ENTRY-ROWS @ >= if E-COLUMN throw then
   ci e RES-ENTRY-COLS @ >= if E-COLUMN throw then
   e ri ci ;


\ The cell CELL-AT answered, its entry read without checking it again.
: VALUE$ ( ^res-entry n n -- str ) {: e ri:n ci:n :}
   e RES-ENTRY-PG @ {: res :}
   res ri ci LIB-GETVALUE
   res ri ci LIB-GETLENGTH >str ;


\ The cell CELL-AT answered, its entry read without checking it again.
: CELL-NULL? ( ^res-entry n n -- bool ) {: e ri:n ci:n :}
   e RES-ENTRY-PG @ ri ci LIB-GETISNULL 0 <> ;


: BINARY-COLUMN? ( ^res-entry n -- bool ) {: e ci:n :}
   e RES-ENTRY-PG @ ci LIB-FFORMAT BINARY-FORMAT = ;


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
   SCOPE-HEAD @ raw RES-OUTER!
   1 raw RES-SCOPED!
   raw SCOPE-HEAD !
   raw ;


\ PQclear of the NULL a close under the body left is a no-op.
: SCOPE-LEAVE ( -- )
   SCOPE-HEAD @ {: raw:n :}
   raw 0= if exit then
   raw RES-OUTER@ SCOPE-HEAD !
   raw RES-PG@ LIB-CLEAR
   raw RETIRE-RES-SLOT ;


: RUN-SCOPED ( R PG:result [ R PG:result -- S PG:result ] -- S )
   execute RESULT>N SCOPE-HEAD @ <> if E-HANDLE throw then ;


: RESULT-SCOPE ( R n [ R PG:result -- S PG:result ] -- S ) {: raw:n body :}
   raw SCOPE-ENTER N>RESULT body [: RUN-SCOPED ;] [: SCOPE-LEAVE ;] finally ;


: PEEK ( PG:result -- PG:result n )
   RESULT>N dup RESULT-SLOT swap N>RESULT swap ;


\ The entry of the result, for the column and cell readers.
: PEEK-ENTRY ( PG:result -- PG:result ^res-entry )
   RESULT>N dup RESULT-ENTRY swap N>RESULT swap ;


\ libpq's parse message can quote the conninfo's values, a password
\ among them, so a null message pointer asks it to build none.
: PARSE-CONNINFO ( ^u8 -- ^u8 )
   NULL-ARG LIB-CONNINFO-PARSE {: opts :}
   opts NULL-ADDR? if E-CONNECT throw then
   opts ;


\ Field cell field of entry idx of PQconninfoParse's array.
: OPTION-CELL ( ^u8 n n -- ^u8 ) {: opts idx:n field:n :}
   opts idx OPTION-CELLS * field + ptr-field @ ;

\ The val of the array's options entry, NULL when the conninfo states none;
\ the array ends at the entry whose keyword is NULL.
: OPTIONS-VAL ( ^u8 -- ^u8 ) {: opts :}
   0 begin
      opts over 0 OPTION-CELL NULL-ADDR? if drop NULL-ARG exit then
      opts over 0 OPTION-CELL CSTR$ s" options" STR:= if
         opts swap OPTION-VAL OPTION-CELL exit
      then
      1 +
   again ;


\ The options less the last backslash of an odd run that ends them: the server
\ drops that one, and staged it would escape the space after it.
: TRIM-ESCAPE$ ( str -- str ) {: s:str :}
   s STR:LEN begin
      dup 0 > if s STR:DATA over 1- + c@ [char] \ = else false then
   while 1- repeat
   {: start:n :}
   s STR:DATA s STR:LEN s STR:LEN start - 1 and - >str ;


\ The options libpq sends, as a C string; its offset. The conninfo's own come
\ first, then the client check, which a -c of the same setting among them gives
\ way to.
: STAGE-OPTIONS ( ^u8 n -- n ) {: val slot:n :}
   slot ARENA-U@ {: off:n :}
   val NULL-ADDR? 0= if
      val CSTR$ TRIM-ESCAPE$ slot ARENA-BYTES drop
      STR:SPACE slot ARENA-BYTE+
   then
   s" -c client_connection_check_interval=" slot ARENA-BYTES drop
   CHECK-MS slot ARENA-INT drop
   off ;


\ The conninfo at offset zero, then the options; their offset.
: STAGE-CONNINFO ( str n -- n ) {: s:str slot:n :}
   s slot ARENA-CSTR drop
   slot ARENA-BASE PARSE-CONNINFO {: opts :}
   [: opts OPTIONS-VAL slot STAGE-OPTIONS ;] [: opts LIB-CONNINFO-FREE ;] finally ;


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
\ overrides it; the options and the password come after, so they override the
\ conninfo's, the options holding the conninfo's own. It hands back its
\ inputs, so STAGE drops the same row whether it threw or not.
: STAGE-LOGIN ( str str n -- str str n ) {: s:str ps:str slot:n :}
   s slot STAGE-CONNINFO {: ov:n :}
   s" options" slot ARENA-CSTR {: ok:n :}
   s" keepalives_idle" IDLE-S slot STAGE-SETTING {: k0:n v0:n :}
   s" keepalives_interval" PROBE-S slot STAGE-SETTING
   {: k1:n v1:n :}
   s" keepalives_count" PROBES slot STAGE-SETTING {: k2:n v2:n :}
   s" tcp_user_timeout" USER-TIMEOUT-MS slot STAGE-SETTING
   {: k3:n v3:n :}
   s" dbname" slot ARENA-CSTR {: db:n :}
   s" password" slot ARENA-CSTR {: key:n :}
   ps slot ARENA-CSTR {: pw:n :}
   slot LOGIN-RESERVE {: off:n :}
   slot off 0 k0 v0 LOGIN-PAIR!
   slot off 1 k1 v1 LOGIN-PAIR!
   slot off 2 k2 v2 LOGIN-PAIR!
   slot off 3 k3 v3 LOGIN-PAIR!
   slot off 4 db 0 LOGIN-PAIR!
   slot off 5 ok ov LOGIN-PAIR!
   slot off 6 key pw LOGIN-PAIR!
   slot off LOGIN-END!
   s ps slot ;


: LOGIN-ARRAYS ( n -- ^u8 ^u8 ) {: slot:n :}
   slot ARENA-BASE slot ARENA-U@ + {: end :}
   end LOGIN-N 2 * cells - end LOGIN-N cells - ;


\ Stages the conninfo, the options and the login; a failure frees the slot.
: STAGE ( str str n -- )
   {: s:str ps:str slot:n :}
   s ps slot [: STAGE-LOGIN ;] catch {: code:n :}
   drop drop drop
   code 0<> if slot RELEASE-CONN-SLOT code throw then ;


public

\ CONNECT-START hands back an attempt owned by the calling task. An attempt
\ libpq rejects at once is rejected at AWAIT. A rejection's text, like a
\ result's report, has no final newline; it is PG:REJECTED$'s, so it stays
\ readable until the same task's next operation or failure.
\ A conninfo libpq cannot parse throws E-CONNECT and keeps no text.
\ The password never goes through that parse. An empty one is ignored,
\ leaving the conninfo's or libpq's default; any other overrides both.
\ Over TCP a dead link is found within about 30 s on Linux, an idle one within
\ about a minute elsewhere; liveness settings the conninfo itself states win.
\ The session checks every CHECK-MS, while a statement runs, that its client is
\ still there (client_connection_check_interval), so a statement whose client
\ closed its socket or exited ends within about a second. The check needs
\ PostgreSQL 14 on Linux or 15 on another Unix; a server that cannot check
\ rejects the connection. The setting follows the options the conninfo states,
\ so it wins over theirs and keeps the rest. Options a service file or
\ PGOPTIONS holds are never sent: libpq reads them only for unset options, and
\ these are always set.
: CONNECT-START ( str str -- connection )
   {: s:str ps:str :}
   OP-START
   NOTICE TASK:CALLER-CONTEXT FFI-CB:ENTRY {: proc:n :}
   CLAIM-CONN-SLOT {: n:n :}
   n FILL-CONN-SLOT
   s ps n STAGE
   n LOGIN-ARRAYS 1 LIB-CONNECT-START-PARAMS {: pg :}
   n ARENA-RELEASE
   pg NULL-ADDR? if n RELEASE-CONN-SLOT E-CONNECT throw then
   \ PQconnectStartParams reads nothing: no notice comes before the processor.
   pg proc n CONN-EXCHANGE BYTE-VIEW LIB-SET-NOTICE-PROCESSOR drop
   pg n CONN-PG!
   CONNS n POOL:OPEN {: slot:n :}
   \ Verbose while connecting, so a rejection's text states its SQLSTATE.
   pg ERRORS-VERBOSE LIB-SET-ERROR-VERBOSITY drop
   pg LIB-STATUS CONNECTION-BAD <> if
      pg 1 LIB-SET-NONBLOCKING 0<> if
         slot ABANDON-SLOT
         E-CONNECT throw
      then
   then
   construct exchange-event open slot MOVE-EXCHANGE
   slot >CONNECTION ;


: AWAIT ( connection -- progress )
   CONN-SLOT {: slot:n :}
   false slot NO-DEADLINE WAIT-PROGRESS nip ;


\ A task retaining a CONNECT-START handle may need to clean it up after AWAIT
\ retired it internally.
: LIVE? ( connection -- bool ) {: handle:connection :}
   handle CONNECTION>N {: raw:n :}
   raw CONN-FOUND? 0= if false exit then
   raw CONN-OWNER@ TASK:SELF-N <> if E-HANDLE throw then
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


\ BACKEND-PID answers the id of the server process serving the connection, as
\ pg_backend_pid() answers in it, from what libpq kept at connect, so it sends
\ nothing. It is 0 once libpq has found the connection broken.
: BACKEND-PID ( connection -- n )
   CONN-SLOT CONN-PG@ LIB-BACKEND-PID ;


\ True when what has arrived ends the connection, which it then closes; it never
\ waits and leaves notifications it reads for NOTIFIED? or NOTIFIED.
: ENDED? ( connection -- bool )
   OP-SLOT {: slot:n :}
   slot IDLE-CHECK
   begin slot 0 >MS READABLE-WITHIN while
      slot IDLE-LOST? if true exit then
   repeat
   false ;


\ CLOSE cancels pending SQL, clears owned results and retires the handle even
\ when dispatch failed. PostgreSQL drops a cancel that comes before the backend
\ has read the statement, so the cancel goes again each CANCEL-REPEAT-MS until
\ the statement has ended and its results are read and dropped, a COPY has
\ begun or the connection is lost: CLOSE waits as long as the statement runs
\ past the cancel, and ABANDON is the close that does not wait. A statement
\ libpq has not finished sending gets one cancel, and the close cuts it off.
\ Each dispatch may block up to the connection's connect_timeout (with none
\ set, PG imposes no deadline). It cannot undo SQL already completed; idle and
\ connecting handles send none. An explicit close reports a failed dispatch or
\ wait after cleanup; an internal close during AWAIT keeps the original
\ wait/transport exception.
: CLOSE ( connection -- ) {: handle:connection :}
   handle CONN-SLOT {: slot:n :}
   slot [: CANCEL-PENDING drop ;] [: slot FINISH-SLOT ;] finally ;


\ ABANDON closes without the cancel and without waiting on the network: the
\ pending statement, if any, runs on the server until it ends or its backend
\ finds the client gone, within about a second (CONNECT-START). For a cleanup
\ under HALT or a failure that must not wait on the server, whatever the
\ connection's bound.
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
: CANCEL-WAIT ( bool ^u8 n n -- )
   {: waited:bool cancel events:n deadline:n :}
   cancel LIB-CANCEL-SOCKET {: socket:n :}
   socket 0 < if cancel LOG:ERROR CANCEL-FAILED E-EXEC throw then
   socket >FD events deadline waited WAIT-EVENT 2drop 2drop ;


\ Drives a started cancel to its end. libpq asks for writable readiness before
\ the first poll.
: CANCEL-DRIVE ( ^u8 n -- ) {: cancel deadline:n :}
   false AIO:WRITABLE
   begin dup 0<> while
      cancel swap deadline CANCEL-WAIT
      true cancel CANCEL-NEXT
   repeat 2drop ;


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
   mono-ns CANCEL-REPEAT-MS @ TIME:NS-PER-MS * + {: next:n :}
   next deadline min ;


\ Waits until the owner's socket turns readable or the time `at`; a halt
\ ends the task here.
: SOCKET-PARK ( n n -- ) {: slot:n at:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot CONN-LOST then
   socket >FD AIO:READABLE at TIME:LEFT AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;


\ Parks until `at`, ended early by MOVE-EXCHANGE's hint once the statement
\ leaves flight, or by its socket turning readable for the owner's own CANCEL; a halt ends the task here.
: PARK ( connection n n bool n -- bool )
   {: handle:connection slot:n armed:n own:bool at:n :}
   own if
      begin
         slot at SOCKET-PARK
         handle slot armed own HELD-ENDED? if true exit then
      at PASSED? until
      false exit
   then
   begin at TASK:WAIT-UNTIL while
      0 TASK:HALT-UNWIND
      handle slot armed own HELD-ENDED? if true exit then
   repeat
   handle slot armed own HELD-ENDED? ;


: PARK-STEP ( connection n n bool n -- hold )
   {: handle:connection slot:n armed:n own:bool deadline:n :}
   handle slot armed own deadline NEXT-DISPATCH PARK if HOLD-ENDED exit then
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


\ Holds until the pending statement ends, for the owner until its first result
\ arrives. A cancel crossing the statement's end may stop the owner's next one.
\ A connection takes one CANCEL at a time: one made while another task's holds
\ the connection does nothing, so callers that may overlap take turns.
: CANCEL ( connection ms -- ) {: handle:connection bound:ms :}
   bound TIME:DEADLINE {: deadline:n :}
   handle NAMED-SLOT {: slot:n :}
   slot NO-CONN = if exit then
   slot CANCEL-TAKE {: held:n :}
   held 0= if exit then
   slot CONN-ARMED atomic@ {: armed:n :}
   slot CONN-OWNER@ TASK:SELF-N = {: own:bool :}
   SELF-NAME held HOLDER atomic!
   [: handle slot armed own held deadline HOLD-STATEMENT ;]
   [: 0 held HOLDER atomic! held slot CANCEL-GIVE ;] finally ;


\ Empties the list (TEXT+, TYPED+, INT+, NULL+, BINARY+ and F64+ append $1, $2,
\ ...) and sets the result form to text; an unsent call taking them keeps both.
: PARAMS ( connection -- )
   CONN-SLOT dup IDLE-CHECK RESET-STAGED ;


\ BINARY-RESULT, staged after PARAMS as TEXT+ is, makes the connection's next
\ SEND or WITH-RESULT ask for its result in binary form. PARAMS, every
\ statement that goes out and every word that drops a staged list set the form
\ back to text; a transaction's verbs leave it staged. TEXT$ then gives each
\ value's binary form: a bytea's bytes and a text's bytes as they are, an
\ integer's big-endian bytes. INT and pg-rows.f's typed readers of it are
\ E-TYPE.
: BINARY-RESULT ( connection -- )
   CONN-SLOT {: slot:n :}
   slot IDLE-CHECK
   BINARY-FORMAT slot FORMAT! ;


\ Stages the text as a parameter of pg_type OID n (25 text, 3802 jsonb): a
\ sent statement need not cast or use it.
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

: PREPARED-PREFIX ( -- str )   s" hb" ;


\ A statement's identity, staged as one key: its parameter count k and each
\ parameter's type OID, u32s whose OIDs are the Parse's paramTypes, then its
\ text. The count fixes where the text starts, so two statements share no key.
\ The caller writes the k OIDs from the offset answered plus INT-BYTES.
: KEY-ROOM ( str n n -- n n ) {: s:str k:n slot:n :}
   k 1 + INT-BYTES * {: head:n :}
   head s STR:LEN + {: len:n :}
   len slot ARENA-ALIGNED {: off:n :}
   k slot ARENA-BASE off + LE:U32!
   s STR:DATA slot ARENA-BASE off + head + s STR:LEN BYTE-COPY
   off len ;


: KEY$ ( n n n -- str ) {: slot:n off:n len:n :}
   slot ARENA-BASE off + len >str ;


\ The session's table of held statements, made at its first.
: TABLE ( n -- ^VEC:vector<held-entry> ) {: slot:n :}
   slot CONN-HELD @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] held-entry VEC:NEW
   dup NULLABLE:SOME slot CONN-HELD ! ;


\ The place in the table of the statement under key, if the session holds it.
: HELD-AT ( n str -- option<n> ) {: slot:n key:str :}
   slot CONN-PREPARED @ {: m:^ :}
   m NULL-PTR = if OPTION:NONE exit then
   m key MAP:GET ;


: TABLE-AT ( n n -- ^held-entry ) {: slot:n at:n :}   slot TABLE at VEC:AT ;


\ Room for one more statement in the map and the table.
: HELD-ROOM ( n -- ) {: slot:n :}
   slot CONN-PREPARED HEAP:ALLOCATOR MAP:ROOM
   slot TABLE dup VEC:COUNT 1 + VEC:RESERVE ;


\ The key's bytes on the heap, for the map to own.
: COPY-KEY ( str -- str ) {: key:str :}
   HEAP:ALLOCATOR key STR:LEN ALLOC:BYTES {: p len:n :}
   key STR:DATA p len BYTE-COPY
   p len >str ;


\ Records the statement under its owned key, in the room HELD-ROOM made.
: ADD-HELD ( n str n n -- ) {: slot:n owned:str num:n used:n :}
   slot TABLE {: t :}
   t VEC:COUNT {: at:n :}
   t VEC:PUSH {: k :}
   owned k HELD-ENTRY-KEY !
   num k HELD-ENTRY-NUM !
   used k HELD-ENTRY-USED !
   at slot CONN-PREPARED @ owned MAP:SET ;


\ The statement under key leaves the map and the table, the table's last
\ moving into its place, and its key is freed.
: FORGET-HELD ( n str -- ) {: slot:n key:str :}
   slot key HELD-AT MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH
   {: at:n :}
   slot TABLE {: t :}
   t at VEC:AT HELD-ENTRY-KEY @ {: owned:str :}
   slot CONN-PREPARED @ owned MAP:REMOVE drop
   t VEC:COUNT 1 - {: last:n :}
   at last < if
      t last VEC:AT @ t at VEC:AT !
      at slot CONN-PREPARED @ t at VEC:AT HELD-ENTRY-KEY @ MAP:SET
   then
   t last VEC:RESIZE
   owned FREE-KEY ;


\ The session's stale names with room for one more: a flight reads one
\ failure at most, so turning its statement stale allocates nothing.
: STALE-LIST ( n -- ^VEC:vector<n> ) {: slot:n :}
   slot CONN-STALE @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] n VEC:NEW
         dup NULLABLE:SOME slot CONN-STALE !
      ENDOF
      some OF ENDOF
   ;MATCH
   dup dup VEC:COUNT 1 + VEC:RESERVE ;


\ The held statement numbered num leaves the map, its name stale.
: STALE-HELD ( n n -- ) {: slot:n num:n :}
   slot TABLE {: t :}
   t VEC:COUNT 0 ?do
      t i VEC:AT {: k :}
      k HELD-ENTRY-NUM @ num = if
         num  slot STALE-LIST VEC:PUSH !
         slot k HELD-ENTRY-KEY @ FORGET-HELD
         unloop exit
      then
   loop ;


\ The stale name numbered num leaves the list, its last moving into its place.
: UNSTALE ( n n -- ) {: slot:n num:n :}
   slot STALE-LIST {: z :}
   z VEC:COUNT 1 - {: last:n :}
   z VEC:COUNT 0 ?do
      z i VEC:AT @ num = if
         z last VEC:AT @ z i VEC:AT !
         z last VEC:RESIZE
         unloop exit
      then
   loop ;


\ The next name's number: a name the session gave is never given again.
: NEW-NUMBER ( n -- n ) {: slot:n :}
   slot CONN-NAMED @ 1 + dup slot CONN-NAMED ! ;


\ The statement's name, PREPARED-PREFIX then its number, as a C string; its
\ offset.
: STAGE-NAME ( n n -- n ) {: num:n slot:n :}
   PREPARED-PREFIX slot ARENA-BYTES
   num slot ARENA-INT drop ;


\ What an entry sends; `name` is its statement name's arena offset. A Parse
\ is `fresh` while the flight owns its key, `parse` once the session does.
ENUM request
   VARIANT query FIELD idx n ;VARIANT
   VARIANT fresh FIELD idx n FIELD key str FIELD num n FIELD name n ;VARIANT
   VARIANT parse FIELD idx n FIELD key str FIELD name n ;VARIANT
   VARIANT bind FIELD idx n FIELD num n FIELD name n ;VARIANT
   VARIANT close FIELD key str FIELD name n ;VARIANT
   VARIANT stale FIELD num n FIELD name n ;VARIANT
;ENUM

\ A pipeline entry staged in the arena, by offsets: its text, the first of its
\ parameters in the pipe's offsets, its pointer and type arrays, and the
\ result slot reserved for it, NO-RES once handed to the body.
STRUCTURE staged DERIVE addr
   FIELD sql n
   FIELD count n
   FIELD first n
   FIELD ptrs n
   FIELD oids n
   FIELD res n
   FIELD request request
;STRUCTURE

\ `preparing` until pipeline mode is asked for, `piped` until the Sync's result
\ has come and pipeline mode is left, `synced` while results are handed over.
ENUM pipe-phase preparing piped synced ;ENUM

\ One pipeline: its entries are `front`'s, then `staged`'s. `parses` maps the
\ key of each Parse a prepared pipeline stages to its number, read only while
\ staging. `head` is the entry whose results are read next; `failed` the first
\ failure's entry, the count for the Sync's, or NO-FAILURE.
STRUCTURE pipe DERIVE addr
   FIELD handle connection
   FIELD slot n
   FIELD deadline n
   FIELD waited bool
   FIELD front nullable<VEC:vector<staged>>
   FIELD staged nullable<VEC:vector<staged>>
   FIELD parses nullable<n>
   FIELD offsets ^VEC:vector<n>
   FIELD head n
   FIELD failed n
   FIELD phase pipe-phase
;STRUCTURE

-1 constant NO-FAILURE


\ The pipe's statements as PIPE-RESERVE made them; a read before it makes
\ an empty vector.
: STAGED-VEC ( ^pipe -- ^VEC:vector<staged> ) {: p :}
   p PIPE-STAGED @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] staged VEC:NEW
   dup NULLABLE:SOME p PIPE-STAGED ! ;

\ The Closes a prepared pipeline sends first.
: FRONT-VEC ( ^pipe -- ^VEC:vector<staged> ) {: p :}
   p PIPE-FRONT @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] staged VEC:NEW
   dup NULLABLE:SOME p PIPE-FRONT ! ;

: FRONT-COUNT ( ^pipe -- n )
   PIPE-FRONT @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;

: PIPE-ENTRY ( ^pipe n -- ^staged ) {: p idx:n :}
   p FRONT-COUNT {: k:n :}
   idx k < if p FRONT-VEC idx VEC:AT exit then
   p STAGED-VEC idx k - VEC:AT ;

: PIPE-COUNT ( ^pipe -- n ) {: p :}   p STAGED-VEC VEC:COUNT p FRONT-COUNT + ;


\ Every slot is claimed before any statement is staged or sent.
: PIPE-RESERVE ( ^pipe n -- ) {: p k:n :}
   HEAP:ALLOCATOR k [type] staged VEC:NEW NULLABLE:SOME p PIPE-STAGED !
   k 0 ?do NO-RES p i PIPE-ENTRY STAGED-RES ! loop
   k 0 ?do i REQUEST-QUERY p i PIPE-ENTRY STAGED-REQUEST ! loop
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
: PIPE-BEGIN ( ^pipe connection -- ) {: p handle:connection :}
   handle OP-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot RESET-STAGED
   slot OP-DEADLINE p PIPE-DEADLINE !
   slot p PIPE-SLOT !
   handle p PIPE-HANDLE ! ;


: PIPE-OPEN ( ^pipe connection ^VEC:vector<statement> -- )
   {: p handle:connection v :}
   p handle PIPE-BEGIN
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


: SEND-UNNAMED ( n ^pipe ^staged -- ) {: idx:n p st :}
   p PIPE-SLOT @ {: slot:n :}
   st STAGED-COUNT @ {: k:n :}
   slot CONN-PG@ slot ARENA-BASE st STAGED-SQL @ + k
   slot st STAGED-OIDS @ k ARRAY-ARG
   slot st STAGED-PTRS @ k ARRAY-ARG
   NULL-ARG NULL-ARG TEXT-RESULT LIB-SEND-QUERY-PARAMS
   0= if slot PIPE-LOST then ;


\ The statement goes into the session's map and table as its Parse goes out,
\ its key now the session's; the entry is a `parse` from then on.
: SEND-PREPARE ( n str n n ^pipe ^staged -- )
   {: idx:n owned:str num:n name:n p st :}
   p PIPE-SLOT @ {: slot:n :}
   slot HELD-ROOM
   slot owned num TIME:MONO-NS ADD-HELD
   idx owned name REQUEST-PARSE st STAGED-REQUEST !
   st STAGED-COUNT @ {: k:n :}
   slot ARENA-BASE {: base :}
   slot CONN-PG@ base name + base st STAGED-SQL @ + k
   slot st STAGED-OIDS @ k ARRAY-ARG
   LIB-SEND-PREPARE 0= if slot PIPE-LOST then ;


: SEND-EXECUTE ( n n n ^pipe ^staged -- ) {: idx:n num:n name:n p st :}
   p PIPE-SLOT @ {: slot:n :}
   st STAGED-COUNT @ {: k:n :}
   slot CONN-PG@ slot ARENA-BASE name + k
   slot st STAGED-PTRS @ k ARRAY-ARG
   NULL-ARG NULL-ARG TEXT-RESULT LIB-SEND-QUERY-PREPARED
   0= if slot PIPE-LOST then ;


: SEND-CLOSE ( n ^pipe -- ) {: name:n p :}
   p PIPE-SLOT @ {: slot:n :}
   slot CONN-PG@ slot ARENA-BASE name + LIB-SEND-CLOSE-PREPARED
   0= if slot PIPE-LOST then ;


\ A `parse` entry is sent once, as the `fresh` one it was staged as.
: SEND-ONE ( ^pipe ^staged -- ) {: p st :}
   st STAGED-REQUEST @ MATCH request
      query OF p st SEND-UNNAMED ENDOF
      fresh OF p st SEND-PREPARE ENDOF
      parse OF {: idx:n key:str name:n :} ENDOF
      bind OF p st SEND-EXECUTE ENDOF
      close OF {: key:str name:n :} name p SEND-CLOSE ENDOF
      stale OF {: num:n name:n :} name p SEND-CLOSE ENDOF
   ;MATCH ;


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
\ failed wait leaves, an expiry included, with no cancel.
: PIPE-WAIT ( ^pipe n -- ) {: p events:n :}
   p PIPE-SLOT @ {: slot:n :}
   slot CONN-PG@ LIB-SOCKET {: socket:n :}
   socket 0 < if slot PIPE-LOST then
   socket >FD events p PIPE-DEADLINE @ p PIPE-WAITED @
   WAIT-EVENT 2drop 2drop
   true p PIPE-WAITED ! ;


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


\ Where entry idx's failure comes from for the caller: its statement, or the
\ Sync for a Close's, which no statement reports.
: FAILED-ORIGIN ( ^pipe n -- origin )
   PIPE-ENTRY STAGED-REQUEST @ MATCH request
      query OF PG-ORIGIN:STATEMENT ENDOF
      fresh OF {: idx:n key:str num:n name:n :} idx PG-ORIGIN:STATEMENT ENDOF
      parse OF {: idx:n key:str name:n :} idx PG-ORIGIN:STATEMENT ENDOF
      bind OF {: idx:n num:n name:n :} idx PG-ORIGIN:STATEMENT ENDOF
      close OF {: key:str name:n :} PG-ORIGIN:SYNC ENDOF
      stale OF {: num:n name:n :} PG-ORIGIN:SYNC ENDOF
   ;MATCH ;


\ Hands entry idx's result when it answers a statement: a Parse's or a
\ Close's result reaches the body only as a failure.
: HAND-ANSWER ( R ^pipe n [ R origin PG:result -- R PG:result ] -- R )
   {: p idx:n body :}
   p idx PIPE-ENTRY STAGED-REQUEST @ MATCH request
      query OF {: at:n :} p idx at PG-ORIGIN:STATEMENT body HAND ENDOF
      fresh OF {: at:n key:str num:n name:n :} ENDOF
      parse OF {: at:n key:str name:n :} ENDOF
      bind OF {: at:n num:n name:n :} p idx at PG-ORIGIN:STATEMENT body HAND ENDOF
      close OF {: key:str name:n :} ENDOF
      stale OF {: num:n name:n :} ENDOF
   ;MATCH ;


: DELIVER ( R ^pipe [ R origin PG:result -- R PG:result ] -- R )
   {: p body :}
   p PIPE-COUNT {: k:n :}
   p PIPE-FAILED @ {: failed:n :}
   failed k = if p k 1- PG-ORIGIN:SYNC body HAND exit then
   failed NO-FAILURE <> if
      p failed  p failed FAILED-ORIGIN  body HAND exit
   then
   k 0 ?do p i body HAND-ANSWER loop ;


\ Entry idx's transition, as the header states it; only the first failure
\ turns a Bind stale, so a skipped one stays held.
: SETTLE-ONE ( ^pipe n -- ) {: p idx:n :}
   p PIPE-SLOT @ {: slot:n :}
   p idx PIPE-ENTRY {: st :}
   st STAGED-RES @ RESULT-STATUS PGRES-COMMAND-OK = {: ok:bool :}
   idx p PIPE-FAILED @ = {: failed:bool :}
   st STAGED-REQUEST @ MATCH request
      query OF {: at:n :} ENDOF
      fresh OF {: at:n key:str num:n name:n :} ENDOF
      parse OF {: at:n key:str name:n :} ok 0= if slot key FORGET-HELD then ENDOF
      bind OF {: at:n num:n name:n :} failed if slot num STALE-HELD then ENDOF
      close OF {: key:str name:n :} ok if slot key FORGET-HELD then ENDOF
      stale OF {: num:n name:n :} ok if slot num UNSTALE then ENDOF
   ;MATCH ;


\ Runs before the body, so a body that throws or runs a flight of its own
\ finds the map and the stale names settled.
: SETTLE ( ^pipe -- ) {: p :}
   p PIPE-COUNT 0 ?do p i SETTLE-ONE loop ;


\ The keys of the Parses never sent, which the flight still owns.
: FREE-FRESH ( ^pipe -- ) {: p :}
   p PIPE-STAGED @ MATCH nullable
      none OF exit ENDOF
      some OF drop ENDOF
   ;MATCH
   p PIPE-COUNT 0 ?do
      p i PIPE-ENTRY STAGED-REQUEST @ MATCH request
         query OF {: at:n :} ENDOF
         fresh OF {: at:n key:str num:n name:n :} key FREE-KEY ENDOF
         parse OF {: at:n key:str name:n :} ENDOF
         bind OF {: at:n num:n name:n :} ENDOF
         close OF {: key:str name:n :} ENDOF
         stale OF {: num:n name:n :} ENDOF
      ;MATCH
   loop ;


: RETIRE-RESERVED ( ^pipe -- ) {: p :}
   p PIPE-STAGED @ MATCH nullable
      none OF exit ENDOF
      some OF drop ENDOF
   ;MATCH
   p PIPE-COUNT 0 ?do
      p i PIPE-ENTRY STAGED-RES @ {: res:n :}
      res NO-RES <> if res RES-PG@ LIB-CLEAR res RELEASE-RES-SLOT then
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
   p FREE-FRESH
   p PIPE-PARSES @ MATCH nullable
      none OF ENDOF
      some OF HEAP:ALLOCATOR swap BYTE-VIEW ALLOC:FREE ENDOF
   ;MATCH
   p PIPE-FRONT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   p PIPE-STAGED @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   p PIPE-OFFSETS @ VEC:DELETE ;


\ open stages the pipe's entries.
: RUN-PIPE
   ( R ^pipe [ ^pipe -- ] [ R origin PG:result -- R PG:result ] -- R )
   {: p open body :}
   NO-FAILURE p PIPE-FAILED !
   false p PIPE-WAITED !
   [: p open execute
      p PIPE-COUNT 0<> if
         p PIPE-SEND
         p p NEXT-HEAD DRAIN-PIPE
         p SETTLE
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
   [type] pipe [: [: handle v PIPE-OPEN ;] body RUN-PIPE ;] MEM:WITH-RECORD ;


private

: KEY-OID ( parameter ^u8 -- ) {: prm:parameter dst :}
   prm PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
   oid dst LE:U32! ;


\ Statement s's key, as KEY-ROOM lays one out: its offset and length.
: STATEMENT-KEY ( n statement -- n n ) {: slot:n s:statement :}
   s PG-STATEMENT:UNMAKE {: sql:str params :}
   sql params VEC:COUNT slot KEY-ROOM {: off:n len:n :}
   params VEC:COUNT 0 ?do
      params i VEC:AT @  slot ARENA-BASE off + i 1 + INT-BYTES * +  KEY-OID
   loop
   off len ;


\ A new entry sending r, its result slot claimed once v holds it.
: PUSH-ENTRY ( ^VEC:vector<staged> request -- ) {: v r:request :}
   v VEC:PUSH {: st :}
   NO-RES st STAGED-RES !
   r st STAGED-REQUEST !
   CLAIM-RES-SLOT st STAGED-RES ! ;


\ A new entry sending r, in the room PREPARED-OPEN made: its index.
: PIPE-PUSH ( ^pipe request -- n ) {: p r:request :}
   p PIPE-COUNT  p STAGED-VEC r PUSH-ENTRY ;


: FRONT-PUSH ( ^pipe request -- ) {: p r:request :}
   p FRONT-VEC r PUSH-ENTRY ;


\ The held statement at its place, its last use now: its number.
: STAMP ( n n n -- n ) {: slot:n at:n now:n :}
   slot at TABLE-AT {: k :}
   now k HELD-ENTRY-USED !
   k HELD-ENTRY-NUM @ ;


: BIND-STAGE ( n n ^pipe n n statement -- n )
   {: num:n name:n p first:n idx:n s:statement :}
   p  idx num name REQUEST-BIND  PIPE-PUSH {: at:n :}
   p first at s STAGE-ONE ;


\ A Bind of statement num, which the session holds or the flight parses.
: HELD-STAGE ( n ^pipe n n statement -- n )
   {: num:n p first:n idx:n s:statement :}
   num  num p PIPE-SLOT @ STAGE-NAME  p first idx s BIND-STAGE ;


\ The Parse's entry, before the Bind's, sends the Bind's text and types; the
\ flight's parses map records its key, owned by the entry until it is sent.
: FRESH-STAGE ( ^n n n ^pipe n n statement -- n )
   {: m:^ off:n len:n p first:n idx:n s:statement :}
   p PIPE-SLOT @ {: slot:n :}
   slot NEW-NUMBER {: num:n :}
   num slot STAGE-NAME {: name:n :}
   slot off len KEY$ COPY-KEY {: owned:str :}
   p  idx owned num name REQUEST-FRESH  PIPE-PUSH {: at:n :}
   num m owned MAP:SET
   num name p first idx s BIND-STAGE {: next:n :}
   p at PIPE-ENTRY {: pe :}
   pe STAGED-RES @ {: res:n :}
   p at 1 + PIPE-ENTRY @ pe !
   res pe STAGED-RES !
   idx owned num name REQUEST-FRESH pe STAGED-REQUEST !
   next ;


\ Stages statement idx as STAGE-ONE does; a text the session does not hold
\ is found among the flight's Parses by one lookup in m.
: PREPARED-STAGE ( ^n ^pipe n n statement n -- n )
   {: m:^ p first:n idx:n s:statement now:n :}
   p PIPE-SLOT @ {: slot:n :}
   slot s STATEMENT-KEY {: off:n len:n :}
   slot  slot off len KEY$  HELD-AT MATCH option
      some OF slot swap now STAMP p first idx s HELD-STAGE exit ENDOF
      none OF ENDOF
   ;MATCH
   m  slot off len KEY$  MAP:GET MATCH option
      some OF p first idx s HELD-STAGE exit ENDOF
      none OF ENDOF
   ;MATCH
   m off len p first idx s FRESH-STAGE ;


\ The held statement at the hand, unused for over bound before now, gets a
\ Close at the flight's front; the hand moves on.
: SWEPT ( ^pipe ms n -- ) {: p bound:ms now:n :}
   p PIPE-SLOT @ {: slot:n :}
   slot TABLE {: t :}
   slot CONN-HAND @ t VEC:COUNT >= if 0 slot CONN-HAND ! then
   slot CONN-HAND @ {: at:n :}
   at 1 + slot CONN-HAND !
   t at VEC:AT {: k :}
   now k HELD-ENTRY-USED @ - TIME:NS-PER-MS /  bound MS>N 0 max  <= if exit then
   k HELD-ENTRY-NUM @ slot STAGE-NAME {: name:n :}
   p  k HELD-ENTRY-KEY @ name REQUEST-CLOSE  FRONT-PUSH ;


\ Examines two held statements per Parse, none of them twice.
: SWEEP ( ^pipe ms n n -- ) {: p bound:ms now:n parses:n :}
   p PIPE-SLOT @ TABLE VEC:COUNT parses 2 * min 0 ?do p bound now SWEPT loop ;


\ A Close at the flight's front of each of the session's stale names.
: STALE-CLOSES ( ^pipe ^VEC:vector<n> -- ) {: p z :}
   p PIPE-SLOT @ {: slot:n :}
   z VEC:COUNT 0 ?do
      z i VEC:AT @ {: num:n :}
      p  num  num slot STAGE-NAME  REQUEST-STALE  FRONT-PUSH
   loop ;


\ A flight with statements sends the stale names' Closes before the staging
\ and the sweep's after it, so the indices staging reads stay put.
: PREPARED-OPEN ( ^pipe connection ^VEC:vector<statement> ms -- )
   {: p handle:connection v bound:ms :}
   p handle PIPE-BEGIN
   p PIPE-SLOT @ STALE-LIST {: z :}
   v VEC:COUNT {: k:n :}
   HEAP:ALLOCATOR 0 [type] staged VEC:NEW
   dup NULLABLE:SOME p PIPE-STAGED !
   k 2 * VEC:RESERVE
   HEAP:ALLOCATOR v PARAM-TOTAL [type] n VEC:NEW p PIPE-OFFSETS !
   HEAP:ALLOCATOR k 1 max 2 * >COUNT MAP:IN {: m:^ :}
   m NULLABLE:SOME p PIPE-PARSES !
   k 0<> if p z STALE-CLOSES then
   TIME:MONO-NS {: now:n :}
   0 k 0 ?do m p rot i v i VEC:AT @ now PREPARED-STAGE loop drop
   p bound now p STAGED-VEC VEC:COUNT k - SWEEP ;

public

: WITH-PREPARED-PIPELINE
   ( R connection ^VEC:vector<statement> ms
     [ R origin PG:result -- R PG:result ] -- R )
   {: handle:connection v bound:ms body :}
   [type] pipe [: [: handle v bound PREPARED-OPEN ;] body RUN-PIPE ;]
   MEM:WITH-RECORD ;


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


\ Bounds the whole wait of each later operation from its start, but not CONNECT,
\ AWAIT or the NOTIFIED words. An expiry closes the connection and sends no
\ cancel; the server ends the statement within the check interval.
: DEADLINE! ( connection ms -- )
   {: handle:connection bound:ms :}
   handle CONN-SLOT {: slot:n :}
   bound MS>N slot BOUND! ;


: DEADLINE@ ( connection -- ms )
   {: handle:connection :}
   handle CONN-SLOT BOUND@ >MS ;


private

: WAIT-NOTIFIES ( connection ms [ str str -- ] -- bool )
   {: handle:connection timeout:ms act :}
   handle OP-SLOT {: slot:n :}
   slot IDLE-CHECK
   slot CONN-PG@ LIB-TRANSACTION-STATUS {: status:n :}
   status TRANS-INTRANS = status TRANS-INERROR = or if E-TRANSACTION throw then
   timeout TIME:DEADLINE {: deadline:n :}
   slot act TAKE-NOTIFIES if true exit then
   slot deadline act NOTIFY-WAIT ;


: FORGET-NOTE ( str str -- ) drop drop ;

public


\ One true covers every notification queued, those libpq took during earlier
\ operations included; the server holds them back inside a transaction.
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
   TIME:FOREVER MS>N slot BOUND!
   slot construct exchange copying EXCHANGE? if E-STATEMENT throw then
   slot EXCHANGE@ IN-FLIGHT? if
      handle TIME:FOREVER CANCEL
      slot NO-DEADLINE WAIT-QUERY RESULT-SLOT CLEAR-SLOT
   then
   handle ROLLBACK
   handle LIVE? 0= if E-EXEC throw then
   handle IDLE? 0= if E-EXEC throw then
   slot s" DISCARD ALL" VERB
   slot PREPARED-FREE
   0 slot CONN-TX!
   slot RESET-STAGED ;


public

: OUTCOME ( PG:result -- PG:result outcome )
   PEEK CLASSIFY ;


\ A failure's DETAIL, in the result's bytes; empty when it has none or libpq
\ made the result. It may hold a key's values: decide on it, never log it.
: DETAIL$ ( PG:result -- PG:result str )
   PEEK RES-PG@ PG-DIAG-MESSAGE-DETAIL LIB-RESULT-ERROR-FIELD FIELD$ ;


\ A failure's CONTEXT, in the result's bytes: a line per function the error
\ passed through, innermost first ("PL/pgSQL function f(bigint) line 12 at
\ assignment"); empty when it has none or libpq made the result. A line that
\ names no function may quote a statement's text: log only the function lines.
: CONTEXT$ ( PG:result -- PG:result str )
   PEEK RES-PG@ PG-DIAG-CONTEXT LIB-RESULT-ERROR-FIELD FIELD$ ;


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


\ The span is libpq's bytes in the result, valid until the scope ends (CLEAR
\ for a progress token) or the connection closes; a body copies it.
: TEXT$ ( PG:result row col -- PG:result str ) {: r:row c:col :}
   PEEK-ENTRY r c CELL-AT VALUE$ ;


: NULL? ( PG:result row col -- PG:result bool ) {: r:row c:col :}
   PEEK-ENTRY r c CELL-AT CELL-NULL? ;


\ A NULL is E-TYPE, and so is a column BINARY-RESULT made binary: its bytes
\ could parse as digits, as an int4's 825373492 reads 1234.
: INT ( PG:result row col -- PG:result n ) {: r:row c:col :}
   PEEK-ENTRY r c CELL-AT {: e ri:n ci:n :}
   e ci BINARY-COLUMN? if E-TYPE throw then
   e ri ci CELL-NULL? if E-TYPE throw then
   e ri ci VALUE$ STR:>NUMBER? MATCH option
      none OF E-TYPE throw ENDOF
      some OF ENDOF
   ;MATCH ;


\ CLEAR consumes the `completed` token AWAIT answered. A scope's token
\ goes back to its scope, which clears it; CLEAR of one is E-HANDLE.
: CLEAR ( PG:result -- )
   RESULT>N RESULT-SLOT {: slot:n :}
   slot RES-SCOPED@ 0<> if E-HANDLE throw then
   slot CLEAR-SLOT ;

;package
