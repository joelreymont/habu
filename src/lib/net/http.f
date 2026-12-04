\ http.f - the HTTP/1.1 server: a listener task on an IPv4 address, a fixed pool
\ of workers taking connections, and the calls SUBMIT queues, from one queue,
\ one handler per request in a catch boundary (a throw answers 500 with the
\ request id). A kept-alive connection waits for its next request parked with
\ the listener, not a worker, so no kept-alive connection delays a queued job;
\ a newly accepted one waits for its first request on a worker, up to IDLE-MS.
\ A handler runs once the head is read; the body is read when the handler asks
\ for it (BODY$), and one it leaves unread closes the connection after the
\ answer. After LOG, every request read writes one LOG INFO access line.
\ Requires http-arena.f, http-request.f, http-response.f, http-router.f and
\ http-static.f.
\ STORAGE CLASS. PROCESS-WIDE: one server per image; its tables and the LOG
\ flag are written before START, and per-request state is each worker's
\ record (http-arena.f).
\ TASK-LOCAL: REPLY's connection and drain room, per-task slots.
require src/lib/net/http-static.f
require src/lib/task.f
require src/lib/net/tcp4.f
require src/lib/span.f
require src/lib/aio.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/log.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/time.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/byte-buffer.f
require src/lib/adt/result.f

package HTTP

private

$20 constant BACKLOG
$100000 constant WORKER-STACK
$40 constant JOB-SLOTS            \ connections queued before the listener waits for room
$40 constant PARK-SLOTS           \ kept-alive connections parked at once
$8 constant MAX-HOOKS             \ packages that give a worker a resource of its own
$C8 constant LINGER-MS            \ how long a rejected peer may still be sending
$100 constant LINGER-CAP          \ bytes one drain read takes from a lingering peer
$C8 constant STOP-MARGIN-MS       \ scheduling slack and one window's parse
$7FFFFFFF constant MAX-BODY-TIMEOUT-MS  \ TCP4's largest READABLE-WITHIN? poll
variable STOP-GRACE-MS            \ how long a stop waits for running handlers
$2710 STOP-GRACE-MS !

ENUM served keep-open answered silent taken ;ENUM

\ What a worker takes from the queue: a connection to serve, a call SUBMIT
\ queued, the end of its loop, or nothing (WORKER-LOOP).
ENUM job connection call stop none ;ENUM

\ The job queue: JOB-N jobs from JOB-AT on, oldest first, read and written
\ under JOB-LOCK, a job's argument in JOB-ARG and a call's quotation in JOB-RUN.
\ The columns grow to hold every job, so neither SUBMIT nor STOP ever waits for
\ room; ROOM counts the free places of the JOB-SLOTS connections may take,
\ which is all the listener waits for. ITEMS counts the jobs queued, signalled
\ under JOB-LOCK as each is queued.
DYNAMIC-BUFFER JOB job
DYNAMIC-BUFFER JOB-ARG n
DYNAMIC-BUFFER JOB-RUN [ n -- ]
SCRATCH-VARIABLE JOB-AT
SCRATCH-VARIABLE JOB-N
SCRATCH-VARIABLE JOB-CAP          \ the jobs the columns hold room for
TASK:FACILITY JOB-LOCK
TASK:SEMAPHORE ITEMS
TASK:SEMAPHORE ROOM
TASK:SEMAPHORE START-READY

\ A kept-alive connection's life once it has been answered with nothing of a
\ next request in its record's input (SERVE-UNTIL-CLOSED):
\   served - a worker record's SERVING, whose worker holds a row below for it.
\            PARK-CONNECTION parks it, or closes it through the lingering
\            close when the listener takes no more rows or the poll fails.
\   parked - a row below, the worker's no more, polled into the listener's group
\            by the worker to IDLE-MS past the answer. Readable, it is queued,
\            waiting for ROOM as an accepted connection does; past its
\            deadline it is closed plainly. The listener closes every parked
\            one as it leaves, and STOP closes those of a listener it killed.
\   queued - a connection job: a worker takes it and it is served again, or
\            a stop closes it unserved.
\   closed - its descriptor given back.
\ A row's phase, written under PARK-LOCK until PARK-OPEN is clear:
\   vacant - no connection's.
\   held   - a worker's HELD-ROW, taken before an answer that keeps the
\            connection is sent: an answer with no row to take closes it.
\            The worker parks the connection in it or makes it vacant again.
\   polled - a parked connection's; the listener vacates it and alone reads
\            its ticket.
ENUM parking vacant held polled ;ENUM

PARK-SLOTS TYPED-BUFFER PARK-PHASE parking SCRATCH-ONLY
PARK-SLOTS TYPED-BUFFER PARK-CONN TCP4:connection SCRATCH-ONLY
PARK-SLOTS TYPED-BUFFER PARK-TICKET AIO:ticket SCRATCH-ONLY
TASK:FACILITY PARK-LOCK
SCRATCH-VARIABLE PARK-OPEN        \ set while the listener takes rows; under PARK-LOCK
MAX-WORKERS TYPED-BUFFER HELD-ROW n SCRATCH-ONLY  \ the worker's held row, -1 for none

\ What STOP wakes once it has raised the flag; the listener polls it.
TYPED-VARIABLE WAKER AIO:waker SCRATCH-ONLY
SCRATCH-VARIABLE PIPED            \ set while the waker is open

\ What the listener waits on at once: its accept poll, the waker's poll and
\ each polled row's, tagged with the row. A flag is set while its ticket is in
\ the group, unawaited.
AIO:GROUP LISTENING
-1 constant ACCEPT-TAG
-2 constant WAKE-TAG
TYPED-VARIABLE ACCEPT-TICKET AIO:ticket SCRATCH-ONLY
TYPED-VARIABLE WAKE-TICKET AIO:ticket SCRATCH-ONLY
SCRATCH-VARIABLE ACCEPT-ARMED
SCRATCH-VARIABLE WAKE-ARMED

WORKER-STACK TASK:TASK LISTENER-TASK

\ Each worker's task, null until a START that runs it makes it; a stop leaves
\ it EMPTY for the next START.
MAX-WORKERS TYPED-BUFFER WORKER-TCB ^n SCRATCH-ONLY

\ The job each worker took last: its argument and, for a call, its quotation.
MAX-WORKERS TYPED-BUFFER TAKEN-ARG n SCRATCH-ONLY
MAX-WORKERS TYPED-BUFFER TAKEN-RUN [ n -- ] SCRATCH-ONLY

\ Each worker's record, null while it has none.
MAX-WORKERS TYPED-BUFFER CREW ^conn SCRATCH-ONLY

\ The task that raised STOPPING, in the same row type the pool's tasks live in.
\ Zero is the main thread's own record, which is the thread every caller of STOP
\ is on, so a hint before the first stop still reaches a thread that re-checks.
1 TYPED-BUFFER STOPPER-TCB ^n SCRATCH-ONLY

SCRATCH-VARIABLE LISTENER-CELL
SCRATCH-VARIABLE BOUND-PORT
SCRATCH-VARIABLE BOUND-ADDRESS
SCRATCH-VARIABLE WORKER-COUNT
SCRATCH-VARIABLE CLAIMED          \ records the started workers have taken
SCRATCH-VARIABLE ENDED-COUNT      \ tasks that reached the end of their body
SCRATCH-VARIABLE LEFT-COUNT       \ tasks that left their body, however they left it
SCRATCH-VARIABLE KILLED-COUNT     \ tasks a stop had to kill past its bound
SCRATCH-VARIABLE START-ERROR      \ first throw code of a start hook or the listener's arming
TYPED-VARIABLE START-TEXT ^VEC:vector<u8> SCRATCH-ONLY  \ the text it stated, NULL-PTR for none
SCRATCH-VARIABLE STARTED          \ workers successfully activated this start
SCRATCH-VARIABLE ACCEPTED-COUNT   \ connections the listener has taken since START
variable LOGGING                  \ set by LOG: each request read writes its line

\ REPLY's drain room: its task has no worker record, whose input buffer a worker
\ drains into. REPLYING is the connection REPLY's close takes on every way out.
TASK:+USER REPLYING n
LINGER-CAP TASK:+USERS LINGER-SCRATCH u8

\ No task is live while this file loads, so the locks are made ready here;
\ they are never destroyed.
JOB-LOCK TASK:FACILITY-INIT
PARK-LOCK TASK:FACILITY-INIT


public

private

: LISTENER@ ( -- TCP4:listener )
   LISTENER-CELL @ TCP4:>LISTENER ;


\ The last thing every task of this server does: count itself out of the server's
\ own work, then hint at the task that raised STOPPING, so a stop parks in the
\ kernel rather than polling. The count moves before the hint, which is what lets
\ the stopper trust one hint - WAKE is a hint and not a message
\ (src/lib/task.f), so it re-reads the count after each one. A hint posted
\ outside a stop - a listener whose accept failed raises the flag itself - only
\ returns the stopper's thread to a check it repeats.
: LEAVING ( -- )
   1 LEFT-COUNT atomic-add drop
   STOPPING? 0= if exit then
   0 STOPPER-TCB @ TASK:WAKE ;


: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;


\ The fault reaches the operator with the same request id the client is given.
: REPORT-FAULT ( ^conn n -- )
   {: rec:^conn code:n :}
   LOG:ERROR s" http" LOG:LINE
   s" request " LOG:TEXT+  rec SLOT-ID$ LOG:TEXT+
   s"  failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


\ Whatever had been built is dropped: the client is owed one answer and the
\ caller is about to render it.
: DROP-ANSWER ( ^conn -- ) {: rec:^conn :}
   rec HDR-BUF BUF:CLEAR
   0 rec CONN-JSON-TYPED !
   rec DROP-BODY ;


\ The error hook runs outside the handler's boundary for a rejection and for a
\ fault, under a catch of its own. A hook that throws there is reported like a
\ handler's fault, whatever it built is dropped, and the client gets the plain
\ text default under the status it was owed, so the worker still answers and
\ lives on. PLAIN-ERROR is called directly: ERROR! would run the same hook.
: HOOK-FAULT ( ^conn n -- ) {: rec:^conn code:n :}
   code 0= if exit then
   rec code REPORT-FAULT
   rec DROP-ANSWER
   rec RESPONSE-OF rec SLOT-STATUS@ s" error_hook"
   s" the error hook did not finish this answer" PLAIN-ERROR ;


: FAULT-RESPONSE ( ^conn -- ) {: rec:^conn :}
   rec DROP-ANSWER
   rec RESPONSE-OF 500 s" internal"
   s" the handler did not finish this request" ERROR! ;


\ Waits for the first byte of a request, nothing of it buffered, reading
\ STOPPING? at least every STOP-READ-MS: false once a stop has been raised,
\ true once the peer speaks or the deadline has passed, which READ-HEAD then
\ reads as it reads any fill.
: AWAIT-REQUEST ( TCP4:connection n -- bool ) {: conn:TCP4:connection deadline:n :}
   begin
      STOPPING? if false exit then
      mono-ns deadline >= if true exit then
      conn STOP-READ-MS DEADLINE-AT deadline min WAIT-READABLE
   until
   true ;


\ The socket is read before it is polled: a parked connection is queued only
\ once readable.
: READ-REQUEST ( TCP4:connection ^conn n -- parse-result )
   {: conn:TCP4:connection rec:^conn ms:n :}
   rec ms READ-DEADLINE {: deadline:n :}
   rec SLOT-RESET
   rec COMPACT
   rec IN-U@ 0= if
      conn rec deadline READ-FIRST
      MATCH first-read
         taken OF ENDOF
         empty OF conn deadline AWAIT-REQUEST 0= if CLOSED exit then ENDOF
         closed OF CLOSED exit ENDOF
         failed OF FAULTED exit ENDOF
      ;MATCH
   then
   conn rec deadline READ-HEAD {: head:parse-result :}
   head COMPLETE? 0= if head exit then
   rec PARSE-HEAD {: parsed:parse-result :}
   parsed COMPLETE? 0= if parsed exit then
   rec HOST-OK? 0= if BAD exit then
   rec DECIDE-KEEP-ALIVE
   rec FIND-ROUTE {: route:n :}
   route rec ROUTE-AT!
   route ROUTE-BODY-CAP {: cap:n :}
   rec cap CHECK-BODY {: framing:parse-result :}
   framing COMPLETE? 0= if framing exit then
   rec deadline cap BODY-AWAIT
   OK ;


: DISPATCH ( ^conn -- ) {: rec:^conn :}
   rec ROUTE-AT@ {: route:n :}
   route 0 >= if
      route rec BIND-ROUTE
      rec REQUEST-OF rec RESPONSE-OF route ROUTE-HANDLER @ execute
      exit
   then
   rec PATH-MATCHED? if rec NOT-ALLOWED exit then
   rec SERVE-STATIC if exit then
   rec NOT-FOUND ;


\ The offer ends with the handler. True when the handler took the connection.
: WITHDRAW ( ^conn -- bool ) {: rec:^conn :}
   rec CONN-HOLDER @ TAKEN =
   KEPT rec CONN-HOLDER ! ;


\ A body read that did not complete throws E-BODY-READ out of its handler:
\ ANSWER rejects the request, so that throw is no fault.
: FAULT? ( ^conn n -- bool ) {: rec:^conn code:n :}
   code 0= if false exit then
   code E-BODY-READ <> if true exit then
   rec BODY-REJECTED? 0= ;


\ Every fault answer is a 500, stored before the hook runs so that a hook that
\ throws before setting it still leaves the status the client is owed. True
\ when the handler took the connection, which is then owed no answer at all.
: HANDLE-REQUEST ( ^conn -- bool ) {: rec:^conn :}
   OFFERED rec CONN-HOLDER !
   [: rec DISPATCH ;] catch {: code:n :}
   rec code FAULT? {: fault:bool :}
   fault if rec code REPORT-FAULT then
   rec WITHDRAW if true exit then
   fault 0= if false exit then
   500 rec SLOT-STATUS!
   [: rec FAULT-RESPONSE ;] catch {: failed:n :}
   rec failed HOOK-FAULT
   false ;


: CLOSE-CONNECTION ( TCP4:connection -- )
   TCP4:CLOSE DROP-STATUS ;


: DISCARD ( TCP4:connection SPAN:span<u8> -- bool ) {: conn:TCP4:connection room :}
   conn room SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF drop true ENDOF
      closed OF drop false ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ Half-closes, then drains until the peer stops or LINGER-MS passes, so a peer
\ still sending reads the answer instead of a reset. The caller closes after.
: LINGER ( TCP4:connection SPAN:span<u8> -- ) {: conn:TCP4:connection room :}
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-STATUS
   LINGER-MS DEADLINE-AT {: deadline:n :}
   begin
      mono-ns deadline > if exit then   \ a sending peer is always readable
      conn deadline WAIT-READABLE 0= if exit then
      conn room DISCARD 0= if exit then
   again ;


: CONNECTION-RESET ( ^conn -- ) {: rec:^conn :}
   0 rec IN-U!
   0 rec IN-AT!
   0 rec HEAD-U! ;


\ A parsed method is never empty: an empty one was not given.
: FIELD+ ( str -- ) {: bytes:str :}
   bytes STR:LEN 0= if s" -" LOG:TEXT+ exit then
   bytes LOG:TEXT+ ;


\ The matched route's pattern, never the path: a path may carry a
\ credential.
: ROUTE-FIELD+ ( ^conn -- ) {: rec:^conn :}
   rec ROUTE-AT@ {: route:n :}
   route 0 < if s" -" LOG:TEXT+ exit then
   route ROUTE-PATTERN$ LOG:TEXT+ ;


: ACCESS-LINE ( ^conn -- ) {: rec:^conn :}
   LOG:INFO s" http" LOG:LINE
   s" req " LOG:TEXT+  rec SLOT-ID$ LOG:TEXT+
   s"  " LOG:TEXT+  rec SLOT-METHOD$ FIELD+
   s"  " LOG:TEXT+  rec ROUTE-FIELD+
   s"  " LOG:TEXT+ ;


: ;ACCESS-LINE ( ^conn -- ) {: rec:^conn :}
   s"  in " LOG:TEXT+
   rec START-NS@ TIME:ELAPSED-MS LOG:INT+
   s"  ms" LOG:TEXT+
   LOG:;LINE ;


\ Writes the line owed to a request given an id and makes the record unrequested;
\ SENT moves it to undelivered, then delivered, and TAKE-OVER to handed-off.
: ACCESS-LOG ( ^conn -- ) {: rec:^conn :}
   LOGGING @ 0<> if
      rec ACCESS-STATE@
      MATCH access
         unrequested OF ENDOF
         unanswered OF
            rec ACCESS-LINE  s" unanswered" LOG:TEXT+  rec ;ACCESS-LINE
         ENDOF
         undelivered OF
            rec ACCESS-LINE
            rec SLOT-STATUS@ LOG:INT+  s"  unsent" LOG:TEXT+
            rec ;ACCESS-LINE
         ENDOF
         delivered OF
            rec ACCESS-LINE
            rec SLOT-STATUS@ LOG:INT+  s"  " LOG:TEXT+
            rec NO-BODY? if 0 else rec BODY-LEN@ then LOG:INT+  s"  B" LOG:TEXT+
            rec ;ACCESS-LINE
         ENDOF
         handed-off OF
            rec ACCESS-LINE  s" taken" LOG:TEXT+  rec ;ACCESS-LINE
         ENDOF
      ;MATCH
   then
   construct access unrequested rec ACCESS-STATE! ;


: SENT ( TCP4:connection ^conn -- bool ) {: conn:TCP4:connection rec:^conn :}
   construct access undelivered rec ACCESS-STATE!
   conn rec RESPONSE-OF SEND {: sent:bool :}
   sent if construct access delivered rec ACCESS-STATE! then
   sent ;


: RENDER-REJECTION ( ^conn n -- ) {: rec:^conn status:n :}
   status 400 = if rec RESPONSE-OF 400 s" bad_request"
      s" the request line or a header is not valid HTTP" ERROR! exit then
   status 413 = if rec RESPONSE-OF 413 s" body_too_large"
      s" the request body is larger than this server accepts" ERROR! exit then
   status 431 = if rec RESPONSE-OF 431 s" headers_too_large"
      s" the request header block is larger than this server accepts" ERROR! exit then
   rec RESPONSE-OF 501 s" not_implemented"
   s" this server does not implement that transfer coding" ERROR! ;


\ Answers a rejected request with its status and closes after; a status of 0
\ (the peer left, the deadline passed, the connection failed, a stop was
\ raised) is no answer. Whatever a handler built is dropped first.
: REJECT ( TCP4:connection ^conn n -- served ) {: conn:TCP4:connection rec:^conn status:n :}
   status 0= if construct served silent exit then
   rec DROP-ANSWER
   0 rec KEEP-ALIVE!
   status rec SLOT-STATUS!
   [: rec status RENDER-REJECTION ;] catch {: failed:n :}
   rec failed HOOK-FAULT
   conn rec SENT 0= if construct served silent exit then
   construct served answered ;


: PARK-UNLOCK ( -- )
   PARK-LOCK TASK:RELEASE ;


: VACANT? ( n -- bool )
   PARK-PHASE @
   MATCH parking
      vacant OF true ENDOF
      held OF false ENDOF
      polled OF false ENDOF
   ;MATCH ;


: HELD ( ^conn -- ^n )
   CONN-IDX @ HELD-ROW ;


: VACATE ( n -- ) {: at:n :}
   construct parking vacant at PARK-PHASE ! ;


\ Under PARK-LOCK: the first vacant row, or -1 when every row is taken.
: FREE-ROW ( -- n )
   PARK-SLOTS 0 ?do i VACANT? if i unloop exit then loop
   -1 ;


\ Under PARK-LOCK. The worker keeps its row across its connection's requests.
: HOLD-ROW ( ^conn -- ) {: rec:^conn :}
   PARK-OPEN @ 0= if 0 rec KEEP-ALIVE! exit then
   rec HELD @ 0 >= if exit then
   FREE-ROW {: at:n :}
   at 0 < if 0 rec KEEP-ALIVE! exit then
   construct parking held at PARK-PHASE !
   at rec HELD ! ;


\ The worker's held row is vacant again; nothing under the lock pauses. Only
\ the worker writes its HELD-ROW, so it is read before the lock.
: LET-GO ( ^conn -- ) {: rec:^conn :}
   rec HELD @ {: at:n :}
   at 0 < if exit then
   PARK-LOCK TASK:GET
   at VACATE
   PARK-UNLOCK
   -1 rec HELD ! ;


\ A connection its handler took is the taker's, which closes it. A body read
\ that did not complete is answered with that read's rejection (REJECT), whatever
\ the handler set; a body the handler did not read in full leaves unread bytes
\ on the connection, which is closed after the answer.
: ANSWER ( TCP4:connection ^conn -- served ) {: conn:TCP4:connection rec:^conn :}
   rec MAKE-ID
   rec HANDLE-REQUEST if
      construct served taken exit
   then
   rec BODY-REJECTED? if conn rec rec CONN-READ-RESULT @ REJECTION-STATUS REJECT exit then
   rec BODY-UNREAD? if 0 rec KEEP-ALIVE! then
   rec KEEP-ALIVE@ 0 <> if
      PARK-LOCK TASK:GET
      rec [: HOLD-ROW ;] [: PARK-UNLOCK ;] finally
   then
   conn rec SENT 0= if construct served silent exit then
   rec KEEP-ALIVE@ 0 <> if construct served keep-open exit then
   construct served answered ;


\ SLOT-RESET's mappings can fail; the failure stays at this request, not the
\ worker's task. One while a handler reads its body is that handler's fault.
: READ-CURRENT ( -- )
   SELF-CONN {: rec:^conn :}
   rec CONN-SERVING @ rec IDLE-MS @ READ-REQUEST rec CONN-READ-RESULT ! ;


\ A record whose answer buffers could not be made again has none to answer in:
\ the fault is reported and the connection closed.
: READ-FAULT ( TCP4:connection ^conn n -- served )
   {: conn:TCP4:connection rec:^conn code:n :}
   rec MAKE-ID
   0 rec KEEP-ALIVE!
   rec code REPORT-FAULT
   rec ANSWER-MADE? 0= if construct served silent exit then
   500 rec SLOT-STATUS!
   [: rec FAULT-RESPONSE ;] catch {: failed:n :}
   rec failed HOOK-FAULT
   conn rec SENT if construct served answered exit then
   construct served silent ;


: SERVE-ONE-RUN ( TCP4:connection ^conn -- served ) {: conn:TCP4:connection rec:^conn :}
   [: READ-CURRENT ;] catch {: code:n :}
   code 0 <> if conn rec code READ-FAULT exit then
   rec CONN-READ-RESULT @ {: result:parse-result :}
   result COMPLETE? if conn rec ANSWER exit then
   result REJECTION-STATUS {: status:n :}
   status 0= if construct served silent exit then
   rec MAKE-ID
   conn rec status REJECT ;


\ The record is the worker's own, whose access line is written and which is
\ finished on every way out, a throw or a halt included.
: SERVE-ONE ( TCP4:connection ^conn -- served )
   [: SERVE-ONE-RUN ;] [: SELF-CONN ACCESS-LOG  SELF-CONN SLOT-FINISH ;] finally ;


\ The row's poll, armed by the worker into the listener's group.
: ROW-POLL ( n -- AIO:ticket ) {: at:n :}
   at PARK-CONN @ TCP4:CONNECTION-FD AIO:READABLE IDLE-MS @ >MS at LISTENING
   AIO:POLL-INTO ;


\ Under PARK-LOCK: true once the worker's held row is polled; a kept answer holds
\ one. PARK-CONN is stored before the poll: UNPARK reads it once that fires.
: PARK-PUT ( TCP4:connection ^conn -- bool ) {: conn:TCP4:connection rec:^conn :}
   PARK-OPEN @ 0= if false exit then
   rec HELD @ {: at:n :}
   conn at PARK-CONN !
   at [: ROW-POLL ;] catch {: code:n :}
   code 0<> if drop false exit then
   at PARK-TICKET !
   construct parking polled at PARK-PHASE !
   -1 rec HELD !
   0 rec CONN-SERVING-LIVE !
   true ;


\ Handed over under PARK-LOCK, where nothing pauses, so a worker's exit never
\ closes a parked connection; one not parked takes the lingering close.
: PARK-CONNECTION ( TCP4:connection ^conn -- ) {: conn:TCP4:connection rec:^conn :}
   PARK-LOCK TASK:GET
   conn rec [: PARK-PUT ;] [: PARK-UNLOCK ;] finally
   if exit then
   conn rec IN-BUF LINGER conn CLOSE-CONNECTION ;


\ One connection until a request says otherwise. One kept alive with nothing of
\ its next request in the record's input is parked (PARK-CONNECTION) and the
\ worker goes to its next job: no worker waits for a connection's next request.
\ A peer that has been answered and not kept leaves through the lingering
\ close, one that is gone or silent through a plain one.
: SERVE-UNTIL-CLOSED ( TCP4:connection ^conn -- ) {: conn:TCP4:connection rec:^conn :}
   begin
      STOPPING? if conn CLOSE-CONNECTION exit then
      conn rec SERVE-ONE
      MATCH served
         keep-open OF
            rec AVAIL 0= if conn rec PARK-CONNECTION exit then
         ENDOF
         answered OF conn rec IN-BUF LINGER conn CLOSE-CONNECTION exit ENDOF
         silent OF conn CLOSE-CONNECTION exit ENDOF
         taken OF exit ENDOF
      ;MATCH
   again ;


\ The connection is the record's SERVING until its close has run or it is
\ parked. Nothing between that close and the clear pauses, so no halt falls
\ between them: the exit of a worker that closed its own connection closes
\ nothing, and the exit of one killed inside a wait before that close closes
\ it.
: SERVE-CONNECTION ( TCP4:connection -- ) {: conn:TCP4:connection :}
   SELF-CONN {: rec:^conn :}
   conn rec CONN-SERVING !
   1 rec CONN-SERVING-LIVE !
   -1 rec HELD !
   rec CONNECTION-RESET
   [: conn rec SERVE-UNTIL-CLOSED  0 rec CONN-SERVING-LIVE ! ;]
   [: rec LET-GO ;] finally ;


\ The quotations live in rows declared to hold quotations, which is the
\ checker's proven-quotation store (src/lib/task.f); an xt in a cell
\ would lose the effect this table is named by.
MAX-HOOKS TYPED-BUFFER START-HOOK [ -- ]
MAX-HOOKS TYPED-BUFFER EXIT-HOOK [ -- ]
variable START-HOOK-N
variable EXIT-HOOK-N


: HOOK-ROOM ( n -- n ) {: at:n :}
   at MAX-HOOKS >= if E-CAPACITY throw then
   at ;


\ A hook added to a live pool would be missed by every worker already started,
\ so the tables are a process's own setup, taken before START and kept for the
\ servers that follow.
: HOOKS-OPEN ( -- )
   RUNNING @ 0 <> if E-STATE throw then ;


: RUN-START-HOOKS ( -- )
   START-HOOK-N @ 0 ?do i START-HOOK @ execute loop ;


\ Runs exit hook rows n-1 down to 0, each next row as the cleanup of the one
\ before: a later hook gives back first, every hook runs, the first throw wins.
: RUN-EXIT-HOOK-ROWS ( n -- ) {: n:n :}
   n 0= if exit then
   [: n 1- EXIT-HOOK @ execute ;] [: n 1- RECURSE ;] finally ;


\ Closes the connection the record still serves: a stop killed the worker inside
\ a wait, or a throw left SERVE-CONNECTION, before its close.
: DROP-SERVING ( -- )
   SELF-CONN {: rec:^conn :}
   rec CONN-SERVING-LIVE @ 0= if exit then
   0 rec CONN-SERVING-LIVE !
   rec CONN-SERVING @ CLOSE-CONNECTION ;


\ The connection is closed once every hook has run, so a hook that retires what
\ it kept against that connection has done so before the descriptor can be
\ handed to another connection, whatever another hook threw. The first throw
\ then goes on to the task.
\ The record goes from the task last: CLOSE-CREW frees it, and the task may be
\ started again with the next server's.
: RUN-EXIT-HOOKS ( -- )
   SELF-CONN SLOT-FINISH
   [: EXIT-HOOK-N @ RUN-EXIT-HOOK-ROWS ;]
   [: [: DROP-SERVING ;] [: NULL-PTR MY-CONN ! ;] finally ;] finally ;


: JOB-UNLOCK ( -- )
   JOB-LOCK TASK:RELEASE ;


: MOVE-JOB ( n n -- ) {: from:n to:n :}
   from JOB @ to JOB !
   from JOB-ARG @ to JOB-ARG !
   from JOB-RUN @ to JOB-RUN ! ;


\ A mapping rejected part way throws with JOB-CAP unchanged.
: JOB-GROW ( -- )
   JOB-CAP @ 2 * JOB-SLOTS max {: cap:n :}
   cap JOB-RESERVE
   cap JOB-ARG-RESERVE
   cap JOB-RUN-RESERVE
   cap JOB-CAP ! ;


\ Under JOB-LOCK: a place behind the last job. The jobs are first moved down
\ over the places taken jobs left, and the columns doubled when they still
\ fill them.
: JOB-ROOM ( -- )
   JOB-AT @ JOB-N @ + JOB-CAP @ < if exit then
   JOB-N @ 0 ?do JOB-AT @ i + i MOVE-JOB loop
   0 JOB-AT !
   JOB-N @ JOB-CAP @ < if exit then
   JOB-GROW ;


\ Under JOB-LOCK: the job queued last, with that argument, and counted in
\ ITEMS; its place, where a call's quotation goes.
: JOB-PUT ( n job -- n ) {: arg:n kind :}
   JOB-ROOM
   JOB-AT @ JOB-N @ + {: at:n :}
   kind at JOB !
   arg at JOB-ARG !
   1 JOB-N +!
   ITEMS TASK:SIGNAL-SEM
   at ;


\ Under JOB-LOCK: the oldest job, its argument and quotation copied to this
\ worker's row, or none when the count the worker took was a connection a stop
\ dropped.
: NEXT-JOB ( -- job )
   JOB-N @ 0= if construct job none exit then
   JOB-AT @ {: at:n :}
   SELF-CONN CONN-IDX @ {: w:n :}
   at JOB-ARG @ w TAKEN-ARG !
   at JOB-RUN @ w TAKEN-RUN !
   1 JOB-AT +!
   -1 JOB-N +!
   at JOB @ ;


: TAKE-JOB ( -- job )
   ITEMS TASK:WAIT-SEM
   JOB-LOCK TASK:GET
   [: NEXT-JOB ;] [: JOB-UNLOCK ;] finally ;


\ The connection leaves the queue, so its place goes back to ROOM. A throw
\ ends only the connection, so the worker goes on to its next job.
: SERVE-TAKEN ( -- )
   ROOM TASK:SIGNAL-SEM
   [: SELF-CONN CONN-IDX @ TAKEN-ARG @ TCP4:>CONNECTION SERVE-CONNECTION ;] catch {: code:n :}
   code 0= if exit then
   LOG:ERROR s" http" LOG:LINE
   s" connection failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE
   DROP-SERVING ;


: REPORT-CALL ( n -- ) {: code:n :}
   LOG:ERROR s" http" LOG:LINE
   s" call failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


: RUN-CALL ( -- )
   SELF-CONN CONN-IDX @ {: w:n :}
   [: w TAKEN-ARG @ w TAKEN-RUN @ execute ;] catch {: code:n :}
   code 0 <> if code REPORT-CALL then ;


: WORKER-LOOP ( -- )
   begin
      TAKE-JOB
      MATCH job
         connection OF SERVE-TAKEN ENDOF
         call OF RUN-CALL ENDOF
         stop OF exit ENDOF
         none OF ENDOF
      ;MATCH
   again ;


\ START waits once for each task's signal; a step's throw is recorded first,
\ with a copy of its text, so START reads it, and then ends the task.
: START-STEP ( [ -- ] -- )
   catch {: code:n :}
   code 0 <> if
      0 code START-ERROR atomic-cas 0= if code REASON:KEEP START-TEXT ! then
   then
   START-READY TASK:SIGNAL-SEM
   code 0 <> if code throw then ;


: SERVE-JOBS ( -- )
   [: RUN-START-HOOKS ;] START-STEP
   WORKER-LOOP
   1 ENDED-COUNT atomic-add drop ;


\ A worker takes the next free record itself: the fetch-and-add hands each one a
\ different number, so no worker waits for the starter and no two share a record.
\ Its resources are opened after that, because a hook names them by WORKER-SLOT,
\ and a hook that throws reports startup failure before ending this worker.
\
\ However this worker leaves - the stop job, or a throw from a start hook or
\ from outside a connection's or a call's own work - it counts itself out before
\ the throw goes on ending it, so a stop waits for the workers that are still
\ serving and for no others.
: WORKER-BODY ( -- )
   1 CLAIMED atomic-add CREW @ MY-CONN !
   [: SERVE-JOBS ;] catch {: code:n :}
   LEAVING
   code 0 <> if code throw then ;


: MAKE-WORKERS ( -- )
   WORKER-COUNT @ 0 ?do
      i WORKER-TCB @ NULL-PTR = if
         WORKER-STACK TASK:NEW i WORKER-TCB !
      then
   loop ;


\ The cleanup is registered on the task before the task runs, so it is already
\ there when a start hook throws, and it runs in the worker's own thread, which
\ is the only thread that may give a worker's resources back.
: START-WORKER ( n -- ) {: at:n :}
   [: RUN-EXIT-HOOKS ;] at WORKER-TCB @ TASK:AT-EXIT
   [: WORKER-BODY ;] at WORKER-TCB @ TASK:ACTIVATE ;


: START-NEXT ( -- )
   STARTED @ START-WORKER ;


\ Counts only activated TCBs. A failed activation throws with its TCB at
\ STARTED, which START kills before rolling back the workers before it.
: START-WORKERS ( -- )
   WORKER-COUNT @ 0 ?do
      START-NEXT
      1 STARTED +!
   loop ;


: WAIT-START ( -- n )
   STARTED @ 0 ?do START-READY TASK:WAIT-SEM loop
   START-ERROR atomic@ ;


: PUT-CONNECTION ( TCP4:connection -- )
   TCP4:CONNECTION>N construct job connection JOB-PUT drop ;


: CLOSE-UNQUEUED ( TCP4:connection -- )
   ROOM TASK:SIGNAL-SEM CLOSE-CONNECTION ;


\ Under JOB-LOCK, once ROOM has given the connection a place: queued, or
\ closed with its place given back when a stop has begun or the queue
\ cannot grow, whose throw then goes on.
: QUEUE-CONNECTION ( TCP4:connection -- ) {: conn:TCP4:connection :}
   STOPPING? if conn CLOSE-UNQUEUED exit then
   [: conn PUT-CONNECTION ;] catch {: code:n :}
   code 0= if exit then
   conn CLOSE-UNQUEUED code throw ;


\ A connection for a worker, accepted or parked and now readable, queued once
\ ROOM has given it a place.
: ENQUEUE ( TCP4:connection -- ) {: conn:TCP4:connection :}
   STOPPING? if conn CLOSE-CONNECTION exit then
   ROOM TASK:WAIT-SEM
   JOB-LOCK TASK:GET
   conn [: QUEUE-CONNECTION ;] [: JOB-UNLOCK ;] finally ;


: ACCEPTED ( TCP4:connection TCP4:address TCP4:port -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port :}
   1 ACCEPTED-COUNT atomic-add drop
   \ With Nagle on, a reply's small later write waits for the peer's delayed ACK.
   conn true TCP4:NODELAY!
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop conn CLOSE-CONNECTION exit ENDOF
   ;MATCH
   conn ENQUEUE ;


: ACCEPT-ERRNO+ ( TCP4:errno -- )
   s" accept failed, errno " LOG:TEXT+  TCP4:ERRNO>N LOG:INT+ ;

\ A warning, not an error: the listener pauses and retries.
: REPORT-STARVED ( TCP4:errno -- )
   {: cause:TCP4:errno :}
   LOG:WARN s" http" LOG:LINE  cause ACCEPT-ERRNO+  LOG:;LINE ;


\ A stop no STOP asked for: the quotation appends its cause to the line, which
\ is written before STOPPING rises.
: STOP-LISTENER ( [ -- ] -- )
   LOG:ERROR s" http" LOG:LINE
   s" listener stopped, " LOG:TEXT+  execute
   LOG:;LINE
   1 STOPPING atomic-add drop ;


\ The record awaited and released, whatever its outcome.
: SETTLE ( AIO:ticket -- )
   AIO:AWAIT
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


: ACCEPT-PAUSE ( -- )
   STOP-READ-MS >MS TASK:SLEEP ;


\ A failed accept stops the server only when the listener itself is broken. A
\ pending connection that failed before accept took it (`aborted`) costs nothing:
\ the listener polls again at once. Running out of descriptors or memory
\ (`starved`) leaves the connection queued on Linux and drops it on macOS; the
\ listener says so on stderr and pauses, so it does not spin, and accepts again
\ once something has been freed.
: ACCEPT-FAILED ( TCP4:errno -- ) {: cause:TCP4:errno :}
   cause TCP4:>ACCEPT-FAULT
   MATCH TCP4:accept-fault
      aborted OF ENDOF
      starved OF cause REPORT-STARVED ACCEPT-PAUSE ENDOF
      broken OF [: cause ACCEPT-ERRNO+ ;] STOP-LISTENER ENDOF
   ;MATCH ;


: ACCEPT-ONE ( -- )
   LISTENER@ TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF ACCEPTED ENDOF
      failed OF ACCEPT-FAILED ENDOF
   ;MATCH ;


\ The poll stands until a connection is pending: a stop reaches the listener
\ through its wake poll.
: ARM-ACCEPT ( -- )
   LISTENER@ TCP4:LISTENER-FD AIO:READABLE -1 >MS AIO:POLL
   {: t:AIO:ticket :}
   t ACCEPT-TAG LISTENING AIO:GROUP+
   t ACCEPT-TICKET !
   1 ACCEPT-ARMED ! ;


: ARM-WAKE ( -- )
   WAKER AIO:WAKER-POLL {: t:AIO:ticket :}
   t WAKE-TAG LISTENING AIO:GROUP+
   t WAKE-TICKET !
   1 WAKE-ARMED ! ;


: READY? ( AIO:outcome -- bool )
   MATCH AIO:outcome
      ready OF drop true ENDOF
      timed-out OF false ENDOF
      cancelled OF false ENDOF
      rejected OF drop false ENDOF
   ;MATCH ;


\ Any end of the wake poll but ready would leave the listener deaf to STOP, so
\ it stops as a broken listener does.
: WOKEN ( AIO:outcome -- )
   READY? 0= if
      [: s" wake poll ended" LOG:TEXT+ ;] STOP-LISTENER exit
   then
   WAKER AIO:WOKE ;


\ The row vacated, its connection read out first: a worker may take the row
\ at once.
: UNPARK ( n -- TCP4:connection ) {: at:n :}
   at PARK-CONN @ {: conn:TCP4:connection :}
   PARK-LOCK TASK:GET
   at [: VACATE ;] [: PARK-UNLOCK ;] finally
   conn ;


\ Readable, the connection goes to a worker; past its deadline, or with its
\ poll rejected, it is closed plainly.
: ROW-HEARD ( n AIO:outcome -- ) {: at:n out :}
   at UNPARK {: conn:TCP4:connection :}
   out READY? if conn ENQUEUE exit then
   conn CLOSE-CONNECTION ;


\ A pending connection is accepted, and a poll that failed stops the server,
\ as a broken listener does. The poll has no deadline, and only UNWAIT
\ cancels, which awaits its own.
: ACCEPT-HEARD ( AIO:outcome -- )
   MATCH AIO:outcome
      ready OF drop ACCEPT-ONE ENDOF
      timed-out OF ENDOF
      cancelled OF
         [: s" accept poll cancelled" LOG:TEXT+ ;] STOP-LISTENER
      ENDOF
      rejected OF {: code:n :}
         [: s" accept poll rejected, errno " LOG:TEXT+ code LOG:INT+ ;]
         STOP-LISTENER
      ENDOF
   ;MATCH ;


\ The wait AWAIT-ANY answered has left the group, so its flag is cleared first.
: HEARD ( n AIO:outcome -- ) {: tag:n out :}
   tag ACCEPT-TAG = if 0 ACCEPT-ARMED ! out ACCEPT-HEARD exit then
   tag WAKE-TAG = if 0 WAKE-ARMED ! out WOKEN exit then
   tag out ROW-HEARD ;


\ The listener waits only with its accept and wake polls both armed, so the
\ wake STOP sends always ends the wait.
: LISTEN-LOOP ( -- )
   begin
      STOPPING? if exit then
      ACCEPT-ARMED @ 0= if ARM-ACCEPT else
      WAKE-ARMED @ 0= if ARM-WAKE else
      LISTENING AIO:AWAIT-ANY HEARD then then
   again ;


: ACCEPT-UNTIL-STOPPED ( -- )
   \ Armed before START returns, so every descriptor the listener waits with is
   \ held before a later shortage could deny one; a failure is START's to throw.
   [: ARM-ACCEPT ARM-WAKE ;] START-STEP
   LISTEN-LOOP
   1 ENDED-COUNT atomic-add drop ;


\ A wait the listener no longer wants leaves the group and is awaited, so a
\ descriptor is closed only once no poll is on it.
: UNWAIT ( AIO:ticket -- ) {: t:AIO:ticket :}
   t LISTENING AIO:GROUP-
   t AIO:CANCEL
   t SETTLE ;


: CLOSE-ROW ( n -- ) {: at:n :}
   at PARK-PHASE @
   MATCH parking
      vacant OF exit ENDOF
      held OF exit ENDOF   \ its connection is the worker's
      polled OF at PARK-TICKET @ UNWAIT ENDOF
   ;MATCH
   at PARK-CONN @ CLOSE-CONNECTION
   at VACATE ;


\ No worker polls a row into the listener once this returns: PARK-PUT polls
\ under PARK-LOCK, PARK-OPEN read first.
: CLOSE-PARKING ( -- )
   PARK-LOCK TASK:GET
   0 PARK-OPEN !
   PARK-UNLOCK ;


\ The listener's last act, however its loop ended short of a halt (STOP's
\ DRAIN-PARKED covers that): it takes no more rows, its waits are awaited and
\ every parked connection is closed.
: UNLISTEN ( -- )
   CLOSE-PARKING
   ACCEPT-ARMED @ 0 <> if 0 ACCEPT-ARMED ! ACCEPT-TICKET @ UNWAIT then
   WAKE-ARMED @ 0 <> if 0 WAKE-ARMED ! WAKE-TICKET @ UNWAIT then
   PARK-SLOTS 0 ?do i CLOSE-ROW loop ;


\ Once START has returned nothing receives the listener's throw: a stop joins
\ the task and drops it.
: REPORT-STOPPED ( n -- ) {: code:n :}
   LOG:ERROR s" http" LOG:LINE
   s" listener stopped, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


\ The loop's throw is the answer, else UNLISTEN's.
: LISTENER-BODY ( -- )
   [: ACCEPT-UNTIL-STOPPED ;] catch {: code:n :}
   code 0 <> if code REPORT-STOPPED then
   [: UNLISTEN ;] catch {: closing:n :}
   LEAVING
   code 0 <> if code throw then
   closing 0 <> if closing throw then ;


: START-LISTENER ( -- )
   [: LISTENER-BODY ;] LISTENER-TASK TASK:ACTIVATE ;


\ The address's octet at that shift, in decimal.
: OCTET+ ( n n -- )
   rshift $FF and LOG:INT+ ;


\ The step of BIND-LISTENER the OS rejected, logged as
\ `<step> <a.b.c.d>:<port> failed, errno <n>` before E-SOCKET.
: REPORT-UNBOUND ( TCP4:errno n n str -- )
   {: cause:TCP4:errno address:n port:n step:str :}
   LOG:ERROR s" http" LOG:LINE
   step LOG:TEXT+  s"  " LOG:TEXT+
   address 24 OCTET+  s" ." LOG:TEXT+
   address 16 OCTET+  s" ." LOG:TEXT+
   address 8 OCTET+  s" ." LOG:TEXT+
   address 0 OCTET+
   s" :" LOG:TEXT+  port LOG:INT+
   s"  failed, errno " LOG:TEXT+  cause TCP4:ERRNO>N LOG:INT+
   LOG:;LINE
   E-SOCKET throw ;


: DROP-LISTENER ( -- )
   LISTENER@ TCP4:CLOSE-LISTENER DROP-STATUS
   0 LISTENER-CELL ! ;


: BIND-LISTENER ( n n -- ) {: address:n port:n :}
   address TCP4:ADDRESS port TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N LISTENER-CELL ! ENDOF
      failed OF address port s" bind to" REPORT-UNBOUND ENDOF
   ;MATCH
   LISTENER@ BACKLOG TCP4:LISTEN
   MATCH TCP4:status
      ok OF ENDOF
      failed OF DROP-LISTENER address port s" listen on" REPORT-UNBOUND ENDOF
   ;MATCH
   LISTENER@ TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N BOUND-PORT ! TCP4:ADDRESS>N BOUND-ADDRESS ! ENDOF
      failed OF
         DROP-LISTENER
         address port s" reading the bound address of" REPORT-UNBOUND
      ENDOF
   ;MATCH ;


\ The listener and the workers: the tasks a stop waits for.
: TASK-COUNT ( -- n )
   WORKER-COUNT @ 1+ ;


\ How long a stop waits for the tasks to leave their bodies: handler work up to
\ STOP-GRACE-MS, then a rejected peer's linger, plus STOP-MARGIN-MS. No read
\ waits past STOP-READ-MS once the flag rises (AWAIT-REQUEST, FILL), which
\ LINGER-MS covers; a worker still writing an answer is ended as a running
\ handler is.
: STOP-BOUND-MS ( -- n )
   STOP-GRACE-MS @ LINGER-MS + STOP-MARGIN-MS + ;


\ True once the listener and every worker have left their body, which is when
\ nothing of this server is serving any more. The tasks count themselves out
\ rather than the stop reading TASK:DONE?: a task's DONE state is stored after
\ its cleanup has run, so it arrives after the hint the task posted on its way
\ out, and a stop waiting for DONE? took its whole bound on a server with nothing
\ to do (measured: over 800 ms of the 900 ms http-test bound). A task still in
\ its cleanup has left its body and is one TASK:KILL joins rather than kills.
: TASKS-LEFT? ( -- bool )
   LEFT-COUNT @ TASK-COUNT = ;


: AWAIT-TASKS ( -- )
   STOP-BOUND-MS DEADLINE-AT {: deadline:n :}
   begin TASKS-LEFT? if exit then deadline TASK:WAIT-UNTIL 0= until ;


\ The backstop past the bound. A task still inside its body now is one the stop
\ had to kill, with the rest of that body unrun, and KILLED-TASKS says how many;
\ every task is killed either way, which is how its memory is given back and how
\ a task that has left its body is joined.
: KILL-TASKS ( -- )
   TASK-COUNT LEFT-COUNT @ - KILLED-COUNT !
   LISTENER-TASK TASK:KILL
   WORKER-COUNT @ 0 ?do
      i WORKER-TCB @ TASK:KILL
   loop ;


: PIPE-OPEN ( -- )
   WAKER AIO:WAKER-OPEN
   1 PIPED ! ;


: PIPE-CLOSE ( -- )
   PIPED @ 0= if exit then
   0 PIPED !
   WAKER AIO:WAKER-CLOSE ;


\ The rows vacant and taken from once the waker is open.
: OPEN-PARKING ( -- )
   PARK-SLOTS 0 ?do i VACATE loop
   0 ACCEPT-ARMED !
   0 WAKE-ARMED !
   PIPE-OPEN
   1 PARK-OPEN ! ;


\ A record is in CREW before it is carved, so CLOSE-CREW gives back an open
\ that failed part way.
: OPEN-CREW ( n -- ) {: workers:n :}
   workers 0 ?do
      i NEW-RECORD {: rec:^conn :}
      rec i CREW !
      rec ARENA-OPEN
   loop ;


: CLOSE-CREW ( -- )
   MAX-WORKERS 0 ?do
      i CREW @ {: rec:^conn :}
      rec NULL-PTR <> if
         NULL-PTR i CREW !
         rec ARENA-CLOSE
      then
   loop ;


\ Everything a running server holds beyond its listener.
: OPEN-RESOURCES ( n -- ) {: workers:n :}
   workers OPEN-CREW
   0 JOB-AT !
   0 JOB-N !
   0 ITEMS TASK:SEMAPHORE-INIT
   JOB-SLOTS ROOM TASK:SEMAPHORE-INIT
   0 START-READY TASK:SEMAPHORE-INIT
   OPEN-PARKING ;


: RELEASE-RESOURCES ( -- )
   DROP-LISTENER
   PIPE-CLOSE
   ITEMS TASK:SEMAPHORE-DESTROY
   ROOM TASK:SEMAPHORE-DESTROY
   START-READY TASK:SEMAPHORE-DESTROY
   CLOSE-CREW
   STATIC-CLOSE
   0 RUNNING ! ;


\ The outcome is dropped: an error is the startup throw START already holds in
\ START-ERROR, or E-TASK-NO-RESULT from a task stopped normally.
: JOIN-TASK ( ^n -- )
   TASK:JOIN
   MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH ;


: JOIN-STARTED ( -- )
   STARTED @ 0 ?do i WORKER-TCB @ JOIN-TASK loop ;


\ Under JOB-LOCK: n stop jobs, behind every job queued before them.
: PUSH-STOPS ( n -- )
   0 ?do 0 construct job stop JOB-PUT drop loop ;


\ Once the started tasks are joined, nothing writes START-TEXT.
: ROLLBACK ( -- )
   JOB-LOCK TASK:GET
   STARTED @ [: PUSH-STOPS ;] [: JOB-UNLOCK ;] finally
   JOIN-STARTED
   START-TEXT @ VEC:DELETE  NULL-PTR START-TEXT !
   RELEASE-RESOURCES ;


: ROLLBACK-START ( n -- ) {: code:n :}
   ROLLBACK
   code throw ;


\ Rolls back a start whose step failed and throws START-ERROR's code n with
\ that step's text; every step has signalled, so START-TEXT is written.
: START-FAILED ( n -- ) {: code:n :}
   START-TEXT @ {: v:^ :}
   NULL-PTR START-TEXT !
   [: ROLLBACK ;] catch {: rc:n :}
   rc 0<> if v VEC:DELETE rc throw then
   v code REASON:THROW-KEPT ;


\ Under JOB-LOCK.
: QUEUE-CALL ( n [ n -- ] -- ) {: arg:n q :}
   RUNNING @ 0= STOPPING? or if E-STATE throw then
   q arg construct job call JOB-PUT JOB-RUN ! ;


: CONNECTION? ( job -- bool )
   MATCH job
      connection OF true ENDOF
      call OF false ENDOF
      stop OF false ENDOF
      none OF false ENDOF
   ;MATCH ;


\ The job at that place, a connection closed unserved and any other dropped.
: DROP-JOB ( n -- ) {: at:n :}
   at JOB @ CONNECTION? 0= if exit then
   at JOB-ARG @ TCP4:>CONNECTION CLOSE-CONNECTION ;


\ Under JOB-LOCK: the job at that place dropped when it is a connection, its
\ place given back to ROOM, else moved down behind the jobs kept before it.
\ The count kept so far goes in and out.
: SIFT ( n n -- n ) {: kept:n at:n :}
   at JOB @ CONNECTION? if at DROP-JOB ROOM TASK:SIGNAL-SEM kept exit then
   at JOB-AT @ kept + MOVE-JOB
   kept 1+ ;


\ Under JOB-LOCK: the flag raised and the listener woken to read it, every
\ connection queued closed unserved, and a stop job for each worker queued
\ behind the calls, which keep their order. The counts of the connections
\ dropped stay in ITEMS (NEXT-JOB).
: STOP-QUEUE ( -- )
   1 STOPPING atomic-add drop
   WAKER AIO:WAKE
   0
   JOB-AT @ JOB-N @ + JOB-AT @ ?do i SIFT loop
   JOB-N !
   WORKER-COUNT @ PUSH-STOPS ;


\ Every job left once no task takes one: a connection no worker took is closed
\ unserved, and a call or a stop job is dropped.
: DRAIN-JOBS ( -- )
   JOB-AT @ JOB-N @ + JOB-AT @ ?do i DROP-JOB loop
   0 JOB-AT !
   0 JOB-N ! ;


\ Every row left once no task is: a polled one of a listener the stop killed,
\ whose poll AIO gave back as it ended; a held one's connection is its worker's.
: DRAIN-PARKED ( -- )
   PARK-SLOTS 0 ?do
      i PARK-PHASE @
      MATCH parking
         vacant OF ENDOF
         held OF i VACATE ENDOF
         polled OF i PARK-CONN @ CLOSE-CONNECTION i VACATE ENDOF
      ;MATCH
   loop ;


: LINGER-ROOM ( -- SPAN:span<u8> )
   0 LINGER-SCRATCH LINGER-CAP SPAN:MAKE ;


: REPLY-HEAD ( str n str n -- )
   {: id:str status:n type:str body-n:n :}
   SB-RESET
   s" HTTP/1.1 " SB-APPEND
   status FMT:SB-U
   SP SB-APPEND-C
   status REASON$ SB-APPEND
   s\" \r\nContent-Type: " SB-APPEND
   type SB-APPEND
   s\" \r\n" SB-APPEND
   id [: SB-APPEND ;] ID-LINE
   status BODYLESS? 0= if
      s" Content-Length: " SB-APPEND
      body-n FMT:SB-U
      s\" \r\n" SB-APPEND
   then
   s\" Connection: close\r\n\r\n" SB-APPEND ;


: CLOSE-REPLYING ( -- )
   REPLYING @ TCP4:>CONNECTION CLOSE-CONNECTION ;


: SEND-REPLY ( str n str str -- bool )
   {: id:str status:n type:str body:str :}
   id status type body STR:LEN REPLY-HEAD
   REPLYING @ TCP4:>CONNECTION {: conn:TCP4:connection :}
   conn SB$ WRITE-SPAN 0= if false exit then
   status BODYLESS? 0= if
      conn body WRITE-SPAN 0= if false exit then
   then
   conn LINGER-ROOM LINGER
   true ;


public

\ From the next START on, every request the server reads writes one LOG INFO
\ line, tag http: `req <id> <method> <route> <status> <n> B in <ms> ms`, id the
\ REQUEST-ID$ the answer's Request-Id header carries, route the pattern of the
\ route the request matched, n the body bytes sent and ms the whole
\ milliseconds from the end of the head's read to the line. A method the
\ request did not give, and the route of a request no route matched, is `-`.
\ In place of `<status> <n> B`, a send that failed writes `<status> unsent`, a
\ connection its handler took `taken`, and a request given no answer
\ `unanswered`. No header value is written. It lasts across STOP; E-STATE
\ while running.
: LOG ( -- )
   RUNNING @ 0 <> if E-STATE throw then
   1 LOGGING ! ;

\ Configure the incoming body bound before START. Zero accepts only empty
\ bodies; the setting persists across STOP and a failed START.
: BODY-CAP! ( n -- ) {: limit:n :}
   RUNNING @ 0 <> if E-STATE throw then
   limit 0 < if E-CAPACITY throw then
   limit BODY-LIMIT ! ;

\ Zero shares START's absolute deadline across head and body. A positive value
\ grants the body a fresh absolute deadline when its read begins, at the
\ handler's first BODY$. Progress renews neither. Past each
\ deadline the worker reads only the bytes the socket holds when its first read
\ finds that deadline passed, however late that read comes, and nothing once a
\ stop is raised. A request those bytes leave incomplete gets no answer: its
\ connection is closed plainly, so a peer still sending reads a reset.
: BODY-TIMEOUT! ( n -- ) {: ms:n :}
   RUNNING @ 0 <> if E-STATE throw then
   ms 0 < ms MAX-BODY-TIMEOUT-MS > or if E-CAPACITY throw then
   ms BODY-TIMEOUT-MS ! ;

: BODY-TIMEOUT ( -- n )
   BODY-TIMEOUT-MS @ ;

\ Opens what a request worker needs of its own (a database connection, say),
\ inside that worker, once it has claimed its record and before its first request.
\ START waits for every start hook; a throw fails START once every started
\ worker has run its exit hooks and been joined: the listener is closed,
\ RUNNING? is false and the same port can start again. Hooks stay registered
\ for every later server.
: ON-WORKER-START ( [ -- ] -- ) {: q :}
   HOOKS-OPEN
   START-HOOK-N @ HOOK-ROOM {: at:n :}
   q at START-HOOK !
   at 1+ START-HOOK-N ! ;


\ Gives it back, in the worker's own task through TASK:AT-EXIT, however the
\ worker ended.
: ON-WORKER-EXIT ( [ -- ] -- ) {: q :}
   HOOKS-OPEN
   EXIT-HOOK-N @ HOOK-ROOM {: at:n :}
   q at EXIT-HOOK !
   at 1+ EXIT-HOOK-N ! ;


\ How every error answer is rendered: the rejections the server makes itself
\ (400, 404, 405, 413, 431, 500, 501) and every ERROR! a handler calls, given
\ the response, the status, a short code and a message. The hook sets the
\ status and the body through the public response words; REQUEST-ID$ is the id
\ the fault was reported under, which the server writes as the answer's
\ Request-Id header itself. It replaces the plain-text default, one line
\ of `code: message (request id)`. For a rejection or a fault the hook runs
\ outside the handler's boundary under the worker's own catch: a hook that
\ throws there is reported on stderr under the request id, and the client gets
\ the plain-text default with code error_hook and the status it was owed, so
\ the worker answers and takes the next connection.
: ON-ERROR ( [ response n str str -- ] -- ) {: q :}
   HOOKS-OPEN
   q 0 ERROR-HOOK ! ;


\ The Cache-Control value a static file is sent with, given its path. It
\ replaces the default, `no-cache` for every file.
: CACHE-RULE! ( [ str -- str ] -- ) {: q :}
   HOOKS-OPEN
   q 0 CACHE-HOOK ! ;


\ The static path that answers a GET or HEAD whose own path names no file,
\ given that path; an empty answer is no fallback, which is the default. A
\ single-page application answers its client routes with its one page this
\ way.
: FALLBACK-RULE! ( [ str -- str ] -- ) {: q :}
   HOOKS-OPEN
   q 0 FALLBACK-HOOK ! ;


\ Queues the call `n q execute` for a request worker, which runs it as it runs
\ a request: WORKER-SLOT holds there, the ON-WORKER-START resources are open,
\ and a throw is one LOG:ERROR line, tag http, `call failed, throw <code>
\ <name>: <text>`, name and text when the code is declared, before the worker
\ goes on. Calls and connections are taken in the order they
\ were queued. It never waits: the queue's columns grow to hold every job, so
\ a caller always finds room for each call it has outstanding, and only a
\ mapping the memory rejects throws. Outside a run, or once STOP has begun, it
\ is E-STATE.
: SUBMIT ( n [ n -- ] -- )
   JOB-LOCK TASK:GET
   [: QUEUE-CALL ;] [: JOB-UNLOCK ;] finally ;


\ How many jobs wait for a worker: connections accepted, or parked and
\ readable again, calls SUBMIT queued and, while STOP runs, its stop jobs;
\ the one a worker is serving is not counted. 0 outside a run.
: QUEUED ( -- n )
   JOB-LOCK TASK:GET
   [: JOB-N @ ;] [: JOB-UNLOCK ;] finally ;


\ The connection and the peer's bytes past what the worker read (valid until the
\ handler ends); the taker closes it, or REPLY does. E-STATE outside a handler
\ or a second time.
: TAKE-OVER ( request -- TCP4:connection str ) {: subject:request :}
   subject CONN-OF-REQUEST {: rec:^conn :}
   rec HOLDING
   TAKEN rec CONN-HOLDER !
   construct access handed-off rec ACCESS-STATE!
   0 rec CONN-SERVING-LIVE !
   rec CONN-SERVING @
   rec rec IN-AT@ rec AVAIL SPAN$ ;


\ One whole answer on a connection a handler took, from any task: the status,
\ the content type and the body, with Connection: close and Request-Id the id
\ given, a copy of the REQUEST-ID$ its handler read; a BODYLESS? status
\ sends no length and no body. Then the lingering close an answered worker
\ connection gets. True when the OS took every byte, false when a write failed
\ (the peer has reset the connection). The head is built in the calling task's
\ string builder, so a head past its room is E-STR-CAPACITY. REPLY closes the
\ connection on every way out, a throw or a TASK:HALT included.
: REPLY ( TCP4:connection str n str str -- bool )
   {: conn:TCP4:connection id:str status:n type:str body:str :}
   conn TCP4:CONNECTION>N REPLYING !
   id status type body [: SEND-REPLY ;] [: CLOSE-REPLYING ;] finally ;


\ The address and port to listen on, how many request workers to run, and how
\ long a connection may stay silent before it is closed.
STRUCTURE config DERIVE addr
   FIELD address n
   FIELD port n
   FIELD workers n
   FIELD idle ms
;STRUCTURE


private

\ Opens a reason `HTTP:START's <name> <value><unit>: expected `.
: START-SETTING ( str n str -- ) {: name:str value:n unit:str :}
   REASON:OPEN s" HTTP:START's " REASON:APPEND name REASON:APPEND
   s"  " REASON:APPEND value FMT:INT$ REASON:APPEND unit REASON:APPEND
   s" : " REASON:APPEND REASON:EXPECTED ;

public


\ Every hook and route is registered before START: a running server makes each
\ hook and route word E-STATE, and a worker reads the route table unordered,
\ while a word reaches a running task only through a channel that orders
\ (src/lib/task.f). Route strings must outlive the server.
: START ( ^config -- )
   {: cfg:^config :}
   cfg HTTP-CONFIG:ADDRESS @ {: address:n :}
   cfg HTTP-CONFIG:PORT @ {: port:n :}
   cfg HTTP-CONFIG:WORKERS @ {: workers:n :}
   cfg HTTP-CONFIG:IDLE @ MS>N {: idle:n :}
   RUNNING @ 0 <> if E-STATE throw then
   workers 1 < workers MAX-WORKERS > or if
      s" workers" workers s" " START-SETTING
      s" 1 to " REASON:APPEND MAX-WORKERS FMT:INT$ REASON:APPEND
      REASON:FIX s" give how many request workers to run" REASON:APPEND
      E-WORKERS REASON:STOP
   then
   idle 1 < if
      s" idle" idle s"  ms" START-SETTING s" at least 1 ms" REASON:APPEND
      REASON:FIX
      s" give how long a connection may stay silent, 1 ms or more" REASON:APPEND
      E-WORKERS REASON:STOP
   then
   idle IDLE-MS !
   workers WORKER-COUNT !
   0 STOPPING !
   0 CLAIMED !
   0 ENDED-COUNT !
   0 LEFT-COUNT !
   0 START-ERROR atomic!
   0 STARTED !
   0 ACCEPTED-COUNT !
   MAKE-WORKERS
   address port BIND-LISTENER
   [: workers OPEN-RESOURCES ;] catch {: code:n :}
   code 0 <> if RELEASE-RESOURCES code throw then
   1 RUNNING !
   [: START-WORKERS ;] catch {: launch-code:n :}
   launch-code 0 <> if
      STARTED @ WORKER-TCB @ TASK:KILL
      launch-code ROLLBACK-START
   then
   WAIT-START {: hook-code:n :}
   hook-code 0 <> if hook-code START-FAILED then
   [: START-LISTENER ;] catch {: listener-code:n :}
   listener-code 0 <> if
      LISTENER-TASK TASK:KILL
      listener-code ROLLBACK-START
   then
   START-READY TASK:WAIT-SEM
   START-ERROR atomic@ {: arm-code:n :}
   arm-code 0 <> if
      LISTENER-TASK JOIN-TASK
      arm-code START-FAILED
   then ;


: PORT ( -- n )
   BOUND-PORT @ ;


\ The address the listener actually bound, which is what a package deciding
\ whom to trust on this server must ask rather than the configuration.
: ADDRESS ( -- n )
   BOUND-ADDRESS @ ;


\ How many of the server's tasks reached the end of their own body, counted by
\ the tasks themselves, and how many there were.
: ENDED-TASKS ( -- n )
   ENDED-COUNT @ ;


: TASK-TOTAL ( -- n )
   TASK-COUNT ;


\ How many of them the last stop had to kill past its bound instead of waiting
\ out. Zero is a server every task of which ended itself.
: KILLED-TASKS ( -- n )
   KILLED-COUNT @ ;


\ Asks the listener and every worker to end - the flag the listener reads, and
\ one stop job for each worker, queued behind every call SUBMIT queued before
\ the flag - waits for them to end their own bodies to STOP-BOUND-MS, and then
\ gives back everything the server took. A request still being read ends
\ unserved at once; a running handler has STOP-GRACE-MS. The flag rises under
\ JOB-LOCK, so a SUBMIT has queued its call before it or is E-STATE. The
\ stopper names itself before it raises the flag, so every task that sees the
\ flag has somebody to hint at. The kill is only the backstop past the bound: a
\ handler still running after the grace is killed with the rest of its body
\ unrun, which is why KILLED-TASKS is public.
\
\ Nothing waits on the queue, which grows to take the stop jobs. The
\ connections queued when the flag rises are closed unserved, and the room
\ they give back lets go a listener waiting for it, which then closes the one
\ it holds. The listener closes every parked connection as it leaves. The
\ calls run in order, within the grace as handlers do. What is still queued or
\ parked once every task has been joined - behind a worker or with a listener
\ the stop killed - is dropped then: a connection closed, a call unrun.
: STOP ( -- )
   RUNNING @ 0= if E-STATE throw then
   TASK:SELF 0 STOPPER-TCB !
   JOB-LOCK TASK:GET
   [: STOP-QUEUE ;] [: JOB-UNLOCK ;] finally
   AWAIT-TASKS
   CLOSE-PARKING
   KILL-TASKS
   DRAIN-JOBS
   DRAIN-PARKED
   RELEASE-RESOURCES ;


: RUNNING? ( -- bool )
   RUNNING @ 0 <> ;


;package
