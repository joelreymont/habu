\ http.f - the HTTP/1.1 server: a listener task on an IPv4 address and a task
\ of its own for each connection it accepts, which serves that connection's
\ requests in turn, one handler per request in a catch boundary (a throw
\ answers 500 with the request id), and waits for a kept-alive connection's
\ next request itself, up to IDLE-MS. A handler runs once the head is read;
\ the body is read when the handler asks for it (BODY$, READ), and what it
\ leaves unread is read before the answer (DRAIN). An answer goes once its
\ handler has returned, but one in pieces (WRITE) longer than the connection's
\ room goes as the room fills, its head first. After LOG, every request read
\ writes one LOG INFO access line, and a connection that ends before its first
\ request writes one line saying why. A handler adds to its request's
\ access line with NOTE, up to NOTES-MAX bytes: the notes, each `, <text>` in
\ call order, follow the outcome and precede the milliseconds, so what the
\ handler knows of the request joins its one line. They live in the request's
\ record with its other per-request text and are emptied once the line is
\ written.
\ While a handler runs, its connection's task reads nothing: a handler that
\ wants to stop work nobody waits for asks HTTP:CLIENT-GONE?.
\ A connection's task ends with its connection. HTTP's cleanup, the last the
\ task runs, pushes its record on ENDED and wakes the listener, which joins
\ the task and frees it and the record. spec/HttpServe.tla is the machine of
\ BIND, START, STOP, the listener and the connection tasks.
\ Beside its IPv4 socket the server may listen on a unix socket at a path,
\ which it binds itself, opens and closes with the IPv4 one and accepts on
\ with the same listener; HTTP:UNIX? tells a request that came over it.
\ Requires http-arena.f, http-request.f, http-response.f, http-router.f and
\ http-static.f.
\ STORAGE CLASS. PROCESS-WIDE: one server per image; its tables and the LOG
\ flag are written before START, and per-request state is each connection's
\ record (http-arena.f).
\ TASK-LOCAL: REPLY's connection and drain room.
require src/lib/net/http-static.f
require src/lib/task.f
require src/lib/os-socket.f
require src/lib/fd.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-lock.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/process.f require src/lib/fs-anchored.f [then]
require src/lib/memory.f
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
require src/lib/adt/nullable.f
require src/lib/adt/option.f
require src/lib/byte-buffer.f
require src/lib/adt/result.f
require src/os/env-base.f

package HTTP

private

$7FFFFFFF constant BACKLOG        \ the most listen takes: the kernel's own setting bounds it
$100000 constant TASK-STACK
$C8 constant LINGER-MS            \ how long a rejected peer may still be sending
$100 constant LINGER-CAP          \ bytes one drain read takes from a lingering peer
$C8 constant STOP-MARGIN-MS       \ scheduling slack and one window's parse
variable STOP-GRACE-MS            \ how long a stop waits for running handlers
$2710 STOP-GRACE-MS !
\ how long a stop's wait lingers for the first byte of a request on its way
variable REQUEST-LINGER-MS
$C8 REQUEST-LINGER-MS !

ENUM served keep-open answered silent taken ;ENUM

TASK:SEMAPHORE START-READY

\ What a leaving connection task and STOP wake; the listener polls it.
TYPED-VARIABLE WAKER AIO:waker SCRATCH-ONLY
SCRATCH-VARIABLE PIPED            \ set while the waker is open

\ The listener waits at once on an accept poll per listening socket and the
\ waker's poll; a flag is set while its ticket is in the group, unawaited.
AIO:GROUP LISTENING
-1 constant ACCEPT-TAG
-2 constant WAKE-TAG
-3 constant UNIX-TAG
TYPED-VARIABLE ACCEPT-TICKET AIO:ticket SCRATCH-ONLY
TYPED-VARIABLE WAKE-TICKET AIO:ticket SCRATCH-ONLY
TYPED-VARIABLE UNIX-TICKET AIO:ticket SCRATCH-ONLY
SCRATCH-VARIABLE ACCEPT-ARMED
SCRATCH-VARIABLE WAKE-ARMED
SCRATCH-VARIABLE UNIX-ARMED

TASK-STACK TASK:TASK LISTENER-TASK

\ The task STOP runs on, in the entry type tasks live in. Zero is the main
\ thread's own record, which is the thread every caller of STOP is on, so a
\ hint before the first stop still reaches a thread that re-checks.
1 TYPED-BUFFER STOPPER-TCB ^n SCRATCH-ONLY

\ Every record made and not yet given back, linked through next and prev. The
\ listener alone writes it while it runs, STOP once it has joined the listener.
TYPED-VARIABLE LIVE nullable<conn> SCRATCH-ONLY
\ The records whose task has left, newest first through gone, as n, 0 for
\ none: any task pushes, the listener takes them all at once.
SCRATCH-VARIABLE ENDED

SCRATCH-VARIABLE LISTENER-CELL    \ the listening socket the run serves, 0 once dropped
SCRATCH-VARIABLE UNIX-CELL        \ the unix listening socket, 0 for none
SCRATCH-VARIABLE UNIX-LOCK        \ its path's lock descriptor plus 1, 0 for none
TYPED-VARIABLE UNIX-PATH nullable<VEC:vector<u8>> SCRATCH-ONLY  \ its path while open
\ The listener adopted from the socket systemd passed, 0 for none. It lives as
\ long as the process, so connections queue on it while no START serves.
SCRATCH-VARIABLE ADOPTED
\ The listener's spare descriptor, a socket, plus 1, 0 for none: START opens it,
\ SHED trades it for the connection it answers, STOP closes it.
SCRATCH-VARIABLE SPARE
SCRATCH-VARIABLE BOUND-PORT
SCRATCH-VARIABLE BOUND-ADDRESS
SCRATCH-VARIABLE ACCEPTED-COUNT   \ connections the listener has accepted since START
SCRATCH-VARIABLE STARTED-COUNT    \ connection tasks started since START
SCRATCH-VARIABLE LEFT-COUNT       \ tasks that left their body, however they left it
SCRATCH-VARIABLE KILLED-COUNT     \ tasks a stop had to kill past its bound
SCRATCH-VARIABLE START-ERROR      \ the throw code of the listener's arming
TYPED-VARIABLE START-TEXT nullable<VEC:vector<u8>> SCRATCH-ONLY  \ the text it stated
variable LOGGING                  \ set by LOG: each request read writes its line

\ REPLY's drain room: a taker drains into this, not into a record's input.
\ REPLYING is the connection REPLY's close takes on every way out.
TASK:+USER REPLYING n
LINGER-CAP TASK:+USERS LINGER-SCRATCH u8

CAST: >GONE ( n -- nullable<conn> )

public

private

: LISTENER@ ( -- TCP4:listener )
   LISTENER-CELL @ TCP4:>LISTENER ;


: UNIX@ ( -- TCP4:listener )
   UNIX-CELL @ TCP4:>LISTENER ;



\ A hint at the task that STOP runs on, so a stop parks in the kernel rather
\ than polling. A task moves its count before the hint, which is what lets the
\ stopper trust one hint - WAKE is a hint and not a message (src/lib/task.f),
\ so it re-reads the count after each one.
: HINT-STOPPER ( -- )
   STOPPING? 0= if exit then
   0 STOPPER-TCB @ TASK:WAKE ;


\ The listener's last act: it counts itself out of the server's work.
: LEAVING ( -- )
   1 LEFT-COUNT atomic-add drop
   HINT-STOPPER ;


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
   -1 rec CONN-STATED !
   0 rec CONN-JSON-TYPED !
   rec DROP-BODY ;


\ True when the answer's head has gone: no other answer may follow it, so its
\ connection closes as it stands.
: CUT ( ^conn -- bool ) {: rec:^conn :}
   rec BEGUN? 0= if false exit then
   construct answering broken rec CONN-ANSWER !
   true ;


\ Whether the code is that of a WRITE whose send failed: the peer's doing.
: SEND-FAILED? ( ^conn n -- bool ) {: rec:^conn code:n :}
   code E-BODY-WRITE = rec BROKEN? and ;


\ The error hook runs outside the handler's boundary for a rejection and for a
\ fault, under a catch of its own. A hook that throws there is reported like a
\ handler's fault, whatever it built is dropped, and the client gets the plain
\ text default under the status it was owed, so the task still answers and
\ lives on. PLAIN-ERROR is called directly: ERROR! would run the same hook. With
\ no memory for that text the status goes alone.
: HOOK-FAULT ( ^conn n -- ) {: rec:^conn code:n :}
   code 0= if exit then
   rec code SEND-FAILED? 0= if rec code REPORT-FAULT then
   rec CUT if exit then
   rec DROP-ANSWER
   [: rec RESPONSE-OF rec SLOT-STATUS@ s" error_hook"
      s" the error hook did not finish this answer" PLAIN-ERROR ;]
   catch {: failed:n :}
   failed 0= if exit then
   rec failed REPORT-FAULT
   rec DROP-ANSWER ;


: FAULT-RESPONSE ( ^conn -- ) {: rec:^conn :}
   rec DROP-ANSWER
   rec RESPONSE-OF 500 s" internal"
   s" the handler did not finish this request" ERROR! ;


\ Waits REQUEST-LINGER-MS, or to the deadline if sooner, for the first byte of
\ a request a stop finds on its way: true once the peer speaks.
: LINGER-FOR-REQUEST ( TCP4:connection n -- bool )
   {: conn:TCP4:connection deadline:n :}
   REQUEST-LINGER-MS @ >MS TIME:DEADLINE deadline min {: ends:n :}
   begin
      conn ends WAIT-READABLE-WAKE if true exit then
      mono-ns ends >=
   until
   false ;


\ Waits for a request's first byte, none buffered: true once the peer speaks or
\ the deadline passes (FILL tells which); under a stop, LINGER-FOR-REQUEST's answer.
: AWAIT-REQUEST ( TCP4:connection n -- bool )
   {: conn:TCP4:connection deadline:n :}
   begin
      STOPPING? if conn deadline LINGER-FOR-REQUEST exit then
      mono-ns deadline >= if true exit then
      conn deadline WAIT-READABLE-WAKE
   until
   true ;


\ How a wait for a request's first byte ended.
ENUM opening opened ended late broken stopped ;ENUM


: OUTCOME>OPENING ( fill-outcome -- opening )
   MATCH fill-outcome
      filled OF construct opening opened ENDOF
      ended OF construct opening ended ENDOF
      late OF construct opening late ENDOF
      broken OF construct opening broken ENDOF
   ;MATCH ;


\ Opened once a byte of the next request is read; else why none will come, and
\ stopped when a stop's linger ended with none.
: REQUEST-OPENING ( TCP4:connection ^conn n -- opening )
   {: conn:TCP4:connection rec:^conn deadline:n :}
   rec AVAIL 0 > if construct opening opened exit then
   conn rec deadline READ-FIRST
   MATCH first-read
      taken OF construct opening opened ENDOF
      empty OF
         conn deadline AWAIT-REQUEST 0= if
            construct opening stopped exit
         then
         conn rec deadline FILL OUTCOME>OPENING
      ENDOF
      closed OF construct opening ended ENDOF
      failed OF construct opening broken ENDOF
   ;MATCH ;


\ A request has no body to read until its head's framing passes, so a head
\ rejected before then drains nothing; one past the cap is awaited, and drained.
: READ-REQUEST ( TCP4:connection ^conn n -- parse-result )
   {: conn:TCP4:connection rec:^conn deadline:n :}
   construct body-phase whole rec CONN-BODY-STATE !
   rec MAKE-ROOM
   rec IN-AT@ {: start:n :}
   conn rec deadline READ-HEAD {: head:parse-result :}
   head COMPLETE? 0= if head exit then
   rec start PARSE-HEAD {: parsed:parse-result :}
   parsed COMPLETE? 0= if parsed exit then
   rec HOST-OK? 0= if BAD exit then
   rec DECIDE-KEEP-ALIVE
   rec FIND-ROUTE {: route:n :}
   route rec ROUTE-AT!
   route ROUTE-BODY-CAP {: cap:n :}
   rec CHECK-BODY {: framing:parse-result :}
   framing COMPLETE? 0= if framing exit then
   rec cap BODY-AWAIT
   rec cap CHECK-LENGTH ;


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
\ ANSWER rejects the request, so that throw is no fault, nor is a WRITE's whose
\ send failed.
: FAULT? ( ^conn n -- bool ) {: rec:^conn code:n :}
   code 0= if false exit then
   rec code SEND-FAILED? if false exit then
   code E-BODY-READ <> if true exit then
   rec BODY-REJECTED? 0= ;


\ The handler, then the check of the length it stated. An answer that is the
\ taker's or a rejected body read's is not held to it.
: RUN-HANDLER ( ^conn -- ) {: rec:^conn :}
   rec DISPATCH
   rec CONN-HOLDER @ TAKEN = rec BODY-REJECTED? or if exit then
   rec LENGTH-AGREES ;


\ Every fault answer is a 500, stored before the hook runs so that a hook that
\ throws before setting it still leaves the status the client is owed. A fault
\ after the answer's head has gone gets none, and ANSWER answers one after a
\ rejected body read. True when the handler took the connection, which is then
\ owed no answer at all.
: HANDLE-REQUEST ( ^conn -- bool ) {: rec:^conn :}
   OFFERED rec CONN-HOLDER !
   [: rec RUN-HANDLER ;] catch {: code:n :}
   rec code FAULT? {: fault:bool :}
   fault if rec code REPORT-FAULT then
   rec WITHDRAW if true exit then
   fault 0= if false exit then
   rec CUT rec BODY-REJECTED? or if false exit then
   500 rec SLOT-STATUS!
   [: rec FAULT-RESPONSE ;] catch {: failed:n :}
   rec failed HOOK-FAULT
   false ;


: CLOSE-CONNECTION ( TCP4:connection -- )
   TCP4:CLOSE DROP-STATUS ;


\ The 500 for a connection nothing is left to serve, true when the send went;
\ the shutdown lets the client read it and its end before any close.
: REFUSE ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn s\" HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
   TCP4:TRY-SEND
   MATCH TCP4:slice-result
      moved OF drop true ENDOF
      empty OF false ENDOF
      failed OF drop false ENDOF
   ;MATCH {: sent:bool :}
   conn TCP4:BOTH TCP4:SHUTDOWN DROP-STATUS
   sent ;


: DISCARD ( TCP4:connection SPAN:span<u8> -- bool ) {: conn:TCP4:connection room :}
   conn room SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF drop true ENDOF
      closed OF drop false ENDOF
      empty OF true ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ Waits in poll(2): an AIO wait allocates, and a 500 for want of memory lingers
\ too. A halt waits until the peer speaks or the mono-ns deadline passes.
: LINGER-WAIT ( TCP4:connection n -- bool )
   {: conn:TCP4:connection deadline:n :}
   conn TCP4:CONNECTION>N {: sock:n :}
   begin
      sock AIO:READABLE deadline TIME:LEFT MS>N OS-SOCKET:POLL nip {: rc:n :}
      rc negate FD:EINTR# <> if rc 0 > exit then
      mono-ns deadline >= if false exit then
   again ;


\ Half-closes, then drains until the peer stops or LINGER-MS passes, so a peer
\ still sending reads the answer instead of a reset. The caller closes after.
: LINGER ( TCP4:connection SPAN:span<u8> -- ) {: conn:TCP4:connection room :}
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-STATUS
   LINGER-MS >MS TIME:DEADLINE {: deadline:n :}
   begin
      mono-ns deadline > if exit then   \ a sending peer is always readable
      conn deadline LINGER-WAIT 0= if exit then
      conn room DISCARD 0= if exit then
   again ;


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


\ The request's notes, as NOTE gave them, in one text.
: NOTES+ ( ^conn -- ) {: rec:^conn :}
   rec CONN-NOTES @ {: v:^ :}
   v VEC:COUNT 0= if exit then
   v VEC:BYTES LOG:TEXT+ ;


\ The notes given back with their room: a record between requests holds none.
: NOTES-EMPTY ( ^conn -- ) {: rec:^conn :}
   rec CONN-NOTES @ {: v:^ :}
   v 0 VEC:RESIZE
   v 0 VEC:TRIM ;


: ;ACCESS-LINE ( ^conn -- ) {: rec:^conn :}
   rec NOTES+
   s"  in " LOG:TEXT+
   rec START-NS@ TIME:ELAPSED-MS LOG:INT+
   s"  ms" LOG:TEXT+
   LOG:;LINE ;


\ began is the mono-ns the connection's task started at.
: UNOPENED-LINE ( ^conn str n -- ) {: rec:^conn why:str began:n :}
   LOG:INFO s" http" LOG:LINE
   s" connection " LOG:TEXT+  rec CONN-NUMBER @ LOG:INT+
   s"  ended before a request, " LOG:TEXT+  why LOG:TEXT+
   s"  in " LOG:TEXT+  began TIME:ELAPSED-MS LOG:INT+  s"  ms" LOG:TEXT+
   LOG:;LINE ;


\ The line owed to a connection that ended before its first request: none
\ after a request was read, and none for a stop.
: UNOPENED ( ^conn opening n -- ) {: rec:^conn how:opening began:n :}
   LOGGING @ 0= if exit then
   rec CONN-SEQ @ 0<> if exit then
   how MATCH opening
      opened OF ENDOF
      ended OF rec s" the peer closed" began UNOPENED-LINE ENDOF
      late OF rec s" the deadline passed" began UNOPENED-LINE ENDOF
      broken OF rec s" the read failed" began UNOPENED-LINE ENDOF
      stopped OF ENDOF
   ;MATCH ;


\ The line of an answer that did not all go, and why.
: CUT-LINE ( ^conn str -- ) {: rec:^conn why:str :}
   rec ACCESS-LINE
   rec RESPONSE-OF STATUS@ LOG:INT+  why LOG:TEXT+
   rec ;ACCESS-LINE ;


\ Writes the line owed to a request given an id, its notes included, and makes
\ the record unrequested with no notes; the answer's first send moves it to
\ undelivered, one its peer stopped reading to unread, its last to delivered,
\ and TAKE-OVER to handed-off.
: ACCESS-LOG ( ^conn -- ) {: rec:^conn :}
   LOGGING @ 0<> if
      rec ACCESS-STATE@
      MATCH access
         unrequested OF ENDOF
         unanswered OF
            rec ACCESS-LINE  s" unanswered" LOG:TEXT+  rec ;ACCESS-LINE
         ENDOF
         undelivered OF rec s"  unsent" CUT-LINE ENDOF
         unread OF rec s"  unread" CUT-LINE ENDOF
         delivered OF
            rec ACCESS-LINE
            rec RESPONSE-OF STATUS@ LOG:INT+  s"  " LOG:TEXT+
            rec NO-BODY? if 0 else rec BODY-LEN@ then LOG:INT+  s"  B" LOG:TEXT+
            rec ;ACCESS-LINE
         ENDOF
         handed-off OF
            rec ACCESS-LINE  s" taken" LOG:TEXT+  rec ;ACCESS-LINE
         ENDOF
      ;MATCH
   then
   rec NOTES-EMPTY
   construct access unrequested rec ACCESS-STATE! ;


\ An answer begun in its handler keeps what its sends made of its access line.
: SENT ( TCP4:connection ^conn -- bool ) {: conn:TCP4:connection rec:^conn :}
   rec BEGUN? 0= if construct access undelivered rec ACCESS-STATE! then
   conn rec RESPONSE-OF SEND {: sent:bool :}
   sent if construct access delivered rec ACCESS-STATE! then
   sent ;


: RENDER-REJECTION ( ^conn n -- ) {: rec:^conn status:n :}
   status 400 = if rec RESPONSE-OF 400 s" bad_request"
      s" the request line or a header is not valid HTTP" ERROR! exit then
   status 408 = if rec RESPONSE-OF 408 s" request_timeout"
      s" the request body stopped arriving before it was whole" ERROR! exit then
   status 413 = if rec RESPONSE-OF 413 s" body_too_large"
      s" the request body is larger than this server accepts" ERROR! exit then
   status 431 = if rec RESPONSE-OF 431 s" headers_too_large"
      s" the request header block is larger than this server accepts" ERROR! exit then
   rec RESPONSE-OF 501 s" not_implemented"
   s" this server does not implement that transfer coding" ERROR! ;


\ Answers a rejected request with its status and closes after, dropping what a
\ handler built; status 0 (a head's deadline passed, the connection failed) is
\ no answer.
: REJECT ( TCP4:connection ^conn n -- served ) {: conn:TCP4:connection rec:^conn status:n :}
   status 0= if construct served silent exit then
   rec DROP-ANSWER
   0 rec KEEP-ALIVE!
   status rec SLOT-STATUS!
   [: rec status RENDER-REJECTION ;] catch {: failed:n :}
   rec failed HOOK-FAULT
   conn rec SENT 0= if construct served silent exit then
   construct served answered ;


\ How the body stood once the handler's answer could go: whole, or short of
\ whole, which closes the connection after the answer.
ENUM drained whole short ;ENUM


: BODY-END ( ^conn -- drained )
   construct body-phase whole BODY-PHASE? if construct drained whole exit then
   construct drained short ;


\ A body a peer that expects 100-continue holds until a 100 it is not sent.
: HELD-BODY? ( ^conn -- bool ) {: rec:^conn :}
   rec construct body-phase unread BODY-PHASE? 0= if false exit then
   rec EXPECTS-CONTINUE? ;


\ Reads the rest of the body by the body deadline, dropping it: a declared
\ length whole, past the cap too, a chunked one to the cap. Its failure is not
\ the request's: READ-RESULT stays as the handler or the head's check left it.
: DRAIN-READ ( ^conn -- ) {: rec:^conn :}
   rec CONN-READ-RESULT @ {: result:parse-result :}
   begin rec MEM-MAX-N BODY-NEXT STR:LEN 0= until
   result rec CONN-READ-RESULT ! ;


\ A drain that threw: its request's answer still goes, on a connection that
\ closes after it.
: REPORT-SHORT-DRAIN ( ^conn n -- ) {: rec:^conn code:n :}
   LOG:WARN s" http" LOG:LINE
   s" request " LOG:TEXT+  rec SLOT-ID$ LOG:TEXT+
   s"  drain failed, throw " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE ;


\ A read that throws, a memory fault in its wait among them, leaves the body
\ short, as a deadline or a peer's close does: no fault of the request's.
: DRAIN-CAUGHT ( ^conn -- drained ) {: rec:^conn :}
   [: rec DRAIN-READ ;] catch {: code:n :}
   code 0<> if
      rec code REPORT-SHORT-DRAIN
      construct body-phase failed rec CONN-BODY-STATE !
   then
   rec BODY-END ;


\ An answer waits until the body left unread is read: a proxy may turn an
\ answer sent mid-body into a reset. A body whose BODY$ threw is not read on.
: DRAIN ( ^conn -- drained ) {: rec:^conn :}
   rec construct body-phase whole BODY-PHASE? if construct drained whole exit then
   rec HELD-BODY?  rec CONN-BODY-WAY @ construct body-way gathering BODY-WAY-EQ  or
   if construct drained short exit then
   rec DRAIN-CAUGHT ;


\ Before an answer goes the body left unread is drained; the connection closes
\ after the answer when that ends short or the server is stopping.
: DRAINED ( TCP4:connection ^conn -- ) {: conn:TCP4:connection rec:^conn :}
   rec DRAIN
   MATCH drained
      whole OF STOPPING? if 0 rec KEEP-ALIVE! then ENDOF
      short OF 0 rec KEEP-ALIVE! ENDOF
   ;MATCH ;


\ A taker owns a taken connection and a failed body read gets its rejection. For
\ an answer already flowing DRAINED finds its body drained and reads STOPPING?
\ again.
: ANSWER ( TCP4:connection ^conn -- served ) {: conn:TCP4:connection rec:^conn :}
   rec MAKE-ID
   rec HANDLE-REQUEST if
      construct served taken exit
   then
   rec BODY-REJECTED? if conn rec rec CONN-READ-RESULT @ BODY-STATUS REJECT exit then
   conn rec DRAINED
   conn rec SENT 0= if construct served silent exit then
   rec KEEP-ALIVE@ 0 <> if construct served keep-open exit then
   construct served answered ;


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


\ A throw before a request's first byte has no request to answer, so it ends the
\ connection; one while its head is read is answered here, and one while a
\ handler reads its body is that handler's fault.
: SERVE-ONE-RUN ( TCP4:connection ^conn n -- served )
   {: conn:TCP4:connection rec:^conn began:n :}
   rec IDLE-MS @ READ-DEADLINE {: deadline:n :}
   rec SLOT-RESET
   rec FRONT
   conn rec deadline REQUEST-OPENING {: how:opening :}
   how MATCH opening
      opened OF false ENDOF
      ended OF true ENDOF
      late OF true ENDOF
      broken OF true ENDOF
      stopped OF true ENDOF
   ;MATCH if
      rec how began UNOPENED
      construct served silent exit
   then
   [: conn rec deadline READ-REQUEST rec CONN-READ-RESULT ! ;] catch {: code:n :}
   code 0 <> if conn rec code READ-FAULT exit then
   rec CONN-READ-RESULT @ {: result:parse-result :}
   result COMPLETE? if conn rec ANSWER exit then
   result REJECTION-STATUS {: status:n :}
   status 0= if construct served silent exit then
   rec MAKE-ID
   rec DRAIN drop
   conn rec status REJECT ;


\ The record is the task's own, whose access line is written and which is
\ finished on every way out, a throw or a halt included.
: SERVE-ONE ( TCP4:connection ^conn n -- served )
   [: SERVE-ONE-RUN ;] [: SELF-CONN ACCESS-LOG  SELF-CONN SLOT-FINISH ;] finally ;


\ What a record's after is until AFTER-TAKE! sets one: nothing to run.
: NO-AFTER ( ^conn -- ) {: rec:^conn :}
   [: drop ;] rec CONN-AFTER !
   0 rec CONN-AFTER-ARG ! ;


: RUN-AFTER ( ^conn -- ) {: rec:^conn :}
   rec CONN-AFTER-ARG @ rec CONN-AFTER @ execute ;


\ What WS uses to run a socket's calls on the connection's task after
\ TAKE-OVER: once the handler returns with the connection taken, the task runs
\ q given n, then ends. A request the calling task does not serve is E-HANDLE.
: AFTER-TAKE! ( n [ n -- ] request -- ) {: arg:n q subject:request :}
   subject CONN-OF-REQUEST {: rec:^conn :}
   q rec CONN-AFTER !
   arg rec CONN-AFTER-ARG ! ;


\ One connection until a request says otherwise; its next request is awaited
\ up to IDLE-MS. A peer that has been answered and not kept is lingered on
\ before SERVE-CONNECTION's close; one that is gone or silent is not.
: SERVE-UNTIL-CLOSED ( ^conn n -- ) {: rec:^conn began:n :}
   rec CONN-SERVING @ {: conn:TCP4:connection :}
   begin
      rec NO-AFTER
      conn rec began SERVE-ONE
      MATCH served
         keep-open OF ENDOF
         answered OF conn rec IN-BUF LINGER exit ENDOF
         silent OF exit ENDOF
         taken OF rec RUN-AFTER exit ENDOF
      ;MATCH
   again ;


\ Closes the connection unless a taker holds it or it is closed: the CAS of
\ serving-live from 1 to 0 decides, so it closes once. A close would end a
\ CUT-UNTOLD? answer as if it were whole, so that one ends in a reset.
: DROP-SERVING ( ^conn -- ) {: rec:^conn :}
   1 0 rec CONN-SERVING-LIVE atomic-cas 1 <> if exit then
   rec CONN-SERVING @
   rec CUT-UNTOLD? if TCP4:ABORT DROP-STATUS else CLOSE-CONNECTION then ;


\ `errno <n>: <text>`, the host's text for errno n.
: ERRNO+ ( n -- ) {: e:n :}
   s" errno " LOG:TEXT+  e LOG:INT+  s" : " LOG:TEXT+  e FS:ERRNO$ LOG:TEXT+ ;

\ A code just caught and its errno: FS:ERRNO after E-TASK-THREAD, else 0.
: CAUGHT ( n -- n n )
   dup E-TASK-THREAD = if FS:ERRNO else 0 then ;


\ The errno is FS:ERRNO read at the catch, or 0, logged when not 0.
: REPORT-FAILED ( n n -- ) {: code:n e:n :}
   code 0= if exit then
   LOG:ERROR s" http" LOG:LINE
   s" connection failed, throw " LOG:TEXT+  code LOG:CODE+
   e 0<> if s" , " LOG:TEXT+  e ERRNO+ then
   LOG:;LINE ;


\ `throw <code>`, and `, errno <n>: <text>` when the errno, as for
\ REPORT-FAILED, is not 0.
: THROWN+ ( n n -- ) {: code:n e:n :}
   s" throw " LOG:TEXT+  code LOG:CODE+
   e 0<> if s" , " LOG:TEXT+  e ERRNO+ then ;


\ The line of a connection REFUSE answered and its closer closes: `<what>,
\ throw <code>`, the errno as for REPORT-FAILED, and whether the 500 was sent.
: REPORT-REFUSED ( str n n bool -- ) {: what:str code:n e:n sent:bool :}
   LOG:ERROR s" http" LOG:LINE
   what LOG:TEXT+  s" , throw " LOG:TEXT+  code LOG:CODE+
   e 0<> if s" , " LOG:TEXT+  e ERRNO+ then
   sent if s" ; answered 500 and closed" else s" ; 500 not sent, closed" then
   LOG:TEXT+
   LOG:;LINE ;


\ The queue is made and fenced before the first STOPPING? read, so STOP's wake,
\ posted after the run moves to stopping, ends the next wait. A task that
\ cannot make its queue answers 500, for the body's finally to close.
: SERVE-QUEUED ( ^conn n -- ) {: rec:^conn began:n :}
   [: TASK:QUEUE drop ;] catch CAUGHT {: code:n e:n :}
   code 0<> if
      rec CONN-SERVING @ REFUSE {: sent:bool :}
      s" connection failed" code e sent REPORT-REFUSED
      exit
   then
   fence
   [: rec began SERVE-UNTIL-CLOSED ;] catch CAUGHT REPORT-FAILED ;


\ A connection task's body. A throw ends only the connection; a halt goes on
\ past the catch, through the finally.
: SERVE-CONNECTION ( ^conn -- ) {: rec:^conn :}
   mono-ns {: began:n :}
   rec NULLABLE:SOME MY-CONN !
   [: rec began SERVE-QUEUED ;] [: rec DROP-SERVING ;] finally ;


\ A retry follows a push or a take that changed the head since it was read.
: ENDED-PUSH ( ^conn -- ) {: rec:^conn :}
   rec PTR>N {: rn:n :}
   ENDED atomic@
   begin
      dup >GONE rec CONN-GONE !
      dup rn ENDED atomic-cas
      2dup <> while nip
   repeat
   2drop ;


\ Every record on ENDED, newest first; a CAS loop, as no word exchanges a
\ cell.
: TAKE-ENDED ( -- nullable<conn> )
   ENDED atomic@
   begin
      dup 0= if >GONE exit then
      dup 0 ENDED atomic-cas
      2dup <> while nip
   repeat
   drop >GONE ;


\ HTTP's cleanup on a connection task, registered first so that it runs last.
\ It gives the run's record back however the run ended, before its body too.
: CLEANUP ( -- )
   TASK:ARG {: rec:^conn :}
   rec DROP-SERVING
   1 LEFT-COUNT atomic-add drop
   rec ENDED-PUSH
   WAKER AIO:WAKE
   HINT-STOPPER ;


: LINK ( ^conn -- ) {: rec:^conn :}
   LIVE @ {: head :}
   head rec CONN-NEXT !
   NULLABLE:NONE rec CONN-PREV !
   head MATCH nullable
      none OF ENDOF
      some OF rec NULLABLE:SOME swap CONN-PREV ! ENDOF
   ;MATCH
   rec NULLABLE:SOME LIVE ! ;


: UNLINK ( ^conn -- ) {: rec:^conn :}
   rec CONN-PREV @ {: prev :}
   rec CONN-NEXT @ {: next :}
   next MATCH nullable
      none OF ENDOF
      some OF prev swap CONN-PREV ! ENDOF
   ;MATCH
   prev MATCH nullable
      none OF next LIVE ! ENDOF
      some OF next swap CONN-NEXT ! ENDOF
   ;MATCH ;


\ The record in LIVE and its task running on it; a start that fails takes the
\ record out of LIVE again.
: RUN-TASK ( ^conn -- ) {: rec:^conn :}
   rec LINK
   [: rec [: SERVE-CONNECTION ;] rec CONN-TASK @ TASK:ACTIVATE-WITH ;]
   catch {: code:n :}
   code 0= if exit then
   rec UNLINK
   code throw ;


\ A throw leaves no task: one whose start failed is only prepared, which KILL
\ releases, and FREE gives it back.
: SPAWN ( ^conn -- ) {: rec:^conn :}
   TASK-STACK TASK:NEW {: task:^n :}
   task rec CONN-TASK !
   [: [: CLEANUP ;] task TASK:AT-EXIT  rec RUN-TASK ;] catch {: code:n :}
   code 0= if exit then
   task TASK:KILL
   task TASK:FREE
   code throw ;


\ The connection's record and task; a throw leaves neither, and the connection
\ to the caller.
: START-CONNECTION ( TCP4:connection n bool -- )
   {: conn:TCP4:connection number:n on-unix:bool :}
   conn number on-unix NEW-RECORD {: rec:^conn :}
   [: rec ARENA-OPEN  rec SPAWN ;] catch {: code:n :}
   code 0= if exit then
   rec ARENA-CLOSE
   code throw ;


: ACCEPT-ERRNO+ ( TCP4:errno -- )
   s" accept failed, " LOG:TEXT+  TCP4:ERRNO>N ERRNO+ ;

\ The line of a starved accept: its errno and what became of the connection.
: REPORT-SHORT ( TCP4:errno str -- ) {: cause:TCP4:errno outcome:str :}
   LOG:ERROR s" http" LOG:LINE
   cause ACCEPT-ERRNO+  s" ; " LOG:TEXT+  outcome LOG:TEXT+
   LOG:;LINE ;


: SPARE@ ( -- TCP4:connection )
   SPARE @ 1- TCP4:>CONNECTION ;


: DROP-SPARE ( -- )
   SPARE @ 0= if exit then
   SPARE@ CLOSE-CONNECTION
   0 SPARE ! ;


\ The record awaited and released, whatever its outcome.
: SETTLE ( AIO:ticket -- )
   AIO:AWAIT
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


\ A wait the listener no longer wants leaves the group and is awaited, so a
\ descriptor is closed only once no poll is on it.
: UNWAIT ( AIO:ticket -- ) {: t:AIO:ticket :}
   t LISTENING AIO:GROUP-
   t AIO:CANCEL
   t SETTLE ;


: UNWAIT-ACCEPTS ( -- )
   ACCEPT-ARMED @ 0 <> if 0 ACCEPT-ARMED ! ACCEPT-TICKET @ UNWAIT then
   UNIX-ARMED @ 0 <> if 0 UNIX-ARMED ! UNIX-TICKET @ UNWAIT then ;


\ A listener broken, or short of what it answers or drops a connection with,
\ ends the process; the quotation appends the cause to the line after its head.
: LOGGED-EXIT ( [ -- ] str str -- ) {: cause head:str why:str :}
   LOG:ERROR s" http" LOG:LINE
   head LOG:TEXT+  cause execute
   LOG:;LINE
   why EXIT-STATUS:SYSTEM die ;


: BROKEN-EXIT ( [ -- ] -- )
   s" listener broken, the process ends, "
   s" http: listener broken" LOGGED-EXIT ;


: SHORT-EXIT ( [ -- ] -- )
   s" short of descriptors or memory, the process ends, "
   s" http: short of descriptors or memory" LOGGED-EXIT ;


\ A connection whose record or task could not be made is answered 500 and
\ closed, and the listener says so and goes on.
: ACCEPTED ( TCP4:connection TCP4:address TCP4:port bool -- )
   {: conn:TCP4:connection peer:TCP4:address peer-port:TCP4:port on-unix:bool :}
   1 ACCEPTED-COUNT atomic-add {: number:n :}
   \ With Nagle on, a reply's small later write waits for the peer's delayed
   \ ACK; a unix socket has no Nagle to turn off.
   on-unix 0= if
      conn true TCP4:NODELAY!
      MATCH TCP4:status
         ok OF ENDOF
         failed OF drop conn CLOSE-CONNECTION exit ENDOF
      ;MATCH
   then
   [: conn number on-unix START-CONNECTION ;] catch CAUGHT {: code:n e:n :}
   code 0= if 1 STARTED-COUNT +! exit then
   conn REFUSE {: sent:bool :}
   conn CLOSE-CONNECTION
   s" connection not started" code e sent REPORT-REFUSED ;


\ A fresh socket held as the spare; a process the OS gives none ends.
: RETAKE-SPARE ( -- )
   TCP4:SOCKET
   MATCH TCP4:socket-result
      opened OF TCP4:CONNECTION>N 1+ SPARE ! ENDOF
      failed OF {: e:TCP4:errno :}
         [: s" spare descriptor not opened, " LOG:TEXT+  e TCP4:ERRNO>N ERRNO+ ;]
         SHORT-EXIT
      ENDOF
   ;MATCH ;


\ Starved again with the spare given up, another open took the slot or the
\ shortage is not one the spare mends, so the process ends; polling would spin.
: SHED ( TCP4:listener TCP4:errno -- ) {: lis:TCP4:listener cause:TCP4:errno :}
   DROP-SPARE
   lis TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF
         2drop {: conn:TCP4:connection :}
         conn TCP4:CONNECTION>N 1+ SPARE !
         cause
         conn REFUSE if
            s" connection answered 500 and dropped"
         else
            s" connection dropped, 500 not sent"
         then
         REPORT-SHORT
      ENDOF
      failed OF {: again:TCP4:errno :}
         again TCP4:>ACCEPT-FAULT
         MATCH TCP4:accept-fault
            aborted OF RETAKE-SPARE ENDOF
            starved OF
               [: s" spare given up, " LOG:TEXT+  again ACCEPT-ERRNO+ ;]
               SHORT-EXIT
            ENDOF
            broken OF
               [: s" spare given up, " LOG:TEXT+  again ACCEPT-ERRNO+ ;]
               BROKEN-EXIT
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;


\ An accept short of descriptors never waits for one: a listener accepting
\ holds the spare. A pending connection is shed, checked first, as accept would
\ wait for one the OS dropped itself, as macOS does at EMFILE.
: STARVED ( TCP4:listener TCP4:errno -- ) {: lis:TCP4:listener cause:TCP4:errno :}
   lis TCP4:PENDING?
   MATCH TCP4:ready-result
      ready OF lis cause SHED ENDOF
      idle OF cause s" no connection pending" REPORT-SHORT ENDOF
      failed OF {: e:TCP4:errno :}
         [: s" accept check failed, " LOG:TEXT+  e TCP4:ERRNO>N ERRNO+ ;]
         SHORT-EXIT
      ENDOF
   ;MATCH ;


: ACCEPT-FAILED ( TCP4:listener TCP4:errno -- )
   {: lis:TCP4:listener cause:TCP4:errno :}
   cause TCP4:>ACCEPT-FAULT
   MATCH TCP4:accept-fault
      aborted OF ENDOF
      starved OF lis cause STARVED ENDOF
      broken OF [: cause ACCEPT-ERRNO+ ;] BROKEN-EXIT ENDOF
   ;MATCH ;


: ACCEPT-ONE ( TCP4:listener bool -- ) {: lis:TCP4:listener on-unix:bool :}
   lis TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF on-unix ACCEPTED ENDOF
      failed OF {: cause:TCP4:errno :} lis cause ACCEPT-FAILED ENDOF
   ;MATCH ;


\ The poll, in the group under the tag, stands until a connection is pending:
\ a stop reaches the listener through its wake poll.
: ACCEPT-POLL ( TCP4:listener n -- AIO:ticket ) {: lis:TCP4:listener tag:n :}
   lis TCP4:LISTENER-FD AIO:READABLE TIME:FOREVER AIO:POLL
   {: t:AIO:ticket :}
   t tag LISTENING AIO:GROUP+
   t ;


: ARM-ACCEPT ( -- )
   LISTENER@ ACCEPT-TAG ACCEPT-POLL ACCEPT-TICKET !
   1 ACCEPT-ARMED ! ;


: ARM-UNIX ( -- )
   UNIX@ UNIX-TAG ACCEPT-POLL UNIX-TICKET !
   1 UNIX-ARMED ! ;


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


\ The outcome is dropped: an error is the startup throw START already holds in
\ START-ERROR, or one a task's body or cleanup reported as it ended.
: JOIN-TASK ( ^n -- )
   TASK:JOIN
   MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH ;


: REAP-ONE ( ^conn -- ) {: rec:^conn :}
   rec UNLINK
   rec CONN-TASK @ JOIN-TASK
   rec CONN-TASK @ TASK:FREE
   rec ARENA-CLOSE ;


\ JOIN waits on a semaphore, which a halt does not end, and nothing else here
\ pauses, so the records taken are all given back before a halt.
: REAP ( -- )
   TAKE-ENDED begin MATCH nullable
      none OF exit ENDOF
      some OF dup CONN-GONE @ swap REAP-ONE ENDOF
   ;MATCH again ;


\ The waker is drained before ENDED is taken, so a push after the take wakes
\ the listener again; a wake poll not ready leaves it deaf: the process ends.
: WOKEN ( AIO:outcome -- )
   READY? 0= if [: s" wake poll ended" LOG:TEXT+ ;] BROKEN-EXIT then
   WAKER AIO:WOKE
   REAP ;


\ A pending connection is accepted; a failed poll ends the process, as a broken
\ accept does. The poll has no deadline; only UNWAIT, which awaits it, cancels.
: ACCEPT-HEARD ( TCP4:listener bool AIO:outcome -- )
   {: lis:TCP4:listener on-unix:bool out :}
   out MATCH AIO:outcome
      ready OF drop lis on-unix ACCEPT-ONE ENDOF
      timed-out OF ENDOF
      cancelled OF
         [: s" accept poll cancelled" LOG:TEXT+ ;] BROKEN-EXIT
      ENDOF
      rejected OF {: code:n :}
         [: s" accept poll rejected, " LOG:TEXT+ code ERRNO+ ;]
         BROKEN-EXIT
      ENDOF
   ;MATCH ;


\ The wait AWAIT-ANY answered has left the group, so its flag is cleared
\ first.
: HEARD ( n AIO:outcome -- ) {: tag:n out :}
   tag ACCEPT-TAG = if
      0 ACCEPT-ARMED !  LISTENER@ false out ACCEPT-HEARD  exit
   then
   tag UNIX-TAG = if 0 UNIX-ARMED !  UNIX@ true out ACCEPT-HEARD  exit then
   0 WAKE-ARMED ! out WOKEN ;


: ARMING? ( -- bool )
   ACCEPT-ARMED @ 0= ;


: UNIX-ARMING? ( -- bool )
   UNIX-CELL @ 0<> UNIX-ARMED @ 0= and ;


\ The listener waits only with its wake poll and its accept polls armed, so a
\ leaving task's wake ends the wait.
: LISTEN-LOOP ( -- )
   begin
      STOPPING? if exit then
      ARMING? if ARM-ACCEPT else
      UNIX-ARMING? if ARM-UNIX else
      WAKE-ARMED @ 0= if ARM-WAKE else
      LISTENING AIO:AWAIT-ANY HEARD then then then
   again ;


\ START waits for the signal; a throw is recorded first, with a copy of its
\ text, so START reads it, and then ends the listener.
: START-STEP ( [ -- ] -- )
   catch {: code:n :}
   code 0 <> if
      0 code START-ERROR atomic-cas 0= if code REASON:KEEP START-TEXT ! then
   then
   START-READY TASK:SIGNAL-SEM
   code 0 <> if code throw then ;


: ACCEPT-UNTIL-STOPPED ( -- )
   \ Armed before START returns, so every descriptor the listener waits with is
   \ held before a later shortage could deny one; a failure is START's to throw.
   [: ARM-ACCEPT  UNIX-ARMING? if ARM-UNIX then  ARM-WAKE ;] START-STEP
   \ Once the arming has passed nothing receives a throw, so it ends the process.
   [: LISTEN-LOOP ;] catch CAUGHT {: code:n e:n :}
   code 0<> if [: code e THROWN+ ;] BROKEN-EXIT then ;

\ `<a.b.c.d>:<port>`, in the shared builder.
: ENDPOINT$ ( n n -- str ) {: address:n port:n :}
   SB-RESET
   address 24 rshift $FF and FMT:SB-U
   [char] . SB-APPEND-C  address 16 rshift $FF and FMT:SB-U
   [char] . SB-APPEND-C  address 8 rshift $FF and FMT:SB-U
   [char] . SB-APPEND-C  address $FF and FMT:SB-U
   [char] : SB-APPEND-C  port FMT:SB-U
   SB$ ;


\ The step of opening a listener the OS rejected, logged as `<step> <where>
\ failed, errno <n>: <text>` before E-SOCKET; the quotation appends where.
: STEP-FAILED ( n str [ -- ] -- ) {: cause:n step:str where :}
   LOG:ERROR s" http" LOG:LINE
   step LOG:TEXT+  s"  " LOG:TEXT+  where execute
   s"  failed, " LOG:TEXT+  cause ERRNO+
   LOG:;LINE
   E-SOCKET throw ;


\ Where is `<a.b.c.d>:<port>`.
: REPORT-UNBOUND ( TCP4:errno n n str -- )
   {: cause:TCP4:errno address:n port:n step:str :}
   cause TCP4:ERRNO>N step [: address port ENDPOINT$ LOG:TEXT+ ;] STEP-FAILED ;


\ Where is the unix socket's path.
: REPORT-UNIX ( n str str -- ) {: cause:n path:str step:str :}
   cause step [: path LOG:TEXT+ ;] STEP-FAILED ;


: DROP-LISTENER ( -- )
   LISTENER-CELL @ 0= if exit then
   LISTENER-CELL @ ADOPTED @ <> if
      LISTENER@ TCP4:CLOSE-LISTENER DROP-STATUS
   then
   0 LISTENER-CELL ! ;


: READ-BOUND ( n n -- ) {: address:n port:n :}
   LISTENER@ TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N BOUND-PORT ! TCP4:ADDRESS>N BOUND-ADDRESS ! ENDOF
      failed OF
         DROP-LISTENER
         address port s" reading the bound address of" REPORT-UNBOUND
      ENDOF
   ;MATCH ;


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
   address port READ-BOUND ;


\ sd_listen_fds(3): systemd passes the process LISTEN_PID names its sockets
\ from descriptor 3 on, LISTEN_FDS of them. -1 when it passed none.
: PASSED-FD ( -- n )
   s" LISTEN_PID" GETENV drop getpid FMT:INT$ STR:= 0= if -1 exit then
   s" LISTEN_FDS" GETENV drop {: count:str :}
   count s" 1" STR:= if 3 exit then
   count STR:LEN 0= count s" 0" STR:= or if -1 exit then
   REASON:OPEN REASON:EXPECTED s" one socket from systemd" REASON:APPEND
   REASON:FOUND s" LISTEN_FDS=" REASON:APPEND count REASON:SHOWN REASON:QUOTE
   REASON:FIX s" give the socket unit one ListenStream" REASON:APPEND
   E-SOCKET REASON:STOP ;


: UNFIT-PASSED ( str n -- ) {: found:str fd:n :}
   REASON:OPEN REASON:EXPECTED
   s" a listening IPv4 TCP socket on descriptor " REASON:APPEND
   fd FMT:INT$ REASON:APPEND  s" , which systemd passed" REASON:APPEND
   REASON:FOUND found REASON:APPEND
   REASON:FIX
   s" give the socket unit one ListenStream on an IPv4 address and port, with Accept=no"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: ADOPT-PASSED ( n n n -- ) {: fd:n address:n port:n :}
   fd TCP4:ADOPT
   MATCH TCP4:adopt-result
      adopted OF TCP4:LISTENER>N ADOPTED ! ENDOF
      unfit OF fd UNFIT-PASSED ENDOF
      failed OF
         address port s" adopting the passed socket for" REPORT-UNBOUND
      ENDOF
   ;MATCH ;


: MISPLACED ( n n -- ) {: address:n port:n :}
   REASON:OPEN REASON:EXPECTED
   s" the socket systemd passed on " REASON:APPEND
   address port ENDPOINT$ REASON:APPEND
   REASON:FOUND BOUND-ADDRESS @ BOUND-PORT @ ENDPOINT$ REASON:APPEND
   REASON:FIX
   s" make the socket unit's ListenStream and the server's address and port agree"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: SERVE-ADOPTED ( n n -- ) {: address:n port:n :}
   ADOPTED @ LISTENER-CELL !
   address port READ-BOUND
   BOUND-ADDRESS @ address = BOUND-PORT @ port = and if exit then
   DROP-LISTENER
   address port MISPLACED ;


\ Adopts the socket systemd passed, which must be on the address and port, or
\ binds them when none was passed.
: OPEN-LISTENER ( n n -- ) {: address:n port:n :}
   ADOPTED @ 0<> if address port SERVE-ADOPTED exit then
   PASSED-FD {: fd:n :}
   fd 0 < if address port BIND-LISTENER exit then
   fd address port ADOPT-PASSED
   address port SERVE-ADOPTED ;


$1B6 constant SOCKET-MODE         \ 0666: the socket's directory is the gate
\ 0600: flock needs only an open descriptor, so a peer that could open the
\ lock file could hold the path from the server.
$180 constant LOCK-MODE
EXPORT UNIX:ENOENT
EXPORT UNIX:EADDRINUSE
EXPORT UNIX:ECONNREFUSED


\ The socket's path with its parent resolved, which every call on the socket
\ and its lock file takes once SAFE-DIRS has checked that parent.
PATH-CAP SCRATCH-BUFFER: UNIX-REAL-BUF
SCRATCH-VARIABLE UNIX-REAL-U


\ The unix listener closed and its path given back; closing the lock's
\ descriptor releases the lock. The socket file and the lock file stay.
: DROP-UNIX ( -- )
   UNIX-CELL @ 0<> if UNIX@ TCP4:CLOSE-LISTENER DROP-STATUS then
   0 UNIX-CELL !
   UNIX-LOCK @ 0<> if UNIX-LOCK @ 1- FS:CLOSE-FD drop then
   0 UNIX-LOCK !
   0 UNIX-REAL-U !
   UNIX-PATH @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE UNIX-PATH ! ;


: DROP-LISTENERS ( -- )
   DROP-LISTENER
   DROP-UNIX ;


\ E-SOCKET for the file at the path, naming the kind its mode n gives.
: NOT-SOCKET ( str n -- ) {: path:str mode:n :}
   REASON:OPEN REASON:EXPECTED s" a unix socket, or nothing, at " REASON:APPEND
   path false REASON:QUOTE
   REASON:FOUND mode FS:KIND$ REASON:APPEND
   REASON:FIX s" remove that file, or give the server another unix path"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: LISTENED ( str -- ) {: path:str :}
   REASON:OPEN s" a server is listening at " REASON:APPEND
   path false REASON:QUOTE
   REASON:FIX s" stop that server, or give this one another unix path"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


HB-TARGET-WINDOWS? 0= [if]
$12 constant OTHERS-WRITE          \ 0022: group and other write
$200 constant STICKY               \ 01000


: DIR-OWNED ( str n -- ) {: dir:str owner:n :}
   REASON:OPEN s" the directory " REASON:APPEND  dir false REASON:QUOTE
   s"  above the unix socket is owned by uid " REASON:APPEND
   owner FMT:INT$ REASON:APPEND
   REASON:FIX s" give the server a unix path whose directories only root or its user owns"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: DIR-WRITABLE ( str -- ) {: dir:str :}
   REASON:OPEN s" the directory " REASON:APPEND  dir false REASON:QUOTE
   s"  above the unix socket is writable by others" REASON:APPEND
   REASON:FIX s" take group and other write from it, or make it sticky"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: SOCKET-DIR-WRITABLE ( str -- ) {: dir:str :}
   REASON:OPEN s" the directory " REASON:APPEND  dir false REASON:QUOTE
   s"  holding the unix socket is writable by its group or others" REASON:APPEND
   REASON:FIX s" make it writable only by its owner, as 0750 or 0700" REASON:APPEND
   E-SOCKET REASON:STOP ;


\ The directory's owner and mode, from one open descriptor.
: DIR-STAT ( str -- n n ) {: dir:str :}
   -1 >FD [: drop dir FS:OPEN-DIR-FOLLOW ;] catch {: code:n :}
   code 0<> if drop FS:ERRNO dir s" opening the directory" REPORT-UNIX then
   {: fd:fd :}
   0 0 [: 2drop fd FS:FD-OWNER  fd FS:FD-STAT FS:STAT-MODE@ ;] catch
   {: failed:n :}
   failed 0<> if
      2drop FS:ERRNO  fd FD>N FS:CLOSE-FD drop  dir s" reading the status of" REPORT-UNIX
   then
   fd FD>N FS:CLOSE-FD drop ;


: DIR-MODE ( str -- n ) {: dir:str :}
   dir DIR-STAT {: owner:n mode:n :}
   owner 0<> owner PROCESS:EUID <> and if dir owner DIR-OWNED then
   mode ;


: SAFE-DIR ( str -- ) {: dir:str :}
   dir DIR-MODE {: mode:n :}
   mode OTHERS-WRITE and 0<>  mode STICKY and 0=  and if dir DIR-WRITABLE then ;


: SOCKET-DIR ( str -- ) {: dir:str :}
   dir DIR-MODE OTHERS-WRITE and 0<> if dir SOCKET-DIR-WRITABLE then ;


\ Every directory from / to the resolved parent is root's or this user's, one
\ above it sticky if others may write it, and the parent writable by its owner
\ only: no other user can swap a directory, the socket or its lock file.
: SAFE-DIRS ( str -- ) {: real:str :}
   real STR:LEN 1 ?do
      real STR:DATA i + c@ [char] / = if real STR:DATA i >str SAFE-DIR then
   loop
   real STR:LEN 1 > if s" /" SAFE-DIR then
   real SOCKET-DIR ;


\ The directory the path names its socket in, as given: `.` for none.
: PARENT$ ( str -- str ) {: path:str :}
   path STR:LEN begin
      dup 0= if drop s" ." exit then
      path STR:DATA over 1- + c@ [char] / = if
         1- dup 0= if drop s" /" exit then
         path STR:DATA swap >str exit
      then
      1-
   again ;


\ The path's parent resolved once, checked by SAFE-DIRS, and joined with the
\ path's last name into UNIX-REAL-BUF.
: RESOLVE-UNIX ( str -- ) {: path:str :}
   [: path PARENT$ FS:ATOMIC-TARGET ;] catch {: code:n :}
   code 0<> if FS:ERRNO path s" resolving the directory of" REPORT-UNIX then
   {: real:str :}
   real SAFE-DIRS
   [: real path FS:BASENAME UNIX-REAL-BUF FS:JOIN-PATH ;] catch {: failed:n :}
   failed 0<> if drop FS:ERRNO path s" resolving" REPORT-UNIX then
   UNIX-REAL-U ! ;
[then]

HB-TARGET-WINDOWS? [if]
\ Windows has no user ids to check directories by, and PARENT$ splits only at
\ `/`: the given path, whose length PATH-ERRNO has capped, is taken as it is.
: RESOLVE-UNIX ( str -- ) {: path:str :}
   path STR:DATA UNIX-REAL-BUF path STR:LEN BYTE-COPY
   path STR:LEN UNIX-REAL-U ! ;
[then]


: REAL$ ( -- str ) UNIX-REAL-BUF UNIX-REAL-U @ >str ;


\ A path whose last name is empty, `.` or `..` names a directory.
: DIRECTORY-NAME? ( str -- bool )
   FS:BASENAME {: name:str :}
   name STR:LEN 0=  name s" ." STR:= or  name s" .." STR:= or ;


: NOT-NAMED ( str -- ) {: path:str :}
   REASON:OPEN s" the unix path " REASON:APPEND  path false REASON:QUOTE
   s"  names a directory, not a socket" REASON:APPEND
   REASON:FIX s" end the path with the socket's name" REASON:APPEND
   E-SOCKET REASON:STOP ;


\ The lock file, made with LOCK-MODE when missing, and on Unix else made by this
\ user or root, the only ones SAFE-DIRS lets write its directory; close-on-exec,
\ so no child keeps the lock, and a link at the path is never followed.
: LOCK-OPEN ( str -- fd ) {: lock:str :}
   -1 >FD [: drop lock LOCK-MODE FS:CREATE-NEW ;] catch {: code:n :}
   code 0= if exit then
   drop
   FS:ERRNO FS:EEXIST <> if FS:ERRNO lock s" making the lock" REPORT-UNIX then
   -1 >FD [: drop lock FS:OPEN-RDWR-NOFOLLOW ;] catch {: again:n :}
   again 0= if exit then
   drop
   FS:ERRNO lock s" opening the lock" REPORT-UNIX ;


\ An exclusive flock on `<path>.lock`, held until DROP-UNIX: a connect is also
\ refused by a live server before its listen, and on macOS by a full queue.
: TAKE-LOCK ( str str -- ) {: real:str path:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^VEC:vector<u8> :}
   real v VEC:APPEND  s" .lock" v VEC:APPEND
   -1 >FD [: drop v VEC:BYTES LOCK-OPEN ;] catch {: code:n :}
   v VEC:DELETE
   code 0<> if code throw then
   {: fd:fd :}
   false [: drop fd FS-LOCK:TRY ;] catch {: failed:n :}
   failed 0<> if
      drop FS:ERRNO  fd FD>N FS:CLOSE-FD drop  path s" locking" REPORT-UNIX
   then
   {: held:bool :}
   held 0= if fd FD>N FS:CLOSE-FD drop  path LISTENED then
   fd FD>N 1+ UNIX-LOCK ! ;


\ Whether the socket at the path is stale: a connect is refused, false once it is
\ gone. A connect taken is a server that takes no lock, and is rejected.
: STALE? ( str str -- bool ) {: real:str path:str :}
   real UNIX:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE DROP-STATUS  path LISTENED ENDOF
      failed OF
         TCP4:ERRNO>N
         dup ECONNREFUSED = if drop true exit then
         dup ENOENT = if drop false exit then
         path s" connecting to the socket" REPORT-UNIX
      ENDOF
   ;MATCH ;


\ The file a bind found at the path, the path's lock held: a stale socket is
\ removed; a live one, or a file of another kind, is rejected and stays.
: CLEAR-STALE ( str str -- ) {: real:str path:str :}
   real FS:TRY-LSTAT 0= if exit then
   FS:STAT-MODE@ {: mode:n :}
   mode FS:S-IFMT and FS:S-IFSOCK <> if path mode NOT-SOCKET then
   real path STALE? 0= if exit then
   [: real FS:REMOVE-FILE ;] catch {: code:n :}
   code 0= if exit then
   FS:ERRNO path s" removing the stale socket" REPORT-UNIX ;


\ The unix listener bound at the path: 0, or the bind's errno.
: BIND-UNIX ( str -- n )
   UNIX:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N UNIX-CELL ! 0 ENDOF
      failed OF TCP4:ERRNO>N ENDOF
   ;MATCH ;


\ A path PATH-ERRNO, DIRECTORY-NAME? or SAFE-DIRS rejects leaves no lock file;
\ the lock, bind and chmod to 0666 before listen take the resolved path.
: OPEN-UNIX ( str -- ) {: path:str :}
   path UNIX:PATH-ERRNO {: refused:n :}
   refused 0<> if refused path s" bind to" REPORT-UNIX then
   path DIRECTORY-NAME? if path NOT-NAMED then
   path RESOLVE-UNIX
   REAL$ UNIX:PATH-ERRNO {: long:n :}
   long 0<> if
      long s" bind to"
      [: REAL$ LOG:TEXT+ s" , the resolved path of " LOG:TEXT+ path LOG:TEXT+ ;]
      STEP-FAILED
   then
   REAL$ path TAKE-LOCK
   REAL$ BIND-UNIX
   dup EADDRINUSE = if drop REAL$ path CLEAR-STALE REAL$ BIND-UNIX then
   {: code:n :}
   code 0<> if code path s" bind to" REPORT-UNIX then
   [: REAL$ SOCKET-MODE FS:CHMOD-MODE ;] catch {: failed:n :}
   failed 0<> if
      FS:ERRNO DROP-UNIX path s" changing the mode of" REPORT-UNIX
   then
   UNIX@ BACKLOG TCP4:LISTEN
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N DROP-UNIX path s" listen on" REPORT-UNIX ENDOF
   ;MATCH
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^VEC:vector<u8> :}
   path v VEC:APPEND
   v NULLABLE:SOME UNIX-PATH ! ;


\ The listener's waits awaited, so its descriptors close with no poll on them.
: UNLISTEN ( -- )
   UNWAIT-ACCEPTS
   WAKE-ARMED @ 0 <> if 0 WAKE-ARMED ! WAKE-TICKET @ UNWAIT then ;


\ The arming's throw, which START rethrows to its caller.
: REPORT-STOPPED ( n n -- ) {: code:n e:n :}
   code 0= if exit then
   LOG:ERROR s" http" LOG:LINE
   s" listener stopped, " LOG:TEXT+  code e THROWN+
   LOG:;LINE ;


\ The listener's last acts however it leaves, a halt included; the kernel
\ drops the connections still pending on a listening socket it closes.
: LISTENER-EXIT ( -- )
   [: UNLISTEN ;] [: DROP-LISTENERS LEAVING ;] finally ;


: LISTENER-BODY ( -- )
   [:
      [: ACCEPT-UNTIL-STOPPED ;] catch CAUGHT REPORT-STOPPED
   ;]
   [: LISTENER-EXIT ;] finally ;



\ STOP-GRACE-MS and REQUEST-LINGER-MS both run from the stop, and an answer then
\ lingers; a task still reading or writing at the bound is killed as a handler is.
: STOP-BOUND-MS ( -- n )
   STOP-GRACE-MS @ REQUEST-LINGER-MS @ max LINGER-MS + STOP-MARGIN-MS + ;


\ Waits until n tasks have left their body, or to the bound. The tasks count
\ themselves out rather than the stop reading TASK:DONE?: a task's DONE state
\ is stored after its cleanup has run, so it arrives after the hint the task
\ posted on its way out, and a stop waiting for DONE? took its whole bound on a
\ server with nothing to do (measured: over 800 ms of the 900 ms http-test
\ bound). The bound is read anew for each wait, so http-test can end a grace it
\ set far off.
: AWAIT-TASKS ( n -- ) {: tasks:n :}
   mono-ns {: began:n :}
   begin
      LEFT-COUNT atomic@ tasks = if exit then
      STOP-BOUND-MS TIME:NS-PER-MS * began + TASK:WAIT-UNTIL 0=
   until ;


\ Ends each live connection task's wait, on its queue or in TASK:WAIT, so it
\ reads the run as stopping.
: WAKE-LIVE ( -- )
   LIVE @ begin MATCH nullable
      none OF exit ENDOF
      some OF
         dup CONN-TASK @ dup TASK:WAKE TASK:QUEUE-WAKE
         CONN-NEXT @
      ENDOF
   ;MATCH again ;


\ Halts every live connection task, so the kills that follow wait side by side.
: HALT-LIVE ( -- )
   LIVE @ begin MATCH nullable
      none OF exit ENDOF
      some OF dup CONN-TASK @ TASK:HALT  CONN-NEXT @ ENDOF
   ;MATCH again ;


\ A linked record given back by STOP: its task halted unless it has ended,
\ joined and freed, its connection closed unless a taker holds it.
: DROP-RECORD ( ^conn -- ) {: rec:^conn :}
   rec CONN-TASK @ TASK:KILL
   rec CONN-TASK @ TASK:FREE
   rec DROP-SERVING
   rec ARENA-CLOSE ;


: DROP-FIRST ( -- bool )
   LIVE @ MATCH nullable
      none OF false ENDOF
      some OF dup UNLINK  DROP-RECORD  true ENDOF
   ;MATCH ;


: PIPE-OPEN ( -- )
   WAKER AIO:WAKER-OPEN
   1 PIPED ! ;


: PIPE-CLOSE ( -- )
   PIPED @ 0= if exit then
   0 PIPED !
   WAKER AIO:WAKER-CLOSE ;


\ The waker and START-READY made, the listener activated and its arming
\ awaited.
: LAUNCH ( -- )
   PIPE-OPEN
   0 START-READY TASK:SEMAPHORE-INIT
   [: LISTENER-BODY ;] LISTENER-TASK TASK:ACTIVATE
   START-READY TASK:WAIT-SEM ;


\ Gives back what a START that failed past its bind made: KILL releases a task
\ that never started, and one that ran has dropped the listening sockets.
: UNLAUNCH ( -- )
   LISTENER-TASK TASK:KILL
   DROP-LISTENERS
   PIPE-CLOSE
   START-READY TASK:SEMAPHORE-DESTROY
   STATIC-CLOSE
   construct run idle RUN! ;


\ STOP of a run BIND holds, claimed as stopping: no listener, waker or task was
\ made, so the sockets and the static tree are given back.
: UNBIND ( -- )
   DROP-LISTENERS
   STATIC-CLOSE
   construct run idle RUN! ;


\ Rolls back a start whose arming failed and throws START-ERROR's code n with
\ that step's text; the listener has signalled, so START-TEXT is written.
: START-FAILED ( n -- ) {: code:n :}
   START-TEXT @ {: v :}
   NULLABLE:NONE START-TEXT !
   [: LISTENER-TASK JOIN-TASK UNLAUNCH ;] catch {: rc:n :}
   rc 0<> if
      v MATCH nullable
         none OF ENDOF
         some OF VEC:DELETE ENDOF
      ;MATCH
      rc throw
   then
   v code REASON:THROW-KEPT ;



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
   type FIELD-VALUE? 0= if s" Content-Type" type BAD-VALUE then
   id FIELD-VALUE? 0= if s" Request-Id" id BAD-VALUE then
   id status type body STR:LEN REPLY-HEAD
   REPLYING @ TCP4:>CONNECTION {: conn:TCP4:connection :}
   conn SB$ WROTE? 0= if false exit then
   status BODYLESS? 0= if
      conn body WROTE? 0= if false exit then
   then
   conn LINGER-ROOM LINGER
   true ;


$2000 constant NOTES-MAX           \ the most bytes a request's notes take


\ Appends `, ` and the text to the notes when they then fit, answering whether
\ it did.
: NOTE-TAKE ( ^VEC:vector<u8> str -- bool ) {: v:^ text:str :}
   v VEC:COUNT 2 + text STR:LEN + {: len:n :}
   len NOTES-MAX > if false exit then
   v len VEC:RESERVE-N
   s" , " v VEC:APPEND  text v VEC:APPEND
   true ;


public

\ From the next START on, every request the server reads writes one LOG INFO
\ line, tag http: `req <id> <method> <route> <status> <n> B in <ms> ms`, id the
\ REQUEST-ID$ the answer's Request-Id header carries, route the pattern of the
\ route the request matched, n the body bytes sent and ms the whole
\ milliseconds from the end of the head's read to the line. A method the
\ request did not give, and the route of a request no route matched, is `-`.
\ In place of `<status> <n> B`, a send that failed or an answer in pieces cut
\ short writes `<status> unsent`, an answer its client stopped reading
\ `<status> unread`, a connection its handler took `taken`, and a request given
\ no answer `unanswered`. The request's NOTE texts follow that,
\ each as `, <text>`, before ` in <ms> ms`. No header value is written. It lasts
\ across STOP; E-STATE while running.
: LOG ( -- )
   s" HTTP:LOG" NOT-RUNNING
   1 LOGGING ! ;

\ Appends `, ` and the text, copied, to the access line of the request the
\ calling task serves, handed off or not, after the notes given before it; it is
\ escaped as LOG:TEXT+ escapes a text. It answers true when it did; with no
\ request served, or without LOG, it writes nothing and answers false. It does
\ the same when the notes, with `, ` and the text, would pass NOTES-MAX bytes,
\ as every byte LOG:TEXT+ escapes takes four (`\xNN`), so the notes stay within
\ 32 KiB of the line, under journald's default LineMax of 48 KiB. A rejected
\ allocation throws E-MEM-MAP and writes nothing.
: NOTE ( str -- bool ) {: text:str :}
   LOGGING @ 0= if false exit then
   SERVING MATCH nullable
      none OF false ENDOF
      some OF CONN-NOTES @ text NOTE-TAKE ENDOF
   ;MATCH ;

\ Configure the incoming body bound before START. Zero accepts only empty
\ bodies; the setting persists across STOP and a failed START.
: BODY-CAP! ( n -- ) {: limit:n :}
   s" HTTP:BODY-CAP!" NOT-RUNNING
   limit 0 < if E-CAPACITY throw then
   limit BODY-LIMIT ! ;

\ Configure the request-head bound, in bytes, before START. The setting
\ persists across STOP and a failed START.
: HEAD-CAP! ( n -- ) {: limit:n :}
   s" HTTP:HEAD-CAP!" NOT-RUNNING
   \ A region takes three times the limit and a fixed part: a quarter of the range
   \ keeps that sum from wrapping.
   limit 1 < limit MEM-MAX-N 4 / > or if E-CAPACITY throw then
   limit HEAD-LIMIT ! ;

\ A body's deadline is one on silence, n ms: it is set n ms off when the
\ body's read begins, the handler's first BODY$ or the server's own read of a
\ body left unread, after the handler or before a 413, and each read that
\ brings bytes, a chunked body's framing lines and trailers among them, sets it
\ n ms from then, but for the read before a 413, whose deadline stays n ms
\ from its start. Until a program calls BODY-TIMEOUT!, n is the config's idle,
\ the window START's deadline for a head is made from; the head keeps that
\ absolute deadline. A negative n sets none, and 0 one already reached that no
\ read moves, so the read takes only the bytes the socket holds as it begins.
\ Past the deadline the task reads, however late, only the bytes the socket
\ holds when its first read finds it passed, until a read that brings bytes
\ renews the deadline. A handler's read the deadline ends is answered 408, and
\ its connection closes once the answer has lingered; the server's own read
\ sends its answer, then closes. The setting persists across STOP.
: BODY-TIMEOUT! ( n -- ) {: ms:n :}
   s" HTTP:BODY-TIMEOUT!" NOT-RUNNING
   ms OPTION:SOME BODY-TIMEOUT-MS ! ;

\ None until a program calls BODY-TIMEOUT!, then the n it last set.
: BODY-TIMEOUT ( -- option<n> )
   BODY-TIMEOUT-MS @ ;


\ How every error answer is rendered: the rejections the server makes itself
\ (400, 404, 405, 408, 413, 431, 500, 501) and every ERROR! a handler calls,
\ given the response, the status, a short code and a message. The hook sets the
\ status and the body through the public response words; REQUEST-ID$ is the id
\ the fault was reported under, which the server writes as the answer's
\ Request-Id header itself. It replaces the plain-text default, one line
\ of `code: message (request id)`. For a rejection or a fault the hook runs
\ outside the handler's boundary under the task's own catch: a hook that
\ throws there is reported on stderr under the request id, and the client gets
\ the plain-text default with code error_hook and the status it was owed, so
\ the task answers and goes on to the connection's next request.
: ON-ERROR ( [ response n str str -- ] -- ) {: q :}
   s" HTTP:ON-ERROR" NOT-RUNNING
   q 0 ERROR-HOOK ! ;


\ The Cache-Control value a static file is sent with, given its path. It
\ replaces the default, `no-cache` for every file.
: CACHE-RULE! ( [ str -- str ] -- ) {: q :}
   s" HTTP:CACHE-RULE!" NOT-RUNNING
   q 0 CACHE-HOOK ! ;


\ The static path that answers a GET or HEAD whose own path names no file,
\ given that path; an empty answer is no fallback, which is the default. A
\ single-page application answers its client routes with its one page this
\ way.
: FALLBACK-RULE! ( [ str -- str ] -- ) {: q :}
   s" HTTP:FALLBACK-RULE!" NOT-RUNNING
   q 0 FALLBACK-HOOK ! ;


\ The connection and the peer's bytes past what the task read (valid until the
\ handler ends); the taker closes it, or REPLY does. E-STATE outside a handler,
\ a second time or once the first send of the answer's WRITEs has gone.
: TAKE-OVER ( request -- TCP4:connection str ) {: subject:request :}
   subject CONN-OF-REQUEST {: rec:^conn :}
   rec OFFERED? 0= if rec s" HTTP:TAKE-OVER" UNOFFERED then
   TAKEN rec CONN-HOLDER !
   construct access handed-off rec ACCESS-STATE!
   0 rec CONN-SERVING-LIVE atomic!
   rec CONN-SERVING @
   rec rec IN-AT@ rec AVAIL SPAN$ ;


private

\ What precedes the first send of an answer in pieces. A body read that failed
\ inside this handler throws again, so the client gets that read's rejection.
: FIRST-SEND ( ^conn -- ) {: rec:^conn :}
   rec CONN-HOLDER @ OFFERED = rec BODY-REJECTED? and if E-BODY-READ throw then
   rec CONN-SERVING @ rec DRAINED
   rec PIECES-HEAD
   KEPT rec CONN-HOLDER !
   construct access undelivered rec ACCESS-STATE!
   rec SEND-HEAD ;


: PAST-LENGTH ( ^conn -- ) {: rec:^conn :}
   REASON:OPEN
   s" HTTP:WRITE past the Content-Length HTTP:HEADER! stated, " REASON:APPEND
   rec CONN-STATED @ FMT:INT$ REASON:APPEND
   REASON:FIX s" state the body's length, or none" REASON:APPEND
   E-STATE REASON:STOP ;


: FLOW-PIECE ( str ^conn -- ) {: piece:str rec:^conn :}
   piece rec PAST-STATED? if rec PAST-LENGTH then
   piece STR:LEN rec ROOM-LEFT <= if piece rec GATHER exit then
   piece rec SPILL ;


\ An answer that is sent as its head alone counts the pieces the room has no
\ place for, and every one after them.
: GATHER-PIECE ( str ^conn -- ) {: piece:str rec:^conn :}
   rec PIECES-DROPPED? piece STR:LEN rec ROOM-LEFT > or 0= if
      piece rec GATHER exit
   then
   rec NO-BODY? if piece STR:LEN rec CONN-BODY-LEN +! exit then
   piece rec PAST-STATED? if rec PAST-LENGTH then
   rec FIRST-SEND
   piece rec SPILL ;


public

\ The next piece of the answer's body, whose bytes are the caller's again once
\ WRITE returns; an empty piece does nothing. Pieces gather in 64 KiB the
\ connection holds: an answer that fits there goes whole once the handler
\ returns, under one Content-Length, and a longer one begins with the WRITE that
\ overfills it, which reads the request's unread body, then sends the head, with
\ the length HEADER! stated as Content-Length, else chunked, or to an HTTP/1.0
\ client until the close. From there the status, headers and request body are
\ settled: STATUS!, HEADER!, ERROR!, TAKE-OVER, BODY$ and READ are E-STATE, and
\ a handler that throws or returns short of its stated length cuts the answer,
\ its connection closing with no end of body sent. An HTTP/1.0 client given no
\ length would take that close for the body's end, so its connection is reset;
\ the unix socket has no reset, and there such an answer looks whole: state its
\ length. HEAD and a status without a body count the pieces and send the head
\ alone. WRITE waits while the peer is slow to read; one that is gone, or has
\ read nothing for the config's idle, throws E-HTTP-BODY-WRITE, no fault of the
\ handler's.
\ After BODY!, JSON! or BYTES!, after TAKE-OVER, or past the stated length, it
\ is E-STATE.
: WRITE ( response str -- ) {: subject:response piece:str :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   piece STR:LEN 0= if exit then
   rec CONN-HOLDER @ TAKEN = if s" HTTP:WRITE" AFTER-TAKEN then
   rec CONN-ANSWER @ MATCH answering
      building OF rec OPEN-ROOM piece rec GATHER-PIECE ENDOF
      whole OF
         s" HTTP:WRITE after a whole body; give a body whole or in pieces, never both"
         E-STATE REASON:THROW
      ENDOF
      gathering OF piece rec GATHER-PIECE ENDOF
      flowing OF piece rec FLOW-PIECE ENDOF
      ended OF E-STATE throw ENDOF
      broken OF E-BODY-WRITE throw ENDOF
   ;MATCH ;


\ One whole answer on a connection a handler took, from any task: the status,
\ the content type and the body, with Connection: close and Request-Id the id
\ given, a copy of the REQUEST-ID$ its handler read; a BODYLESS? status
\ sends no length and no body. Then the lingering close an answered
\ connection gets. True when the OS took every byte, false when a write failed
\ (the peer has reset the connection) or the peer read nothing for the config's
\ idle. A type or id holding CR, LF or NUL is
\ E-HEADER before any write. REPLY closes the connection on every way out, a
\ throw or a TASK:HALT included.
: REPLY ( TCP4:connection str n str str -- bool )
   {: conn:TCP4:connection id:str status:n type:str body:str :}
   conn TCP4:CONNECTION>N REPLYING !
   id status type body [: SEND-REPLY ;] [: CLOSE-REPLYING ;] finally ;


\ The address and port to listen on and how long a connection may stay silent,
\ or read nothing of an answer it is being sent, before it is closed. A client
\ reads while its end of the connection acknowledges bytes; on Windows, which
\ does not tell, while the socket takes more of the answer.
STRUCTURE config DERIVE addr
   FIELD address n
   FIELD port n
   FIELD idle ms
   FIELD unix str  \ a unix socket's path to listen on as well, empty for none
;STRUCTURE


private

\ Opens a reason `HTTP:START's <name> <value><unit>: expected `.
: START-SETTING ( str n str -- ) {: name:str value:n unit:str :}
   REASON:OPEN s" HTTP:START's " REASON:APPEND name REASON:APPEND
   s"  " REASON:APPEND value FMT:INT$ REASON:APPEND unit REASON:APPEND
   s" : " REASON:APPEND REASON:EXPECTED ;


: START-COUNTS ( -- )
   0 ACCEPTED-COUNT !
   0 STARTED-COUNT !
   0 LEFT-COUNT !
   0 KILLED-COUNT !
   0 START-ERROR atomic!
   NULLABLE:NONE LIVE !
   0 ENDED atomic!
   0 ACCEPT-ARMED !
   0 UNIX-ARMED !
   0 WAKE-ARMED ! ;


\ Opens the listening sockets, the unix one when a path is given, for a run
\ claimed as starting; a failure closes both and puts the run back to idle.
: OPEN-CLAIMED ( n n str -- ) {: address:n port:n path:str :}
   [: address port OPEN-LISTENER  path STR:LEN 0<> if path OPEN-UNIX then ;]
   catch {: code:n :}
   code 0 <> if DROP-LISTENERS construct run idle RUN! code throw then ;


\ E-STATE for the call named on a run it cannot move, with the fix.
: RUN-REJECTED ( run str str -- ) {: found:run call:str fix:str :}
   REASON:OPEN call REASON:APPEND
   s"  while the server is " REASON:APPEND found RUN-NAME$ REASON:APPEND
   REASON:FIX fix REASON:APPEND
   E-STATE REASON:STOP ;


: START-REJECTED ( run -- )
   s" HTTP:START" s" call it once, or again after HTTP:STOP" RUN-REJECTED ;


\ START's claim of the run: true for the socket BIND holds, false for an idle
\ run, which has none.
: CLAIM-START ( -- bool )
   construct run bound construct run starting RUN-MOVE
   construct run bound RUN-EQ if true exit then
   construct run idle construct run starting RUN-MOVE {: found:run :}
   found construct run idle RUN-EQ 0= if found START-REJECTED then
   false ;


\ A START after BIND serves only the socket BIND holds: one whose config names
\ another address, or a port neither 0 nor the bound one, puts the run back to
\ bound.
: UNFIT-HELD ( n n -- ) {: address:n port:n :}
   address BOUND-ADDRESS @ =  port 0= port BOUND-PORT @ = or  and if exit then
   construct run bound RUN!
   REASON:OPEN s" HTTP:START after HTTP:BIND: " REASON:APPEND
   REASON:EXPECTED s" the bound " REASON:APPEND
   BOUND-ADDRESS @ BOUND-PORT @ ENDPOINT$ REASON:APPEND
   s" , or its address with port 0" REASON:APPEND
   REASON:FOUND address port ENDPOINT$ REASON:APPEND
   REASON:FIX s" give START the address and port BIND took, or port 0"
   REASON:APPEND
   E-SOCKET REASON:STOP ;


: HELD-PATH$ ( -- str )
   UNIX-PATH @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;


: UNIX-SHOWN ( str -- ) {: path:str :}
   path STR:LEN 0= if s" no unix socket" REASON:APPEND exit then
   s" the unix socket " REASON:APPEND  path false REASON:QUOTE ;


\ A START after BIND whose config's unix path is not BIND's, empty for none,
\ puts the run back to bound.
: UNFIT-UNIX ( str -- ) {: path:str :}
   path HELD-PATH$ STR:= if exit then
   construct run bound RUN!
   REASON:OPEN s" HTTP:START after HTTP:BIND: " REASON:APPEND
   REASON:EXPECTED HELD-PATH$ UNIX-SHOWN
   REASON:FOUND path UNIX-SHOWN
   REASON:FIX s" give START the unix path BIND took" REASON:APPEND
   E-SOCKET REASON:STOP ;


: BIND-REJECTED ( run -- ) {: found:run :}
   REASON:OPEN s" HTTP:BIND: " REASON:APPEND
   REASON:EXPECTED s" an idle server" REASON:APPEND
   REASON:FOUND s" a " REASON:APPEND found RUN-NAME$ REASON:APPEND
   s"  one" REASON:APPEND
   found construct run bound RUN-EQ  found construct run running RUN-EQ  or if
      REASON:FIX s" call HTTP:STOP before binding again" REASON:APPEND
   then
   E-STATE REASON:STOP ;


\ START's spare, opened before the run is claimed: a START that cannot open it
\ fails as a short bind does, logged, with E-SOCKET.
: OPEN-SPARE ( -- n )
   0 TCP4:SOCKET
   MATCH TCP4:socket-result
      opened OF TCP4:CONNECTION>N 1+ nip ENDOF
      failed OF
         TCP4:ERRNO>N s" opening" [: s" a spare descriptor" LOG:TEXT+ ;]
         STEP-FAILED
      ENDOF
   ;MATCH ;


\ START past its claim, true for the socket BIND holds; a throw leaves the run
\ bound or idle, and the spare to START to close.
: SERVE-CLAIMED ( bool n n str n -- )
   {: held:bool address:n port:n path:str idle:n :}
   held if address port UNFIT-HELD  path UNFIT-UNIX then
   idle IDLE-MS !
   START-COUNTS
   held 0= if address port path OPEN-CLAIMED then
   [: LAUNCH ;] catch {: launch:n :}
   launch 0 <> if UNLAUNCH launch throw then
   START-ERROR atomic@ {: arm:n :}
   arm 0 <> if arm START-FAILED then
   construct run running RUN! ;

public


\ Opens the config's listening sockets and serves nothing, so settings that name
\ the bound PORT come before START. E-STATE, naming the run, unless it is idle.
: BIND ( ^config -- )
   {: cfg:^config :}
   construct run idle construct run starting RUN-MOVE {: found:run :}
   found construct run idle RUN-EQ 0= if found BIND-REJECTED then
   cfg HTTP-CONFIG:ADDRESS @ cfg HTTP-CONFIG:PORT @ cfg HTTP-CONFIG:UNIX @
   OPEN-CLAIMED
   construct run bound RUN! ;


\ Serves the sockets BIND holds, E-SOCKET unless the config names their
\ address, port or 0, and unix path; without BIND, opens the config's first.
: START ( ^config -- )
   {: cfg:^config :}
   cfg HTTP-CONFIG:ADDRESS @ {: address:n :}
   cfg HTTP-CONFIG:PORT @ {: port:n :}
   cfg HTTP-CONFIG:UNIX @ {: path:str :}
   cfg HTTP-CONFIG:IDLE @ MS>N {: idle:n :}
   RUN@ {: now:run :}
   now SERVES? if now START-REJECTED then
   idle 1 < if
      s" idle" idle s"  ms" START-SETTING s" at least 1 ms" REASON:APPEND
      REASON:FIX
      s" give how long a connection may stay silent, 1 ms or more" REASON:APPEND
      E-IDLE REASON:STOP
   then
   OPEN-SPARE {: spare:n :}
   false [: drop CLAIM-START ;] catch {: claimed:n :}
   claimed 0<> if
      drop  spare 1- TCP4:>CONNECTION CLOSE-CONNECTION  claimed throw
   then
   {: held:bool :}
   spare SPARE !
   [: held address port path idle SERVE-CLAIMED ;] catch {: code:n :}
   code 0<> if DROP-SPARE code throw then ;


\ The port the listener bound, from BIND or START on.
: PORT ( -- n )
   BOUND-PORT @ ;


\ The address the listener actually bound, which is what a package deciding
\ whom to trust on this server must ask rather than the configuration.
: ADDRESS ( -- n )
   BOUND-ADDRESS @ ;



\ How many of them the last stop had to kill past its bound instead of waiting
\ out. Zero is a server every task of which ended itself.
: KILLED-TASKS ( -- n )
   KILLED-COUNT @ ;



\ Ends a bound or served run and gives back all but a passed socket, leaving
\ the unix socket's file and its lock file: a request begun by the end of the
\ stop's linger is answered and closed; a task busy past the bound is killed.
: STOP ( -- )
   construct run bound construct run stopping RUN-MOVE
   construct run bound RUN-EQ if UNBIND exit then
   TASK:SELF 0 STOPPER-TCB !   \ before the run moves: a task that reads stopping hints it
   construct run running construct run stopping RUN-MOVE {: found:run :}
   found construct run running RUN-EQ 0= if
      found s" HTTP:STOP" s" call it once after HTTP:BIND or HTTP:START returns"
      RUN-REJECTED
   then
   WAKER AIO:WAKE
   LISTENER-TASK TASK:KILL
   WAKE-LIVE
   STARTED-COUNT @ 1+ {: tasks:n :}   \ the listener is joined: no more start
   tasks AWAIT-TASKS
   tasks LEFT-COUNT atomic@ - KILLED-COUNT !
   HALT-LIVE
   begin DROP-FIRST 0= until
   DROP-SPARE
   PIPE-CLOSE
   0 ENDED atomic!
   START-READY TASK:SEMAPHORE-DESTROY
   STATIC-CLOSE
   construct run idle RUN! ;



;package
