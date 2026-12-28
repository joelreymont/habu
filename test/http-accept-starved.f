\ The HTTP server short of descriptors (src/lib/net/http.f). Its own process: it
\ lowers RLIMIT_NOFILE, fills the descriptor table and pipes stderr, process-wide
\ state. A START short of one fails and leaves no server, logging a failed bind
\ or, for the listener's queue, the queue's errno. Once started, a connection
\ the server has no descriptor or queue for is answered 500 and dropped with an
\ error line, and once the fillers close the same listener serves a fresh one.
\ A shed whose spare frees no slot ends the server's process, as does an accept
\ that breaks.
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/date.f
require src/lib/fd.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/test/fd-limit.f
require src/lib/test/subject.f
require src/lib/time.f

package HTTP-ACCEPT-STARVED-TEST

private

$7F000001 constant LOOPBACK
$1F4 constant IDLE-MS
$40 constant SOFT-LIMIT
$1000 constant LINE-CAP
$1000 constant RES-CAP
0 constant F-DUPFD
1 constant F-GETFD
4 constant F-SETFL
10 constant LF
12 constant STATUS-BYTES       \ "HTTP/1.1 200"
: O-NONBLOCK ( -- n ) HB-TARGET-MACOS? if 4 else $800 then ;
: ECONNRESET ( -- n ) HB-TARGET-MACOS? if 54 else 104 then ;

TYPED-VARIABLE CFG HTTP:config

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG ;

CAST: BLEN>N ( NUMBER:byte-len -- n )

PROCESS-SYMBOLS
FUNCTION: DUP2 dup2 ( n n -- i32 ) ;FUNCTION

LINE-CAP BUFFER: LINE-BUF
RES-CAP BUFFER: RES-BUF
SOFT-LIMIT TYPED-BUFFER FILLER n
variable FILLED
variable SAVED-SOFT
variable LINE-U
variable PIPE-R
variable PIPE-W
variable SAVED-ERR
variable READ-ERRNO
variable THREAD-SEEN
variable BASELINE
variable GOT
variable EOF-SEEN


: OK ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS! ;


: LOWER-LIMIT ( -- )
   FD-LIMIT:SOFT SAVED-SOFT !
   SOFT-LIMIT FD-LIMIT:SOFT! ;


\ Duplicates stdin until the soft limit rejects one: true when it did, false
\ when the limit never bit.
: FILL ( -- bool )
   0 FILLED !
   begin
      FILLED @ SOFT-LIMIT < while
      0 F-DUPFD 0 fcntl {: fd:n :}
      fd 0 < if true exit then
      fd FILLED @ FILLER !
      1 FILLED +!
   repeat
   false ;


: CLOSE-LAST-FILLER ( -- )
   -1 FILLED +!
   FILLED @ FILLER @ close ;


: CLOSE-FILLERS ( -- )
   begin FILLED @ 0 > while CLOSE-LAST-FILLER repeat ;


: STDERR-TO-PIPE ( -- )
   pipe {: r:n w:n rc:n :}
   rc 0 T=
   r PIPE-R !
   w PIPE-W !
   r F-SETFL O-NONBLOCK fcntl 0 T=
   FD:STDERR FD>N F-DUPFD 3 fcntl SAVED-ERR !
   0 LINE-U ! ;


: STDERR-BACK ( -- )
   SAVED-ERR @ FD:STDERR FD>N DUP2 FD:STDERR FD>N T=
   SAVED-ERR @ close
   PIPE-W @ close
   PIPE-R @ close ;


\ The first line read, its LF included: LINE-U long while none has ended.
: FIRST-LEN ( -- n )
   0 begin
      dup LINE-U @ < if LINE-BUF over + c@ LF <> else false then
   while 1+ repeat
   1+ LINE-U @ min ;

\ The first line after its LOG stamp, or all of it when it is shorter than one.
: UNSTAMPED$ ( -- str )
   FIRST-LEN {: u:n :}
   u DATE:TIME-LEN < if LINE-BUF u >str exit then
   LINE-BUF DATE:TIME-LEN + u DATE:TIME-LEN - >str ;


\ From the first text in the pipe to its LF, or an empty text until that line
\ has ended.
: LINE-FROM$ ( str -- str ) {: head:str :}
   LINE-BUF LINE-U @ >str {: all:str :}
   all head STR:FIND-SUB MATCH option
      none OF all STR:DATA 0 >str exit ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: at:n :}
   all at all STR:LEN at - STR:SLICE {: rest:str :}
   rest LF STR:INDEX-OF MATCH option
      none OF rest STR:DATA 0 >str ENDOF
      some OF IDX>N 1+ {: u:n :} rest 0 u STR:SLICE ENDOF
   ;MATCH ;


\ `<head>errno <EMFILE>: <its text><tail>` and LF, in the shared builder.
: EMFILE-LINE$ ( str str -- str ) {: head:str tail:str :}
   SB-RESET  head SB-APPEND  s" errno " SB-APPEND  FS:EMFILE FMT:SB-U
   s" : " SB-APPEND  FS:EMFILE FS:ERRNO$ SB-APPEND  tail SB-APPEND
   LF SB-APPEND-C  SB$ ;


\ The answer of a connection the server has no descriptor or queue for.
: REFUSAL$ ( -- str )
   s\" HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" ;


\ What the pipe holds so far, read without waiting.
: TAKE-LINE ( -- )
   PIPE-R @ LINE-BUF LINE-U @ + LINE-CAP LINE-U @ - SPAN:MAKE read {: got:n :}
   got 0 > if got LINE-U +! then ;


: LINE-ENDED? ( -- bool )
   FIRST-LEN 0= if false exit then
   LINE-BUF FIRST-LEN + 1- c@ LF = ;


\ The server's first line has ended.
: SETTLED? ( -- bool )
   TAKE-LINE
   LINE-ENDED? ;


\ The server's second line has ended.
: TWO-SETTLED? ( -- bool )
   TAKE-LINE
   LINE-BUF LINE-U @ >str s\" \n" STR:COUNT-SUB 2 >= ;


\ All the pipe holds past the first line, after its LOG stamp.
: SECOND-UNSTAMPED$ ( -- str )
   FIRST-LEN {: u:n :}
   LINE-U @ u - {: rest:n :}
   rest DATE:TIME-LEN < if LINE-BUF u + rest >str exit then
   LINE-BUF u + DATE:TIME-LEN + rest DATE:TIME-LEN - >str ;


: RAW-OPEN ( -- TCP4:connection )
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop -1 TCP4:>CONNECTION ENDOF
   ;MATCH ;


: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;


\ The answer's first bytes, once some have arrived. A rejected read answers none
\ and leaves its errno in READ-ERRNO.
: ANSWER$ ( TCP4:connection -- str ) {: conn:TCP4:connection :}
   0 READ-ERRNO !
   conn TIME:FOREVER TCP4:READABLE-WITHIN?
   MATCH TCP4:ready-result
      ready OF ENDOF
      idle OF ENDOF
      failed OF drop ENDOF
   ;MATCH
   conn RES-BUF RES-CAP TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N ENDOF
      closed OF BLEN>N ENDOF
      failed OF TCP4:ERRNO>N READ-ERRNO ! 0 ENDOF
   ;MATCH {: got:n :}
   RES-BUF got STATUS-BYTES min >str ;


: GET ( -- TCP4:connection )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" GET /ok HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   TCP4:WRITE DROP-STATUS
   conn ;


\ Every byte the connection gives up to its end, read into RES-BUF: GOT bytes,
\ EOF-SEEN once the end is the peer's end of stream, else READ-ERRNO set.
: READ-ALL ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 GOT !  false EOF-SEEN !  0 READ-ERRNO !
   begin
      conn RES-BUF GOT @ + RES-CAP GOT @ - TCP4:TRANSFER-BYTES TCP4:READ
      MATCH TCP4:read-result
         data OF BLEN>N GOT +! false ENDOF
         closed OF BLEN>N GOT +! true EOF-SEEN ! true ENDOF
         failed OF TCP4:ERRNO>N READ-ERRNO ! true ENDOF
      ;MATCH
   until ;


\ The connection read whole: the 500 and then its end of stream.
: REFUSED ( TCP4:connection -- )
   READ-ALL
   s" a connection with no descriptor reads the 500" T-LABEL
   RES-BUF GOT @ >str REFUSAL$ T$=
   s" and then its end of stream" T-LABEL EOF-SEEN @ TTRUE ;


\ The pipe, read again, holds the first line and nothing after it.
: ONE-LINE ( -- )
   TAKE-LINE
   s" the server writes one line for it" T-LABEL LINE-U @ FIRST-LEN T= ;


\ EMFILE leaves the connection queued on Linux, which the listener answers with
\ its spare. macOS dequeues and closes it: a read may see its end of stream
\ before the reset the request draws.
: STARVED-ANSWER ( TCP4:connection -- ) {: conn:TCP4:connection :}
   HB-TARGET-MACOS? if
      s" macOS drops the starved connection" T-LABEL
      conn READ-ALL
      GOT @ 0 T=
      EOF-SEEN @ READ-ERRNO @ ECONNRESET = or TTRUE
      exit
   then
   conn REFUSED ;


: STARVED-TAIL$ ( -- str )
   HB-TARGET-MACOS? if s" ; no connection pending" exit then
   s" ; connection answered 500 and dropped" ;


\ Each client takes the last free descriptor, so the second shed uses the
\ first's spare. Answers are read after the fillers close: none hangs the case.
: STARVED-CASE ( -- )
   STDERR-TO-PIPE
   LOWER-LIMIT
   s" the soft limit leaves no descriptor" T-LABEL FILL TTRUE
   PIPE-W @ FD:STDERR FD>N DUP2 FD:STDERR FD>N T=
   CLOSE-LAST-FILLER
   GET {: starved:TCP4:connection :}
   [: SETTLED? ;] TEST-WAIT:POLL
   ONE-LINE
   CLOSE-LAST-FILLER
   GET {: again:TCP4:connection :}
   [: TWO-SETTLED? ;] TEST-WAIT:POLL
   STDERR-BACK
   s" a starved accept is an error line on stderr" T-LABEL
   UNSTAMPED$ s"  error http: accept failed, " STARVED-TAIL$ EMFILE-LINE$ T$=
   s" so is a second one, and nothing more" T-LABEL
   SECOND-UNSTAMPED$ s"  error http: accept failed, " STARVED-TAIL$ EMFILE-LINE$ T$=
   CLOSE-FILLERS
   SAVED-SOFT @ FD-LIMIT:SOFT!
   starved STARVED-ANSWER
   starved TCP4:CLOSE DROP-STATUS
   again STARVED-ANSWER
   again TCP4:CLOSE DROP-STATUS
   GET {: fresh:TCP4:connection :}
   s" the listener outlives a starved accept and answers once descriptors are free" T-LABEL
   fresh ANSWER$ s" HTTP/1.1 200" T$=
   fresh TCP4:CLOSE DROP-STATUS ;


: TRY-START ( -- n )
   [: SERVER-CONFIG HTTP:START ;] catch ;


: START-FAILED ( n -- ) {: code:n :}
   s" a failed start leaves no server" T-LABEL HTTP:RUNNING? TFALSE
   code E-TASK-THREAD = if true THREAD-SEEN ! then
   CLOSE-LAST-FILLER ;


\ The line a listener stopped by a throw logs.
: STOPPED$ ( -- str )
   s" error http: listener stopped, " LINE-FROM$ ;


: STOPPED? ( -- bool )
   TAKE-LINE
   STOPPED$ STR:LEN 0<> ;


\ START fails cleanly while a descriptor is short, the listener's queue
\ included, whose stopped listener logs the queue's errno with the throw.
: SHORT-START-CASE ( -- )
   STDERR-TO-PIPE
   LOWER-LIMIT
   s" the soft limit leaves no descriptor to start" T-LABEL FILL TTRUE
   PIPE-W @ FD:STDERR FD>N DUP2 FD:STDERR FD>N T=
   false THREAD-SEEN !
   begin TRY-START dup 0 <> FILLED @ 0 > and while START-FAILED repeat
   s" START succeeds once descriptors are free" T-LABEL 0 T=
   s" the listener's queue was short once" T-LABEL THREAD-SEEN @ TTRUE
   [: STOPPED? ;] TEST-WAIT:POLL
   STDERR-BACK
   s" a short listener queue's stop line names its errno" T-LABEL
   STOPPED$ {: line:str :}
   line s" error http: listener stopped, throw -3603 " STR:STARTS-WITH? TTRUE
   line s" , " s" " EMFILE-LINE$ STR:ENDS-WITH? TTRUE
   CLOSE-FILLERS
   SAVED-SOFT @ FD-LIMIT:SOFT! ;


\ Descriptors open below the lowered soft limit.
: OPEN-COUNT ( -- n )
   0 SOFT-LIMIT 0 ?do i F-GETFD 0 fcntl 0 >= if 1+ then loop ;


: QUIET? ( -- bool ) OPEN-COUNT BASELINE @ = ;


\ A task short of descriptors for its queue answers 500, closes its connection
\ and logs the queue's errno with the throw. A connection's task gives its
\ socket and queue back after its client has the answer, so the case ends once
\ the table is back to its count at the start.
: QUEUE-SHORT-CASE ( -- )
   TASK:QUEUE drop                \ the client's waits need no descriptor
   OPEN-COUNT BASELINE !
   STDERR-TO-PIPE
   LOWER-LIMIT
   s" the soft limit leaves two descriptors" T-LABEL FILL TTRUE
   PIPE-W @ FD:STDERR FD>N DUP2 FD:STDERR FD>N T=
   CLOSE-LAST-FILLER  CLOSE-LAST-FILLER
   GET {: short:TCP4:connection :}
   short REFUSED
   [: SETTLED? ;] TEST-WAIT:POLL
   ONE-LINE
   STDERR-BACK
   s" a short queue's error line names its errno" T-LABEL
   UNSTAMPED$ {: line:str :}
   line s"  error http: connection failed, throw -3603 "
   STR:STARTS-WITH? TTRUE
   line s" , " s" ; answered 500 and closed" EMFILE-LINE$ STR:ENDS-WITH? TTRUE
   CLOSE-FILLERS
   SAVED-SOFT @ FD-LIMIT:SOFT!
   short TCP4:CLOSE DROP-STATUS
   GET {: fresh:TCP4:connection :}
   s" a connection after the short queue is served" T-LABEL
   fresh ANSWER$ s" HTTP/1.1 200" T$=
   fresh TCP4:CLOSE DROP-STATUS
   [: QUIET? ;] TEST-WAIT:POLL ;


\ The shed ends its process, so the server runs in a child engine. macOS keeps
\ no connection pending at EMFILE, so it has none to shed.
: LOST-SLOT-CASE ( -- )
   HB-TARGET-MACOS? if exit then
   s" require test/fixtures/http-lost-slot.f" EXIT-STATUS:SYSTEM SUBJECT:REJECTED
   {: err:str exited:bool :}
   err s" error http: short of descriptors or memory, the process ends, spare given up, accept failed, "
   s" " EMFILE-LINE$ STR:CONTAINS? {: logged:bool :}
   logged exited and 0= if err type cr then
   s" a shed that frees no slot logs why" T-LABEL
   logged TTRUE
   s" and ends the process with EXIT-STATUS:SYSTEM" T-LABEL
   exited TTRUE ;


\ A broken accept ends its process, so the server runs in a child engine. Only
\ Linux fails the accept of a listening socket shut down, with EINVAL.
: BROKEN-LISTENER-CASE ( -- )
   HB-TARGET-LINUX? 0= if exit then
   s" require test/fixtures/http-broken-listener.f" EXIT-STATUS:SYSTEM
   SUBJECT:REJECTED {: err:str exited:bool :}
   SB-RESET
   s" error http: listener broken, the process ends, accept failed, errno "
   SB-APPEND  FS:EINVAL FMT:SB-U  s" : " SB-APPEND  FS:EINVAL FS:ERRNO$ SB-APPEND
   LF SB-APPEND-C
   err SB$ STR:CONTAINS? {: logged:bool :}
   logged exited and 0= if err type cr then
   s" a broken accept logs why" T-LABEL
   logged TTRUE
   s" and ends the process with EXIT-STATUS:SYSTEM" T-LABEL
   exited TTRUE ;


\ SHORT-START-CASE comes first, before any listener holds its queue, and leaves
\ its server running for the others. QUEUE-SHORT-CASE runs before any
\ connection's task has made a queue.
: RUN ( -- )
   s" GET" s" /ok" [: OK ;] HTTP:ROUTE
   SHORT-START-CASE
   QUEUE-SHORT-CASE
   STARVED-CASE
   HTTP:STOP
   s" every task ends itself at STOP" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   LOST-SLOT-CASE
   BROKEN-LISTENER-CASE ;


T-RESET
RUN
T-REPORT
s" http-accept-starved: ok" type LF emit

;package
