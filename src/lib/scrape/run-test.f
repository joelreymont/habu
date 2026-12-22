\ run-test.f - scrape/run.f's run record and requests against an HTTP server
\ on a free loopback port in this process; nothing reaches the internet. The
\ CURL loop and the server start before the cases and stop after them.
\ Run: bin/hb --load src/lib/scrape/run-test.f
require src/lib/prelude.f
require src/lib/error.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/log.f
require src/lib/test/assert.f
require src/lib/test/stderr.f
require src/lib/test-fsm.f
require src/lib/net/curl.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/http.f
require src/lib/net/tcp4.f
require src/lib/scrape/run.f

using SCRAPE-RUN
package SCRAPE-RUN-TEST

private

\ SCRAPE-RUN's lock HALT walks the open runs under.
EXPORT SCRAPE-RUN:HANDLE-LOCK
\ SCRAPE-RUN's first pause, which two cases lengthen past their run's deadline
\ and the busy case cuts to a millisecond.
EXPORT SCRAPE-RUN:FIRST-PAUSE-MS

\ The quotation run while HANDLE-LOCK is held, as HALT's walk holds it.
: LOCKED ( [ -- ] -- ) {: x :}
   HANDLE-LOCK TASK:GET
   x [: HANDLE-LOCK TASK:RELEASE ;] finally ;

$7F000001 constant LOOPBACK
-9973 s" the run test's FAIL case threw it" ERROR:CODE E-RUN-TEST
-9984 s" the run test's listener failed" ERROR:CODE E-FIXTURE

TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE A-URL ^VEC:vector<u8>   \ the address each task asks for
TYPED-VARIABLE B-URL ^VEC:vector<u8>
TYPED-VARIABLE A-RUN ^run
TYPED-VARIABLE B-RUN ^run
variable STEP                  \ atomic: how far the two tasks have gone
10000 constant STEP-MS         \ the longest a task waits for the other's step
1000000 constant NS-PER-MS     \ nanoseconds in a millisecond
variable A-CODE                \ what each task's checks found wrong, 0 for nothing
TYPED-VARIABLE LONG-PATH ^VEC:vector<u8>   \ a busy page's path: `/` and 300 `x`s
TYPED-VARIABLE LONG-TYPE ^VEC:vector<u8>   \ a content-type line of 300 bytes and more
variable B-CODE
$100000 TASK:TASK TASK-A
$100000 TASK:TASK TASK-B


\ ---- the server ----------------------------------------------------------------

: PAGE-A ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" X-Kept" s" yes" HTTP:HEADER!
   answer s" page a" HTTP:BODY! ;

: PAGE-B ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" page b" HTTP:BODY! ;

\ The posted body answered whole.
: ECHO ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer asked HTTP:BODY$ HTTP:BODY! ;

\ The request's content type answered whole.
: TYPE-ECHO ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked s" Content-Type" HTTP:HEADER-OF$ {: kind:str found:bool :}
   answer 200 HTTP:STATUS!
   answer kind HTTP:BODY! ;

\ A redirect to LONG-PATH.
: BUSY ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 302 HTTP:STATUS!
   answer s" Location" LONG-PATH @ VEC:BYTES HTTP:HEADER! ;

\ A redirect to a page named relative to this one.
: MOVED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 302 HTTP:STATUS!
   answer s" Location" s" ../dir/b?q=1" HTTP:HEADER! ;

: SERVE ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /dir/a" [: PAGE-A ;] HTTP:ROUTE
   s" GET" s" /dir/b" [: PAGE-B ;] HTTP:ROUTE
   s" GET" s" /dir/moved" [: MOVED ;] HTTP:ROUTE
   s" POST" s" /echo" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /type" [: TYPE-ECHO ;] HTTP:ROUTE
   s" GET" s" /dir/busy" [: BUSY ;] HTTP:ROUTE
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   1000 >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

\ The loopback address of a path at a port, in a vector of its own.
: PORT-URL ( n str -- ^VEC:vector<u8> ) {: port:n path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" http://127.0.0.1:" v VEC:APPEND
   port FMT:INT$ v VEC:APPEND
   path v VEC:APPEND
   v ;

\ The server's address of a path.
: URL ( str -- ^VEC:vector<u8> ) {: path:str :}
   HTTP:PORT path PORT-URL ;


\ ---- one run ---------------------------------------------------------------------

: GET-CASE ( -- )
   s" a GET answers the page" T-LABEL
   A-URL @ VEC:BYTES GET$ s" page a" T$=
   s" a kept header is read by name in any case" T-LABEL
   s" x-kept" HEADER$ TTRUE s" yes" T$=
   s" HEADERS$ is the whole block it is read from" T-LABEL
   HEADERS$ s" X-Kept: yes" STR:CONTAINS-CI? TTRUE
   s" a field the block lacks is none" T-LABEL
   s" x-absent" HEADER$ TFALSE STR:LEN 0 T=
   s" the note names the host, the path and the status" T-LABEL
   LAST-REQUEST$ s" 127.0.0.1:" STR:STARTS-WITH? TTRUE
   LAST-REQUEST$ s" /dir/a (HTTP 200)" STR:ENDS-WITH? TTRUE ;

: POST-CASE ( -- )
   s" a POST sends its body and answers the page" T-LABEL
   s" /echo" URL {: v:^ :}
   v VEC:BYTES s" {}" POST-JSON$ s" {}" T$=
   v VEC:DELETE ;

: REDIRECT-CASE ( -- )
   s" UNFOLLOWED$ answers the redirect's status" T-LABEL
   s" /dir/moved" URL {: v:^ :}
   v VEC:BYTES UNFOLLOWED$ 302 T= drop
   s" a relative Location is joined to the request's address" T-LABEL
   LOCATION$  s" /dir/b?q=1" URL {: want:^ :}  want VEC:BYTES T$=
   want VEC:DELETE
   v VEC:DELETE ;

\ The text and 300 `x`s, in a vector of its own.
: LONG ( str -- ^VEC:vector<u8> ) {: head:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   head v VEC:APPEND
   300 0 ?do 120 >U8 v VEC:PUSH c! loop
   v ;

: TYPE-CASE ( -- )
   s" a POST's content-type line past 256 bytes is sent whole" T-LABEL
   s" /type" URL {: v:^ :}
   LONG-TYPE @ VEC:BYTES {: line:str :}
   s" Content-Type: " STR:LEN {: key:n :}
   v VEC:BYTES s" {}" line POST-TYPED$
   line key line STR:LEN key - STR:SLICE T$=
   v VEC:DELETE ;

\ A busy page answers "not now" at every attempt, so the request ends
\ unavailable after its pauses, which this case makes a millisecond.
: BUSY-CASE ( -- )
   s" a busy page's path past 256 bytes is held whole" T-LABEL
   LONG-PATH @ VEC:BYTES BUSY-AT!
   s" /dir/busy" URL {: v:^ :}
   FIRST-PAUSE-MS @ {: was:n :}
   1 FIRST-PAUSE-MS !
   [: [: v VEC:BYTES UNFOLLOWED$ 2drop ;] E-UNAVAILABLE TTHROWSQ ;]
   [: was FIRST-PAUSE-MS ! ;] finally
   LAST-REQUEST$ LONG-PATH @ VEC:BYTES STR:CONTAINS? TTRUE
   s" " BUSY-AT!
   v VEC:DELETE ;

: FAILING ( -- )
   s" tag" s" the page names no tender" E-RUN-TEST FAIL ;

: FAIL-CASE ( -- )
   s" FAIL throws its code" T-LABEL
   [: FAILING ;] E-RUN-TEST TTHROWSQ
   s" FAIL's words are the run's last fault" T-LABEL
   LAST-FAULT$ s" tag: the page names no tender" T$= ;

: KEPT-AT ( -- n )
   s" kept text" KEEP$ STR:DATA NULL-PTR - ;

: ARENA-CASE ( ^run -- ) {: r :}
   s" KEEP$ copies the text" T-LABEL
   r [: s" kept" KEEP$ s" kept" T$= ;] IN-RUN
   s" a run's arena is freed as IN-RUN ends" T-LABEL
   r [: KEPT-AT ;] IN-RUN
   r [: KEPT-AT ;] IN-RUN T= ;

: ONE-RUN ( -- )
   s" /" LONG LONG-PATH !
   s" Content-Type: application/json; q=" LONG LONG-TYPE !
   RUN-OPEN {: r :}
   r [: 0 PACING! GET-CASE POST-CASE TYPE-CASE BUSY-CASE REDIRECT-CASE FAIL-CASE ;] IN-RUN
   r ARENA-CASE
   r RUN-CLOSE
   LONG-PATH @ VEC:DELETE  LONG-TYPE @ VEC:DELETE ;


\ ---- two runs in two tasks -------------------------------------------------------

\ Whether the other task reached the step within STEP-MS.
: STEP-AT? ( n -- bool ) {: want:n :}
   TIME:MONO-NS STEP-MS NS-PER-MS * + {: until:n :}
   begin want STEP atomic@ > while
      TIME:MONO-NS until > if false exit then
      1 >MS TASK:WAIT-MS drop
   repeat true ;

\ The code the task's body was caught with, or the one that ended it.
: JOINED ( ^n -- n )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH ;

\ A's page read, then B's request made while B stays bound, then A's page and
\ note read: one buffer shared between the runs would hold B's page by then,
\ and one current run shared between the tasks would name B's request.
: A-STEPS ( -- )
   A-URL @ VEC:BYTES GET$ {: page:str :}
   1 STEP atomic!
   2 STEP-AT? 0= if 3 A-CODE ! then
   page s" page a" STR:= 0= if 1 A-CODE ! then
   LAST-REQUEST$ s" /dir/a (HTTP 200)" STR:ENDS-WITH? 0= if 2 A-CODE ! then
   3 STEP atomic! ;

: A-WORK ( -- )
   A-RUN @ [: A-STEPS ;] IN-RUN ;

: B-STEPS ( -- )
   B-URL @ VEC:BYTES GET$ s" page b" STR:= 0= if 1 B-CODE ! then
   2 STEP atomic!
   3 STEP-AT? 0= if 2 B-CODE ! then ;

: B-WORK ( -- )
   1 STEP-AT? 0= if 3 B-CODE ! exit then
   B-RUN @ [: B-STEPS ;] IN-RUN ;

: TWO-RUNS ( -- )
   s" two runs in two tasks keep their own pages and notes" T-LABEL
   0 STEP !  0 A-CODE !  0 B-CODE !
   RUN-OPEN A-RUN !  RUN-OPEN B-RUN !
   s" /dir/a" URL A-URL !  s" /dir/b" URL B-URL !
   [: [: A-WORK ;] catch TASK:RETURN ;] TASK-A TASK:ACTIVATE
   [: [: B-WORK ;] catch TASK:RETURN ;] TASK-B TASK:ACTIVATE
   TASK-A JOINED 0 T=  TASK-B JOINED 0 T=
   A-CODE @ 0 T=  B-CODE @ 0 T=
   A-URL @ VEC:DELETE  B-URL @ VEC:DELETE
   A-RUN @ RUN-CLOSE  B-RUN @ RUN-CLOSE ;


\ ---- a stop ---------------------------------------------------------------------

\ Each case's request runs in a run of its own on ASK-TASK, so HALT reaches it
\ through the open runs. The main task watches a loopback listener that answers
\ nothing, asks the stop and times the join; the run's deadline bounds a
\ request no stop reaches. A stop's speed is no claim, as the host's load sets
\ it: a case shows the stop ended the request by a join before the run's
\ deadline, counted from the run's opening, the instant the request would
\ otherwise have ended at.
$100000 TASK:TASK ASK-TASK
TYPED-VARIABLE ASK-RUN ^run
TYPED-VARIABLE HANG-URL ^VEC:vector<u8>   \ the listener's address
10000 constant DEADLINE-MS          \ the run's deadline: far past a loaded connection
10000 constant ARRIVE-MS            \ the longest wait for a connection
300 constant QUIET-MS               \ no attempt in it: under the first pause
1000 constant PAUSE-MS              \ the request's first pause
1000 constant LATE-MS               \ the run's deadline in the pace's late case
3000 constant CUT-MS                \ ... and in the pause's: past a loaded connection
600000 constant LONG-PAUSE-MS       \ a first pause or spacing far past it

: STATUS-OK ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop E-FIXTURE throw ENDOF
   ;MATCH ;

\ A loopback listener on a port the OS chooses, HANG-URL its address.
: LISTENER ( -- TCP4:listener )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND MATCH TCP4:bind-result
      bound OF ENDOF
      failed OF drop E-FIXTURE throw ENDOF
   ;MATCH {: lis:TCP4:listener :}
   lis 4 TCP4:LISTEN STATUS-OK
   lis TCP4:LOCAL MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N swap TCP4:ADDRESS>N drop ENDOF
      failed OF drop E-FIXTURE throw ENDOF
   ;MATCH
   s" /hang" PORT-URL HANG-URL !
   lis ;

\ Whether a connection arrived within the milliseconds.
: ARRIVED? ( TCP4:listener n -- bool ) {: lis:TCP4:listener ms:n :}
   lis ms >MS TCP4:PENDING-WITHIN? MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF drop E-FIXTURE throw ENDOF
   ;MATCH ;

\ The connection that arrived, taken; none arriving is the fixture's fault,
\ never a wait without end.
: TAKEN ( TCP4:listener -- TCP4:connection ) {: lis:TCP4:listener :}
   lis ARRIVE-MS ARRIVED? 0= if E-FIXTURE throw then
   lis TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF 2drop ENDOF
      failed OF drop E-FIXTURE throw ENDOF
   ;MATCH ;

: HANG-READ ( -- )   HANG-URL @ VEC:BYTES GET$ drop ;

: PAGE-READ ( -- )
   s" /dir/a" URL {: v:^ :}
   v VEC:BYTES GET$ drop
   v VEC:DELETE ;

\ ASK-RUN opened with the spacing and DEADLINE-MS.
: ASK-OPEN ( n -- )
   RUN-OPEN ASK-RUN !
   ASK-RUN @ [: PACING!  DEADLINE-MS DEADLINE! ;] IN-RUN ;

: ASK-CLOSE ( TCP4:listener -- )
   TCP4:CLOSE-LISTENER STATUS-OK
   HANG-URL @ VEC:DELETE
   ASK-RUN @ RUN-CLOSE ;

\ The task's body: one GET of the listener in ASK-RUN, its code returned.
: ASKING ( -- )
   [: ASK-RUN @ [: HANG-READ ;] IN-RUN ;] catch TASK:RETURN ;

\ The stop asked and the task joined: the code its request ended with. The
\ stop is lifted after.
: HALT-JOINED ( -- n )
   HALT
   ASK-TASK JOINED
   RESUME ;

\ The milliseconds since the monotonic instant.
: MS-SINCE ( n -- n )
   TIME:MONO-NS swap - NS-PER-MS / ;

\ A host that took the connection and answers nothing: the stop gives the
\ transfer up, with no second attempt.
: STOP-ATTEMPT-CASE ( -- )
   LISTENER {: lis:TCP4:listener :}
   TIME:MONO-NS {: opened:n :}
   0 ASK-OPEN
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   lis TAKEN {: conn:TCP4:connection :}
   HALT-JOINED {: code:n :}
   opened MS-SINCE {: ms:n :}
   lis 0 ARRIVED? {: again:bool :}
   conn TCP4:CLOSE STATUS-OK  lis ASK-CLOSE
   s" a stop ends a request in its attempt stopped" T-LABEL
   code E-STOPPED T=
   s" a stop ends a request in its attempt before the run's deadline would have" T-LABEL
   ms DEADLINE-MS < TTRUE
   s" a request stopped in its attempt makes no other" T-LABEL
   again TFALSE ;

\ A host that closes the connection at once and a stop in the request's pause: the code it ended
\ with, ms from the run's opening to the join, and whether an attempt came early, again.
: STOP-PAUSE ( -- n n bool bool )
   LISTENER {: lis:TCP4:listener :}
   TIME:MONO-NS {: opened:n :}
   0 ASK-OPEN
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   lis TAKEN TCP4:CLOSE STATUS-OK
   lis QUIET-MS ARRIVED? {: early:bool :}
   HALT-JOINED {: code:n :}
   opened MS-SINCE {: ms:n :}
   lis 0 ARRIVED? {: again:bool :}
   lis ASK-CLOSE
   code ms early again ;

\ Under a first pause far past the run's deadline, a join before the deadline shows the stop
\ ended the pause, and no margin rests on the machine's load.
: STOP-PAUSE-CASE ( -- )
   LONG-PAUSE-MS FIRST-PAUSE-MS !
   [: STOP-PAUSE ;] [: PAUSE-MS FIRST-PAUSE-MS ! ;] finally
   {: code:n ms:n early:bool again:bool :}
   s" a stop ends a request in its pause stopped" T-LABEL
   code E-STOPPED T=
   s" a stop ends a pause before the run's deadline would have" T-LABEL
   ms DEADLINE-MS < TTRUE
   s" a closed connection is not tried again within the first pause" T-LABEL
   early TFALSE
   s" a request stopped in its pause makes no second attempt" T-LABEL
   again TFALSE ;

\ ASK-RUN, with CUT-MS for its deadline, asking a host that closes the
\ connection at once: the code its request ended with and whether a second
\ attempt arrived. The deadline counts from before the attempt, which a loaded
\ host may take over a second to connect, so it is CUT-MS, not LATE-MS.
: LATE-PAUSE ( -- n bool )
   LISTENER {: lis:TCP4:listener :}
   RUN-OPEN ASK-RUN !
   ASK-RUN @ [: 0 PACING!  CUT-MS DEADLINE! ;] IN-RUN
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   lis TAKEN TCP4:CLOSE STATUS-OK
   ASK-TASK JOINED {: code:n :}
   lis 0 ARRIVED? {: again:bool :}
   lis ASK-CLOSE
   code again ;

create CUT-LOG PATH-CAP allot     \ the file LATE-PAUSE-CASE's fd 2 goes to
variable CUT-LOG-U
create CUT-TEXT 4096 allot        \ ... and its text, read back

: CUT-LOG$ ( -- str )   CUT-LOG CUT-LOG-U @ >str ;

: CUT-LOG-MAKE ( -- )
   s" scrape-cut" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" CUT-LOG FS:JOIN-PATH CUT-LOG-U ! ;

\ How often run.f's debug line for a pause the deadline cuts short is in
\ CUT-LOG.
: CUT-LINES ( -- n )
   CUT-LOG$ CUT-TEXT 4096 FS:READ-ALL {: len:n :}
   CUT-TEXT len >str s" pausing until the run's deadline" STR:COUNT-SUB ;

\ A host that closes the connection at once, under a first pause far past the
\ run's deadline: the deadline ends the pause, and the request ends late. The
\ pause's debug line shows it was the pause the deadline cut short, not the
\ attempt, which a loaded host may make outlast CUT-MS.
: LATE-PAUSE-CASE ( -- )
   LONG-PAUSE-MS FIRST-PAUSE-MS !
   CUT-LOG-MAKE  CUT-LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!  LATE-PAUSE ;]
   [: LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE  PAUSE-MS FIRST-PAUSE-MS ! ;] finally
   {: code:n again:bool :}
   s" a deadline ends a request in its pause late" T-LABEL
   code E-DEADLINE T=
   s" the deadline cuts the request's pause short, not its attempt" T-LABEL
   CUT-LINES 1 T=
   s" a request ended late in its pause makes no second attempt" T-LABEL
   again TFALSE ;

\ A run that has just made a request, under a spacing far past the run's
\ deadline: the deadline ends the next request's wait, and it ends late. The
\ first request is setup, not the subject: it is made with no deadline, under
\ a page's own 30 s ceiling, and LATE-MS counts from its end, so a loaded host
\ that is slow to serve it cannot spend the deadline the wait is to meet.
: LATE-PACE-CASE ( -- )
   LISTENER {: lis:TCP4:listener :}
   RUN-OPEN ASK-RUN !
   ASK-RUN @ [: LONG-PAUSE-MS PACING! ;] IN-RUN
   ASK-RUN @ [: PAGE-READ ;] IN-RUN
   ASK-RUN @ [: LATE-MS DEADLINE! ;] IN-RUN
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   ASK-TASK JOINED {: code:n :}
   lis 0 ARRIVED? {: made:bool :}
   lis ASK-CLOSE
   s" a deadline ends a request in its pace late" T-LABEL
   code E-DEADLINE T=
   s" a request ended late in its pace makes no attempt" T-LABEL
   made TFALSE ;

\ A run that has just made a request: the next waits out the run's spacing,
\ far past its deadline, and the stop ends the wait with no attempt.
: STOP-PACE-CASE ( -- )
   LISTENER {: lis:TCP4:listener :}
   TIME:MONO-NS {: opened:n :}
   LONG-PAUSE-MS ASK-OPEN
   ASK-RUN @ [: PAGE-READ ;] IN-RUN
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   lis QUIET-MS ARRIVED? {: early:bool :}
   HALT-JOINED {: code:n :}
   opened MS-SINCE {: ms:n :}
   lis 0 ARRIVED? {: again:bool :}
   lis ASK-CLOSE
   s" a stop ends a request in its pace stopped" T-LABEL
   code E-STOPPED T=
   s" a stop ends a request in its pace before the run's deadline would have" T-LABEL
   ms DEADLINE-MS < TTRUE
   s" a request waiting out its pace makes no attempt" T-LABEL
   early TFALSE  again TFALSE ;

\ A stop asked before the run is opened: its request ends stopped with no
\ connection made, and once the stop is lifted the next request is made.
: HALT-FIRST-CASE ( -- )
   LISTENER {: lis:TCP4:listener :}
   HALT
   0 ASK-OPEN
   ASK-RUN @ [: [: HANG-READ ;] catch ;] IN-RUN {: code:n :}
   lis 0 ARRIVED? {: made:bool :}
   RESUME
   ASK-RUN @ [: [: PAGE-READ ;] catch ;] IN-RUN {: after:n :}
   lis ASK-CLOSE
   s" a request after a stop ends stopped" T-LABEL
   code E-STOPPED T=
   s" a request after a stop makes no connection" T-LABEL
   made TFALSE
   s" a request after RESUME is made" T-LABEL
   after 0 T= ;

\ The task's body: at step 1 it waits, serving no halt, until TASK:HALTED,
\ then makes one GET of the listener in ASK-RUN.
: HALTED-ASKING ( -- )
   1 STEP atomic!
   begin TASK:HALTED? 0= while TASK:WAIT repeat
   ASK-RUN @ [: HANG-READ ;] IN-RUN
   0 TASK:RETURN ;

\ A TASK:HALT pending as a request begins is served there: the task ends
\ halted, the request unnoted and no connection made.
: TASK-HALT-CASE ( -- )
   0 STEP !  LISTENER {: lis:TCP4:listener :}
   0 ASK-OPEN
   [: HALTED-ASKING ;] ASK-TASK TASK:ACTIVATE
   1 STEP-AT? {: began:bool :}
   ASK-TASK TASK:HALT
   ASK-TASK TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF drop true ENDOF
   ;MATCH {: halted:bool :}
   ASK-RUN @ [: LAST-REQUEST$ STR:LEN ;] IN-RUN {: noted:n :}
   lis 0 ARRIVED? {: made:bool :}
   lis ASK-CLOSE
   s" a TASK:HALT pending as a request begins ends its task" T-LABEL
   began TTRUE  halted TTRUE
   s" a request a TASK:HALT ends as it begins is not noted" T-LABEL
   noted 0 T=
   s" a request a TASK:HALT ends as it begins makes no connection" T-LABEL
   made TFALSE ;


\ ---- a stop lifted while HALT waits for the lock -----------------------------

\ Whether the latch reads the flag within the milliseconds.
: LATCH-WITHIN? ( bool n -- bool ) {: want:bool ms:n :}
   TIME:MONO-NS ms NS-PER-MS * + {: until:n :}
   begin HALTED? bool>n want bool>n <> while
      TIME:MONO-NS until > if false exit then
      1 >MS TASK:WAIT-MS drop
   repeat true ;

\ The lock HALT walks under, held from step 1 until the request is in flight
\ (step 3), or until a RESUME asked at step 2 has waited QUIET-MS for it.
: HOLDING ( -- )
   1 STEP atomic!
   2 STEP-AT? drop
   false QUIET-MS LATCH-WITHIN? if 3 STEP-AT? drop then ;

\ The tasks' bodies, their codes returned.
: HOLDER ( -- )    [: [: HOLDING ;] LOCKED ;] catch TASK:RETURN ;
: HALTER ( -- )    [: HALT ;] catch TASK:RETURN ;

\ A stop asked while another task holds the lock HALT walks under, RESUME
\ asked, then a request begun: the walk gives up no transfer asked after
\ RESUME returned, and the next stop ends it.
: RESUME-WALK-CASE ( -- )
   0 STEP !  LISTENER {: lis:TCP4:listener :}
   0 ASK-OPEN
   [: HOLDER ;] TASK-B TASK:ACTIVATE
   1 STEP-AT? {: held:bool :}
   [: HALTER ;] TASK-A TASK:ACTIVATE
   true STEP-MS LATCH-WITHIN? {: latched:bool :}
   2 STEP atomic!
   RESUME
   [: ASKING ;] ASK-TASK TASK:ACTIVATE
   lis ARRIVE-MS ARRIVED? {: arrived:bool :}
   3 STEP atomic!
   TASK-B JOINED {: holder:n :}
   TASK-A JOINED {: halted:n :}
   QUIET-MS >MS TASK:WAIT-MS drop
   HALT-JOINED {: code:n :}
   lis ASK-CLOSE
   s" a stop waits for the lock with its latch set" T-LABEL
   held TTRUE  latched TTRUE  holder 0 T=  halted 0 T=
   s" a request asked after RESUME connects" T-LABEL
   arrived TTRUE
   s" a transfer asked after RESUME outlives the stop RESUME lifted" T-LABEL
   code E-STOPPED T= ;

\ REQUEST's lines are spec/ScrapeHaltTable.tla whole, so the model that reads
\ that file steps the code's lines.
: TABLE ( -- )
   s" REQUEST is the table spec/ScrapeHaltTable.tla holds" T-LABEL
   s" src/lib/scrape/run.f" s" REQUEST" s" ScrapeHalt"
   TEST-FSM:TABLE-IS-MODEL ;

public

: RUN ( -- )
   T-RESET
   TABLE
   CURL:LOOP-START
   SERVE
   s" /dir/a" URL A-URL !
   ONE-RUN
   A-URL @ VEC:DELETE
   TWO-RUNS
   STOP-ATTEMPT-CASE
   STOP-PAUSE-CASE
   LATE-PAUSE-CASE
   LATE-PACE-CASE
   STOP-PACE-CASE
   HALT-FIRST-CASE
   TASK-HALT-CASE
   RESUME-WALK-CASE
   HTTP:STOP
   CURL:LOOP-STOP
   T-REPORT
   s" scrape-run-test: ok" type cr ;

;package
;using

SCRAPE-RUN-TEST:RUN
