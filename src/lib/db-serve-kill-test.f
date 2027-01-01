\ db-serve-kill-test.f - DB:SERVE and DB:ATTACH in separate processes, each
\ killed or failed at one point of a served session, the point reached by
\ strace's fault and signal injection, by a line a child writes or by the
\ test's own commit, never by a sleep; each outcome is read by attaching
\ afresh. Every case runs on a fresh store alpha, seeded through a local
\ database, whose collector checks it, so the server's fsyncs are the
\ commit's alone: the pages file, the root's temporary file, the store's
\ directory; and a fresh server.
\ 1. A client killed holding the turn (its line `holding`): the session
\    ends at its end of stream, and a new attach commits at once.
\ 2. A client killed by strace at the send of its COMMIT, after its PAGES
\    (the send's number on its thread found by a traced run first): the
\    root file is unchanged, the last commit reads, and the next commits.
\ 3. A client killed while the server is stopped by strace after the
\    commit's pages sync, so after its COMMIT and before COMMITTED: the
\    session ends once the server goes on, and the keys read old or new.
\ 4. A client pinning the first pair while it churns (its line `churned`)
\    until the server's collector has published another pair: the server
\    holds the retired pages file's descriptor, and once the client is
\    killed, neither a descriptor nor a map of it, nor its name.
\ 5. The server killed by strace at each step of a served commit, before
\    the pages sync, the root's sync, its rename and the directory's sync,
\    and stopped after the directory's sync, then killed: the client's
\    commit is E-SESSION, and restarted the server reads the old keys
\    before the rename and the new after it.
\ 6. EIO on the server's pages sync: its native-store line, exit 74, the
\    client's E-SESSION, and the old keys after a restart.
\ 11. A client task halted while the server is stopped ends, the server
\    still stopped, its end awaited with no deadline and checked by what
\    ended it, the halt's unwind or the session's loss: halted while its
\    COMMIT waits (the server stopped after its pages sync), the session
\    is lost, its warn line naming the halt, and once the server goes on
\    the keys read old or new, whole; halted while its FETCH waits (the
\    server stopped at the FETCHED's send, which fails EINTR and is sent
\    again), the halt's unwind ends it, and the session serves on and ends
\    at the client's end of stream having fetched once; halted while its
\    PIN waits (stopped at the PINNED's send), the halt's unwind ends it,
\    the server reads UNPIN once it goes on, before the session's end, and
\    the session serves on; a task halted while its FETCH waits that runs
\    DETACH in its cleanup is ended by the halt's unwind and detached,
\    DETACH awaiting no server's end; halted, its
\    halts deferred, while a commit's pages fill the socket (the server
\    stopped at its first write of the pages file), whenever the halt
\    lands, the session is lost, its warn line naming the cut
\    frame, and the store keeps its last commit; a task halted in its
\    snapshot, whose close's UNPIN then waits for the send gate behind the
\    main thread's commit stuck in the full socket (the server stopped,
\    every thread, by that commit once it holds the turn, before its
\    first PAGES), ends: the commit's slice cut, the session lost, its warn
\    line naming the halted task's wait, and the store keeps its last
\    commit; so does a task halted once its snapshot's close already
\    waits for that send gate (a thread blocked in futex(2) on a word of
\    the gate's record) while the test's standard error is a full pipe it
\    reads only once the task has ended: the commit's warn line waits for
\    that pipe outside the send gate, and comes once.
\ 12. A local writer whose changed pages outgrow their heap block, so move
\    into the spill: one whose spill's first reservation strace fails with
\    ENOSPC (the block kept, TX-ABORT's DISCARD freeing it), one whose
\    later growth it fails so (the older mapping kept, DISCARD unmapping
\    it), and one whose commit's check of the spill's write-back it fails
\    with EIO: the transaction throws
\    E-STORE-FILE, the writer lives on to read and exits 0, and the store
\    reads its last commit. A full disk is a throw, never a fault in a store
\    into the mapping; a failed write-back of a private page fences the
\    commit once it has read the spill, before it publishes. A writer whose
\    changed pages fit their heap block, with the spill's first reservation
\    failed the same way, makes no spill: nothing is injected and it commits.
\ db-serve-test.f holds, in one process, a halt in a TURN's wait, a second
\ attach, a mismatch of numbers and the protocol violations.
\ This file is its own children. `-- server DIR SOCKET` serves DIR's stores
\ on the unix socket SOCKET, in TEST-SOCKET:DIR, one
\ session at a time, after writing `ready PID`; `-- client SOCKET CACHE
\ hold|commit|pin` attaches alpha, its route stating its own uid, and
\ acts; `-- spill PAGES ROOT KEYS` is case 12's local writer. Each child
\ ends when its standard input does, and the test kills every process group
\ it started however it ends. Linux only (strace, /proc): with no strace on
\ PATH the run says so and fails.
\ Run: bin/hb --load src/lib/db-serve-kill-test.f
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/socket.f
require src/lib/test/stderr.f
require src/lib/test/wait.f
require src/lib/adt/result.f
require src/lib/db.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/span.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-env.f
require src/lib/signal.f
require src/os/script-argv.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f

package DB-SERVE-KILL-TEST

EXPORT DB:DATABASE-SERVED
EXPORT DB:REMOTE-SEND-GATE

\ The keys a commit writes, over more than one PAGES frame; a seeded key
\ holds itself, a committed one itself plus NEW-OFFSET.
400 constant KEYS
1000 constant NEW-OFFSET
\ The keys case 12's writer changes: in order, 29 to a leaf, some 14,000
\ pages, past the 4,096 a heap block holds and the spill's first 8,192.
400000 constant SPILL-KEYS
\ A store within one FETCH block (the client's FETCH-PAGES).
40 constant FEW-KEYS
5000 constant LATER-KEY
\ The pinning client's commits: enough pages past the collector's first
\ check (1,024) that its estimate finds a copy worth making.
10000 constant CHURN-FIRST
300 constant CHURN-KEYS
120 constant CHURNS
1048576 constant FILE-CAP

create DIR PATH-CAP allot
variable DIR-U
create STORES PATH-CAP allot
variable STORES-U
create ALPHA PATH-CAP allot
variable ALPHA-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create CACHE PATH-CAP allot
variable CACHE-U
create TRACE PATH-CAP allot
variable TRACE-U
create LOG-AT PATH-CAP allot
variable LOG-U
create STRACE-AT PATH-CAP allot
variable STRACE-U
create SOCK-AT PATH-CAP allot
variable SOCK-U
create SPEC 128 allot
variable SPEC-U
create PROC-AT PATH-CAP allot
variable PROC-U
create ENTRY-AT PATH-CAP allot
create LINK PATH-CAP allot
create FILE FILE-CAP allot
create SAVED 64 allot
create ROOT-FILE 64 allot
TYPED-VARIABLE LINE ^VEC:vector<u8>  \ NEXT-LINE's line
TYPED-VARIABLE PASSED ^VEC:vector<u8>  \ the lines AWAIT-LINE passed over
create REQUEST-HEAD 4096 allot
create ONE 1 allot
create RAW DB:HANDLE-BYTES allot
TYPED-VARIABLE LOCAL DB:database
TYPED-VARIABLE SERVED DB:database
TYPED-VARIABLE ROUTE DB:route
variable LISTENER
variable FOUND
variable PASSES        \ the passes COUNTED counts
variable SERVER-GROUP  \ the server's group leader, strace or the engine
variable SERVER-PID    \ the serving engine, from its ready line
variable SERVER-LIFE   \ the write end of the server's standard input
variable CLIENT-GROUP
variable CLIENT-LIFE
1048576 TASK:TASK CLIENT-TASK
1048576 TASK:TASK LIFE-TASK
1048576 TASK:TASK HALTER-TASK

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: STORES$ ( -- str ) STORES STORES-U @ >str ;
: ALPHA$ ( -- str ) ALPHA ALPHA-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: CACHE$ ( -- str ) CACHE CACHE-U @ >str ;
: TRACE$ ( -- str ) TRACE TRACE-U @ >str ;
: LOG$ ( -- str ) LOG-AT LOG-U @ >str ;
: STRACE$ ( -- str ) STRACE-AT STRACE-U @ >str ;
: SOCK$ ( -- str ) SOCK-AT SOCK-U @ >str ;
: SPEC$ ( -- str ) SPEC SPEC-U @ >str ;
: TOKEN$ ( -- str ) s" kill-test-token" ;
: SELF$ ( -- str ) s" src/lib/db-serve-kill-test.f" ;
: APPEND ( str ^u8 ^n -- ) {: s:str buf:^u8 u:^n :}
   s STR:DATA buf u @ + s STR:LEN BYTE-COPY s STR:LEN u +! ;
: SPEC+ ( str -- ) SPEC SPEC-U APPEND ;
\ A case's check failed past going on: its text named, then the case
\ thrown out to RUN, which cleans up.
: FAILED ( str -- ) T-FAIL-AS E-PROC-OUTPUT throw ;
: HAS ( str str -- ) {: line:str text:str :}
   line text STR:COUNT-SUB 0<> dup 0= if
      s" lacks " type text type s" : " type line type cr
   then TTRUE ;

\ ---- the children: the server and the clients ----
: OK? ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" a socket call failed" EXIT-STATUS:FAILURE die ENDOF
   ;MATCH ;
\ The listener at path, the socket a killed server left there removed
\ first: closing a listener leaves its file.
: LISTEN ( str -- ) {: path:str :}
   path FS:EXISTS? if path FS:REMOVE-FILE then
   path UNIX:BIND MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N LISTENER ! ENDOF
      failed OF drop s" bind failed" EXIT-STATUS:FAILURE die ENDOF
   ;MATCH
   LISTENER @ TCP4:>LISTENER 4 TCP4:LISTEN OK? ;
: ACCEPTED ( -- TCP4:connection )
   LISTENER @ TCP4:>LISTENER TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF drop drop ENDOF
      failed OF drop s" accept failed" EXIT-STATUS:FAILURE die ENDOF
   ;MATCH ;
\ The upgrade's request head read a byte at a time through its blank line,
\ as Zen's HTTP server reads it before it hands the connection over.
: READ-REQUEST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 begin
      dup REQUEST-HEAD + {: at:^u8 :}
      conn at 1 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
      MATCH TCP4:read-result
         data OF drop ENDOF
         closed OF drop s" the upgrade's request ended early" EXIT-STATUS:FAILURE die ENDOF
         failed OF drop s" the upgrade's request could not be read" EXIT-STATUS:FAILURE die ENDOF
      ;MATCH
      1+ dup 4 >= if REQUEST-HEAD over + 4 - 4 >str S\" \r\n\r\n" STR:= else false then
   until drop ;
\ Standard input read until its end, which is the test's: then the
\ process ends.
: LINGER ( -- )
   begin 0 ONE 1 SPAN:MAKE OS-FILE:READ 0 > while repeat
   s" db-serve-kill-test: the test's end of input" EXIT-STATUS:FAILURE die ;
: SAY ( str -- ) FD:STDOUT swap FD:WRITE-FULL ;
: SERVE-NEXT ( -- )
   ACCEPTED {: conn:TCP4:connection :}
   conn READ-REQUEST conn s" " 1 SCRIPT-ARGV$ [: false ;] DB:SERVE ;
\ The server: ready PID written, then one session at a time.
: SERVER-MAIN ( -- )
   ['] LINGER LIFE-TASK TASK:ACTIVATE
   2 SCRIPT-ARGV$ LISTEN s" ready " SAY
   getpid FMT:INT$ SAY S\" \n" SAY
   begin SERVE-NEXT again ;

\ Each key below count written with itself plus offset, in one commit.
: VALUES ( n n -- ) {: count:n offset:n :}
   SERVED [: [: count 0 ?do i i offset + DB:PUT loop ;] DB:UPDATE ;]
   DB:WITH-SESSION ;
: CHURN-ONE ( n -- ) {: v:n :}
   SERVED [: [: CHURN-KEYS 0 ?do CHURN-FIRST i + v DB:PUT loop ;] DB:UPDATE ;]
   DB:WITH-SESSION ;
: CHURN ( -- ) CHURNS 0 ?do i CHURN-ONE loop ;
: HOLD ( -- )
   SERVED [: [: S\" holding\n" SAY LINGER ;] DB:WRITE ;] DB:WITH-SESSION ;
: COMMIT ( -- )
   KEYS NEW-OFFSET VALUES S\" committed\n" SAY SERVED DB:DETACH ;
\ A snapshot of the first pair held while the client churns.
: PIN ( -- )
   SERVED [: [: 0 DB:GET 2drop CHURN S\" churned\n" SAY LINGER ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION ;
\ The route to the socket at path, served by this process's uid.
: ROUTE! ( str -- ) {: path:str :}
   path ROUTE DB-ROUTE:SOCKET !  PROCESS:EUID ROUTE DB-ROUTE:UID !
   s" /client-store" ROUTE DB-ROUTE:PATH ! ;
: CLIENT-MAIN ( -- )
   1 SCRIPT-ARGV$ ROUTE!
   ROUTE s" alpha" 2 SCRIPT-ARGV$ TOKEN$ SERVED DB:ATTACH 0= if
      s" db-serve-kill-test client: the attach answered false" EXIT-STATUS:FAILURE die
   then
   3 SCRIPT-ARGV$ {: what:str :}
   what s" hold" STR:= if HOLD exit then
   what s" commit" STR:= if COMMIT exit then
   what s" pin" STR:= if PIN exit then
   s" db-serve-kill-test client: hold, commit or pin" EXIT-STATUS:USAGE die ;

\ Case 12's writer: key i at i + NEW-OFFSET for each i below its KEYS
\ argument, in one transaction it says committed or whose throw it names;
\ then it reads alpha and says alive.
: SPILL-MAIN ( -- )
   1 SCRIPT-ARGV$ 2 SCRIPT-ARGV$ LOCAL DB:CONFIGURE
   3 SCRIPT-ARGV$ STR:PARSE-POS MATCH option
      none OF s" db-serve-kill-test spill: KEYS is not a count"
         EXIT-STATUS:USAGE die ENDOF
      some OF ENDOF
   ;MATCH {: count:n :}
   [: LOCAL [: [: count 0 ?do i i NEW-OFFSET + DB:PUT loop ;] DB:UPDATE ;]
      DB:WITH-SESSION ;] catch {: code:n :}
   code 0= if S\" committed\n" SAY
   else code DB:E-STORE-FILE = if S\" rejected E-STORE-FILE\n" SAY
   else S\" rejected otherwise\n" SAY then then
   LOCAL [: [: 0 DB:GET 2drop ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   S\" alive\n" SAY ;

\ ---- the test's lines from its children ----
\ A reader of a child's pipe. From R-OPEN its drain task reads the pipe to
\ its end into held, so no child blocks on a pipe the test holds; NEXT-LINE
\ takes the lines past taken. READ-LOCK orders held, taken, state, waiting
\ and waiter between the drain and the test.
ENUM drain DERIVE eq draining ended broken ;ENUM
4096 constant CHUNK-BYTES
STRUCTURE reader DERIVE addr
   FIELD fd n
   FIELD held ^VEC:vector<u8>
   FIELD taken n
   FIELD state drain
   FIELD waiting bool  \ the waiter parks until the drain's next change
   FIELD waiter ^n
   FIELD worker ^n     \ the drain task, NULL-PTR while none runs
   BUFFER chunk CHUNK-BYTES
;STRUCTURE
TYPED-VARIABLE SERVER-OUT reader
TYPED-VARIABLE SERVER-ERR reader
TYPED-VARIABLE CLIENT-OUT reader
TASK:FACILITY READ-LOCK
READ-LOCK TASK:FACILITY-INIT
: LOCKED ( R [ R -- S ] -- S )
   READ-LOCK TASK:GET [: READ-LOCK TASK:RELEASE ;] finally ;
\ Under READ-LOCK: the waiter woken if it parks for this change.
: ROUSE ( ^reader -- ) {: r:^reader :}
   r READER-WAITING @ 0= if exit then
   false r READER-WAITING !  r READER-WAITER @ TASK:WAKE ;
\ The first n bytes of chunk held.
: KEEP ( n ^reader -- ) {: k:n r:^reader :}
   [: r READER-CHUNK k SPAN:TAKE SPAN:$ r READER-HELD @ VEC:APPEND
      r ROUSE ;] LOCKED ;
\ The drain's end, unless an end is set already.
: SETTLE ( drain ^reader -- ) {: d:drain r:^reader :}
   [: r READER-STATE @ DRAIN-DRAINING DRAIN-EQ if
         d r READER-STATE !
      then r ROUSE ;] LOCKED ;
: PUMP ( ^reader -- ) {: r:^reader :}
   begin r READER-FD @ r READER-CHUNK OS-FILE:READ dup 0 > while
      r KEEP
   repeat
   0= if DRAIN-ENDED else DRAIN-BROKEN then r SETTLE ;
\ The drain task's body; a throw ends the drain broken.
: DRAIN ( ^reader -- ) {: r:^reader :}
   [: r PUMP ;] [: DRAIN-BROKEN r SETTLE ;] finally 0 TASK:RETURN ;
: R-OPEN ( fd ^reader -- ) {: f:fd r:^reader :}
   f FD>N r READER-FD !  0 r READER-TAKEN !
   HEAP:ALLOCATOR VEC:NEW-BYTES r READER-HELD !
   DRAIN-DRAINING r READER-STATE !  false r READER-WAITING !
   1048576 TASK:NEW {: task:^n :}
   r ['] DRAIN task TASK:ACTIVATE-WITH  task r READER-WORKER ! ;
\ Once every process holding the pipe's write end has ended: the drain
\ joined at the pipe's end, the pipe closed, held freed, and a throw that
\ ended the drain thrown on.
: R-CLOSE ( ^reader -- ) {: r:^reader :}
   r READER-WORKER @ {: task:^n :}
   task NULL-PTR = if exit then
   NULL-PTR r READER-WORKER !
   task TASK:JOIN MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH
   {: code:n :}
   task TASK:FREE  r READER-FD @ OS-FILE:CLOSE
   r READER-HELD @ VEC:DELETE
   code 0<> if code throw then ;
\ Held's bytes past taken.
: UNTAKEN ( ^reader -- str ) {: r:^reader :}
   r READER-HELD @ VEC:BYTES {: all:str :}
   r READER-TAKEN @ {: t:n :}
   all t all STR:LEN t - STR:SLICE ;
\ n more bytes taken; held emptied once all of it is.
: TAKEN+ ( n ^reader -- ) {: k:n r:^reader :}
   k r READER-TAKEN +!
   r READER-TAKEN @ r READER-HELD @ VEC:COUNT < if exit then
   0 r READER-TAKEN !  r READER-HELD @ 0 VEC:RESIZE-N ;
\ Under READ-LOCK: true with the first line past taken moved into LINE,
\ else false with the drain's state, the waiter set to park while it drains.
: TAKE ( ^reader -- drain bool ) {: r:^reader :}
   r UNTAKEN 10 STR:CUT {: line:str rest:str found:bool :}
   r READER-STATE @
   found 0= if
      dup DRAIN-DRAINING DRAIN-EQ r READER-WAITING !
      TASK:SELF r READER-WAITER !  false exit
   then
   false r READER-WAITING !
   LINE @ 0 VEC:RESIZE-N  line LINE @ VEC:APPEND
   line STR:LEN 1+ r TAKEN+  true ;
\ The next line without its newline, in LINE; false at the pipe's end.
: NEXT-LINE ( ^reader -- str bool ) {: r:^reader :}
   begin [: r TAKE ;] LOCKED 0= while
      MATCH drain
         draining OF TASK:WAIT ENDOF
         ended OF s" " false exit ENDOF
         broken OF s" a read of a child's pipe failed" FAILED ENDOF
      ;MATCH
   repeat drop LINE @ VEC:BYTES true ;
\ Lines read until one holds text, which is answered; the pipe's end
\ first fails the case, naming what was awaited after the lines read for it.
\ A hang here is this case's WAIT.
: AWAIT-LINE ( ^reader str str -- str ) {: r:^reader text:str what:str :}
   PASSED @ 0 VEC:RESIZE-N
   begin r NEXT-LINE while
      dup text STR:COUNT-SUB 0<> if exit then
      PASSED @ VEC:APPEND  s\" \n" PASSED @ VEC:APPEND
   repeat drop
   s" read: " type PASSED @ VEC:BYTES type  r UNTAKEN type cr
   what FAILED ;

\ ---- the test's processes ----
: STRACE? ( -- bool )
   s" strace" STRACE-AT FIND-EXECUTABLE MATCH option
      none OF false ENDOF
      some OF STRACE-U ! true ENDOF
   ;MATCH ;
: ENGINE-ARGS ( PROCESS:request -- PROCESS:request )
   s" --load" PROCESS:ARG SELF$ PROCESS:ARG s" --" PROCESS:ARG ;
: DIRECT ( -- PROCESS:request ) PROCESS:OWN-PATH PROCESS:NEW ENGINE-ARGS ;
\ strace following every thread, its paths shown, with the -e options
\ given (an empty one left out), writing to path, running this engine.
: STRACE ( str str str -- PROCESS:request ) {: traced:str inject:str out:str :}
   STRACE$ PROCESS:NEW s" -f" PROCESS:ARG s" -qq" PROCESS:ARG s" -yy" PROCESS:ARG
   s" -e" PROCESS:ARG traced PROCESS:ARG
   inject STR:LEN 0<> if s" -e" PROCESS:ARG inject PROCESS:ARG then
   s" -o" PROCESS:ARG out PROCESS:ARG
   PROCESS:OWN-PATH PROCESS:ARG ENGINE-ARGS ;
\ A server under strace, the trace in its standard error.
: TRACED-SERVER ( str str -- PROCESS:request ) s" /dev/fd/2" STRACE ;
\ A server whose calls on alpha's pages file the -e options given trace
\ and inject into, the trace in its standard error.
: PAGES-TRACED ( str str -- PROCESS:request ) {: traced:str inject:str :}
   STRACE$ PROCESS:NEW s" -f" PROCESS:ARG s" -qq" PROCESS:ARG s" -yy" PROCESS:ARG
   s" -e" PROCESS:ARG traced PROCESS:ARG s" -P" PROCESS:ARG PAGES$ PROCESS:ARG
   s" -e" PROCESS:ARG inject PROCESS:ARG
   s" -o" PROCESS:ARG s" /dev/fd/2" PROCESS:ARG
   PROCESS:OWN-PATH PROCESS:ARG ENGINE-ARGS ;
\ A server stopped after the first sync of alpha's pages file.
: PAGES-STOP ( -- PROCESS:request )
   s" trace=fsync" s" inject=fsync:signal=SIGSTOP:when=1" PAGES-TRACED ;
\ A server stopped at its first write of alpha's pages file, a commit's
\ first PAGES.
: WRITE-STOP ( -- PROCESS:request )
   s" trace=pwrite64" s" inject=pwrite64:signal=SIGSTOP:when=1" PAGES-TRACED ;
: CLOSE-FD ( fd -- ) FD>N OS-FILE:CLOSE ;
: NUMBER ( str -- n )
   STR:PARSE-POS MATCH option
      none OF s" a child's line lacks a number" FAILED ENDOF
      some OF ENDOF
   ;MATCH ;
\ The ready line's pid kept.
: READY ( str -- ) {: line:str :}
   line 6 line STR:LEN 6 - STR:SLICE NUMBER SERVER-PID ! ;
\ The request started on three pipes: its group leader kept in group, its
\ standard input's write end in life, its standard output read as out, its
\ standard error, which strace writes, as SERVER-ERR.
: SPAWNED ( PROCESS:request ^n ^n ^reader -- ) {: group:^n life:^n out:^reader :}
   FD:PIPE {: life-r:fd life-w:fd :}
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:PIPE {: err-r:fd err-w:fd :}
   FD:STDIN life-r PROCESS:FD FD:STDOUT out-w PROCESS:FD FD:STDERR err-w PROCESS:FD
   PROCESS:SPAWN PID>N group !
   life-r CLOSE-FD out-w CLOSE-FD err-w CLOSE-FD
   life-w FD>N life !
   out-r out R-OPEN err-r SERVER-ERR R-OPEN ;
\ The server the request runs, serving STORES, started and ready.
: SERVER ( PROCESS:request -- )
   s" server" PROCESS:ARG STORES$ PROCESS:ARG SOCK$ PROCESS:ARG
   SERVER-GROUP SERVER-LIFE SERVER-OUT SPAWNED
   SERVER-OUT s" ready " s" the server's ready line" AWAIT-LINE READY ;
\ The client the request runs, acting what, started; its standard error
\ is the test's.
: CLIENT ( PROCESS:request str -- ) {: what:str :}
   s" client" PROCESS:ARG SOCK$ PROCESS:ARG CACHE$ PROCESS:ARG what PROCESS:ARG
   FD:PIPE {: life-r:fd life-w:fd :}
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:STDIN life-r PROCESS:FD FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N CLIENT-GROUP !
   life-r CLOSE-FD out-w CLOSE-FD
   life-w FD>N CLIENT-LIFE !
   out-r CLIENT-OUT R-OPEN ;
\ The local writer the request runs on alpha, changing count keys, started:
\ its standard output read as CLIENT-OUT, its standard error as SERVER-ERR.
: SPILLER ( PROCESS:request n -- ) {: count:n :}
   s" spill" PROCESS:ARG PAGES$ PROCESS:ARG ROOT$ PROCESS:ARG
   count FMT:INT$ PROCESS:ARG
   CLIENT-GROUP CLIENT-LIFE CLIENT-OUT SPAWNED ;
: LIFE-CLOSE ( ^n -- ) {: v:^n :} v @ 0 > if v @ OS-FILE:CLOSE then 0 v ! ;
\ The server's group leader reaped, its pipes closed: its exit status,
\ 128 plus the signal for one killed (strace ends with its tracee's).
: SERVER-REAPED ( -- n )
   SERVER-GROUP @ >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N
   0 SERVER-GROUP ! SERVER-LIFE LIFE-CLOSE
   SERVER-OUT R-CLOSE SERVER-ERR R-CLOSE ;
: SERVER-KILLED ( -- n ) SERVER-GROUP @ negate PROCESS:SIGKILL kill drop SERVER-REAPED ;
: CLIENT-REAPED ( -- n )
   CLIENT-GROUP @ >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N
   0 CLIENT-GROUP ! CLIENT-LIFE LIFE-CLOSE CLIENT-OUT R-CLOSE ;
: CLIENT-KILLED ( -- n ) CLIENT-GROUP @ negate PROCESS:SIGKILL kill drop CLIENT-REAPED ;
128 PROCESS:SIGKILL + constant BY-KILL
\ Every process group the test started and has not reaped, killed.
: KILL-ALL ( -- )
   CLIENT-GROUP @ 0<> if CLIENT-KILLED drop then
   SERVER-GROUP @ 0<> if SERVER-KILLED drop then ;
: CONTINUE ( -- ) SERVER-PID @ SIGNAL:SIGCONT kill drop ;

\ ---- the store and the test's own client ----
: SETUP ( -- )
   s" hb-db-serve-kill" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" stores" STORES FS:JOIN-PATH STORES-U !  STORES$ FS:MAKE-DIR
   STORES$ s" alpha" ALPHA FS:JOIN-PATH ALPHA-U !
   ALPHA$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   ALPHA$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   DIR$ s" cache" CACHE FS:JOIN-PATH CACHE-U !  CACHE$ FS:MAKE-DIR
   DIR$ s" trace" TRACE FS:JOIN-PATH TRACE-U !
   DIR$ s" client.log" LOG-AT FS:JOIN-PATH LOG-U !
   TEST-SOCKET:DIR s" s" SOCK-AT FS:JOIN-PATH SOCK-U !  SOCK$ ROUTE!
   HEAP:ALLOCATOR VEC:NEW-BYTES LINE !
   HEAP:ALLOCATOR VEC:NEW-BYTES PASSED ! ;
\ Counts the collector's passes; only the first is due.
: COUNTED ( ^DB:database -- bool ) drop PASSES atomic@ 1+ dup PASSES atomic! 1 = ;
\ LOCAL's collector stopped at its second pass, so after the first's walk,
\ which leaves a check record: a server's start then walks nothing.
: CHECKED ( -- )
   0 PASSES !  LOCAL ['] COUNTED DB:START-GC-WITH
   [: [: PASSES atomic@ 2 >= ;] TEST-WAIT:POLL ;] [: LOCAL DB:STOP-GC ;] finally ;
\ alpha made anew, its keys below count each holding itself, and checked.
: FRESH ( n -- ) {: count:n :}
   ALPHA$ FS:EXISTS? if ALPHA$ FS:REMOVE-TREE then ALPHA$ FS:MAKE-DIR
   RAW [: PAGES$ ROOT$ DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
   PAGES$ ROOT$ LOCAL DB:CONFIGURE
   LOCAL [: [: count 0 ?do i i DB:PUT loop ;] DB:UPDATE ;] DB:WITH-SESSION
   CHECKED ;
: ATTACHED ( -- ) ROUTE s" alpha" CACHE$ TOKEN$ SERVED DB:ATTACH TTRUE ;
\ How many keys below count hold themselves plus offset.
: HOLDING ( n n -- n ) {: count:n offset:n :}
   0 count 0 ?do i DB:GET if i offset + = if 1+ then else drop then loop ;
\ The keys below count read in one verified snapshot of db: 0 when all are
\ as seeded, 1 when all are as committed, -1 for anything else.
: STATE-OF ( n ^DB:database -- n ) {: count:n db:^DB:database :}
   db [: [: DB:VERIFY count 0 HOLDING count NEW-OFFSET HOLDING ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION {: old:n new:n :}
   old count = if 0 exit then new count = if 1 exit then -1 ;
: STATE ( n -- n ) SERVED STATE-OF ;
: LATER@ ( -- n bool ) SERVED [: [: LATER-KEY DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
: SESSION-END ( -- str )
   SERVER-ERR s" session end, store alpha" s" the server's session end line" AWAIT-LINE ;
: DETACHED ( -- str ) SERVED DB:DETACH SESSION-END ;
: END-CLEAN ( str -- ) {: line:str :}
   line s" ended by the client's end of stream" HAS ;
\ The test's own commit and read, each on CLIENT-TASK.
: COMMITTER ( -- ) KEYS NEW-OFFSET VALUES 0 TASK:RETURN ;
: READER ( -- ) SERVED [: [: 0 DB:GET 2drop ;] DB:SNAPSHOT ;] DB:WITH-SESSION 0 TASK:RETURN ;
: JOINED ( -- n )
   CLIENT-TASK TASK:JOIN MATCH result
      ok OF drop 0 ENDOF
      err OF ENDOF
   ;MATCH ;
\ A plain server started; alpha's keys below count read as want; the
\ session's end; the server killed.
: READS ( n n -- ) {: count:n want:n :}
   DIRECT SERVER ATTACHED count STATE want T= DETACHED END-CLEAN
   SERVER-KILLED BY-KILL T= ;

\ ---- the cases ----
: HOLD-CASE ( -- )
   s" a client killed holding the turn: a new attach commits at once" T-LABEL
   KEYS FRESH DIRECT SERVER
   DIRECT s" hold" CLIENT
   CLIENT-OUT s" holding" s" the client's holding line" AWAIT-LINE drop
   CLIENT-KILLED BY-KILL T=
   SESSION-END {: line:str :} line s" commits 0," HAS line END-CLEAN
   ATTACHED KEYS NEW-OFFSET VALUES KEYS STATE 1 T=
   DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;

\ The trace file's lines, each handed to q.
: TRACE-LINES ( [ str -- ] -- ) {: q :}
   TRACE$ FILE FILE-CAP FS:READ-ALL {: len:n :}
   FILE len >str 10 q STR:EACH-SPLIT ;
: COMMIT-BYTES ( -- str ) S\" \"\\f8\\0\\0\\0" ;
: PAGES-BYTES ( -- str ) S\" \"\\v" ;
variable LINE-NO
variable COMMIT-NO
variable COMMITS-SENT
variable SENDS
variable PAGES-SENT
create PID-AT 32 allot
variable PID-U
: PID-OF ( str -- str ) 32 STR:CUT drop drop ;
: SEND? ( str -- bool ) s" sendto(" STR:COUNT-SUB 0<> ;
: COMMIT-LINE? ( str -- bool ) {: l:str :} l SEND? l COMMIT-BYTES STR:COUNT-SUB 0<> and ;
: FIND-COMMIT ( str -- ) {: l:str :}
   1 LINE-NO +!
   l COMMIT-LINE? if
      1 COMMITS-SENT +! LINE-NO @ COMMIT-NO !
      l PID-OF {: p:str :} p STR:DATA PID-AT p STR:LEN BYTE-COPY p STR:LEN PID-U !
   then ;
\ A send of the COMMIT's thread up to the COMMIT counted, and a PAGES.
: COUNT-SEND ( str -- ) {: l:str :}
   1 LINE-NO +!
   LINE-NO @ COMMIT-NO @ <= l PID-OF PID-AT PID-U @ >str STR:= and l SEND? and if
      1 SENDS +! l PAGES-BYTES STR:COUNT-SUB 0<> if 1 PAGES-SENT +! then
   then ;
\ The calibrating trace's COMMIT: one, after PAGES on its thread, answered
\ as its send's number there, as strace's when= counts.
: COMMIT-SEND ( -- n )
   0 LINE-NO ! 0 COMMIT-NO ! 0 COMMITS-SENT ! [: FIND-COMMIT ;] TRACE-LINES
   COMMITS-SENT @ 1 T=
   0 LINE-NO ! 0 SENDS ! 0 PAGES-SENT ! [: COUNT-SEND ;] TRACE-LINES
   PAGES-SENT @ 0 > TTRUE SENDS @ ;
variable KILLED-SENDS
create RESUME-AT 32 allot
variable RESUME-U     \ the thread whose killed COMMIT strace cut, else 0
\ The injected trace's COMMIT, its end the kill's `= ?`: on its line, or,
\ where strace cut it as unfinished for another thread's exit line, on the
\ line that resumes it on its thread.
: KILLED-SEND ( str -- ) {: l:str :}
   RESUME-U @ 0<> if
      l PID-OF RESUME-AT RESUME-U @ >str STR:=
      l s"  <... " STR:COUNT-SUB 0<> and if
         l s" = ?" HAS 0 RESUME-U ! 1 KILLED-SENDS +!
      then exit
   then
   l COMMIT-LINE? 0= if exit then
   l s" <unfinished ...>" STR:COUNT-SUB 0<> if
      l PID-OF {: p:str :} p STR:DATA RESUME-AT p STR:LEN BYTE-COPY p STR:LEN RESUME-U !
      exit
   then
   l s" = ?" HAS 1 KILLED-SENDS +! ;
: CLIENT-TRACE ( str -- PROCESS:request ) s" trace=sendto" swap TRACE$ STRACE ;
\ The calibrating run: the commit sent, traced, on a fresh store.
: CALIBRATE ( -- n )
   KEYS FRESH DIRECT SERVER
   s" " CLIENT-TRACE s" commit" CLIENT
   CLIENT-OUT s" committed" s" the client's committed line" AWAIT-LINE drop
   CLIENT-REAPED 0 T=
   SESSION-END END-CLEAN SERVER-KILLED BY-KILL T=
   COMMIT-SEND ;
: KILL-AT ( n -- str )
   0 SPEC-U ! s" inject=sendto:error=EIO:signal=SIGKILL:when=" SPEC+ FMT:INT$ SPEC+ SPEC$ ;
: PAGES-CASE ( -- )
   s" a client killed after PAGES, before COMMIT: the last commit reads, the next commits" T-LABEL
   CALIBRATE {: n:n :}
   KEYS FRESH ROOT$ SAVED 64 FS:READ-ALL drop DIRECT SERVER
   n KILL-AT CLIENT-TRACE s" commit" CLIENT
   CLIENT-REAPED BY-KILL T=
   0 KILLED-SENDS ! 0 RESUME-U ! [: KILLED-SEND ;] TRACE-LINES KILLED-SENDS @ 1 T=
   SESSION-END {: line:str :} line s" commits 0," HAS line END-CLEAN
   ROOT$ ROOT-FILE 64 FS:READ-ALL {: len:n :}
   ROOT-FILE len >str SAVED len >str T$=
   ATTACHED KEYS STATE 0 T= KEYS NEW-OFFSET VALUES KEYS STATE 1 T=
   DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;

\ The server's first trace line holding at, its call's end holding mark:
\ on that line, or, where strace cut it as unfinished for another thread's
\ line (a killed thread's exit, a stopped one's stop), on the line that
\ resumes it on its thread.
: INJECTED ( str str -- ) {: at:str mark:str :}
   SERVER-ERR at s" the injected call's trace line" AWAIT-LINE {: line:str :}
   line s" <unfinished ...>" STR:COUNT-SUB 0= if line mark HAS exit then
   0 SPEC-U ! line PID-OF SPEC+ s"  <... " SPEC+
   SERVER-ERR SPEC$ s" the injected call's resumed line" AWAIT-LINE mark HAS ;
\ The server stopped by PAGES-STOP after the commit's pages sync.
: STOPPED ( -- )
   SERVER-ERR s" /alpha/pages>" s" the pages sync's trace line" AWAIT-LINE drop
   SERVER-ERR s" stopped by SIGSTOP" s" the server's stop" AWAIT-LINE drop ;
: WHOLE ( n -- ) {: state:n :} state 0= state 1 = or TTRUE ;
: COMMITTED-CASE ( -- )
   s" a client killed after COMMIT, before COMMITTED: old or new, whole" T-LABEL
   KEYS FRESH PAGES-STOP SERVER
   DIRECT s" commit" CLIENT
   STOPPED CLIENT-KILLED BY-KILL T= CONTINUE
   SESSION-END drop SERVER-KILLED BY-KILL T=
   DIRECT SERVER ATTACHED KEYS STATE WHOLE
   DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;

\ This process's server's descriptors and maps of alpha's retired pages.
: PROC ( str -- str ) {: name:str :}
   0 PROC-U ! s" /proc/" PROC-AT PROC-U APPEND
   SERVER-PID @ FMT:INT$ PROC-AT PROC-U APPEND
   s" /" PROC-AT PROC-U APPEND name PROC-AT PROC-U APPEND PROC-AT PROC-U @ >str ;
: RETIRED? ( str -- bool ) s" /alpha/pages (deleted)" STR:ENDS-WITH? ;
: FD-ENTRY ( str -- ) {: name:str :}
   s" fd" PROC name ENTRY-AT FS:JOIN-PATH {: n:n :}
   0 [: drop ENTRY-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch {: code:n :}
   code 0<> if drop exit then
   LINK swap >str RETIRED? if 1 FOUND +! then ;
: RETIRED-FDS ( -- n ) 0 FOUND ! s" fd" PROC [: FD-ENTRY ;] FS-LIST:EACH FOUND @ ;
: RETIRED-MAPS ( -- n )
   s" maps" PROC FILE FILE-CAP FS:READ-ALL {: len:n :}
   FILE len >str s" /alpha/pages (deleted)" STR:COUNT-SUB ;
\ Waits for the collector's cutover, past the estimates it writes before.
: PUBLISHED ( -- )
   SERVER-ERR s" native-gc: reclaim published" s" the server's cutover line"
   AWAIT-LINE drop ;
: PIN-CASE ( -- )
   s" a client killed pinning the pair a cutover retired: its file freed" T-LABEL
   KEYS FRESH DIRECT SERVER
   DIRECT s" pin" CLIENT
   CLIENT-OUT s" churned" s" the client's churned line" AWAIT-LINE drop
   PUBLISHED
   PAGES$ FS:EXISTS? TFALSE RETIRED-FDS 0 > TTRUE
   CLIENT-KILLED BY-KILL T=
   SESSION-END END-CLEAN
   RETIRED-FDS 0 T= RETIRED-MAPS 0 T=
   ATTACHED KEYS STATE 0 T= DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;

\ The server killed by strace at the commit step inject names, its trace
\ line holding at: the test's commit is E-SESSION; restarted, the store
\ reads want.
: STEP-CASE ( str str str n -- ) {: traced:str inject:str at:str want:n :}
   KEYS FRESH traced inject TRACED-SERVER SERVER
   ATTACHED ['] COMMITTER CLIENT-TASK TASK:ACTIVATE
   JOINED DB:E-SESSION T= SERVED DB:DETACH
   at s" = ?" INJECTED
   SERVER-REAPED BY-KILL T=
   KEYS want READS ;
\ Each step's trace holds only its own call, so the first line with at is
\ the injected call's.
: STEP-CASES ( -- )
   s" the server killed before the commit's pages sync" T-LABEL
   s" trace=fsync" s" inject=fsync:error=EIO:signal=SIGKILL:when=1"
   s" /alpha/pages>" 0 STEP-CASE
   s" the server killed before the root's sync" T-LABEL
   s" trace=fsync" s" inject=fsync:error=EIO:signal=SIGKILL:when=2"
   s" /alpha/.tmp-" 0 STEP-CASE
   s" the server killed before the root's rename" T-LABEL
   s" trace=renameat" s" inject=renameat:error=EIO:signal=SIGKILL:when=1"
   S\" , \"root\"" 0 STEP-CASE
   s" the server killed before the directory's sync" T-LABEL
   s" trace=fsync" s" inject=fsync:error=EIO:signal=SIGKILL:when=3"
   s" /alpha>" 1 STEP-CASE
   s" the server killed after the directory's sync, before COMMITTED" T-LABEL
   KEYS FRESH s" trace=fsync" s" inject=fsync:signal=SIGSTOP:when=3" TRACED-SERVER SERVER
   ATTACHED ['] COMMITTER CLIENT-TASK TASK:ACTIVATE
   SERVER-ERR s" /alpha>" s" the directory sync's trace line" AWAIT-LINE drop
   SERVER-ERR s" stopped by SIGSTOP" s" the server's stop" AWAIT-LINE drop
   SERVER-KILLED BY-KILL T=
   JOINED DB:E-SESSION T= SERVED DB:DETACH
   KEYS 1 READS ;
: EIO-CASE ( -- )
   s" EIO on the server's pages sync: exit 74 and E-SESSION" T-LABEL
   KEYS FRESH s" trace=fsync" s" inject=fsync:error=EIO:when=1" TRACED-SERVER SERVER
   ATTACHED ['] COMMITTER CLIENT-TASK TASK:ACTIVATE
   SERVER-ERR s" native-store: pages sync failed (Input/output error)"
   s" the server's pages sync line" AWAIT-LINE drop
   JOINED DB:E-SESSION T= SERVED DB:DETACH
   SERVER-REAPED EXIT-STATUS:IOERR T=
   KEYS 0 READS ;

\ The local writer run under strace's -e traced and inject, the injected
\ call's trace line holding call and error: its transaction is rejected
\ with E-STORE-FILE, it lives on and exits 0, and alpha reads as seeded.
: SPILL-CASE ( str str str str -- ) {: traced:str inject:str call:str error:str :}
   KEYS FRESH traced inject s" /dev/fd/2" STRACE SPILL-KEYS SPILLER
   SERVER-ERR s" (INJECTED)" s" the injected call's trace line" AWAIT-LINE
   dup call HAS error HAS
   CLIENT-OUT s" rejected" s" the writer's rejected line" AWAIT-LINE s" rejected E-STORE-FILE" HAS
   CLIENT-OUT s" alive" s" the writer's alive line" AWAIT-LINE drop
   CLIENT-REAPED 0 T=  SERVER-ERR R-CLOSE
   KEYS LOCAL STATE-OF 0 T= ;
: SPILL-CASES ( -- )
   s" ENOSPC at a spill's reservation, KEYS keys changed: no spill, committed" T-LABEL
   KEYS FRESH s" trace=fallocate" s" inject=fallocate:error=ENOSPC:when=1" s" /dev/fd/2" STRACE
   KEYS SPILLER
   CLIENT-OUT s" committed" s" the writer's committed line" AWAIT-LINE drop
   CLIENT-OUT s" alive" s" the writer's alive line" AWAIT-LINE drop
   CLIENT-REAPED 0 T=
   begin SERVER-ERR NEXT-LINE while s" (INJECTED)" STR:COUNT-SUB 0 T= repeat drop
   SERVER-ERR R-CLOSE
   KEYS LOCAL STATE-OF 1 T=
   s" ENOSPC at the spill's reservation: E-STORE-FILE, the writer alive, the last commit kept" T-LABEL
   s" trace=fallocate" s" inject=fallocate:error=ENOSPC:when=1" s" fallocate(" s" ENOSPC" SPILL-CASE
   s" ENOSPC at the spill's growth: E-STORE-FILE, the writer alive, the last commit kept" T-LABEL
   s" trace=fallocate" s" inject=fallocate:error=ENOSPC:when=2" s" fallocate(" s" ENOSPC" SPILL-CASE
   s" EIO at the commit's check of the spill's write-back: E-STORE-FILE, the writer alive, the last commit kept" T-LABEL
   s" trace=sync_file_range" s" inject=sync_file_range:error=EIO:when=1" s" sync_file_range(" s" EIO" SPILL-CASE ;

\ CLIENT-TASK halted while the server is stopped, its end awaited with no
\ deadline, so a halt nothing serves hangs here: the task's code, which,
\ with the loss's warn line, says what ended it.
: HALTED ( -- n )
   CLIENT-TASK TASK:HALT  [: CLIENT-TASK TASK:DONE? ;] TEST-WAIT:POLL  JOINED ;
\ CLIENT-TASK halted, ended by the halt's unwind, which stores no result.
: UNWOUND ( -- ) HALTED E-TASK-NO-RESULT T= ;
\ HALTED with the test's standard error in its log, which a loss's warn
\ line goes to.
: HALTED-LOGGED ( -- )
   LOG$ STDERR:CAPTURE [: HALTED drop ;] [: STDERR:;CAPTURE ;] finally ;
\ How often text occurs in the log.
: LOGGED ( str -- n ) {: text:str :}
   LOG$ FILE FILE-CAP FS:READ-ALL {: len:n :} FILE len >str text STR:COUNT-SUB ;
\ The server stopped by the injected send whose trace line holds at.
: SEND-STOPPED ( str -- ) {: at:str :}
   at s" (INJECTED)" INJECTED
   SERVER-ERR s" stopped by SIGSTOP" s" the server's stop" AWAIT-LINE drop ;
\ The session lost by the halt; once the server goes on, its session's
\ end, then alpha detached and attached again.
: LOST-AGAIN ( -- )
   SERVED DB:LOST? TTRUE CONTINUE SESSION-END drop SERVED DB:DETACH ATTACHED ;
: HALT-COMMIT-CASE ( -- )
   s" a halt while COMMIT waits loses the session at once; old or new" T-LABEL
   KEYS FRESH PAGES-STOP SERVER
   ATTACHED ['] COMMITTER CLIENT-TASK TASK:ACTIVATE
   STOPPED HALTED-LOGGED
   s" session lost, store alpha: a halt ended a COMMIT the server had not answered"
   LOGGED 1 T=
   LOST-AGAIN KEYS STATE WHOLE DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;
: HALT-FETCH-CASE ( -- )
   s" a halt while FETCH waits ends it at once; the session serves on" T-LABEL
   FEW-KEYS FRESH
   s" trace=sendto" s" inject=sendto:error=EINTR:signal=SIGSTOP:when=4" TRACED-SERVER SERVER
   ATTACHED ['] READER CLIENT-TASK TASK:ACTIVATE
   S\" \"\\10" SEND-STOPPED
   UNWOUND SERVED DB:LOST? TFALSE CONTINUE
   DETACHED {: line:str :} line s" fetches 1," HAS line END-CLEAN
   SERVER-KILLED BY-KILL T= ;
\ The server's trace lines read up to its read of UNPIN's head (kind 6,
\ body 8 bytes); the session's end first fails the case.
: UNPIN-READ ( -- )
   begin SERVER-ERR NEXT-LINE while
      {: line:str :}
      line S\" \"\\6\\10\\0\\0\\0\"" STR:COUNT-SUB 0<> if exit then
      line s" session end, store alpha" STR:COUNT-SUB 0<> if
         s" the session ended before the server read UNPIN" FAILED
      then
   repeat drop
   s" the server's read of UNPIN" FAILED ;
: HALT-PIN-CASE ( -- )
   s" a halt while PIN waits sends UNPIN; the session serves on" T-LABEL
   KEYS FRESH
   s" trace=sendto,recvfrom" s" inject=sendto:error=EINTR:signal=SIGSTOP:when=3"
   TRACED-SERVER SERVER
   ATTACHED ['] READER CLIENT-TASK TASK:ACTIVATE
   S\" \"\\5@" SEND-STOPPED
   UNWOUND SERVED DB:LOST? TFALSE CONTINUE
   UNPIN-READ KEYS STATE 0 T=
   DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;
\ The test's read on CLIENT-TASK, DETACH in its cleanup, as a task's
\ cleanup closes its store.
: READ-DETACH ( -- )
   ['] READER [: SERVED DB:DETACH ;] finally ;
\ The halted task's end includes its DETACH, which leaves alpha detached:
\ once the server goes on and ends the session, alpha attaches again.
: HALT-DETACH-CASE ( -- )
   s" a halted task's DETACH returns at once while the server is stopped" T-LABEL
   FEW-KEYS FRESH
   s" trace=sendto" s" inject=sendto:error=EINTR:signal=SIGSTOP:when=4" TRACED-SERVER SERVER
   ATTACHED ['] READ-DETACH CLIENT-TASK TASK:ACTIVATE
   S\" \"\\10" SEND-STOPPED
   UNWOUND CONTINUE SESSION-END drop
   ATTACHED DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;
\ A commit of more pages than the connection holds while the server is
\ stopped, its UPDATE run with halts deferred: SEND-PAGES' halt points
\ pass, so a halt, whether it lands before the socket is full or after,
\ ends the commit only by PUT-OUT's cut, which a halted task's send makes
\ whether halts are deferred or not. The halt comes after the server's
\ first write of pages, TURN answered, so no wait here needs it served.
60000 constant MANY-KEYS
: MANY-COMMITTER ( -- )
   TASK:DEFER-ENTER
   [: MANY-KEYS NEW-OFFSET VALUES ;] [: TASK:DEFER-LEAVE ;] finally
   0 TASK:RETURN ;
: HALT-CUT-CASE ( -- )
   s" a halt while a commit's pages fill the socket loses the session" T-LABEL
   KEYS FRESH WRITE-STOP SERVER
   ATTACHED ['] MANY-COMMITTER CLIENT-TASK TASK:ACTIVATE
   STOPPED HALTED-LOGGED
   s" session lost, store alpha: a halted task's send slice ended with no room in the socket"
   LOGGED 1 T=
   LOST-AGAIN KEYS STATE 0 T= DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;
\ CLIENT-TASK's snapshot, open (SNAPPED set) until a halt, whose unwind
\ closes it, sending UNPIN.
variable SNAPPED
: SNAPSHOT-HELD ( -- )
   SERVED [: [: 1 SNAPPED atomic! begin TASK:WAIT 0 TASK:HALT-UNWIND again ;]
   DB:SNAPSHOT ;] DB:WITH-SESSION 0 TASK:RETURN ;
\ The server's threads not stopped, from each one's /proc stat, whose state
\ follows its name's closing parenthesis; a thread gone since the listing
\ is not counted.
variable RUNNING
: THREAD-STATE ( str -- ) {: name:str :}
   s" task" PROC name ENTRY-AT FS:JOIN-PATH {: n:n :}
   ENTRY-AT n >str s" stat" LINK FS:JOIN-PATH {: m:n :}
   0 [: drop LINK m >str FILE FILE-CAP FS:READ-ALL ;] catch {: code:n :}
   code 0<> if drop exit then {: len:n :}
   FILE len >str s" ) T " STR:COUNT-SUB 0= if 1 RUNNING +! then ;
: SERVER-STOPPED? ( -- bool )
   0 RUNNING !  s" task" PROC [: THREAD-STATE ;] FS-LIST:EACH  RUNNING @ 0= ;
\ Set once the main thread's commit holds the turn, its puts made, and has
\ stopped the server, every thread of it, before its first PAGES: the
\ server takes no byte of the commit's frames until it is continued.
variable STALLED
: STALL ( -- )
   SERVER-PID @ SIGNAL:SIGSTOP kill drop
   [: SERVER-STOPPED? ;] TEST-WAIT:POLL  1 STALLED atomic! ;
: STALLED-COMMIT ( -- )
   SERVED [: [: MANY-KEYS 0 ?do i i NEW-OFFSET + DB:PUT loop STALL ;] DB:UPDATE ;]
   DB:WITH-SESSION ;
\ CLIENT-TASK's snapshot, open (SNAPPED set) until GO is set, then
\ closed, its close sending UNPIN.
variable GO
: SNAPSHOT-CLOSED ( -- )
   SERVED [: [: 1 SNAPPED atomic! begin GO atomic@ 0= while TASK:WAIT repeat ;]
   DB:SNAPSHOT ;] DB:WITH-SESSION 0 TASK:RETURN ;
: SEND-GATE ( -- ^u8 n ) SERVED DATABASE-SERVED @ REMOTE-SEND-GATE span> ;
\ Once STALLED is set, a poll(2) of the main thread's, which only PUT-OUT's
\ wait for room makes there, follows a send the stopped server freed no
\ room for and never ends with room, so the main thread holds the send
\ gate in that PUT-OUT for good.
: GATE-STUCK ( -- )
   [: STALLED atomic@ 0<> ;] TEST-WAIT:POLL
   [: TEST-WAIT:MAIN-POLLING? ;] TEST-WAIT:POLL ;
\ HALTER-TASK's steps while the main thread commits.
: HALT-BEHIND ( -- ) GATE-STUCK HALTED drop ;
\ While a case holds fd 2 (BLOCK-STDERR): the pipe's read end, the bytes
\ the test filled it with, and fd 2 before it, the log's capture.
variable BLOCK-R
variable BLOCK-FILL
variable OWN-ERR
\ fd 2 made the write end of a pipe the test fills and does not read, so a
\ write to it waits until the test reads it (DRAIN-STDERR).
: BLOCK-STDERR ( -- )
   FD:PIPE {: r:fd w:fd :}
   w FD>N true OS-FILE:NONBLOCK! 0<> if s" the pipe could not be made non-blocking" FAILED then
   0 begin w FILE 4096 >str FD:TRY-WRITE dup 0 > while + repeat drop
   begin w FILE 1 >str FD:TRY-WRITE dup 0 > while + repeat drop
   BLOCK-FILL !
   w FD>N false OS-FILE:NONBLOCK! 0<> if s" the pipe could not be made blocking" FAILED then
   FD:STDERR FD:DUPLICATE FD>N OWN-ERR !
   w FD:STDERR!  w FD>N OS-FILE:CLOSE  r FD>N BLOCK-R ! ;
\ Bytes of the pipe read into FILE at at, at most n, the read blocking
\ until some come.
: PIPE-READ ( n n -- n ) {: at:n most:n :}
   BLOCK-R @ FILE at + most SPAN:MAKE OS-FILE:READ
   dup 0 <= if s" the blocked standard error's read failed" FAILED then ;
\ The pipe's fill read and dropped, then what was written after it, read
\ until a read ends at an LF, appended to the log (LOGGED).
: DRAIN-STDERR ( -- )
   BLOCK-FILL @ begin dup 0 > while dup 0 swap FILE-CAP min PIPE-READ - repeat drop
   0 begin dup 0= if true else FILE over + 1- c@ 10 <> then while
      dup dup FILE-CAP swap - PIPE-READ +
   repeat {: len:n :}
   LOG$ FILE len >str FS:APPEND-FILE ;
\ fd 2 the log's capture again, the pipe closed.
: RESTORE-STDERR ( -- )
   OWN-ERR @ >FD FD:STDERR!  OWN-ERR @ OS-FILE:CLOSE  BLOCK-R @ OS-FILE:CLOSE ;
\ HALT-BEHIND, but CLIENT-TASK let close its snapshot first and halted
\ only once its UNPIN waits for the send gate, with fd 2 a full pipe read
\ only once CLIENT-TASK has ended (HALTED): the commit's warn line waits
\ there, so the task ends only if that write waits outside the send gate.
: HALT-BLOCKED ( -- )
   GATE-STUCK  1 GO atomic!  CLIENT-TASK TASK:WAKE
   [: SEND-GATE TEST-WAIT:FUTEX-WAITERS 0<> ;] TEST-WAIT:POLL
   BLOCK-STDERR
   [: [: HALTED drop ;] [: DRAIN-STDERR ;] finally ;] [: RESTORE-STDERR ;] finally ;
\ The steps on HALTER-TASK. A throw kills the server, which ends the main
\ thread's commit.
: HALTING ( [ -- ] -- ) {: steps :}
   steps catch {: code:n :}
   code 0<> if SERVER-KILLED drop code throw then 0 TASK:RETURN ;
: HALTER ( -- ) ['] HALT-BEHIND HALTING ;
: BLOCKED-HALTER ( -- ) ['] HALT-BLOCKED HALTING ;
\ CLIENT-TASK's client, once its snapshot is open, and HALTER-TASK's
\ halter while the main thread's STALLED-COMMIT runs, the test's standard
\ error in its log until both have ended; the commit is lost for the
\ halted task's wait behind it.
: BEHIND ( [ -- ] [ -- ] -- ) {: client halter :}
   KEYS FRESH DIRECT SERVER ATTACHED
   0 SNAPPED !  0 STALLED !  client CLIENT-TASK TASK:ACTIVATE
   SNAPPED 1 CLIENT-TASK TEST-WAIT:FOR-CELL
   LOG$ STDERR:CAPTURE
   [: halter HALTER-TASK TASK:ACTIVATE
      ['] STALLED-COMMIT catch  HALTER-TASK TASK:JOIN ;]
   [: STDERR:;CAPTURE ;] finally
   MATCH result ok OF drop ENDOF err OF throw ENDOF ;MATCH {: code:n :}
   code DB:E-SESSION <> if s" the commit the halted task waited behind was not lost" FAILED then
   s" session lost, store alpha: a halted task's frame waited behind a send slice that ended with no room"
   LOGGED 1 T=
   LOST-AGAIN KEYS STATE 0 T= DETACHED END-CLEAN SERVER-KILLED BY-KILL T= ;
: HALT-BEHIND-CASE ( -- )
   s" a halted task's frame behind a stuck commit's loses the session" T-LABEL
   ['] SNAPSHOT-HELD ['] HALTER BEHIND ;
: HALT-STDERR-CASE ( -- )
   s" a task halted in its wait for the send gate ends while the loss's warn line waits for standard error" T-LABEL
   0 GO !  ['] SNAPSHOT-CLOSED ['] BLOCKED-HALTER BEHIND ;

: CASES ( -- )
   STRACE? 0= if
      s" strace is not on PATH: the kill and failure cases inject through it" FAILED
   then
   HOLD-CASE PAGES-CASE COMMITTED-CASE PIN-CASE STEP-CASES EIO-CASE SPILL-CASES
   HALT-COMMIT-CASE HALT-FETCH-CASE HALT-PIN-CASE HALT-DETACH-CASE HALT-CUT-CASE
   HALT-BEHIND-CASE HALT-STDERR-CASE ;
\ A case's throw recorded as T-CASE records one: its code, the code's
\ name and the text it carries, read before a cleanup's throw replaces it.
: THROWN ( n -- ) {: code:n :}
   code REASON:CAUGHT$ {: why:str :}
   code ERROR:NAME$ {: name:str :}
   s" a case ended the run" T-FAIL-AS
   s" throw: " type code FMT:.INT
   name STR:LEN 0<> if space name type then
   why STR:LEN 0<> if s" : " type why type then cr ;
: RUN ( -- )
   T-RESET SETUP
   ['] CASES catch {: code:n :}
   code 0<> if code THROWN then
   KILL-ALL DIR$ FS:REMOVE-TREE
   T-REPORT ;
: MAIN ( -- )
   SCRIPT-ARGC 0= if RUN exit then
   0 SCRIPT-ARGV$ s" server" STR:= if SERVER-MAIN then
   0 SCRIPT-ARGV$ s" client" STR:= if CLIENT-MAIN exit then
   0 SCRIPT-ARGV$ s" spill" STR:= if SPILL-MAIN exit then
   s" db-serve-kill-test: no argument, server DIR SOCKET, client SOCKET CACHE ACT or spill PAGES ROOT KEYS" EXIT-STATUS:USAGE die ;
MAIN
;package
