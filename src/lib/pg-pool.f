\ pg-pool.f - a pool that lends PostgreSQL connections, reopening package PG.
\ POOL-OPEN keeps how to make one connection, how to set a new one up and how
\ long one may stay idle, and opens none. WITH-CONNECTION lends one for its
\ body's run and takes it back at the body's end, normal or thrown: there is
\ no separate borrow and return, so no path keeps a connection.
\
\ A borrow is one run of BORROW-MACHINE, which spec/PgPool.tla models. An idle
\ connection is lent first, after ENDED? says it lives; one that ended is
\ closed and the next tried. With none idle, nobody waiting, no connect in
\ flight and the room not known full the borrower connects; else it joins
\ the queue, and a connect that ends connected while anyone waits tells the
\ head to connect next, so the pool grows by one connection per connect
\ while borrowers wait. PostgreSQL's rejection 53300, too many connections
\ for the server, the database or the role, is the limit: the borrower then
\ connects again where a session's count ended since its connect began,
\ else waits in the pool's own queue, for the next return or the room's
\ ROOM-MAX-MS (below), while the pool holds a live connection, the pool
\ keeping the refused room known full until a connection of the pool ends
\ or ROOM-MAX-MS passes, borrowers queuing meanwhile, so a full room is
\ asked again at most once per ROOM-MAX-MS while it stays full; else, other
\ clients holding the room, it keeps the pool's one connect, so later
\ borrowers queue behind it rather than ask a full server, and waits a
\ backoff doubling from ROOM-FIRST-MS to ROOM-MAX-MS before it connects
\ again, until a connect is not refused 53300
\ or its task halts: the caller owns deadlines. Any other rejection is
\ E-CONNECT. CONNECT-WAITING waits the same way for a connection kept
\ outside any pool.
\ While waiters queue with no connect in flight, the head waiter alone waits
\ on a deadline, the room's ROOM-MAX-MS, and a waiter that becomes the head
\ is woken to take it up; once the room is no longer known full the head
\ connects itself, so room that other clients freed reaches the queue
\ without a return of the pool's.
\ While anyone waits, a new borrower joins the queue. At the body's end the
\ connection goes to the head waiter, else to the idle list. One left
\ mid-session (not IDLE?, or marked) goes to the head waiter marked, so the
\ pool's count of live connections holds the server's room it takes; the
\ waiter resets it (RESET-SESSION, then the setup again). A halt in a reset
\ gives it back marked. With nobody waiting it is dropped, as is
\ one whose reset fails, whose borrower then asks again.
\
\ Every borrow is of a party: WITH-CONNECTION-OF's, or WITH-CONNECTION's
\ party of one. The queue is a line of parties that have waiters, each with
\ its own first-come line of waiters, both kept as rings by their last
\ member. The head waiter is the head party's first; once it is served,
\ its party goes to the line's end if it still has waiters, else leaves the
\ line. A party's turn is a connection or the word to connect, so between
\ two turns of its party a waiter is passed by at most one connection of
\ each other party, however many each party queued, besides that of a
\ borrower connecting when it joined; one told to connect that is rejected
\ 53300 had none.
\
\ Every session the pool makes checks for its client each second
\ (client_connection_check_interval, which needs PostgreSQL 14 on Linux, 15
\ elsewhere). A dropped connection's session runs on, holding the server's
\ room and its locks, until the server ends it. So the pool shuts the
\ socket's write side, which the server reads as its client gone, and starts
\ a task of the connection's own that reads the socket to end of file,
\ discarding what arrives: the session never waits to send, so it ends
\ within about a second. The task then closes the connection and lets its
\ room go; until then the connection is counted live and its task listed as
\ closing. A connection pg.f closed is lost at once. Whenever the pool loses
\ a connection while borrowers wait and no connect is in flight, the head is
\ told to connect itself, and a borrower holding the connect that fails tells
\ the next, so a queue never waits on nothing. A waiter that joins while a
\ connection is idle is handed it at once.
\
\ The pool has no size. Each idle connection keeps when it was given back, and
\ a pool with a nonzero idle bound has one reaper task, which drops each idle
\ connection given back at least the bound ago, as a dirty return is
\ dropped: a pool shrinks after a burst whether or not anyone uses it again.
\ The pool holds as many connections as were ever lent at once and neither
\ PostgreSQL nor the bound has closed since. Its lists are under one
\ facility, held for list work only, a drain task's start and join included,
\ never across a connect or a statement. JOIN-TAIL,
\ PASS-ON, JOIN-FULL, GIVE-BACK and GIVE-DIRTY run under the facility their
\ sense took and release it; every other action that changes the lists takes
\ it itself.
\
\ The reaper (REAPER) is a machine of three states; POOL-OPEN starts it
\ reaping, and a reaper that cannot start fails the open.
\   reaping: under the facility it drops each idle connection given back at
\     least the bound ago (SHED), then >waiting, until the oldest one left
\     reaches the bound, or with none left until a wake, marked `asleep`.
\   waiting: the deadline passes >reaping; a wake >reaping, which may find
\     nothing to drop; a halt >halted.
\   halted: final. POOL-CLOSE halts the reaper and joins it before it closes
\     the idle connections.
\ A halt that reaches it reaping ends its next wait at once and is served
\ before it reaps again. The first GIVE-BACK to the idle list after an `asleep`
\ reaping wakes it; one given back while it waits on a deadline is due after
\ that deadline, so it needs no wake.
\
\ One connect is in flight at a time: borrowers that all connect at once
\ overflow the server's listen queue, which libpq reports with no SQLSTATE
\ (E-CONNECT), and the server holds a slot for each connect it then rejects
\ 53300, a slot its other clients are refused.

require src/lib/ffi-abi.f
require src/lib/pg.f
require src/lib/time.f
require src/lib/log.f
require src/lib/aio.f
require src/lib/fd.f
require src/lib/os-socket.f
require src/lib/task.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/fsm.f
require src/lib/adt/result.f

package PG

public

NEWTYPE pool
\ The borrows of one piece of work, which the pool serves in turn with
\ other parties' while they wait.
NEWTYPE party

private

CAST: POOL>N ( pool -- n )

\ SQLSTATE 53300, too many connections, as REJECTED-STATE holds it.
$3030333335 constant TOO-MANY

\ What a return or a vacancy gave a waiter; NOTHING until then.
0 constant NOTHING
1 constant GOT-HANDED
2 constant GOT-VACATED

\ A crowded borrow's first wait for room, and the most its doubling reaches,
\ which is also how long a `full` refusal keeps the room known full.
10 constant ROOM-FIRST-MS
1000 constant ROOM-MAX-MS

ENUM borrow-state DERIVE eq
   asking connecting setting-up waiting resetting holding ended ;ENUM
ENUM ask-input idle none behind ;ENUM
ENUM connect-input connected full freed crowded failed ;ENUM
ENUM setup-input ready ;ENUM
ENUM wait-input handed vacated due halted ;ENUM
ENUM reset-input ready failed ;ENUM
ENUM return-input clean dirty broken ;ENUM

\ An idle connection: its id and the MONO-NS reading when it was given back.
STRUCTURE idler DERIVE addr
   FIELD conn n
   FIELD since n
;STRUCTURE

MUTUAL pool-rec party-rec borrow closing
STRUCTURE pool-rec DERIVE addr
   FIELD lock SPAN:span<u8>
   FIELD connect [ -- connect-result ]
   FIELD setup [ connection -- ]
   FIELD idle-ms n                \ its idle bound, 0 for none
   FIELD idles ^VEC:vector<idler> \ newest last
   FIELD closings ^VEC:vector<^closing>
   FIELD reaper ^n                \ its task, under a nonzero idle-ms
   FIELD asleep bool              \ the reaper waits on no deadline
   FIELD last nullable<party-rec> \ last waiting party
   FIELD live n                   \ idle, lent or closing
   FIELD freed n                  \ times live fell
   FIELD dialing bool             \ a connect in flight
   FIELD room-freed n             \ `freed` at the last `full` refusal
   FIELD room-due n               \ that refusal's TIME:DEADLINE, 0 for none
;STRUCTURE
\ A party. last: its last waiter; next: the party after it in the queue,
\ read only while it has waiters.
STRUCTURE party-rec DERIVE addr
   FIELD pool ^pool-rec
   FIELD last nullable<borrow>
   FIELD next ^party-rec
;STRUCTURE
STRUCTURE borrow DERIVE addr
   FIELD pool ^pool-rec
   FIELD party ^party-rec
   FIELD task ^n
   FIELD owner n
   FIELD conn n
   FIELD given n            \ atomic, read unlocked
   FIELD next ^borrow       \ next waiter of its party's ring while it waits
   FIELD heir bool          \ connecting with the pool's one connect
   FIELD seen n             \ the pool's `freed` as its connect began
   FIELD backoff n          \ its last wait for room in ms, 0 before one
   FIELD phase borrow-state
;STRUCTURE
\ A closing connection's drain: its pool, the connection's id and the task
\ reading it.
STRUCTURE closing DERIVE addr
   FIELD pool ^pool-rec
   FIELD conn n
   FIELD task ^n
;STRUCTURE
;MUTUAL

CAST: N>POOL-REC ( n -- ^pool-rec )
CAST: >POOL ( n -- pool )

: REC ( pool -- ^pool-rec ) POOL>N N>POOL-REC ;

CAST: PARTY>N ( party -- n )
CAST: N>PARTY-REC ( n -- ^party-rec )
CAST: >PARTY ( n -- party )

: PARTY-OF ( party -- ^party-rec ) PARTY>N N>PARTY-REC ;


\ ---- the lists, under the pool's facility ----

: FACILITY ( ^pool-rec -- ^n ) POOL-REC-LOCK @ SPAN:$ STR:DATA CELL-VIEW ;
\ No halt unwinds while the facility is held, which would keep it held for
\ ever; a pending halt is served at the next halt point after UNLOCK.
: LOCK ( ^pool-rec -- ) TASK:DEFER-ENTER FACILITY TASK:GET ;
: UNLOCK ( ^pool-rec -- ) FACILITY TASK:RELEASE TASK:DEFER-LEAVE ;

: WAITING? ( ^pool-rec -- bool )
   POOL-REC-LAST @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Called only while some party waits.
: HEAD-PARTY ( ^pool-rec -- ^party-rec )
   POOL-REC-LAST @ MATCH nullable
      none OF
         s" pg-pool.f: no party waits" EXIT-STATUS:INTERNAL die
      ENDOF
      some OF PARTY-REC-NEXT @ ENDOF
   ;MATCH ;

\ The party joins the queue's ring, as its last party unless first.
: LINE-ADD ( ^party-rec ^pool-rec bool -- ) {: y:^ p:^ first:bool :}
   p POOL-REC-LAST @ MATCH nullable
      none OF y y PARTY-REC-NEXT ! ENDOF
      some OF {: last:^ :}
         last PARTY-REC-NEXT @ y PARTY-REC-NEXT !
         y last PARTY-REC-NEXT !
         first if exit then
      ENDOF
   ;MATCH
   y NULLABLE:SOME p POOL-REC-LAST ! ;

\ The party before it in the queue's ring.
: LINE-BEFORE ( ^party-rec -- ^party-rec ) {: y:^ :}
   y begin dup PARTY-REC-NEXT @ y <> while PARTY-REC-NEXT @ repeat ;

: LINE-CUT ( ^party-rec ^pool-rec -- ) {: y:^ p:^ :}
   y PARTY-REC-NEXT @ y = if NULLABLE:NONE p POOL-REC-LAST ! exit then
   y LINE-BEFORE {: prev:^ :}
   y PARTY-REC-NEXT @ prev PARTY-REC-NEXT !
   p POOL-REC-LAST @ y NULLABLE:SOME = if
      prev NULLABLE:SOME p POOL-REC-LAST !
   then ;

\ Called only on a party in the queue, which has a waiter.
: LAST-WAITER ( ^party-rec -- ^borrow )
   PARTY-REC-LAST @ MATCH nullable
      none OF
         s" pg-pool.f: a queued party has no waiter"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ The waiter joins its party's ring, as its last waiter unless first.
: RING-ADD ( ^borrow ^party-rec bool -- ) {: b:^ y:^ first:bool :}
   y PARTY-REC-LAST @ MATCH nullable
      none OF b b BORROW-NEXT ! ENDOF
      some OF {: last:^ :}
         last BORROW-NEXT @ b BORROW-NEXT !
         b last BORROW-NEXT !
         first if exit then
      ENDOF
   ;MATCH
   b NULLABLE:SOME y PARTY-REC-LAST ! ;

\ A party's first waiter joins the queue's end with it.
: JOIN-END ( ^borrow ^pool-rec -- ) {: b:^ p:^ :}
   b BORROW-PARTY @ {: y:^ :}
   y PARTY-REC-LAST @ MATCH nullable
      none OF y p false LINE-ADD ENDOF
      some OF drop ENDOF
   ;MATCH
   b y false RING-ADD ;

\ The connecting borrower asked before every waiter, so it waits at its
\ party's head and its party at the queue's.
: JOIN-HEAD ( ^borrow ^pool-rec -- ) {: b:^ p:^ :}
   b BORROW-PARTY @ {: y:^ :}
   y PARTY-REC-LAST @ MATCH nullable
      none OF ENDOF
      some OF drop y p LINE-CUT ENDOF
   ;MATCH
   y p true LINE-ADD
   b y true RING-ADD ;

: DEQUEUE ( ^pool-rec -- ^borrow ) {: p:^ :}
   p HEAD-PARTY {: y:^ :}
   y LAST-WAITER {: last:^ :}
   last BORROW-NEXT @ {: b:^ :}
   b last = if
      NULLABLE:NONE y PARTY-REC-LAST !  y p LINE-CUT  b exit
   then
   b BORROW-NEXT @ last BORROW-NEXT !
   y NULLABLE:SOME p POOL-REC-LAST !
   b ;

\ The waiter before it in its party's ring.
: BEFORE ( ^borrow -- ^borrow ) {: b:^ :}
   b begin dup BORROW-NEXT @ b <> while BORROW-NEXT @ repeat ;

\ The waiter leaves its party's line; a party it leaves empty leaves the
\ queue.
: UNLINK ( ^borrow ^pool-rec -- ) {: b:^ p:^ :}
   b BORROW-PARTY @ {: y:^ :}
   b BORROW-NEXT @ b = if
      NULLABLE:NONE y PARTY-REC-LAST !  y p LINE-CUT  exit
   then
   b BEFORE {: prev:^ :}
   b BORROW-NEXT @ prev BORROW-NEXT !
   y PARTY-REC-LAST @ b NULLABLE:SOME = if
      prev NULLABLE:SOME y PARTY-REC-LAST !
   then ;

: WAKE-WITH ( n ^borrow -- ) {: g:n b:^ :}
   g b BORROW-GIVEN atomic!
   b BORROW-TASK @ TASK:WAKE ;

\ The connection id is the slot's owner from now on: the task whose borrow
\ holds it is the one task its verbs accept.
: ADOPT ( n n -- ) {: id:n owner:n :}
   id >CONNECTION NAMED-SLOT {: slot:n :}
   owner slot CONN-OWNER! ;

\ Called only while some party waits.
: HEAD-WAITER ( ^pool-rec -- ^borrow )
   HEAD-PARTY LAST-WAITER BORROW-NEXT @ ;

: HEAD? ( ^borrow ^pool-rec -- bool ) {: b:^ p:^ :}
   p WAITING? 0= if false exit then
   p HEAD-WAITER b = ;

\ A new head with no connect in flight is woken: it waits with no deadline
\ until it finds it is the head (WAITED).
: WAKE-HEAD ( ^pool-rec -- ) {: p:^ :}
   p WAITING? 0= if exit then
   p POOL-REC-DIALING @ if exit then
   p HEAD-WAITER BORROW-TASK @ TASK:WAKE ;

\ The head waiter takes connection id, owned by its task before it wakes.
: HAND-ON ( n ^pool-rec -- ) {: id:n p:^ :}
   p DEQUEUE {: w:^ :}
   id w BORROW-OWNER @ ADOPT
   id w BORROW-CONN !
   GOT-HANDED w WAKE-WITH
   p WAKE-HEAD ;

\ The pool's one connect goes to the head waiter, which connects itself, the
\ rest waiting on it unwoken; with nobody waiting no connect is in flight.
: VACATE ( ^pool-rec -- ) {: p:^ :}
   p WAITING? p POOL-REC-DIALING !
   p WAITING? if GOT-VACATED p DEQUEUE WAKE-WITH then ;

: UNCOUNT ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-LIVE @ 1 - p POOL-REC-LIVE !
   1 p POOL-REC-FREED atomic-add drop ;

\ The pool lost a live connection: the head waiter connects itself, unless a
\ connect is in flight, which then tries the room again on 53300 (`freed`).
: LOSE ( ^pool-rec -- ) {: p:^ :}
   p UNCOUNT
   p POOL-REC-DIALING @ if exit then
   p VACATE ;

: IDLE-N ( ^pool-rec -- n ) POOL-REC-IDLES @ VEC:COUNT ;

: POP ( ^VEC:vector<idler> -- n n ) {: v:^ :}
   v v VEC:COUNT 1 - VEC:AT {: e:^ :}
   e IDLER-CONN @  e IDLER-SINCE @
   v v VEC:COUNT 1 - VEC:RESIZE ;

\ The newest idle connection's id and when it was given back.
: POP-IDLE ( ^pool-rec -- n n ) POOL-REC-IDLES @ POP ;

\ Lists connection id as given back at the MONO-NS reading since.
: PUSH-IDLE ( n n ^pool-rec -- ) {: id:n since:n p:^ :}
   p POOL-REC-IDLES @ VEC:PUSH {: e:^ :}
   id e IDLER-CONN !
   since e IDLER-SINCE ! ;

\ True when the connection ended, closed: by ENDED?, or here when ENDED? threw.
: GONE? ( n -- bool ) {: id:n :}
   [: id >CONNECTION ENDED? ;] catch {: code:n :}
   code 0= if exit then
   drop
   id >CONNECTION LIVE? if id >CONNECTION ABANDON then
   true ;

\ Whether the connection must be reset before its next lend.
: MARKED? ( n -- bool ) >CONNECTION NAMED-SLOT DIRTY@ 0<> ;

\ ---- closing connections, their sessions still the server's ----

\ What closing connections' servers send lands here unread, from every drain
\ task at once.
$10000 constant SINK-LEN
SINK-LEN SCRATCH-BUFFER: SINK

\ The socket libpq holds for connection id, below 0 once libpq lost it.
: SOCKET ( n -- n ) >CONNECTION NAMED-SLOT CONN-PG@ LIB-SOCKET ;

\ The server reads end of file and ends the session; a shutdown that fails
\ finds the socket's peer gone already.
: HALF-CLOSE ( n -- )
   SOCKET OS-SOCKET:SHUT-WR OS-SOCKET:SHUTDOWN drop ;

\ One read that never waits, its bytes discarded: true at end of file, and
\ for a failed read or a socket libpq lost, which no session holds either.
: AT-END? ( n -- bool )
   SOCKET {: fd:n :}
   fd 0 < if true exit then
   fd SINK SINK-LEN OS-SOCKET:MSG-DONTWAIT OS-SOCKET:RECEIVE {: got:n :}
   got 0 > if false exit then
   got 0= if true exit then
   OS-SOCKET:ERRNO {: e:n :}
   e FD:EAGAIN# <> e FD:EINTR# <> and ;

\ Waits until the socket has bytes or end of file; a TASK:HALT ends the wait.
: READ-WAIT ( n -- )
   SOCKET >FD AIO:READABLE TIME:FOREVER AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF ENDOF
      rejected OF drop E-EXEC throw ENDOF
   ;MATCH ;

\ Closes connection id, owned by the calling task from now on, with no
\ cancel and no wait on the server.
: FINISH ( n -- ) dup TASK:SELF-N ADOPT >CONNECTION ABANDON ;

\ Reads the socket to end of file, discarding what arrives, and closes the
\ connection, whatever ends the read.
: READ-OUT ( n -- ) {: id:n :}
   [: begin id AT-END? 0= while id READ-WAIT repeat ;]
   [: id FINISH ;] finally ;

\ A drain task's body: the connection is closed and its room let go however
\ the read ends, a halt from POOL-CLOSE included.
: DRAIN ( ^closing -- ) {: d:^ :}
   d CLOSING-POOL @ {: p:^ :}
   d CLOSING-CONN @ {: id:n :}
   id TASK:SELF-N ADOPT
   [: id READ-OUT ;] [: p LOCK p LOSE p UNLOCK ;] finally ;

: END-TASK ( ^n -- ) {: t:^ :}
   t TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH
   t TASK:FREE ;

\ The task's outcome, a drain's error included, is dropped: DRAIN's finallys
\ have closed the connection and let its room go whatever the read did.
: DRAIN-END ( ^closing -- ) {: d:^ :}
   d CLOSING-TASK @ END-TASK
   HEAP:ALLOCATOR d ALLOC:DELETE ;

\ Keeps drain d at slot k, the list's next kept slot, unless its task has
\ ended, which gives it back.
: KEEP ( n ^closing ^VEC:vector<^closing> -- n ) {: k:n d:^ v:^ :}
   d CLOSING-TASK @ TASK:DONE? if d DRAIN-END k exit then
   d v k VEC:AT !
   k 1 + ;

\ Gives back each listed drain whose task has ended.
: REAP ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-CLOSINGS @ {: v:^ :}
   0 v VEC:COUNT 0 ?do v i VEC:AT @ v KEEP loop
   v swap VEC:RESIZE ;

: DRAIN-NEW ( n ^pool-rec -- ^closing ) {: id:n p:^ :}
   HEAP:ALLOCATOR [type] closing ALLOC:NEW {: d:^ :}
   p d CLOSING-POOL !
   id d CLOSING-CONN !
   d ;

\ A task whose start threw code, 0 for none, is given back and the throw
\ passed on.
: STARTED-TASK ( n ^n -- ) {: code:n t:^ :}
   code 0= if exit then
   t TASK:KILL  t TASK:FREE
   code throw ;

: ACTIVATE-DRAIN ( ^closing ^n -- ) [: DRAIN ;] swap TASK:ACTIVATE-WITH ;

: DRAIN-RUN ( ^closing -- ) {: d:^ :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   t d CLOSING-TASK !
   [: d t ACTIVATE-DRAIN ;] catch t STARTED-TASK ;

\ Lists a drain of connection id, its task running. The list has room for
\ it before the task starts, so the push cannot fail once it runs.
: DRAIN-START ( n ^pool-rec -- ) {: id:n p:^ :}
   p POOL-REC-CLOSINGS @ {: v:^ :}
   v v VEC:COUNT 1 + VEC:RESERVE
   id p DRAIN-NEW {: d:^ :}
   [: d DRAIN-RUN ;] catch {: code:n :}
   code 0<> if HEAP:ALLOCATOR d ALLOC:DELETE code throw then
   d v VEC:PUSH ! ;

\ Starts the half-closed connection's drain, which keeps it counted live; a
\ drain that cannot start closes it and loses it, and its fault is answered,
\ 0 for none.
: STARTED ( n ^pool-rec -- n ) {: id:n p:^ :}
   [: p REAP id p DRAIN-START ;] catch {: code:n :}
   code 0<> if id FINISH  p LOSE then
   code ;

\ Starts the half-closed connection's drain and releases the facility; a
\ drain that cannot start closes it, loses it and throws its fault.
: SHELVE ( n ^pool-rec -- ) {: id:n p:^ :}
   id p STARTED {: code:n :}
   p UNLOCK
   code 0<> if code throw then ;

\ Whether the idle connection was given back at least the bound ago.
: AGED? ( ^idler ^pool-rec -- bool ) {: e:^ p:^ :}
   e IDLER-SINCE @ TIME:ELAPSED-MS  p POOL-REC-IDLE-MS @ >= ;

\ Drops idle connection id as a dirty return is dropped. A drain that cannot
\ start closes it at once and loses it, and its fault is logged, not thrown:
\ the reaper that drops it holds the facility, which a throw would keep.
: RETIRE ( n ^pool-rec -- ) {: id:n p:^ :}
   id HALF-CLOSE
   id p STARTED {: code:n :}
   code 0= if exit then
   LOG:WARN s" pg" LOG:LINE
   s" an idle connection past the pool's bound closed without its drain, throw " LOG:TEXT+
   code LOG:CODE+
   LOG:;LINE ;

\ Retires idle connection e when it aged, else keeps it at slot k, the list's
\ next kept slot.
: SIFT ( n ^idler ^pool-rec -- n ) {: k:n e:^ p:^ :}
   e p AGED? if e IDLER-CONN @ p RETIRE k exit then
   p POOL-REC-IDLES @ k VEC:AT {: kept:^ :}
   e IDLER-CONN @ kept IDLER-CONN !
   e IDLER-SINCE @ kept IDLER-SINCE !
   k 1 + ;

\ Retires every idle connection given back at least the bound ago.
: SHED ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-IDLES @ {: v:^ :}
   0 v VEC:COUNT 0 ?do v i VEC:AT p SIFT loop
   v swap VEC:RESIZE ;

\ When the oldest idle connection, the list's first, reaches the bound; with
\ none idle, a deadline mono-ns never reaches.
: NEXT-DUE ( ^pool-rec -- n ) {: p:^ :}
   p IDLE-N 0= if TIME:FOREVER TIME:DEADLINE exit then
   p POOL-REC-IDLES @ 0 VEC:AT IDLER-SINCE @ TIME:ELAPSED-MS {: gone:n :}
   p POOL-REC-IDLE-MS @ gone - >MS TIME:DEADLINE ;

\ The reaper's body, the header's machine: a halt ends it. A wake GIVE-BACK
\ posts between UNLOCK and WAIT-UNTIL is kept: TASK:WAKE leaves a hint that
\ WAIT-UNTIL takes without blocking.
: REAPER ( ^pool-rec -- ) {: p:^ :}
   begin
      0 TASK:HALT-UNWIND
      p LOCK  p SHED
      p IDLE-N 0= p POOL-REC-ASLEEP !
      p NEXT-DUE  p UNLOCK
      TASK:WAIT-UNTIL drop
   again ;

: ACTIVATE-REAPER ( ^pool-rec ^n -- ) [: REAPER ;] swap TASK:ACTIVATE-WITH ;

: REAPER-RUN ( ^pool-rec -- ) {: p:^ :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   t p POOL-REC-REAPER !
   [: p t ACTIVATE-REAPER ;] catch t STARTED-TASK ;

\ The newest idle connection that has not ended, owned by the calling task,
\ and when it was given back, or 0 0; ENDED? closes each one that ended. One
\ past the bound that the reaper has not reached yet is still lent: the bound
\ gives back what an unused connection holds on the server, and a lent one is
\ in use; ENDED? finds one the server ended whatever its age.
: TAKE-IDLE ( ^pool-rec -- n n ) {: p:^ :}
   begin p IDLE-N 0 > while
      p POP-IDLE {: id:n since:n :}
      id TASK:SELF-N ADOPT
      id GONE? 0= if id since exit then
      p LOSE
   repeat
   0 0 ;

\ Idle connections go to head waiters while both are there. TAKE-IDLE's
\ LOSE may tell the last waiter to connect; its find then stays idle, given
\ back when it was, so the list stays oldest first.
: SERVE-IDLE ( ^pool-rec -- ) {: p:^ :}
   begin p WAITING? while
      p TAKE-IDLE {: id:n since:n :}
      id 0= if exit then
      p WAITING? 0= if id since p PUSH-IDLE exit then
      id p HAND-ON
   repeat ;


\ ---- the machine's senses and actions; the context is the borrow ----

: POOL-OF ( ^borrow -- ^pool-rec ) BORROW-POOL @ ;
: HELD ( ^borrow -- connection ) BORROW-CONN @ >CONNECTION ;

\ The room is known full: a `full` refusal came less than ROOM-MAX-MS ago
\ and no connection of the pool ended since. A room-due of 0 has passed.
: ROOM-FULL? ( ^pool-rec -- bool ) {: p:^ :}
   p POOL-REC-ROOM-DUE @ TIME:MONO-NS >
   p POOL-REC-FREED @ p POOL-REC-ROOM-FREED @ = and ;

\ An idle connection, adopted; `behind`, also behind a connect in flight or a
\ room known full, holds the facility for JOIN-TAIL; `none` takes the connect.
: ASKED ( ^borrow -- ask-input ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p LOCK
   p TAKE-IDLE drop {: id:n :}
   id 0<> if
      id b BORROW-CONN !  p UNLOCK  construct ask-input idle exit
   then
   p WAITING? p POOL-REC-DIALING @ or p ROOM-FULL? or if
      construct ask-input behind exit
   then
   true p POOL-REC-DIALING !  true b BORROW-HEIR !
   p UNLOCK construct ask-input none ;

: JOIN-TAIL ( ^borrow -- ) {: b:^ :}
   NOTHING b BORROW-GIVEN atomic!
   b b POOL-OF JOIN-END
   b POOL-OF UNLOCK ;

\ `connected` holds the facility for PASS-ON.
: MADE ( n ^borrow -- connect-input ) {: id:n b:^ :}
   b POOL-OF {: p:^ :}
   id b BORROW-CONN !
   false b BORROW-HEIR !
   p LOCK
   p POOL-REC-LIVE @ 1 + p POOL-REC-LIVE !
   construct connect-input connected ;

\ 53300 is `freed` where a session ended since the connect began, its room left
\ to this connect; else `full`, facility kept, while one lives; else `crowded`.
: REFUSED ( ^borrow -- connect-input ) {: b:^ :}
   REJECTED-STATE @ TOO-MANY <> if construct connect-input failed exit then
   b POOL-OF {: p:^ :}
   p LOCK
   p POOL-REC-FREED @ b BORROW-SEEN @ <> if
      p UNLOCK construct connect-input freed exit
   then
   p POOL-REC-LIVE @ 0 > if
      construct connect-input full exit
   then
   p UNLOCK construct connect-input crowded ;

: CONNECTED? ( ^borrow -- connect-input ) {: b:^ :}
   b POOL-OF POOL-REC-FREED atomic@ b BORROW-SEEN !
   b POOL-OF POOL-REC-CONNECT @ execute MATCH connect-result
      connected OF CONNECTION>N b MADE ENDOF
      rejected OF drop b REFUSED ENDOF
   ;MATCH ;

\ Keeps the refusal before SERVE-IDLE, so its LOSE of an idle connection that
\ ended ends the room's known-full state at once.
: JOIN-FULL ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p POOL-REC-FREED @ p POOL-REC-ROOM-FREED !
   ROOM-MAX-MS >MS TIME:DEADLINE p POOL-REC-ROOM-DUE !
   false p POOL-REC-DIALING !
   NOTHING b BORROW-GIVEN atomic!
   b p JOIN-HEAD
   false b BORROW-HEIR !
   p SERVE-IDLE
   p UNLOCK ;

: FAIL ( ^borrow -- ) drop E-CONNECT throw ;

: BACKOFF ( n -- n )
   dup 0= if drop ROOM-FIRST-MS exit then
   2 * ROOM-MAX-MS min ;

\ The wait for room after one of the given ms, 0 before the first, waited,
\ and its ms. A halt ends it, unwinding.
: ROOM-WAIT ( n -- n )
   BACKOFF dup >MS TIME:DEADLINE {: due:n :}
   begin
      0 TASK:HALT-UNWIND
      due TASK:WAIT-UNTIL 0=
   until ;

\ A connect's first refusal 53300 with the server's text, so a caller a
\ full server holds long shows why.
: ROOMLESS ( str -- )
   LOG:WARN s" pg" LOG:LINE
   s" the server has no room for a connect, waiting: " LOG:TEXT+
   LOG:TEXT+ LOG:;LINE ;

\ A halt ends the wait and the borrow, whose HEIR-ENDS passes the connect on.
: WAIT-ROOM ( ^borrow -- ) {: b:^ :}
   b BORROW-BACKOFF @ ROOM-WAIT b BORROW-BACKOFF ! ;

\ Only the head, with no connect in flight, waits on the room's deadline; it
\ is then `due`, which holds the facility for PASS-ON.
: WAITED ( ^borrow -- wait-input ) {: b:^ :}
   b POOL-OF {: p:^ :}
   begin
      b BORROW-GIVEN atomic@ {: g:n :}
      g GOT-HANDED = if construct wait-input handed exit then
      g GOT-VACATED = if construct wait-input vacated exit then
      TASK:HALT-DUE? if construct wait-input halted exit then
      p LOCK
      b p HEAD? p POOL-REC-DIALING @ 0= and if
         p ROOM-FULL? 0= if construct wait-input due exit then
         p POOL-REC-ROOM-DUE @  p UNLOCK
         TASK:WAIT-UNTIL drop
      else
         p UNLOCK  TASK:WAIT
      then
   again ;

: INHERIT ( ^borrow -- ) true swap BORROW-HEIR ! ;

\ Nothing is idle while anyone waits, so the head waiter connects next: after
\ a connect that ended connected, or when `due`.
: PASS-ON ( ^borrow -- ) POOL-OF dup VACATE UNLOCK ;

\ A live connection is clean unless marked or not IDLE?; `clean` and `dirty`
\ hold the facility for their actions. One pg.f closed is `broken`.
: RETURNED ( ^borrow -- return-input ) {: b:^ :}
   b HELD LIVE? 0= if construct return-input broken exit then
   b POOL-OF LOCK
   b BORROW-CONN @ MARKED? b HELD IDLE? 0= or if
      construct return-input dirty exit
   then
   construct return-input clean ;

\ The borrow lets its connection go, owned by no task until the next ADOPT, so
\ a body that kept it can no longer run statements on it or close it.
: LET-GO ( ^borrow -- n ) {: b:^ :}
   b BORROW-CONN @ {: id:n :}
   0 b BORROW-CONN !
   id NO-OWNER ADOPT
   id ;

: WAKE-REAPER ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-ASLEEP @ 0= if exit then
   false p POOL-REC-ASLEEP !
   p POOL-REC-REAPER @ TASK:WAKE ;

\ With nobody waiting the connection joins the idle list, given back now. One
\ the list cannot grow to hold closes as ABANDON closes it, and the borrow
\ ends with the allocation's fault.
: GIVE-BACK ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   b LET-GO {: id:n :}
   p WAITING? if id p HAND-ON  p UNLOCK  exit then
   [: id TIME:MONO-NS p PUSH-IDLE ;] catch {: code:n :}
   code 0= if p WAKE-REAPER  p UNLOCK exit then
   p LOSE  p UNLOCK
   id FINISH
   code throw ;

\ A connection left mid-session goes to the head waiter marked, for it to
\ reset; with nobody waiting it is dropped.
: GIVE-DIRTY ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p WAITING? if
      1 b HELD CONN-SLOT DIRTY!
      b LET-GO p HAND-ON  p UNLOCK  exit
   then
   b LET-GO {: id:n :}
   id HALF-CLOSE  id p SHELVE ;

\ pg.f closed the connection, so its room is free.
: DROP-HELD ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   0 b BORROW-CONN !
   p LOCK p LOSE p UNLOCK ;

: COMMAND-OK ( PG:result -- PG:result )
   OUTCOME MATCH outcome
      ok OF ENDOF
      rows OF E-EXEC throw ENDOF
      failed OF drop drop E-EXEC throw ENDOF
   ;MATCH ;

\ The pool's client check, then the caller's setup.
: PREPARE ( ^borrow -- ) {: b:^ :}
   b HELD s" set client_connection_check_interval = 1000"
   [: COMMAND-OK ;] WITH-RESULT
   b HELD b POOL-OF POOL-REC-SETUP @ execute ;

\ A throw or a halt out of it ends the borrow outside the table, with its
\ fault (BORROW-FINISH).
: SET-UP ( ^borrow -- setup-input )
   PREPARE construct setup-input ready ;

\ A waiter that a hand reached meanwhile holds a connection, which goes back;
\ one a vacancy reached tells the next head; a head that leaves with no
\ connect in flight wakes the next.
: QUIT-QUEUE ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p LOCK
   b BORROW-GIVEN atomic@ {: g:n :}
   g NOTHING = if
      b p HEAD? {: head:bool :}
      b p UNLINK
      head if p WAKE-HEAD then
   then
   g GOT-VACATED = if p VACATE then
   p UNLOCK
   g GOT-HANDED = if
      b RETURNED MATCH return-input
         clean OF b GIVE-BACK ENDOF
         dirty OF b GIVE-DIRTY ENDOF
         broken OF b DROP-HELD ENDOF
      ;MATCH
   then
   0 TASK:HALT-UNWIND ;

\ The failed reset's connection is dropped, or lost when pg.f closed it.
: DISCARD ( ^borrow -- ) {: b:^ :}
   b HELD LIVE? 0= if b DROP-HELD exit then
   b POOL-OF {: p:^ :}
   b LET-GO {: id:n :}
   id HALF-CLOSE  p LOCK  id p SHELVE ;

\ A marked connection is reset and set up again as a new one; `failed` is a
\ reset or setup that threw, its borrower then asking again.
: RESET ( ^borrow -- reset-input ) {: b:^ :}
   b BORROW-CONN @ MARKED? 0= if construct reset-input ready exit then
   [: b HELD RESET-SESSION b PREPARE ;] catch {: code:n :}
   code 0= if construct reset-input ready exit then
   0 TASK:HALT-UNWIND
   construct reset-input failed ;

FSM:DEFINE BORROW-MACHINE ( ^borrow ) borrow-state ask-input
   IN asking  ASKED
      idle       -            >holding
      none       -            >connecting
      behind     JOIN-TAIL    >waiting
   IN connecting  CONNECTED? ( connect-input )
      connected  PASS-ON      >setting-up
      full       JOIN-FULL    >waiting
      freed      -            >connecting
      crowded    WAIT-ROOM    >connecting
      failed     FAIL         >ended
   IN setting-up  SET-UP ( setup-input )
      ready      -            >holding
   IN waiting  WAITED ( wait-input )
      handed     -            >resetting
      vacated    INHERIT      >connecting
      due        PASS-ON      >waiting
      halted     QUIT-QUEUE   >ended
   IN resetting  RESET ( reset-input )
      ready      -            >holding
      failed     DISCARD      >asking
   IN holding  RETURNED ( return-input )
      clean      GIVE-BACK    >ended
      dirty      GIVE-DIRTY   >ended
      broken     DROP-HELD    >ended
   FINAL ended  -
;DEFINE

: AT? ( ^borrow borrow-state -- bool )
   swap BORROW-PHASE @ BORROW-STATE-EQ ;

\ Steps the borrow from asking to holding. One that ends before holding throws:
\ FAIL's E-CONNECT, or a halt or throw that BORROW-FINISH ends.
: LEND ( ^borrow -- ) {: b:^ :}
   construct borrow-state asking b BORROW-PHASE !
   begin
      b b BORROW-PHASE @ BORROW-MACHINE-STEP drop b BORROW-PHASE !
      b construct borrow-state holding AT?
   until ;

\ A borrow holding the pool's one connect that ends before holding passes
\ it to the head waiter.
: HEIR-ENDS ( ^borrow -- ) {: b:^ :}
   b BORROW-HEIR @ 0= if exit then
   b POOL-OF {: p:^ :}
   p LOCK p VACATE p UNLOCK ;

\ A halt in a reset, or a throw or halt in a setup, returns the connection
\ marked; a DISCARD that threw has let its connection go, its conn 0.
: BORROW-FINISH ( ^borrow -- ) {: b:^ :}
   b construct borrow-state resetting AT?
   b construct borrow-state setting-up AT?  or
   b BORROW-CONN @ 0<> and if
      b HELD LIVE? if 1 b HELD CONN-SLOT DIRTY! then
      b construct borrow-state holding BORROW-MACHINE exit
   then
   b construct borrow-state holding AT? if
      b b BORROW-PHASE @ BORROW-MACHINE exit
   then
   b HEIR-ENDS ;

: BORROW-END ( ^borrow -- ) {: b:^ :}
   [: b BORROW-FINISH ;] [: HEAP:ALLOCATOR b ALLOC:DELETE ;] finally ;

: BORROW-NEW ( ^party-rec -- ^borrow ) {: y:^ :}
   HEAP:ALLOCATOR [type] borrow ALLOC:NEW {: b:^ :}
   y PARTY-REC-POOL @ b BORROW-POOL !
   y b BORROW-PARTY !
   TASK:SELF b BORROW-TASK !
   TASK:SELF-N b BORROW-OWNER !
   b ;

: POOL-FREE ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-IDLES @ VEC:DELETE
   p POOL-REC-CLOSINGS @ VEC:DELETE
   p POOL-REC-LOCK @ MEM:FREE-SPAN
   HEAP:ALLOCATOR p ALLOC:DELETE ;

\ Starts the reaper of a pool with an idle bound. A reaper that cannot start
\ is given back with the pool, and its fault thrown.
: REAPER-START ( ^pool-rec -- ) {: p:^ :}
   p POOL-REC-IDLE-MS @ 0= if exit then
   [: p REAPER-RUN ;] catch {: code:n :}
   code 0= if exit then
   p POOL-FREE
   code throw ;

public

\ The first quotation makes one connection; the second sets a new one up,
\ once, before its first lend. A connection left idle for the last, in ms,
\ is closed then by the pool's own task, whether or not the pool is used; 0
\ keeps it and starts no task. Opens no connection.
: POOL-OPEN ( [ -- connect-result ] [ connection -- ] n -- pool )
   {: make setup bound:n :}
   HEAP:ALLOCATOR [type] pool-rec ALLOC:NEW {: p:^ :}
   TASK:FACILITY-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN p POOL-REC-LOCK !
   0 p POOL-REC-LOCK @ SPAN:FILL
   p FACILITY TASK:FACILITY-INIT
   make p POOL-REC-CONNECT !
   setup p POOL-REC-SETUP !
   bound p POOL-REC-IDLE-MS !
   HEAP:ALLOCATOR 0 [type] idler VEC:NEW p POOL-REC-IDLES !
   HEAP:ALLOCATOR 0 [type] ^closing VEC:NEW p POOL-REC-CLOSINGS !
   NULLABLE:NONE p POOL-REC-LAST !
   p REAPER-START
   p FFI:>CELL >POOL ;

\ A new party of the pool's borrows, with none yet.
: PARTY-OPEN ( pool -- party ) {: pl:pool :}
   HEAP:ALLOCATOR [type] party-rec ALLOC:NEW {: y:^ :}
   pl REC y PARTY-REC-POOL !
   NULLABLE:NONE y PARTY-REC-LAST !
   y FFI:>CELL >PARTY ;

\ Called once none of its borrows runs.
: PARTY-CLOSE ( party -- ) PARTY-OF HEAP:ALLOCATOR swap ALLOC:DELETE ;

\ Lends a connection for the body's run as a borrow of the party.
: WITH-CONNECTION-OF ( R party [ R connection -- S ] -- S )
   {: y:party body :}
   y PARTY-OF BORROW-NEW {: b:^ :}
   [: b LEND b HELD body execute ;] [: b BORROW-END ;] finally ;

\ Lends a connection for the body's run as a party of one.
: WITH-CONNECTION ( R pool [ R connection -- S ] -- S )
   {: pl:pool body :}
   pl PARTY-OPEN {: y:party :}
   [: y body WITH-CONNECTION-OF ;] [: y PARTY-CLOSE ;] finally ;

\ The quotation's connect, made again after each 53300 as a crowded
\ borrow's is; any other rejection is the answer.
: CONNECT-WAITING ( [ -- connect-result ] -- connect-result )
   {: make :}
   0 begin
      make execute MATCH connect-result
         connected OF nip PG-CONNECT--RESULT:CONNECTED exit ENDOF
         rejected OF
            REJECTED-STATE @ TOO-MANY <> if
               nip PG-CONNECT--RESULT:REJECTED exit
            then
            over 0= if dup ROOMLESS then
            drop ROOM-WAIT
         ENDOF
      ;MATCH
   again ;

\ Called once no borrow runs, which would use the record, facility and
\ lists. The reaper ends before the idle connections close, and each drain
\ still reading is halted and closes its connection.
: POOL-CLOSE ( pool -- ) {: pl:pool :}
   pl REC {: p:^ :}
   p POOL-REC-IDLE-MS @ 0<> if p POOL-REC-REAPER @ dup TASK:HALT END-TASK then
   p POOL-REC-IDLES @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT IDLER-CONN @ dup TASK:SELF-N ADOPT >CONNECTION CLOSE
   loop
   p POOL-REC-CLOSINGS @ {: w:^ :}
   w VEC:COUNT 0 ?do w i VEC:AT @ CLOSING-TASK @ TASK:HALT loop
   w VEC:COUNT 0 ?do w i VEC:AT @ DRAIN-END loop
   p POOL-FREE ;

;package
