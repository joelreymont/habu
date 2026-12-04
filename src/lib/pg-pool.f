\ pg-pool.f - a pool that lends PostgreSQL connections, reopening package PG.
\ POOL-OPEN keeps how to make one connection and how to set a new one up, and
\ opens none. WITH-CONNECTION lends one for its body's run and takes it back at
\ the body's end, normal or thrown: there is no separate borrow and return, so
\ no path keeps a connection.
\
\ A borrow is one run of BORROW-MACHINE, which spec/PgPool.tla models. An idle
\ connection is lent first, after ENDED? says it lives; one that ended is
\ closed and the next tried. A connection marked dirty is reset first
\ (RESET-SESSION, then the setup again), and one whose reset fails is closed,
\ its room this borrower's to connect with. With none idle and nobody waiting
\ the borrower
\ connects. PostgreSQL's rejection 53300, too many connections for the server,
\ the database or the role, is the limit: the borrower then waits, first come
\ first served, in the pool's own queue for the next return, but only while
\ the pool holds a live connection; else, and for any other rejection, the
\ borrow is E-CONNECT, never retried. While anyone waits, a new borrower joins
\ the queue. At the body's end the connection goes to the head waiter, else to
\ the idle list; one left mid-session (not IDLE?, or left open by pg.f's
\ LEAVE-OPEN) goes back marked dirty, so the pool's count of live connections
\ holds the server's room it takes, and no halted task resets one. Only a
\ connection pg.f closed, which libpq reported bad, is lost, and the head
\ waiter connects itself. A clean connection goes back with the DEADLINE!
\ bound it was lent with, so a body's bound ends with its borrow and the
\ setup's holds for every lend. Whenever the pool loses a connection while
\ borrowers wait, the head is told to connect itself, and a borrower so told
\ that fails tells the next, so a queue never waits on nothing. A waiter that
\ joins while a connection is idle is handed it at once.
\
\ The pool has no size and no idle timer: it holds as many connections as were
\ ever lent at once and PostgreSQL has not closed since. Its lists are under
\ one facility, held for list work only, never across a connect or a
\ statement. A sense whose input's action changes the lists answers with the
\ facility held, and that action releases it. POOL-CLOSE closes every idle
\ connection and gives every waiter E-HANDLE; a connection still lent, or still
\ being opened, is closed at its return. POOL-CLOSE ends the pool: a borrow
\ that begins after it is the caller's fault. A borrow still running keeps the
\ pool's record, its facility and its lists, and the last of the pool's users,
\ POOL-CLOSE and those borrows, frees them.

require src/lib/ffi-abi.f
require src/lib/pg.f
require src/lib/task.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/fsm.f

package PG

public

NEWTYPE pool

private

CAST: POOL>N ( pool -- n )

\ SQLSTATE 53300, too many connections, as REJECTED-STATE holds it.
$3030333335 constant TOO-MANY

\ What a return, a vacancy or a close gave a waiter; NOTHING until then.
0 constant NOTHING
1 constant GOT-HANDED
2 constant GOT-VACATED
3 constant GOT-CLOSED

ENUM borrow-state DERIVE eq
   asking connecting waiting resetting holding ended ;ENUM
ENUM ask-input idle none behind closed ;ENUM
ENUM connect-input connected full failed ;ENUM
ENUM wait-input handed vacated closed halted ;ENUM
ENUM reset-input ready failed ;ENUM
ENUM return-input clean dirty broken ;ENUM

\ The pool: its facility's bytes, how to connect and set up, whether it is
\ open, the idle connections' ids, newest last, the queue's ends, its live
\ connections, idle or lent, and its users: 1 until POOL-CLOSE, plus its
\ running borrows. A borrow: its pool, its task, the id of the connection it
\ holds or 0, what it was given (atomic: its task reads it unlocked), the next
\ waiter, whether it connects because it was told to (`heir`), its machine's
\ state (`phase`) and the DEADLINE! bound its connection was lent with.
MUTUAL pool-row borrow
STRUCTURE pool-row DERIVE addr
   FIELD lock SPAN:span<u8>
   FIELD connect [ -- connect-result ]
   FIELD setup [ connection -- ]
   FIELD open bool
   FIELD idles ^VEC:vector<n>
   FIELD head ^borrow
   FIELD tail ^borrow
   FIELD live n
   FIELD users n
;STRUCTURE
STRUCTURE borrow DERIVE addr
   FIELD pool ^pool-row
   FIELD task ^n
   FIELD owner n
   FIELD conn n
   FIELD given n
   FIELD next ^borrow
   FIELD heir bool
   FIELD phase borrow-state
   FIELD bound n
;STRUCTURE
;MUTUAL

CAST: N>POOL-ROW ( n -- ^pool-row )
CAST: >POOL ( n -- pool )

: ROW ( pool -- ^pool-row ) POOL>N N>POOL-ROW ;


\ ---- the lists, under the pool's facility ----

: FACILITY ( ^pool-row -- ^n ) POOL-ROW-LOCK @ SPAN:$ STR:DATA CELL-VIEW ;
: LOCK ( ^pool-row -- ) FACILITY TASK:GET ;
: UNLOCK ( ^pool-row -- ) FACILITY TASK:RELEASE ;

: WAITING? ( ^pool-row -- bool ) POOL-ROW-HEAD @ NULL-PTR <> ;

: ENQUEUE-TAIL ( ^borrow ^pool-row -- ) {: b:^ p:^ :}
   NULL-PTR b BORROW-NEXT !
   p POOL-ROW-TAIL @ NULL-PTR = if
      b p POOL-ROW-HEAD !
   else
      b p POOL-ROW-TAIL @ BORROW-NEXT !
   then
   b p POOL-ROW-TAIL ! ;

: ENQUEUE-HEAD ( ^borrow ^pool-row -- ) {: b:^ p:^ :}
   p POOL-ROW-HEAD @ b BORROW-NEXT !
   b p POOL-ROW-HEAD !
   p POOL-ROW-TAIL @ NULL-PTR = if b p POOL-ROW-TAIL ! then ;

: DEQUEUE ( ^pool-row -- ^borrow ) {: p:^ :}
   p POOL-ROW-HEAD @ {: b:^ :}
   b BORROW-NEXT @ p POOL-ROW-HEAD !
   p POOL-ROW-HEAD @ NULL-PTR = if NULL-PTR p POOL-ROW-TAIL ! then
   b ;

\ The waiter's predecessor in the queue, or NULL-PTR when it is the head.
: BEFORE ( ^borrow ^pool-row -- ^borrow ) {: b:^ p:^ :}
   NULL-PTR p POOL-ROW-HEAD @
   begin dup b <> while nip dup BORROW-NEXT @ repeat
   drop ;

: UNLINK ( ^borrow ^pool-row -- ) {: b:^ p:^ :}
   b p BEFORE {: prev:^ :}
   prev NULL-PTR = if p DEQUEUE drop exit then
   b BORROW-NEXT @ prev BORROW-NEXT !
   p POOL-ROW-TAIL @ b = if prev p POOL-ROW-TAIL ! then ;

: WAKE-WITH ( n ^borrow -- ) {: g:n b:^ :}
   g b BORROW-GIVEN atomic!
   b BORROW-TASK @ TASK:WAKE ;

\ The connection id is the slot's owner from now on: the task whose borrow
\ holds it is the one task its verbs accept.
: ADOPT ( n n -- ) {: id:n owner:n :}
   id >CONNECTION NAMED-SLOT {: slot:n :}
   owner slot CONN-OWNER! ;

\ The borrow holds connection id from now on, and the bound it was lent with.
: TAKES ( n ^borrow -- ) {: id:n b:^ :}
   id b BORROW-CONN !
   id >CONNECTION NAMED-SLOT BOUND@ b BORROW-BOUND ! ;

\ The head waiter takes connection id, owned by its task before it wakes.
: HAND ( n ^pool-row -- ) {: id:n p:^ :}
   p DEQUEUE {: w:^ :}
   id w BORROW-OWNER @ ADOPT
   id w TAKES
   GOT-HANDED w WAKE-WITH ;

\ The pool lost a live connection: the head waiter connects itself.
: LOSE ( ^pool-row -- ) {: p:^ :}
   p POOL-ROW-LIVE @ 1 - p POOL-ROW-LIVE !
   p WAITING? if GOT-VACATED p DEQUEUE WAKE-WITH then ;

: IDLE-N ( ^pool-row -- n ) POOL-ROW-IDLES @ VEC:COUNT ;

: POP-IDLE ( ^pool-row -- n ) {: p:^ :}
   p POOL-ROW-IDLES @ {: v:^ :}
   v v VEC:COUNT 1 - VEC:AT @
   v v VEC:COUNT 1 - VEC:RESIZE ;

: PUSH-IDLE ( n ^pool-row -- ) POOL-ROW-IDLES @ VEC:PUSH ! ;

\ True when the connection ended, closed: by ENDED?, or here when ENDED? threw.
: GONE? ( n -- bool ) {: id:n :}
   [: id >CONNECTION ENDED? ;] catch {: code:n :}
   code 0= if exit then
   drop
   id >CONNECTION LIVE? if id >CONNECTION ABANDON then
   true ;

\ Whether the connection must be reset before its next lend.
: MARKED? ( n -- bool ) >CONNECTION NAMED-SLOT DIRTY@ 0<> ;

\ The newest idle connection that has not ended, owned by the calling task, or
\ 0; ENDED? closes each one that ended. A marked one, which may have a
\ statement in flight, is its taker's to reset.
: TAKE-IDLE ( ^pool-row -- n ) {: p:^ :}
   begin p IDLE-N 0 > while
      p POP-IDLE {: id:n :}
      id TASK:SELF-N ADOPT
      id MARKED? if id exit then
      id GONE? 0= if id exit then
      p LOSE
   repeat
   0 ;

\ Idle connections go to head waiters while both are there.
: SERVE-IDLE ( ^pool-row -- ) {: p:^ :}
   begin p WAITING? while
      p TAKE-IDLE dup 0= if drop exit then
      p HAND
   repeat ;


\ ---- the machine's senses and actions; the context is the borrow ----

: POOL-OF ( ^borrow -- ^pool-row ) BORROW-POOL @ ;
: HELD ( ^borrow -- connection ) BORROW-CONN @ >CONNECTION ;

\ An idle connection, adopted; `behind` holds the facility for JOIN-TAIL.
: ASKED ( ^borrow -- ask-input ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p LOCK
   p POOL-ROW-OPEN @ 0= if p UNLOCK construct ask-input closed exit then
   p TAKE-IDLE {: id:n :}
   id 0<> if
      id b TAKES  p UNLOCK  construct ask-input idle exit
   then
   p WAITING? if construct ask-input behind exit then
   p UNLOCK construct ask-input none ;

: JOIN-TAIL ( ^borrow -- ) {: b:^ :}
   NOTHING b BORROW-GIVEN atomic!
   b b POOL-OF ENQUEUE-TAIL
   b POOL-OF UNLOCK ;

: REFUSE ( ^borrow -- ) drop E-HANDLE throw ;

: MADE ( n ^borrow -- connect-input ) {: id:n b:^ :}
   b POOL-OF {: p:^ :}
   id b BORROW-CONN !
   false b BORROW-HEIR !
   p LOCK
   p POOL-ROW-LIVE @ 1 + p POOL-ROW-LIVE !
   p UNLOCK
   construct connect-input connected ;

\ `full` holds the facility for JOIN-FULL: the pool has a live connection to
\ wait for, and it is open.
: REFUSED ( ^borrow -- connect-input ) {: b:^ :}
   REJECTED-STATE @ TOO-MANY <> if construct connect-input failed exit then
   b POOL-OF {: p:^ :}
   p LOCK
   p POOL-ROW-OPEN @ p POOL-ROW-LIVE @ 0 > and if
      construct connect-input full exit
   then
   p UNLOCK construct connect-input failed ;

: CONNECTED? ( ^borrow -- connect-input ) {: b:^ :}
   b POOL-OF POOL-ROW-CONNECT @ execute MATCH connect-result
      connected OF CONNECTION>N b MADE ENDOF
      rejected OF drop b REFUSED ENDOF
   ;MATCH ;

\ A setup that throws closes the connection and ends the borrow with its fault.
: SET-UP ( ^borrow -- ) {: b:^ :}
   [: b HELD b POOL-OF POOL-ROW-SETUP @ execute ;] catch {: code:n :}
   code 0= if b BORROW-CONN @ b TAKES exit then
   b HELD LIVE? if b HELD ABANDON then
   0 b BORROW-CONN !
   b POOL-OF {: p:^ :}
   p LOCK p LOSE p UNLOCK
   code throw ;

: JOIN-FULL ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   NOTHING b BORROW-GIVEN atomic!
   b BORROW-HEIR @ if b p ENQUEUE-HEAD else b p ENQUEUE-TAIL then
   false b BORROW-HEIR !
   p SERVE-IDLE
   p UNLOCK ;

: FAIL ( ^borrow -- ) drop E-CONNECT throw ;

: WAITED ( ^borrow -- wait-input ) {: b:^ :}
   begin
      b BORROW-GIVEN atomic@ {: g:n :}
      g GOT-HANDED = if construct wait-input handed exit then
      g GOT-VACATED = if construct wait-input vacated exit then
      g GOT-CLOSED = if construct wait-input closed exit then
      TASK:HALT-DUE? if construct wait-input halted exit then
      TASK:WAIT
   again ;

: INHERIT ( ^borrow -- ) true swap BORROW-HEIR ! ;

\ A live connection is clean unless marked or not IDLE?; `clean` and `dirty`
\ hold the facility for their actions. One pg.f closed is `broken`.
: RETURNED ( ^borrow -- return-input ) {: b:^ :}
   b HELD LIVE? 0= if construct return-input broken exit then
   b POOL-OF LOCK
   b BORROW-CONN @ MARKED? b HELD IDLE? 0= or if
      construct return-input dirty exit
   then
   construct return-input clean ;

\ Under a halt the close sends no cancel and waits on nothing.
: CLOSE-ID ( n -- )
   >CONNECTION TASK:HALTED? if ABANDON else CLOSE then ;

\ A closed pool closes the connection, which no waiter or idle list takes.
: GIVE-BACK ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   b BORROW-CONN @ {: id:n :}
   0 b BORROW-CONN !
   p POOL-ROW-OPEN @ 0= if
      p LOSE p UNLOCK
      id CLOSE-ID exit
   then
   p WAITING? if id p HAND else id p PUSH-IDLE then
   p UNLOCK ;

\ The bound the connection was lent with, before the next borrow has it.
: PUT-BACK ( ^borrow -- ) {: b:^ :}
   b BORROW-BOUND @ b HELD CONN-SLOT BOUND!
   b GIVE-BACK ;

\ A connection left mid-session goes back marked, for its taker to reset.
: GIVE-DIRTY ( ^borrow -- ) {: b:^ :}
   1 b HELD CONN-SLOT DIRTY!
   b GIVE-BACK ;

\ pg.f closed the connection, so its room is free.
: DROP-HELD ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   0 b BORROW-CONN !
   p LOCK p LOSE p UNLOCK ;

\ A waiter that a hand reached meanwhile holds a connection, which goes back;
\ one a vacancy reached tells the next head.
: QUIT-QUEUE ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   p LOCK
   b BORROW-GIVEN atomic@ {: g:n :}
   g NOTHING = if b p UNLINK then
   g GOT-VACATED = if p WAITING? if GOT-VACATED p DEQUEUE WAKE-WITH then then
   p UNLOCK
   g GOT-HANDED = if
      b RETURNED MATCH return-input
         clean OF b GIVE-BACK ENDOF
         dirty OF b GIVE-DIRTY ENDOF
         broken OF b DROP-HELD ENDOF
      ;MATCH
   then
   0 TASK:HALT-UNWIND ;

\ The failed reset's connection closes; its room is this borrower's, which it
\ connects with, so no waiter is told.
: DISCARD ( ^borrow -- ) {: b:^ :}
   b HELD LIVE? if b HELD ABANDON then
   0 b BORROW-CONN !
   b POOL-OF {: p:^ :}
   p LOCK  p POOL-ROW-LIVE @ 1 - p POOL-ROW-LIVE !  p UNLOCK ;

\ A marked connection is reset and set up again as a new one; `failed` has
\ closed one whose reset or setup threw.
: RESET ( ^borrow -- reset-input ) {: b:^ :}
   b BORROW-CONN @ MARKED? 0= if construct reset-input ready exit then
   [: b HELD RESET-SESSION
      b HELD b POOL-OF POOL-ROW-SETUP @ execute ;] catch {: code:n :}
   code 0= if
      b BORROW-CONN @ b TAKES  construct reset-input ready exit
   then
   b DISCARD
   construct reset-input failed ;

FSM:DEFINE BORROW-MACHINE ( ^borrow ) borrow-state ask-input
   IN asking  ASKED
      idle       -          >resetting
      none       -          >connecting
      behind     JOIN-TAIL  >waiting
      closed     REFUSE     >ended
   IN connecting  CONNECTED? ( connect-input )
      connected  SET-UP     >holding
      full       JOIN-FULL  >waiting
      failed     FAIL       >ended
   IN waiting  WAITED ( wait-input )
      handed     -          >resetting
      vacated    INHERIT    >connecting
      closed     REFUSE     >ended
      halted     QUIT-QUEUE >ended
   IN resetting  RESET ( reset-input )
      ready      -          >holding
      failed     INHERIT    >connecting
   IN holding  RETURNED ( return-input )
      clean      PUT-BACK   >ended
      dirty      GIVE-DIRTY >ended
      broken     DROP-HELD  >ended
   FINAL ended  -
;DEFINE

: AT? ( ^borrow borrow-state -- bool )
   swap BORROW-PHASE @ BORROW-STATE-EQ ;

\ Steps the borrow from asking to holding. Only QUIT-QUEUE ends a borrow
\ without a throw of its own, and its halt unwinds the task.
: LEND ( ^borrow -- ) {: b:^ :}
   construct borrow-state asking b BORROW-PHASE !
   begin
      b b BORROW-PHASE @ BORROW-MACHINE-STEP drop b BORROW-PHASE !
      b construct borrow-state holding AT?
      b construct borrow-state ended AT? or
   until
   b construct borrow-state ended AT? if E-HANDLE throw then ;

\ Frees the record, its facility and its lists; nobody else holds it.
: POOL-FREE ( ^pool-row -- ) {: p:^ :}
   p POOL-ROW-IDLES @ VEC:DELETE
   p POOL-ROW-LOCK @ MEM:FREE-SPAN
   HEAP:ALLOCATOR p ALLOC:DELETE ;

\ A user is done with the pool; the last frees it.
: DEPART ( ^pool-row -- ) {: p:^ :}
   p LOCK
   p POOL-ROW-USERS @ 1 - {: left:n :}
   left p POOL-ROW-USERS !
   p UNLOCK
   left 0= if p POOL-FREE then ;

\ A borrow told to connect that ends before holding tells the next head.
: HEIR-ENDS ( ^borrow -- ) {: b:^ :}
   b BORROW-HEIR @ 0= if exit then
   b POOL-OF {: p:^ :}
   p LOCK
   p WAITING? if GOT-VACATED p DEQUEUE WAKE-WITH then
   p UNLOCK ;

\ A halt in a reset returns the connection marked: a reset cut short is none.
: BORROW-FINISH ( ^borrow -- ) {: b:^ :}
   b construct borrow-state resetting AT? if
      b HELD LIVE? if 1 b HELD CONN-SLOT DIRTY! then
      b construct borrow-state holding BORROW-MACHINE exit
   then
   b construct borrow-state holding AT? if
      b b BORROW-PHASE @ BORROW-MACHINE exit
   then
   b HEIR-ENDS ;

: BORROW-END ( ^borrow -- ) {: b:^ :}
   b POOL-OF {: p:^ :}
   [: b BORROW-FINISH ;]
   [: HEAP:ALLOCATOR b ALLOC:DELETE  p DEPART ;] finally ;

: BORROW-NEW ( pool -- ^borrow ) {: pl:pool :}
   pl ROW {: p:^ :}
   p LOCK  p POOL-ROW-USERS @ 1 + p POOL-ROW-USERS !  p UNLOCK
   HEAP:ALLOCATOR [type] borrow ALLOC:NEW {: b:^ :}
   p b BORROW-POOL !
   TASK:SELF b BORROW-TASK !
   TASK:SELF-N b BORROW-OWNER !
   b ;

public

\ The first quotation makes one connection; the second sets a new one up,
\ once, before its first lend. Opens no connection.
: POOL-OPEN ( [ -- connect-result ] [ connection -- ] -- pool )
   {: make setup :}
   HEAP:ALLOCATOR [type] pool-row ALLOC:NEW {: p:^ :}
   TASK:FACILITY-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN p POOL-ROW-LOCK !
   0 p POOL-ROW-LOCK @ SPAN:FILL
   p FACILITY TASK:FACILITY-INIT
   make p POOL-ROW-CONNECT !
   setup p POOL-ROW-SETUP !
   true p POOL-ROW-OPEN !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW p POOL-ROW-IDLES !
   NULL-PTR p POOL-ROW-HEAD !
   NULL-PTR p POOL-ROW-TAIL !
   1 p POOL-ROW-USERS !
   p FFI:>CELL >POOL ;

\ Lends a connection for the body's run, the only way to borrow one.
: WITH-CONNECTION ( R pool [ R connection -- S ] -- S )
   {: pl:pool body :}
   pl BORROW-NEW {: b:^ :}
   [: b LEND b HELD body execute ;] [: b BORROW-END ;] finally ;

\ Closes the idle connections and gives every waiter E-HANDLE. The pool is
\ freed once its running borrows end; no borrow may begin after this.
: POOL-CLOSE ( pool -- ) {: pl:pool :}
   pl ROW {: p:^ :}
   p LOCK
   false p POOL-ROW-OPEN !
   begin p WAITING? while GOT-CLOSED p DEQUEUE WAKE-WITH repeat
   p POOL-ROW-IDLES @ {: v:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW p POOL-ROW-IDLES !
   p POOL-ROW-LIVE @ v VEC:COUNT - p POOL-ROW-LIVE !
   p UNLOCK
   v VEC:COUNT 0 ?do
      v i VEC:AT @ dup TASK:SELF-N ADOPT >CONNECTION CLOSE
   loop
   v VEC:DELETE
   p DEPART ;

;package
