\ task.f - checked CPU tasking over pthread, package TASK: an xt runs on its own
\ thread, TCB, data stack and TASK:+USER region. THE MAIN THREAD COMPILES; TASKS
\ RUN COMPILED CODE. A definition, `allot`, `,`, `c,`, `align`, an
\ interpret-mode string literal that keeps its text, `evaluate`, a load and the
\ package keywords run on the main thread while tasks are live, and exit $4F on
\ a thread whose DATA holds a TCB in TASK-TCB-CELL: a task or a callback.
\ While TASKS-LIVE-CELL (the main region's count of live tasks) is
\ nonzero, an engine rollback retires records instead of lowering the counts and
\ keeps every cursor: lowering would free code a task may be running and records
\ it may reference. A task's DBASE, NDICT and CP are registers loaded
\ from its TCB as it starts, so a definition main has in progress is out of its
\ reach. A word main finishes later reaches a task only as an xt through a
\ channel that orders (a queue, an atomic cell, `is` on a defer):
\ main flushes the code before the xt exists, and each indirect entry
\ (`execute`, the catch family, a defer, a task's or a callback's start) runs
\ an ISB first, the first three only for an xt at or above its CP. Records
\ and defer cells change only by single aligned stores (`is`, a record's flags
\ or wordlist), so a task reads one old or new. A
\ `does>` given to a created word or a patch32 rewrites an instruction in
\ place: one a task is executing is outside the architecture's guarantee and
\ is not fenced.
\ LOOKUPS. A task's `search-wl`, `scope-find` and name lookups scan the records
\ below its NDICT linearly: its region's HIDXP-CELL stays 0, since only main's
\ appends build the hash index, so main's in-place compaction of the index
\ never meets a task's probe; every probe on main bounds each slot's index by
\ NDICT. A word published after a task started is not found by name in it. A
\ rollback while tasks are live retires each record, a package record included,
\ by one store of its wordlist cell, so a lookup that began before the store
\ finds only words whose code is kept.
\ TASK:NEW defines nothing. Task-local storage: a band in src/habu/layout.f for
\ a module the engine bakes, else TASK:+USER and TASK:+USERS variables.
\ STORAGE CLASS. TASK-LOCAL: REJECTION's block. PROCESS-WIDE: semaphore pool,
\ AT-EXIT entries, TCB chain and pool, callback entries; a CAS per move.
\
\ CLEANUPS. A registration is declared when the main thread makes it on a
\ defined task that is EMPTY, and a program carries its entry. Every other is a
\ run registration, whose entry is this process's, so a program is the same
\ whatever order its load's tasks registered in. A task's cleanups are two
\ chains of entries, the run ones and the declared ones. Each quotation is
\ stored AS a quotation into storage declared to hold one: the checker's
\ proven-quotation store, never a cell cast back to code. An entry's link holds
\ the next entry of its chain plus one, and TCB.EXIT-RUN and TCB.EXIT-SLOT the
\ head entry of the run and the declared chain plus one; zero ends a chain or
\ means no cleanup. An entry belongs to one (task, quotation) pair until
\ TASK:FREE gives the task back: a registration serves later activations and a
\ quotation held in either chain never gets a second entry, so a defined task's
\ entries cannot leak. A declared registration of a quotation a run entry holds
\ takes a table entry while the table has room, and the run entry keeps its link
\ with the empty quotation. An entry's owed mark, 1 or 0, says its cleanup is
\ owed a run in this task's ending; every change to an entry or its mark is made
\ under TASK-EXIT-LOCK. AT-EXIT of a quotation marks its entry owed, taking an
\ entry when it has none. The cleanups run in the task's own thread, after the
\ body has returned or its throw has been recorded. The ending marks every entry
\ of both chains owed, then clears the mark of the first owed entry and runs it,
\ until none is owed: the run entries come first, newest first, then the
\ declared ones, newest first. A cleanup registered while they run runs in this
\ ending, one registered again after it ran runs again, and a registration runs
\ once. Every one of them runs, whatever the ones before it did. TASK:FREE
\ leaves each entry it frees not owed.
\
\ CALLBACK ENTRIES. The engine's thunk claims an entry before it reads the
\ region, so a region stays mapped while an entry names it: TASK-END, the only
\ word that releases a named region, drops its entries first. A call that
\ meets BUSY waits in the thunk, so a mover holds BUSY only for steps that
\ call, wait on and throw nothing: every entry word hands its entries back
\ before it throws. A declaration grows the entry table before a task can run.
\ No C entry embeds an entry's address: the main region's CB-BINDINGS publishes the
\ current base for the thunk on every call.
\
\ HALT UNWIND. A halted task starts its unwind once, from PAUSE or from a
\ scope's end (TASK:HALT-UNWIND): the stop mark goes first, so every cleanup the
\ unwind runs and the AT-EXIT chain may pause and only yield. With
\ HALT-UNWIND-CELL set, `n halt-throw` runs each finally around it, innermost
\ first, and rethrows past every other catch, so no code after a catch observes
\ the halt and a body that swallows errors still ends. halt-throw carries n, 0
\ for PAUSE, to the task's root unchanged: the halt is not a body error.
\ TASK-RUN's catch takes n, or a code a cleanup threw during the unwind, or,
\ when the halt began inside a cleanup, the body's error that cleanup ran for.

s" src/lib/error.f" required
s" src/lib/memory.f" required
require src/lib/arena.f
s" src/lib/ffi-abi.f" required
require src/lib/os-task.f
require src/core/exit-status.f
s" src/lib/adt/result.f" required
require src/habu/data-floor.f
require src/habu/task-abi.f
require src/habu/stack-abi.f
require src/habu/boot-cells.f
require src/habu/layout.f
require src/core/layout-buffer.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/pool.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/time.f
require src/lib/fs.f

package TASK
public

\ The address of a semaphore record, nominal so a TASK:FACILITY (the same
\ machine shape) cannot reach TASK:WAIT-SEM.
NEWTYPE sem ^n

\ struct timespec on an LP64 host
STRUCTURE timespec DERIVE addr FIELD sec n FIELD nsec n ;STRUCTURE

: PTHREAD-ENTRY ( -- n ) task-entry ;

private
EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell!
EXPORT BOOT:ptr-cell-mark
EXPORT BOOT:cell-mark-room
EXPORT CHECK:INTRINSIC
EXPORT POINTER-STORAGE:SCRATCH-CELLS
EXPORT CHECK:INTRINSIC-TOP-ONLY
EXPORT STR:SB-RELEASE
EXPORT ARENA:RELEASE-SPARE
EXPORT FS:RELEASE-ANSWERS

using TASK-ABI

\ Both converters stay private: no caller mints a handle over its own memory or
\ projects one back to an address.
CAST: >SEM ( ^n -- sem )
CAST: SEM-REC ( sem -- ^n )

$10000 constant TASK-MIN-STACK
$10000 constant TASK-REGION-BYTES

BEGIN-STRUCTURE TASK-FACILITY-SIZE
   dup constant TASK-FACILITY-OWNER-OFF
   CELL +FIELD FACILITY.OWNER
   dup constant TASK-FACILITY-MUTEX-OFF
   OS-TASK:LOCK-BYTES +FIELD FACILITY.MUTEX
END-STRUCTURE
TASK-FACILITY-SIZE constant TASK-FACILITY-BYTES

$7FFFFFFF constant TASK-SEM-MAX          \ SEM_VALUE_MAX

TASK-ABI:EMPTY constant TASK-EMPTY
TASK-ABI:CONSTRUCTED constant TASK-CONSTRUCTED
TASK-ABI:RUNNING constant TASK-RUNNING
TASK-ABI:DONE constant TASK-DONE
TASK-ABI:HALT-REQ constant TASK-HALT-REQ

TASK-ABI:TCB-BYTES constant TASK-TCB-BYTES

\ Each thread's user area is counted down from its end, whose address the
\ thread's AREA-CELL holds: REJECTION's block ends it, FS's path block lies
\ under that, Windows OS-FILE's block under that, then the cell keeping the
\ end code's text, TASK-END-TEXT-K bytes below the end, then each variable.
\ TASK-USER-NEXT is the distance below the end of the lowest byte claimed.
\ Variables of LITTLE bytes or less fill pages of their own, the first the rest
\ of that cell's page; LITTLE-NEXT is the newest one's distance. Among large
\ ones, a task that writes a few would keep a page resident for each.
REJECTION:BLOCK-BYTES FS-PATH-ABI:BYTES + OS-FILE-ABI:BYTES +
CELL 1 - + CELL negate and CELL + constant TASK-END-TEXT-K
64 constant LITTLE
4096 constant LITTLE-PAGE
: PAGE-UP ( n -- n ) LITTLE-PAGE 1 - + LITTLE-PAGE negate and ;
variable LITTLE-NEXT
TASK-END-TEXT-K LITTLE-NEXT !
variable TASK-USER-NEXT
TASK-END-TEXT-K PAGE-UP TASK-USER-NEXT !

\ The link lowers an image's dictionary ceiling under main's area by the cell
\ NEXT-CELL names, a store declared a DATA pointer so a build records it.
: USER-NEXT-PUBLISH ( -- )
   TASK-USER-NEXT BYTE-VIEW CELL-VIEW
   data-base USER-BAND:NEXT-CELL + 0 ptr-field ptr-cell! ;
USER-NEXT-PUBLISH

\ The band is this file's run of each region's header, with no engine cell.
USER-BAND:START constant TASK-USER-BASE
\ PAUSE precedes +USER's definer, so its one depth cell is the band's first
\ cell, not a variable.
TASK-USER-BASE constant TASK-DEFER-OFF

: TASK-DEFER-DEPTH ( -- ^n )
   data-base TASK-DEFER-OFF + ;

: TASK-DEFER-ENTER ( -- )
   1 TASK-DEFER-DEPTH +! ;

: TASK-DEFER-LEAVE ( -- )
   -1 TASK-DEFER-DEPTH +! ;

: TASK-NULL ( -- ^n )
   NULL-PTR CELL-VIEW ;

\ An address this module keeps as a number, such as a TCB.
CAST: TASK-N>PTR ( n -- ^n )

CAST: TASK-CELL>PTR-SLOT ( ^n -- ^^n )

\ TCB.XT and an AT-EXIT entry's EXIT-QT hold [ -- ] in every store and load, and
\ TCB.USER-XT-CELL does for a run TASK-RUNNER enters.
CAST: TASK-CELL>XT-SLOT ( ^n -- ^[ -- ] )

\ A run TASK-RUNNER-ARG enters holds [ ^x -- ] in TCB.USER-XT-CELL and its ^x in
\ TCB.ARG-CELL, stored by the one ACTIVATE-WITH that chose that runner.
CAST: TASK-CELL>ARG ( ^n -- ^^x )
CAST: TASK-CELL>ARG-SLOT ( ^n -- ^[ ^x -- ] )

: TCB.XT ( ^n -- ^[ -- ] )
   TCB.XT-CELL TASK-CELL>XT-SLOT ;

: TCB.USER-XT ( ^n -- ^[ -- ] )
   TCB.USER-XT-CELL TASK-CELL>XT-SLOT ;

: TCB.ARG ( ^n -- ^^x )
   TCB.ARG-CELL TASK-CELL>ARG ;

: TCB.ARG-XT ( ^n -- ^[ ^x -- ] )
   TCB.USER-XT-CELL TASK-CELL>ARG-SLOT ;

\ Sets the host errno FS:ERRNO answers after an E-TASK-THREAD, 0 when the
\ rejected call gave none.
: TASK-CAUSE! ( n -- )
   data-base FS-ABI:ERRNO-OFF + ! ;

\ For an OS-TASK answer: 0, else the errno, or -1 when the host gave none.
: TASK-RC0 ( n -- )
   dup 0= if drop exit then
   0 max TASK-CAUSE! E-TASK-THREAD throw ;

\ For an OS-TASK answer that fails only when its primitive is broken, which no
\ caller can recover from: the process ends, naming what failed.
: DIE-RC0 ( n str -- ) {: rc:n why:str :}
   rc 0= if exit then
   rc why OS-TASK:DIE-ERRNO ;

: TASK-CHECK-SIZE ( n -- )
   dup TASK-MIN-STACK < if E-TASK-SIZE throw then
   drop ;

\ Owners read the status cell while the worker moves it, so this is an acquire
\ load. The entry's STLR release-stores DONE, so an owner that polls DONE?
\ sees every write the body made before it ended.
: TASK-STATE@ ( ^n -- n )
   TCB.STATUS atomic@ ;

\ Owner-only: PREPARE and TASK-START store before pthread_create orders the store
\ into the thread. A worker publishes DONE, and a release EMPTY, with a release
\ store.
: TASK-STATE! ( n ^n -- )
   TCB.STATUS ! ;

: TASK-THROW@ ( ^n -- n )
   TCB.THROW @ ;

: TASK-THROW! ( n ^n -- )
   TCB.THROW ! ;

: TASK-SELF ( -- ^n )
   data-base TASK-TCB-CELL + @ TASK-N>PTR ;

: TASK-SELF-N ( -- n )
   data-base TASK-TCB-CELL + @ ;

CAST: >END-TEXT-CELL ( ^n -- ^nullable<VEC:vector<u8>> )

\ REASON:KEEP's copy of the text the task's end code's throw stated; the region
\ holds it, so it lasts until TASK-RELEASE-MEM. The task's area ends at its
\ region's end.
: END-TEXT-CELL ( ^n -- ^nullable<VEC:vector<u8>> ) {: tcb:^ :}
   tcb TCB.REGION @ tcb TCB.REGION-U @ + TASK-END-TEXT-K -
   >END-TEXT-CELL ;

\ Records n, a code just caught, as the task's end code with its text.
: END-CODE! ( n -- ) {: code:n :}
   code REASON:KEEP {: t :}
   TASK-SELF {: self:^ :}
   code self TASK-THROW!
   t self END-TEXT-CELL ! ;

\ The end code's kept text, empty when it kept none.
: END-TEXT$ ( ^n -- str )
   END-TEXT-CELL @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;

\ The end code as data, thrown with its kept text under a catch, so that the
\ joiner's REASON:TEXT$ of it answers that text as after any catch.
: END-ERR ( ^n -- n ) {: tcb:^ :}
   tcb TASK-THROW@ {: code:n :}
   tcb END-TEXT$ {: t:str :}
   [: t code REASON:THROW ;] catch ;

\ The main region, whichever task asks: DATA is mapped at the fixed DATA-VA.
\ A cross build's process is not mapped there, so the word is the target's.
target
: MAIN-BASE ( -- ^n )
   DATA-VA TASK-N>PTR ;
host

: SEM>N ( sem -- n )
   SEM-REC FFI:>CELL ;

: SEM-GUARD ( sem -- ^n )
   SEM-REC SEM-GUARD-OFF + ;

: SEM-OBJ ( sem -- ^u8 )
   SEM-REC BYTE-VIEW SEM-OBJ-OFF + ;

\ The guard cell holds the record's OWN
\ address exactly while the POSIX object behind it is live.
: SEM-LIVE? ( sem -- bool ) {: s:sem :}
   s SEM-GUARD atomic@ s SEM>N = ;

: SEM-COUNT-CHECK ( n -- ) {: value:n :}
   value 0 < value TASK-SEM-MAX > or if E-TASK-SEM-COUNT throw then ;

: SEM-INIT ( n sem -- ) {: value:n s:sem :}
   value SEM-COUNT-CHECK
   s SEM-LIVE? if E-TASK-SEM-STATE throw then
   s SEM-OBJ value OS-TASK:SEM-INIT TASK-RC0
   s SEM>N s SEM-GUARD atomic! ;

\ POSIX leaves destroying a semaphore that still has blocked waiters undefined,
\ so the caller drains its waiters first.
: SEM-DESTROY ( sem -- ) {: s:sem :}
   s SEM-LIVE? 0= if exit then
   0 s SEM-GUARD atomic!
   s SEM-OBJ OS-TASK:SEM-DESTROY
   s" task: destroying a semaphore failed" DIE-RC0 ;

\ Observes no TASK:HALT until signalled.
: SEM-WAIT ( sem -- )
   SEM-OBJ OS-TASK:SEM-WAIT
   s" task: waiting on a semaphore failed" DIE-RC0 ;

\ A post past SEM_VALUE_MAX ends the process.
: SEM-SIGNAL ( sem -- )
   SEM-OBJ OS-TASK:SEM-POST
   s" task: posting a semaphore failed" DIE-RC0 ;

\ True when it took a count.
: SEM-TRY-WAIT ( sem -- bool )
   SEM-OBJ OS-TASK:SEM-TRY-WAIT ;

\ ---- the semaphore pool ------------------------------------------------------

: TASK-ZERO-CELLS, ( n -- )
   0 ?do 0 , loop ;

\ An entry's record comes first, so the entry's address is its handle's.
STRUCTURE sem-entry DERIVE addr
   BUFFER rec SEMAPHORE-BYTES
   FIELD live n
;STRUCTURE

\ An entry stays HELD, shared by its semaphore's tasks, from SEM-NEW to
\ SEM-FREE.
TYPED-VARIABLE SEMS POOL:pool<sem-entry> SCRATCH-ONLY

CAST: SEM>ENTRY ( sem -- ^sem-entry )

: SEM-NEW ( -- sem )
   SEMS [type] sem-entry POOL:CLAIM {: n:n :}
   SEMS n POOL:AT {: r:^sem-entry :}
   1 r SEM-ENTRY-LIVE !
   r BYTE-VIEW CELL-VIEW >SEM ;

\ The caller has ended its waiters. The live cell's atomic-cas lets one free
\ of a record destroy it and give it back, before a next owner can claim it.
: SEM-FREE ( sem -- ) {: s:sem :}
   s SEM>ENTRY {: r:^sem-entry :}
   SEMS r POOL:NUMBER-OF {: n:n :}
   n 0= if E-TASK-SEM-POOL throw then
   1 0 r SEM-ENTRY-LIVE atomic-cas 1 <> if E-TASK-SEM-POOL throw then
   [: s SEM-DESTROY ;] [: SEMS n POOL:RELEASE ;] finally ;

: TASK-PARK-SEM ( ^n -- sem )
   TCB.PARK >SEM ;

\ ---- the park ----------------------------------------------------------------
\ THE HINT CELL IS A MACHINE (spec/TaskPark.tla): TCB.HINT beside a task's park,
\ MAIN-HINT beside the main thread's, every move one CAS or store of the cell.
\ It keeps the park's count at most one, so no post can pass SEM_VALUE_MAX.
\   NONE (0)     no park and no hint.
\   OWED (1)     no park, and one hint owed to the owner's first wait.
\   LIVE (2)     the park is live and holds no hint.
\   HINTED (3)   one hint: posted, its post in flight, or taken by a wait that
\                has not cleared it.
\ PARK-HINT, from any task: one CAS setting the hint bit that succeeds whatever
\   it met, answering that state; NONE becomes OWED and LIVE becomes HINTED,
\   which is posted; OWED and HINTED stay. A CAS that met the bit set still
\   stores, so the waker's store of the state it changed is ordered before
\   the owner's next move of the cell: an arm64 CASAL that fails stores
\   nothing and releases nothing.
\ PARK-MAKE, by the park's one maker once it made the semaphore (PARK-CREATE in
\   PREPARE for a task, MAIN-PARK-CREATE in main's first wait): NONE to LIVE by
\   CAS; OWED to HINTED, then one post to the new park.
\ PARK-TAKE, by the owner once a wait took the count: HINTED to LIVE by CAS,
\   before the caller re-checks its state. A wait that took nothing leaves
\   the cell.
\ MAIN-PARK-FORGET, in a forked child before any other thread: any to NONE.
\ HINTS-SETTLE, in a forked child before any other thread, except on macOS,
\   where fork copies no Mach port: a task's HINTED to LIVE where its park
\   holds no count, since no post of the parent's lands.
0 constant PARK-NONE
1 constant PARK-OWED
2 constant PARK-LIVE
3 constant PARK-HINTED

\ The null TCB's park, scratch: none at start; main's first wait makes it.
create MAIN-PARK-REC SEMAPHORE-BYTES SCRATCH-ALLOT
SCRATCH-VARIABLE MAIN-HINT

: MAIN-PARK ( -- sem )
   MAIN-PARK-REC CELL-VIEW >SEM ;

\ One try at setting the bit: the state met, or -1 when the cell moved first.
: HINT-TRY ( ^n -- n ) {: c:^ :}
   c atomic@ {: v:n :}
   v v PARK-OWED or c atomic-cas v = if v exit then
   -1 ;

: PARK-HINT ( sem ^n -- ) {: s:sem c:^ :}
   begin c HINT-TRY dup -1 = while drop repeat
   PARK-LIVE = if s SEM-SIGNAL then ;

\ Only the maker leaves OWED, so the store after a CAS that met OWED finds
\ OWED still there. Only the main thread makes main's park: PARK-SELF makes it
\ only where TASK-SELF-N is 0, and another thread entering a callback bound to
\ the main region dies in the thunk (CB-OWNER-BUSY, CB-NO-FRAME; the
\ ffi-callback suite's sleeping and outside cases).
: PARK-MAKE ( sem ^n -- ) {: s:sem c:^ :}
   PARK-NONE PARK-LIVE c atomic-cas PARK-OWED = if
      PARK-HINTED c atomic!
      s SEM-SIGNAL
   then ;

: PARK-TAKE ( ^n -- )
   PARK-HINTED PARK-LIVE rot atomic-cas drop ;

\ The park outlives every release of its TCB, TASK:FREE included, since a post
\ from any thread may land after a KILL, JOIN or TASK-START; no waker meets NONE.
: PARK-CREATE ( ^n -- ) {: tcb:^ :}
   tcb TASK-PARK-SEM SEM-LIVE? if exit then
   0 tcb TASK-PARK-SEM SEM-INIT
   tcb TASK-PARK-SEM tcb TCB.HINT PARK-MAKE ;

\ Takes a hint the last run left, as a wait does; a post still in flight stays
\ the one stale hint the new run's first wait absorbs.
: PARK-DRAIN ( ^n -- ) {: tcb:^ :}
   tcb TASK-PARK-SEM SEM-TRY-WAIT if tcb TCB.HINT PARK-TAKE then ;

\ The main thread's TCB.QUEUE, scratch, so a program starts with no queue.
SCRATCH-VARIABLE MAIN-QUEUE

\ A forked child forgets the parent's park, never destroying it (fork does not
\ copy a Darwin port name), and the hints owed to it.
: MAIN-PARK-FORGET ( -- )
   0 MAIN-PARK SEM-GUARD atomic!
   PARK-NONE MAIN-HINT atomic! ;

\ Main's park, made by its first wait. No caller of a wait can act on a host
\ that refuses one, so the process ends, naming the failure.
: MAIN-PARK-CREATE ( -- )
   MAIN-PARK SEM-OBJ 0 OS-TASK:SEM-INIT
   s" task: making the main thread's park failed" DIE-RC0
   MAIN-PARK SEM>N MAIN-PARK SEM-GUARD atomic!
   MAIN-PARK MAIN-HINT PARK-MAKE ;

\ The calling task's park and its hint cell. The main thread makes its park
\ here, at its first wait.
: PARK-SELF ( -- sem ^n )
   TASK-SELF-N dup 0= if
      drop
      MAIN-HINT atomic@ PARK-LIVE and 0= if MAIN-PARK-CREATE then
      MAIN-PARK MAIN-HINT exit
   then
   TASK-N>PTR dup TASK-PARK-SEM swap TCB.HINT ;

\ Observes no TASK:HALT until something wakes it, which is why TASK:HALT wakes
\ its target itself.
: TASK-STOP ( -- )
   PARK-SELF {: s:sem c:^ :}
   s SEM-WAIT
   c PARK-TAKE ;

\ A task that ends between the state read and the post keeps its live park:
\ its next run drains that post, or its re-check absorbs it as a stale hint.
: TASK-WAKE ( ^n -- ) {: tcb:^ :}
   tcb FFI:>CELL 0= if MAIN-PARK MAIN-HINT PARK-HINT exit then
   \ Orders the waker's stores before the status read, which a start races.
   fence
   tcb TASK-STATE@ {: st:n :}
   st TASK-RUNNING <> st TASK-HALT-REQ <> and if exit then
   tcb TASK-PARK-SEM tcb TCB.HINT PARK-HINT ;

\ ---- the task's queue --------------------------------------------------------
\ THE QUEUE CELL IS A MACHINE (spec/TaskQueue.tla): TCB.QUEUE for a task,
\ MAIN-QUEUE for the main thread, every move one CAS or store of the cell.
\   EMPTY (0)    no queue and no wake owed.
\   WOKEN (-1)   no queue, and one wake owed to the owner's next wait on it. No
\                queue equals it: OS-TASK:QUEUE-OPEN's Linux pair of
\                descriptors and its Windows event HANDLE are never -1.
\   MADE (q)     the queue OS-TASK:QUEUE-OPEN made.
\ CELL-WAKE, from any task: a CAS retried until one stores, answering the state
\   it met; EMPTY becomes WOKEN, WOKEN stays, MADE stays and is posted.
\   It stores even what it met, so it releases the waker's earlier stores, as
\   PARK-HINT's CAS does (the park's header).
\ QUEUE-MAKE, only by the owner: EMPTY to MADE by CAS; WOKEN to MADE, then one
\   post to the new queue before the owner can wait on it.
\ QUEUE-RELEASE, once the owner's thread is joined: WOKEN to EMPTY; MADE to
\   EMPTY, then the close once no QUEUE-WAKE is counted in WAKERS.
\ QUEUES-FORGET, in a forked child before any other thread: any to EMPTY.
\ OWN-QUEUE answers 0, no queue, for EMPTY and WOKEN.
\ A waker whose CAS comes after the release's read or store of EMPTY moves the
\ cell to WOKEN. WOKEN holds nothing, so TASK:FREE and TCB-CLEAR, which keep
\ the cell, leak and free nothing; the record's next run posts that wake at its
\ first QUEUE, the one stale wake QUEUE's waits already allow. macOS opens no
\ queue and wakes none: its cell stays EMPTY.

-1 constant QUEUE-WOKEN

: QUEUE-SELF ( -- ^n )
   TASK-SELF-N 0= if MAIN-QUEUE exit then
   TASK-SELF TCB.QUEUE ;

: QUEUE-MADE? ( n -- bool )
   dup 0<> swap QUEUE-WOKEN <> and ;

\ Posts a queue the cell held; EMPTY and WOKEN have none, and answer 0.
: QUEUE-POST ( n -- n )
   dup QUEUE-MADE? 0= if drop 0 exit then
   OS-TASK:QUEUE-WAKE ;

: WAKE-RC0 ( n -- )
   s" task: waking a queue failed" DIE-RC0 ;

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
\ Only the owner leaves WOKEN while it runs, so the store after a CAS that met
\ WOKEN finds WOKEN still there.
: QUEUE-MAKE ( ^n -- n ) {: c:^ :}
   OS-TASK:QUEUE-OPEN {: q:n :}
   0 q c atomic-cas QUEUE-WOKEN = if
      q c atomic!
      q OS-TASK:QUEUE-WAKE WAKE-RC0
   then q ;

\ One try at the CAS: the state met, and whether the cell still held it.
: WAKE-TRY ( ^n -- n bool ) {: c:^ :}
   c atomic@ {: v:n :}
   v v dup 0= if drop QUEUE-WOKEN then c atomic-cas v = v swap ;

: CELL-WAKE ( ^n -- n ) {: c:^ :}
   begin c WAKE-TRY 0= while drop repeat
   QUEUE-POST ;

public

\ The calling task's queue: on Linux its epoll descriptor, its wake eventfd
\ registered under event data 0; on Windows its wake event. TASK:JOIN,
\ TASK:KILL or the next activation closes it; a wait may see one stale wake.
: QUEUE ( -- n )
   QUEUE-SELF {: c:^ :}
   c atomic@ dup QUEUE-MADE? 0= if drop c QUEUE-MAKE then
   $FFFFFFFF and ;

private
[then]
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or 0= [if]
: CELL-WAKE ( ^n -- n )
   atomic@ QUEUE-POST ;
[then]

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if] public [then]

\ Ends the named task's wait on its queue, or its next; the null TCB is the main
\ thread. Counted in WAKERS from before its CAS of the cell until after its
\ post, so QUEUE-RELEASE closes no queue a post may still reach.
: QUEUE-WAKE ( ^n -- ) {: tcb:^ :}
   tcb FFI:>CELL 0= if MAIN-QUEUE CELL-WAKE WAKE-RC0 exit then
   1 tcb TCB.WAKERS atomic-add drop
   tcb TCB.QUEUE CELL-WAKE
   -1 tcb TCB.WAKERS atomic-add drop
   WAKE-RC0 ;

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if] private [then]

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
\ Runs once the owner's thread is joined. atomic! then atomic@ are not
\ reordered, so a waker counted after the read of WAKERS meets EMPTY or WOKEN,
\ never the queue, and leaves at most WOKEN, which holds nothing to close.
: QUEUE-RELEASE ( ^n -- ) {: tcb:^ :}
   tcb TCB.QUEUE atomic@ {: q:n :}
   q 0= if exit then
   0 tcb TCB.QUEUE atomic!
   q QUEUE-WOKEN = if exit then
   begin tcb TCB.WAKERS atomic@ 0<> while
      OS-TASK:YIELD
   repeat
   q OS-TASK:QUEUE-CLOSE ;
[then]
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or 0= [if]
: QUEUE-RELEASE ( ^n -- )
   drop ;
[then]

\ ---- the task's outcome ------------------------------------------------------
\ The outcome lives in the TCB, which outlives the thread and its memory, so
\ the answer survives the join's release, as TASK:THROW@ does after TASK:KILL.

\ THE RUN ENTRIES GROW WITH THE TASKS THAT USE THEM. The first
\ TASK-EXIT-TABLE-N entries are this package's storage, for declared
\ registrations: TASK-EXIT-QT and TASK-EXIT-LINK, which a program carries, and
\ TASK-EXIT-OWED, scratch. Index TASK-EXIT-TABLE-N + k is entry number k of the
\ pool RUN-ENTRIES. A declared registration past the table takes a run entry,
\ runs as one, and no program carries it (EXIT-SPILL). The table and the entries
\ never move while the process runs, so an index a chain holds stays valid under
\ a reader.
$80 constant TASK-EXIT-TABLE-N
TASK-EXIT-TABLE-N TYPED-BUFFER TASK-EXIT-QT [ -- ]
create TASK-EXIT-LINK TASK-EXIT-TABLE-N TASK-ZERO-CELLS,
create TASK-EXIT-OWED TASK-EXIT-TABLE-N cells SCRATCH-ALLOT
\ The table entries handed out.
variable TASK-EXIT-N
create TASK-EXIT-LOCK OS-TASK:LOCK-BYTES SCRATCH-ALLOT
\ A run entry's address once one serves a declared registration, else 0: an
\ address cell, so the linker rejects a file whose top level left one here.
variable EXIT-SPILL   EXIT-SPILL ptr-cell-mark

STRUCTURE run-entry DERIVE addr
   FIELD qt [ -- ]
   FIELD link n
   FIELD owed n
;STRUCTURE

TYPED-VARIABLE RUN-ENTRIES POOL:pool<run-entry> SCRATCH-ONLY

\ The one cell a registration compares against. The checker rejects `=` on two
\ quotations (E-MISMATCH, "expected n n actual [ -- ] [ -- ]"), but a quotation
\ in declared storage reads as a cell through the views, and the same `['] W`
\ stored twice reads the same cell.
TYPED-VARIABLE TASK-EXIT-SCRATCH [ -- ] SCRATCH-ONLY

: TASK-DONE-SEM ( ^n -- sem )
   TCB.DONE >SEM ;

\ Created with the task and destroyed with its memory: a task never activated has nothing to signal, and a released task's record is gone
\ before the next PREPARE opens a fresh one.
: DONE-INIT ( ^n -- ) {: tcb:^ :}
   0 tcb TASK-DONE-SEM SEM-INIT ;

: DONE-DESTROY ( ^n -- ) {: tcb:^ :}
   tcb TASK-DONE-SEM SEM-DESTROY ;

: TASK-RESULT? ( ^n -- bool )
   TCB.RESULT-SET atomic@ 0 <> ;

\ The answer is single-assignment: the flag moves 0 -> 1 in one step and the
\ first call wins, so neither a second call nor the task's own cleanup can
\ replace a result the body already gave. A thread with no TCB has no task to
\ answer for and is rejected rather than writing into somebody's storage.
: TASK-RETURN ( n -- ) {: value:n :}
   TASK-SELF-N 0= if E-TASK-STATE throw then
   TASK-SELF {: self:^ :}
   0 1 self TCB.RESULT-SET atomic-cas 0 <> if E-TASK-STATE throw then
   value self TCB.RESULT ! ;

\ Cleared by TASK-START, so a reactivated task answers for its new run alone.
: TASK-OUTCOME-RESET ( ^n -- ) {: tcb:^ :}
   0 tcb TCB.RESULT !
   0 tcb TCB.RESULT-SET atomic!
   0 tcb TCB.RELEASER atomic! ;

\ The heads of the task's run and declared chains, read and written under
\ TASK-EXIT-LOCK, which orders a head and its entries, but by TCB-CLEAR, where
\ no other task reaches the record.
: EXIT-HEADS ( ^n -- n n ) {: tcb:^ :}
   tcb TCB.EXIT-RUN @ tcb TCB.EXIT-SLOT @ ;

\ The head of the entry's chain.
: EXIT-HEAD ( n ^n -- ^n ) {: idx:n tcb:^ :}
   idx TASK-EXIT-TABLE-N < if tcb TCB.EXIT-SLOT else tcb TCB.EXIT-RUN then ;

: EXIT-RUN-ENTRY ( n -- ^run-entry )
   TASK-EXIT-TABLE-N - RUN-ENTRIES swap POOL:AT ;

: TASK-EXIT-LINK-AT ( n -- ^n ) {: idx:n :}
   idx TASK-EXIT-TABLE-N < if TASK-EXIT-LINK CELL-VIEW idx cells + exit then
   idx EXIT-RUN-ENTRY RUN-ENTRY-LINK ;

: EXIT-OWED-AT ( n -- ^n ) {: idx:n :}
   idx TASK-EXIT-TABLE-N < if TASK-EXIT-OWED CELL-VIEW idx cells + exit then
   idx EXIT-RUN-ENTRY RUN-ENTRY-OWED ;

: EXIT-OWE ( n -- )
   1 swap EXIT-OWED-AT ! ;

: EXIT-PAY ( n -- )
   0 swap EXIT-OWED-AT ! ;

: EXIT-OWED? ( n -- bool )
   EXIT-OWED-AT @ 0 <> ;

: EXIT-QT ( n -- ^[ -- ] ) {: idx:n :}
   idx TASK-EXIT-TABLE-N < if idx TASK-EXIT-QT exit then
   idx EXIT-RUN-ENTRY RUN-ENTRY-QT ;

: TASK-EXIT-QT-CELL ( n -- n )
   EXIT-QT BYTE-VIEW CELL-VIEW @ ;

\ Registration, giving entries back, the owed marks and the scratch cell above:
\ TASK-RUN-EXIT reads its chains under it and runs a cleanup outside it.
: TASK-EXIT-LOCK-GET ( -- )
   TASK-EXIT-LOCK BYTE-VIEW OS-TASK:LOCK
   s" task: locking the exit lock failed" DIE-RC0 ;

: TASK-EXIT-UNLOCK ( -- )
   TASK-EXIT-LOCK BYTE-VIEW OS-TASK:UNLOCK
   s" task: unlocking the exit lock failed" DIE-RC0 ;

\ Never under the lock: a claim may map a chunk, which may block or throw.
: EXIT-RUN-CLAIM ( -- n )
   RUN-ENTRIES [type] run-entry POOL:CLAIM ;

\ Gives back run entry number n; 0 is none.
: EXIT-RUN-RELEASE ( n -- )
   dup 0= if drop exit then
   RUN-ENTRIES swap POOL:RELEASE ;

\ The flag is true for a declared registration, n a run entry number
\ EXIT-RUN-CLAIM answered, or 0. The entry the registration takes and true: a
\ table entry while the table has room, else run entry n; false when n is 0.
: TASK-EXIT-NEXT ( n bool -- n bool ) {: run:n declared:bool :}
   declared TASK-EXIT-N @ TASK-EXIT-TABLE-N < and if
      TASK-EXIT-N @ dup 1 + TASK-EXIT-N ! true exit
   then
   run TASK-EXIT-TABLE-N + run 0<> ;

\ The first entry of the chain the test takes, and true; false when it takes
\ none.
: EXIT-CHAIN-FIND ( n [ n -- bool ] -- n bool ) {: q :}
   begin dup 0 <> while
      1 -
      dup q execute if true exit then
      TASK-EXIT-LINK-AT @
   repeat
   false ;

\ EXIT-CHAIN-FIND over the run chain, then the declared one, each given its head.
: EXIT-FIND ( n n [ n -- bool ] -- n bool ) {: run:n declared:n q :}
   run q EXIT-CHAIN-FIND if true exit then
   drop declared q EXIT-CHAIN-FIND ;

: EXIT-WANTED? ( n -- bool )
   TASK-EXIT-QT-CELL TASK-EXIT-SCRATCH BYTE-VIEW CELL-VIEW @ = ;

\ The task's entry that holds the scratch quotation, and true; false when none
\ does.
: TASK-EXIT-HELD ( ^n -- n bool )
   EXIT-HEADS [: EXIT-WANTED? ;] EXIT-FIND ;

\ The run chain's entry that holds the scratch quotation, if any, holds the
\ empty one instead. It stays linked: TASK-RUN-EXIT-ONE reads EXIT-QT outside
\ the lock.
: EXIT-BLANK ( ^n -- )
   TCB.EXIT-RUN @ [: EXIT-WANTED? ;] EXIT-CHAIN-FIND {: idx:n held:bool :}
   held if [: ;] idx EXIT-QT ! then ;

\ The entry serves a registration, declared where the flag is true, and owes it.
: EXIT-SERVE ( n bool -- ) {: idx:n declared:bool :}
   declared idx TASK-EXIT-TABLE-N >= and if
      idx EXIT-RUN-ENTRY PTR>N EXIT-SPILL !
   then
   idx EXIT-OWE ;

\ Gives every entry of a NEW task, all in its run chain, back to RUN-ENTRIES,
\ not owed, for TASK:FREE. The task has ended and been released, so no
\ thread runs the chain; the lock orders this against a registration on any
\ task.
: EXIT-ENTRIES-FREE ( ^n -- ) {: tcb:^ :}
   TASK-EXIT-LOCK-GET
   tcb TCB.EXIT-RUN @
   begin dup 0 <> while
      1 -
      dup EXIT-PAY
      dup TASK-EXIT-LINK-AT @ swap
      TASK-EXIT-TABLE-N - EXIT-RUN-RELEASE
   repeat
   drop
   0 tcb TCB.EXIT-RUN !
   TASK-EXIT-UNLOCK ;

\ A cleanup that throws ends nothing else: its code becomes the task's error when
\ the body left none, and is dropped when the body already failed or an earlier
\ cleanup already threw, so the FIRST failure is the one the join reports.
: TASK-RUN-EXIT-ONE ( n -- )
   EXIT-QT @ catch {: rc:n :}
   rc 0= if exit then
   TASK-SELF TASK-THROW@ 0 <> if exit then
   rc END-CODE! ;

: EXIT-OWE-ALL ( ^n -- ) {: tcb:^ :}
   TASK-EXIT-LOCK-GET
   tcb EXIT-HEADS [: EXIT-OWE false ;] EXIT-FIND 2drop
   TASK-EXIT-UNLOCK ;

\ The task's first entry still owed, its mark cleared, and true; false when no
\ entry is owed.
: EXIT-TAKE ( ^n -- n bool ) {: tcb:^ :}
   TASK-EXIT-LOCK-GET
   tcb EXIT-HEADS [: EXIT-OWED? ;] EXIT-FIND
   dup if over EXIT-PAY then
   TASK-EXIT-UNLOCK ;

: TASK-RUN-EXIT ( -- )
   TASK-SELF {: self:^ :}
   self EXIT-OWE-ALL
   begin self EXIT-TAKE while TASK-RUN-EXIT-ONE repeat
   drop ;


\ The pthread key whose value on a registered thread is that thread's region,
\ plus one; 0 before this process made one.
SCRATCH-VARIABLE CALLER-KEY

: KEY-RC0 ( n -- )
   0 <> if E-TASK-STATE throw then ;


\ The cell is zeroed first, so its 8 bytes read the key at either width.
: KEY-NEW ( ^u8 NUMBER:alloc-byte-len -- n )
   drop {: cell:^ :}
   0 cell CELL-VIEW !
   cell OS-TASK:KEY-NEW KEY-RC0
   cell CELL-VIEW @ ;


: KEY-ENSURE ( -- n )
   CALLER-KEY atomic@ {: held:n :}
   held 0<> if held 1 - exit then
   1 cells MEM:BYTES-ALLOC-LEN [: KEY-NEW ;] MEM:WITH-BYTES {: key:n :}
   0 key 1 + CALLER-KEY atomic-cas {: seen:n :}
   seen 0= if key exit then
   key OS-TASK:KEY-FREE KEY-RC0
   seen 1 - ;


\ Once: a task's thread and the main thread keep one region for life.
: CALLER-REGISTER ( n -- ) {: key:n :}
   key OS-TASK:KEY@ 0<> if exit then
   key data-base FFI:>CELL OS-TASK:KEY! KEY-RC0 ;


\ An entry names the region a C call through its slot enters (CB-BINDING-REGION, 0
\ unbound or bound to the caller's context), who is inside through it
\ (CB-BINDING-OWNER) and the count of region stores. A caller entry's region is 0,
\ so ENTRY-END never matches it.
\ The entries are scratch, so a program starts with every entry unbound and
\ idle.
2 cells constant ENTRY-MOVES-OFF
PERSISTED-PTR-VARIABLE ENTRY-TABLE
variable ENTRY-CAP
variable ENTRY-N

: ENTRY-ALLOC ( n -- ^u8 ) {: size:n :}
   align
   here BYTE-VIEW {: entries:^ :}
   size SCRATCH-ALLOT
   entries ;

: ENTRY-GROW ( -- )
   data-base TASKS-LIVE-CELL + atomic@ 0<> if E-TASK-STATE throw then
   data-base CB-FRAME + @ 0<> if E-TASK-STATE throw then
   ENTRY-TABLE @ {: old:^ :}
   ENTRY-CAP @ {: oldcap:n :}
   oldcap dup 0= if drop 1 else 2 * then {: cap:n :}
   cap CB-BINDING-BYTES * ENTRY-ALLOC {: entries:^ :}
   \ No rollback cuts a grown table.
   DATA-FLOOR:RAISE
   ENTRY-N @ 0 > if old entries ENTRY-N @ CB-BINDING-BYTES * BYTE-COPY then
   entries ENTRY-TABLE !
   cap ENTRY-CAP !
   entries FFI:>CELL data-base CB-BINDINGS + atomic!
   \ No task or callback is running. After publication the former entries are
   \ unreachable, including their per-process region-store counters.
   oldcap CB-BINDING-BYTES * CELL / 0 ?do 0 old i cells + CELL-VIEW ! loop ;

: ENTRY-AT ( n -- ^n )
   CB-BINDING-BYTES * ENTRY-TABLE @ + CELL-VIEW ;

: ENTRY-REGION ( ^n -- ^n )
   CB-BINDING-REGION + ;

: ENTRY-OWNER ( ^n -- ^n )
   CB-BINDING-OWNER + ;

: ENTRY-MOVES ( n -- ^n )
   ENTRY-AT ENTRY-MOVES-OFF + ;

\ Names region r in entry k, then counts the store, each a release store. Every
\ region store goes through here, by a mover that holds the entry BUSY and hands
\ it back only after both.
: ENTRY-NAME! ( n n -- ) {: r:n k:n :}
   r k ENTRY-AT ENTRY-REGION atomic!
   k ENTRY-MOVES atomic@ 1 + k ENTRY-MOVES atomic! ;

: ENTRY-DECLARE ( n -- ) {: k:n :}
   k ENTRY-N @ <> if E-TASK-STATE throw then
   k ENTRY-CAP @ >= if ENTRY-GROW then
   0 k ENTRY-NAME!
   0 k ENTRY-AT ENTRY-OWNER atomic!
   1 ENTRY-N +! ;

: ENTRY-NAMES? ( n n -- bool ) {: k:n reg:n :}
   k ENTRY-AT ENTRY-REGION atomic@ reg = ;

\ Whether the thread a rejected claim saw is inside entry k by region reg. A
\ thread value comes only from that thread's own claim, and the thread entered
\ by the region the entry named then, which nothing moves until it leaves: bind,
\ unbind and another task's end all take the entry from 0, and the thunk only
\ reads the region.
\ Every region store is counted before its mover hands the entry back, and a
\ claim acquires that hand-back, so an unchanged count leaves no store between
\ the one the thread entered by and the one read here: they are the same. The
\ entry alone cannot tell: a thread that left and entered again by another
\ region between the two reads, past a bind that named this region while it
\ held the entry BUSY, reads as inside it. A thread entering again by the same
\ region stores nothing, so the thunk takes no part.
: ENTRY-INSIDE? ( n n n -- bool ) {: k:n reg:n seen:n :}
   k ENTRY-MOVES atomic@ {: before:n :}
   k reg ENTRY-NAMES?
   k ENTRY-AT ENTRY-OWNER atomic@ seen = and
   k ENTRY-MOVES atomic@ before = and ;

\ A task's entries die with it, before its one DONE signal, so a DONE region is
\ never named and no release path has to reject. A thread inside an entry naming
\ the region is a contract breach the process ends on: a foreign thread that
\ entered while this task ran is already dying 106 in the thunk (the context is
\ busy, or outside any foreign call) and never releases the entry. The task's
\ own thread is never inside a callback here - its body returns only after C
\ has, and PAUSE does not end a task while its region holds a callback frame -
\ so for that thread the die is a backstop: an ending beneath C's frames would
\ leave C's call undrained.
\ A rejected claim is not that breach until ENTRY-INSIDE? finds the thread it
\ saw inside by this region: the entry may have moved since the first read, and
\ the thread may have left it and entered again by another. A BUSY entry is held
\ by a mover for a few steps that wait on nothing, so the task yields and reads
\ it again.
: ENTRY-END ( n n -- ) {: k:n reg:n :}
   begin k reg ENTRY-NAMES? while
      0 CB-BINDING-BUSY k ENTRY-AT ENTRY-OWNER atomic-cas {: seen:n :}
      seen 0 = if
         k reg ENTRY-NAMES? if 0 k ENTRY-NAME! then
         0 k ENTRY-AT ENTRY-OWNER atomic!
         exit
      then
      seen CB-BINDING-BUSY = if
         OS-TASK:YIELD
      else
         k reg seen ENTRY-INSIDE? if
            s" task: a callback slot naming the ending task is in flight"
            EXIT-STATUS:CALLBACK die
         then
      then
   repeat ;

: ENTRIES-END ( n -- ) {: reg:n :}
   ENTRY-N @ 0 ?do i reg ENTRY-END loop ;

\ Stop mark first, so a cleanup's PAUSE only yields (TCB-HALT-PENDING?); signal
\ last, so a woken joiner finds cleanups run, outcome final, no entry on its
\ region.
: TASK-END ( -- )
   1 TASK-SELF TCB.STOP !
   TASK-RUN-EXIT
   REASON:RELEASE
   REJECTION:FREE
   data-base FFI:>CELL ENTRIES-END
   TASK-SELF TASK-DONE-SEM SEM-SIGNAL ;

\ No clamp below zero: a negative count is a pairing defect, which must
\ surface as $4F.
: TASK-LIVE+ ( -- )
   1 MAIN-BASE TASKS-LIVE-CELL + atomic-add drop ;

: TASK-LIVE- ( -- )
   -1 MAIN-BASE TASKS-LIVE-CELL + atomic-add drop ;

: TASK-MUNMAP-SPAN ( str -- )
   OS-TASK:UNMAP s" task: unmapping a task's memory failed" DIE-RC0 ;

: DATA-STACK-UNMAP ( ^n -- ) {: tcb:^ :}
   tcb TCB.STACK-U @ 0 <> if
      tcb TCB.STACK @ tcb TCB.STACK-U @ OS-TASK:RELEASE-GUARDED
      TASK-NULL tcb TCB.STACK !
      0 tcb TCB.STACK-U !
   then ;

\ After REGION-RELEASE, which reads the region this unmaps.
: REGION-UNMAP ( ^n -- ) {: tcb:^ :}
   tcb TCB.REGION-U @ 0 <> if
      tcb TCB.REGION @ BYTE-VIEW tcb TCB.REGION-U @ >str TASK-MUNMAP-SPAN
      TASK-NULL tcb TCB.REGION !
      0 tcb TCB.REGION-U !
   then ;

: RETURN-STACK-UNMAP ( ^n -- ) {: tcb:^ :}
   tcb TCB.RSTACK-U @ 0 <> if
      tcb TCB.RSTACK @ tcb TCB.RSTACK-U @ OS-TASK:RELEASE-GUARDED
      TASK-NULL tcb TCB.RSTACK !
      0 tcb TCB.RSTACK-U !
   then ;

: LOOP-STACK-UNMAP ( ^n -- ) {: tcb:^ :}
   tcb TCB.LSTACK-U @ 0 <> if
      tcb TCB.LSTACK @ tcb TCB.LSTACK-U @ OS-TASK:RELEASE-GUARDED
      TASK-NULL tcb TCB.LSTACK !
      0 tcb TCB.LSTACK-U !
   then ;

\ After REGION-RELEASE, which reads the region this unmaps.
: TASK-UNMAP ( ^n -- ) {: tcb:^ :}
   tcb DATA-STACK-UNMAP
   tcb RETURN-STACK-UNMAP
   tcb LOOP-STACK-UNMAP
   tcb REGION-UNMAP ;

\ Frees what the run's region names, its block heap last: that release frees
\ no block still taken.
: REGION-RELEASE ( ^n -- ) {: tcb:^ :}
   tcb TCB.REGION-U @ 0= if exit then
   tcb END-TEXT-CELL @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   tcb TCB.REGION @ {: reg:^ :}
   reg BPWBASE-CELL + 0 ptr-field @ {: tab:^ :}
   tab NULL-PTR <> if tab BYTE-VIEW BLOCK-HEAP:FREE then
   tcb TCB.REGION @ BYTE-VIEW MEM:RELEASE-SCOPES
   tcb TCB.REGION @ BYTE-VIEW RELEASE-SPARE
   tcb TCB.REGION @ BYTE-VIEW SB-RELEASE
   tcb TCB.REGION @ BYTE-VIEW RELEASE-ANSWERS
   tcb TCB.REGION @ BYTE-VIEW BLOCK-HEAP:RELEASE ;

\ Gives a kept region's pages back at its address and length (whole pages,
\ TASK-REGION-TOTAL) through OS-TASK:REMAP, so they read as zero: a second
\ REGION-RELEASE frees nothing and TASK-REGION-INIT starts from what a new
\ region holds. Where the remap fails the record keeps no region: REGION-UNMAP
\ unmaps it and TASK-PREPARE-RESOURCES maps a new one when the record is reused.
: REGION-CLEAR ( ^n -- ) {: tcb:^ :}
   tcb TCB.REGION-U @ 0= if exit then
   tcb TCB.REGION @ BYTE-VIEW tcb TCB.REGION-U @ >str OS-TASK:REMAP 0= if exit then
   tcb REGION-UNMAP ;

\ Gives back a kept stack's pages by OS-TASK:REMAP, answering its code; the
\ guards ALLOC-GUARDED placed around the capacity stay.
: STACK-CLEAR ( ^u8 n -- n ) {: base:^ cap:n :}
   cap 0= if 0 exit then
   base cap >str OS-TASK:REMAP ;

\ A stack whose remap failed is unmapped, and TASK-PREPARE-RESOURCES maps a
\ new one when the record is reused.
: STACKS-CLEAR ( ^n -- ) {: tcb:^ :}
   tcb TCB.STACK @ tcb TCB.STACK-U @ STACK-CLEAR 0<> if tcb DATA-STACK-UNMAP then
   tcb TCB.RSTACK @ tcb TCB.RSTACK-U @ STACK-CLEAR 0<> if tcb RETURN-STACK-UNMAP then
   tcb TCB.LSTACK @ tcb TCB.LSTACK-U @ STACK-CLEAR 0<> if tcb LOOP-STACK-UNMAP then ;

\ ---- every declared TCB ------------------------------------------------------
\ Head and links (TASK-LINK) are declared address cells; none ends. Read
\ unlocked: a live task's rollback keeps what it unlinks; TASK:FREE pools what
\ it frees.
TYPED-VARIABLE TASK-CHAIN nullable<n>

\ The crash handler reads this chain after an instruction fetch faults in a
\ task's guard, where task-local RBP is unavailable, so the head is published in
\ root DATA, declared a DATA pointer so an image remaps it with the window.
: TASK-CHAIN-PUBLISH ( -- )
   TASK-CHAIN BYTE-VIEW CELL-VIEW
   data-base TASK-CHAIN-CELL + 0 ptr-field ptr-cell! ;
TASK-CHAIN-PUBLISH

: TASK-CHAIN@ ( -- nullable<n> )
   TASK-CHAIN @ ;

: TASK-CHAIN! ( nullable<n> -- )
   TASK-CHAIN ! ;

CAST: >TASK-LINK ( ^n -- ^nullable<n> )

\ The link cell sits after the TCB, outside what TASK-ABI declares.
: TASK-LINK ( ^n -- ^nullable<n> )
   TASK-TCB-BYTES + >TASK-LINK ;

\ A TASK:NEW task's record is an entry of TCBS: its TCB, then its claim:
\ CLAIM-FREE, CLAIM-HELD while TASK:NEW has handed it out, CLAIM-FREEING while
\ a TASK:FREE moves it back. POOL never unmaps an entry, so a WAKE or HALT that
\ read a TCB before TASK:FREE still posts a live park. A record keeps its three
\ stacks and its region mapped from task to task, so a process holds their
\ address space for its peak count of TASK:NEW tasks; when its task is released
\ (a join, a kill or a restart), STACKS-CLEAR and REGION-CLEAR give back the
\ pages its run touched, each stack's guards kept, or drop a span whose remap
\ failed. Only STACK-FIT, for another data-stack size, and TASK-REGION-FIT, for
\ a region too small, replace one.
\ TCBS is scratch, so a program starts with an empty pool. The x86-64 crash
\ handler walks TASK-CHAIN only, so a guard-page fetch in a NEW task's stack
\ reaches its generic dump instead of the stack-bounds report.
STRUCTURE tcb-entry DERIVE addr
   BUFFER tcb TASK-TCB-BYTES
   FIELD claim n
;STRUCTURE

TYPED-VARIABLE TCBS POOL:pool<tcb-entry> SCRATCH-ONLY
0 constant CLAIM-FREE
1 constant CLAIM-HELD
2 constant CLAIM-FREEING

CAST: TCB>ENTRY ( ^n -- ^tcb-entry )

: TCB-CLAIM ( ^n -- ^n )
   TCB>ENTRY TCB-ENTRY-CLAIM ;

: TCB-POOLED? ( ^n -- bool )
   TCB>ENTRY TCBS swap POOL:NUMBER-OF 0<> ;

\ AN EMPTY TCB HOLDS NOTHING THIS PROCESS TOOK BUT ITS PARK, WHICH OUTLIVES
\ EVERY RELEASE (PARK-CREATE), AND A POOLED RECORD'S MAPPINGS (TCBS). The five
\ cells cleared last are what the run acquired; clearing them changes no run:
\ TASK-START writes THREAD again, the join writes RET, and TASK-START writes
\ DBASE, NDICT and CP.
: TASK-RELEASE-MEM ( ^n -- ) {: tcb:^ :}
   tcb DONE-DESTROY
   tcb REGION-RELEASE
   tcb TCB-POOLED? if tcb STACKS-CLEAR tcb REGION-CLEAR else tcb TASK-UNMAP then
   0 tcb TCB.THREAD !
   0 tcb TCB.RET !
   0 tcb TCB.DBASE !
   0 tcb TCB.NDICT !
   0 tcb TCB.CP ! ;

: CHAIN-QUEUES-FORGET ( nullable<n> -- )
   MATCH nullable
      none OF ENDOF
      some OF {: tcb:^ :}
         0 tcb TCB.QUEUE !  0 tcb TCB.WAKERS !
         tcb TASK-LINK @ RECURSE
      ENDOF
   ;MATCH ;

\ A fork copies every record's queue cell and wake count; the descriptors it
\ inherits name the parent's instances, and no waker of the parent's runs here.
: QUEUES-FORGET ( -- )
   0 MAIN-QUEUE !
   TASK-CHAIN@ CHAIN-QUEUES-FORGET
   TCBS POOL:BOUNDS ?do
      TCBS i POOL:AT BYTE-VIEW CELL-VIEW
      0 over TCB.QUEUE ! 0 swap TCB.WAKERS !
   loop ;

\ A fork copies every record's hint cell: one a parent's waker set to HINTED
\ just before the fork waits on a post that never lands here.
: HINT-SETTLE ( ^n -- ) {: tcb:^ :}
   tcb TASK-PARK-SEM SEM-LIVE? 0= if exit then
   tcb TCB.HINT atomic@ PARK-HINTED <> if exit then
   tcb TASK-PARK-SEM SEM-TRY-WAIT if tcb TASK-PARK-SEM SEM-SIGNAL exit then
   PARK-LIVE tcb TCB.HINT atomic! ;

: CHAIN-HINTS-SETTLE ( nullable<n> -- )
   MATCH nullable
      none OF ENDOF
      some OF {: tcb:^ :}
         tcb HINT-SETTLE
         tcb TASK-LINK @ RECURSE
      ENDOF
   ;MATCH ;

\ A macOS child settles nothing: fork copies no Mach port, so a try-wait dies.
: HINTS-SETTLE ( -- )
   HB-TARGET-MACOS? if exit then
   TASK-CHAIN@ CHAIN-HINTS-SETTLE
   TCBS POOL:BOUNDS ?do
      TCBS i POOL:AT BYTE-VIEW CELL-VIEW HINT-SETTLE
   loop ;

\ Read with no lock: another thread's activation or release of the task meanwhile
\ only changes which chain the entry joins.
: EXIT-DECLARED? ( ^n -- bool ) {: tcb:^ :}
   TASK-SELF-N 0 <> if false exit then
   tcb TASK-STATE@ TASK-EMPTY <> if false exit then
   tcb TCB-POOLED? 0= ;

\ The ending scans its chains under the lock, so a registration from another
\ thread lands before a scan or after it; one landing after the last scan found
\ no entry owed stays owed for the task's next activation. The lock covers the
\ scratch cell, so two threads registering on one task at once (AIO from the
\ task, the program from its starter) both land.
: TASK-AT-EXIT ( [ -- ] ^n -- ) {: q tcb:^ :}
   tcb EXIT-DECLARED? {: declared:bool :}
   0
   begin
      TASK-EXIT-LOCK-GET
      q TASK-EXIT-SCRATCH !
      declared TASK-EXIT-N @ TASK-EXIT-TABLE-N < and if tcb EXIT-BLANK then
      tcb TASK-EXIT-HELD if
         declared EXIT-SERVE TASK-EXIT-UNLOCK EXIT-RUN-RELEASE exit
      then
      drop
      dup declared TASK-EXIT-NEXT 0=
   while
      2drop TASK-EXIT-UNLOCK EXIT-RUN-CLAIM
   repeat
   nip {: idx:n :}
   q idx EXIT-QT !
   idx declared EXIT-SERVE
   idx tcb EXIT-HEAD {: head:^ :}
   head @ idx TASK-EXIT-LINK-AT !
   idx 1 + head !
   TASK-EXIT-UNLOCK ;

: TASK-COPY-CELL ( ^n ^n n -- )
   {: src:^ dst:^ off:n :}
   src off + @ dst off + ! ;

: TASK-PTR-SLOT ( ^n n -- ^^n )
   + TASK-CELL>PTR-SLOT ;

: TASK-PTR! ( ^n ^n n -- )
   TASK-PTR-SLOT ! ;

: TASK-PTR@ ( ^n n -- ^n )
   TASK-PTR-SLOT @ ;

: TASK-REGION-INIT ( ^n -- ) {: tcb:^ :}
   tcb TCB.REGION @ {: reg:^ :}
   \ The task's variables end at its region's end.
   reg tcb TCB.REGION-U @ + FFI:>CELL reg USER-BAND:AREA-CELL + !
   \ DP-CHECK's bounds: zeroed cells would admit a task's `0 allot`.
   data-base reg BOOT:DP-FLOOR-CELL TASK-COPY-CELL
   data-base reg BOOT:DP-CEILING-CELL TASK-COPY-CELL
   \ The lookups' wids: a zero marker would key package lookups on wid 0, and a
   \ zero types wid is the global one, whose names would then compare exactly.
   data-base reg BOOT:GLOBAL-WL-CELL TASK-COPY-CELL
   data-base reg BOOT:NAMESPACE-WL-CELL TASK-COPY-CELL
   data-base reg BOOT:TYPES-WL-CELL TASK-COPY-CELL
   data-base reg ARGC-CELL TASK-COPY-CELL
   data-base reg ARGV-CELL TASK-COPY-CELL
   data-base reg ENVP-CELL TASK-COPY-CELL
   data-base reg PROGRAM-FILE-CELL TASK-COPY-CELL
   \ The loader's record is the process's.
   data-base reg SRCLOC:SOURCE-CELL TASK-COPY-CELL
   \ So is the compile-reads record.
   data-base reg SRCLOC:READS-CELL TASK-COPY-CELL
   \ And the named roots.
   data-base reg SRCLOC:ROOTS-CELL TASK-COPY-CELL
   \ SCRIPT-ARGV picks the application convention from this cell; a task left
   \ at the region's zero reads the engine's and loses argument 0.
   data-base reg APP-ENTRY:XT-CELL TASK-COPY-CELL
   data-base reg PROVIDED-XT:POLICY-ADMIT-CELL TASK-COPY-CELL
   data-base reg PROVIDED-XT:POLICY-SEAL-CELL TASK-COPY-CELL
   \ A task starts on its creator's devices; device handles and a code
   \ address need no relocation. It is inside no operation: the guard and
   \ active cell start 0.
   data-base reg GENIO-ABI:OUT-CELL TASK-COPY-CELL
   data-base reg GENIO-ABI:IN-CELL TASK-COPY-CELL
   data-base reg GENIO-ABI:WRITE-CELL TASK-COPY-CELL
   0 reg GENIO-ABI:BUSY-CELL + !
   0 reg GENIO-ABI:ACTIVE-CELL + !
   rbase reg RBASE-CELL + !
   data-base reg REGION-ALIAS:DELTA-CELL TASK-COPY-CELL
   \ x86-64 code and arm64's guard records read DBASE from the thread's DATA.
   data-base reg DBASE-CELL TASK-COPY-CELL
   tcb TCB.STACK @ reg STACK-ABI:BASE-CELL TASK-PTR!
   tcb TCB.STACK-U @ reg STACK-ABI:CAP-CELL + !
   tcb TCB.RSTACK @ reg STACK-ABI:RETURN-BASE-CELL TASK-PTR!
   tcb TCB.LSTACK @ reg STACK-ABI:LOOP-BASE-CELL TASK-PTR!
   0 reg RSP-CELL + !
   tcb TCB.LSTACK @ reg LOOPSP-CELL TASK-PTR!
   0 reg HND-CELL + !
   0 reg EVALD-CELL + !
   tcb reg TASK-TCB-CELL TASK-PTR!
   1 reg TASKS-LIVE-CELL + ! ;

: TASK-CONSTRUCTED? ( ^n -- bool )
   TASK-STATE@ TASK-EMPTY <> ;

\ Every stack a task runs on is a guarded mapping, so the requested data-stack
\ size rounds up to whole guard pages.
: TASK-STACK-BYTES ( n -- n ) {: want:n :}
   want STACK-ABI:PAGE-BYTES 1 - + STACK-ABI:PAGE-BYTES negate and ;

: TASK-REGION-TOTAL ( -- n )
   TASK-USER-NEXT @ STACK-ABI:PAGE-BYTES 1 - + STACK-ABI:PAGE-BYTES negate and
   TASK-REGION-BYTES + ;

: TASK-REGION-MAP ( n -- ^n )
   8 / >COUNT MEM-ALLOC-CELLS ;

: STACK-FIT ( ^n -- ) {: tcb:^ :}
   tcb TCB.SIZE @ TASK-STACK-BYTES {: want:n :}
   tcb TCB.STACK-U @ want = if exit then
   tcb DATA-STACK-UNMAP
   want OS-TASK:ALLOC-GUARDED tcb TCB.STACK-U ! tcb TCB.STACK ! ;

\ Maps only what the record lacks (TCBS); TASK-START's TASK-REGION-FIT
\ replaces a kept region too small for the variables defined since.
: TASK-PREPARE-RESOURCES ( ^n -- ) {: tcb:^ :}
   tcb STACK-FIT
   tcb TCB.RSTACK-U @ 0= if
      STACK-ABI:RETURN-BYTES OS-TASK:ALLOC-GUARDED tcb TCB.RSTACK-U ! tcb TCB.RSTACK !
   then
   tcb TCB.LSTACK-U @ 0= if
      STACK-ABI:LOOP-BYTES OS-TASK:ALLOC-GUARDED tcb TCB.LSTACK-U ! tcb TCB.LSTACK !
   then
   tcb TCB.REGION-U @ 0= if
      TASK-REGION-TOTAL dup TASK-REGION-MAP
      tcb TCB.REGION !
      tcb TCB.REGION-U !
   then
   \ A plain store, as TASK-START's: pthread_create orders it into the new thread,
   \ the cell's only writer afterwards (TCB-HALT-PENDING?).
   0 tcb TCB.STOP !
   tcb TASK-REGION-INIT
   tcb PARK-CREATE
   tcb DONE-INIT
   TASK-CONSTRUCTED tcb TASK-STATE! ;

public

\ Every resource above records its owner as soon as it succeeds. A later mmap
\ or semaphore failure leaves the task EMPTY, so no later release owns the
\ partial record; release it here before propagating the original error.
: PREPARE ( ^n -- ) {: tcb:^ :}
   tcb TASK-CONSTRUCTED? if exit then
   tcb TCB.SIZE @ TASK-CHECK-SIZE
   tcb [: dup TASK-PREPARE-RESOURCES ;] catch {: rc:n :}
   drop
   rc 0<> if
      tcb TASK-RELEASE-MEM
      rc throw
   then ;

private

\ No thread is inside a CONSTRUCTED TCB's region and no entry names it.
: TASK-REGION-FIT ( ^n -- ) {: tcb:^ :}
   tcb TCB.REGION-U @ TASK-REGION-BYTES - TASK-USER-NEXT @ >= if exit then
   tcb TCB.REGION @ {: old:^ :}
   tcb TCB.REGION-U @ {: oldu:n :}
   TASK-REGION-TOTAL {: total:n :}
   total TASK-REGION-MAP tcb TCB.REGION !
   total tcb TCB.REGION-U !
   tcb TASK-REGION-INIT
   old BYTE-VIEW MEM:RELEASE-SCOPES
   old BYTE-VIEW BLOCK-HEAP:RELEASE
   old BYTE-VIEW oldu >str TASK-MUNMAP-SPAN ;

\ JOIN, KILL and a restart claim a run before they halt, wait or free. The claim
\ outlasts EMPTY until the next start or TASK:FREE, so no run is released twice.
: RELEASE-CLAIM ( ^n -- ) {: tcb:^ :}
   0 1 tcb TCB.RELEASER atomic-cas 0 <> if E-TASK-JOIN throw then ;

\ A wait that failed released nothing, so the claim goes back: pthread_join
\ rejects a task's KILL of itself, and its owner still has to release it.
: RELEASE-RC0 ( n ^n -- ) {: rc:n tcb:^ :}
   rc 0 <> if 0 tcb TCB.RELEASER atomic! then
   rc TASK-RC0 ;

\ The caller holds the claim. EMPTY is a release store: a TASK:FREE on another
\ thread that reads it clears the record, so TASK-RELEASE-MEM's stores go first.
: TASK-JOIN-RELEASE ( ^n -- ) {: tcb:^ :}
   tcb OS-TASK:THREAD-JOIN tcb RELEASE-RC0
   tcb QUEUE-RELEASE
   TASK-LIVE-
   tcb TASK-RELEASE-MEM
   TASK-EMPTY tcb TCB.STATUS atomic! ;

: TASK-RUN-USER ( -- )
   TASK-SELF TCB.USER-XT @ execute ;

: TASK-RUN-ARG ( -- )
   TASK-SELF dup TCB.ARG @ swap TCB.ARG-XT @ execute ;

\ The task whose body forked this process, 0 when none did. Its thread is the
\ child's first and has no joiner, and its cleanups are the parent's.
SCRATCH-VARIABLE FORKED-BY

\ An uncaught worker throw ends this task only: the code is recorded, the entry
\ marks the task DONE and the other tasks keep running. In a child the task
\ forked it ends the process, as a program's does. A worker `die` is not
\ catchable and exits the process with its own status (Linux uses exit_group).
: TASK-RUN ( [ -- ] -- ) {: body :}
   [: KEY-ENSURE CALLER-REGISTER body execute ;] catch {: code:n :}
   TASK-SELF-N FORKED-BY @ = if
      [: code 0<> if code throw then ;] ERROR:CHILD-TOP
   then
   code 0<> if code END-CODE! then
   TASK-END ;

\ The entries TCB.XT holds: a run of TCB.USER-XT, or of TCB.ARG-XT given TCB.ARG.
: TASK-RUNNER ( -- )
   ['] TASK-RUN-USER TASK-RUN ;

: TASK-RUNNER-ARG ( -- )
   ['] TASK-RUN-ARG TASK-RUN ;

\ A create attempt that failed started no thread, so this takes back what
\ TASK-START published for one: the live count and RUNNING.
: TASK-CREATE-ROLLBACK ( ^n -- ) {: tcb:^ :}
   TASK-LIVE-
   TASK-CONSTRUCTED tcb TASK-STATE! ;

\ The code end a task takes as it goes live, in TASK-START: the lowest code not
\ yet flushed. An immediate word may activate inside an open definition, whose
\ body below CP is patched and flushed only at `;`, after the thread exists,
\ and CP may move back within it. So with a definition pending it is the
\ pending record's body start ([0] of the record PEND-CELL names), and an xt
\ into that body fences.
: LIVE-CP ( -- n )
   data-base PEND-CELL + @ {: pend:n :}
   pend 0= if cp@ else pend TASK-N>PTR @ then ;

\ Runs before a start stores TCB.USER-XT-CELL and TCB.ARG-CELL: a RUNNING or
\ HALT-REQ task may not yet have read them.
: TASK-STARTABLE ( ^n -- ) {: tcb:^ :}
   \ A task started while the checker's replay parks a definition may be live at
   \ the replay's close, which keeps the replay's code inside that definition.
   MAIN-BASE REPLAY-SCOPE:PEND + @ 0<> if E-TASK-STATE throw then
   tcb TASK-STATE@ TASK-RUNNING = if E-TASK-STATE throw then
   tcb TASK-STATE@ TASK-HALT-REQ = if E-TASK-STATE throw then
   tcb TASK-STATE@ TASK-DONE = if
      tcb RELEASE-CLAIM
      tcb TASK-JOIN-RELEASE
   then ;

\ The caller has passed TASK-STARTABLE and stored the cells runner reads.
: TASK-START ( [ -- ] ^n -- ) {: runner tcb:^ :}
   tcb PREPARE
   tcb TASK-REGION-FIT
   \ A task may bind a slot this thread is called back through.
   KEY-ENSURE CALLER-REGISTER
   \ The dictionary the task runs on is taken here, as it goes live, not at
   \ PREPARE: main may still compile between a public PREPARE and this start,
   \ or after a failed create, and the task's NDICT and CP registers, loaded
   \ from these, bound the names it finds and the xts it enters without a fence.
   dbase@ tcb TCB.DBASE !
   ndict@ tcb TCB.NDICT !
   LIVE-CP tcb TCB.CP !
   \ The park outlives this TCB's earlier runs (PARK-CREATE), so it may hold a
   \ hint posted after a run ended or around a create that failed.
   tcb PARK-DRAIN
   runner tcb TCB.XT !
   0 tcb TCB.STOP !
   0 tcb TASK-THROW!
   tcb TASK-OUTCOME-RESET
   \ The state the new thread inherits: this store precedes the create and the
   \ entry adds none of its own, so a HALT in the create window stands.
   TASK-RUNNING tcb TASK-STATE!
   TASK-LIVE+
   \ Every failure of the attempt returns the task to CONSTRUCTED and goes on
   \ with its code: a nonzero return is E-TASK-THREAD, and any other throw comes
   \ before pthread_create runs - the symbol resolves at its first call
   \ (E-FFI-DLSYM) and the arguments are staged and bounds-checked ahead of it.
   \ The caught body hands the TCB back, as checked catch needs a body that
   \ leaves the stack it took.
   tcb [: dup OS-TASK:THREAD-START TASK-RC0 ;] catch nip
   dup 0 <> if tcb TASK-CREATE-ROLLBACK throw then
   drop ;

public

: ACTIVATE ( [ -- ] ^n -- ) {: xt tcb:^ :}
   tcb TASK-STARTABLE
   xt tcb TCB.USER-XT !
   ['] TASK-RUNNER tcb TASK-START ;

\ As ACTIVATE, and the run's quotation takes the ^x on its data stack.
: ACTIVATE-WITH ( ^x [ ^x -- ] ^n -- ) {: x:^ xt tcb:^ :}
   tcb TASK-STARTABLE
   x tcb TCB.ARG !
   xt tcb TCB.ARG-XT !
   ['] TASK-RUNNER-ARG tcb TASK-START ;

private

\ HALT'S REQUEST IS THE STATUS ITSELF: HALT-REQ, which only HALT's CAS writes,
\ over RUNNING. The CAS is a CASAL and TASK-STATE@ an LDAR, so the request and
\ the worker's stop read here are a release/acquire pair. TCB.STOP is the run's
\ own mark that it is ending: HALT-UNWIND sets it before it starts the halt
\ unwind and TASK-END sets it first for every ending, so a cleanup that pauses yields
\ instead of starting a second unwind, and PREPARE and TASK-START clear it before the
\ thread exists. No other thread writes it, so it is a plain cell, and a second
\ HALT racing the exit cannot re-arm it.
: TCB-HALT-PENDING? ( ^n -- bool ) {: tcb:^ :}
   tcb TASK-STATE@ TASK-HALT-REQ = tcb TCB.STOP @ 0= and ;

\ Inside a callback the request stays pending: a throw there would unwind
\ through C's frames, holding the slot it entered through, with C's call never
\ drained. A live marshal frame on the region (CB-FRAME) is that case; the thunk
\ restores the cell as each callback returns, so it reads 0 once C is off the
\ stack. The task ends at its first PAUSE outside a callback and outside a
\ DEFER-ENTER section, so a HALT or KILL of a task parked in a callback takes
\ effect after C returns. A body that must answer sooner reads TASK:HALTED?.
: IN-CALLBACK? ( -- bool )
   data-base CB-FRAME + @ 0 <> ;

\ Whether this task's pending halt is served here: HALT-UNWIND's test, which
\ TASK:HALT-DUE? answers.
: TCB-HALT-DUE? ( ^n -- bool ) {: tcb:^ :}
   tcb TCB-HALT-PENDING? IN-CALLBACK? 0= and TASK-DEFER-DEPTH @ 0= and ;

public

\ Serves this task's pending TASK:HALT here, carrying n, where PAUSE would: in a
\ task whose run a TASK:HALT has reached and has not yet begun to unwind,
\ outside a callback and outside DEFER-ENTER, it unwinds as PAUSE's halt does
\ but delivers n to the task's root, so THROW@ and JOIN answer n even when a
\ cleanup throws; 0 delivers what PAUSE does. Anywhere else it
\ drops n and returns. A scope that ends while a halt is pending uses it to
\ keep its own selected error as the task's.
: HALT-UNWIND ( n -- ) {: rc:n :}
   TASK-SELF-N dup 0= if drop exit then
   TASK-N>PTR {: self:^ :}
   self TCB-HALT-DUE? if
      1 self TCB.STOP !
      1 data-base HALT-UNWIND-CELL + !
      rc halt-throw
   then ;

\ Yields the processor. In a task whose run a TASK:HALT has reached, outside a
\ callback and outside DEFER-ENTER, it unwinds the body through every finally
\ around it, once per run; a catch between it and the task's root never resumes.
: PAUSE ( -- )
   0 HALT-UNWIND
   OS-TASK:YIELD ;

private

\ The request is observed at TASK:PAUSE, so HALT wakes a task parked in
\ TASK:WAIT itself: the task re-checks its state as the hint protocol requires
\ and ends at its next PAUSE.
\
\ THE CAS RUNNING -> HALT-REQ IS THE WHOLE REQUEST (TCB-HALT-PENDING?): only it
\ writes HALT-REQ, and the run's end replaces it before TASK-START writes RUNNING.
\
\ Any other answer means nothing to halt (never activated, only prepared, or
\ ended) and the state is left alone: an ended task has no PAUSE to reach, and
\ DONE is never overwritten by a request nobody can observe.
\
\ The posts are the only steps after the CAS: a task that ends between them is
\ left at most one stale hint in its park, which its next run drains or its
\ re-check absorbs, and one in its queue, which its release closes or, posted
\ after the release, a later run's queue keeps for its next wait to absorb.
: HALT-REQUEST? ( ^n -- bool ) {: tcb:^ :}
   TASK-RUNNING TASK-HALT-REQ tcb TCB.STATUS atomic-cas {: st:n :}
   st TASK-RUNNING = st TASK-HALT-REQ = or ;

public

\ Requests the stop the target observes at its next TASK:PAUSE, and wakes it so
\ a task parked in TASK:WAIT or waiting on its TASK:QUEUE gets there. A task
\ inside a callback observes it at its first TASK:PAUSE after C returns. A task
\ that has ended, one that was never activated and one that is only prepared
\ have no PAUSE to reach: halting them is a no-op that leaves their state alone.
: HALT ( ^n -- ) {: tcb:^ :}
   tcb HALT-REQUEST? 0= if exit then
   tcb TASK-PARK-SEM tcb TCB.HINT PARK-HINT
   tcb QUEUE-WAKE ;

\ The context number of the calling task's own region, the main region's on
\ the main thread.
: SELF-CONTEXT ( -- n )
   data-base FFI:>CELL ;

private

\ The caller's context: no region is at 2.
2 constant CALLER

\ A context is the main region or the caller's own.
: CONTEXT-CHECK ( n -- ) {: ctx:n :}
   ctx MAIN-BASE FFI:>CELL = if exit then
   ctx SELF-CONTEXT = if exit then
   E-TASK-STATE throw ;

: SLOT-CHECK ( n -- ) {: k:n :}
   k 0 < k ENTRY-N @ >= or if E-TASK-STATE throw then ;

\ The key and getter are stored before the owner, each a release store, so a
\ thunk that acquires a caller owner finds both.
: CALLER-BIND ( n -- ) {: k:n :}
   k SLOT-CHECK
   KEY-ENSURE {: key:n :}
   key CALLER-REGISTER
   k ENTRY-AT ENTRY-OWNER atomic@ 3 and CB-BINDING-CALLER = if exit then
   ENTRY-TABLE @ FFI:>CELL MAIN-BASE CB-BINDINGS + atomic!
   key MAIN-BASE CB-TLS-KEY + atomic!
   OS-TASK:KEY-GETTER {: get:n :}
   get 0= if E-TASK-STATE throw then
   get MAIN-BASE CB-TLS-GET + atomic!
   begin
      k ENTRY-AT ENTRY-OWNER atomic@
      dup 0= if drop 0 CB-BINDING-BUSY k ENTRY-AT ENTRY-OWNER atomic-cas then
      dup 3 and CB-BINDING-CALLER = if drop exit then
      dup 0<>
   while
      CB-BINDING-BUSY <> if E-TASK-STATE throw then
      OS-TASK:YIELD
   repeat
   drop
   k ENTRY-AT ENTRY-REGION atomic@ 0 <> if
      0 k ENTRY-AT ENTRY-OWNER atomic!
      E-TASK-STATE throw
   then
   CB-BINDING-CALLER k ENTRY-AT ENTRY-OWNER atomic! ;

public

\ Binds slot n to a context: the main region, the caller's own or
\ CALLER-CONTEXT. Binding an idle slot to the context it names is a no-op; a
\ slot naming another context, with a thread inside, or that another bind,
\ unbind or task end is moving, is rejected. A binding lives until
\ CONTEXT-UNBIND or the end of the task whose region it names; a program
\ starts with every slot unbound.
\
\ The entry moves 0 -> BUSY before it is read, and the bind decides on what it
\ reads under BUSY, where nothing else moves the entry. An entry that is not
\ idle - a thread inside, or another bind, unbind or task end moving it -
\ rejects the bind, even when it names this context: a mover can still drop the
\ entry it holds, so its binding is not final.
: CONTEXT-BIND ( n n -- ) {: ctx:n k:n :}
   ctx CALLER = if k CALLER-BIND exit then
   ctx CONTEXT-CHECK
   k SLOT-CHECK
   ENTRY-TABLE @ FFI:>CELL MAIN-BASE CB-BINDINGS + atomic!
   0 CB-BINDING-BUSY k ENTRY-AT ENTRY-OWNER atomic-cas 0 <> if E-TASK-STATE throw then
   k ENTRY-AT ENTRY-REGION atomic@ {: held:n :}
   held 0 <> if
      0 k ENTRY-AT ENTRY-OWNER atomic!
      held ctx = if exit then
      E-TASK-STATE throw
   then
   ctx k ENTRY-NAME!
   0 k ENTRY-AT ENTRY-OWNER atomic! ;

\ Unbinds slot n: it names no context and is idle when the word returns.
\ Unbinding an unbound idle slot is a no-op; a slot with a thread inside is
\ rejected. A slot that another bind, unbind or task end is moving is waited
\ for, never rejected: that mover holds it only for steps that call, wait on
\ and throw nothing, and the unbind then decides on the state it leaves.
\
\ The slot's owner cell (CB-BINDING-OWNER) is a machine. Its states are IDLE
\ (0), BUSY (CB-BINDING-BUSY, a mover reads or moves the entry), CALLER n
\ (4*n + CB-BINDING-CALLER, a caller binding with n threads inside) and
\ INSIDE t (thread t entered by the region the entry names).
\ spec/ContextEntry.tla models bind and unbind between IDLE and BUSY. Its
\ inputs and transitions:
\ - bind (CONTEXT-BIND): IDLE -> BUSY -> IDLE, naming the context when the
\   entry names none and rejected when it names another; every other state
\   rejects it, unchanged.
\ - caller bind (CONTEXT-BIND of CALLER-CONTEXT): CALLER n stays; IDLE -> BUSY
\   -> CALLER 0 when the entry names no region, else -> IDLE and rejected; BUSY
\   waits; INSIDE t rejects it.
\ - unbind: IDLE -> BUSY -> IDLE and CALLER 0 -> BUSY -> IDLE, naming no
\   region; BUSY waits, then decides on the state it finds; CALLER n with n > 0
\   and INSIDE t reject it, unchanged.
\ - task end (ENTRY-END), for an entry naming the ending task's region: IDLE ->
\   BUSY -> IDLE, naming no region; BUSY waits; INSIDE t by that region ends
\   the process.
\ - a caller entering or leaving (the engine's thunk): IDLE -> INSIDE t and
\   back, CALLER n -> CALLER n+1 and back; INSIDE t entered again by t stays;
\   BUSY waits; another thread meeting INSIDE dies.
\ Only a mover's own CAS takes BUSY, and every mover hands it back before it
\ returns or throws, so each BUSY a waiter meets ends, and its CAS wins once
\ it lands between two holds (strong fairness in spec/ContextEntry.tla).
: CONTEXT-UNBIND ( n -- ) {: k:n :}
   k SLOT-CHECK
   \ The CAS expects the state last seen, 0 at first and after a wait, so a
   \ lost one answers the state the next turn decides on.
   0
   begin {: from:n :}
      from CB-BINDING-BUSY k ENTRY-AT ENTRY-OWNER atomic-cas {: seen:n :}
      seen from <>
   while
      seen CB-BINDING-BUSY = if
         OS-TASK:YIELD
         0
      else
         seen 0 <> seen CB-BINDING-CALLER <> and if E-TASK-STATE throw then
         seen
      then
   repeat
   0 k ENTRY-NAME!
   0 k ENTRY-AT ENTRY-OWNER atomic! ;

private

\ ONE read of the state decides: the state moves while the owner reads it, and
\ re-reading per arm can find every arm false, leaving the task unjoined and
\ counted live for the life of the image.
\
\ KILL discards the outcome and JOIN collects it; both release the task. A task
\ parked in WAIT, WAIT-SEM, SLEEP or a host call observes the halt only when
\ released, so KILL waits for it; an owner may KILL a body that signalled its
\ own end and is still finishing.
: TASK-KILL ( ^n -- ) {: tcb:^ :}
   tcb TASK-STATE@ {: st:n :}
   st TASK-EMPTY = if exit then
   st TASK-CONSTRUCTED = if
      tcb TASK-RELEASE-MEM
      TASK-EMPTY tcb TCB.STATUS atomic!
      exit
   then
   tcb RELEASE-CLAIM
   tcb HALT
   tcb TASK-JOIN-RELEASE ;

: TASK-DONE? ( ^n -- bool )
   TASK-STATE@ TASK-DONE = ;

\ A task never activated and one already released are the same EMPTY task and
\ get the same rejection.
: TASK-JOIN-CHECK ( ^n -- ) {: tcb:^ :}
   tcb TASK-STATE@ {: st:n :}
   st TASK-RUNNING <> st TASK-HALT-REQ <> and st TASK-DONE <> and
      if E-TASK-JOIN throw then
   tcb RELEASE-CLAIM ;

\ An error beats a value: a body that returned and then failed in its cleanup did
\ not finish. An error's kept text is stated in the joiner before it answers.
: TASK-JOIN-ANSWER ( ^n -- result<n,n> ) {: tcb:^ :}
   tcb TASK-THROW@ 0 <> if tcb END-ERR RESULT:ERR exit then
   tcb TASK-RESULT? if tcb TCB.RESULT @ RESULT:OK exit then
   E-TASK-NO-RESULT RESULT:ERR ;

\ The release is the one TASK:KILL does, which is why a joined task needs no
\ kill. The outcome is read before it: the
\ release stores EMPTY, and from then a TASK:FREE on another thread may clear
\ the record.
: TASK-JOIN ( ^n -- result<n,n> ) {: tcb:^ :}
   tcb TASK-JOIN-CHECK
   tcb TASK-DONE-SEM SEM-WAIT
   tcb TASK-JOIN-ANSWER
   tcb TASK-JOIN-RELEASE ;

\ ---- making and giving back pool tasks ---------------------------------------
: TASK-NEW ( n -- ^n ) {: size:n :}
   size TASK-CHECK-SIZE
   TCBS [type] tcb-entry POOL:CLAIM {: n:n :}
   TCBS n POOL:AT {: r:^tcb-entry :}
   CLAIM-HELD r TCB-ENTRY-CLAIM atomic!
   r BYTE-VIEW CELL-VIEW {: tcb:^ :}
   size tcb TCB.SIZE !
   tcb ;

\ Zeroes the TCB but its park, hint, queue and wakers, which a post in flight
\ may still meet, and its stack and region cells, which the record keeps (TCBS).
: TCB-CLEAR ( ^n -- ) {: tcb:^ :}
   tcb TCB.STACK @ tcb TCB.STACK-U @ {: ds:^ du:n :}
   tcb TCB.RSTACK @ tcb TCB.RSTACK-U @ {: rs:^ ru:n :}
   tcb TCB.LSTACK @ tcb TCB.LSTACK-U @ {: ls:^ lu:n :}
   tcb TCB.REGION @ tcb TCB.REGION-U @ {: reg:^ regu:n :}
   TASK-ABI:PARK-OFF 0 ?do 0 tcb i + ! CELL +loop
   TASK-TCB-BYTES TASK-ABI:WAKERS-OFF CELL + ?do 0 tcb i + ! CELL +loop
   ds tcb TCB.STACK !  du tcb TCB.STACK-U !
   rs tcb TCB.RSTACK !  ru tcb TCB.RSTACK-U !
   ls tcb TCB.LSTACK !  lu tcb TCB.LSTACK-U !
   reg tcb TCB.REGION !  regu tcb TCB.REGION-U ! ;

\ Of two TASK:FREEs on one task only one proceeds and the other is rejected; a
\ task in any state but EMPTY is rejected. The record is cleared before its claim
\ says FREE, so TASK:NEW never takes a record holding the last task's entries.
: TASK-FREE ( ^n -- ) {: tcb:^ :}
   TCBS tcb TCB>ENTRY POOL:NUMBER-OF {: n:n :}
   n 0= if E-TASK-STATE throw then
   CLAIM-HELD CLAIM-FREEING tcb TCB-CLAIM atomic-cas CLAIM-HELD <> if
      E-TASK-STATE throw
   then
   tcb TASK-STATE@ TASK-EMPTY <> if
      CLAIM-HELD tcb TCB-CLAIM atomic!
      E-TASK-STATE throw
   then
   tcb EXIT-ENTRIES-FREE
   tcb TCB-CLEAR
   CLAIM-FREE tcb TCB-CLAIM atomic!
   TCBS n POOL:RELEASE ;

\ The cells TASK declares: its scratch on each side of the exit slot, and its
\ link.
: TASK-MARKS ( -- n )
   TASK-ABI:EXIT-SLOT-OFF CELL - SCRATCH-CELLS
   TASK-TCB-BYTES TASK-ABI:EXIT-SLOT-OFF - CELL - SCRATCH-CELLS + 1+ ;

\ ---- the three storage definers -----------------------------------------------
\ A `create ... does> ( -- ^n ) ;` word, as TASK and FACILITY make, answers
\ the absolute address of its storage, the same in every thread.

public

\ Every body cell but the size and the declared cleanups' head is this
\ process's, so a program starts with each defined task EMPTY.
: TASK ( n -- )
   dup TASK-CHECK-SIZE
   here TASK-MARKS cell-mark-room
   create
      here CELL-VIEW >r
      ,  TASK-ABI:EXIT-SLOT-OFF CELL - SCRATCH-ALLOT
      0 ,  TASK-TCB-BYTES TASK-ABI:EXIT-SLOT-OFF - CELL - SCRATCH-ALLOT
      here 0 , ptr-cell-mark
      TASK-CHAIN@ r@ TASK-LINK !
      r> NULLABLE:SOME TASK-CHAIN!
   does> ( -- ^n ) ;

private

\ The end of the calling thread's task-variable area.
: AREA-END ( -- n )
   data-base USER-BAND:AREA-CELL + @ ;

\ The bytes a claim may still take: from here to the lowest byte claimed.
: USER-ROOM ( -- n )
   AREA-END TASK-USER-NEXT @ -  here FFI:>CELL - ;

\ Gives the dictionary the cells under its ceiling no farther down than at.
: CEILING-LOWER ( n -- ) {: at:n :}
   data-base BOOT:DP-CEILING-CELL + {: c:^ :}
   c @ at min c ! ;

EXPORT CHECK:BUILDING?

\ Claims the bytes from TASK-USER-NEXT down to k below the area's end. DP's
\ ceiling drops to them, so neither reaches the other, and Windows commits their
\ pages. A build's claim lies in hb's own area, at the target's distance, and
\ commits nothing: the image's start-up commits its area, and a cross build
\ cannot run the target's commit; on a Windows host, build-time code that hands
\ KERNEL32 a variable deeper than hb's own area gets ERROR_NOACCESS.
: USER-LOWER ( n -- ) {: k:n :}
   AREA-END k - {: at:n :}
   at here FFI:>CELL < if E-TASK-USER throw then
   at CEILING-LOWER
   BUILDING? 0= if
      at TASK-N>PTR BYTE-VIEW k TASK-USER-NEXT @ - >str OS-TASK:COMMIT
   then ;

\ A distance for a little variable: below the last in its page, else in a page
\ claimed below TASK-USER-NEXT.
: LITTLE-CLAIM ( n -- n ) {: size:n :}
   LITTLE-NEXT @ {: old:n :}
   old size + old PAGE-UP <= if old size + exit then
   TASK-USER-NEXT @ PAGE-UP {: top:n :}
   top LITTLE-PAGE +  dup USER-LOWER  TASK-USER-NEXT !
   top size + ;

\ A claim of n bytes answers the new variable's distance below the area's end.
\ Only main claims, and only while no task is live: a live task's area cannot
\ grow. A task's own region holds 1 in TASKS-LIVE-CELL, so its claim throws.
: USER-NEXT ( n -- n ) {: bytes:n :}
   data-base TASKS-LIVE-CELL + atomic@ 0<> if E-TASK-USER throw then
   bytes USER-ROOM > if E-TASK-USER throw then
   bytes CELL 1 - + CELL negate and {: size:n :}
   size LITTLE <= if size LITTLE-CLAIM exit then
   TASK-USER-NEXT @ size + dup USER-LOWER ;

EXPORT PROVIDED-XT:STORAGE-LINE
EXPORT PROVIDED-XT:CHILD-RUN

\ Every rejection comes before the child word exists. The child's body reads
\ the variable k bytes below the calling thread's area's end.
: USER-CLAIM ( n n str -- )
   {: count:n shape:n ds:str :}
   ds STORAGE-LINE {: ns:str ts:str bytes:n :}
   bytes 0= if exit then
   count 1 <  count USER-ROOM bytes / >  or if
      E-TASK-USER throw
   then
   count bytes * USER-NEXT {: k:n :}
   ns shape k ts CHILD-RUN drop
   k  k TASK-USER-NEXT @ <= if LITTLE-NEXT else TASK-USER-NEXT then ! ;

public

\ Accessor ( -- ^t ): the calling thread's copy.
: +USER ( -- )
   1 CHILD-ABI:USER s" TASK:+USER" USER-CLAIM ;
INTRINSIC-TOP-ONLY INTRINSIC

\ Accessor ( n -- ^t ): element n of the calling thread's copy.
: +USERS ( n -- )
   CHILD-ABI:USERS s" TASK:+USERS" USER-CLAIM ;
INTRINSIC-TOP-ONLY INTRINSIC

private

CAST: >USER-AT ( n -- ^t )

public

\ cur lies in a variable of the calling thread's copy; the answer moves it to
\ the same place in that task's copy, so it keeps cur's type. No program calls
\ it: tests time a cancel by watching a running task's variables.
: HIS ( ^n ^t -- ^t ) {: tcb:^ cur:^ :}
   cur FFI:>CELL AREA-END -
   tcb TCB.REGION @ tcb TCB.REGION-U @ + FFI:>CELL + >USER-AT ;

\ A facility excludes (owner-tracked mutex: GET is idempotent for its owner,
\ RELEASE a no-op for anyone else); a semaphore counts. Atomic cells shared
\ across tasks are 8-byte aligned. The record is this process's lock and its
\ holder, so every cell is a scratch cell, which a link writes zero.
: FACILITY ( -- )
   here TASK-FACILITY-BYTES SCRATCH-CELLS cell-mark-room
   create  TASK-FACILITY-BYTES SCRATCH-ALLOT  does> ( -- ^n ) ;

private

: FACILITY-OWNER ( ^n -- ^n )
   TASK-FACILITY-OWNER-OFF + ;

: FACILITY-MUTEX ( ^n -- ^n )
   TASK-FACILITY-MUTEX-OFF + ;

: TASK-OWNER ( -- n )
   TASK-SELF-N dup 0= if drop data-base FFI:>CELL then ;

: FACILITY-OWNER@ ( ^n -- n )
   FACILITY-OWNER atomic@ ;

: FACILITY-OWNER! ( n ^n -- )
   FACILITY-OWNER atomic! ;

public

: FACILITY-INIT ( ^n -- ) {: f:^ :}
   0 f FACILITY-OWNER!
   f FACILITY-MUTEX BYTE-VIEW OS-TASK:LOCK-INIT ;

: GET ( ^n -- ) {: f:^ :}
   TASK-OWNER {: owner:n :}
   f FACILITY-OWNER@ owner = if exit then
   f FACILITY-MUTEX BYTE-VIEW OS-TASK:LOCK
   s" task: locking a facility failed" DIE-RC0
   owner f FACILITY-OWNER! ;

: RELEASE ( ^n -- ) {: f:^ :}
   TASK-OWNER {: owner:n :}
   f FACILITY-OWNER@ owner <> if exit then
   0 f FACILITY-OWNER!
   f FACILITY-MUTEX BYTE-VIEW OS-TASK:UNLOCK
   s" task: unlocking a facility failed" DIE-RC0 ;

\ Defines one counted semaphore, shared by every task:
\    TASK:SEMAPHORE ITEMS       \ ITEMS ( -- TASK:sem )
\    0 ITEMS TASK:SEMAPHORE-INIT
\ Its record is scratch, so a program starts with it uninitialized.
: SEMAPHORE ( -- )
   here SEMAPHORE-BYTES SCRATCH-CELLS cell-mark-room
   create SEMAPHORE-BYTES SCRATCH-ALLOT
   does> ( -- TASK:sem ) CELL-VIEW >SEM ;

private

\ ---- sleeping ----------------------------------------------------------------
: SLEEP-LEFT-NS ( n -- n ) {: deadline:n :}
   mono-ns {: now:n :}
   deadline now <= if 0 exit then
   deadline now - ;

: TASK-SLEEP ( ms -- ) {: timeout:ms :}
   timeout MS>N 0= if exit then
   timeout TIME:DEADLINE SLEEP-LEFT-NS OS-TASK:SLEEP-NS
   s" task: sleeping failed" DIE-RC0 ;

\ ---- parking until woken or a deadline ---------------------------------------
\ One bounded wait on a semaphore: true when it took a count, false when the
\ time ran out or a signal cut the wait short. Either false sends the caller
\ back to its own deadline, so neither needs telling apart here.
: SEM-WAIT-NS ( n sem -- bool )
   SEM-OBJ OS-TASK:SEM-WAIT-NS ;

\ Each wait asks for what is left of the one deadline, so neither an interrupt
\ nor an early host timer moves it; a post the last wait misses stays counted.
: SEM-WAIT-UNTIL ( sem n -- bool ) {: s:sem deadline:n :}
   begin
      deadline SLEEP-LEFT-NS s SEM-WAIT-NS if true exit then
      deadline SLEEP-LEFT-NS 0=
   until false ;

: TASK-STOP-UNTIL ( n -- bool ) {: deadline:n :}
   PARK-SELF {: s:sem c:^ :}
   s deadline SEM-WAIT-UNTIL dup if c PARK-TAKE then ;

public

TASK-MIN-STACK constant MIN-STACK

\ The ^x the calling task's run was given by ACTIVATE-WITH, from before its
\ body runs until its cleanups end.
: ARG ( -- ^x )
   TASK-SELF TCB.ARG @ ;

: SELF ( -- ^n )
   TASK-SELF ;

: SELF-N ( -- n )
   TASK-SELF-N ;

\ ---- callback contexts -------------------------------------------------------
\ A slot bound to it runs each call in the calling thread's own region, from
\ inside a foreign call that thread made; any number of threads may be inside.
: CALLER-CONTEXT ( -- n ) CALLER ;

\ Called by a CALLBACK: declaration, before any C pointer to this new entry is
\ exposed. The table may grow while earlier idle bindings already exist.
: DECLARE-CALLBACK ( n -- )
   ENTRY-DECLARE ;

\ Critical task-local resource transfers and disposal may call PAUSE while a
\ HALT is pending. The request remains pending until a later PAUSE outside it.
: DEFER-ENTER ( -- )
   TASK-DEFER-ENTER ;

: DEFER-LEAVE ( -- )
   TASK-DEFER-LEAVE ;

\ True for the whole of a halted run, cleanups included; a callback body reads
\ it to return to C, where TASK:PAUSE only yields.
: HALTED? ( -- bool )
   TASK-SELF-N dup 0= if drop false exit then
   TASK-N>PTR TASK-STATE@ TASK-HALT-REQ = ;

\ What TASK:HALTED? answers inside the task at tcb, read from any thread, a task
\ blocked in TASK:GET included; false for main's null.
: HALT-REQUESTED? ( ^n -- bool ) {: tcb:^ :}
   tcb FFI:>CELL 0= if false exit then
   tcb TASK-STATE@ TASK-HALT-REQ = ;

\ True from a halt's request until its unwind starts or the body has ended, in
\ a callback or a DEFER-ENTER section too.
: HALT-PENDING? ( -- bool )
   TASK-SELF-N dup 0= if drop false exit then
   TASK-N>PTR TCB-HALT-PENDING? ;

\ True once a halt's unwind has begun: halted, and the halt no longer pending.
: HALT-UNWINDING? ( -- bool )
   HALTED? HALT-PENDING? 0= and ;

\ True where TASK:HALT-UNWIND would serve this task's pending TASK:HALT: a halt
\ whose unwind has not begun, outside a callback and outside DEFER-ENTER.
: HALT-DUE? ( -- bool )
   TASK-SELF-N dup 0= if drop false exit then
   TASK-N>PTR TCB-HALT-DUE? ;

\ Parks the calling task in the kernel for at least ms milliseconds, holding
\ nothing. It observes no TASK:HALT until it wakes, so TASK:KILL on one waits
\ out the sleep. A window of zero returns at once, and a negative one, or one
\ whose deadline would not fit a cell, sleeps without end.
: SLEEP ( ms -- )
   TASK-SLEEP ;

\ ---- the task's own wake-up --------------------------------------------------
\ Parks the calling task until somebody WAKEs it, from a worker or from the main
\ thread, which parks on the one main record instead of a TCB. It burns no CPU
\ and observes no TASK:HALT while it is parked - TASK:HALT wakes its target, so a
\ halted task returns from its WAIT and ends at its next TASK:PAUSE.
\
\ WAKE is a HINT, not a message: the park keeps one WAKE that arrives before the
\ WAIT, so no hint is lost, however many arrive, and a WAIT takes it whoever
\ posted it. A caller re-checks its own state after every WAIT and waits again
\ if the state it waits for has not arrived:
\
\    begin  MY-STATE @ DONE = if exit then  TASK:WAIT  again
\
\ A loop that must also answer TASK:HALT calls `0 TASK:HALT-UNWIND` in that loop,
\ which serves the halt without yielding, and gives its resources back in a
\ finally around the wait.
\
\ The main thread's first wait makes its park: when the host refuses one, the
\ process ends, naming the failure.
: WAIT ( -- )
   TASK-STOP ;

\ Parks the calling task as WAIT does until somebody WAKEs it or ms
\ milliseconds pass, whichever comes first, and answers true when a hint woke
\ it, false at the deadline, never before it. It takes one hint as WAIT does,
\ so the caller re-checks its own state either way, and a TASK:HALT wakes it
\ as it wakes WAIT: it answers true and the halt ends the task at its next
\ TASK:PAUSE. The main thread parks on its one record. A window of zero takes
\ a pending hint without blocking, and a negative one, or one whose deadline
\ would not fit a cell, waits for a hint without end.
: WAIT-MS ( ms -- bool )
   TIME:DEADLINE TASK-STOP-UNTIL ;

\ Parks as WAIT-MS does, but to the mono-ns deadline n, any cell; a past n takes
\ a pending hint without blocking.
: WAIT-UNTIL ( n -- bool )
   TASK-STOP-UNTIL ;

\ Leaves a hint in a running task's park, or in the main thread's for the null
\ TCB TASK:SELF answers there; a task that is not running gets none.
: WAKE ( ^n -- )
   TASK-WAKE ;

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
\ The calling task's queue, or 0 before it made one, a wake owed to it included;
\ opens nothing. A Linux queue on descriptor 0 answers 0 too.
: OWN-QUEUE ( -- n )
   QUEUE-SELF atomic@ dup QUEUE-MADE? 0= if drop 0 exit then
   $FFFFFFFF and ;
[then]

\ Halts a task still running, waits for its end and gives its memory back; a task
\ only prepared gives its memory back, and one never prepared or already released
\ is a no-op. One another thread is joining or killing is E-TASK-JOIN, left as it
\ was. Callers keep a KILL from overlapping the task's PREPARE, a start or restart
\ of it, or a KILL before its start.
: KILL ( ^n -- )
   TASK-KILL ;

: DONE? ( ^n -- bool )
   TASK-DONE? ;

\ Zero until this task's body ends with an uncaught throw; cleared as each run starts.
: THROW@ ( ^n -- n )
   TASK-THROW@ ;

\ ---- the task's outcome ------------------------------------------------------
\ The worker's answer, stored in its own TCB. Single-assignment: a second call,
\ including one from the task's cleanup, is E-TASK-STATE, and so is a call from a
\ thread that is not a task.
: RETURN ( n -- )
   TASK-RETURN ;

\ Waits for the task to end, releases it as TASK:KILL would, and answers ok with
\ the value the worker stored or err with the code that ended it - including
\ E-TASK-NO-RESULT when the worker ended without an answer. A halted worker
\ answers the n a TASK:HALT-UNWIND carried or the body's error the halt overtook
\ in a cleanup, else a code a cleanup threw during its unwind, else ok with a
\ value it stored before the halt, else E-TASK-NO-RESULT. A task never activated
\ or already released, and one another thread is joining or killing, are
\ E-TASK-JOIN, left as they were. Callers keep a JOIN from overlapping a start or
\ restart of the task.
: JOIN ( ^n -- result<n,n> )
   TASK-JOIN ;

\ A task made at run time, EMPTY as a defined one is before its first
\ start, with a data stack of n bytes; it defines nothing, so any
\ thread may call it while tasks run. n below TASK:MIN-STACK is E-TASK-SIZE.
: NEW ( n -- ^n )
   TASK-NEW ;

\ Gives back a TASK:NEW task that TASK:JOIN or TASK:KILL released, or that was
\ never prepared, with every cleanup TASK:AT-EXIT registered on it. A task in
\ any other state, a defined task, the null TCB and a task already given back
\ are E-TASK-STATE, and the task is left as it was. No JOIN or KILL of the task
\ overlaps its FREE, and the handle is dead after it: TASK:NEW may hand the record
\ out again, with its park, stacks and region.
: FREE ( ^n -- )
   TASK-FREE ;

\ Adds a cleanup quotation to that task's cleanups, run in the task's own thread
\ when it ends - body returned or threw, a halt at TASK:PAUSE included - after
\ the body has unwound through its finally cleanups and before the join is
\ released. A registration the main thread makes on a defined task that is
\ EMPTY is declared, and a program carries it; every other is a run
\ registration, this process's. The run ones run first, newest first, then the
\ declared ones, newest first. A quotation already registered is not added again.
\ One registered from the task's own thread while its cleanups run runs before
\ the task ends, again if it already ran there, so a cleanup that registers
\ itself each time it runs keeps the task ending. A throw inside a cleanup
\ becomes the task's error if it has none and never leaves the task.
: AT-EXIT ( [ -- ] ^n -- )
   TASK-AT-EXIT ;

\ What a process just forked owes this runtime, before any code of its own:
\ tasks do not cross a fork.
\ fork copies only the thread that called it: the exit-chain lock another task
\ held stays held in the child with nobody to free it, the main thread's
\ park is the parent's, and so is every task's queue, and a task's hint may
\ wait on a parent's post.
\ The child makes the lock anew: unlocking a mutex it does not hold is undefined.
: CHILD-RESET ( -- )
   TASK-EXIT-LOCK BYTE-VIEW OS-TASK:LOCK-INIT
   TASK-SELF-N FORKED-BY !
   MAIN-PARK-FORGET
   QUEUES-FORGET
   HINTS-SETTLE ;

\ The bytes of a facility in storage its owner allots, which FACILITY-INIT
\ makes a lock.
TASK-FACILITY-BYTES constant FACILITY-BYTES

\ n is the initial count, 0..SEM_VALUE_MAX, on either host backend.
: SEMAPHORE-INIT ( n sem -- )
   SEM-INIT ;

\ Idempotent; the caller has already ended every waiter.
: SEMAPHORE-DESTROY ( sem -- )
   SEM-DESTROY ;

: WAIT-SEM ( sem -- )
   SEM-WAIT ;

\ Waits as WAIT-SEM does, observing no TASK:HALT, until the mono-ns deadline n:
\ true on taking a count, false once n passed with none; past n, TRY-WAIT-SEM.
: WAIT-SEM-UNTIL ( sem n -- bool )
   SEM-WAIT-UNTIL ;

: SIGNAL-SEM ( sem -- )
   SEM-SIGNAL ;

\ Takes a count if one is there; false means it would have blocked.
: TRY-WAIT-SEM ( sem -- bool )
   SEM-TRY-WAIT ;

\ A semaphore from this package's pool, which grows when every record is in
\ use. It arrives uninitialized, like a defined one.
: NEW-SEMAPHORE ( -- sem )
   SEM-NEW ;

\ Destroys it if it is still live and gives the record back. A handle that
\ names no pooled record in use is E-TASK-SEM-POOL.
: FREE-SEMAPHORE ( sem -- )
   SEM-FREE ;

;using

seal-package

;package
