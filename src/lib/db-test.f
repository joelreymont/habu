\ db-test.f - DB's COMMIT-PUBLICATION table is spec/DbCommitTable.tla whole,
\ the lines spec/Db.tla's DataSync and RootSync take; and the writer turn
\ spec/DbTurn.tla models, which DB:WRITE takes, run by tasks whose writes
\ queue behind a holder's write on a store in a fresh private directory;
\ and the scheduled collector's request when a turn wait takes its wake.
\ A grant racing a halt is the scheduler's to make: TLC alone checks it.
\ FILE-FAULT turns each file code into E-STORE-FILE stating the code's text,
\ then its reason; a store file DB cannot open leaves DB as E-STORE-FILE
\ stating why, and a body's own file code passes DB unchanged. FAULT?
\ counts E-STORE-FILE and no file code.
\ COMMITS counts the commits that change the root, a compacted copy keeps
\ it, and CHANGED? answers whether COMMIT will publish.
\ Run: bin/hb --load src/lib/db-test.f

require src/core/exit-status.f
require src/lib/test-fsm.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/db.f

package DB-TEST

HB-TARGET-LINUX? [if]
\ A case acts once its waiters are parked in the turn's FIFO, which no
\ public word answers: a waiter parks in TASK:WAIT, futex(2), and nothing
\ else blocks there while a case counts, so TEST-WAIT:FUTEX-BLOCKED rises by
\ one as each waiter parks.
TYPED-VARIABLE TDB DB:database
variable SEEN      \ the served waiters' ids, one decimal digit each
variable STARTED   \ waiters that began
variable BASE      \ threads in futex(2) before the case's first waiter
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create ABSENT-AT PATH-CAP allot
variable ABSENT-U
create MAKER DB:HANDLE-BYTES allot
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: ABSENT$ ( -- str ) ABSENT-AT ABSENT-U @ >str ;

\ A fresh private directory holding a new, empty store.
: STORE-SETUP ( -- )
   s" hb-db-turn" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   DIR$ s" absent-root" ABSENT-AT FS:JOIN-PATH ABSENT-U !
   MAKER [: PAGES$ ROOT$ DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;

\ A store file DB cannot open leaves DB as E-STORE-FILE, its errno kept and
\ the file named; a body's own file code passes DB unchanged, its reason
\ with it.
: FILE-CASES ( -- )
   s" a store file DB cannot open leaves as E-STORE-FILE stating why" T-LABEL
   [: MAKER PAGES$ ABSENT$ [: 1 DB:GET 2drop ;] DB:WITH-READ ;]
   DB:E-STORE-FILE TTHROWS
   FS:ERRNO FS:ENOENT T=
   DB:E-STORE-FILE REASON:TEXT$ ABSENT$ STR:CONTAINS? TTRUE
   s" a body's own file code passes DB unchanged" T-LABEL
   [: MAKER PAGES$ ROOT$
      [: [: FS:ENOENT FS:CAUSE! s" /nonexistent/zz" FS:OPEN-FAIL ;]
         DB:WITH-TRANSACTION ;] DB:WITH-WRITER ;]
   E-FS-OPEN TTHROWS
   E-FS-OPEN REASON:TEXT$ s" /nonexistent/zz" STR:CONTAINS? TTRUE ;

: CASE-RESET ( -- )
   0 SEEN !  0 STARTED !  TEST-WAIT:FUTEX-BLOCKED BASE ! ;

\ A write on the store through a session of its own, as each task leases.
: TURN-WRITE ( R [ R -- S ] -- S ) {: body :}
   TDB [: body DB:WRITE ;] DB:WITH-SESSION ;
: TURN-UPDATE ( R [ R -- S ] -- S ) {: body :}
   TDB [: body DB:UPDATE ;] DB:WITH-SESSION ;

\ Under the turn, so the waiters' writes never overlap.
: SERVE ( n -- ) SEEN @ 10 * + SEEN ! ;

: WAITER ( n -- )
   1 STARTED atomic@ + STARTED atomic!
   [: SERVE ;] TURN-WRITE
   0 TASK:RETURN ;

\ Starts the waiter, the case's k-th, and answers it once it is parked;
\ one that ended instead fails the case.
: QUEUED ( [ -- ] n -- ^n ) {: body k:n :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   body t TASK:ACTIVATE
   STARTED k t TEST-WAIT:FOR-CELL
   [: BASE @ k + TEST-WAIT:FUTEX-BLOCKED <= t TASK:DONE? or ;]
   TEST-WAIT:POLL
   t TASK:DONE? TFALSE
   t ;

: JOINED ( ^n -- ) {: t:^ :}
   t TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   t TASK:FREE ;

: ORDER-BODY ( -- ^n ^n ^n )
   [: 1 WAITER ;] 1 QUEUED
   [: 2 WAITER ;] 2 QUEUED
   [: 3 WAITER ;] 3 QUEUED ;

: ORDER-CASE ( -- )
   s" writes behind the holder's write are granted in arrival order" T-LABEL
   CASE-RESET
   [: ORDER-BODY ;] TURN-WRITE {: a:^ b:^ c:^ :}
   a JOINED b JOINED c JOINED
   SEEN @ 123 T= ;

\ The second waiter is killed while it waits; it leaves no record behind.
: KILL-BODY ( -- ^n ^n ^n )
   [: 1 WAITER ;] 1 QUEUED
   [: 2 WAITER ;] 2 QUEUED {: b:^ :}
   [: 3 WAITER ;] 3 QUEUED {: c:^ :}
   b TASK:KILL
   b c ;

: KILL-CASE ( -- )
   s" a queued writer killed leaves the queue, the rest still served" T-LABEL
   CASE-RESET
   [: KILL-BODY ;] TURN-WRITE {: a:^ b:^ c:^ :}
   a JOINED c JOINED b TASK:FREE
   SEEN @ 13 T= ;

: NESTED ( -- ) [: ;] TURN-WRITE ;

7 constant BUSY-KEY
77 constant BUSY-VALUE

\ The holder's write puts a key, its nested write fails, twice, and a
\ waiter that arrives between parks: the turn stays the holder's.
: BUSY-BODY ( -- ^n )
   BUSY-KEY BUSY-VALUE DB:PUT
   [: NESTED ;] DB:E-BUSY TTHROWS
   [: 1 WAITER ;] 1 QUEUED
   [: NESTED ;] DB:E-BUSY TTHROWS
   SEEN @ 0 T= ;

: BUSY-READ ( -- n bool )
   TDB [: [: BUSY-KEY DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;

: BUSY-CASE ( -- )
   s" a write nested in the holder's is E-BUSY, the outer commits" T-LABEL
   CASE-RESET
   [: BUSY-BODY ;] TURN-UPDATE JOINED
   SEEN @ 1 T=
   BUSY-READ TTRUE BUSY-VALUE T=
   NESTED ;

variable CALLS     \ the maintenance callback's calls
variable HELD      \ set once the case's write holds the turn
create ORPHAN-AT PATH-CAP allot
variable ORPHAN-U
: ORPHAN$ ( -- str ) ORPHAN-AT ORPHAN-U @ >str ;

\ The pages file of the pair a store with no selector does not use, which a
\ collection removes (RETIRE-INACTIVE).
: ORPHAN-SETUP ( -- )
   DIR$ s" root.native-1.pages" ORPHAN-AT FS:JOIN-PATH ORPHAN-U ! ;

\ Answers more work on its first call, so the collector calls it again on
\ its next pass, after its first collection; that call writes once the
\ case holds the turn, and later calls do nothing.
: MAINT ( ^DB:database -- bool ) drop
   CALLS atomic@ 1+ dup CALLS atomic! {: n:n :}
   n 1 = if true exit then
   n 2 = if
      [: HELD atomic@ 0<> ;] TEST-WAIT:POLL
      [: ;] TURN-WRITE
   then false ;

\ Ascending keys whose commit passes NEXT-GC-CHECK's 1024 pages.
24000 constant BULK-KEYS
: BULK-BODY ( -- ) BULK-KEYS 0 do i 100 + i DB:PUT loop ;

\ Holds the turn until the callback's write waits parked in it. The count
\ starts while the collector sleeps in MAINT's POLL, outside futex(2).
: HOLD-BODY ( -- )
   TEST-WAIT:FUTEX-BLOCKED {: base:n :}
   1 HELD atomic!
   [: base TEST-WAIT:FUTEX-BLOCKED < ;] TEST-WAIT:POLL ;

\ The bulk write's GC-SIGNAL wakes the collector while its callback waits
\ for HELD; the callback's write then queues behind HOLD-BODY's, and
\ AWAIT's TASK:WAIT takes that wake before it parks. The collection the
\ signal asked for still runs on the collector's same pass and removes the
\ orphan; a collector that took the wake as the request does not collect
\ until another wake reaches its park, and the case hangs at its last POLL.
: SIGNAL-CASE ( -- )
   s" a collection request outlives a wake the turn's wait takes" T-LABEL
   0 CALLS !  0 HELD !  ORPHAN-SETUP
   TDB ['] MAINT DB:START-GC-WITH
   [: [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
      ORPHAN$ s" " FS:WRITE-ALL
      ['] BULK-BODY TURN-UPDATE
      ['] HOLD-BODY TURN-WRITE
      [: ORPHAN$ FS:EXISTS? 0= ;] TEST-WAIT:POLL ;]
   [: TDB DB:STOP-GC ;] finally ;

\ A write whose body throws gives the turn back: the next write runs.
: THROW-CASE ( -- )
   s" a write whose body throws gives the turn back" T-LABEL
   [: [: DB:E-STATE throw ;] TURN-WRITE ;] DB:E-STATE TTHROWS
   NESTED ;

: TURN-CASES ( -- )
   STORE-SETUP
   [: FILE-CASES
      PAGES$ ROOT$ TDB DB:CONFIGURE
      ORDER-CASE KILL-CASE BUSY-CASE THROW-CASE SIGNAL-CASE ;]
   [: DIR$ FS:REMOVE-TREE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
\ FUTEX-BLOCKED reads Linux's /proc: elsewhere the turn's cases do not run.
: TURN-CASES ( -- ) ;
[then]

\ FILE-FAULT run on what a CATCH took from a throw of code n stating the text.
: FAULTED ( str n -- ) {: s:str code:n :}
   [: s code REASON:THROW ;] catch DB:FILE-FAULT ;

\ FILE-FAULT on a file code throws E-STORE-FILE stating the code's declared
\ text, then on the next line the text that throw stated, if any.
: KEPT ( str n -- ) {: s:str code:n :}
   [: s code FAULTED ;] DB:E-STORE-FILE TTHROWS
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   [: code ERROR:TEXT$ want VEC:APPEND
      s STR:LEN 0<> if S\" \n" want VEC:APPEND s want VEC:APPEND then
      DB:E-STORE-FILE REASON:TEXT$ want VEC:BYTES T$= ;]
   [: want VEC:DELETE ;] finally ;

: FILE-FAULT-CASES ( -- )
   s" FILE-FAULT on 0 does nothing" T-LABEL
   [: 0 DB:FILE-FAULT ;] catch 0 T=
   s" FILE-FAULT turns each file code into E-STORE-FILE, its reason kept" T-LABEL
   s" cannot read `pages`: EIO" E-FS-IO KEPT
   s" cannot sync `root`: ENOSPC" E-FS-SYNC KEPT
   s" cannot open `spill`: EACCES" E-FS-OPEN KEPT
   s" cannot read the status of `pages`: ENOENT" E-FS-STAT KEPT
   s" `spill` holds no more pages" E-FS-CAPACITY KEPT
   s" Bad file descriptor (errno 9)" E-FS-LIST-OPEN KEPT
   s" Input/output error (errno 5)" E-FS-LIST-READ KEPT
   s" " E-FS-LIST-ENTRY KEPT
   s" " E-FS-CAPACITY KEPT
   s" FILE-FAULT throws another code on unchanged, its reason with it" T-LABEL
   [: s" the work's own rejection" DB:E-RANGE FAULTED ;] DB:E-RANGE TTHROWS
   DB:E-RANGE REASON:TEXT$ s" the work's own rejection" T$= ;

: FAULT-CASES ( -- )
   s" FAULT? counts E-STORE-FILE and none of the file codes the work meets" T-LABEL
   DB:E-STORE-FILE DB:FAULT? TTRUE
   E-FS-IO DB:FAULT? TFALSE
   E-FS-SYNC DB:FAULT? TFALSE
   E-FS-OPEN DB:FAULT? TFALSE
   E-FS-STAT DB:FAULT? TFALSE
   E-FS-CAPACITY DB:FAULT? TFALSE ;

\ A store and its compacted copy in a fresh private directory.
create GEN-HANDLE DB:HANDLE-BYTES allot
create GEN-DIR PATH-CAP allot
variable GEN-DIR-U
create GEN-PAGES PATH-CAP allot
variable GEN-PAGES-U
create GEN-ROOT PATH-CAP allot
variable GEN-ROOT-U
create COPY-PAGES PATH-CAP allot
variable COPY-PAGES-U
create COPY-ROOT PATH-CAP allot
variable COPY-ROOT-U
variable GEN-START   \ COMMITS of the new store
: GEN-DIR$ ( -- str ) GEN-DIR GEN-DIR-U @ >str ;
: GEN-PATHS ( -- str str )
   GEN-PAGES GEN-PAGES-U @ >str GEN-ROOT GEN-ROOT-U @ >str ;
: COPY-PATHS ( -- str str )
   COPY-PAGES COPY-PAGES-U @ >str COPY-ROOT COPY-ROOT-U @ >str ;
\ The path GEN-DIR/name into at, its length into len.
: GEN-PLACE ( str ^u8 ^n -- ) {: name:str at:^u8 len:^n :}
   GEN-DIR$ name at FS:JOIN-PATH len ! ;
: GEN-SETUP ( -- )
   s" hb-db-commits" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA GEN-DIR made STR:LEN BYTE-COPY made STR:LEN GEN-DIR-U !
   s" pages" GEN-PAGES GEN-PAGES-U GEN-PLACE
   s" root" GEN-ROOT GEN-ROOT-U GEN-PLACE
   s" copy-pages" COPY-PAGES COPY-PAGES-U GEN-PLACE
   s" copy-root" COPY-ROOT COPY-ROOT-U GEN-PLACE ;
: GEN-SINCE ( n -- ) DB:COMMITS GEN-START @ - swap T= ;

: GEN-STEPS ( -- )
   DB:COMMITS GEN-START !
   s" CHANGED? is E-STATE outside a transaction" T-LABEL
   [: DB:CHANGED? drop ;] DB:E-STATE TTHROWS
   s" CHANGED? is false at a transaction's start" T-LABEL
   [: DB:CHANGED? TFALSE ;] DB:WITH-TRANSACTION
   s" a commit that changes nothing publishes no generation" T-LABEL
   0 GEN-SINCE
   s" CHANGED? is true after a PUT" T-LABEL
   [: 7 70 DB:PUT DB:CHANGED? TTRUE ;] DB:WITH-TRANSACTION
   s" a commit that changes the root publishes one more" T-LABEL
   1 GEN-SINCE
   \ PUT writes new pages, so the root moves even when the value is back.
   s" a PUT that restores the value changes the root" T-LABEL
   [: 7 71 DB:PUT 7 70 DB:PUT DB:CHANGED? TTRUE ;] DB:WITH-TRANSACTION
   2 GEN-SINCE
   COPY-PATHS [: drop ;] DB:COMPACT-TO ;
: GEN-WRITES ( -- )
   GEN-PATHS DB:CREATE-STORE ['] GEN-STEPS [: DB:CLOSE ;] finally ;
: GEN-COPY ( -- )
   s" a compacted copy keeps COMMITS" T-LABEL
   2 GEN-SINCE ;
: COMMITS-CASES ( -- )
   GEN-SETUP
   [: GEN-HANDLE ['] GEN-WRITES DB:WITH-HANDLE
      GEN-HANDLE COPY-PATHS ['] GEN-COPY DB:WITH-READ ;]
   [: GEN-DIR$ FS:REMOVE-TREE ;] finally ;

: RUN ( -- )
   T-RESET
   FILE-FAULT-CASES
   FAULT-CASES
   COMMITS-CASES
   s" src/lib/db.f" s" COMMIT-PUBLICATION" s" DbCommit" TEST-FSM:TABLE-IS-MODEL
   TURN-CASES
   T-REPORT ;

RUN
;package
