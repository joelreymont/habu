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
\ A handle that found a key in one store finds it from another's pages
\ when that store's last root has the same page id.
\ A damaged page, body or root record leaves DB as E-CORRUPT stating the store's
\ root path, the page where there is one, and the check that failed.
\ A database's handles share its pages file's map: a page one snapshot
\ checked is read by no later snapshot or writer, a writer reads its own
\ commits' pages once, and a map that grows keeps its marks; a map a
\ writer made, kept past its close, leaves the store's lock free. A
\ transaction reads the bodies it wrote unchecked, past its map's cap too.
\ On Linux, a store on /dev/shm's tmpfs, which refuses a no-wait read, reads
\ its values back, its handle's map marked refused at its first read.
\ Run: bin/hb --load src/lib/db-test.f

require src/lib/test-fsm.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/habu/task-abi.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/db.f

package DB-TEST

HB-TARGET-LINUX? [if]
\ A case acts once its waiters are parked in the turn's FIFO, which no
\ public word answers: a waiter parks in AWAIT's TASK:WAIT, in futex(2) on
\ its own task's park, so the case reads the threads blocked on a word of
\ that park (TEST-WAIT:FUTEX-WAITERS), never a count of every thread's
\ futex(2), which any other park raises. Only the main thread reads
\ FUTEX-WAITERS, as TEST-WAIT's buffers require. Each wait is a TEST-WAIT:POLL
\ with no deadline, so a hang shows as the test's WAIT line.
EXPORT DB:DATABASE-GC-TASK
TYPED-VARIABLE TDB DB:database
variable SEEN      \ the served waiters' ids, one decimal digit each
variable STARTED   \ waiters that began
\ The bytes of the task's park, the semaphore its TASK:WAIT blocks on.
: PARK ( ^n -- ^u8 n ) BYTE-VIEW TASK-ABI:PARK-OFF + TASK-ABI:SEMAPHORE-BYTES ;
: PARKED? ( ^n -- bool ) PARK TEST-WAIT:FUTEX-WAITERS 0<> ;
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
   0 SEEN !  0 STARTED ! ;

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

\ Starts the waiter, the case's k-th, and answers it once it is parked:
\ past its count of STARTED, its only park is AWAIT's. One that ended
\ instead fails the case.
: QUEUED ( [ -- ] n -- ^n ) {: body k:n :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   body t TASK:ACTIVATE
   [: STARTED atomic@ k < 0= t TASK:DONE? or ;] TEST-WAIT:POLL
   [: t PARKED? t TASK:DONE? or ;] TEST-WAIT:POLL
   t TASK:DONE? TFALSE
   t ;

\ The task ended with 0, joined and freed.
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

\ Answers more work on its first call, so the collector calls it again on
\ its next pass, after its first collection; that call writes once the
\ case holds the turn, and later calls do nothing; STOP-GC's halt ends its
\ wait for HELD when the case ends sooner.
: MAINT ( ^DB:database -- bool ) drop
   CALLS atomic@ 1+ dup CALLS atomic! {: n:n :}
   n 1 = if true exit then
   n 2 = if
      [: HELD atomic@ 0<> ;] TEST-WAIT:POLL [: ;] TURN-WRITE
   then false ;

\ Ascending keys fill their leaves; erasing 13 of every 29 then leaves 16 in
\ each, so the commit passes NEXT-GC-CHECK's 1024 pages and a copy takes back
\ more than a quarter of them.
48000 constant BULK-KEYS
: BULK-BODY ( -- )
   BULK-KEYS 0 do i 100 + i DB:PUT loop
   BULK-KEYS 0 do i 29 mod 16 >= if i 100 + DB:DELETE TTRUE then loop ;

\ Holds the turn until the callback's write waits parked in it: the
\ collector, inside MAINT's second call, polls until HELD, yielding and in
\ TASK:SLEEP, never on its park, so its only park after that is AWAIT's.
: HOLD-BODY ( -- )
   TDB DATABASE-GC-TASK @ {: gc:^ :}
   1 HELD atomic!
   [: gc PARKED? ;] TEST-WAIT:POLL ;

\ The bulk write's GC-SIGNAL wakes the collector while its callback waits
\ for HELD; the callback's write then queues behind HOLD-BODY's, and
\ AWAIT's TASK:WAIT takes that wake before it parks. The collection the
\ signal asked for still runs on the collector's same pass and publishes its
\ copy of the bulk write's thinned leaves, so the store's root becomes the
\ selector, which it stays; a collector that took the wake as the request does
\ not collect until another wake reaches its park, and the case hangs at its
\ last POLL.
32 constant SELECTOR-SIZE
: SIGNAL-CASE ( -- )
   s" a collection request outlives a wake the turn's wait takes" T-LABEL
   0 CALLS !  0 HELD !
   TDB ['] MAINT DB:START-GC-WITH
   [: [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
      ROOT$ FS:FILE-SIZE SELECTOR-SIZE <> TTRUE
      ['] BULK-BODY TURN-UPDATE
      ['] HOLD-BODY TURN-WRITE
      [: ROOT$ FS:FILE-SIZE SELECTOR-SIZE = ;] TEST-WAIT:POLL ;]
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
\ FUTEX-WAITERS reads Linux's /proc: elsewhere the turn's cases do not run.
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

\ Two pairs in a fresh private directory: a store and its compacted copy,
\ or two stores.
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
\ On Windows a pages file of no page gives KIND-AT no map to attach.
: CUT-CASES ( -- )
   GEN-SETUP
   [: GEN-HANDLE [: GEN-PATHS DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
      GEN-PAGES GEN-PAGES-U @ >str s" " FS:WRITE-ALL
      s" an open over a pages file that holds no page is E-CORRUPT" T-LABEL
      [: GEN-HANDLE GEN-PATHS [: 1 DB:GET 2drop ;] DB:WITH-READ ;] DB:E-CORRUPT TTHROWS ;]
   [: GEN-DIR$ FS:REMOVE-TREE ;] finally ;

create TWIN-RECORD 64 allot
\ Keys 1 to 64 holding their own number: a root above several leaves.
: TWIN-KEYS ( -- ) 65 1 do i i DB:PUT loop ;
\ A store of TWIN-KEYS, then key k given v by a second commit.
: TWIN-STORE ( str str n n -- ) {: pages:str root:str k:n v:n :}
   pages root DB:CREATE-STORE
   [: ['] TWIN-KEYS DB:WITH-TRANSACTION [: k v DB:PUT ;] DB:WITH-TRANSACTION ;]
   [: DB:CLOSE ;] finally ;
\ The root page id the root record at root names.
: ROOT-PAGE ( str -- n ) TWIN-RECORD 64 FS:READ-ALL drop TWIN-RECORD 32 + LE:U64@ ;
: TWIN-CASES ( -- )
   GEN-SETUP
   [: GEN-HANDLE [: GEN-PATHS 64 640 TWIN-STORE COPY-PATHS 1 99 TWIN-STORE ;]
         DB:WITH-HANDLE
      s" two stores' last roots share a page id" T-LABEL
      GEN-ROOT GEN-ROOT-U @ >str ROOT-PAGE COPY-ROOT COPY-ROOT-U @ >str ROOT-PAGE T=
      GEN-HANDLE GEN-PATHS [: 1 DB:GET TTRUE 1 T= ;] DB:WITH-READ
      s" a handle that found a key in one store finds it in the other's pages" T-LABEL
      GEN-HANDLE COPY-PATHS [: 1 DB:GET TTRUE 99 T= ;] DB:WITH-READ ;]
   [: GEN-DIR$ FS:REMOVE-TREE ;] finally ;

create CORRUPT-BUF 65536 allot
\ Byte n of the file at path flipped.
: FLIP-BYTE ( str n -- ) {: path:str at:n :}
   path CORRUPT-BUF 65536 FS:READ-ALL {: len:n :}
   CORRUPT-BUF at + c@ 255 xor >U8 CORRUPT-BUF at + c!
   path CORRUPT-BUF len >str FS:WRITE-ALL ;
\ A read of the store at pages and root is E-CORRUPT.
: CORRUPT-READ ( str str -- ) {: pages:str root:str :}
   [: GEN-HANDLE pages root [: 1 DB:GET 2drop ;] DB:WITH-READ ;] DB:E-CORRUPT TTHROWS ;
\ E-CORRUPT's stated text is the vector's bytes; the vector is deleted.
: CORRUPT-SAYS ( ^VEC:vector<u8> -- ) {: want:^ :}
   [: DB:E-CORRUPT REASON:TEXT$ want VEC:BYTES T$= ;] [: want VEC:DELETE ;] finally ;
\ E-CORRUPT's stated text names page n, the root path at GEN-ROOT and the check.
: PAGE-SAYS ( n str -- ) {: id:n check:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   s" page " want VEC:APPEND id FMT:INT$ want VEC:APPEND
   s"  of " want VEC:APPEND GEN-ROOT GEN-ROOT-U @ >str want VEC:APPEND
   s" : " want VEC:APPEND check want VEC:APPEND
   want CORRUPT-SAYS ;
\ The root page's byte 100 flipped fails its seal: the reason names that
\ page, the store's root path and the check.
: PAGE-CORRUPT ( -- )
   GEN-ROOT GEN-ROOT-U @ >str ROOT-PAGE {: id:n :}
   GEN-PAGES GEN-PAGES-U @ >str id 1- 512 * 100 + FLIP-BYTE
   s" a damaged page is E-CORRUPT naming the page, the store's root path and the check" T-LABEL
   GEN-PATHS CORRUPT-READ
   id s" its magic, version, tree, page id or checksum does not match" PAGE-SAYS ;
\ A new store at GEN-PATHS whose key 1 holds a body; the body's position.
: BODY-STORE ( -- n )
   GEN-PATHS FS:REMOVE-FILE FS:REMOVE-FILE
   GEN-HANDLE [: GEN-PATHS DB:CREATE-STORE
      [: 1 2 s" the bytes of a record" DB:PUT-BODY ;] DB:WITH-TRANSACTION
      1 DB:GET TTRUE DB:CLOSE ;] DB:WITH-HANDLE ;
\ A byte of the body's data flipped fails its piece's check: the reason names
\ the page the piece starts in, the store's root path and the check.
: BODY-CORRUPT ( -- )
   BODY-STORE {: pos:n :}
   GEN-PAGES GEN-PAGES-U @ >str pos 512 - 12 + FLIP-BYTE
   s" a damaged body is E-CORRUPT naming its page, the store's root path and the check" T-LABEL
   [: GEN-HANDLE GEN-PATHS [: 1 1 DB:GET drop DB:BODY-INFO 2drop ;] DB:WITH-READ ;]
   DB:E-CORRUPT TTHROWS
   pos 512 / s" a body's piece that starts in it does not match its check" PAGE-SAYS ;
\ The root record's checksum flipped: the reason names its path and the check.
: ROOT-CORRUPT ( -- )
   COPY-ROOT COPY-ROOT-U @ >str {: root:str :}
   root 40 FLIP-BYTE
   s" a damaged root record is E-CORRUPT naming its path and the check" T-LABEL
   COPY-PATHS CORRUPT-READ
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   root want VEC:APPEND
   s" : the root record's magic, version or checksum is wrong" want VEC:APPEND
   want CORRUPT-SAYS ;
: CORRUPT-CASES ( -- )
   GEN-SETUP
   [: GEN-HANDLE [: GEN-PATHS 64 640 TWIN-STORE COPY-PATHS 1 99 TWIN-STORE ;]
         DB:WITH-HANDLE
      PAGE-CORRUPT ROOT-CORRUPT BODY-CORRUPT ;]
   [: GEN-DIR$ FS:REMOVE-TREE ;] finally ;

\ Telemetry v1's counter of pages read and checked.
1 constant PAGE-READS
TYPED-VARIABLE MDB DB:database
create MAP-MAKER DB:HANDLE-BYTES allot
create MAP-READER DB:HANDLE-BYTES allot
create MAP-DIR PATH-CAP allot
variable MAP-DIR-U
create MAP-PAGES PATH-CAP allot
variable MAP-PAGES-U
create MAP-ROOT PATH-CAP allot
variable MAP-ROOT-U
variable MAP-KEYS     \ keys 1 to MAP-KEYS hold their own number
2000 constant MAP-STEP \ keys a transaction adds
: MAP-DIR$ ( -- str ) MAP-DIR MAP-DIR-U @ >str ;
: MAP-PATHS ( -- str str )
   MAP-PAGES MAP-PAGES-U @ >str MAP-ROOT MAP-ROOT-U @ >str ;
: MAP-PAGES-NOW ( -- n ) MAP-PAGES MAP-PAGES-U @ >str FS:FILE-SIZE 512 / ;
: ADD-KEYS ( -- )
   MAP-KEYS @ MAP-STEP + {: last:n :}
   last 1+ MAP-KEYS @ 1+ ?do i i DB:PUT loop last MAP-KEYS ! ;
: READ-ALL ( -- )
   true MAP-KEYS @ 1+ 1 ?do i DB:GET swap i = and and loop TTRUE ;
\ The pages the active handle read and checked while body ran.
: READS ( [ -- ] -- n ) {: body :}
   DB:TELEMETRY-RESET true DB:TELEMETRY!
   body execute PAGE-READS DB:TELEMETRY@ ;
: MAP-SNAPSHOT ( -- n )
   MDB [: [: ['] READ-ALL READS ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ The pages MAP-READER, never opened before, read and checked as it opened.
: FRESH-OPEN ( -- n )
   MAP-READER [: DB:TELEMETRY-RESET true DB:TELEMETRY! ;] DB:WITH-HANDLE
   MAP-READER MAP-PATHS [: PAGE-READS DB:TELEMETRY@ ;] DB:WITH-READ ;
\ Each commit's pages are read once, by the read after it; the last
\ read finds every page checked.
: GROW-STEPS ( -- )
   4 0 do
      DB:TELEMETRY-RESET true DB:TELEMETRY!
      ['] ADD-KEYS DB:WITH-TRANSACTION READ-ALL
      s" a writer reads only the pages its last commit wrote" T-LABEL
      PAGE-READS DB:TELEMETRY@ DB:STAT-PAGE-WRITES DB:TELEMETRY@ <= TTRUE
   loop
   s" a writer reads none of its own committed pages twice" T-LABEL
   ['] READ-ALL READS 0 T= ;
: SAME-PUT ( -- ) 1 1 DB:PUT ;
: SAME-UPDATE ( -- ) MDB [: ['] SAME-PUT DB:UPDATE ;] DB:WITH-SESSION ;
\ The first write makes the map, from its own descriptor, which holds the
\ store's lock; the database keeps the map once the write closes.
: LOCK-STEPS ( -- )
   MAP-PATHS MDB DB:CONFIGURE SAME-UPDATE
   s" a write after one whose map the database keeps takes the store's lock" T-LABEL
   ['] SAME-UPDATE catch 0 T= ;
: MAP-STEPS ( -- )
   LOCK-STEPS
   MAP-PATHS MDB DB:CONFIGURE
   MAP-SNAPSHOT drop MAP-PAGES-NOW {: first:n :}
   s" a page a snapshot checked is not read by a writer" T-LABEL
   MDB [: [: ['] READ-ALL READS ;] DB:WRITE ;] DB:WITH-SESSION 0 T=
   MDB [: ['] GROW-STEPS DB:WRITE ;] DB:WITH-SESSION
   s" the store grew past twice its pages at its first map" T-LABEL
   MAP-PAGES-NOW first 2 * > TTRUE
   s" a map grown past its first extent keeps every mark" T-LABEL
   MAP-SNAPSHOT 0 T=
   s" an open of an unchanged store on a fresh handle reads no page" T-LABEL
   FRESH-OPEN 0 T= ;
: MAP-CASES ( -- )
   s" hb-db-maps" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA MAP-DIR made STR:LEN BYTE-COPY made STR:LEN MAP-DIR-U !
   MAP-DIR$ s" pages" MAP-PAGES FS:JOIN-PATH MAP-PAGES-U !
   MAP-DIR$ s" root" MAP-ROOT FS:JOIN-PATH MAP-ROOT-U !
   0 MAP-KEYS !
   [: MAP-MAKER [: MAP-PATHS DB:CREATE-STORE ['] ADD-KEYS DB:WITH-TRANSACTION
         DB:CLOSE ;] DB:WITH-HANDLE
      MAP-STEPS ;]
   [: MAP-DIR$ FS:REMOVE-TREE ;] finally ;

HB-TARGET-WINDOWS? 0= [if]
\ The map made on open spans twice the store's pages, so it covers the bodies
\ past COMMITTED-END; after an abort the next transaction reuses their ids.
create OWN-HANDLE DB:HANDLE-BYTES allot
create OWN-DIR PATH-CAP allot
variable OWN-DIR-U
create OWN-PAGES PATH-CAP allot
variable OWN-PAGES-U
create OWN-ROOT PATH-CAP allot
variable OWN-ROOT-U
8 constant OWN-BODIES
300 constant OWN-LEN
3000 constant OWN-KEY \ body keys; MAP-STEP's tree keys are below 0
41 constant OWN-KIND
create OWN-WANT OWN-LEN allot
create OWN-GOT OWN-LEN allot
create OWN-POS OWN-BODIES cells allot
: OWN-DIR$ ( -- str ) OWN-DIR OWN-DIR-U @ >str ;
: OWN-PATHS ( -- str str )
   OWN-PAGES OWN-PAGES-U @ >str OWN-ROOT OWN-ROOT-U @ >str ;
: OWN-TREE ( -- ) MAP-STEP 1+ 1 do i negate i DB:PUT loop ;
\ Body k of round r into OWN-WANT.
: OWN-FILL ( n n -- ) {: k:n r:n :}
   OWN-LEN 0 do i 7 * k 13 * + r 101 * + 251 mod >U8 OWN-WANT i + c! loop ;
: OWN-WANT$ ( -- str ) OWN-WANT OWN-LEN >str ;
: OWN-PUT ( n -- ) {: r:n :}
   OWN-BODIES 0 do i r OWN-FILL OWN-KEY i + OWN-KIND OWN-WANT$ DB:PUT-BODY loop
   OWN-BODIES 0 do OWN-KEY i + DB:GET TTRUE OWN-POS i cells + ! loop ;
: OWN-READ ( n n -- ) {: k:n r:n :}
   k r OWN-FILL OWN-KEY k + OWN-POS k cells + @ {: key:n pos:n :}
   key pos OWN-GOT OWN-LEN DB:READ-BODY OWN-LEN T= OWN-KIND T=
   OWN-GOT OWN-LEN >str OWN-WANT$ T$=
   key pos OWN-WANT$ DB:BODY-MATCH? TTRUE ;
\ Round r's bodies written, then read; the pages the reads read and checked.
: OWN-ROUND ( n -- n ) {: r:n :}
   DB:TX-BEGIN r OWN-PUT [: OWN-BODIES 0 do i r OWN-READ loop ;] READS ;
10000 constant OWN-LONG-LEN
create OWN-LONG OWN-LONG-LEN allot
create OWN-LONG-GOT OWN-LONG-LEN allot
: OWN-LONG$ ( -- str ) OWN-LONG OWN-LONG-LEN >str ;
: OWN-LONG-POS ( -- n ) OWN-KEY DB:GET TTRUE ;
: OWN-LONG-READ ( n -- ) {: pos:n :}
   OWN-KEY pos OWN-LONG-GOT OWN-LONG-LEN DB:READ-BODY
   OWN-LONG-LEN T= OWN-KIND T=
   OWN-LONG-GOT OWN-LONG-LEN >str OWN-LONG$ T$=
   OWN-KEY pos OWN-LONG$ DB:BODY-MATCH? TTRUE ;
\ A new store's map spans two slots, so most of the first page of a body from
\ slot 2 on, and all of the next two, lie past it.
: OWN-PAST ( -- n )
   OWN-LONG-LEN 0 do i 11 * 251 mod >U8 OWN-LONG i + c! loop
   DB:TX-BEGIN OWN-KEY OWN-KIND OWN-LONG$ DB:PUT-BODY
   OWN-LONG-POS {: pos:n :} [: pos OWN-LONG-READ ;] READS DB:TX-ABORT ;
\ The same body committed to a new store by the handle whose map ends in its
\ first page, read at the position its transaction had, as a GET would grow the
\ map to the root first: the pages a second read of it reads.
: OWN-KEPT ( -- n )
   OWN-PATHS FS:REMOVE-FILE FS:REMOVE-FILE OWN-PATHS DB:CREATE-STORE
   [: OWN-KEY OWN-KIND OWN-LONG$ DB:PUT-BODY OWN-LONG-POS ;]
   DB:WITH-TRANSACTION {: pos:n :}
   pos OWN-LONG-READ [: pos OWN-LONG-READ ;] READS ;
: OWN-STEPS ( -- )
   OWN-PATHS DB:CREATE-STORE
   s" a transaction reads its own bodies past its map unchecked" T-LABEL
   OWN-PAST 0 T=
   ['] OWN-TREE DB:WITH-TRANSACTION DB:CLOSE
   OWN-PATHS DB:OPEN
   s" a transaction reads its own bodies unchecked" T-LABEL
   1 OWN-ROUND 0 T= DB:TX-ABORT
   s" after an abort a transaction reads its own new bodies unchecked" T-LABEL
   2 OWN-ROUND 0 T= DB:TX-ABORT DB:CLOSE
   s" a body across the end of its handle's map is checked once" T-LABEL
   OWN-KEPT 0 T= DB:CLOSE ;
: OWN-CASES ( -- )
   s" hb-db-own" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA OWN-DIR made STR:LEN BYTE-COPY made STR:LEN OWN-DIR-U !
   OWN-DIR$ s" pages" OWN-PAGES FS:JOIN-PATH OWN-PAGES-U !
   OWN-DIR$ s" root" OWN-ROOT FS:JOIN-PATH OWN-ROOT-U !
   [: OWN-HANDLE ['] OWN-STEPS DB:WITH-HANDLE ;]
   [: OWN-DIR$ FS:REMOVE-TREE ;] finally ;
[then]
HB-TARGET-WINDOWS? [if]
\ A Windows view spans only the committed pages the file held when mapped, so
\ a transaction's own pages lie past it and are read and checked.
: OWN-CASES ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
\ A store on /dev/shm's tmpfs, whose files refuse a no-wait read: FETCHED
\ marks the handle's map refused at its first refused read and answers
\ false then and after, so each page is read by READ-EXACT.
EXPORT DB:MAP?
EXPORT DB:MAP
EXPORT DB:MAP-REFUSED
$01021994 constant TMPFS-MAGIC   \ Linux's statfs f_type of tmpfs
create SHM-STAT 120 allot        \ struct statfs on 64-bit Linux
create SHM-MAKER DB:HANDLE-BYTES allot
\ Never used before its read, so its frame holds no page a skipped READ-EXACT
\ would leave there to pass SEALED.
create SHM-READER DB:HANDLE-BYTES allot
create SHM-DIR PATH-CAP allot
variable SHM-DIR-U
create SHM-PAGES PATH-CAP allot
variable SHM-PAGES-U
create SHM-ROOT PATH-CAP allot
variable SHM-ROOT-U
PROCESS-SYMBOLS
FUNCTION: STATFS statfs ( ^u8 ^u8 -- i32 ) ;FUNCTION
: SHM-TMPFS? ( -- bool )
   S\" /dev/shm\z" STR:DATA SHM-STAT STATFS 0=
   SHM-STAT LE:U64@ TMPFS-MAGIC = and ;
: SHM-DIR$ ( -- str ) SHM-DIR SHM-DIR-U @ >str ;
: SHM-PATHS ( -- str str )
   SHM-PAGES SHM-PAGES-U @ >str SHM-ROOT SHM-ROOT-U @ >str ;
: SHM-KEYS ( -- ) MAP-STEP 1+ 1 do i i DB:PUT loop ;
: SHM-ALL ( -- )
   true MAP-STEP 1+ 1 ?do i DB:GET swap i = and and loop TTRUE ;
: SHM-READ ( -- )
   s" a tmpfs store's first value reads back" T-LABEL
   1 DB:GET TTRUE 1 T=
   s" the first read on tmpfs marks the handle's map refused" T-LABEL
   MAP? TTRUE
   MAP? if MAP @ MAP-REFUSED @ 1 T= then
   s" a refused map's pages read back through READ-EXACT" T-LABEL
   ['] SHM-ALL READS 1 > TTRUE ;
: SHM-CASES ( -- )
   SHM-TMPFS? 0= if exit then
   s" /dev/shm" s" hb-db-shm" FS:MKTEMP-DIR-IN {: made:str :}
   made STR:DATA SHM-DIR made STR:LEN BYTE-COPY made STR:LEN SHM-DIR-U !
   SHM-DIR$ s" pages" SHM-PAGES FS:JOIN-PATH SHM-PAGES-U !
   SHM-DIR$ s" root" SHM-ROOT FS:JOIN-PATH SHM-ROOT-U !
   [: SHM-MAKER [: SHM-PATHS DB:CREATE-STORE ['] SHM-KEYS DB:WITH-TRANSACTION
         DB:CLOSE ;] DB:WITH-HANDLE
      SHM-READER SHM-PATHS ['] SHM-READ DB:WITH-READ ;]
   [: SHM-DIR$ FS:REMOVE-TREE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
\ PREAD-NOWAIT answers -1 off Linux, so no map is marked refused.
: SHM-CASES ( -- ) ;
[then]

: RUN ( -- )
   T-RESET
   FILE-FAULT-CASES
   FAULT-CASES
   COMMITS-CASES
   CUT-CASES
   TWIN-CASES
   CORRUPT-CASES
   MAP-CASES
   OWN-CASES
   SHM-CASES
   s" src/lib/db.f" s" COMMIT-PUBLICATION" s" DbCommit" TEST-FSM:TABLE-IS-MODEL
   TURN-CASES
   T-REPORT ;

RUN
;package
