\ Append-only native B+ tree for one cooperating writer and pinned readers.
\ Separate sibling page and root files; readers inside this engine are serial.
\ A page is marked in its pages file's map only after its bytes passed the
\ checks and only up to the marking handle's COMMITTED-END; nothing rewrites
\ or trims a committed page. A local open opens DATA before it reads the
\ root record, and CREATE-DATA makes a slot's pages file only after
\ PICK-SHADOW removed its root, so the record such a handle admits is DATA's
\ own or one written after DATA's pair was retired, which no writer touches
\ again (writers read the selector under the stable lock): the page ids it
\ names hold final bytes in DATA's file, and a read past its size fails. So
\ the root page a local open marks in ADMIT-ROOT, its read bounded by the
\ record's root, is sound before any confirm, even where DATA, opened at the
\ token's slot path, is no longer that token's pair.
require src/lib/error.f
require src/lib/fsm.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-anchored.f
require src/lib/fs-lock.f
require src/lib/fs-list.f
require src/lib/crypto/sha256.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/string.f
require src/lib/le.f
require src/lib/entropy.f
\ The caller owns zero-initialized, naturally aligned storage. Each handle
\ retains its descriptor, root, transaction and frames across borrows.
\ The lease is exclusive and task-local; a second handle may be nested.
require src/lib/task.f
require src/lib/time.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/log.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/adt/result.f
require src/lib/ffi-abi.f
require src/lib/native-compaction.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/lib/aio.f
HB-TARGET-LINUX? [if] require src/lib/inotify.f [then]
require src/lib/span.f

package DB
public
-10320 s" durable tree state does not permit the operation" ERROR:CODE E-STATE
-10321 s" durable tree page or root record is inconsistent" ERROR:CODE E-CORRUPT
-10322 s" durable tree files must be different siblings" ERROR:CODE E-PATH
-10323 s" another writer has the durable tree open, another session holds the served store to drop, or this task already holds the database's writer turn" ERROR:CODE E-BUSY
-10324 s" durable tree snapshot is read-only" ERROR:CODE E-READ-ONLY
-10325 s" bulk build requires an empty tree, strictly increasing keys and a count from 0 to MAX-PAGES" ERROR:CODE E-BULK
-10326 s" a range or a piece goes past the end of its body, or starts before it; give what lies within the body's length" ERROR:CODE E-RANGE
-10327 s" the store's own file work failed or met one of the store's limits, its stated reason saying which and why: the store or its host failed, not what the caller gave" ERROR:FAULT E-STORE-FILE
-10328 s" the served store's session ended or could not begin: its connection failed, or one side broke the protocol or runs another protocol or page version, its stated reason saying which; the connection, the socket's server or a side failed" ERROR:FAULT E-SESSION
-10329 s" a store name is 1 to 255 lowercase letters, digits and '-', and names a store that exists to attach, drop or copy it, or none that exists to create it or copy onto it: give such a name" ERROR:CODE E-STORE-NAME
-10350 s" a store that holds bodies reads a value above 0 at a key above 0 as a body's position, so it holds no plain value there: give a plain value a key below 0, or write a body with PUT-BODY or PUT-STREAM" ERROR:CODE E-PLAIN-VALUE
-10351 s" the served store's route refused the bearer token, answering the upgrade 401 or 403: admit this client to the route, or give a token it accepts" ERROR:CODE E-DENIED
-10352 s" a served store's route states an absolute socket path a unix address can hold and an HTTP path that is '/' then printable ASCII with no space: give the socket the server binds and the HTTP path it routes, such as /client-store" ERROR:CODE E-ROUTE
-10353 s" the served store's socket is served by another uid than the route states: state the uid the server runs as, or stop the process that bound the socket" ERROR:CODE E-PEER
-10354 s" the store's pages are whole but of another form than this open reads: a store of the form before is carried into a new one, read by DB:OLD-SNAPSHOT, and only the new one is opened to be served or written" ERROR:CODE E-FORMAT
\ Whether a throw is the store's rather than the work's that met it: the
\ store's own codes only, E-STORE-FILE among them, which DB throws for every
\ failure of its own files (FILE-CALL). A file code (E-FS-IO, E-FS-OPEN and
\ the like) is never the store's: the caller's own file work met it, and it
\ is that work's failure. Work that meets a store fault stops, and the next
\ run takes it from the last commit (docs/design.md, "Documents and durable
\ jobs"); a write that may have reached the disk has already ended the
\ process (FAULT).
: FAULT? ( n -- bool ) {: code:n :}
   code E-STATE = code E-CORRUPT = or code E-PATH = or code E-BUSY = or
   code E-READ-ONLY = or code E-BULK = or code E-STORE-FILE = or
   code E-SESSION = or code E-FORMAT = or ;
\ Run first after a CATCH around one of the store's own FS or FD calls, on the
\ code it caught: 0 does nothing; a file code (E-FS-IO, E-FS-SYNC, E-FS-OPEN,
\ E-FS-STAT, E-FS-CAPACITY, E-FS-LIST-OPEN, E-FS-LIST-READ or E-FS-LIST-ENTRY)
\ throws E-STORE-FILE stating that code's declared text, then on the next
\ line the text its throw stated, if any; any other code is thrown on
\ unchanged, its reason with it.
: FILE-FAULT ( n -- ) {: code:n :}
   code 0= if exit then
   code E-FS-IO = code E-FS-SYNC = or code E-FS-OPEN = or code E-FS-STAT = or
   code E-FS-CAPACITY = or code E-FS-LIST-OPEN = or code E-FS-LIST-READ = or
   code E-FS-LIST-ENTRY = or if
      code REASON:TEXT$ {: why:str :}
      REASON:OPEN code ERROR:TEXT$ REASON:APPEND
      why STR:LEN 0<> if S\" \n" REASON:APPEND why REASON:APPEND then
      E-STORE-FILE REASON:STOP
   then
   code throw ;
private
\ Throws code n, nonzero, that a CATCH took from the store's own file work,
\ as FILE-FAULT does; it never returns, so a caught result past
\ `code 0<> if code FILE-THROW then` reads as past `code throw`.
: FILE-THROW ( n -- ) {: code:n :} code FILE-FAULT code throw ;
\ Runs body, one of the store's own FS or FD calls, its file codes thrown as
\ E-STORE-FILE (FILE-FAULT).
: FILE-CALL ( R [ R -- S ] -- S ) {: body :}
   body catch {: code:n :} code 0<> if code FILE-THROW then ;
\ The bytes the open file f holds.
: FD-SIZE ( fd -- n ) ['] FS:FD-STAMP FILE-CALL nip nip ;
\ Appends to the open reason errno n's text and number on the next line,
\ `Input/output error (errno 5)`; nothing for 0.
: ERRNO+ ( n -- ) {: cause:n :}
   cause 0<> if
      S\" \n" REASON:APPEND cause FS:ERRNO$ REASON:APPEND
      s"  (errno " REASON:APPEND cause FMT:INT$ REASON:APPEND s" )" REASON:APPEND
   then ;
\ Throws code, stating the rule, then errno n's text and number (none for 0):
\ `the rule` and `Input/output error (errno 5)` on the next line.
: STATED-STOP ( n str n -- ) {: cause:n rule:str code:n :}
   REASON:OPEN rule REASON:APPEND  cause ERRNO+  code REASON:STOP ;
\ Throws E-STORE-FILE for a rule of the store's own file work, or one of the
\ store's limits, that failed, errno n as FS:ERRNO (0 for none), as
\ STATED-STOP states it.
: STORE-FAULT ( n str -- ) {: cause:n rule:str :}
   cause FS:CAUSE! cause rule E-STORE-FILE STATED-STOP ;
\ Throws E-PATH stating its issue, the path between two parts of it:
\ `the root record <path> exists already: ...`.
: PATH-STOP ( str str str -- ) {: before:str path:str after:str :}
   REASON:OPEN before REASON:APPEND path REASON:APPEND after REASON:APPEND
   E-PATH REASON:STOP ;
\ Throws E-PATH stating its issue, two paths between three parts of it.
: PATHS-STOP ( str str str str str -- )
   {: before:str one:str mid:str two:str after:str :}
   REASON:OPEN before REASON:APPEND one REASON:APPEND mid REASON:APPEND
   two REASON:APPEND after REASON:APPEND E-PATH REASON:STOP ;
\ Throws E-PATH for a pages file and a root record in different directories.
: APART-STOP ( str str -- ) {: pages:str root:str :}
   s" the pages file " pages s"  and the root record " root
   s"  are in different directories: a store's files are siblings, so give both one directory" PATHS-STOP ;
\ Per-process opt-in counters. IDs are stable within telemetry v1.
private
0 constant STAT-READ-BYTES
1 constant STAT-PAGE-READS
public
2 constant STAT-PAGE-WRITES
private
3 constant STAT-WRITE-BYTES
4 constant STAT-ROOT-OPENS
5 constant STAT-ROOT-PUBLISHES
6 constant STAT-RECOVERY-TRIMS
7 constant STAT-RECOVERY-BYTES
public
8 constant STAT-GETS
private
9 constant STAT-RANGES
10 constant STAT-COUNT

\ Little-endian, in slots of PAGE-BYTES numbered from one. A tree page is one
\ slot. A body stands at any 8-byte offset of the slots before its commit's
\ tree pages, and its position is that place in bytes, the first slot at
\ PAGE-BYTES, so above 0. It is its head (owner, kind and length, by UINT!),
\ its bytes and zeros to the next 8 bytes, cut into pieces of PIECE-BYTES, the
\ last one shorter, each ending in its own check word (PIECE-CHECK). The
\ bodies of a commit follow one another, and a fill takes what they leave of
\ their last slot: zeros, and in its last 8 bytes their check at their own
\ place (FILL-CHECK). The scratch overflow slot is cleared and never persisted.
\ A root record's version says the form: VERSION on a store without bodies,
\ BODY-VERSION on one with them. One of an earlier form's versions is E-FORMAT
\ at its open (ADMIT-ROOT): RECORD-VERSION's and COMPACT-RECORD-VERSION's,
\ bodies in pages, are OLD-SNAPSHOT's to read aside; 4's fill had no check.
\ A tree page's version says which check it carries (CHECK-DUE): PAGE-VERSION
\ on every page written, VERSION on those of a store from before it, which are
\ kept as they are.
\ A version stands twice in the head, added to PAGE-MAGIC in the first word
\ and alone in the second, so neither one changed word nor two flipped bits
\ turn one version into the other.
$5A42505041474530 constant PAGE-MAGIC
2 constant PAGE-VERSION
$5A4250524F4F5431 constant ROOT-MAGIC
1 constant VERSION
2 constant RECORD-VERSION
3 constant COMPACT-RECORD-VERSION
5 constant BODY-VERSION
512 constant PAGE-BYTES
4096 constant PIECE-BYTES
PIECE-BYTES 8 - constant PIECE-ROOM
\ The slots a piece may touch.
PIECE-BYTES PAGE-BYTES / 1+ constant PIECE-SLOTS
40 constant ENTRY-OFF
16 constant ENTRY-BYTES
29 constant MAX-COUNT
MAX-COUNT 1+ constant OVERFLOW
520 constant FRAME-BYTES
32 constant HEIGHT-LIMIT
48 constant ROOT-BYTES
\ A body's position fits a positive cell for every slot up to here.
$7FFFFFFFFFFFF constant MAX-PAGES

TASK:+USER ACTIVE-HANDLE ^u8
\ A word that holds throw is never copied into its callers: ACTIVE holds none.
: NO-HANDLE ( -- ^u8 ) E-STATE throw ;
: ACTIVE ( -- ^u8 ) ACTIVE-HANDLE @ dup 0= if drop NO-HANDLE then ;
: CELL-AT ( n -- ^n ) cells ACTIVE + CELL-VIEW ;
: ROOT-LENGTH ( -- ^n ) 1 CELL-AT ;
: DATA-FD ( -- ^n ) 2 CELL-AT ;
: LIVE? ( -- ^n ) 3 CELL-AT ;
: READER? ( -- ^n ) 4 CELL-AT ;
: TREE-ID ( -- ^n ) 5 CELL-AT ;
: GENERATION ( -- ^n ) 6 CELL-AT ;
: COMMITTED-ROOT ( -- ^n ) 7 CELL-AT ;
: COMMITTED-END ( -- ^n ) 8 CELL-AT ;
: WORK-ROOT ( -- ^n ) 9 CELL-AT ;
: WORK-END ( -- ^n ) 10 CELL-AT ;
: TX ( -- ^n ) 11 CELL-AT ;
: WALKING? ( -- ^n ) 12 CELL-AT ;
: COUNTING? ( -- ^n ) 13 CELL-AT ;
: RETIRED-BODY ( -- ^n ) 14 CELL-AT ;
15 cells constant FRAMES-OFFSET
: FRAMES ( -- ^u8 ) ACTIVE FRAMES-OFFSET + ;
FRAMES-OFFSET HEIGHT-LIMIT FRAME-BYTES * + constant SPLIT-BUFFER-OFFSET
: SPLIT-BUFFER ( -- ^u8 ) ACTIVE SPLIT-BUFFER-OFFSET + ;
SPLIT-BUFFER-OFFSET FRAME-BYTES + constant DELETE-LEFT-OFFSET
: DELETE-LEFT ( -- ^u8 ) ACTIVE DELETE-LEFT-OFFSET + ;
DELETE-LEFT-OFFSET FRAME-BYTES + constant DELETE-RIGHT-OFFSET
: DELETE-RIGHT ( -- ^u8 ) ACTIVE DELETE-RIGHT-OFFSET + ;
DELETE-RIGHT-OFFSET FRAME-BYTES + constant DELETE-PACK-OFFSET
: DELETE-PACK ( -- ^u8 ) ACTIVE DELETE-PACK-OFFSET + ;
DELETE-PACK-OFFSET FRAME-BYTES 2 * + constant MANIFEST-OFFSET
: MANIFEST ( -- ^u8 ) ACTIVE MANIFEST-OFFSET + ;
MANIFEST-OFFSET ROOT-BYTES + constant ROOT-NAME-OFFSET
: ROOT-NAME ( -- ^u8 ) ACTIVE ROOT-NAME-OFFSET + ;
\ The root path's slot is PATH-CAP rounded up to a cell, so the cells after it stay aligned.
ROOT-NAME-OFFSET PATH-CAP 1 cells + 1 - 1 cells / cells + constant COUNTERS-OFFSET
: COUNTERS ( -- ^u8 ) ACTIVE COUNTERS-OFFSET + ;
\ A bulk supplier or compaction hook can borrow a different store.
COUNTERS-OFFSET STAT-COUNT cells + constant SCRATCH-OFFSET
: SCRATCH ( n -- ^n ) cells SCRATCH-OFFSET + ACTIVE + CELL-VIEW ;
: BULK-PREVIOUS ( -- ^n ) 0 SCRATCH ;
: BULK-ID ( -- ^n ) 1 SCRATCH ;
: BULK-LEVEL ( -- ^n ) 2 SCRATCH ;
: COPY-END ( -- ^n ) 3 SCRATCH ;
\ The spill's descriptor plus one, zero while none: a file with no name in
\ the store's directory, never TMPDIR, which may be memory.
: SPILL-SLOT ( -- ^n ) 4 SCRATCH ;
: SPILL ( -- fd ) SPILL-SLOT @ 1- >FD ;
: DISK-END ( -- ^n ) 5 SCRATCH ;
: DIRTY? ( -- bool ) 11 SCRATCH @ 0<> ;
\ The region's base and pages: zero before the first change, a heap block up
\ to MEMORY-PAGES, then the spill's mapping, over at least the pages in use.
CAST: >BASE-CELL ( ^n -- ^^u8 )
: SPILL-BASE ( -- ^^u8 ) 11 SCRATCH >BASE-CELL ;
: SPILL-CAP ( -- ^n ) 12 SCRATCH ;
\ Committed slots never change, so what a kind byte says of its slot stays
\ true: plain stores suffice across tasks, as for a map's refused, which goes
\ only from 0 to 1.
\ The pages file mapped from byte 0, with the kinds of ids from+1 to cap: 0
\ unchecked, TREE-KIND a checked tree page, or which of the slot's 64 places
\ of 8 bytes, from 1, the piece of a body starts at that was checked last,
\ 64 more for one after its body's first;
\ fixed once linked, unmapped only with its map.
STRUCTURE extent OPAQUE DERIVE addr
   FIELD base ^u8
   FIELD cap n        \ pages mapped
   FIELD from n
   FIELD kinds ^u8    \ page id's at kinds + id - from - 1
   FIELD older ^extent \ NULL-PTR for the first
;STRUCTURE
\ One map per pages file, found in MAPS by dev, ino and tree; it holds the
\ file, so dev and ino are not reused while a mark in it stands.
STRUCTURE map OPAQUE DERIVE addr
   FIELD newest ^extent
   FIELD dev n
   FIELD ino n
   FIELD tree n
   FIELD token n      \ the token KEEP gave it, 0 for none: orders the database's keep only
   FIELD pins n       \ handles attached to it, plus one per database keep (map, shadow)
   FIELD next ^map    \ MAPS' link
   FIELD refused n    \ 0, then 1 once the file refuses a no-wait read (FETCHED)
;STRUCTURE
CAST: >MAP-CELL ( ^n -- ^^map )
: MAP? ( -- bool ) 6 SCRATCH @ 0<> ;
: MAP ( -- ^^map ) 6 SCRATCH >MAP-CELL ;
\ Closing the spill, the last descriptor of a file with no name, gives its
\ pages and blocks back.
\ BEGIN LEAN GENERATED DISCARD
: DISCARD ( -- )
   SPILL-SLOT @ 0<> if
      SPILL-BASE @ SPILL-CAP @ PAGE-BYTES * OS-FILE:UNMAP-FILE drop
      SPILL FD>N OS-FILE:CLOSE 0 SPILL-SLOT !
   else DIRTY? if
      HEAP:ALLOCATOR SPILL-BASE @ ALLOC:FREE
   then then
   0 11 SCRATCH ! 0 SPILL-CAP ! ;
\ END LEAN GENERATED DISCARD
\ A record store packs immutable values before the changed tree pages.
\ Two buffers suffice even when copying a body of many pieces.
: ROOT-VERSION ( -- ^n ) 7 SCRATCH ;
\ The last slot of bodies written, and the bytes in BODY-OUT, the slots after it.
: BODY-END ( -- ^n ) 8 SCRATCH ;
: BODY-USED ( -- ^n ) 9 SCRATCH ;
\ The position of BODY-OUT's first byte.
: OUT-AT ( -- n ) BODY-END @ 1+ PAGE-BYTES * ;
: BOOTSTRAP? ( -- ^n ) 10 SCRATCH ;
\ The newest extent of the handle's map it has seen; zero while it has none.
CAST: >EXTENT-CELL ( ^n -- ^^extent )
: EXTENT? ( -- bool ) 13 SCRATCH @ 0<> ;
: EXTENT ( -- ^^extent ) 13 SCRATCH >EXTENT-CELL ;
\ A served handle's cache, its token's cache record (CACHE, below), zero
\ for a local handle; and its server pin's request id, zero for none, as
\ for the writer's handle, whose pin END gives back.
: CACHED? ( -- bool ) 14 SCRATCH @ 0<> ;
: PIN-ID ( -- ^n ) 15 SCRATCH ;
\ The committed page the last DESCEND began at and the leaf it reached,
\ valid while DATA is one file: no committed page in it ever changes.
: LAST-ROOT ( -- ^n ) 16 SCRATCH ;
: LAST-LEAF ( -- ^n ) 17 SCRATCH ;
\ Which attachment to a map this is, no other's in this process; 0 while the
\ handle has none.
: ATTACHMENT ( -- ^n ) 18 SCRATCH ;
\ 1 while OLD-SNAPSHOT holds the handle, else 0.
: OLD? ( -- ^n ) 19 SCRATCH ;
\ Whether the handle's open is OLD-SNAPSHOT's to read, not a writer's that its
\ body put in the place of it.
: OLD-READ? ( -- bool ) OLD? @ READER? @ and 0<> ;
\ The place (MARKED) of the piece being written.
: PIECE-AT ( -- ^n ) 20 SCRATCH ;
\ The positions BODY-IN holds, from IN-AT up to IN-END, 0 for none, and the
\ place of the piece in it checked last, 0 for none.
: IN-AT ( -- ^n ) 21 SCRATCH ;
: IN-END ( -- ^n ) 22 SCRATCH ;
: IN-PIECE ( -- ^n ) 23 SCRATCH ;
\ The last slot before the open transaction's first body, while BODY-END is above 0.
: BODY-BASE ( -- ^n ) 24 SCRATCH ;
SCRATCH-OFFSET 25 cells + constant BODY-OFFSET
: BODY-OUT ( -- ^u8 ) ACTIVE BODY-OFFSET + ;
\ BODY-OUT takes less than a piece that waits and one more (SEAL-PIECE).
: BODY-IN ( -- ^u8 ) BODY-OUT PIECE-BYTES 2 * + ;
: FORGET-IN ( -- ) 0 IN-END ! 0 IN-PIECE ! ;
public
BODY-OFFSET PIECE-BYTES 2 * + PIECE-SLOTS PAGE-BYTES * + constant HANDLE-BYTES
\ The state is borrowed only during the call. Nested independent stores
\ restore the caller's binding even if the inner storage operation throws.
\ BEGIN LEAN GENERATED WITH-HANDLE
: WITH-HANDLE ( R ^u8 [ R -- S ] -- S ) {: handle:^u8 body :}
   handle 0= if E-STATE throw then
   handle CELL-VIEW {: lease:^n :}
   0 1 lease atomic-cas 0<> if E-BUSY throw then
   ACTIVE-HANDLE @ {: saved:^u8 :}
   handle ACTIVE-HANDLE !
   body [: saved ACTIVE-HANDLE ! 0 lease atomic! ;] finally ;
\ END LEAN GENERATED WITH-HANDLE

private
: STAT+ ( n n -- ) {: n:n stat:n :}
   COUNTING? @ 0<> if n COUNTERS stat cells + CELL-VIEW +! then ;

: DATA ( -- fd ) DATA-FD @ >FD ;
: ROOT$ ( -- str ) ROOT-NAME ROOT-LENGTH @ >str ;
: TRUE? ( -- ) LIVE? @ 0= if E-STATE throw then ;
: WRITER ( -- ) TRUE? READER? @ 0<> if E-READ-ONLY throw then ;
: IDLE ( -- ) WRITER TX @ 0<> WALKING? @ 0<> or if E-STATE throw then ;
\ MAP-GATE guards MAPS, every map's pins and extents and the database's map
\ and shadow; halts wait while it is held, so none leaves a count half changed.
TASK:FACILITY MAP-GATE
TYPED-VARIABLE MAPS ^map SCRATCH-ONLY \ the first map, NULL-PTR for none
\ Runs body holding the TASK:FACILITY at f, halts deferred so none cuts it.
\ Not reentrant: a GATE-HELD of f inside body gives f back as it returns.
: GATE-HELD ( R ^n [ R -- S ] -- S ) {: f:^n body :}
   TASK:DEFER-ENTER f TASK:GET
   body [: f TASK:RELEASE TASK:DEFER-LEAVE ;] finally ;
: GATED ( R [ R -- S ] -- S ) {: body :} MAP-GATE body GATE-HELD ;

\ Pages of an extent for page id: twice id, past the file's end; on Windows,
\ where a view stops at the end and bars a truncate, the committed pages held.
: EXTENT-PAGES ( n -- n )
   HB-TARGET-WINDOWS? if
      drop DATA ['] FS:FD-STAT FILE-CALL FS:STAT-SIZE@ PAGE-BYTES /
      COMMITTED-END @ min
   else 2 * then ;
\ An extent mapping the handle's pages file's first cap pages, with kinds
\ for the ids past from, older below it.
: NEW-EXTENT ( n n ^extent -- ^extent ) {: from:n cap:n older:^extent :}
   HEAP:ALLOCATOR [type] extent ALLOC:NEW {: e:^extent :}
   [: HEAP:ALLOCATOR cap from - ALLOC:BYTES drop e EXTENT-KINDS !
      DATA FD>N cap PAGE-BYTES * OS-FILE:MAP-READ MATCH nullable
         none OF OS-FILE:ERRNO s" the store's pages file could not be mapped" STORE-FAULT ENDOF
         some OF ENDOF
      ;MATCH e EXTENT-BASE ! ;] catch {: code:n :}
   code 0<> if
      HEAP:ALLOCATOR e EXTENT-KINDS @ ALLOC:FREE HEAP:ALLOCATOR e ALLOC:DELETE code throw
   then
   cap e EXTENT-CAP ! from e EXTENT-FROM ! older e EXTENT-OLDER ! e ;
\ A map of the handle's pages file, of dev, ino and tree, its one extent
\ made to cover end; neither pinned nor linked.
: MAKE-MAP ( n n n n -- ^map ) {: end:n tree:n dev:n ino:n :}
   HEAP:ALLOCATOR [type] map ALLOC:NEW {: m:^map :}
   [: 0 end EXTENT-PAGES NULL-PTR NEW-EXTENT ;] catch {: code:n :}
   code 0<> if HEAP:ALLOCATOR m ALLOC:DELETE code throw then
   m MAP-NEWEST ! tree m MAP-TREE ! dev m MAP-DEV ! ino m MAP-INO ! m ;
\ Under MAP-GATE: unless the newest extent covers page id, a newer one is
\ linked; on Windows only once EXTENT-PAGES is twice the newest's cap.
: GROW ( ^map n -- ) {: m:^map id:n :}
   m MAP-NEWEST @ EXTENT-CAP @ {: had:n :}
   id had <= if exit then
   id EXTENT-PAGES {: cap:n :}
   cap HB-TARGET-WINDOWS? if had 2 * else had 1+ then < if exit then
   had cap m MAP-NEWEST @ NEW-EXTENT m MAP-NEWEST ! ;
\ Under MAP-GATE: the map unlinked from MAPS, every extent unmapped and freed.
: FREE-MAP ( ^map -- ) {: m:^map :}
   MAPS @ m = if m MAP-NEXT @ MAPS ! else
      MAPS @ begin dup MAP-NEXT @ m <> while MAP-NEXT @ repeat
      m MAP-NEXT @ swap MAP-NEXT !
   then
   m MAP-NEWEST @ begin dup NULL-PTR <> while
      {: e:^extent :}
      e EXTENT-BASE @ e EXTENT-CAP @ PAGE-BYTES * OS-FILE:UNMAP-FILE drop
      HEAP:ALLOCATOR e EXTENT-KINDS @ ALLOC:FREE
      e EXTENT-OLDER @ HEAP:ALLOCATOR e ALLOC:DELETE
   repeat drop
   HEAP:ALLOCATOR m ALLOC:DELETE ;
\ Under MAP-GATE.
: DROP-PIN ( ^map -- ) {: m:^map :}
   -1 m MAP-PINS +! m MAP-PINS @ 0= if m FREE-MAP then ;
\ ---- the served store's wire, and its client's session ----
\ The wire, after the 101 DB:SERVE writes: frames of a kind (u8), the body's
\ length (u32 LE) and the body; integers are u64 LE, slots their 512 stored
\ bytes. HELLO comes first; the others once the session serves an attach.
\   HELLO   protocol, PAGE-VERSION, op (u8: attach, create, drop or copy),
\           name (u8 length, bytes), and for a copy the target's name
\           (u8 length, bytes):
\           WELCOME (empty), or REFUSED: reason (u8), PROTOCOL,
\           PAGE-VERSION
\   PIN     id: PINNED, id, token, root record (ROOT-BYTES)
\   UNPIN   id of the PIN; no answer
\   FETCH   id, token, first slot, count: FETCHED, id, then the slots
\   TURN    id: GRANTED, id, token, root record, once the session's writer
\           task holds the store's writer turn; the token is pinned for id
\           until END
\   PAGES   first slot, negated where the slots are of bodies, then the
\           slots, all of bodies or none, CHUNK-PAGES at most: no answer
\   COMMIT  id, root record: COMMITTED, id, generation
\   END     (empty): no answer
\ PROTOCOL changes with any change to the frames, their limits, the root
\ record or the page layout; a HELLO with any other number, or another
\ PAGE-VERSION, is refused.
private
5 constant PROTOCOL
1 constant HELLO-KIND
2 constant WELCOME-KIND
3 constant REFUSED-KIND
4 constant PIN-KIND
5 constant PINNED-KIND
6 constant UNPIN-KIND
7 constant FETCH-KIND
8 constant FETCHED-KIND
9 constant TURN-KIND
10 constant GRANTED-KIND
11 constant PAGES-KIND
12 constant COMMIT-KIND
13 constant COMMITTED-KIND
14 constant END-KIND
1 constant ATTACH-OP
2 constant CREATE-OP
3 constant DROP-OP
4 constant COPY-OP
1 constant MISMATCH-REASON
2 constant MISSING-REASON
3 constant EXISTS-REASON
4 constant BUSY-REASON
5 constant NAME-REASON
5 constant HEAD-BYTES      \ a frame's kind and body length
18 constant HELLO-FIXED    \ HELLO's body before the name's bytes
HELLO-FIXED 511 + constant HELLO-MOST \ a copy's, with two names of 255
\ A client's FETCH asks for the aligned block of FETCH-PAGES slots around an
\ absent one, 64 KiB, as its reader waits a round trip for each, a
\ millisecond where another host serves; one of more is a violation. Its
\ FETCHED holds the send gate until the socket has taken it all; a halt of
\ the server's session waits for one send slice of it at most, whether or
\ not the client reads (TRANSMIT).
128 constant FETCH-PAGES
\ The most slots of each PAGES SYNC-PAGES sends, 4 KiB: nobody waits for one,
\ so more would save no round trip. One of more is a violation.
8 constant CHUNK-PAGES
\ The longest answer body a client takes, FETCHED's id and block, and the
\ longest frame it sends, PAGES' head, first page id and pages.
FETCH-PAGES PAGE-BYTES * 8 + constant ANSWER-CAP
CHUNK-PAGES PAGE-BYTES * 8 + HEAD-BYTES + constant SEND-CAP
\ GRANTED's body: id, token and root record.
16 ROOT-BYTES + constant GRANTED-BYTES
: HEAD! ( u8 n ^u8 -- ) {: kind:u8 len:n p:^u8 :} kind p c! len p 1 + LE:U32! ;

\ The client's session machine, one per attached database, in its served
\ record's state (spec/DbServe.tla's client lane):
\   connecting --WELCOME read; the reader task started--> live
\   connecting --REFUSED and the server's end of stream read, a socket
\     served by another uid than the route's, a failed handshake, no 101
\     within UPGRADE-MS or a halt in a handshake read's
\     wait: ATTACH's false, throw or halt; the record freed--> closed
\   connecting --WELCOME read, the reader task failing to start: the
\     database detached, its paths empty; the record freed--> closed
\   live --the reader task meets the end of stream, a failed read or an
\     answer that breaks the protocol; or a send fails: the socket shut
\     down, every waiter woken--> lost (Eof)
\   live --a halt served in a COMMIT's wait, or a send slice that ends
\     with no room in the socket, the server having freed none for
\     SEND-SLICE-MS, from a halted task or while a halted task waits for
\     the send gate (PUT-OUT): the socket shut down, every waiter
\     woken--> lost
\   live, lost --DB:DETACH, holding the local writer turn, which no writer
\     holds or waits for, and the database's gate, no handle open or
\     opening, so no request waiting: the database marked detached under
\     that gate; then the socket's sending side shut down and the reader's
\     end awaited: the server's end of stream, which DB:SERVE sends once it
\     has listed the session as releasing, or the session's loss, and for a
\     halted task, its halt coming before or in the wait, nothing; then the
\     socket shut down, the reader joined, the socket and every cache
\     closed, a halt in the wait included--> closed
\ In lost every waiting request and every later one throws E-SESSION,
\ stating why the session was lost.
0 constant C-CONNECTING
1 constant C-LIVE
2 constant C-LOST
3 constant C-CLOSED
\ A request's machine: sent --its answer handed over by id--> answered;
\ sent --the session lost--> lost; sent --a halt served in its wait, its
\ abandon step run: a TURN none (the writer's END follows), a PIN UNPIN,
\ a FETCH none, a COMMIT the session lost--> abandoned. Its record is
\ registered before its frame is sent and unlinked however its wait ends,
\ so only an abandoned request's answer finds no waiter.
0 constant Q-WAITING
1 constant Q-ANSWERED

\ A token's cache: one unnamed file in the cache directory holding slot id
\ at (id-1) x PAGE-BYTES, as the pages file does; a slot is present once a
\ FETCHED wrote it or this client's own commit of it is COMMITTED, one bit
\ per slot under the cache's gate. Its owner is its served record. It
\ closes once no handle holds it and its token is not the latest.
STRUCTURE cache DERIVE addr
   FIELD next ^cache
   FIELD owner n              \ the served record, PTR>N
   FIELD token n
   FIELD fd n
   FIELD refs n               \ handles open on it
   FIELD bits ^VEC:vector<u8> \ presence, page id's at bit id-1
   BUFFER gate TASK:FACILITY-BYTES
;STRUCTURE
CAST: >CACHE-CELL ( ^n -- ^^cache )
: CACHE ( -- ^^cache ) 14 SCRATCH >CACHE-CELL ;
\ A request waiting for its answer: of kind, its body want bytes long,
\ written into answer by the reader task under the session's gate.
STRUCTURE pending DERIVE addr
   FIELD next ^pending
   FIELD id n
   FIELD task ^n              \ TASK:SELF, which the reader task wakes
   FIELD kind n
   FIELD want n
   FIELD state n              \ Q-WAITING or Q-ANSWERED
   FIELD answer ^u8           \ want bytes
;STRUCTURE
\ A task waiting for a session's send gate (OUTGOING), held in its own
\ OWN-SENDER slot: a task waits for one send gate at a time, and its slot
\ is linked only while it does, so linking takes no allocation.
STRUCTURE sender DERIVE addr
   FIELD next ^sender
   FIELD task ^n              \ TASK:SELF, NULL-PTR on main
;STRUCTURE
TASK:+USER OWN-SENDER sender
\ An attached database's session (DATABASE-SERVED). The gate guards state,
\ why, errno, next-id, first, senders, handles, caches and latest; the
\ send gate every frame sent, built in out; in is the reader task's.
STRUCTURE remote DERIVE addr
   FIELD conn TCP4:connection
   FIELD dialed n             \ 1 once the connection is made
   FIELD upgrade-by n         \ the 101's deadline, MONO-NS, which DIAL sets
   FIELD state n              \ C-CONNECTING, C-LIVE, C-LOST or C-CLOSED
   FIELD why str              \ why it was lost, and the errno, 0 for none
   FIELD errno n
   FIELD reader ^n            \ the reader task, NULL-PTR before it starts
   FIELD read-end n           \ 1 once the reader task's loop has ended
   FIELD closing n            \ 1 once DETACH awaits the reader's end
   FIELD closer ^n            \ DETACH's task, which the reader's end wakes
   FIELD next-id n
   FIELD first ^pending       \ the requests waiting
   FIELD handles n            \ handles open, and opening
   FIELD caches ^cache
   FIELD latest n             \ the newest token PINNED or GRANTED gave
   FIELD dir n                \ the cache directory's descriptor plus one
   FIELD root-len n
   FIELD pages-len n
   BUFFER gate TASK:FACILITY-BYTES
   BUFFER send-gate TASK:FACILITY-BYTES
   FIELD senders ^sender      \ the tasks waiting for the send gate
   FIELD out ^u8              \ SEND-CAP bytes
   FIELD in ^u8               \ ANSWER-CAP bytes
   FIELD names ^u8            \ <cache dir>/root, then /pages, PATH-CAP
                              \ each: names nothing makes
   BUFFER granted GRANTED-BYTES
   BUFFER name 64             \ a cache file's name where there is no O_TMPFILE
   FIELD store-len n          \ the store's name, which ATTACH keeps before
   BUFFER store 255           \ the record is shared
;STRUCTURE
CAST: >REMOTE ( n -- ^remote )
: OWNER ( ^cache -- ^remote ) CACHE-OWNER @ >REMOTE ;
: OUT-BUF ( ^remote -- ^u8 ) REMOTE-OUT @ ;
: IN-BUF ( ^remote -- ^u8 ) REMOTE-IN @ ;
: ROOT-AT$ ( ^remote -- ^u8 ) REMOTE-NAMES @ ;
: PAGES-AT$ ( ^remote -- ^u8 ) REMOTE-NAMES @ PATH-CAP + ;
: GRANTED-BUF ( ^remote -- ^u8 ) REMOTE-GRANTED span> drop ;
: ANSWER-BUF ( ^pending -- ^u8 ) PENDING-ANSWER @ ;

: GUARDED ( R ^remote [ R -- S ] -- S ) {: r:^remote body :}
   r REMOTE-GATE span> drop CELL-VIEW body GATE-HELD ;
\ Under the gate: the calling task's OWN-SENDER slot linked in senders.
: LINK-SENDER ( ^remote -- ) {: r:^remote :}
   OWN-SENDER {: w:^sender :}
   TASK:SELF w SENDER-TASK !
   r REMOTE-SENDERS @ w SENDER-NEXT !  w r REMOTE-SENDERS ! ;
\ Under the gate: the calling task's OWN-SENDER slot unlinked from senders.
: UNLINK-SENDER ( ^remote -- ) {: r:^remote :}
   OWN-SENDER {: w:^sender :}
   r REMOTE-SENDERS @ w = if w SENDER-NEXT @ r REMOTE-SENDERS ! exit then
   r REMOTE-SENDERS @ begin dup SENDER-NEXT @ w <> while SENDER-NEXT @ repeat
   w SENDER-NEXT @ swap SENDER-NEXT ! ;
\ Under the gate: whether a task waiting for the send gate is halted.
: HALTED-SENDER? ( ^remote -- bool ) {: r:^remote :}
   r REMOTE-SENDERS @ begin dup NULL-PTR <> while
      dup SENDER-TASK @ TASK:HALT-REQUESTED? if drop true exit then
      SENDER-NEXT @
   repeat drop false ;
: STORE-NAME! ( str ^remote -- ) {: name:str r:^remote :}
   name STR:DATA r REMOTE-STORE span> drop name STR:LEN BYTE-COPY
   name STR:LEN r REMOTE-STORE-LEN ! ;
: STORE-NAME$ ( ^remote -- str )
   dup REMOTE-STORE span> drop swap REMOTE-STORE-LEN @ >str ;
\ A lost session's warn line, its why and errno e's text as E-SESSION
\ states them: `session lost, store <name>: <why>[: <errno text> (errno
\ <e>)]`. Its loss set both, so they are read unguarded, as ENDED does.
: LOSS-LINE ( ^remote -- ) {: r:^remote :}
   r REMOTE-ERRNO @ r REMOTE-WHY @ {: e:n why:str :}
   LOG:WARN s" served-store" LOG:LINE
   s" session lost, store " LOG:TEXT+ r STORE-NAME$ LOG:TEXT+
   s" : " LOG:TEXT+ why LOG:TEXT+
   e 0<> if
      s" : " LOG:TEXT+ e FS:ERRNO$ LOG:TEXT+
      s"  (errno " LOG:TEXT+ e LOG:INT+ s" )" LOG:TEXT+
   then LOG:;LINE ;
\ Runs body holding the send gate, which every task sending on the
\ connection takes: frames stay whole and in order, and a halt cuts none
\ but by losing the session (PUT-OUT). It is never taken under the gate.
\ The task is in senders from before it waits for the send gate until it
\ holds it, so a halt that comes before or in that wait cuts the sender
\ ahead of it (PUT-OUT). senders changes under the gate, taken alone or
\ under the send gate, never the reverse, so neither waits on the other;
\ nothing between the link and the unlink throws or serves a halt. body's
\ last answer is PUT-OUT's: true when it lost the live session, whose warn line
\ (LOSS-LINE) is then written once the send gate is released, so no task
\ waiting for the gate waits for this one's write to stderr.
: OUTGOING ( R ^remote [ R -- S bool ] -- S ) {: r:^remote body :}
   r [: r LINK-SENDER ;] GUARDED
   r REMOTE-SEND-GATE span> drop CELL-VIEW
   [: r [: r UNLINK-SENDER ;] GUARDED body execute ;] GATE-HELD
   if r LOSS-LINE then ;
: C-GATED ( R ^cache [ R -- S ] -- S ) {: c:^cache body :}
   c CACHE-GATE span> drop CELL-VIEW body GATE-HELD ;

\ Under the gate: a live session lost (spec Eof), errno e and why kept,
\ every waiting request's task woken to throw E-SESSION: true; false for
\ a session not live: connecting, lost already, or closed by DB:DETACH.
: MARK-LOST ( n str ^remote -- bool ) {: e:n why:str r:^remote :}
   r REMOTE-STATE atomic@ C-LIVE <> if false exit then
   why r REMOTE-WHY !  e r REMOTE-ERRNO !  C-LOST r REMOTE-STATE atomic!
   r REMOTE-FIRST @ begin dup NULL-PTR <> while
      dup PENDING-TASK @ TASK:WAKE PENDING-NEXT @
   repeat drop true ;
\ The session lost, then its socket shut down, so the server ends it too:
\ true for a live session's loss, whose warn line (LOSS-LINE) the caller
\ writes once, holding neither the gate nor the send gate. DB:DETACH marks
\ the session closed before it ends the stream, so the end it asks for owes
\ none.
: LOSE? ( n str ^remote -- bool ) {: e:n why:str r:^remote :}
   r [: e why r MARK-LOST ;] GUARDED
   r REMOTE-CONN @ TCP4:BOTH TCP4:SHUTDOWN drop ;
\ LOSE?, its owed line written; never under the send gate (OUTGOING).
: LOSE ( n str ^remote -- ) {: r:^remote :} r LOSE? if r LOSS-LINE then ;
\ Throws E-SESSION stating why the session was lost.
: ENDED ( ^remote -- ) {: r:^remote :}
   r REMOTE-ERRNO @ r REMOTE-WHY @ E-SESSION STATED-STOP ;

CAST: BLEN>N ( NUMBER:byte-len -- n )
\ Under the send gate: the out buffer's first n bytes written in send
\ slices (TCP4:SEND-SLICE), a TASK:PAUSE after each that leaves bytes; a
\ session no longer live sends nothing (the spec's Send on a lost
\ connection), and a failed write loses it. After a slice that ends with
\ no room in the socket, the server having freed none for SEND-SLICE-MS, a
\ task for which TASK:HALTED? holds (its halt pending or unwinding, halts
\ deferred or not), or any task while one in senders (OUTGOING) is halted,
\ loses the session, as a cut frame breaks the stream, so no frame, its
\ own or one ahead of it, holds a halted task past SEND-SLICE-MS of a
\ stalled server; a slice that moved some bytes is flow control, never
\ cut. True when it lost the live session, its warn line owed (LOSE?).
: PUT-OUT ( n ^remote -- bool ) {: len:n r:^remote :}
   r REMOTE-STATE atomic@ C-LIVE <> if false exit then
   0 begin {: sent:n :}
      r REMOTE-CONN @ r OUT-BUF sent + len sent - >str TCP4:SEND-SLICE
      MATCH TCP4:slice-result
         moved OF BLEN>N sent + ENDOF
         empty OF
            TASK:HALTED? if
               0 s" a halted task's send slice ended with no room in the socket, the server having freed none for SEND-SLICE-MS"
               r LOSE? exit
            then
            r [: r HALTED-SENDER? ;] GUARDED if
               0 s" a halted task's frame waited behind a send slice that ended with no room in the socket, the server having freed none for SEND-SLICE-MS"
               r LOSE? exit
            then sent ENDOF
         failed OF TCP4:ERRNO>N s" the served store's connection failed a write" r LOSE? exit ENDOF
      ;MATCH
      dup len >= if drop false exit then
      TASK:PAUSE
   again ;
\ PIN, UNPIN or TURN for request id sent.
: SEND-ID ( u8 n ^remote -- ) {: kind:u8 id:n r:^remote :}
   r [: kind 8 r OUT-BUF HEAD!  id r OUT-BUF HEAD-BYTES + LE:U64!
      HEAD-BYTES 8 + r PUT-OUT ;] OUTGOING ;
: SEND-END ( ^remote -- ) {: r:^remote :}
   r [: END-KIND 0 r OUT-BUF HEAD! HEAD-BYTES r PUT-OUT ;] OUTGOING ;

\ Under the gate: the cache of token, NULL-PTR for none.
: FIND-CACHE ( n ^remote -- ^cache ) {: token:n r:^remote :}
   r REMOTE-CACHES @ begin dup NULL-PTR <> while
      dup CACHE-TOKEN @ token = if exit then CACHE-NEXT @
   repeat ;
\ Under the gate: the cache unlinked, its file closed and its record freed.
: FREE-CACHE ( ^cache ^remote -- ) {: c:^cache r:^remote :}
   r REMOTE-CACHES @ c = if c CACHE-NEXT @ r REMOTE-CACHES ! else
      r REMOTE-CACHES @ begin dup CACHE-NEXT @ c <> while CACHE-NEXT @ repeat
      c CACHE-NEXT @ swap CACHE-NEXT !
   then
   c CACHE-FD @ OS-FILE:CLOSE  c CACHE-BITS @ VEC:DELETE
   HEAP:ALLOCATOR c ALLOC:DELETE ;
\ Under the gate: a cache no handle holds closed, unless its token is the
\ latest.
: RETIRE-CACHE ( ^cache ^remote -- ) {: c:^cache r:^remote :}
   c CACHE-REFS @ 0= c CACHE-TOKEN @ r REMOTE-LATEST @ <> and if
      c r FREE-CACHE
   then ;
\ Under the gate: one handle's hold on the cache given back.
: DROP-CACHE ( ^cache ^remote -- ) {: c:^cache r:^remote :}
   -1 c CACHE-REFS +!  c r RETIRE-CACHE ;
\ UNPIN's served branch (spec RUnpin): the pin given back (a lost session
\ drops it, a writer has none), the cache given back, the handle uncounted.
: RELEASE-SERVED ( -- )
   CACHE @ {: c:^cache :}  PIN-ID @ {: id:n :}
   0 14 SCRATCH !  0 PIN-ID !
   c OWNER {: r:^remote :}
   id 0<> if UNPIN-KIND id r SEND-ID then
   r [: c r DROP-CACHE  -1 r REMOTE-HANDLES +! ;] GUARDED ;

\ Gives back a served handle's pin and cache, else the writer's flock a map
\ outliving DATA's close would hold; then the map pin. Throws nothing.
: UNPIN ( -- )
   CACHED? if RELEASE-SERVED else
      READER? @ 0= if [: DATA FS-LOCK:RELEASE ;] catch drop then
   then
   MAP? 0= if exit then
   MAP @ {: m:^map :}
   0 13 SCRATCH ! 0 6 SCRATCH ! 0 ATTACHMENT !
   [: m DROP-PIN ;] GATED ;
\ GROW of the handle's map for page id; its EXTENT then the map's newest.
: REACH ( n -- ) {: id:n :}
   MAP @ {: m:^map :}
   [: m id GROW m MAP-NEWEST @ EXTENT ! ;] GATED ;
\ Under MAP-GATE: the map in MAPS of dev, ino and TREE-ID, else one made to
\ cover COMMITTED-END and linked; NULL-PTR where a Windows file has no page.
: FILE-MAP ( n n -- ^map ) {: dev:n ino:n :}
   MAPS @ begin dup NULL-PTR <> while
      dup MAP-DEV @ dev = over MAP-INO @ ino = and over MAP-TREE @ TREE-ID @ = and
      if exit then
      MAP-NEXT @
   repeat drop
   COMMITTED-END @ EXTENT-PAGES 0 > 0= if NULL-PTR exit then
   COMMITTED-END @ TREE-ID @ dev ino MAKE-MAP MAPS @ over MAP-NEXT ! dup MAPS ! ;
\ The attachments made so far, under MAP-GATE.
variable ATTACHES
\ The handle, which has no map, attached to its file's map (FILE-MAP), if
\ any, and pinned, GROW asked to cover COMMITTED-END.
: TAKE-MAP ( -- )
   DATA ['] FS:FD-STAT FILE-CALL FS:STAT-DEV@ FS:STAT-INO@ {: dev:n ino:n :}
   [: dev ino FILE-MAP dup NULL-PTR <> if
         dup COMMITTED-END @ GROW 1 over MAP-PINS +! dup MAP ! MAP-NEWEST @ EXTENT !
         1 ATTACHES +! ATTACHES @ ATTACHMENT !
      else drop then ;] GATED ;
\ The kinds byte of page id, which ends at slot last or before, NULL-PTR past
\ COMMITTED-END or where no map covers last; the first call attaches the
\ handle, and a last past EXTENT REACHes.
: KIND-AT ( n n -- ^u8 ) {: id:n last:n :}
   id 0 > id COMMITTED-END @ <= and 0= if NULL-PTR exit then
   EXTENT @ dup NULL-PTR = if
      drop TAKE-MAP EXTENT @
      dup NULL-PTR = if drop NULL-PTR exit then
   then
   last over EXTENT-CAP @ > if
      drop last REACH EXTENT @
      last over EXTENT-CAP @ > if drop NULL-PTR exit then
   then
   begin dup EXTENT-FROM @ dup id >=
   while drop EXTENT-OLDER @ repeat
   {: e:^extent from:n :} e EXTENT-KINDS @ id from - 1- + ;
\ Asked only for a page the handle's EXTENT covers to its last slot, one
\ KIND-AT or OWN? answered.
: MAPPED ( n -- ^u8 ) 1- PAGE-BYTES * EXTENT @ EXTENT-BASE @ swap + ;
\ The kind of the page KIND-AT is asked for, 0 where it has no byte.
: KIND ( n n -- n ) KIND-AT dup NULL-PTR = if drop 0 else c@ then ;
\ Two handles of one process may check one unmarked page at once and both
\ store its kind: each is true, and a claim would make readers wait.
: KIND! ( n n u8 -- ) {: id:n last:n kind:u8 :}
   id last KIND-AT dup NULL-PTR = if drop else kind swap c! then ;
PAGE-BYTES 8 / constant PLACES
PLACES 2 * 1+ constant TREE-KIND
: TREE? ( n -- bool ) dup KIND TREE-KIND = ;
: TREE! ( n -- ) dup TREE-KIND KIND! ;
\ Slot id and the last slot that a piece which starts in it can touch.
: BODY-SPAN ( n -- n n ) dup PIECE-SLOTS + 1- COMMITTED-END @ min ;
\ A piece's place is its position, negated for one after its body's first, so
\ that neither its check nor its mark lets it pass for a body of its own.
\ The piece at place in the map, NULL-PTR unless it is the one its slot is
\ marked with.
: MARKED ( n -- ^u8 ) {: place:n :}
   place abs PAGE-BYTES /mod {: off:n id:n :}
   id BODY-SPAN KIND place 0< if PLACES - then 1- 8 * off =
   if id MAPPED off + else NULL-PTR then ;
: MARKED! ( n -- ) {: place:n :}
   place abs PAGE-BYTES /mod BODY-SPAN rot 8 / 1+ place 0< if PLACES + then >U8 KIND! ;
\ Before OUT-AT a slot past COMMITTED-END is one the open transaction wrote
\ and nothing rewrites, so the map answers the bytes of a body there, from pos
\ up to end, with no check once it covers them. A Windows extent stops at
\ COMMITTED-END, so there no map holds such a slot.
: OWN? ( n n -- bool ) {: pos:n end:n :}
   HB-TARGET-WINDOWS? if false exit then
   pos PAGE-BYTES / COMMITTED-END @ > EXTENT? and end OUT-AT <= and 0= if false exit then
   end 1- PAGE-BYTES / {: last:n :}
   last EXTENT @ EXTENT-CAP @ > if last REACH then
   last EXTENT @ EXTENT-CAP @ <= ;

\ BEGIN LEAN GENERATED DROP-DATA
: DROP-DATA ( -- )
   LIVE? @ 0<> if
      DISCARD UNPIN 0 LIVE? ! 0 READER? ! 0 TX ! 0 WALKING? !
      DATA FD>N OS-FILE:CLOSE
   then ;
\ END LEAN GENERATED DROP-DATA

: PARENT-LEN ( str -- n ) {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ 47 = if drop i 1+ then loop ;

: PARENT ( str -- str )
   dup PARENT-LEN dup 0= if 2drop s" ." else >r STR:DATA r> >str then ;

\ The reasons of a store file that failed a check, opened only on the
\ throwing path; the caller's `E-CORRUPT REASON:STOP` throws each, so a
\ word's E-CORRUPT stays in its text.
\ Appends to the open reason the active handle's store: its root path, or,
\ for a served handle, whose root path `<dir>/root` names no file, `served
\ store <name> (cache directory <dir>)`.
: STORE+ ( -- )
   CACHED? 0= if ROOT$ REASON:APPEND exit then
   s" served store " REASON:APPEND CACHE @ OWNER STORE-NAME$ REASON:APPEND
   s"  (cache directory " REASON:APPEND
   ROOT-NAME ROOT$ PARENT-LEN 1- 1 max >str REASON:APPEND s" )" REASON:APPEND ;
\ Appends to the open reason `: <check>`.
: CHECK+ ( str -- ) s" : " REASON:APPEND REASON:APPEND ;
\ Opens the reason `<path>: <check>` of the file at path.
: PATH-REASON ( str str -- ) {: path:str check:str :}
   REASON:OPEN path REASON:APPEND check CHECK+ ;
\ Names the store if a handle is active; a detached codec has none.
: FILE-REASON ( str -- ) {: check:str :} REASON:OPEN ACTIVE-HANDLE @ NULL-PTR <> if STORE+ check CHECK+ else check REASON:APPEND then ;
\ Opens the reason `page <n> of `, its subject the caller's to append.
: PAGE-OPEN ( n -- ) {: id:n :}
   REASON:OPEN s" page " REASON:APPEND id FMT:INT$ REASON:APPEND s"  of " REASON:APPEND ;
\ Opens the reason `page <n> of <store>: <check>` of the active handle's
\ page n (STORE+).
: PAGE-REASON ( n str -- ) {: id:n check:str :} id PAGE-OPEN STORE+ check CHECK+ ;

: PATHS ( str str -- ) {: pages:str root:str :}
   LIVE? @ 0<> if E-STATE throw then
   pages STR:LEN 0= root STR:LEN 0= or if
      s" a store's pages and root paths are both set: give each a path" E-PATH REASON:THROW
   then
   root STR:LEN PATH-CAP > if
      REASON:OPEN s" the root path " REASON:APPEND root REASON:APPEND
      s"  is longer than the " REASON:APPEND PATH-CAP FMT:INT$ REASON:APPEND
      s"  bytes a store's root path may be: give a shorter one" REASON:APPEND
      E-PATH REASON:STOP
   then
   pages root STR:= if
      s" the pages file and the root record are both " pages
      s" : give the store's two files different names" PATH-STOP
   then
   pages PARENT-LEN {: at:n :}
   root PARENT-LEN at <> if pages root APART-STOP then
   pages STR:DATA at >str root STR:DATA at >str STR:= 0= if pages root APART-STOP then
   root STR:DATA ROOT-NAME root STR:LEN BYTE-COPY
   root STR:LEN ROOT-LENGTH ! ;

\ BEGIN LEAN GENERATED ADOPT
: ADOPT ( fd -- )
   FD>N DATA-FD ! 1 LIVE? ! 0 LAST-ROOT ! 0 RETIRED-BODY ! ;
\ END LEAN GENERATED ADOPT

: OPEN-READ-FD ( str -- fd ) {: path:str :}
   \ POSIX read-only access, preserving no-follow and close-on-exec.
   path FS:>PATHZ OS-FILE:RDWR-NOFOLLOW-FLAGS 3 invert and 0
   OS-FILE:OPEN-ERRNO {: f:n :}
   f 0 < if path ['] FS:OPEN-CALL-FAIL FILE-CALL then f >FD ;

: TAKE-LOCK ( -- ) DATA ['] FS-LOCK:TRY FILE-CALL 0= if E-BUSY throw then ;

: CREATE-DATA ( str -- fd ) {: path:str :}
   \ CREATE-NEW uses POSIX O_WRONLY; preserve its exclusive and CLOEXEC flags.
   path FS:>PATHZ OS-FILE:CREATE-NEW-FLAGS 1 invert and 2 or 384
   OS-FILE:OPEN-ERRNO {: f:n :}
   f 0 < if path ['] FS:OPEN-CALL-FAIL FILE-CALL then f >FD ;

\ BEGIN LEAN GENERATED CREATE-STORE-DATA
: CREATE-STORE-DATA ( str -- fd ) {: path:str :}
   0 >FD [: drop path CREATE-DATA ;] catch {: code:n :}
   code E-STORE-FILE = FS:ERRNO FS:EEXIST = and if
      [: LOG:WARN s" native-store" LOG:LINE
         s" create refused: DATA path already exists; left untouched; use fresh offline paths" LOG:TEXT+
         LOG:;LINE ;] catch drop
      FS:EEXIST FS:CAUSE! path ['] FS:OPEN-FAIL FILE-CALL
   then
   code 0<> if code throw then ;
\ END LEAN GENERATED CREATE-STORE-DATA

: CHECKSUM ( ^u8 n -- n ) {: addr:^ len:n :}
   $CBF29CE484222325 len 0 ?do addr i + c@ xor $100000001B3 * loop ;

\ Three lanes take the words before the check of a tree page or a piece of a
\ body in turn, word i to lane i mod 3, none waiting for another, and
\ are joined at the end. Every step is one-to-one in the lane and in what it
\ takes, so one changed word always changes the check. Every step is linear
\ over xor, so what a change does to the check is the same whatever the other
\ words are, and as a word's own depends only on its lane and how many of the
\ lane follow it, what db-page-check-test.f tries on the longest piece holds
\ for every page and piece: with these shifts no two flipped bits cancel, nor
\ does one change made to two words of a lane. Shifts 6 and 7 lose the second
\ from three slots on; without the shifts, or with a multiply in their place,
\ the top bits of any two words of a lane would cancel.
PAGE-BYTES 1 cells / constant PAGE-WORDS
9 constant PASS-WORDS
: LANE ( n ^u8 -- n )
   LE:U64@ xor dup 7 lshift xor dup 9 rshift xor ;
: MIXED ( n -- n ) dup 17 rshift xor dup 16 lshift xor ;
\ The lanes after p's words from from, a multiple of 3, up to words, each word
\ turning them by one: lane words mod 3 lies deepest at the end.
: LAST-WORDS ( n n n ^u8 n n -- n n n ) {: p:^ from:n words:n :}
   words from ?do rot p i cells + LANE loop ;
\ The check of the words at p, the first two lanes starting at one and two.
: WORDS-CHECK ( ^u8 n n n -- n ) {: p:^ words:n one:n two:n :}
   words PASS-WORDS / {: passes:n :}
   one two 0 passes 0 ?do {: a:n b:n c:n :}
      p i PASS-WORDS * cells + {: q:^ :}
      a q LANE  q 24 + LANE  q 48 + LANE
      b q 8 + LANE  q 32 + LANE  q 56 + LANE
      c q 16 + LANE  q 40 + LANE  q 64 + LANE
   loop
   p passes PASS-WORDS * words LAST-WORDS
   words 3 mod 0 ?do rot rot loop {: a:n b:n c:n :}
   a MIXED b xor MIXED c xor MIXED ;
\ The check of a tree page of PAGE-VERSION.
: PAGE-CHECK ( ^u8 -- n ) PAGE-WORDS 1- 0 0 WORDS-CHECK ;
\ That of the piece of a body at place (MARKED), len bytes, a multiple of 8,
\ before its check. One of another place of the store, or of another store at
\ this place, never passes for it; one of another store and place passes only
\ where two checks agree by chance.
: PIECE-CHECK ( ^u8 n n -- n ) {: p:^ len:n place:n :}
   p len 8 / TREE-ID @ place WORDS-CHECK ;
\ The check of the fill at place, whose len bytes before it are zeros; its
\ first byte is 0, as no body's is.
: FILL-CHECK ( ^u8 n n -- n ) PIECE-CHECK 8 lshift ;

: FRAME ( n -- ^u8 )
   dup HEIGHT-LIMIT >= if
      s" the tree is deeper than its height limit" FILE-REASON E-CORRUPT REASON:STOP
   then FRAME-BYTES * FRAMES + ;
: LEVEL@ ( ^u8 -- n ) 32 + LE:U64@ 32 rshift ;
: COUNT@ ( ^u8 -- n ) 32 + LE:U64@ $FFFFFFFF and ;
: COUNTS! ( n n ^u8 -- ) {: count:n level:n p:^ :}
   level 32 lshift count or p 32 + LE:U64! ;
: COUNT! ( n ^u8 -- ) {: n:n p:^ :} n p LEVEL@ p COUNTS! ;
: ENTRY ( ^u8 n -- ^u8 ) ENTRY-BYTES * ENTRY-OFF + + ;
: KEY@ ( ^u8 n -- n ) ENTRY LE:U64@ ;
: VAL@ ( ^u8 n -- n ) ENTRY 8 + LE:U64@ ;
: SLOT! ( n n ^u8 n -- ) {: key:n val:n p:^ slot:n :}
   p slot ENTRY {: e:^ :} key e LE:U64! val e 8 + LE:U64! ;
: COPY-SLOT ( ^u8 n ^u8 n -- ) {: p:^ i:n q:^ j:n :}
   p i ENTRY q j ENTRY 16 BYTE-COPY ;
: COPY-SLOTS ( ^u8 n ^u8 n n -- ) {: p:^ i:n q:^ j:n count:n :}
   p i ENTRY q j ENTRY count ENTRY-BYTES * BYTE-COPY ;
: OFFSET ( n -- n ) 1- PAGE-BYTES * ;

\ BEGIN LEAN GENERATED PREAD-EXACT
: PREAD-EXACT ( fd n ^u8 n -- bool ) {: f:fd off:n p:^ len:n :}
   0 begin dup len < while
      {: done:n :}
      f FD>N p done + len done - off done + OS-FILE:PREAD {: got:n :}
      got 0 < if
         OS-FILE:ERRNO OS-FILE:EINTR <> if OS-FILE:ERRNO s" a store file read failed" STORE-FAULT then done
      else
         got 0= if false exit then
         done got +
      then
   repeat drop true ;
\ END LEAN GENERATED PREAD-EXACT

\ BEGIN LEAN GENERATED READ-EXACT
: READ-EXACT ( fd n ^u8 n -- bool ) {: f:fd off:n p:^ len:n :}
   f off p len PREAD-EXACT dup if len STAT-READ-BYTES STAT+ then ;
\ END LEAN GENERATED READ-EXACT

HB-TARGET-LINUX? [if]
\ O_TMPFILE: the file never has a name, so a crash leaves nothing behind.
\ BEGIN LEAN GENERATED OPEN-SPILL
: OPEN-SPILL ( -- fd )
   ROOT$ PARENT ['] FS-LOCK:OPEN-DIR FILE-CALL {: dir:fd :}
   [: dir ['] FS:TEMP-AT FILE-CALL ;] [: dir FD>N OS-FILE:CLOSE ;] finally ;
\ END LEAN GENERATED OPEN-SPILL
[then]
HB-TARGET-LINUX? 0= [if]
\ No O_TMPFILE: a dot file named for the tree's id beside root, built in
\ MANIFEST, which holds a root or selector record only from its making to its use.
: SPILL-NAMEZ ( -- ^u8 )
   s" .native-tx-" {: stem:str :}
   stem STR:DATA MANIFEST stem STR:LEN BYTE-COPY
   16 0 do
      TREE-ID @ 60 i 4 * - rshift 15 and s" 0123456789abcdef" STR:DATA + c@
      MANIFEST stem STR:LEN + i + c!
   loop
   0 MANIFEST stem STR:LEN + 16 + c! MANIFEST ;
\ Made and unlinked at once; one a crash left between the two goes at this
\ tree's next move into a spill.
\ BEGIN LEAN GENERATED SPILL-AT
: SPILL-AT ( fd -- fd ) {: dir:fd :}
   SPILL-NAMEZ {: name:^u8 :}
   dir FD>N name 0 OS-FILE:UNLINK-AT drop
   dir FD>N name OS-FILE:CREATE-NEW-FLAGS 1 invert and 2 or 384 OS-FILE:OPEN-AT {: f:n :}
   f 0 < if OS-FILE:ERRNO s" the store's spill file could not be made" STORE-FAULT then
   dir FD>N name 0 OS-FILE:UNLINK-AT 0<> if
      OS-FILE:ERRNO f OS-FILE:CLOSE s" the store's spill file could not be unnamed" STORE-FAULT
   then
   f >FD ;
\ END LEAN GENERATED SPILL-AT
\ BEGIN LEAN GENERATED OPEN-SPILL
: OPEN-SPILL ( -- fd )
   ROOT$ PARENT ['] FS-LOCK:OPEN-DIR FILE-CALL {: dir:fd :}
   [: dir SPILL-AT ;] [: dir FD>N OS-FILE:CLOSE ;] finally ;
\ END LEAN GENERATED OPEN-SPILL
[then]

\ Page numbers past DISK-END are the writer's own: page n lies in the region
\ n - DISK-END - 1 pages in. Committed pages never change.
: PRIVATE? ( n -- bool ) DISK-END @ > DIRTY? and ;
: SPILL-PAGE ( n -- ^u8 ) SPILL-BASE @ swap DISK-END @ - OFFSET + ;
\ The private pages are copied in and out of the region, never lent: a
\ growth moves it.
\ BEGIN LEAN GENERATED PRIVATE@
: PRIVATE@ ( n ^u8 -- ) {: id:n p:^ :}
   id SPILL-PAGE p PAGE-BYTES BYTE-COPY ;
\ END LEAN GENERATED PRIVATE@
\ BEGIN LEAN GENERATED PRIVATE!
: PRIVATE! ( ^u8 n -- ) {: p:^ id:n :}
   p id SPILL-PAGE PAGE-BYTES BYTE-COPY ;
\ END LEAN GENERATED PRIVATE!
\ The first cap pages of the spill f, reserved so a store never faults for
\ want of space; a read error on an evicted page ends the process (SIGBUS).
: MAP-SPILL ( fd n -- ^u8 ) {: f:fd cap:n :}
   f FD>N cap PAGE-BYTES * OS-FILE:RESERVE 0<> if
      OS-FILE:ERRNO s" the store's spill file could not be reserved" STORE-FAULT
   then
   f FD>N cap PAGE-BYTES * OS-FILE:MAP-WRITE MATCH nullable
      none OF OS-FILE:ERRNO s" the store's spill file could not be mapped" STORE-FAULT ENDOF
      some OF ENDOF
   ;MATCH ;
\ When a spill is worth making, never a bound: a region past it moves there.
4096 constant MEMORY-PAGES
\ The block moved into a fresh spill of cap pages, page cache the kernel
\ reclaims; a failed reserve or map closes the spill and keeps the block.
: TO-FILE ( n -- ) {: cap:n :}
   OPEN-SPILL {: f:fd :}
   [: f cap MAP-SPILL ;] catch {: code:n :}
   code 0<> if f FD>N OS-FILE:CLOSE code throw then {: at:^u8 :}
   SPILL-BASE @ at SPILL-CAP @ PAGE-BYTES * BYTE-COPY
   HEAP:ALLOCATOR SPILL-BASE @ ALLOC:FREE
   at SPILL-BASE ! cap SPILL-CAP ! f FD>N 1+ SPILL-SLOT ! ;
\ n is at most one page past the region, which doubles; the spill reserves
\ each page, so its directory needs free disk for twice the pages in use.
: GROW-SPILL ( n -- ) {: n:n :}
   n SPILL-CAP @ <= if exit then
   SPILL-CAP @ 2 * 64 max MAX-PAGES min {: cap:n :}
   cap MEMORY-PAGES <= if
      HEAP:ALLOCATOR SPILL-BASE @ SPILL-CAP @ PAGE-BYTES * cap PAGE-BYTES * ALLOC:RESIZE drop
      SPILL-BASE ! cap SPILL-CAP ! exit then
   SPILL-SLOT @ 0= if cap TO-FILE exit then
   SPILL cap MAP-SPILL
   SPILL-BASE @ SPILL-CAP @ PAGE-BYTES * OS-FILE:UNMAP-FILE drop
   SPILL-BASE ! cap SPILL-CAP ! ;
\ Run after the commit's last read of the spill, before it publishes: a page
\ whose write-back failed read back stale with no error; this reports it.
\ BEGIN LEAN GENERATED CHECK-SPILL
: CHECK-SPILL ( -- )
   SPILL-SLOT @ 0<> if
      SPILL FD>N SPILL-BASE @ SPILL-CAP @ PAGE-BYTES * OS-FILE:CHECK-WRITE-BACK 0<> if
         OS-FILE:ERRNO s" the store's spill file could not be synced" STORE-FAULT
      then
   then ;
\ END LEAN GENERATED CHECK-SPILL
\ BEGIN LEAN GENERATED STAGE
: STAGE ( ^u8 n -- n ) {: p:^u8 old:n :}
   old PRIVATE? if p old PRIVATE! old exit then
   WORK-END @ MAX-PAGES >= if 0 s" a store holds at most MAX-PAGES pages" STORE-FAULT then
   DIRTY? 0= if WORK-END @ DISK-END ! then
   WORK-END @ 1+ DISK-END @ - GROW-SPILL
   p WORK-END @ 1+ PRIVATE!
   1 WORK-END +! WORK-END @ ;
\ END LEAN GENERATED STAGE

\ ---- the client's requests and its fetch ----
\ A pending request of the calling task, answered by kind with a body of
\ want bytes, made with that body's buffer for body and freed after it.
: WITH-PENDING ( R n n [ R ^pending -- S ] -- S ) {: kind:n want:n body :}
   HEAP:ALLOCATOR [type] pending ALLOC:NEW {: p:^pending :}
   kind p PENDING-KIND !  want p PENDING-WANT !  TASK:SELF p PENDING-TASK !
   Q-WAITING p PENDING-STATE !
   [: HEAP:ALLOCATOR want ALLOC:BYTES drop p PENDING-ANSWER !  p body execute ;]
   [: HEAP:ALLOCATOR p PENDING-ANSWER @ ALLOC:FREE  HEAP:ALLOCATOR p ALLOC:DELETE ;]
   finally ;
\ Under the gate: p linked with the session's next id while it is live;
\ false when it is not.
: LINK-PENDING ( ^pending ^remote -- bool ) {: p:^pending r:^remote :}
   r REMOTE-STATE atomic@ C-LIVE <> if false exit then
   1 r REMOTE-NEXT-ID +!  r REMOTE-NEXT-ID @ p PENDING-ID !
   r REMOTE-FIRST @ p PENDING-NEXT !  p r REMOTE-FIRST !  true ;
\ Under the gate: p unlinked, where it is linked.
: UNLINK-PENDING ( ^pending ^remote -- ) {: p:^pending r:^remote :}
   r REMOTE-FIRST @ p = if p PENDING-NEXT @ r REMOTE-FIRST ! exit then
   r REMOTE-FIRST @ begin dup NULL-PTR <> while
      dup PENDING-NEXT @ p = if p PENDING-NEXT @ swap PENDING-NEXT ! exit then
      PENDING-NEXT @
   repeat drop ;
\ Whether p still waits: unanswered, its session live.
: WAITING? ( ^pending ^remote -- bool ) {: p:^pending r:^remote :}
   p PENDING-STATE atomic@ Q-WAITING = r REMOTE-STATE atomic@ C-LIVE = and ;
\ Runs abandon for request id, halts deferred so no halt cuts it.
: ABANDONED ( n [ n -- ] -- ) {: id:n abandon :}
   TASK:DEFER-ENTER
   [: id abandon execute ;] [: TASK:DEFER-LEAVE ;] finally ;
\ One request, which the spec makes one step of its asker (Ask, RPin,
\ RFetch, Commit): p registered, then its frame, which frame builds in the
\ out buffer from p's id, answering its length, sent, then the wait for its
\ answer. A halt TASK:HALT-DUE? finds while it still waits runs abandon
\ for p's id, which drops the request inside the protocol or loses the
\ session (the request machine's abandoned, above), then is served; an
\ answered request returns, its halt served after it. Whether it still
\ waits is decided, and p unlinked, under the gate DELIVER answers under,
\ so an answered request is never abandoned. A request made in a halt's
\ cleanup, where no halt is due, waits for its answer. The frame goes
\ under the send gate, where halts are deferred and only PUT-OUT's cut,
\ which loses the session, breaks it;
\ p is unlinked under the gate however the wait ends, so the reader task
\ never writes into it once freed. E-SESSION, stated, when the session
\ is lost first, a halt that is due served before it.
: EXCHANGE ( ^pending ^remote [ n -- n ] [ n -- ] -- )
   {: p:^pending r:^remote frame abandon :}
   r [: p r LINK-PENDING ;] GUARDED 0= if r ENDED then
   [: r [: p PENDING-ID @ frame execute r PUT-OUT ;] OUTGOING
      begin p r WAITING? while
         TASK:HALT-DUE? if
            r [: p r WAITING? dup if p r UNLINK-PENDING then ;] GUARDED if
               p PENDING-ID @ abandon ABANDONED 0 TASK:HALT-UNWIND
            then
         else TASK:WAIT then
      repeat ;]
   [: r [: p r UNLINK-PENDING ;] GUARDED ;] finally
   p PENDING-STATE atomic@ Q-ANSWERED <> if 0 TASK:HALT-UNWIND r ENDED then ;

\ Under the cache's gate: whether page id is present.
: BIT? ( n ^cache -- bool ) {: id:n c:^cache :}
   c CACHE-BITS @ {: v:^VEC:vector<u8> :}
   id 1- 8 / {: at:n :}
   at v VEC:COUNT >= if false exit then
   v at VEC:AT c@ 1 id 1- 7 and lshift and 0<> ;
: PRESENT? ( n ^cache -- bool ) {: id:n c:^cache :} c [: id c BIT? ;] C-GATED ;
\ Under the cache's gate: count pages from first marked present, the bits
\ grown, zeroed, to hold them.
: BITS! ( n n ^cache -- ) {: first:n count:n c:^cache :}
   c CACHE-BITS @ {: v:^VEC:vector<u8> :}
   first count + 2 - 8 / 1+ {: need:n :}
   v VEC:COUNT {: had:n :}
   need had > if
      v need VEC:RESIZE-N  need had ?do 0 v i VEC:AT c! loop
   then
   count 0 ?do
      first i + 1- {: b:n :}
      v b 8 / VEC:AT {: at:^u8 :}
      at c@ 1 b 7 and lshift or >U8 at c!
   loop ;
: MARK-PRESENT ( n n ^cache -- ) {: first:n count:n c:^cache :}
   c [: first count c BITS! ;] C-GATED ;

\ The bytes written at offset off of descriptor f with pwrite, a short
\ write continued; a failure is E-STORE-FILE.
\ BEGIN LEAN GENERATED PWRITE-EXACT
: PWRITE-EXACT ( fd n str -- ) {: f:fd off:n bytes:str :}
   0 begin dup bytes STR:LEN < while
      {: done:n :}
      f FD>N bytes STR:DATA done + bytes STR:LEN done - >str off done +
      OS-FILE:PWRITE {: put:n :}
      put 0 < if
         OS-FILE:ERRNO OS-FILE:EINTR <> if OS-FILE:ERRNO s" a store file write failed" STORE-FAULT then done
      else
         put 0= if 0 s" a store file write wrote nothing" STORE-FAULT then
         done put +
      then
   repeat drop ;
\ END LEAN GENERATED PWRITE-EXACT
\ FETCH for count pages from first answered into p (spec RFetch, then Recv
\ or Eof), written into the cache with pwrite, then marked present. A halt
\ in its wait abandons it with nothing sent: the server holds nothing for a
\ FETCH past its answer, which the reader task drops.
: FETCH-INTO ( ^pending n n ^cache ^remote -- )
   {: p:^pending first:n count:n c:^cache r:^remote :}
   p r [: r OUT-BUF HEAD-BYTES + LE:U64!
      c CACHE-TOKEN @ r OUT-BUF HEAD-BYTES 8 + + LE:U64!
      first r OUT-BUF HEAD-BYTES 16 + + LE:U64!
      count r OUT-BUF HEAD-BYTES 24 + + LE:U64!
      FETCH-KIND 32 r OUT-BUF HEAD!  HEAD-BYTES 32 + ;] [: drop ;] EXCHANGE
   c CACHE-FD @ >FD first OFFSET p ANSWER-BUF 8 + count PAGE-BYTES * >str
   PWRITE-EXACT
   first count c MARK-PRESENT ;
\ In the active handle: committed slot id, where it is absent from its
\ token's cache, fetched with the aligned block of FETCH-PAGES slots around
\ it, clipped to COMMITTED-END. A slot of it already present is written again
\ with the same bytes, as no committed slot changes. That is rare, as a
\ writer fetches the block of its store's end to read the root there and its
\ commit marks the slots after it: only when two tasks want an absent block
\ at once, or a snapshot is pinned after the server published a commit and
\ before its writer marked its slots.
: FETCH-BLOCK ( n -- ) {: id:n :}
   CACHE @ {: c:^cache :}
   id c PRESENT? if exit then
   id 1- FETCH-PAGES / FETCH-PAGES * 1+ {: first:n :}
   COMMITTED-END @ first - 1+ FETCH-PAGES min {: count:n :}
   c OWNER {: r:^remote :}
   FETCHED-KIND count PAGE-BYTES * 8 +
   [: first count c r FETCH-INTO ;] WITH-PENDING ;

\ FETCHED's served branch: slots first to last, at most FETCH-PAGES and one,
\ so in two blocks at most.
: FETCH-SPAN ( n n -- ) {: first:n last:n :}
   first FETCH-BLOCK  last first <> if last FETCH-BLOCK then ;

\ The slots of the aligned block FETCHED asks the kernel to read around one
\ not in memory, 32 KiB: one ask's size, never a bound.
64 constant PREFETCH-PAGES
\ The host's boundary before a read of count slots from id: true once their
\ bytes are at p, else false with them readable at their offset in DATA. A
\ local handle on Linux reads them only from memory (PREAD-NOWAIT); where
\ the first is not there, it asks the kernel to start reading the
\ PREFETCH-PAGES block around it (PREFETCH-HINT); a file that refuses the
\ no-wait read marks its map, so it is not asked again. A short read, a
\ handle with no map yet and other systems answer false. A served handle
\ fetches the committed slots its cache lacks (FETCH-SPAN); those above
\ COMMITTED-END its writer wrote into the cache.
: FETCHED ( n n ^u8 -- bool ) {: id:n count:n p:^ :}
   CACHED? if
      id COMMITTED-END @ <= if id id count + 1- FETCH-SPAN then false exit
   then
   HB-TARGET-LINUX? 0= MAP? 0= or if false exit then
   MAP @ MAP-REFUSED @ 0<> if false exit then
   DATA FD>N p count PAGE-BYTES * id OFFSET OS-FILE:PREAD-NOWAIT {: got:n :}
   got count PAGE-BYTES * = if true exit then
   got 0 < if
      OS-FILE:ERRNO OS-FILE:EAGAIN = if
         DATA FD>N id 1- PREFETCH-PAGES / PREFETCH-PAGES * PAGE-BYTES *
         PREFETCH-PAGES PAGE-BYTES * OS-FILE:PREFETCH-HINT
      else 1 MAP @ MAP-REFUSED ! then
   then false ;

\ The check the tree page at p must carry, by the version in its head.
: CHECK-DUE ( n ^u8 -- n ) {: id:n p:^ :}
   p 8 + LE:U64@ {: version:n :}
   p LE:U64@ PAGE-MAGIC version + <> if id s" its magic, version, tree, page id or checksum does not match" PAGE-REASON E-CORRUPT REASON:STOP then
   version PAGE-VERSION = if p PAGE-CHECK exit then
   version VERSION <> if id s" its magic, version, tree, page id or checksum does not match" PAGE-REASON E-CORRUPT REASON:STOP then
   p PAGE-BYTES 8 - CHECKSUM ;
\ The page at p is this tree's page id and whole.
\ BEGIN LEAN GENERATED SEALED
: SEALED ( n ^u8 -- ) {: id:n p:^ :}
   p 16 + LE:U64@ TREE-ID @ <>
   p 24 + LE:U64@ id <> or
   id p CHECK-DUE p PAGE-BYTES 8 - + LE:U64@ <> or
   if id s" its magic, version, tree, page id or checksum does not match" PAGE-REASON E-CORRUPT REASON:STOP then ;
\ END LEAN GENERATED SEALED
\ The count slots at p are SEALED, as tree pages from id on.
: SEALED-PAGES ( n ^u8 n -- ) {: id:n p:^ count:n :}
   count 0 ?do id i +  i PAGE-BYTES * p +  SEALED loop ;

\ count slots from id read into p, unchecked.
: READ-SLOTS ( n n ^u8 -- ) {: id:n count:n p:^ :}
   count PAGE-BYTES * {: len:n :}
   id count p FETCHED if len STAT-READ-BYTES STAT+
   else DATA id OFFSET p len READ-EXACT 0= if
      id s" the pages file ends before these slots" PAGE-REASON E-CORRUPT REASON:STOP
   then then
   count STAT-PAGE-READS STAT+ ;
\ BEGIN LEAN GENERATED READ-SEALED
: READ-SEALED ( n ^u8 -- ) {: id:n p:^ :}
   id 1 p READ-SLOTS id p SEALED ;
\ END LEAN GENERATED READ-SEALED

\ BEGIN LEAN GENERATED READ-PAGE
: READ-PAGE ( n n ^u8 -- ) {: id:n limit:n p:^ :}
   id 0 <= id limit > or if id s" its id lies outside the store's committed pages" PAGE-REASON E-CORRUPT REASON:STOP then
   id PRIVATE? if id p PRIVATE@ exit then
   id TREE? if id MAPPED p PAGE-BYTES BYTE-COPY exit then
   id p READ-SEALED
   p LEVEL@ HEIGHT-LIMIT >= p COUNT@ MAX-COUNT > or if id s" its level or entry count is past its limit" PAGE-REASON E-CORRUPT REASON:STOP then
   p LEVEL@ 0<> p COUNT@ 1 < and if id s" it is a branch with no entries" PAGE-REASON E-CORRUPT REASON:STOP then
   p COUNT@ 1 max 1 ?do
      p i 1- KEY@ p i KEY@ >= if id s" its keys are out of order" PAGE-REASON E-CORRUPT REASON:STOP then
   loop
   p LEVEL@ 0<> if
      p COUNT@ 0 ?do
         p i VAL@ dup 0 <= swap id >= or if id s" a child's id is not above 0 and below its own" PAGE-REASON E-CORRUPT REASON:STOP then
      loop
   then
   id TREE! ;
\ END LEAN GENERATED READ-PAGE

: CLEAR-PAGE ( ^u8 -- ) {: p:^ :} FRAME-BYTES 0 ?do 0 p i + c! loop ;

\ The tree page at p cleared past its entries, sealed as page id and written.
\ BEGIN LEAN GENERATED WRITE-PAGE
: WRITE-PAGE ( fd ^u8 n -- ) {: f:fd p:^ id:n :}
   id MAX-PAGES > if 0 s" a store holds at most MAX-PAGES pages" STORE-FAULT then
   PAGE-MAGIC PAGE-VERSION + p LE:U64! PAGE-VERSION p 8 + LE:U64!
   TREE-ID @ p 16 + LE:U64! id p 24 + LE:U64!
   PAGE-BYTES p COUNT@ ENTRY-BYTES * ENTRY-OFF + ?do 0 p i + LE:U64! 8 +loop
   p PAGE-CHECK p PAGE-BYTES 8 - + LE:U64!
   f id OFFSET p PAGE-BYTES >str PWRITE-EXACT
   1 STAT-PAGE-WRITES STAT+ PAGE-BYTES STAT-WRITE-BYTES STAT+ ;
\ END LEAN GENERATED WRITE-PAGE

\ BEGIN LEAN GENERATED APPEND-PAGE
: APPEND-PAGE ( ^u8 -- n ) {: p:^ :}
   WORK-END @ 1+ {: id:n :} DATA p id WRITE-PAGE id WORK-END ! id ;
\ END LEAN GENERATED APPEND-PAGE

\ Assign page IDs once, children first, visiting only the
\ changed paths still reachable from the final transaction root.
\ BEGIN LEAN GENERATED FLUSH-PAGE
: FLUSH-PAGE ( n n -- n ) {: id:n depth:n :}
   id PRIVATE? 0= if id exit then
   depth FRAME {: p:^u8 :}
   id p PRIVATE@
   p LEVEL@ 0<> if
      p COUNT@ 0 ?do p i VAL@ depth 1+ recurse p i ENTRY 8 + LE:U64! loop
   then
   p APPEND-PAGE ;
\ END LEAN GENERATED FLUSH-PAGE

\ BEGIN LEAN GENERATED ROOT RECORD
: ROOT-RECORD$ ( n n -- str ) {: gen:n id:n :}
   ROOT-MAGIC MANIFEST LE:U64! ROOT-VERSION @ MANIFEST 8 + LE:U64!
   TREE-ID @ MANIFEST 16 + LE:U64! gen MANIFEST 24 + LE:U64!
   id MANIFEST 32 + LE:U64!
   \ The root is the final staged page: its ID is the committed frontier.
   MANIFEST ROOT-BYTES 8 - CHECKSUM MANIFEST ROOT-BYTES 8 - + LE:U64!
   MANIFEST ROOT-BYTES >str ;
\ END LEAN GENERATED ROOT RECORD

: MANIFEST$ ( n -- str ) WORK-ROOT @ ROOT-RECORD$ ;

\ BEGIN LEAN GENERATED READ-MANIFEST
: READ-MANIFEST ( fd -- ) {: f:fd :}
   f FD-SIZE ROOT-BYTES <> if s" the root record has the wrong size" FILE-REASON E-CORRUPT REASON:STOP then
   f 0 MANIFEST ROOT-BYTES READ-EXACT 0= if s" the root record ends before its bytes" FILE-REASON E-CORRUPT REASON:STOP then ;
\ END LEAN GENERATED READ-MANIFEST

\ Whether a root record's version says this form.
: FORM? ( n -- bool ) dup VERSION = swap BODY-VERSION = or ;
\ A root of version, no FORM?, is one of an earlier form, which no open but
\ OLD-SNAPSHOT's takes; that one refuses what it cannot read.
: OLD-FORM ( n -- ) {: version:n :}
   version RECORD-VERSION < version BODY-VERSION > or if s" the root record's version is none this Habu knows" FILE-REASON E-CORRUPT REASON:STOP then
   OLD-READ? if exit then
   REASON:OPEN s" the store whose root record is " REASON:APPEND ROOT$ REASON:APPEND
   s"  holds bodies in an earlier page form: open it with the release that wrote it, or carry it into a new store with a program that reads that form (DB:OLD-SNAPSHOT)"
   REASON:APPEND E-FORMAT REASON:STOP ;
\ BEGIN LEAN GENERATED ADMIT-ROOT
: ADMIT-ROOT ( -- )
   MANIFEST 8 + LE:U64@ {: version:n :}
   MANIFEST LE:U64@ ROOT-MAGIC <>
   MANIFEST ROOT-BYTES 8 - CHECKSUM MANIFEST ROOT-BYTES 8 - + LE:U64@ <> or
   if s" the root record's magic, version or checksum is wrong" FILE-REASON E-CORRUPT REASON:STOP then
   version FORM? 0= if version OLD-FORM then
   version ROOT-VERSION ! FORGET-IN
   MANIFEST 16 + LE:U64@ TREE-ID !
   MANIFEST 24 + LE:U64@ dup 0< if s" the root record's generation is below 0" FILE-REASON E-CORRUPT REASON:STOP then GENERATION !
   MANIFEST 32 + LE:U64@ {: id:n :}
   id 0 <= id MAX-PAGES > or if s" the root record's root page id is out of range" FILE-REASON E-CORRUPT REASON:STOP then
   id COMMITTED-END !
   id id 0 FRAME READ-PAGE
   id COMMITTED-ROOT ! 1 STAT-ROOT-OPENS STAT+ ;
\ END LEAN GENERATED ADMIT-ROOT

\ BEGIN LEAN GENERATED OPEN-ROOT
: OPEN-ROOT ( -- )
   \ Size and bytes come from the same inode across atomic rename.
   ROOT$ OPEN-READ-FD {: f:fd :}
   [: f READ-MANIFEST ;] catch
   f FD>N OS-FILE:CLOSE
   dup 0<> if throw else drop then
   ADMIT-ROOT ;
\ END LEAN GENERATED OPEN-ROOT

\ BEGIN LEAN GENERATED OPEN-HELD
: OPEN-HELD ( -- )
   OPEN-ROOT
   COMMITTED-END @ PAGE-BYTES * {: end:n :}
   DATA FD-SIZE end - {: suffix:n :}
   0 suffix < if
      DATA end ['] FD:RESIZE FILE-CALL
      1 STAT-RECOVERY-TRIMS STAT+ suffix STAT-RECOVERY-BYTES STAT+
   then ;
\ END LEAN GENERATED OPEN-HELD

\ BEGIN LEAN GENERATED OPEN-WRITER
: OPEN-WRITER ( -- ) TAKE-LOCK OPEN-HELD ;
\ END LEAN GENERATED OPEN-WRITER

\ A failed write or sync of the store's files ends the process, never a
\ retry: Linux may drop the dirty pages a failed fsync covered, so a later
\ sync of the same file can succeed without them. The next open recovers
\ from what is installed, trimming any pages past the root; a root or
\ selector renamed before its directory sync failed is the ambiguous step
\ that open resolves by what the name holds.
: FAULT-LINE ( n n str -- ) {: code:n cause:n what:str :}
   LOG:ERROR s" native-store" LOG:LINE what LOG:TEXT+ s"  (" LOG:TEXT+
   cause FS:ERRNO$ LOG:TEXT+ s" ): " LOG:TEXT+ code LOG:CODE+ LOG:;LINE ;
: STOP ( -- )
   s" native store: stopped, a write did not reach the disk" EXIT-STATUS:IOERR die ;
: FAULT ( n str -- ) {: code:n what:str :} code FS:ERRNO what FAULT-LINE STOP ;

\ Whether a throw may have left a write or rename behind: E-FS-IO (a write,
\ sync, close or rename; an atomic write throws it for its temporary file's
\ write as for its sync) or E-FS-SYNC (a directory's sync). E-FS-OPEN and
\ E-FS-STAT come before anything is written.
\ BEGIN LEAN GENERATED WROTE?
: WROTE? ( n -- bool ) {: code:n :} code E-FS-IO = code E-FS-SYNC = or ;
\ END LEAN GENERATED WROTE?

\ Runs a step that writes and syncs: a FAULT on a throw that may have
\ written, any other throw rethrown.
\ BEGIN LEAN GENERATED DURABLE
: DURABLE ( [ -- ] str -- ) {: step what:str :}
   step catch {: code:n :}
   code WROTE? if code what FAULT then
   code 0<> if code FILE-THROW then ;
\ END LEAN GENERATED DURABLE

\ Under the send gate: PAGES of the k slots from first, a slot or that
\ negated, read back from the cache f, sent (PUT-OUT); k answered.
: PAGES-FRAME ( fd n n ^remote -- n bool ) {: f:fd first:n k:n r:^remote :}
   r OUT-BUF HEAD-BYTES 8 + + {: at:^u8 :}
   f first abs OFFSET at k PAGE-BYTES * PREAD-EXACT 0= if
      first abs s" the cache file ends before the slots to send from it" PAGE-REASON E-CORRUPT REASON:STOP
   then
   PAGES-KIND k PAGE-BYTES * 8 + r OUT-BUF HEAD!
   first r OUT-BUF HEAD-BYTES + LE:U64!
   k  HEAD-BYTES 8 + k PAGE-BYTES * + r PUT-OUT ;
\ The last of the unsent slots from first on that are of its kind, and whether
\ they are of bodies: a bulk build's tree pages, the bodies, then tree pages.
: SAME-KIND ( n -- n bool ) {: first:n :}
   first BODY-END @ > if WORK-END @ false exit then
   first BODY-BASE @ > if BODY-END @ true else BODY-BASE @ false then ;
\ The served SYNC-PAGES (spec Commit's PAGES): the slots after
\ COMMITTED-END up to WORK-END, which SYNC-APPEND wrote into the cache f,
\ sent at most CHUNK-PAGES a frame, awaiting no answer. A halt due before a
\ frame is served there, so the writer's END aborts the transaction. A lost
\ session sends nothing, and the COMMIT that follows throws E-SESSION.
: SEND-PAGES ( fd -- ) {: f:fd :}
   CACHE @ OWNER {: r:^remote :}
   COMMITTED-END @ 1+
   begin dup WORK-END @ <= while
      {: first:n :}
      0 TASK:HALT-UNWIND
      first SAME-KIND {: last:n bodies:bool :}
      last first - 1+ CHUNK-PAGES min {: k:n :}
      first r [: f bodies if first negate else first then k r PAGES-FRAME ;] OUTGOING +
   repeat drop ;
\ The pages step's sync: a served handle's sends its pages (SEND-PAGES), so
\ pages-synced means the server holds every page.
: SYNC-PAGES ( fd -- ) {: f:fd :}
   CACHED? if f SEND-PAGES exit then
   [: f FD:SYNC ;] s" pages sync failed" DURABLE ;

\ Strict shadow root creation under DURABLE; a taken name is E-PATH.
: CREATE-DURABLE ( str str str -- ) {: path:str bytes:str what:str :}
   false [: drop path bytes FS:ATOMIC-CREATE-PRIVATE-SYNCED ;] catch {: code:n :}
   code WROTE? if code what FAULT then
   code 0<> if code FILE-THROW then
   0= if
      s" the shadow root " path
      s"  exists already: the collector makes a shadow pair's root only where none is, and never replaces one" PATH-STOP
   then ;

: PUBLISHED ( -- )
   1 STAT-ROOT-PUBLISHES STAT+ ROOT-BYTES STAT-WRITE-BYTES STAT+ ;

\ Whether nothing is at path: ENOENT alone says so, so a failure to look
\ keeps what a create made.
: ABSENT? ( str -- bool ) FS:TRY-LSTAT 0= FS:ERRNO FS:ENOENT = and ;

\ A failed create removes the pages file it made, so the next create starts
\ over, and keeps it unless the root is known absent, as a root renamed
\ before its directory sync failed holds its tree id. A create never takes
\ over a pages file it did not make: a root under another name may hold that
\ file, while the file a create makes with O_EXCL has a new tree id that
\ only its own root holds. The removal is synced, so a power loss cannot
\ bring the file back.
\ BEGIN LEAN GENERATED DROP-CREATED
: DROP-CREATED ( str str -- ) {: pages:str root:str :}
   FS:ERRNO {: cause:n :}
   [: root ABSENT? if
         pages FS:REMOVE-FILE
         [: pages PARENT FS:SYNC-DIR ;] s" create cleanup sync failed" DURABLE
      then ;] catch {: code:n :}
   code 0<> if
      LOG:WARN s" native-store" LOG:LINE s" create cleanup failed: " LOG:TEXT+
      code LOG:CODE+ LOG:;LINE
   then
   cause FS:CAUSE! ;
\ END LEAN GENERATED DROP-CREATED

\ A create's step that writes and syncs: on a throw that may have written it
\ logs the step's line, drops what the create made, then stops the process;
\ any other throw goes to CREATE-STORE, which drops it too.
\ BEGIN LEAN GENERATED CREATE-STEP
: CREATE-STEP ( [ -- ] str str str -- ) {: step pages:str root:str what:str :}
   step catch {: code:n :}
   code WROTE? if code FS:ERRNO what FAULT-LINE pages root DROP-CREATED STOP then
   code 0<> if code FILE-THROW then ;
\ END LEAN GENERATED CREATE-STEP

\ BEGIN LEAN GENERATED INITIAL-ROOT
: INITIAL-ROOT ( str str -- ) {: pages:str root:str :}
   VERSION ROOT-VERSION ! FORGET-IN
   ENTROPY:RANDOM TREE-ID !
   0 GENERATION ! 0 WORK-END !
   0 FRAME CLEAR-PAGE
   0 FRAME APPEND-PAGE WORK-ROOT !
   [: DATA FD:SYNC ;] pages root s" pages sync failed" CREATE-STEP
   false [: drop root 0 MANIFEST$ FS:ATOMIC-CREATE-PRIVATE-SYNCED ;] catch {: code:n :}
   code WROTE? if
      code FS:ERRNO s" root publication failed" FAULT-LINE
      pages root DROP-CREATED STOP
   then
   code 0<> if code FILE-THROW then
   0= if
      s" the root record " root
      s"  was made by another process while this one created the store: create a store at paths no other process uses" PATH-STOP
   then
   PUBLISHED WORK-ROOT @ dup COMMITTED-ROOT ! COMMITTED-END ! ;
\ END LEAN GENERATED INITIAL-ROOT

\ BEGIN LEAN GENERATED PAGE LOWER
: LOWER ( ^u8 n -- n ) {: p:^ k:n :}
   0 p COUNT@
   begin 2dup < while
      {: lo:n hi:n :} lo hi + 1 rshift {: m:n :}
      p m KEY@ k < if m 1+ hi else lo m then
   repeat drop ;
\ END LEAN GENERATED PAGE LOWER

\ BEGIN LEAN GENERATED BRANCH SLOT
: BRANCH-SLOT ( ^u8 n -- n ) {: p:^ k:n :}
   p k LOWER {: i:n :}
   i p COUNT@ < if p i KEY@ k = if i exit then then
   i 1- 0 max ;
\ END LEAN GENERATED BRANCH SLOT

\ BEGIN LEAN GENERATED ADD SLOT
: ADD-SLOT ( n n ^u8 n -- ) {: k:n v:n p:^ i:n :}
   p COUNT@ {: used:n :} used
   begin dup i > while
      {: j:n :} p j 1- p j COPY-SLOT j 1-
   repeat drop
   k v p i SLOT! used 1+ p COUNT! ;
\ END LEAN GENERATED ADD SLOT

\ Return both child page IDs and their inclusive minima.
\ When no split is necessary the right page ID and right key are zero.
\ BEGIN LEAN GENERATED STAGE PAGES
: STAGE-PAGES ( ^u8 n -- n n n n ) {: p:^ old:n :}
   p 0 KEY@ {: left-key:n :}
   p COUNT@ MAX-COUNT <= if
      p old STAGE left-key 0 0 exit
   then
   SPLIT-BUFFER {: q:^ :} q CLEAR-PAGE
   OVERFLOW 15 do p i q i 15 - COPY-SLOT loop
   OVERFLOW 15 - p LEVEL@ q COUNTS!
   15 p COUNT!
   p old STAGE left-key q 0 STAGE q 0 KEY@ ;
\ END LEAN GENERATED STAGE PAGES

\ BEGIN LEAN GENERATED CUT SLOT
: CUT-SLOT ( ^u8 n -- ) {: p:^ slot:n :}
   p COUNT@ 1- {: last:n :}
   last slot ?do p i 1+ p i COPY-SLOT loop
   last p COUNT! ;
\ END LEAN GENERATED CUT SLOT

\ Two pages of one level at hand, in a and b, the children left and left+1 of
\ p: merged into the left one if they fit, otherwise dealt out evenly, and the
\ children's least keys stored in p. Old pages remain immutable and readable.
\ ERASE pairs an underflowed child with an adjacent sibling, INSERT one that
\ overflowed with a sibling that has room.
\ BEGIN LEAN GENERATED REPAIR PAIR
: REPACK-PAIR ( ^u8 n ^u8 ^u8 -- ) {: p:^ left:n a:^ b:^ :}
   left 1+ {: right:n :} DELETE-PACK {: q:^ :}
   a LEVEL@ {: level:n :} a COUNT@ {: na:n :} b COUNT@ {: nb:n :}
   b LEVEL@ level <> na 14 < or nb 14 < or if p left VAL@ s" it and its right sibling differ in level or hold too few entries to repair" PAGE-REASON E-CORRUPT REASON:STOP then
   na nb + {: total:n :}
   a 0 q 0 na COPY-SLOTS
   b 0 q na nb COPY-SLOTS
   total MAX-COUNT <= if total else total 2 / then {: split:n :}
   q 0 a 0 split COPY-SLOTS
   split level a COUNTS!
   a 0 KEY@ a p left VAL@ STAGE p left SLOT!
   split total = if p right CUT-SLOT exit then
   q split b 0 total split - COPY-SLOTS
   total split - level b COUNTS!
   b 0 KEY@ b p right VAL@ STAGE p right SLOT! ;
: REPAIR-PAIR ( ^u8 n -- ) {: p:^ slot:n :}
   slot 0 max {: left:n :}
   DELETE-LEFT {: a:^ :} DELETE-RIGHT {: b:^ :}
   p left VAL@ WORK-END @ a READ-PAGE
   p left 1+ VAL@ WORK-END @ b READ-PAGE
   p left a b REPACK-PAIR ;
\ END LEAN GENERATED REPAIR PAIR

\ Bit 1: transaction retired a committed extent; bit 2: its root was published.
\ No new body read: only the old leaf value already in the mutation frame.
\ The committed bit survives subsequent transactions in this writer turn.
: RETIRE-BODY ( n n n -- ) {: key:n old:n fresh:n :}
   RETIRED-BODY @ 1 and 0<> if exit then
   key 0 > old 0 > and ROOT-VERSION @ RECORD-VERSION >= and
   old COMMITTED-END @ PAGE-BYTES * < and old fresh <> and if
      RETIRED-BODY @ 1 or RETIRED-BODY !
   then ;

\ BEGIN LEAN GENERATED INSERT PATH
\ The page at slot j of p read into q; whether there is one and it has room.
: ROOM-AT? ( ^u8 n ^u8 -- bool ) {: p:^ j:n q:^ :}
   j 0 < j p COUNT@ >= or if false exit then
   p j VAL@ WORK-END @ q READ-PAGE  q COUNT@ MAX-COUNT < ;
\ A page of thirty at slot i of p, dealt out anew with a neighbour that has
\ room, the left one first; false, and nothing staged, where neither has.
: SPREAD-CHILD ( ^u8 n ^u8 -- bool ) {: p:^ i:n c:^ :}
   p i 1- DELETE-LEFT ROOM-AT? if
      p i 1- DELETE-LEFT c REPACK-PAIR true exit then
   p i 1+ DELETE-LEFT ROOM-AT? if
      p i c DELETE-LEFT REPACK-PAIR true exit then
   false ;
\ Stages c, the page INSERT left unstaged for slot i of p, whose slot still
\ holds its old ID and least key.
: KEEP-CHILD ( ^u8 n ^u8 -- ) {: p:^ i:n c:^ :}
   c COUNT@ MAX-COUNT > if p i c SPREAD-CHILD if exit then then
   c p i VAL@ STAGE-PAGES {: left:n left-key:n right:n right-key:n :}
   left-key left p i SLOT!
   right 0<> if right-key right p i 1+ ADD-SLOT then ;
\ Leaves the edited page in its frame, unstaged, of OVERFLOW slots at most.
: INSERT ( n n n n -- ) {: id:n k:n v:n depth:n :}
   depth FRAME {: p:^ :}
   id WORK-END @ p READ-PAGE
   p LEVEL@ 0<> if
      p k BRANCH-SLOT {: i:n :}
      p i VAL@ k v depth 1+ recurse
      p i depth 1+ FRAME KEEP-CHILD
   else
      p k LOWER {: i:n :}
      i p COUNT@ < if
         p i KEY@ k = if k p i VAL@ v RETIRE-BODY k v p i SLOT! exit then
      then
      k v p i ADD-SLOT
   then ;
\ END LEAN GENERATED INSERT PATH

\ A singleton root reloads its child because the root is also the frontier.
\ BEGIN LEAN GENERATED ERASE
: ERASE ( n n n -- n n n ) {: id:n key:n depth:n :}
   depth FRAME {: p:^ :}
   id WORK-END @ p READ-PAGE
   p LEVEL@ 0= if
      p p key LOWER CUT-SLOT
   else
      p key BRANCH-SLOT {: slot:n :}
      p slot VAL@ key depth 1+ recurse {: child:n child-key:n count:n :}
      child-key child p slot SLOT!
      count 15 < if p slot 1- REPAIR-PAIR then
   then
   depth 0= p LEVEL@ 0<> and p COUNT@ 1 = and if
      p 0 VAL@ WORK-END @ p READ-PAGE
   then
   p id STAGE p 0 KEY@ p COUNT@ ;
\ END LEAN GENERATED ERASE

\ BEGIN LEAN GENERATED VIEW
: VIEW ( -- n n ) TRUE?
   TX @ 2 >= if E-STATE throw then
   TX @ 0<> if WORK-ROOT @ WORK-END @ else COMMITTED-ROOT @ COMMITTED-END @ then ;
\ END LEAN GENERATED VIEW

\ A single point search never borrows a page across a nested read.
\ On a pinned reader look directly at the verified page, without first
\ copying 512 bytes from every branch into the mutation frame.
\ BEGIN LEAN GENERATED POINT-PAGE
: POINT-PAGE ( n n -- ^u8 ) {: id:n limit:n :}
   id TREE? if id MAPPED exit then
   id 0 > id limit <= and id PRIVATE? and if id 0 FRAME PRIVATE@ 0 FRAME exit then
   id limit 0 FRAME READ-PAGE 0 FRAME ;
\ END LEAN GENERATED POINT-PAGE
\ BEGIN LEAN GENERATED FIND PATH
\ k lies within the leaf's own first and last keys.
: HOLDS? ( ^u8 n -- bool ) {: p:^ k:n :}
   p COUNT@ {: c:n :} c 0<> if p 0 KEY@ k <= p c 1- KEY@ k >= and else false then ;
: DESCEND ( n n n -- ^u8 ) {: id:n limit:n k:n :}
   id begin dup limit POINT-PAGE dup LEVEL@ 0<> while nip dup k BRANCH-SLOT VAL@ repeat {: c:n p:^ :}
   id COMMITTED-END @ <= if id LAST-ROOT ! c LAST-LEAF ! then p ;
: FIND ( n n n -- n bool ) {: id:n limit:n k:n :}
   id LAST-ROOT @ = if
      LAST-LEAF @ limit POINT-PAGE dup k HOLDS? 0= if drop id limit k DESCEND then
   else id limit k DESCEND then {: p:^ :}
   p k LOWER {: i:n :}
   i p COUNT@ < if p i KEY@ k = if p i VAL@ true exit then then
   0 false ;
\ END LEAN GENERATED FIND PATH

\ BEGIN LEAN GENERATED LEAF-OF
\ The leaf of the tree at id where k falls: the last one found, or DESCEND's.
: LEAF-OF ( n n n -- ^u8 ) {: id:n limit:n k:n :}
   id LAST-ROOT @ = if
      LAST-LEAF @ limit POINT-PAGE dup k HOLDS? if exit then drop
   then id limit k DESCEND ;
\ END LEAN GENERATED LEAF-OF
\ BEGIN LEAN GENERATED NEXT-LEAF
\ The least key past k's leaf and the page it lies under, from the deepest
\ branch above that leaf with a later child; high and 0 where none has one.
: NEXT-LEAF ( n n n n -- n n ) {: id:n limit:n k:n high:n :}
   high 0 id begin limit POINT-PAGE dup LEVEL@ 0<> while
      {: least:n under:n p:^ :}
      p k BRANCH-SLOT {: i:n :}
      i 1+ p COUNT@ < if p i 1+ KEY@ p i 1+ VAL@ else least under then
      p i VAL@
   repeat drop ;
\ END LEAN GENERATED NEXT-LEAF
\ BEGIN LEAN GENERATED FIRST-IN
\ The first entry of [low, high), low below high, in the tree at id, looked
\ at where each page lies. A branch's key is an entry's, its child's least,
\ so where low's leaf has none the one past that leaf is the answer.
: FIRST-IN ( n n n n -- n n bool ) {: id:n limit:n low:n high:n :}
   id limit low LEAF-OF {: p:^ :}
   p low LOWER {: i:n :}
   i p COUNT@ < if
      p i KEY@ {: key:n :}
      key high < if key p i VAL@ true else 0 0 false then exit
   then
   id limit low high NEXT-LEAF {: next:n under:n :}
   next high < if under limit next high recurse else 0 0 false then ;
\ END LEAN GENERATED FIRST-IN

\ The frame is pinned; keep only the visitor accumulator on the stack.
\ BEGIN LEAN GENERATED WALK-LEAF
: WALK-LEAF ( R ^u8 n n [ R n n -- R ] -- R )
   {: p:^ low:n high:n visit :}
   p COUNT@ p low LOWER ?do
      p i KEY@ dup high >= if drop unloop exit then
      p i VAL@ visit execute
   loop ;
\ END LEAN GENERATED WALK-LEAF

\ BEGIN LEAN GENERATED WALK
: WALK ( R n n n n n [ R n n -- R ] -- R )
   {: id:n limit:n low:n high:n depth:n visit :}
   depth FRAME {: p:^ :}
   id limit p READ-PAGE
   p LEVEL@ 0<> if
      p COUNT@ p low BRANCH-SLOT ?do
         i 0<> if p i KEY@ high >= if unloop exit then then
         p i VAL@ limit low high depth 1+ visit recurse
      loop
   else
      p low high visit WALK-LEAF
   then ;
\ END LEAN GENERATED WALK

\ Keep inputs intact on both exits from catch.
\ BEGIN LEAN GENERATED WALK-KEEP
: WALK-KEEP ( R n n n n n [ R n n -- R ] -- R n n n n n [ R n n -- R ] )
   {: id:n limit:n low:n high:n depth:n visit :}
   id limit low high depth visit WALK id limit low high depth visit ;
\ END LEAN GENERATED WALK-KEEP

\ BEGIN LEAN GENERATED COMPACT HEADER
: UINT! ( n ^u8 -- ^u8 ) {: value:n dst:^ :}
   value dst begin over 128 >= while {: v:n p:^ :}
      v 127 and 128 or >U8 p c! v 7 rshift p 1+
   repeat swap >U8 over c! 1+ ;
: UINT@ ( ^u8 n -- n n ) {: src:^ room:n :}
   0 room 9 min 0 ?do
      src i + c@ {: b:n :}
      b 127 and i 7 * lshift or
      b 128 < if
         b 0= i 0<> and if s" a compact number ends in a needless zero byte" FILE-REASON E-CORRUPT REASON:STOP then
         i 1+ unloop exit
      then
   loop s" a compact number runs past its room or its longest width" FILE-REASON E-CORRUPT REASON:STOP ;
\ END LEAN GENERATED COMPACT HEADER
: UP-8 ( n -- n ) 7 + -8 and ;
\ The bytes, checks and zeros included, of the first piece of left bytes of
\ head and data, and of all their pieces.
: PIECE-LEN ( n -- n ) PIECE-ROOM min UP-8 8 + ;
: EXTENT-LEN ( n -- n ) {: left:n :}
   left PIECE-ROOM 1- + PIECE-ROOM / 8 * left UP-8 + ;
\ BODY-OUT's first slots written, what is after them moved to its start.
: WRITE-BODIES ( fd n -- ) {: f:fd slots:n :}
   BODY-END @ slots + MAX-PAGES > if 0 s" a store holds at most MAX-PAGES pages" STORE-FAULT then
   slots PAGE-BYTES * {: len:n :}
   f BODY-END @ 1+ OFFSET BODY-OUT len >str PWRITE-EXACT
   slots STAT-PAGE-WRITES STAT+ len STAT-WRITE-BYTES STAT+
   slots BODY-END +!  BODY-USED @ len - BODY-USED !
   BODY-OUT len + BODY-OUT BODY-USED @ BYTE-COPY ;
\ BEGIN LEAN GENERATED FLUSH-BODY
: FLUSH-BODY ( fd -- ) {: f:fd :}
   BODY-USED @ {: at:n :}  at PAGE-BYTES 1- + PAGE-BYTES / {: slots:n :}
   slots 0= if exit then
   slots PAGE-BYTES * 8 - {: last:n :}
   at last <= if
      last at ?do 0 BODY-OUT i + LE:U64! 8 +loop
      BODY-OUT at + last at - OUT-AT at + FILL-CHECK BODY-OUT last + LE:U64!
   then
   last 8 + BODY-USED !  f slots WRITE-BODIES ;
\ END LEAN GENERATED FLUSH-BODY

\ The piece being written ended, and once a piece's bytes wait in BODY-OUT its
\ full slots written.
: SEAL-PIECE ( fd -- ) {: f:fd :}
   PIECE-AT @ {: place:n :} place abs OUT-AT - {: at:n :} BODY-OUT at + {: p:^ :}
   BODY-USED @ at - {: used:n :} used UP-8 {: len:n :}
   0 p used + LE:U64!
   p len place PIECE-CHECK p len + LE:U64!
   at len + 8 + dup BODY-USED !
   PIECE-BYTES >= if f BODY-USED @ PAGE-BYTES / WRITE-BODIES then
   OUT-AT BODY-USED @ + negate PIECE-AT ! ;

\ A body's head laid, the position of the body answered; APPEND-BYTES of its
\ size bytes and SEAL-PIECE follow.
\ BEGIN LEAN GENERATED START-BODY
: START-BODY ( n n n -- n ) {: key:n kind:n size:n :}
   key 0 <= kind 0 <= or size 0< or if s" a body's key, kind or size is out of range" FILE-REASON E-CORRUPT REASON:STOP then
   BODY-USED @ {: at:n :} BODY-OUT at + {: p:^ :}
   key p UINT! kind swap UINT! size swap UINT! p - BODY-USED +!
   OUT-AT at + dup PIECE-AT ! ;
\ END LEAN GENERATED START-BODY

\ BEGIN LEAN GENERATED APPEND-BYTES
: APPEND-BYTES ( fd str -- ) {: f:fd bytes:str :}
   0 begin dup bytes STR:LEN < while {: at:n :}
      PIECE-AT @ abs PIECE-ROOM + OUT-AT - BODY-USED @ - bytes STR:LEN at - min {: take:n :}
      take 0= if f SEAL-PIECE at else
         bytes STR:DATA at + BODY-OUT BODY-USED @ + take BYTE-COPY
         take BODY-USED +! at take +
      then
   repeat drop ;
\ END LEAN GENERATED APPEND-BYTES

\ BEGIN LEAN GENERATED BODY-ENTRY?
: BODY-ENTRY? ( n n -- bool )
   0 > swap 0 > and ROOT-VERSION @ RECORD-VERSION >=
   TX @ 1 = BODY-END @ 0<> and or and ;
\ END LEAN GENERATED BODY-ENTRY?

\ Where the bodies end that the one at pos can be among: the committed ones
\ before the root, whatever a head says, so no served read asks for a slot its
\ pin does not reach.
: BODY-CEIL ( n -- n )
   COMMITTED-END @ 1+ PAGE-BYTES * >= TX @ 1 = and BODY-END @ 0<> and
   if OUT-AT BODY-USED @ + else COMMITTED-END @ PAGE-BYTES * then ;
\ count slots from id at BODY-IN, those of the open transaction past BODY-END
\ from BODY-OUT.
: SLOTS-IN ( n n -- ) {: id:n count:n :}
   id COMMITTED-END @ > if BODY-END @ id - 1+ count min else count then {: written:n :}
   id written BODY-IN READ-SLOTS
   written PAGE-BYTES * BODY-IN + {: rest:^ :}
   BODY-OUT rest count written - PAGE-BYTES * BYTE-COPY ;
\ Where BODY-IN has the len bytes from pos, all before BODY-CEIL, read there
\ unless it holds them. A local handle's one read takes the slots a piece can
\ have; a served one's takes no more than it needs.
: READ-IN ( n n -- ^u8 ) {: pos:n len:n :}
   pos IN-AT @ < pos len + IN-END @ > or if
      FORGET-IN
      pos PAGE-BYTES / {: id:n :}
      pos len + 1- PAGE-BYTES / id - 1+ {: need:n :}
      pos BODY-CEIL {: end:n :}
      CACHED? if need else end PAGE-BYTES 1- + PAGE-BYTES / id - PIECE-SLOTS min then {: count:n :}
      id count SLOTS-IN
      id PAGE-BYTES * IN-AT !  id count + PAGE-BYTES * end min IN-END !
   then BODY-IN pos IN-AT @ - + ;
\ The piece at place, len bytes with its check, read into BODY-IN and checked.
: CHECKED-PIECE ( n n -- ^u8 ) {: place:n len:n :}
   place abs len READ-IN {: p:^ :}
   p len 8 - place PIECE-CHECK p len 8 - + LE:U64@ <> if place abs PAGE-BYTES / s" a body's piece that starts in it does not match its check" PAGE-REASON E-CORRUPT REASON:STOP then
   place IN-PIECE ! place MARKED! p ;
\ The len bytes of the piece at place, its first or all of them, where they
\ need no check though not marked: not yet written, the open transaction's own
\ or checked in BODY-IN last. NULL-PTR where they need one.
: SURE ( n n -- ^u8 ) {: place:n len:n :}
   place abs {: pos:n :}
   TX @ 1 = pos OUT-AT >= and pos OUT-AT BODY-USED @ + < and if
      BODY-OUT pos OUT-AT - + exit
   then
   pos PAGE-BYTES < pos pos BODY-CEIL >= or pos 7 and 0<> or if pos PAGE-BYTES / s" a body's piece starts at no place of the store's bodies" PAGE-REASON E-CORRUPT REASON:STOP then
   pos pos len + OWN? if pos PAGE-BYTES /mod MAPPED + exit then
   place IN-PIECE @ = if BODY-IN pos IN-AT @ - + else NULL-PTR then ;
\ The piece at place, not marked, which has left bytes of its body from there
\ on; PIECE, one that may be: lent until the next read.
: UNMARKED ( n n -- ^u8 ) PIECE-LEN {: place:n len:n :}
   place len SURE dup NULL-PTR = if drop place len CHECKED-PIECE then ;
: PIECE ( n n -- ^u8 ) {: place:n left:n :}
   place MARKED dup NULL-PTR = if drop place left UNMARKED then ;

27 constant MOST-HEAD
\ The owner, kind, payload length and offset of the first byte that the head
\ at p says, within room bytes.
: HEAD@ ( ^u8 n -- n n n n ) {: p:^ room:n :}
   p room UINT@ {: owner:n a:n :}
   p a + room a - UINT@ a + {: kind:n b:n :}
   p b + room b - UINT@ b + {: size:n start:n :}
   owner kind size start ;
\ PIECE for the first one of a body, whose head, read before the piece is
\ checked, says how long the body is: no longer than its commit's bodies.
: FIRST-PIECE ( n -- ^u8 ) {: pos:n :}
   pos MARKED dup NULL-PTR <> if exit then drop
   pos BODY-CEIL pos - {: room:n :} MOST-HEAD room min {: len:n :}
   pos len SURE dup NULL-PTR = if drop pos len READ-IN then
   len HEAD@ {: owner:n kind:n size:n start:n :}
   size room > if pos PAGE-BYTES / s" a body that starts in it is longer than the store's bodies" PAGE-REASON E-CORRUPT REASON:STOP then
   size start + EXTENT-LEN room > if pos PAGE-BYTES / s" a body that starts in it runs past the store's bodies" PAGE-REASON E-CORRUPT REASON:STOP then
   pos size start + UNMARKED ;

\ Return kind, payload length and offset of first byte.
\ BEGIN LEAN GENERATED BODY-HEAD
: BODY-HEAD ( n n -- n n n ) {: key:n pos:n :}
   VIEW 2drop key pos BODY-ENTRY? 0= if s" a body's key or position is not a body entry" FILE-REASON E-CORRUPT REASON:STOP then
   pos FIRST-PIECE MOST-HEAD HEAD@ {: owner:n kind:n size:n start:n :}
   owner key <> kind 0 <= or if pos PAGE-BYTES / s" a body's owner or kind is wrong" PAGE-REASON E-CORRUPT REASON:STOP then
   kind size start ;
\ END LEAN GENERATED BODY-HEAD

public
: BODY-INFO ( n n -- n n ) BODY-HEAD drop ;

private
\ Visits the bytes from up to end of the body at pos, whose head and data are
\ size bytes and counted together, reading only the pieces they lie in.
\ BEGIN LEAN GENERATED CHUNKS
: CHUNKS ( R n n n n [ R str -- R ] -- R )
   {: pos:n size:n from:n end:n visit :}
   from begin dup end < while {: at:n :}
      at PIECE-ROOM /mod {: off:n k:n :}
      k PIECE-BYTES * pos + k 0<> if negate then  size k PIECE-ROOM * -  PIECE {: p:^ :}
      PIECE-ROOM off - end at - min {: take:n :}
      p off + take >str visit execute
      at take +
   repeat drop ;
\ END LEAN GENERATED CHUNKS

\ BEGIN LEAN GENERATED BODY-CHUNKS
: BODY-CHUNKS ( R n n [ R str -- R ] -- R ) {: key:n pos:n visit :}
   key pos BODY-HEAD {: kind:n size:n start:n :}
   size start + {: end:n :}
   pos end start end visit CHUNKS ;
\ END LEAN GENERATED BODY-CHUNKS

\ BEGIN LEAN GENERATED COPY-BODY
: COPY-BODY ( fd n n -- n ) {: f:fd key:n pos:n :}
   key key pos BODY-INFO START-BODY
   key pos [: f swap APPEND-BYTES ;] BODY-CHUNKS f SEAL-PIECE ;
\ END LEAN GENERATED COPY-BODY

: MATCH-PART ( bool n str str -- bool n ) {: same:bool at:n part:str bytes:str :}
   same bytes STR:DATA at + part STR:LEN >str part STR:= and
   at part STR:LEN + ;
: READ-PART ( n str ^u8 -- n ) {: at:n part:str dst:^ :}
   part STR:DATA dst at + part STR:LEN BYTE-COPY at part STR:LEN + ;

public
\ BEGIN LEAN GENERATED BODY-MATCH?
: BODY-MATCH? ( n n str -- bool ) {: key:n pos:n bytes:str :}
   key pos BODY-INFO nip bytes STR:LEN <> if false exit then
   true 0 key pos [: bytes MATCH-PART ;] BODY-CHUNKS drop ;
\ END LEAN GENERATED BODY-MATCH?

\ BEGIN LEAN GENERATED READ-BODY
: READ-BODY ( n n ^u8 n -- n n ) {: key:n pos:n dst:^ cap:n :}
   key pos BODY-HEAD {: kind:n size:n start:n :}
   size start + {: end:n :}
   size cap <= if 0 pos end start end [: dst READ-PART ;] CHUNKS drop then
   kind size ;
\ END LEAN GENERATED READ-BODY

\ Visits bytes off up to off+len of the body at key and pos, in order, as the
\ strings its pieces hold, reading only the pieces the range spans. A negative
\ offset or length, or a range past the body's end, is E-RANGE, its text the
\ range and the length.
: BODY-RANGE ( R n n n n [ R str -- R ] -- R ) {: key:n pos:n off:n len:n visit :}
   key pos BODY-HEAD {: kind:n size:n start:n :}
   off 0< len 0< or off size len - > or if
      REASON:OPEN s" asked bytes " REASON:APPEND off FMT:INT$ REASON:APPEND
      s"  to " REASON:APPEND off len + FMT:INT$ REASON:APPEND
      s"  of a body of " REASON:APPEND size FMT:INT$ REASON:APPEND
      s"  bytes" REASON:APPEND E-RANGE REASON:STOP
   then
   pos size start + off start + dup len + visit CHUNKS ;

private
\ Checks the visible tree below id: child levels and minima, disjoint
\ ordered partitions, non-root occupancy; a halt ends it at its next page.
\ BEGIN LEAN GENERATED VERIFY-NODE
: VERIFY-ROWS ( R n n n n n n bool [ R n n -- R ] -- R )
   {: id:n limit:n depth:n min-key:n level:n high:n bounded:bool visit :}
   0 TASK:HALT-UNWIND
   depth FRAME {: p:^ :}
   id limit p READ-PAGE
   p COUNT@ {: count:n :}
   level 0 >= if
      p LEVEL@ level <> count 15 < or if id s" its level is wrong or it holds fewer than 15 entries" PAGE-REASON E-CORRUPT REASON:STOP then
      p 0 KEY@ min-key <> if id s" its first key is not its parent's key for it" PAGE-REASON E-CORRUPT REASON:STOP then
   else
      p LEVEL@ 0<> count 2 < and if id s" the root is a branch of fewer than 2 entries" PAGE-REASON E-CORRUPT REASON:STOP then
   then
   count 0<> bounded and if
      p count 1- KEY@ high >= if id s" its last key is not below its parent's next key" PAGE-REASON E-CORRUPT REASON:STOP then
   then
   p LEVEL@ 0<> if
      count 0 ?do
         p i VAL@ limit depth 1+ p i KEY@ p LEVEL@ 1-
         i 1+ count < if p i 1+ KEY@ true else high bounded then
         visit recurse
      loop
   else
      count 0 ?do
         p i KEY@ p i VAL@ visit execute
      loop
   then ;
: VERIFY-NODE ( n n n n n n bool -- )
   [: 2dup BODY-ENTRY? if [: drop ;] BODY-CHUNKS else 2drop then ;] VERIFY-ROWS ;
\ END LEAN GENERATED VERIFY-NODE

\ Distribute pages evenly (for 29 slots, every nonroot page has at least 15).
\ Input count is at most 2^51-1 (MAX-PAGES), so the ceiling addition
\ cannot overflow a signed machine cell; 30 rows split evenly as 15 + 15.
\ BEGIN LEAN GENERATED GROUPS
: GROUPS ( n -- n ) MAX-COUNT 1- + MAX-COUNT / ;
\ END LEAN GENERATED GROUPS
\ BEGIN LEAN GENERATED GROUP-SIZE
: GROUP-SIZE ( n n n -- n ) {: items:n groups:n group:n :}
   items groups / group items groups mod < if 1+ then ;
\ END LEAN GENERATED GROUP-SIZE

\ BEGIN LEAN GENERATED BULK-LEAVES
: BULK-LEAVES ( n [ -- n n ] -- n n ) {: count:n supply :}
   count GROUPS {: leaves:n :}
   WORK-END @ 1+ {: first:n :}
   0 FRAME {: leaf:^ :}
   leaves 0 ?do
      leaf CLEAR-PAGE
      count leaves i GROUP-SIZE {: used:n :}
      used 0 leaf COUNTS!
      used 0 ?do
         supply execute {: key:n val:n :}
         i j or 0<> if key BULK-PREVIOUS @ <= if E-BULK throw then then
         key BULK-PREVIOUS !
         key val leaf i SLOT!
      loop
      leaf APPEND-PAGE drop
   loop first leaves ;
\ END LEAN GENERATED BULK-LEAVES

\ BEGIN LEAN GENERATED BULK-BRANCHES
: BULK-BRANCHES ( n n n -- n n ) {: first:n children:n level:n :}
   children GROUPS {: parents:n :}
   WORK-END @ 1+ {: start:n :}
   0 FRAME {: branch:^ :} 1 FRAME {: child:^ :}
   first BULK-ID !
   parents 0 ?do
      branch CLEAR-PAGE
      children parents i GROUP-SIZE {: used:n :}
      used level branch COUNTS!
      used 0 ?do
         BULK-ID @ WORK-END @ child READ-PAGE
         child 0 KEY@ BULK-ID @ branch i SLOT! 1 BULK-ID +!
      loop
      branch APPEND-PAGE drop
   loop start parents ;
\ END LEAN GENERATED BULK-BRANCHES

\ BEGIN LEAN GENERATED PREPARE-BULK
: PREPARE-BULK ( n [ -- n n ] -- ) {: count:n supply :}
   count supply BULK-LEAVES
   1 BULK-LEVEL !
   begin dup 1 > while
      BULK-LEVEL @ BULK-BRANCHES 1 BULK-LEVEL +!
   repeat drop WORK-ROOT !
   ;
\ END LEAN GENERATED PREPARE-BULK

\ BEGIN LEAN GENERATED BULK-KEEP
: BULK-KEEP ( n [ -- n n ] -- n [ -- n n ] ) {: count:n supply :}
   count supply PREPARE-BULK count supply ;
\ END LEAN GENERATED BULK-KEEP

\ A bootstrap request uses the existing sorted writer once, before the
\ first root publication. Snapshot the final sorted pairs, not bodies.
\ BEGIN LEAN GENERATED KEEP-PAIR
: KEEP-PAIR ( n n ^VEC:vector<n> -- ) {: key:n val:n vec:^ :}
   key vec VEC:PUSH ! val vec VEC:PUSH ! ;
\ END LEAN GENERATED KEEP-PAIR

\ BEGIN LEAN GENERATED NEXT-PAIR
: NEXT-PAIR ( ^VEC:vector<n> -- n n ) {: vec:^ :}
   BULK-ID @ {: at:n :} 2 BULK-ID +!
   vec at VEC:AT @ vec at 1+ VEC:AT @ ;
\ END LEAN GENERATED NEXT-PAIR

\ BEGIN LEAN GENERATED PREPARE-DENSE
: PREPARE-DENSE ( ^VEC:vector<n> n -- ) {: vec:^ frontier:n :}
   WORK-ROOT @ WORK-END @ $8000000000000000 $7FFFFFFFFFFFFFFF 0
   [: vec KEEP-PAIR ;] WALK
   WORK-ROOT @ WORK-END @ $7FFFFFFFFFFFFFFF FIND if
      $7FFFFFFFFFFFFFFF swap vec KEEP-PAIR
   else drop then
   CHECK-SPILL DISCARD frontier WORK-END ! 0 BULK-ID !
   vec VEC:COUNT dup 0= if
      drop 0 FRAME dup CLEAR-PAGE APPEND-PAGE WORK-ROOT ! exit
   then
   2 / [: vec NEXT-PAIR ;] PREPARE-BULK ;
\ END LEAN GENERATED PREPARE-DENSE

\ BEGIN LEAN GENERATED FLUSH-DENSE
: FLUSH-DENSE ( n -- ) {: frontier:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: vec:^ :}
   [: vec frontier PREPARE-DENSE ;] [: vec VEC:DELETE ;] finally ;
\ END LEAN GENERATED FLUSH-DENSE

\ BEGIN LEAN GENERATED COPY-PAGE
\ Compute the row count and the slots the bodies take, one after another.
: COPY-PLAN-ROW ( n n n n -- n n ) {: rows:n bytes:n key:n val:n :}
   rows 1+ bytes key val BODY-ENTRY? if
      key val BODY-HEAD + EXTENT-LEN nip +
   then ;
: BODIES-SLOTS ( n -- n ) PAGE-BYTES 1- + PAGE-BYTES / ;
: COPY-PLAN ( n -- n n ) {: id:n :}
   0 0 id COMMITTED-END @ 0 0 -1 0 false ['] COPY-PLAN-ROW VERIFY-ROWS
   BODIES-SLOTS ;

\ Verify and count in one preflight traversal, still before creating the
\ shadow. Each body head is decoded once; CHUNKS verifies every piece. Reuse
\ the bulk scratch cells only while IDLE owns the handle.
: COPY-VERIFY-ROW ( n n n n -- n n ) {: rows:n bytes:n key:n val:n :}
   rows 1+ bytes key val BODY-ENTRY? if
      key val BODY-HEAD {: kind:n size:n start:n :}
      size start + {: end:n :}
      val end start end [: drop ;] CHUNKS
      end EXTENT-LEN +
   then ;
: COPY-VERIFY-PLAN ( -- )
   0 0 COMMITTED-ROOT @ COMMITTED-END @ 0 0 -1 0 false
   ['] COPY-VERIFY-ROW VERIFY-ROWS
   BODIES-SLOTS BULK-LEVEL ! BULK-PREVIOUS ! ;

\ The root must be the final physical page, including for an empty tree.
: COPY-TREE-PAGES ( n -- n )
   GROUPS 1 max 0 swap begin dup 1 > while
      tuck + swap GROUPS
   repeat + ;

\ Bodies occupy the exact prefix computed by COPY-PLAN. Leaves occupy the
\ following interval, in key order. Writes may interleave, but a body never
\ crosses into a tree page. No vector or temporary index grows with the store.
: COPY-DENSE-ROW ( n n fd n n n [ n -- ] -- )
   {: key:n val:n f:fd base:n count:n leaves:n hook :}
   DELETE-LEFT {: leaf:^ :}
   BULK-ID @ {: group:n :}
   COPY-END @ {: slot:n :}
   slot 0= if leaf CLEAR-PAGE count leaves group GROUP-SIZE 0 leaf COUNTS! then
   leaf COUNT@ {: used:n :}
   key key val BODY-ENTRY? if f key val COPY-BODY else val then
   leaf slot SLOT!
   slot 1+ used = if
      f leaf base group + 1+ WRITE-PAGE
      0 COPY-END ! 1 BULK-ID +!
      group 0= if 6 hook execute then
   else 1 COPY-END +! then ;

\ Read completed shadow children, not the source mapping. Every parent
\ is written above all its children and has their exact minimum keys.
: COPY-DENSE-BRANCHES ( fd n n n -- n n ) {: f:fd first:n children:n level:n :}
   children GROUPS {: parents:n :}
   first children + {: start:n :}
   DELETE-LEFT {: branch:^ :} DELETE-RIGHT {: child:^ :}
   first
   parents 0 ?do
      0 TASK:HALT-UNWIND
      branch CLEAR-PAGE
      children parents i GROUP-SIZE {: used:n :}
      used level branch COUNTS!
      used 0 ?do {: id:n :}
         f id OFFSET child PAGE-BYTES READ-EXACT 0= if
            id s" the copied file ends before this page" PAGE-REASON E-CORRUPT REASON:STOP
         then
         1 STAT-PAGE-READS STAT+ id child SEALED
         child 0 KEY@ id branch i SLOT! id 1+
      loop
      f branch start i + WRITE-PAGE
   loop drop start parents ;

: COPY-PAGE ( fd n n [ n -- ] -- n ) {: f:fd id:n depth:n hook :}
   depth 0<> if E-STATE throw then
   BULK-PREVIOUS @ {: count:n :} BULK-LEVEL @ {: base:n :}
   base count COPY-TREE-PAGES + MAX-PAGES > if
      0 s" a store holds at most MAX-PAGES pages" STORE-FAULT then
   count GROUPS 1 max {: leaves:n :}
   0 BODY-END ! 0 BODY-USED ! 0 BULK-ID ! 0 COPY-END !
   count 0= if
      DELETE-LEFT dup CLEAR-PAGE
      f swap 1 WRITE-PAGE 6 hook execute 1 exit
   then
   id COMMITTED-END @ 0 0 -1 0 false
   [: f base count leaves hook COPY-DENSE-ROW ;] VERIFY-ROWS
   f FLUSH-BODY
   BODY-END @ base <> BULK-ID @ leaves <> or COPY-END @ 0<> or if s" the copy holds other pages than were counted for it" FILE-REASON E-CORRUPT REASON:STOP then
   base 1+ leaves 1
   begin over 1 > while {: first:n children:n level:n :}
      f first children level COPY-DENSE-BRANCHES level 1+
   repeat drop drop ;
\ END LEAN GENERATED COPY-PAGE

\ BEGIN LEAN GENERATED SYNC-SELECTED-DIR
: SYNC-SELECTED-DIR ( str -- ) {: dir:str :}
   dir ['] FS-LOCK:OPEN-DIR FILE-CALL {: f:fd :}
   [: [: f FD>N OS-FILE:FULL-SYNC 0<> if
         OS-FILE:ERRNO E-FS-SYNC FS:ERRNO-STOP
      then ;] s" directory sync failed" DURABLE ;]
   [: f FD>N OS-FILE:CLOSE ;] finally ;
\ END LEAN GENERATED SYNC-SELECTED-DIR

: SHADOW-ROOT ( str n -- ) {: root:str id:n :}
   root GENERATION @ id ROOT-RECORD$ s" shadow root publication failed" CREATE-DURABLE
   PUBLISHED ;

\ A halt is served before each step, so one after the last page ends the
\ copy before the sync or the shadow root; neither step serves one.
\ BEGIN LEAN GENERATED COPY-TREE
: COPY-TREE ( fd str [ n -- ] n -- ) {: f:fd root:str hook phase:n :}
   0 phase begin
      NATIVE-COMPACTION:SHADOW {: id:n op:n next:n :}
      op 0<>
   while
      0 TASK:HALT-UNWIND
      op 3 = if
         0 COPY-END !
         f COMMITTED-ROOT @ 0 hook COPY-PAGE
      else op 4 = if
         [: f FD:SYNC ;] s" shadow pages sync failed" DURABLE id
      else op 5 = if root id SHADOW-ROOT id
      else E-STATE throw
      then then then
      next
   repeat ;
\ END LEAN GENERATED COPY-TREE

public

\ An explicitly managed shadow destination. The caller holds a separate
\ stable writer lock, owns both currently nonexistent target paths, and
\ publishes a selector only after this word returns. On throwing or a halt,
\ no source changes are made and the pages' descriptor is closed; the
\ manager can discard its inactive slot.
\ BEGIN LEAN GENERATED COMPACT-TO
: COMPACT-TO ( str str [ n -- ] -- ) {: pages:str root:str hook :}
   IDLE
   pages STR:LEN 0= root STR:LEN 0= or if
      s" a compaction's pages and root paths are both set: give each a path" E-PATH REASON:THROW
   then
   pages root STR:= if
      s" a compaction's pages file and root record are both " pages
      s" : give them different names" PATH-STOP
   then
   root ['] FS:EXISTS? FILE-CALL if
      s" the compaction's root record " root
      s"  exists already: a compaction writes only to new paths" PATH-STOP
   then
   pages PARENT-LEN {: n:n :}
   root PARENT-LEN n <> if pages root APART-STOP then
   pages STR:DATA n >str root STR:DATA n >str STR:= 0= if pages root APART-STOP then
   0 NATIVE-COMPACTION:SHADOW {: verify:n beforeOpen:n :}
   verify 1 <> if E-STATE throw then
   COPY-VERIFY-PLAN
   beforeOpen NATIVE-COMPACTION:SHADOW {: open:n beforeCopy:n :}
   open 2 <> if E-STATE throw then
   pages CREATE-DATA {: f:fd :}
   1 WALKING? !
   [: f root hook beforeCopy COPY-TREE ;]
   [: 0 WALKING? ! f FD>N OS-FILE:CLOSE ;] finally ;
\ END LEAN GENERATED COMPACT-TO

: TELEMETRY! ( bool -- ) if 1 else 0 then COUNTING? ! ;
: TELEMETRY-RESET ( -- ) STAT-COUNT 0 ?do 0 COUNTERS i cells + CELL-VIEW ! loop ;
: TELEMETRY@ ( n -- n ) {: stat:n :}
   stat 0< stat STAT-COUNT >= or if E-STATE throw then
   COUNTERS stat cells + CELL-VIEW @ ;

\ BEGIN LEAN GENERATED CREATE-STORE
: CREATE-STORE ( str str -- ) {: pages:str root:str :}
   pages root PATHS
   root ['] FS:EXISTS? FILE-CALL if
      s" the root record " root
      s"  exists already: CREATE-STORE makes a store only where none is; open that store, or give new paths" PATH-STOP
   then
   pages CREATE-STORE-DATA ADOPT
   [: TAKE-LOCK pages root INITIAL-ROOT ;] catch {: code:n :}
   code 0<> if DROP-DATA pages root DROP-CREATED code throw then ;
\ END LEAN GENERATED CREATE-STORE

\ BEGIN LEAN GENERATED OPEN
: OPEN ( str str -- ) {: pages:str root:str :}
   pages root PATHS
   pages ['] FS:OPEN-RDWR-NOFOLLOW FILE-CALL ADOPT
   ['] OPEN-WRITER catch {: code:n :}
   code 0<> if DROP-DATA code throw then ;
\ END LEAN GENERATED OPEN

private
\ BEGIN LEAN GENERATED OPEN-READ-MODE
: OPEN-READ-MODE ( str str -- ) {: pages:str root:str :}
   pages root PATHS
   pages OPEN-READ-FD ADOPT
   1 READER? !
   [: OPEN-ROOT ;] catch {: code:n :}
   code 0<> if DROP-DATA code throw then ;
\ END LEAN GENERATED OPEN-READ-MODE

public
\ BEGIN LEAN GENERATED CLOSE
: CLOSE ( -- ) TRUE? WALKING? @ 0<> if E-STATE throw then DROP-DATA ;
\ END LEAN GENERATED CLOSE

\ BEGIN LEAN GENERATED TX-BEGIN
: TX-BEGIN ( -- )
   IDLE COMMITTED-ROOT @ WORK-ROOT ! COMMITTED-END @ WORK-END !
   0 BOOTSTRAP? ! 0 BODY-END ! 0 BODY-USED ! FORGET-IN RETIRED-BODY @ 2 and RETIRED-BODY ! 1 TX ! ;
\ END LEAN GENERATED TX-BEGIN

\ BEGIN LEAN GENERATED PUT ROOT
private
: PUT-ENTRY ( n n -- ) {: key:n val:n :}
   2 TX !
   WORK-ROOT @ key val 0 INSERT
   0 FRAME {: p:^ :}
   p WORK-ROOT @ STAGE-PAGES {: left:n lk:n right:n rk:n :}
   right 0= if left WORK-ROOT ! else
      p LEVEL@ 1+ {: level:n :}
      level HEIGHT-LIMIT >= if 0 s" a store's tree is at most HEIGHT-LIMIT levels high" STORE-FAULT then
      p CLEAR-PAGE 2 level p COUNTS!
      lk left p 0 SLOT! rk right p 1 SLOT!
      p 0 STAGE WORK-ROOT !
   then
   1 TX ! ;
public
: PUT ( n n -- ) {: key:n val:n :}
   WRITER TX @ 1 <> WALKING? @ 0<> or if E-STATE throw then
   key val BODY-ENTRY? if E-PLAIN-VALUE throw then
   key val PUT-ENTRY ;
\ END LEAN GENERATED PUT ROOT

\ Explicit bulk bootstrap only, bounded by the size of the prior file
\ (one full fanout squared). Larger stores keep ordinary incremental COW.
\ BEGIN LEAN GENERATED DENSE-BOOTSTRAP
: DENSE-BOOTSTRAP ( -- )
   WRITER TX @ 1 <> WALKING? @ 0<> or DIRTY? or if E-STATE throw then
   COMMITTED-END @ MAX-COUNT dup * <= if 1 BOOTSTRAP? ! then ;
\ END LEAN GENERATED DENSE-BOOTSTRAP

private
\ Throws E-PLAIN-VALUE when the writer's tree holds a value above 0 at a key
\ above 0: one walk of the positive keys, then the largest, which WALK's
\ bound leaves out.
: NO-PLAIN ( -- )
   WORK-ROOT @ WORK-END @ 1 $7FFFFFFFFFFFFFFF 0
   [: nip 0 > if E-PLAIN-VALUE throw then ;] WALK
   WORK-ROOT @ WORK-END @ $7FFFFFFFFFFFFFFF FIND
   swap 0 > and if E-PLAIN-VALUE throw then ;
public

\ A store holding bodies reads a value above 0 at a key above 0 as a body's
\ position (BODY-ENTRY?), so it holds no plain value there: PUT rejects one
\ once the transaction holds a body or the store's format does, and each
\ transaction's first body into a version-1 store rejects a store already
\ holding one (NO-PLAIN), both with E-PLAIN-VALUE and the transaction left
\ as it was. Positive keys then hold legacy negative heads or checked body
\ positions.
\ BEGIN LEAN GENERATED PUT-BODY
: PUT-BODY ( n n str -- ) {: key:n kind:n bytes:str :}
   WRITER TX @ 1 <> WALKING? @ 0<> or key 0 <= or kind 0 <= or if E-STATE throw then
   BODY-END @ 0= ROOT-VERSION @ RECORD-VERSION < and if NO-PLAIN then
   2 TX !
   \ A bulk build can have appended tree pages before the first body.
   \ Private tree IDs are virtual until FLUSH-PAGE follows the last body.
   BODY-END @ 0= if DIRTY? if DISK-END @ else WORK-END @ then dup BODY-BASE ! BODY-END ! then
   key kind bytes STR:LEN START-BODY {: pos:n :}
   DATA bytes APPEND-BYTES DATA SEAL-PIECE
   1 TX ! key pos PUT-ENTRY ;
\ END LEAN GENERATED PUT-BODY

private
\ All PUT-BODY does before its bytes.
: BEGIN-BODY ( n n n -- n ) {: key:n kind:n size:n :}
   WRITER TX @ 1 <> WALKING? @ 0<> or if E-STATE throw then
   key 0 <= kind 0 <= or size 0< or if E-STATE throw then
   BODY-END @ 0= ROOT-VERSION @ RECORD-VERSION < and if NO-PLAIN then
   2 TX !
   BODY-END @ 0= if
      DIRTY? if DISK-END @ else WORK-END @ then dup BODY-BASE ! BODY-END !
   then
   key kind size START-BODY ;
\ WALKING? refuses source the words that TX 2 admits, CLOSE and TX-ABORT.
: NEXT-PIECE ( R [ R -- R str ] -- R str ) {: source :}
   1 WALKING? ! source [: 0 WALKING? ! ;] finally ;
: CHECK-PIECE ( n n n -- ) {: len:n left:n size:n :}
   len 0 > len left <= and if exit then
   REASON:OPEN s" the source of a body of " REASON:APPEND
   size FMT:INT$ REASON:APPEND s"  bytes gave " REASON:APPEND
   len FMT:INT$ REASON:APPEND s"  with " REASON:APPEND
   left FMT:INT$ REASON:APPEND
   s"  still to come: give 1 or more, up to what is to come" REASON:APPEND
   E-RANGE REASON:STOP ;
public
\ PUT-BODY of size bytes that source gives in pieces of 1 byte or more, each
\ borrowed until source is called again. The writer is held while source
\ runs, so a source that waits for a peer holds every other writer: spool it
\ first.
: PUT-STREAM ( R n n n [ R -- R str ] -- R )
   {: key:n kind:n size:n source :}
   key kind size BEGIN-BODY {: pos:n :}
   size begin dup 0 > while {: left:n :}
      source NEXT-PIECE {: piece:str :}
      piece STR:LEN left size CHECK-PIECE
      DATA piece APPEND-BYTES
      left piece STR:LEN -
   repeat drop
   DATA SEAL-PIECE
   1 TX ! key pos PUT-ENTRY ;

\ BEGIN LEAN GENERATED DELETE
: DELETE ( n -- bool ) {: key:n :}
   WRITER TX @ 1 <> WALKING? @ 0<> or if E-STATE throw then
   WORK-ROOT @ WORK-END @ key FIND 0= if drop false exit then
   key swap 0 RETIRE-BODY
   2 TX !
   WORK-ROOT @ key 0 ERASE 2drop WORK-ROOT !
   1 TX ! true ;
\ END LEAN GENERATED DELETE

\ Build a new immutable tree under an active transaction, not an online
\ compactor. Count is exact; source emits signed key/value in increasing order.
\ BEGIN LEAN GENERATED BULK-BUILD
: BULK-BUILD ( n [ -- n n ] -- ) {: count:n supply :}
   WRITER TX @ 1 <> WALKING? @ 0<> or if E-STATE throw then
   count 0< count MAX-PAGES > or if
      REASON:OPEN s" a bulk build's count is 0 to MAX-PAGES" REASON:APPEND
      S\" \n" REASON:APPEND count FMT:INT$ REASON:APPEND E-BULK REASON:STOP
   then
   WORK-ROOT @ WORK-END @ 0 FRAME READ-PAGE
   0 FRAME COUNT@ 0<> if E-BULK throw then
   count 0= if exit then
   0 BOOTSTRAP? !
   ROOT-VERSION @ RECORD-VERSION >= BODY-END @ 0<> or if E-BULK throw then
   2 TX !
   DIRTY? if DISK-END @ WORK-END ! DISCARD then
   1 WALKING? !
   count supply ['] BULK-KEEP catch
   >r 2drop r>
   0 WALKING? ! dup 0<> if throw else drop then
   1 TX ! ;
\ END LEAN GENERATED BULK-BUILD

\ BEGIN LEAN GENERATED TX-ABORT
: TX-ABORT ( -- )
   WRITER TX @ 0= TX @ 3 >= or WALKING? @ 0<> or if E-STATE throw then
   2 TX ! DISCARD DATA COMMITTED-END @ PAGE-BYTES * ['] FD:RESIZE FILE-CALL 0 TX ! ;
\ END LEAN GENERATED TX-ABORT

private
ENUM commit-phase staged pages-synced complete ;ENUM
ENUM commit-next synced ;ENUM
ENUM root-next installed ;ENUM

\ BEGIN LEAN GENERATED SYNC-APPEND
: SYNC-APPEND ( fd -- commit-next ) {: f:fd :}
   DIRTY? if
      BODY-END @ 0<> if
         f FLUSH-BODY BODY-VERSION ROOT-VERSION ! BODY-END @
      else DISK-END @ then
      BOOTSTRAP? @ 0<> if FLUSH-DENSE else
         WORK-END ! WORK-ROOT @ 0 FLUSH-PAGE WORK-ROOT ! CHECK-SPILL DISCARD
      then
   then
   WORK-ROOT @ WORK-END @ <> if E-STATE throw then
   f SYNC-PAGES
   construct commit-next synced ;
\ END LEAN GENERATED SYNC-APPEND

\ COMMIT of the record for gen and root answered into p (spec Commit's
\ COMMIT, then Recv or Eof): COMMITTED's generation checked, then the pages
\ this commit sent marked present in the cache. A halt in its wait loses
\ the session: END while the server commits breaks the protocol, and only
\ COMMITTED says whether the commit was published, so the server's end of
\ the session decides it, old or new and whole.
: COMMITTED-INTO ( ^pending n n ^cache ^remote -- )
   {: p:^pending gen:n root:n c:^cache r:^remote :}
   gen root ROOT-RECORD$ {: rec:str :}
   p r [: r OUT-BUF HEAD-BYTES + LE:U64!
      rec STR:DATA r OUT-BUF HEAD-BYTES 8 + + ROOT-BYTES BYTE-COPY
      COMMIT-KIND 8 ROOT-BYTES + r OUT-BUF HEAD!  HEAD-BYTES 8 + ROOT-BYTES + ;]
   [: drop 0 s" a halt ended a COMMIT the server had not answered" r LOSE ;]
   EXCHANGE
   p ANSWER-BUF 8 + LE:U64@ gen <> if
      0 s" the server broke the protocol: COMMITTED names another generation than its COMMIT" r LOSE
      r ENDED
   then
   COMMITTED-END @ 1+ root over - 1+ c MARK-PRESENT ;
\ The served PUBLISH-ROOT, in the active handle: a halt due at its start
\ is served before COMMIT is sent, so the writer's END aborts the
\ transaction.
: COMMIT-SERVED ( n n -- ) {: gen:n root:n :}
   0 TASK:HALT-UNWIND
   CACHE @ {: c:^cache :}
   COMMITTED-KIND 16 [: gen root c c OWNER COMMITTED-INTO ;] WITH-PENDING ;
\ The host's publication of the root record for generation and root: a
\ local store replaces ROOT$ by a synced atomic write, and a failure that
\ may have written stops the process (DURABLE); a served one sends COMMIT
\ and awaits COMMITTED, so complete means the server has synced the pages
\ and published the root.
: PUBLISH-ROOT ( n n -- ) {: generation:n root:n :}
   CACHED? if generation root COMMIT-SERVED exit then
   [: ROOT$ generation root ROOT-RECORD$ FS:ATOMIC-WRITE-PRIVATE-SYNCED ;]
   s" root publication failed" DURABLE ;

\ BEGIN LEAN GENERATED INSTALL-ROOT
: INSTALL-ROOT ( fd -- root-next )
   drop
   GENERATION @ 1+ WORK-ROOT @ {: generation:n root:n :}
   generation root PUBLISH-ROOT
   PUBLISHED
   generation GENERATION !
   root COMMITTED-ROOT ! root COMMITTED-END !
   construct root-next installed ;
\ END LEAN GENERATED INSTALL-ROOT

\ The transaction remains fenced across the publication machine. A failed
\ page write, or a root publication that failed before writing, leaves it
\ fenced until close, and the next open trims the pages past the installed
\ root; a failed sync, or a publication that may have written, is a FAULT.
\ BEGIN LEAN GENERATED ORDINARY COMMIT
: COMMIT-ADMISSION ( n n n n n -- n )
   {: v0:n v1:n v2:n v3:n v4:n :} 
   v0 1 = if v1 0 = if v2 v3 = if 1 else v4 9223372036854775807 = if 2 else 3 then then else 0 then else 0 then ;
: COMMIT-CANCEL ( n -- bool )
   {: v0:n :} 
   v0 0 = if false else v0 3 < then ;
FSM:DEFINE COMMIT-PUBLICATION ( fd ) commit-phase commit-next
   IN staged SYNC-APPEND
      synced - >pages-synced
   IN pages-synced INSTALL-ROOT ( root-next )
      installed - >complete
   FINAL complete -
;DEFINE

public

: COMMIT ( -- )
   WRITER TX @ WALKING? @ WORK-ROOT @ COMMITTED-ROOT @ GENERATION @ COMMIT-ADMISSION
   dup 0= if drop E-STATE throw then
   dup 1 = if drop 0 TX ! exit then
   2 = if 0 s" a store's generation number has no next" STORE-FAULT then
   3 TX !
   DATA construct commit-phase staged COMMIT-PUBLICATION
   RETIRED-BODY @ 1 and 0<> if 2 RETIRED-BODY ! then
   0 TX ! ;

: WITH-TRANSACTION ( R [ R -- S ] -- S ) {: body :}
   TX-BEGIN
   [: body execute COMMIT ;]
   [: TX @ COMMIT-CANCEL if TX-ABORT then ;] finally ;
\ END LEAN GENERATED ORDINARY COMMIT

\ The open tree's generation: every commit that changes the root publishes
\ one more, an unchanged one none, and compaction keeps it.
: COMMITS ( -- n ) TRUE? GENERATION @ ;
\ Whether the open transaction changed the root, the test by which COMMIT
\ publishes it or nothing.
: CHANGED? ( -- bool )
   WRITER TX @ 1 <> WALKING? @ 0<> or if E-STATE throw then
   WORK-ROOT @ COMMITTED-ROOT @ <> ;

\ BEGIN LEAN GENERATED GET POINT
: GET ( n -- n bool ) {: key:n :}
   WALKING? @ 0<> if E-STATE throw then 1 STAT-GETS STAT+ VIEW key FIND ;
\ END LEAN GENERATED GET POINT
\ BEGIN LEAN GENERATED SEEK
\ First entry in [low, high), on the same snapshot as GET. There is
\ no borrowed range frame outside the call, so nested independent
\ cursor providers may seek between visits without copying a graph.
: SEEK ( n n -- n n bool )
   {: low:n high:n :}
   WALKING? @ 0<> if E-STATE throw then
   low high >= if 0 0 false exit then
   VIEW low high FIRST-IN ;
\ END LEAN GENERATED SEEK

\ BEGIN LEAN GENERATED VERIFY
: VERIFY ( -- )
   WALKING? @ 0<> if E-STATE throw then
   VIEW 0 0 -1 0 false VERIFY-NODE ;
\ END LEAN GENERATED VERIFY

\ BEGIN LEAN GENERATED RANGE
: RANGE ( R n n [ R n n -- R ] -- R ) {: low:n high:n visit :}
   WALKING? @ 0<> if E-STATE throw then
   1 STAT-RANGES STAT+ VIEW low high >= if 2drop exit then
   1 WALKING? !
   low high 0 visit [: WALK-KEEP ;] catch
   >r 2drop 2drop 2drop r>
   0 WALKING? ! dup 0<> if throw else drop then ;
\ END LEAN GENERATED RANGE

\ Borrow an already allocated handle for a pinned snapshot or one writer.
\ Closing does not commit. An unclosed transaction cannot silently publish.
\ BEGIN LEAN GENERATED WITH-READ
: WITH-READ ( R ^u8 str str [ R -- S ] -- S )
   {: handle:^u8 pages:str root:str body :}
   handle [: pages root OPEN-READ-MODE body ['] CLOSE finally ;] WITH-HANDLE ;
\ END LEAN GENERATED WITH-READ
\ BEGIN LEAN GENERATED WITH-WRITER
: WITH-WRITER ( R ^u8 str str [ R -- S ] -- S )
   {: handle:^u8 pages:str root:str body :}
   handle [: pages root OPEN body ['] CLOSE finally ;] WITH-HANDLE ;
\ END LEAN GENERATED WITH-WRITER


private
\ ---- a lock's wait ----
\ Waits until f, a descriptor of the file at path, holds that file's
\ exclusive flock, which another holder had when the caller's try found it
\ held, and returns; f is the caller's again. FS-LOCK:WAIT blocks the
\ calling task in the kernel's lock queue, which grants the lock at the
\ holder's release, close or death. A task blocked in a host call cannot be
\ halted, so a halt during the wait is served once the lock is granted: f
\ closed, which gives the lock back at once, then the halt's unwind. The
\ kernel's grant is neither FIFO nor fair: a releasing holder was measured
\ retaking it 29 times before a woken waiter. A failed wait closes f and
\ throws E-STORE-FILE naming path and stating its errno.
: WAIT-LOCK ( fd str -- ) {: f:fd path:str :}
   [: f FS-LOCK:WAIT ;] catch {: failed:n :}
   failed 0<> if
      FS:ERRNO {: cause:n :}
      f FD>N OS-FILE:CLOSE
      failed E-FS-IO = if
         cause FS:CAUSE!
         REASON:OPEN s" the wait for the flock of " REASON:APPEND path REASON:APPEND
         s"  failed" REASON:APPEND cause ERRNO+ E-STORE-FILE REASON:STOP
      then
      failed FILE-THROW
   then
   TASK:HALT-DUE? if f FD>N OS-FILE:CLOSE  0 TASK:HALT-UNWIND then ;

\ OPEN, its pages file's flock waited for (WAIT-LOCK) while another writer
\ holds it, and that descriptor adopted. The writer's open past its lock
\ (OPEN-HELD) takes no second flock: on Windows a handle that holds the lock
\ and locks again is refused.
: OPEN-COOPERATING ( str str -- )
   {: pages:str root:str :}
   pages root PATHS
   pages ['] FS:OPEN-RDWR-NOFOLLOW FILE-CALL {: f:fd :}
   false [: drop f FS-LOCK:TRY ;] catch
   dup 0<> if f FD>N OS-FILE:CLOSE FILE-THROW then drop
   0= if f pages WAIT-LOCK then
   f ADOPT
   ['] OPEN-HELD catch {: failed:n :}
   failed 0<> if DROP-DATA failed throw then ;

public
\ Cooperating workers wait for the pages file's lock before their short
\ write turn, in the kernel's lock queue on the descriptor they then write
\ through (WAIT-LOCK), rather than treating a busy writer as a failed
\ durable attempt; a halt is served once the lock is granted. WITH-WRITER
\ fails fast instead.
: WITH-WRITER-WAIT ( R ^u8 str str [ R -- S ] -- S )
   {: handle:^u8 pages:str root:str body :}
   handle [: pages root OPEN-COOPERATING body ['] CLOSE finally ;] WITH-HANDLE ;

private
\ The managed server leases one selected pair per operation. The original
\ root is its selector after the first cutover; old root formats are slot 0.
\ Other slots are addressed by token parity, but tokens never repeat.
$5A4250534C4F5431 constant SELECTOR-MAGIC
32 constant SELECTOR-BYTES
\ Check after 512 KiB or a quarter-file of commit growth, whichever is larger.
1024 constant RECHECK-PAGES
: NEXT-GC-CHECK ( n -- n ) dup 4 / RECHECK-PAGES max + ;
\ The size to walk the store at again after a walk at pages pages found dense
\ of them live. WORTHWHILE takes a copy once more than a fifth of the live
\ pages, the budget, are dead: the next walk comes when what is left of it is
\ written, but no sooner than a twentieth of the live pages and RECHECK-PAGES.
\ - A walk that leads to no copy, the disk having room, leaves the store with
\   fewer than 512 dead pages, or at most at 1.2 times its live pages and what
\   was written during it. So, while
\   writes take no live page away, a copy starts at the latest at 1.2 and a
\   twentieth, 1.25, or RECHECK-PAGES past that walk, and what is written
\   during the two walks.
\ - A walk reads the live pages and comes a twentieth of them after the last,
\   so walks read at most 20 pages for each page written. The fewer pages die,
\   the further a store grows between two copies: of live pages L, with a share
\   d of what is written dead, L / (6d - 1) pages, which is five walks where a
\   half dies and 30 where a fifth does, the store then 6 times as large.
: NEXT-LIVE-CHECK ( n n -- n ) {: pages:n dense:n :}
   dense 5 / pages dense - -  dense 20 / max  RECHECK-PAGES max  pages + ;

\ stem and ext joined in p, whose room bytes hold them for the root path the
\ session began with: E-STATE once its database is configured with a longer one.
: SUFFIX ( str str ^u8 n -- str ) {: stem:str ext:str p:^ room:n :}
   stem STR:LEN ext STR:LEN + {: length:n :}
   length PATH-CAP > if
      REASON:OPEN s" the root path " REASON:APPEND stem REASON:APPEND
      s"  leaves no room for its sibling's suffix " REASON:APPEND ext REASON:APPEND
      s" : a store's file paths are at most " REASON:APPEND PATH-CAP FMT:INT$ REASON:APPEND
      s"  bytes, so give a shorter root path" REASON:APPEND E-PATH REASON:STOP
   then
   length room > if E-STATE throw then
   stem STR:DATA p stem STR:LEN BYTE-COPY
   ext STR:DATA p stem STR:LEN + ext STR:LEN BYTE-COPY p length >str ;

\ BEGIN LEAN GENERATED SELECTOR-READ
: SELECTOR-READ ( fd str -- n )
   {: f:fd root:str :}
   f FD-SIZE {: size:n :}
   size ROOT-BYTES <> size SELECTOR-BYTES <> and if root s" it holds neither a root record nor a selector: its size is neither's" PATH-REASON E-CORRUPT REASON:STOP then
   f 0 MANIFEST size READ-EXACT 0= if root s" the file ends before the bytes its size gave" PATH-REASON E-CORRUPT REASON:STOP then size ;
\ END LEAN GENERATED SELECTOR-READ

\ BEGIN LEAN GENERATED SELECTED
: SELECTED ( str -- n ) {: root:str :}
   root OPEN-READ-FD {: f:fd :}
   [: f root SELECTOR-READ ;] [: f FD>N OS-FILE:CLOSE ;] finally {: size:n :}
   MANIFEST LE:U64@ {: magic:n :}
   size ROOT-BYTES = magic ROOT-MAGIC = and if 0 exit then
   size SELECTOR-BYTES <> magic SELECTOR-MAGIC <> or if root s" it holds neither a root record nor a selector: its magic is neither's" PATH-REASON E-CORRUPT REASON:STOP then
   MANIFEST 8 + LE:U64@ {: token:n :}
   token 0 <= token invert MANIFEST 16 + LE:U64@ <> or
   MANIFEST 24 CHECKSUM MANIFEST 24 + LE:U64@ <> or if root s" the selector's token, its complement or its checksum is wrong" PATH-REASON E-CORRUPT REASON:STOP then
   token ;
\ END LEAN GENERATED SELECTED

\ BEGIN LEAN GENERATED SELECTOR RECORD
: SELECTOR$ ( n -- str ) {: token:n :}
   SELECTOR-MAGIC MANIFEST LE:U64!
   token MANIFEST 8 + LE:U64! token invert MANIFEST 16 + LE:U64!
   MANIFEST 24 CHECKSUM MANIFEST 24 + LE:U64!
   MANIFEST SELECTOR-BYTES >str ;
\ END LEAN GENERATED SELECTOR RECORD


\ BEGIN LEAN GENERATED SLOT-PATHS
: SLOT-PATHS ( n str str ^u8 n -- str str ) {: token:n base:str root:str work:^ room:n :}
   token 0= if base root exit then
   token 1 and 0<> if
      root s" .native-1.pages" work room SUFFIX
      root s" .native-1.root" work room + room SUFFIX
   else
      root s" .native-2.pages" work room SUFFIX
      root s" .native-2.root" work room + room SUFFIX
   then ;
\ END LEAN GENERATED SLOT-PATHS

: RETIRE-PATH ( str -- ) dup ['] FS:EXISTS? FILE-CALL if ['] FS:REMOVE-FILE FILE-CALL else drop then ;
: RETIRE ( str str -- ) RETIRE-PATH RETIRE-PATH ;

\ BEGIN LEAN GENERATED LOCK-TAG
: LOCK-TAG ( -- str ) s" zen-native-pair/v1" ;
\ END LEAN GENERATED LOCK-TAG
\ The lock file holds LOCK-TAG from before it has its name (MAKE-LOCK);
\ after the tag, once the collector has checked the store, its check record:
\ the token of the pair it checked and the page count it was checked at, two
\ LE u64 (CHECKED!). An empty one is a store's too, left by an earlier Habu,
\ which made the file empty and tagged it under the lock; it stays empty and
\ takes no record. Only a holder reads or writes its contents; the collector does so
\ through SESSION-LOCK. The record is advisory: a token other than the
\ selected one reads as 0, and a count above the store's size makes it due
\ (WALK-DUE?). An engine that accepts only the tag refuses a lock file
\ holding a record (E-PATH, 34 bytes); truncating it to the tag while no
\ writer holds it lets that engine write the store again.
\ A failed sync of its check record ends the process (DURABLE), never a retry.
\ BEGIN LEAN GENERATED CHECK-TAG
: CHECK-TAG ( fd str -- )
   {: f:fd name:str :}
   LOCK-TAG STR:LEN {: size:n :}
   f FD-SIZE {: held:n :}
   held 0= if exit then
   held size <> held size 16 + <> and if
      REASON:OPEN s" the store's lock file holds " REASON:APPEND held FMT:INT$ REASON:APPEND
      s"  bytes, not the " REASON:APPEND size FMT:INT$ REASON:APPEND
      s"  of its tag " REASON:APPEND LOCK-TAG REASON:APPEND
      s" , alone or followed by its 16-byte check record" REASON:APPEND
      s" , so it is not a store's lock file: move that file away and put back the store's own" REASON:APPEND
      E-PATH REASON:STOP
   then
   f 0 MANIFEST size READ-EXACT 0= if name s" the lock file ends before its tag" PATH-REASON E-CORRUPT REASON:STOP then
   MANIFEST size >str LOCK-TAG STR:= 0= if
      REASON:OPEN s" the store's lock file holds other bytes than its tag " REASON:APPEND
      LOCK-TAG REASON:APPEND
      s" , so it is not a store's lock file: move that file away and put back the store's own" REASON:APPEND
      E-PATH REASON:STOP
   then ;
\ END LEAN GENERATED CHECK-TAG

\ BEGIN LEAN GENERATED GC RECORD
: CHECKED@ ( fd n str -- n ) {: f:fd token:n root:str :}
   f FD-SIZE LOCK-TAG STR:LEN 16 + <> if 0 exit then
   f LOCK-TAG STR:LEN MANIFEST 16 READ-EXACT 0= if
      REASON:OPEN root REASON:APPEND s" .native-lock" REASON:APPEND
      s" the lock file ends before its check record's 16 bytes" CHECK+ E-CORRUPT REASON:STOP
   then
   MANIFEST LE:U64@ token = if MANIFEST 8 + LE:U64@ else 0 then ;
: CHECKED! ( fd n n -- ) {: f:fd token:n pages:n :}
   f FD-SIZE 0= if exit then
   f LOCK-TAG STR:LEN ['] FD:RESIZE FILE-CALL
   f LOCK-TAG STR:LEN 16 + ['] FD:RESIZE FILE-CALL
   [: f FD:SYNC ;] s" check record clear sync failed" DURABLE
   token MANIFEST LE:U64! pages MANIFEST 8 + LE:U64!
   f LOCK-TAG STR:LEN MANIFEST 16 >str PWRITE-EXACT
   [: f FD:SYNC ;] s" check record sync failed" DURABLE ;
\ END LEAN GENERATED GC RECORD

\ BEGIN LEAN GENERATED STABLE-LOCK
: STABLE-LOCK ( str -- fd bool ) {: name:str :}
   name ['] FS:OPEN-RDWR-NOFOLLOW FILE-CALL {: f:fd :}
   false [: drop f FS-LOCK:TRY dup if f name CHECK-TAG then ;] catch
   dup 0<> if f FD>N OS-FILE:CLOSE FILE-THROW then drop
   if f true exit then f FD>N OS-FILE:CLOSE 0 >FD false ;
\ END LEAN GENERATED STABLE-LOCK

\ BEGIN LEAN GENERATED COPY-COST
: COPY-COST ( n n -- n ) {: id:n depth:n :}
   depth 0<> if E-STATE throw then
   id COPY-PLAN swap COPY-TREE-PAGES + ;
\ END LEAN GENERATED COPY-COST

\ BEGIN LEAN GENERATED GC WORTH
: WORTH-COPY? ( n -- bool )
   COMMITTED-END @ swap NATIVE-COMPACTION:WORTHWHILE 0<> ;
\ END LEAN GENERATED GC WORTH

\ Whether a store of pages pages is due a walk against the count it was
\ last checked at (0 for none): below it, or grown to NEXT-GC-CHECK of it. A
\ process goes by it until its first walk, so that a start walks nothing for
\ little written. That walk comes at most a quarter of the count, or
\ RECHECK-PAGES, after the count was checked, however many processes start in
\ between, as only a walk or a copy moves the record.
\ BEGIN LEAN GENERATED GC DUE
: WALK-DUE? ( n n -- bool ) {: pages:n checked:n :}
   pages checked < pages checked NEXT-GC-CHECK >= or ;
\ END LEAN GENERATED GC DUE

\ A task waiting for the database's writer turn (WITH-TURN, spec/DbTurn.tla),
\ linked in its FIFO from its arrival until it is granted or leaves. Made
\ only for an arrival that queues, its WITH-TURN call owns it, so it
\ outlives every step that reads it.
STRUCTURE waiter DERIVE addr
   FIELD next ^waiter   \ the record linked after it
   FIELD task ^n        \ TASK:SELF, which TASK:WAKE takes
   FIELD owner n        \ TURN-OWNER, the turn's holder once granted
   FIELD state n        \ QUEUED, GRANTED or HOLDING; read unlocked
;STRUCTURE

public
\ A task WAKE-ON-COMMIT marks and wakes, linked into its database's wakers
\ under WAKE-LOCK while the scope runs; pending is its mark, set and taken
\ with atomic-cas. notice, wd, heard, lost, gone, dir and root are the scope
\ task's alone: the inotify descriptor AWAIT-COMMIT waits on, -1 until its
\ first call on Linux opens it; its watch's descriptor; whether DRAIN read a
\ rename onto a name of the store's root (ROOT-NAMED?); whether it read the
\ overflow marker; whether its watch ended; the store's directory that call
\ watches, empty for a served database; and its root path's last name.
STRUCTURE waker OPAQUE DERIVE addr
   FIELD task ^n
   FIELD pending n
   FIELD next ^waker
   FIELD notice n
   FIELD wd n
   FIELD heard bool
   FIELD lost bool
   FIELD gone bool
   FIELD dir str
   FIELD root str
;STRUCTURE
\ Configuration borrows the paths, not a descriptor or a shared reader.
\ Each request or worker leases its own session. Only a snapshot or write
\ callback holds an open tree, never the work between callbacks. The gate
\ guards the writer turn's fields (WITH-TURN): its holder, 0 while free,
\ and the FIFO of its waiters; and detached, which DB:DETACH sets as it
\ decides to close while a served snapshot's open counts its handle under
\ the same gate (CLOSE-SERVED, HELD-SERVED).
STRUCTURE database OPAQUE DERIVE addr
   FIELD pages str
   FIELD root str
   FIELD gc-task ^n
   FIELD gc-next n      \ GC-SIGNAL's threshold in pages, 0 for no baseline yet
   FIELD gc-destructive n \ committed retirement awaiting estimate
   FIELD gc-not-before n  \ monotonic deadline for coalescing
   FIELD gc-stop n
   FIELD gc-due n       \ WAKE-GC's request, 1 until GC-WORK takes it
   FIELD gc-asked n     \ REQUEST-GC's too, 1 until GC-BEGIN takes it
   FIELD gc-maintenance [ ^database -- bool ]
   FIELD gc-scheduled bool
   FIELD wakers ^waker
   FIELD map nullable<map>
   \ The map CHECK-SHADOW verified, from KEEP-SHADOW to SETTLE-SHADOW in
   \ GC-ON's finally: none outside a collector's pass.
   FIELD shadow nullable<map>
   BUFFER gate TASK:FACILITY-BYTES
   FIELD turn n
   FIELD first ^waiter
   FIELD last ^waiter
   FIELD served ^remote  \ the session DB:ATTACH opened; NULL-PTR: local
   FIELD detached bool   \ true from DB:DETACH until CONFIGURE or DB:ATTACH
;STRUCTURE
STRUCTURE session OPAQUE DERIVE addr
   FIELD db ^database
   FIELD storage ^u8
   FIELD paths ^u8      \ its MADE-PATHS rooms, one after another
   FIELD room n         \ each one's bytes, PATH-ROOM of the root path it began with
   \ The lock file's descriptor while LOCKED-WRITER holds it: set for its
   \ body, cleared in its finally before the release; read only in a hold.
   FIELD lock fd
;STRUCTURE

private
\ The TASK:FACILITY taken across updates of the turn's fields and
\ DB:DETACH's decision to close (HELD-SERVED, CLOSE-SERVED).
: GATE ( ^database -- ^n ) DATABASE-GATE span> drop CELL-VIEW ;

\ Drops the database's pin on the map it keeps, and keeps none.
: DROP-MAP ( ^database -- ) {: db:^ :}
   [: db DATABASE-MAP @ MATCH nullable
         none OF ENDOF
         some OF DROP-PIN ENDOF
      ;MATCH NULLABLE:NONE db DATABASE-MAP ! ;] GATED ;

public
\ Before any session of db opens: drops the database's map (DROP-MAP). A
\ session already open on a local store is E-STATE once it names a file beside
\ a new root path longer than the one it began with.
\ Also frees the writer turn: no holder, no waiter, so it never runs while a
\ WITH-TURN on the database does. The database is local, and no longer
\ detached (DB:DETACH): DB:ATTACH configures a served one.
: CONFIGURE ( str str ^database -- ) {: pages:str root:str db:^ :}
   root db DATABASE-ROOT ! pages db DATABASE-PAGES !
   NULL-PTR db DATABASE-GC-TASK ! 0 db DATABASE-GC-NEXT ! 0 db DATABASE-GC-STOP !
   NULL-PTR db DATABASE-WAKERS !
   0 db DATABASE-GC-DUE ! 0 db DATABASE-GC-ASKED !
   0 db DATABASE-GC-DESTRUCTIVE ! 0 db DATABASE-GC-NOT-BEFORE !
   db GATE TASK:FACILITY-INIT  0 db DATABASE-TURN !
   NULL-PTR db DATABASE-FIRST !  NULL-PTR db DATABASE-LAST !
   NULL-PTR db DATABASE-SERVED !  false db DATABASE-DETACHED !
   db DROP-MAP ;

private
\ E-STATE for a database DB:DETACH closed, until it is configured or
\ attached again.
: STORED ( ^database -- ) DATABASE-DETACHED @ if E-STATE throw then ;
\ E-STATE unless the database is a configured local one: a served one's
\ collector is DB:SERVE's.
: LOCAL-STORE ( ^database -- )
   dup STORED DATABASE-SERVED @ NULL-PTR <> if E-STATE throw then ;
\ The paths a session makes, a selected pair's two and the lock's, each the root
\ path and at most MOST-SUFFIX bytes: PATH-ROOM of a root path holds one.
\ BEGIN LEAN GENERATED PATH-ROOM
3 constant MADE-PATHS
s" .native-1.pages" STR:LEN constant MOST-SUFFIX
: PATH-ROOM ( str -- n ) STR:LEN MOST-SUFFIX + PATH-CAP min ;
\ END LEAN GENERATED PATH-ROOM
\ A session's block: its record, its handle, then its path rooms.
CAST: >SESSION ( ^u8 -- ^session )

public
\ BEGIN LEAN GENERATED WITH-SESSION
: WITH-SESSION ( R ^database [ R ^session -- S ] -- S ) {: db:^ body :}
   db DATABASE-ROOT @ PATH-ROOM {: room:n :}
   HEAP:ALLOCATOR SESSION-BYTES HANDLE-BYTES + room MADE-PATHS * + ALLOC:BYTES drop {: block:^ :}
   block >SESSION {: st:^ :}
   db st SESSION-DB ! block SESSION-BYTES + st SESSION-STORAGE !
   st SESSION-STORAGE @ HANDLE-BYTES + st SESSION-PATHS ! room st SESSION-ROOM !
   [: st body execute ;]
   [: HEAP:ALLOCATOR block ALLOC:FREE ;] finally ;
\ END LEAN GENERATED WITH-SESSION

\ ---- the writer turn: spec/DbTurn.tla ----
\ One task at a time holds a database's turn; the others wait parked and
\ are granted it in the order they arrived. Each step under the gate is one
\ step of the spec. The turn names its holder by TURN-OWNER, never 0, so a
\ free turn names no task, the main thread included.
private
0 constant QUEUED     \ linked in the FIFO
1 constant GRANTED    \ popped by a grant: the turn is its owner's
2 constant HOLDING    \ its wait loop saw the grant and holds the turn

\ The caller as TASK:FACILITY names its owner: its TASK:SELF, or on the
\ main thread, whose TASK:SELF is null, its context.
: TURN-OWNER ( -- n )
   TASK:SELF-N dup 0= if drop TASK:SELF-CONTEXT then ;

\ Links the record at the FIFO's tail.
: ENQUEUE ( ^waiter ^database -- ) {: w:^ db:^ :}
   db DATABASE-LAST @ {: tail:^ :}
   tail NULL-PTR = if w db DATABASE-FIRST ! else w tail WAITER-NEXT ! then
   w db DATABASE-LAST ! ;

\ The record linked before w, NULL-PTR for the FIFO's head.
: LINKED-BEFORE ( ^waiter ^database -- ^waiter ) {: w:^ db:^ :}
   NULL-PTR db DATABASE-FIRST @
   begin dup w <> while nip dup WAITER-NEXT @ repeat drop ;

\ Unlinks the record: the spec's Drop.
: UNQUEUE ( ^waiter ^database -- ) {: w:^ db:^ :}
   w db LINKED-BEFORE {: prev:^ :}
   w WAITER-NEXT @ {: after:^ :}
   prev NULL-PTR = if
      after db DATABASE-FIRST !
   else
      after prev WAITER-NEXT !
   then
   db DATABASE-LAST @ w = if prev db DATABASE-LAST ! then ;

\ The spec's Grant, under the gate: the FIFO's head holds the turn, its
\ record granted, and is woken; an empty FIFO frees the turn.
: GRANT ( ^database -- ) {: db:^ :}
   db DATABASE-FIRST @ {: head:^ :}
   head NULL-PTR = if 0 db DATABASE-TURN ! exit then
   head db UNQUEUE
   head WAITER-OWNER @ db DATABASE-TURN !
   GRANTED head WAITER-STATE atomic!
   head WAITER-TASK @ TASK:WAKE ;

\ Under the gate.
: WAITER-NEW ( n ^database -- ^waiter ) {: me:n db:^ :}
   HEAP:ALLOCATOR [type] waiter ALLOC:NEW {: w:^ :}
   TASK:SELF w WAITER-TASK !  me w WAITER-OWNER !
   QUEUED w WAITER-STATE !  w db ENQUEUE  w ;

\ The spec's Arrive, under the gate: the holder's own arrival is E-BUSY
\ and changes nothing; on a free turn the arriver holds it, answering
\ NULL-PTR; else a record made for it joins the FIFO's tail, answered.
: ARRIVE ( ^database -- ^waiter ) {: db:^ :}
   TURN-OWNER {: me:n :}
   db GATE [: db DATABASE-TURN @ me = if E-BUSY throw then
      db DATABASE-TURN @ 0= if me db DATABASE-TURN !  NULL-PTR exit then
      me db WAITER-NEW ;] GATE-HELD ;

\ The wait loop's finally, the spec's Leave, under the gate after a halt: a
\ grant that raced the halt is passed on as give back does; a record not
\ granted is unlinked. A loop that left holding the turn needs nothing.
: ABANDON ( ^waiter ^database -- ) {: w:^ db:^ :}
   w WAITER-STATE atomic@ HOLDING = if exit then
   db GATE [: w WAITER-STATE atomic@ GRANTED = if db GRANT else w db UNQUEUE then ;]
   GATE-HELD ;

\ The wait loop, the spec's Woke, Check and Park: the halt is served at its
\ head, before every TASK:WAIT, and a halt sent after that test sets the
\ hint that WAIT takes, posting it only to a live park (task.f's PARK-HINT);
\ a wake with nothing granted waits again.
: AWAIT ( ^waiter ^database -- ) {: w:^ db:^ :}
   [: begin
         0 TASK:HALT-UNWIND
         w WAITER-STATE atomic@ GRANTED <>
      while TASK:WAIT repeat
      HOLDING w WAITER-STATE atomic! ;]
   [: w db ABANDON ;] finally ;

\ The spec's GiveBack, after the body or a halt's unwind.
: GIVE-BACK ( ^database -- ) {: db:^ :}
   db GATE [: db GRANT ;] GATE-HELD ;

: HOLD-CALL ( R ^database [ R -- S ] -- S ) {: db:^ body :}
   body [: db GIVE-BACK ;] finally ;

\ Frees the record after the wait and the body: ABANDON or the give back
\ takes the gate, so the grant that read the record has released it.
: QUEUED-CALL ( R ^waiter ^database [ R -- S ] -- S )
   {: w:^ db:^ body :}
   [: w db AWAIT  db body HOLD-CALL ;]
   [: HEAP:ALLOCATOR w ALLOC:DELETE ;] finally ;

\ Runs the body holding the database's writer turn, which one task at a
\ time holds: a task that finds it held waits parked and is granted it in
\ the order it arrived (spec/DbTurn.tla). Not reentrant: the holder's own
\ WITH-TURN is E-BUSY and leaves the turn held. A TASK:HALT of a waiting
\ task ends its wait. The turn is given back after the body, thrown or
\ halted too. Never called in a callback or DEFER-ENTER, where the wait
\ would not serve a halt.
: WITH-TURN ( R ^database [ R -- S ] -- S ) {: db:^ body :}
   db ARRIVE {: w:^ :}
   w NULL-PTR = if db body HOLD-CALL else w db body QUEUED-CALL then ;

\ Runs the body holding the turn, never waiting for it: the spec's Arrive
\ on a free turn, then the body and the give back as WITH-TURN's; E-STATE,
\ changing nothing, while a task holds the turn, whose waiters queue only
\ while it is held.
: WITH-FREE-TURN ( R ^database [ R -- S ] -- S ) {: db:^ body :}
   db GATE [: db DATABASE-TURN @ 0<> if E-STATE throw then
      TURN-OWNER db DATABASE-TURN ! ;] GATE-HELD
   db body HOLD-CALL ;

: DB-ROOT ( ^session -- str ) SESSION-DB @ DATABASE-ROOT @ ;
\ The session's path room k and its bytes.
\ BEGIN LEAN GENERATED PATH-AT
: PATH-AT ( n ^session -- ^u8 n ) {: k:n st:^ :}
   st SESSION-ROOM @ {: room:n :} st SESSION-PATHS @ k room * + room ;
\ END LEAN GENERATED PATH-AT
: DB-SLOT ( n ^session -- str str ) {: token:n st:^ :}
   token st SESSION-DB @ DATABASE-PAGES @ st DB-ROOT 0 st PATH-AT SLOT-PATHS ;

\ BEGIN LEAN GENERATED CHECK-RESERVED
: CHECK-RESERVED ( ^session -- )
   {: st:^ :}
   st SESSION-DB @ DATABASE-PAGES @ {: original:str :}
   3 1 do
      i st DB-SLOT {: pages:str root:str :}
      original pages STR:= original root STR:= or if
         s" the pages file " original
         s"  has a name the store keeps for its shadow pairs: give the pages file another name" PATH-STOP
      then
   loop ;
\ END LEAN GENERATED CHECK-RESERVED

\ Gives name a lock file whose tag is on the disk already: a sibling written
\ and synced, then renamed to the name only while it is free, so processes
\ that make one store at once hold their locks on one file. Where this fails
\ and the name stands, another process made that file; its holder may have
\ taken this sibling for a killed one's (RETIRE-SIBLINGS).
\ BEGIN LEAN GENERATED MAKE-LOCK
: MAKE-LOCK ( str -- )
   {: name:str :}
   [: name LOCK-TAG FS:ATOMIC-CREATE-PRIVATE-SYNCED drop ;] catch {: code:n :}
   code 0= if exit then
   code E-FS-SYNC = if code s" lock file creation failed" FAULT then
   FS:ERRNO {: cause:n :}
   name ['] FS:EXISTS? FILE-CALL if exit then
   cause FS:CAUSE! code FILE-THROW ;
\ END LEAN GENERATED MAKE-LOCK

\ The lock file made where none is (MAKE-LOCK); the directory is synced
\ whoever made it, before any pair can be made under the lock.
\ BEGIN LEAN GENERATED ENSURE-LOCK
: ENSURE-LOCK ( ^session str -- )
   {: st:^ name:str :}
   name ['] FS:EXISTS? FILE-CALL if exit then
   \ Never adopt another application's files as a disposable shadow.
   3 1 do
      i st DB-SLOT {: pages:str root:str :}
      root ['] FS:EXISTS? FILE-CALL {: rooted:bool :}
      pages ['] FS:EXISTS? FILE-CALL rooted or if
         name ['] FS:EXISTS? FILE-CALL if unloop exit then
         s" the store's shadow pair file " rooted if root else pages then
         s"  exists but its lock file " name
         s"  does not: a store makes that file before its first shadow pair, so this store was copied without it, or the pair is another program's; copy the lock file from the store this one was copied from" PATHS-STOP
      then
   loop
   name MAKE-LOCK
   [: name PARENT FS:SYNC-DIR ;] s" lock file creation failed" DURABLE ;
\ END LEAN GENERATED ENSURE-LOCK

\ Under MAP-GATE: m takes token, and db keeps it in place of a map it keeps
\ of another tree or an older token, or of none.
: KEEP ( ^map n ^database -- ) {: m:^map token:n db:^database :}
   token m MAP-TOKEN !
   db DATABASE-MAP @ MATCH nullable
      none OF 1 m MAP-PINS +! m NULLABLE:SOME db DATABASE-MAP ! ENDOF
      some OF {: d:^map :}
         d m <> d MAP-TREE @ m MAP-TREE @ <> d MAP-TOKEN @ token < or and if
            1 m MAP-PINS +! d DROP-PIN m NULLABLE:SOME db DATABASE-MAP !
         then
      ENDOF
   ;MATCH ;
\ The handle's map, which ADMIT-ROOT's root-page read attached, kept for
\ db at token (KEEP, spec Map); a MAP-GATE failure drops the handle's pair.
: PIN ( n ^session -- ) {: token:n st:^ :}
   st SESSION-DB @ {: db:^database :}
   [: [: MAP @ token db KEEP ;] GATED ;] catch
   dup 0<> if DROP-DATA throw then drop ;
\ The handle's map pinned as db's shadow, which holds none: GC-ON's finally
\ settled the last pass's.
: KEEP-SHADOW ( ^database -- ) {: db:^database :}
   MAP @ {: m:^map :}
   [: 1 m MAP-PINS +! m NULLABLE:SOME db DATABASE-SHADOW ! ;] GATED ;
\ The selected token, and whether the selected pair's pages file is m's.
: SHADOW-SELECTED? ( ^map ^session -- n bool ) {: m:^map st:^ :}
   st DB-ROOT SELECTED {: token:n :}
   token  token st DB-SLOT drop FS:TRY-STAT 0= if false exit then
   FS:STAT-DEV@ m MAP-DEV @ = FS:STAT-INO@ m MAP-INO @ = and ;
\ Ends db's shadow: kept as db's map when it is the selected pair's, else
\ freed with its last pin.
: SETTLE-SHADOW ( ^session -- ) {: st:^ :}
   st SESSION-DB @ {: db:^database :}
   [: db DATABASE-SHADOW @ NULLABLE:NONE db DATABASE-SHADOW ! ;] GATED
   MATCH nullable
      none OF ENDOF
      some OF {: m:^map :}
         0 false [: 2drop m st SHADOW-SELECTED? ;] catch
         0<> if 2drop 0 false then {: token:n same:bool :}
         [: same if m token db KEEP then m DROP-PIN ;] GATED
      ENDOF
   ;MATCH ;

\ BEGIN LEAN GENERATED OPEN-SELECTED-MODE
: OPEN-SELECTED-MODE ( ^session -- n )
   {: st:^ :}
   32 0 do
      st DB-ROOT SELECTED {: token:n :}
      [: token st DB-SLOT OPEN-READ-MODE ;] catch {: code:n :}
      0 [: drop st DB-ROOT SELECTED ;] catch {: sample-code:n :}
      sample-code 0<> if
         drop code 0= if CLOSE then sample-code throw
      then
      token = if
         code 0<> if code throw then token st PIN token unloop exit
      then
      code 0= if CLOSE then
   loop E-BUSY throw ;
\ END LEAN GENERATED OPEN-SELECTED-MODE

\ The session's lock file, in its path room 2.
: LOCK-PATH ( ^session -- str ) {: st:^ :}
   st DB-ROOT s" .native-lock" 2 st PATH-AT SUFFIX ;

\ Generated from lean-habu/StableWriter.lean. Its own descriptor, which
\ WAIT-LOCK holds the lock on, goes directly to LOCKED-WRITER's finally;
\ even logging must run inside that scope.
\ BEGIN LEAN GENERATED AWAIT-LOCK
: AWAIT-LOCK ( str -- fd ) {: name:str :}
   name ['] FS:OPEN-RDWR-NOFOLLOW FILE-CALL {: f:fd :}
   f name WAIT-LOCK
   [: f name CHECK-TAG ;] catch
   dup 0<> if f FD>N OS-FILE:CLOSE FILE-THROW then drop f ;
\ END LEAN GENERATED AWAIT-LOCK

\ BEGIN LEAN GENERATED REPORT-LOCK-WAIT
: REPORT-LOCK-WAIT ( n -- ) {: start:n :}
   LOG:DEBUG s" native-store" LOG:LINE
   s" writer lock taken after a wait of " LOG:TEXT+
   mono-ns start - 1000 / LOG:INT+ s"  us" LOG:TEXT+ LOG:;LINE ;
\ END LEAN GENERATED REPORT-LOCK-WAIT

\ The paths are checked set, E-PATH as CREATE-STORE's PATHS answers empty
\ ones, before any file is made: an empty root names the lock file in the
\ working directory.
\ BEGIN LEAN GENERATED LOCKED-WRITER
: LOCKED-WRITER ( R ^session [ R -- S ] -- S )
   {: st:^ body :}
   st SESSION-DB @ DATABASE-PAGES @ STR:LEN 0= st DB-ROOT STR:LEN 0= or if
      s" the database's pages and root paths are both set: configure it with a path for each" E-PATH REASON:THROW
   then
   st CHECK-RESERVED
   st LOCK-PATH {: name:str :}
   st SESSION-DB @ DATABASE-PAGES @ name STR:= if
      s" the pages file " name
      s"  has the name of the store's lock file: give the pages file another name" PATH-STOP
   then
   st name ENSURE-LOCK
   mono-ns {: start:n :}
   name STABLE-LOCK 0= if drop name AWAIT-LOCK true else false then
   {: lock:fd waited:bool :}
   [: waited if start REPORT-LOCK-WAIT then lock st SESSION-LOCK ! body execute ;]
   [: -1 >FD st SESSION-LOCK ! lock FD>N OS-FILE:CLOSE ;] finally ;
\ END LEAN GENERATED LOCKED-WRITER

\ ---- the served writer and snapshot ----
\ The served WITH-STABLE-WRITER's TURN answered into p: GRANTED's token
\ and root record kept. A halt in its wait abandons it with nothing sent
\ here: SERVED-WRITER's finally sends END, which cancels the TURN.
: GRANTED-INTO ( ^pending ^remote -- ) {: p:^pending r:^remote :}
   p r [: r OUT-BUF HEAD-BYTES + LE:U64!  TURN-KIND 8 r OUT-BUF HEAD!
      HEAD-BYTES 8 + ;] [: drop ;] EXCHANGE
   p ANSWER-BUF r GRANTED-BUF 16 ROOT-BYTES + BYTE-COPY ;
\ The served writer's machine, its state the step SERVED-WRITER is at,
\ under the local WITH-TURN, which is the spec's lturn (spec/DbTurn.tla
\ its FIFO):
\   idle --TURN sent--> asking (Ask)
\   asking --GRANTED, its token and record kept--> holding (Recv)
\   asking --a halt, served in the wait: END sent--> idle (Halt)
\   asking --the session lost: E-SESSION, END dropped--> idle (Eof)
\   holding --the body's end, throw or halt: END sent, which a lost
\     session drops--> idle (Release)
\ The body opens the writer's handle (OPEN-WRITE), and may commit: PAGES,
\ then COMMIT and its wait (Commit). A halt served before a PAGES frame or
\ before COMMIT is sent ends the body (Release: END after the PAGES sent,
\ which aborts the transaction); one served in COMMIT's wait loses the
\ session, END dropped. DB:DETACH closes the
\ session only holding the local turn (WITH-FREE-TURN), so it never closes
\ while a writer is between taking that turn and its TURN, and a writer
\ granted the turn after it finds the database detached (STORED).
: SERVED-WRITER ( R ^session [ R -- S ] -- S ) {: st:^session body :}
   st SESSION-DB @ DATABASE-SERVED @ {: r:^remote :}
   [: GRANTED-KIND 16 ROOT-BYTES + [: r GRANTED-INTO ;] WITH-PENDING
      body execute ;]
   [: r SEND-END ;] finally ;
\ The local turn, then the stable lock file; a served database's server
\ turn in place of the lock (SERVED-WRITER), so two tasks of one client
\ never ask for the turn on its one session. Whether db is served is read
\ holding the local turn, which DB:DETACH holds while it closes.
\ BEGIN LEAN GENERATED WITH-STABLE-WRITER
: WITH-STABLE-WRITER ( R ^session [ R -- S ] -- S )
   {: st:^ body :}
   st SESSION-DB @ {: db:^database :}
   db [: db DATABASE-SERVED @ NULL-PTR <> if
         st body SERVED-WRITER
      else
         db STORED  st body LOCKED-WRITER
      then ;] WITH-TURN ;
\ END LEAN GENERATED WITH-STABLE-WRITER

\ Sets the request GC-WORK takes and wakes db's collector, if one runs here.
: WAKE-GC ( ^database -- )
   {: db:^ :}
   db DATABASE-GC-TASK @ {: task:^ :}
   task NULL-PTR = if exit then
   1 db DATABASE-GC-DUE atomic!  task TASK:WAKE ;

public
\ Asks db's collector for a collection at its next pass, whatever the store has
\ grown: for the end of work that leaves much of it dead. That pass copies only
\ a store that WORTH-COPY? takes; a process that ends
\ first forgets it. Any task may ask, the maintenance callback too. Nothing where
\ no collector runs here, as for a served database, whose collector is DB:SERVE's.
: REQUEST-GC ( ^database -- )
   {: db:^ :}
   db DATABASE-GC-TASK @ NULL-PTR = if exit then
   1 db DATABASE-GC-ASKED atomic!  db WAKE-GC ;
private

\ Existing advisory record, never sync per writer. Once cut, later writers
\ find only its tag; a separate idle collector can observe the invalidation.
: CUT-CHECK ( fd -- ) {: f:fd :}
   f FD-SIZE LOCK-TAG STR:LEN > if f LOCK-TAG STR:LEN ['] FD:RESIZE FILE-CALL then ;

: GC-DIRTY ( ^database -- ) {: db:^ :}
   db DATABASE-GC-TASK @ {: task:^ :}
   task NULL-PTR <> if
      0 1 db DATABASE-GC-DESTRUCTIVE atomic-cas 0= if task TASK:WAKE then
   then ;

\ At the end of each write: asks for a walk once the store has grown to GC-NEXT.
\ A GC-NEXT past NEXT-GC-CHECK of the store's size was set for a larger store,
\ which another process's collection has replaced: the threshold comes down to
\ that, and the collector is woken to go by the count that one recorded
\ (WALK-DUE?), not to walk a store just copied.
: GC-SIGNAL ( ^session -- )
   {: st:^ :}
   st SESSION-DB @ {: db:^ :}
   RETIRED-BODY @ 2 and 0<> if
      db GC-DIRTY
      db DATABASE-SERVED @ NULL-PTR = if
         [: st SESSION-LOCK @ CUT-CHECK ;] catch drop
      then
   then
   db DATABASE-GC-TASK @ NULL-PTR = if exit then
   COMMITTED-END @ NEXT-GC-CHECK {: most:n :}
   db DATABASE-GC-NEXT atomic@ most > if
      most db DATABASE-GC-NEXT atomic!  db WAKE-GC exit
   then
   0 most db DATABASE-GC-NEXT atomic-cas {: next:n :}
   next 0= if exit then
   next begin dup 0<> over COMMITTED-END @ <= and while
      dup most db DATABASE-GC-NEXT atomic-cas over = if drop db REQUEST-GC exit then
      drop db DATABASE-GC-NEXT atomic@
   repeat drop ;

TASK:FACILITY WAKE-LOCK
: WAKE-ENTER ( -- ) WAKE-LOCK TASK:GET ;
: WAKE-LEAVE ( -- ) WAKE-LOCK TASK:RELEASE ;

: MARK ( ^waker -- ) {: w:^ :}
   w WAKER-TASK @ TASK:SELF = if exit then
   0 1 w WAKER-PENDING atomic-cas 0= if w WAKER-TASK @ TASK:WAKE then ;

\ Each of db's wakers but the committing task marked, and woken when its mark
\ was clear. A task's own commit admits nothing it has not seen.
: COMMIT-WAKE ( ^database -- ) {: db:^ :}
   WAKE-ENTER
   [: db DATABASE-WAKERS @ begin dup NULL-PTR <> while
         dup MARK WAKER-NEXT @
      repeat drop ;]
   [: WAKE-LEAVE ;] finally ;

: LINK-WAKER ( ^database ^waker -- ) {: db:^ w:^ :}
   WAKE-ENTER
   [: db DATABASE-WAKERS @ w WAKER-NEXT ! w db DATABASE-WAKERS ! ;]
   [: WAKE-LEAVE ;] finally ;

: UNLINK-WAKER ( ^database ^waker -- ) {: db:^ w:^ :}
   WAKE-ENTER
   [: db DATABASE-WAKERS @ w = if w WAKER-NEXT @ db DATABASE-WAKERS !
      else
         db DATABASE-WAKERS @ begin dup WAKER-NEXT @ w <> while WAKER-NEXT @ repeat
         w WAKER-NEXT @ swap WAKER-NEXT !
      then ;]
   [: WAKE-LEAVE ;] finally ;

private
\ Under the gate: the cache of token, an unnamed file in the cache
\ directory made for it where there is none.
HB-TARGET-LINUX? [if]
: CACHE-FILE ( n ^remote -- fd ) {: token:n r:^remote :}
   r REMOTE-DIR @ 1- >FD ['] FS:TEMP-AT FILE-CALL ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No O_TMPFILE: a dot file named for the tree's id (MANIFEST holds the
\ handle's record) and the token, made and unlinked at once, as SPILL-AT
\ makes the spill.
: CACHE-FILE ( n ^remote -- fd ) {: token:n r:^remote :}
   r REMOTE-NAME span> drop {: at:^u8 :}
   s" .native-cache-" {: stem:str :}
   stem STR:DATA at stem STR:LEN BYTE-COPY
   32 0 do
      i 16 < if MANIFEST 16 + LE:U64@ 60 i 4 * - else token 124 i 4 * - then
      rshift 15 and s" 0123456789abcdef" STR:DATA + c@ at stem STR:LEN + i + c!
   loop
   0 at stem STR:LEN + 32 + c!
   r REMOTE-DIR @ 1- {: dir:n :}
   dir at 0 OS-FILE:UNLINK-AT drop
   dir at OS-FILE:CREATE-NEW-FLAGS 1 invert and 2 or 384 OS-FILE:OPEN-AT {: f:n :}
   f 0 < if OS-FILE:ERRNO s" a served store's cache file could not be made" STORE-FAULT then
   dir at 0 OS-FILE:UNLINK-AT 0<> if
      OS-FILE:ERRNO f OS-FILE:CLOSE s" a served store's cache file could not be unnamed" STORE-FAULT
   then
   f >FD ;
[then]
: NEW-CACHE ( n ^remote -- ^cache ) {: token:n r:^remote :}
   token r CACHE-FILE {: f:fd :}
   HEAP:ALLOCATOR [type] cache ALLOC:NEW {: c:^cache :}
   r PTR>N c CACHE-OWNER !  token c CACHE-TOKEN !  f FD>N c CACHE-FD !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW c CACHE-BITS !
   c CACHE-GATE span> drop CELL-VIEW TASK:FACILITY-INIT
   r REMOTE-CACHES @ c CACHE-NEXT !  c r REMOTE-CACHES !  c ;
\ Under the gate: latest raised to token, the newest token PINNED or
\ GRANTED gave; the cache it leaves closes once no handle holds it.
: LATEST! ( n ^remote -- ) {: token:n r:^remote :}
   token r REMOTE-LATEST @ <= if exit then
   r REMOTE-LATEST @ r FIND-CACHE {: old:^cache :}
   token r REMOTE-LATEST !
   old NULL-PTR <> if old r RETIRE-CACHE then ;
\ A handle's hold on the cache of token, made where there is none.
: TAKE-CACHE ( n ^remote -- ^cache ) {: token:n r:^remote :}
   r [: token r FIND-CACHE dup NULL-PTR = if drop token r NEW-CACHE then
      1 over CACHE-REFS +!  token r LATEST! ;] GUARDED ;
\ One more handle of the session counted, from before its open's first
\ request, while the session is live; E-SESSION when it is not.
: HANDLE+ ( ^remote -- ) {: r:^remote :}
   r [: r REMOTE-STATE atomic@ C-LIVE = dup if 1 r REMOTE-HANDLES +! then ;]
   GUARDED 0= if r ENDED then ;
: HANDLE- ( ^remote -- ) {: r:^remote :} r [: -1 r REMOTE-HANDLES +! ;] GUARDED ;
\ The handle's ROOT-NAME <cache dir>/root, a name nothing makes, so the
\ unchanged OPEN-SPILL spills into the cache directory.
: SERVED-ROOT-NAME ( ^remote -- ) {: r:^remote :}
   r ROOT-AT$ ROOT-NAME r REMOTE-ROOT-LEN @ BYTE-COPY
   r REMOTE-ROOT-LEN @ ROOT-LENGTH ! ;
\ Runs body; when body unwinds, by a throw or by a halt whose unwind began
\ in it, runs undo once, and the throw or halt goes on as it came. A halt
\ passes every catch: the catch undoes a throw, the finally a halt. A run
\ that started body already unwinding a halt (a cleanup's) begins no other
\ halt there. undo serves no halt, so none begins in it to run it twice.
: ON-UNWIND ( R [ R -- S ] [ -- ] -- S ) {: body undo :}
   TASK:HALT-UNWINDING? {: before:bool :}
   [: body catch dup 0<> if undo execute throw then drop ;]
   [: before 0= TASK:HALT-UNWINDING? and if undo execute then ;] finally ;
\ In the active handle, counted (HANDLE+), its root record in MANIFEST: the
\ handle opened on token's cache, pin id kept, a snapshot's reader; DATA a
\ duplicate of the cache's descriptor; then ADMIT-ROOT, whose root-page read
\ fetches the page where the cache lacks it. Any unwind, a throw or a halt
\ (ON-UNWIND), gives back what was taken, once: the pin and the count
\ before the cache is held; then UNPIN, or DROP-DATA once open.
: ADMIT-SERVED ( n n bool ^remote -- ) {: token:n id:n reader:bool r:^remote :}
   [: token r TAKE-CACHE ;]
   [: id 0<> if UNPIN-KIND id r SEND-ID then r HANDLE- ;] ON-UNWIND
   CACHE !  id PIN-ID !
   [: CACHE @ CACHE-FD @ >FD ['] FD:DUPLICATE FILE-CALL ADOPT
      reader if 1 READER? ! then
      r SERVED-ROOT-NAME ADMIT-ROOT ;]
   [: LIVE? @ 0<> if DROP-DATA else UNPIN then ;] ON-UNWIND ;
\ OPEN-SNAPSHOT's PIN answered into p (spec RPin, then Recv or Eof): its
\ root record copied into MANIFEST; answers the pin's id and token. A halt
\ in its wait sends UNPIN for it, which the server takes after the PIN on
\ the ordered stream, so no pin outlives the abandoned request.
: PINNED-INTO ( ^pending ^remote -- n n ) {: p:^pending r:^remote :}
   p r [: r OUT-BUF HEAD-BYTES + LE:U64!  PIN-KIND 8 r OUT-BUF HEAD!
      HEAD-BYTES 8 + ;] [: UNPIN-KIND swap r SEND-ID ;] EXCHANGE
   p ANSWER-BUF 16 + MANIFEST ROOT-BYTES BYTE-COPY
   p PENDING-ID @ p ANSWER-BUF 8 + LE:U64@ ;
\ Under db's gate, which DETACH holds while it decides to close: db's
\ served record, the open's handle counted on it (HANDLE+); E-STATE, with
\ nothing counted, once DETACH has decided to close it or closed it.
\ Either DETACH sees the handle counted and is E-STATE, or the open sees
\ db detached and is E-STATE, never reading a record DETACH freed.
: HELD-SERVED ( ^database -- ^remote ) {: db:^database :}
   db GATE [: db DATABASE-DETACHED @ if NULL-PTR else
         db DATABASE-SERVED @ dup NULL-PTR <> if dup HANDLE+ then
      then ;] GATE-HELD
   dup NULL-PTR = if E-STATE throw then ;
\ The served OPEN-SNAPSHOT: counted (HELD-SERVED), the server's PIN asked,
\ its token's cache held, admitted, then the cache file's map kept (PIN).
\ Any unwind of the PIN, a throw or a halt (ON-UNWIND), uncounts the
\ handle once; ADMIT-SERVED then gives back what it holds.
: SERVED-SNAPSHOT ( ^session -- ) {: st:^session :}
   LIVE? @ 0<> if E-STATE throw then
   st SESSION-DB @ HELD-SERVED {: r:^remote :}
   [: PINNED-KIND 16 ROOT-BYTES + [: r PINNED-INTO ;] WITH-PENDING ;]
   [: r HANDLE- ;] ON-UNWIND
   {: id:n token:n :}
   token id true r ADMIT-SERVED
   token st PIN ;
\ The served OPEN-WRITE, holding: the handle admitted at GRANTED's token
\ and record, with no pin of its own.
: SERVED-WRITE ( ^remote -- ) {: r:^remote :}
   LIVE? @ 0<> if E-STATE throw then
   r HANDLE+
   r GRANTED-BUF 16 + MANIFEST ROOT-BYTES BYTE-COPY
   r GRANTED-BUF 8 + LE:U64@ 0 false r ADMIT-SERVED ;
\ The selected pair opened and kept (PIN), or a served database's through its
\ session; DATABASE-SERVED is read unguarded only to choose: each path rechecks.
\ A local snapshot's paths are checked set before it opens, E-PATH for an
\ empty one, as WRITE's are (LOCKED-WRITER).
: OPEN-SNAPSHOT ( ^session -- ) {: st:^ :}
   st SESSION-DB @ DATABASE-SERVED @ NULL-PTR <> if st SERVED-SNAPSHOT exit then
   st SESSION-DB @ STORED
   st SESSION-DB @ DATABASE-PAGES @ STR:LEN 0= st DB-ROOT STR:LEN 0= or if
      s" the database's pages and root paths are both set: configure it with a path for each" E-PATH REASON:THROW
   then
   st OPEN-SELECTED-MODE drop ;
: OPEN-WRITE ( ^session -- ) {: st:^ :}
   st SESSION-DB @ DATABASE-SERVED @ {: r:^remote :}
   r NULL-PTR <> if r SERVED-WRITE exit then
   st DB-ROOT SELECTED {: token:n :}
   token st DB-SLOT OPEN token st PIN ;
\ BEGIN LEAN GENERATED SNAPSHOT-MODE
: SNAPSHOT-MODE ( R ^session [ R -- S ] -- S ) {: st:^ body :}
   st SESSION-STORAGE @
   [: [: st OPEN-SNAPSHOT body execute ;] [: LIVE? @ 0<> if CLOSE then ;] finally ;]
   WITH-HANDLE ;
\ END LEAN GENERATED SNAPSHOT-MODE
public
\ BEGIN LEAN GENERATED SNAPSHOT
: SNAPSHOT ( R ^session [ R -- S ] -- S ) {: st:^ body :}
   st body SNAPSHOT-MODE ;
\ END LEAN GENERATED SNAPSHOT
\ COMMIT-WAKE runs whatever the body answers: a body that commits and then
\ throws still wakes, and one that throws before committing costs one turn.
\ BEGIN LEAN GENERATED WRITE
: WRITE ( R ^session [ R -- S ] -- S ) {: st:^ body :}
   [: st SESSION-STORAGE @ [:
         st [:
            st OPEN-WRITE
            [: [: body execute ;] [: st GC-SIGNAL ;] finally ;] ['] CLOSE finally
         ;] WITH-STABLE-WRITER
      ;] WITH-HANDLE ;]
   [: st SESSION-DB @ COMMIT-WAKE ;] finally ;
\ END LEAN GENERATED WRITE
\ BEGIN LEAN GENERATED UPDATE
: UPDATE ( R ^session [ R -- S ] -- S ) {: body :}
   [: body WITH-TRANSACTION ;] WRITE ;
\ END LEAN GENERATED UPDATE
private
HB-TARGET-LINUX? [if]
EXPORT INOTIFY:EACH-NAMED
: WATCH-STORE ( fd str -- n ) {: inst:fd path:str :}
   path ['] FS-LOCK:OPEN-DIR FILE-CALL {: dir:fd :}
   INOTIFY:IN-MOVED-TO INOTIFY:IN-MOVE-SELF or INOTIFY:IN-ONLYDIR or {: mask:n :}
   [: inst dir mask INOTIFY:WATCH MATCH option
         none OF FS:ERRNO s" the store's directory could not be watched for commits" STORE-FAULT ENDOF
         some OF ENDOF
      ;MATCH ;]
   [: dir FD>N OS-FILE:CLOSE ;] finally ;
\ The notice of a local store's commits, given its directory path, and its
\ watch's descriptor: an inotify instance with one watch, IN-MOVED-TO and
\ IN-MOVE-SELF on that directory, where every process's commit renames its
\ root file into place (PUBLISH-ROOT).
\ Each failure is E-STORE-FILE stating its errno (EMFILE: the user's inotify
\ instances or the process's descriptors are used up; ENOSPC: the user's
\ inotify watches are), and leaves no descriptor open.
: NOTICE-OPEN ( str -- n n ) {: path:str :}
   INOTIFY:OPEN MATCH option
      none OF FS:ERRNO s" the store's commit notice could not be opened" STORE-FAULT ENDOF
      some OF ENDOF
   ;MATCH {: inst:fd :}
   [: inst path WATCH-STORE ;] catch {: code:n :}
   code 0<> if inst FD>N OS-FILE:CLOSE code throw then
   inst FD>N swap ;
\ Closes the notice, dropping its registration in the task's AIO queue first
\ (AIO:FORGET), so the next descriptor of that number meets none.
: NOTICE-CLOSE ( n -- ) {: notice:n :}
   notice 0< if exit then
   notice >FD AIO:FORGET notice OS-FILE:CLOSE ;
[then]
HB-TARGET-WINDOWS? [if]
\ Windows has no inotify: a scope there opens no notice.
: NOTICE-CLOSE ( n -- ) drop ;
[then]

public
\ Runs body with the calling task's waker marked, and the task woken
\ (TASK:WAKE) as the mark is set, after each write another task makes to
\ session's database, once its writer lock is free. A wait inside body may
\ take the wake; COMMITTED? takes the mark. For a local database on Linux
\ the scope also holds the notice AWAIT-COMMIT waits on, which the scope's
\ first AWAIT-COMMIT opens and the scope's end closes; a scope that never
\ calls it opens none.
: WAKE-ON-COMMIT ( R ^session [ R ^waker -- S ] -- S ) {: st:^ body :}
   st SESSION-DB @ {: db:^ :}
   HEAP:ALLOCATOR [type] waker ALLOC:NEW {: w:^ :}
   TASK:SELF w WAKER-TASK ! 0 w WAKER-PENDING !
   -1 w WAKER-NOTICE ! false w WAKER-GONE !
   db DATABASE-SERVED @ NULL-PTR = if st DB-ROOT PARENT else s" " then w WAKER-DIR !
   st DB-ROOT FS:BASENAME w WAKER-ROOT !
   db w LINK-WAKER
   w body
   [: db w UNLINK-WAKER w WAKER-NOTICE @ NOTICE-CLOSE HEAP:ALLOCATOR w ALLOC:DELETE ;]
   finally ;
\ Whether a write marked w since the mark was last taken; takes it.
: COMMITTED? ( ^waker -- bool ) 1 0 rot WAKER-PENDING atomic-cas 1 = ;

private
\ AWAIT-COMMIT where the scope opens no notice: w's mark taken (COMMITTED?),
\ else a park to the deadline, which a wake or a halt ends early, and again.
\ Only another task's write in this process marks w (MARK), and a served
\ database's server sends no notice of another client's commit.
: AWAIT-MARK ( ^waker ms -- bool ) {: w:^ window:ms :}
   window TIME:DEADLINE {: deadline:n :}
   begin
      0 TASK:HALT-UNWIND
      w COMMITTED? if true exit then
      TIME:MONO-NS deadline >= if false exit then
      deadline TASK:WAIT-UNTIL drop
   again ;
HB-TARGET-LINUX? [if]
\ Watches w's directory again: a throw, or a descriptor other than w's
\ watch's, means that watch ended.
: REWATCH ( ^waker -- ) {: w:^ :}
   [: w WAKER-NOTICE @ >FD w WAKER-DIR @ WATCH-STORE ;] catch {: code:n :}
   code 0<> if drop true w WAKER-GONE ! exit then
   w WAKER-WD @ <> if true w WAKER-GONE ! then ;
\ Whether name is one a commit to a store with that root renames its root
\ record onto: the root itself, or the root of either pair a collection makes
\ (SLOT-PATHS), which holds the record while the pair is selected.
: ROOT-NAMED? ( str str -- bool ) {: name:str root:str :}
   name root STR:STARTS-WITH? 0= if false exit then
   name STR:DATA root STR:LEN + name STR:LEN root STR:LEN - >str {: rest:str :}
   rest STR:LEN 0= rest s" .native-1.root" STR:= or rest s" .native-2.root" STR:= or ;
\ Notes one event in w, given its watch, mask and name: IN-IGNORED, IN-UNMOUNT or
\ IN-MOVE-SELF ended the watch, IN-Q-OVERFLOW is the overflow marker, and
\ IN-MOVED-TO counts for the root's names alone, as the lock file and other
\ programs' files are renamed into the directory too.
: NOTE ( n n str ^waker -- ) {: wd:n mask:n name:str w:^ :}
   INOTIFY:IN-IGNORED INOTIFY:IN-UNMOUNT or INOTIFY:IN-MOVE-SELF or {: ends:n :}
   mask ends and 0<> if true w WAKER-GONE ! then
   mask INOTIFY:IN-Q-OVERFLOW and 0<> if true w WAKER-LOST ! then
   mask INOTIFY:IN-MOVED-TO and 0<> if
      name w WAKER-ROOT @ ROOT-NAMED? if true w WAKER-HEARD ! then
   then ;
\ Reads every event w's notice holds and answers whether one was a rename
\ onto the root's names or the overflow marker, which may stand for one. One
\ whose mask holds IN-IGNORED, IN-UNMOUNT or IN-MOVE-SELF ended the watch: the
\ store's directory went, and this call and every later one is
\ E-STORE-FILE. The overflow marker may stand for a lost IN-IGNORED: DRAIN
\ then watches the directory again, and a failed watch or another
\ descriptor ended the watch. A failed read is E-STORE-FILE stating its
\ errno.
: DRAIN ( ^waker -- bool ) {: w:^ :}
   false w WAKER-HEARD !  false w WAKER-LOST !
   [: w WAKER-NOTICE @ >FD [: w NOTE ;] EACH-NAMED drop ;]
   catch {: code:n :}
   code 0<> if
      code INOTIFY:E-INOTIFY = if FS:ERRNO s" the store's commit notice could not be read" STORE-FAULT then
      code throw
   then
   w WAKER-LOST @ if w REWATCH then
   w WAKER-GONE @ if
      0 s" the store's directory was removed, moved or its filesystem unmounted, ending its commit notice" STORE-FAULT
   then
   w WAKER-HEARD @ w WAKER-LOST @ or ;
\ Waits until w's notice holds an event, answering true, or the deadline
\ passes, answering false; a failed wait is E-STORE-FILE stating its errno.
\ AIO:WAIT-READY serves a TASK:HALT, which unwinds it.
: PARK ( ^waker n -- bool ) {: w:^ deadline:n :}
   w WAKER-NOTICE @ >FD AIO:READABLE deadline TIME:LEFT AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop true ENDOF
      timed-out OF false ENDOF
      rejected OF s" the wait for the store's commit notice failed" STORE-FAULT ENDOF
   ;MATCH ;

public
\ Whether a commit to w's database was published since this word last
\ answered true, or since the scope began before its first true; waits for
\ one up to ms, a negative ms without end and 0 looking without waiting,
\ and answers false when ms passed first. Many commits may answer one true,
\ so the caller reads the store as it stands. A collection answers true too,
\ with no commit: it makes its pair's root and the selector under names a
\ commit uses. Only the scope's task calls
\ it; a TASK:HALT unwinds it. On a local database a commit by any process
\ counts, the calling task's own included. The scope's first call opens
\ the notice the later ones wait on and answers true at once, so the
\ caller reads the store after the notice exists and misses no commit; a
\ failed open is E-STORE-FILE stating the errno (NOTICE-OPEN), and the next
\ call opens again. The store's directory removed or its filesystem
\ unmounted is E-STORE-FILE, on this call and every later one, once the
\ kernel drops the watch, which it does only when nothing holds the
\ directory: no process has it or anything under it open, mapped or as its
\ working directory. A database that has read keeps its pages file mapped,
\ so until then it waits on. At a full queue the kernel may lose the
\ drop's notice to its overflow marker, at which the call watches the
\ directory again and learns the watch ended. The store's directory moved
\ is E-STORE-FILE at once, on this call and every later one; a parent
\ directory moved, or a store removed while held and made again, leaves
\ the wait unable to hear that store. On a served database only another
\ task's writes to w's database in this process count (AWAIT-MARK), never
\ the calling task's own, and the first call waits as the later ones do.
: AWAIT-COMMIT ( ^waker ms -- bool ) {: w:^ window:ms :}
   w WAKER-DIR @ STR:LEN 0= if w window AWAIT-MARK exit then
   w WAKER-NOTICE @ 0< if
      w WAKER-DIR @ NOTICE-OPEN w WAKER-WD ! w WAKER-NOTICE ! true exit
   then
   window TIME:DEADLINE {: deadline:n :}
   begin w DRAIN 0= while
      w deadline PARK 0= if false exit then
   repeat true ;
[then]
HB-TARGET-WINDOWS? [if]
public
\ AWAIT-COMMIT on Windows, where a scope opens no notice: it answers only
\ another task's writes in this process (AWAIT-MARK).
: AWAIT-COMMIT ( ^waker ms -- bool ) AWAIT-MARK ;
[then]

private
: PICK-SHADOW ( ^session n -- str str ) {: st:^ token:n :}
   token st DB-SLOT {: pages:str root:str :}
   pages root RETIRE
   pages root ;

: RETIRE-OLD ( ^session n -- )
   {: st:^ token:n :}
   token 0= if st SESSION-DB @ DATABASE-PAGES @ RETIRE-PATH
   else token st DB-SLOT RETIRE then ;

: CHECK-SHADOW ( str str ^session -- n )
   {: pages:str root:str st:^ :}
   st SESSION-DB @ {: db:^database :}
   \ Secondary handle verifies the new tree while the old writer holds
   \ both locks. The original handle needs its manifest buffer for publish.
   db [:
      SESSION-STORAGE @ pages root
      [: VERIFY db KEEP-SHADOW COMMITTED-END @ ;] WITH-READ
   ;] WITH-SESSION ;

\ Check the destination directory, not the old page descriptor (which
\ could itself be a mount). The budget retains one minimum growth window
\ for foreground writes plus blocks for the shadow root and selector.
: STORE-DIRECTORY ( ^session -- str ) DB-ROOT PARENT ;

HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: FSTATVFS-CALL fstatvfs ( n ^u8 -- i32 ) ;FUNCTION

\ BEGIN LEAN GENERATED GC SPACE
: BLOCKS-FOR ( n n -- n ) swap 1- swap / 1+ ;
: SHADOW-FITS? ( n fd -- bool )
   {: pages:n f:fd :}
   \ Native LP64 Linux libc statvfs fits in 128 bytes; the fields used
   \ are native unsigned longs. This scratch frame is idle before copy.
   DELETE-PACK {: p:^ :}
   f FD>N p FSTATVFS-CALL 0<> if false exit then
   p 8 + CELL-VIEW @ {: block:n :}
   p 32 + CELL-VIEW @ {: available:n :}
   block 0 <= available 0 <= or if false exit then
   available pages PAGE-BYTES * block BLOCKS-FOR -
   RECHECK-PAGES PAGE-BYTES * block BLOCKS-FOR 2 + >= ;

: HAS-SHADOW-SPACE? ( n ^session -- bool )
   {: pages:n st:^ :}
   st STORE-DIRECTORY ['] FS-LOCK:OPEN-DIR FILE-CALL {: f:fd :}
   [: pages f SHADOW-FITS? ;] [: f FD>N OS-FILE:CLOSE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No unverified platform layout: ordinary reads/writes remain supported.
: HAS-SHADOW-SPACE? ( n ^session -- bool ) 2drop false ;
\ END LEAN GENERATED GC SPACE
[then]

\ At debug, in a halt's unwind, the step it ended: the check if checking, else
\ the copy once COMPACT-TO has made pages, else the source's verify.
: HALT-STEP-LINE ( str bool -- ) {: pages:str checking:bool :}
   TASK:HALT-UNWINDING? 0= if exit then
   [: LOG:DEBUG s" native-gc" LOG:LINE s" halt ended the pass in its " LOG:TEXT+
      checking if s" check of the new tree"
      else pages ['] FS:EXISTS? FILE-CALL if s" copy" else s" source's verify" then
      then LOG:TEXT+ LOG:;LINE ;] catch drop ;
: BUILD-SHADOW ( str str ^session -- n ) {: pages:str root:str st:^ :}
   [: pages root [: drop ;] COMPACT-TO ;] [: pages false HALT-STEP-LINE ;] finally
   [: pages root st CHECK-SHADOW ;] [: pages true HALT-STEP-LINE ;] finally ;

\ BEGIN LEAN GENERATED TRY-RETIRE-SHADOW
: TRY-RETIRE-SHADOW ( str -- ) {: path:str :}
   [: path RETIRE-PATH ;] catch dup 0<> if
      {: code:n :}
      [: LOG:WARN s" native-gc" LOG:LINE s" inactive cleanup failed: " LOG:TEXT+ code LOG:CODE+ LOG:;LINE ;] catch drop
   else drop then ;
\ END LEAN GENERATED TRY-RETIRE-SHADOW

\ BEGIN LEAN GENERATED SHADOW-FAILED
: SHADOW-FAILED ( str str n -- ) {: pages:str root:str code:n :}
   FS:ERRNO {: cause:n :}
   pages TRY-RETIRE-SHADOW root TRY-RETIRE-SHADOW
   cause FS:CAUSE! code throw ;
\ END LEAN GENERATED SHADOW-FAILED

\ BEGIN LEAN GENERATED PREPARE-SHADOW
: PREPARE-SHADOW ( str str ^session -- n ) {: pages:str root:str st:^ :}
   \ No selector has been tried: a failed build's blocks are freed before
   \ foreground writes.
   [: 0 [: drop pages root st BUILD-SHADOW ;] catch
      dup 0<> if pages root rot SHADOW-FAILED then drop ;]
   \ A halt passes the catch, so the finally retires the pair once its
   \ unwind has begun; one still pending at the return leaves it to RECLAIM.
   [: TASK:HALT-UNWINDING? if
         pages TRY-RETIRE-SHADOW root TRY-RETIRE-SHADOW
      then ;] finally ;
\ END LEAN GENERATED PREPARE-SHADOW

: GC-BASELINE ( n n ^database -- ) {: pages:n dense:n db:^ :}
   pages dense NEXT-LIVE-CHECK db DATABASE-GC-NEXT atomic! ;
\ BEGIN LEAN GENERATED RECLAIM
: RECLAIM ( ^session n n -- n )
   {: st:^ token:n projected:n :}
   projected st HAS-SHADOW-SPACE? if 1 else 0 then {: room:n :}
   0 COMMITTED-END @ 0 token room NATIVE-COMPACTION:MANAGED
   {: open:n beforeVerify:n :}
   open 0= if -2 exit then
   open -1 = if 0 s" a store's collection token has no next" STORE-FAULT then
   open 1 <> if E-STATE throw then
   token NATIVE-COMPACTION:NEXT-TOKEN {: fresh:n :}
   st fresh PICK-SHADOW {: pages:str root:str :}
   pages root st PREPARE-SHADOW {: pages-now:n :}
   beforeVerify begin
      COMMITTED-END @ pages-now token room NATIVE-COMPACTION:MANAGED
      {: op:n next:n :}
      op 0<>
   while
      op 2 = if
         st SESSION-LOCK @ fresh pages-now CHECKED!
         [: st DB-ROOT fresh SELECTOR$ FS:ATOMIC-WRITE-PRIVATE-SYNCED ;]
         s" selector publication failed" DURABLE
      else op 3 = if
         st token RETIRE-OLD
         pages-now dup st SESSION-DB @ GC-BASELINE
         COMMITTED-END @ pages-now - exit
      else op 4 = if pages root RETIRE -1 exit
      else E-STATE throw
      then then then
      next
   repeat E-STATE throw ;
\ END LEAN GENERATED RECLAIM

\ Retires the pairs the selection, made durable by STABLE-SELECTED, does not
\ name: the previous generation and any orphan shadow.
\ BEGIN LEAN GENERATED RETIRE-PAIRS
: RETIRE-PAIRS ( ^session n -- )
   {: st:^ token:n :}
   token 0= if 1 st DB-SLOT RETIRE exit then
   st 0 RETIRE-OLD
   token 1 xor dup 0= if drop 2 then st DB-SLOT RETIRE ;
\ END LEAN GENERATED RETIRE-PAIRS

\ Removes dir/name, w its scratch, if name begins pre and is still there: the
\ lock file's sibling is its maker's to remove too.
: SIBLING-ENTRY ( str str str ^VEC:vector<u8> -- )
   {: name:str dir:str pre:str w:^ :}
   name pre STR:STARTS-WITH? 0= if exit then
   w 0 VEC:RESIZE-N dir w VEC:APPEND name w VEC:APPEND
   [: w VEC:BYTES FS:REMOVE-FILE ;] catch {: code:n :}
   code 0<> if FS:ERRNO FS:ENOENT <> if code FILE-THROW then exit then
   LOG:WARN s" native-gc" LOG:LINE s" removed a killed write's sibling " LOG:TEXT+ name LOG:TEXT+ LOG:;LINE ;

\ Removes the siblings that atomic writes of path left when their process was
\ killed: in path's directory, the entries that begin `.tmp-<key>-`, key the
\ SHA-256 of path's last name in hex, both as FS:ATOMIC-TARGET answers path
\ (src/lib/fs-mutate.f). v holds `<dir>/<name>.tmp-<key>-`; w is scratch.
: SIBLINGS-OF ( str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: path:str v:^ w:^ :}
   v 0 VEC:RESIZE-N
   path ['] FS:ATOMIC-TARGET FILE-CALL v VEC:APPEND
   v VEC:BYTES PARENT-LEN {: at:n :}
   v VEC:COUNT {: end:n :}
   s" .tmp-" v VEC:APPEND
   v VEC:BYTES STR:DATA at + end at - >str v SHA256:HEX+
   s" -" v VEC:APPEND
   v VEC:BYTES {: all:str :}
   all STR:DATA at >str {: dir:str :}
   all STR:DATA end + all STR:LEN end - >str {: pre:str :}
   dir [: dir pre w SIBLING-ENTRY ;] ['] FS-LIST:EACH FILE-CALL ;

\ SIBLINGS-OF the root, each pair's root and the lock file.
: ROOTS-SIBLINGS ( ^session ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: st:^ v:^ w:^ :}
   st DB-ROOT v w SIBLINGS-OF
   3 1 do i st DB-SLOT nip v w SIBLINGS-OF loop
   st LOCK-PATH v w SIBLINGS-OF ;

\ BEGIN LEAN GENERATED ROOTS-SIBLINGS-IN
: ROOTS-SIBLINGS-IN ( ^session ^VEC:vector<u8> -- )
   {: st:^ v:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: w:^ :}
   [: st v w ROOTS-SIBLINGS ;] [: w VEC:DELETE ;] finally ;
\ END LEAN GENERATED ROOTS-SIBLINGS-IN

\ A process killed during an atomic write of the root or a pair's root, or in
\ MAKE-LOCK, leaves its sibling beside it. The managed store writes a root
\ only in WRITE's commits and the collector, both under the stable writer's
\ lock, so its holder may remove their siblings; like RETIRE-PAIRS it relies
\ on no unmanaged writer (CREATE-STORE, WITH-WRITER) running beside it. The
\ lock file's may be a live maker's, which then finds the holder's file under
\ the name and goes on. The lock keeps no other write into the directory out:
\ the directory is the caller's, so no other `.tmp-` goes.
\ BEGIN LEAN GENERATED RETIRE-SIBLINGS
: RETIRE-SIBLINGS ( ^session -- )
   {: st:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: st v ROOTS-SIBLINGS-IN ;] [: v VEC:DELETE ;] finally ;
\ END LEAN GENERATED RETIRE-SIBLINGS

\ A failure to list the directory or to remove a pair or a sibling throws to
\ GC-ATTEMPT's warning.
: RETIRE-INACTIVE ( ^session n -- )
   {: st:^ token:n :}
   st token RETIRE-PAIRS
   st RETIRE-SIBLINGS ;

\ The selection under the stable writer, made durable first once a selector
\ exists. Another process may have renamed the selector and died before its
\ directory sync, so the selector a crash keeps may still name the pair this
\ one replaced; a retirement or a shadow copy into that pair must not come
\ before the rename is durable. Both collector steps read the selection here,
\ under the lock, so each syncs the directory before it removes, truncates
\ or reuses a pair. No root record follows a selector, so with none visible
\ no durable selector names a pair.
\ BEGIN LEAN GENERATED STABLE-SELECTED
: STABLE-SELECTED ( ^session -- n )
   {: st:^ :}
   st DB-ROOT SELECTED {: token:n :}
   token 0<> if
      st STORE-DIRECTORY SYNC-SELECTED-DIR
   then token ;
\ END LEAN GENERATED STABLE-SELECTED

: GC-PACE ( n ^database -- ) {: start:n db:^ :}
   \ A small store rechecks at most once a second; sustained retirements
   \ spend about 1/64 of their last exact estimate interval on sizing.
   mono-ns start - 64 * 1000000000 max mono-ns +
   db DATABASE-GC-NOT-BEFORE atomic! ;

\ Estimate on the same pinned read used by ordinary requests. The
\ append-only committed pages remain valid even if the selector rotates.
: GC-PROJECT ( ^session n -- n ) {: st:^ pages:n :}
   mono-ns {: start:n :}
   COMMITTED-ROOT @ 0 COPY-COST {: dense:n :}
   pages dense st SESSION-DB @ GC-BASELINE
   start st SESSION-DB @ GC-PACE
   [: LOG:INFO s" native-gc" LOG:LINE s" estimate: physical " LOG:TEXT+ pages LOG:INT+
      s" , dense " LOG:TEXT+ dense LOG:INT+ s"  pages in " LOG:TEXT+
      mono-ns start - 1000000 / LOG:INT+ s"  ms" LOG:TEXT+ LOG:;LINE ;] catch drop dense ;
\ BEGIN LEAN GENERATED GC ESTIMATE
: ESTIMATE-OPEN ( ^session n n -- n n n )
   {: st:^ token:n checked:n :}
   COMMITTED-END @ {: pages:n :}
   token pages
   checked 0= pages checked WALK-DUE? or if
      st pages GC-PROJECT dup WORTH-COPY? 0= if drop 0 then
   else
      checked NEXT-GC-CHECK st SESSION-DB @ DATABASE-GC-NEXT atomic!
      -1
   then ;
: ESTIMATE ( ^session n n -- n n n )
   {: st:^ held:n checked:n :}
   st OPEN-SELECTED-MODE {: token:n :}
   [: st token token held = if checked else 0 then ESTIMATE-OPEN ;] ['] CLOSE finally ;
\ END LEAN GENERATED GC ESTIMATE

\ The most pages a copy of the committed tree takes, where a walk of the store
\ at pages pages counted projected for it. A pair's commits only append, so what
\ was dead then is dead now, and each page added since adds at most one to the
\ copy.
\ BEGIN LEAN GENERATED RECLAIM CURRENT
: COPY-MOST ( n n -- n ) {: pages:n projected:n :}
   projected COMMITTED-END @ pages - + ;

\ Decides at the committed root while no writer can move it, without a second
\ walk, so that commits made since the estimate never end a pass undecided.
\ Answers the store's pages, COPY-MOST and RECLAIM's answer, -1 for no copy.
: RECLAIM-OPEN ( ^session n n n -- n n n )
   {: st:^ token:n pages:n projected:n :}
   pages projected COPY-MOST {: most:n :}
   COMMITTED-END @ most
   most WORTH-COPY? if st token most RECLAIM else -1 then ;

\ RECLAIM-OPEN's answers for the estimate of a walk of pages pages, 0 projected
\ for no copy worth making; -3, stale, only when another process's collection
\ has moved the selection. A pass that leaves the pair selected records the
\ pages its walk covered, so growth since counts towards the next walk.
: RECLAIM-CURRENT ( ^session n n n -- n n n )
   {: st:^ token:n pages:n projected:n :}
   st STABLE-SELECTED token <> if pages projected -3 exit then
   projected 0= if pages 0 -1 else
      token st DB-SLOT OPEN
      [: st token pages projected RECLAIM-OPEN ;] ['] CLOSE finally
   then {: size:n most:n result:n :}
   result 0< if
      \ Never erase an external retirement that raced this pinned estimate.
      st SESSION-LOCK @ FD-SIZE LOCK-TAG STR:LEN = if
         st SESSION-DB @ GC-DIRTY
      else st SESSION-LOCK @ token pages CHECKED! then
      \ New live growth can invalidate a worthwhile estimate. Recheck
      \ after the ordinary minimum growth rather than a whole live budget.
      projected 0<> result -1 = and if
         size most 20 / RECHECK-PAGES max + st SESSION-DB @ DATABASE-GC-NEXT atomic!
      then
   else
      \ The copy includes every commit before this writer turn.
      0 st SESSION-DB @ DATABASE-GC-DESTRUCTIVE atomic!
   then
   size most result ;

: REPORT-RECLAIM ( n n n n -- )
   {: start:n pages:n projected:n result:n :}
   result -2 = if
      LOG:WARN s" native-gc" LOG:LINE s" skipped: insufficient shadow copy headroom" LOG:TEXT+ LOG:;LINE exit
   then
   LOG:INFO s" native-gc" LOG:LINE s" reclaim " LOG:TEXT+
   result 0< if s" skipped" else s" published" then LOG:TEXT+
   s" , store " LOG:TEXT+ pages LOG:INT+
   s"  pages, estimated copy " LOG:TEXT+ projected LOG:INT+
   result 0< 0= if s"  pages, reclaimed " LOG:TEXT+ result LOG:INT+ then
   s"  pages, in " LOG:TEXT+ mono-ns start - 1000000 / LOG:INT+ s"  ms" LOG:TEXT+ LOG:;LINE ;

: GC-BEGIN ( ^session -- n n )
   {: st:^ :}
   st STABLE-SELECTED {: held:n :}
   st SESSION-LOCK @ {: lock:fd :}
   lock held st DB-ROOT CHECKED@ {: checked:n :}
   \ Consume an old tag-only marker before releasing this turn. An
   \ extended zero record means unchecked but no new signal; no sync.
   lock FD-SIZE LOCK-TAG STR:LEN = if
      lock LOCK-TAG STR:LEN 16 + ['] FD:RESIZE FILE-CALL
   then
   st held RETIRE-INACTIVE held checked
   1 0 st SESSION-DB @ DATABASE-GC-ASKED atomic-cas 1 = if drop 0 then ;

: GC-ON-HANDLE ( ^session -- bool )
   {: st:^ :}
   st [: st GC-BEGIN ;] WITH-STABLE-WRITER
   {: held:n checked:n :}
   st held checked ESTIMATE {: token:n pages:n projected:n :}
   projected -1 = if false exit then
   st [: mono-ns st token pages projected RECLAIM-CURRENT ;] WITH-STABLE-WRITER
   {: start:n size:n most:n result:n :}
   result -3 = if true exit then
   projected 0= if false exit then
   [: start size most result REPORT-RECLAIM ;] catch drop false ;
\ END LEAN GENERATED RECLAIM CURRENT
: GC-ON ( ^session -- bool )
   {: st:^ :}
   st SESSION-STORAGE @
   [: [: st GC-ON-HANDLE ;] [: st SETTLE-SHADOW ;] finally ;] WITH-HANDLE ;

\ BEGIN LEAN GENERATED GC-ATTEMPT
: GC-ATTEMPT ( ^database -- bool ) {: db:^ :}
   false [: drop db ['] GC-ON WITH-SESSION ;] catch {: code:n :}
   code 0<> if drop
      \ Retain the request for the next real input, without waking itself.
      1 db DATABASE-GC-ASKED atomic!
      [: LOG:WARN s" native-gc" LOG:LINE code LOG:CODE+ LOG:;LINE ;] catch drop
      false then ;
\ END LEAN GENERATED GC-ATTEMPT

\ BEGIN LEAN GENERATED MAINTAIN
: MAINTAIN ( ^database [ ^database -- bool ] -- bool )
   {: db:^ work :}
   false [: drop db work execute ;] catch {: code:n :}
   code 0<> if drop
      [: LOG:WARN s" native-maintenance" LOG:LINE code LOG:CODE+ LOG:;LINE ;] catch drop
      false then ;
\ END LEAN GENERATED MAINTAIN

\ Take the retirement before walking. A later commit leaves the bit set;
\ a failed attempt keeps the request but does not signal itself again.
: GC-PASS ( ^database bool -- bool ) {: db:^ eager:bool :}
   db DATABASE-GC-NOT-BEFORE atomic@ {: before:n :}
   eager mono-ns before >= or if
      1 0 db DATABASE-GC-DESTRUCTIVE atomic-cas 1 =
   else false then {: dirty:bool :}
   dirty if 1 db DATABASE-GC-ASKED atomic! then
   eager dirty or if
      db GC-ATTEMPT
   else false then ;

\ Cross-process managed writes clear the lock record while holding its
\ stable lock. An idle collector reads just its size, once per minute,
\ without taking a writer turn. Publication rechecks under that turn.
: GC-EXTERNAL ( ^session -- ) {: st:^ :}
   st LOCK-PATH FS:TRY-LSTAT if
      FS:STAT-SIZE@ LOCK-TAG STR:LEN = if st SESSION-DB @ GC-DIRTY then
   then ;

86400000 constant DAY-MS
: GC-WAIT ( ^database bool -- ) {: db:^ scheduled:bool :}
   scheduled if epoch-ns 1000000 / DAY-MS mod DAY-MS swap - 1 max
   else 60000 then
   60000 min
   db DATABASE-GC-DESTRUCTIVE atomic@ 0<> if
      db DATABASE-GC-NOT-BEFORE atomic@ mono-ns - 1000000 / 1 max
      min
   then
   >MS TASK:WAIT-MS 0= if
      [: db ['] GC-EXTERNAL WITH-SESSION ;] catch drop
   then ;

\ BEGIN LEAN GENERATED GC-WORK

\ Takes WAKE-GC's request: answers whether it was set and clears it, one
\ atomic-cas, so a request set after the take stays for the next one.
: GC-DUE? ( ^database -- bool )
   1 0 rot DATABASE-GC-DUE atomic-cas 1 = ;

\ The collector maintains, collects, then waits. GC-PASS takes the ordinary
\ growth/explicit request or the coalesced retirement; a stale selector
\ retries. A wake is only a hint: the input flags survive stray wakes.
\ GC-WAIT observes an idle peer's advisory marker, and parks until the
\ earliest retirement deadline or scheduled UTC-day callback. Busy work
\ and stale attempts retain their existing 10 ms wait.
\ spec/DbCollector.tla models the ordinary request/wake projection.
\ - Stopping: STOP-GC's flag, read at the head of each pass. Its wake and
\   halt end the wait; the halt also ends a pass at the first TASK:PAUSE or
\   TASK:HALT-UNWIND the callback or a write reaches.
: GC-WORK ( ^database -- )
   {: db:^ :}
   db DATABASE-GC-MAINTENANCE @ {: work :}
   db DATABASE-GC-SCHEDULED @ {: scheduled:bool :}
   0 TASK:RETURN
   -1 false true
   begin
      db DATABASE-GC-STOP atomic@ 0<> 0= while
      {: last:n pending:bool retry:bool :}
      epoch-ns 1000000 / DAY-MS / {: day:n :}
      scheduled if
         pending day last <> or if db work MAINTAIN else false then
      else false then {: more:bool :}
      db retry db GC-DUE? or GC-PASS {: stale:bool :}
      day more stale
      db DATABASE-GC-DUE atomic@ 0= if
         stale more or if
            10 >MS TASK:WAIT-MS drop
         else
            db scheduled GC-WAIT
         then
      then
   repeat drop drop drop ;
\ END LEAN GENERATED GC-WORK

private
\ BEGIN LEAN GENERATED START-GC-ON
\ Publishes the collector's task before activating it, so a write's
\ GC-SIGNAL never finds the task running but unpublished and drops its
\ request (spec/DbCollector.tla, Start). A failed activation unpublishes it
\ and gives it back: KILL first, since a start that failed after PREPARE
\ leaves it prepared, which TASK:FREE refuses.
: START-GC-ON ( ^database [ ^database -- bool ] bool -- )
   {: db:^ work scheduled:bool :}
   db DATABASE-GC-TASK @ NULL-PTR <> if E-STATE throw then
   0 db DATABASE-GC-STOP atomic!
   1048576 TASK:NEW {: task:^ :}
   work db DATABASE-GC-MAINTENANCE ! scheduled db DATABASE-GC-SCHEDULED !
   task db DATABASE-GC-TASK !
   [: db ['] GC-WORK task TASK:ACTIVATE-WITH ;] catch {: code:n :}
   code 0<> if
      NULL-PTR db DATABASE-GC-TASK !  task TASK:KILL  task TASK:FREE  code throw
   then ;
\ END LEAN GENERATED START-GC-ON

public
\ Starts db's collector. E-STATE for a served database, whose collector is
\ DB:SERVE's, and for one with no store (STORED).
: START-GC ( ^database -- ) dup LOCAL-STORE [: drop false ;] false START-GC-ON ;
: START-GC-WITH ( ^database [ ^database -- bool ] -- ) over LOCAL-STORE true START-GC-ON ;

\ BEGIN LEAN GENERATED STOP-GC
\ Stops the collector: halts and wakes its task, joins it, frees it and
\ throws the error it ended with. Runs only after START-GC-ON has returned
\ (spec/DbCollector.tla's Flag guard assumes it); a STOP-GC that overlaps a
\ start is misuse.
: STOP-GC ( ^database -- )
   {: db:^ :}
   db DATABASE-GC-TASK @ {: task:^ :}
   task NULL-PTR = if exit then
   1 db DATABASE-GC-STOP atomic! task TASK:HALT task TASK:WAKE
   task TASK:JOIN MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH {: code:n :}
   task TASK:FREE NULL-PTR db DATABASE-GC-TASK !
   code 0<> if code throw then ;
\ END LEAN GENERATED STOP-GC

\ ---- the served store: DB:SERVE, the server's side of a client's session ----
\ Its wire is stated with its constants, before the client's words.
private
\ The session's buffer: each frame read, the CHUNK-PAGES slots of a PAGES
\ the longest, and each FETCHED sent, its head before its pages.
FETCH-PAGES PAGE-BYTES * 32 + constant CLIENT-BUF-BYTES
\ The session's names: the store's name, then its directory, pages and root;
\ then a copy's source's name, directory, pages and root.
256 constant NAME-CAP
NAME-CAP PATH-CAP 3 * + 2 * constant PATHS-BYTES
\ The writer task's frames, the largest GRANTED's head and body, and the
\ COMMIT it takes, its id and root record.
HEAD-BYTES GRANTED-BYTES + constant WRITER-BUF-BYTES
8 ROOT-BYTES + constant COMMIT-BYTES

\ A pin: its request id and the token of the pair it holds.
STRUCTURE lease DERIVE addr
   FIELD id n
   FIELD token n
;STRUCTURE
\ A pair some pin holds: its token, a descriptor of its pages file of the
\ session's own, the largest end a PIN of it gave, and its leases.
STRUCTURE pair DERIVE addr
   FIELD token n
   FIELD fd n
   FIELD end n
   FIELD leases n
;STRUCTURE

\ The server's session machine, one per connection:
\   greeting --HELLO for an attach: store locked, database configured and
\     its collector started; WELCOME sent--> serving
\   greeting --HELLO for a create: store locked; a directory with no root
\     emptied as a drop empties it, and synced; store made; WELCOME
\     sent--> ending
\   greeting --HELLO for a drop: store locked; its root, then its directory's
\     tree removed, the stores' directory synced; WELCOME sent--> ending
\   greeting --HELLO for a copy: the source's selected pair pinned as a
\     reader pins it, with no turn, so its writer and collector run on; the
\     target, the session's store, locked and emptied as a create's; pages
\     [1..end] copied and synced, the source's root record published as
\     the target's root, the stores' directory synced; the pin released;
\     WELCOME sent--> ending
\   greeting --HELLO for an attach, a create, a drop or a copy whose store's
\     flock a session of this process holds from its finally (RELEASING):
\     the release waited for, serving a halt, then the flock tried again
\     --> greeting
\   greeting --HELLO for an attach, a create, a drop or a copy whose store's
\     flock, once taken, is a directory a drop removed meanwhile (no link
\     left): the descriptor closed, the path opened and locked again
\     --> greeting
\   greeting --HELLO refused (mismatch, missing, exists, busy, name; a
\     copy's missing its source's, its exists and busy its target's);
\     REFUSED sent--> ending
\   serving --PIN, UNPIN or FETCH within its checks; answered--> serving
\   serving --TURN, PAGES, COMMIT or END the writer machine below takes;
\     handed to the writer task--> serving
\   greeting, serving --the client's end of stream--> ending
\   greeting, serving --a wake of its task at a frame's start, no bytes
\     pending, the writer in none or idle, the caller's stopping test
\     true--> ending
\   serving --HELLO or a frame served, the writer in none or idle, the
\     caller's stopping test true (asked again, as a wake that comes in
\     the pass that finds a frame's bytes is not seen)--> ending
\   greeting, serving --another frame or a failed check (a protocol
\     violation), a failed read or write, any other throw, a halt, a throw
\     in the writer task--> ending
\ ending is SETTLE, run from DB:SERVE's finally around SESSION, so SESSION's
\ return, its throw and its task's halt all reach it: spec/DbServe.tla's
\ SEof for the end of stream, the end a Violation makes included, SFail for
\ a writer task's throw (WFail), which wakes the read, and Stop for Zen's
\ halt (HTTP:STOP), the end at the server's stop (Stop's halt at that wait,
\ ahead of the grace) or a throw in the dispatch. Its end line names the
\ caught code, or BY-HALT, which SETTLE sets from TASK:HALTED? for a halted
\ session that had not ended. A session
\ holding its store's flock is listed in RELEASING from its finally's start,
\ before its socket is shut down, until its flock is closed, so a client
\ that has seen the end and attaches again at once waits for that release
\ instead of being refused busy. The spec models one session, a second kept
\ out by the flock, so the wait is none of its actions; REFUSED busy stays
\ for a store a session holds outside its finally, or another process.
1 constant SERVING
2 constant ENDING
\ How a session that threw nothing ended.
1 constant BY-STREAM       \ the client's end of stream
2 constant BY-ANSWER       \ REFUSED, or WELCOME to a create, drop or copy, sent
3 constant BY-HALT         \ its task halted (Zen's HTTP:STOP), no throw caught
4 constant BY-STOP         \ the caller's stopping test true while idle

\ The writer machine, one per session: its state in the session's wstate,
\ which the connection moves only from idle and holding, by atomic-cas,
\ and the writer task from the others. The task runs
\ `session [: ... ;] DB:WRITE` per TURN, so the turn is the store's writer
\ turn (WITH-TURN), shared with the collector.
\   none --TURN: the task started for its id--> waiting
\   idle --TURN handed to the task for its id--> waiting
\   waiting --DB:WRITE's turn, writer lock and open of the selected pair;
\     the pair pinned for the TURN's id; holding stored, then GRANTED
\     sent--> holding
\   waiting --END: the task halted, joined and freed--> none
\   holding --PAGES: its slots, one chunk, handed to the task, the
\     connection waiting until the state is no longer paging--> paging
\   paging --TX-BEGIN when TX = 0; each slot, but of a chunk of bodies,
\     passing SEALED at the id after WORK-END; the chunk written with pwrite,
\     WORK-END advanced--> holding
\   holding --COMMIT handed to the task; no wait--> committing
\   committing --the record's checks passed (COMMIT-CHECKS); WORK-ROOT and
\     ROOT-VERSION set; COMMIT run; the pin's end raised; holding stored,
\     then COMMITTED sent--> holding
\   holding --END handed to the task, the connection waiting until the
\     state is no longer ending--> ending
\   ending --TX-ABORT when TX = 1; the pin removed; DB:WRITE runs
\     GC-SIGNAL, closes the pair, gives back the lock and the turn--> idle
\   waiting, holding, paging, committing, ending --a throw in the task--> gone
\   gone --END: joined and freed--> none
\ A throw in the task ends the session (WRITER-FAIL): its code kept and the
\ connection woken, which throws it at its next frame or at that wake of
\ its read (AWAIT-READABLE), so RELEASE's shutdown after RELEASING+ is the
\ client's only end; one in its body does so before it leaves WITH-TURN,
\ one in DB:WRITE's steps before the body after it gives the turn back, and
\ an END that finds the task so ending is served as at a waiting one. Every
\ wait of the connection on the task, END's and a PAGES chunk's, ends at
\ gone, and the connection then ends the session (THREW). The task removes
\ its pin in a finally, whether it ends by END, a throw or a halt. Its take
\ of the turn and its sends serve no halt; its waits (AWAIT, AWAIT-LOCK once
\ the lock is granted, its wait for the next request) do. The session's
\ finally halts and joins it before it closes the pins, the lock and the
\ database.
0 constant W-NONE
1 constant W-IDLE
2 constant W-WAITING
3 constant W-HOLDING
4 constant W-PAGING
5 constant W-COMMITTING
6 constant W-ENDING
7 constant W-GONE

STRUCTURE client DERIVE addr
   FIELD conn TCP4:connection
   FIELD early ^u8         \ the bytes the HTTP server read past the request
   FIELD early-len n
   FIELD early-at n        \ of them, the bytes read
   FIELD dir str           \ the caller's directory of stores
   FIELD state n           \ 0 while greeting, then SERVING or ENDING
   FIELD ended n           \ BY-STREAM, BY-ANSWER, BY-HALT or BY-STOP, 0 until set
   FIELD stopping [ -- bool ] \ the caller's test: has the server's stop come
   FIELD code n            \ the throw SESSION ended by, 0 for none or a halt
   FIELD refused n         \ the reason REFUSED gave, 0 for none
   FIELD op n              \ HELLO's op and the client's numbers
   FIELD protocol n
   FIELD version n
   FIELD lock n            \ the store directory's descriptor plus one; 0: none
   FIELD held n            \ 1 while it holds the store's flock
   FIELD next ^client      \ in RELEASING or WAITING, never both
   FIELD freed n           \ set when a release it waits for has ended
   FIELD db ^database      \ the attached store's, NULL-PTR before
   FIELD buf ^u8           \ CLIENT-BUF-BYTES
   FIELD paths ^u8         \ PATHS-BYTES
   FIELD name-len n
   FIELD store-len n
   FIELD pages-len n
   FIELD root-len n
   FIELD source-len n      \ a copy's source's name, pages and root
   FIELD source-pages-len n
   FIELD source-root-len n
   FIELD leases ^VEC:vector<lease>
   FIELD pairs ^VEC:vector<pair>
   FIELD start n           \ mono-ns
   FIELD pins n            \ PINs, FETCHes and pages fetched
   FIELD fetches n
   FIELD fetched n
   FIELD commits n         \ COMMITs published and pages received
   FIELD received n
   FIELD conn-task ^n      \ the connection's task, which the writer wakes
   FIELD writer ^n         \ the writer task, NULL-PTR in none
   FIELD wstate n          \ the writer machine's state
   FIELD wcode n           \ the throw that ended the writer task, 0 for none
   FIELD wid n             \ the TURN's id
   FIELD wfirst n          \ the PAGES chunk handed over: its first page id
   FIELD wcount n          \ and its pages, at the buffer's start
   BUFFER gate TASK:FACILITY-BYTES
   \ Taken across every read and change of pairs, which both tasks make.
   BUFFER pin-gate TASK:FACILITY-BYTES
   BUFFER wbuf WRITER-BUF-BYTES
   BUFFER wrec COMMIT-BYTES      \ the COMMIT handed over: id, root record
;STRUCTURE

: NAME$ ( ^client -- str ) dup CLIENT-PATHS @ swap CLIENT-NAME-LEN @ >str ;
: STORE-AT ( ^client -- ^u8 ) CLIENT-PATHS @ NAME-CAP + ;
: PAGES-AT ( ^client -- ^u8 ) STORE-AT PATH-CAP + ;
: ROOT-AT ( ^client -- ^u8 ) PAGES-AT PATH-CAP + ;
: STORE$ ( ^client -- str ) dup STORE-AT swap CLIENT-STORE-LEN @ >str ;
: PAGES$ ( ^client -- str ) dup PAGES-AT swap CLIENT-PAGES-LEN @ >str ;
: STORE-ROOT$ ( ^client -- str ) dup ROOT-AT swap CLIENT-ROOT-LEN @ >str ;
: SOURCE-AT ( ^client -- ^u8 ) ROOT-AT PATH-CAP + ;
: SOURCE-STORE-AT ( ^client -- ^u8 ) SOURCE-AT NAME-CAP + ;
: SOURCE-PAGES-AT ( ^client -- ^u8 ) SOURCE-STORE-AT PATH-CAP + ;
: SOURCE-ROOT-AT ( ^client -- ^u8 ) SOURCE-PAGES-AT PATH-CAP + ;
: SOURCE$ ( ^client -- str ) dup SOURCE-AT swap CLIENT-SOURCE-LEN @ >str ;
: SOURCE-PAGES$ ( ^client -- str ) dup SOURCE-PAGES-AT swap CLIENT-SOURCE-PAGES-LEN @ >str ;
: SOURCE-ROOT$ ( ^client -- str ) dup SOURCE-ROOT-AT swap CLIENT-SOURCE-ROOT-LEN @ >str ;
: ENDS ( n ^client -- ) {: how:n c:^ :}
   how c CLIENT-ENDED ! ENDING c CLIENT-STATE ! ;

\ Ends the session as a protocol violation: E-SESSION stating the check.
: VIOLATION ( str -- ) {: check:str :} 0 check E-SESSION STATED-STOP ;
\ Ends the session for a failed transfer on the connection.
: LOST ( TCP4:errno str -- ) {: e:TCP4:errno what:str :}
   e TCP4:ERRNO>N what E-SESSION STATED-STOP ;

: SEND-GATE ( ^client -- ^n ) CLIENT-GATE span> drop CELL-VIEW ;
\ Runs body holding the connection's send gate, which every task sending
\ on it takes, so frames stay whole and in order; a halt waits for its
\ release, and only the connection's cuts a frame (TRANSMIT).
: SENDING ( R ^client [ R -- S ] -- S ) {: c:^ body :} c SEND-GATE body GATE-HELD ;
\ Whether the connection's task is halted while the session serves, which
\ ends the session (spec/DbServe.tla's Stop) at its next frame's start
\ (SERVE-FRAMES), if not before.
: STOPPED? ( ^client -- bool ) {: c:^ :}
   c CLIENT-STATE @ SERVING = c CLIENT-CONN-TASK @ TASK:HALT-REQUESTED? and ;
\ Under the send gate: bytes written on the connection in send slices
\ (TCP4:SEND-SLICE), a TASK:PAUSE after each that leaves bytes. A session
\ STOPPED? sends no more, the rest of a frame included, so its halt waits
\ for one slice, SEND-SLICE-MS at most, whether or not the client reads; and
\ as neither task sends after it, no later frame completes a cut one: the
\ client reads part of a frame, then the session's end.
: TRANSMIT ( str ^client -- ) {: bytes:str c:^ :}
   0 begin {: sent:n :}
      c STOPPED? if exit then
      c CLIENT-CONN @ bytes STR:DATA sent + bytes STR:LEN sent - >str TCP4:SEND-SLICE
      MATCH TCP4:slice-result
         moved OF BLEN>N sent + ENDOF
         empty OF sent ENDOF
         failed OF s" the connection's write failed" LOST ENDOF
      ;MATCH
      dup bytes STR:LEN >= if drop exit then
      TASK:PAUSE
   again ;
\ The frame of n body bytes at p sent.
: SEND-FROM ( ^u8 n ^client -- ) {: p:^u8 len:n c:^ :}
   c [: p len HEAD-BYTES + >str c TRANSMIT ;] SENDING ;
\ The frame of n body bytes at the buffer's start sent.
: SEND ( n ^client -- ) {: len:n c:^ :} c CLIENT-BUF @ len c SEND-FROM ;

\ Whether the session has nothing in flight on its writer: none or idle,
\ no TURN asked or held.
: QUIET? ( ^client -- bool )
   CLIENT-WSTATE atomic@ {: s:n :} s W-NONE = s W-IDLE = or ;
\ A wake at a frame's start that leaves the session serving, at debug: its
\ writer asks for or holds the turn.
: WOKEN-LINE ( ^client -- ) {: c:^ :}
   LOG:DEBUG s" served-store" LOG:LINE
   s" woken with a writer in flight, store " LOG:TEXT+ c NAME$ LOG:TEXT+
   s" : serving on" LOG:TEXT+ LOG:;LINE ;
\ Waits until a read of the connection will not wait: false. The wait is
\ AIO's, so it serves a halt (HTTP:STOP halts the task after WAKE-LIVE's
\ wake and its grace), and the halt unwinds into DB:SERVE's finally
\ (spec/DbServe.tla's Stop). At any wake, mid-frame included, once a throw
\ has ended the writer task (WRITER-FAIL's wake), that throw is thrown
\ (spec/DbServe.tla's SFail). At a wake of the task's queue that brings no
\ halt, a session at a frame's start (idle, no byte of it read) that is
\ QUIET? and whose stopping test answers true ends at the server's stop:
\ true. Any other wake waits again, one at a frame's start that is not
\ QUIET? logged (WOKEN-LINE), so a session with anything in flight keeps
\ HTTP:STOP's grace until the halt. TCP4:READ's wait, a poll(2) without
\ end, would serve no halt.
: AWAIT-READABLE ( bool ^client -- bool ) {: idle:bool c:^ :}
   begin
      c CLIENT-CONN @ TCP4:CONNECTION-FD AIO:READABLE TIME:FOREVER
      AIO:WAIT-READY-WAKE {: woke:bool :}
      MATCH AIO:readiness
         ready OF drop ENDOF
         timed-out OF ENDOF
         rejected OF {: e:n :}
            e s" the connection's wait for bytes failed" E-SESSION STATED-STOP
         ENDOF
      ;MATCH
      woke if
         c CLIENT-WCODE atomic@ {: wcode:n :}
         wcode 0<> if wcode throw then
      then
      woke idle and if
         c QUIET? if
            c CLIENT-STOPPING @ execute if BY-STOP c ENDS true exit then
         else c WOKEN-LINE then
      then
      woke 0=
   until false ;
\ One read into p from offset k up to len, waiting first while there is
\ nothing to read, idle as AWAIT-READABLE takes it: the new offset, -1 once
\ the session has ended, at the end of stream or the server's stop; the
\ writer task's throw, thrown at a wake of that wait once one has ended it.
: TAKE-SOME ( ^u8 n n bool ^client -- n ) {: p:^u8 k:n len:n idle:bool c:^ :}
   c CLIENT-CONN @ p k + len k - TCP4:TRANSFER-BYTES TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF BLEN>N k + ENDOF
      closed OF drop BY-STREAM c ENDS -1 ENDOF
      empty OF idle c AWAIT-READABLE if -1 else k then ENDOF
      failed OF s" the connection's read failed" LOST ENDOF
   ;MATCH ;
\ A frame's head partly read from the connection, at debug: n of its bytes,
\ the rest awaited with the session no longer at a frame's start.
: PARTLY-LINE ( n ^client -- ) {: k:n c:^ :}
   LOG:DEBUG s" served-store" LOG:LINE
   s" frame head partly read, store " LOG:TEXT+ c NAME$ LOG:TEXT+
   s" , " LOG:TEXT+ k LOG:INT+ s"  of " LOG:TEXT+ HEAD-BYTES LOG:INT+
   s"  bytes" LOG:TEXT+ LOG:;LINE ;
\ Fills n bytes at p from the early bytes, then the connection: true once
\ filled; false once the session has ended, at the end of stream or, when
\ idle (a frame's start) and no byte is read yet, at the server's stop. A
\ read that leaves a frame's head part read is logged (PARTLY-LINE).
: FILL ( ^u8 n bool ^client -- bool ) {: p:^u8 len:n idle:bool c:^ :}
   c CLIENT-EARLY-LEN @ c CLIENT-EARLY-AT @ - len min {: k:n :}
   c CLIENT-EARLY @ c CLIENT-EARLY-AT @ + p k BYTE-COPY
   k c CLIENT-EARLY-AT +!
   k begin dup len < while
      {: at:n :} p at len idle at 0= and c TAKE-SOME
      dup 0< if drop false exit then
      idle over at > and over len < and if dup c PARTLY-LINE then
   repeat drop true ;
\ FILL within a frame: false at the end of stream.
: RECEIVE ( ^u8 n ^client -- bool ) {: p:^u8 len:n c:^ :} p len false c FILL ;
\ The next frame's kind and body length; false once the session has ended,
\ at the end of stream or the server's stop.
: NEXT-HEAD ( ^client -- n n bool ) {: c:^ :}
   c CLIENT-BUF @ HEAD-BYTES true c FILL 0= if 0 0 false exit then
   c CLIENT-BUF @ c@ c CLIENT-BUF @ 1 + LE:U32@ true ;
\ The body read into the buffer, its length the one its kind takes; false
\ at the end of stream.
: BODY ( n n ^client -- bool ) {: len:n want:n c:^ :}
   len want <> if
      s" protocol violation: a frame's body is not its kind's length" VIOLATION
   then
   c CLIENT-BUF @ len c RECEIVE ;

: REASON$ ( n -- str ) {: reason:n :}
   reason MISMATCH-REASON = if s" mismatch" exit then
   reason MISSING-REASON = if s" missing" exit then
   reason EXISTS-REASON = if s" exists" exit then
   reason BUSY-REASON = if s" busy" exit then
   s" name" ;
: NUMBERS+ ( n n -- ) {: protocol:n version:n :}
   s" protocol " LOG:TEXT+ protocol LOG:INT+
   s"  version " LOG:TEXT+ version LOG:INT+ ;
: START-LINE ( ^client -- ) {: c:^ :}
   LOG:INFO s" served-store" LOG:LINE
   s" session start, store " LOG:TEXT+ c NAME$ LOG:TEXT+
   c CLIENT-OP @ COPY-OP = if s" , copied from " LOG:TEXT+ c SOURCE$ LOG:TEXT+ then
   s" , op " LOG:TEXT+ c CLIENT-OP @ LOG:INT+ s" , client " LOG:TEXT+
   c CLIENT-PROTOCOL @ c CLIENT-VERSION @ NUMBERS+ LOG:;LINE ;
\ A TURN read, at debug: the time a writer asked, before its wait.
: TURN-LINE ( ^client -- ) {: c:^ :}
   LOG:DEBUG s" served-store" LOG:LINE
   s" turn asked, store " LOG:TEXT+ c NAME$ LOG:TEXT+
   s" , id " LOG:TEXT+ c CLIENT-WID @ LOG:INT+ LOG:;LINE ;
: REFUSED-LINE ( ^client -- ) {: c:^ :}
   LOG:WARN s" served-store" LOG:LINE
   s" refused " LOG:TEXT+ c CLIENT-REFUSED @ REASON$ LOG:TEXT+
   s" , store " LOG:TEXT+ c NAME$ LOG:TEXT+ s" , client " LOG:TEXT+
   c CLIENT-PROTOCOL @ c CLIENT-VERSION @ NUMBERS+
   s" , server " LOG:TEXT+ PROTOCOL PAGE-VERSION NUMBERS+ LOG:;LINE ;
: WHY$ ( n ^client -- str ) {: code:n c:^ :}
   c CLIENT-WCODE @ 0<> if s" by a throw in the writer task" exit then
   code 0<> if s" by a throw" exit then
   c CLIENT-ENDED @ BY-STREAM = if s" by the client's end of stream" exit then
   c CLIENT-ENDED @ BY-HALT = if s" by a halt of its task" exit then
   c CLIENT-ENDED @ BY-STOP = if s" at the server's stop" exit then
   c CLIENT-REFUSED @ 0<> if s" by REFUSED" exit then
   c CLIENT-OP @ DROP-OP = if s" by WELCOME to a drop" exit then
   c CLIENT-OP @ COPY-OP = if s" by WELCOME to a copy" exit then
   s" by WELCOME to a create" ;
\ The session's end: its store, time, counts and why it ended, code the
\ throw that ended it and gc STOP-GC's.
: END-LINE ( n n ^client -- ) {: code:n gc:n c:^ :}
   code 0<> gc 0<> or c CLIENT-REFUSED @ 0<> or if LOG:WARN else LOG:INFO then
   s" served-store" LOG:LINE
   s" session end, store " LOG:TEXT+ c NAME$ LOG:TEXT+ s" , " LOG:TEXT+
   mono-ns c CLIENT-START @ - 1000000 / LOG:INT+ s"  ms, pins " LOG:TEXT+
   c CLIENT-PINS @ LOG:INT+ s" , fetches " LOG:TEXT+ c CLIENT-FETCHES @ LOG:INT+
   s" , pages fetched " LOG:TEXT+ c CLIENT-FETCHED @ LOG:INT+
   s" , commits " LOG:TEXT+ c CLIENT-COMMITS @ LOG:INT+
   s" , pages received " LOG:TEXT+ c CLIENT-RECEIVED @ LOG:INT+
   s" , ended " LOG:TEXT+ code c WHY$ LOG:TEXT+
   code 0<> if s" : " LOG:TEXT+ code LOG:CODE+ then
   gc 0<> if s" ; collector: " LOG:TEXT+ gc LOG:CODE+ then
   LOG:;LINE ;

\ REFUSED for reason sent, with the server's numbers; the session ends.
: REFUSE ( u8 ^client -- ) {: reason:u8 c:^ :}
   c CLIENT-BUF @ {: p:^u8 :}
   REFUSED-KIND 17 p HEAD!  reason p HEAD-BYTES + c!
   PROTOCOL p HEAD-BYTES 1 + + LE:U64!
   PAGE-VERSION p HEAD-BYTES 9 + + LE:U64!
   17 c SEND
   reason c CLIENT-REFUSED ! c REFUSED-LINE BY-ANSWER c ENDS ;
: WELCOME ( ^client -- ) {: c:^ :}
   WELCOME-KIND 0 c CLIENT-BUF @ HEAD! 0 c SEND ;

: NAME-CHAR? ( n -- bool ) {: ch:n :}
   ch [char] a >= ch [char] z <= and
   ch [char] 0 >= ch [char] 9 <= and or ch [char] - = or ;
\ Whether the name is 1 to 255 lowercase letters, digits and '-'.
: NAME? ( str -- bool ) {: s:str :}
   s STR:LEN 0= if false exit then
   true s STR:LEN 0 ?do s STR:DATA i + c@ NAME-CHAR? and loop ;
: JOINED ( str str ^u8 -- n ) PATH-CAP SPAN:MAKE FS:JOIN-PATH-INTO ;
\ The store's directory <dir>/<name>, its pages and its root.
: STORE-PATHS ( ^client -- ) {: c:^ :}
   [: c CLIENT-DIR @ c NAME$ c STORE-AT JOINED c CLIENT-STORE-LEN !
      c STORE$ s" pages" c PAGES-AT JOINED c CLIENT-PAGES-LEN !
      c STORE$ s" root" c ROOT-AT JOINED c CLIENT-ROOT-LEN ! ;] FILE-CALL ;
\ The store's directory opened, its descriptor kept in lock; false when it
\ is absent.
: OPEN-STORE ( ^client -- bool ) {: c:^ :}
   0 >FD [: drop c STORE$ FS-LOCK:OPEN-DIR ;] catch {: code:n :}
   code 0<> if
      drop FS:ERRNO FS:ENOENT = if false exit then code FILE-THROW
   then
   FD>N 1+ c CLIENT-LOCK ! true ;
\ The sessions of this process in their finally that hold their store's
\ flock, and the attaches and creates waiting for one of those releases,
\ each linked by its next; RELEASES-LOCK guards both lists and freed.
TYPED-VARIABLE RELEASING ^client SCRATCH-ONLY
TYPED-VARIABLE WAITING ^client SCRATCH-ONLY
TASK:FACILITY RELEASES-LOCK
: LISTED ( R [ R -- S ] -- S ) {: body :} RELEASES-LOCK body GATE-HELD ;
\ Under LISTED: c taken out of the list whose first is head, which holds
\ it: the list's new first.
: CUT ( ^client ^client -- ^client ) {: head:^ c:^ :}
   head c = if c CLIENT-NEXT @ exit then
   head begin dup CLIENT-NEXT @ c <> while CLIENT-NEXT @ repeat
   c CLIENT-NEXT @ swap CLIENT-NEXT !  head ;
\ Under LISTED: whether a session in RELEASING holds the store at c's
\ path, so one served from the same directory of stores.
: RELEASED-BY? ( ^client -- bool ) {: c:^ :}
   RELEASING @ begin dup NULL-PTR <> while
      dup STORE$ c STORE$ STR:= if drop true exit then
      CLIENT-NEXT @
   repeat drop false ;
\ What LOCK-STORE's try under LISTED found: the flock taken, held by a
\ session in its finally (c now in WAITING), or held otherwise.
0 constant LOCK-TAKEN
1 constant LOCK-RELEASING
2 constant LOCK-BUSY
\ Under LISTED, where UNLOCK closes a flock: the flock tried, and when held
\ by a session in RELEASING, c listed in WAITING.
: TRY-LOCK ( ^client -- n ) {: c:^ :}
   c CLIENT-LOCK @ 1- >FD ['] FS-LOCK:TRY FILE-CALL if
      1 c CLIENT-HELD !  LOCK-TAKEN exit
   then
   c RELEASED-BY? 0= if LOCK-BUSY exit then
   0 c CLIENT-FREED !  WAITING @ c CLIENT-NEXT !  c WAITING !  LOCK-RELEASING ;
\ Waits, serving a halt, until a release ends and frees c, which the
\ release takes out of WAITING; a halt before that takes it out itself.
: AWAIT-RELEASE ( ^client -- ) {: c:^ :}
   [: begin 0 TASK:HALT-UNWIND c CLIENT-FREED atomic@ 0= while TASK:WAIT repeat ;]
   [: [: c CLIENT-FREED @ 0= if WAITING @ c CUT WAITING ! then ;] LISTED ;]
   finally ;
\ A wait for a release of the store's flock, at debug, before it waits.
: RELEASE-WAIT-LINE ( ^client -- ) {: c:^ :}
   LOG:DEBUG s" served-store" LOG:LINE
   s" waiting for a release, store " LOG:TEXT+ c NAME$ LOG:TEXT+ LOG:;LINE ;
\ The store directory's flock taken: false while another session holds it
\ outside its finally, or another process. One this process's session
\ holds from its finally is waited for (AWAIT-RELEASE), each wait logged
\ (RELEASE-WAIT-LINE), then tried again.
: LOCK-STORE ( ^client -- bool ) {: c:^ :}
   begin [: c TRY-LOCK ;] LISTED dup LOCK-RELEASING = while
      drop c RELEASE-WAIT-LINE c AWAIT-RELEASE
   repeat LOCK-TAKEN = ;
\ c, when it holds its store's flock, listed in RELEASING: its finally has
\ started.
: RELEASING+ ( ^client -- ) {: c:^ :}
   c CLIENT-HELD @ 0= if exit then
   [: RELEASING @ c CLIENT-NEXT !  c RELEASING ! ;] LISTED ;
\ The store's flock released, then its directory closed: the close alone
\ would leave the flock to another descriptor of its open file description
\ (a starting child's copy). A failed release is left to the close, so this
\ answers nothing and its callers go on whatever the release answers.
: CLOSE-LOCK ( ^client -- ) {: c:^ :}
   [: c CLIENT-LOCK @ 1- >FD FS-LOCK:RELEASE ;] catch drop
   c CLIENT-LOCK @ 1- OS-FILE:CLOSE  0 c CLIENT-LOCK ! ;
\ The store's flock released and its directory closed (CLOSE-LOCK); under
\ the same hold of LISTED, c taken out of RELEASING and every waiting
\ attach freed, taken out of WAITING and woken, so one that found c listed
\ is woken. A waiter for another store's release tries its flock again and
\ waits again.
: UNLOCK ( ^client -- ) {: c:^ :}
   c CLIENT-LOCK @ 0= if exit then
   [: c CLOSE-LOCK
      c CLIENT-HELD @ 0<> if
         RELEASING @ c CUT RELEASING !  0 c CLIENT-HELD !
         WAITING @ begin dup NULL-PTR <> while
            1 over CLIENT-FREED atomic!  dup CLIENT-CONN-TASK @ TASK:WAKE
            CLIENT-NEXT @
         repeat drop
         NULL-PTR WAITING !
      then ;] LISTED ;

: MAKE-STORE-DIR ( ^client -- ) {: c:^ :}
   [: c STORE$ FS:MAKE-DIR ;] catch {: code:n :}
   code 0<> if FS:ERRNO FS:EEXIST <> if code FILE-THROW then then ;
\ What STORE-LOCKED found besides LOCK-TAKEN and LOCK-BUSY: no directory at
\ the store's path.
3 constant LOCK-MISSING
\ The store's directory, made first where make, opened and its flock taken
\ (LOCK-STORE): LOCK-TAKEN; LOCK-BUSY while another holds it; LOCK-MISSING
\ with no directory at its path. A directory a drop removed while this
\ opened it or waited for its flock, its link count 0, has its flock
\ released and is closed (CLOSE-LOCK), so another session that opened it
\ meets no flock left to a starting child's copy, finds the link count 0 in
\ turn and is not refused busy; it is unlisted (no waiter waits for this
\ session's flock outside its finally), and the path opened again: a
\ session holding a flock holds its path's directory, so no drop removes,
\ and no attach serves, a store made at the path since.
\ Where make, a path found absent is made again, as a drop may remove the
\ directory MAKE-STORE-DIR found before OPEN-STORE opens it, so a create
\ is never refused missing by a drop; only a symbolic link at the path
\ whose target is absent, which MAKE-STORE-DIR finds and OPEN-STORE does
\ not, answers LOCK-MISSING there.
: STORE-LOCKED ( bool ^client -- n ) {: make:bool c:^ :}
   begin
      make if c MAKE-STORE-DIR then
      c OPEN-STORE if
         c LOCK-STORE 0= if LOCK-BUSY exit then
         c CLIENT-LOCK @ 1- >FD ['] FS:FD-LINKS FILE-CALL 0<> if LOCK-TAKEN exit then
         c CLOSE-LOCK  0 c CLIENT-HELD !
      else
         make 0= if LOCK-MISSING exit then
         c STORE$ ['] FS:SYMLINK? FILE-CALL if LOCK-MISSING exit then
      then
   again ;
\ The REFUSED STORE-LOCKED's answer n gives, true; false for LOCK-TAKEN.
: LOCK-REFUSED? ( n ^client -- bool ) {: found:n c:^ :}
   found LOCK-MISSING = if MISSING-REASON c REFUSE true exit then
   found LOCK-BUSY = if BUSY-REASON c REFUSE true exit then
   false ;
\ attach: the store's directory locked, a database configured for its
\ pages and root and its collector started, WELCOME sent.
: SERVE-ATTACH ( ^client -- ) {: c:^ :}
   false c STORE-LOCKED c LOCK-REFUSED? if exit then
   c STORE-ROOT$ FS:EXISTS? 0= if MISSING-REASON c REFUSE exit then
   HEAP:ALLOCATOR [type] database ALLOC:NEW {: db:^database :}
   db c CLIENT-DB !
   c PAGES$ c STORE-ROOT$ db CONFIGURE
   db START-GC
   c WELCOME SERVING c CLIENT-STATE ! ;
\ CREATE-STORE's pages and root, in a handle of the session's own.
: MAKE-STORE ( ^client -- ) {: c:^ :}
   HEAP:ALLOCATOR HANDLE-BYTES ALLOC:BYTES drop {: h:^u8 :}
   [: h [: c PAGES$ c STORE-ROOT$ CREATE-STORE CLOSE ;] WITH-HANDLE ;]
   [: HEAP:ALLOCATOR h ALLOC:FREE ;] finally ;
\ dir/name removed, buf its path's scratch of PATH-CAP bytes.
: CLEAR-ENTRY ( str str ^u8 -- ) {: name:str dir:str buf:^u8 :}
   dir name buf JOINED {: n:n :}  buf n >str FS:REMOVE-TREE ;
\ Under the store directory's flock, its root absent: every entry in the
\ directory removed, the set SERVE-DROP's REMOVE-TREE removes (the pages,
\ a collection's pairs, the writer's lock file and any sibling an atomic
\ write cut short left, whatever a create, copy or drop cut short left),
\ then the directory synced. A store made there adopts no file of an
\ earlier one, which the writer's lock (ENSURE-LOCK) rejects as E-PATH.
: CLEAR-STORE ( ^client -- ) {: c:^ :}
   HEAP:ALLOCATOR PATH-CAP ALLOC:BYTES drop {: buf:^u8 :}
   [: c STORE$ [: c STORE$ buf CLEAR-ENTRY ;] ['] FS-LIST:EACH FILE-CALL ;]
   [: HEAP:ALLOCATOR buf ALLOC:FREE ;] finally
   [: c STORE$ FS:SYNC-DIR ;] s" the store's directory sync failed" DURABLE ;
\ create: the store's directory made where absent and locked; one with no
\ root, which a create, copy or drop cut short leaves, emptied under that
\ lock (CLEAR-STORE); its pages and root made and the caller's directory
\ synced, WELCOME sent.
: SERVE-CREATE ( ^client -- ) {: c:^ :}
   true c STORE-LOCKED c LOCK-REFUSED? if exit then
   c STORE-ROOT$ FS:EXISTS? if EXISTS-REASON c REFUSE exit then
   c CLEAR-STORE
   c MAKE-STORE
   [: c CLIENT-DIR @ FS:SYNC-DIR ;] s" the stores directory sync failed" DURABLE
   c WELCOME BY-ANSWER c ENDS ;
\ drop: the store's directory locked; its root removed and that removal
\ synced first, so a drop cut short leaves a directory no attach opens
\ (missing) and a create or drop of the name finishes; then the directory's
\ tree removed, the pages, the selector's pairs and any sibling an atomic
\ write cut short left with it, and the caller's directory synced, WELCOME
\ sent. A directory with no root, one a create or a drop cut short left,
\ is a store to drop: only a name with no directory is missing.
: SERVE-DROP ( ^client -- ) {: c:^ :}
   false c STORE-LOCKED c LOCK-REFUSED? if exit then
   c STORE-ROOT$ RETIRE-PATH
   [: c STORE$ FS:SYNC-DIR ;] s" the store's directory sync failed" DURABLE
   [: c STORE$ FS:REMOVE-TREE ;] FILE-CALL
   [: c CLIENT-DIR @ FS:SYNC-DIR ;] s" the stores directory sync failed" DURABLE
   c WELCOME BY-ANSWER c ENDS ;
\ A copy's source's directory, pages and root: <dir>/<source>/pages and
\ <dir>/<source>/root.
: SOURCE-JOIN ( ^client -- ) {: c:^ :}
   c CLIENT-DIR @ c SOURCE$ c SOURCE-STORE-AT JOINED {: n:n :}
   c SOURCE-STORE-AT n >str {: store:str :}
   store s" pages" c SOURCE-PAGES-AT JOINED c CLIENT-SOURCE-PAGES-LEN !
   store s" root" c SOURCE-ROOT-AT JOINED c CLIENT-SOURCE-ROOT-LEN ! ;
: SOURCE-PATHS ( ^client -- ) {: c:^ :} [: c SOURCE-JOIN ;] FILE-CALL ;
\ The pages a copy moves in one read and one write, 1 MiB.
2048 constant COPY-PAGES
\ In the source's handle, its pair open: the chunk of at most COPY-PAGES
\ pages from page first read through buf and written into f at the same
\ offset with pwrite, then a halt served, so Zen's stop ends a long copy,
\ leaving the target with no root; answers the next chunk's first page.
: COPY-CHUNK ( n fd ^u8 -- n ) {: first:n f:fd buf:^u8 :}
   COMMITTED-END @ first - 1+ COPY-PAGES min PAGE-BYTES * {: len:n :}
   DATA first OFFSET buf len PREAD-EXACT 0= if
      first s" the pages file ends before the committed end" PAGE-REASON E-CORRUPT REASON:STOP
   then
   f first OFFSET buf len >str PWRITE-EXACT
   0 TASK:HALT-UNWIND  first COPY-PAGES + ;
\ Pages [1..COMMITTED-END] copied into f a chunk at a time (COPY-CHUNK),
\ through a buffer of its own.
: COPY-INTO ( fd -- ) {: f:fd :}
   HEAP:ALLOCATOR COPY-PAGES PAGE-BYTES * ALLOC:BYTES drop {: buf:^u8 :}
   [: 1 begin dup COMMITTED-END @ <= while f buf COPY-CHUNK repeat drop ;]
   [: HEAP:ALLOCATOR buf ALLOC:FREE ;] finally ;
\ The target's pages file made with O_EXCL, the pinned pages copied into
\ it (COPY-INTO) and synced, and closed however that ends.
: WRITE-COPY ( ^client -- ) {: c:^ :}
   c PAGES$ CREATE-DATA {: f:fd :}
   [: f COPY-INTO  [: f FD:SYNC ;] s" the copy's pages sync failed" DURABLE ;]
   [: f FD>N OS-FILE:CLOSE ;] finally ;
\ In the source's handle, its pair open: the target's directory made where
\ absent and locked, so no attach or drop meets it half made; one with no
\ root, which a create, copy or drop cut short leaves, emptied under that
\ lock (CLEAR-STORE); the pinned pages copied (WRITE-COPY); the source's
\ root record published as the target's root, synced with its directory,
\ then the caller's directory synced. A copy cut short leaves a target
\ with no root, which no attach opens and a drop removes.
: COPY-PINNED ( ^client -- ) {: c:^ :}
   true c STORE-LOCKED c LOCK-REFUSED? if exit then
   c STORE-ROOT$ FS:EXISTS? if EXISTS-REASON c REFUSE exit then
   c CLEAR-STORE
   c WRITE-COPY
   c STORE-ROOT$ GENERATION @ COMMITTED-ROOT @ ROOT-RECORD$
   s" the copy's root publication failed" CREATE-DURABLE
   [: c CLIENT-DIR @ FS:SYNC-DIR ;] s" the stores directory sync failed" DURABLE ;
\ In st's active handle: the source's selected pair opened as a reader
\ opens it (OPEN-SELECTED-MODE), true. It takes no turn, so the source's
\ writer and collector run on, and its descriptor keeps a pair the
\ collector retires meanwhile. A source with no root, its directory absent
\ or left by a create or drop cut short, is refused missing: false.
: PIN-SOURCE ( ^session ^client -- bool ) {: st:^session c:^ :}
   [: st OPEN-SELECTED-MODE drop ;] catch {: code:n :}
   code 0= if true exit then
   c SOURCE-ROOT$ ABSENT? 0= if code throw then
   MISSING-REASON c REFUSE false ;
\ In st's handle: the source pinned (PIN-SOURCE), the copy made from it
\ (COPY-PINNED) and the pair closed however that ends.
: COPY-SESSION ( ^session ^client -- ) {: st:^session c:^ :}
   st SESSION-STORAGE @
   [: st c PIN-SOURCE if [: c COPY-PINNED ;] ['] CLOSE finally then ;]
   WITH-HANDLE ;
\ copy: the source pinned in a database of the session's own, configured
\ for its pages and root and freed however the copy ends (COPY-SESSION);
\ once the pin is released, WELCOME sent.
: SERVE-COPY ( ^client -- ) {: c:^ :}
   c SOURCE-PATHS
   HEAP:ALLOCATOR [type] database ALLOC:NEW {: db:^database :}
   c SOURCE-PAGES$ c SOURCE-ROOT$ db CONFIGURE
   [: db [: c COPY-SESSION ;] WITH-SESSION ;]
   [: db DROP-MAP HEAP:ALLOCATOR db ALLOC:DELETE ;] finally
   c CLIENT-STATE @ ENDING = if exit then
   c WELCOME BY-ANSWER c ENDS ;

\ HELLO's op and name, after its numbers, read into the session, the
\ name's bytes as its name; a copy's name as its source and its target's
\ name as its name, the store the session locks.
: HELLO@ ( n ^client -- ) {: len:n c:^ :}
   len HELLO-FIXED < len HELLO-MOST > or if
      s" protocol violation: HELLO's length is not its fields'" VIOLATION
   then
   c CLIENT-BUF @ {: p:^u8 :}
   p 16 + c@ c CLIENT-OP !  p 17 + c@ {: n:n :}
   c CLIENT-OP @ COPY-OP <> if
      len HELLO-FIXED n + <> if
         s" protocol violation: HELLO's length is not its fields'" VIOLATION
      then
      p HELLO-FIXED + c CLIENT-PATHS @ n BYTE-COPY n c CLIENT-NAME-LEN ! exit
   then
   len HELLO-FIXED n + 1+ < if
      s" protocol violation: HELLO's length is not its fields'" VIOLATION
   then
   p HELLO-FIXED + n + c@ {: m:n :}
   len HELLO-FIXED n + 1+ m + <> if
      s" protocol violation: HELLO's length is not its fields'" VIOLATION
   then
   p HELLO-FIXED + c SOURCE-AT n BYTE-COPY n c CLIENT-SOURCE-LEN !
   p HELLO-FIXED + n + 1+ c CLIENT-PATHS @ m BYTE-COPY m c CLIENT-NAME-LEN ! ;
: OP? ( ^client -- bool )
   CLIENT-OP @ {: op:n :}
   op ATTACH-OP = op CREATE-OP = or op DROP-OP = or op COPY-OP = or ;
\ Whether HELLO's names are store names: a copy's source's too.
: NAMES? ( ^client -- bool ) {: c:^ :}
   c NAME$ NAME? 0= if false exit then
   c CLIENT-OP @ COPY-OP <> if true exit then
   c SOURCE$ NAME? ;
\ greeting: HELLO read and answered. Its numbers, its first 16 bytes, are
\ compared before any other check, so a HELLO of a protocol it does not
\ take, of whatever length, is refused as a mismatch; its body is read whole
\ where the buffer holds it, so the session's close finds no unread byte and
\ its REFUSED reaches the client.
: GREET ( ^client -- ) {: c:^ :}
   c NEXT-HEAD 0= if 2drop exit then {: kind:n len:n :}
   kind HELLO-KIND <> if s" protocol violation: the first frame is not HELLO" VIOLATION then
   len 16 < if s" protocol violation: HELLO's length is not its fields'" VIOLATION then
   c CLIENT-BUF @ len CLIENT-BUF-BYTES min c RECEIVE 0= if exit then
   c CLIENT-BUF @ {: p:^u8 :}
   p LE:U64@ c CLIENT-PROTOCOL !  p 8 + LE:U64@ c CLIENT-VERSION !
   c CLIENT-PROTOCOL @ PROTOCOL <> c CLIENT-VERSION @ PAGE-VERSION <> or if
      MISMATCH-REASON c REFUSE exit
   then
   len c HELLO@ c START-LINE
   c OP? 0= if s" protocol violation: HELLO names an op this server does not serve" VIOLATION then
   c NAMES? 0= if NAME-REASON c REFUSE exit then
   c STORE-PATHS
   c CLIENT-OP @ {: op:n :}
   op ATTACH-OP = if c SERVE-ATTACH exit then
   op CREATE-OP = if c SERVE-CREATE exit then
   op COPY-OP = if c SERVE-COPY exit then
   c SERVE-DROP ;

\ The index of the lease with request id n, -1 for none.
: LEASE-INDEX ( n ^client -- n ) {: id:n c:^ :}
   -1 c CLIENT-LEASES @ VEC:COUNT 0 ?do
      c CLIENT-LEASES @ i VEC:AT LEASE-ID @ id = if drop i leave then
   loop ;
\ The index of the pair at token n, -1 for none.
: PAIR-INDEX ( n ^client -- n ) {: token:n c:^ :}
   -1 c CLIENT-PAIRS @ VEC:COUNT 0 ?do
      c CLIENT-PAIRS @ i VEC:AT PAIR-TOKEN @ token = if drop i leave then
   loop ;
\ The record at index i removed, the last moved into its place.
: CUT-LEASE ( n ^client -- ) {: i:n c:^ :}
   c CLIENT-LEASES @ {: v:^VEC:vector<lease> :}
   v v VEC:COUNT 1- VEC:AT @ v i VEC:AT !  v v VEC:COUNT 1- VEC:RESIZE-N ;
: CUT-PAIR ( n ^client -- ) {: i:n c:^ :}
   c CLIENT-PAIRS @ {: v:^VEC:vector<pair> :}
   v v VEC:COUNT 1- VEC:AT @ v i VEC:AT !  v v VEC:COUNT 1- VEC:RESIZE-N ;
: PIN-GATE ( ^client -- ^n ) CLIENT-PIN-GATE span> drop CELL-VIEW ;
\ Runs body holding the session's pin gate, which the connection and the
\ writer task take across every read and change of its pairs; a halt waits
\ for its release.
: PINNING ( R ^client [ R -- S ] -- S ) {: c:^ body :} c PIN-GATE body GATE-HELD ;
\ Under the pin gate, in the handle the pair at token is open in: its
\ record, made on its first lease with the descriptor make answers, one of
\ the session's own, takes one more lease and the handle's end where that
\ is larger.
: HOLD-PAIR ( [ -- n ] n ^client -- ) {: make token:n c:^ :}
   token c PAIR-INDEX {: i:n :}
   c CLIENT-PAIRS @ {: v:^VEC:vector<pair> :}
   i 0 < if
      v v VEC:COUNT 1+ VEC:RESERVE-N
      make execute {: f:n :}
      v VEC:PUSH {: p:^pair :}
      token p PAIR-TOKEN ! f p PAIR-FD ! COMMITTED-END @ p PAIR-END !
      1 p PAIR-LEASES ! exit
   then
   v i VEC:AT {: p:^pair :}
   p PAIR-END @ COMMITTED-END @ max p PAIR-END !  1 p PAIR-LEASES +! ;
\ Under the pin gate: one lease of the pair at token given back, its
\ descriptor closed with its last.
: DROP-PAIR ( n ^client -- ) {: token:n c:^ :}
   token c PAIR-INDEX {: j:n :}
   c CLIENT-PAIRS @ j VEC:AT {: p:^pair :}
   -1 p PAIR-LEASES +!
   p PAIR-LEASES @ 0= if p PAIR-FD @ OS-FILE:CLOSE j c CUT-PAIR then ;
\ In the active handle: the session's selected pair opened and held, with
\ a duplicate of the handle's unlocked descriptor, its root record copied
\ to PINNED's place in the buffer; answers its token.
: PIN-OPEN ( ^session ^client -- n ) {: st:^session c:^ :}
   st OPEN-SELECTED-MODE {: token:n :}
   [: c [: [: DATA FD:DUPLICATE FD>N ;] token c HOLD-PAIR ;] PINNING
      GENERATION @ COMMITTED-ROOT @ ROOT-RECORD$ STR:DATA
      c CLIENT-BUF @ HEAD-BYTES 16 + + ROOT-BYTES BYTE-COPY ;]
   ['] CLOSE finally token ;
\ PIN: the selected pair opened in st's handle and held for id, PINNED sent.
: SERVE-PIN ( ^session ^client -- ) {: st:^session c:^ :}
   c CLIENT-BUF @ LE:U64@ {: id:n :}
   id c LEASE-INDEX 0 < 0= if
      s" protocol violation: PIN repeats the id of a pin it holds" VIOLATION
   then
   c CLIENT-LEASES @ dup VEC:COUNT 1+ VEC:RESERVE-N
   st SESSION-STORAGE @ [: st c PIN-OPEN ;] WITH-HANDLE {: token:n :}
   c CLIENT-LEASES @ VEC:PUSH {: l:^lease :}
   id l LEASE-ID ! token l LEASE-TOKEN ! 1 c CLIENT-PINS +!
   c CLIENT-BUF @ {: p:^u8 :}
   PINNED-KIND 16 ROOT-BYTES + p HEAD!
   id p HEAD-BYTES + LE:U64! token p HEAD-BYTES 8 + + LE:U64!
   16 ROOT-BYTES + c SEND ;
\ UNPIN: the lease gone, its pair's descriptor closed with its last lease.
: SERVE-UNPIN ( ^client -- ) {: c:^ :}
   c CLIENT-BUF @ LE:U64@ c LEASE-INDEX {: i:n :}
   i 0 < if s" protocol violation: UNPIN names an id no pin holds" VIOLATION then
   c CLIENT-LEASES @ i VEC:AT LEASE-TOKEN @ {: token:n :}
   i c CUT-LEASE
   c [: token c DROP-PAIR ;] PINNING ;
\ FETCHED for id under the send gate: count slots, at most FETCH-PAGES, of
\ descriptor f from slot first, read with pread into the buffer after the
\ frame's head and written with it.
: STREAM ( n n n n ^client -- ) {: id:n f:n first:n count:n c:^ :}
   c CLIENT-BUF @ {: p:^u8 :}
   FETCHED-KIND count PAGE-BYTES * 8 + p HEAD!  id p HEAD-BYTES + LE:U64!
   f >FD first OFFSET p HEAD-BYTES 8 + + count PAGE-BYTES * PREAD-EXACT 0= if
      first PAGE-OPEN c STORE-ROOT$ REASON:APPEND
      s" the pinned pages file ends before the pages to fetch" CHECK+
      E-CORRUPT REASON:STOP
   then
   p HEAD-BYTES 8 + count PAGE-BYTES * + >str c TRANSMIT ;
\ Under the pin gate: the descriptor of the pair at token, held for one
\ more lease while it streams, once the FETCH of count slots from first
\ passes its checks.
: FETCH-HOLD ( n n n ^client -- n ) {: token:n first:n count:n c:^ :}
   token c PAIR-INDEX {: i:n :}
   i 0 < if s" protocol violation: FETCH names a token no pin holds" VIOLATION then
   c CLIENT-PAIRS @ i VEC:AT {: pr:^pair :}
   first 1 < count 1 < or count FETCH-PAGES > or if
      s" protocol violation: FETCH asks for no slot, or more than FETCH-PAGES slots" VIOLATION
   then
   first pr PAIR-END @ > first count + 1- pr PAIR-END @ > or if
      s" protocol violation: FETCH reaches past the end its pins gave" VIOLATION
   then
   1 pr PAIR-LEASES +! pr PAIR-FD @ ;
\ FETCH: only of a pinned token's pages, up to the largest end its pins
\ gave; the pair is held across the stream, so the writer task's removal
\ of its pin cannot close the descriptor read.
: SERVE-FETCH ( ^client -- ) {: c:^ :}
   c CLIENT-BUF @ {: p:^u8 :}
   p LE:U64@ p 8 + LE:U64@ p 16 + LE:U64@ p 24 + LE:U64@
   {: id:n token:n first:n count:n :}
   c [: token first count c FETCH-HOLD ;] PINNING {: f:n :}
   [: c [: id f first count c STREAM ;] SENDING ;]
   [: c [: token c DROP-PAIR ;] PINNING ;] finally
   1 c CLIENT-FETCHES +! count c CLIENT-FETCHED +! ;

\ ---- the writer machine (see its table above) ----
: WSTATE@ ( ^client -- n ) CLIENT-WSTATE atomic@ ;
: WSTATE! ( n ^client -- ) CLIENT-WSTATE atomic! ;
: WBUF ( ^client -- ^u8 ) CLIENT-WBUF span> drop ;
: WREC ( ^client -- ^u8 ) CLIENT-WREC span> drop ;
\ Waits, serving a halt, while the writer's state is s: the other task
\ moves it and wakes this one.
: AWAIT-NOT ( n ^client -- ) {: s:n c:^ :}
   begin 0 TASK:HALT-UNWIND c WSTATE@ s = while TASK:WAIT repeat ;
\ The writer task's step to state s, the connection woken.
: TO-CONN ( n ^client -- ) {: s:n c:^ :}
   s c WSTATE! c CLIENT-CONN-TASK @ TASK:WAKE ;
\ The connection's step from state from to state to, the task woken; false
\ when the task has gone first.
: HAND ( n n ^client -- bool ) {: from:n to:n c:^ :}
   from to c CLIENT-WSTATE atomic-cas from = dup if c CLIENT-WRITER @ TASK:WAKE then ;
\ Throws the writer task's throw, once one has ended it: the session ends.
: THREW ( ^client -- ) CLIENT-WCODE atomic@ {: code:n :} code 0<> if code throw then ;

\ A throw in the writer task: its code kept, then the connection's task
\ woken on its queue (TASK:QUEUE-WAKE), whose read throws it at that wake
\ (AWAIT-READABLE) and whose frame loop at its next frame (SERVE-FRAMES),
\ and the throw logged; only the first is kept. The socket stays up:
\ RELEASE shuts it down after RELEASING+, so a client that has seen the end
\ and attaches again at once finds the session listed. Its halts are
\ deferred, so a cancel's halt cuts none of it.
: WRITER-FAIL ( n ^client -- ) {: code:n c:^ :}
   c CLIENT-WCODE atomic@ 0<> if exit then
   TASK:DEFER-ENTER
   [: code c CLIENT-WCODE atomic!
      c CLIENT-CONN-TASK @ TASK:QUEUE-WAKE
      LOG:WARN s" served-store" LOG:LINE
      s" writer task ended, store " LOG:TEXT+ c NAME$ LOG:TEXT+ s" : " LOG:TEXT+
      code LOG:CODE+ LOG:;LINE ;]
   [: TASK:DEFER-LEAVE ;] finally ;

\ Runs body, a check that throws E-CORRUPT for a page that fails it: that
\ throw becomes the protocol violation stating check; any other is thrown.
: CHECKED ( [ -- ] str -- ) {: body check:str :}
   body catch {: code:n :}
   code E-CORRUPT = if check VIOLATION then
   code 0<> if code throw then ;
\ paging, in the writer's handle: TX-BEGIN when TX = 0; the chunk at the
\ buffer's start, from the slot after WORK-END, passing SEALED at its ids
\ (SEALED-PAGES) unless it is of bodies, each checked when it is read; the
\ chunk written there with pwrite, WORK-END advanced.
: TAKE-PAGES ( ^client -- ) {: c:^ :}
   TX @ 0= if TX-BEGIN then
   c CLIENT-WFIRST @ {: first:n :}
   first abs WORK-END @ 1+ <> if
      s" protocol violation: PAGES does not start at the page after the last one sent" VIOLATION
   then
   c CLIENT-WCOUNT @ {: k:n :}  c CLIENT-BUF @ {: p:^u8 :}
   WORK-END @ k + MAX-PAGES > if 0 s" a store holds at most MAX-PAGES pages" STORE-FAULT then
   first 0 > if
      [: first p k SEALED-PAGES ;]
      s" protocol violation: a page PAGES sent fails SEALED at its id" CHECKED
   then
   DATA WORK-END @ PAGE-BYTES * p k PAGE-BYTES * >str PWRITE-EXACT
   k WORK-END +!  k STAT-PAGE-WRITES STAT+  k PAGE-BYTES * STAT-WRITE-BYTES STAT+ ;
\ committing, in the writer's handle: the record at p, ROOT-BYTES long by
\ its frame, has ROOT-MAGIC, a root version this engine reads and its
\ checksum; names the store's tree, the next generation, and a root that is
\ the last page PAGES sent and above COMMITTED-END; and that root page
\ passes READ-PAGE's cold checks. Answers its root version and root.
: COMMIT-CHECKS ( ^u8 -- n n ) {: r:^u8 :}
   TX @ 0= if s" protocol violation: COMMIT with no PAGES since the turn or the last commit" VIOLATION then
   r LE:U64@ ROOT-MAGIC <> if s" protocol violation: COMMIT's record has no ROOT-MAGIC" VIOLATION then
   r 8 + LE:U64@ {: version:n :}
   version FORM? 0= if
      s" protocol violation: COMMIT's record is of a root version this engine does not read" VIOLATION
   then
   r ROOT-BYTES 8 - CHECKSUM r ROOT-BYTES 8 - + LE:U64@ <> if
      s" protocol violation: COMMIT's record fails its checksum" VIOLATION
   then
   r 16 + LE:U64@ TREE-ID @ <> if s" protocol violation: COMMIT's record names another tree" VIOLATION then
   r 24 + LE:U64@ GENERATION @ 1+ <> if
      s" protocol violation: COMMIT's generation is not the store's next" VIOLATION
   then
   r 32 + LE:U64@ {: root:n :}
   root WORK-END @ <> root COMMITTED-END @ <= or if
      s" protocol violation: COMMIT's root is not the last page PAGES sent" VIOLATION
   then
   [: root WORK-END @ 0 FRAME READ-PAGE ;]
   s" protocol violation: COMMIT's root page fails READ-PAGE's checks" CHECKED
   version root ;
\ Under the pin gate: the pair at token's end raised to COMMITTED-END.
: RAISE-END ( n ^client -- ) {: token:n c:^ :}
   c CLIENT-PAIRS @ token c PAIR-INDEX VEC:AT {: p:^pair :}
   p PAIR-END @ COMMITTED-END @ max p PAIR-END ! ;
\ committing: the record checked, WORK-ROOT and ROOT-VERSION set and COMMIT
\ run; the pin of token raised to the new end; holding stored, then
\ COMMITTED sent with the new generation.
: TAKE-COMMIT ( n ^client -- ) {: token:n c:^ :}
   c WREC {: r:^u8 :}
   r 8 + COMMIT-CHECKS {: version:n root:n :}
   version ROOT-VERSION ! root WORK-ROOT ! COMMIT
   c [: token c RAISE-END ;] PINNING
   1 c CLIENT-COMMITS +!
   W-HOLDING c WSTATE!
   c WBUF {: p:^u8 :}
   COMMITTED-KIND 16 p HEAD!
   r LE:U64@ p HEAD-BYTES + LE:U64!  GENERATION @ p HEAD-BYTES 8 + + LE:U64!
   p 16 c SEND-FROM ;
\ holding, the pair at token pinned: holding stored, then GRANTED sent; each
\ request handed over taken until END, then TX-ABORT when TX = 1.
: SERVE-WRITES ( n ^client -- ) {: token:n c:^ :}
   W-HOLDING c WSTATE!
   c WBUF {: p:^u8 :}
   GRANTED-KIND 16 ROOT-BYTES + p HEAD!
   c CLIENT-WID @ p HEAD-BYTES + LE:U64!  token p HEAD-BYTES 8 + + LE:U64!
   GENERATION @ COMMITTED-ROOT @ ROOT-RECORD$ STR:DATA
   p HEAD-BYTES 16 + + ROOT-BYTES BYTE-COPY
   p 16 ROOT-BYTES + c SEND-FROM
   begin
      W-HOLDING c AWAIT-NOT
      c WSTATE@ {: s:n :}
      s W-ENDING <>
   while
      s W-PAGING = if c TAKE-PAGES W-HOLDING c TO-CONN else token c TAKE-COMMIT then
   repeat
   TX @ 1 = if TX-ABORT then ;
\ The selected pair, re-read from the selector, pinned for the TURN's id
\ until the writes end, however they end; a pair no pin holds yet is held
\ with a read-only descriptor of its pages file opened apart from the
\ writer's locked one, safe under the turn and the writer lock.
: PINNED-WRITES ( ^session ^client -- ) {: st:^session c:^ :}
   st DB-ROOT SELECTED {: token:n :}
   c [: [: token st DB-SLOT drop OPEN-READ-FD FD>N ;] token c HOLD-PAIR ;] PINNING
   [: token c SERVE-WRITES ;] [: c [: token c DROP-PAIR ;] PINNING ;] finally ;
\ DB:WRITE's body, the turn and the writer lock held and the selected pair
\ open in the active handle. A throw ends the session (WRITER-FAIL) before
\ WITH-TURN gives the turn back.
: HOLD ( ^session ^client -- ) {: st:^session c:^ :}
   [: st c PINNED-WRITES ;] catch {: code:n :}
   code 0<> if code c WRITER-FAIL code throw then ;
\ The writer task's loop in its session: idle until a TURN, then DB:WRITE
\ until END, then idle again, the connection woken.
: WRITE-LOOP ( ^client ^session -- ) {: c:^ st:^session :}
   begin
      W-IDLE c AWAIT-NOT
      st [: st c HOLD ;] WRITE
      W-IDLE c TO-CONN
   again ;
: WRITES ( ^client -- ) {: c:^ :}
   c CLIENT-DB @ [: c swap WRITE-LOOP ;] WITH-SESSION ;
\ The writer task: a throw, a halt never, ends the session (WRITER-FAIL),
\ then gone, the connection woken.
: WRITER-TASK ( ^client -- ) {: c:^ :}
   0 TASK:RETURN
   [: c WRITES ;] catch {: code:n :}
   code 0<> if code c WRITER-FAIL W-GONE c TO-CONN then ;
\ none: the writer task made and started, in waiting.
: START-WRITER ( ^client -- ) {: c:^ :}
   1048576 TASK:NEW {: task:^n :}
   task c CLIENT-WRITER !  W-WAITING c WSTATE!
   [: c ['] WRITER-TASK task TASK:ACTIVATE-WITH ;] catch {: code:n :}
   code 0<> if
      NULL-PTR c CLIENT-WRITER !  W-NONE c WSTATE!  task TASK:KILL  task TASK:FREE
      code throw
   then ;
\ The writer task halted, joined and freed: none.
: STOP-WRITER ( ^client -- ) {: c:^ :}
   c CLIENT-WRITER @ {: task:^n :}
   task NULL-PTR = if exit then
   task TASK:HALT
   task TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH
   task TASK:FREE  NULL-PTR c CLIENT-WRITER !  W-NONE c WSTATE! ;
\ Ends the session for a frame the writer's state s does not take: the
\ writer task's throw when one has ended it, else the violation stating
\ check.
: UNTAKEN ( str ^client -- ) {: check:str c:^ :} c THREW check VIOLATION ;

\ TURN: the writer task started, or the idle one handed the TURN's id.
: SERVE-TURN ( ^client -- ) {: c:^ :}
   c WSTATE@ {: s:n :}
   s W-NONE <> s W-IDLE <> and if
      s" protocol violation: TURN while the session's writer asks for or holds the turn" c UNTAKEN
   then
   c CLIENT-BUF @ LE:U64@ c CLIENT-WID !  c TURN-LINE
   s W-NONE = if c START-WRITER exit then
   W-IDLE W-WAITING c HAND 0= if c THREW then ;
\ PAGES: its slots read into the buffer and handed to the holding writer
\ task, the connection waiting until they are written or the task has gone.
: SERVE-PAGES ( n ^client -- ) {: len:n c:^ :}
   len 8 - PAGE-BYTES / {: count:n :}
   count 1 < count CHUNK-PAGES > or len count PAGE-BYTES * 8 + <> or if
      s" protocol violation: PAGES is not a first slot and 1 to CHUNK-PAGES slots" VIOLATION
   then
   c WSTATE@ W-HOLDING <> if
      s" protocol violation: PAGES while the session's writer does not hold the turn" c UNTAKEN
   then
   c CLIENT-BUF @ 8 c RECEIVE 0= if exit then
   c CLIENT-BUF @ LE:U64@ c CLIENT-WFIRST !  count c CLIENT-WCOUNT !
   c CLIENT-BUF @ count PAGE-BYTES * c RECEIVE 0= if exit then
   W-HOLDING W-PAGING c HAND 0= if c THREW then
   W-PAGING c AWAIT-NOT  c THREW
   count c CLIENT-RECEIVED +! ;
\ COMMIT: its id and record handed to the holding writer task.
: SERVE-COMMIT ( ^client -- ) {: c:^ :}
   c WSTATE@ W-HOLDING <> if
      s" protocol violation: COMMIT while the session's writer does not hold the turn" c UNTAKEN
   then
   c CLIENT-BUF @ c WREC COMMIT-BYTES BYTE-COPY
   W-HOLDING W-COMMITTING c HAND 0= if c THREW then ;
\ END: a waiting writer task, or one gone, halted, joined and freed; a
\ holding one handed END, the connection waiting until it has given the
\ turn back or gone.
: SERVE-END ( ^client -- ) {: c:^ :}
   c WSTATE@ {: s:n :}
   s W-WAITING = s W-GONE = or if c STOP-WRITER exit then
   s W-HOLDING <> if s" protocol violation: END with no TURN asked or held" c UNTAKEN then
   W-HOLDING W-ENDING c HAND if W-ENDING c AWAIT-NOT else c STOP-WRITER then ;
: UNSERVED ( n -- ) {: kind:n :}
   REASON:OPEN s" protocol violation: a frame of kind " REASON:APPEND
   kind FMT:INT$ REASON:APPEND s"  while the session serves" REASON:APPEND
   E-SESSION REASON:STOP ;
\ serving: one frame read and answered, or handed to the writer task. Once
\ a throw has ended the writer task, only END is served (as a cancel).
: SERVE-FRAME ( ^session ^client -- ) {: st:^session c:^ :}
   c NEXT-HEAD 0= if 2drop exit then {: kind:n len:n :}
   kind END-KIND <> if c THREW then
   kind PIN-KIND = if len 8 c BODY if st c SERVE-PIN then exit then
   kind UNPIN-KIND = if len 8 c BODY if c SERVE-UNPIN then exit then
   kind FETCH-KIND = if len 32 c BODY if c SERVE-FETCH then exit then
   kind TURN-KIND = if len 8 c BODY if c SERVE-TURN then exit then
   kind PAGES-KIND = if len c SERVE-PAGES exit then
   kind COMMIT-KIND = if len COMMIT-BYTES c BODY if c SERVE-COMMIT then exit then
   kind END-KIND = if len 0 c BODY if c SERVE-END then exit then
   kind UNSERVED ;
\ At a frame's start, after HELLO or a frame served: a session QUIET?
\ whose stopping test answers true ends at the server's stop, as at
\ AWAIT-READABLE's wake. A stop's wake that AIO:WAIT-READY-WAKE took in the
\ pass that found a frame's bytes, or one taken while a frame was partly
\ read, is seen here.
: ASK-STOP ( ^client -- ) {: c:^ :}
   c CLIENT-STATE @ SERVING = c QUIET? and 0= if exit then
   c CLIENT-STOPPING @ execute if BY-STOP c ENDS then ;
\ Frames served until the session ends, a halt of its task served before
\ each, as TRANSMIT may have cut the last answer; a throw that ended the
\ writer task ends it too, thrown here at a frame's start or by the read
\ at WRITER-FAIL's wake (AWAIT-READABLE).
: SERVE-FRAMES ( ^session ^client -- ) {: st:^session c:^ :}
   begin 0 TASK:HALT-UNWIND c ASK-STOP c CLIENT-STATE @ SERVING = while
      c THREW st c SERVE-FRAME
   repeat
   c THREW ;
: PARTS ( ^client -- ) {: c:^ :}
   TASK:SELF c CLIENT-CONN-TASK !
   c PIN-GATE TASK:FACILITY-INIT
   c SEND-GATE TASK:FACILITY-INIT
   HEAP:ALLOCATOR CLIENT-BUF-BYTES ALLOC:BYTES drop c CLIENT-BUF !
   HEAP:ALLOCATOR PATHS-BYTES ALLOC:BYTES drop c CLIENT-PATHS !
   HEAP:ALLOCATOR 0 [type] lease VEC:NEW c CLIENT-LEASES !
   HEAP:ALLOCATOR 0 [type] pair VEC:NEW c CLIENT-PAIRS ! ;
\ The session machine from greeting: the 101 and HELLO answered, then, for
\ an attach, frames served in a session of the database's until it ends.
: SESSION ( ^client -- ) {: c:^ :}
   c PARTS
   c [: S\" HTTP/1.1 101 Switching Protocols\r\nUpgrade: habu-db\r\nConnection: Upgrade\r\n\r\n"
      c TRANSMIT ;] SENDING
   c GREET
   c CLIENT-STATE @ SERVING = if
      c CLIENT-DB @ [: c SERVE-FRAMES ;] WITH-SESSION
   then ;
: CLOSE-PAIRS ( ^client -- ) {: c:^ :}
   c CLIENT-PAIRS @ {: v:^VEC:vector<pair> :}
   v NULL-PTR = if exit then
   v VEC:COUNT 0 ?do v i VEC:AT PAIR-FD @ OS-FILE:CLOSE loop
   v VEC:DELETE ;
\ STOP-GC's code, the database's map dropped and the database freed.
: FREE-DB ( ^client -- n ) {: c:^ :}
   c CLIENT-DB @ {: db:^database :}
   db NULL-PTR = if 0 exit then
   [: db STOP-GC ;] catch {: gc:n :}
   db DROP-MAP HEAP:ALLOCATOR db ALLOC:DELETE gc ;
\ The finally's steps, in order: the session listed in RELEASING when it
\ holds its store's flock (RELEASING+); the socket shut down, so a task
\ sending on it, and the client, see the end (spec/DbServe.tla's Stop; at
\ the client's end of stream, SEof, a DETACH or CREATE-SERVED that awaits
\ the server's end), so a client that has seen it finds the session listed
\ if it attaches again at once; the writer task halted
\ and joined (FinJoin), which gives back the turn (AWAIT's ABANDON or
\ WITH-TURN's give back), the writer lock and its pin, after an fsync in
\ flight; every pair's descriptor closed (FinClose); the collector stopped
\ (FinGC), whose halt ends a running copy at its next page, and the
\ database freed, so a drop or an attach the release lets in meets no copy
\ in the store's directory; the store's lock closed, the session taken out
\ of RELEASING and the attaches waiting for it woken (UNLOCK, run however
\ the steps before it end); the connection closed; the end logged, code the
\ throw that ended the session, the writer task's when one ended it.
: RELEASE ( n ^client -- ) {: code:n c:^ :}
   c RELEASING+
   [: c CLIENT-CONN @ TCP4:BOTH TCP4:SHUTDOWN drop
      c STOP-WRITER
      c CLOSE-PAIRS
      c FREE-DB ;] [: c UNLOCK ;] finally {: gc:n :}
   c CLIENT-CONN @ TCP4:CLOSE drop
   c CLIENT-WCODE @ 0<> if c CLIENT-WCODE @ else code then gc c END-LINE ;
: FREE-CLIENT ( ^client -- ) {: c:^ :}
   c CLIENT-LEASES @ VEC:DELETE
   HEAP:ALLOCATOR c CLIENT-BUF @ ALLOC:FREE
   HEAP:ALLOCATOR c CLIENT-PATHS @ ALLOC:FREE
   HEAP:ALLOCATOR c ALLOC:DELETE ;
\ DB:SERVE's finally, its halts deferred so a halt cuts none of its steps:
\ a halted session that had not ended ends BY-HALT, and RELEASE lists it
\ as releasing and shuts its socket down first, as at Stop.
: SETTLE ( ^client -- ) {: c:^ :}
   TASK:DEFER-ENTER
   c CLIENT-ENDED @ 0= TASK:HALTED? and if BY-HALT c CLIENT-ENDED ! then
   [: c CLIENT-CODE @ c RELEASE ;]
   [: [: c FREE-CLIENT ;] [: TASK:DEFER-LEAVE ;] finally ;] finally ;

public
\ Serves one client's session of the stores in dir, each a directory
\ <dir>/<name> holding its pages and root, on the connection the caller's
\ HTTP handler took (HTTP:TAKE-OVER), inside that handler: early is the
\ bytes it read past the request, valid only until the handler ends.
\ stopping answers whether the server's stop has come (Zen passes
\ HTTP:STOPPING?); a wake of the task (HTTP:STOP's WAKE-LIVE) that finds it
\ true while the session waits at a frame's start with no TURN asked or
\ held ends the session normally, without waiting out the stop's grace.
\ Writes the 101, runs the session machine to its end, logged with tag
\ served-store, and closes the connection; it throws only a failed
\ allocation of the session's record, after closing the connection.
: SERVE ( TCP4:connection str str [ -- bool ] -- )
   {: conn:TCP4:connection early:str dir:str stopping :}
   NULL-PTR [: drop HEAP:ALLOCATOR [type] client ALLOC:NEW ;] catch {: code:n :}
   code 0<> if drop conn TCP4:CLOSE drop code throw then
   {: c:^client :}
   conn c CLIENT-CONN ! early STR:DATA c CLIENT-EARLY !
   early STR:LEN c CLIENT-EARLY-LEN ! dir c CLIENT-DIR ! mono-ns c CLIENT-START !
   stopping c CLIENT-STOPPING !
   \ The catch keeps SESSION's throw for SETTLE; a halt passes it, and the
   \ finally runs SETTLE on a return, a throw and a halt alike.
   [: [: c SESSION ;] catch c CLIENT-CODE ! ;] [: c SETTLE ;] finally ;

\ ---- the served store's client: ATTACH, DETACH, CREATE-SERVED, DROP-SERVED, COPY-SERVED ----
\ Where a DB:SERVE is reached: the unix socket at the path socket, bound
\ by a process running as uid, and path, the HTTP path of the upgrade's GET.
STRUCTURE route DERIVE addr
   FIELD socket str
   FIELD uid n
   FIELD path str
;STRUCTURE
private
\ The reader task, n bytes read into p: false, the session lost, at the
\ end of stream or a failed read.
: TAKE-IN ( ^u8 n ^remote -- bool ) {: p:^u8 len:n r:^remote :}
   r REMOTE-CONN @ p len TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop true ENDOF
      closed OF drop 0 s" the server ended the served store's session" r LOSE false ENDOF
      failed OF TCP4:ERRNO>N s" the served store's connection failed a read" r LOSE false ENDOF
   ;MATCH ;
: ANSWER-KIND? ( n -- bool ) {: kind:n :}
   kind PINNED-KIND = kind FETCHED-KIND = or kind GRANTED-KIND = or
   kind COMMITTED-KIND = or ;
\ Under the gate: the answer of kind, n bytes in the in buffer, handed to
\ the request of its id (spec Recv), its task woken; dropped when none
\ waits for it, as an abandoned TURN's GRANTED; false when it is not of
\ that request's kind and length.
: DELIVER ( n n ^remote -- bool ) {: kind:n len:n r:^remote :}
   r IN-BUF LE:U64@ {: id:n :}
   r REMOTE-FIRST @ begin dup NULL-PTR <> while
      dup PENDING-ID @ id = if
         {: p:^pending :}
         p PENDING-KIND @ kind <> p PENDING-WANT @ len <> or if false exit then
         r IN-BUF p ANSWER-BUF len BYTE-COPY
         Q-ANSWERED p PENDING-STATE atomic!  p PENDING-TASK @ TASK:WAKE
         true exit
      then
      PENDING-NEXT @
   repeat drop true ;
\ One answer read and handed over: false while the session is live.
: NEXT-ANSWER ( ^remote -- bool ) {: r:^remote :}
   r IN-BUF HEAD-BYTES r TAKE-IN 0= if true exit then
   r IN-BUF c@ {: kind:n :}  r IN-BUF 1 + LE:U32@ {: len:n :}
   kind ANSWER-KIND? len 8 >= and len ANSWER-CAP <= and 0= if
      0 s" the server broke the protocol: a frame of a kind or length no answer has" r LOSE
      true exit
   then
   r IN-BUF len r TAKE-IN 0= if true exit then
   r [: kind len r DELIVER ;] GUARDED if false exit then
   0 s" the server broke the protocol: an answer of another kind or length than its request's" r LOSE
   true ;
\ The reader task: answers read in order and handed over by id until the
\ session is lost; then read-end set and a DETACH awaiting it woken. It
\ reads with TCP4:READ-EXACT, a poll on its own thread that serves no
\ halt: the server's end of stream ends it, or DB:DETACH's shutdown of the
\ socket.
: READER ( ^remote -- ) {: r:^remote :}
   0 TASK:RETURN
   [: begin r NEXT-ANSWER until ;] catch {: code:n :}
   code 0<> if 0 s" the served store's reader task failed" r LOSE then
   1 r REMOTE-READ-END atomic!
   r REMOTE-CLOSING atomic@ 0<> if r REMOTE-CLOSER @ TASK:WAKE then ;
: START-READER ( ^remote -- ) {: r:^remote :}
   1048576 TASK:NEW {: task:^n :}
   task r REMOTE-READER !
   [: r ['] READER task TASK:ACTIVATE-WITH ;] catch {: code:n :}
   code 0<> if
      NULL-PTR r REMOTE-READER !  task TASK:KILL  task TASK:FREE  code throw
   then ;

\ In connecting: bytes written; E-SESSION on a failure.
: HANDSHAKE-WRITE ( str ^remote -- ) {: bytes:str r:^remote :}
   r REMOTE-CONN @ bytes TCP4:WRITE MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N s" the served store's connection failed a write" E-SESSION STATED-STOP ENDOF
   ;MATCH ;
\ The longest wait for the upgrade's 101, ms. DB:SERVE writes the 101
\ before any store work, behind only the route's own check of the bearer
\ token, so a server behind this host's unix socket answers it at once; a 101
\ later than this means a server that accepted the connection and
\ stalled. The waits after the 101 have no
\ deadline: HELLO's answer follows the server's work for it, a whole copy
\ or the wait for a release of the store, as long as the store makes it.
10000 constant UPGRADE-MS
\ In connecting: E-SESSION saying the server did not answer the upgrade.
: UNANSWERED ( -- )
   REASON:OPEN s" the server did not answer the served store's upgrade within " REASON:APPEND
   UPGRADE-MS FMT:INT$ REASON:APPEND
   s"  ms: it accepted the connection and stalled; restart or fix the server" REASON:APPEND
   E-SESSION REASON:STOP ;
\ In connecting: waits until a read of the connection will not wait, or
\ until the MONO-NS deadline by, MEM-MAX-N for none; E-SESSION once by has
\ passed (UNANSWERED) or the wait fails. The wait is AIO's, so it serves a
\ halt, which unwinds into ATTACH's or GREETED-ONCE's finally; TCP4's
\ READ-EXACT, a poll(2) without end, would serve none.
: AWAIT-ANSWER ( n ^remote -- ) {: by:n r:^remote :}
   by TIME:LEFT {: ms:ms :}
   ms MS>N 0= if UNANSWERED then
   r REMOTE-CONN @ TCP4:CONNECTION-FD AIO:READABLE ms AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF ENDOF
      rejected OF s" the served store's connection's wait for bytes failed" E-SESSION STATED-STOP ENDOF
   ;MATCH ;
\ In connecting: n bytes read into p, each wait for them AWAIT-ANSWER's
\ until the MONO-NS deadline by; E-SESSION at the end of stream or a
\ failure.
: HANDSHAKE-READ ( ^u8 n n ^remote -- ) {: p:^u8 len:n by:n r:^remote :}
   0 begin dup len < while
      {: k:n :}
      r REMOTE-CONN @ p k + len k - TCP4:TRANSFER-BYTES TCP4:TRY-READ
      MATCH TCP4:try-read-result
         data OF BLEN>N k + ENDOF
         closed OF drop 0 s" the server ended the served store's connection before its session began" E-SESSION STATED-STOP ENDOF
         empty OF by r AWAIT-ANSWER k ENDOF
         failed OF TCP4:ERRNO>N s" the served store's connection failed a read" E-SESSION STATED-STOP ENDOF
      ;MATCH
   repeat drop ;
\ In connecting: E-PEER, nothing sent, unless found is the route's uid.
: OWNED ( n ^route -- ) {: found:n at:^route :}
   found at DB-ROUTE:UID @ = if exit then
   REASON:OPEN s" the served store's socket " REASON:APPEND
   at DB-ROUTE:SOCKET @ REASON:APPEND
   s"  is served by uid " REASON:APPEND  found FMT:INT$ REASON:APPEND
   s" , not the route's uid " REASON:APPEND
   at DB-ROUTE:UID @ FMT:INT$ REASON:APPEND
   s" : nothing was sent; state the uid the server runs as, or stop the process that bound the socket"
   REASON:APPEND
   E-PEER REASON:STOP ;
\ In connecting: the route's socket connected and marked dialed, so the
\ record closes it, its listener's uid checked before any byte is sent.
: DIAL ( ^route ^remote -- ) {: at:^route r:^remote :}
   at DB-ROUTE:SOCKET @ UNIX:CONNECT MATCH TCP4:connect-result
      connected OF r REMOTE-CONN ! ENDOF
      failed OF
         TCP4:ERRNO>N {: e:n :}
         REASON:OPEN s" the served store's socket " REASON:APPEND
         at DB-ROUTE:SOCKET @ REASON:APPEND s"  could not be connected" REASON:APPEND
         e ERRNO+ E-SESSION REASON:STOP
      ENDOF
   ;MATCH
   1 r REMOTE-DIALED !
   r REMOTE-CONN @ UNIX:PEER-UID MATCH UNIX:uid-result
      uid OF at OWNED ENDOF
      failed OF TCP4:ERRNO>N s" the uid of the process serving the served store's socket could not be read: nothing was sent" E-SESSION STATED-STOP ENDOF
   ;MATCH
   UPGRADE-MS >MS TIME:DEADLINE r REMOTE-UPGRADE-BY ! ;
\ The upgrade's request: GET path with Host: localhost, the bearer token,
\ Upgrade: habu-db and Connection: Upgrade.
: UPGRADE-HEAD ( str str ^VEC:vector<u8> -- )
   {: path:str token:str v:^VEC:vector<u8> :}
   s" GET " v VEC:APPEND  path v VEC:APPEND
   S\"  HTTP/1.1\r\nHost: localhost\r\nAuthorization: Bearer " v VEC:APPEND  token v VEC:APPEND
   S\" \r\nUpgrade: habu-db\r\nConnection: Upgrade\r\n\r\n" v VEC:APPEND ;
\ The response's head read a byte at a time, so no byte after it is
\ taken, into the in buffer through its blank line, by DIAL's deadline:
\ its status line.
: RESPONSE-HEAD ( ^remote -- str ) {: r:^remote :}
   0 begin
      dup ANSWER-CAP >= if
         0 s" the served store's route answered a head longer than a served store's" E-SESSION STATED-STOP
      then
      r IN-BUF over + 1 r REMOTE-UPGRADE-BY @ r HANDSHAKE-READ  1+
      dup 4 >= if r IN-BUF over + 4 - 4 >str S\" \r\n\r\n" STR:= else false then
   until
   r IN-BUF swap >str 13 STR:CUT drop drop ;
\ Whether the status line's status is status, a "HTTP/1.1 nnn" of 12
\ bytes: the line is that, or that and a space and its reason phrase.
: STATUS? ( str str -- bool ) {: line:str status:str :}
   line status STR:STARTS-WITH? 0= if false exit then
   line STR:LEN 12 = if true exit then
   line STR:DATA 12 + c@ 32 = ;
\ The upgrade asked for and answered 101; else E-DENIED for 401 or 403,
\ the token not admitted, and E-SESSION for any other answer, each naming
\ the status line.
: UPGRADE ( str str ^remote -- ) {: path:str token:str r:^remote :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^VEC:vector<u8> :}
   [: path token v UPGRADE-HEAD  v VEC:BYTES r HANDSHAKE-WRITE ;]
   [: v VEC:DELETE ;] finally
   r RESPONSE-HEAD {: line:str :}
   line s" HTTP/1.1 101" STATUS? 0= if
      REASON:OPEN s" the served store's route answered " REASON:APPEND
      line REASON:APPEND s" , not HTTP/1.1 101 Switching Protocols" REASON:APPEND
      line s" HTTP/1.1 401" STATUS?  line s" HTTP/1.1 403" STATUS? or
      if E-DENIED else E-SESSION then REASON:STOP
   then ;
\ REFUSED's mismatch: E-SESSION naming the server's numbers and this
\ client's.
: MISMATCHED ( n n -- ) {: protocol:n version:n :}
   REASON:OPEN s" the server runs protocol " REASON:APPEND
   protocol FMT:INT$ REASON:APPEND s"  on page version " REASON:APPEND
   version FMT:INT$ REASON:APPEND s" , this client protocol " REASON:APPEND
   PROTOCOL FMT:INT$ REASON:APPEND s"  on page version " REASON:APPEND
   PAGE-VERSION FMT:INT$ REASON:APPEND
   s" : install a server and client of one protocol" REASON:APPEND
   E-SESSION REASON:STOP ;
\ REFUSED's other reasons: E-STORE-NAME stating which, for the name.
: MISNAMED ( str n -- ) {: name:str reason:n :}
   REASON:OPEN
   reason MISSING-REASON = if s" no store is named " else
      reason NAME-REASON = if s" the server rejects the store name " else
         s" a store is named " then then REASON:APPEND
   name REASON:APPEND
   reason MISSING-REASON = reason NAME-REASON = or 0= if
      s"  already" REASON:APPEND
   then
   E-STORE-NAME REASON:STOP ;
\ HELLO for op on name, and for a copy its target's name, written at p:
\ the frame's length.
: HELLO! ( u8 str str ^u8 -- n ) {: op:u8 name:str target:str p:^u8 :}
   p HEAD-BYTES HELLO-FIXED + + name STR:LEN + {: q:^u8 :}
   op COPY-OP = if target STR:LEN 1+ else 0 then {: extra:n :}
   HELLO-KIND HELLO-FIXED name STR:LEN + extra + p HEAD!
   PROTOCOL p HEAD-BYTES + LE:U64!  PAGE-VERSION p HEAD-BYTES 8 + + LE:U64!
   op p HEAD-BYTES 16 + + c!  name STR:LEN >U8 p HEAD-BYTES 17 + + c!
   name STR:DATA p HEAD-BYTES HELLO-FIXED + + name STR:LEN BYTE-COPY
   extra 0<> if
      target STR:LEN >U8 q c!  target STR:DATA q 1+ target STR:LEN BYTE-COPY
   then
   HEAD-BYTES HELLO-FIXED + name STR:LEN + extra + ;
\ After REFUSED, or WELCOME to a create, a drop or a copy: the sending side
\ shut down and the server's end of stream awaited, serving a halt (AIO's
\ wait), so the server has listed the session as releasing the store
\ (DB:SERVE's RELEASE) and an ATTACH, create or drop right after is not
\ refused busy by it; a failed read, the session lost, ends the wait too.
\ E-SESSION for a byte the server sends instead.
: AWAIT-END ( ^remote -- ) {: r:^remote :}
   r REMOTE-CONN @ TCP4:SENDING TCP4:SHUTDOWN drop
   begin
      r REMOTE-CONN @ r IN-BUF 1 TCP4:TRANSFER-BYTES TCP4:TRY-READ
      MATCH TCP4:try-read-result
         data OF drop
            0 s" the server broke the protocol: a frame after REFUSED, or after WELCOME to a create, a drop or a copy" E-SESSION STATED-STOP
         ENDOF
         closed OF drop true ENDOF
         empty OF
            r REMOTE-CONN @ TCP4:CONNECTION-FD AIO:READABLE TIME:FOREVER AIO:WAIT-READY
            drop false
         ENDOF
         failed OF drop true ENDOF
      ;MATCH
   until ;
\ HELLO for op on name, and for a copy target, sent and answered: true for
\ WELCOME, false for REFUSED busy; E-SESSION or E-STORE-NAME for the
\ other answers, a copy's exists naming its target. After REFUSED the
\ server's end is read (AWAIT-END) before it answers or throws. Its reads
\ have no deadline (UPGRADE-MS's comment).
: GREETED ( u8 str str ^remote -- bool )
   {: op:u8 name:str target:str r:^remote :}
   r OUT-BUF op name target r OUT-BUF HELLO! >str r HANDSHAKE-WRITE
   r IN-BUF HEAD-BYTES MEM-MAX-N r HANDSHAKE-READ
   r IN-BUF c@ {: kind:n :}  r IN-BUF 1 + LE:U32@ {: len:n :}
   kind WELCOME-KIND = len 0= and if true exit then
   kind REFUSED-KIND <> len 17 <> or if
      0 s" the server broke the protocol: its answer to HELLO is neither WELCOME nor REFUSED" E-SESSION STATED-STOP
   then
   r IN-BUF len MEM-MAX-N r HANDSHAKE-READ
   r AWAIT-END
   r IN-BUF c@ {: reason:n :}
   reason BUSY-REASON = if false exit then
   reason MISMATCH-REASON = if
      r IN-BUF 1 + LE:U64@ r IN-BUF 9 + LE:U64@ MISMATCHED
   then
   reason EXISTS-REASON = op COPY-OP = and if target else name then
   reason MISNAMED ;
\ E-STORE-NAME unless the name is 1 to 255 lowercase letters, digits and
\ '-'.
: CHECK-NAME ( str -- ) {: name:str :}
   name NAME? name STR:LEN 255 <= and if exit then
   REASON:OPEN s" a store name is 1 to 255 lowercase letters, digits and '-', not " REASON:APPEND
   name REASON:APPEND E-STORE-NAME REASON:STOP ;
\ Whether path is '/' and bytes 33 to 126 only, so it cannot split the
\ upgrade's request line.
: PATH-OK? ( str -- bool ) {: path:str :}
   path STR:LEN 0= if false exit then
   path STR:DATA c@ [char] / <> if false exit then
   path STR:LEN 0 ?do
      path STR:DATA i + c@ dup 33 < swap 126 > or if unloop false exit then
   loop true ;
\ E-ROUTE unless the route's socket is absolute, a unix address can hold
\ it (UNIX:PATH-ERRNO 0) and its path is PATH-OK?; nothing is connected.
: CHECK-ROUTE ( ^route -- ) {: at:^route :}
   at DB-ROUTE:SOCKET @ s" /" STR:STARTS-WITH? 0= if
      REASON:OPEN s" the served store's socket path must be absolute, not " REASON:APPEND
      at DB-ROUTE:SOCKET @ REASON:APPEND
      s" : give the absolute path of the socket the server binds" REASON:APPEND
      E-ROUTE REASON:STOP
   then
   at DB-ROUTE:SOCKET @ UNIX:PATH-ERRNO {: e:n :}
   e 0<> if
      REASON:OPEN s" the served store's socket " REASON:APPEND
      at DB-ROUTE:SOCKET @ REASON:APPEND
      s"  is no path a unix address can hold: give the absolute path of the socket the server binds"
      REASON:APPEND  e ERRNO+ E-ROUTE REASON:STOP
   then
   at DB-ROUTE:PATH @ PATH-OK? if exit then
   REASON:OPEN s" a served store's route path is '/' then printable ASCII with no space, not " REASON:APPEND
   at DB-ROUTE:PATH @ REASON:APPEND  E-ROUTE REASON:STOP ;
\ A served record, connecting.
: REMOTE-NEW ( -- ^remote )
   HEAP:ALLOCATOR [type] remote ALLOC:NEW {: r:^remote :}
   r REMOTE-GATE span> drop CELL-VIEW TASK:FACILITY-INIT
   r REMOTE-SEND-GATE span> drop CELL-VIEW TASK:FACILITY-INIT
   HEAP:ALLOCATOR SEND-CAP ALLOC:BYTES drop r REMOTE-OUT !
   HEAP:ALLOCATOR ANSWER-CAP ALLOC:BYTES drop r REMOTE-IN !
   HEAP:ALLOCATOR PATH-CAP 2 * ALLOC:BYTES drop r REMOTE-NAMES !
   C-CONNECTING r REMOTE-STATE !  NULL-PTR r REMOTE-READER !
   0 r REMOTE-READ-END !  0 r REMOTE-CLOSING !  NULL-PTR r REMOTE-SENDERS !  r ;
\ The record's connection, caches and cache directory closed and the
\ record freed; nothing else holds them.
: FREE-REMOTE ( ^remote -- ) {: r:^remote :}
   r REMOTE-DIALED @ 0<> if r REMOTE-CONN @ TCP4:CLOSE drop then
   begin r REMOTE-CACHES @ dup NULL-PTR <> while r FREE-CACHE repeat drop
   r REMOTE-DIR @ 0<> if r REMOTE-DIR @ 1- OS-FILE:CLOSE then
   HEAP:ALLOCATOR r REMOTE-OUT @ ALLOC:FREE
   HEAP:ALLOCATOR r REMOTE-IN @ ALLOC:FREE
   HEAP:ALLOCATOR r REMOTE-NAMES @ ALLOC:FREE
   HEAP:ALLOCATOR r ALLOC:DELETE ;
\ The cache directory opened, its root and pages names kept.
: CACHE-DIR! ( str ^remote -- ) {: dir:str r:^remote :}
   [: dir s" root" r ROOT-AT$ JOINED r REMOTE-ROOT-LEN !
      dir s" pages" r PAGES-AT$ JOINED r REMOTE-PAGES-LEN ! ;] FILE-CALL
   dir ['] FS-LOCK:OPEN-DIR FILE-CALL FD>N 1+ r REMOTE-DIR ! ;
\ ATTACH's steps from connecting: the connection, the upgrade, HELLO.
: ATTACHED ( ^route str str ^remote -- bool )
   {: at:^route name:str token:str r:^remote :}
   at r DIAL  at DB-ROUTE:PATH @ token r UPGRADE
   ATTACH-OP name s" " r GREETED ;
: ROOT-NAME$ ( ^remote -- str ) dup ROOT-AT$ swap REMOTE-ROOT-LEN @ >str ;
: PAGES-NAME$ ( ^remote -- str ) dup PAGES-AT$ swap REMOTE-PAGES-LEN @ >str ;
\ Under the gate: the session closed when no handle is open or opening;
\ false when one is. No request then waits: each is a handle's, or a
\ writer's, whose turn DETACH holds.
: CLOSING ( ^remote -- bool ) {: r:^remote :}
   r REMOTE-HANDLES @ 0<> if false exit then
   C-CLOSED r REMOTE-STATE atomic!  true ;
\ A wait for the server's end, at debug, before it waits.
: END-WAIT-LINE ( ^remote -- ) {: r:^remote :}
   LOG:DEBUG s" served-store" LOG:LINE
   s" awaiting the server's end, store " LOG:TEXT+ r STORE-NAME$ LOG:TEXT+ LOG:;LINE ;
\ Waits until the reader task's loop has ended: at the server's end of
\ stream, or at once for a session already lost; the wait logged first
\ (END-WAIT-LINE). A task for which TASK:HALTED? holds, its halt coming
\ before or in the wait, waits for nothing, its halt served after: the
\ server's end only serves an attach after it, which a halt does not
\ promise.
: AWAIT-READER ( ^remote -- ) {: r:^remote :}
   TASK:SELF r REMOTE-CLOSER !  1 r REMOTE-CLOSING atomic!
   TASK:HALTED? 0= if r END-WAIT-LINE then
   begin TASK:HALTED? 0= r REMOTE-READ-END atomic@ 0= and while TASK:WAIT repeat ;
\ The session's end, the reader gone: the socket shut down, which ends a
\ reader a halt left reading, the reader joined, db unattached, its map
\ dropped and its paths emptied, and the record freed.
: CLOSED-SERVED ( ^remote ^database -- ) {: r:^remote db:^database :}
   r REMOTE-CONN @ TCP4:BOTH TCP4:SHUTDOWN drop
   r REMOTE-READER @ {: task:^n :}
   task TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH
   task TASK:FREE
   NULL-PTR db DATABASE-SERVED !  db DROP-MAP
   s" " db DATABASE-PAGES !  s" " db DATABASE-ROOT !
   r FREE-REMOTE ;
\ DETACH's steps, holding db's writer turn; E-STATE for a db not attached,
\ which a DETACH before it may have left. Whether it closes is decided
\ under db's gate, as a snapshot's open counts its handle (HELD-SERVED),
\ and db is marked detached there, so no open counts a handle after it.
\ Then the sending side is shut down and the server's end of stream
\ awaited (AWAIT-READER), so the server has listed the session as
\ releasing its store, which an attach waits for, before DETACH returns;
\ a halted task awaits nothing. CLOSED-SERVED runs however that wait
\ ends, a halt included.
: CLOSE-SERVED ( ^database -- ) {: db:^database :}
   db DATABASE-SERVED @ {: r:^remote :}
   r NULL-PTR = if E-STATE throw then
   db GATE [: r [: r CLOSING ;] GUARDED dup if true db DATABASE-DETACHED ! then ;]
   GATE-HELD 0= if E-STATE throw then
   r REMOTE-CONN @ TCP4:SENDING TCP4:SHUTDOWN drop
   [: r AWAIT-READER ;]
   [: TASK:DEFER-ENTER [: r db CLOSED-SERVED ;] [: TASK:DEFER-LEAVE ;] finally ;]
   finally ;

public
\ Attaches db, unconfigured or detached, to the store named name that the
\ DB:SERVE behind the route serves, its caches in the directory dir, the
\ bearer token admitting it: true once attached; false when another
\ session holds the store. The client connects to the route's socket,
\ reads the uid of the process listening on it, writes the upgrade's GET
\ of the route's path itself and takes only a 101; then HELLO
\ (the session machine's connecting, above). Once attached, WITH-SESSION,
\ SNAPSHOT, UPDATE, WRITE and the verbs work on db as on a local store;
\ START-GC on it is E-STATE, its collector the server's; CONFIGURE and the
\ handle words are a local store's. Each token's
\ cache is an unnamed file in dir, as large as its pair at most: dir must
\ not be memory. E-SESSION for a failed connection or handshake, another
\ protocol or page version (naming both sides' numbers), or a server that
\ sends no 101 within UPGRADE-MS (saying it did not answer).
\ Windows has no peer credentials, so there every route is E-SESSION, nothing sent.
\ E-PEER for a socket served by another uid than the route's (naming both,
\ nothing sent); E-ROUTE, nothing connected, for a route socket that is
\ relative or a unix address cannot hold (UNIX:PATH-ERRNO) or a route path
\ that is not '/' then printable ASCII;
\ E-DENIED for an upgrade answered 401 or 403, the token not
\ admitted; E-STORE-NAME for a bad name or one no store has; E-STATE
\ for a db already attached. Every wait of the handshake serves a halt,
\ which ends ATTACH with the connection closed; the wait for HELLO's
\ answer has no deadline, as the server may first wait for a release of
\ the store. A throw once HELLO is welcomed leaves db detached, its paths
\ empty, as DETACH does. A refusal's false or throw comes once the
\ server's end of stream is read, so a CREATE-SERVED, DROP-SERVED or
\ ATTACH right after is not refused busy by the refused session. Once
\ attached, a halt served in a request's wait drops the request inside
\ the protocol, the session serving on: a TURN by END, a PIN by UNPIN, a
\ FETCH by nothing; one served before a commit's COMMIT is sent aborts the
\ transaction. A halt in a COMMIT's wait, or a send slice that ends with
\ no room in the socket, the server having freed none for
\ TCP4:SEND-SLICE-MS, from a halted task or while a halted task waits
\ behind it to send, which may cut a frame, loses the session, and every
\ request on it then throws E-SESSION stating which. A request made in a
\ halt's cleanup waits for its answer.
: ATTACH ( ^route str str str ^database -- bool )
   {: at:^route name:str dir:str token:str db:^database :}
   db DATABASE-SERVED @ NULL-PTR <> if E-STATE throw then
   name CHECK-NAME  at CHECK-ROUTE
   REMOTE-NEW {: r:^remote :}  name r STORE-NAME!
   \ A finally, not a catch, as a halt passes every catch.
   [: dir r CACHE-DIR!  at name token r ATTACHED
      dup if C-LIVE r REMOTE-STATE atomic! then ;]
   [: r REMOTE-STATE @ C-CONNECTING = if r FREE-REMOTE then ;] finally
   0= if false exit then
   r PAGES-NAME$ r ROOT-NAME$ db CONFIGURE
   [: r START-READER ;] catch {: failed:n :}
   failed 0<> if
      s" " db DATABASE-PAGES !  s" " db DATABASE-ROOT !  true db DATABASE-DETACHED !
      r FREE-REMOTE failed throw
   then
   r db DATABASE-SERVED !  true ;
\ Ends db's session and drops its caches: the socket's sending side shut
\ down and the server's end of stream awaited, so the server has begun
\ releasing the store and an ATTACH right after is not refused busy; a
\ lost session ends that wait, and a halt ends it with the rest done, as
\ does a halt that came before DETACH (DETACH in a halt's cleanup), which
\ awaits no end, so an ATTACH right after a halted DETACH, or after the
\ DETACH of a session a halt lost (DB:LOST?), whose server has yet to read
\ its end, may be refused busy; then the reader task joined, the socket
\ and every cache closed, db unattached and detached, its paths, which
\ named the freed caches, emptied, so SNAPSHOT, WRITE and START-GC on it
\ are E-STATE until it is configured or attached again. It holds db's
\ writer turn while it closes, so a writer that arrives meanwhile waits
\ and then finds db detached; it decides to close under db's gate, where a
\ snapshot's open counts its handle, so an open that comes after that
\ decision is E-STATE.
\ E-STATE while a task holds or waits for the writer turn (a writer from
\ taking it to the end of its TURN) or a handle of db is open or opening;
\ and for a db not attached. Its first test leaves a db never configured,
\ whose turn's gate is not made, untouched.
: DETACH ( ^database -- ) {: db:^database :}
   db DATABASE-SERVED @ NULL-PTR = if E-STATE throw then
   db [: db CLOSE-SERVED ;] WITH-FREE-TURN ;
\ Whether db's session is lost (the session machine's lost, above): true
\ once its reader task has met the server's end of stream, a failed read or
\ an answer that breaks the protocol, or a send on it has failed, or a
\ halt has ended a COMMIT's wait, or a send slice that ended with no room
\ in the socket, the server having freed none for SEND-SLICE-MS, from a
\ halted task or while a halted task waited to send, each through LOSE?,
\ so every store call on db throws E-SESSION; false for a local database,
\ a detached one and a live session. It reads the state
\ those set and asks the server nothing, so a caller between store calls
\ learns the server went away. Not while a DETACH of db runs, which frees
\ the session it reads.
: LOST? ( ^database -- bool ) {: db:^database :}
   db DATABASE-SERVED @ {: r:^remote :}
   r NULL-PTR = if false exit then
   r REMOTE-STATE atomic@ C-LOST = ;

private
\ HELLO for op on name, and for a copy target, sent over a connection of
\ its own, as ATTACH connects, and answered, the server's end read after
\ either answer (AWAIT-END): true for WELCOME; false for REFUSED busy;
\ GREETED's throws for the rest. The connection is closed however it ends.
: GREETED-ONCE ( ^route str str str u8 -- bool )
   {: at:^route name:str target:str token:str op:u8 :}
   name CHECK-NAME  at CHECK-ROUTE  op COPY-OP = if target CHECK-NAME then
   REMOTE-NEW {: r:^remote :}
   [: at r DIAL  at DB-ROUTE:PATH @ token r UPGRADE  op name target r GREETED
      dup if r AWAIT-END then ;]
   [: r FREE-REMOTE ;] finally ;

public
\ Makes an empty store named name in the DB:SERVE behind the route,
\ the bearer token admitting it, as ATTACH connects; after WELCOME or
\ REFUSED it waits, serving a halt, for the server's end of stream, so an
\ ATTACH right after is not refused busy by this session. E-STORE-NAME for
\ a bad name, one a store has, or one another session holds; E-ROUTE,
\ E-SESSION, E-PEER and E-DENIED as ATTACH's.
: CREATE-SERVED ( ^route str str -- ) {: at:^route name:str token:str :}
   at name s" " token CREATE-OP GREETED-ONCE 0= if name EXISTS-REASON MISNAMED then ;
\ Removes the store named name, its files and its directory, from the
\ DB:SERVE behind the route, the bearer token admitting it, as ATTACH
\ connects; after WELCOME or REFUSED it waits, serving a halt, for the
\ server's end of stream, as CREATE-SERVED does, so a CREATE-SERVED of the
\ name right after is not refused busy by this session. The server waits
\ for a session of its own that is releasing the store, as an attach does,
\ so a drop right after a DETACH is not refused busy. E-BUSY while another
\ session holds the store, which is left whole; E-STORE-NAME for a bad name
\ or one no store has; E-ROUTE, E-SESSION, E-PEER and E-DENIED as ATTACH's.
: DROP-SERVED ( ^route str str -- ) {: at:^route name:str token:str :}
   at name s" " token DROP-OP GREETED-ONCE if exit then
   REASON:OPEN s" another session holds the store named " REASON:APPEND
   name REASON:APPEND s" : drop it once that session ends" REASON:APPEND
   E-BUSY REASON:STOP ;
\ Copies the store named name to a new store named target in the DB:SERVE
\ behind the route, the bearer token admitting it, as ATTACH connects.
\ The server pins name's last commit as a snapshot does, taking no turn,
\ so a session writing name writes on, and target holds that commit whole
\ once WELCOME comes; after WELCOME or REFUSED, the wait for the server's
\ end is CREATE-SERVED's. A copy cut short leaves a target no attach opens
\ and a DROP-SERVED removes. E-STORE-NAME for a bad name, a name no store
\ has, or a target a store has or another session holds, as
\ CREATE-SERVED's; E-ROUTE, E-SESSION, E-PEER and E-DENIED as ATTACH's.
: COPY-SERVED ( ^route str str str -- )
   {: at:^route name:str target:str token:str :}
   at name target token COPY-OP GREETED-ONCE 0= if
      target EXISTS-REASON MISNAMED
   then ;

;package
