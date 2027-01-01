\ stretch.f - a stretch of a store's pages file made of whole commits: which
\ of its tree pages and bodies the open tree still reaches, and how many of its
\ bytes it does not; a reader's older root may. The stretch is read once from
\ start to end, and nothing is written.
\
\ A commit's bodies, where it has any, follow one another from a slot's start,
\ each a multiple of 8 bytes, and a fill takes the rest of the last one's slot,
\ zeros that end in their own check (FILL-CHECK); its tree pages, a slot each,
\ follow, the root last. A bulk build in the same transaction puts tree pages
\ before the bodies. So a stretch is runs of any number of bodies, the fill and
\ at least one tree page, and what stands at a place is told by the bytes there:
\ - Past a slot's start stands a body or the fill, which starts with a zero
\   byte: a body starts with its key, which is above 0, so never with one.
\ - At a slot's start stands a body or a tree page. A page carries the magic,
\   the tree's id, its own number and its check, and a body's first piece a
\   check seeded with the tree's id and the piece's place, so what stands there
\   passes its own test. Only a body of 71 bytes of key 50 or 49 and kind 69
\   starts as a page does; bytes made to pass both tests are refused, not
\   guessed at.
\ Every byte is under one of those checks or the fill's, so one byte that
\ changed is E-CORRUPT, and so is a stretch that starts or ends in a body, or
\ ends between a commit's bodies and its pages. What passes:
\ - A slot of the same number from another file of this tree's id: a copy of the
\   store, or the one a collection made of it.
\ - A stretch that starts at a later body of a commit or is cut between two tree
\   pages, as nothing says where a commit starts or ends: the answer is right
\   for the pages and bodies it holds.
\
\ A page or body lives when the tree, looked up by its own key, names its own
\ place: a page by its first key at its own level, a body by its key.
\ STORAGE CLASS. CALLER-OWNED: the answer lies in the caller's arena.
require src/lib/arena.f
require src/lib/db.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/vector.f

package DB
private
package STRETCH

public
-1 constant BODY-LEVEL
\ Places and lengths are bytes, a place as a body's position (db.f).
STRUCTURE survivor DERIVE addr
   FIELD place n
   FIELD len n     \ a body's with its head, zeros and checks
   FIELD key n     \ a page's first one
   FIELD level n   \ a page's, BODY-LEVEL for a body
;STRUCTURE
private

\ ---- the stretch as it is read
\ The slots one read takes, 4 KiB. A served handle's come from its cache, which
\ FETCHED fills FETCH-PAGES at a time.
8 constant READ-PAGES
\ Room for less than a piece still wanted and the slots of one read.
PIECE-BYTES READ-PAGES PAGE-BYTES * + constant WINDOW-ROOM
STRUCTURE reader DERIVE addr
   FIELD from n      \ the place of the window's first byte
   FIELD next n      \ of the first slot not read yet
   FIELD end n       \ the stretch's
   FIELD dead n
   FIELD alive ^VEC:vector<survivor>
   BUFFER window WINDOW-ROOM
;STRUCTURE
HEAP READERS reader

: WINDOW-AT ( n ^reader -- ^u8 ) {: at:n r:^reader :}
   r READER-WINDOW span> drop at r READER-FROM @ - + ;
\ The bytes before place `at` let go, the next slots read.
: READ-ON ( n ^reader -- ) {: at:n r:^reader :}
   r READER-NEXT @ {: next:n :}
   at r WINDOW-AT r READER-WINDOW span> drop next at - BYTE-COPY
   at r READER-FROM !
   r READER-END @ next - PAGE-BYTES / READ-PAGES min {: count:n :}
   next PAGE-BYTES / count next r WINDOW-AT READ-SLOTS
   next count PAGE-BYTES * + r READER-NEXT ! ;
\ The len bytes at `at`, a piece's at most, lent until the next ones are asked
\ for; none lies before those asked for last.
: BYTES-AT ( n n ^reader -- ^u8 ) {: at:n len:n r:^reader :}
   at len + r READER-END @ > if
      at PAGE-BYTES / s" what starts in it runs past the stretch's end" PAGE-REASON E-CORRUPT REASON:STOP
   then
   at len + r READER-NEXT @ > if at r READ-ON then
   at r WINDOW-AT ;

\ ---- what stands at a place
\ Whether the slot at `at` is this tree's page of that number, whole.
: WHOLE-PAGE? ( n ^reader -- bool ) {: at:n r:^reader :}
   at PAGE-BYTES r BYTES-AT {: p:^ :}
   p 8 + LE:U64@ {: version:n :}
   version VERSION = version PAGE-VERSION = or
   p LE:U64@ PAGE-MAGIC version + = and
   p 16 + LE:U64@ TREE-ID @ = and
   p 24 + LE:U64@ at PAGE-BYTES / = and
   if at PAGE-BYTES / p CHECK-DUE p PAGE-BYTES 8 - + LE:U64@ = else false then ;
\ The key of the body at `at` and the bytes of its head and data, as its head,
\ not checked yet, says.
: HEAD-AT ( n ^reader -- n n ) {: at:n r:^reader :}
   r READER-END @ at - {: room:n :}
   at room MOST-HEAD min r BYTES-AT room HEAD@ {: key:n kind:n size:n start:n :}
   key 0 <= kind 0 <= or size room > or if
      at PAGE-BYTES / s" the key, kind or size of a body that starts in it is out of range" PAGE-REASON E-CORRUPT REASON:STOP
   then
   key size start + ;
\ Whether the piece at place (MARKED), of a body with left bytes from there on,
\ is whole.
: WHOLE-PIECE? ( n n ^reader -- bool ) {: place:n left:n r:^reader :}
   left PIECE-LEN 8 - {: len:n :}
   place abs len 8 + r BYTES-AT {: p:^ :}
   p len place PIECE-CHECK p len + LE:U64@ = ;
: CHECK-PIECES ( n n ^reader -- ) {: at:n size:n r:^reader :}
   0 begin dup PIECE-ROOM * size < while {: k:n :}
      at k PIECE-BYTES * + k 0<> if negate then
      size k PIECE-ROOM * - r WHOLE-PIECE? 0= if
         at k PIECE-BYTES * + PAGE-BYTES /
         s" a body's piece that starts in it does not match its check" PAGE-REASON E-CORRUPT REASON:STOP
      then
      k 1+
   repeat drop ;
\ Whether a tree page stands at `at`, a slot's start.
: PAGE? ( n ^reader -- bool ) {: at:n r:^reader :}
   at r WHOLE-PAGE? 0= if false exit then
   at at r HEAD-AT nip r WHOLE-PIECE? if
      s" a slot of the store's pages file is whole both as a tree page and as a body's start, so what follows it cannot be told"
      E-CORRUPT REASON:THROW
   then true ;
\ The end of the slot whose rest from `at` on is its fill, zeros and their check.
: FILL-END ( n ^reader -- n ) {: at:n r:^reader :}
   at PAGE-BYTES 1- + PAGE-BYTES negate and {: end:n :}
   at end at - r BYTES-AT {: p:^ :}  end at - 8 - {: zeros:n :}
   zeros 0 ?do
      p i + LE:U64@ 0<> if
         at PAGE-BYTES / s" the fill after its last body is not all zeros" PAGE-REASON E-CORRUPT REASON:STOP
      then
   8 +loop
   p zeros at FILL-CHECK p zeros + LE:U64@ <> if
      at PAGE-BYTES / s" the fill after its last body does not match its check" PAGE-REASON E-CORRUPT REASON:STOP
   then
   end ;

\ ---- what the tree says
\ The page of level that key falls in, 0 for a level above the root's.
: PAGE-FOR ( n n -- n ) {: key:n level:n :}
   VIEW {: root:n limit:n :}
   root begin dup limit POINT-PAGE dup LEVEL@ level > while
      nip dup key BRANCH-SLOT VAL@
   repeat LEVEL@ level < if drop 0 then ;
: BODY-FOR ( n -- n ) {: key:n :}
   VIEW key FIND 0= if drop 0 then ;

\ ---- the walk
: DEAD+ ( n ^reader -- ) READER-DEAD +! ;
: ALIVE+ ( n n n n ^reader -- ) {: at:n len:n key:n level:n r:^reader :}
   r READER-ALIVE @ VEC:PUSH {: s:^survivor :}
   at s STRETCH-SURVIVOR:PLACE !  len s STRETCH-SURVIVOR:LEN !
   key s STRETCH-SURVIVOR:KEY !  level s STRETCH-SURVIVOR:LEVEL ! ;
\ Each takes what stands at a place and answers the place after it.
: TAKE-PAGE ( n ^reader -- n ) {: at:n r:^reader :}
   at PAGE-BYTES r BYTES-AT {: p:^ :}
   p 0 KEY@ {: key:n :}  p LEVEL@ {: level:n :}
   key level PAGE-FOR PAGE-BYTES * at =
   if at PAGE-BYTES key level r ALIVE+ else PAGE-BYTES r DEAD+ then
   at PAGE-BYTES + ;
: TAKE-BODY ( n ^reader -- n ) {: at:n r:^reader :}
   at r HEAD-AT {: key:n size:n :}
   at size r CHECK-PIECES
   size EXTENT-LEN {: len:n :}
   key BODY-FOR at = if at len key BODY-LEVEL r ALIVE+ else len r DEAD+ then
   at len + dup r READER-END @ = if
      at PAGE-BYTES / s" the stretch ends at a body that starts in it, before its commit's tree pages" PAGE-REASON E-CORRUPT REASON:STOP
   then ;
\ The fill to the end of a slot and the tree page that follows it.
: TAKE-FILL ( n ^reader -- n ) {: at:n r:^reader :}
   at r FILL-END {: page:n :}
   page r WHOLE-PAGE? 0= if
      page PAGE-BYTES / s" it follows a commit's bodies and is no whole tree page" PAGE-REASON E-CORRUPT REASON:STOP
   then
   page at - r DEAD+  page r TAKE-PAGE ;
: TAKE ( n ^reader -- n ) {: at:n r:^reader :}
   at PAGE-BYTES mod 0= if
      at r PAGE? if at r TAKE-PAGE else at r TAKE-BODY then exit
   then
   at 1 r BYTES-AT c@ 0= if at r TAKE-FILL else at r TAKE-BODY then ;

\ E-FORMAT for a root of an earlier form: its slots of bodies pass as tree
\ pages here, and would be told dead.
: THIS-FORM ( -- )
   ROOT-VERSION @ FORM? if exit then
   REASON:OPEN s" the store whose root record is " REASON:APPEND ROOT$ REASON:APPEND
   s"  is of an earlier form: what a stretch still holds is told of a store of this one"
   REASON:APPEND E-FORMAT REASON:STOP ;
\ E-STATE unless whole slots up to the last commit's root.
: SLOTS ( n n -- ) {: at:n len:n :}
   at len or PAGE-BYTES mod 0<>  at PAGE-BYTES < or  len 0< or
   len COMMITTED-END @ 1+ PAGE-BYTES * at - > or if E-STATE throw then ;

public
\ What the open tree, a transaction's own while one is open, still reaches of
\ the len bytes from place `at`, which whole commits fill, in the order it lies
\ there, and how many of the bytes it does not reach.
: SURVIVORS ( n n ^ARENA:arena -- ^VEC:vector<survivor> n )
   {: at:n len:n a:^ :}
   WALKING? @ 0<> if E-STATE throw then
   VIEW 2drop THIS-FORM at len SLOTS
   a ARENA:ALLOCATOR 0 [type] survivor VEC:NEW {: alive:^VEC:vector<survivor> :}
   READERS-NEW {: r:^reader :}
   [: at r READER-FROM !  at r READER-NEXT !  at len + r READER-END !
      alive r READER-ALIVE !
      at begin dup r READER-END @ < while r TAKE repeat drop
      r READER-DEAD @ ;] [: r READERS-RELEASE ;] finally
   alive swap ;

;package
;package
