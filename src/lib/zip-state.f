\ zip-state.f - checked archive identities and owned storage.
\ Copies returned by NAME$/READ, and copies of what REPLACE and ADD are given,
\ remain owned by the archive until COMMIT or CLOSE. Failed COMMIT stays live.
\ Handles are inspectable identities, validated on every operation, not pointers.
\ STORAGE CLASS. Read scratch is task-local; archive buffers and entries belong
\ to their handle, an inflater to its input; the identity registry and serial
\ are process-wide and locked.
require src/lib/ffi-abi.f
require src/lib/zip-types.f
require src/lib/zlib.f
require src/lib/os-file.f
require src/lib/fs-mutate.f
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/fork-child.f

package ZIP
using FFI
using MEM

$7FFFFFFFFFFFFFFF constant MAX-SIZE
31 constant NODE-CELLS
NODE-CELLS 4 + constant ARCHIVE-CELLS
3 constant ENTRY-CELLS
$4000 constant CHUNK-BYTES
3 cells constant CHUNK-HEADER-BYTES
$40 constant SCRATCH-BYTES
$10 constant READONLY-FLAG
$4000 constant PACKED-ROOM
\ pread and inflate fill these slots raw.
SCRATCH-BYTES TASK:+USERS PATCH-SLOT u8
: PATCH ( -- ^u8 ) 0 PATCH-SLOT ;
SCRATCH-BYTES TASK:+USERS DRAIN-SLOT u8
: DRAIN ( -- ^u8 ) 0 DRAIN-SLOT ;

\ Only the short registry operations take this lock; decompression and
\ archive-owned buffers remain independent.
SCRATCH-VARIABLE STATE-LOCK
\ A contended PAUSE must not end a task between native disposal and unlinking.
: STATE-GET ( -- )
   TASK:DEFER-ENTER
   begin 0 1 STATE-LOCK atomic-cas 0= if exit then TASK:PAUSE again ;
: STATE-RELEASE ( -- )
   0 STATE-LOCK atomic!
   TASK:DEFER-LEAVE ;

\ fork copies the lock but not a different task that held it. The list stays
\ valid before and after each pointer publication, so the child can release it.
: CHILD-RESET ( -- ) 0 STATE-LOCK atomic! ;
: REGISTER-RESET ( -- )
   [: CHILD-RESET ;] FORK-CHILD:REGISTER ;
REGISTER-RESET

PTR-VARIABLE ARCHIVES
PTR-VARIABLE INPUTS
\ Carried into a built program, so no later archive or input gets a kept
\ handle's number.
variable SERIAL

: NULL? ( ^a -- bool ) >CELL 0= ;
: LINK ( ^n -- ^^n ) 0 ptr-field ;
: ID ( ^n -- ^n ) 1 cells + ;
: ENTRIES ( ^n -- ^^n ) 3 ptr-field ;
: BUFFERS ( ^n -- ^^n ) 4 ptr-field ;
: MODE ( ^n -- ^n ) 5 cells + ;
: RAW-PTR ( ^n -- ^^u8 ) 8 ptr-field ;
: RAW-LEN ( ^n -- ^n ) 9 cells + ;
: SOURCE-PTR ( ^n -- ^^u8 ) 23 ptr-field ;
: SOURCE-LEN ( ^n -- ^n ) 24 cells + ;
: SOURCE-FD ( ^n -- ^n ) 25 cells + ;
: SNAP-FD ( ^n -- ^n ) 26 cells + ;
: SOURCE-LIVE ( ^n -- ^n ) 27 cells + ;
: COPY-BUF ( ^n -- ^^u8 ) 28 ptr-field ;
: DIRECTORY-PTR ( ^n -- ^^u8 ) 29 ptr-field ;
: RAW-SCRATCH ( ^n -- ^^u8 ) 30 ptr-field ;
: CHUNKS ( ^n -- ^^n ) 31 ptr-field ;
\ A split archive's parts: each part's first byte's offset in the snapshot,
\ which holds them in order, and how many there are; 0 for one file.
: PART-STARTS ( ^n -- ^^n ) 32 ptr-field ;
: PART-COUNT ( ^n -- ^n ) 33 cells + ;
\ The members ADD staged, in its order, each linked to the next.
: ADDED ( ^n -- ^^n ) 34 ptr-field ;
: INDEX ( ^n -- ^n ) 2 cells + ;
: DATA-PTR ( ^n -- ^^u8 ) 1 ptr-field ;
: CHUNK-LINK ( ^n -- ^^n ) 0 ptr-field ;
: CHUNK-TOTAL ( ^n -- ^n ) 1 cells + ;
: CHUNK-USED ( ^n -- ^n ) 2 cells + ;

: HEAP-BYTES ( n -- ^u8 ) HEAP:ALLOCATOR swap ALLOC:BYTES drop ;
: HEAP-FREE ( ^u8 -- ) HEAP:ALLOCATOR swap ALLOC:FREE ;
: NODE-ALLOC ( -- ^n ) NODE-CELLS cells HEAP-BYTES CELL-VIEW ;
\ An inflating input's node holds PACKED-ROOM compressed bytes after its
\ cells, freed with it.
: INFLATE-NODE-ALLOC ( -- ^n )
   NODE-CELLS cells PACKED-ROOM + HEAP-BYTES CELL-VIEW ;
: INPUT-PACKED ( ^n -- ^u8 ) BYTE-VIEW NODE-CELLS cells + ;
: ARCHIVE-ALLOC ( -- ^n ) ARCHIVE-CELLS cells HEAP-BYTES CELL-VIEW ;
: BYTES-FREE ( str -- ) {: b:str :}
   b STR:DATA b STR:LEN BYTES-ALLOC-LEN RELEASE-BYTES ;
: NODE-FREE ( ^n -- ) BYTE-VIEW HEAP-FREE ;
: ARCHIVE-FREE ( ^n -- ) BYTE-VIEW HEAP-FREE ;

: NEXT-ID-LOCKED ( -- n )
   SERIAL @ MAX-SIZE = if E-SIZE throw then
   1 SERIAL +! SERIAL @ ;

: NEXT-ID ( -- n )
   STATE-GET [: NEXT-ID-LOCKED ;] [: STATE-RELEASE ;] finally ;

: SIZE-CHECK ( n -- )
   dup 0 < if E-SIZE throw then
   MAX-SIZE >= if E-SIZE throw then ;

: CHUNK-SIZE ( n -- n )
   dup SIZE-CHECK
   dup 0= if E-SIZE throw then
   dup MAX-SIZE CHUNK-HEADER-BYTES - CELL 1- - > if E-SIZE throw then
   CELL 1- + CELL negate and ;

: NEW-CHUNK ( ^n n -- ^n )
   {: archive:^ size:n :}
   size CHUNK-HEADER-BYTES + CHUNK-BYTES max MEM-ALLOC-BYTES
   {: base:^ total:n :}
   base CELL-VIEW {: chunk:^ :}
   total chunk CHUNK-TOTAL !
   CHUNK-HEADER-BYTES chunk CHUNK-USED !
   archive CHUNKS @ chunk CHUNK-LINK !
   chunk archive CHUNKS ! chunk ;

: CHUNK-FITS? ( ^n n -- bool )
   {: chunk:^ size:n :}
   size chunk CHUNK-TOTAL @ chunk CHUNK-USED @ - <= ;

: CHUNK-FOR ( ^n n -- ^n )
   {: archive:^ size:n :}
   archive CHUNKS @ dup NULL? if drop archive size NEW-CHUNK exit then
   dup size CHUNK-FITS? if exit then
   drop archive size NEW-CHUNK ;

: CHUNK-RESERVE ( ^n n -- ^u8 )
   {: archive:^ len:n :}
   len CHUNK-SIZE {: size:n :}
   archive size CHUNK-FOR {: chunk:^ :}
   chunk CHUNK-USED @ {: off:n :}
   off size + chunk CHUNK-USED !
   chunk BYTE-VIEW off + ;

: FIND-ID ( n ^n -- ^n ) {: wanted:n head:^ :}
   head begin dup NULL? 0= while
      dup ID @ wanted = if exit then
      LINK @
   repeat ;

: ARCHIVE-NODE ( archive -- ^n )
   ARCHIVE>N STATE-GET ARCHIVES @ FIND-ID STATE-RELEASE
   dup NULL? if E-HANDLE throw then ;

: ENTRY-NODE ( ^n entry -- ^n )
   ENTRY>N swap ENTRIES @ FIND-ID
   dup NULL? if E-ENTRY throw then ;

: ENTRY-INDEX ( ^n entry -- n ) ENTRY-NODE INDEX @ ;

: ADD-NODE ( ^n ^^n -- ) {: node:^ head:^ :}
   head @ node LINK ! node head ! ;

\ ptr-field's pointee is one cell and a zstream is wider: an inflating
\ input's cell 2 holds its stream's address.
CAST: >STREAM-CELL ( ^n -- ^^ZLIB:zstream )
: INPUT-STREAM ( ^n -- ^^ZLIB:zstream ) 2 cells + >STREAM-CELL ;
: INPUT-OWNER ( ^n -- ^^n ) 3 ptr-field ;
: INPUT-OFF ( ^n -- ^n ) 5 cells + ;
: INPUT-LEN ( ^n -- ^n ) 6 cells + ;
: INPUT-CRC ( ^n -- ^n ) 7 cells + ;
: INPUT-EXPECT ( ^n -- ^n ) 8 cells + ;
: INPUT-DATA ( ^n -- ^^u8 ) 9 ptr-field ;
\ A new input is LIVE (a zeroed cell); libz's stream end moves a deflated one
\ to STREAM-ENDED; INPUT-END's checks move any input to DONE, which reads 0.
0 constant LIVE
1 constant STREAM-ENDED
2 constant DONE
: INPUT-PHASE ( ^n -- ^n ) 10 cells + ;
: INPUT-LAST ( ^n -- ^n ) 11 cells + ;
\ 0 a pending replacement, 1 the snapshot, 2 a stored member, 3 a deflated one.
: INPUT-KIND ( ^n -- ^n ) 12 cells + ;
: INPUT-FD ( ^n -- ^n ) 13 cells + ;
: INPUT-PAYLOAD ( ^n -- ^n ) 14 cells + ;
: INPUT-COMPRESSED ( ^n -- ^n ) 15 cells + ;
\ An inflating input's compressed bytes read into INPUT-PACKED and the span of
\ them libz has not taken.
: INPUT-FED ( ^n -- ^n ) 16 cells + ;
: INPUT-POS ( ^n -- ^n ) 17 cells + ;
: INPUT-FILL ( ^n -- ^n ) 18 cells + ;

: INPUT-NODE ( input -- ^n )
   INPUT>N STATE-GET INPUTS @ FIND-ID STATE-RELEASE
   dup NULL? if E-HANDLE throw then ;

: REGISTER-INPUT ( ^n -- input ) {: node:^ :}
   STATE-GET node INPUTS ADD-NODE STATE-RELEASE
   node ID @ >INPUT ;

: UNREGISTER-INPUT ( ^n -- ) {: node:^ :}
   STATE-GET
   INPUTS begin dup @ node <> while @ LINK repeat
   node LINK @ swap !
   STATE-RELEASE ;

: REGISTER ( -- archive )
   NEXT-ID ARCHIVE-ALLOC {: ident:n node:^ :}
   ident node ID !
   -1 node SOURCE-FD ! -1 node SNAP-FD !
   STATE-GET node ARCHIVES ADD-NODE STATE-RELEASE
   ident >ARCHIVE ;

: UNREGISTER ( ^n -- ) {: node:^ :}
   STATE-GET
   ARCHIVES begin dup @ node <> while
      @ LINK
   repeat node LINK @ swap !
   STATE-RELEASE ;

: FREE-CHUNK ( ^n -- ^n )
   {: chunk:^ :}
   chunk CHUNK-LINK @
   chunk BYTE-VIEW chunk CHUNK-TOTAL @ >str BYTES-FREE ;

: FREE-CHUNKS ( ^n -- )
   begin dup NULL? 0= while FREE-CHUNK repeat drop ;

: FREE-BUFFER ( ^n -- ) {: node:^ :}
   node DATA-PTR @ HEAP-FREE node NODE-FREE ;

: FREE-BUFFERS ( ^n -- )
   begin dup NULL? 0= while
      dup LINK @ swap FREE-BUFFER
   repeat drop ;

: FORGET-ARCHIVE ( ^n -- )
   dup UNREGISTER
   dup CHUNKS @ FREE-CHUNKS
   dup BUFFERS @ FREE-BUFFERS ARCHIVE-FREE ;

: BUFFER-ALLOC ( ^n n -- ^u8 ) {: archive:^ len:n :}
   len SIZE-CHECK NODE-ALLOC {: node:^ :}
   node archive BUFFERS ADD-NODE
   len 1 max HEAP-BYTES {: buf:^ :}
   buf node DATA-PTR ! buf ;

: BUFFER-RELEASE ( ^n ^u8 -- ) {: archive:^ buf:^ :}
   archive BUFFERS
   begin dup @ NULL? 0= while
      dup @ DATA-PTR @ buf = if
         dup @ {: node:^ :}
         node LINK @ swap !
         node FREE-BUFFER exit
      then
      @ LINK
   repeat
   drop E-READ throw ;

: COPY-IN ( ^n str -- str ) {: archive:^ src:str :}
   archive src STR:LEN BUFFER-ALLOC {: dst:^ :}
   src STR:DATA dst src STR:LEN BYTE-COPY dst src STR:LEN >str ;

: DETACH-OWNED ( ^n -- ^n ) {: owner:^ :}
   STATE-GET
   INPUTS begin dup @ NULL? 0= while
      dup @ INPUT-OWNER @ owner = if
         dup @ {: found:^ :}
         found LINK @ swap !
         STATE-RELEASE found exit
      then
      @ LINK
   repeat
   @ STATE-RELEASE ;

\ Ends the input's descriptor, E-FS-IO when its close fails, or its inflater.
: SHUT-INPUT ( ^n -- ) {: node:^ :}
   node INPUT-KIND @ 1 = if
      node INPUT-FD @ OS-FILE:CLOSE-ERRNO 0<> if E-FS-IO throw then exit
   then
   node INPUT-KIND @ 3 = if node INPUT-STREAM @ ZLIB:INFLATE-CLOSE then ;

\ 0, or the code SHUT-INPUT threw.
: CLOSE-INPUT ( ^n -- n ) [: dup SHUT-INPUT ;] catch nip ;

: WORSE-CODE ( n n -- n ) {: a:n b:n :}
   a E-FS-IO = b E-FS-IO = or if E-FS-IO exit then
   a 0<> if a else b then ;

: CLOSE-OWNED ( ^n -- n ) {: owner:^ :}
   0 begin owner DETACH-OWNED dup NULL? 0= while
      {: input:^ :}
      input CLOSE-INPUT WORSE-CODE
      input NODE-FREE
   repeat drop ;

: CLOSE-FAILED? ( n -- bool ) OS-FILE:CLOSE-ERRNO 0<> ;

: DISCARD-NODE ( ^n -- )
   {: node:^ :}
   node CLOSE-OWNED {: inputs:n :}
   false
   node SOURCE-FD @ dup 0 >= if CLOSE-FAILED? or else drop then
   node SNAP-FD @ dup 0 >= if CLOSE-FAILED? or else drop then
   node RAW-PTR @ dup NULL? if drop else
      node RAW-LEN @ OS-FILE:UNMAP-FILE 0<> or
   then
   node SOURCE-LIVE @ 0<> if
      node SOURCE-PTR @ node SOURCE-LEN @ >str FS:CLEANUP-FORGET
      node SOURCE-PTR @ OS-FILE:UNLINK 0<> or
   then
   node FORGET-ARCHIVE
   if E-FS-IO throw then
   inputs 0<> if inputs throw then ;

;using
;using
;package
