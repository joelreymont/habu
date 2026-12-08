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
require src/lib/arena.f
require src/lib/span.f
require src/lib/adt/nullable.f
require src/lib/task.f
require src/lib/fork-child.f

package ZIP
using FFI
using MEM

$7FFFFFFFFFFFFFFF constant MAX-SIZE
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

STRUCTURE entry-rec DERIVE addr
   FIELD link nullable<entry-rec>
   FIELD id n
   FIELD index n
;STRUCTURE

STRUCTURE buffer-rec DERIVE addr
   FIELD link nullable<buffer-rec>
   FIELD data ^u8
;STRUCTURE

\ A split archive's part-starts hold each part's first byte's offset in the
\ snapshot, which holds them in order, and part-count how many; 0 for one
\ file. Added holds the members ADD staged, in its order, each linked to the
\ next.
STRUCTURE archive-rec DERIVE addr
   FIELD link nullable<archive-rec>
   FIELD id n
   FIELD entries nullable<entry-rec>
   FIELD buffers nullable<buffer-rec>
   FIELD mode n
   FIELD path-ptr ^u8
   FIELD path-len n
   FIELD raw-ptr nullable<u8>
   FIELD raw-len n
   FIELD members ^n
   FIELD member-count n
   FIELD end-off n
   FIELD directory-off n
   FIELD directory-size n
   FIELD zip-base n
   FIELD prefix-size n
   FIELD directory-tail n
   FIELD out-len n
   FIELD out-directory n
   FIELD temp-fd n
   FIELD end64-off n
   FIELD dirty n
   FIELD source-ptr ^u8
   FIELD source-len n
   FIELD source-fd n
   FIELD snap-fd n
   FIELD source-live n
   FIELD copy-buf ^u8
   FIELD directory-ptr ^u8
   FIELD raw-scratch ^u8
   FIELD arena ^ARENA:arena
   FIELD part-starts SPAN:span<n>
   FIELD part-count n
   FIELD added ^n
;STRUCTURE

\ Phase: a new input is LIVE; libz's stream end moves a deflated one to
\ STREAM-ENDED; INPUT-END's checks move any input to DONE. Kind: 0 a pending
\ replacement, 1 the snapshot, 2 a stored member, 3 a deflated one. A deflated
\ input's compressed bytes are read into packed, PACKED-ROOM of them; fed
\ counts those read, and pos to fill is the span libz has not taken.
STRUCTURE input-rec DERIVE addr
   FIELD link nullable<input-rec>
   FIELD id n
   FIELD stream ^ZLIB:zstream
   FIELD owner ^archive-rec
   FIELD off n
   FIELD len n
   FIELD crc n
   FIELD expect n
   FIELD data ^u8
   FIELD phase n
   FIELD last n
   FIELD kind n
   FIELD fd n
   FIELD payload n
   FIELD compressed n
   FIELD fed n
   FIELD pos n
   FIELD fill n
   FIELD packed nullable<u8>
;STRUCTURE
0 constant LIVE
1 constant STREAM-ENDED
2 constant DONE

HEAP ARCHIVE-RECS archive-rec
HEAP INPUT-RECS input-rec
HEAP BUFFER-RECS buffer-rec
ARENA ENTRY-RECS entry-rec

TYPED-VARIABLE ARCHIVES nullable<archive-rec> SCRATCH-ONLY
TYPED-VARIABLE INPUTS nullable<input-rec> SCRATCH-ONLY
\ Carried into a built program, so no later archive or input gets a kept
\ handle's number.
variable SERIAL

: NULL? ( ^a -- bool ) >CELL 0= ;

: HEAP-BYTES ( n -- ^u8 ) HEAP:ALLOCATOR swap ALLOC:BYTES drop ;
: HEAP-FREE ( ^u8 -- ) HEAP:ALLOCATOR swap ALLOC:FREE ;
: BYTES-FREE ( str -- ) {: b:str :}
   b STR:DATA b STR:LEN BYTES-ALLOC-LEN RELEASE-BYTES ;

: INPUT-FREE ( ^input-rec -- ) {: node:^ :}
   node INPUT-REC-PACKED @
   MATCH nullable none OF ENDOF some OF HEAP-FREE ENDOF ;MATCH
   node INPUT-RECS-RELEASE ;

: INPUT-PACKED ( ^input-rec -- ^u8 )
   INPUT-REC-PACKED @
   MATCH nullable none OF E-READ throw ENDOF some OF ENDOF ;MATCH ;

: NEXT-ID-LOCKED ( -- n )
   SERIAL @ MAX-SIZE = if E-SIZE throw then
   1 SERIAL +! SERIAL @ ;

: NEXT-ID ( -- n )
   STATE-GET [: NEXT-ID-LOCKED ;] [: STATE-RELEASE ;] finally ;

: SIZE-CHECK ( n -- )
   dup 0 < if E-SIZE throw then
   MAX-SIZE >= if E-SIZE throw then ;

\ Len bytes the archive holds until it is forgotten.
: ARENA-RESERVE ( ^archive-rec n -- ^u8 )
   {: archive:^ len:n :}
   len SIZE-CHECK
   archive ARCHIVE-REC-ARENA @ len ARENA:ALLOC drop ;

\ A list is a cell holding none or its first record, whose link cell holds
\ the next. STOP? is true at none or at a record pred takes.
: STOP? ( ^nullable<t> [ ^t -- bool ] -- bool ) {: cell:^ pred :}
   cell @ MATCH nullable
      none OF true ENDOF
      some OF pred execute ENDOF
   ;MATCH ;

: NEXT-LINK ( ^nullable<t> [ ^t -- ^nullable<t> ] -- ^nullable<t> )
   {: cell:^ link :}
   cell @ MATCH nullable
      none OF cell ENDOF
      some OF link execute ENDOF
   ;MATCH ;

\ The cell holding the first record pred takes, else the one holding none.
: LINK-OF ( ^nullable<t> [ ^t -- bool ] [ ^t -- ^nullable<t> ]
      -- ^nullable<t> )
   {: pred link :}
   begin dup pred STOP? 0= while link NEXT-LINK repeat ;

\ The record cell holds, unlinked; none leaves the list as it is.
: UNLINK ( ^nullable<t> [ ^t -- ^nullable<t> ] -- nullable<t> )
   {: cell:^ link :}
   cell @ dup MATCH nullable
      none OF ENDOF
      some OF link execute @ cell ! ENDOF
   ;MATCH ;

: ARCHIVE-FIND ( n -- nullable<archive-rec> ) {: wanted:n :}
   ARCHIVES [: ARCHIVE-REC-ID @ wanted = ;]
   [: ARCHIVE-REC-LINK ;] LINK-OF @ ;

: ARCHIVE-NODE ( archive -- ^archive-rec )
   ARCHIVE>N STATE-GET ARCHIVE-FIND STATE-RELEASE
   MATCH nullable none OF E-HANDLE throw ENDOF some OF ENDOF ;MATCH ;

: ENTRY-NODE ( ^archive-rec entry -- ^entry-rec )
   ENTRY>N {: archive:^ wanted:n :}
   archive ARCHIVE-REC-ENTRIES [: ENTRY-REC-ID @ wanted = ;]
   [: ENTRY-REC-LINK ;] LINK-OF @
   MATCH nullable none OF E-ENTRY throw ENDOF some OF ENDOF ;MATCH ;

: ENTRY-INDEX ( ^archive-rec entry -- n ) ENTRY-NODE ENTRY-REC-INDEX @ ;

: ADD-ENTRY ( ^archive-rec n n -- ) {: archive:^ ident:n idx:n :}
   archive ARCHIVE-REC-ARENA @ ENTRY-RECS-NEW {: node:^ :}
   ident node ENTRY-REC-ID ! idx node ENTRY-REC-INDEX !
   archive ARCHIVE-REC-ENTRIES @ node ENTRY-REC-LINK !
   node NULLABLE:SOME archive ARCHIVE-REC-ENTRIES ! ;

: INPUT-FIND ( n -- nullable<input-rec> ) {: wanted:n :}
   INPUTS [: INPUT-REC-ID @ wanted = ;]
   [: INPUT-REC-LINK ;] LINK-OF @ ;

: INPUT-NODE ( input -- ^input-rec )
   INPUT>N STATE-GET INPUT-FIND STATE-RELEASE
   MATCH nullable none OF E-HANDLE throw ENDOF some OF ENDOF ;MATCH ;

: REGISTER-INPUT ( ^input-rec -- input ) {: node:^ :}
   STATE-GET
   INPUTS @ node INPUT-REC-LINK ! node NULLABLE:SOME INPUTS !
   STATE-RELEASE
   node INPUT-REC-ID @ >INPUT ;

: UNREGISTER-INPUT ( ^input-rec -- ) {: node:^ :}
   STATE-GET
   INPUTS [: node = ;] [: INPUT-REC-LINK ;] LINK-OF
   [: INPUT-REC-LINK ;] UNLINK drop
   STATE-RELEASE ;

: REGISTER ( -- archive )
   NEXT-ID ARCHIVE-RECS-NEW {: ident:n node:^ :}
   ident node ARCHIVE-REC-ID !
   -1 node ARCHIVE-REC-SOURCE-FD ! -1 node ARCHIVE-REC-SNAP-FD !
   ARENA:NEW node ARCHIVE-REC-ARENA !
   STATE-GET
   ARCHIVES @ node ARCHIVE-REC-LINK ! node NULLABLE:SOME ARCHIVES !
   STATE-RELEASE
   ident >ARCHIVE ;

: UNREGISTER ( ^archive-rec -- ) {: node:^ :}
   STATE-GET
   ARCHIVES [: node = ;] [: ARCHIVE-REC-LINK ;] LINK-OF
   [: ARCHIVE-REC-LINK ;] UNLINK drop
   STATE-RELEASE ;

: FREE-BUFFER ( ^buffer-rec -- ) {: node:^ :}
   node BUFFER-REC-DATA @ HEAP-FREE node BUFFER-RECS-RELEASE ;

\ True while the list held a buffer, which it frees.
: FREE-FIRST? ( ^archive-rec -- bool )
   ARCHIVE-REC-BUFFERS [: BUFFER-REC-LINK ;] UNLINK
   MATCH nullable
      none OF false ENDOF
      some OF FREE-BUFFER true ENDOF
   ;MATCH ;

: FORGET-ARCHIVE ( ^archive-rec -- ) {: node:^ :}
   node UNREGISTER
   node ARCHIVE-REC-ARENA @ ARENA:RELEASE
   begin node FREE-FIRST? 0= until
   node ARCHIVE-RECS-RELEASE ;

: BUFFER-ALLOC ( ^archive-rec n -- ^u8 ) {: archive:^ len:n :}
   len SIZE-CHECK BUFFER-RECS-NEW {: node:^ :}
   archive ARCHIVE-REC-BUFFERS @ node BUFFER-REC-LINK !
   node NULLABLE:SOME archive ARCHIVE-REC-BUFFERS !
   len 1 max HEAP-BYTES {: buf:^ :}
   buf node BUFFER-REC-DATA ! buf ;

: BUFFER-RELEASE ( ^archive-rec ^u8 -- ) {: archive:^ buf:^ :}
   archive ARCHIVE-REC-BUFFERS [: BUFFER-REC-DATA @ buf = ;]
   [: BUFFER-REC-LINK ;] LINK-OF [: BUFFER-REC-LINK ;] UNLINK
   MATCH nullable
      none OF E-READ throw ENDOF
      some OF FREE-BUFFER ENDOF
   ;MATCH ;

: COPY-IN ( ^archive-rec str -- str ) {: archive:^ src:str :}
   archive src STR:LEN BUFFER-ALLOC {: dst:^ :}
   src STR:DATA dst src STR:LEN BYTE-COPY dst src STR:LEN >str ;

: DETACH-OWNED ( ^archive-rec -- nullable<input-rec> ) {: owner:^ :}
   STATE-GET
   INPUTS [: INPUT-REC-OWNER @ owner = ;] [: INPUT-REC-LINK ;] LINK-OF
   [: INPUT-REC-LINK ;] UNLINK
   STATE-RELEASE ;

\ Ends the input's descriptor, E-FS-IO when its close fails, or its inflater.
: SHUT-INPUT ( ^input-rec -- ) {: node:^ :}
   node INPUT-REC-KIND @ 1 = if
      node INPUT-REC-FD @ OS-FILE:CLOSE-ERRNO 0<> if E-FS-IO throw then
      exit
   then
   node INPUT-REC-KIND @ 3 = if
      node INPUT-REC-STREAM @ ZLIB:INFLATE-CLOSE
   then ;

\ 0, or the code SHUT-INPUT threw.
: CLOSE-INPUT ( ^input-rec -- n ) [: dup SHUT-INPUT ;] catch nip ;

: WORSE-CODE ( n n -- n ) {: a:n b:n :}
   a E-FS-IO = b E-FS-IO = or if E-FS-IO exit then
   a 0<> if a else b then ;

: CLOSE-ONE ( n ^input-rec -- n ) {: input:^ :}
   input CLOSE-INPUT WORSE-CODE input INPUT-FREE ;

\ True while the archive owned an input, which it closes and frees.
: CLOSE-NEXT ( n ^archive-rec -- n bool )
   DETACH-OWNED MATCH nullable
      none OF false ENDOF
      some OF CLOSE-ONE true ENDOF
   ;MATCH ;

: CLOSE-OWNED ( ^archive-rec -- n ) {: owner:^ :}
   0 begin owner CLOSE-NEXT 0= until ;

: CLOSE-FAILED? ( n -- bool ) OS-FILE:CLOSE-ERRNO 0<> ;

: UNMAP-FAILED? ( ^archive-rec -- bool ) {: node:^ :}
   node ARCHIVE-REC-RAW-PTR @ MATCH nullable
      none OF false ENDOF
      some OF node ARCHIVE-REC-RAW-LEN @ OS-FILE:UNMAP-FILE 0<> ENDOF
   ;MATCH ;

: DISCARD-NODE ( ^archive-rec -- )
   {: node:^ :}
   node CLOSE-OWNED {: inputs:n :}
   false
   node ARCHIVE-REC-SOURCE-FD @ dup 0 >= if CLOSE-FAILED? or else drop then
   node ARCHIVE-REC-SNAP-FD @ dup 0 >= if CLOSE-FAILED? or else drop then
   node UNMAP-FAILED? or
   node ARCHIVE-REC-SOURCE-LIVE @ 0<> if
      node ARCHIVE-REC-SOURCE-PTR @ node ARCHIVE-REC-SOURCE-LEN @ >str
      FS:CLEANUP-FORGET
      node ARCHIVE-REC-SOURCE-PTR @ OS-FILE:UNLINK 0<> or
   then
   node FORGET-ARCHIVE
   if E-FS-IO throw then
   inputs 0<> if inputs throw then ;

;using
;using
;package
