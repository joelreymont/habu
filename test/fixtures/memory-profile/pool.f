\ Under `hb --memory-profile FILE --load` this `-- FILE`: takes pool blocks
\ smaller than a page through ARENA-ALLOC-BYTES, writes each at both ends,
\ gives the last back and keeps the rest to the exit snapshot; prints how far
\ the first take that mapped no chunk moved the live asked bytes FILE's header
\ holds, -1 when none did. test/memory-profile.f reads whose the blocks are.
require src/lib/fs.f
require src/lib/os-file.f

package MEMORY-PROFILE-POOL
private

$400 constant BYTES       \ a whole pool block
8 constant COUNT
24 constant H-EVENTS
104 constant H-LIVE
create HEAD 112 allot     \ the profile header's cells, through its live bytes
variable FD
variable MOVED

: HEADER ( -- )
   FD @ HEAD 112 0 OS-FILE:PREAD 112 <> if
      s" pool: the profile's header cannot be read" EXIT-STATUS:IOERR die
   then ;
: HEAD@ ( n -- n ) HEAD + CELL-VIEW @ ;

\ A block taken and written; the live bytes its take moved, when the note was
\ its one event.
: TAKE ( -- ^u8 )
   HEADER  H-EVENTS HEAD@  H-LIVE HEAD@ {: e0:n l0:n :}
   BYTES ARENA-ALLOC-BYTES {: b:^ :}
   HEADER
   H-EVENTS HEAD@ e0 - 1 =  MOVED @ 0< and if H-LIVE HEAD@ l0 - MOVED ! then
   1 b c!  1 b BYTES 1- + c!
   b ;

: KEEP ( -- )
   COUNT 1- 0 ?do TAKE drop loop
   TAKE BYTES ARENA-UNMAP ;

public

: RUN ( -- )
   0 SCRIPT-ARGV$ FS:>PATHZ OS-FILE:OPEN-RD FD !
   -1 MOVED !
   KEEP  MOVED @ . cr ;

;package
MEMORY-PROFILE-POOL:RUN
