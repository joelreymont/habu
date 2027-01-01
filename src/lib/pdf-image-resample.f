\ Pull nearest source samples on the PDF unit square. Both axes advance
\ with quotient/remainder (no overflowing coordinate products). Source rows
\ are consumed once; vertical enlargement reuses the full window when it fits, otherwise one row spool.
require src/lib/pdf.f
require src/lib/pdf-image-stream.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f
require src/lib/spool.f

package PDF-IMAGE-RESAMPLE
private
STRUCTURE axis DERIVE addr
   FIELD source n
   FIELD target n
   FIELD sample n
   FIELD phase n
   FIELD step n
   FIELD extra n
   FIELD position n
;STRUCTURE
: AXIS-RESET ( ^axis -- )
   {: a:^ :} a AXIS-SOURCE @ 2 / a AXIS-TARGET @ /mod
   a AXIS-SAMPLE ! a AXIS-PHASE ! 0 a AXIS-POSITION ! ;
: AXIS-NEW ( n n ^axis -- )
   {: source:n target:n a:^ :}
   source a AXIS-SOURCE ! target a AXIS-TARGET !
   source target /mod a AXIS-STEP ! a AXIS-EXTRA ! a AXIS-RESET ;
: STEP ( ^axis -- bool )
   {: a:^ :} 1 a AXIS-POSITION +!
   a AXIS-POSITION @ a AXIS-TARGET @ = if true exit then
   a AXIS-STEP @ a AXIS-SAMPLE +!
   a AXIS-TARGET @ a AXIS-EXTRA @ - {: until:n :}
   a AXIS-PHASE @ until >= if 1 a AXIS-SAMPLE +! until negate a AXIS-PHASE +!
   else a AXIS-EXTRA @ a AXIS-PHASE +! then false ;
public
STRUCTURE resample OPAQUE DERIVE addr
   FIELD source ^PDF-IMAGE-STREAM:reader
   FIELD x axis
   FIELD y axis
   FIELD bits n
   FIELD row-bytes n
   FIELD next-row n
   FIELD active-row n
   FIELD read-at n
   FIELD window ^VEC:vector<u8>
   FIELD window-from n
   FIELD window-count n
   FIELD spool ^SPOOL:stream
;STRUCTURE
private
4096 constant WINDOW
: READ ( ^resample n -- str )
   {: r:^ count:n :}
   r RESAMPLE-WINDOW @ VEC:BYTES 0 count STR:SLICE {: bytes:str :}
   r RESAMPLE-SOURCE @ bytes STR:DATA count SPAN:MAKE PDF-IMAGE-STREAM:READ count <> if PDF:E-SYNTAX throw then bytes ;
: DISCARD ( ^resample n -- )
   {: r:^ length:n :} length begin dup 0 > while {: left:n :}
      left WINDOW min {: n:n :} r n READ drop left n -
   repeat drop ;
: FINISH-ROW ( ^resample -- )
   {: r:^ :} r RESAMPLE-ACTIVE-ROW @ 0< if exit then
   r r RESAMPLE-ROW-BYTES @ r RESAMPLE-READ-AT @ - DISCARD
   r RESAMPLE-ROW-BYTES @ r RESAMPLE-READ-AT ! ;
: RETAIN-ROW ( ^resample -- )
   {: r:^ :} r RESAMPLE-SPOOL @ {: spool:^ :} spool SPOOL:RESET
   r RESAMPLE-ROW-BYTES @ begin dup 0 > while {: left:n :}
      left WINDOW min {: n:n :} r n READ spool SPOOL:APPEND left n -
   repeat drop r RESAMPLE-ROW-BYTES @ r RESAMPLE-READ-AT ! ;
: ROW ( ^resample n -- )
   {: r:^ desired:n :}
   desired r RESAMPLE-ACTIVE-ROW @ = if exit then
   r FINISH-ROW
   desired r RESAMPLE-NEXT-ROW @ - 0 ?do r r RESAMPLE-ROW-BYTES @ DISCARD loop
   desired r RESAMPLE-ACTIVE-ROW ! desired 1+ r RESAMPLE-NEXT-ROW !
   0 r RESAMPLE-WINDOW-COUNT ! 0 r RESAMPLE-READ-AT !
   r RESAMPLE-SPOOL @ NULL-PTR <> if r RETAIN-ROW then ;
: WINDOW-CONTAINS? ( ^resample n -- bool )
   {: r:^ at:n :} at r RESAMPLE-WINDOW-FROM @ - dup 0 >= swap r RESAMPLE-WINDOW-COUNT @ < and ;
: SPOOL-WINDOW ( ^resample n -- )
   {: r:^ at:n :}
   at WINDOW / WINDOW * {: from:n :}
   r RESAMPLE-ROW-BYTES @ from - WINDOW min {: count:n :}
   r RESAMPLE-SPOOL @ from r RESAMPLE-WINDOW @ VEC:BYTES STR:DATA count SPAN:MAKE SPOOL:READ-AT
   from r RESAMPLE-WINDOW-FROM ! count r RESAMPLE-WINDOW-COUNT ! ;
: SOURCE-WINDOW ( ^resample -- )
   {: r:^ :} r RESAMPLE-READ-AT @ {: from:n :}
   r RESAMPLE-ROW-BYTES @ from - WINDOW min {: count:n :}
   count 0 <= if PDF:E-SYNTAX throw then r count READ drop
   from r RESAMPLE-WINDOW-FROM ! count r RESAMPLE-WINDOW-COUNT ! from count + r RESAMPLE-READ-AT ! ;
: SAMPLE-BYTE ( ^resample n -- n )
   {: r:^ at:n :}
   r at WINDOW-CONTAINS? 0= if
      r RESAMPLE-SPOOL @ NULL-PTR <> if r at SPOOL-WINDOW
      else begin r at WINDOW-CONTAINS? 0= while r SOURCE-WINDOW repeat then
   then r RESAMPLE-WINDOW @ at r RESAMPLE-WINDOW-FROM @ - VEC:AT c@ ;
public
: OPEN ( ^PDF-IMAGE-STREAM:reader n n n n n ^ARENA:arena -- ^resample )
   {: source:^ mw:n mh:n bw:n bh:n bits:n a:^ :}
   mw 0 <= mh 0 <= or bw 0 <= or bh 0 <= or bits 1 <> bits 8 <> and or if PDF:E-SYNTAX throw then
   a ARENA:ALLOCATOR {: al:^ :} al [type] resample ALLOC:NEW {: r:^ :}
   source r RESAMPLE-SOURCE ! mw bw r RESAMPLE-X AXIS-NEW mh bh r RESAMPLE-Y AXIS-NEW
   bits r RESAMPLE-BITS ! bits 1 = if mw 8 / mw 8 mod 0<> if 1+ then else mw then r RESAMPLE-ROW-BYTES !
   al WINDOW [type] u8 VEC:NEW-N r RESAMPLE-WINDOW ! -1 r RESAMPLE-ACTIVE-ROW !
   mh bh < r RESAMPLE-ROW-BYTES @ WINDOW > and if a SPOOL:OPEN r RESAMPLE-SPOOL ! then r ;
: NEXT ( ^resample -- n )
   {: r:^ :} r RESAMPLE-X {: x:^ :} r RESAMPLE-Y {: y:^ :}
   y AXIS-POSITION @ y AXIS-TARGET @ >= if PDF:E-SYNTAX throw then
   x AXIS-POSITION @ 0= if r y AXIS-SAMPLE @ ROW then
   x AXIS-SAMPLE @ {: at:n :}
   r RESAMPLE-BITS @ 1 = if r at 8 / SAMPLE-BYTE 7 at 8 mod - rshift 1 and
   else r at SAMPLE-BYTE then {: value:n :}
   x STEP if x AXIS-RESET y STEP drop then value ;
: FINISH ( ^resample -- )
   {: r:^ :}
   r RESAMPLE-Y AXIS-POSITION @ r RESAMPLE-Y AXIS-TARGET @ <> if PDF:E-SYNTAX throw then
   r FINISH-ROW
   r RESAMPLE-Y AXIS-SOURCE @ r RESAMPLE-NEXT-ROW @ - 0 ?do r r RESAMPLE-ROW-BYTES @ DISCARD loop
   r RESAMPLE-SOURCE @ r RESAMPLE-WINDOW @ VEC:BYTES STR:DATA 1 SPAN:MAKE PDF-IMAGE-STREAM:READ 0<> if PDF:E-SYNTAX throw then
   r RESAMPLE-SPOOL @ dup NULL-PTR <> if SPOOL:RESET else drop then ;
;package
