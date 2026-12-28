split-str
\ Scoped C2 allocation, nonowning loans, and append-only byte allocations owned
\ by an explicit checked owner handle (rules in docs/design.md "Ownership"). The
\ WITH- scope words declare raw effects until their exact native image entries
\ receive the checker-owned scope kinds. Cleanup runs on a task-local frame
\ chain: a frame is PENDING before any allocation can return, LIVE once its
\ acquisitions are recorded, then CLOSING -> CLOSED as disposers run.
\ STORAGE CLASS. TASK-LOCAL: the chain's head cells are a TASK:+USER slot whose
\ table holds the frames, heap records made as the depth first reaches them and
\ reused after; a task's ending frees them, and main's last the process.
require src/lib/error.f
require src/lib/task.f
require src/lib/memory.f
require src/lib/number/types.f
require src/lib/heap.f
require src/lib/vector.f

package C2-MEM
private

CAST: INIT-LEN>N ( NUMBER:alloc-byte-len -- n )

0 constant CLOSED
1 constant PENDING
2 constant LIVE
3 constant CLOSING
1 constant BYTES-FRAME
2 constant INIT-FRAME

\ Each append allocation, and each chunk that holds them, starts with
\ this header; its bytes follow it.
STRUCTURE append DERIVE addr
   FIELD next nullable<append>
   FIELD length n
   FIELD disposer [ ^u8 NUMBER:alloc-byte-len -- ]
;STRUCTURE

: APPEND-HEADER-BYTES ( -- n ) [type] append width>n ;

\ c2-init-stow and c2-records-stow write state, resource, length and
\ original-bound at byte offsets 0, 16, 24 and 40: the field order is fixed.
STRUCTURE frame DERIVE addr
   FIELD state n
   FIELD prev n
   FIELD resource nullable<u8>
   FIELD length n
   FIELD disposer [ ^u8 NUMBER:alloc-byte-len -- ]
   FIELD original-bound n
   FIELD kind n
   FIELD append-head nullable<append>
   FIELD append-pending nullable<append>
   FIELD append-cursor nullable<u8>
   FIELD append-remain n
;STRUCTURE

\ A frame never moves: an owner's state holds its address.
HEAP FRAME-RECORD frame

\ Frame n of the chain is the record the table's element n holds.
STRUCTURE meta DERIVE addr
   FIELD head n FIELD depth n FIELD hook n FIELD loan-depth n FIELD init-bound n
   FIELD frames ^VEC:vector<^frame>
;STRUCTURE

\ +USER resolves this slot through the calling task's data-base. Main has the
\ same slot in its own data region, although TASK:SELF names no TCB there.
TASK:+USER META-SLOT meta

: HEAD-CELL ( -- ^n ) META-SLOT META-HEAD ;
: DEPTH-CELL ( -- ^n ) META-SLOT META-DEPTH ;
: HOOK-CELL ( -- ^n ) META-SLOT META-HOOK ;
: LOAN-DEPTH-CELL ( -- ^n ) META-SLOT META-LOAN-DEPTH ;
: INIT-BOUND-CELL ( -- ^n ) META-SLOT META-INIT-BOUND ;
: TABLE-CELL ( -- ^^VEC:vector<^frame> ) META-SLOT META-FRAMES ;

\ The index is below the table's count.
: FRAMES ( n -- ^frame ) TABLE-CELL @ swap VEC:AT @ ;

\ The table holds a frame at the depth OPEN takes next. Its room is reserved
\ before the record is taken, so the push that keeps the record cannot fail.
: FRAME-ROOM ( -- )
   TABLE-CELL @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] ^frame VEC:NEW TABLE-CELL !
   then
   TABLE-CELL @ {: table:^ :}
   DEPTH-CELL @ table VEC:COUNT < if exit then
   table table VEC:COUNT 1+ VEC:RESERVE-N
   FRAME-RECORD-NEW table VEC:PUSH ! ;

\ After DRAIN, which leaves every frame CLOSED.
: FREE-FRAMES ( -- )
   TABLE-CELL @ {: table:^ :}
   table NULL-PTR = if exit then
   table VEC:COUNT 0 ?do table i VEC:AT @ FRAME-RECORD-RELEASE loop
   table VEC:DELETE
   NULL-PTR TABLE-CELL ! ;

CAST: >APPEND ( ^u8 -- ^append )

: HEAD-FRAME ( -- ^frame )
   HEAD-CELL @ 1- FRAMES ;

: LOAN-ENTER ( -- ) 1 LOAN-DEPTH-CELL +! ;
: LOAN-LEAVE ( -- ) -1 LOAN-DEPTH-CELL +! ;

\ Called only on a live BYTES head, whose length MEM:ALLOC-BYTES returned. Its
\ CLOSING state while the adapter runs is a halted task's one cleanup record.
: DISPOSE-HEAD ( -- )
   HEAD-FRAME {: frame:^ :}
   frame FRAME-RESOURCE @ MATCH nullable
      none OF
         s" c2-memory.f: a live frame holds no resource"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF
         frame FRAME-LENGTH @ MEM:BYTES-ALLOC-LEN
         frame FRAME-DISPOSER @ execute
      ENDOF
   ;MATCH ;

\ c2-init-stow or c2-records-stow stores an INIT head's extent, 0 for an empty
\ table. The enclosing BYTES frame owns the mapping and its release.
: INIT-CLEAR ( -- )
   HEAD-FRAME {: frame:^ :}
   frame FRAME-RESOURCE @ MATCH nullable
      none OF ENDOF
      some OF {: resource:^ :}
         frame FRAME-LENGTH @ 0 ?do 0 resource i + c! loop
      ENDOF
   ;MATCH ;

: DISPOSE-APPEND ( -- )
   HEAD-FRAME FRAME-APPEND-PENDING @ MATCH nullable
      none OF
         s" c2-memory.f: no append is pending"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF {: header:^ :}
         header BYTE-VIEW APPEND-HEADER-BYTES +
         header APPEND-LENGTH @ MEM:BYTES-ALLOC-LEN
         header APPEND-DISPOSER @ execute
      ENDOF
   ;MATCH ;

: RELEASE-APPEND-CHUNK ( ^u8 NUMBER:alloc-byte-len -- )
   swap APPEND-HEADER-BYTES - swap MEM:RELEASE-BYTES ;

: FIRST-ERROR ( n n -- n ) {: first:n rc:n :}
   first 0<> if first else rc then ;

\ Moves the next append to pending: false when none is left.
: PEND-APPEND ( -- bool )
   HEAD-FRAME FRAME-APPEND-HEAD @ MATCH nullable
      none OF false ENDOF
      some OF {: header:^ :}
         header APPEND-NEXT @ HEAD-FRAME FRAME-APPEND-HEAD !
         header NULLABLE:SOME HEAD-FRAME FRAME-APPEND-PENDING !
         true
      ENDOF
   ;MATCH ;

\ CLOSE-APPENDS after a disposer threw rc: the rest run whatever they throw,
\ then rc is thrown.
: APPENDS-AFTER ( n -- )
   begin PEND-APPEND while
      [: DISPOSE-APPEND ;] catch FIRST-ERROR
      NULLABLE:NONE HEAD-FRAME FRAME-APPEND-PENDING !
   repeat throw ;

\ The first code a disposer threw is thrown once all have run.
: CLOSE-APPENDS ( -- )
   begin PEND-APPEND while
      [: DISPOSE-APPEND ;] catch
      NULLABLE:NONE HEAD-FRAME FRAME-APPEND-PENDING !
      dup 0<> if APPENDS-AFTER then drop
   repeat ;

: CLOSE-BYTES ( -- )
   NULLABLE:NONE HEAD-FRAME FRAME-APPEND-CURSOR !
   0 HEAD-FRAME FRAME-APPEND-REMAIN !
   [: CLOSE-APPENDS ;] [: DISPOSE-HEAD ;] finally ;

\ The head is a PENDING or LIVE frame this task opened and has not closed.
: CLOSE ( -- )
   TASK:DEFER-ENTER
   HEAD-FRAME {: frame:^ :}
   frame FRAME-STATE @ {: state:n :}
   CLOSING frame FRAME-STATE !
   [: state LIVE = if
      frame FRAME-KIND @ BYTES-FRAME = if CLOSE-BYTES else INIT-CLEAR then
   then ;] catch {: rc:n :}
   NULLABLE:NONE frame FRAME-RESOURCE !
   CLOSED frame FRAME-STATE !
   frame FRAME-PREV @ HEAD-CELL !
   -1 DEPTH-CELL +!
   TASK:DEFER-LEAVE
   state PENDING = if TASK:DEFER-LEAVE then
   rc 0<> if rc throw then ;

\ DRAIN after a close threw rc: the frames left close whatever they throw,
\ then rc is thrown.
: DRAIN-AFTER ( n -- )
   begin HEAD-CELL @ 0 <> while [: CLOSE ;] catch FIRST-ERROR repeat
   throw ;

\ Closes every frame left, innermost first, past a disposer's error. Every
\ scope's cleanup and FINISH run as a halt unwinds, so a task ends with none.
: DRAIN ( -- )
   begin HEAD-CELL @ 0 <> while
      [: CLOSE ;] catch dup 0<> if DRAIN-AFTER then drop
   repeat ;

\ A task's first scope registers this as its one TASK:AT-EXIT hook (main
\ registers none); a scope a later cleanup opens registers it again.
: ENDING ( -- ) [: DRAIN ;] [: FREE-FRAMES  0 HOOK-CELL ! ;] finally ;

: REGISTER-EXIT ( -- )
   TASK:SELF-N 0= if exit then
   HOOK-CELL @ 0<> if exit then
   [: ENDING ;] TASK:SELF TASK:AT-EXIT
   1 HOOK-CELL ! ;

\ Registration and the frame's record precede acquisition, so the frame is
\ pending before an allocation can return; halt is deferred until it is LIVE.
: OPEN ( -- )
   REGISTER-EXIT
   FRAME-ROOM
   TASK:DEFER-ENTER
   DEPTH-CELL @ FRAMES {: frame:^ :}
   HEAD-CELL @ frame FRAME-PREV !
   BYTES-FRAME frame FRAME-KIND !
   NULLABLE:NONE frame FRAME-APPEND-HEAD !
   NULLABLE:NONE frame FRAME-APPEND-PENDING !
   NULLABLE:NONE frame FRAME-APPEND-CURSOR !
   0 frame FRAME-APPEND-REMAIN !
   PENDING frame FRAME-STATE !
   DEPTH-CELL @ 1+ dup DEPTH-CELL ! HEAD-CELL ! ;

\ Straight-line, nonthrowing transfer immediately after MEM returns the pair.
: RECORD ( ^u8 NUMBER:alloc-byte-len [ ^u8 NUMBER:alloc-byte-len -- ] -- )
   {: resource:^ size dispose :}
   HEAD-FRAME {: frame:^ :}
   resource NULLABLE:SOME frame FRAME-RESOURCE !
   size INIT-LEN>N frame FRAME-LENGTH !
   dispose frame FRAME-DISPOSER !
   LIVE frame FRAME-STATE !
   TASK:DEFER-LEAVE ;

: INIT-OPEN ( -- )
   OPEN
   INIT-FRAME HEAD-FRAME FRAME-KIND ! ;

\ BIND's view is WITH-INIT's over a u8 `root<a>` view, whose base is the one
\ WITH-MUT allocated, so this task's live BYTES chain holds its frame.
: ROOT-FROM ( ^u8 n -- ^frame ) {: base:^ id:n :}
   id 1- FRAMES {: frame:^ :}
   frame FRAME-STATE @ LIVE =
   frame FRAME-KIND @ BYTES-FRAME = and
   frame FRAME-RESOURCE @ base NULLABLE:SOME = and if frame exit then
   base frame FRAME-PREV @ recurse ;

: ROOT-FRAME ( ^u8 -- ^frame ) HEAD-CELL @ ROOT-FROM ;

CAST: >NODE-CELL ( ^u8 -- ^^frame )

: BIND-STATE ( str -- str )
   {: base:^ bound:n :}
   base ROOT-FRAME base >NODE-CELL !
   base bound ;

\ The owner is bound, so its node is the live BYTES frame BIND found.
: OWNER-FRAME ( ^u8 -- ^frame ) >NODE-CELL @ ;

: APPEND-RECORD-BYTES ( n -- n )
   CELL 1- + CELL negate and APPEND-HEADER-BYTES + ;

\ A chunk begins with a release node in the same LIFO chain as its payloads.
\ The next chunk leaves any unused tail of the old one until owner close.
\ Answers the new chunk's first free byte.
: APPEND-CHUNK ( ^frame n -- ^u8 ) {: frame:^ record-bytes:n :}
   record-bytes APPEND-HEADER-BYTES + MEM-64K max
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES {: bytes:^ length:NUMBER:alloc-byte-len :}
   bytes >APPEND {: chunk:^ :}
   \ Register ownership before any further fallible operation or yield.
   frame FRAME-APPEND-HEAD @ chunk APPEND-NEXT !
   length INIT-LEN>N chunk APPEND-LENGTH !
   [: RELEASE-APPEND-CHUNK ;] chunk APPEND-DISPOSER !
   chunk NULLABLE:SOME frame FRAME-APPEND-HEAD !
   bytes APPEND-HEADER-BYTES + {: at:^ :}
   at NULLABLE:SOME frame FRAME-APPEND-CURSOR !
   length INIT-LEN>N APPEND-HEADER-BYTES - frame FRAME-APPEND-REMAIN !
   at ;

\ The first free byte of a chunk with room for record-bytes, a new chunk's
\ when the frame has none or too little room.
: APPEND-ROOM ( ^frame n -- ^u8 ) {: frame:^ record-bytes:n :}
   frame FRAME-APPEND-REMAIN @ record-bytes >= if
      frame FRAME-APPEND-CURSOR @ MATCH nullable
         none OF ENDOF
         some OF exit ENDOF
      ;MATCH
   then
   frame record-bytes APPEND-CHUNK ;

: APPEND-BODY ( ^frame NUMBER:alloc-byte-len [ ^u8 NUMBER:alloc-byte-len -- ] -- str )
   {: frame:^ size:NUMBER:alloc-byte-len dispose :}
   size INIT-LEN>N {: bytes:n :}
   bytes APPEND-RECORD-BYTES {: record-bytes:n :}
   frame record-bytes APPEND-ROOM {: at:^ :}
   at >APPEND {: header:^ :}
   frame FRAME-APPEND-HEAD @ header APPEND-NEXT !
   bytes header APPEND-LENGTH !
   dispose header APPEND-DISPOSER !
   header NULLABLE:SOME frame FRAME-APPEND-HEAD !
   at record-bytes + NULLABLE:SOME frame FRAME-APPEND-CURSOR !
   frame FRAME-APPEND-REMAIN @ record-bytes - frame FRAME-APPEND-REMAIN !
   at APPEND-HEADER-BYTES + bytes ;

: APPEND ( ^frame NUMBER:alloc-byte-len [ ^u8 NUMBER:alloc-byte-len -- ] -- ^u8 n )
   TASK:DEFER-ENTER
   [: APPEND-BODY ;] [: TASK:DEFER-LEAVE ;] finally ;

\ c2-init-stow is the narrow machine transfer: it validates the byte view and
\ descriptors, arms the clear-only frame, then moves the fixed cell bundle.
\ INIT-RUN's c2-invoke body catches a rejection and retires the pending frame.
: INIT-STOW ( R str n [ R str -- S str | U -- U ] stow-layout | U -- R str [ R str -- S str | U -- U ] | U )
   HEAD-FRAME BYTE-VIEW c2-init-stow
   TASK:DEFER-LEAVE ;

: RECORDS-STOW ( R str n n [ R str -- S str | U -- U ] stow-layout | U -- R str [ R str -- S str | U -- U ] | U )
   HEAD-FRAME BYTE-VIEW c2-records-stow
   TASK:DEFER-LEAVE ;

: INIT-CLOSE ( -- )
   HEAD-FRAME FRAME-ORIGINAL-BOUND @ INIT-BOUND-CELL !
   CLOSE ;

: INIT-RESTORE ( R str -- R str )
   drop INIT-BOUND-CELL @ ;

: ACQUIRE-BYTES ( NUMBER:alloc-byte-len [ ^u8 NUMBER:alloc-byte-len -- ] -- ^u8 NUMBER:alloc-byte-len )
   {: size dispose :}
   size MEM:ALLOC-BYTES {: resource:^ actual :}
   resource actual dispose RECORD
   resource actual ;

: RUN-BODY ( R [ R -- S ] -- S ) execute ;

\ The outermost scope serves a halt that stayed pending while its cleanup ran
\ under DEFER-ENTER, carrying the code its body and cleanup selected, so a
\ catch around the scope never resumes and the task's error is that code. A
\ halt already unwinding through the scope continues from c2-invoke's tail.
: FINISH ( n -- )
   HEAD-CELL @ 0= if TASK:HALT-UNWIND else drop then ;

: INIT-RUN ( R str n [ R str -- S str | U -- U ] stow-layout | U -- S str | U )
   INIT-OPEN
   [: INIT-STOW RUN-BODY ;] [: INIT-CLOSE ;] [: FINISH ;] c2-invoke
   INIT-RESTORE ;

: RECORDS-RUN ( R str n n [ R str -- S str | U -- U ] stow-layout | U -- S str | U )
   INIT-OPEN
   [: RECORDS-STOW RUN-BODY ;] [: INIT-CLOSE ;] [: FINISH ;] c2-invoke
   INIT-RESTORE ;

: INVOKE ( R [ R -- S | U -- U ] | U -- S | U )
   [: RUN-BODY ;] [: CLOSE ;] [: FINISH ;] c2-invoke ;

: RUN ( R [ R -- S | U -- U ] | U -- S | U )
   OPEN
   INVOKE ;

CAST: ALLOC-LEN>N ( NUMBER:alloc-byte-len -- n )

: ALLOC-RUN ( R NUMBER:alloc-byte-len [ R str -- S str | U -- U ] | U -- S | U )
   {: body :}
   [: MEM:RELEASE-BYTES ;] ACQUIRE-BYTES {: resource:^ size:NUMBER:alloc-byte-len :}
   resource size ALLOC-LEN>N body execute 2drop ;

\ A child callback's returned control cells carry no disposal authority.
: LOAN-BODY ( R str [ R str -- S str ] -- S str )
   execute ;

: LOAN-RUN ( R str [ R str -- S str | U -- U ] | U -- S str | U )
   LOAN-ENTER
   [: LOAN-BODY ;] [: LOAN-LEAVE ;] finally ;

\ The view representation casts: a view is two cells, base and byte bound.
\ Only C2-MEM's private section may pack; a pack keeps or narrows the cells it
\ unpacked, or wraps the fresh allocation APPEND returns (ALLOC-DISPOSE).
CAST: READ-UNPACK ( read-view<p,q,u8> -- ^u8 n )
CAST: MUT-UNPACK ( mut-view<p,q,a,u8> -- ^u8 n )
CAST: READ-PACK ( ^u8 n -- read-view<p,q,u8> )
CAST: MUT-PACK ( ^u8 n -- mut-view<p,q,a,u8> )

public

: WITH-MUT ( R NUMBER:alloc-byte-len [ R ^u8 n -- S ^u8 n | U -- U ] | U -- S | U )
   [: ALLOC-RUN ;] RUN ;

: WITH-READ ( R ^u8 n [ R ^u8 n -- S ^u8 n | U -- U ] | U -- S ^u8 n | U )
   {: parent:^ bound:n callback :}
   parent bound callback LOAN-RUN 2drop parent bound ;

: WITH-MUT-LOAN ( R ^u8 n [ R ^u8 n -- S ^u8 n | U -- U ] | U -- S ^u8 n | U )
   {: parent:^ bound:n callback :}
   parent bound callback LOAN-RUN 2drop parent bound ;

\ WITH-INIT's callback may declare `forall<i inside [l,T],[ ... ]>`: fresh `i`
\ is inside the byte view's lifetime `l` and every scope dependency of the
\ initial record `T`. It takes a live unique byte view and a complete,
\ non-unique, non-stale fixed-cell product; a short capacity, incompatible
\ field schema, open, unique or stale record, raw or shared authority,
\ incompatible callback, or escape of `i` rejects. Return clears the
\ initialized extent and restores the original view and bound; throw and task
\ halt close the scope.
: WITH-INIT ( R ^u8 n n [ R ^u8 n -- S ^u8 n | U -- U ] stow-layout | U -- S ^u8 n | U )
   INIT-RUN ;

\ WITH-RECORDS gives a table one owning scope: a unique byte view, a
\ nonnegative count (zero is valid) and a committed, non-owning `DERIVE init`
\ seed whose count times record size fits the original bound. Under
\ `forall<i inside [l,T],...>` its callback gets opaque linear
\ `records<p,i,a,T>`. Closing the table clears the whole initialized extent
\ once and restores the original bound.
: WITH-RECORDS ( R ^u8 n n n [ R ^u8 n -- S ^u8 n | U -- U ] stow-layout | U -- S ^u8 n | U )
   RECORDS-RUN ;

\ WITH-RECORD takes a zero-based index below the count and lends
\ `mut-view<p,j,a,init<i,T>>` under `forall<j inside i,...>`; `j` cannot
\ escape, and the element is neither reconstructed nor cleared on return.
: WITH-RECORD ( R ^u8 n n [ R ^u8 n -- S ^u8 n | U -- U ] n n n | U -- S ^u8 n | U )
   {: width:n stride:n align:n :}
   {: base:^ count:n index:n callback :}
   base index stride * + stride callback LOAN-RUN 2drop
   base count ;

\ WITH-FIELD name borrows an initialized field of the receiver's committed
\ instantiated schema: a live unique `mut-view<p,i,a,init<i,T>>` lends a child
\ with field type `F`, fresh scope `j` inside `i`, init scope `i` and region
\ `field(a,name)`; throw and task halt close the child loan.
\ The field offset and extent are emitted from the checker's committed layout
\ fact for this exact call. The callback owns only that span; the parent's
\ original base and bound return unchanged even when the field was edited.
: WITH-FIELD ( R ^u8 n [ R ^u8 n -- S ^u8 n | U -- U ] n n | U -- S ^u8 n | U )
   {: off:n extent:n :}
   {: base:^ bound:n callback :}
   base off + extent callback LOAN-RUN 2drop
   base bound ;

\ The index is below the view's bound.
: BYTE@ ( read-view<p,q,u8> n -- u8 read-view<p,q,u8> )
   {: idx:n :}
   dup READ-UNPACK drop {: base:^ :}
   base idx + c@ swap ;

\ The index is below the view's bound.
: MUT-BYTE@ ( mut-view<p,q,a,u8> n -- u8 mut-view<p,q,a,u8> )
   swap MUT-UNPACK {: idx:n base:^ bound:n :}
   base idx + c@ base bound MUT-PACK ;

\ The index is below the view's bound.
: MUT-BYTE! ( mut-view<p,q,a,u8> n u8 -- mut-view<p,q,a,u8> )
   rot MUT-UNPACK {: idx:n value:u8 base:^ bound:n :}
   value base idx + c!
   base bound MUT-PACK ;

\ The offset and count lie within the view's bound.
: SLICE ( read-view<p,q,u8> n n -- read-view<p,q,u8> )
   {: off:n count:n :}
   READ-UNPACK drop {: base:^ :}
   base off + count READ-PACK ;

\ The count lies within the view's bound.
: PREFIX ( mut-view<p,q,a,u8> n -- mut-view<p,q,a,u8> )
   {: count:n :}
   MUT-UNPACK drop {: base:^ :}
   base count MUT-PACK ;

: LENGTH ( read-view<p,q,u8> -- n read-view<p,q,u8> )
   dup READ-UNPACK nip swap ;

: MUT-LENGTH ( mut-view<p,q,a,u8> -- n mut-view<p,q,a,u8> )
   MUT-UNPACK {: base:^ bound:n :}
   bound base bound MUT-PACK ;

STRUCTURE owner-state OPAQUE FIELD node nullable<frame> ;STRUCTURE
STRUCTURE owner<a,b,c> OPAQUE FIELD state mut-view<a,b,c,init<b,owner-state>> ;STRUCTURE

private

CAST: OWNER-VIEW-UNPACK ( mut-view<p,i,a,init<i,owner-state>> -- ^u8 n )
CAST: OWNER-VIEW-PACK ( ^u8 n -- mut-view<p,i,a,init<i,owner-state>> )
\ APPEND stores a raw disposer and calls it with the allocation's base and
\ length; calling the cast disposer packs those cells into the view it takes.
CAST: >CELL-DISPOSER ( [ mut-view<p,q,a,u8> -- ] -- [ ^u8 n -- ] )
CAST: >ALLOC-DISPOSER ( [ ^u8 n -- ] -- [ ^u8 NUMBER:alloc-byte-len -- ] )

public

: OWNER-SIZE ( -- NUMBER:alloc-byte-len ) 8 MEM:BYTES-ALLOC-LEN ;
: SEED-OWNER ( -- owner-state ) NULLABLE:NONE OWNER-STATE-MAKE ;
: BIND ( mut-view<p,i,root<a>,init<i,owner-state>> -- owner<p,i,root<a>> ) OWNER-VIEW-UNPACK BIND-STATE OWNER-VIEW-PACK OWNER-MAKE ;
: UNBIND ( owner<p,i,a> -- mut-view<p,i,a,init<i,owner-state>> ) OWNER-UNMAKE ;

\ The disposer consumes the allocation's unique view at the owner's close.
: ALLOC-DISPOSE ( owner<p,i,a> NUMBER:alloc-byte-len [ mut-view<p,p,fresh-region-b,u8> -- ] -- owner<p,i,a> mut-view<p,p,fresh-region-b,u8> )
   >CELL-DISPOSER >ALLOC-DISPOSER {: size:NUMBER:alloc-byte-len dispose :}
   OWNER-UNMAKE OWNER-VIEW-UNPACK {: base:^ bound:n :}
   base OWNER-FRAME size dispose APPEND {: resource:^ extent:n :}
   base bound OWNER-VIEW-PACK OWNER-MAKE resource extent MUT-PACK ;

: PUBLISH ( mut-view<p,l,a,u8> -- read-view<p,l,u8> ) MUT-UNPACK READ-PACK ;

: ALLOC ( owner<p,i,a> NUMBER:alloc-byte-len -- owner<p,i,a> mut-view<p,p,fresh-region-a,u8> )
   [: PUBLISH drop ;] ALLOC-DISPOSE ;

\ Only C2-MEM's private section packs a view, so no later source may reopen it.
seal-package

;package
