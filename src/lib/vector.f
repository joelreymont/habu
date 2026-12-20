\ vector.f - package VEC: a typed vector<t> that takes its elements from an
\ allocator it keeps and grows through it. COUNT elements are live; growth
\ doubles the room the block holds, so n pushes make about log2 n resize calls.
\ NEW takes one block, the header with the first elements after it; the first
\ growth moves the elements to a block of their own, which later growth
\ resizes and a TRIM to no room gives back. The header never moves.
\ No word tests a count or an index: the caller keeps a count from 0 to what
\ memory holds and AT's index within 0 to COUNT - 1. A count input is u32, so a
\ literal count below 0 or from 2^32 is rejected when the program is compiled.
\ STORAGE CLASS. CALLER-OWNED: the caller frees a vector with DELETE.

require src/lib/allocator.f
require src/lib/span.f

package VEC
public

\ A typed vector: its allocator, its elements' bytes, their count, the elements
\ the bytes hold, the bytes each takes and whether the bytes share the header's
\ block, as they do when they hold no element. The bytes of elements from count
\ to room are zero. No field holds a `t`, so every vector<t> has one layout.
STRUCTURE vector<t> OPAQUE DERIVE addr
   FIELD allocator ^ALLOC:allocator
   FIELD data ^u8
   FIELD count n
   FIELD room n
   FIELD width n
   FIELD shared bool
;STRUCTURE

private

CAST: >ELEM ( ^u8 -- ^t )
CAST: >VECTOR ( ^u8 -- ^vector<t> )
CAST: VECTOR> ( ^vector<t> -- ^u8 )

\ The header's bytes, a multiple of 16 so the elements after it keep the
\ alignment of a heap block.
: HEAD ( -- n ) [type] vector<u8> width>n 15 + -16 and ;

\ Twice the room, or k when that is more.
: ROOM-FOR ( ^vector<t> n -- n )
   {: v:^ k:n :}
   k  v VECTOR-ROOM @ 2 *  max ;

\ The block holds r elements, at least COUNT. Elements in the header's block
\ stay there for no more room than it holds, else move to a block of their own.
: REBLOCK ( ^vector<t> n -- )
   {: v:^ r:n :}
   v VECTOR-WIDTH @ {: w:n :}
   v VECTOR-ALLOCATOR @ {: al:^ :}
   v VECTOR-SHARED @ if
      r v VECTOR-ROOM @ <= if r v VECTOR-ROOM ! exit then
      al r w * ALLOC:BYTES drop {: p:^ :}
      v VECTOR-DATA @  p  v VECTOR-COUNT @ w *  BYTE-COPY
      p v VECTOR-DATA !  false v VECTOR-SHARED !
   else
      r w * 0= if
         al v VECTOR-DATA @ ALLOC:FREE
         v VECTOR> HEAD + v VECTOR-DATA !  true v VECTOR-SHARED !
      else
         al  v VECTOR-DATA @  v VECTOR-ROOM @ w *  r w *
         ALLOC:RESIZE drop  v VECTOR-DATA !
      then
   then
   r v VECTOR-ROOM ! ;

: GROW ( ^vector<t> n -- )
   {: v:^ k:n :}
   v  v k ROOM-FOR  REBLOCK ;

: CUT ( ^vector<t> n -- )
   {: v:^ k:n :}
   v VECTOR-WIDTH @ {: w:n :}
   v VECTOR-DATA @ k w * +  v VECTOR-COUNT @ k - w *  SPAN:MAKE {: s :}
   0 s SPAN:FILL
   k v VECTOR-COUNT ! ;

\ k zeroed elements of wn bytes each.
: MAKE ( ^ALLOC:allocator n n -- ^vector<t> )
   {: al:^ k:n wn:n :}
   al HEAD k wn * + ALLOC:BYTES drop >VECTOR {: v:^ :}
   al v VECTOR-ALLOCATOR !
   v VECTOR> HEAD + v VECTOR-DATA !  true v VECTOR-SHARED !
   k v VECTOR-COUNT !  k v VECTOR-ROOM !  wn v VECTOR-WIDTH !
   v ;

\ Counts computed from a live vector stay in the layout's n domain.
: RESERVE-N ( ^vector<t> n -- )
   {: v:^ k:n :}
   k v VECTOR-ROOM @ <= if exit then
   v k GROW ;
: ENSURE-N ( ^vector<t> n -- )
   {: v:^ k:n :}
   k v VECTOR-COUNT @ <= if exit then
   k v VECTOR-ROOM @ > if v k GROW then
   k v VECTOR-COUNT ! ;

public

\ Explicit native-count entry points for callers with already bounded
\ runtime sizes. Absolute-count entry points below retain u32 checking.
EXPORT VEC:ENSURE-N
EXPORT VEC:RESERVE-N

\ k live zeroed elements, which COUNT answers at once, not spare room: a vector
\ PUSH fills starts from 0 and takes room from RESERVE or RESERVE-N.
: NEW-N ( ^ALLOC:allocator n width<t> -- ^vector<t> ) width>n MAKE ;
: NEW ( ^ALLOC:allocator u32 width<t> -- ^vector<t> ) NEW-N ;

: NEW-BYTES ( ^ALLOC:allocator -- ^vector<u8> ) 0 [type] u8 NEW ;

\ The header and elements come from the allocator the region was made from;
\ the count makes live zeroed elements, as NEW's does.
: NEW-IN ( ALLOC:region<q> u32 width-in<q,t> -- ^vector<t> )
   width-in>n {: k:n wn:n :} ALLOC:>ALLOCATOR k wn MAKE ;

: COUNT ( ^vector<t> -- n ) VECTOR-COUNT @ ;

\ The allocator the header and elements come from.
: ALLOCATOR ( ^vector<t> -- ^ALLOC:allocator ) VECTOR-ALLOCATOR @ ;

: AT ( ^vector<t> n -- ^t )
   {: v:^ i:n :}
   v VECTOR-DATA @  i v VECTOR-WIDTH @ * +  >ELEM ;

: DELETE ( ^vector<t> -- )
   {: v:^ :}
   v NULL-PTR = if exit then
   v VECTOR-ALLOCATOR @ {: al:^ :}
   v VECTOR-SHARED @ 0= if al v VECTOR-DATA @ ALLOC:FREE then
   al v VECTOR> ALLOC:FREE ;

\ Room for k elements, COUNT kept; the block may move. Until COUNT passes k,
\ ENSURE, RESIZE, PUSH and APPEND neither allocate nor move the block.
: RESERVE ( ^vector<t> u32 -- ) RESERVE-N ;

\ The block may move when k passes the room it holds.
: ENSURE ( ^vector<t> u32 -- ) ENSURE-N ;

\ Below COUNT the block stays where it is.
: RESIZE-N ( ^vector<t> n -- )
   {: v:^ k:n :}
   k v VECTOR-COUNT @ < if v k CUT exit then
   v k ENSURE-N ;

: RESIZE ( ^vector<t> u32 -- ) RESIZE-N ;

\ Answers the new last element, its bytes zero, growing as ENSURE does.
: PUSH ( ^vector<t> -- ^t )
   {: v:^ :}
   v VECTOR-COUNT @ {: i:n :}
   v i 1 + ENSURE-N
   v i AT ;

\ A move of the block and DELETE end the span, as they end an AT address.
: SPAN ( ^vector<t> -- SPAN:span<t> )
   {: v:^ :}
   v VECTOR-DATA @ >ELEM  v VECTOR-COUNT @ v VECTOR-WIDTH @ *  SPAN:MAKE ;

\ The bytes as a str, ended as SPAN's span is.
: BYTES ( ^vector<u8> -- str ) SPAN SPAN:$ ;

\ COUNT grown by k, answering the span of the k new elements, which are
\ zero; the block may move, as ENSURE's does.
: EXTEND-N ( ^vector<t> n -- SPAN:span<t> )
   {: v:^ k:n :}
   v VECTOR-COUNT @ {: old:n :}
   v old k + ENSURE-N
   v SPAN old v VECTOR-WIDTH @ * SPAN:SKIP ;

: EXTEND ( ^vector<t> u32 -- SPAN:span<t> ) EXTEND-N ;

\ The elements the block holds.
: CAP ( ^vector<t> -- n ) VECTOR-ROOM @ ;

\ The block holds exactly k elements, or COUNT when that is more; the block may
\ move.
: TRIM-N ( ^vector<t> n -- )
   {: v:^ k:n :}
   v  k v VECTOR-COUNT @ max  REBLOCK ;

: TRIM ( ^vector<t> u32 -- ) TRIM-N ;

\ Reserves room for k elements and answers where the bytes at the address lie
\ afterwards: an address in the old block, live elements or not, keeps its offset.
private
: MAKE-ROOM-N ( ^vector<t> n ^u8 -- ^u8 )
   {: v:^ k:n s:^ :}
   s v VECTOR-DATA @ - {: off:n :}
   v VECTOR-ROOM @ v VECTOR-WIDTH @ * {: held:n :}
   v k RESERVE-N
   off 0 >=  off held <  and if v VECTOR-DATA @ off + exit then
   s ;

public
EXPORT VEC:MAKE-ROOM-N
: MAKE-ROOM ( ^vector<t> u32 ^u8 -- ^u8 ) MAKE-ROOM-N ;

\ The bytes of the str, appended; they may be the vector's own, though growth
\ moves the block.
: APPEND ( str ^vector<u8> -- )
   {: src:str v:^ :}
   v VECTOR-COUNT @ {: old:n :}
   v VECTOR-WIDTH @ {: w:n :}
   v old src STR:LEN + src STR:DATA BYTE-VIEW MAKE-ROOM-N {: s:^ :}
   s  v VECTOR-DATA @ old w * +  src STR:LEN w * BYTE-COPY
   old src STR:LEN + v VECTOR-COUNT ! ;

seal-package
;package
