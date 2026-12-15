\ Elements of one width in segments of SEG-N; no element moves, so at most
\ one segment's room is unused.
\ STORAGE CLASS. CALLER-OWNED: every segment lives in the allocator its
\ caller passes.

require src/lib/allocator.f
require src/lib/vector.f
require src/lib/span.f

package SPARQL
private

5 constant SEG-SHIFT
1 SEG-SHIFT lshift constant SEG-N

STRUCTURE segs<t> DERIVE addr
   FIELD allocator ^ALLOC:allocator
   FIELD segments ^VEC:vector<^u8>
   FIELD table ^^u8  \ the directory's elements, set again when they may move
   FIELD count n
;STRUCTURE

CAST: >SEG-ELEM ( ^u8 -- ^t )
CAST: >SEGS ( ^u8 -- ^segs<t> )

: SEG-NEW ( ^ALLOC:allocator -- ^segs<t> )
   {: al:^ :}
   al [type] segs<u8> width>n ALLOC:BYTES drop >SEGS {: s:^ :}
   al s SEGS-ALLOCATOR !
   al 0 [type] ^u8 VEC:NEW s SEGS-SEGMENTS !
   s ;

: SEG-COUNT ( ^segs<t> -- n ) SEGS-COUNT @ ;

\ Trusts its index: the caller keeps it below SEG-COUNT.
: SEG-AT ( ^segs<t> n width<t> -- ^t )
   width>n over SEG-N 1- and *  rot rot
   SEG-SHIFT rshift cells swap SEGS-TABLE @ swap + @
   swap +  >SEG-ELEM ;

\ Elements past the count are zero: a segment comes zeroed, and SEG-DROP
\ zeroes what it gives back.
: SEG-ENSURE ( ^segs<t> n width<t> -- )
   {: s:^ k:n w :}
   k s SEGS-COUNT @ <= if exit then
   s SEGS-SEGMENTS @ {: dir:^ :}
   k 1- SEG-SHIFT rshift 1+ {: need:n :}
   dir VEC:COUNT need < if
      begin dir VEC:COUNT need < while
         s SEGS-ALLOCATOR @  SEG-N w width>n *  ALLOC:BYTES drop
         dir VEC:PUSH !
      repeat
      dir 0 VEC:AT s SEGS-TABLE !
   then
   k s SEGS-COUNT ! ;

: SEG-PUSH ( ^segs<t> width<t> -- ^t )
   {: s:^ w :}
   s SEGS-COUNT @ {: i:n :}
   s i 1+ w SEG-ENSURE
   s i w SEG-AT ;

\ Gives back the newest element, which no fork shares and the caller
\ holds nowhere.
: SEG-DROP ( ^segs<t> width<t> -- )
   {: s:^ w :}
   s SEGS-COUNT @ 1- {: i:n :}
   0  s i w SEG-AT BYTE-VIEW w width>n SPAN:MAKE SPAN:FILL
   i s SEGS-COUNT ! ;

\ A new directory from al holding the record's full segments, and a copy
\ of a part-filled last one.
: FORK-SEGMENTS ( ^segs<t> ^ALLOC:allocator width<t> -- ^VEC:vector<^u8> )
   {: s:^ al:^ w :}
   s SEGS-SEGMENTS @ {: dir:^ :}
   s SEGS-COUNT @ SEG-N /mod {: rest:n full:n :}
   al full rest 0<> if 1+ then [type] ^u8 VEC:NEW-N {: copy:^ :}
   full 0 ?do dir i VEC:AT @ copy i VEC:AT ! loop
   rest 0<> if
      al SEG-N w width>n * ALLOC:BYTES drop {: seg:^ :}
      dir full VEC:AT @ seg rest w width>n * BYTE-COPY
      seg copy full VEC:AT !
   then copy ;

\ A record from al with the same elements, sharing full segments; a push
\ to either writes no segment of the other.
: SEG-FORK ( ^segs<t> ^ALLOC:allocator width<t> -- ^segs<t> )
   {: s:^ al:^ w :}
   al [type] segs<u8> width>n ALLOC:BYTES drop >SEGS {: f:^ :}
   al f SEGS-ALLOCATOR !
   s al w FORK-SEGMENTS {: dir:^ :}
   dir f SEGS-SEGMENTS !  dir 0 VEC:AT f SEGS-TABLE !
   s SEGS-COUNT @ f SEGS-COUNT ! f ;

;package
