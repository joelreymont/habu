\ sort-test.f - SORT:STABLE-SORT! orders records by key and keeps equal keys
\ in their first order; below two items it moves none, and a comparator's
\ throw leaves the array as it was. SORT:HEAP-POP! on a SORT:HEAPIFY! heap
\ takes the largest key first.
\ Run: bin/hb --load src/lib/sort-test.f

require src/lib/test/assert.f
require src/lib/sort.f

package SORT-TEST
private

10 constant ITEM-COUNT

STRUCTURE item DERIVE addr
   FIELD key n
   FIELD pos n
;STRUCTURE

ITEM-COUNT TYPED-BUFFER ITEMS item
ITEM-COUNT TYPED-BUFFER SLOTS ^item
ITEM-COUNT BUFFER: ORDER-BUF
VARIABLE CALLS

\ This file's own fixture throw, outside every lib block.
-9965 s" the sort test's comparator threw it" ERROR:CODE E-SORT-TEST-THROW

: SETUP ( -- )
   ITEM-COUNT 0 ?do
      i 3 mod i ITEMS ITEM-KEY !
      i i ITEMS ITEM-POS !
      i ITEMS i SLOTS !
   loop ;

: KEY< ( ^item ^item -- bool ) {: x:^ y:^ :}
   x ITEM-KEY @  y ITEM-KEY @  < ;

: KEY<-THROWS-6TH ( ^item ^item -- bool )
   1 CALLS +!  CALLS @ 6 = if E-SORT-TEST-THROW throw then  KEY< ;

\ The first n slots' items by first position, one digit each.
: ORDER$ ( n -- str ) {: n :}
   n 0 ?do
      i SLOTS @ ITEM-POS @ [char] 0 + >U8  ORDER-BUF i + c!
   loop
   ORDER-BUF n >str ;

: TIES ( -- )
   s" STABLE-SORT! keeps equal keys in order" T-LABEL
   SETUP  0 SLOTS ITEM-COUNT [: KEY< ;] SORT:STABLE-SORT!
   ITEM-COUNT ORDER$ s" 0369147258" T$= ;

: SORT-7 ( -- )  0 SLOTS 7 [: KEY<-THROWS-6TH ;] SORT:STABLE-SORT! ;

\ The 6th comparison falls inside the second pass.
: THROWN ( -- )
   s" a comparator's throw leaves STABLE-SORT!'s array as it was" T-LABEL
   SETUP  0 CALLS !  [: SORT-7 ;] E-SORT-TEST-THROW TTHROWSQ
   7 ORDER$ s" 0123456" T$= ;

\ Slots 2 and 3 hold keys 2 and 0, out of order.
: SHORT ( -- )
   s" zero or one item stays put" T-LABEL
   SETUP  2 SLOTS 0 [: KEY< ;] SORT:STABLE-SORT!
   ITEM-COUNT ORDER$ s" 0123456789" T$=
   2 SLOTS 1 [: KEY< ;] SORT:STABLE-SORT!
   ITEM-COUNT ORDER$ s" 0123456789" T$= ;

\ Keys 0 to 9 in order; each pop leaves the heap one item shorter.
: POPS ( -- )
   s" HEAP-POP! takes the largest key left" T-LABEL
   ITEM-COUNT 0 ?do
      i i ITEMS ITEM-KEY !  i i ITEMS ITEM-POS !  i ITEMS i SLOTS !
   loop
   0 SLOTS ITEM-COUNT [: KEY< ;] SORT:HEAPIFY!
   ITEM-COUNT 0 ?do
      0 SLOTS ITEM-COUNT i - [: KEY< ;] SORT:HEAP-POP!
      ITEM-POS @ [char] 0 + >U8  ORDER-BUF i + c!
   loop
   ORDER-BUF ITEM-COUNT >str s" 9876543210" T$= ;

: MAIN ( -- )
   T-RESET
   TIES
   THROWN
   SHORT
   POPS
   T-REPORT ;

MAIN

;package
