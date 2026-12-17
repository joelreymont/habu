\ collate-conformance-test.f - COLLATE:KEY against the pinned CLDR root
\ conformance file, CollationTest_CLDR_NON_IGNORABLE_SHORT.txt: each line's
\ key, a tie broken by its NFD (the identical level), is at least the key of
\ the line before. A line holding a surrogate is no UTF-8 text and is
\ skipped; the line after it is compared with the last line kept.

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/string-option.f
require src/lib/utf8-scalar.f
require src/lib/unicode.f
require src/lib/collate.f

package COLLATE-CONFORMANCE-TEST

10 constant LINE-FEED
32 constant SPACE
35 constant HASH
$D800 constant SURROGATE-FIRST
$DFFF constant SURROGATE-LAST
\ The file's lines past its header, and those holding a surrogate.
204549 constant ROWS
30 constant SURROGATE-ROWS
\ Out-of-order lines named before the count is asserted.
10 constant SHOWN

TYPED-VARIABLE TEXT ^VEC:vector<u8>
TYPED-VARIABLE KEY-NOW ^VEC:vector<u8>
TYPED-VARIABLE KEY-BEFORE ^VEC:vector<u8>
TYPED-VARIABLE NFD-NOW ^VEC:vector<u8>
TYPED-VARIABLE NFD-BEFORE ^VEC:vector<u8>
variable LINE-N
variable ROW-N
variable KEPT-N
variable SKIP-N
variable FAIL-N

: PATH$ ( -- str )
   s" data/cldr/46.0/CollationTest_CLDR_NON_IGNORABLE_SHORT.txt" ;

: READ ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

: HEX ( str -- n )
   STR:HEX>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The line's scalars as UTF-8 in TEXT, and false when one is a surrogate.
: LINE-TEXT ( str -- bool )
   {: line:str :}
   TEXT @ 0 VEC:RESIZE
   0 begin dup line STR:LEN <= while
      {: start:n :}
      line SPACE start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid TTRUE
      f HEX {: cp:n :}
      cp SURROGATE-FIRST >= cp SURROGATE-LAST <= and if false exit then
      cp TEXT @ UTF8:APPEND-SCALAR
      next
   repeat drop true ;

\ Whether one byte string sorts at or before another.
: AT-MOST? ( str str -- bool )
   {: a:str b:str :}
   a STR:LEN b STR:LEN min 0 ?do
      a STR:DATA i + c@ b STR:DATA i + c@ 2dup <> if
         < unloop exit
      then 2drop
   loop
   a STR:LEN b STR:LEN <= ;

: ORDERED? ( -- bool )
   KEY-BEFORE @ VEC:BYTES KEY-NOW @ VEC:BYTES {: before:str now:str :}
   before now STR:= if
      NFD-BEFORE @ VEC:BYTES NFD-NOW @ VEC:BYTES AT-MOST? exit
   then
   before now AT-MOST? ;

: FAILED ( -- )
   FAIL-N @ SHOWN < if ." out of order: line " LINE-N @ . cr then
   1 FAIL-N +! ;

: SWAP-LINES ( -- )
   KEY-NOW @ KEY-BEFORE @ KEY-NOW ! KEY-BEFORE !
   NFD-NOW @ NFD-BEFORE @ NFD-NOW ! NFD-BEFORE ! ;

: ROW ( str -- )
   1 ROW-N +!
   STR:TRIM LINE-TEXT 0= if 1 SKIP-N +! exit then
   KEY-NOW @ 0 VEC:RESIZE NFD-NOW @ 0 VEC:RESIZE
   TEXT @ VEC:BYTES KEY-NOW @ COLLATE:KEY
   TEXT @ VEC:BYTES NFD-NOW @ UNICODE:NFD
   KEPT-N @ 0 > if ORDERED? 0= if FAILED then then
   SWAP-LINES 1 KEPT-N +! ;

: LINE ( str -- )
   {: line:str :}
   1 LINE-N +!
   line STR:LEN 0= if exit then
   line STR:DATA c@ HASH = if exit then
   line ROW ;

: LINES ( str -- )
   {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid TTRUE
      line LINE
      next
   repeat drop ;

: NEW-VECTORS ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES TEXT !
   HEAP:ALLOCATOR VEC:NEW-BYTES KEY-NOW !
   HEAP:ALLOCATOR VEC:NEW-BYTES KEY-BEFORE !
   HEAP:ALLOCATOR VEC:NEW-BYTES NFD-NOW !
   HEAP:ALLOCATOR VEC:NEW-BYTES NFD-BEFORE ! ;

: DELETE-VECTORS ( -- )
   TEXT @ VEC:DELETE KEY-NOW @ VEC:DELETE KEY-BEFORE @ VEC:DELETE
   NFD-NOW @ VEC:DELETE NFD-BEFORE @ VEC:DELETE ;

NEW-VECTORS
0 LINE-N ! 0 ROW-N ! 0 KEPT-N ! 0 SKIP-N ! 0 FAIL-N !
PATH$ READ LINES
ROW-N @ ROWS T=
SKIP-N @ SURROGATE-ROWS T=
FAIL-N @ 0 T=
DELETE-VECTORS
T-REPORT
;package
