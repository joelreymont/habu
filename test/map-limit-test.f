\ map-limit-test.f - a program at its mapping limit (vm.max_map_count), where
\ Linux refuses a munmap or a shrink that would split a mapping, goes on when it
\ gives memory back: a mapped heap block shrinks, to a mapped size and to one a
\ region holds; a require that took a path chunk fails, by a missing file or a
\ truncated one; a task ends. The limit is the process's own, so this is a
\ suite, a process, by itself. It reaches the limit with one-page spans of
\ alternating protection, lets them go after a case and asserts then, as an
\ assertion may ask for memory.
HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/os-task.f
require src/lib/adt/result.f
require src/lib/adt/option.f
require src/lib/test/assert.f
require src/habu/task-abi.f

using TASK-ABI
package MAP-LIMIT-TEST

1 constant PROT-READ
64 constant MORE-CAP
$5A constant MARK                   \ every byte a case writes
1000000 constant LARGE              \ a heap block whose mapping is LARGE-MAP
$100000 constant LARGE-MAP
500000 constant HALF                \ and HALF-MAP
$80000 constant HALF-MAP
1000 constant SMALL                 \ a size a region holds; mapped, it has SMALL-MAP
$10000 constant SMALL-MAP
3 constant PICKS
8 constant BLOCKS
16 constant HEADER                  \ a mapped block's, before its bytes
10 constant CHUNK-PAGES             \ more than twice the chunk the loads before leave
24 constant CHUNK-HEADER            \ src/core/include.f's path chunk's

PROCESS-SYMBOLS
FUNCTION: PAGE-SIZE getpagesize ( -- i32 ) ;FUNCTION
FUNCTION: MINCORE mincore ( ^u8 n ^u8 -- i32 ) ;FUNCTION
CAST: >AT ( n -- ^u8 )

variable PAGES                      \ vm.max_map_count
variable RESERVE                    \ the address of PAGES + 2 pages
MORE-CAP TYPED-BUFFER MORE n        \ the spans mapped past it
variable MORE-N
variable FILLED?
256 BUFFER: SEEN                    \ a byte for each page of LARGE-MAP, the longest span
BLOCKS TYPED-BUFFER HELD ^u8
PICKS TYPED-BUFFER PICKED ^u8
variable PICKED-N
PICKS TYPED-BUFFER AT ^u8           \ a picked block once resized
PICKS TYPED-BUFFER KEPT? bool
PICKS TYPED-BUFFER RESIDENT-N n
PTR-VARIABLE LAST                   \ the last SMALL block the heap had room for
PTR-VARIABLE SPAN
variable CODE
variable TASK-PAGES
variable SPAN-PAGES
TASK:SEMAPHORE STARTED
TASK:SEMAPHORE GO
TASK:MIN-STACK TASK:TASK WORKER
PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: NAMED
PTR-VARIABLE PATHS                  \ CHUNK-PAGES of zero bytes
PTR-VARIABLE HOLED                  \ the mapping with holes
TYPED-VARIABLE INSIDE? bool         \ whether the file's path chunk lay in its hole
variable MISSED                     \ the code of a require of a missing file
public
variable LOADED
private

: MAX-MAPS ( -- n )
   s" /proc/sys/vm/max_map_count" NAMED PATH-CAP FS:READ-ALL {: u:n :}
   NAMED u >str STR:TRIM STR:PARSE-POS MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

: SPAN-BYTES ( -- n ) PAGES @ 2 + PAGE-SIZE * ;

\ Page k of the reserve mapped again with a protection its neighbours have not:
\ false when Linux refuses it, a mapping or two short of its limit or past it.
: SPLIT? ( n -- bool )
   {: k:n :}
   RESERVE @ k PAGE-SIZE * +  PAGE-SIZE PROT-READ
      MEM-MAP-PRIVATE-ANON-FIXED MEM-ANON-FD MEM-OFF-ZERO mmap 0 >= ;

\ One more page anywhere, its protection not the last one's; false when refused.
: MORE? ( -- bool )
   MORE-N @ {: k:n :}
   k MORE-CAP = if s" map-limit-test: raise MORE-CAP" EXIT-STATUS:FAILURE die then
   MEM-ADDR-ANY PAGE-SIZE  k 1 and 0= if PROT-READ else MEM-PROT-NONE then
      MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap {: at:n :}
   at 0 < if false exit then
   at k MORE !  1 MORE-N +!  true ;

\ Brings the process to its limit, where map-anon is refused.
: FILL ( -- )
   MAX-MAPS PAGES !
   MEM-ADDR-ANY SPAN-BYTES MEM-PROT-NONE
      MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap RESERVE !
   PAGES @ 2 + 1 ?do i SPLIT? 0= if leave then 2 +loop
   0 MORE-N !
   begin MORE? while repeat
   PAGE-SIZE map-anon nip FILLED? ! ;

\ The spans' own release is of whole mappings.
: UNFILL ( -- )
   RESERVE @ >AT SPAN-BYTES munmap drop
   MORE-N @ 0 ?do i MORE @ >AT PAGE-SIZE munmap drop loop ;

\ FILLED? is read after UNFILL: map-anon's ior at the limit.
: FILLED ( -- ) s" the process reached its mapping limit" T-LABEL  FILLED? @ -1 T= ;

\ The pages of a span in memory; one not mapped has none.
: RESIDENT ( ^u8 n -- n )
   {: at:^ bytes:n :}
   at bytes SEEN MINCORE 0<> if 0 exit then
   0  bytes PAGE-SIZE / 0 ?do SEEN i + c@ 1 and + loop ;

: ALL? ( ^u8 n n -- bool )
   {: at:^ len:n want:n :}
   len 0 ?do at i + c@ want <> if false unloop exit then loop
   true ;

: MARKED ( ^u8 n -- ) SPAN:MAKE MARK swap SPAN:FILL ;


\ ---- heap blocks -----------------------------------------------------------

: TAKE ( n -- ^u8 ) HEAP:ALLOCATOR swap ALLOC:BYTES drop ;

: RESIZE ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   HEAP:ALLOCATOR p old new ALLOC:RESIZE drop ;

: FREE ( ^u8 -- ) HEAP:ALLOCATOR swap ALLOC:FREE ;

: BESIDE? ( n n -- bool ) HELD @ PTR>N swap HELD @ PTR>N - abs LARGE-MAP = ;

\ The blocks a case resizes, each in a mapping that is one with those of the
\ blocks before and after it, go first.
: PICK ( n -- )
   {: k:n :}
   k 1- k BESIDE?  k k 1+ BESIDE?  and 0= if exit then
   PICKED-N @ PICKS = if exit then
   k HELD @ PICKED-N @ PICKED !  1 PICKED-N +! ;

: TAKE-HELD ( -- )
   BLOCKS 0 ?do LARGE TAKE dup LARGE MARKED  i HELD ! loop
   0 PICKED-N !  BLOCKS 1- 1 ?do i PICK loop
   s" the blocks lie inside a larger mapping" T-LABEL  PICKED-N @ PICKS T= ;

: PICKED? ( ^u8 -- bool )
   {: p:^ :}
   PICKS 0 ?do i PICKED @ p = if true unloop exit then loop false ;

: FREE-HELD ( -- )
   BLOCKS 0 ?do i HELD @ dup PICKED? if drop else FREE then loop ;

\ Picked block k resized to new bytes, then the pages of its mapping counted
\ from an offset on.
: SHRINK ( n n n -- )
   {: k:n new:n from:n :}
   k PICKED @ LARGE new RESIZE {: p:^ :}
   p k AT !
   p new MARK ALL? k KEPT? !
   k PICKED @ HEADER - from +  LARGE-MAP from - RESIDENT  k RESIDENT-N ! ;

: TAKE-SMALL ( -- ) SMALL TAKE LAST ! ;

\ Until no free block holds SMALL and no region can be mapped.
: HEAP-FILL ( -- ) begin ['] TAKE-SMALL catch 0= while repeat ;

\ To a mapped size, to a small one with no room in the heap, and with room.
: SHRINKS ( -- )
   0 HALF HALF-MAP SHRINK
   HEAP-FILL
   1 SMALL SMALL-MAP SHRINK
   LAST @ FREE
   2 SMALL 0 SHRINK ;

: SHRUNK ( n ^u8 str -- )
   {: k:n at:^ where:str :}
   where T-LABEL  k AT @ PTR>N at PTR>N T=
   s" a shrunk block keeps its bytes" T-LABEL  k KEPT? @ TTRUE
   s" its freed pages are gone" T-LABEL  k RESIDENT-N @ 0 T= ;

\ Block k of cut marked bytes grown within its mapping, then past it.
: REGROWS ( n n -- )
   {: k:n cut:n :}
   k AT @ cut cut 9000 + RESIZE  cut 9000 + LARGE RESIZE {: p:^ :}
   s" a grown block keeps its bytes" T-LABEL  p cut MARK ALL? TTRUE
   s" it reads zero where it grew" T-LABEL  p cut + LARGE cut - 0 ALL? TTRUE
   p FREE ;

: BLOCKS-SHRANK ( -- )
   0 0 PICKED @ s" a block cut to a mapped size stays" SHRUNK
   1 1 PICKED @ s" one cut to a small size stays when the heap has no room" SHRUNK
   2 LAST @ s" it moves to the heap's free block" SHRUNK
   0 HALF REGROWS  1 SMALL REGROWS  2 SMALL REGROWS ;


\ ---- failed requires -------------------------------------------------------

\ A mapping whose holes, of the pages the loader's frames and the two path
\ chunks below take, lie least highest, where Linux puts a span that fits one:
\ a span there joins the parts beside it, and a release of it splits them.
: HOLE ( n n -- )
   {: from:n pages:n :}
   HOLED @ from PAGE-SIZE * +  pages PAGE-SIZE * munmap drop ;

: HOLES ( -- )
   46 PAGE-SIZE * map-anon drop HOLED !
   1 CHUNK-PAGES 2 * HOLE  22 CHUNK-PAGES HOLE
   33 2 HOLE  36 2 HOLE  39 1 HOLE  41 1 HOLE  43 1 HOLE ;

\ A path that fills a chunk of its own, CHUNK-PAGES long with its header: the
\ next path takes one of twice the room, which CHUNK-HERE? finds in its hole.
: LONG-PATH ( -- )
   PATHS @  CHUNK-PAGES PAGE-SIZE * CHUNK-HEADER -  >str REQUIRE-REG:APPEND ;

: CHUNK-HERE? ( -- bool )
   HOLED @ PAGE-SIZE +  CHUNK-PAGES 2 * PAGE-SIZE *  RESIDENT 0 > ;

: CUT$ ( -- str ) ROOT ROOT-U @ >str  s" cut.f"  NAMED FS:JOIN-PATH  NAMED swap >str ;

public

\ The body of the file LOAD-CUT requires, before it ends in a definition.
: AT-LIMIT ( -- )
   CHUNK-HERE? INSIDE? !
   FILL  [: s" map-limit-none.f" required ;] catch MISSED ! ;

private

: LOAD-CUT ( -- ) CUT$ required ;

: REQUIRES ( -- )
   CUT$ S\" s\" MAP-LIMIT-TEST:AT-LIMIT\" evaluate\n: CUT ( -- )\n"
      FS:ATOMIC-WRITE-FILE
   REQUIRE-REG:MARK {: mark:n :}
   CHUNK-PAGES PAGE-SIZE * map-anon drop PATHS !
   HOLES  LONG-PATH  ['] LOAD-CUT catch {: rc:n :}  UNFILL
   mark REQUIRE-REG:TRUNCATE
   FILLED
   s" the file's path chunk lies inside a larger mapping" T-LABEL  INSIDE? @ TTRUE
   s" a require of a missing file is rejected as such" T-LABEL
   MISSED @ EXIT-STATUS:REJECTED T=
   s" and one of a truncated file" T-LABEL  rc EXIT-STATUS:REJECTED T=
   CUT$ S\" s\" 1 MAP-LIMIT-TEST:LOADED !\" evaluate\n" FS:ATOMIC-WRITE-FILE
   LOAD-CUT  s" the file loads once it is whole" T-LABEL  LOADED @ 1 T= ;

: REMOVE-ROOT ( -- ) ROOT ROOT-U @ >str FS:REMOVE-TREE ;

: FILES ( -- )
   s" habu-map-limit" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] REQUIRES ['] REMOVE-ROOT finally ;


\ ---- tasks -----------------------------------------------------------------

: WORK ( -- ) STARTED TASK:SIGNAL-SEM  GO TASK:WAIT-SEM ;

: TASK-START ( -- )
   0 GO TASK:SEMAPHORE-INIT  0 STARTED TASK:SEMAPHORE-INIT
   ['] WORK WORKER TASK:ACTIVATE
   STARTED TASK:WAIT-SEM ;

: TASK-END ( -- )
   WORKER TCB.STACK @  WORKER TCB.STACK-U @ {: stack:^ stack-u:n :}
   WORKER TCB.REGION @ BYTE-VIEW  WORKER TCB.REGION-U @ {: region:^ region-u:n :}
   GO TASK:SIGNAL-SEM
   WORKER TASK:JOIN drop
   stack stack-u RESIDENT  region region-u RESIDENT +  TASK-PAGES ! ;

\ A task's region may lie inside a larger mapping, as the middle of this does;
\ its stacks, each beside its guards, never do.
: SPAN-TAKE ( -- )
   LARGE-MAP 3 * map-anon drop SPAN !
   SPAN @ LARGE-MAP 3 * MARKED ;

: SPAN-CUT ( -- )
   SPAN @ LARGE-MAP + LARGE-MAP >str OS-TASK:UNMAP CODE !
   SPAN @ LARGE-MAP + LARGE-MAP RESIDENT SPAN-PAGES ! ;

: TASK-GONE ( -- )
   s" an ended task's stack and region are gone" T-LABEL  TASK-PAGES @ 0 T=
   s" the task library releases a span inside a mapping" T-LABEL  CODE @ 0 T=
   s" its pages are gone" T-LABEL  SPAN-PAGES @ 0 T=
   s" its neighbours stay" T-LABEL
   SPAN @ LARGE-MAP MARK ALL? TTRUE
   SPAN @ LARGE-MAP 2 * + LARGE-MAP MARK ALL? TTRUE
   SPAN @ LARGE-MAP 3 * munmap 0 T= ;

: BLOCKS-AND-TASKS ( -- )
   TAKE-HELD  TASK-START  SPAN-TAKE
   FILL  [: SHRINKS SPAN-CUT TASK-END ;] catch {: rc:n :}  UNFILL
   FILLED  s" nothing is thrown at the limit" T-LABEL  rc 0 T=
   BLOCKS-SHRANK  TASK-GONE  FREE-HELD ;

public

: RUN ( -- )
   T-RESET
   FILES BLOCKS-AND-TASKS
   T-REPORT ;

;package
;using

MAP-LIMIT-TEST:RUN
