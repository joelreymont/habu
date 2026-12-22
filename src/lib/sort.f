\ sort.f - package SORT: sorts of cell arrays, and binary search. Both sorts
\ take a less-than comparator ([: f< ;] for floats, [: < ;] for ints, the
\ reversed test for descending). SORT! is an in-place heapsort, O(n log n)
\ with no scratch buffer, and reorders equal items. HEAPIFY! and HEAP-POP! are
\ its heap, for a caller that takes items one at a time: HEAPIFY! costs n
\ compares, each HEAP-POP! log n. STABLE-SORT! keeps equal items in their
\ order: a bottom-up merge sort, O(n log n), that copies the array into the
\ first half of a scratch of 2n cells, merges runs of width 1, 2, 4, ... back
\ and forth between the halves, taking the right run's head only when it sorts
\ before the left's, and copies the result back. A comparator's throw leaves
\ SORT!'s array a permutation of its items and STABLE-SORT!'s as it was. Raw
\ indexed access stays in bounds by construction. STORAGE CLASS. CALLER-OWNED:
\ the array; STABLE-SORT!'s scratch is one MEM:WITH-BYTES scope, freed on
\ every path.

require src/lib/memory.f

package SORT

public

: FX@ ( ^a n -- a ) {: a:^ idx :}  a idx cells + @ ;

private
: FX! ( a ^a n -- ) {: v a:^ idx :}  v a idx cells + ! ;

: FX-SWAP ( ^a n n -- ) {: a:^ ix jx :}
   a ix FX@  a jx FX@  {: vi vj :}
   vj a ix FX!  vi a jx FX! ;

\ Index of the heap-larger child of node within heap[0..size), or -1 if a leaf.
: HS-CHILD ( ^a n n [ a a -- bool ] -- n ) {: a:^ size node q :}
   node 2 * 1 + {: left :}
   left 1 + {: right :}
   left size >= if -1 else
      right size >= if left else
         a left FX@  a right FX@  q execute if right else left then
      then
   then ;

\ Keep each cursor on its invocation's stack: comparators may themselves sort.
: HS-STEP ( ^a n n [ a a -- bool ] -- n bool ) {: a:^ size node q :}
   a size node q HS-CHILD {: c :}
   c 0 < if node false exit then
   a node FX@  a c FX@  q execute if
      a node c FX-SWAP  c true
   else node false then ;

: HS-SIFT ( ^a n n [ a a -- bool ] -- ) {: a:^ size root q :}
   root begin {: node :} a size node q HS-STEP while repeat drop ;

CAST: >CELLS ( ^u8 -- ^a )

: FX-MOVE ( ^a n ^a n -- ) {: src:^ from:n dst:^ to:n :}
   src from FX@  dst to FX! ;

\ Copies src[from, to) to dst[at, at + to - from).
: COPY-RUN ( ^a n n ^a n -- )
   {: src:^ from:n to:n dst:^ at:n :}
   to from ?do src i dst at i + from - FX-MOVE loop ;

: BOTH-OPEN? ( n n n n -- bool ) {: left:n right:n mid:n hi:n :}
   left mid <  right hi <  and ;

\ The items before both heads already fill dst up to at.
: MERGE-STEP ( ^a ^a n n n [ a a -- bool ] -- n n )
   {: src:^ dst:^ left:n right:n mid:n q :}
   left right + mid - {: at:n :}
   src right FX@  src left FX@  q execute if
      src right dst at FX-MOVE  left right 1 +
   else src left dst at FX-MOVE  left 1 + right then ;

\ Merges src's runs [lo, mid) and [mid, hi) into dst[lo, hi).
: MERGE ( ^a ^a n n n [ a a -- bool ] -- )
   {: src:^ dst:^ lo:n mid:n hi:n q :}
   lo mid begin 2dup mid hi BOTH-OPEN? while
      {: left:n right:n :} src dst left right mid q MERGE-STEP
   repeat {: left:n right:n :}
   src left mid dst left right + mid - COPY-RUN
   src right hi dst right COPY-RUN ;

: MERGE-PASS ( ^a ^a n n [ a a -- bool ] -- )
   {: src:^ dst:^ len:n width:n q :}
   len 0 ?do
      src dst i  i width + len min  i width 2 * + len min  q MERGE
   width 2 * +loop ;

\ The array, a or b, that holds the sorted items.
: MERGE-PASSES ( ^a ^a n [ a a -- bool ] -- ^a )
   {: a:^ b:^ len:n q :}
   a b 1 begin dup len < while
      {: src:^ dst:^ width:n :} src dst len width q MERGE-PASS
      dst src width 2 *
   repeat drop drop ;

: MERGE-SORT ( ^a n [ a a -- bool ] ^u8 NUMBER:alloc-byte-len -- )
   drop >CELLS {: a:^ len:n q b:^ :}
   b len cells + {: c:^ :}
   a 0 len b 0 COPY-RUN
   b c len q MERGE-PASSES 0 len a 0 COPY-RUN ;

public

\ Makes a's len items a heap: no item sorts after its parent by q, so a[0]
\ sorts last.
: HEAPIFY! ( ^a n [ a a -- bool ] -- ) {: a:^ len q :}
   len 2 / 1 -
   begin dup 0 >= while {: root :} a len root q HS-SIFT root 1 - repeat drop ;

\ The item of a heap of len items that sorts last by q, left in a[len - 1];
\ a's first len - 1 items are then a heap.
: HEAP-POP! ( ^a n [ a a -- bool ] -- a ) {: a:^ len q :}
   a 0 FX@  a 0 len 1 - FX-SWAP  a len 1 - 0 q HS-SIFT ;

\ Pops inline: HEAP-POP! would cost a call per item.
: SORT! ( ^a n [ a a -- bool ] -- ) {: a:^ len q :}
   a len q HEAPIFY!
   len 1 -
   begin dup 1 >= while {: tail :}
      a 0 tail FX-SWAP a tail 0 q HS-SIFT tail 1 -
   repeat drop ;

: STABLE-SORT! ( ^a n [ a a -- bool ] -- ) {: a:^ len q :}
   len 2 < if exit then
   a len q  len 2 * cells MEM:BYTES-ALLOC-LEN
   [: MERGE-SORT ;] MEM:WITH-BYTES ;

: FSORT! ( ^r n -- )  [: f< ;] SORT! ;

\ The first index of [lo, hi) where q answers false, hi when none does: q answers
\ true on a leading run of the range and false after it.
: PARTITION-POINT ( n n [ n -- bool ] -- n )
   {: q :}
   begin 2dup < while
      {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :}
      mid q execute if mid 1 + hi else lo mid then
   repeat
   drop ;

;package
