\ byte-buffer.f - one package-owned growable byte buffer, package BUF.
\ The caller embeds a three-cell header (BUF:HDR-BYTES); the buffer owns the one
\ block at its storage pointer: a HEAP:ALLOCATOR block below
\ STACK-ABI:PAGE-BYTES, an OS mapping otherwise. The capacity cell is the
\ ownership token: positive, a live block of that many bytes; zero, none (fresh
\ or disposed), and any growth makes one. DISPOSE of a header with no block
\ frees nothing.
\ STORAGE CLASS. CALLER-OWNED: the caller embeds the header; BUF owns the block.

require src/lib/error.f
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/habu/stack-abi.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f

package BUF
private

0 constant DATA-OFF                     \ storage pointer (a `^u8` cell)
1 cells constant LEN-OFF                 \ active byte length (raw cell)
2 cells constant CAP-OFF                 \ byte capacity / ownership token (raw cell)
3 cells constant HDR-SIZE                 \ header footprint the caller allots

2 constant GROWTH                         \ capacity doubling factor
MEM-MAX-N constant MAX-BYTES              \ largest byte extent (one cell); the doubling-overflow ceiling

public
\ Project a length for byte-offset arithmetic, and a raw count back to a length.
CAST: BLEN>N ( NUMBER:byte-len -- n )
CAST: N>BLEN ( n -- NUMBER:byte-len )
private

: DATA-FIELD ( ^a -- ^^u8 )  DATA-OFF ptr-field ;
: DATA@ ( ^a -- ^u8 )  DATA-FIELD @ ;
: DATA! ( ^u8 ^a -- ) {: d:^ buf:^ :}  d buf DATA-FIELD ! ;
: LEN-FIELD ( ^a -- ^n )  BYTE-VIEW LEN-OFF + CELL-VIEW ;
: CAP-FIELD ( ^a -- ^n )  BYTE-VIEW CAP-OFF + CELL-VIEW ;
: LEN-RAW@ ( ^a -- n )  LEN-FIELD @ ;
: CAP-RAW@ ( ^a -- n )  CAP-FIELD @ ;
: CAP-RAW! ( n ^a -- ) {: v:n buf:^ :}  v buf CAP-FIELD ! ;

\ len <= cap is the header invariant.
: SET-LEN ( n ^a -- ) {: len:n buf:^ :}
   len buf LEN-FIELD ! ;

\ A capacity or length must lie in [0, MAX-BYTES]; the `byte-len` cast does not
\ check it. A growth need is len + delta on raw cells, so a sum past MAX-BYTES
\ wraps below zero, which CHECK-NEED rejects.
: CHECK-CAP ( n -- ) {: cap:n :}
   cap 0= if E-BUF-CAPACITY throw then ;
: CHECK-NEED ( n -- ) {: need:n :}
   need 0 < if E-BUF-CAPACITY throw then ;

\ A block's capacity names its route, so it is released by the route that made
\ it: ALLOC:FREE takes no size.
: HEAP-BLOCK? ( n -- bool )  STACK-ABI:PAGE-BYTES < ;

: STORAGE-ALLOC ( n -- SPAN:span<u8> ) {: len:n :}
   len HEAP-BLOCK? if HEAP:ALLOCATOR len ALLOC:BYTES SPAN:MAKE exit then
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN ;
: STORAGE-RELEASE ( SPAN:span<u8> -- ) {: old :}
   old SPAN:$ {: block:str :}
   block STR:LEN HEAP-BLOCK? if HEAP:ALLOCATOR block STR:DATA ALLOC:FREE exit then
   old MEM:FREE-SPAN ;

\ The header is the span: the base lives in the pointer field and the reach in
\ the capacity cell (INIT-RAW and INSTALL-RESIZE write both, DISPOSE-RAW clears
\ both), so the extent SPAN:MAKE is told is the extent this module owns. Storing
\ a minted span's two cells instead would put a base address in a raw cell
\ (docs/forth.md "Raw storage never holds an address") and change HDR-BYTES, a
\ footprint every caller allots. Each writer ensures, reserves or resizes the
\ capacity before its SPAN:U8! or SPAN:COPY, which keeps the write in the reach.
: BUF-SPAN ( ^a -- SPAN:span<u8> ) {: buf:^ :}
   buf DATA@ buf CAP-RAW@ SPAN:MAKE ;

\ Install only after all source bytes have been copied; release is last, so a
\ rejected grow leaves the old block owned and intact.
: INSTALL-STORAGE ( ^a SPAN:span<u8> SPAN:span<u8> -- )
   {: buf:^ d old :}
   d SPAN:$ {: block:str :}
   block STR:DATA buf DATA!
   block STR:LEN buf CAP-RAW!
   old STORAGE-RELEASE ;

\ The caller validates the new capacity before allocating.
: INSTALL-RESIZE ( ^a SPAN:span<u8> -- )
   {: buf:^ d :}
   buf BUF-SPAN {: old :}
   old buf LEN-RAW@ SPAN:TAKE SPAN:$ d SPAN:COPY
   buf d old INSTALL-STORAGE ;

: RESIZE-RAW ( ^a n -- ) {: buf:^ cap:n :}
   cap CHECK-CAP
   buf  cap STORAGE-ALLOC  INSTALL-RESIZE ;

: GROW-CAP ( ^a n -- n ) {: buf:^ need:n :}
   buf CAP-RAW@
   dup 0= if drop need exit then
   begin dup need < while
      dup MAX-BYTES GROWTH / > if
         drop need
      else
         GROWTH *
      then
   repeat ;

: ENSURE-RAW ( ^a n -- ) {: buf:^ need:n :}
   need CHECK-NEED
   need buf CAP-RAW@ <= if exit then
   buf  buf need GROW-CAP  RESIZE-RAW ;

: RESERVE-RAW ( ^a n -- ) {: buf:^ need:n :}
   need CHECK-NEED
   need buf CAP-RAW@ <= if exit then
   buf need RESIZE-RAW ;

: INIT-RAW ( ^a n -- ) {: buf:^ cap:n :}
   cap CHECK-CAP
   cap STORAGE-ALLOC SPAN:$ {: d:str :}
   d STR:DATA buf DATA!
   d STR:LEN buf CAP-RAW!
   0 buf SET-LEN ;

\ Clear the entire header before release; dead headers retain no process address.
: DISPOSE-RAW ( ^a -- ) {: buf:^ :}
   buf CAP-RAW@ 0= if exit then
   buf BUF-SPAN {: owned :}
   NULL-PTR buf DATA!
   0 buf CAP-RAW!
   0 buf LEN-FIELD !
   owned STORAGE-RELEASE ;

: CLEAR-RAW ( ^a -- ) {: buf:^ :}
   0 buf SET-LEN ;

\ Writers project their destination from the block that receives the bytes.
: APPEND-BYTE-RAW ( n ^a -- ) {: v:n buf:^ :}
   buf  buf LEN-RAW@ 1 +  ENSURE-RAW
   v >U8  buf BUF-SPAN buf LEN-RAW@ SPAN:U8!
   buf LEN-RAW@ 1 + buf SET-LEN ;

: APPEND-SPAN-RAW ( str ^a -- )
   {: src:str buf:^ :}
   buf LEN-RAW@ src STR:LEN + {: need:n :}
   need CHECK-NEED
   need buf CAP-RAW@ > if
      buf need GROW-CAP {: cap:n :}
      cap CHECK-CAP
      buf BUF-SPAN {: old :}
      cap STORAGE-ALLOC {: d :}
      old buf LEN-RAW@ SPAN:TAKE SPAN:$ d SPAN:COPY
      \ src may borrow old storage. Copy it before install releases old.
      src d buf LEN-RAW@ SPAN:SKIP SPAN:COPY
      buf d old INSTALL-STORAGE
   else
      src buf BUF-SPAN buf LEN-RAW@ SPAN:SKIP SPAN:COPY
   then
   need buf SET-LEN ;

: REPLACE-RAW ( str ^a -- ) {: src:str buf:^ :}
   buf src STR:LEN RESERVE-RAW
   src buf BUF-SPAN SPAN:COPY
   src STR:LEN buf SET-LEN ;

\ Appends text[at, hit) and new for the first old at or after at and answers
\ the offset past that old and true; with no old left, appends the rest and
\ answers at and false.
: APPEND-UNTIL-OLD ( str str str ^a n -- n bool )
   {: text:str old:str new:str buf:^ at:n :}
   text old at STR:FIND-SUB-FROM MATCH option
      none OF text STR:DATA at + text STR:LEN at - >str buf APPEND-SPAN-RAW at false ENDOF
      some OF IDX>N dup at - text STR:DATA at + swap >str buf APPEND-SPAN-RAW
              new buf APPEND-SPAN-RAW old STR:LEN + true ENDOF
   ;MATCH ;

public

: HDR-BYTES ( -- n )  HDR-SIZE ;

: INIT ( ^a NUMBER:byte-len -- ) {: buf:^ cap:NUMBER:byte-len :}
   buf cap BLEN>N INIT-RAW ;
: DISPOSE ( ^a -- )  DISPOSE-RAW ;
: CLEAR ( ^a -- )  CLEAR-RAW ;
\ Zeroes the bytes past the length too, for secrets a later grow or dispose would
\ release unzeroed; a freed heap block's bytes stay in the process until reused.
: WIPE ( ^a -- ) {: buf:^ :}
   0 buf BUF-SPAN SPAN:FILL
   buf CLEAR-RAW ;

: LEN@ ( ^a -- NUMBER:byte-len )  LEN-RAW@ N>BLEN ;
: CAP@ ( ^a -- NUMBER:byte-len )  CAP-RAW@ N>BLEN ;
\ Any length from zero through the capacity. The capacity stays, and bytes a
\ longer length takes in are unspecified until written.
: LEN! ( NUMBER:byte-len ^a -- ) {: n:NUMBER:byte-len buf:^ :}
   n BLEN>N buf SET-LEN ;
\ SPAN and SPAN$ borrow exactly the active prefix until the next mutation or
\ disposal; the span enforces neither that lifetime nor read-only use, and the
\ borrower never frees it.
: SPAN ( ^a -- SPAN:span<u8> )
   {: buf:^ :}
   buf BUF-SPAN buf LEN-RAW@ SPAN:TAKE ;
: SPAN$ ( ^a -- ^u8 NUMBER:byte-len ) {: buf:^ :}
   buf DATA@  buf LEN-RAW@ N>BLEN ;

\ RESERVE grows to exactly the requested capacity, ENSURE and GROW by checked
\ doubling; all keep the active bytes. GROW answers a writable span over the n
\ new bytes, unspecified until written and valid until the next mutation or
\ disposal; a length past one cell is E-BUF-CAPACITY before the length moves.
: RESERVE ( ^a NUMBER:byte-len -- ) {: buf:^ n:NUMBER:byte-len :}
   buf n BLEN>N RESERVE-RAW ;
: ENSURE ( ^a NUMBER:byte-len -- ) {: buf:^ n:NUMBER:byte-len :}
   buf n BLEN>N ENSURE-RAW ;
: GROW ( ^a NUMBER:byte-len -- SPAN:span<u8> ) {: buf:^ n:NUMBER:byte-len :}
   buf LEN-RAW@ n BLEN>N {: at:n u:n :}
   buf at u + ENSURE-RAW
   at u + buf SET-LEN
   buf BUF-SPAN at u SPAN:SUB ;

\ RESIZE makes the capacity exactly n, at least the length, larger or smaller,
\ and keeps the active bytes; zero is E-BUF-CAPACITY. The new block is made and
\ filled before the old one is released, so a failed allocation throws with the
\ buffer as it was.
: RESIZE ( ^a NUMBER:byte-len -- ) {: buf:^ n:NUMBER:byte-len :}
   buf n BLEN>N RESIZE-RAW ;

\ n zero leaves the buffer empty with whatever block it has; a failed growth
\ leaves it empty at its old capacity.
: RESET ( ^a NUMBER:byte-len -- ) {: buf:^ n:NUMBER:byte-len :}
   buf CLEAR  buf n RESERVE ;

\ Appends keep saved offsets valid; CLEAR and REPLACE do not. APPEND-SPAN
\ accepts input borrowed from the buffer's own bytes: growth copies the input
\ before releasing the old block.
: APPEND-BYTE ( n ^a -- )  APPEND-BYTE-RAW ;
: APPEND-SPAN ( ^u8 NUMBER:byte-len ^a -- ) {: src:^ u:NUMBER:byte-len buf:^ :}
   src u BLEN>N >str buf APPEND-SPAN-RAW ;
: REPLACE ( ^u8 NUMBER:byte-len ^a -- ) {: src:^ u:NUMBER:byte-len buf:^ :}
   src u BLEN>N >str buf REPLACE-RAW ;

\ The text with every non-overlapping old replaced by new, appended; answers the
\ count STR:COUNT-SUB answers. No operand may overlap the storage. An empty old is
\ its zero occurrences: STR:FIND-SUB-FROM would answer every offset.
: APPEND-REPLACED ( str str str ^a -- n )
   {: text:str old:str new:str buf:^ :}
   old STR:LEN 0= if text buf APPEND-SPAN-RAW 0 exit then
   0 0 begin >r text old new buf r> APPEND-UNTIL-OLD while swap 1+ swap repeat drop ;

;package
