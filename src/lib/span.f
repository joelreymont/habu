split-str
\ span.f - a pointer that carries its reach: one two-cell value, a base `^t`
\ and a reach in bytes. A read-only `str` stays the string idiom; SPAN:COPY
\ takes one as its source.
\ STORAGE CLASS. CALLER-OWNED: a span names its producer's storage; SPAN-BUFFER:
\ and SPAN-CELLS: allot theirs.

\ Nothing tests an access against the reach: the caller keeps every index,
\ narrowing and copy inside it and never passes a negative reach or length.

package SPAN
private

1 cells constant CELL-BYTES

public

\ `n` counts bytes from `p`, and the caller owes it: the checker knows the
\ pointee, never the extent.
: MAKE ( ^t n -- span<t> )
   >span ;

: LEN ( span<t> -- n )
   span> nip ;

: CELL-LEN ( span<cell> -- n )
   LEN CELL-BYTES / ;

: $ ( span<u8> -- str )
   span> ;

: BYTES ( span<cell> -- span<u8> )
   span> {: b l :}
   b byte-view l MAKE ;

\ Generic: the return stack keeps the scalar out of the way with no frame, and the
\ bundle is unmade where it stands. A narrowing runs from 0 to the reach, the end
\ included: an empty span at the end is an ordinary answer.
: SKIP ( span<t> n -- span<t> )
   >r span> r>
   tuck - >r + r> MAKE ;

: TAKE ( span<t> n -- span<t> )
   >r span> r>
   nip MAKE ;

: SUB ( span<t> n n -- span<t> )
   >r SKIP r> TAKE ;

\ No generic element-indexed accessor: `+` on a `^t` is byte arithmetic and
\ checked code has no element size for a type parameter. The byte set works over
\ `span<u8>`, the cell set over `span<cell>`, and SKIP/TAKE/SUB narrow in bytes.
\ There is no TYPED-BUFFER span form: its accessor is an index function.
: AT ( span<u8> n -- ^u8 ) {: s i :}
   s span> drop i + ;

: U8@ ( span<u8> n -- u8 )
   AT c@ ;

: U8! ( u8 span<u8> n -- ) {: v s i :}
   v s i AT c! ;

\ The caller keeps the index below CELL-LEN, whole cells, so a byte span that
\ reached here through integer widening reads only within its reach.
: CELL-AT ( span<cell> n -- ^cell ) {: s i :}
   s span> drop i cells + ;

: CELL@ ( span<cell> n -- n )
   CELL-AT @ ;

: CELL! ( n span<cell> n -- ) {: v s i :}
   v s i CELL-AT ! ;

: COPY ( str span<u8> -- ) {: src u s :}
   src s span> drop u BYTE-COPY ;

private

\ A cell holding the byte in each of its bytes.
: SPREAD ( u8 -- n ) $FF and $0101010101010101 * ;

\ The bytes from an address to the next cell boundary, at most n.
: LEAD ( ^u8 n -- n ) {: p:^ l :} p PTR>N negate CELL-BYTES 1- and l min ;

: SET-BYTES ( u8 str -- ) {: v p:^ l :} l 0 ?do v p i + c! loop ;

public

\ Bytes up to a cell boundary, whole cells, then the bytes after them.
: FILL ( u8 span<u8> -- ) {: v s :}
   s span> {: b l :}
   b l LEAD {: k :}
   l k - CELL-BYTES / CELL-BYTES * {: m :}
   v b k SET-BYTES
   m 0 ?do v SPREAD b k + i + CELL-VIEW ! CELL-BYTES +loop
   v b k + m + l k - m - SET-BYTES ;

;package

\ `n SPAN-BUFFER: NAME` publishes NAME as the whole buffer, reach and all, so no
\ caller of NAME ever holds the base without the reach. The body is [reach][data]
\ and the clause reads the reach it was built with; `create`'s raw pointee takes
\ the byte con through `byte-view` and the cell con directly, so neither definer
\ mints anything and neither needs a trusted declaration.
: SPAN-BUFFER: ( n -- )
   create dup , allot
   does> ( -- SPAN:span<u8> ) dup @ >r cell+ byte-view r> SPAN:MAKE ;

: SPAN-CELLS: ( n -- )
   create dup cells , cells allot
   does> ( -- SPAN:span<cell> ) dup @ >r cell+ r> SPAN:MAKE ;
