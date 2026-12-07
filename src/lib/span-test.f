\ span-test.f - src/lib/span.f: the reach travels with the pointer, each access
\ at the boundary. The file also pins the measurement the type's shape rests on:
\ a `span<u8>` is accepted where a `span<cell>` is declared, so a change to it
\ fails here and not in a consumer.

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/span.f

64 SPAN-BUFFER: ST-BUF
8 SPAN-CELLS: ST-CELLS          \ 8 cells = 64 bytes of reach
8 SPAN-BUFFER: ST-TINY          \ exactly one cell wide
131072 constant ST-LARGE-BYTES
ST-LARGE-BYTES 16 + SPAN-BUFFER: ST-LARGE
4 TYPED-BUFFER ST-IDX NUM:index

package SPANT
public

\ Declared over a CELL span on purpose: the widening test calls it with a BYTE
\ span, which the checker accepts.
: CELL-READ ( SPAN:span<cell> n -- n )
   SPAN:CELL@ ;

\ Declared over `span<n>`: `n` is the universal integer, so this accepts every
\ integer-element span in both directions. That is why no word in src/lib/span.f is
\ declared over `span<n>`.
: N-LEN ( SPAN:span<n> -- n )
   SPAN:LEN ;

private

: SRC8 ( -- str )
   s" abcdefgh" ;

: T-PRODUCERS ( -- )
   ST-BUF SPAN:LEN 64 T=
   ST-TINY SPAN:LEN 8 T=
   ST-CELLS SPAN:LEN 64 T=
   ST-CELLS SPAN:CELL-LEN 8 T=
   ST-BUF SPAN:$ STR:LEN 64 T= ;

: T-BYTES ( -- )
   65 ST-BUF 0 SPAN:U8!
   90 ST-BUF 63 SPAN:U8!
   ST-BUF 0 SPAN:U8@ 65 T=
   ST-BUF 63 SPAN:U8@ 90 T=
   ST-BUF 63 SPAN:AT c@ 90 T= ;

: T-CELLS ( -- )
   1234 ST-CELLS 7 SPAN:CELL!
   ST-CELLS 7 SPAN:CELL@ 1234 T=
   65 ST-CELLS 0 SPAN:CELL!
   ST-CELLS SPAN:BYTES SPAN:LEN 64 T=
   ST-CELLS SPAN:BYTES 0 SPAN:U8@ 65 T= ;

: T-NARROW ( -- )
   ST-BUF 0 SPAN:SKIP SPAN:LEN 64 T=
   ST-BUF 64 SPAN:SKIP SPAN:LEN 0 T=
   ST-BUF 0 SPAN:TAKE SPAN:LEN 0 T=
   ST-BUF 64 SPAN:TAKE SPAN:LEN 64 T=
   ST-BUF 8 SPAN:SKIP 8 SPAN:TAKE SPAN:LEN 8 T=
   ST-BUF 8 56 SPAN:SUB SPAN:LEN 56 T=
   ST-BUF 64 0 SPAN:SUB SPAN:LEN 0 T= ;

\ A narrowed span addresses the narrowed storage at its own offset 0.
: T-NARROW-ADDRESSES ( -- )
   77 ST-BUF 8 SPAN:U8!
   ST-BUF 8 SPAN:SKIP 0 SPAN:U8@ 77 T=
   ST-BUF 8 SPAN:SKIP SPAN:LEN 56 T=
   88 ST-BUF 8 8 SPAN:SUB 0 SPAN:U8!
   ST-BUF 8 SPAN:U8@ 88 T= ;

: T-COPY ( -- )
   42 ST-TINY SPAN:FILL
   SRC8 ST-TINY SPAN:COPY
   ST-TINY 0 SPAN:U8@ 97 T=
   ST-TINY 7 SPAN:U8@ 104 T=
   SRC8 STR:DATA 0 >str ST-TINY SPAN:COPY
   ST-TINY 0 SPAN:U8@ 97 T= ;

: T-COPY-NARROWED ( -- )
   42 ST-TINY SPAN:FILL
   SRC8 STR:DATA 4 >str ST-TINY 4 SPAN:TAKE SPAN:COPY     \ fits the narrowed reach
   ST-TINY 3 SPAN:U8@ 100 T=
   ST-TINY 4 SPAN:U8@ 42 T= ;                    \ untouched past the narrowing

: T-FILL ( -- )
   7 ST-BUF SPAN:FILL
   ST-BUF 0 SPAN:U8@ 7 T=
   ST-BUF 63 SPAN:U8@ 7 T=
   9 ST-BUF 8 SPAN:TAKE SPAN:FILL
   ST-BUF 7 SPAN:U8@ 9 T=
   ST-BUF 8 SPAN:U8@ 7 T= ;

: FILLED? ( n n -- bool )
   {: at:n len:n :}
   0 ST-BUF SPAN:FILL
   $5A ST-BUF at len SPAN:SUB SPAN:FILL
   true 64 0 ?do
      ST-BUF i SPAN:U8@
      i at >= i at len + < and if $5A else 0 then = and
   loop ;

: T-FILL-ENDS ( -- )
   true 9 0 ?do 18 0 ?do j i FILLED? and loop loop TTRUE ;

\ 128 KiB from each start within a cell: every byte of the buffer is read, the
\ ones before and after the span too.
: LARGE-FILLED? ( n -- bool )
   {: at:n :}
   0 ST-LARGE SPAN:FILL
   $A5 ST-LARGE at ST-LARGE-BYTES SPAN:SUB SPAN:FILL
   true ST-LARGE SPAN:LEN 0 ?do
      ST-LARGE i SPAN:U8@
      i at >= i at ST-LARGE-BYTES + < and if $A5 else 0 then = and
   loop ;

: T-FILL-LARGE ( -- )
   true 8 0 ?do i LARGE-FILLED? and loop TTRUE ;

: T-MAKE ( -- )
   ST-BUF SPAN:$ str> SPAN:MAKE SPAN:LEN 64 T=
   ST-BUF SPAN:$ STR:DATA 0 SPAN:MAKE SPAN:LEN 0 T= ;

: T-ALLOCATION ( ^u8 NUM:alloc-byte-len -- ) {: base:^ bytes :}
   base bytes MEM:ALLOCATION>SPAN {: s :}
   s SPAN:LEN 37 T=
   s SPAN:$ STR:DATA base = TTRUE
   65 s 36 SPAN:U8!
   base 36 + c@ 65 T= ;

: T-ALLOC ( -- )
   37 MEM:BYTES-ALLOC-LEN [: T-ALLOCATION ;] MEM:WITH-BYTES
   128 MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: s :}
   s SPAN:LEN 128 T=
   s 127 SPAN:U8@ 0 T=
   65 s 0 SPAN:U8!
   s 0 SPAN:U8@ 65 T=
   s 64 SPAN:SKIP SPAN:LEN 64 T=
   s MEM:FREE-SPAN ;

\ u8, cell and a nominal family element (NUM:index, from a TYPED-BUFFER, the
\ only checked way to hold a `^NUM:index`): the generic words are the same
\ words in all three.
: T-GENERIC ( -- )
   ST-BUF 8 SPAN:SKIP SPAN:LEN 56 T=
   ST-CELLS 8 SPAN:SKIP SPAN:CELL-LEN 7 T=
   0 ST-IDX 4 cells SPAN:MAKE SPAN:LEN 32 T=
   0 ST-IDX 4 cells SPAN:MAKE 8 SPAN:SKIP SPAN:LEN 24 T=
   0 ST-IDX 4 cells SPAN:MAKE 8 SPAN:TAKE SPAN:LEN 8 T= ;

: T-WIDENING ( -- )
   \ a byte span IS accepted where a cell span is declared (u8 widens into cell)
   s" STW-OPEN ( SPAN:span<u8> n -- n ) SPANT:CELL-READ" CHECK-QUIET-CANDIDATE! -1 T=
   \ and `n` is the universal integer, in both directions
   s" STW-N ( SPAN:span<u8> -- n ) SPANT:N-LEN" CHECK-QUIET-CANDIDATE! -1 T=
   s" STW-NC ( SPAN:span<cell> -- n ) SPANT:N-LEN" CHECK-QUIET-CANDIDATE! -1 T=
   \ the other direction stays a checker rejection at the element read
   s" STW-CU ( SPAN:span<cell> n -- u8 ) SPAN:U8@" CHECK-QUIET-CANDIDATE! 0 T=
   \ SPAN:MAKE binds its element from the pointer it is given, so a byte pointer
   \ mints a `span<u8>` that widens into a declared `span<cell>` exactly as
   \ STW-OPEN's argument does; the reverse narrowing is rejected in both places.
   \ Two concrete pointees never unify (`( ^cell -- u8 ) c@` is rejected), and
   \ SPAN:MAKE stays audited to src/lib/ and src/: the reach it takes is
   \ unchecked.
   s" STW-MINT ( ^u8 n -- SPAN:span<cell> ) SPAN:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
   s" STW-MINT2 ( ^cell n -- SPAN:span<u8> ) SPAN:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
   s" STW-PTRSTRICT ( ^cell -- u8 ) c@" CHECK-QUIET-CANDIDATE! 0 T=
   \ a bare pointer is not a span and a span is not a bare pointer
   s" STW-BARE ( ^u8 n -- n ) SPAN:LEN" CHECK-QUIET-CANDIDATE! 0 T=
   s" STW-PTR ( SPAN:span<u8> -- u8 ) c@" CHECK-QUIET-CANDIDATE! 0 T= ;

\ An open instantiation is a value like any other: `span`'s parameter occurs
\ only as a pointee, so every instance is two cells and the checker places the
\ row whatever the element is. A local captures it and a transport moves it
\ whole; only a family whose width reads its open argument stays one
\ conservative cell.
: T-OPEN-TRANSPORT ( -- )
   s" STO-LOCAL ( SPAN:span<a> -- n ) {: s :} 0" CHECK-QUIET-CANDIDATE! -1 T=
   s" STO-DUP ( SPAN:span<a> -- n ) dup SPAN:LEN nip" CHECK-QUIET-CANDIDATE! -1 T=
   s" STO-CLOSED ( SPAN:span<u8> -- n ) dup SPAN:LEN swap SPAN:LEN +" CHECK-QUIET-CANDIDATE! -1 T= ;

public

: SPANT-MAIN ( -- )
   T-RESET
   T-PRODUCERS
   T-BYTES
   T-CELLS
   T-NARROW
   T-NARROW-ADDRESSES
   T-COPY
   T-COPY-NARROWED
   T-FILL
   T-FILL-ENDS
   T-FILL-LARGE
   T-MAKE
   T-ALLOC
   T-GENERIC
   T-WIDENING
   T-OPEN-TRANSPORT
   T-REPORT ;

SPANT-MAIN

false [if] \ off until dot habu-add-the-checks-a49d054d
private

: SRC9 ( -- str )
   s" abcdefghi" ;

\ An index one past either end of the reach is E-SPAN-RANGE.
: T-INDEX-REJECTS ( -- )
   [: ST-BUF 64 SPAN:U8@ drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF -1 SPAN:U8@ drop ;] E-SPAN-RANGE TTHROWS
   [: 1 ST-BUF 64 SPAN:U8! ;] E-SPAN-RANGE TTHROWS
   [: 1 ST-BUF -1 SPAN:U8! ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 64 SPAN:AT drop ;] E-SPAN-RANGE TTHROWS
   [: ST-CELLS 8 SPAN:CELL@ drop ;] E-SPAN-RANGE TTHROWS
   [: ST-CELLS -1 SPAN:CELL@ drop ;] E-SPAN-RANGE TTHROWS
   [: 1 ST-CELLS 8 SPAN:CELL! ;] E-SPAN-RANGE TTHROWS
   [: ST-CELLS 8 SPAN:CELL-AT drop ;] E-SPAN-RANGE TTHROWS
   \ a byte span widened to a cell span: an 8-byte reach holds no second cell
   [: ST-TINY 1 CELL-READ drop ;] E-SPAN-RANGE TTHROWS ;

: T-NARROW-REJECTS ( -- )
   [: ST-BUF 65 SPAN:SKIP SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF -1 SPAN:SKIP SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 65 SPAN:TAKE SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF -1 SPAN:TAKE SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 8 57 SPAN:SUB SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 65 0 SPAN:SUB SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 0 65 SPAN:SUB SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 8 -1 SPAN:SUB SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 8 SPAN:SKIP 56 SPAN:U8@ drop ;] E-SPAN-RANGE TTHROWS
   [: ST-BUF 8 8 SPAN:SUB 8 SPAN:U8@ drop ;] E-SPAN-RANGE TTHROWS
   [: 0 ST-IDX 4 cells SPAN:MAKE 33 SPAN:SKIP SPAN:LEN drop ;] E-SPAN-RANGE TTHROWS ;

\ A rejected copy moves nothing.
: T-LENGTH-REJECTS ( -- )
   42 ST-TINY SPAN:FILL
   SRC8 ST-TINY SPAN:COPY
   [: SRC9 ST-TINY SPAN:COPY ;] E-SPAN-CAPACITY TTHROWS
   ST-TINY 0 SPAN:U8@ 97 T=
   ST-TINY 7 SPAN:U8@ 104 T=
   [: SRC8 STR:DATA -1 >str ST-TINY SPAN:COPY ;] E-SPAN-LENGTH TTHROWS
   ST-TINY 0 SPAN:U8@ 97 T=
   42 ST-TINY SPAN:FILL
   [: SRC8 ST-TINY 4 SPAN:TAKE SPAN:COPY ;] E-SPAN-CAPACITY TTHROWS
   ST-TINY 4 SPAN:U8@ 42 T=
   [: ST-BUF SPAN:$ STR:DATA -1 SPAN:MAKE SPAN:LEN drop ;] E-SPAN-LENGTH TTHROWS ;

T-RESET T-INDEX-REJECTS T-NARROW-REJECTS T-LENGTH-REJECTS T-REPORT
[then]

;package

s" span-test: ok" type cr
