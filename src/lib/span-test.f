\ span-test.f - src/lib/span.f: the reach travels with the pointer, each access
\ at the boundary, and a span's element type never widens.

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/span.f

64 SPAN-BUFFER: ST-BUF
8 SPAN-CELLS: ST-CELLS          \ 8 cells = 64 bytes of reach
8 SPAN-BUFFER: ST-TINY          \ exactly one cell wide
131072 constant ST-LARGE-BYTES
ST-LARGE-BYTES 16 + SPAN-BUFFER: ST-LARGE
4 TYPED-BUFFER ST-IDX NUMBER:index

package SPANT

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
   ST-CELLS SPAN:BYTES 0 SPAN:U8@ 65 T=
   ST-CELLS SPAN:BYTES SPAN:>CELLS 7 SPAN:CELL@ 1234 T= ;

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

: T-ALLOCATION ( ^u8 NUMBER:alloc-byte-len -- ) {: base:^ bytes :}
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

\ u8, cell and a nominal family element (NUMBER:index, from a TYPED-BUFFER, the
\ only checked way to hold a `^NUMBER:index`): the generic words are the same
\ words in all three.
: T-GENERIC ( -- )
   ST-BUF 8 SPAN:SKIP SPAN:LEN 56 T=
   ST-CELLS 8 SPAN:SKIP SPAN:CELL-LEN 7 T=
   0 ST-IDX 4 cells SPAN:MAKE SPAN:LEN 32 T=
   0 ST-IDX 4 cells SPAN:MAKE 8 SPAN:SKIP SPAN:LEN 24 T=
   0 ST-IDX 4 cells SPAN:MAKE 8 SPAN:TAKE SPAN:LEN 8 T= ;

: T-ELEMENT ( -- )
   s" STW-OPEN ( SPAN:span<u8> n -- n ) SPAN:CELL@" CHECK-QUIET-CANDIDATE! 0 T=
   s" STW-CU ( SPAN:span<n> n -- u8 ) SPAN:U8@" CHECK-QUIET-CANDIDATE! 0 T=
   \ `n` is an element type of its own, no wildcard
   s" STW-NC ( SPAN:span<cell> -- SPAN:span<n> )" CHECK-QUIET-CANDIDATE! 0 T=
   s" STW-MINT ( ^u8 n -- SPAN:span<n> ) SPAN:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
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
   T-ELEMENT
   T-OPEN-TRANSPORT
   T-REPORT ;

SPANT-MAIN

;package

s" span-test: ok" type cr
