\ Dynamic typed storage uses the real compiler, allocator
\ and accessor. The property keeps a model of CELL-BUF beside
\ it, the cells it holds and how many are reserved: a
\ reserve keeps every cell and fresh cells read zero, a
\ release empties it. Counts reach DB-MOST cells, past where
\ storage leaves the heap for a mapping.
require src/lib/test/assert.f
require src/lib/adt/option.f
require src/lib/memory.f
require src/lib/property.f

package DYNAMIC-BUFFER-TEST

NEWTYPE token
CAST: TOKEN ( n -- token )
CAST: TOKEN-N ( token -- n )

DYNAMIC-BUFFER TOKENS token
DYNAMIC-BUFFER OPTIONS option<n>
\ Address cells: the accessor hands back a pointer to a pointer; this element
\ type reads the head's declared cell and moves pointers when a reserve copies.
DYNAMIC-BUFFER ADDRS ^u8
\ The byte buffer: the accessor is `^u8` at byte i and a reserve counts bytes.
\ A cell buffer cannot be named CELLS: it collides with the built-in `cells`
\ (E-DUPLICATE-DEFINITION, rc 70).
DYNAMIC-BUFFER BYTES u8
\ The u16 and u32 buffers: the accessor is `^u16` or `^u32` at index times the
\ width, and a reserve counts elements.
DYNAMIC-BUFFER HALVES u16
DYNAMIC-BUFFER QUADS u32
\ The char buffer: the accessor is `^char` at byte i. A buffer named CHARS
\ collides with the built-in `chars`.
DYNAMIC-BUFFER LETTERS char
DYNAMIC-BUFFER CELL-BUF n
STRUCTURE triple DERIVE addr FIELD a n FIELD b n FIELD c n ;STRUCTURE
DYNAMIC-BUFFER WIDE triple
\ A control record no definer made, as a downstream table's: a declared head
\ and DYNAMIC-STORAGE:CONTROL-CELLS (one) cell; a shorter block would overlap
\ its neighbour's cells.
PTR-VARIABLE RAW-CTRL
create RAW-CTL DYNAMIC-STORAGE:CONTROL-CELLS cells allot
create MARK 8 allot
variable RAW

\ Declaration rejections are measured by evaluating the line and catching its
\ code.
TYPED-VARIABLE DB-EVAL-A ^u8
variable DB-EVAL-U
: DB-EVAL-RUN ( -- ) DB-EVAL-A @ DB-EVAL-U @ >str evaluate-closed ;
: DB-EVAL ( str -- n )
   {: src:str :}
   src STR:LEN DB-EVAL-U ! src STR:DATA DB-EVAL-A !
   [: DB-EVAL-RUN ;] catch ;

: OPTION-N ( option<n> -- n )
   MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The byte buffer retains its cell-rounded capacity across growth, including the
\ four bytes beyond the requested 100.
: BYTE-BUFFER ( -- )
   100 BYTES-RESERVE
   7 0 BYTES c!
   9 99 BYTES c!
   0 BYTES c@ 7 T=
   99 BYTES c@ 9 T=
   103 BYTES c@ 0 T=
   100000 BYTES-RESERVE
   0 BYTES c@ 7 T=
   99 BYTES c@ 9 T=
   1 BYTES-RESERVE
   0 BYTES c@ 7 T=
   99 BYTES c@ 9 T=
   s" BAD-BYTE-FETCH ( n -- n ) BYTES @" CHECK! 0 T=
   BYTES-RELEASE
   1 BYTES-RESERVE
   65 0 BYTES c!
   0 BYTES c@ 65 T=
   BYTES-RELEASE ;

\ Element i's value, every byte set: a high byte of $80 or more for every
\ index the buffers below reach, the low bytes varying with i.
: HALF ( n -- n ) $FFFF swap - ;
: QUAD ( n -- n ) $F1E2D3C4 + ;

\ How many of elements from..to-1 of HALVES or QUADS do not hold their value.
: HALF-MISSES ( n n -- n ) {: from:n to:n :}
   0 to from ?do i HALVES w@ i HALF <> if 1+ then loop ;
: QUAD-MISSES ( n n -- n ) {: from:n to:n :}
   0 to from ?do i QUADS l@ i QUAD <> if 1+ then loop ;

\ A u16 and a u32 buffer filled in their first block, then grown past it into a
\ mapping (80000 bytes) and filled there: each keeps every element, its
\ elements lie its width apart, and a store of all ones writes only its own.
: SUBCELL-BUFFERS ( -- )
   1 HALVES-RESERVE
   1 HALVES PTR>N 0 HALVES PTR>N - 2 T=
   32 0 ?do i HALF i HALVES w! loop
   40000 HALVES-RESERVE
   0 32 HALF-MISSES 0 T=
   40000 32 ?do i HALF i HALVES w! loop
   0 40000 HALF-MISSES 0 T=
   $FFFF 39998 HALVES w!
   39998 HALVES w@ $FFFF T=
   39997 39998 HALF-MISSES 0 T=  39999 40000 HALF-MISSES 0 T=
   HALVES-RELEASE
   1 QUADS-RESERVE
   1 QUADS PTR>N 0 QUADS PTR>N - 4 T=
   16 0 ?do i QUAD i QUADS l! loop
   20000 QUADS-RESERVE
   0 16 QUAD-MISSES 0 T=
   20000 16 ?do i QUAD i QUADS l! loop
   0 20000 QUAD-MISSES 0 T=
   $FFFFFFFF 19998 QUADS l!
   19998 QUADS l@ $FFFFFFFF T=
   19997 19998 QUAD-MISSES 0 T=  19999 20000 QUAD-MISSES 0 T=
   QUADS-RELEASE ;

: HALF@ ( ^u16 -- u16 ) @ ;
: HALF! ( u16 ^u16 -- ) ! ;
: QUAD@ ( ^u32 -- u32 ) @ ;
: QUAD! ( u32 ^u32 -- ) ! ;

\ `@` and `!` through a u16 or u32 element move only its bytes and read them
\ back unsigned, in these bodies and through the words above, whose one step
\ a caller replays.
: HALF-MOVES ( -- )
   8 HALVES-RESERVE  8 0 ?do i HALF i HALVES w! loop
   $FFFF 2 HALVES !  2 HALVES @ $FFFF T=
   $FFFF 5 HALVES HALF!  5 HALVES HALF@ $FFFF T=
   0 2 HALF-MISSES 0 T=  3 5 HALF-MISSES 0 T=  6 8 HALF-MISSES 0 T=
   HALVES-RELEASE ;
: QUAD-MOVES ( -- )
   8 QUADS-RESERVE  8 0 ?do i QUAD i QUADS l! loop
   $FFFFFFFF 2 QUADS !  2 QUADS @ $FFFFFFFF T=
   $FFFFFFFF 5 QUADS QUAD!  5 QUADS QUAD@ $FFFFFFFF T=
   0 2 QUAD-MISSES 0 T=  3 5 QUAD-MISSES 0 T=  6 8 QUAD-MISSES 0 T=
   QUADS-RELEASE ;

\ Element i of LETTERS read and written as a byte, apart from `@` and `!`.
: LETTER ( n -- u8 ) $C1 + >U8 ;
: LETTER-MISSES ( n n -- n ) {: from:n to:n :}
   0 to from ?do i LETTERS byte-view c@ i LETTER <> if 1+ then loop ;

\ Char elements lie a byte apart; `@` and `!` through one move only its byte and
\ read it back unsigned.
: CHAR-MOVES ( -- )
   8 LETTERS-RESERVE
   1 LETTERS PTR>N 0 LETTERS PTR>N - 1 T=
   8 0 ?do i LETTER i LETTERS byte-view c! loop
   $FF 2 LETTERS !  2 LETTERS @ $FF T=
   0 2 LETTER-MISSES 0 T=  3 8 LETTER-MISSES 0 T=
   LETTERS-RELEASE ;

\ A u8 from `c@` and a u16 element stored through a raw cell holding -1 write
\ the whole cell, in this body and at top level below.
variable WHOLE
create BYTE-SRC 1 allot
$41 BYTE-SRC c!
: RAW-CELL-STORES ( -- )
   -1 WHOLE !  BYTE-SRC c@ WHOLE !  WHOLE @ $41 T=
   1 HALVES-RESERVE  $8001 0 HALVES !
   -1 WHOLE !  0 HALVES @ WHOLE !  WHOLE @ $8001 T=
   HALVES-RELEASE ;
-1 WHOLE !  BYTE-SRC c@ WHOLE !  WHOLE @ $41 T=
1 HALVES-RESERVE  $8001 0 HALVES !
-1 WHOLE !  0 HALVES @ WHOLE !  WHOLE @ $8001 T=
HALVES-RELEASE

\ A store through a pointer whose pointee is open before the step, an unsigned
\ word's input or a CAST's `^t`, writes only the element's bytes.
: OPEN-STORE 0 HALVES @ swap ! ;
: OPEN-STORES ( -- )
   8 HALVES-RESERVE  8 0 ?do i HALF i HALVES w! loop
   3 HALVES OPEN-STORE  3 HALVES w@ $FFFF T=
   0 3 HALF-MISSES 0 T=  4 8 HALF-MISSES 0 T=
   HALVES-RELEASE ;
CAST: >ANY ( ^u8 -- ^t )
: BYTE-FILL ( -- ) 8 0 ?do $EE i BYTES c! loop ;
8 BYTES-RESERVE  BYTE-FILL
BYTE-SRC c@ 2 BYTES >ANY !
2 BYTES c@ $41 T=  1 BYTES c@ $EE T=  3 BYTES c@ $EE T=
BYTES-RELEASE

: RAW-RESERVE ( -- ) 3 RAW-CTRL RAW-CTL 24 DYNAMIC-STORAGE:RESERVE ;
: WIDE-MAP-FAIL ( -- ) $7FFFFFFFFFFFFFFF 24 / WIDE-RESERVE ;

: WIDE-BUFFER ( -- )
   0 WIDE-RESERVE
   1 WIDE-RESERVE                         \ capacity 64, two complete elements
   7 0 WIDE TRIPLE-A byte-view 63 + c!    \ fractional tail belongs to the block
   1 WIDE drop
   ['] WIDE-MAP-FAIL E-MEM-MAP TTHROWS
   0 WIDE TRIPLE-A byte-view 63 + c@ 7 T=
   3 WIDE-RESERVE                         \ capacity doubles to 128
   0 WIDE TRIPLE-A byte-view 63 + c@ 7 T=
   4 WIDE drop
   WIDE-RELEASE
   \ The downstream contract: a hand-made record reserves 72 bytes and releases
   \ to empty, its capacity read from the control block.
   RAW-RESERVE
   RAW-CTL @ 72 T=
   RAW-CTRL RAW-CTL DYNAMIC-STORAGE:RELEASE
   RAW-CTL @ 0 T= ;

32768 constant DB-MOST
300 constant DB-CASES
PTR-VARIABLE DB-MODEL-P                   \ DB-MOST cells
variable DB-COUNT
TYPED-VARIABLE DB-RUN PROP:config

: DB-MODEL ( n -- ^n ) cells DB-MODEL-P @ + CELL-VIEW ;

: DB-STORE ( -- )
   DB-COUNT @ 1 max PROP:RND% {: at:n :}
   PROP:RND {: v:n :}
   DB-COUNT @ 0= if exit then
   s" store at " at PROP:NOTE-N
   v at CELL-BUF !  v at DB-MODEL ! ;

\ A count on a log scale, so most are small and a few reach
\ a mapping.
: DB-RESERVE ( -- )
   16 PROP:RND% {: k:n :}
   1 k lshift PROP:RND% {: n:n :}
   s" reserve " n PROP:NOTE-N
   n CELL-BUF-RESERVE
   DB-COUNT @ n max DB-COUNT ! ;

: DB-EMPTY ( -- )
   CELL-BUF-RELEASE
   DB-COUNT @ 0 ?do  0 i DB-MODEL !  loop
   0 DB-COUNT ! ;

: DB-RELEASE ( -- )
   s" release; " PROP:NOTE  DB-EMPTY ;

\ Cell i holds the model's value.
: DB-CELL ( n -- )
   {: i:n :}
   i CELL-BUF @  i DB-MODEL @ {: got:n want:n :}
   got want = if exit then
   s" cell " i PROP:NOTE-N  got want s" value" PROP:AGREE ;

: DB-OK? ( -- bool )
   DB-EMPTY
   begin 24 PROP:MORE? while
      8 PROP:RND% {: op:n :}
      op 4 < if
         DB-STORE
      else op 7 < if
         DB-RESERVE
      else
         DB-RELEASE
      then then
      DB-COUNT @ 0 ?do i DB-CELL loop
   repeat true ;

: DB-PROPERTY ( -- )
   DB-MOST cells MEM-ALLOC-BYTES drop DB-MODEL-P !
   DB-CASES DB-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED DB-RUN PROP-CONFIG:SEED !
   s" cells match their model through random reserves, stores and releases" T-LABEL
   DB-RUN [: DB-OK? ;] PROP:CHECK TTRUE
   CELL-BUF-RELEASE
   DB-MODEL-P @
   DB-MOST cells MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ Elements from..to-1 of CELL-BUF hold their indices, and how many below count
\ do not.
: CELL-FILL ( n n -- ) {: from:n to:n :} to from ?do i i CELL-BUF ! loop ;
: CELL-MISSES ( n -- n ) {: count:n :} 0 count 0 ?do i CELL-BUF @ i <> if 1+ then loop ;
: CELL-MAP-FAIL ( -- ) $7FFFFFFFFFFFFFFF 8 / CELL-BUF-RESERVE ;

\ Doubling from one cell to 8 MiB keeps every element: from 64 KiB on, each
\ growth resizes the buffer's mapping, and a resize it rejects keeps them too.
: GROWN-BUFFER ( -- )
   21 0 ?do
      1 i lshift {: count:n :}
      count CELL-BUF-RESERVE
      count 2 / count CELL-FILL
      count CELL-MISSES 0 T=
   loop
   ['] CELL-MAP-FAIL E-MEM-MAP TTHROWS
   1 20 lshift CELL-MISSES 0 T=
   CELL-BUF-RELEASE ;

\ A resize keeps the first min(old, new) bytes; a new size not above zero
\ answers the address and -1 and leaves the mapping as it was.
: MREMAP-RESIZE ( -- )
   $10000 map-anon 0 T= {: p:^u8 :}
   7 p c!  9 p $FFFF + c!
   p $10000 $200000 mremap 0 T= {: q:^u8 :}
   q c@ 7 T=  q $FFFF + c@ 9 T=  q $1FFFFF + c@ 0 T=
   5 q $1FFFFF + c!
   q $200000 $10000 mremap 0 T= {: r:^u8 :}
   r c@ 7 T=  r $FFFF + c@ 9 T=
   r $10000 0 mremap -1 T= r = TTRUE
   r $10000 -1 mremap -1 T= r = TTRUE
   r c@ 7 T=  r $FFFF + c@ 9 T=
   r $10000 munmap 0 T= ;

: RUN ( -- )
   T-RESET
   0 map-anon nip 0< TTRUE
   1 TOKENS-RESERVE
   42 TOKEN 0 TOKENS !
   1024 TOKENS-RESERVE
   0 TOKENS @ TOKEN-N 42 T=
   99 TOKEN 1023 TOKENS !
   1 TOKENS-RESERVE
   1023 TOKENS @ TOKEN-N 99 T=
   1 OPTIONS-RESERVE
   123 OPTION:SOME 0 OPTIONS !
   1024 OPTIONS-RESERVE
   0 OPTIONS @ OPTION-N 123 T=
   OPTION:NONE 1023 OPTIONS !
   1023 OPTIONS @ OPTION-N -1 T=
   4 ADDRS-RESERVE
   MARK byte-view 0 ADDRS !
   MARK byte-view 3 ADDRS !
   0 ADDRS @ MARK byte-view = TTRUE
   1024 ADDRS-RESERVE
   0 ADDRS @ MARK byte-view = TTRUE
   3 ADDRS @ MARK byte-view = TTRUE
   0 TOKENS @ TOKEN-N 42 T=
   s" BAD-TOKEN-STORE ( n -- ) 0 TOKENS !" CHECK! 0 T=
   s" BAD-TOKEN-POINTER ( -- ^token ) RAW" CHECK! 0 T=
   s" BAD-DYNAMIC-DEF ( -- ) DYNAMIC-BUFFER X n" CHECK! 0 T=
   TOKENS-RELEASE
   OPTIONS-RELEASE
   ADDRS-RELEASE
   BYTE-BUFFER
   SUBCELL-BUFFERS
   HALF-MOVES
   QUAD-MOVES
   CHAR-MOVES
   RAW-CELL-STORES
   OPEN-STORES
   DB-PROPERTY
   GROWN-BUFFER
   MREMAP-RESIZE
   WIDE-BUFFER
   T-REPORT ;

RUN

false [if] \ off until dot habu-add-the-checks-a49d054d
: BAD-LOW ( -- ) -1 TOKENS drop ;
: BAD-HIGH ( -- ) $7FFFFFFFFFFFFFFF TOKENS drop ;
: BAD-SIZE ( -- ) -1 TOKENS-RESERVE ;
: BAD-OVERFLOW ( -- ) $7FFFFFFFFFFFFFFF OPTIONS-RESERVE ;
: AFTER-RELEASE ( -- ) 0 TOKENS drop ;
: BAD-BYTE-LOW ( -- ) -1 BYTES drop ;
: BAD-BYTE-HIGH ( -- ) $7FFFFFFFFFFFFFFF BYTES drop ;
: AFTER-BYTE-RELEASE ( -- ) 0 BYTES drop ;
\ 100 bytes reserved from empty is a capacity of 104 - the first cell multiple
\ at or above it - and the accessor bounds by that capacity, in bytes.
: BYTE-AT-CAP ( -- ) 104 BYTES drop ;
: WIDE-PAST ( -- ) 2 WIDE drop ;
: WIDE-PAST-GROWN ( -- ) 5 WIDE drop ;

: BOUNDS-BUFFERS ( -- )
   T-RESET
   1 TOKENS-RESERVE
   ['] BAD-LOW 7122 TTHROWS
   ['] BAD-HIGH 7122 TTHROWS
   ['] BAD-SIZE 7121 TTHROWS
   ['] BAD-OVERFLOW 7121 TTHROWS
   TOKENS-RELEASE
   ['] AFTER-RELEASE 7122 TTHROWS
   100 BYTES-RESERVE
   ['] BYTE-AT-CAP 7122 TTHROWS
   ['] BAD-BYTE-LOW 7122 TTHROWS
   ['] BAD-BYTE-HIGH 7122 TTHROWS
   BYTES-RELEASE
   ['] AFTER-BYTE-RELEASE 7122 TTHROWS
   0 WIDE-RESERVE
   ['] WIDE-PAST 7122 TTHROWS
   1 WIDE-RESERVE
   ['] WIDE-PAST 7122 TTHROWS
   3 WIDE-RESERVE
   ['] WIDE-PAST-GROWN 7122 TTHROWS
   T-REPORT ;

BOUNDS-BUFFERS
[then]
;package
