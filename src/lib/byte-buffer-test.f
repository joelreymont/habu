\ byte-buffer-test.f - focused tests for the owned growable byte buffer.
\ The property drives BUFT-PROP-BUF through random
\ operations beside a model of its bytes, length and
\ capacity; lengths reach four pages, so blocks cross from
\ the heap to a mapping and back.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/habu/stack-abi.f
require src/lib/byte-buffer.f
require src/lib/property.f

create BUFT-BUF BUF:HDR-BYTES allot
create BUFT-REL-BUF BUF:HDR-BYTES allot
create BUFT-EMPTY-BUF BUF:HDR-BYTES allot
create BUFT-PROP-BUF BUF:HDR-BYTES allot

32 constant BUFT-CAP0
STACK-ABI:PAGE-BYTES constant BUFT-PAGE      \ the smallest capacity BUF maps
100 constant BUFT-SMALL-N
16 constant BUFT-SMALL-CAP
$1000 constant BUFT-PAGE-MIN                 \ the smallest page any target maps
create BUFT-SMALL BUFT-SMALL-N BUF:HDR-BYTES * allot
create BUFT-BASES BUFT-SMALL-N cells allot

CAST: BUFT-BL>RAW ( NUM:byte-len -- n )

: BUFT-TLEN ( ^a -- n )  BUF:LEN@ BUFT-BL>RAW ;
: BUFT-TCAP ( ^a -- n )  BUF:CAP@ BUFT-BL>RAW ;

: BUFT-BLEN ( str -- ^u8 NUM:byte-len ) {: s:str :}
   s STR:DATA s STR:LEN BUF:N>BLEN ;

: BUFT-CHECK-REJECTS ( str -- )
   CHECK-QUIET-CANDIDATE! 0 T= ;

\ Re-init of a live header would leak its block, so each test opens from a
\ disposed header.
: BUFT-FRESH ( n -- )  BUFT-BUF BUF:DISPOSE  BUFT-BUF swap BUF:N>BLEN BUF:INIT ;
: BUFT-REL-INIT ( n -- )  BUFT-REL-BUF BUF:DISPOSE  BUFT-REL-BUF swap BUF:N>BLEN BUF:INIT ;

\ Reacquire the active span after growth; stored row offsets remain valid.
: BUFT-CONTENT ( -- )
   8 BUFT-FRESH
   BUFT-BUF BUF:SPAN SPAN:LEN 0 T=
   s" abc" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN 3 0 SPAN:SUB SPAN:LEN 0 T=
   1 2 {: off:n len:n :}
   s" defghijk" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN off len SPAN:SUB SPAN:$ s" bc" T$= ;

: BUFT-GROW-TAIL-OVERFLOW ( -- )
   2 BUFT-FRESH
   65 BUFT-BUF BUF:APPEND-BYTE
   BUFT-BUF MEM-MAX-N BUF:N>BLEN BUF:GROW SPAN:LEN drop ;

: BUFT-CLEAR ( -- )
   8 BUFT-FRESH
   s" data" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ drop {: before:^ :}
   BUFT-BUF BUF:CLEAR
   BUFT-BUF BUFT-TLEN 0 T=
   BUFT-BUF BUFT-TCAP 8 T=
   BUFT-BUF BUF:SPAN$ drop before = TTRUE
   s" new" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" new" T$= ;

\ CLEAR leaves the longer text's tail past the length; WIPE zeroes it too.
: BUFT-WIPE ( -- )
   8 BUFT-FRESH
   s" a longer secret" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:CLEAR
   s" short" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUFT-TCAP {: cap:n :}
   BUFT-BUF BUF:WIPE
   BUFT-BUF BUFT-TLEN 0 T=
   BUFT-BUF BUFT-TCAP cap T=
   BUFT-BUF BUF:SPAN$ drop {: p:^ :}
   cap 0 ?do p i + c@ 0 T= loop
   BUFT-BUF BUF:DISPOSE
   BUFT-BUF BUF:WIPE
   BUFT-BUF BUFT-TLEN 0 T=
   BUFT-BUF BUFT-TCAP 0 T= ;

: BUFT-LEN-STORE ( -- )
   8 BUFT-FRESH
   s" data" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ drop {: before:^ :}
   2 BUF:N>BLEN BUFT-BUF BUF:LEN!
   BUFT-BUF BUFT-TLEN 2 T=
   BUFT-BUF BUFT-TCAP 8 T=
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW {: data:^ len:n :}
   data before = TTRUE
   data len >str s" da" T$=
   s" X" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" daX" T$=
   8 BUF:N>BLEN BUFT-BUF BUF:LEN!
   BUFT-BUF BUFT-TLEN 8 T=
   BUFT-BUF BUFT-TCAP 8 T= ;

: BUFT-APPEND-REPLACED ( -- )
   4 BUFT-FRESH
   s" pre" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   s" ab-cd-ef" s" -" s" +++" BUFT-BUF BUF:APPEND-REPLACED 2 T=      \ grows across the pieces
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" preab+++cd+++ef" T$=
   8 BUFT-FRESH
   s" xx-yy-" s" -" s" " BUFT-BUF BUF:APPEND-REPLACED 2 T=          \ an empty new removes every old
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" xxyy" T$=
   BUFT-BUF BUF:CLEAR
   s" --a--" s" --" s" x" BUFT-BUF BUF:APPEND-REPLACED 2 T=         \ old at both ends
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" xax" T$=
   BUFT-BUF BUF:CLEAR
   s" aaa" s" aa" s" b" BUFT-BUF BUF:APPEND-REPLACED 1 T=           \ non-overlapping, as STR:COUNT-SUB counts
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" ba" T$=
   BUFT-BUF BUF:CLEAR
   s" abc" s" z" s" q" BUFT-BUF BUF:APPEND-REPLACED 0 T=            \ absent old: the text as it is
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" abc" T$=
   BUFT-BUF BUF:CLEAR
   s" abc" s" " s" q" BUFT-BUF BUF:APPEND-REPLACED 0 T=             \ empty old: STR:COUNT-SUB's zero
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" abc" T$=
   s" -" s" -" BUFT-BUF BUF:SPAN$ BUFT-BL>RAW drop 1 + 0 >str
   BUFT-BUF BUF:APPEND-REPLACED 1 T=                                \ an empty new inside overlaps nothing
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" abc" T$= ;

\ Address reuse proves a mapping was freed.
: BUFT-GROW-RELEASES ( -- )
   BUFT-PAGE BUFT-REL-INIT
   BUFT-REL-BUF BUF:SPAN$ drop {: old:^ :}
   BUFT-REL-BUF BUFT-PAGE 2 * BUF:N>BLEN BUF:RESERVE
   BUFT-PAGE MEM-ALLOC-BYTES drop {: reuse:^ :}        \ a fresh same-size mapping refills the freed hole
   reuse old = TTRUE ;

: BUFT-DISPOSE-RELEASES ( -- )
   BUFT-PAGE BUFT-REL-INIT
   BUFT-REL-BUF BUF:SPAN$ drop {: old:^ :}
   BUFT-REL-BUF BUF:DISPOSE
   BUFT-PAGE MEM-ALLOC-BYTES drop {: reuse:^ :}
   reuse old = TTRUE ;

: BUFT-DISPOSE-DOUBLE ( -- )
   BUFT-CAP0 BUFT-REL-INIT
   BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF BUF:DISPOSE ;

: BUFT-DISPOSE-CYCLE-BOUNDED ( -- )
   BUFT-PAGE BUFT-REL-INIT
   BUFT-REL-BUF BUF:SPAN$ drop {: base:^ :}
   BUFT-REL-BUF BUF:DISPOSE
   8 0 ?do
      BUFT-PAGE BUFT-REL-INIT
      BUFT-REL-BUF BUF:SPAN$ drop base = TTRUE         \ every cycle refills the same freed hole
      BUFT-REL-BUF BUF:DISPOSE
   loop ;

\ A header holding no block, fresh or disposed, stays empty through a RESET to
\ zero and a DISPOSE; an append then makes its block.
: BUFT-EMPTY ( -- )
   BUFT-EMPTY-BUF 0 BUF:N>BLEN BUF:RESET
   BUFT-EMPTY-BUF BUFT-TLEN 0 T=
   BUFT-EMPTY-BUF BUFT-TCAP 0 T=
   BUFT-EMPTY-BUF BUF:DISPOSE
   BUFT-EMPTY-BUF BUFT-TLEN 0 T=
   BUFT-EMPTY-BUF BUFT-TCAP 0 T=
   BUFT-EMPTY-BUF BUF:DISPOSE
   BUFT-EMPTY-BUF BUFT-TLEN 0 T=
   BUFT-EMPTY-BUF BUFT-TCAP 0 T=
   s" abc" BUFT-BLEN BUFT-EMPTY-BUF BUF:APPEND-SPAN
   BUFT-EMPTY-BUF BUFT-TCAP 3 T=
   BUFT-EMPTY-BUF BUF:SPAN$ BUFT-BL>RAW >str s" abc" T$=
   BUFT-EMPTY-BUF BUF:DISPOSE ;

: BUFT-GROW-FAIL-ATOMIC ( -- )
   BUFT-CAP0 BUFT-REL-INIT
   s" keep" BUFT-BLEN BUFT-REL-BUF BUF:APPEND-SPAN
   BUFT-REL-BUF BUF:SPAN$ drop {: before:^ :}
   [: BUFT-REL-BUF MEM-MAX-N BUF:N>BLEN BUF:RESERVE ;] E-MEM-MAP TTHROWSQ   \ mmap of the whole space fails
   BUFT-REL-BUF BUF:SPAN$ drop before = TTRUE
   BUFT-REL-BUF BUFT-TLEN 4 T=
   BUFT-REL-BUF BUFT-TCAP BUFT-CAP0 T=
   BUFT-REL-BUF BUF:SPAN$ BUFT-BL>RAW >str s" keep" T$= ;

: BUFT-CAP-ZERO ( -- )    0 BUFT-FRESH ;
: BUFT-APPEND-OVERFLOW ( -- )
   2 BUFT-FRESH
   65 BUFT-BUF BUF:APPEND-BYTE
   s" x" STR:DATA MEM-MAX-N BUF:N>BLEN BUFT-BUF BUF:APPEND-SPAN ;  \ 1 + MAX-BYTES wraps below zero

: BUFT-SMALL-AT ( n -- ^u8 )  BUF:HDR-BYTES * BUFT-SMALL + ;

: BUFT-SMALL-BASE ( n -- n )  BUFT-SMALL-AT BUF:SPAN$ drop NULL-PTR - ;

: BUFT-SMALL-GAP ( n -- n ) {: k:n :}
   k BUFT-SMALL-BASE  k 1 - BUFT-SMALL-BASE  - abs ;

\ A mapping per block puts each at least a page from the last: none share.
: BUFT-SMALL-SHARE ( -- )
   BUFT-SMALL-N 0 ?do  i BUFT-SMALL-AT BUFT-SMALL-CAP BUF:N>BLEN BUF:INIT  loop
   0 BUFT-SMALL-N 1 ?do  i BUFT-SMALL-GAP BUFT-PAGE-MIN < if 1 + then  loop
   BUFT-SMALL-N 2 / >= TTRUE
   BUFT-SMALL-N 0 ?do  i BUFT-SMALL-AT BUF:DISPOSE  loop ;

: BUFT-BASE-AT ( n -- ^n )  cells BUFT-BASES + CELL-VIEW ;

\ Whether no earlier cycle recorded the base cycle k recorded.
: BUFT-BASE-NEW? ( n -- bool ) {: k:n :}
   true  k 0 ?do  i BUFT-BASE-AT @  k BUFT-BASE-AT @  = if drop false then  loop ;

\ The allocator may hand a freed block back in any order, so this bounds the
\ distinct blocks over many cycles; a skipped free gives one per cycle.
: BUFT-SMALL-REUSE ( -- )
   BUFT-SMALL-N 0 ?do
      0 BUFT-SMALL-AT BUFT-CAP0 BUF:N>BLEN BUF:INIT
      0 BUFT-SMALL-BASE  i BUFT-BASE-AT !
      0 BUFT-SMALL-AT BUF:DISPOSE
   loop
   0 BUFT-SMALL-N 0 ?do  i BUFT-BASE-NEW? if 1 + then  loop
   16 <= TTRUE ;

BUFT-PAGE 4 * constant BUFT-MOST
200 constant BUFT-CASES
\ BUFT-MOST source bytes
PTR-VARIABLE BUFT-POOL-P
\ BUFT-MOST bytes, the model's content
PTR-VARIABLE BUFT-MODEL-P
variable BUFT-M-LEN
variable BUFT-M-CAP
TYPED-VARIABLE BUFT-PROP-RUN PROP:config

: BUFT-POOL ( -- ^u8 ) BUFT-POOL-P @ ;
: BUFT-MODEL ( -- ^u8 ) BUFT-MODEL-P @ ;
: BUFT-ROOM ( -- n ) BUFT-MOST BUFT-M-LEN @ - ;

\ A length on a log scale, so most draws are short and a few
\ span pages.
: BUFT-SIZE ( n -- n ) {: most:n :}
   19 PROP:RND% {: k:n :}
   1 k lshift PROP:RND% most min ;

: BUFT-POOL-AT ( n -- ^u8 ) {: u:n :}
   BUFT-MOST u - 1+ PROP:RND% BUFT-POOL + ;

\ Capacity after a need: ENSURE, GROW and appends double
\ from a nonzero capacity until it holds the need; a header
\ with no block takes the need.
: BUFT-M-NEED ( n -- ) {: need:n :}
   need BUFT-M-CAP @ <= if exit then
   BUFT-M-CAP @ 0= if need BUFT-M-CAP ! exit then
   BUFT-M-CAP @ begin dup need < while 2 * repeat
   BUFT-M-CAP ! ;

: BUFT-M-RESERVE ( n -- ) BUFT-M-CAP @ max BUFT-M-CAP ! ;

: BUFT-M-APPEND ( ^u8 n -- ) {: src:^ u:n :}
   BUFT-M-LEN @ u + BUFT-M-NEED
   src BUFT-MODEL BUFT-M-LEN @ + u BYTE-COPY
   u BUFT-M-LEN +! ;

: BUFT-DO-BYTE ( -- )
   256 PROP:RND% {: b:n :}
   s" byte " b PROP:NOTE-N
   BUFT-ROOM 0= if exit then
   b BUFT-PROP-BUF BUF:APPEND-BYTE
   BUFT-M-LEN @ 1+ BUFT-M-NEED
   b BUFT-MODEL BUFT-M-LEN @ + c!
   1 BUFT-M-LEN +! ;

: BUFT-DO-APPEND ( -- )
   BUFT-ROOM BUFT-SIZE {: u:n :}
   u BUFT-POOL-AT {: src:^ :}
   s" append " u PROP:NOTE-N
   src u BUF:N>BLEN BUFT-PROP-BUF BUF:APPEND-SPAN
   src u BUFT-M-APPEND ;

\ The source is the buffer's own bytes, which growth moves.
: BUFT-DO-SELF ( -- )
   BUFT-M-LEN @ 1+ PROP:RND% {: at:n :}
   BUFT-M-LEN @ at -  BUFT-ROOM min  1+ PROP:RND% {: u:n :}
   s" self from " at PROP:NOTE-N  s" self " u PROP:NOTE-N
   BUFT-PROP-BUF BUF:SPAN$ drop at + u BUF:N>BLEN
   BUFT-PROP-BUF BUF:APPEND-SPAN
   BUFT-MODEL at + u BUFT-M-APPEND ;

: BUFT-DO-GROW ( -- )
   BUFT-ROOM BUFT-SIZE {: u:n :}
   u BUFT-POOL-AT {: src:^ :}
   s" grow " u PROP:NOTE-N
   BUFT-PROP-BUF u BUF:N>BLEN BUF:GROW {: s :}
   s SPAN:LEN u s" GROW span length" PROP:AGREE
   src u >str s SPAN:COPY
   src u BUFT-M-APPEND ;

: BUFT-DO-RESERVE ( -- )
   BUFT-MOST BUFT-SIZE {: n:n :}
   s" reserve " n PROP:NOTE-N
   BUFT-PROP-BUF n BUF:N>BLEN BUF:RESERVE
   n BUFT-M-RESERVE ;

\ Half the needs are the capacity times a power of two,
\ where doubling stops.
: BUFT-DO-ENSURE ( -- )
   2 PROP:RND% 0= if
      BUFT-MOST BUFT-SIZE
   else
      BUFT-M-CAP @ 4 PROP:RND% lshift
   then
   {: n:n :}
   s" ensure " n PROP:NOTE-N
   BUFT-PROP-BUF n BUF:N>BLEN BUF:ENSURE
   n BUFT-M-NEED ;

: BUFT-DO-RESIZE ( -- )
   BUFT-ROOM BUFT-SIZE BUFT-M-LEN @ + 1 max {: n:n :}
   s" resize " n PROP:NOTE-N
   BUFT-PROP-BUF n BUF:N>BLEN BUF:RESIZE
   n BUFT-M-CAP ! ;

: BUFT-DO-CLEAR ( -- )
   s" clear; " PROP:NOTE
   BUFT-PROP-BUF BUF:CLEAR
   0 BUFT-M-LEN ! ;

: BUFT-DO-REPLACE ( -- )
   BUFT-MOST BUFT-SIZE {: u:n :}
   u BUFT-POOL-AT {: src:^ :}
   s" replace " u PROP:NOTE-N
   src u BUF:N>BLEN BUFT-PROP-BUF BUF:REPLACE
   u BUFT-M-RESERVE
   src BUFT-MODEL u BYTE-COPY
   u BUFT-M-LEN ! ;

: BUFT-DO-DISPOSE ( -- )
   s" dispose; " PROP:NOTE
   BUFT-PROP-BUF BUF:DISPOSE
   0 BUFT-M-LEN !  0 BUFT-M-CAP ! ;

: BUFT-DO-CUT ( -- )
   BUFT-M-LEN @ 1+ PROP:RND% {: n:n :}
   s" length " n PROP:NOTE-N
   n BUF:N>BLEN BUFT-PROP-BUF BUF:LEN!
   n BUFT-M-LEN ! ;

: BUFT-DO-RESET ( -- )
   BUFT-MOST BUFT-SIZE {: n:n :}
   s" reset " n PROP:NOTE-N
   BUFT-PROP-BUF n BUF:N>BLEN BUF:RESET
   0 BUFT-M-LEN !  n BUFT-M-RESERVE ;

: BUFT-OP ( -- )
   12 PROP:RND% {: op:n :}
   op 0 = if BUFT-DO-BYTE exit then
   op 1 = if BUFT-DO-APPEND exit then
   op 2 = if BUFT-DO-SELF exit then
   op 3 = if BUFT-DO-GROW exit then
   op 4 = if BUFT-DO-RESERVE exit then
   op 5 = if BUFT-DO-ENSURE exit then
   op 6 = if BUFT-DO-RESIZE exit then
   op 7 = if BUFT-DO-CLEAR exit then
   op 8 = if BUFT-DO-REPLACE exit then
   op 9 = if BUFT-DO-DISPOSE exit then
   op 10 = if BUFT-DO-CUT exit then
   BUFT-DO-RESET ;

: BUFT-SAME ( -- )
   BUFT-PROP-BUF BUFT-TLEN BUFT-M-LEN @ s" length" PROP:AGREE
   BUFT-PROP-BUF BUFT-TCAP BUFT-M-CAP @ s" capacity" PROP:AGREE
   BUFT-PROP-BUF BUF:SPAN$ BUFT-BL>RAW >str
   BUFT-MODEL BUFT-M-LEN @ >str  s" bytes" PROP:AGREE$ ;

\ A case opens on a header with no block, or one INIT gave a
\ drawn capacity.
: BUFT-START ( -- )
   BUFT-PROP-BUF BUF:DISPOSE  0 BUFT-M-LEN !  0 BUFT-M-CAP !
   2 PROP:RND% 0= if exit then
   BUFT-MOST BUFT-SIZE 1 max {: cap:n :}
   s" init " cap PROP:NOTE-N
   BUFT-PROP-BUF cap BUF:N>BLEN BUF:INIT
   cap BUFT-M-CAP ! ;

: BUFT-MODEL-OK? ( -- bool )
   BUFT-START
   begin 24 PROP:MORE? while
      BUFT-OP  BUFT-SAME
   repeat true ;

: BUFT-RELEASE ( ^u8 -- )
   BUFT-MOST MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

: BUFT-PROPERTY ( -- )
   BUFT-MOST MEM-ALLOC-BYTES drop BUFT-POOL-P !
   BUFT-MOST MEM-ALLOC-BYTES drop BUFT-MODEL-P !
   BUFT-MOST 0 ?do
      i 7 *  i 9 rshift +  255 and  BUFT-POOL i + c!
   loop
   BUFT-CASES BUFT-PROP-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED BUFT-PROP-RUN PROP-CONFIG:SEED !
   BUFT-PROP-RUN [: BUFT-MODEL-OK? ;] PROP:CHECK TTRUE
   BUFT-PROP-BUF BUF:DISPOSE
   BUFT-POOL BUFT-RELEASE  BUFT-MODEL BUFT-RELEASE ;

: BUFT-RUN ( -- )
   T-RESET
   s" shared byte-length conversions admit zero and the full nonnegative range" T-LABEL
   0 BUF:N>BLEN BUF:BLEN>N 0 T=
   MEM-MAX-N BUF:N>BLEN BUF:BLEN>N MEM-MAX-N T=
   s" an empty range at the length is taken, and offsets saved before growth stay valid" T-LABEL
   BUFT-CONTENT
   s" resize to zero capacity is rejected" T-LABEL
   [: BUFT-BUF 0 BUF:N>BLEN BUF:RESIZE ;] E-BUF-CAPACITY TTHROWSQ
   s" clear empties the buffer and keeps its capacity and block" T-LABEL
   BUFT-CLEAR
   s" wipe zeroes the whole capacity, and a disposed buffer wipes as empty" T-LABEL
   BUFT-WIPE
   s" storing a length keeps the bytes under it, and the full capacity is allowed" T-LABEL
   BUFT-LEN-STORE
   s" append-replaced substitutes each old piece and counts the substitutions" T-LABEL
   BUFT-APPEND-REPLACED
   s" growth frees the old mapping" T-LABEL
   BUFT-GROW-RELEASES
   s" dispose frees the mapping" T-LABEL
   BUFT-DISPOSE-RELEASES
   s" a second dispose is harmless" T-LABEL
   BUFT-DISPOSE-DOUBLE
   s" repeated init and dispose reuse one mapping" T-LABEL
   BUFT-DISPOSE-CYCLE-BOUNDED
   s" small buffers lie within a page of each other" T-LABEL
   BUFT-SMALL-SHARE
   s" a disposed small buffer's block is reused" T-LABEL
   BUFT-SMALL-REUSE
   s" a fresh or disposed header stays empty through reset to zero and dispose, and an append makes its block" T-LABEL
   [: BUFT-EMPTY ;] catch 0 T=
   s" a failed growth leaves the buffer as it was" T-LABEL
   BUFT-GROW-FAIL-ATOMIC
   s" init with zero capacity is rejected" T-LABEL
   [: BUFT-CAP-ZERO ;] E-BUF-CAPACITY TTHROWSQ
   s" an append whose length would wrap is rejected" T-LABEL
   [: BUFT-APPEND-OVERFLOW ;] E-BUF-CAPACITY TTHROWSQ
   s" a grow whose length would wrap is rejected" T-LABEL
   [: BUFT-GROW-TAIL-OVERFLOW ;] E-BUF-CAPACITY TTHROWSQ
   s" a rejected grow leaves the length where it was" T-LABEL
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" A" T$=
   BUFT-REL-BUF BUF:DISPOSE
   s" a buffer matches its model through random operations across a page" T-LABEL
   BUFT-PROPERTY
   s" init and append-span accept a typed byte length" T-LABEL
   s" BOK-INIT ( ^a NUM:byte-len -- ) BUF:INIT" CHECK-QUIET-CANDIDATE! -1 T=
   s" BOK-SPAN ( ^u8 NUM:byte-len ^a -- ) BUF:APPEND-SPAN" CHECK-QUIET-CANDIDATE! -1 T=
   s" init, append-span, reserve and ensure reject a raw cell for a byte length" T-LABEL
   s" BSWAP-RAW-CAP ( ^a n -- ) BUF:INIT" BUFT-CHECK-REJECTS
   s" BSWAP-RAW-SPAN ( ^u8 n ^a -- ) BUF:APPEND-SPAN" BUFT-CHECK-REJECTS
   s" BSWAP-RAW-RESERVE ( ^a n -- ) BUF:RESERVE" BUFT-CHECK-REJECTS
   s" BSWAP-RAW-ENSURE ( ^a n -- ) BUF:ENSURE" BUFT-CHECK-REJECTS
   s" storing a length accepts a typed byte length" T-LABEL
   s" BOK-LEN ( NUM:byte-len ^a -- ) BUF:LEN!" CHECK-QUIET-CANDIDATE! -1 T=
   s" storing a length rejects a raw cell" T-LABEL
   s" BSWAP-RAW-LEN ( n ^a -- ) BUF:LEN!" BUFT-CHECK-REJECTS
   T-REPORT ;

BUFT-RUN

false [if] \ off until dot habu-add-the-checks-a49d054d
: BUFT-RANGE ( -- )
   8 BUFT-FRESH
   s" abc" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   [: BUFT-BUF BUF:SPAN 3 1 SPAN:SUB SPAN:LEN drop ;] E-SPAN-RANGE TTHROWSQ
   BUFT-BUF BUF:DISPOSE ;

T-RESET BUFT-RANGE T-REPORT
[then]

false [if] \ off until dot habu-add-the-checks-a49d054d
: BUFT-REPLACED-NEG ( n n n -- )
   {: tu:n ou:n nu:n :}
   s" a-b" STR:DATA tu >str  s" -" STR:DATA ou >str  s" +" STR:DATA nu >str
   BUFT-BUF BUF:APPEND-REPLACED drop ;

: BUFT-REPLACED-NEGATIVE ( -- )
   4 BUFT-FRESH
   s" a-b" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   [: -1 1 1 BUFT-REPLACED-NEG ;] E-STR-BOUNDS TTHROWSQ
   [: 3 -1 1 BUFT-REPLACED-NEG ;] E-STR-BOUNDS TTHROWSQ
   [: 3 1 -1 BUFT-REPLACED-NEG ;] E-STR-BOUNDS TTHROWSQ
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" a-b" T$=
   BUFT-BUF BUF:DISPOSE ;

T-RESET BUFT-REPLACED-NEGATIVE T-REPORT
[then]

false [if] \ off until dot habu-add-the-checks-a49d054d
: BUFT-USE-SPAN ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF BUF:SPAN$ 2drop ;
: BUFT-USE-CONTENT ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF BUF:SPAN SPAN:LEN drop ;
: BUFT-USE-APPEND ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   9 BUFT-REL-BUF BUF:APPEND-BYTE ;
: BUFT-USE-RESERVE ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF 64 BUF:N>BLEN BUF:RESERVE ;
: BUFT-USE-ENSURE-ZERO ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF 0 BUF:N>BLEN BUF:ENSURE ;
: BUFT-USE-GROW ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF 0 BUF:N>BLEN BUF:GROW SPAN:LEN drop ;
: BUFT-USE-LEN ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF BUF:LEN@ drop ;
: BUFT-USE-LEN-STORE ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   0 BUF:N>BLEN BUFT-REL-BUF BUF:LEN! ;
: BUFT-USE-CLEAR ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   BUFT-REL-BUF BUF:CLEAR ;
: BUFT-USE-REPLACED ( -- )
   BUFT-CAP0 BUFT-REL-INIT  BUFT-REL-BUF BUF:DISPOSE
   s" a-b" s" -" s" +" BUFT-REL-BUF BUF:APPEND-REPLACED drop ;
: BUFT-INIT-LIVE-REJECTS ( -- )
   BUFT-REL-BUF BUF:DISPOSE
   BUFT-CAP0 BUFT-REL-INIT
   BUFT-REL-BUF BUFT-CAP0 BUF:N>BLEN BUF:INIT ;    \ re-init without dispose throws (else old block leaks)

: BUFT-LEN-ABOVE-CAP ( -- )
   8 BUFT-FRESH
   s" data" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   9 BUF:N>BLEN BUFT-BUF BUF:LEN! ;

\ An operand inside the buffer's block would dangle once an append grew it.
: BUFT-REPLACED-SELF ( -- )
   4 BUFT-FRESH
   s" a-b" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" -" s" +" BUFT-BUF BUF:APPEND-REPLACED drop ;

\ So would one that starts below the block and runs into it.
: BUFT-REPLACED-STRADDLE ( -- )
   4 BUFT-FRESH
   s" a-b" BUFT-BLEN BUFT-BUF BUF:APPEND-SPAN
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW drop 1 - 2 >str s" -" s" +"
   BUFT-BUF BUF:APPEND-REPLACED drop ;

: BUFT-CHECKS-RUN ( -- )
   T-RESET
   [: -1 BUF:N>BLEN drop ;] E-BUF-BOUNDS TTHROWSQ
   [: BUFT-USE-SPAN ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-CONTENT ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-APPEND ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-RESERVE ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-ENSURE-ZERO ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-GROW ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-LEN ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-LEN-STORE ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-CLEAR ;] E-BUF-STATE TTHROWSQ
   [: BUFT-USE-REPLACED ;] E-BUF-STATE TTHROWSQ
   [: BUFT-INIT-LIVE-REJECTS ;] E-BUF-STATE TTHROWSQ
   BUFT-REL-BUF BUF:DISPOSE                                          \ the rejected re-init left the buffer owned
   [: BUFT-REPLACED-SELF ;] E-BUF-BOUNDS TTHROWSQ
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" a-b" T$=                        \ rejected before a byte moved
   [: BUFT-REPLACED-STRADDLE ;] E-BUF-BOUNDS TTHROWSQ
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" a-b" T$=
   [: BUFT-LEN-ABOVE-CAP ;] E-BUF-BOUNDS TTHROWSQ
   BUFT-BUF BUF:SPAN$ BUFT-BL>RAW >str s" data" T$=                       \ rejected before the length moved
   T-REPORT ;

BUFT-CHECKS-RUN
[then]
