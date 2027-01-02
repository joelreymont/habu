\ link-routines.f - the kernel routines a Wasm module carries, each laid when the
\ program reaches its word and shaped as tier 0's code is (src/habu/t0-wasm.f).
require src/lib/string.f
require src/lib/span.f
require src/core/exit-status.f
require src/arch/wasm/leb.f
require src/arch/wasm/profile.f
require src/arch/wasm/code.f
require src/habu/layout.f

package LINKER
private

package WASM
private
using WCODE
EXPORT REASON-ABI:HOLDS-CELL

8 constant CELL-BYTES
3 constant CELL-SHIFT                \ log2 of CELL-BYTES
10 constant LEB-MOST

\ The locals: ctx, the parameter; SP, the data stack offset the routine works
\ at; a store's address.
0 constant L-CTX
1 constant L-SP
2 constant L-ADDR

\ ---- division, views and atomics
\ Local 2 of a division is its divisor; local 3 of atomic-cas and atomic-add is
\ the cell as read.
2 constant L-DIVISOR
3 constant L-ACTUAL

\ ---- map-anon, munmap and mremap
0 constant MEMORY-0

\ log2 of WPROF:PAGE-BYTES.
16 constant PAGE-SHIFT
\ log2 of memory32's 2^32 bytes: a memory offset has no bit at or above it.
32 constant OFFSET-BITS

\ A free run's node is its first page: the next run's address, 0 for none, and
\ its page count, each an i32. ctx's free head names the first, by address.
0 constant NODE-NEXT
8 constant NODE-PAGES

\ The allocator's locals after sp, seven i32 then four i64; the link is the
\ address of the cell naming cur, a free run's node.
2 constant L-PAGES
3 constant L-LINK
4 constant L-CUR
5 constant L-NEXT
6 constant L-TOTAL
7 constant L-REST
8 constant L-REM
9 constant L-BYTES
10 constant L-IOR
11 constant L-PTR
12 constant L-END
\ mremap's locals past the allocator's: the run's address and the bytes it must
\ hold, each an i64, then its pages before, an i32.
13 constant L-BASE
14 constant L-WANT
15 constant L-HAD

\ ---- env-match
\ Past sp, each an i64: the entry, the query, its length and the index.
2 constant L-ENTRY
3 constant L-QUERY
4 constant L-QLEN
5 constant L-IDX

\ ---- byte copy
\ Past sp, each an i64: the source, the destination, the count and the index.
2 constant L-SRC
3 constant L-DST
4 constant L-COUNT-BYTES
5 constant L-AT

\ ---- emit, write and die
\ Past the allocator's locals: the i64 bytes a stream must take, then its length
\ and its address before it grows, each an i32.
13 constant L-NEED
14 constant L-LEN
15 constant L-OLD

\ ---- throw, die and execute
4 constant HIGH-HALF                 \ a cell's upper 32 bits, little-endian
2 constant L-CODE                    \ throw's code
\ The thread's throw count, THROWS-CELL of the DATA region.
WPROF:DATA-VA THROWS-CELL + constant THROWS-AT
\ The kept record's stamp, STAMP-CELL of the DATA region.
WPROF:DATA-VA STAMP-CELL + constant STAMP-AT
\ The stated text's stamp, TEXT-STAMP-CELL of the DATA region.
WPROF:DATA-VA TEXT-STAMP-CELL + constant TEXT-STAMP-AT
\ The stated text's origin, code and span, and the hold depth.
WPROF:DATA-VA TEXT-ORIGIN-CELL + constant TEXT-ORIGIN-AT
WPROF:DATA-VA REASON-ABI:CODE-OFF + constant TEXT-CODE-AT
WPROF:DATA-VA REASON-ABI:TEXT-A-OFF + constant TEXT-A-AT
WPROF:DATA-VA REASON-ABI:TEXT-U-OFF + constant TEXT-U-AT
WPROF:DATA-VA HOLDS-CELL + constant HOLDS-AT

\ ---- catch and finally
2 constant L-STATUS                  \ the first callee's status
3 constant L-RTOP                    \ the return and loop tops as the routine began
4 constant L-LTOP
5 constant L-CLEANUP                 \ finally's cleanup xt
6 constant L-BODY-CODE               \ finally's body's throw code
7 constant L-COUNT                   \ the throw count when that code landed
8 constant L-HELD-CODE               \ the code of the throw it holds, 0 for none
9 constant L-HELD-A                  \ that throw's stated text, its origin 0 for none
10 constant L-HELD-U
11 constant L-HELD-ORIGIN

\ ---- the body being written ----------------------------------------------------
DYNAMIC-BUFFER BUF u8
variable BUF-U

: B, ( n -- )
   {: v:n :}
   BUF-U @ 1+ BUF-RESERVE
   v >U8 BUF-U @ BUF c!
   1 BUF-U +! ;

: ROOM ( -- SPAN:span<u8> )
   BUF-U @ LEB-MOST + BUF-RESERVE
   BUF-U @ BUF LEB-MOST SPAN:MAKE ;

: U32, ( n -- )  ROOM WLEB:U32! BUF-U +! ;
: S32, ( n -- )  ROOM WLEB:S32! BUF-U +! ;
: S64, ( n -- )  ROOM WLEB:S64! BUF-U +! ;
: GET, ( n -- )  OP-LOCAL-GET B, U32, ;
: SET, ( n -- )  OP-LOCAL-SET B, U32, ;
: I32, ( n -- )  OP-I32-CONST B, S32, ;
: I64, ( n -- )  OP-I64-CONST B, S64, ;
: IF, ( -- )  OP-IF B, EMPTY-TYPE B, ;

\ A load or a store: the opcode, its alignment's exponent, its memory offset.
: MEM, ( n n n -- )
   {: op:n al:n off:n :}
   op B,  al U32,  off U32, ;

: CTX@, ( n -- )
   {: off:n :}
   L-CTX GET,  OP-I32-LOAD ALIGN-32 off MEM, ;

\ The context's top becomes SP: the caller reloads its stack pointer from it.
: SP!, ( -- )
   L-CTX GET,  L-SP GET,  OP-I32-STORE ALIGN-32 WPROF:CTX-STACK-TOP MEM, ;

\ The memarg offset of the data stack cell k cells deeper than SP.
: SCELL ( n -- n )  CELL-BYTES *  WPROF:STACK-BASE + ;

\ SP becomes the context's top moved k cells toward the region's end; a k below
\ 0 makes room for -k cells of results.
: SP-AT, ( n -- )
   {: k:n :}
   WPROF:CTX-STACK-TOP CTX@,
   k 0<> if  k CELL-BYTES * I32,  OP-I32-ADD B,  then
   L-SP SET, ;

\ The top becomes SP moved k cells toward the region's end, past the cells the
\ routine took and did not answer.
: POP-CELLS, ( n -- )
   {: k:n :}
   k 0<> if  L-SP GET,  k CELL-BYTES * I32,  OP-I32-ADD B,  L-SP SET,  then
   SP!, ;

\ A store ( x a -- ) by opcode op of alignment al.
: STORE-BODY ( n n -- )
   {: op:n al:n :}
   2 U32,  1 U32,  I32 B,  1 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-ADDR SET,
   L-ADDR GET,  OP-I32-WRAP-I64 B,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,
   op al 0 MEM,
   2 POP-CELLS,
   0 I32,  OP-END B, ;


\ ---- division, views and atomics
\ A module runs one task, so each atomic is the plain access and `fence` does
\ nothing.


\ `/` or `mod` by op; a zero divisor traps in div_s or rem_s. With neg1 a divisor
\ of -1 answers 0 - a: div_s traps on MIN-N / -1.
: DIVIDE-BODY ( n bool -- )
   {: op:n neg1:bool :}
   2 U32,  1 U32,  I32 B,  1 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-DIVISOR SET,
   neg1 if
      L-DIVISOR GET,  -1 I64,  OP-I64-EQ B,  IF,
         L-SP GET,  0 I64,  L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  OP-I64-SUB B,
         OP-I64-STORE ALIGN-64 1 SCELL MEM,
         1 POP-CELLS,  0 I32,  OP-RETURN B,
      OP-END B,
   then
   L-SP GET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-DIVISOR GET,  op B,
   OP-I64-STORE ALIGN-64 1 SCELL MEM,
   1 POP-CELLS,
   0 I32,  OP-END B, ;

\ `cell-view`, `byte-view` and `PTR>N` ( a -- a ) leave the address as it is;
\ `>str`, `str>`, `>span` and `span>` leave both cells as they are.
: VIEW-BODY ( -- )  0 U32,  0 I32,  WCODE:OP-END B, ;

\ STR's `data` ( str -- ^u8 ) drops the length above the base; `len`
\ ( str -- n ) stores the length over the base.
: DATA-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   1 SP-AT,  SP!,
   0 I32,  OP-END B, ;

: LEN-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   0 SP-AT,
   L-SP GET,  L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,
   OP-I64-STORE ALIGN-64 1 SCELL MEM,
   1 POP-CELLS,
   0 I32,  OP-END B, ;

\ A load ( a -- x ) by opcode op of alignment al.
: LOAD-BODY ( n n -- )
   {: op:n al:n :}
   1 U32,  1 U32,  I32 B,
   0 SP-AT,
   L-SP GET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  OP-I32-WRAP-I64 B,
   op al 0 MEM,
   OP-I64-STORE ALIGN-64 0 SCELL MEM,
   0 I32,  OP-END B, ;

\ atomic-cas ( expected new a -- actual ).
: CAS-BODY ( -- )
   2 U32,  1 U32,  I32 B,  2 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-ADDR SET,
   L-ADDR GET,  OP-I32-WRAP-I64 B,  OP-I64-LOAD ALIGN-64 0 MEM,  L-ACTUAL SET,
   L-ACTUAL GET,  L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  OP-I64-EQ B,  IF,
      L-ADDR GET,  OP-I32-WRAP-I64 B,
      L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,
      OP-I64-STORE ALIGN-64 0 MEM,
   OP-END B,
   L-SP GET,  L-ACTUAL GET,  OP-I64-STORE ALIGN-64 2 SCELL MEM,
   2 POP-CELLS,
   0 I32,  OP-END B, ;

\ atomic-add ( delta a -- old ) stores old + delta at a.
: FETCH-ADD-BODY ( -- )
   2 U32,  1 U32,  I32 B,  2 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-ADDR SET,
   L-ADDR GET,  OP-I32-WRAP-I64 B,  OP-I64-LOAD ALIGN-64 0 MEM,  L-ACTUAL SET,
   L-ADDR GET,  OP-I32-WRAP-I64 B,
   L-ACTUAL GET,  L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  OP-I64-ADD B,
   OP-I64-STORE ALIGN-64 0 MEM,
   L-SP GET,  L-ACTUAL GET,  OP-I64-STORE ALIGN-64 1 SCELL MEM,
   1 POP-CELLS,
   0 I32,  OP-END B, ;


\ ---- floats
\ A real is one stack cell holding the double's bits, which f64.load and
\ f64.store move unchanged.
: DONE, ( -- )  0 I32,  OP-END B, ;

\ The top cell, loaded by ld, turned by what the caller writes next, stored back
\ by st: the top does not move.
: IN-PLACE, ( n -- )
   {: ld:n :}
   1 U32,  1 U32,  I32 B,  0 SP-AT,
   L-SP GET,  L-SP GET,  ld ALIGN-64 0 SCELL MEM, ;

: ;IN-PLACE, ( n -- )  ALIGN-64 0 SCELL MEM,  DONE, ;

\ The top cell's bits counted in place by op, i64.clz or i64.ctz.
: BITS-BODY ( n -- )  OP-I64-LOAD IN-PLACE,  B,  OP-I64-STORE ;IN-PLACE, ;

: FSIGN-BODY ( n -- )  OP-F64-LOAD IN-PLACE,  B,  OP-F64-STORE ;IN-PLACE, ;
: S>F-BODY ( -- )  OP-I64-LOAD IN-PLACE,  OP-F64-CONVERT-I64-S B,  OP-F64-STORE ;IN-PLACE, ;

\ F32's widen and narrow: the cell's low 32 bits are the f32's; a NaN's sign and
\ payload are the engine's.
: WIDEN-BODY ( -- )
   OP-I64-LOAD IN-PLACE,
   OP-I32-WRAP-I64 B,  OP-F32-REINTERPRET-I32 B,  OP-F64-PROMOTE-F32 B,
   OP-F64-STORE ;IN-PLACE, ;

: NARROW-BODY ( -- )
   OP-F64-LOAD IN-PLACE,
   OP-F32-DEMOTE-F64 B,  OP-I32-REINTERPRET-F32 B,  OP-I64-EXTEND-I32-U B,
   OP-I64-STORE ;IN-PLACE, ;

\ The truncation saturates and answers 0 for a NaN, as the engine BF>S's FCVTZS.
: F>S-BODY ( -- )
   OP-F64-LOAD IN-PLACE,
   OP-MISC B,  MISC-I64-TRUNC-SAT-F64-S U32,
   OP-I64-STORE ;IN-PLACE, ;


\ ---- map-anon, munmap and mremap
: BLOCK, ( -- )  OP-BLOCK B,  EMPTY-TYPE B, ;
: LOOP, ( -- )  OP-LOOP B,  EMPTY-TYPE B, ;
\ A branch to the label n blocks, loops or ifs out from here, 0 the innermost.
: BR, ( n -- )  OP-BR B,  U32, ;
: BR-IF, ( n -- )  OP-BR-IF B,  U32, ;

: ALLOC-LOCALS, ( -- )  2 U32,  8 U32,  I32 B,  4 U32,  I64 B, ;

\ The i32 at offset off past the address in i32 local l.
: LD32, ( n n -- )
   {: l:n off:n :}
   l GET,  OP-I32-LOAD ALIGN-32 off MEM, ;

\ An i32 store at offset off past the address under the value.
: ST32, ( n -- )
   {: off:n :}
   OP-I32-STORE ALIGN-32 off MEM, ;

\ The i64 bytes on the Wasm stack, 1 through 2^32, as the i32 pages they take.
: PAGES-OF, ( -- )
   WPROF:PAGE-BYTES 1- I64,  OP-I64-ADD B,
   PAGE-SHIFT I64,  OP-I64-SHR-U B,  OP-I32-WRAP-I64 B, ;

\ The i32 pages on the Wasm stack as their i64 bytes.
: BYTES-OF, ( -- )  OP-I64-EXTEND-I32-U B,  PAGE-SHIFT I64,  OP-I64-SHL B, ;

\ The i64 address past the free run whose node is in i32 local l.
: RUN-END, ( n -- )
   {: l:n :}
   l GET,  OP-I64-EXTEND-I32-U B,  l NODE-PAGES LD32,  BYTES-OF,  OP-I64-ADD B, ;

\ The link becomes the address of ctx's free head, cur the run it names.
: LIST-HEAD, ( -- )
   L-CTX GET,  WPROF:CTX-FREE-HEAD I32,  OP-I32-ADD B,  L-LINK SET,
   L-LINK NODE-NEXT LD32,  L-CUR SET, ;

\ The link becomes cur's next cell, cur the run it names.
: LIST-STEP, ( -- )
   L-CUR GET,  L-LINK SET,  L-CUR NODE-NEXT LD32,  L-CUR SET, ;

\ The first L-PAGES pages of cur's run leave the free list, cleared; the rest of
\ the run stays free in place.
: TAKE, ( -- )
   L-CUR NODE-PAGES LD32,  L-PAGES GET,  OP-I32-SUB B,  L-REST SET,
   L-REST GET,  OP-I32-EQZ B,  IF,
      L-LINK GET,  L-CUR NODE-NEXT LD32,  NODE-NEXT ST32,
   OP-ELSE B,
      L-CUR GET,  L-PAGES GET,  PAGE-SHIFT I32,  OP-I32-SHL B,  OP-I32-ADD B,  L-REM SET,
      L-REM GET,  L-CUR NODE-NEXT LD32,  NODE-NEXT ST32,
      L-REM GET,  L-REST GET,  NODE-PAGES ST32,
      L-LINK GET,  L-REM GET,  NODE-NEXT ST32,
   OP-END B,
   L-CUR GET,  0 I32,  L-PAGES GET,  PAGE-SHIFT I32,  OP-I32-SHL B,
   OP-MISC B,  MISC-MEMORY-FILL U32,  MEMORY-0 B, ;

\ map-anon's scan found cur with the pages: TAKE,'s pages are answered. The
\ branch leaves the if, loop and two blocks.
: FIT, ( -- )
   TAKE,
   L-CUR GET,  OP-I64-EXTEND-I32-U B,  L-PTR SET,  0 I64,  L-IOR SET,
   3 BR, ;

\ An i32, nonzero for L-BYTES outside 1 through 2^32.
: BAD-BYTES, ( -- )
   L-BYTES GET,  0 I64,  OP-I64-LE-S B,
   L-BYTES GET,  WPROF:PAGES-MAX WPROF:PAGE-BYTES * I64,  OP-I64-GT-S B,
   OP-I32-OR B, ;

\ A run of L-PAGES pages holding L-BYTES in L-PTR, L-IOR 0, by first fit, else
\ growth; a count outside 1 through 2^32 or a failed growth leaves L-IOR -1.
: MAP-RUN, ( -- )
   -1 I64,  L-IOR SET,
   BLOCK,
      BAD-BYTES,  0 BR-IF,
      L-BYTES GET,  PAGES-OF,  L-PAGES SET,
      LIST-HEAD,
      BLOCK,
         LOOP,
            L-CUR GET,  OP-I32-EQZ B,  1 BR-IF,
            L-CUR NODE-PAGES LD32,  L-PAGES GET,  OP-I32-GE-U B,  IF,  FIT,  OP-END B,
            LIST-STEP,  0 BR,
         OP-END B,
      OP-END B,
      L-PAGES GET,  OP-MEMORY-GROW B,  MEMORY-0 B,  L-CUR SET,
      L-CUR GET,  -1 I32,  OP-I32-EQ B,  0 BR-IF,
      L-CUR GET,  BYTES-OF,  L-PTR SET,  0 I64,  L-IOR SET,
   OP-END B, ;

\ map-anon ( bytes -- ptr ior ): MAP-RUN,'s run, 0 -1 when rejected.
: MAP-BODY ( -- )
   ALLOC-LOCALS,  -1 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-BYTES SET,
   MAP-RUN,
   L-SP GET,  L-PTR GET,  OP-I64-STORE ALIGN-64 1 SCELL MEM,
   L-SP GET,  L-IOR GET,  OP-I64-STORE ALIGN-64 0 SCELL MEM,
   SP!,
   DONE, ;

\ Where munmap's scan stopped: a cur starting before the freed run's end overlaps
\ it, as in a double free, and traps before any store; one at that end merges in.
: AFTER-RUN, ( -- )
   L-CUR GET,  L-NEXT SET,  L-PAGES GET,  L-TOTAL SET,
   L-CUR GET,  IF,
      L-CUR GET,  OP-I64-EXTEND-I32-U B,  L-END GET,  OP-I64-LT-S B,  IF,
         OP-UNREACHABLE B,
      OP-END B,
      L-END GET,  L-CUR GET,  OP-I64-EXTEND-I32-U B,  OP-I64-EQ B,  IF,
         L-CUR NODE-NEXT LD32,  L-NEXT SET,
         L-PAGES GET,  L-CUR NODE-PAGES LD32,  OP-I32-ADD B,  L-TOTAL SET,
      OP-END B,
   OP-END B, ;

\ The freed run joins the list at the link; the run before, when the link is its
\ node and it ends at the freed run, takes it in.
: INSERT-RUN, ( -- )
   L-PTR GET,  OP-I32-WRAP-I64 B,  L-NEXT GET,  NODE-NEXT ST32,
   L-PTR GET,  OP-I32-WRAP-I64 B,  L-TOTAL GET,  NODE-PAGES ST32,
   L-LINK GET,  L-PTR GET,  OP-I32-WRAP-I64 B,  NODE-NEXT ST32,
   L-LINK GET,  L-CTX GET,  WPROF:CTX-FREE-HEAD I32,  OP-I32-ADD B,  OP-I32-NE B,  IF,
      L-LINK RUN-END,  L-PTR GET,  OP-I64-EQ B,  IF,
         L-LINK GET,  L-NEXT GET,  NODE-NEXT ST32,
         L-LINK GET,  L-LINK NODE-PAGES LD32,  L-TOTAL GET,  OP-I32-ADD B,  NODE-PAGES ST32,
      OP-END B,
   OP-END B, ;

\ An i32, nonzero for L-BYTES outside 1 through 2^32, L-PTR 0, or an L-PTR that
\ is not a page-aligned offset below 2^32.
: BAD-RUN, ( -- )
   L-BYTES GET,  1 I64,  OP-I64-SUB B,  L-PTR GET,  OP-I64-OR B,
   OFFSET-BITS I64,  OP-I64-SHR-U B,
   L-PTR GET,  WPROF:PAGE-BYTES 1- I64,  OP-I64-AND B,  OP-I64-OR B,
   0 I64,  OP-I64-NE B,  L-PTR GET,  OP-I64-EQZ B,  OP-I32-OR B, ;

\ The run of L-BYTES bytes at L-PTR joins the free list, L-IOR 0; -1 when
\ BAD-RUN, rejects it.
: UNMAP-RUN, ( -- )
   -1 I64,  L-IOR SET,
   BLOCK,
      BAD-RUN,  0 BR-IF,
      L-BYTES GET,  PAGES-OF,  L-PAGES SET,
      L-PTR GET,  L-PAGES GET,  BYTES-OF,  OP-I64-ADD B,  L-END SET,
      LIST-HEAD,
      BLOCK,
         LOOP,
            L-CUR GET,  OP-I32-EQZ B,  1 BR-IF,
            L-CUR RUN-END,  L-PTR GET,  OP-I64-GT-S B,  1 BR-IF,
            LIST-STEP,  0 BR,
         OP-END B,
      OP-END B,
      AFTER-RUN,  INSERT-RUN,
      0 I64,  L-IOR SET,
   OP-END B, ;

\ munmap ( addr bytes -- ior ): UNMAP-RUN,'s ior.
: UNMAP-BODY ( -- )
   ALLOC-LOCALS,  0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-PTR SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-BYTES SET,
   UNMAP-RUN,
   L-SP GET,  L-IOR GET,  OP-I64-STORE ALIGN-64 1 SCELL MEM,
   1 POP-CELLS,  DONE, ;

\ block-note ( ^a n -- ): a Wasm module runs no memory hook, so the note is dropped.
: NOTE-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   2 SP-AT,  SP!,  DONE, ;

: REMAP-LOCALS, ( -- )  3 U32,  8 U32,  I32 B,  6 U32,  I64 B,  1 U32,  I32 B, ;

\ The run of L-HAD pages at L-BASE keeps its first L-PAGES and frees the rest;
\ L-IOR 0.
: SHRINK-RUN, ( -- )
   L-PAGES GET,  L-HAD GET,  OP-I32-NE B,  IF,
      L-BASE GET,  L-PAGES GET,  BYTES-OF,  OP-I64-ADD B,  L-PTR SET,
      L-HAD GET,  L-PAGES GET,  OP-I32-SUB B,  BYTES-OF,  L-BYTES SET,
      UNMAP-RUN,
   OP-END B,
   0 I64,  L-IOR SET, ;

\ The free run at L-END gives its first L-PAGES pages, or all of it with the rest
\ grown when it ends memory; either branch leaves GROW-RUN,'s block.
: FOLLOWING, ( -- )
   LIST-HEAD,
   BLOCK,
      LOOP,
         L-CUR GET,  OP-I32-EQZ B,  1 BR-IF,
         L-CUR GET,  OP-I64-EXTEND-I32-U B,  L-END GET,  OP-I64-GE-S B,  1 BR-IF,
         LIST-STEP,  0 BR,
      OP-END B,
   OP-END B,
   L-CUR GET,  IF,
      L-CUR GET,  OP-I64-EXTEND-I32-U B,  L-END GET,  OP-I64-EQ B,  IF,
         L-CUR NODE-PAGES LD32,  L-PAGES GET,  OP-I32-GE-U B,  IF,
            TAKE,  0 I64,  L-IOR SET,  3 BR,
         OP-END B,
         L-CUR RUN-END,  OP-MEMORY-SIZE B,  MEMORY-0 B,  BYTES-OF,  OP-I64-EQ B,  IF,
            L-PAGES GET,  L-CUR NODE-PAGES LD32,  OP-I32-SUB B,
            OP-MEMORY-GROW B,  MEMORY-0 B,  -1 I32,  OP-I32-NE B,  IF,
               L-CUR NODE-PAGES LD32,  L-PAGES SET,
               TAKE,  0 I64,  L-IOR SET,  4 BR,
            OP-END B,
         OP-END B,
      OP-END B,
   OP-END B, ;

\ A run ending at memory's end grows memory by the missing pages. The branch,
\ taken when memory grows, leaves both ifs and GROW-RUN,'s block.
: AT-END, ( -- )
   L-END GET,  OP-MEMORY-SIZE B,  MEMORY-0 B,  BYTES-OF,  OP-I64-EQ B,  IF,
      L-PAGES GET,  OP-MEMORY-GROW B,  MEMORY-0 B,  -1 I32,  OP-I32-NE B,  IF,
         0 I64,  L-IOR SET,  2 BR,
      OP-END B,
   OP-END B, ;

\ Wasm cannot map pages elsewhere, so the run's L-HAD pages are copied to MAP-RUN,'s run
\ of L-WANT bytes and its old pages freed; a failed map leaves the block with L-IOR -1.
: MOVE-RUN, ( -- )
   L-WANT GET,  L-BYTES SET,  MAP-RUN,
   L-IOR GET,  OP-I32-WRAP-I64 B,  0 BR-IF,
   L-PTR GET,  OP-I32-WRAP-I64 B,  L-BASE GET,  OP-I32-WRAP-I64 B,
   L-HAD GET,  PAGE-SHIFT I32,  OP-I32-SHL B,
   OP-MISC B,  MISC-MEMORY-COPY U32,  MEMORY-0 B,  MEMORY-0 B,
   L-BASE GET,  L-PTR GET,  L-BASE SET,  L-PTR SET,
   L-HAD GET,  BYTES-OF,  L-BYTES SET,
   UNMAP-RUN, ;

\ The run of L-HAD pages at L-BASE grows to L-PAGES: in place from a free run
\ after it or from memory's end, else by a move.
: GROW-RUN, ( -- )
   L-PAGES GET,  L-HAD GET,  OP-I32-SUB B,  L-PAGES SET,
   L-BASE GET,  L-HAD GET,  BYTES-OF,  OP-I64-ADD B,  L-END SET,
   BLOCK,
      FOLLOWING,  AT-END,  MOVE-RUN,
   OP-END B, ;

\ mremap ( addr old-bytes new-bytes -- addr ior ): the run resized; addr -1 and no
\ change for a run munmap rejects, bytes outside 1 through 2^32 or no memory.
: REMAP-BODY ( -- )
   REMAP-LOCALS,  0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  L-BASE SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-BYTES SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-WANT SET,
   -1 I64,  L-IOR SET,
   BLOCK,
      L-BYTES GET,  PAGES-OF,  L-HAD SET,
      L-BASE GET,  L-PTR SET,  BAD-RUN,
      L-WANT GET,  L-BYTES SET,  BAD-BYTES,  OP-I32-OR B,  0 BR-IF,
      L-WANT GET,  PAGES-OF,  L-PAGES SET,
      L-PAGES GET,  L-HAD GET,  OP-I32-GT-U B,  IF,
         GROW-RUN,
      OP-ELSE B,
         SHRINK-RUN,
      OP-END B,
   OP-END B,
   L-SP GET,  L-BASE GET,  OP-I64-STORE ALIGN-64 2 SCELL MEM,
   L-SP GET,  L-IOR GET,  OP-I64-STORE ALIGN-64 1 SCELL MEM,
   1 POP-CELLS,  DONE, ;


\ ---- env-match
\ The byte at the address in i64 local a plus i64 local i, as an i64.
: BYTE@, ( n n -- )
   {: a:n i:n :}
   a GET,  i GET,  OP-I64-ADD B,  OP-I32-WRAP-I64 B,  OP-I64-LOAD8-U ALIGN-8 0 MEM, ;

\ env-match ( entry query -- n ): the value's offset when the entry starts with
\ the query's bytes and `=` follows them, else -1; an empty query matches none.
: ENV-MATCH-BODY ( -- )
   2 U32,  1 U32,  I32 B,  4 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  L-ENTRY SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-QUERY SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-QLEN SET,
   L-SP GET,  -1 I64,  OP-I64-STORE ALIGN-64 2 SCELL MEM,
   BLOCK,
      L-QLEN GET,  0 I64,  OP-I64-LE-S B,  0 BR-IF,
      BLOCK,
         LOOP,
            L-IDX GET,  L-QLEN GET,  OP-I64-GE-S B,  1 BR-IF,
            L-ENTRY L-IDX BYTE@,  L-QUERY L-IDX BYTE@,  OP-I64-NE B,  2 BR-IF,
            L-IDX GET,  1 I64,  OP-I64-ADD B,  L-IDX SET,  0 BR,
         OP-END B,
      OP-END B,
      L-ENTRY L-QLEN BYTE@,  $3D I64,  OP-I64-NE B,  0 BR-IF,
      L-SP GET,  L-QLEN GET,  1 I64,  OP-I64-ADD B,  OP-I64-STORE ALIGN-64 2 SCELL MEM,
   OP-END B,
   2 POP-CELLS,  DONE, ;


\ ---- byte copy
\ copy-forward ( ^u8 ^u8 n -- ). d = dst - src = 0 copies nothing; memory.copy copies
\ as through a temporary, unlike the forward copy when 0 < d < count: those loop.
: COPY-BODY ( -- )
   2 U32,  1 U32,  I32 B,  4 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  L-SRC SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-DST SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-COUNT-BYTES SET,
   BLOCK,
      L-COUNT-BYTES GET,  0 I64,  OP-I64-LE-S B,  0 BR-IF,
      L-DST GET,  L-SRC GET,  OP-I64-SUB B,  L-COUNT-BYTES GET,  OP-I64-LT-U B,  IF,
         L-DST GET,  L-SRC GET,  OP-I64-EQ B,  0 BR-IF,
         BLOCK,
            LOOP,
               L-AT GET,  L-COUNT-BYTES GET,  OP-I64-GE-S B,  1 BR-IF,
               L-DST GET,  L-AT GET,  OP-I64-ADD B,  OP-I32-WRAP-I64 B,
               L-SRC L-AT BYTE@,  OP-I64-STORE8 ALIGN-8 0 MEM,
               L-AT GET,  1 I64,  OP-I64-ADD B,  L-AT SET,  0 BR,
            OP-END B,
         OP-END B,
      OP-ELSE B,
         L-DST GET,  OP-I32-WRAP-I64 B,  L-SRC GET,  OP-I32-WRAP-I64 B,
         L-COUNT-BYTES GET,  OP-I32-WRAP-I64 B,
         OP-MISC B,  MISC-MEMORY-COPY U32,  MEMORY-0 B,  MEMORY-0 B,
      OP-END B,
   OP-END B,
   3 POP-CELLS,  DONE, ;


\ ---- byte fill
\ fill-bytes ( u8 SPAN:span<u8> -- ). memory.fill takes base, value and reach and
\ writes the value's low byte.
: FILL-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   0 SP-AT,
   BLOCK,
      L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  0 I64,  OP-I64-LE-S B,  0 BR-IF,
      L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  OP-I32-WRAP-I64 B,
      L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  OP-I32-WRAP-I64 B,
      L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  OP-I32-WRAP-I64 B,
      OP-MISC B,  MISC-MEMORY-FILL U32,  MEMORY-0 B,
   OP-END B,
   3 POP-CELLS,  DONE, ;


\ ---- emit, write and die
: STREAM-LOCALS, ( -- )  3 U32,  8 U32,  I32 B,  5 U32,  I64 B,  2 U32,  I32 B, ;

\ A stream, OUT or ERR: the ctx fields of its length, address and capacity, and
\ the fixed run it starts in.
: OUT-STREAM ( -- n n n n )
   WPROF:CTX-OUT-LEN WPROF:CTX-OUT-BASE WPROF:CTX-OUT-CAP WPROF:OUT-BASE ;
: ERR-STREAM ( -- n n n n )
   WPROF:CTX-ERR-LEN WPROF:CTX-ERR-BASE WPROF:CTX-ERR-CAP WPROF:ERR-BASE ;

\ The i64 address past the stream's length plus L-NEED.
: STREAM-END, ( -- )
   L-OLD GET,  OP-I64-EXTEND-I32-U B,  L-LEN GET,  OP-I64-EXTEND-I32-U B,
   OP-I64-ADD B,  L-NEED GET,  OP-I64-ADD B, ;

\ L-BYTES becomes the larger of twice the capacity in ctx field cap and the
\ length plus L-NEED, or -1, which map-anon rejects, for an L-NEED past 2^32.
: STREAM-WANT, ( n -- )
   {: cap:n :}
   cap CTX@,  OP-I64-EXTEND-I32-U B,  1 I64,  OP-I64-SHL B,
   L-END SET,
   -1 I64,
   L-LEN GET,  OP-I64-EXTEND-I32-U B,  L-NEED GET,  OP-I64-ADD B,
   L-NEED GET,  1 OFFSET-BITS lshift I64,  OP-I64-GT-U B,  OP-SELECT B,  L-BYTES SET,
   L-END GET,  L-BYTES GET,  L-END GET,  L-BYTES GET,  OP-I64-GT-U B,  OP-SELECT B,
   L-BYTES SET, ;

\ A failed growth records EXIT-STATUS:STREAM-GROW with STREAM-END, and traps.
: STREAM-REJECTED, ( -- )
   L-IOR GET,  OP-I32-WRAP-I64 B,  IF,
      L-CTX GET,  EXIT-STATUS:STREAM-GROW I32,
      OP-I32-STORE ALIGN-32 WPROF:CTX-FAULT-KIND MEM,
      L-CTX GET,  STREAM-END,  OP-I64-STORE ALIGN-64 WPROF:CTX-FAULT-ADDR MEM,
      OP-UNREACHABLE B,
   OP-END B, ;

\ The stream moves to a run of STREAM-WANT,'s pages holding its bytes, which the
\ ctx fields base and cap name; the old run is freed unless it is fixed.
: STREAM-GROW, ( n n n -- )
   {: base:n cap:n fixed:n :}
   base CTX@,  L-OLD SET,
   cap STREAM-WANT,  MAP-RUN,  STREAM-REJECTED,
   L-PTR GET,  OP-I32-WRAP-I64 B,  L-OLD GET,  L-LEN GET,
   OP-MISC B,  MISC-MEMORY-COPY U32,  MEMORY-0 B,  MEMORY-0 B,
   cap CTX@,  OP-I64-EXTEND-I32-U B,  L-BYTES SET,
   L-CTX GET,  L-PTR GET,  OP-I32-WRAP-I64 B,
   OP-I32-STORE ALIGN-32 base MEM,
   L-CTX GET,  L-PAGES GET,  PAGE-SHIFT I32,  OP-I32-SHL B,
   OP-I32-STORE ALIGN-32 cap MEM,
   L-OLD GET,  fixed I32,  OP-I32-NE B,  IF,
      L-OLD GET,  OP-I64-EXTEND-I32-U B,  L-PTR SET,  UNMAP-RUN,
   OP-END B, ;

\ L-LEN becomes the stream's length, and the stream grows when L-NEED more bytes
\ pass its capacity.
: STREAM-ROOM, ( n n n n -- )
   {: len:n base:n cap:n fixed:n :}
   len CTX@,  L-LEN SET,
   L-NEED GET,
   cap CTX@,  L-LEN GET,  OP-I32-SUB B,  OP-I64-EXTEND-I32-U B,
   OP-I64-GT-U B,  IF,  base cap fixed STREAM-GROW,  OP-END B, ;

\ Pushes the i32 address of the stream's next byte, a full stream grown first.
: BYTE-ROOM, ( n n n n -- )
   {: len:n base:n cap:n fixed:n :}
   1 I64,  L-NEED SET,  len base cap fixed STREAM-ROOM,
   base CTX@,  L-LEN GET,  OP-I32-ADD B, ;

\ Stores the i64 on top's low byte at the address below it and counts it in ctx
\ field len.
: BYTE-STORE, ( n -- )
   {: len:n :}
   OP-I64-STORE8 ALIGN-8 0 MEM,
   L-CTX GET,  L-LEN GET,  1 I32,  OP-I32-ADD B,
   OP-I32-STORE ALIGN-32 len MEM, ;

\ emit ( c -- ) appends c's low byte to OUT.
: EMIT-BODY ( -- )
   STREAM-LOCALS,
   0 SP-AT,
   OUT-STREAM BYTE-ROOM,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,
   WPROF:CTX-OUT-LEN BYTE-STORE,
   1 POP-CELLS,
   0 I32,  OP-END B, ;

\ Appends to the stream the L-NEED bytes at the address in the cell at memory
\ offset off past SP, grown first.
: APPEND, ( n n n n n -- )
   {: off:n len:n base:n cap:n fixed:n :}
   len base cap fixed STREAM-ROOM,
   base CTX@,  L-LEN GET,  OP-I32-ADD B,
   L-SP GET,  OP-I64-LOAD ALIGN-64 off MEM,  OP-I32-WRAP-I64 B,
   L-NEED GET,  OP-I32-WRAP-I64 B,
   OP-MISC B,  MISC-MEMORY-COPY U32,  MEMORY-0 B,  MEMORY-0 B,
   L-CTX GET,  L-LEN GET,  L-NEED GET,  OP-I32-WRAP-I64 B,  OP-I32-ADD B,
   OP-I32-STORE ALIGN-32 len MEM, ;

\ write ( fd a u -- u ) appends the u bytes at a to ERR for descriptor 2, else to
\ OUT.
: WRITE-BODY ( -- )
   STREAM-LOCALS,  0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-NEED SET,
   L-SP GET,  OP-I64-LOAD ALIGN-64 2 SCELL MEM,  2 I64,  OP-I64-EQ B,  IF,
      1 SCELL ERR-STREAM APPEND,
   OP-ELSE B,
      1 SCELL OUT-STREAM APPEND,
   OP-END B,
   L-SP GET,  L-NEED GET,  OP-I64-STORE ALIGN-64 2 SCELL MEM,
   2 POP-CELLS,  DONE, ;


\ ---- throw, die and execute

\ Adds 1 to the throw count, at each routine that begins a throw.
: COUNT-THROW, ( -- )
   0 I32,  0 I32,  OP-I64-LOAD ALIGN-64 THROWS-AT MEM,  1 I64,  OP-I64-ADD B,
   OP-I64-STORE ALIGN-64 THROWS-AT MEM, ;

\ throw ( n -- ) pops its code into ctx.throw-code and answers status 1; a
\ code of 0 becomes -9854, E-THROW-ZERO.
: THROW-BODY ( -- )
   2 U32,  1 U32,  I32 B,  1 U32,  I64 B,
   0 SP-AT,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  L-CODE SET,
   L-CODE GET,  OP-I64-EQZ B,  IF,  -9854 I64,  L-CODE SET,  OP-END B,
   1 POP-CELLS,
   COUNT-THROW,
   L-CTX GET,  L-CODE GET,  OP-I64-STORE ALIGN-64 WPROF:CTX-THROW-CODE MEM,
   1 I32,  OP-END B, ;


\ die ( a u code -- ) appends its message and a line feed to ERR, nothing for
\ an empty message, leaves its code in ctx.throw-code and traps, which no catch
\ consumes.
: DIE-BODY ( -- )
   STREAM-LOCALS,
   0 SP-AT,
   L-CTX GET,  L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,
   OP-I64-STORE ALIGN-64 WPROF:CTX-THROW-CODE MEM,
   L-SP GET,  OP-I64-LOAD ALIGN-64 1 SCELL MEM,  L-NEED SET,
   L-NEED GET,  0 I64,  OP-I64-NE B,  IF,
      2 SCELL ERR-STREAM APPEND,
      ERR-STREAM BYTE-ROOM,  10 I64,  WPROF:CTX-ERR-LEN BYTE-STORE,
   OP-END B,
   OP-UNREACHABLE B,  OP-END B, ;


\ Pops a cell, SP left at it, and calls a table slot for its status: a zero upper half leaves
\ the slot below it; $80000000 a record's address, kept in ctx.env, slot in cell 0; else traps.
: DISPATCH, ( -- )
   L-CTX GET,
   WPROF:CTX-STACK-TOP CTX@,  OP-LOCAL-TEE B,  L-SP U32,
   CELL-BYTES I32,  OP-I32-ADD B,
   OP-I32-STORE ALIGN-32 WPROF:CTX-STACK-TOP MEM,
   L-CTX GET,
   L-SP GET,  OP-I32-LOAD ALIGN-32 0 SCELL HIGH-HALF + MEM,
   OP-IF B,  I32 B,
      L-SP GET,  OP-I32-LOAD ALIGN-32 0 SCELL HIGH-HALF + MEM,
      -2147483648 I32,  OP-I32-NE B,          \ $80000000 as i32.const's signed operand
      IF,  OP-UNREACHABLE B,  OP-END B,
      L-CTX GET,  L-SP GET,  OP-I32-LOAD ALIGN-32 0 SCELL MEM,
      OP-I32-STORE ALIGN-32 WPROF:CTX-ENV MEM,
      L-SP GET,  OP-I32-LOAD ALIGN-32 0 SCELL MEM,  OP-I32-LOAD ALIGN-32 0 MEM,
   OP-ELSE B,
      L-SP GET,  OP-I32-LOAD ALIGN-32 0 SCELL MEM,
   OP-END B,
   OP-CALL-INDIRECT B,  INDIRECT-TYPE U32,  TABLE0 B, ;


\ execute ( xt -- ) answers the callee's status.
: EXECUTE-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   DISPATCH,
   OP-END B, ;


\ ---- catch and finally
\ A throw leaves the return and loop stacks as deep as inside the thrown body;
\ a caught one restores the tops saved before it, as the native handler frame does.
: TOPS-SAVE, ( -- )
   0 I32,  OP-I64-LOAD ALIGN-64 RTOP-AT MEM,  L-RTOP SET,
   0 I32,  OP-I64-LOAD ALIGN-64 LTOP-AT MEM,  L-LTOP SET, ;

: TOPS-RESTORE, ( -- )
   0 I32,  L-RTOP GET,  OP-I64-STORE ALIGN-64 RTOP-AT MEM,
   0 I32,  L-LTOP GET,  OP-I64-STORE ALIGN-64 LTOP-AT MEM, ;


\ catch ( xt -- code ): after a status 1 the code is ctx.throw-code, stored
\ where the xt lay; after a 0 it is zero, pushed over the callee's results.
: CATCH-BODY ( -- )
   2 U32,  2 U32,  I32 B,  2 U32,  I64 B,
   TOPS-SAVE,
   DISPATCH,  L-STATUS SET,
   L-STATUS GET,  IF,
      TOPS-RESTORE,
      L-SP GET,  L-CTX GET,  OP-I64-LOAD ALIGN-64 WPROF:CTX-THROW-CODE MEM,
      OP-I64-STORE ALIGN-64 0 SCELL MEM,
      SP!,  0 I32,  OP-RETURN B,
   OP-END B,
   -1 SP-AT,
   L-SP GET,  0 I64,  OP-I64-STORE ALIGN-64 0 SCELL MEM,
   SP!,
   0 I32,  OP-END B, ;


: CELL>LOCAL, ( n n -- ) {: at:n local:n :}
   0 I32,  OP-I64-LOAD ALIGN-64 at MEM,  local SET, ;

: LOCAL>CELL, ( n n -- ) {: local:n at:n :}
   0 I32,  local GET,  OP-I64-STORE ALIGN-64 at MEM, ;

\ Adds n to the hold depth.
: HOLDS+, ( n -- ) {: n:n :}
   0 I32,  0 I32,  OP-I64-LOAD ALIGN-64 HOLDS-AT MEM,  n I64,  OP-I64-ADD B,
   OP-I64-STORE ALIGN-64 HOLDS-AT MEM, ;

\ At the body's throw landing: counts one more hold, and when the throw states or
\ carries a text of its code (rejection.f NO-TEXT?'s rule), holds the text in
\ locals. No fault is delivered as a throw here, so unlike habu1.f BHOLD-TEXT it
\ holds no FAULT- cells.
: HOLD-TEXT, ( -- )
   L-BODY-CODE GET,  L-HELD-CODE SET,
   1 HOLDS+,
   0 I32,  OP-I64-LOAD ALIGN-64 TEXT-CODE-AT MEM,  L-BODY-CODE GET,  OP-I64-EQ B,
   IF,
      0 I32,  OP-I64-LOAD ALIGN-64 TEXT-STAMP-AT MEM,  L-COUNT GET,  OP-I64-EQ B,
      IF,
         TEXT-A-AT L-HELD-A CELL>LOCAL,
         TEXT-U-AT L-HELD-U CELL>LOCAL,
         TEXT-ORIGIN-AT L-HELD-ORIGIN CELL>LOCAL,
      OP-END B,
   OP-END B, ;

\ As the body's code goes on, counts one hold fewer and puts a held text back with
\ TEXT-STAMP the kept count.
: GIVE-TEXT, ( -- )
   L-HELD-CODE GET,  0 I64,  OP-I64-NE B,  IF,
      -1 HOLDS+,
      L-HELD-ORIGIN GET,  0 I64,  OP-I64-NE B,  IF,
         L-HELD-CODE TEXT-CODE-AT LOCAL>CELL,
         L-HELD-A TEXT-A-AT LOCAL>CELL,
         L-HELD-U TEXT-U-AT LOCAL>CELL,
         L-HELD-ORIGIN TEXT-ORIGIN-AT LOCAL>CELL,
         L-COUNT TEXT-STAMP-AT LOCAL>CELL,
      OP-END B,
   OP-END B, ;

\ finally ( body cleanup -- ): the body's throw code is stored again whether or
\ not the cleanup throws; the cleanup's code stands only when the body returned.
\ The body's code goes on as a new throw, which carries the kept record when
\ the body's throw did and no cleanup kept another, and the text the body's
\ throw stated, held in locals while the cleanup runs.
: FINALLY-BODY ( -- )
   2 U32,  2 U32,  I32 B,  9 U32,  I64 B,
   L-CTX GET,
   WPROF:CTX-STACK-TOP CTX@,  OP-LOCAL-TEE B,  L-SP U32,
   CELL-BYTES I32,  OP-I32-ADD B,
   OP-I32-STORE ALIGN-32 WPROF:CTX-STACK-TOP MEM,
   L-SP GET,  OP-I64-LOAD ALIGN-64 0 SCELL MEM,  OP-LOCAL-TEE B,  L-CLEANUP U32,
   OP-I64-EQZ B,  IF,  OP-UNREACHABLE B,  OP-END B,
   TOPS-SAVE,
   DISPATCH,  L-STATUS SET,
   L-CTX GET,  OP-I64-LOAD ALIGN-64 WPROF:CTX-THROW-CODE MEM,  L-BODY-CODE SET,
   0 I32,  OP-I64-LOAD ALIGN-64 THROWS-AT MEM,  L-COUNT SET,
   L-STATUS GET,  IF,  1 POP-CELLS,  TOPS-RESTORE,  HOLD-TEXT,  OP-END B,
   -1 SP-AT,
   L-SP GET,  L-CLEANUP GET,  OP-I64-STORE ALIGN-64 0 SCELL MEM,
   SP!,
   DISPATCH,
   L-STATUS GET,  IF,
      L-CTX GET,  L-BODY-CODE GET,  OP-I64-STORE ALIGN-64 WPROF:CTX-THROW-CODE MEM,
      GIVE-TEXT,
      COUNT-THROW,
      0 I32,  OP-I64-LOAD ALIGN-64 STAMP-AT MEM,  L-COUNT GET,  OP-I64-EQ B,
      IF,
         0 I32,  0 I32,  OP-I64-LOAD ALIGN-64 THROWS-AT MEM,
         OP-I64-STORE ALIGN-64 STAMP-AT MEM,
      OP-END B,
      0 I32,  OP-I64-LOAD ALIGN-64 TEXT-STAMP-AT MEM,  L-COUNT GET,  OP-I64-EQ B,
      IF,
         0 I32,  0 I32,  OP-I64-LOAD ALIGN-64 THROWS-AT MEM,
         OP-I64-STORE ALIGN-64 TEXT-STAMP-AT MEM,
      OP-END B,
   OP-END B,
   L-STATUS GET,  OP-I32-OR B,
   OP-END B, ;


\ ---- depth
\ depth ( -- n ) pushes the count of cells from ctx's stack top to its base.
: DEPTH-BODY ( -- )
   1 U32,  1 U32,  I32 B,
   -1 SP-AT,
   L-SP GET,
   WPROF:CTX-STACK-BASE CTX@,  WPROF:CTX-STACK-TOP CTX@,  OP-I32-SUB B,  OP-I64-EXTEND-I32-U B,
   CELL-SHIFT I64,  OP-I64-SHR-U B,
   OP-I64-STORE ALIGN-64 0 SCELL MEM,
   SP!,  DONE, ;

: BODY$ ( -- str )  0 BUF BUF-U @ >str ;

public

\ The named kernel word's routine body, as WLINK:FUNCTION+ takes one and valid
\ until the next call, and true; an empty span and false when it has none.
: ROUTINE-BODY ( str -- str bool )
   {: name:str :}
   0 BUF-U !
   name s" emit" STR:=CI if EMIT-BODY BODY$ true exit then
   name s" write" STR:=CI if WRITE-BODY BODY$ true exit then
   name s" !" STR:=CI if OP-I64-STORE ALIGN-64 STORE-BODY BODY$ true exit then
   name s" c!" STR:=CI if OP-I64-STORE8 ALIGN-8 STORE-BODY BODY$ true exit then
   \ LE's words take any alignment, so their hint is ALIGN-8.
   name s" u16@" STR:=CI if OP-I64-LOAD16-U ALIGN-8 LOAD-BODY BODY$ true exit then
   name s" u32@" STR:=CI if OP-I64-LOAD32-U ALIGN-8 LOAD-BODY BODY$ true exit then
   name s" u16!" STR:=CI if OP-I64-STORE16 ALIGN-8 STORE-BODY BODY$ true exit then
   name s" u32!" STR:=CI if OP-I64-STORE32 ALIGN-8 STORE-BODY BODY$ true exit then
   \ A module saves no image, so xt! is a plain store.
   name s" xt!" STR:=CI if OP-I64-STORE ALIGN-64 STORE-BODY BODY$ true exit then
   \ ---- division, views and atomics
   name s" /" STR:=CI if OP-I64-DIV-S true DIVIDE-BODY BODY$ true exit then
   name s" mod" STR:=CI if OP-I64-REM-S false DIVIDE-BODY BODY$ true exit then
   name s" cell-view" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" byte-view" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" PTR>N" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" >str" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" str>" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" >span" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" span>" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" data" STR:=CI if DATA-BODY BODY$ true exit then
   name s" len" STR:=CI if LEN-BODY BODY$ true exit then
   name s" fence" STR:=CI if VIEW-BODY BODY$ true exit then
   name s" atomic@" STR:=CI if OP-I64-LOAD ALIGN-64 LOAD-BODY BODY$ true exit then
   name s" atomic!" STR:=CI if OP-I64-STORE ALIGN-64 STORE-BODY BODY$ true exit then
   name s" atomic-u32@" STR:=CI if OP-I64-LOAD32-U ALIGN-32 LOAD-BODY BODY$ true exit then
   name s" atomic-u32!" STR:=CI if OP-I64-STORE32 ALIGN-32 STORE-BODY BODY$ true exit then
   name s" atomic-cas" STR:=CI if CAS-BODY BODY$ true exit then
   name s" atomic-add" STR:=CI if FETCH-ADD-BODY BODY$ true exit then
   \ ---- bit counts
   name s" leading-zeros" STR:=CI if OP-I64-CLZ BITS-BODY BODY$ true exit then
   name s" trailing-zeros" STR:=CI if OP-I64-CTZ BITS-BODY BODY$ true exit then
   \ ---- floats
   name s" fnegate" STR:=CI if OP-F64-NEG FSIGN-BODY BODY$ true exit then
   name s" fabs" STR:=CI if OP-F64-ABS FSIGN-BODY BODY$ true exit then
   name s" s>f" STR:=CI if S>F-BODY BODY$ true exit then
   name s" f>s" STR:=CI if F>S-BODY BODY$ true exit then
   name s" widen" STR:=CI if WIDEN-BODY BODY$ true exit then
   name s" narrow" STR:=CI if NARROW-BODY BODY$ true exit then
   \ ---- map-anon, munmap and mremap
   name s" map-anon" STR:=CI if MAP-BODY BODY$ true exit then
   name s" munmap" STR:=CI if UNMAP-BODY BODY$ true exit then
   name s" block-note" STR:=CI if NOTE-BODY BODY$ true exit then
   name s" mremap" STR:=CI if REMAP-BODY BODY$ true exit then
   \ ---- env-match
   name s" env-match" STR:=CI if ENV-MATCH-BODY BODY$ true exit then
   \ ---- byte copy
   name s" copy-forward" STR:=CI if COPY-BODY BODY$ true exit then
   \ ---- byte fill
   name s" fill-bytes" STR:=CI if FILL-BODY BODY$ true exit then
   \ ---- throw, die and execute
   name s" throw" STR:=CI if THROW-BODY BODY$ true exit then
   name s" die" STR:=CI if DIE-BODY BODY$ true exit then
   name s" execute" STR:=CI if EXECUTE-BODY BODY$ true exit then
   \ ---- catch and finally
   name s" catch" STR:=CI if CATCH-BODY BODY$ true exit then
   name s" finally" STR:=CI if FINALLY-BODY BODY$ true exit then
   \ ---- depth
   name s" depth" STR:=CI if DEPTH-BODY BODY$ true exit then
   s" " false ;

;using
;package
;package
