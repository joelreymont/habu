\ typed-storage-structural-test.f - closed structural storage cells.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/fs.f
\   src/habu/verify-source.f test/typed-storage-structural-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/fs.f
require src/habu/verify-source.f

package TYPED-STORAGE-STRUCTURAL-TEST

NEWTYPE tssk

\ a LINEAR con (CHECKER-DEFLINEAR registers class CT-LINEAR): noncopyable, so it
\ is not storable in either position however closed it is.
DEFLINEAR tsslin

\ Nominal, layout, typed-pointer and xt cells: test/typed-storage-test.f and
\ test/xt-cell-test.f. Raw-cell pointer readings:
\ test/compiler/raw-cell-pointer-rejections.f; the nominal mint:
\ test/typed-storage-test.f section 8.

\ A raw `variable` types its cell with an open var each site instantiates
\ afresh, so one raw cell certifies contradictory readings.
\ 1. A closed STRUCTURAL cell is pinned at its declaration: another type is
\    rejected, stored or read.
TYPED-VARIABLE TSSN n

: SECTION-STRUCTURAL ( -- )
   s" W7 ( bool -- ) TSSN !"           CHECK-QUIET-CANDIDATE! 0 T=
   s" W9 ( -- tssk ) TSSN @"           CHECK-QUIET-CANDIDATE! 0 T= ;

\ 2. Define-time admissibility: what a structural declaration accepts, and the
\    fail-closed edge. An open var cannot be pinned at all, so it still rejects.

: SECTION-ADMISSIBILITY ( -- )
   \ closed structural cons and closed pointer chains are admitted
   s" TYPED-VARIABLE TSS-OK-N n" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-B bool" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-I i64" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-IDX idx" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-FD fd" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-PN ^n" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-PU ^u8" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS-OK-PPU ^^u8" TEST-EVAL:RC 0 T=
   \ an OPEN var has nothing to pin, in either position: still rejected
   s" TYPED-VARIABLE TSS-BAD-A a" TEST-EVAL:RC 70 T=
   s" TYPED-VARIABLE TSS-BAD-PA ^a" TEST-EVAL:RC 70 T=
   \ a bare atom carries no effect to pin either
   s" TYPED-VARIABLE TSS-BAD-XT xt" TEST-EVAL:RC 70 T=
   \ a LINEAR con is closed and one cell, and still rejected in BOTH positions:
   \ noncopyable
   s" TYPED-VARIABLE TSS-BAD-LIN tsslin" TEST-EVAL:RC 70 T=
   s" TYPED-VARIABLE TSS-BAD-PLIN ^tsslin" TEST-EVAL:RC 70 T=
   \ the rejected names never reached the dictionary
   s" TSS-BAD-A" 0 search-wl 0= TTRUE
   s" TSS-BAD-PA" 0 search-wl 0= TTRUE
   s" TSS-BAD-XT" 0 search-wl 0= TTRUE
   s" TSS-BAD-LIN" 0 search-wl 0= TTRUE
   s" TSS-BAD-PLIN" 0 search-wl 0= TTRUE ;

\ 3. u8 stays out of the DIRECT stored-type position, and is fine inside a
\    pointer chain.
PTR-VARIABLE TSS-PV

: SECTION-SUBCELL-REASON ( -- )
   \ a stored u8 is rejected, and its help names the byte definers.
   REJECTION:CAPTURE
   s" TYPED-VARIABLE TSS-BAD-U8 u8" TEST-EVAL:RC 70 T=
   REJECTION:BUFFER$ s" error[E-BAD-STORAGE]" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$
   s" = help: hold fixed bytes in `n BUFFER: TSS-BAD-U8` or `n SCRATCH-BUFFER: TSS-BAD-U8`, which answer `^u8`, or declare `TSS-BAD-U8` with a type its definer stores, such as `n`"
   STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF
   s" TSS-BAD-U8" 0 search-wl 0= TTRUE
   \ ... a ^u8 moves with c@ and c!, never cell @ ...
   s" U1 ( ^u8 -- n ) @"                   CHECK-QUIET-CANDIDATE! 0 T=
   s" U2 ( ^u8 -- u8 ) c@"                 CHECK-QUIET-CANDIDATE! -1 T=
   \ ... and a cell holding a ^u8, the shape TSSP mints, reads back with @
   s" U3 ( ^^u8 -- ^u8 ) @"          CHECK-QUIET-CANDIDATE! -1 T=
   \ a pointer cell reached by ptr-field takes the address of any scalar, but
   \ not a number, nor a declared `^a`, whose `a` the cell's fence would narrow
   s" U4 ( ^a -- ) TSS-PV 0 ptr-field !"   CHECK-QUIET-CANDIDATE! 0 T=
   s" U5 ( ^u8 -- ) TSS-PV 0 ptr-field !"  CHECK-QUIET-CANDIDATE! -1 T=
   s" U6 ( n -- ) TSS-PV 0 ptr-field !"       CHECK-QUIET-CANDIDATE! 0 T= ;

\ 4. A fixed definer stores a u16, u32 or char at byte 0 of its cell, as a bool;
\    each declaration runs as a text, so a rejected one fails its own test.
: TSS16! ( ^u16 -- ) 5 swap ! ;
: TSS32! ( ^u32 -- ) 70000 swap ! ;
: TSSCH! ( ^char -- ) [char] A swap ! ;

: SECTION-SUBCELL-STORED ( -- )
   s" TYPED-VARIABLE TSS16-G u16" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSS32-G u32" TEST-EVAL:RC 0 T=
   s" TYPED-VARIABLE TSSCH-G char" TEST-EVAL:RC 0 T=
   s" TSS16-G TSS16!  TSS16-G @" TEST-EVAL:N 5 T=
   s" TSS32-G TSS32!  TSS32-G @" TEST-EVAL:N 70000 T=
   s" TSSCH-G TSSCH!  TSSCH-G @" TEST-EVAL:N 65 T=
   s" 2 TYPED-BUFFER TSS16-B u16" TEST-EVAL:RC 0 T=
   s" 2 TYPED-BUFFER TSS32-B u32" TEST-EVAL:RC 0 T=
   s" 2 TYPED-BUFFER TSSCH-B char" TEST-EVAL:RC 0 T=
   s" 0 TSS16-B TSS16!  $FFFF 1 TSS16-B !  0 TSS16-B @" TEST-EVAL:N 5 T=
   s" 1 TSS16-B @" TEST-EVAL:N $FFFF T=
   s" 0 TSS32-B TSS32!  $FFFFFFFF 1 TSS32-B !  0 TSS32-B @" TEST-EVAL:N 70000 T=
   s" 1 TSS32-B @" TEST-EVAL:N $FFFFFFFF T=
   s" 0 TSSCH-B TSSCH!  122 1 TSSCH-B !  0 TSSCH-B @" TEST-EVAL:N 65 T=
   s" 1 TSSCH-B @" TEST-EVAL:N 122 T= ;

: RUN ( -- )
   T-RESET
   SECTION-STRUCTURAL
   SECTION-ADMISSIBILITY
   SECTION-SUBCELL-REASON
   SECTION-SUBCELL-STORED
   T-REPORT ;

RUN

;package
