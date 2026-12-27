\ float32-buffer-test.f - F32 byte-buffer conversion tests.

require src/lib/test/assert.f
require src/lib/float32.f
require src/lib/float32-buffer.f

package F32-BUF-TEST

using F32-BUF

private

create BUF 16 allot
create SRC 4 cells allot
create BACK 4 cells allot
create WIDE 4001 allot   \ 1,000 values from WIDE 1 +, an odd offset

\ A quiet, a signalling and a negative NaN, both infinities, -0.0, the least
\ and greatest denormals and a negative one; then spread bit patterns.
create SPECIAL $7FC00000 , $7F800001 , $FFC00000 , $7F800000 , $FF800000 ,
   $80000000 , $00000001 , $007FFFFF , $80000001 ,

: PATTERN ( n -- n ) {: i:n :}
   i 9 < if SPECIAL i cells + @ exit then
   i 2654435761 * $FFFFFFFF and ;

: SLOT ( n -- ^u8 ) 4 * WIDE 1 + + ;

: SCALARS ( -- )
   $123456789ABCDEF0 BUF STORE
   BUF LOAD $9ABCDEF0 T= ;

: REJECTIONS ( -- )
   s" BAD-REAL-INT-STORE ( ^n -- ) 1.0 swap !" CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-REAL-ADDRESS ( n -- ) 1.0 !" CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-REAL-ADD ( -- n ) 1.0 1 +" CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-REAL-BYTE-STORE ( ^u8 -- ) 1.0 swap c!" CHECK-QUIET-CANDIDATE! 0 T= ;


: ARRAYS ( -- )
   1.0 SRC 0 cells + !
   1.7 SRC 1 cells + !
   2.0 SRC 2 cells + !
   0.5 SRC 3 cells + !
   SRC 4 BUF PACK
   BUF      LOAD $3F800000 T=
   BUF 4  + LOAD $3FD9999A T=
   BUF 8  + LOAD $40000000 T=
   BUF 12 + LOAD $3F000000 T=
   BUF 4 BACK UNPACK
   BACK 0 cells + @ F32:NARROW $3F800000 T=
   BACK 1 cells + @ F32:NARROW $3FD9999A T=
   BACK 2 cells + @ F32:NARROW $40000000 T=
   BACK 3 cells + @ F32:NARROW $3F000000 T= ;

: ROUND-TRIP ( -- )
   1000 0 ?do i PATTERN i SLOT STORE loop
   0  1000 0 ?do i SLOT LOAD i PATTERN <> if 1 + then loop  0 T=
   WIDE 1 + c@ $00 T=  WIDE 2 + c@ $00 T=  WIDE 3 + c@ $C0 T=  WIDE 4 + c@ $7F T= ;

public

: RUN ( -- )
   T-RESET
   SCALARS
   ARRAYS
   ROUND-TRIP
   REJECTIONS
   T-REPORT ;

;using
;package

F32-BUF-TEST:RUN
