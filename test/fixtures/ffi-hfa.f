\ ARM64 native verification; load the companion C fixture into the process.
require src/lib/ffi-abi.f
require src/lib/ieee754.f
require src/lib/float32.f
require src/lib/le.f
require src/lib/string.f
require src/core/exit-status.f

package HFA-FIXTURE
private
PROCESS-SYMBOLS
FUNCTION: SPILL hfa_spill ( n n n n n n n n u8 r r r r r r r ^u8 f32 -- n )
   16 3 4 HFA-ARG ;FUNCTION
FUNCTION: ADD-FLOAT hfa_float ( ^u8 ^u8 -- ) 0 3 4 HFA-ARG 3 4 HFA-RESULT ;FUNCTION
FUNCTION: ADD-DOUBLE hfa_double ( ^u8 ^u8 ^u8 -- )
   0 4 8 HFA-ARG 1 4 8 HFA-ARG 4 8 HFA-RESULT ;FUNCTION
FUNCTION: WIDTH hfa_width ( ^u8 -- r ) 0 4 8 HFA-ARG ;FUNCTION

12 BUFFER: F-IN
12 BUFFER: F-OUT
32 BUFFER: D-A
32 BUFFER: D-B
32 BUFFER: D-OUT

: EXPECT ( bool -- )
   0= if s" HFA ABI fixture failed" EXIT-STATUS:FAILURE die then ;

: F32! ( r ^u8 -- ) {: value:r dst:^ :} value F32:NARROW dst LE:U32! ;
: F64! ( r ^u8 -- ) {: value:r dst:^ :} value IEEE754:F64>BITS dst LE:U64! ;

global
: MAIN ( -- )
   10.0 F-IN F32! 20.0 F-IN 4 + F32! 30.0 F-IN 8 + F32!
   1 2 3 4 5 6 7 8 9 >U8 1.0 2.0 3.0 4.0 5.0 6.0 7.0 F-IN 8.0 SPILL 42 = EXPECT
   F-IN F-OUT ADD-FLOAT
   F-OUT LE:U32@ 11.0 F32:NARROW = EXPECT
   F-OUT 4 + LE:U32@ 22.0 F32:NARROW = EXPECT
   F-OUT 8 + LE:U32@ 33.0 F32:NARROW = EXPECT
   1.0 D-A F64! 2.0 D-A 8 + F64! 3.0 D-A 16 + F64! 4.0 D-A 24 + F64!
   10.0 D-B F64! 20.0 D-B 8 + F64! 30.0 D-B 16 + F64! 40.0 D-B 24 + F64!
   D-A D-B D-OUT ADD-DOUBLE
   D-OUT LE:U64@ 11.0 IEEE754:F64>BITS = EXPECT
   D-OUT 8 + LE:U64@ 22.0 IEEE754:F64>BITS = EXPECT
   D-OUT WIDTH 33.0 f= EXPECT
   D-OUT 24 + LE:U64@ 44.0 IEEE754:F64>BITS = EXPECT
   ." HFA passed" cr ;
;package
