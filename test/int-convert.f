\ int-convert.f — the integer conversion words >U8, >U16, >U32 and >I64, through
\ the engine's own `:`.

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f

package INT-CONVERT-TEST


\ Captures the rejection record of one evaluated definition, in prose, which
\ SAYS reads; answers its throw code, 0 when the definition loaded.
: DEF-RC ( str -- n )
   REJECTION:CAPTURE
   REJECTION:JSON @ {: was:bool :}
   false REJECTION:JSON !  TEST-EVAL:RC
   was REJECTION:JSON ! ;

: SAYS ( str str -- ) {: code:str note:str :}
   REJECTION:BUFFER$ code STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ note STR:CONTAINS? TTRUE  REJECTION:BUFFER-OFF ;

: LOW8 ( -- u8 ) 428 >U8 ;
: LOW16 ( -- u16 ) 127344 >U16 ;
: LOW32 ( -- u32 ) -1 >U32 ;
: WIDE ( -- i64 ) -1 >I64 ;

T-RESET

\ Values: a wrong mask, a sign-extending mask or a conversion that changes the
\ cell answers another number.
LOW8 172 T=
LOW16 61808 T=
LOW32 $FFFFFFFF T=
WIDE -1 T=

\ Signatures: a word declared with a wider or different output would let the
\ result pass where its declared type is rejected, or reject a fitting use.
s" : P ( n -- u8 ) >U8 ;" DEF-RC 0 T=  REJECTION:BUFFER-OFF
s" : X8 ( n -- bool ) >U8 ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: u8" SAYS
s" : X16 ( n -- bool ) >U16 ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: u16" SAYS
s" : X32 ( n -- bool ) >U32 ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: u32" SAYS
s" : X64 ( n -- bool ) >I64 ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: i64" SAYS
s" : Y8 ( bool -- ) >U8 drop ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: bool" SAYS
s" : Y16 ( bool -- ) >U16 drop ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: bool" SAYS
s" : Y32 ( bool -- ) >U32 drop ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: bool" SAYS
s" : Y64 ( bool -- ) >I64 drop ;" DEF-RC 70 T=  s" E-MISMATCH" s" found: bool" SAYS

\ Retirement: a raw cast left defined retypes an n without masking it.
s" : R8 ( n -- u8 ) >U8-RAW ;" DEF-RC 70 T=  s" E-UNDEFINED" s" cannot find word `>U8-RAW`" SAYS
s" : R16 ( n -- u16 ) >U16-RAW ;" DEF-RC 70 T=  s" E-UNDEFINED" s" cannot find word `>U16-RAW`" SAYS
s" : R32 ( n -- u32 ) >U32-RAW ;" DEF-RC 70 T=  s" E-UNDEFINED" s" cannot find word `>U32-RAW`" SAYS

T-REPORT

;package
