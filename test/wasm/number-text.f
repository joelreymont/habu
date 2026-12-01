\ Native/Wasm numeric text fixture. Differential runner loads this source and
\ reaches STEP through its checked entry, including JSON's float accessor.
require src/lib/string.f
require src/lib/fmt.f
require src/lib/f64-text.f
require src/lib/json.f
require src/lib/ieee754.f
require src/lib/json/read.f
require src/lib/adt/result.f

package WNUM
private

TYPED-VARIABLE READER-SPACE JSON:cursor

: PARSED? ( str -- bool )
   F64-TEXT:PARSE MATCH result
      ok OF drop true ENDOF
      err OF drop false ENDOF
   ;MATCH ;

: SHOW ( bool -- )
   if -1 else 0 then . ;

\ SB-SCI's 16 places are 17 significant digits, which name one double.
: ROUNDTRIP? ( r -- bool )
   {: want:r :}
   SB-RESET want 16 FMT:SB-SCI
   SB$ F64-TEXT:PARSE MATCH result
      ok OF IEEE754:F64>BITS want IEEE754:F64>BITS = ENDOF
      err OF drop false ENDOF
   ;MATCH ;

: BAD-INF ( -- )
   SB-RESET $7FF0000000000000 IEEE754:BITS>F64 16 FMT:SB-SCI ;

: JSON-NUMBER ( -- )
   READER-SPACE s" -2.5e-3" JSON:READ-INIT
   JSON:READ-NEXT drop
   JSON:READ-FLOAT {: value:r :}
   SB-RESET value 4 FMT:SB-SCI SB$ type cr
   JSON:READ-CLOSE ;

public

: STEP ( -- )
   SB-RESET 1.25 16 FMT:SB-SCI SB$ type cr
   SB-RESET -0.0 16 FMT:SB-SCI SB$ type cr
   SB-RESET 0.125 4 FMT:SB-SCI SB$ type cr
   JSON-NUMBER
   s" 1e308" PARSED? SHOW
   s" 1e-309" PARSED? SHOW
   s" 9223372036854775808.0" PARSED? SHOW
   s" -9223372036854775808.0" PARSED? SHOW
   s" 0.0000000000000000000" PARSED? SHOW
   s" 1e+" PARSED? SHOW
   $7FEFFFFFFFFFFFFF IEEE754:BITS>F64 ROUNDTRIP? SHOW
   $0000000000000001 IEEE754:BITS>F64 ROUNDTRIP? SHOW
   $001FFFFFFFFFFFFF IEEE754:BITS>F64 ROUNDTRIP? SHOW
   12345.6789 ROUNDTRIP? SHOW
   ['] BAD-INF catch E-FMT-DOMAIN = SHOW ;

;package
