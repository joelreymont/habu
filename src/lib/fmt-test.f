\ fmt-test.f - checked number formatting coverage.
\ Run: bin/hb --load src/lib/fmt-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fmt.f
require src/lib/ieee754.f

package FMT-TEST
using FMT

: T-U ( n str -- ) {: s:str :}
   SB-RESET SB-U  SB$ s T$= ;
: T-HEX ( n str -- ) {: s:str :}
   SB-RESET s" pre:" SB-APPEND SB-HEX  SB$ s T$= ;
: T-HEXW ( n n str -- ) {: s:str :}       \ ( value width expect )
   SB-RESET s" pre:" SB-APPEND SB-HEX-WIDTH  SB$ s T$= ;
: T-INT ( n str -- ) {: s:str :}
   SB-RESET SB-INT  SB$ s T$= ;
: T-SCALED ( n n str -- ) {: s:str :}
   SB-RESET s" pre:" SB-APPEND SB-SCALED  SB$ s T$= ;
: T-FIX ( r n str -- ) {: s:str :}        \ ( value places expect )
   SB-RESET SB-FIX  SB$ s T$= ;
: T-SCI ( r n str -- ) {: s:str :}
   SB-RESET SB-SCI SB$ s T$= ;

\ .U and .INT render the same bytes SB-U / SB-INT append -- one renderer, one
\ set of digit cases above -- and type them without disturbing the builder. The
\ sentinel is deliberately not the printed number: a printer that reset SB
\ would leave that number's digits in the buffer instead.
: T-PU ( n -- )
   SB-RESET s" sb-sentinel" SB-APPEND
   .U    SB$ s" sb-sentinel" T$= ;
: T-PINT ( n -- )
   SB-RESET s" sb-sentinel" SB-APPEND
   .INT  SB$ s" sb-sentinel" T$= ;
: T-INT$ ( n str -- )
   {: s:str :}
   SB-RESET s" sb-sentinel" SB-APPEND
   INT$ s T$=  SB$ s" sb-sentinel" T$= ;
: T-OCT ( n n str -- ) {: s:str :}       \ ( value width expect )
   OCT-WIDTH$ s T$= ;
: T-PAD ( n n str -- ) {: s:str :}       \ ( value width expect )
   PAD$ s T$= ;
\ F.N has no bounded width and does build in the shared builder, so its text is
\ still readable through SB$ after the call.
: T-PFN ( r n str -- ) {: s:str :}      \ ( value places expect )
   F.N   SB$ s T$= ;

: NEG-U-CASE ( -- )        SB-RESET -1 SB-U ;
: FIX-LOW-CASE ( -- ) SB-RESET 1234.5 -1 SB-FIX ;
: FIX-INF-CASE ( -- ) SB-RESET $7FF0000000000000 IEEE754:BITS>F64 2 SB-FIX ;
: FIX-NAN-CASE ( -- ) SB-RESET $7FF8000000000000 IEEE754:BITS>F64 2 SB-FIX ;
: SCALED-LOW-CASE ( -- ) 1 -1 SB-SCALED ;
: SCALED-HIGH-CASE ( -- ) 1 19 SB-SCALED ;
: SCI-LOW-CASE ( -- ) 1.0 -1 SB-SCI ;
: SCI-INF-CASE ( -- ) $7FF0000000000000 IEEE754:BITS>F64 16 SB-SCI ;
: SCI-NAN-CASE ( -- ) $7FF8000000000000 IEEE754:BITS>F64 16 SB-SCI ;

: FMT-RUN ( -- )
   T-RESET
   0     s" 0"      T-U
   7     s" 7"      T-U
   12345 s" 12345"  T-U
   99    s" 99"     T-U
   STR:MAX-I64 s" 9223372036854775807" T-U    \ largest unsigned i64 renders exactly
   0     s" pre:0" T-HEX
   9     s" pre:9" T-HEX
   10    s" pre:A" T-HEX
   15    s" pre:F" T-HEX
   16    s" pre:10" T-HEX
   $7FFF s" pre:7FFF" T-HEX
   STR:MAX-I64 s" pre:7FFFFFFFFFFFFFFF" T-HEX
   255 2 s" pre:FF" T-HEXW
   10 4 s" pre:000A" T-HEXW
   0 1 s" pre:0" T-HEXW
   -1 16 s" pre:FFFFFFFFFFFFFFFF" T-HEXW        \ width 16 renders the two's-complement pattern
   1 63 lshift 16 s" pre:8000000000000000" T-HEXW
   1.0 IEEE754:F64>BITS 16 s" pre:3FF0000000000000" T-HEXW
   -7    s" -7"     T-INT
   42    s" 42"     T-INT
   -123  s" -123"   T-INT
   0     s" 0"      T-INT
   STR:MAX-I64 s" 9223372036854775807" T-INT
   STR:MIN-I64 s" -9223372036854775808" T-INT \ i64 min: no positive magnitude, table-emitted
   STR:MIN-I64 1+ s" -9223372036854775807" T-INT \ its neighbour, which negates without overflowing
   5500 3 s" pre:5.5" T-SCALED
   5001 3 s" pre:5.001" T-SCALED
   -1 3 s" pre:-0.001" T-SCALED
   5000 3 s" pre:5" T-SCALED
   -5000 3 s" pre:-5" T-SCALED
   0 18 s" pre:0" T-SCALED
   1 18 s" pre:0.000000000000000001" T-SCALED
   -1 18 s" pre:-0.000000000000000001" T-SCALED
   10 18 s" pre:0.00000000000000001" T-SCALED
   STR:MAX-I64 18 s" pre:9.223372036854775807" T-SCALED
   STR:MIN-I64 18 s" pre:-9.223372036854775808" T-SCALED
   STR:MIN-I64 0 s" pre:-9223372036854775808" T-SCALED
   1000000000000000000 18 s" pre:1" T-SCALED
   3.14    2 s" 3.14"   T-FIX
   0.5     3 s" 0.500"  T-FIX
   -2.5    1 s" -2.5"   T-FIX
   52.5    1 s" 52.5"   T-FIX
   100.0   1 s" 100.0"  T-FIX
   9.999   2 s" 10.00"  T-FIX         \ rounding carries into the integer part
   45.0    0 s" 45"     T-FIX         \ zero places omits the point
   0.0     2 s" 0.00"   T-FIX
   -0.0    2 s" -0.00"  T-FIX
   \ an exact tie rounds to the even digit
   2.5     0 s" 2"      T-FIX
   0.5     0 s" 0"      T-FIX
   0.125   2 s" 0.12"   T-FIX
   0.375   2 s" 0.38"   T-FIX
   \ the digits of the double's exact binary value
   0.1    18 s" 0.100000000000000006" T-FIX
   2.675   2 s" 2.67"   T-FIX
   10000000000.0 10 s" 10000000000.0000000000" T-FIX
   \ the round-up carries through full limbs into a new one
   0.0000000000000001 20 s" 0.00000000000000010000" T-FIX
   $7FEFFFFFFFFFFFFF IEEE754:BITS>F64 0
      s" 179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123348274797826204144723168738177180919299881250404026184124858368"
      T-FIX
   0.0 16 s" 0.0000000000000000e0" T-SCI
   -0.0 16 s" -0.0000000000000000e0" T-SCI
   1.5 2 s" 1.50e0" T-SCI
   -150.0 2 s" -1.50e2" T-SCI
   0.00125 4 s" 1.2500e-3" T-SCI
   1.25 1 s" 1.2e0" T-SCI              \ an exact tie rounds to the even digit
   -1.25 1 s" -1.2e0" T-SCI
   0.125 1 s" 1.2e-1" T-SCI
   2.5 0 s" 2e0" T-SCI
   9.5 0 s" 1e1" T-SCI                 \ rounding carry changes exponent
   0.1 25 s" 1.0000000000000000555111512e-1" T-SCI
   $0000000000000001 IEEE754:BITS>F64 16
      s" 4.9406564584124654e-324" T-SCI
   $0010000000000000 IEEE754:BITS>F64 16
      s" 2.2250738585072014e-308" T-SCI
   $7FEFFFFFFFFFFFFF IEEE754:BITS>F64 16
      s" 1.7976931348623157e308" T-SCI
   $7FEFFFFFFFFFFFFF IEEE754:BITS>F64 17
      s" 1.79769313486231571e308" T-SCI
   $7FEFFFFFFFFFFFFF IEEE754:BITS>F64 0
      s" 2e308" T-SCI                 \ coarse decimal rounding may exceed binary64 range
   \ public printers: the shared builder survives a print
   99                   T-PU
   -123                 T-PINT
   STR:MIN-I64          T-PINT             \ the table-emitted magnitude prints too
   -7 s" -7" T-INT$
   true BOOL$ s" true" T$=  false BOOL$ s" false" T$=
   $1ED 4 s" 0755" T-OCT
   $3FF 4 s" 1777" T-OCT
   5 3 s" 005" T-PAD
   0 1 s" 0" T-PAD
   999 3 s" 999" T-PAD
   7 21 s" 000000000000000000007" T-PAD
   STR:MAX-I64 19 s" 9223372036854775807" T-PAD
   0 4 s" 0000" T-OCT
   STR:MAX-I64 21 s" 777777777777777777777" T-OCT
   2.5     1 s" 2.5"    T-PFN
   \ fail-closed domain guards
   [: NEG-U-CASE ;]        E-FMT-DOMAIN   TTHROWSQ
   SB-RESET s" carry" SB-APPEND
   [: -1 SB-HEX ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" carry" T$=
   [: 256 2 SB-HEX-WIDTH ;] E-FMT-DOMAIN TTHROWSQ   \ needs a third digit
   SB$ s" carry" T$=
   [: -1 15 SB-HEX-WIDTH ;] E-FMT-DOMAIN TTHROWSQ   \ negative below width 16
   SB$ s" carry" T$=
   [: 0 0 SB-HEX-WIDTH ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" carry" T$=
   [: 0 17 SB-HEX-WIDTH ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" carry" T$=
   [: $1000 4 OCT-WIDTH$ drop ;] E-FMT-DOMAIN TTHROWSQ   \ 10000 octal
   [: -1 21 OCT-WIDTH$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: 0 0 OCT-WIDTH$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: 0 22 OCT-WIDTH$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: 1000 3 PAD$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: -1 3 PAD$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: 0 0 PAD$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: 0 22 PAD$ drop ;] E-FMT-DOMAIN TTHROWSQ
   [: FIX-LOW-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" " T$=
   [: FIX-INF-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" " T$=
   [: FIX-NAN-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" " T$=
   [: SCI-LOW-CASE ;] E-FMT-DOMAIN TTHROWSQ
   [: SCI-INF-CASE ;] E-FMT-DOMAIN TTHROWSQ
   [: SCI-NAN-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB-RESET s" carry" SB-APPEND
   [: SCALED-LOW-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" carry" T$=
   [: SCALED-HIGH-CASE ;] E-FMT-DOMAIN TTHROWSQ
   SB$ s" carry" T$=
   ;

FMT-RUN
T-REPORT

;using
;package
