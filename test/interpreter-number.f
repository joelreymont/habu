\ NUMERAL:READ on fixed float vectors; the name wall, which rejects a name the
\ reader reads or rejects for range, checks its range flag.
require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/test/eval.f
require src/lib/fmt.f
require src/lib/f64-text.f
require test/gate-common.f
require src/lib/ieee754.f
require src/lib/adt/result.f

package INTERPRETER-NUMBER-TEST

variable COMPARED
variable REJECTIONS
create DECIMAL-TEXT F64-TEXT:MAX-BYTES allot

\ Fixed IEEE-754 vectors, independently rounded by C strtod in FE_TONEAREST.
: FLOAT-BITS ( str n -- )
   {: s:str bits:n :}
   s NUMERAL:READ {: outer:n outer-flt:bool outer-ok:bool range:bool :}
   s T-LABEL outer bits T= outer-flt TTRUE outer-ok TTRUE range TFALSE ;

: ROUNDING ( -- )
   s" 9.9996" $4023FFCB923A29C7 FLOAT-BITS
   s" -9.9996" $C023FFCB923A29C7 FLOAT-BITS
   s" 0.0" 0 FLOAT-BITS
   s" -0.0" $8000000000000000 FLOAT-BITS
   s" 9007199254740993.0" $4340000000000000 FLOAT-BITS
   s" 9007199254740993.5" $4340000000000001 FLOAT-BITS
   s" 4503599627370496.5" $4330000000000000 FLOAT-BITS
   s" 4503599627370497.5" $4330000000000002 FLOAT-BITS
   s" 9007199254740991.5" $4340000000000000 FLOAT-BITS
   s" 0.000000000000000001" $3C32725DD1D243AC FLOAT-BITS
   s" 9223372036854775807.0" $43E0000000000000 FLOAT-BITS ;

\ This value's shortest spelling is in the language reader's decimal domain.
: FORMATTED-REPLAY ( -- )
   $4023FFCB923A29C7 IEEE754:BITS>F64
   DECIMAL-TEXT F64-TEXT:MAX-BYTES F64-TEXT:FORMAT
   MATCH result
      ok OF ENDOF err OF drop s" format answered err" T-FAIL-AS 0 ENDOF
   ;MATCH
   {: len:n :}
   len 0= if exit then
   GE-SRC-RESET
   s" require src/lib/ieee754.f" GE-SRC-LINE
   s" : REPLAY ( -- r ) " GE-SRC+ DECIMAL-TEXT len >str GE-SRC+
   s"  ;" GE-SRC-LINE
   s" : CHECK-REPLAY ( -- ) REPLAY IEEE754:F64>BITS $4023FFCB923A29C7 <> if 1 throw then ; CHECK-REPLAY" GE-SRC-LINE
   s" formatted decimal source replay" GE-HB-RUN-STDIN ;


: RANGE? ( str -- bool )
   NUMERAL:READ {: v:n flt:bool ok:bool range:bool :} range ;


: FLAG= ( bool bool -- ) {: got:bool want:bool :}
   want if got TTRUE else got TFALSE then ;


\ The definition's throw code, 0 when it loaded, with its rejection record in
\ prose in REJECTION:BUFFER$. In a package, since `-` and `.` are global words.
: HOSTILE-EVAL ( str -- n ) {: s:str :}
   GE-SRC-RESET
   s" package NUMBER-NAME" GE-SRC-LINE
   s" : " GE-SRC+ s GE-SRC+ s"  ( -- n ) 42 ;" GE-SRC-LINE
   s GE-SRC+ s"  drop" GE-SRC-LINE
   s" ;package" GE-SRC-LINE
   REJECTION:CAPTURE
   REJECTION:JSON@ {: was:bool :}
   false REJECTION:JSON!
   GE-SRC-BUF GE-SRC-U @ >str TEST-EVAL:RC
   was REJECTION:JSON!
   REJECTION:BUFFER-OFF ;


: SAME-WALL ( str -- ) {: s:str :}
   s NUMERAL:READ drop nip nip  s RANGE?  or {: number:bool :}
   number if 1 REJECTIONS +! 70 else 0 then {: want:n :}
   s HOSTILE-EVAL {: rc:n :}
   s T-LABEL rc want T=
   s T-LABEL REJECTION:BUFFER$ s" error[E-NUMERIC-DEFINITION]" STR:CONTAINS? number FLAG= ;


\ A spelling a definition may try to take.
: SPELLING ( str -- ) {: s:str :}
   s SAME-WALL
   1 COMPARED +! ;


: INTEGERS ( -- )
   s" 0" SPELLING  s" -0" SPELLING
   s" 9223372036854775807" SPELLING  s" -9223372036854775808" SPELLING
   s" 0009223372036854775807" SPELLING  s" -0009223372036854775808" SPELLING
   s" $7FFFFFFFFFFFFFFF" SPELLING  s" $8000000000000000" SPELLING
   s" $FFFFFFFFFFFFFFFF" SPELLING  s" $ffffffffffffffff" SPELLING
   s" -$FFFFFFFFFFFFFFFF" SPELLING  s" -$8000000000000000" SPELLING
   s" $000FFFFFFFFFFFFFFFF" SPELLING
   s" 18446744073709551616X" SPELLING  s" $10000000000000000G" SPELLING ;


: OVERFLOWS ( -- )
   s" 9223372036854775808" SPELLING  s" -9223372036854775809" SPELLING
   s" 18446744073709551615" SPELLING  s" -18446744073709551615" SPELLING
   s" 18446744073709551616" SPELLING  s" -18446744073709551616" SPELLING
   s" 36893488147419103232" SPELLING  s" -36893488147419103232" SPELLING
   s" $10000000000000000" SPELLING  s" -$10000000000000000" SPELLING
   s" $1FFFFFFFFFFFFFFFF" SPELLING  s" -$1FFFFFFFFFFFFFFFF" SPELLING
   s" 18446744073709551617" SPELLING  s" 18446744073709551609" SPELLING
   s" $FFFFFFFFFFFFFFFF0" SPELLING ;


: DECLINES ( -- )
   s" 5." SPELLING  s" 1.2.3" SPELLING  s" 1.5e3" SPELLING  s" 12a" SPELLING
   s" $" SPELLING  s" -" SPELLING ;


: SHAPES ( -- )
   s" -$" SPELLING  s" ." SPELLING  s" -." SPELLING  s" -$0" SPELLING
   s" +1" SPELLING  s" --1" SPELLING  s" 0x10" SPELLING
   s" $aBcDeF" SPELLING  s" $ABCDEF" SPELLING
   s" $12g" SPELLING  s" -$-1" SPELLING  s" $-1" SPELLING  s" $G" SPELLING
   s" $1.5" SPELLING  s" $.5" SPELLING  s" 1e5" SPELLING  s" ..5" SPELLING
   s" 1..5" SPELLING  s" 1.5." SPELLING  s" 1." SPELLING ;


\ Floats: the sign of zero, fractions of any length, integer parts past a
\ cell, and an integer part past a cell that ends in a bare point.
: FLOATS ( -- )
   s" .5" SPELLING  s" -.5" SPELLING  s" 1.5" SPELLING  s" -1.5" SPELLING
   s" 0.1" SPELLING  s" 123.456" SPELLING  s" -123.456" SPELLING
   s" -0.0" SPELLING  s" -.0" SPELLING  s" 9007199254740993.5" SPELLING
   s" 0.000000000000000001" SPELLING  s" 0.0000000000000000001" SPELLING
   s" 1.000000000000000000" SPELLING  s" 1.0000000000000000000" SPELLING
   s" 9223372036854775807.5" SPELLING  s" 9223372036854775808.5" SPELLING
   s" -9223372036854775808.5" SPELLING  s" 18446744073709551615.5" SPELLING
   s" 18446744073709551616.5" SPELLING  s" 99999999999999999999." SPELLING
   s" 0.0000000000000000000" SPELLING
   s" -0.0085031157383406233" SPELLING
   s" 9223372036854775808.0" SPELLING  s" -9223372036854775808.0" SPELLING ;


: SUMMARY ( -- )
   s" interpreter-number: " type COMPARED @ FMT:.INT
   s"  spellings, " type REJECTIONS @ FMT:.INT
   s"  rejected as definition names" type cr ;


public

: RUN ( -- )
   T-RESET
   INTEGERS
   OVERFLOWS
   DECLINES
   SHAPES
   FLOATS
   ROUNDING
   FORMATTED-REPLAY
   SUMMARY
   T-REPORT ;

;package

INTERPRETER-NUMBER-TEST:RUN
