\ INTERPRETER:NUMBER against num-parse's value, float flag and ok; the name
\ wall, which rejects a name the reader reads or rejects for range, checks its
\ range flag.
require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/fmt.f
require src/lib/f64-text.f
require test/gate-common.f
require src/habu/interpreter.f
require src/lib/ieee754.f
require src/lib/adt/result.f

package INTERPRETER-NUMBER-TEST

variable COMPARED
variable REJECTIONS
create DECIMAL-TEXT F64-TEXT:MAX-BYTES allot

\ Fixed IEEE-754 vectors, independently rounded by C strtod in FE_TONEAREST.
\ Reader parity alone cannot detect a double rounding both readers share.
: FLOAT-BITS ( str n -- )
   {: s:str bits:n :}
   s num-parse {: got:n flt:bool ok:bool :}
   s T-LABEL got bits T= flt TTRUE ok TTRUE
   s INTERPRETER:NUMBER {: outer:n outer-flt:bool outer-ok:bool range:bool :}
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
   INTERPRETER:NUMBER {: v:n flt:bool ok:bool range:bool :} range ;


: FLAG= ( bool bool -- ) {: got:bool want:bool :}
   want if got TTRUE else got TFALSE then ;


: SAME-PARSE ( str -- ) {: s:str :}
   s num-parse {: want:n want-flt:bool want-ok:bool :}
   s INTERPRETER:NUMBER drop {: got:n flt:bool ok:bool :}
   s T-LABEL got want T=
   s T-LABEL flt want-flt FLAG=
   s T-LABEL ok want-ok FLAG= ;


: HOSTILE-EVAL ( str -- n ) {: s:str :}
   GE-SRC-RESET
   s" : " GE-SRC+ s GE-SRC+ s"  ( -- n ) 42 ;" GE-SRC-LINE
   s GE-SRC+ s"  drop" GE-SRC-LINE
   GE-EVAL-FORK-CAPTURE
   s GE-RC@ ;


: SAME-WALL ( str -- ) {: s:str :}
   s num-parse nip nip  s RANGE?  or {: number:bool :}
   number if 1 REJECTIONS +! 70 else 0 then {: want:n :}
   s HOSTILE-EVAL {: rc:n :}
   s T-LABEL rc want T=
   s T-LABEL GT-ERR$ s" error[E-NUMERIC-DEFINITION]" STR:CONTAINS? number FLAG= ;


\ A spelling a definition may try to take: both oracles.
: SPELLING ( str -- ) {: s:str :}
   s SAME-PARSE
   s SAME-WALL
   1 COMPARED +! ;


\ Text that cannot name a word (empty, or two tokens): num-parse only.
: TEXT ( str -- )
   SAME-PARSE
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
   s" $" SPELLING  s" -" SPELLING  s" " TEXT
   s" 0.0000000000000000000" SPELLING
   s" -0.0085031157383406233" SPELLING
   s" 9223372036854775808.0" SPELLING  s" -9223372036854775808.0" SPELLING ;


: SHAPES ( -- )
   s" -$" SPELLING  s" ." SPELLING  s" -." SPELLING  s" -$0" SPELLING
   s" +1" SPELLING  s" --1" SPELLING  s" 0x10" SPELLING
   s" $aBcDeF" SPELLING  s" $ABCDEF" SPELLING  s" 1 2" TEXT
   s" $12g" SPELLING  s" -$-1" SPELLING  s" $-1" SPELLING  s" $G" SPELLING
   s" $1.5" SPELLING  s" $.5" SPELLING  s" 1e5" SPELLING  s" ..5" SPELLING
   s" 1..5" SPELLING  s" 1.5." SPELLING  s" 1." SPELLING ;


\ Floats: the sign of zero, the fraction and integer-part
\ bounds, and a wrapped integer part that ends in a bare point.
: FLOATS ( -- )
   s" .5" SPELLING  s" -.5" SPELLING  s" 1.5" SPELLING  s" -1.5" SPELLING
   s" 0.1" SPELLING  s" 123.456" SPELLING  s" -123.456" SPELLING
   s" -0.0" SPELLING  s" -.0" SPELLING  s" 9007199254740993.5" SPELLING
   s" 0.000000000000000001" SPELLING  s" 0.0000000000000000001" SPELLING
   s" 1.000000000000000000" SPELLING  s" 1.0000000000000000000" SPELLING
   s" 9223372036854775807.5" SPELLING  s" 9223372036854775808.5" SPELLING
   s" -9223372036854775808.5" SPELLING  s" 18446744073709551615.5" SPELLING
   s" 18446744073709551616.5" SPELLING  s" 99999999999999999999." SPELLING ;


: SUMMARY ( -- )
   s" interpreter-number: " type COMPARED @ FMT:.INT
   s"  spellings compared with num-parse, " type REJECTIONS @ FMT:.INT
   s"  rejected as definition names" type cr ;


T-RESET
INTEGERS
OVERFLOWS
DECLINES
SHAPES
FLOATS
ROUNDING
FORMATTED-REPLAY
SUMMARY
T-REPORT

;package
