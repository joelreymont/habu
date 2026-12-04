\ ffi-struct-arg.f - C structs passed by value through FUNCTION:.
\ Loaded by src/lib/ffi-test.f inside package FFI-TEST, after
\ test/ffi-struct-result.f, whose canaried destination and fixture it reuses.
\
\ AAPCS64 passes a record of up to 16 bytes in consecutive integer registers, or
\ wholly on the stack once they run short, and a larger one as the address of a
\ copy the caller owns; SysV passes a larger one in stack words. Every checksum
\ weighs each member by position, so a member read from the wrong offset,
\ register or stack slot fails its case.

require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/ffi-callback.f
require src/lib/task.f
require src/lib/codegen.f
require src/lib/ffi-test.f
require src/lib/test/assert.f
require src/lib/test/guard-page.f
require test/decl-diag-capture.f
require test/ffi-struct-fixture.f
require test/ffi-struct-result.f

STRUCT-FIXTURE:SELECT

FUNCTION: FFI-T-SUM8 hb_sum8 ( ^u8 -- n ) 0 8 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SUM12 hb_sum12 ( ^u8 -- i32 ) 0 12 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SUM16 hb_sum16 ( ^u8 -- n ) 0 16 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SUM24 hb_sum24 ( ^u8 -- n ) 0 24 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SUM32 hb_sum32 ( ^u8 -- n ) 0 32 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SUM128 hb_sum128 ( ^u8 -- n ) 0 128 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SPILL16 hb_spill16 ( n n n n n n n ^u8 n -- n )
   7 16 STRUCT-ARG
;FUNCTION
FUNCTION: FFI-T-BIG2 hb_big2 ( n ^u8 n ^u8 n -- n )
   1 24 STRUCT-ARG 3 32 STRUCT-ARG
;FUNCTION
FUNCTION: FFI-T-BIGSTACK hb_bigstack ( n n n n n n n n ^u8 n -- n )
   8 32 STRUCT-ARG
;FUNCTION
FUNCTION: FFI-T-FMIX hb_fmix ( r ^u8 f32 -- n ) 1 16 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-FSTACK hb_fstack ( r r r r r r r r r f32 ^u8 -- n )
   10 16 STRUCT-ARG
;FUNCTION
FUNCTION: FFI-T-NSTACK hb_nstack ( n n n n n n n n u8 u16 u32 ^u8 -- n )
   11 8 STRUCT-ARG
;FUNCTION
FUNCTION: FFI-T-MUTATE hb_mutate ( ^u8 -- n ) 0 32 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-HOLD hb_hold ( ^u8 n -- n ) 0 32 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-KEEP24 hb_keep24 ( ^u8 -- ) 0 24 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-KEPT hb_kept ( -- n ) ;FUNCTION
FUNCTION: FFI-T-PARK16 hb_park16 ( ^u8 -- ^u8 ) 0 16 STRUCT-ARG ;FUNCTION
FUNCTION: FFI-T-SWAP16 hb_swap16 ( ^u8 ^u8 -- )
   0 16 STRUCT-ARG 16 STRUCT-RESULT
;FUNCTION
FUNCTION: FFI-T-ECHO32 hb_echo32 ( n ^u8 ^u8 -- )
   1 32 STRUCT-ARG 32 STRUCT-RESULT
;FUNCTION
FUNCTION: FFI-T-RET9 hb_ret9 ( n n n n n n n n n ^u8 -- ) 32 STRUCT-RESULT ;FUNCTION
FUNCTION: FFI-T-RETTAIL16 hb_rettail16 ( n n n n ^u8 n ^u8 -- )
   4 16 STRUCT-ARG 32 STRUCT-RESULT
;FUNCTION

create FFI-T-S8 8 allot
create FFI-T-S16 16 allot
create FFI-T-S24 24 allot
create FFI-T-S32 32 allot
create FFI-T-S32B 32 allot
create FFI-T-S128 128 allot

: FFI-T-MIX ( n n -- n ) swap 31 * + ;
: FFI-T-H2 ( n n -- n ) {: a:n b:n :} 1 a FFI-T-MIX b FFI-T-MIX ;
: FFI-T-H4 ( n n n n -- n ) {: a:n b:n c:n d:n :}
   1 a FFI-T-MIX b FFI-T-MIX c FFI-T-MIX d FFI-T-MIX ;
: FFI-T-FOLD ( n -- n ) {: count:n :}
   1 count 0 ?do i 1+ FFI-T-MIX loop ;

: FFI-T-S16! ( n n ^u8 -- ) {: a:n b:n p :}
   a p LE:U64!  b p 8 + LE:U64! ;
\ s24 is { int64 a; int32 b; uint32 c; int64 d }.
: FFI-T-S24! ( n n n n ^u8 -- ) {: a:n b:n c:n d:n p :}
   a p LE:U64!  b p 8 + LE:U32!  c p 12 + LE:U32!  d p 16 + LE:U64! ;
: FFI-T-S32! ( n n n n ^u8 -- ) {: a:n b:n c:n d:n p :}
   a p LE:U64!  b p 8 + LE:U64!  c p 16 + LE:U64!  d p 24 + LE:U64! ;
: FFI-T-S32= ( n n n n ^u8 -- ) {: a:n b:n c:n d:n p :}
   p LE:U64@ a T=  p 8 + LE:U64@ b T=  p 16 + LE:U64@ c T=  p 24 + LE:U64@ d T= ;

: FFI-T-S128-SUM ( -- n )
   1 16 0 ?do i 3 * 20 - FFI-T-MIX loop ;

\ The callback runs while C holds its parameter's address: it rewrites the
\ source record and makes its own struct call through the same staging.
CALLBACK: FFI-T-SA-CB ( -- n ) 0 FALLBACK ;CALLBACK
: FFI-T-SA-CB-IMPL ( -- n )
   91 92 93 94 FFI-T-S32 FFI-T-S32!
   50 60 70 80 FFI-T-S32B FFI-T-S32!
   FFI-T-S32B FFI-T-SUM32 ;
' FFI-T-SA-CB-IMPL FFI-T-SA-CB-BODY !

: FFI-T-HOLD-CASE ( -- )
   1 2 3 4 FFI-T-S32 FFI-T-S32!
   FFI-T-SA-CB TASK:SELF-CONTEXT FFI-CB:ENTRY {: entry:n :}
   FFI-T-S32 entry FFI-T-HOLD
   FFI-T-SA-CB FFI-CB:UNBIND
   1 2 3 4 FFI-T-H4 50 60 70 80 FFI-T-H4 FFI-T-MIX T= ;

: FFI-T-REGISTER-ARGS ( -- )
   s" an 8-byte struct argument rides one register" T-LABEL
   -3 FFI-T-S8 LE:U32!  9 FFI-T-S8 4 + LE:U32!
   FFI-T-S8 FFI-T-SUM8 -3 9 FFI-T-H2 T=

   s" a 12-byte struct argument reads exactly its bytes" T-LABEL
   12 0 GUARD-PAGE:TAIL {: tail:^ :}
   -1 tail LE:U32!  2 tail 4 + LE:U32!  3 tail 8 + LE:U32!
   tail FFI-T-SUM12 -77 T=

   s" a 16-byte struct argument rides two registers" T-LABEL
   11 -12 FFI-T-S16 FFI-T-S16!
   FFI-T-S16 FFI-T-SUM16 11 -12 FFI-T-H2 T=

   s" a struct argument beside a double and a float" T-LABEL
   3 4 FFI-T-S16 FFI-T-S16!
   2.5 FFI-T-S16 1.25 FFI-T-FMIX 3 4 FFI-T-H2 10 FFI-T-MIX 5 FFI-T-MIX T=

   s" a 16-byte struct after seven scalars spills whole" T-LABEL
   11 -12 FFI-T-S16 FFI-T-S16!
   1 2 3 4 5 6 7 FFI-T-S16 13 FFI-T-SPILL16
   7 FFI-T-FOLD 0 FFI-T-MIX 11 -12 FFI-T-H2 FFI-T-MIX 13 FFI-T-MIX T=

   s" floats past eight registers go on the stack beside a record" T-LABEL
   5 6 FFI-T-S16 FFI-T-S16!
   0.25 0.5 0.75 1.0 1.25 1.5 1.75 2.0 2.25 2.5 FFI-T-S16 FFI-T-FSTACK
   9 FFI-T-FOLD 10 FFI-T-MIX 5 6 FFI-T-H2 FFI-T-MIX T=

   s" narrow integers and a record past eight longs go on the stack" T-LABEL
   -3 FFI-T-S8 LE:U32!  9 FFI-T-S8 4 + LE:U32!
   1 2 3 4 5 6 7 8 $9A $8123 $80000005 FFI-T-S8 FFI-T-NSTACK
   8 FFI-T-FOLD $9A FFI-T-MIX $8123 FFI-T-MIX $80000005 FFI-T-MIX
   -3 9 FFI-T-H2 FFI-T-MIX T= ;

: FFI-T-COPY-ARGS ( -- )
   s" larger struct arguments pass private copies" T-LABEL
   7 -5 $FFFFFFF0 -9 FFI-T-S24 FFI-T-S24!
   FFI-T-S24 FFI-T-SUM24 7 -5 $FFFFFFF0 -9 FFI-T-H4 T=
   1 -2 3 -4 FFI-T-S32 FFI-T-S32!
   FFI-T-S32 FFI-T-SUM32 1 -2 3 -4 FFI-T-H4 T=
   16 0 ?do i 3 * 20 - FFI-T-S128 i 8 * + LE:U64! loop
   FFI-T-S128 FFI-T-SUM128 FFI-T-S128-SUM T=

   s" two copies between scalars" T-LABEL
   5 FFI-T-S24 6 FFI-T-S32 7 FFI-T-BIG2
   1 5 FFI-T-MIX 7 -5 $FFFFFFF0 -9 FFI-T-H4 FFI-T-MIX 6 FFI-T-MIX
   1 -2 3 -4 FFI-T-H4 FFI-T-MIX 7 FFI-T-MIX T=

   s" a large struct after eight longs keeps the following scalar" T-LABEL
   1 2 3 4 5 6 7 8 FFI-T-S32 9 FFI-T-BIGSTACK
   8 FFI-T-FOLD 1 -2 3 -4 FFI-T-H4 FFI-T-MIX 9 FFI-T-MIX T=

   s" a callee writing its parameter leaves the source intact" T-LABEL
   1 2 3 4 FFI-T-S32 FFI-T-S32!
   FFI-T-S32 FFI-T-MUTATE 1001 2 3 -4 FFI-T-H4 T=
   1 2 3 4 FFI-T-S32 FFI-T-S32=

   s" a parameter address held across a struct-calling callback" T-LABEL
   FFI-T-HOLD-CASE ;

: FFI-T-RESULT-SHAPES ( -- )
   s" a struct argument with no result and with a pointer result" T-LABEL
   7 -5 $FFFFFFF0 -9 FFI-T-S24 FFI-T-S24!
   FFI-T-S24 FFI-T-KEEP24
   FFI-T-KEPT 7 -5 $FFFFFFF0 -9 FFI-T-H4 T=
   21 22 FFI-T-S16 FFI-T-S16!
   FFI-T-S16 FFI-T-PARK16 {: parked:^ :}
   parked LE:U64@ 21 T=  parked 8 + LE:U64@ 22 T=

   s" a 16-byte struct in and out by value" T-LABEL
   FFI-T-SR-RESET
   31 32 FFI-T-S16 FFI-T-S16!
   FFI-T-S16 FFI-T-SR-DST FFI-T-SWAP16
   FFI-T-SR-DST LE:U64@ 32 T=  FFI-T-SR-DST 8 + LE:U64@ 31 T=
   16 FFI-T-SR-CANARIES

   s" a copied struct argument beside a hidden result" T-LABEL
   FFI-T-SR-RESET
   1 -2 3 -4 FFI-T-S32 FFI-T-S32!
   100 FFI-T-S32 FFI-T-SR-DST FFI-T-ECHO32
   101 98 103 96 FFI-T-SR-DST FFI-T-S32=
   32 FFI-T-SR-CANARIES

   s" nine C arguments beside the destination preserve every spill" T-LABEL
   FFI-T-SR-RESET
   1 2 3 4 5 6 7 8 9 FFI-T-SR-DST FFI-T-RET9
   8 FFI-T-FOLD 9 1 8 FFI-T-SR-DST FFI-T-S32=
   32 FFI-T-SR-CANARIES

   s" a whole-record spill leaves the remaining SysV register for the scalar" T-LABEL
   FFI-T-SR-RESET
   11 -12 FFI-T-S16 FFI-T-S16!
   1 2 3 4 FFI-T-S16 13 FFI-T-SR-DST FFI-T-RETTAIL16
   4 FFI-T-FOLD 11 -12 FFI-T-H2 13 -99 FFI-T-SR-DST FFI-T-S32=
   32 FFI-T-SR-CANARIES ;

\ Sixteen record inputs whose payloads sum, modulo 2^64, to almost nothing.
: FFI-T-SA-WRAP$ ( -- str )
   FFI-T-SRC CODEGEN:RESET
   s" FUNCTION: FFI-T-SA-WRAP hb_none ( " FFI-T-SRC+
   16 0 ?do s" ^u8 " FFI-T-SRC+ loop
   s" -- )" FFI-T-SRC+
   15 0 ?do
      s"  " FFI-T-SRC+ i FFI-T-SRC CODEGEN:APPEND-DECIMAL
      s"  $7FFFFFFFFFFFFFFF STRUCT-ARG" FFI-T-SRC+
   loop
   s"  15 $7FFFFFFFFFFFFF7F STRUCT-ARG ;FUNCTION" FFI-T-SRC+
   FFI-T-SRC CODEGEN:CONTENTS ;

\ A declaration of count inputs, the last a 32-byte record's destination.
: FFI-T-SA-INPUTS$ ( n -- str ) {: count:n :}
   FFI-T-SRC CODEGEN:RESET
   s" FUNCTION: FFI-T-SA-IN" FFI-T-SRC+
   count FFI-T-SRC CODEGEN:APPEND-DECIMAL
   s"  hb_none (" FFI-T-SRC+
   count 1- 0 ?do s"  n" FFI-T-SRC+ loop
   s"  ^u8 -- ) 32 STRUCT-RESULT ;FUNCTION" FFI-T-SRC+
   FFI-T-SRC CODEGEN:CONTENTS ;

\ The record is captured, so stderr carries none.
: FFI-T-SA-ARITY ( [ -- ] str str -- )
   {: h:str p:str :}
   DECL-DIAG:PROSE
   70 TTHROWSQ
   h DECL-DIAG:HAS? TTRUE
   p DECL-DIAG:HAS? TTRUE
   DECL-DIAG:OFF ;

: FFI-T-SA-STAGING ( [ -- ] -- )
   s" error[E-FFI-ARITY]: a struct call stages at most 127 cells of stack inputs and record copies"
   s" = help: pass the large records by address through a C function"
   FFI-T-SA-ARITY ;

: FFI-T-SA-REJECTIONS ( -- )
   s" malformed struct-argument declarations are rejected" T-LABEL
   [: s" 0 8 STRUCT-ARG" evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: a clause outside a FUNCTION: declaration" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- n ) 1 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: the clause names no input of the declaration" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- n ) -1 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: the clause names no input of the declaration" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( n -- n ) 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: the clause names an input that is not ^u8" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- n ) 0 0 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: STRUCT-ARG's byte count is not positive" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- n ) 0 8 STRUCT-ARG 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: a second clause names the same input" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- ) 16 STRUCT-RESULT 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: the clause names STRUCT-RESULT's destination, the last input" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- ) 0 8 STRUCT-ARG 16 STRUCT-RESULT ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: a second clause names the same input" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 n -- n ) 1 VARIADIC 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: a struct call with VARIADIC" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 n -- n ) 0 8 STRUCT-ARG 1 VARIADIC ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: a struct call with VARIADIC" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- r ) 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: STRUCT-ARG with a float result" FFI-T-RECORD
   [: s" FUNCTION: FFI-T-SAX hb_sum8 ( ^u8 -- f32 ) 0 8 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;]
      s" error[E-FFI-SYNTAX]: STRUCT-ARG with a float result" FFI-T-RECORD

   s" struct staging past 127 cells is rejected before publication" T-LABEL
   [: s" FUNCTION: FFI-T-SA-CAP hb_sum128 ( ^u8 -- n ) 0 1017 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;] FFI-T-SA-STAGING
   s" FUNCTION: FFI-T-SA-CAP hb_sum128 ( ^u8 -- n ) 0 1016 STRUCT-ARG ;FUNCTION"
   evaluate-closed
   [: s" FUNCTION: FFI-T-SA-CAP2 hb_none ( n n n n n n n n ^u8 -- n ) 8 1001 STRUCT-ARG ;FUNCTION"
      evaluate-closed ;] FFI-T-SA-STAGING
   s" FUNCTION: FFI-T-SA-CAP2 hb_none ( n n n n n n n n ^u8 -- n ) 8 1000 STRUCT-ARG ;FUNCTION"
   evaluate-closed
   [: s" FUNCTION: FFI-T-SA-CAP6 hb_none ( ^u8 -- n ) 0 $7FFFFFFFFFFFFFFF STRUCT-ARG ;FUNCTION"
      evaluate-closed ;] FFI-T-SA-STAGING
   [: FFI-T-SA-WRAP$ evaluate-closed ;] FFI-T-SA-STAGING
   HB-TARGET-X86-64? HB-TARGET-WINDOWS? 0= and if
      s" a SysV hidden result consumes one integer register" T-LABEL
      s" FUNCTION: FFI-T-SA-HIDDEN hb_none ( n n n n n ^u8 ^u8 -- ) 5 1016 STRUCT-ARG 32 STRUCT-RESULT ;FUNCTION"
      evaluate-closed
      [: s" FUNCTION: FFI-T-SA-HIDDEN2 hb_none ( n n n n n n ^u8 ^u8 -- ) 6 1016 STRUCT-ARG 32 STRUCT-RESULT ;FUNCTION"
         evaluate-closed ;] FFI-T-SA-STAGING
   then
   s" 127 inputs are the limit, a struct destination included" T-LABEL
   127 FFI-T-SA-INPUTS$ evaluate-closed
   [: 128 FFI-T-SA-INPUTS$ evaluate-closed ;]
   s" error[E-FFI-ARITY]: a FUNCTION: declaration has at most 127 inputs, C's limit (C17 5.2.4.1), a str counting two"
   FFI-T-RECORD ;

: FFI-T-STRUCT-ARGS ( -- )
   FFI-T-REGISTER-ARGS
   FFI-T-COPY-ARGS
   FFI-T-RESULT-SHAPES
   FFI-T-SA-REJECTIONS ;

FFI-T-STRUCT-ARGS
