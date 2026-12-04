\ ffi-c-calls.f - FUNCTION: calls against C functions the run builds.
\ Loaded by src/lib/ffi-test.f on macOS and Linux, inside package FFI-TEST.
\ No system function takes nine longs and a double, or returns a narrow
\ integer with the register's high bits set, so the run builds its callees
\ with the system compiler. A spilling callee weighs its inputs by position,
\ so an input read from the wrong register or stack cell fails its case. On
\ Linux a narrow callee returns its long input whole; Apple's ABI has the
\ callee extend it.

require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/codegen.f
require src/lib/test/c-library.f
require src/lib/test/assert.f
require src/lib/ffi-abi.f
require src/lib/le.f

CODEGEN:BUFFER FFI-T-CC-SRC
create FFI-T-CC-SRC-PATH PATH-CAP allot
create FFI-T-CC-LIB-PATH PATH-CAP allot
variable FFI-T-CC-SRC-U
variable FFI-T-CC-LIB-U

: FFI-T-CC-L+ ( str -- )
   FFI-T-CC-SRC CODEGEN:APPEND-STRING
   10 FFI-T-CC-SRC CODEGEN:APPEND-BYTE ;

CODEGEN:BUFFER FFI-T-CC-HB

: FFI-T-CC-C+ ( str -- ) FFI-T-CC-SRC CODEGEN:APPEND-STRING ;
: FFI-T-CC-C# ( n -- ) FFI-T-CC-SRC CODEGEN:APPEND-DECIMAL ;
: FFI-T-CC-H+ ( str -- ) FFI-T-CC-HB CODEGEN:APPEND-STRING ;
: FFI-T-CC-H# ( n -- ) FFI-T-CC-HB CODEGEN:APPEND-DECIMAL ;

127 constant FFI-T-CC-ALL-N
: FFI-T-CC-LONG? ( n -- bool ) 2 mod 1 = ;

: FFI-T-CC-PARAM ( str n -- ) {: type:str i:n :}
   type FFI-T-CC-C+ s"  a" FFI-T-CC-C+ i FFI-T-CC-C# ;

\ Inputs a1..an, each weighed by its position.
: FFI-T-CC-TERM ( n -- ) {: i:n :}
   s"  + " FFI-T-CC-C+ i FFI-T-CC-C# s" *a" FFI-T-CC-C+ i FFI-T-CC-C# ;
: FFI-T-CC-TERMS ( n -- ) 1+ 1 ?do i FFI-T-CC-TERM loop ;

: FFI-T-CC-ALL-C ( -- )
   s" D hb_cc_all(" FFI-T-CC-C+
   FFI-T-CC-ALL-N 1+ 1 ?do
      i 1 > if s" , " FFI-T-CC-C+ then
      i FFI-T-CC-LONG? if s" L" else s" D" then i FFI-T-CC-PARAM
   loop
   s" ) {" FFI-T-CC-L+  s"    return 0" FFI-T-CC-C+
   FFI-T-CC-ALL-N FFI-T-CC-TERMS  s" ; }" FFI-T-CC-L+ ;

\ On AAPCS64 the record's address lands in stack cell 60, the bitmap's second
\ cell; the callee answers -1 for a record off its native stack.
68 constant FFI-T-CC-FAR-N

: FFI-T-CC-FAR-C ( -- )
   s" typedef struct { L x, y, z; } R3;" FFI-T-CC-L+
   s" L hb_cc_far(" FFI-T-CC-C+
   FFI-T-CC-FAR-N 1+ 1 ?do s" L" i FFI-T-CC-PARAM s" , " FFI-T-CC-C+ loop
   s" R3 r) {" FFI-T-CC-L+
   s"    char here; L d = (char *)&r - (char *)&here;" FFI-T-CC-L+
   s"    if (d < -(1L << 20) || d > (1L << 20)) return -1;" FFI-T-CC-L+
   s"    return 0" FFI-T-CC-C+  FFI-T-CC-FAR-N FFI-T-CC-TERMS
   s"  + 69*r.x + 70*r.y + 71*r.z; }" FFI-T-CC-L+ ;

: FFI-T-CC-C ( -- )
   s" typedef long L; typedef double D;" FFI-T-CC-L+
   s" D hb_cc_l9d(L a, L b, L c, L d, L e, L f, L g, L h, L i, D j) {"
   FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j; }"
   FFI-T-CC-L+
   s" D hb_cc_d10(D a, D b, D c, D d, D e, D f, D g, D h, D i, D j) {"
   FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j; }"
   FFI-T-CC-L+
   s" D hb_cc_mix(L a, L b, L c, L d, L e, L f, L g, L h, D i, L j, L k," FFI-T-CC-L+
   s"    D l, D m, D n, D o, D p) {" FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j" FFI-T-CC-L+
   s"       + 11*k + 12*l + 13*m + 14*n + 15*o + 16*p; }" FFI-T-CC-L+
   s" unsigned char hb_cc_u8(L x) { return x; }" FFI-T-CC-L+
   s" unsigned short hb_cc_u16(L x) { return x; }" FFI-T-CC-L+
   s" char hb_cc_char(L x) { return x; }" FFI-T-CC-L+
   s" float hb_cc_f9(float a, float b, float c, float d, float e," FFI-T-CC-L+
   s"    float f, float g, float h, float i) {" FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i; }"
   FFI-T-CC-L+
   s" L hb_cc_l8n(L a, L b, L c, L d, L e, L f, L g, L h," FFI-T-CC-L+
   s"    unsigned char i, unsigned short j, unsigned int k) {" FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h" FFI-T-CC-L+
   s"       + 9*(L)i + 10*(L)j + 11*(L)k; }" FFI-T-CC-L+
   s" L hb_cc_l8i(L a, L b, L c, L d, L e, L f, L g, L h, int i, int j) {"
   FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h" FFI-T-CC-L+
   s"       + 9*(L)i + 10*(L)j; }" FFI-T-CC-L+
   s" #include <stdarg.h>" FFI-T-CC-L+
   s" L hb_cc_l9v(L a, L b, L c, L d, L e, L f, L g, L h, L i, ...) {"
   FFI-T-CC-L+
   s"    va_list ap; va_start(ap, i); L j = va_arg(ap, L); va_end(ap);"
   FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j; }"
   FFI-T-CC-L+
   s" L hb_cc_l9vu(L a, L b, L c, L d, L e, L f, L g, L h, L i, ...) {"
   FFI-T-CC-L+
   s"    va_list ap; va_start(ap, i); int j = va_arg(ap, int); va_end(ap);"
   FFI-T-CC-L+
   s"    return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j; }"
   FFI-T-CC-L+
   FFI-T-CC-ALL-C
   FFI-T-CC-FAR-C ;

: FFI-T-CC-LIB$ ( -- str )
   HB-TARGET-MACOS? if s" libhbccalls.dylib" exit then
   s" libhbccalls.so" ;

: FFI-T-CC-SRC$ ( -- str ) FFI-T-CC-SRC-PATH FFI-T-CC-SRC-U @ >str ;
: FFI-T-CC-LIB-PATH$ ( -- str ) FFI-T-CC-LIB-PATH FFI-T-CC-LIB-U @ >str ;

: FFI-T-CC-BUILD ( -- )
   s" habu-ffi-c-calls" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" hb-c-calls.c" FFI-T-CC-SRC-PATH FS:JOIN-PATH FFI-T-CC-SRC-U !
   dir FFI-T-CC-LIB$ FFI-T-CC-LIB-PATH FS:JOIN-PATH FFI-T-CC-LIB-U !
   FFI-T-CC-SRC CODEGEN:RESET
   FFI-T-CC-C
   FFI-T-CC-SRC$ FFI-T-CC-SRC CODEGEN:CONTENTS FS:WRITE-ALL
   FFI-T-CC-SRC$ FFI-T-CC-LIB-PATH$ C-LIBRARY:BUILD
   FFI-T-CC-LIB-PATH$ FFI:SELECT-LIBRARY ;
FFI-T-CC-BUILD

FUNCTION: FFI-T-CC-L9D hb_cc_l9d ( n n n n n n n n n r -- r ) ;FUNCTION
FUNCTION: FFI-T-CC-D10 hb_cc_d10 ( r r r r r r r r r r -- r ) ;FUNCTION
FUNCTION: FFI-T-CC-MIX hb_cc_mix
   ( n n n n n n n n r n n r r r r r -- r )
;FUNCTION
FUNCTION: FFI-T-CC-U8 hb_cc_u8 ( n -- u8 ) ;FUNCTION
FUNCTION: FFI-T-CC-U16 hb_cc_u16 ( n -- u16 ) ;FUNCTION
FUNCTION: FFI-T-CC-CHAR hb_cc_char ( n -- char ) ;FUNCTION
FUNCTION: FFI-T-CC-F9 hb_cc_f9
   ( f32 f32 f32 f32 f32 f32 f32 f32 f32 -- f32 )
;FUNCTION
FUNCTION: FFI-T-CC-L8N hb_cc_l8n ( n n n n n n n n u8 u16 u32 -- n ) ;FUNCTION
FUNCTION: FFI-T-CC-L8I hb_cc_l8i ( n n n n n n n n i32 i32 -- n ) ;FUNCTION
FUNCTION: FFI-T-CC-L9V hb_cc_l9v ( n n n n n n n n n n -- n )
   9 VARIADIC
;FUNCTION
FUNCTION: FFI-T-CC-L9VU hb_cc_l9vu ( n n n n n n n n n u8 -- n )
   9 VARIADIC
;FUNCTION

\ The input at position p, from 1: a long or a double, distinct and nonzero at
\ every position, so a misplaced input changes the weighted sum. Each double is
\ a multiple of 1/4, so every sum is exact.
: FFI-T-CC-N ( n -- n ) {: p:n :} p p * p * p 9 * - 1+ ;
: FFI-T-CC-R ( n -- r ) s>f 0.75 f* 0.5 f+ ;

: FFI-T-CC-NINE ( -- n n n n n n n n n )
   1 FFI-T-CC-N 2 FFI-T-CC-N 3 FFI-T-CC-N 4 FFI-T-CC-N 5 FFI-T-CC-N
   6 FFI-T-CC-N 7 FFI-T-CC-N 8 FFI-T-CC-N 9 FFI-T-CC-N ;

\ The inputs at positions lo through hi, weighed by position.
: FFI-T-CC-NS ( n n -- n ) {: lo:n hi:n :}
   0 hi 1+ lo ?do i dup FFI-T-CC-N * + loop ;
: FFI-T-CC-RS ( n n -- r ) {: lo:n hi:n :}
   0.0 hi 1+ lo ?do i s>f i FFI-T-CC-R f* f+ loop ;

: FFI-T-CC-LONGS ( -- )
   s" nine longs and a double: the ninth long on the stack" T-LABEL
   FFI-T-CC-NINE 10 FFI-T-CC-R FFI-T-CC-L9D
   1 9 FFI-T-CC-NS s>f 10 10 FFI-T-CC-RS f+ f= T-ASSERT ;

: FFI-T-CC-DOUBLES ( -- )
   s" ten doubles: the ninth and tenth on the stack" T-LABEL
   1 FFI-T-CC-R 2 FFI-T-CC-R 3 FFI-T-CC-R 4 FFI-T-CC-R 5 FFI-T-CC-R
   6 FFI-T-CC-R 7 FFI-T-CC-R 8 FFI-T-CC-R 9 FFI-T-CC-R 10 FFI-T-CC-R
   FFI-T-CC-D10
   1 10 FFI-T-CC-RS f= T-ASSERT ;

: FFI-T-CC-MIXED ( -- )
   s" two longs on the stack between doubles in registers" T-LABEL
   1 FFI-T-CC-N 2 FFI-T-CC-N 3 FFI-T-CC-N 4 FFI-T-CC-N 5 FFI-T-CC-N
   6 FFI-T-CC-N 7 FFI-T-CC-N 8 FFI-T-CC-N 9 FFI-T-CC-R
   10 FFI-T-CC-N 11 FFI-T-CC-N 12 FFI-T-CC-R 13 FFI-T-CC-R
   14 FFI-T-CC-R 15 FFI-T-CC-R 16 FFI-T-CC-R FFI-T-CC-MIX
   1 8 FFI-T-CC-NS 10 11 FFI-T-CC-NS + s>f
   9 9 FFI-T-CC-RS f+ 12 16 FFI-T-CC-RS f+ f= T-ASSERT ;

: FFI-T-CC-ALL-SUM ( -- r )
   0.0 FFI-T-CC-ALL-N 1+ 1 ?do
      i s>f  i FFI-T-CC-LONG? if i FFI-T-CC-N s>f else i FFI-T-CC-R then
      f* f+
   loop ;

: FFI-T-CC-PUSH ( n bool -- ) {: i:n long:bool :}
   s"  " FFI-T-CC-H+ i FFI-T-CC-H#
   long if s"  FFI-T-CC-N" else s"  FFI-T-CC-R" then FFI-T-CC-H+ ;

: FFI-T-CC-ALL$ ( -- str )
   FFI-T-CC-HB CODEGEN:RESET
   s" FUNCTION: FFI-T-CC-I127 hb_cc_all (" FFI-T-CC-H+
   FFI-T-CC-ALL-N 1+ 1 ?do
      i FFI-T-CC-LONG? if s"  n" else s"  r" then FFI-T-CC-H+
   loop
   s"  -- r ) ;FUNCTION" FFI-T-CC-H+
   FFI-T-CC-ALL-N 1+ 1 ?do i i FFI-T-CC-LONG? FFI-T-CC-PUSH loop
   s"  FFI-T-CC-I127 FFI-T-CC-ALL-SUM f= T-ASSERT" FFI-T-CC-H+
   FFI-T-CC-HB CODEGEN:CONTENTS ;

: FFI-T-CC-ALL ( -- )
   s" 127 inputs: longs and doubles both past their registers" T-LABEL
   FFI-T-CC-ALL$ evaluate-closed ;

create FFI-T-CC-REC 24 allot

: FFI-T-CC-FAR-SUM ( -- n )
   1 FFI-T-CC-FAR-N FFI-T-CC-NS  69 101 * +  70 -202 * +  71 303 * + ;

: FFI-T-CC-FAR$ ( -- str )
   FFI-T-CC-HB CODEGEN:RESET
   s" FUNCTION: FFI-T-CC-RFAR hb_cc_far (" FFI-T-CC-H+
   FFI-T-CC-FAR-N 0 ?do s"  n" FFI-T-CC-H+ loop
   s"  ^u8 -- n ) " FFI-T-CC-H+  FFI-T-CC-FAR-N FFI-T-CC-H#
   s"  24 STRUCT-ARG ;FUNCTION" FFI-T-CC-H+
   FFI-T-CC-FAR-N 1+ 1 ?do i true FFI-T-CC-PUSH loop
   s"  FFI-T-CC-REC FFI-T-CC-RFAR FFI-T-CC-FAR-SUM T=" FFI-T-CC-H+
   FFI-T-CC-HB CODEGEN:CONTENTS ;

: FFI-T-CC-FAR ( -- )
   s" a record after 68 longs reads the record" T-LABEL
   101 FFI-T-CC-REC LE:U64!  -202 FFI-T-CC-REC 8 + LE:U64!
   303 FFI-T-CC-REC 16 + LE:U64!
   FFI-T-CC-FAR$ evaluate-closed ;

: FFI-T-CC-NARROW ( -- )
   s" a u8 result reads its 8 bits" T-LABEL
   $1FF FFI-T-CC-U8 $FF T=
   s" a u16 result reads its 16 bits" T-LABEL
   $1FFFF FFI-T-CC-U16 $FFFF T=
   s" a char result reads its 8 bits" T-LABEL
   $1FF FFI-T-CC-CHAR $FF T= ;

\ Each narrow input sets its type's top bit, so a store of too few bytes fails.
$A5 constant FFI-T-CC-U8-IN
$B7C6 constant FFI-T-CC-U16-IN
$D9E8F7A6 constant FFI-T-CC-U32-IN

: FFI-T-CC-FLOATS ( -- )
   s" nine floats: the ninth on the stack" T-LABEL
   1 FFI-T-CC-R 2 FFI-T-CC-R 3 FFI-T-CC-R 4 FFI-T-CC-R 5 FFI-T-CC-R
   6 FFI-T-CC-R 7 FFI-T-CC-R 8 FFI-T-CC-R 9 FFI-T-CC-R
   FFI-T-CC-F9
   1 9 FFI-T-CC-RS f= T-ASSERT ;

: FFI-T-CC-NARROW-STACK ( -- )
   s" eight longs, then a u8, a u16 and a u32 on the stack" T-LABEL
   1 FFI-T-CC-N 2 FFI-T-CC-N 3 FFI-T-CC-N 4 FFI-T-CC-N 5 FFI-T-CC-N
   6 FFI-T-CC-N 7 FFI-T-CC-N 8 FFI-T-CC-N
   FFI-T-CC-U8-IN FFI-T-CC-U16-IN FFI-T-CC-U32-IN FFI-T-CC-L8N
   1 8 FFI-T-CC-NS  FFI-T-CC-U8-IN 9 * +
   FFI-T-CC-U16-IN 10 * +  FFI-T-CC-U32-IN 11 * + T= ;

\ Apple packs the two ints in one stack cell and Linux gives each its own.
: FFI-T-CC-INT-STACK ( -- )
   s" eight longs, then two negative ints on the stack" T-LABEL
   1 FFI-T-CC-N 2 FFI-T-CC-N 3 FFI-T-CC-N 4 FFI-T-CC-N 5 FFI-T-CC-N
   6 FFI-T-CC-N 7 FFI-T-CC-N 8 FFI-T-CC-N
   -15450 -29154 FFI-T-CC-L8I
   1 8 FFI-T-CC-NS  -15450 9 * +  -29154 10 * + T= ;

\ L9V with -1 leaves $FF bytes in the variadic slot, so a u8 stored in fewer
\ than an int's 4 bytes reads them as a negative int.
: FFI-T-CC-VARIADIC ( -- )
   s" nine fixed longs, then a variadic long on the stack" T-LABEL
   FFI-T-CC-NINE 10 FFI-T-CC-N FFI-T-CC-L9V
   1 10 FFI-T-CC-NS T=
   s" a variadic u8 on the stack writes its whole slot" T-LABEL
   FFI-T-CC-NINE -1 FFI-T-CC-L9V drop
   FFI-T-CC-NINE FFI-T-CC-U8-IN FFI-T-CC-L9VU
   1 9 FFI-T-CC-NS  FFI-T-CC-U8-IN 10 * + T= ;

FFI-T-CC-LONGS
FFI-T-CC-DOUBLES
FFI-T-CC-FLOATS
FFI-T-CC-NARROW-STACK
FFI-T-CC-INT-STACK
FFI-T-CC-VARIADIC
FFI-T-CC-MIXED
FFI-T-CC-ALL
FFI-T-CC-FAR
FFI-T-CC-NARROW
