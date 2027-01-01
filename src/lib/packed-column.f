\ Frame-of-reference numeric column, for a bounded independently readable
\ range of records. Values are signed cells; their unsigned delta from the
\ signed minimum remains exact even across the full signed range.
require src/lib/packed-array.f
require src/lib/le.f
require src/lib/string.f

package PACKED-COLUMN
public
-113943 s" packed numeric column is inconsistent" ERROR:CODE E-COLUMN
9 constant HEADER-BYTES
private
: NEED ( bool -- ) 0= if E-COLUMN throw then ;
: MINMAX ( ^n n -- n n ) {: input:^n count:n :}
   count 0 >= NEED
   count 0= if 0 0 exit then
   input @ input @ count 1 ?do {: lo:n hi:n :}
      input i cells + @ {: value:n :} lo value min hi value max
   loop ;
public
: SIZE ( ^n n -- n ) {: input:^n count:n :}
   input count MINMAX swap - PACKED-ARRAY:WIDTH count swap PACKED-ARRAY:BYTES HEADER-BYTES + ;
\ The caller supplies distinct input cells and output bytes. PACK stores
\ the exact minimum and width once; no decoded array is needed to read.
: PACK ( ^n n str -- n ) {: input:^n count:n output:str :}
   input count MINMAX {: lo:n hi:n :}
   hi lo - PACKED-ARRAY:WIDTH {: width:n :}
   count width PACKED-ARRAY:BYTES {: payload:n :}
   HEADER-BYTES payload + output STR:LEN <= NEED
   lo output STR:DATA LE:U64!
   width >U8 output STR:DATA 8 + c!
   output STR:DATA HEADER-BYTES + payload >str {: lanes:str :}
   payload 0 ?do 0 lanes STR:DATA i + c! loop
   count 0 ?do input i cells + @ lo - i width lanes PACKED-ARRAY:PUT loop
   HEADER-BYTES payload + ;
private
: LAYOUT ( n str -- n n str ) {: count:n input:str :}
   count 0 >= input STR:LEN HEADER-BYTES >= and NEED
   input STR:DATA 8 + c@ {: width:n :}
   width 64 <= NEED
   count width PACKED-ARRAY:BYTES {: payload:n :}
   input STR:LEN HEADER-BYTES payload + = NEED
   input STR:DATA LE:U64@ width input STR:DATA HEADER-BYTES + payload >str ;
public
: AT ( n n str -- n ) {: row:n count:n input:str :}
   row 0 >= row count < and NEED
   count input LAYOUT {: base:n width:n lanes:str :}
   row width lanes PACKED-ARRAY:AT base + ;
: VERIFY ( n str -- ) {: count:n input:str :}
   count input LAYOUT {: base:n width:n lanes:str :}
   count 0= if base 0= width 0= and NEED exit then
   0 count 0 ?do
      i width lanes PACKED-ARRAY:AT {: delta:n :}
      delta base + base >= NEED
      delta or
   loop PACKED-ARRAY:WIDTH width = NEED
   0 count 0 ?do i width lanes PACKED-ARRAY:AT 0= if 1+ then loop 0 > NEED
   ;
;package
