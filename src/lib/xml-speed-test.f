\ xml-speed-test.f - a sheet's plain rows, read through INIT-INPUT by NEXT
\ alone, take at most ROW-COST instructions a byte. A host without a CPU PMU
\ checks only that they are read.
\ Run: bin/hb --load src/lib/xml-speed-test.f

HB-TARGET-LINUX? ?TARGET
require src/lib/arena.f
require src/lib/heap.f
require src/lib/perf.f
require src/lib/span.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/vector.f
require src/lib/xml.f
require src/lib/xml/read.f
require src/lib/xml/state.f

package XML-SPEED-TEST
2000 constant ROWS
\ One and a half times what the reader takes.
150 constant ROW-COST
TYPED-VARIABLE READER XML:cursor
TYPED-VARIABLE SHEET ^VEC:vector<u8>
variable TAKEN
variable NO-CTX
variable SPENT

: ROWS-WRITE ( -- )
   s" <sheetData>" SHEET @ VEC:APPEND
   ROWS 0 ?do
      s\" <row r=\q7\q spans=\q1:2\q><c r=\qA7\q s=\q3\q/><c r=\qB7\q s=\q3\q/></row>"
      SHEET @ VEC:APPEND
   loop
   s" </sheetData>" SHEET @ VEC:APPEND ;

: FILL ( ^n SPAN:span<u8> -- n )
   {: ctx:^ room :}
   SHEET @ VEC:BYTES {: doc:str :}
   doc STR:LEN TAKEN @ - room SPAN:LEN min {: size:n :}
   doc STR:DATA TAKEN @ + size >str room SPAN:COPY
   size TAKEN +!
   size ;

: READ-ROWS ( -- )
   0 TAKEN !
   READER HEAP:ALLOCATOR NO-CTX [: FILL ;] XML:INIT-INPUT
   begin XML:NEXT XML-KIND:EOF XML-KIND:EQ until
   XML:CLOSE ;

: COST ( -- n )
   [: [: READ-ROWS ;] PERF:INSTRUCTIONS ;] ARENA:WITH SHEET @ VEC:COUNT / ;

\ COST in SPENT; false on a host without a CPU PMU.
: COUNTED? ( -- bool )
   [: COST SPENT ! ;] catch {: code:n :}
   code PERF:E-PMU = if false exit then
   code 0<> if code throw then true ;

: CHEAP ( n -- ) {: cost:n :}
   cost ROW-COST <= 0= if s" instructions a byte: " type cost . cr then
   cost ROW-COST <= TTRUE ;

public
: MAIN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SHEET !
   ROWS-WRITE
   s" a plain row's bytes" T-LABEL
   COUNTED? if SPENT @ CHEAP else READ-ROWS TAKEN @ SHEET @ VEC:COUNT T= then
   SHEET @ VEC:DELETE
   T-REPORT s" xml-speed-test: ok" type cr ;
;package

XML-SPEED-TEST:MAIN
