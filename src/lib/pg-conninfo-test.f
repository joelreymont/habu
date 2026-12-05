\ pg-conninfo-test.f - PG:CONNINFO-EACH reads a conninfo as libpq parses it:
\ quoting, escapes, spacing, a repeated keyword, a URI and a rejection.
\ Parsing connects to nothing, so no server runs.
\ Run: bin/hb --load src/lib/pg-conninfo-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/pg.f
require src/lib/test/assert.f

package PG-CONNINFO-TEST
private

\ One pair as `[keyword=value]`.
: PAIR+ ( ^VEC:vector<u8> str str -- ^VEC:vector<u8> )
   {: v:^ key:str val:str :}
   s" [" v VEC:APPEND  key v VEC:APPEND
   s" =" v VEC:APPEND  val v VEC:APPEND
   s" ]" v VEC:APPEND  v ;

\ The pairs PG:CONNINFO-EACH gives for text, in its order.
: PAIRS ( str -- ^VEC:vector<u8> )
   {: text:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES
   text [: PAIR+ ;] PG:CONNINFO-EACH ;

: READS ( str str -- )
   {: text:str want:str :}
   text T-LABEL
   text PAIRS {: v:^ :}
   v VEC:BYTES want T$=
   v VEC:DELETE ;

: SKIP ( n str str -- n )
   {: k:n key:str val:str :}
   k ;

: CASES ( -- )
   s" host = 'a \'b'  port=1 dbname=d port =2"
   s" [dbname=d][host=a 'b][port=2]" READS
   s" postgresql://h:5433/d"
   s" [dbname=d][host=h][port=5433]" READS
   s" a conninfo libpq cannot parse throws E-CONNECT" T-LABEL
   [: 0 s" password=SECRETPW host" [: SKIP ;] PG:CONNINFO-EACH
      drop ;]
   PG:E-CONNECT TTHROWSQ ;

public

: RUN ( -- )
   T-RESET CASES ;

;package

PG-CONNINFO-TEST:RUN
T-REPORT
