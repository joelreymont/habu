\ runtime-test.f - src/lib/sparql/runtime.sql against a live PostgreSQL server.
\ test/db/pg-cluster.f runs this file in the run's database on the host's
\ server, with that database's conninfo as its one script argument (`bin/hb
\ --load test/db/pg-cluster.f`). The file loads the runtime, then
\ test/sparql/runtime-test.sql, whose blocks raise on a wrong answer; a raised
\ exception fails the file. sparql.iri then answers each case of
\ test/sparql/iri-cases.f. Loaded without the argument, the file dies naming
\ the harness.

require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/vector.f
require test/sparql/server.f
require test/sparql/iri-cases.f

package SPARQL-RUNTIME-TEST
private

\ The statement answering t and sparql.iri's value of $1 under the base,
\ NULL for an empty one, or f for no IRI; the base holds no quote.
: IRI-SQL ( str ^ALLOC:allocator -- str )
   {: base:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s" SELECT coalesce('t' || (r->>'value'),'f') FROM (SELECT "
      out VEC:APPEND
   s" sparql.iri(1048576," out VEC:APPEND
   s" sparql.term($1)," out VEC:APPEND
   base STR:LEN 0= if
      s" NULL" out VEC:APPEND
   else
      s" '" out VEC:APPEND  base out VEC:APPEND  s" '" out VEC:APPEND
   then
   s" ) r) v" out VEC:APPEND out VEC:BYTES ;

\ IRI-SQL's answer for the case.
: ANSWER ( str bool ^ARENA:arena -- str )
   {: want:str ok:bool a:^ :}
   a SPARQL-TEST:TEXT-VEC {: out:^ :}
   ok if s" t" out VEC:APPEND want out VEC:APPEND
   else s" f" out VEC:APPEND then out SPARQL-TEST:$ ;

: CASE-ANSWERS ( str str bool str ^ARENA:arena -- )
   {: ref:str want:str ok:bool sql:str a:^ :}
   ref T-LABEL  a SPARQL-TEST:TEXT-VEC {: out:^ :}
   sql ref out SPARQL-TEST:RUN-TEXT TTRUE
   out SPARQL-TEST:$  want ok a ANSWER T$= ;

: CASES ( ^ARENA:arena -- )
   {: a:^ :}
   IRI-CASES:RFC-BASE a ARENA:ALLOCATOR IRI-SQL {: based:str :}
   s" " a ARENA:ALLOCATOR IRI-SQL {: unbased:str :}
   [: based a CASE-ANSWERS ;] IRI-CASES:BASED
   [: unbased a CASE-ANSWERS ;] IRI-CASES:UNBASED ;

: SESSION ( -- )
   s" src/lib/sparql/runtime.sql" SPARQL-TEST:RUN-SQL
   s" test/sparql/runtime-test.sql" SPARQL-TEST:RUN-SQL
   [: CASES ;] ARENA:WITH ;

T-RESET
s" runtime-test" ' SESSION SPARQL-TEST:MAIN
T-REPORT

;package
