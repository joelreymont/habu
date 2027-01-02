\ checker-growth-test.f - a definition or a declaration costs the checker what
\ its own types hold, whatever other types are declared: counted in instructions.
\ Run: bin/hb --load test/checker-growth-test.f

HB-TARGET-LINUX? ?TARGET
require src/lib/adt/option.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/c2-memory.f
require src/lib/fmt.f
require src/lib/perf.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/test/assert.f

package CHECKER-GROWTH-TEST

100 constant RECORDS
100 constant FIELDS
300 constant ENUMS
2000 constant TAGS
1 62 lshift constant NO-COST
variable MADE                           \ definitions and declarations named so far
variable LEAST
variable MOST

: N+ ( n ^VEC:vector<u8> -- ) {: n:n out:^ :} n FMT:INT$ out VEC:APPEND ;

: TEXT ( ^ARENA:arena -- ^VEC:vector<u8> ) ARENA:ALLOCATOR VEC:NEW-BYTES ;

: RUN ( ^VEC:vector<u8> -- ) VEC:BYTES evaluate-closed ;

\ STRUCTURE cg-rec<k>, FIELDS numbers.
: RECORD ( n ^ARENA:arena -- ) {: k:n a:^ :}
   a TEXT {: out:^ :}
   s" STRUCTURE cg-rec" out VEC:APPEND  k out N+
   FIELDS 0 ?do s"  FIELD f" out VEC:APPEND  i out N+  s"  n" out VEC:APPEND loop
   s"  ;STRUCTURE" out VEC:APPEND
   out RUN ;

\ ENUM cg-opt<k>, of option's own shape.
: ENUMERATION ( n ^ARENA:arena -- ) {: k:n a:^ :}
   a TEXT {: out:^ :}
   s" ENUM cg-opt" out VEC:APPEND  k out N+
   s" <a> VARIANT none ;VARIANT VARIANT some FIELD value a ;VARIANT ;ENUM" out VEC:APPEND
   out RUN ;

\ Defines a word with the type `type` in and out.
: DEFINE ( str str ^ARENA:arena -- ) {: type:str body:str a:^ :}
   a TEXT {: out:^ :}
   s" : CG-USE" out VEC:APPEND  MADE @ out N+  1 MADE +!
   s"  ( " out VEC:APPEND  type out VEC:APPEND  s"  -- " out VEC:APPEND  type out VEC:APPEND
   s"  ) " out VEC:APPEND  body out VEC:APPEND  s"  ;" out VEC:APPEND
   out RUN ;

\ Instructions of a run of q: the least of three, as a table may grow in one; 0
\ on a host without a CPU PMU, where it runs all the same.
: LEAST-COST ( [ -- ] ^ARENA:arena -- n ) {: q a:^ :}
   q execute
   [: NO-COST 3 0 ?do a q PERF:INSTRUCTIONS min loop ;] catch {: code:n :}
   code PERF:E-PMU = if drop 0 exit then
   code 0<> if code throw then ;

: COST ( str str ^ARENA:arena -- n ) {: type:str body:str a:^ :}
   [: type body a DEFINE ;] a LEAST-COST ;

\ ENUM cg-tag<k>, which has a layout record.
: TAGGED ( ^ARENA:arena -- ) {: a:^ :}
   a TEXT {: out:^ :}
   s" ENUM cg-tag" out VEC:APPEND  MADE @ out N+  1 MADE +!
   s"  POLICY packed-tag VARIANT dark ;VARIANT VARIANT light ;VARIANT ;ENUM" out VEC:APPEND
   out RUN ;

: TAGGED-COST ( ^ARENA:arena -- n ) {: a:^ :} [: a TAGGED ;] a LEAST-COST ;

\ STRUCTURE cg-init<k>, whose generated words each ask which type they are of.
: INITIALIZED ( ^ARENA:arena -- ) {: a:^ :}
   a TEXT {: out:^ :}
   s" STRUCTURE cg-init" out VEC:APPEND  MADE @ out N+  1 MADE +!
   s"  DERIVE init FIELD left n FIELD right n ;STRUCTURE" out VEC:APPEND
   out RUN ;

: INITIALIZED-COST ( ^ARENA:arena -- n ) {: a:^ :} [: a INITIALIZED ;] a LEAST-COST ;

\ ENUM result, public in package cg-pkg<k>.
: PACKAGED ( ^ARENA:arena -- ) {: a:^ :}
   a TEXT {: out:^ :}
   s" package cg-pkg" out VEC:APPEND  MADE @ out N+  1 MADE +!
   s"  public ENUM result VARIANT yes ;VARIANT VARIANT no ;VARIANT ;ENUM ;package" out VEC:APPEND
   out RUN ;

: PACKAGED-COST ( ^ARENA:arena -- n ) {: a:^ :} [: a PACKAGED ;] a LEAST-COST ;

\ SUMTYPE cg-sum<k>, whose name no variant in scope may have.
: SUMMED ( ^ARENA:arena -- ) {: a:^ :}
   a TEXT {: out:^ :}
   s" SUMTYPE cg-sum" out VEC:APPEND  MADE @ out N+  1 MADE +!
   s"  VARIANT left n ;VARIANT VARIANT right ;VARIANT ;SUMTYPE" out VEC:APPEND
   out RUN ;

: SUMMED-COST ( ^ARENA:arena -- n ) {: a:^ :} [: a SUMMED ;] a LEAST-COST ;

: USE-COST ( str ^ARENA:arena -- n ) {: type:str a:^ :} type s" dup drop" a COST ;

: LOAN-COST ( str ^ARENA:arena -- n ) {: record:str a:^ :}
   a TEXT {: out:^ :}
   s" mut-view<p,i,a,init<k," out VEC:APPEND  record out VEC:APPEND  s" >>" out VEC:APPEND
   out VEC:BYTES s" [: ;] C2-MEM:WITH-FIELD left" a COST ;

: OPT-TYPE ( n ^ARENA:arena -- str ) {: k:n a:^ :}
   a TEXT {: out:^ :}
   s" cg-opt" out VEC:APPEND  k out N+  s" <str>" out VEC:APPEND  out VEC:BYTES ;

\ Whether more is at most a tenth above some.
: NEAR? ( n n -- bool ) {: some:n more:n :}
   more 10 * some 11 * <= {: held:bool :}
   held 0= if s" instructions: " type some . more . cr then held ;

: LIKE-COSTS ( ^ARENA:arena -- ) {: a:^ :}
   NO-COST LEAST !  0 MOST !
   ENUMS 0 ?do
      i a OPT-TYPE a USE-COST {: cost:n :}
      LEAST @ cost min LEAST !  MOST @ cost max MOST !
   loop ;

: GROWTH ( ^ARENA:arena -- ) {: a:^ :}
   s" STRUCTURE cg-first DERIVE init FIELD left n FIELD right n ;STRUCTURE" evaluate-closed
   s" option<str>" a USE-COST {: use:n :}
   s" cg-first" a LOAN-COST {: loan:n :}
   a TAGGED-COST {: tagged:n :}
   a INITIALIZED-COST {: initialized:n :}
   a PACKAGED-COST {: packaged:n :}
   a SUMMED-COST {: summed:n :}
   ENUMS 0 ?do i a ENUMERATION loop
   RECORDS 0 ?do i a RECORD loop
   s" STRUCTURE cg-last DERIVE init FIELD left n FIELD right n ;STRUCTURE" evaluate-closed
   s" a use of a type costs what it did before others were declared" T-LABEL
   use  s" option<str>" a USE-COST  NEAR? TTRUE
   s" and the same whichever of many like types it uses" T-LABEL
   a LIKE-COSTS  LEAST @ MOST @ NEAR? TTRUE
   s" a field's loan costs the same in the first record and the last" T-LABEL
   loan  s" cg-last" a LOAN-COST  NEAR? TTRUE
   TAGS 0 ?do a TAGGED loop
   s" the last of many declarations costs what the first did" T-LABEL
   tagged  a TAGGED-COST  NEAR? TTRUE
   s" and one of another shape what it did before them" T-LABEL
   initialized  a INITIALIZED-COST  NEAR? TTRUE
   s" and a SUMTYPE, which asks for a variant of its name" T-LABEL
   summed  a SUMMED-COST  NEAR? TTRUE
   TAGS 0 ?do a PACKAGED loop
   s" a type costs the same however many packages have one of its name" T-LABEL
   packaged  a PACKAGED-COST  NEAR? TTRUE ;

public

: MAIN ( -- )
   T-RESET
   [: GROWTH ;] ARENA:WITH
   T-REPORT ;

;package

CHECKER-GROWTH-TEST:MAIN
