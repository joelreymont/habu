\ The C2 writer admits only the public runtime entries.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/c2-memory.f
require src/habu/xref.f

package C2-MEMORY-SHADOW
public
: WITH-MUT ( n -- n ) ;
: WITH-READ ( n -- n ) ;
;package

package C2-MEMORY-ALIAS
public
EXPORT C2-MEM:WITH-MUT
EXPORT C2-MEM:WITH-READ
;package

package C2-MEMORY-NATIVE-BOUNDARY
private

: ENTRY ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" c2-memory-native-boundary: missing entry" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

public

: RUN ( -- )
   T-RESET
   s" the real owner entry has kind 3" T-LABEL
   s" C2-MEM:WITH-MUT" ENTRY scope-kind? 3 T=
   s" the real shared loan entry has kind 2" T-LABEL
   s" C2-MEM:WITH-READ" ENTRY scope-kind? 2 T=
   s" the real exclusive loan entry has kind 4" T-LABEL
   s" C2-MEM:WITH-MUT-LOAN" ENTRY scope-kind? 4 T=
   s" the real initialized entry has kind 5" T-LABEL
   s" C2-MEM:WITH-INIT" ENTRY scope-kind? 5 T=
   s" another package's same-spelled words have no authority" T-LABEL
   s" C2-MEMORY-SHADOW:WITH-MUT" ENTRY scope-kind? 0 T=
   s" C2-MEMORY-SHADOW:WITH-READ" ENTRY scope-kind? 0 T=
   s" an alias of the exact code entry retains its authority" T-LABEL
   s" C2-MEMORY-ALIAS:WITH-MUT" ENTRY scope-kind? 3 T=
   s" C2-MEMORY-ALIAS:WITH-READ" ENTRY scope-kind? 2 T=
   s" checked compilation cannot tick a scoped entry" T-LABEL
   s" : C2-NATIVE-TICK ( -- ) ['] C2-MEM:WITH-MUT drop ;" 70 SUBJECT:EXITED? TTRUE
   s" : C2-NATIVE-READ-TICK ( -- ) ['] C2-MEM:WITH-READ drop ;" 70 SUBJECT:EXITED? TTRUE
   s" interpretation cannot tick a scoped entry" T-LABEL
   s" ' C2-MEM:WITH-MUT drop" 70 SUBJECT:EXITED? TTRUE
   s" ' C2-MEM:WITH-READ drop" 70 SUBJECT:EXITED? TTRUE
   s" a TRUSTED: body cannot tick a scoped entry" T-LABEL
   s" TRUSTED: C2-NATIVE-RAW-TICK ( -- ) ['] C2-MEM:WITH-MUT drop ;" 70 SUBJECT:EXITED? TTRUE
   s" TRUSTED: C2-NATIVE-RAW-READ-TICK ( -- ) ['] C2-MEM:WITH-READ drop ;" 70 SUBJECT:EXITED? TTRUE
   T-REPORT
   s" c2-memory-native-boundary: ok" type cr ;

;package

C2-MEMORY-NATIVE-BOUNDARY:RUN
