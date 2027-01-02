\ prof-count.f - a child defines over 131,072 words, runs the last under the
\ profiler, and its report names that word.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/subject.f

package PROF-COUNT-TEST

: PROGRAM$ ( -- str )
   s\" require src/lib/fmt.f\nrequire src/habu/profiler.f\n: DEFINE ( n -- ) SB-RESET s\q : WORD\q SB-APPEND FMT:SB-INT s\q  ;\q SB-APPEND SB$ evaluate-closed ;\n: DEFINE-ALL ( -- ) 131072 0 ?do i DEFINE loop ;\nDEFINE-ALL\n: LAST-SPIN ( -- ) 100000000 0 ?do i drop loop ;\n0 prof-on LAST-SPIN prof-off prof-json\n" ;

public

: RUN ( -- )
   T-RESET
   s" a program of over 131,072 definitions profiles" T-LABEL
   PROGRAM$ EXIT-STATUS:SUCCESS SUBJECT:EXITED? TTRUE
   s" the report names the word defined last" T-LABEL
   SUBJECT:OUT$ s\" {\qword\q:\qLAST-SPIN\q,\qexcl\q:" STR:CONTAINS? TTRUE
   T-REPORT ;

;package

PROF-COUNT-TEST:RUN
