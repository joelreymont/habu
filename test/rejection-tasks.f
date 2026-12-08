\ The race of test/rejection-tasks-race.f runs in a child, so its stdout is
\ checked: a record whose bytes went to stdout was built in another thread's
\ state.
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package REJECTION-TASKS-TEST
public

: RUN ( -- )
   T-RESET
   s\" require test/rejection-tasks-race.f\nREJECTION-TASKS-TEST:RACE"
   {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc 0
   s" four tasks building rejection records at once exit 0" T-LABEL
   T-ENDING-EXITED=
   s" each task caught its own whole record every round, and stdout holds only the results" T-LABEL
   out
   S\" A ok\nB ok\nC ok\nD ok\n"
   T$=
   s" no record reached stderr" T-LABEL
   err STR:LEN 0 T=
   T-REPORT ;
;package

REJECTION-TASKS-TEST:RUN
