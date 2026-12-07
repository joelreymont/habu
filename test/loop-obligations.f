\ Loads test/loop-obligations-subject.f on the engine under test at its default
\ tier, through the normal load path.
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/test/subject-report.f
require src/lib/time.f

package LOOP-OBLIGATIONS-TEST

$4000 constant IO-CAP
create OUT IO-CAP allot
create ERR IO-CAP allot

: CASES ( -- )
   s" loop obligations through the load path" T-LABEL
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/loop-obligations-subject.f" PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N {: outu:len erru:len rc:n :}
   s" test/loop-obligations-subject.f" OUT outu LEN>N >str ERR erru LEN>N >str rc SUBJECT:RC-TIMED-OUT
   OUT outu LEN>N >str S\" loop-runtime: ok\n" STR:= 0= rc 0 <> or if
      ERR erru LEN>N >str type cr
   then
   rc 0 T=
   OUT outu LEN>N >str S\" loop-runtime: ok\n" T$=
   \ The subject asserts each exact catch code; the load path must also diagnose.
   erru LEN>N 0 > TTRUE ;

: RUN ( -- )
   T-RESET
   CASES
   T-REPORT ;

RUN
;package
