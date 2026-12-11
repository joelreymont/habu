\ A word defined after a caught failed text gets fresh profiler counters and
\ code of its own though it takes the failed text's ordinal, and the failed
\ text's words keep the samples taken before the cut; the child emits JSON as
\ the artifact.

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/engine-candidate.f
require test/pcap-result.f
require src/lib/time.f

package PROF-REWIND-TEST
private

$20000 constant OUT-CAP
$4000 constant ERR-CAP
create OUT OUT-CAP allot
create ERR ERR-CAP allot

: CHILD-ARGV ( -- )
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   s" test/prof-rewind-child.f" PROC-ARGV+ ;

: RUN ( -- )
   T-RESET
   CHILD-ARGV
   ENGINE-CANDIDATE:PATH$ OUT OUT-CAP >LEN ERR ERR-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   s" profiler rewind child exits successfully" T-LABEL  rc 0 T=
   s" a word after a failed text gets fresh counters" T-LABEL
   OUT outu >str s\" \qword\q:\qPROF-TRIM-NEW\q" STR:CONTAINS? TFALSE
   s" prof-row resolves a word a failed text defined" T-LABEL
   OUT outu >str s" PROF-TRIM-NEW" STR:CONTAINS? TTRUE
   s" a failed text's word keeps its deferred samples" T-LABEL
   OUT outu >str s\" \qword\q:\qPROF-LATE-TRIM\q" STR:CONTAINS? TTRUE
   s" a word after a failed text is sampled as itself" T-LABEL
   OUT outu >str s\" \qword\q:\qPROF-RECLAIM-TARGET\q" STR:CONTAINS? TTRUE
   s" that word receives exclusive samples" T-LABEL
   OUT outu >str s\" \qword\q:\qPROF-RECLAIM-TARGET\q,\qexcl\q:0" STR:CONTAINS? TFALSE
   s" a failed text's word that never ran is never charged" T-LABEL
   OUT outu >str s\" \qword\q:\qPROF-RECLAIM-DONOR\q" STR:CONTAINS? TFALSE
   s" profiler child writes no diagnostic" T-LABEL  erru 0 T=
   s" prof-rewind report artifact:" type cr
   OUT outu >str type
   erru 0<> if s" prof-rewind child stderr:" type cr ERR erru >str type then
   T-REPORT
   s" prof-rewind: ok" type cr ;

public
: MAIN ( -- ) RUN ;
;package

PROF-REWIND-TEST:MAIN
