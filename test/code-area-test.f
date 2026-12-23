\ code-area-test.f - builds a stripped program, since only its own boot stores the
\ code bounds there: it maps no code region, so CODE:START and CODE:END answer its CP.
require test/gate-common.f
require src/lib/engine-candidate.f
require src/lib/test/runner.f
require src/lib/fs.f

package CODE-AREA-TEST
private

create SUBJECT PATH-CAP allot
create IMAGE PATH-CAP allot
variable SUBJECT-U
variable IMAGE-U

: SUBJECT$ ( -- str ) SUBJECT SUBJECT-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: SRC$ ( -- str )
   S\" : MAIN ( -- ) CODE:START cp@ =  CODE:END cp@ =  and if 1 else 0 then . ;\n" ;

: STRIPPED ( -- )
   SUBJECT$ SRC$ FS:WRITE-ALL
   GE-HB-RESET
   ENGINE-CANDIDATE:PATH$ GE-ARGV+
   s" --load" GE-ARG+ s" tools/hb-build.f" GE-ARG+
   s" --" GE-ARG+ SUBJECT$ GE-ARG+
   s" -o" GE-ARG+ IMAGE$ GE-ARG+
   ENGINE-CANDIDATE:PATH$ GE-RUN-ENV
   s" stripped program build" GE-EXPECT-OK
   GE-HB-RESET
   IMAGE$ GE-ARGV+
   IMAGE$ GE-RUN-ENV
   S\" 1\n" s" a stripped program's code bounds are its CP" GE-EXPECT-OUT
   0 s" a stripped program's code bounds" GE-EXPECT-RC
   s" PASS: a stripped program's code bounds are its CP" type cr ;

: BODY ( -- )
   s" code-area" GT-START
   s" subject.f" SUBJECT GT-PATH SUBJECT-U !
   s" program" IMAGE GT-PATH IMAGE-U !
   STRIPPED ;

public
: RUN ( -- ) [: BODY ;] [: GT-CLEANUP ;] finally ;

;package

CODE-AREA-TEST:RUN
