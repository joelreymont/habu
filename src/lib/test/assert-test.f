\ assert-test.f - focused tests for src/lib/test/assert.f.
\ Run: bin/hb --load src/lib/test/assert-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/record.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-argv.f
require src/lib/test/runner.f
require src/lib/task.f
require src/lib/test/wait.f
require src/core/exit-status.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f
require src/lib/reason.f

TASK:MIN-STACK TASK:TASK TAT-COUNT-A
TASK:MIN-STACK TASK:TASK TAT-COUNT-B
200000 constant TAT-COUNT-EACH
variable TAT-COUNT-READY

\ Failure output has shared formatting state, so workers exercise its counter
\ directly while passing assertions exercise the public assertion path.
: TAT-COUNT-WORK ( -- )
   1 TAT-COUNT-READY atomic-add drop
   [: TAT-COUNT-READY atomic@ 1 > ;] TEST-WAIT:POLL
   TAT-COUNT-EACH 0 ?do
      true T-ASSERT
      T-FAIL+
   loop
   0 TASK:RETURN ;

: TAT-COUNT-JOIN ( ^n -- )
   TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF throw ENDOF
   ;MATCH ;

: TAT-COUNT-CONCURRENT ( -- )
   T-RESET
   0 TAT-COUNT-READY !
   ['] TAT-COUNT-WORK TAT-COUNT-A TASK:ACTIVATE
   ['] TAT-COUNT-WORK TAT-COUNT-B TASK:ACTIVATE
   TAT-COUNT-A TAT-COUNT-JOIN
   TAT-COUNT-B TAT-COUNT-JOIN
   T-FAILURES TAT-COUNT-EACH 2 * <> if
      s" assert-test: concurrent failure count" EXIT-STATUS:FAILURE die then
   T-CASES TAT-COUNT-EACH 2 * <> if
      s" assert-test: concurrent case count" EXIT-STATUS:FAILURE die then
   T-RESET ;

: TT-THROW-5 ( -- )
   5 throw ;

\ A deadline is no verdict: a throw check that wants another code lets
\ E-PROC-TIMEOUT go uncaught and counts nothing; a check that wants the
\ deadline still catches it.
: TT-THROW-DEADLINE ( -- )
   E-PROC-TIMEOUT throw ;

: TT-DEADLINE-WANT-OTHER ( -- )
   [: TT-THROW-DEADLINE ;] E-PROC-STDOUT-CAPACITY TTHROWSQ ;

: TT-DEADLINE-PASSES ( -- )
   [: TT-DEADLINE-WANT-OTHER ;] catch E-PROC-TIMEOUT T= ;

\ A throw check run inside the xt of another keeps each expected code
\ with its own call.
: TT-INNER-WANTS-5 ( -- )
   [: TT-THROW-5 ;] 5 TTHROWSQ ;

: TT-NESTED-THEN-7 ( -- )
   TT-INNER-WANTS-5 7 throw ;

: TT-NESTED-THEN-5 ( -- )
   TT-INNER-WANTS-5 TT-THROW-5 ;

create TAT-SCRIPT-PATH PATH-CAP allot
variable TAT-SCRIPT-U

: TAT-LF ( -- )
   10 SB-APPEND-C ;

: TAT-SCRIPT$ ( -- str )
   TAT-SCRIPT-PATH TAT-SCRIPT-U @ >str ;

: TAT-FAIL-SRC$ ( -- str )
   SB-RESET
   s" require src/lib/test/assert.f" SB-APPEND TAT-LF
   s" T-RESET" SB-APPEND TAT-LF
   s" 9 3 T=" SB-APPEND TAT-LF
   s" T-REPORT" SB-APPEND TAT-LF
   SB$ ;

: TAT-PREPARE ( str str -- )
   {: prefix:str name:str :}
   prefix GT-START
   name TAT-SCRIPT-PATH GT-PATH TAT-SCRIPT-U ! ;

: TAT-RUN ( -- )
   PROC-ARGV-RESET
   TAT-SCRIPT$ PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ GT-RUN ;

\ Deliberate failures are reset between cases. Check their count before a
\ later assertion could turn a missing failure into the expected count.
: TAT-EXPECT-FAILURES ( n -- )
   T-FAILURES <> if s" assert-test: unexpected failure count" EXIT-STATUS:FAILURE die then ;

\ q fails on purpose, and a TFAIL record on the test's stdout fails the test,
\ so q's output goes to GT-OUT$; checks run after, where their failures show.
: TAT-CAPTURE ( [ -- ] -- ) {: q :}
   s" habu-assert-capture" GT-START
   q GT-ROOT [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;] GT-CAPTURE-ACTION {: outu:len erru:len rc:n :}
   GT-CLEANUP
   outu LEN>N GT-OUT-U !
   rc 0<> if rc throw then ;

\ The field of line from at up to its next tab, and where the next starts.
: TAT-FIELD ( str n -- str n ) {: line:str at:n :}
   line STR:TAB at STR:SPLIT-NEXT drop ;

: TAT-RECORD? ( str n str str -- bool )
   {: line:str id:n ls:str label:str :}
   line 0 TAT-FIELD {: tag:str a:n :}
   line a TAT-FIELD {: layer:str b:n :}
   line b TAT-FIELD {: num:str c:n :}
   line c TAT-FIELD {: rest:str d:n :}
   tag s" TFAIL" STR:=
   layer ls STR:= and
   num id FMT:INT$ STR:= and
   rest label STR:= and
   d line STR:LEN 1+ = and ;

\ The capture holds case id's record of layer ls, labelled label, as a whole
\ line: a record that starts mid-line fails no test.
: TAT-EXPECT-RECORD-AS ( n str str -- )
   {: id:n ls:str label:str :}
   GT-OUT$ {: out:str :}
   0 begin out STR:LF rot STR:SPLIT-NEXT while
      swap id ls label TAT-RECORD? over out STR:LEN <= and if drop exit then
   repeat 2drop
   out type
   s" assert-test: missing failure record" EXIT-STATUS:FAILURE die ;

: TAT-EXPECT-RECORD ( n str -- ) {: id:n label:str :}
   id s" assert" label TAT-EXPECT-RECORD-AS ;

: TAT-FAIL-EQ ( -- )
   1 2 T= ;

: TAT-FAIL-THROW ( -- )
   ['] TT-THROW-5 4 TTHROWS ;

: TAT-FAIL-NESTED ( -- )
   ['] TT-NESTED-THEN-5 9 TTHROWS ;

\ A failing numeric assert renders through FMT's private buffer, so a case that
\ is part-way through the shared builder keeps what it built. Seeding SB with
\ text that is not the printed number is what makes the check bite: a printer
\ that reset the builder would leave the failed number's digits behind.
: TAT-SB-SURVIVES-FAILURE ( -- )
   T-RESET
   SB-RESET s" keep-me" SB-APPEND
   ['] TAT-FAIL-EQ TAT-CAPTURE
   1 TAT-EXPECT-FAILURES
   SB$ s" keep-me" T$=
   1 TAT-EXPECT-FAILURES
   [: 1 1 T<> ;] TAT-CAPTURE
   2 TAT-EXPECT-FAILURES
   SB$ s" keep-me" T$=
   2 TAT-EXPECT-FAILURES ;

: TAT-TEST-ONE-LINE ( -- )
   s" habu-assert-line" s" fail.f" TAT-PREPARE
   TAT-SCRIPT$ TAT-FAIL-SRC$ FS:WRITE-ALL
   TAT-RUN
   1 s" assert-line rc" GT-RC=
   s" assert: expected 3 got 9" s" assert-line one line" GT-STDOUT-HAS
   GT-CLEANUP
   GT-FAILURES 0 T= ;

\ The second T= is the boundary under test: the label set before the passing
\ first one must name its failure, as `case: two-asserts`.
: TAT-LABEL-SUBJECT ( -- )
   s" two-asserts" T-LABEL
   1 1 T=
   9 3 T= ;

: TAT-TEST-LABEL-SPAN ( -- )
   [: TAT-LABEL-SUBJECT ;] TAT-CAPTURE
   1 TAT-EXPECT-FAILURES T-RESET
   s" case: two-asserts" s" assert-label second assertion" GT-STDOUT-HAS
   GT-FAILURES 0 T= ;

1000 BUFFER: TAT-LONG

: TAT-LONG-FILL ( -- )
   1000 0 ?do  i 26 mod [char] a + >U8  TAT-LONG i + c!  loop ;

\ A label of 1000 bytes is answered whole, and a label taken from the label's
\ own bytes is kept.
: TAT-TEST-LONG-LABEL ( -- )
   TAT-LONG-FILL
   TAT-LONG 1000 >str {: long:str :}
   long T-LABEL
   T-LABEL$ long T$=
   T-LABEL$ STR:DATA 500 + 500 >str T-LABEL
   T-LABEL$ TAT-LONG 500 + 500 >str T$=
   T-LABEL-CLEAR ;

\ A record has no length limit: a failing case's 600-byte label is written
\ whole and the run goes on.
: TAT-TEST-LONG-RECORD ( -- )
   TAT-LONG-FILL
   T-RESET
   TAT-LONG 600 >str T-LABEL
   ['] TAT-FAIL-EQ TAT-CAPTURE
   1 TAT-EXPECT-FAILURES
   1 TAT-LONG 600 >str TAT-EXPECT-RECORD
   T-LABEL-CLEAR ;

\ Called with no failure counted, T-REPORT prints T-OK$ as one line.
: TAT-TEST-OK-LINE ( -- )
   ['] T-REPORT TAT-CAPTURE
   SB-RESET T-OK$ SB-APPEND TAT-LF
   GT-OUT$ SB$ T$= ;

\ T-RESET erases the file's count, not the process's. The failure runs under
\ TAT-CAPTURE and TAT-EXPECT-FAILURES checks it before T-RESET undoes it.
: TAT-TEST-PROCESS-FAILURES ( -- )
   T-PROCESS-FAILURES {: before:n :}
   ['] TAT-FAIL-EQ TAT-CAPTURE
   1 TAT-EXPECT-FAILURES T-RESET
   T-PROCESS-FAILURES before 1+ T=
   T-FAILURES 0 T=
   T-PROCESS-FAILURES {: after:n :}
   1 1 T=
   T-PROCESS-FAILURES after T= ;

: TAT-RUNNER-FAILS ( -- )
   300 0 ?do  i 1+ FMT:INT$ GT-FAIL+  loop
   GT-REPORT-FAILS ;

\ The runner reports every failure by name, the 300th too.
: TAT-TEST-RUNNER-FAILS ( -- )
   [: TAT-RUNNER-FAILS ;] TAT-CAPTURE
   GT-FAILURES 300 T=
   GT-OUT$ s" FAIL: 300" STR:CONTAINS? TTRUE
   GT-RESET ;

: TAT-RUNNER-LONG-FAIL ( -- )
   TAT-LONG 1000 >str GT-FAIL+ ;

\ The runner keeps a failure's 1000-byte name whole.
: TAT-TEST-RUNNER-LONG-NAME ( -- )
   TAT-LONG-FILL
   [: TAT-RUNNER-LONG-FAIL ;] TAT-CAPTURE
   GT-FAILURES 1 T=
   0 GT-FAIL-NAME$ TAT-LONG 1000 >str T$=
   GT-RESET ;

defer TAT-NEST ( n -- )
variable TAT-NEST-SEEN               \ levels whose capture held what it should

\ Below level n, n-1 more captures nest; the innermost level prints deep and
\ every other prints level, so each capture holds only its inner level's text.
: TAT-NEST-IMPL ( n -- ) {: n:n :}
   n 0= if s" deep" type exit then
   [: n 1- TAT-NEST ;] GT-ROOT [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;] GT-CAPTURE-ACTION
   {: outu:len erru:len rc:n :}
   rc 0<> if rc throw then
   0 GT-OUT-BYTES outu LEN>N >str
   n 1 = if s" deep" else s" level" then
   STR:= if 1 TAT-NEST-SEEN +! then
   s" level" type ;

: TAT-NEST-INSTALL ( -- ) [: TAT-NEST-IMPL ;] is TAT-NEST ;

\ Eleven captures nest, ten inside TAT-CAPTURE's, and each holds its own text.
: TAT-TEST-CAPTURE-NEST ( -- )
   TAT-NEST-INSTALL
   0 TAT-NEST-SEEN !
   [: 10 TAT-NEST ;] TAT-CAPTURE
   TAT-NEST-SEEN @ 10 T=
   GT-OUT$ s" level" T$= ;

\ A 200-byte name joins under the test root.
: TAT-TEST-LONG-PATH ( -- )
   TAT-LONG-FILL
   TAT-LONG 200 >str {: name:str :}
   s" habu-assert-path" GT-START
   name TAT-SCRIPT-PATH GT-PATH {: u:n :}
   GT-CLEANUP
   u GT-ROOT STR:LEN 1+ 200 + T=
   TAT-SCRIPT-PATH u >str name STR:ENDS-WITH? TTRUE ;

T-RESET
s" numeric mismatch" T-LABEL
' TAT-FAIL-EQ TAT-CAPTURE
1 TAT-EXPECT-FAILURES
1 s" numeric mismatch" TAT-EXPECT-RECORD
T-CASES 1 T=
1 TAT-EXPECT-FAILURES

T-RESET
T-FAIL+
1 TAT-EXPECT-FAILURES

T-RESET
' TAT-FAIL-THROW TAT-CAPTURE
1 TAT-EXPECT-FAILURES
1 s" " TAT-EXPECT-RECORD
T-CASES 1 T=
1 TAT-EXPECT-FAILURES

TAT-TEST-LONG-RECORD

T-RESET
TT-DEADLINE-PASSES
0 TAT-EXPECT-FAILURES
T-CASES 1 T=
' TT-THROW-DEADLINE E-PROC-TIMEOUT TTHROWS
0 TAT-EXPECT-FAILURES

\ The outer check passes on its own code and fails on the inner's.
T-RESET
' TT-NESTED-THEN-7 7 TTHROWS
0 TAT-EXPECT-FAILURES
T-CASES 2 T=
0 TAT-EXPECT-FAILURES
T-RESET
' TAT-FAIL-NESTED TAT-CAPTURE
1 TAT-EXPECT-FAILURES

TAT-SB-SURVIVES-FAILURE
TAT-COUNT-CONCURRENT

T-RESET
TAT-TEST-OK-LINE

\ T-RESET also zeroes the failure count, so 0 TAT-EXPECT-FAILURES
\ checks these first.
T-LABEL$ s" " T$=
s" alpha-label" T-LABEL
T-LABEL$ s" alpha-label" T$=
T-LABEL$ s" alpha-label" T$=
true TTRUE
T-LABEL$ s" alpha-label" T$=
s" beta-label" T-LABEL
T-LABEL$ s" beta-label" T$=
T-LABEL-CLEAR
T-LABEL$ s" " T$=
s" reset-label" T-LABEL
0 TAT-EXPECT-FAILURES
T-RESET
T-LABEL$ s" " T$=

TAT-TEST-ONE-LINE
TAT-TEST-LABEL-SPAN
TAT-TEST-PROCESS-FAILURES
TAT-TEST-LONG-LABEL
TAT-TEST-RUNNER-FAILS
TAT-TEST-RUNNER-LONG-NAME
TAT-TEST-CAPTURE-NEST
TAT-TEST-LONG-PATH

: TAT-CASE-PASS ( -- )
   s" pass-case" T-LABEL
   1 1 T= ;

: TAT-CASE-BOOM ( -- )
   s" boom-case" T-LABEL
   s" tcase boom" 5 REASON:THROW ;

: TAT-CASE-PAIR ( -- )
   [: TAT-CASE-BOOM ;] T-CASE
   [: TAT-CASE-PASS ;] T-CASE ;

\ A throwing case fails once under its label with its code and text, and the
\ passing case after it fails nothing: two cases are counted.
: TAT-TEST-CASE-THROW ( -- )
   T-RESET
   [: TAT-CASE-PAIR ;] TAT-CAPTURE
   1 TAT-EXPECT-FAILURES
   1 s" throw" s" boom-case" TAT-EXPECT-RECORD-AS
   T-CASES {: cases:n :}
   T-RESET
   cases 2 T=
   s" throw: 5: tcase boom" s" t-case throw line" GT-STDOUT-HAS
   GT-FAILURES 0 T= ;

: TAT-CASE-EARLY ( -- )
   s" early" 6 REASON:THROW ;

: TAT-CASE-AFTER-LABEL ( -- )
   s" earlier-case" T-LABEL
   [: TAT-CASE-EARLY ;] T-CASE ;

\ A throw before the case's own T-LABEL is recorded with no label, never
\ under the label an earlier case left.
: TAT-TEST-CASE-EARLY ( -- )
   T-RESET
   [: TAT-CASE-AFTER-LABEL ;] TAT-CAPTURE
   1 TAT-EXPECT-FAILURES
   1 s" throw" s" " TAT-EXPECT-RECORD-AS
   T-RESET ;

\ A deadline goes on out of T-CASE with no failure or case counted.
: TAT-TEST-CASE-DEADLINE ( -- )
   T-RESET
   [: [: TT-THROW-DEADLINE ;] T-CASE ;] catch {: code:n :}
   0 TAT-EXPECT-FAILURES
   T-CASES 0 T=
   code E-PROC-TIMEOUT T= ;

TAT-TEST-CASE-THROW
TAT-TEST-CASE-DEADLINE
TAT-TEST-CASE-EARLY

T-REPORT
