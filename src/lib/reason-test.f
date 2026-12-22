\ reason-test.f - a failure's stated text through REASON:THROW, REASON:TEXT$
\ and REASON:CAUGHT$, on the main task and on two tasks stating the same code
\ at once, and the stamp REASON:STAMP names a stated throw by.
\ Run: bin/hb --load src/lib/reason-test.f

require src/lib/error.f
require src/core/rejection.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/task.f
require src/lib/reason.f
require src/lib/test/wait.f
require src/lib/test/eval.f
require src/lib/adt/result.f
require src/lib/memory.f
require src/lib/c2-memory.f

package REASON-TEST

\ Two plain codes nothing else in this process throws.
7 constant CODE-A
8 constant CODE-B
\ Long enough that the text's buffer grows.
$3000 constant LONG-U
create LONG-TEXT LONG-U allot
variable BARRIER
variable BAD-A
variable BAD-B
variable NOTED
TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B

: STATE ( str n -- ) {: s:str code:n :}
   [: s code REASON:THROW ;] code TTHROWSQ ;

: CHECK-MAIN ( -- )
   s" the layout needs 300 x 200 mm" CODE-A STATE
   CODE-A REASON:TEXT$ s" the layout needs 300 x 200 mm" T$=
   CODE-B REASON:TEXT$ STR:LEN 0 T=
   s" a second statement" CODE-B STATE
   CODE-B REASON:TEXT$ s" a second statement" T$=
   CODE-A REASON:TEXT$ STR:LEN 0 T= ;

: FILL-LONG ( -- )
   LONG-U 0 do [char] a i 26 mod + >U8 LONG-TEXT i + c! loop ;

: CHECK-LONG ( -- )
   FILL-LONG
   LONG-TEXT LONG-U >str CODE-A STATE
   CODE-A REASON:TEXT$ LONG-TEXT LONG-U >str T$= ;

\ A text written in parts quotes the last text whole: the next text is written
\ apart from the last, which stays readable until REASON:STOP.
: CHECK-QUOTE ( -- )
   s" the first text" CODE-A STATE
   [: REASON:OPEN s" outer: " REASON:APPEND
      CODE-A REASON:TEXT$ REASON:APPEND  CODE-B REASON:STOP ;]
   CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" outer: the first text" T$= ;

\ Both tasks state CODE-A before either reads it back.
: BOTH-STATED? ( -- bool ) BARRIER atomic@ 2 >= ;

: BODY ( str ^n -- ) {: s:str bad:^ :}
   [: s CODE-A REASON:THROW ;] catch
   CODE-A <> if 1 bad +! then
   1 BARRIER atomic-add drop
   [: BOTH-STATED? ;] TEST-WAIT:POLL
   CODE-A REASON:TEXT$ s STR:= 0= if 1 bad +! then
   0 TASK:RETURN ;

: A-BODY ( -- ) s" stated by task a" BAD-A BODY ;
: B-BODY ( -- ) s" task b's longer stated text" BAD-B BODY ;

: JOIN-OK ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

: CHECK-TASKS ( -- )
   0 BARRIER ! 0 BAD-A ! 0 BAD-B !
   ['] A-BODY WORKER-A TASK:ACTIVATE
   ['] B-BODY WORKER-B TASK:ACTIVATE
   WORKER-A JOIN-OK WORKER-B JOIN-OK
   BAD-A @ 0 T=
   BAD-B @ 0 T=
   CODE-A REASON:TEXT$ LONG-TEXT LONG-U >str T$= ;

\ A later plain throw of a code a caught REASON:THROW stated answers no text.
: CHECK-STALE ( -- )
   s" a stated text" CODE-A STATE
   [: CODE-A throw ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ STR:LEN 0 T= ;

\ A kernel finally carries the text on.
: CHECK-HIDDEN ( -- )
   [: [: s" hidden" CODE-A REASON:THROW ;] REASON:HIDDEN ;]
   CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" hidden" T$= ;

: THROW-ON ( -- )
   [: s" thrown on" CODE-A REASON:THROW ;] catch {: rc:n :}
   rc 0<> if rc throw then ;

\ A catch's throw on of the caught code carries the text on.
: CHECK-THROW-ON ( -- )
   [: THROW-ON ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" thrown on" T$= ;

: EMPTY-INNER ( -- )  [: s" " CODE-B REASON:THROW ;] CODE-B TTHROWSQ ;

: EMPTY-THROW-ON ( -- )
   [: s" kept" CODE-A REASON:THROW ;] catch {: rc:n :}
   EMPTY-INNER
   rc 0<> if rc throw then ;

\ REASON:THROW of an empty span states nothing: a catch's throw on after it
\ still carries the text the caught throw stated.
: CHECK-EMPTY ( -- )
   [: EMPTY-THROW-ON ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" kept" T$= ;

: CLEANUP ( -- )  [: CODE-B throw ;] CODE-B TTHROWSQ ;

\ A cleanup helper that throws the caught code it was handed.
: SETTLE ( n -- ) {: rc:n :}  CLEANUP  rc 0<> if rc throw then ;

: HOP ( -- )
   [: s" thrown through" CODE-A REASON:THROW ;] catch {: rc:n :}  rc SETTLE ;

\ The caught code thrown on out of a word the body handed it to carries the
\ text on.
: CHECK-HOP ( -- )
   [: HOP ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" thrown through" T$= ;

: RESTATE ( n -- ) {: rc:n :}  rc 0<> if s" restated" CODE-B REASON:THROW then ;

: HOP-RESTATED ( -- )
   [: s" thrown through" CODE-A REASON:THROW ;] catch {: rc:n :}  rc RESTATE ;

\ A text the word a caught code was handed states goes out with its throw.
: CHECK-HOP-RESTATED ( -- )
   [: HOP-RESTATED ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" restated" T$= ;

\ A cleanup that throws and catches a code of its own keeps the text.
: CHECK-CLEANUP ( -- )
   [: [: s" cleaned" CODE-A REASON:THROW ;] [: CLEANUP ;] finally ;]
   CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" cleaned" T$= ;

\ Keeps a rejection's record and throws CODE-A carrying it.
: KEPT ( -- )
   s" E-PROBE" REJECTION:OPEN  s" probe text" REJECTION:EMIT-STR
   REJECTION:SAVE  CODE-A REJECTION:PASS ;

: STATED-CLEANUP ( -- )
   [: s" inner" CODE-B REASON:THROW ;] CODE-B TTHROWSQ ;

\ A rejection's record stays carried through a cleanup that catches a stated
\ throw.
: CHECK-KEPT ( -- )
   [: [: KEPT ;] [: STATED-CLEANUP ;] finally ;] catch {: rc:n :}
   REJECTION:CARRIED? TTRUE
   rc CODE-A T= ;

: SWAP-CODE ( n -- ) {: rc:n :}  rc 0<> if CODE-B throw then ;

: HOP-SWAPPED ( -- )  [: KEPT ;] catch {: rc:n :}  rc SWAP-CODE ;

\ A word handed a caught rejection that throws another code carries no record.
: CHECK-HOP-SWAPPED ( -- )
   [: HOP-SWAPPED ;] catch {: rc:n :}
   REJECTION:CARRIED? TFALSE
   rc CODE-B T= ;

\ A rejection's throw of the code a caught REASON:THROW stated answers no text.
: CHECK-PASSED ( -- )
   s" a stated text" CODE-A STATE
   [: KEPT ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ STR:LEN 0 T= ;

\ A text stated inside evaluated text is carried out of it; an exit status
\ (1-255) leaves it as a new throw, so the case states a library code.
: CHECK-EVALUATED ( -- )
   s\" s\" evaluated\" E-STR-CAPACITY REASON:THROW" TEST-EVAL:RC E-STR-CAPACITY T=
   E-STR-CAPACITY REASON:TEXT$ s" evaluated" T$= ;

\ A caught code's text is the one its throw stated, else its declared one.
: CHECK-CAUGHT ( -- )
   s" a stated text" E-STR-CAPACITY STATE
   E-STR-CAPACITY REASON:CAUGHT$ s" a stated text" T$=
   [: E-STR-CAPACITY throw ;] E-STR-CAPACITY TTHROWSQ
   E-STR-CAPACITY REASON:CAUGHT$ E-STR-CAPACITY ERROR:TEXT$ T$= ;

\ A kept text outlives a later stated throw and goes out again with its code;
\ a plain throw keeps none and goes out plain.
: CHECK-KEEP ( -- )
   s" the kept text" CODE-A STATE
   CODE-A REASON:KEEP {: v :}
   s" a later text" CODE-B STATE
   [: v CODE-A REASON:THROW-KEPT ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ s" the kept text" T$=
   [: CODE-B throw ;] CODE-B TTHROWSQ
   CODE-B REASON:KEEP {: p :}
   p MATCH nullable
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH TTRUE
   [: p CODE-B REASON:THROW-KEPT ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ STR:LEN 0 T= ;

\ Each stated throw takes a stamp of its own, even of one code; a later plain
\ throw of that code answers none.
: CHECK-STAMP ( -- )
   s" first" CODE-A STATE  CODE-A REASON:STAMP {: a:n :}
   s" second" CODE-A STATE  CODE-A REASON:STAMP {: b:n :}
   a 0<> TTRUE  b 0<> TTRUE  a b <> TTRUE
   CODE-B REASON:STAMP 0 T=
   [: CODE-A throw ;] CODE-A TTHROWSQ
   CODE-A REASON:STAMP 0 T= ;

: NOTED-THROW ( -- )
   s" noted" CODE-A [: ( n -- ) NOTED ! ;] REASON:THROW-STAMPED ;

: NOTED-ON ( -- )
   [: NOTED-THROW ;] catch {: rc:n :}
   rc 0<> if rc throw then ;

\ The stamp a word learns before its throw is the one the catch reads, and a
\ catch's throw on of the code keeps it.
: CHECK-STAMPED ( -- )
   [: NOTED-THROW ;] CODE-A TTHROWSQ
   NOTED @ {: first:n :}
   first 0<> TTRUE
   CODE-A REASON:STAMP first T=
   [: NOTED-ON ;] CODE-A TTHROWSQ
   NOTED @ first <> TTRUE
   CODE-A REASON:STAMP NOTED @ T=
   CODE-A REASON:TEXT$ s" noted" T$=
   [: s" " CODE-B [: ( n -- ) NOTED ! ;] REASON:THROW-STAMPED ;] CODE-B TTHROWSQ
   CODE-B REASON:STAMP NOTED @ T=
   NOTED @ 0<> TTRUE ;

\ A text the quotation states and throws out of it answers a stamp of its own.
: NOTE-ESCAPES ( n -- )  NOTED !  s" inner" CODE-B REASON:THROW ;

: CHECK-STAMP-ESCAPE ( -- )
   [: s" outer" CODE-A [: ( n -- ) NOTE-ESCAPES ;] REASON:THROW-STAMPED ;]
   CODE-B TTHROWSQ
   CODE-B REASON:STAMP {: st:n :}
   st 0<> TTRUE  st NOTED @ <> TTRUE
   CODE-B REASON:TEXT$ s" inner" T$= ;

\ A span longer than any heap block; no copy reads its bytes.
: HUGE ( -- str )  s" x" STR:DATA $4000000000000001 >str ;

\ A text the heap cannot hold leaves its throw's code with an empty text and
\ the stamp the quotation learned; the next text is stated whole.
: CHECK-UNHELD ( -- )
   [: HUGE CODE-A REASON:THROW ;] CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ STR:LEN 0 T=
   [: HUGE CODE-A [: ( n -- ) NOTED ! ;] REASON:THROW-STAMPED ;]
   CODE-A TTHROWSQ
   CODE-A REASON:STAMP NOTED @ T=
   CODE-A REASON:TEXT$ STR:LEN 0 T=
   s" stated again" CODE-A STATE
   CODE-A REASON:TEXT$ s" stated again" T$= ;

\ A part the heap cannot hold drops the text: later parts add nothing and STOP
\ throws its code with none; the next OPEN states its text whole.
: CHECK-PART-UNHELD ( -- )
   [: REASON:OPEN s" before " REASON:APPEND HUGE REASON:APPEND
      s" after" REASON:APPEND CODE-B REASON:STOP ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ STR:LEN 0 T=
   [: REASON:OPEN s" whole" REASON:APPEND CODE-B REASON:STOP ;]
   CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" whole" T$= ;

\ Each finally case's body states CODE-A and notes its stamp; the catch around
\ the finally answers that text and stamp whatever the cleanup did.
: BODY-STATES ( -- )
   s" body" CODE-A [: ( n -- ) NOTED ! ;] REASON:THROW-STAMPED ;

: BODY-ANSWERS ( -- )
   CODE-A REASON:TEXT$ s" body" T$=
   CODE-A REASON:STAMP NOTED @ T= ;

: STATE-B ( -- )  s" cleanup" CODE-B REASON:THROW ;

\ A cleanup's stated throw leaves the body's text.
: CHECK-STATED-CLEANUP ( -- )
   [: [: BODY-STATES ;] [: STATE-B ;] finally ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

\ Inside the cleanup its own caught text answers.
: OWN-CAUGHT ( -- )
   [: STATE-B ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" cleanup" T$= ;

\ A cleanup that catches a stated throw of its own and returns leaves the
\ body's text.
: CHECK-OWN-CAUGHT ( -- )
   [: [: BODY-STATES ;] [: OWN-CAUGHT ;] finally ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

: INNER-FINALLY ( -- )  [: BODY-STATES ;] [: STATE-B ;] finally ;

\ A finally in a finally's body: the text goes on through both cleanups.
: CHECK-NESTED-BODY ( -- )
   [: [: INNER-FINALLY ;] [: STATE-B ;] finally ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

variable DEEP-NOTED

: DEEP-BODY ( -- )
   s" deep" CODE-B [: ( n -- ) DEEP-NOTED ! ;] REASON:THROW-STAMPED ;

: DEEPEST ( -- )  s" deepest" CODE-A REASON:THROW ;

\ A held finally in a held cleanup: its body's text answers at the catch in
\ the cleanup, under the text the outer frame holds.
: HELD-CLEANUP ( -- )
   [: [: DEEP-BODY ;] [: DEEPEST ;] finally ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" deep" T$=
   CODE-B REASON:STAMP DEEP-NOTED @ T= ;

: CHECK-HELD-DEPTH ( -- )
   [: [: BODY-STATES ;] [: HELD-CLEANUP ;] finally ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

\ A plain body's throw answers no text, though its cleanup states its code.
: CHECK-PLAIN-BODY ( -- )
   [: [: CODE-A throw ;] [: s" cleanup" CODE-A REASON:THROW ;] finally ;]
   CODE-A TTHROWSQ
   CODE-A REASON:TEXT$ STR:LEN 0 T=
   CODE-A REASON:STAMP 0 T= ;

\ A body that returns leaves its cleanup's stated throw to answer.
: CHECK-RETURNED-BODY ( -- )
   [: [: ;] [: s" cleanup" CODE-B [: ( n -- ) NOTED ! ;] REASON:THROW-STAMPED ;]
      finally ;] CODE-B TTHROWSQ
   CODE-B REASON:TEXT$ s" cleanup" T$=
   CODE-B REASON:STAMP NOTED @ T= ;

: RELEASING ( -- )  [: STATE-B ;] CODE-B TTHROWSQ  REASON:RELEASE ;

\ REASON:RELEASE in a held cleanup keeps the text the frame holds.
: CHECK-RELEASE-HELD ( -- )
   [: [: BODY-STATES ;] [: RELEASING ;] finally ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

: STATED-TASK ( -- )
   [: s" task body" CODE-A REASON:THROW ;] [: STATE-B ;] finally ;

\ TASK:JOIN's err keeps the body's text through a stated cleanup.
: CHECK-JOIN-HELD ( -- )
   ['] STATED-TASK WORKER-A TASK:ACTIVATE
   WORKER-A TASK:JOIN MATCH result
      ok OF drop false TTRUE ENDOF
      err OF {: e:n :}
         e CODE-A T=
         e REASON:TEXT$ s" task body" T$=
      ENDOF
   ;MATCH ;

: DISPOSE-STATED ( mut-view<p,p,a,u8> -- )
   C2-MEM:PUBLISH drop  STATE-B ;

: SCOPE-INIT ( mut-view<p,i,C2-MEM:root<a>,init<i,C2-MEM:owner-state>> -- mut-view<p,i,C2-MEM:root<a>,init<i,C2-MEM:owner-state>> )
   C2-MEM:BIND
   16 MEM:BYTES-ALLOC-LEN [: DISPOSE-STATED ;] C2-MEM:ALLOC-DISPOSE
   C2-MEM:PUBLISH drop
   C2-MEM:UNBIND  BODY-STATES ;

: SCOPE-BODY ( mut-view<p,p,C2-MEM:root<a>,u8> -- mut-view<p,p,C2-MEM:root<a>,u8> )
   C2-MEM:SEED-OWNER [: SCOPE-INIT ;] C2-MEM:WITH-INIT ;

\ A C2-MEM scope (c2-invoke) whose close states a throw keeps the body's text.
: CHECK-SCOPE-HELD ( -- )
   [: C2-MEM:OWNER-SIZE [: SCOPE-BODY ;] C2-MEM:WITH-MUT ;] CODE-A TTHROWSQ
   BODY-ANSWERS ;

variable EARLY-BAD

\ A part before any OPEN writes the task's next text, which STOP states.
: EARLY-BODY ( -- )
   [: s" early" REASON:APPEND CODE-B REASON:STOP ;] catch
   CODE-B <> if 1 EARLY-BAD +! then
   CODE-B REASON:TEXT$ s" early" STR:= 0= if 1 EARLY-BAD +! then
   0 TASK:RETURN ;

: CHECK-PART-FIRST ( -- )
   0 EARLY-BAD !
   ['] EARLY-BODY WORKER-A TASK:ACTIVATE
   WORKER-A JOIN-OK
   EARLY-BAD @ 0 T= ;

public
: MAIN ( -- )
   CHECK-MAIN CHECK-LONG CHECK-TASKS CHECK-QUOTE
   CHECK-STALE CHECK-HIDDEN CHECK-THROW-ON CHECK-HOP CHECK-HOP-RESTATED
   CHECK-EMPTY CHECK-CLEANUP CHECK-KEPT CHECK-HOP-SWAPPED CHECK-PASSED
   CHECK-EVALUATED CHECK-CAUGHT CHECK-KEEP CHECK-STAMP CHECK-STAMPED
   CHECK-STAMP-ESCAPE CHECK-UNHELD CHECK-PART-UNHELD
   CHECK-PART-FIRST
   CHECK-STATED-CLEANUP CHECK-OWN-CAUGHT CHECK-NESTED-BODY
   CHECK-HELD-DEPTH CHECK-PLAIN-BODY CHECK-RETURNED-BODY CHECK-RELEASE-HELD
   CHECK-JOIN-HELD CHECK-SCOPE-HELD
   T-REPORT s" reason-test: ok" type cr ;
;package

REASON-TEST:MAIN
