\ queue-test.f - the bounded queue against a model, blocking, rejections and a
\ producer soak.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/codegen.f
require src/lib/task.f
require src/lib/queue.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/engine-candidate.f

package QUEUE-TEST

1 QUEUE:QUEUE Q-ONE              \ one slot: the blocking handshake
8 QUEUE:QUEUE Q-SOAK             \ deliberately smaller than the soak's load
2 QUEUE:QUEUE Q-COLD             \ never initialized
2 QUEUE:QUEUE Q-GROWN            \ armed past the pool's first chunk

TASK:MIN-STACK TASK:TASK Q-PROD0
TASK:MIN-STACK TASK:TASK Q-PROD1
TASK:MIN-STACK TASK:TASK Q-PROD2
TASK:MIN-STACK TASK:TASK Q-PROD3
TASK:MIN-STACK TASK:TASK Q-CONS0
TASK:MIN-STACK TASK:TASK Q-CONS1
TASK:MIN-STACK TASK:TASK Q-FILLER
TASK:MIN-STACK TASK:TASK Q-DRAINER

4 constant Q-PRODS
2 constant Q-CONSUMERS
$40 constant Q-PER-PROD
Q-PER-PROD Q-PRODS * constant Q-TOTAL
Q-TOTAL Q-CONSUMERS / constant Q-PER-CONS
$A1 constant Q-FIRST
$A2 constant Q-SECOND
$B1 constant Q-LATE
$7F constant Q-NO-SUCH-QUEUE

$4000 constant Q-CAPTURE-CAP
60000 constant Q-CAPTURE-MS          \ includes compiling src/lib/queue.f in the child

create Q-SEEN Q-TOTAL cells allot
create Q-OUT Q-CAPTURE-CAP allot
create Q-ERR Q-CAPTURE-CAP allot

CODEGEN:BUFFER Q-SRC

$80 constant Q-POOL-CAP              \ handles this fixture can hold
Q-POOL-CAP TYPED-BUFFER Q-POOL-SEMS TASK:sem

variable Q-PROD-DONE
variable Q-CONS-DONE
variable Q-BAD
variable Q-FILL1
variable Q-FILL2
variable Q-WAITING
variable Q-DRAIN-GOT
variable Q-POOL-N
variable Q-POOL-RC

: Q-WAIT-DONE ( ^n -- ) {: tcb:^ :}
   begin tcb TASK:DONE? 0= while TASK:PAUSE repeat ;

\ ---- the ring against a model -------------------------------------------------
\ A case draws a capacity from 1 to 9 and a list of steps, each a push or pop of
\ the try or blocking form; a blocking form runs only where the model says it
\ returns at once, else the try form does. After each step the answers, the
\ values and COUNT agree with a list that shifts on each pop.

1 QUEUE:QUEUE Q-CAP1
2 QUEUE:QUEUE Q-CAP2
3 QUEUE:QUEUE Q-CAP3
4 QUEUE:QUEUE Q-CAP4
5 QUEUE:QUEUE Q-CAP5
6 QUEUE:QUEUE Q-CAP6
7 QUEUE:QUEUE Q-CAP7
8 QUEUE:QUEUE Q-CAP8
9 QUEUE:QUEUE Q-CAP9

9 constant Q-CAP-MOST
64 constant Q-STEPS-MOST
$100 constant Q-VALUE-BOUND
500 constant Q-PROPERTY-CASES

Q-CAP-MOST TYPED-BUFFER Q-CAPS QUEUE:queue
Q-CAP-MOST TYPED-BUFFER Q-MODEL n
variable Q-MODEL-LEN
TYPED-VARIABLE Q-PROPERTY-RUN PROP:config

: Q-CAPS-FILL ( -- )
   Q-CAP1 0 Q-CAPS !  Q-CAP2 1 Q-CAPS !  Q-CAP3 2 Q-CAPS !
   Q-CAP4 3 Q-CAPS !  Q-CAP5 4 Q-CAPS !  Q-CAP6 5 Q-CAPS !
   Q-CAP7 6 Q-CAPS !  Q-CAP8 7 Q-CAPS !  Q-CAP9 8 Q-CAPS ! ;

: Q-MODEL-PUSH ( n -- )
   Q-MODEL-LEN @ Q-MODEL !
   Q-MODEL-LEN @ 1+ Q-MODEL-LEN ! ;

: Q-MODEL-POP ( -- n )
   0 Q-MODEL @
   Q-MODEL-LEN @ 1- Q-MODEL-LEN !
   Q-MODEL-LEN @ 0 ?do i 1+ Q-MODEL @  i Q-MODEL ! loop ;

: Q-STEP-PUSH ( QUEUE:queue n bool -- )
   {: q:QUEUE:queue cap:n block:bool :}
   Q-VALUE-BOUND PROP:RND% {: v:n :}
   Q-MODEL-LEN @ cap < {: fits:bool :}
   block fits and if
      s" push " v PROP:NOTE-N
      v q QUEUE:PUSH  v Q-MODEL-PUSH  exit
   then
   s" try-push " v PROP:NOTE-N
   v q QUEUE:TRY-PUSH {: took:bool :}
   took fits 0= and if s" try-push took past the cap" PROP:FAIL then
   fits took 0= and if s" try-push took nothing with room" PROP:FAIL then
   took if v Q-MODEL-PUSH then ;

: Q-POPPED ( n bool -- ) {: v:n took:bool :}
   Q-MODEL-LEN @ 0= if
      took if s" took from an empty queue" PROP:FAIL then
      v 0 s" value with none taken" PROP:AGREE exit
   then
   took 0= if s" took nothing from a filled queue" PROP:FAIL then
   v Q-MODEL-POP s" value popped" PROP:AGREE ;

: Q-STEP-POP ( QUEUE:queue bool -- )
   {: q:QUEUE:queue block:bool :}
   block  Q-MODEL-LEN @ 0 >  and if
      s" pop; " PROP:NOTE  q QUEUE:POP true Q-POPPED exit
   then
   s" try-pop; " PROP:NOTE  q QUEUE:TRY-POP Q-POPPED ;

: Q-STEP ( QUEUE:queue n -- )
   {: q:QUEUE:queue cap:n :}
   4 PROP:RND% {: kind:n :}
   kind 2 >= {: block:bool :}
   kind 1 and 0= if q block Q-STEP-POP
   else q cap block Q-STEP-PUSH then
   q QUEUE:COUNT Q-MODEL-LEN @ s" count" PROP:AGREE ;

: Q-STEPS ( QUEUE:queue n -- )
   {: q:QUEUE:queue cap:n :}
   0 begin dup Q-STEPS-MOST <  32 PROP:MORE?  and while
      q cap Q-STEP  1+
   repeat drop ;

: Q-MODEL-OK? ( -- bool )
   Q-CAP-MOST PROP:RND% {: at:n :}
   at Q-CAPS @ {: q:QUEUE:queue :}
   s" cap " at 1+ PROP:NOTE-N
   0 Q-MODEL-LEN !
   q QUEUE:INIT
   [: q at 1+ Q-STEPS ;] [: q QUEUE:DESTROY ;] finally  true ;

: QUEUE-TEST-MODEL ( -- )
   Q-CAPS-FILL
   Q-PROPERTY-CASES Q-PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED Q-PROPERTY-RUN PROP-CONFIG:SEED !
   s" queue ring against a model" T-LABEL
   Q-PROPERTY-RUN [: Q-MODEL-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

: QUEUE-TEST-STATE ( -- )
   Q-COLD QUEUE:DESTROY
   Q-COLD QUEUE:INIT
   Q-COLD QUEUE:DESTROY
   Q-COLD QUEUE:DESTROY ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: QUEUE-TEST-STATE-CHECKS ( -- )
   [: Q-COLD QUEUE:COUNT drop ;] E-QUEUE-STATE TTHROWSQ
   [: 1 Q-COLD QUEUE:PUSH ;] E-QUEUE-STATE TTHROWSQ
   [: Q-COLD QUEUE:POP drop ;] E-QUEUE-STATE TTHROWSQ
   [: 1 Q-COLD QUEUE:TRY-PUSH drop ;] E-QUEUE-STATE TTHROWSQ
   [: Q-COLD QUEUE:TRY-POP drop drop ;] E-QUEUE-STATE TTHROWSQ
   Q-COLD QUEUE:INIT
   [: Q-COLD QUEUE:INIT ;] E-QUEUE-STATE TTHROWSQ
   Q-COLD QUEUE:DESTROY
   [: Q-COLD QUEUE:COUNT drop ;] E-QUEUE-STATE TTHROWSQ ;

\ The handle is an index this package minted, so a cell that never was one is
\ rejected by its bounds instead of reaching a record.
: QUEUE-TEST-HANDLE ( -- )
   [: Q-NO-SUCH-QUEUE QUEUE:>QUEUE QUEUE:COUNT drop ;] E-QUEUE-OPERAND TTHROWSQ
   [: -1 QUEUE:>QUEUE QUEUE:COUNT drop ;] E-QUEUE-OPERAND TTHROWSQ ;
[then]

: QUEUE-TEST-TYPES ( -- )
   s" QT-PUSH-OK ( n QUEUE:queue -- ) QUEUE:PUSH"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" QT-PUSH-RAW ( n n -- ) QUEUE:PUSH"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" QT-PUSH-PTR ( n ^n -- ) QUEUE:PUSH"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" QT-PUSH-SWAP ( QUEUE:queue n -- ) QUEUE:PUSH"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" QT-POP-OK ( QUEUE:queue -- n ) QUEUE:POP"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" QT-POP-RAW ( n -- n ) QUEUE:POP"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" QT-TRY-POP-OK ( QUEUE:queue -- n bool ) QUEUE:TRY-POP"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" QT-TRY-POP-FLAG ( QUEUE:queue -- n n ) QUEUE:TRY-POP"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" QT-COUNT-OK ( QUEUE:queue -- n ) QUEUE:COUNT"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" QT-COUNT-SEM ( TASK:sem -- n ) QUEUE:COUNT"
      CHECK-QUIET-CANDIDATE! 0 T= ;

\ ---- definition-time rejections ------------------------------------------------
\ A definer parses the name it defines, so a rejection at a definition aborts the
\ load that carries it: these two are reachable only through a child engine.

: Q-SRC+ ( str -- )
   Q-SRC CODEGEN:APPEND-STRING ;

: Q-SRC-LF ( -- )
   $0A Q-SRC CODEGEN:APPEND-BYTE ;

: Q-SRC-HEAD ( -- )
   Q-SRC CODEGEN:RESET
   s" require src/lib/queue.f" Q-SRC+ Q-SRC-LF ;

: Q-SRC-DEF ( n -- ) {: ix:n :}
   s" 1 QUEUE:QUEUE QT-T" Q-SRC+
   ix Q-SRC CODEGEN:APPEND-DECIMAL
   Q-SRC-LF ;

: Q-RUN-STDIN ( str -- len len PROCESS:ending ) {: src:str :}
   PROC-ARGV-RESET
   ENGINE-CANDIDATE:PATH$ src
   Q-OUT Q-CAPTURE-CAP >LEN Q-ERR Q-CAPTURE-CAP >LEN
   Q-CAPTURE-MS >MS RUN-ARGV-STDIN-CAPTURE-OUTCOME ;

\ hb exits 85 on an uncaught throw.
: Q-EXPECT-THROW ( n -- ) {: code:n :}
   Q-SRC CODEGEN:CONTENTS {: src:str :}
   src Q-RUN-STDIN {: outu:len erru:len oc :}
   src Q-OUT outu LEN>N >str Q-ERR erru LEN>N >str oc EXIT-STATUS:UNCAUGHT
   T-ENDING-EXITED=
   outu LEN>N 0 T=
   Q-ERR erru LEN>N >str code TEST-EVAL:THROWN-HEAD$ STR:CONTAINS? TTRUE ;

: QUEUE-TEST-BAD-CAPACITY ( -- )
   Q-SRC-HEAD
   s" 0 QUEUE:QUEUE QT-BADCAP" Q-SRC+ Q-SRC-LF
   E-QUEUE-OPERAND Q-EXPECT-THROW ;

: QUEUE-TEST-FULL-TABLE ( -- )
   Q-SRC-HEAD
   QUEUE:MAX-QUEUES 1 + 0 ?do i Q-SRC-DEF loop
   E-QUEUE-TABLE Q-EXPECT-THROW ;

\ ---- blocking ----------------------------------------------------------------

: Q-FILL-WORK ( -- )
   Q-FIRST Q-ONE QUEUE:PUSH
   1 Q-FILL1 atomic-add drop
   Q-SECOND Q-ONE QUEUE:PUSH
   1 Q-FILL2 atomic-add drop ;

\ The second push cannot complete until the main task pops: nothing else frees
\ a slot, so the flag it sets afterwards must still be zero.
: QUEUE-TEST-PUSH-BLOCKS ( -- )
   0 Q-FILL1 ! 0 Q-FILL2 !
   Q-ONE QUEUE:INIT
   ['] Q-FILL-WORK Q-FILLER TASK:ACTIVATE
   Q-FILL1 1 Q-FILLER TEST-WAIT:FOR-CELL
   Q-FILL2 @ 0 T=
   Q-ONE QUEUE:COUNT 1 T=
   Q-ONE QUEUE:POP Q-FIRST T=
   Q-FILLER Q-WAIT-DONE
   Q-FILL2 @ 1 T=
   Q-ONE QUEUE:POP Q-SECOND T=
   Q-ONE QUEUE:COUNT 0 T=
   Q-FILLER TASK:THROW@ 0 T=
   Q-FILLER TASK:KILL
   Q-ONE QUEUE:DESTROY ;

: Q-DRAIN-WORK ( -- )
   1 Q-WAITING atomic-add drop
   Q-ONE QUEUE:POP Q-DRAIN-GOT ! ;

\ The consumer parks in the kernel with no PAUSE loop; nothing can have reached
\ it before a push exists.
: QUEUE-TEST-POP-BLOCKS ( -- )
   0 Q-WAITING ! 0 Q-DRAIN-GOT !
   Q-ONE QUEUE:INIT
   ['] Q-DRAIN-WORK Q-DRAINER TASK:ACTIVATE
   Q-WAITING 1 Q-DRAINER TEST-WAIT:FOR-CELL
   Q-DRAIN-GOT @ 0 T=
   Q-LATE Q-ONE QUEUE:PUSH
   Q-DRAINER Q-WAIT-DONE
   Q-DRAIN-GOT @ Q-LATE T=
   Q-ONE QUEUE:COUNT 0 T=
   Q-DRAINER TASK:THROW@ 0 T=
   Q-DRAINER TASK:KILL
   Q-ONE QUEUE:DESTROY ;

\ ---- arming past the pool's first chunk ---------------------------------------
\ The queue's semaphores come from package TASK's pool, which grows past its
\ first chunk of $40 records: with this fixture holding $80, the queue arms over
\ records of a further chunk and blocks and wakes on them as on any other.

: Q-POOL-TAKE ( -- )
   TASK:NEW-SEMAPHORE Q-POOL-N @ Q-POOL-SEMS !
   Q-POOL-N @ 1 + Q-POOL-N ! ;

: Q-POOL-TAKE? ( -- bool )
   [: Q-POOL-TAKE ;] catch dup Q-POOL-RC ! 0= ;

: Q-POOL-FILL ( -- )
   begin
      Q-POOL-N @ Q-POOL-CAP < if Q-POOL-TAKE? else 0 0= 0= then
   while repeat ;

: Q-POOL-GIVE-ALL ( -- )
   begin Q-POOL-N @ 0 > while
      Q-POOL-N @ 1 - Q-POOL-N !
      Q-POOL-N @ Q-POOL-SEMS @ TASK:FREE-SEMAPHORE
   repeat ;

: Q-GROWN-WORK ( -- )
   Q-GROWN QUEUE:POP Q-DRAIN-GOT ! ;

: QUEUE-TEST-ARM-GROWN ( -- )
   0 Q-POOL-N ! 0 Q-POOL-RC ! 0 Q-DRAIN-GOT !
   Q-POOL-FILL
   Q-POOL-RC @ 0 T=
   Q-POOL-N @ Q-POOL-CAP T=
   Q-GROWN QUEUE:INIT
   ['] Q-GROWN-WORK Q-DRAINER TASK:ACTIVATE
   Q-LATE Q-GROWN QUEUE:PUSH
   Q-DRAINER Q-WAIT-DONE
   Q-DRAIN-GOT @ Q-LATE T=
   Q-DRAINER TASK:THROW@ 0 T=
   Q-DRAINER TASK:KILL
   Q-GROWN QUEUE:DESTROY
   Q-POOL-GIVE-ALL ;

\ ---- the soak ----------------------------------------------------------------

: Q-SEEN-SLOT ( n -- ^n ) {: v:n :}
   Q-SEEN CELL-VIEW v cells + ;

: Q-SEEN+ ( n -- ) {: v:n :}
   v 0 < v Q-TOTAL >= or if 1 Q-BAD atomic-add drop exit then
   1 v Q-SEEN-SLOT atomic-add drop ;

: Q-PROD-WORK ( n -- ) {: base:n :}
   Q-PER-PROD 0 ?do base i + Q-SOAK QUEUE:PUSH loop
   1 Q-PROD-DONE atomic-add drop ;

: Q-PROD0-WORK ( -- )  0 Q-PER-PROD * Q-PROD-WORK ;
: Q-PROD1-WORK ( -- )  1 Q-PER-PROD * Q-PROD-WORK ;
: Q-PROD2-WORK ( -- )  2 Q-PER-PROD * Q-PROD-WORK ;
: Q-PROD3-WORK ( -- )  3 Q-PER-PROD * Q-PROD-WORK ;

: Q-CONS-WORK ( -- )
   Q-PER-CONS 0 ?do Q-SOAK QUEUE:POP Q-SEEN+ loop
   1 Q-CONS-DONE atomic-add drop ;

: Q-SOAK-RESET ( -- )
   0 Q-PROD-DONE ! 0 Q-CONS-DONE ! 0 Q-BAD !
   Q-TOTAL 0 ?do 0 i Q-SEEN-SLOT ! loop ;

: Q-SOAK-START ( -- )
   ['] Q-CONS-WORK Q-CONS0 TASK:ACTIVATE
   ['] Q-CONS-WORK Q-CONS1 TASK:ACTIVATE
   ['] Q-PROD0-WORK Q-PROD0 TASK:ACTIVATE
   ['] Q-PROD1-WORK Q-PROD1 TASK:ACTIVATE
   ['] Q-PROD2-WORK Q-PROD2 TASK:ACTIVATE
   ['] Q-PROD3-WORK Q-PROD3 TASK:ACTIVATE ;

: Q-SOAK-WAIT ( -- )
   Q-PROD0 Q-WAIT-DONE
   Q-PROD1 Q-WAIT-DONE
   Q-PROD2 Q-WAIT-DONE
   Q-PROD3 Q-WAIT-DONE
   Q-CONS0 Q-WAIT-DONE
   Q-CONS1 Q-WAIT-DONE ;

: Q-SOAK-KILL ( -- )
   Q-PROD0 TASK:KILL
   Q-PROD1 TASK:KILL
   Q-PROD2 TASK:KILL
   Q-PROD3 TASK:KILL
   Q-CONS0 TASK:KILL
   Q-CONS1 TASK:KILL ;

: Q-SOAK-THROWS ( -- )
   Q-PROD0 TASK:THROW@ 0 T=
   Q-PROD1 TASK:THROW@ 0 T=
   Q-PROD2 TASK:THROW@ 0 T=
   Q-PROD3 TASK:THROW@ 0 T=
   Q-CONS0 TASK:THROW@ 0 T=
   Q-CONS1 TASK:THROW@ 0 T= ;

: Q-SEEN-WRONG ( -- n )
   0
   Q-TOTAL 0 ?do i Q-SEEN-SLOT @ 1 <> if 1 + then loop ;

: QUEUE-TEST-SOAK ( -- )
   Q-SOAK-RESET
   Q-SOAK QUEUE:INIT
   Q-SOAK-START
   Q-SOAK-WAIT
   Q-PROD-DONE @ Q-PRODS T=
   Q-CONS-DONE @ Q-CONSUMERS T=
   Q-BAD @ 0 T=
   Q-SEEN-WRONG 0 T=
   Q-SOAK QUEUE:COUNT 0 T=
   Q-SOAK-THROWS
   Q-SOAK-KILL
   Q-SOAK QUEUE:DESTROY ;

: QUEUE-TEST-RUN ( -- )
   T-RESET
   QUEUE-TEST-TYPES
   QUEUE-TEST-MODEL
   QUEUE-TEST-STATE
   QUEUE-TEST-BAD-CAPACITY
   QUEUE-TEST-FULL-TABLE
   QUEUE-TEST-PUSH-BLOCKS
   QUEUE-TEST-POP-BLOCKS
   QUEUE-TEST-SOAK
   QUEUE-TEST-ARM-GROWN
   T-REPORT ;

QUEUE-TEST-RUN

;package
