\ queue-test.f - QUEUE: drawn steps of one task answer as the header's table
\ says; and with drawn writers, a reader and a close at once, each writer's
\ records come whole and in order, one missing only after a `missed`, and the
\ reader ends at `closed`. No wait has a deadline, so a lost wake hangs.
\ Run: bin/hb --load src/lib/queue-test.f </dev/null
require src/lib/test/assert.f
require src/lib/task.f
require src/lib/test/wait.f
require src/lib/adt/result.f
require src/lib/property.f
require src/lib/queue.f

package QUEUE-TEST
private

\ Three cells, so a wrong width tears one.
STRUCTURE item DERIVE addr
   FIELD writer n
   FIELD number n
   FIELD seal n            \ what SEAL makes of the other two
;STRUCTURE

8 constant ROOM-MAX
ROOM-MAX TYPED-BUFFER ROOM item SCRATCH-ONLY
TYPED-VARIABLE Q QUEUE:queue<item> SCRATCH-ONLY
TYPED-VARIABLE TAKEN item SCRATCH-ONLY

: SEAL ( n n -- n )
   swap 1000003 * + invert ;

: FILL ( ^item n n -- ) {: it:^ writer:n number:n :}
   writer it ITEM-WRITER !  number it ITEM-NUMBER !
   writer number SEAL it ITEM-SEAL ! ;

: OPEN ( n -- ) {: capacity:n :}
   Q 0 ROOM capacity [type] item QUEUE:OPEN ;

\ ---- one task against a model ------------------------------------------------
\ The model: the table's state, 0 closed, 1 open, 2 missed, and the numbers
\ waiting, M-COUNT from M-OLDEST on: an open queue with room takes each.
variable M-STATE
variable M-CAPACITY
variable M-OLDEST
variable M-COUNT
variable NUMBER             \ the last number put
TYPED-VARIABLE PUTTING item SCRATCH-ONLY

: M-BECOME ( n -- )
   M-STATE !  0 M-COUNT ! ;

: M-PUT ( -- )
   M-STATE @ 1 <> if exit then
   M-COUNT @ M-CAPACITY @ = if 2 M-BECOME exit then
   M-COUNT @ 0= if NUMBER @ M-OLDEST ! then
   1 M-COUNT +! ;

: RESULT>N ( QUEUE:result -- n )
   MATCH QUEUE:result
      item OF 0 ENDOF
      missed OF 1 ENDOF
      timeout OF 2 ENDOF
      closed OF 3 ENDOF
   ;MATCH ;

\ What GET answers past its deadline.
: M-GET ( -- n )
   M-STATE @ 0= if 3 exit then
   M-STATE @ 2 = if 1 M-BECOME 1 exit then
   M-COUNT @ 0= if 2 exit then
   -1 M-COUNT +!  1 M-OLDEST +!  0 ;

: STEP-PUT ( -- )
   1 NUMBER +!
   PUTTING 1 NUMBER @ FILL
   Q PUTTING QUEUE:PUT  M-PUT ;

: STEP-GET ( -- )
   TAKEN 0 0 FILL
   Q TAKEN 0 QUEUE:GET RESULT>N {: got:n :}
   M-GET {: want:n :}
   got want s" GET's answer" PROP:AGREE
   want 0= if 1 M-OLDEST @ 1- else 0 0 then {: writer:n number:n :}
   TAKEN ITEM-NUMBER @ number s" the number" PROP:AGREE
   TAKEN ITEM-SEAL @ writer number SEAL s" the seal" PROP:AGREE ;

: STEP-OPEN ( -- )
   1 4 PROP:BETWEEN M-CAPACITY !
   M-CAPACITY @ OPEN  1 M-BECOME ;

: STEP-CLOSE ( -- )
   Q QUEUE:CLOSE  0 M-BECOME ;

: STEP ( n -- ) {: draw:n :}
   draw 5 < if s" put " PROP:NOTE STEP-PUT exit then
   draw 9 < if s" get " PROP:NOTE STEP-GET exit then
   M-STATE @ 0= if s" open " PROP:NOTE STEP-OPEN exit then
   s" close " PROP:NOTE STEP-CLOSE ;

: STEPS-OK? ( -- bool )
   Q QUEUE:CLOSE  0 M-BECOME  0 NUMBER !
   STEP-OPEN  s" capacity" M-CAPACITY @ PROP:NOTE-N
   begin 40 PROP:MORE? while 10 PROP:RND% STEP repeat
   true ;

\ ---- writers, a reader and a close at once -----------------------------------
4 constant WRITERS-MAX      \ writer 0 puts the last record of a settled case
variable WRITERS
variable PUTS               \ the records each writer puts
variable PACE               \ the pauses after each
variable CLOSE-AT           \ the puts CLOSING waits for before it closes
variable MAIN-READS         \ 1 when the main thread reads and HELPER closes
variable GO
variable DONE               \ the puts made
variable SENT               \ 1 once writer 0's put is next
variable SETTLED            \ 1 once the reader was told of it
variable TORN
variable FELL
variable UNTOLD
WRITERS-MAX TYPED-BUFFER LAST n SCRATCH-ONLY    \ each writer's last number got
WRITERS-MAX TYPED-BUFFER TOLD n SCRATCH-ONLY    \ 1 for a `missed` since then
WRITERS-MAX TYPED-BUFFER OUTGOING item SCRATCH-ONLY

TASK:MIN-STACK TASK:TASK WRITER-1
TASK:MIN-STACK TASK:TASK WRITER-2
TASK:MIN-STACK TASK:TASK WRITER-3
TASK:MIN-STACK TASK:TASK HELPER

: SEND ( n n -- ) {: writer:n number:n :}
   writer OUTGOING writer number FILL
   Q writer OUTGOING QUEUE:PUT
   1 DONE atomic-add drop ;

: WRITING ( n -- ) {: writer:n :}
   [: GO atomic@ 0<> ;] TEST-WAIT:POLL
   PUTS @ 0 ?do
      writer i 1+ SEND
      PACE @ 0 ?do TASK:PAUSE loop
   loop
   0 TASK:RETURN ;

: CHECK-ITEM ( -- )
   TAKEN ITEM-WRITER @ TAKEN ITEM-NUMBER @ {: writer:n number:n :}
   writer number SEAL TAKEN ITEM-SEAL @ <> if 1 TORN +! exit then
   writer LAST @ {: last:n :}
   number last <= if 1 FELL +! then
   number last 1+ > writer TOLD @ 0= and if 1 UNTOLD +! then
   number writer LAST !  0 writer TOLD !
   writer 0= if 1 SETTLED atomic! then ;

: TELL ( -- )
   WRITERS-MAX 0 ?do 1 i TOLD ! loop
   SENT atomic@ 0<> if 1 SETTLED atomic! then ;

: READING ( -- )
   begin
      Q TAKEN MEM-MAX-N QUEUE:GET MATCH QUEUE:result
         item OF CHECK-ITEM false ENDOF
         missed OF TELL false ENDOF
         timeout OF 1 UNTOLD +! false ENDOF
         closed OF true ENDOF
      ;MATCH
   until ;

: ALL ( -- n )
   WRITERS @ PUTS @ * ;

\ Past every put, the reader is told of one more before the close, so the
\ close's wake does not stand in for a put's.
: SETTLE ( -- )
   1 SENT atomic!  0 1 SEND
   [: SETTLED atomic@ 0<> ;] TEST-WAIT:POLL ;

: CLOSING ( -- )
   [: DONE atomic@ CLOSE-AT @ ALL min >= ;] TEST-WAIT:POLL
   CLOSE-AT @ ALL > if SETTLE then
   Q QUEUE:CLOSE ;

: ENDED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH 0 s" a task's end" PROP:AGREE ;

: DRAW-CASE ( -- )
   1 WRITERS-MAX 1- PROP:BETWEEN WRITERS !
   1 200 PROP:BETWEEN PUTS !
   0 3 PROP:BETWEEN PACE !
   \ Half the cases settle.
   0 1 PROP:BETWEEN 0= if ALL 1+ else 0 ALL PROP:BETWEEN then CLOSE-AT !
   0 1 PROP:BETWEEN MAIN-READS !
   s" writers" WRITERS @ PROP:NOTE-N  s" puts" PUTS @ PROP:NOTE-N
   s" pace" PACE @ PROP:NOTE-N  s" close at" CLOSE-AT @ PROP:NOTE-N
   s" main reads" MAIN-READS @ PROP:NOTE-N ;

: START-CASE ( -- )
   0 GO !  0 DONE !  0 SENT !  0 SETTLED !
   0 TORN !  0 FELL !  0 UNTOLD !
   WRITERS-MAX 0 ?do 0 i LAST !  0 i TOLD ! loop
   1 ROOM-MAX PROP:BETWEEN {: capacity:n :}
   s" capacity" capacity PROP:NOTE-N
   capacity OPEN ;

: START-WRITERS ( -- )
   [: 1 WRITING ;] WRITER-1 TASK:ACTIVATE
   WRITERS @ 1 > if [: 2 WRITING ;] WRITER-2 TASK:ACTIVATE then
   WRITERS @ 2 > if [: 3 WRITING ;] WRITER-3 TASK:ACTIVATE then ;

: END-WRITERS ( -- )
   WRITER-1 ENDED
   WRITERS @ 1 > if WRITER-2 ENDED then
   WRITERS @ 2 > if WRITER-3 ENDED then ;

: RUN-BOTH ( -- )
   MAIN-READS @ 0<> if
      [: CLOSING 0 TASK:RETURN ;] HELPER TASK:ACTIVATE
      1 GO atomic!  READING
   else
      [: READING 0 TASK:RETURN ;] HELPER TASK:ACTIVATE
      1 GO atomic!  CLOSING
   then
   HELPER ENDED ;

: TASKS-OK? ( -- bool )
   DRAW-CASE START-CASE
   START-WRITERS RUN-BOTH END-WRITERS
   TORN @ 0 s" records torn" PROP:AGREE
   FELL @ 0 s" numbers that did not rise" PROP:AGREE
   UNTOLD @ 0 s" records lost with no missed" PROP:AGREE
   true ;

\ A reader whose own wait took the halt's wake still ends in GET.
: HALT-ENDS ( -- )
   1 OPEN
   [: TASK:WAIT  Q TAKEN MEM-MAX-N QUEUE:GET drop ;] HELPER TASK:ACTIVATE
   HELPER TASK:KILL  Q QUEUE:CLOSE ;

TYPED-VARIABLE RUNS PROP:config

: RUN ( n -- ^PROP:config ) {: cases:n :}
   cases RUNS PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUNS PROP-CONFIG:SEED !
   RUNS ;

public

: QUEUE-TEST-RUN ( -- )
   T-RESET
   s" a queue no OPEN reached is closed" T-LABEL
   PUTTING 1 1 FILL  Q PUTTING QUEUE:PUT
   Q TAKEN 0 QUEUE:GET RESULT>N 3 T=
   s" a halted reader ends in GET, its wake already taken" T-LABEL
   HALT-ENDS
   s" one task's steps answer as the table says" T-LABEL
   2000 RUN [: STEPS-OK? ;] PROP:CHECK TTRUE
   s" every record comes whole and in order, or the reader is told" T-LABEL
   300 RUN [: TASKS-OK? ;] PROP:CHECK TTRUE
   T-REPORT ;

;package

QUEUE-TEST:QUEUE-TEST-RUN
