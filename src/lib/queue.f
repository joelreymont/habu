\ queue.f - package QUEUE: a bounded queue of records of one type t, which any
\ task puts in and one reader gets, in the order they were put. A record is
\ copied into room the caller gives and out of it, so neither side allocates.
\
\ A full queue drops what waits and tells its reader `missed`, so a writer
\ never waits for the reader: put after the change a record tells of, and on
\ `missed` read everything the records tell of again.
\
\ THE QUEUE IS A MACHINE (spec/Queue.tla). Each entry is one step, taken
\ holding the queue's lock; k records wait, of the capacity c OPEN was given.
\
\   state         PUT             GET                 CLOSE    OPEN
\   closed        -               closed              closed   open, k = 0
\   open, k < c   k + 1           k > 0: item,        closed   not allowed
\                                    k - 1
\                                 k = 0: timeout past
\                                    the deadline,
\                                    else parks
\   open, k = c   missed, k = 0   as above            closed   not allowed
\   missed        -               missed, then open   closed   not allowed
\
\ Every entry into closed or missed drops what waits, so a record owns no memory
\ or handle. A parked reader is woken by the step that changes what it would
\ answer: a put to an open queue or a close.
\
\ One reader at a time calls GET. The queue's owner calls OPEN before the
\ reader starts or once it has ended. PUT and CLOSE run from any task, at any
\ time; neither throws, and each waits at most for other calls' steps.
\
\ STORAGE CLASS. CALLER-OWNED: the queue and its room. All zero is a closed
\ queue, so `TYPED-VARIABLE NAME QUEUE:queue<t> SCRATCH-ONLY` needs no init
\ word. The room is the queue's from OPEN until CLOSE returns; the queue itself
\ lasts until its reader has ended and no task may put to it or close it.
require src/core/bytes.f
require src/lib/span.f
require src/lib/task.f
require src/lib/time.f

package QUEUE
private

\ closed is 0, the state of a queue no OPEN reached.
ENUM state closed open missed ;ENUM

public

STRUCTURE queue<t> OPAQUE DERIVE addr
   BUFFER gate TASK:FACILITY-BYTES
   FIELD state state
   FIELD room ^u8
   FIELD width n           \ the bytes of one record
   FIELD capacity n
   FIELD first n           \ the oldest record's place in room
   FIELD count n
   FIELD parked bool       \ whether a put or a close wakes reader
   FIELD reader ^n         \ null for the main thread
;STRUCTURE

\ Outside QUEUE, `result` alone is result<a,b>, even under `using QUEUE`.
ENUM result item missed timeout closed ;ENUM

private

: GATE ( ^queue<t> -- ^n )
   QUEUE-GATE span> drop CELL-VIEW ;

: LOCK ( ^queue<t> -- )
   GATE TASK:GET ;

: UNLOCK ( ^queue<t> -- )
   GATE TASK:RELEASE ;

\ ---- under the lock ----------------------------------------------------------
\ The place k past the oldest record's.
: PLACE ( ^queue<t> n -- ^u8 )
   {: q:^ k:n :}
   q QUEUE-FIRST @ k +  q QUEUE-CAPACITY @ mod
   q QUEUE-WIDTH @ *  q QUEUE-ROOM @ + ;

: BECOME ( ^queue<t> state -- ) {: q:^ s:state :}
   0 q QUEUE-FIRST !  0 q QUEUE-COUNT !
   s q QUEUE-STATE ! ;

\ The wake is a hint its task keeps, so a reader that has recorded itself and
\ not parked yet still gets it; one that ended leaves at most a stray hint.
: WAKE-READER ( ^queue<t> -- ) {: q:^ :}
   q QUEUE-PARKED @ 0= if exit then
   false q QUEUE-PARKED !
   q QUEUE-READER @ TASK:WAKE ;

: PARKS ( ^queue<t> -- ) {: q:^ :}
   TASK:SELF q QUEUE-READER !
   true q QUEUE-PARKED ! ;

: FULL? ( ^queue<t> -- bool ) {: q:^ :}
   q QUEUE-COUNT @ q QUEUE-CAPACITY @ = ;

: COPY-IN ( ^queue<t> ^t -- ) {: q:^ rec:^ :}
   rec BYTE-VIEW  q q QUEUE-COUNT @ PLACE
   q QUEUE-WIDTH @ BYTE-COPY
   1 q QUEUE-COUNT +! ;

: ADD ( ^queue<t> ^t -- ) {: q:^ rec:^ :}
   q FULL? if q STATE-MISSED BECOME else q rec COPY-IN then
   q WAKE-READER ;

: COPY-OUT ( ^queue<t> ^t -- ) {: q:^ rec:^ :}
   q 0 PLACE  rec BYTE-VIEW  q QUEUE-WIDTH @ BYTE-COPY
   q QUEUE-FIRST @ 1+ q QUEUE-CAPACITY @ mod q QUEUE-FIRST !
   -1 q QUEUE-COUNT +! ;

\ GET's step on an open queue; false when the reader is to park.
: NEXT ( ^queue<t> ^t n -- result bool ) {: q:^ rec:^ deadline:n :}
   q QUEUE-COUNT @ 0 > if
      q rec COPY-OUT  QUEUE-RESULT:ITEM true exit
   then
   TIME:MONO-NS deadline >= if QUEUE-RESULT:TIMEOUT true exit then
   q PARKS  QUEUE-RESULT:TIMEOUT false ;

\ GET's step, answering as NEXT does. It clears the reader's record first, so
\ no put after GET returns wakes a reader that is not waiting.
: LOOK ( ^queue<t> ^t n -- result bool ) {: q:^ rec:^ deadline:n :}
   false q QUEUE-PARKED !
   q QUEUE-STATE @ MATCH state
      closed OF QUEUE-RESULT:CLOSED true ENDOF
      open OF q rec deadline NEXT ENDOF
      missed OF
         q STATE-OPEN BECOME  QUEUE-RESULT:MISSED true
      ENDOF
   ;MATCH ;

public

\ n, at least 1, is how many records the room holds.
: OPEN ( ^queue<t> ^t n width<t> -- )
   {: q:^ room:^ capacity:n w :}
   q LOCK
   room BYTE-VIEW q QUEUE-ROOM !
   w width>n q QUEUE-WIDTH !
   capacity q QUEUE-CAPACITY !
   q STATE-OPEN BECOME
   q UNLOCK ;

\ The writer is not told when its record is dropped; the table says when.
: PUT ( ^queue<t> ^t -- ) {: q:^ rec:^ :}
   q LOCK
   q QUEUE-STATE @ MATCH state
      closed OF ENDOF
      open OF q rec ADD ENDOF
      missed OF ENDOF
   ;MATCH
   q UNLOCK ;

\ Waits for an item until the TIME:MONO-NS deadline n and copies it out; only
\ `item` writes to ^t. A deadline already past gets what waits without parking.
\ A halted task ends here, as in TASK:PAUSE.
: GET ( ^queue<t> ^t n -- result )
   {: q:^ rec:^ deadline:n :}
   begin
      0 TASK:HALT-UNWIND
      q LOCK  q rec deadline LOOK  q UNLOCK
      if exit then
      drop
      deadline TASK:WAIT-UNTIL drop
   again ;

: CLOSE ( ^queue<t> -- ) {: q:^ :}
   q LOCK
   q STATE-CLOSED BECOME
   q WAKE-READER
   q UNLOCK ;

;package
