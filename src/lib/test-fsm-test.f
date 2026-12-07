\ test-fsm-test.f - TEST-FSM:TABLE-MODULE on a source file written under
\ TMPDIR: a two-state table renders to its whole Table module past a table
\ and a comment its name prefixes, a PICK line renders with its pick word as
\ its next state, and a file without the named table fails the running test,
\ seen in a subject child.

require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/time.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/test/subject.f [then]
require src/lib/arena.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/test-fsm.f
require src/core/bytes.f
require src/core/exit-status.f

package TEST-FSM-TEST

PATH-CAP BUFFER: TFT-DIR-BUF
variable TFT-DIR-U
PATH-CAP BUFFER: TFT-FILE-BUF
variable TFT-FILE-U

: TFT-DIR$ ( -- str ) TFT-DIR-BUF TFT-DIR-U @ >str ;
: TFT-FILE$ ( -- str ) TFT-FILE-BUF TFT-FILE-U @ >str ;

: TFT-SOURCE ( -- str )
   SB-RESET
   S\" FSM:DEFINE DOOR-LOCK ( ^n ) lock-state lock-input\n" SB-APPEND
   S\"    IN locked LOCK-SENSE turn - >open\n" SB-APPEND
   S\"    FINAL open -\n;DEFINE\n" SB-APPEND
   S\" \\ before FSM:DEFINE DOOR ( ^n ) a b\n" SB-APPEND
   S\" \\ door\nFSM:DEFINE DOOR ( ^n ) door-state door-input\n"
   SB-APPEND
   S\"    IN shut DOOR-SENSE push - >open  hold - >shut\n" SB-APPEND
   S\"    FINAL open -\n;DEFINE\n" SB-APPEND
   S\" FSM:DEFINE GATE ( ^n ) gate-state gate-input\n" SB-APPEND
   S\"    IN shut GATE-SENSE push - PICK-GATE\n" SB-APPEND
   S\"    FINAL open -\n;DEFINE\n" SB-APPEND SB$ ;

\ The fixture file door.f in a temp dir of its own: DOOR-LOCK and a
\ comment that names DOOR before DOOR, then GATE with a PICK line.
: TFT-FIXTURE ( -- )
   s" test-fsm" FS:MKTEMP-DIR {: a:str :}
   a STR:DATA TFT-DIR-BUF a STR:LEN BYTE-COPY  a STR:LEN TFT-DIR-U !
   TFT-DIR$ s" door.f" TFT-FILE-BUF FS:JOIN-PATH TFT-FILE-U !
   TFT-FILE$ TFT-SOURCE FS:WRITE-ALL ;

: TFT-LINE ( str -- ) SB-APPEND 10 SB-APPEND-C ;

\ The lines of a Table module before its tuples: table n, model m.
: TFT-HEAD ( str str -- )
   {: n:str m:str :}
   SB-RESET s" ---- MODULE " SB-APPEND m SB-APPEND
   s" Table ----" TFT-LINE
   s" \* The lines of " SB-APPEND n SB-APPEND s" , " SB-APPEND
   TFT-FILE$ SB-APPEND s" , as <<state, input," TFT-LINE
   s" \* next state>>. A test fails unless this file is that table."
   TFT-LINE  s" Lines == {" TFT-LINE ;

\ The module TABLE-MODULE answers for DOOR as model Door.
: TFT-WANT$ ( -- str )
   s" DOOR" s" Door" TFT-HEAD
   S\"     <<\qshut\q, \qpush\q, \qopen\q>>," TFT-LINE
   S\"     <<\qshut\q, \qhold\q, \qshut\q>>" TFT-LINE
   s" }" TFT-LINE  s" ====" TFT-LINE  SB$ ;

: TFT-RENDER ( ^ARENA:arena -- )
   {: ar :}
   TFT-FILE$ s" DOOR" s" Door" ar TEST-FSM:TABLE-MODULE
   TFT-WANT$ T$= ;

: TFT-RENDERS ( -- )
   s" renders a table as its module" T-LABEL
   [: TFT-RENDER ;] ARENA:WITH ;

\ A file without the table answers an empty text.
: TFT-ABSENT ( ^ARENA:arena -- )
   {: ar :}
   TFT-FILE$ s" WINDOW" s" Window" ar TEST-FSM:TABLE-MODULE
   STR:LEN 0 T= ;

\ The module TABLE-MODULE answers for GATE, whose one line is a PICK.
: TFT-GATE$ ( -- str )
   s" GATE" s" Gate" TFT-HEAD
   S\"     <<\qshut\q, \qpush\q, \qPICK-GATE\q>>" TFT-LINE
   s" }" TFT-LINE  s" ====" TFT-LINE  SB$ ;

: TFT-PICKED ( ^ARENA:arena -- )
   {: ar :}
   TFT-FILE$ s" GATE" s" Gate" ar TEST-FSM:TABLE-MODULE
   TFT-GATE$ T$= ;

: TFT-PICK ( -- )
   s" renders a PICK line with its pick word" T-LABEL
   [: TFT-PICKED ;] ARENA:WITH ;

public

\ The subject child's half of TFT-MISSING: one failure, an empty text.
: TFT-MISSING-CHILD ( -- )
   T-RESET  [: TFT-ABSENT ;] ARENA:WITH  T-REPORT ;

private

\ Off on Windows: SUBJECT forks, and Windows has no fork.
HB-TARGET-WINDOWS? 0= [if]
\ The child src prints `test: 1 failure(s)` and exits FAILURE.
: TFT-FAILS ( str -- )
   {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc EXIT-STATUS:FAILURE T-ENDING-EXITED=
   out s" test: 1 failure(s)" STR:CONTAINS? TTRUE ;

: TFT-MISSING ( -- )
   s" fails without the table" T-LABEL
   s" TEST-FSM-TEST:TFT-MISSING-CHILD" TFT-FAILS ;
[then]
HB-TARGET-WINDOWS? [if]
: TFT-MISSING ( -- ) ;
[then]

public

: RUN ( -- )
   T-RESET
   TFT-FIXTURE
   TFT-RENDERS
   TFT-PICK
   TFT-MISSING
   TFT-DIR$ FS:REMOVE-TREE
   T-REPORT ;

;package

TEST-FSM-TEST:RUN
