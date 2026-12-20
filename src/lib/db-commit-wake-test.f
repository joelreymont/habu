\ db-commit-wake-test.f - tasks in DB:WAKE-ON-COMMIT, on a store in a fresh
\ private directory. A waiter parks with a 10 s bound, which only a failure
\ waits out, and every handshake between tasks is bounded the same way.
\ spec/DbCommitWake.tla models the mark these cases run.
require src/lib/db.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/time.f

package DB-COMMIT-WAKE-TEST
private
TYPED-VARIABLE STORE DB:database
create RAW DB:HANDLE-BYTES allot
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
\ The key every write puts its value at.
-1 constant KEY
variable READY
variable WOKEN
variable MARKED
variable SEEN
variable A-IN
variable B-IN
variable A-OUT
variable WRITTEN
variable A-HINT
variable FIRST-HINT
variable SECOND-HINT
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-commit-wake" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: CHECK ( bool -- ) 0= if -1 throw then ;
: INIT ( -- )
   PATHS DB:CREATE-STORE
   [: KEY 0 DB:PUT ;]
   DB:WITH-TRANSACTION DB:CLOSE ;
: PUT-VALUE ( n ^DB:session -- )
   [: KEY swap DB:PUT ;] DB:UPDATE ;
: READ-VALUE ( ^DB:session -- n )
   [: KEY DB:GET CHECK ;] DB:SNAPSHOT ;
: MAIN-PUT ( n -- ) STORE [: PUT-VALUE ;] DB:WITH-SESSION ;
\ Until the cell is set: 10 s, then a failed check.
: AWAIT ( ^n -- ) {: cell:^n :}
   1000 0 do cell @ 0<> if unloop exit then 10 >MS TASK:SLEEP loop false CHECK ;
: STARTED ( [ -- ] -- ^n )
   1048576 TASK:NEW {: task:^n :} task TASK:ACTIVATE task ;
: JOINED ( ^n -- ) {: task:^n :}
   task TASK:JOIN MATCH result ok OF drop ENDOF err OF throw ENDOF ;MATCH
   task TASK:FREE ;

\ Its own write marks nothing; an unrelated wait then takes the wake of
\ main's write, and the mark still holds it, after which the task reads the
\ value main put.
: INNER ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   7 st PUT-VALUE w DB:COMMITTED? 0= CHECK
   1 READY ! 10000 >MS TASK:WAIT-MS WOKEN !
   w DB:COMMITTED? MARKED ! st READ-VALUE SEEN ! ;
: INNER-TASK ( -- )
   STORE [: dup ['] INNER DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   0 TASK:RETURN ;
: TEST-INNER ( -- )
   0 READY ! ['] INNER-TASK STARTED {: task:^n :}
   READY AWAIT 4242 MAIN-PUT task JOINED
   WOKEN @ CHECK MARKED @ CHECK SEEN @ 4242 = CHECK
   s" an inner wait takes the wake, the mark keeps the write, the value read" type cr ;

\ A links, then B; A's scope ends first, then main's write wakes B and
\ posts nothing to A.
: A-TASK ( -- )
   STORE [: [: drop 1 A-IN ! B-IN AWAIT ;] DB:WAKE-ON-COMMIT ;]
   DB:WITH-SESSION
   1 A-OUT ! WRITTEN AWAIT 0 >MS TASK:WAIT-MS A-HINT ! 0 TASK:RETURN ;
: B-PARKED ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   1 B-IN ! A-OUT AWAIT 1 READY ! 10000 >MS TASK:WAIT-MS WOKEN !
   w DB:COMMITTED? MARKED ! st READ-VALUE SEEN ! ;
: B-TASK ( -- )
   A-IN AWAIT
   STORE [: dup ['] B-PARKED DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   0 TASK:RETURN ;
: TEST-PAIR ( -- )
   0 READY ! 0 WOKEN ! 0 MARKED ! 0 SEEN ! -1 A-HINT !
   ['] A-TASK STARTED {: a:^n :} ['] B-TASK STARTED {: b:^n :}
   READY AWAIT 99 MAIN-PUT 1 WRITTEN !
   b JOINED a JOINED
   WOKEN @ CHECK MARKED @ CHECK SEEN @ 99 = CHECK A-HINT @ 0= CHECK
   s" a write wakes the waker still linked, not one whose scope ended" type cr ;

\ Two writes while the waiter is busy (TASK:SLEEP takes no wake) set one
\ mark and post one wake.
: BUSY ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   1 READY ! WRITTEN AWAIT
   w DB:COMMITTED? MARKED !
   0 >MS TASK:WAIT-MS FIRST-HINT ! 0 >MS TASK:WAIT-MS SECOND-HINT !
   st READ-VALUE SEEN ! ;
: BUSY-TASK ( -- )
   STORE [: dup ['] BUSY DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   0 TASK:RETURN ;
: TEST-COALESCE ( -- )
   0 READY ! 0 WRITTEN ! 0 MARKED ! 0 SEEN ! 0 FIRST-HINT ! -1 SECOND-HINT !
   ['] BUSY-TASK STARTED {: task:^n :}
   READY AWAIT 11 MAIN-PUT 12 MAIN-PUT 1 WRITTEN ! task JOINED
   MARKED @ CHECK FIRST-HINT @ CHECK SECOND-HINT @ 0= CHECK SEEN @ 12 = CHECK
   s" two writes to a busy waiter set one mark and post one wake" type cr ;
: CASES ( -- )
   RAW ['] INIT DB:WITH-HANDLE
   PATHS STORE DB:CONFIGURE
   TEST-INNER TEST-PAIR TEST-COALESCE ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
