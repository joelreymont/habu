\ db-test.f - DB's COMMIT-PUBLICATION table is spec/DbCommitTable.tla whole,
\ the lines spec/Db.tla's DataSync and RootSync take; and the writer turn
\ spec/DbTurn.tla models, which DB:WRITE takes, run by tasks whose writes
\ queue behind a holder's write on a store in a fresh private directory.
\ A grant racing a halt is the scheduler's to make: TLC alone checks it.
\ Run: bin/hb --load src/lib/db-test.f

require src/core/exit-status.f
require src/lib/test-fsm.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/db.f

package DB-TEST

HB-TARGET-LINUX? [if]
\ A case acts once its waiters are parked in the turn's FIFO, which no
\ public word answers: a waiter parks in TASK:WAIT, futex(2), and nothing
\ else in a case blocks there, so TEST-WAIT:FUTEX-BLOCKED rises by one as
\ each waiter parks.
TYPED-VARIABLE TDB DB:database
variable SEEN      \ the served waiters' ids, one decimal digit each
variable STARTED   \ waiters that began
variable BASE      \ threads in futex(2) before the case's first waiter
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create MAKER DB:HANDLE-BYTES allot
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;

\ A fresh private directory holding a new, empty store.
: STORE-SETUP ( -- )
   s" hb-db-turn" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   MAKER [: PAGES$ ROOT$ DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;

: CASE-RESET ( -- )
   0 SEEN !  0 STARTED !  TEST-WAIT:FUTEX-BLOCKED BASE ! ;

\ A write on the store through a session of its own, as each task leases.
: TURN-WRITE ( R [ R -- S ] -- S ) {: body :}
   TDB [: body DB:WRITE ;] DB:WITH-SESSION ;
: TURN-UPDATE ( R [ R -- S ] -- S ) {: body :}
   TDB [: body DB:UPDATE ;] DB:WITH-SESSION ;

\ Under the turn, so the waiters' writes never overlap.
: SERVE ( n -- ) SEEN @ 10 * + SEEN ! ;

: WAITER ( n -- )
   1 STARTED atomic@ + STARTED atomic!
   [: SERVE ;] TURN-WRITE
   0 TASK:RETURN ;

\ Starts the waiter, the case's k-th, and answers it once it is parked;
\ one that ended instead fails the case.
: QUEUED ( [ -- ] n -- ^n ) {: body k:n :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   body t TASK:ACTIVATE
   STARTED k t TEST-WAIT:FOR-CELL
   [: BASE @ k + TEST-WAIT:FUTEX-BLOCKED <= t TASK:DONE? or ;]
   TEST-WAIT:POLL
   t TASK:DONE? TFALSE
   t ;

: JOINED ( ^n -- ) {: t:^ :}
   t TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF throw ENDOF
   ;MATCH
   t TASK:FREE ;

: ORDER-BODY ( -- ^n ^n ^n )
   [: 1 WAITER ;] 1 QUEUED
   [: 2 WAITER ;] 2 QUEUED
   [: 3 WAITER ;] 3 QUEUED ;

: ORDER-CASE ( -- )
   s" writes behind the holder's write are granted in arrival order" T-LABEL
   CASE-RESET
   [: ORDER-BODY ;] TURN-WRITE {: a:^ b:^ c:^ :}
   a JOINED b JOINED c JOINED
   SEEN @ 123 T= ;

\ The second waiter is killed while it waits; it leaves no record behind.
: KILL-BODY ( -- ^n ^n ^n )
   [: 1 WAITER ;] 1 QUEUED
   [: 2 WAITER ;] 2 QUEUED {: b:^ :}
   [: 3 WAITER ;] 3 QUEUED {: c:^ :}
   b TASK:KILL
   b c ;

: KILL-CASE ( -- )
   s" a queued writer killed leaves the queue, the rest still served" T-LABEL
   CASE-RESET
   [: KILL-BODY ;] TURN-WRITE {: a:^ b:^ c:^ :}
   a JOINED c JOINED b TASK:FREE
   SEEN @ 13 T= ;

: NESTED ( -- ) [: ;] TURN-WRITE ;

7 constant BUSY-KEY
77 constant BUSY-VALUE

\ The holder's write puts a key, its nested write fails, twice, and a
\ waiter that arrives between parks: the turn stays the holder's.
: BUSY-BODY ( -- ^n )
   BUSY-KEY BUSY-VALUE DB:PUT
   [: NESTED ;] DB:E-BUSY TTHROWS
   [: 1 WAITER ;] 1 QUEUED
   [: NESTED ;] DB:E-BUSY TTHROWS
   SEEN @ 0 T= ;

: BUSY-READ ( -- n bool )
   TDB [: [: BUSY-KEY DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;

: BUSY-CASE ( -- )
   s" a write nested in the holder's is E-BUSY, the outer commits" T-LABEL
   CASE-RESET
   [: BUSY-BODY ;] TURN-UPDATE JOINED
   SEEN @ 1 T=
   BUSY-READ TTRUE BUSY-VALUE T=
   NESTED ;

\ A write whose body throws gives the turn back: the next write runs.
: THROW-CASE ( -- )
   s" a write whose body throws gives the turn back" T-LABEL
   [: [: DB:E-STATE throw ;] TURN-WRITE ;] DB:E-STATE TTHROWS
   NESTED ;

: TURN-CASES ( -- )
   STORE-SETUP
   [: PAGES$ ROOT$ TDB DB:CONFIGURE
      ORDER-CASE KILL-CASE BUSY-CASE THROW-CASE ;]
   [: DIR$ FS:REMOVE-TREE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
\ FUTEX-BLOCKED reads Linux's /proc: elsewhere the turn's cases do not run.
: TURN-CASES ( -- ) ;
[then]

: RUN ( -- )
   T-RESET
   s" src/lib/db.f" s" COMMIT-PUBLICATION" s" DbCommit" TEST-FSM:TABLE-IS-MODEL
   TURN-CASES
   T-REPORT ;

RUN
;package
