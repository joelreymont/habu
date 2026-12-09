\ fs-lock-fixture.f - the other process of src/lib/fs-lock-test.f, run as
\ `hb --load src/lib/fs-lock-fixture.f -- <case> <directory> ...`.
\ `try` tries the directory's lock and exits still holding what it took: 0 when
\ it took the lock, 1 when another process holds it.
\ `hold` takes the lock, writes a byte on stdout, waits, writes the marker file
\ its last argument names and then releases. A load with no argument runs no
\ case.
require src/core/exit-status.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-lock.f
require src/lib/fd.f
require src/lib/task.f

package FS-LOCK-FIXTURE
private

\ The holder's lead over the test's WAIT. The marker proves their order, never
\ this length: a slow host that reaches WAIT late still passes, only with less
\ of a wait in between.
200 constant HOLD-MS

\ The directory's descriptor, its lock taken.
: TAKE ( -- fd )
   1 SCRIPT-ARGV$ FS-LOCK:OPEN-DIR {: fd:fd :}
   fd FS-LOCK:TRY 0= if s" " EXIT-STATUS:FAILURE die then
   fd ;

: HOLD ( -- )
   TAKE {: fd:fd :}
   FD:STDOUT s" h" FD:WRITE-FULL
   HOLD-MS >MS TASK:SLEEP
   2 SCRIPT-ARGV$ s" released" FS:WRITE-ALL
   fd FD>N close ;

public

: RUN ( -- )
   SCRIPT-ARGC 0= if exit then
   SCRIPT-ARGC 2 = if
      0 SCRIPT-ARGV$ s" try" STR:= if TAKE drop exit then
   then
   SCRIPT-ARGC 3 = if
      0 SCRIPT-ARGV$ s" hold" STR:= if HOLD exit then
   then
   s" fs-lock-fixture: try DIR, or hold DIR MARKER" EXIT-STATUS:USAGE die ;

;package

FS-LOCK-FIXTURE:RUN
