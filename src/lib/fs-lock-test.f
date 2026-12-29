\ fs-lock-test.f - advisory directory ownership across processes.
\ Run: bin/hb --load src/lib/fs-lock-test.f
\ Failure modes: a second process can take a live hold; close or process death
\ leaves a hold behind; an exec child prolongs the parent's hold; an invalid
\ descriptor is mistaken for contention; a regular file is opened as a directory;
\ WAIT returns while another process still holds the lock, or without taking it;
\ RELEASE leaves the lock held while its descriptor stays open; a shared lock
\ excludes another shared holder, or admits an exclusive one; a failed open
\ leaves an older errno in FS:ERRNO or names no path.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/reason.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/spawn.f
require src/lib/fs-lock.f
require src/lib/fs.f
require src/lib/fd.f

package FS-LOCK-TEST

create ROOT PATH-CAP allot
create FILE-PATH PATH-CAP allot
create MARK-PATH PATH-CAP allot
create SIGNAL 1 allot
variable ROOT-U
variable MARK-U

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

: SETUP ( -- )
   s" hb-fs-lock" FS:MKTEMP-DIR {: path:str :}
   path STR:DATA ROOT path STR:LEN BYTE-COPY
   path STR:LEN ROOT-U ! ;

: EXPECT-EXIT ( pid n -- ) {: status:n :}
   PROCESS:WAIT PROCESS:STATUS>RC RC>N status T= ;

: EXPECT-CLEAN ( pid -- ) EXIT-STATUS:SUCCESS EXPECT-EXIT ;

\ src/lib/fs-lock-fixture.f as the case named, on the directory.
: FIXTURE ( str -- PROCESS:request ) {: name:str :}
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG
   s" src/lib/fs-lock-fixture.f" PROCESS:ARG
   s" --" PROCESS:ARG
   name PROCESS:ARG
   ROOT$ PROCESS:ARG ;

\ Another process finds the lock held.
: EXPECT-BUSY ( -- )
   s" try" FIXTURE PROCESS:SPAWN EXIT-STATUS:FAILURE EXPECT-EXIT ;

: BUSY-AND-CLOSE ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: fd:fd :}
   fd FS-LOCK:TRY TTRUE
   EXPECT-BUSY
   fd FD>N close
   ROOT$ FS-LOCK:OPEN-DIR {: again:fd :}
   again FS-LOCK:TRY TTRUE
   again FD>N close ;

\ Off on Windows: a dead holder's lock is freed there at a time nothing bounds.
HB-TARGET-WINDOWS? 0= [if]
\ The other process ends holding the lock it took.
: DEATH-RELEASES ( -- )
   s" try" FIXTURE PROCESS:SPAWN EXPECT-CLEAN
   ROOT$ FS-LOCK:OPEN-DIR {: fd:fd :}
   fd FS-LOCK:TRY TTRUE
   fd FD>N close ;
[then]

\ The parent's WAIT starts while the holder holds the lock, so it returns only
\ after the release, when the marker exists; then the parent holds the lock
\ and a further holder's TRY answers false.
: WAIT-BLOCKS ( -- )
   ROOT$ s" released" MARK-PATH FS:JOIN-PATH MARK-U !
   FD:PIPE {: r:fd w:fd :}
   s" hold" FIXTURE
   MARK-PATH MARK-U @ >str PROCESS:ARG
   FD:STDOUT w PROCESS:FD
   PROCESS:SPAWN {: holder:pid :}
   w FD>N close
   r FD>N SIGNAL 1 SPAN:MAKE read 1 T=
   r FD>N close
   ROOT$ FS-LOCK:OPEN-DIR {: fd:fd :}
   fd FS-LOCK:WAIT
   MARK-PATH MARK-U @ >str FS:EXISTS? TTRUE
   EXPECT-BUSY
   holder EXPECT-CLEAN
   fd FD>N close ;

\ Off on Windows: it runs /bin/cat.
HB-TARGET-WINDOWS? 0= [if]
\ A spawned process stays alive after the parent closes its hold. It must not
\ keep the directory locked through exec. The child is cat reading a pipe whose
\ only write end the parent holds, so it lives until the parent closes that end.
: EXEC-ONCE ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: fd:fd :}
   fd FS-LOCK:TRY TTRUE
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:FD-CLOEXEC!  w FD:FD-CLOEXEC!
   PROC-ARGV-RESET
   s" /bin/cat" r -1 >FD -1 >FD PROC-SPAWN-ARGV-IO {: child:pid :}
   r FD>N close
   fd FD>N close
   ROOT$ FS-LOCK:OPEN-DIR {: again:fd :}
   again FS-LOCK:TRY TTRUE
   again FD>N close
   w FD>N close
   child EXPECT-CLEAN ;

\ A spawn that answers while its child still holds copies of the parent's
\ descriptors, left for the exec to close, fails the TRY in a few exchanges in
\ a hundred, so the case runs enough of them that such a spawn fails nearly
\ every run.
300 constant EXCHANGES
: EXEC-DOES-NOT-INHERIT ( -- ) EXCHANGES 0 do EXEC-ONCE loop ;
[then]
HB-TARGET-WINDOWS? [if]
: DEATH-RELEASES ( -- ) ;
: EXEC-DOES-NOT-INHERIT ( -- ) ;
[then]

\ RELEASE frees the lock while its descriptor stays open: a second open file
\ description, blocked before, takes it.
: RELEASE-FREES ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: first:fd :}
   ROOT$ FS-LOCK:OPEN-DIR {: second:fd :}
   first FS-LOCK:TRY TTRUE
   second FS-LOCK:TRY TFALSE
   first FS-LOCK:RELEASE
   second FS-LOCK:TRY TTRUE
   second FD>N close
   first FD>N close ;

\ Two descriptions hold the shared lock at once.
: SHARED-SHARES ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: first:fd :}
   ROOT$ FS-LOCK:OPEN-DIR {: second:fd :}
   first FS-LOCK:TRY-SHARED TTRUE
   second FS-LOCK:TRY-SHARED TTRUE
   second FD>N close
   first FD>N close ;

\ A shared holder keeps the exclusive lock from another description until
\ RELEASE.
: SHARED-EXCLUDES ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: first:fd :}
   ROOT$ FS-LOCK:OPEN-DIR {: second:fd :}
   first FS-LOCK:TRY-SHARED TTRUE
   second FS-LOCK:TRY TFALSE
   first FS-LOCK:RELEASE
   second FS-LOCK:TRY TTRUE
   second FD>N close
   first FD>N close ;

\ An exclusive holder keeps the shared lock from another description.
: EXCLUSIVE-EXCLUDES ( -- )
   ROOT$ FS-LOCK:OPEN-DIR {: first:fd :}
   ROOT$ FS-LOCK:OPEN-DIR {: second:fd :}
   first FS-LOCK:TRY TTRUE
   second FS-LOCK:TRY-SHARED TFALSE
   second FD>N close
   first FD>N close ;

: BAD-FD ( -- ) -1 >FD FS-LOCK:TRY drop ;
: BAD-WAIT ( -- ) -1 >FD FS-LOCK:WAIT ;
: BAD-RELEASE ( -- ) -1 >FD FS-LOCK:RELEASE ;
: BAD-DIR ( -- )
   ROOT$ s" file" FILE-PATH FS:JOIN-PATH {: u:n :}
   FILE-PATH u >str s" x" FS:WRITE-ALL
   FILE-PATH u >str FS-LOCK:OPEN-DIR FD>N close ;

\ The quotation throws want with errno in FS:ERRNO; the cause is cleared
\ first, so a stale one cannot pass.
: BAD-CAUSE ( [ -- ] n n -- ) {: want:n errno:n :}
   FS:CAUSE-CLEAR
   catch FS:ERRNO {: code:n cause:n :}
   code want T=
   cause errno T= ;

: MISSING-DIR ( -- )
   ROOT$ s" missing" FILE-PATH FS:JOIN-PATH {: u:n :}
   [: FILE-PATH u >str FS-LOCK:OPEN-DIR FD>N close ;] E-FS-OPEN FS:ENOENT BAD-CAUSE
   E-FS-OPEN REASON:TEXT$ {: t:str :}
   t FILE-PATH u >str STR:CONTAINS? TTRUE
   t FS:ENOENT FS:ERRNO$ STR:CONTAINS? TTRUE ;

: ERRORS ( -- )
   [: BAD-FD ;] E-FS-IO FS:EBADF BAD-CAUSE
   [: BAD-WAIT ;] E-FS-IO FS:EBADF BAD-CAUSE
   [: BAD-RELEASE ;] E-FS-IO FS:EBADF BAD-CAUSE
   [: BAD-DIR ;] E-FS-OPEN TTHROWSQ
   MISSING-DIR ;

: RUN ( -- )
   T-RESET SETUP
   [: BUSY-AND-CLOSE DEATH-RELEASES WAIT-BLOCKS EXEC-DOES-NOT-INHERIT RELEASE-FREES
      SHARED-SHARES SHARED-EXCLUDES EXCLUSIVE-EXCLUDES ERRORS ;] catch {: code:n :}
   ROOT$ FS:REMOVE-TREE
   code 0<> if code throw then
   T-REPORT ;

RUN
;package
