\ fs-lock.f - advisory flock on caller-held descriptors, binding only
\ cooperating processes on one kernel. An exclusive lock (TRY, WAIT) excludes
\ every other holder; a shared lock (TRY-SHARED, WAIT-SHARED) admits other
\ shared holders and excludes only an exclusive one. TRY and TRY-SHARED never
\ wait and answer false only when another holder blocks them; WAIT and
\ WAIT-SHARED retry EINTR. RELEASE unlocks either kind for the open file
\ description, so the lock goes even while another descriptor of it (a forked
\ child's copy) stays open. None owns or closes the descriptor.
\ OPEN-DIR's descriptor is O_CLOEXEC so an exec child cannot prolong ownership.
\ Other flock failures are E-FS-IO with their errno in FS:ERRNO; an OPEN-DIR
\ failure is E-FS-OPEN stating the path, with its errno in FS:ERRNO.
\ On Windows a descriptor that holds the lock and locks again blocks on itself.
\ There a dead holder's lock is freed at a time Windows does not bound.
\ There OPEN-DIR's descriptor names the directory's lock stream, not the
\ directory, so a volume without streams cannot lock a directory.
\ STORAGE CLASS. CALLER-OWNED: the held descriptor; no module state.

require src/lib/error.f
require src/lib/fs.f
require src/lib/os-file.f

package FS-LOCK

: FLOCK-FAIL ( -- )
   OS-FILE:ERRNO FS:CAUSE! E-FS-IO throw ;

\ Take the lock op names without waiting: false when another holder blocks it.
: TRY-OP ( fd n -- bool )
   OS-FILE:LOCK-NB or swap FD>N swap OS-FILE:FLOCK 0= if true exit then
   OS-FILE:ERRNO OS-FILE:EAGAIN = if false exit then
   FLOCK-FAIL ;

\ Take the lock op names, waiting for its holders and retrying EINTR.
: WAIT-OP ( fd n -- )
   {: f:fd op:n :}
   begin
      f FD>N op OS-FILE:FLOCK 0= if exit then
      OS-FILE:ERRNO OS-FILE:EINTR <> if FLOCK-FAIL then
   again ;

public

: OPEN-DIR ( str -- fd )
   {: path:str :}
   path FS:>PATHZ OS-FILE:OPEN-LOCK-DIR {: opened:n :}
   opened 0 < if path FS:OPEN-CALL-FAIL then
   opened >FD ;

\ The exclusive lock: no other holder, shared or exclusive, while it is held.
: TRY ( fd -- bool ) OS-FILE:LOCK-EX TRY-OP ;
: WAIT ( fd -- ) OS-FILE:LOCK-EX WAIT-OP ;

\ The shared lock: any number of descriptions hold it at once, and it
\ excludes only the exclusive lock: TRY elsewhere answers false and WAIT
\ waits while one is held, and it is not granted while one is held elsewhere.
: TRY-SHARED ( fd -- bool ) OS-FILE:LOCK-SH TRY-OP ;
: WAIT-SHARED ( fd -- ) OS-FILE:LOCK-SH WAIT-OP ;

: RELEASE ( fd -- )
   FD>N OS-FILE:LOCK-UN OS-FILE:FLOCK 0= if exit then
   FLOCK-FAIL ;

;package
