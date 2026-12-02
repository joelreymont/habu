\ fs-lock.f - advisory exclusive flock on caller-held descriptors, binding only
\ cooperating processes on one kernel. TRY never waits and answers false only
\ when another holder blocks it; WAIT retries EINTR. RELEASE unlocks the open
\ file description, so the lock goes even while another descriptor of it (a
\ forked child's copy) stays open. None owns or closes the descriptor.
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

public

: OPEN-DIR ( str -- fd )
   {: path:str :}
   path FS:>PATHZ OS-FILE:OPEN-LOCK-DIR {: opened:n :}
   opened 0 < if path FS:OPEN-CALL-FAIL then
   opened >FD ;

: TRY ( fd -- bool )
   FD>N OS-FILE:LOCK-EX OS-FILE:LOCK-NB or OS-FILE:FLOCK 0= if true exit then
   OS-FILE:ERRNO OS-FILE:EAGAIN = if false exit then
   FLOCK-FAIL ;

: WAIT ( fd -- )
   {: f:fd :}
   begin
      f FD>N OS-FILE:LOCK-EX OS-FILE:FLOCK 0= if exit then
      OS-FILE:ERRNO OS-FILE:EINTR <> if FLOCK-FAIL then
   again ;

: RELEASE ( fd -- )
   FD>N OS-FILE:LOCK-UN OS-FILE:FLOCK 0= if exit then
   FLOCK-FAIL ;

;package
