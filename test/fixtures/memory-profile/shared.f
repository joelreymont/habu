\ Writes two pages of a mapping held in HELD, then forks a child that waits on
\ a pipe only the parent's exit closes, so the child outlives the parent's exit
\ snapshot and shares the pages with it then. test/memory-profile.f reads the
\ file.
require src/core/exit-status.f
require src/lib/memory.f
require src/lib/os-file.f

package MEMORY-PROFILE-SHARED
private

variable HELD
create BYTE 8 allot

: HELD-PAGES ( -- )
   8192 map-anon drop {: p:^ :}
   p NULL-PTR - HELD !
   2 0 ?do 1  p i 4096 * +  c! loop ;

public

: RUN ( -- )
   HELD-PAGES
   OS-FILE:PIPE {: r:n w:n rc:n :}
   rc 0<> if s" memory-profile shared: no pipe" EXIT-STATUS:FAILURE die then
   fork {: pid:n :}
   pid 0= if
      w OS-FILE:CLOSE
      r  BYTE 1 SPAN:MAKE  OS-FILE:READ drop
      s" " 0 die
   then
   pid 0< if s" memory-profile shared: no fork" EXIT-STATUS:FAILURE die then
   r OS-FILE:CLOSE ;

;package
MEMORY-PROFILE-SHARED:RUN
