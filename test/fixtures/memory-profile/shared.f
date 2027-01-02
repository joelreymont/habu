\ Writes two pages of a mapping, then ends while a child spawn-io is starting
\ still shares them. The child execs a file this process holds a write lease
\ on, so its open waits until this process's end gives the lease up; the
\ kernel tells the holder by SIGURG, whose default is to do nothing.
\ test/memory-profile.f reads the profile.
require src/core/exit-status.f
require src/lib/memory.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/task.f

package MEMORY-PROFILE-SHARED
private

\ include/uapi/linux/fcntl.h and include/uapi/asm-generic/fcntl.h
10 constant F-SETSIG
1024 constant F-SETLEASE
1025 constant F-GETLEASE
1 constant F-WRLCK
23 constant SIGURG
493 constant MODE-0755

create PATHZ 4096 allot

: HELD-PAGES ( -- )
   8192 map-anon drop {: p:^ :}
   2 0 ?do 1  p i 4096 * +  c! loop ;

\ PATHZ's file made, empty and executable, and leased: its descriptor.
: LEASED ( -- n )
   PATHZ FS:O-RDWR FS:O-CREAT or MODE-0755 OS-FILE:OPEN {: fd:n :}
   fd 0< if s" memory-profile shared: no file" EXIT-STATUS:FAILURE die then
   fd F-SETSIG SIGURG fcntl drop
   fd F-SETLEASE F-WRLCK fcntl 0<> if
      s" memory-profile shared: no lease" EXIT-STATUS:FAILURE die
   then
   fd ;

: STARTING ( -- )
   PATHZ -1 -1 -1 spawn-io drop
   s" memory-profile shared: the start ended" EXIT-STATUS:FAILURE die ;

public

: RUN ( -- )
   HELD-PAGES
   s" memory-profile-shared" FS:MKTEMP-DIR {: dir:str :}
   dir s" leased" PATHZ FS:JOIN-PATH drop
   LEASED {: fd:n :}
   TASK:MIN-STACK TASK:NEW ['] STARTING swap TASK:ACTIVATE
   \ The lease reads as one being given up once the child's open waits on it.
   begin fd F-GETLEASE 0 fcntl F-WRLCK = while TASK:PAUSE repeat
   dir FS:REMOVE-TREE ;

;package
MEMORY-PROFILE-SHARED:RUN
