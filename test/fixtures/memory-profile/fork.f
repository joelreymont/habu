\ Forks under `hb --memory-profile`: a child of `fork` and a child forked from
\ a task take through named words and exit; then PARENT-PAGES takes 4096 bytes,
\ only when both children exited 0, and the parent dies by SIGKILL, so only a
\ child could set the file's ended cell. test/memory-profile.f reads the file.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/process.f
require src/lib/process-fork.f
require src/lib/adt/result.f

package MEMORY-PROFILE-FORKS
private

: CHILD-PAGES ( -- ) 4096 map-anon drop drop ;
: CHILD-HEAP ( -- ) HEAP:ALLOCATOR 500 ALLOC:BYTES drop drop ;
: TASK-CHILD-PAGES ( -- ) 4096 map-anon drop drop ;
: PARENT-PAGES ( -- ) 4096 map-anon drop drop ;

variable TASK-OK

: EXITED-0? ( pid -- bool ) PROCESS:WAIT PROCESS:STATUS>RC RC>N 0= ;

: FORK-MAIN ( -- bool )
   fork {: pid:n :}
   pid 0= if CHILD-PAGES CHILD-HEAP s" " 0 die then
   pid 0 > if pid >PID EXITED-0? else false then ;

TASK:MIN-STACK TASK:TASK FORKER

: FORK-TASK ( -- )
   PROC-FORK:CHECKED {: pid:pid :}
   pid PID>N 0= if TASK-CHILD-PAGES s" " 0 die then
   pid PID>N 0 > if pid EXITED-0? TASK-OK ! then ;

public

: FORKS ( -- )
   false TASK-OK !
   FORK-MAIN {: main-ok:bool :}
   ['] FORK-TASK FORKER TASK:ACTIVATE
   FORKER TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH
   main-ok TASK-OK @ and if PARENT-PAGES then
   getpid 9 kill drop ;

;package
MEMORY-PROFILE-FORKS:FORKS
