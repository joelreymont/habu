\ A failed later stack allocation leaves no earlier task mappings behind.
\ PREPARE maps three guarded stacks, then a region; an address-space limit
\ LIMIT-PAGES above the warm process admits two stacks and rejects the third's
\ reserve, whatever the region's size.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/ffi-abi.f
require src/habu/task-abi.f
require src/lib/os-limit.f

package TASK-PREP-FAIL-TEST

9 constant LIMIT-PAGES
128 constant STATM-CAP

create STATM STATM-CAP allot
variable OLD-SOFT
variable OLD-HARD
variable START-VM

PROCESS-SYMBOLS
FUNCTION: PAGE-SIZE getpagesize ( -- i32 ) ;FUNCTION

TASK:MIN-STACK TASK:TASK WORKER

: IDLE ( -- ) ;

: STATM-PAGES ( -- n )
   s" /proc/self/statm" STATM STATM-CAP FS:READ-ALL {: u:n :}
   0 u 0 do
      STATM i + c@ dup $20 = if drop unloop exit then
      $30 - swap 10 * +
   loop
   E-FS-IO throw ;

: VM-BYTES ( -- n )
   STATM-PAGES PAGE-SIZE * ;

: TCB@ ( n -- n )
   WORKER BYTE-VIEW + CELL-VIEW @ ;

: FAIL-PREPARE ( -- )
   WORKER TASK:PREPARE ;

: WARM ( -- )
   ['] IDLE WORKER TASK:ACTIVATE
   WORKER TASK:KILL ;

: SAVE-LIMIT ( -- )
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET OLD-HARD ! OLD-SOFT ! ;

: TIGHT-LIMIT ( -- )
   START-VM @ LIMIT-PAGES STACK-ABI:PAGE-BYTES * +
   OLD-HARD @ OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;

: RESTORE-LIMIT ( -- )
   OLD-SOFT @ OLD-HARD @ OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;

: LIMIT-CALL ( [ -- ] str -- ) {: call why:str :}
   call catch 0<> if why EXIT-STATUS:SYSTEM die then ;

: RUN ( -- )
   HB-TARGET-LINUX? if
      T-RESET
      WARM
      \ Before START-VM: the first limit call may map.
      [: SAVE-LIMIT ;]
      s" task-prepare-failure: cannot read address-space limit" LIMIT-CALL
      VM-BYTES START-VM !
      [: TIGHT-LIMIT ;]
      s" task-prepare-failure: cannot set address-space limit" LIMIT-CALL
      ['] FAIL-PREPARE catch {: rc:n :}
      [: RESTORE-LIMIT ;]
      s" task-prepare-failure: cannot restore address-space limit" LIMIT-CALL
      s" later task allocation is rejected" T-LABEL
      rc E-MEM-MAP T=
      s" task remains empty" T-LABEL
      TASK-ABI:STATUS-OFF TCB@ TASK-ABI:EMPTY T=
      s" failed preparation restores mapped bytes" T-LABEL
      VM-BYTES START-VM @ T=
      T-REPORT
   else
      s" test: ok" type cr
   then ;

RUN
;package
