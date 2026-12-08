\ time-cpu.f - the calling thread's CPU time (user and system) in `package TIME`,
\ through libc clock_gettime, or GetThreadTimes on Windows, whose FILETIMEs
\ count 100 ns units but advance only in whole clock ticks (15.625 ms by
\ default). Unlike src/lib/time.f's wall clocks it excludes time
\ preempted, waiting or asleep, but still runs slower on a slower core. It is its
\ own file so time.f stays free of src/lib/ffi-abi.f and src/lib/task.f.
\ STORAGE CLASS. TASK-LOCAL: the clock writes through pointers, so the timespec
\ and the FILETIMEs are TASK:+USER records; tasks are OS threads and share
\ nothing.

require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/time.f

package TIME

private

HB-TARGET-WINDOWS? [if]
100 constant NS-PER-UNIT

\ GetThreadTimes' four FILETIMEs, in its argument order.
STRUCTURE thread-times DERIVE addr
   FIELD created n
   FIELD ended n
   FIELD kernel n
   FIELD user n
;STRUCTURE

TASK:+USER CPU-TIMES thread-times

LIBRARY KERNEL32.dll
FUNCTION: CURRENT-THREAD GetCurrentThread ( -- n ) READ-ONLY ;FUNCTION
FUNCTION: THREAD-TIMES-CALL GetThreadTimes ( n ^u8 ^u8 ^u8 ^u8 -- i32 )
   READ-ONLY
;FUNCTION

: TIMES-CALL ( -- n )
   CURRENT-THREAD
   CPU-TIMES THREAD-TIMES-CREATED BYTE-VIEW
   CPU-TIMES THREAD-TIMES-ENDED BYTE-VIEW
   CPU-TIMES THREAD-TIMES-KERNEL BYTE-VIEW
   CPU-TIMES THREAD-TIMES-USER BYTE-VIEW THREAD-TIMES-CALL ;

public

\ Throws E-TIME-CLOCK when the clock read fails.
: THREAD-CPU-NS ( -- n )
   TIMES-CALL 0= if E-TIME-CLOCK throw then
   CPU-TIMES THREAD-TIMES-KERNEL @
   CPU-TIMES THREAD-TIMES-USER @ + NS-PER-UNIT * ;
[then]

private

HB-TARGET-WINDOWS? 0= [if]
\ CLOCK_THREAD_CPUTIME_ID is a different number on each host.
3 constant THREAD-CPU-LINUX
16 constant THREAD-CPU-MACOS

TASK:+USER CPU-SPEC TASK:timespec

PROCESS-SYMBOLS

FUNCTION: CLOCK-GETTIME-CALL clock_gettime ( n ^u8 -- i32 )
   READ-ONLY
;FUNCTION

: THREAD-CPU-CLOCK ( -- n )
   HB-TARGET-LINUX? if THREAD-CPU-LINUX else THREAD-CPU-MACOS then ;

public

\ Throws E-TIME-CLOCK when the clock read fails.
: THREAD-CPU-NS ( -- n )
   THREAD-CPU-CLOCK CPU-SPEC BYTE-VIEW CLOCK-GETTIME-CALL
   0 <> if E-TIME-CLOCK throw then
   CPU-SPEC TASK-TIMESPEC:SEC @ NS-PER-S *
   CPU-SPEC TASK-TIMESPEC:NSEC @ + ;
[then]

;package
