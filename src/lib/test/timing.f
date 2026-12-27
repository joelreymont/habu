\ timing.f - test-only: LEASTS answers the least time of five runs of each of
\ two quotations, run in turn, so a test compares how two sizes of input scale.
\ A run is timed in thread CPU nanoseconds, so descheduling adds nothing; on
\ Windows in wall nanoseconds, because its thread CPU clock moves in 15.625 ms
\ ticks, as coarse as a round or far coarser: a round takes from microseconds
\ to tens of milliseconds. On Linux the rounds run pinned to the CPU the
\ thread is on, so both least timings come from one core: on a mixed-core
\ machine each core kind takes about 1.9 times the other's time. A pinning
\ call that fails is logged with its errno and throws E-PIN.
\ STORAGE CLASS. PROCESS-WIDE: the saved and pinning masks are static; one
\ task times at a time.

require src/lib/error.f
require src/lib/memory.f
require src/lib/ffi-abi.f
require src/lib/log.f
require src/lib/time.f
require src/lib/time-cpu.f

package TIMING
private

HB-TARGET-WINDOWS? [if] : NS ( -- n ) TIME:MONO-NS ; [then]
HB-TARGET-WINDOWS? 0= [if] : NS ( -- n ) TIME:THREAD-CPU-NS ; [then]

\ The least of five runs of each quotation, in NS nanoseconds.
: ROUNDS ( [ -- ] [ -- ] -- n n ) {: a b :}
   MEM-MAX-N MEM-MAX-N  5 0 ?do
      swap  NS  a execute  NS swap -  min
      swap  NS  b execute  NS swap -  min
   loop ;

HB-TARGET-LINUX? [if]
-9950 s" a call pinning the timing thread to one CPU failed" ERROR:FAULT E-PIN
128 constant MASK-BYTES     \ one cpu_set_t: CPU_SETSIZE 1024 bits
create SAVED-MASK MASK-BYTES allot
create PIN-MASK MASK-BYTES allot

PROCESS-SYMBOLS
FUNCTION: GET-CPU sched_getcpu ( -- i32 ) ;FUNCTION
FUNCTION: GET-AFFINITY sched_getaffinity ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-AFFINITY sched_setaffinity ( n n ^u8 -- i32 ) ;FUNCTION

: PIN-CHECK ( bool str -- )
   FFI:ERRNO {: failed:bool call:str err:n :}
   failed if
      LOG:ERROR s" timing" LOG:LINE call LOG:TEXT+ s"  failed, errno " LOG:TEXT+
         err LOG:INT+ LOG:;LINE
      E-PIN throw
   then ;

\ Saves the calling thread's affinity mask (pid 0 is the caller) and pins the thread to the CPU
\ it runs on, which is below 1024 because the kernel's mask fit in MASK-BYTES.
: PIN ( -- )
   0 MASK-BYTES SAVED-MASK GET-AFFINITY 0<> s" sched_getaffinity" PIN-CHECK
   GET-CPU {: cpu:n :}
   cpu 0< s" sched_getcpu" PIN-CHECK
   MASK-BYTES 0 do 0 PIN-MASK i + c! loop
   1 cpu 8 mod lshift >U8  PIN-MASK cpu 8 / + c!
   0 MASK-BYTES PIN-MASK SET-AFFINITY 0<> s" sched_setaffinity" PIN-CHECK ;

: UNPIN ( -- )
   0 MASK-BYTES SAVED-MASK SET-AFFINITY 0<> s" sched_setaffinity" PIN-CHECK ;

public

: LEASTS ( [ -- ] [ -- ] -- n n ) {: a b :}
   PIN  [: a b ROUNDS ;] [: UNPIN ;] finally ;
[then]

HB-TARGET-LINUX? 0= [if]
public

: LEASTS ( [ -- ] [ -- ] -- n n )  ROUNDS ;
[then]

;package
