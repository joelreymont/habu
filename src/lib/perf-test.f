\ perf-test.f - PERF:INSTRUCTIONS on Linux: twice the work counts twice the
\ instructions, a count leaves the thread's CPUs as they were, and a run
\ moved onto the first CPU of each core PMU counts its work on each. On a host
\ without a CPU PMU, which the test finds for itself, PERF says so. Where access
\ is denied it fails with PERF's reason.
\ Run: bin/hb --load src/lib/perf-test.f

HB-TARGET-LINUX? ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/ffi-abi.f
require src/lib/arena.f
require src/lib/perf.f

package PERF-TEST

PROCESS-SYMBOLS
FUNCTION: AFFINITY@ sched_getaffinity ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: AFFINITY! sched_setaffinity ( n n ^u8 -- i32 ) ;FUNCTION

128 constant MASK-BYTES          \ a cpu_set_t: 1024 CPUs
create BEFORE MASK-BYTES allot
create AFTER MASK-BYTES allot
create ONE-CPU MASK-BYTES allot
16 constant FIRSTS-CAP
FIRSTS-CAP TYPED-BUFFER FIRSTS n \ each core PMU's first CPU
variable FIRSTS-N
256 constant PATH-BYTES
create PATH-BUF PATH-BYTES allot
TYPED-VARIABLE PATH-U len
64 constant LIST-BYTES
create LIST-BUF LIST-BYTES allot

: SPIN ( -- ) 0 1000000 0 ?do i + loop drop ;

: COUNT ( [ -- ] -- n ) {: q :}
   [: q PERF:INSTRUCTIONS ;] ARENA:WITH ;

\ Whether got is within a hundredth of want.
: NEAR? ( n n -- bool ) {: got:n want:n :}
   got want - abs  want 100 /  <= ;

: SAME-MASK? ( -- bool )
   true  MASK-BYTES 0 ?do BEFORE i + c@ AFTER i + c@ = and loop ;

: PIN ( n -- ) {: cpu:n :}
   MASK-BYTES 0 ?do 0 ONE-CPU i + c! loop
   1 cpu 7 and lshift >U8  ONE-CPU cpu 3 rshift + c!
   0 MASK-BYTES ONE-CPU AFFINITY! 0 T= ;

: PATH ( str -- str ) {: name:str :}
   PATH-U BUF-RESET
   s" /sys/bus/event_source/devices/" PATH-BUF PATH-BYTES PATH-U BUF-APPEND
   name PATH-BUF PATH-BYTES PATH-U BUF-APPEND
   s" /cpus" PATH-BUF PATH-BYTES PATH-U BUF-APPEND
   PATH-BUF PATH-U @ LEN>N >str ;

\ The first CPU of a list of entries `N` or `N-M` split by commas.
: FIRST-CPU ( str -- n ) {: list:str :}
   list STR:TRIM [char] , STR:CUT 2drop  [char] - STR:CUT 2drop
   STR:PARSE-POS MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ Records the first CPU of the device where it is a core PMU.
: LISTED ( str -- ) {: name:str :}
   name PATH {: path:str :}
   path FS:EXISTS? 0= if exit then
   path LIST-BUF LIST-BYTES FS:READ-ALL {: len:n :}
   LIST-BUF len >str FIRST-CPU {: cpu:n :}
   cpu 0 >= TTRUE
   FIRSTS-N @ FIRSTS-CAP < TTRUE
   cpu FIRSTS-N @ FIRSTS !  1 FIRSTS-N +! ;

\ Whether the host has a CPU PMU: one that lists its CPUs, or the one named cpu.
: CPU-PMU? ( -- bool )
   0 FIRSTS-N !
   s" /sys/bus/event_source/devices" FS:EXISTS? 0= if false exit then
   s" /sys/bus/event_source/devices/" [: LISTED ;] FS-LIST:EACH
   FIRSTS-N @ 0<>  s" /sys/bus/event_source/devices/cpu/type" FS:EXISTS?  or ;

\ SPIN on each core PMU's first CPU, or once where no device lists CPUs.
: SPIN-EACH ( -- )
   FIRSTS-N @ 0= if SPIN exit then
   FIRSTS-N @ 0 ?do i FIRSTS @ PIN SPIN loop
   0 MASK-BYTES BEFORE AFFINITY! 0 T= ;

: CHECKS ( n -- ) {: one:n :}
   s" twice the work counts twice the instructions" T-LABEL
   [: SPIN SPIN ;] COUNT  one 2 *  NEAR? TTRUE
   s" a count leaves the thread's CPUs as they were" T-LABEL
   0 MASK-BYTES BEFORE AFFINITY@ 0 T=
   [: SPIN ;] COUNT drop
   0 MASK-BYTES AFTER AFFINITY@ 0 T=
   SAME-MASK? TTRUE
   s" a run moved onto each core PMU's first CPU counts its work on each" T-LABEL
   FIRSTS-N @ 1 max {: cores:n :}
   [: SPIN-EACH ;] COUNT  one cores *  NEAR? TTRUE ;

public
: MAIN ( -- )
   T-RESET
   CPU-PMU? if [: SPIN ;] COUNT CHECKS else
      s" a host without a CPU PMU is told so" T-LABEL
      [: [: SPIN ;] COUNT drop ;] PERF:E-PMU TTHROWSQ
   then
   T-REPORT s" perf-test: ok" type cr ;
;package

PERF-TEST:MAIN
