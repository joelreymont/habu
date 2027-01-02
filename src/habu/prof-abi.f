\ prof-abi.f - the sampling profiler's facts the kernel and the typed profiler
\ (src/habu/profiler.f) share, package PROF-ABI: where the band lies in DATA,
\ the timer's microsecond split and the SIGALRM handler's install. The kernel
\ builds the SIGALRM entry and the timer primitive with them before
\ profiler.f loads; the profiler's own layout is profiler.f's.
require src/habu/layout.f

package PROF-ABI
private
EXPORT BOOT:DICT-RECORDS
EXPORT BOOT:PROF-REC-BYTES
public
\ The band: PROF-STATE-BYTES of state cells, then PROF-REC-BYTES for each record
\ the dictionary's range holds. It closes the DATA region of size bytes at base.
: PROF-BAND-AT ( n n -- n ) {: base:n size:n :}
   base size +  DICT-RECORDS PROF-REC-BYTES * -  PROF-STATE-BYTES - ;
1000000 constant USEC-PER-SEC   \ setitimer rejects a tv_usec at or above it
14  constant SIGALRM
\ SA_ONSTACK: the handler runs on the thread's alternate signal stack, the crash handler's.
$18000004 constant LINUX-SA-PROF-FLAGS   \ SA_SIGINFO | SA_ONSTACK | SA_RESTART
$0043 constant MACOS-SA-PROF-FLAGS       \ SA_ONSTACK | SA_RESTART | SA_SIGINFO

;package
