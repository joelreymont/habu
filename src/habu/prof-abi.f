\ prof-abi.f - the sampling profiler's facts the kernel and the typed profiler
\ (src/habu/profiler.f) share, package PROF-ABI: where the band lies in DATA,
\ the timer's microsecond split and the SIGALRM handler's install. The kernel
\ builds the SIGALRM entry and the timer primitive with them before
\ profiler.f loads; the profiler's own layout is profiler.f's.
require src/habu/layout.f

package PROF-ABI
public
\ The band: PROF-STATE-BYTES of state cells, then one counter per dict record.
\ The band closes the DATA region: it starts PROF-CNT-BYTES below DATA's end.
: PROF-BAND-AT ( n n -- n ) {: base:n size:n :} size PROF-CNT-BYTES - base + ;
1000000 constant USEC-PER-SEC   \ setitimer rejects a tv_usec at or above it
14  constant SIGALRM
\ SA_ONSTACK: the handler runs on the thread's alternate signal stack, the crash handler's.
$18000004 constant LINUX-SA-PROF-FLAGS   \ SA_SIGINFO | SA_ONSTACK | SA_RESTART
$0043 constant MACOS-SA-PROF-FLAGS       \ SA_ONSTACK | SA_RESTART | SA_SIGINFO

;package
