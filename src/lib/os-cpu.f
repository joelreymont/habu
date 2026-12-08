\ os-cpu.f - processor facts the running host reports. ONLINE reads
\ sysconf(_SC_NPROCESSORS_ONLN); below one is E-ONLINE. ALLOWED counts the CPUs
\ the calling process may run on, as nproc(1) does: on Linux the set bits of
\ sched_getaffinity(2)'s mask for the calling thread, read first as a 1024-CPU
\ cpu_set_t (glibc's and musl's CPU_SETSIZE) and, while the call answers EINVAL
\ because the kernel's mask is larger, into a buffer twice the last, as
\ gnulib's nproc does; any other failure, or a count below one, is E-ALLOWED.
\ macOS has no affinity mask, so there ALLOWED is ONLINE. On Windows ONLINE is
\ GetActiveProcessorCount over every processor group, and ALLOWED counts the set
\ bits of GetProcessAffinityMask's process mask, which covers the calling
\ thread's group of at most 64; before Windows 11 and Server 2022 it is zero
\ while the process's threads span groups, and ALLOWED is then ONLINE. A failed
\ call is E-ALLOWED. Windows has no load average, so LOAD1 is absent there.
\ LOAD1 is getloadavg(3)'s first sample as binary64; a return below one is
\ E-LOAD. Each is logged with what the call answered before it throws.
\ STORAGE CLASS. CALLER-OWNED: constants only; LOAD1's sample and ALLOWED's
\ masks are MEM:WITH-BYTES scopes.

require src/lib/ffi-abi.f
require src/lib/ieee754.f
require src/lib/memory.f
require src/lib/log.f

package OS-CPU
public

-9550 constant E-FIRST
-9559 constant E-LAST
-9550 s" the host reported no online processor, or its call failed" ERROR:FAULT E-ONLINE
-9551 s" getloadavg reported no sample, or failed" ERROR:FAULT E-LOAD
-9552 s" the affinity mask named no allowed processor, or its call failed" ERROR:FAULT E-ALLOWED

private

8 constant SAMPLE-BYTES     \ one C double
128 constant MASK-BYTES     \ the first mask tried, one cpu_set_t: CPU_SETSIZE 1024 bits
22 constant EINVAL          \ Linux's, on both architectures

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: SYSCONF-CALL sysconf ( n -- n ) READ-ONLY ;FUNCTION
FUNCTION: GETLOADAVG-CALL getloadavg ( ^u8 n -- i32 ) READ-ONLY ;FUNCTION
\ _SC_NPROCESSORS_ONLN is 58 in the macOS SDK's unistd.h, 84 on Linux on both
\ architectures (musl unistd.h, glibc bits/confname.h).
58 constant ONLN-MACOS
84 constant ONLN-LINUX
: ONLN ( -- n )
   HB-TARGET-MACOS? if ONLN-MACOS else ONLN-LINUX then ;
[then]
HB-TARGET-LINUX? [if]
FUNCTION: AFFINITY-CALL sched_getaffinity ( n n ^u8 -- i32 ) READ-ONLY ;FUNCTION
[then]
HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: CURRENT-PROCESS GetCurrentProcess ( -- n ) READ-ONLY ;FUNCTION
FUNCTION: ACTIVE-COUNT GetActiveProcessorCount ( n -- u32 ) READ-ONLY ;FUNCTION
$FFFF constant ALL-GROUPS   \ winnt.h's ALL_PROCESSOR_GROUPS
FUNCTION: AFFINITY-CALL GetProcessAffinityMask ( n ^u8 ^u8 -- i32 )
   READ-ONLY
;FUNCTION
[then]

\ A call's answer the host gave in place of a fact, logged.
: REJECTED ( str n -- ) {: what:str got:n :}
   LOG:ERROR s" os-cpu" LOG:LINE what LOG:TEXT+ s"  answered " LOG:TEXT+
      got LOG:INT+ LOG:;LINE ;

HB-TARGET-WINDOWS? 0= [if]
: SAMPLE ( ^u8 NUM:alloc-byte-len -- r )
   drop {: buf :}
   buf 1 GETLOADAVG-CALL {: got :}
   got 1 < if s" getloadavg" got REJECTED E-LOAD throw then
   buf CELL-VIEW @ IEEE754:BITS>F64 ;
[then]

\ The set bits of x.
: BITS ( n -- n )
   0 swap begin dup 0<> while dup 1- and swap 1+ swap repeat drop ;

HB-TARGET-LINUX? [if]
\ The set bits of the calling thread's affinity mask, read into buf of bytes
\ bytes (pid 0 is the caller), and true; 0 and false when the kernel's mask is
\ larger than bytes (EINVAL).
: MASK ( n ^u8 NUM:alloc-byte-len -- n bool )
   drop {: bytes:n buf :}
   0 bytes buf AFFINITY-CALL FFI:ERRNO {: got err:n :}
   got 0<> if
      err EINVAL <> if s" sched_getaffinity's errno" err REJECTED E-ALLOWED throw then
      0 false
   else
      0 bytes 0 ?do buf i + CELL-VIEW @ BITS + 1 cells +loop true
   then ;
[then]

HB-TARGET-WINDOWS? [if]
16 constant MASKS-BYTES    \ the process's and the system's DWORD_PTR masks

\ The set bits of the process's mask, read with the system's into buf.
: PROCESS-MASK ( ^u8 NUM:alloc-byte-len -- n )
   drop {: buf :}
   CURRENT-PROCESS buf buf CELL + AFFINITY-CALL FFI:ERRNO {: ok err:n :}
   ok 0= if
      s" GetProcessAffinityMask's error" err REJECTED E-ALLOWED throw
   then
   buf CELL-VIEW @ BITS ;
[then]

public

HB-TARGET-WINDOWS? 0= [if]
: ONLINE ( -- n )
   ONLN SYSCONF-CALL {: count:n :}
   count 1 < if s" sysconf" count REJECTED E-ONLINE throw then
   count ;
[then]

HB-TARGET-WINDOWS? [if]
: ONLINE ( -- n )
   ALL-GROUPS ACTIVE-COUNT {: count:n :}
   count 0= if s" GetActiveProcessorCount" count REJECTED E-ONLINE throw then
   count ;
[then]

HB-TARGET-LINUX? [if]
: ALLOWED ( -- n )
   MASK-BYTES begin
      dup dup MEM:BYTES-ALLOC-LEN [: MASK ;] MEM:WITH-BYTES 0=
   while drop 2 * repeat
   nip {: count:n :}
   count 1 < if s" sched_getaffinity's mask" count REJECTED E-ALLOWED throw then
   count ;
[then]

HB-TARGET-MACOS? [if]
: ALLOWED ( -- n ) ONLINE ;
[then]

HB-TARGET-WINDOWS? [if]
: ALLOWED ( -- n )
   MASKS-BYTES MEM:BYTES-ALLOC-LEN [: PROCESS-MASK ;] MEM:WITH-BYTES
   dup 0= if drop ONLINE then ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: LOAD1 ( -- r )
   SAMPLE-BYTES MEM:BYTES-ALLOC-LEN [: SAMPLE ;] MEM:WITH-BYTES ;
[then]

;package
