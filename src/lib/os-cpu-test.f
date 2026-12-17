\ os-cpu-test.f - the processor facts against the host's own report.
\ Run: bin/hb --load src/lib/os-cpu-test.f
\ Failure modes: a sysconf name wrong for the target, so ONLINE answers another
\ limit or throws on -1, or disagrees with getconf _NPROCESSORS_ONLN; an affinity
\ binding that reads the wrong mask size or counts its bits wrong, so ALLOWED
\ disagrees with nproc (run with OpenMP's limits unset, which nproc obeys), or
\ on macOS answers other than ONLINE; an ALLOWED-MASK whose bit for CPU c is not
\ bit c mod 8 of byte c / 8, so it disagrees with the kernel's Cpus_allowed_list;
\ on Windows ONLINE or ALLOWED disagrees with NUMBER_OF_PROCESSORS, the
\ reference there for both; a getloadavg binding that reads the wrong bytes or
\ type, so LOAD1 is garbage, nonfinite or negative, or disagrees with the
\ host's one-minute average (sysctl, /proc/loadavg).

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/ieee754.f
require src/lib/f64-text.f
require src/lib/os-cpu.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/adt/result.f
require src/lib/time.f

package OS-CPU-TEST

4096 constant OUT-CAP
32 constant SPACE-BYTE
$7FF8000000000000 constant NAN-BITS
create OUT OUT-CAP allot
create ERR OUT-CAP allot

\ The program's stdout for the argv already staged, newline trimmed; a failed
\ run answers an empty string, which no number parses from, so the case fails
\ once.
: CAPTURE$ ( str -- str )
   OUT OUT-CAP >LEN ERR OUT-CAP >LEN
   TIME:FOREVER RUN-ARGV-CAPTURE MATCH result
      ok OF PCAP-CAPTURED:UNMAKE drop LEN>N ENDOF
      err OF PCAP-FAILED:UNMAKE 2drop drop 0 ENDOF
   ;MATCH {: outu:n :}
   OUT outu >str STR:TRIM ;

HB-TARGET-WINDOWS? 0= [if]
: ONLINE$ ( -- str )
   PROC-ARGV-RESET
   s" _NPROCESSORS_ONLN" PROC-ARGV+
   s" /usr/bin/getconf" CAPTURE$ ;

\ nproc's count of this process's affinity mask, which the child inherits.
: ALLOWED$ ( -- str )
   PROC-ARGV-RESET
   s" -u" PROC-ARGV+  s" OMP_NUM_THREADS" PROC-ARGV+
   s" -u" PROC-ARGV+  s" OMP_THREAD_LIMIT" PROC-ARGV+
   s" /usr/bin/nproc" PROC-ARGV+
   s" /usr/bin/env" CAPTURE$ ;
[then]

HB-TARGET-WINDOWS? [if]
: ONLINE$ ( -- str ) s" NUMBER_OF_PROCESSORS" GETENV drop ;
: ALLOWED$ ( -- str ) s" NUMBER_OF_PROCESSORS" GETENV drop ;
[then]

HB-TARGET-LINUX? [if]
\ The kernel's list of this process's allowed CPUs, which grep, a child,
\ inherits: `Cpus_allowed_list:\t0-3,8` answers `0-3,8`.
: STATUS-LIST$ ( -- str )
   PROC-ARGV-RESET
   s" Cpus_allowed_list:" PROC-ARGV+  s" /proc/self/status" PROC-ARGV+
   s" /usr/bin/grep" CAPTURE$ [char] : STR:CUT
   {: head:str list:str found:bool :}
   list STR:TRIM ;
[then]

\ macOS prints `{ 1.23 1.10 0.98 }`, Linux `1.23 1.10 0.98 2/345 6789`.
: HOST-LOAD$ ( -- str )
   PROC-ARGV-RESET
   HB-TARGET-MACOS? if
      s" -n" PROC-ARGV+  s" vm.loadavg" PROC-ARGV+
      s" /usr/sbin/sysctl" CAPTURE$ exit
   then
   s" /proc/loadavg" PROC-ARGV+
   s" /bin/cat" CAPTURE$ ;

\ The host's one-minute average, its report's first number; an unreadable
\ report answers NaN, which no bound holds, so the case fails once.
: HOST-LOAD ( -- r )
   HOST-LOAD$ {: text:str :}
   text SPACE-BYTE 0 STR:SPLIT-NEXT drop {: next:n :}
   HB-TARGET-MACOS? if drop text SPACE-BYTE next STR:SPLIT-NEXT drop drop then
   F64-TEXT:PARSE MATCH result
      ok OF ENDOF
      err OF drop NAN-BITS IEEE754:BITS>F64 ENDOF
   ;MATCH ;


: MATCHES-GETCONF ( -- )
   OS-CPU:ONLINE {: count:n :}
   ONLINE$ STR:>NUMBER? MATCH option
      some OF count T= ENDOF
      none OF 1 0 T= ENDOF
   ;MATCH ;

\ macOS has no affinity mask, so ALLOWED is ONLINE there.
: MATCHES-NPROC ( -- )
   OS-CPU:ALLOWED {: count:n :}
   HB-TARGET-MACOS? if count OS-CPU:ONLINE T= exit then
   ALLOWED$ STR:>NUMBER? MATCH option
      some OF count T= ENDOF
      none OF 1 0 T= ENDOF
   ;MATCH ;

HB-TARGET-LINUX? [if]
variable LISTED   \ CPUs the kernel's list names
variable HITS     \ those whose bit ALLOWED-MASK sets

\ CPU c's bit in mask, false past its bytes.
: SET? ( ^VEC:vector<u8> n -- bool )
   {: mask:^ c:n :}
   c 3 rshift mask VEC:COUNT >= if false exit then
   mask c 3 rshift VEC:AT c@  c 7 and rshift  1 and 0<> ;

: CPU# ( str -- n )
   STR:>NUMBER? MATCH option some OF ENDOF none OF -1 ENDOF ;MATCH ;

\ The CPUs of one list entry, n or n-m, counted and tested in mask; an entry
\ that is no number fails once.
: ENTRY-IN ( str ^VEC:vector<u8> -- )
   {: entry:str mask:^ :}
   entry [char] - STR:CUT {: lo:str hi:str dash:bool :}
   lo CPU#  dash if hi CPU# else lo CPU# then  {: first:n last:n :}
   first 0< last 0< or if 1 0 T= exit then
   last 1+ first ?do
      1 LISTED +!  mask i SET? if 1 HITS +! then
   loop ;

: LIST-IN ( ^ARENA:arena -- )
   OS-CPU:ALLOWED-MASK {: mask:^ :}
   STATUS-LIST$ [char] , [: mask ENTRY-IN ;] STR:EACH-SPLIT ;

\ Every listed CPU's bit is set, and ALLOWED, the mask's set bits, counts no
\ other.
: MATCHES-STATUS ( -- )
   0 LISTED !  0 HITS !
   [: LIST-IN ;] ARENA:WITH
   HITS @ LISTED @ T=
   LISTED @ OS-CPU:ALLOWED T= ;
[then]
\ Only Linux has ALLOWED-MASK.
HB-TARGET-LINUX? 0= [if] : MATCHES-STATUS ( -- ) ; [then]

HB-TARGET-WINDOWS? 0= [if]
\ The kernel updates the average every few seconds, so it can step between the
\ three reads; the reads before and after bracket that step. The host prints
\ two decimals, so 0.01 covers its rounding and no more: a LOAD1 that answers
\ 0.0 fails on any host whose load is above it. LOAD1 must not be negative, and
\ a NaN or infinite LOAD1 fails these comparisons, so they also prove it finite.
: MATCHES-HOST-LOAD ( -- )
   HOST-LOAD {: before:r :}
   OS-CPU:LOAD1 {: load:r :}
   HOST-LOAD {: after:r :}
   before after f< if before after else after before then {: lo:r hi:r :}
   load 0.0 f>=  load lo 0.01 f- f>= and  load hi 0.01 f+ f<= and TTRUE ;
[then]
\ Windows has no load average, so OS-CPU has no LOAD1 there.
HB-TARGET-WINDOWS? [if] : MATCHES-HOST-LOAD ( -- ) ; [then]


: RUN ( -- )
   T-RESET
   MATCHES-GETCONF
   MATCHES-NPROC
   MATCHES-STATUS
   MATCHES-HOST-LOAD
   T-REPORT ;

RUN
;package
