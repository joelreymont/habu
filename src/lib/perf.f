\ perf.f - a process's retired user-mode instructions, counted by one CPU PMU
\ on Linux. PIN-COUNTER takes the first directory, in byte order of name,
\ under /sys/bus/event_source/devices that holds a `cpus` file, pins process
\ n, 0 the calling thread, to the CPUs it lists, and opens n's
\ PERF_COUNT_HW_INSTRUCTIONS event on that PMU through perf_event_open(2),
\ user mode only, answering its fd; where no directory holds `cpus`, the host
\ has one class of cores and the one named `cpu` counts n unpinned. A host
\ with two classes has a PMU per class, each counting only while n runs on
\ its own cores, so pinned, the one counter counts every instruction n
\ retires. COUNTED reads the count. A `cpus` list is entries `N` or `N-M`
\ split by commas, read into a cpu_set_t, CPU c bit c mod 8 of byte c/8.
\ INSTRUCTIONS pins nothing: it opens the calling thread's counter on every
\ directory holding `cpus`, else on `cpu`, runs a quotation and sums what
\ each counted while the thread ran on its cores.
\ Expected capability results are not logged: E-PMU means no CPU PMU exists
\ and E-DENIED means access to the counter was refused (EACCES or EPERM).
\ Both state the cause on the throw so a caller can run without a counter.
\ Other failures are logged with their errno or the text that failed.
\ STORAGE CLASS. CALLER-OWNED: a mask, a path, perf_event_attr, each
\ count COUNTED reads and INSTRUCTIONS's counters live in the caller's arena,
\ so tasks read counters at once.

HB-TARGET-LINUX? ?TARGET
require src/lib/error.f
require src/lib/log.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/adt/option.f

package PERF
public

-10270 constant E-FIRST
-10279 constant E-LAST
-10270 s" a CPU list holds an entry that is not N or N-M" ERROR:FAULT E-LIST
-10271 s" the process could not be pinned to the PMU's CPUs" ERROR:FAULT E-PIN
-10272 s" the kernel does not permit counting the process's instructions" ERROR:FAULT E-DENIED
-10273 s" the instruction counter could not be opened" ERROR:FAULT E-COUNTER
-10274 s" no CPU PMU holds a `cpus` file or is named cpu" ERROR:FAULT E-PMU
-10275 s" a PMU's type file holds no number" ERROR:FAULT E-TYPE
-10276 s" an instruction count could not be read" ERROR:FAULT E-READ

private

PROCESS-SYMBOLS
FUNCTION: SETAFFINITY-CALL sched_setaffinity ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: PERF-OPEN syscall ( n ^u8 n n n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: READ-CALL read ( n ^u8 n -- n ) ;FUNCTION
FUNCTION: CLOSE-CALL close ( n -- i32 ) ;FUNCTION

64 constant ATTR-BYTES          \ PERF_ATTR_SIZE_VER0: perf_event_attr to config1
1 constant HW-INSTRUCTIONS      \ PERF_COUNT_HW_INSTRUCTIONS, of type 0
32 constant PMU-SHIFT           \ PERF_PMU_TYPE_SHIFT: the PMU's type in config
\ pinned, exclude_kernel and exclude_hv: a counter the kernel cannot keep
\ on the PMU reads 0 bytes, never a partial count.
$64 constant FLAGS
8 constant FLAG-CLOEXEC         \ PERF_FLAG_FD_CLOEXEC
1 constant EPERM
13 constant EACCES
8 constant COUNT-BYTES          \ a count read with read_format 0
4096 constant FILE-BYTES        \ a sysfs file's page

: NR-PERF-OPEN ( -- n ) HB-TARGET-X86-64? if 298 else 241 then ;
: DEVICES$ ( -- str ) s" /sys/bus/event_source/devices/" ;

: FAILED ( str str n -- )
   {: what:str text:str code:n :}
   LOG:ERROR s" perf" LOG:LINE what LOG:TEXT+ s" : " LOG:TEXT+
      text LOG:TEXT+ LOG:;LINE
   code throw ;

: NO-PMU ( -- )
   REASON:OPEN DEVICES$ REASON:APPEND s" : no CPU PMU" REASON:APPEND
   E-PMU REASON:STOP ;

\ A Linux guest can have no event-source directory, or a directory with only
\ non-core events. Both lack a CPU PMU. Other listing errors stay hard.
: EACH-DEVICE ( [ &str -- ] -- ) {: q :}
   [: DEVICES$ q FS-LIST:EACH ;] catch {: code:n :}
   code FS-LIST:E-OPEN = FS:ERRNO FS:ENOENT = and if NO-PMU then
   code 0<> if code throw then ;

: ERRNO-FAILED ( str n n -- )
   {: what:str err:n code:n :}
   what err FS:ERRNO$ code FAILED ;

: CPU-NUMBER ( str str -- n )
   {: entry:str list:str :}
   entry STR:PARSE-POS MATCH option
      none OF s" CPU list" list E-LIST FAILED ENDOF
      some OF ENDOF
   ;MATCH ;

\ Sets the CPU's bit in the mask, a cpu_set_t grown to hold it.
: CPU-BIT! ( n ^VEC:vector<u8> -- )
   {: cpu:n mask:^ :}
   cpu 3 rshift {: at:n :}
   begin mask VEC:COUNT at <= while 0 mask VEC:PUSH c! repeat
   mask at VEC:AT dup c@ 1 cpu 7 and lshift or >U8 swap c! ;

: RANGE! ( str str ^VEC:vector<u8> -- )
   {: entry:str list:str mask:^ :}
   entry [char] - STR:CUT {: lo:str hi:str dash:bool :}
   lo list CPU-NUMBER {: first:n :}
   dash if hi list CPU-NUMBER else first then
   1+ first ?do i mask CPU-BIT! loop ;

: TEXT ( str ^ARENA:arena -- str )
   {: path:str a:^ :}
   a FILE-BYTES ARENA:ALLOC {: buf:^ cap:n :}
   path buf cap FS:READ-ALL {: len:n :}
   buf len >str STR:TRIM ;

: MASK ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: path:str a:^ :}
   path a TEXT {: list:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: mask:^ :}
   list [char] , [: list mask RANGE! ;] STR:EACH-SPLIT
   mask ;

: PIN ( n ^VEC:vector<u8> -- )
   {: pid:n mask:^ :}
   pid mask VEC:COUNT mask VEC:BYTES STR:DATA SETAFFINITY-CALL FFI:ERRNO
   {: got err:n :}
   got 0<> if s" sched_setaffinity" err E-PIN ERRNO-FAILED then ;

\ The path of the device's file.
: DEVICE ( str str ^ARENA:arena -- str )
   {: name:str leaf:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   DEVICES$ out VEC:APPEND name out VEC:APPEND
   leaf out VEC:APPEND out VEC:BYTES ;

: BEFORE? ( str str -- bool )
   {: name:str found:str :}
   found STR:LEN 0= name found STR:< or ;

: LISTED ( str ^str ^ARENA:arena -- )
   {: name:str found:^ a:^ :}
   name found @ BEFORE? 0= if exit then
   name s" /cpus" a DEVICE FS:EXISTS? if
      name a ARENA:COPY found !
   then ;

\ The name of the first device holding `cpus`, empty where none does.
: LISTING-PMU ( ^ARENA:arena -- str )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] str ALLOC:NEW {: found:^ :}
   s" " found !
   [: found a LISTED ;] EACH-DEVICE
   found @ ;

: PMU-TYPE ( str ^ARENA:arena -- n )
   {: name:str a:^ :}
   name s" /type" a DEVICE {: path:str :}
   path a TEXT {: text:str :}
   text STR:>NUMBER? MATCH option
      none OF path text E-TYPE FAILED ENDOF
      some OF ENDOF
   ;MATCH ;

: ATTR ( n ^ARENA:arena -- ^u8 )
   {: pmu:n a:^ :}
   a ATTR-BYTES ARENA:ALLOC drop {: attr:^ :}
   0 attr LE:U32!
   ATTR-BYTES attr 4 + LE:U32!
   pmu PMU-SHIFT lshift HW-INSTRUCTIONS or attr 8 + LE:U64!
   FLAGS attr 40 + LE:U64!
   attr ;

: DENIED ( n -- )
   FS:ERRNO$ {: why:str :}
   REASON:OPEN s" perf_event_open: " REASON:APPEND why REASON:APPEND
   E-DENIED REASON:STOP ;

: OPENED ( n n ^ARENA:arena -- n )
   {: pid:n pmu:n a:^ :}
   NR-PERF-OPEN pmu a ATTR pid -1 -1 FLAG-CLOEXEC PERF-OPEN {: fd:n :}
   fd 0 >= if fd exit then
   FFI:ERRNO {: err:n :}
   err EACCES = err EPERM = or if err DENIED then
   s" perf_event_open" err E-COUNTER ERRNO-FAILED ;

: COUNTER ( n str ^ARENA:arena -- n )
   {: pid:n name:str a:^ :}
   pid name a PMU-TYPE a OPENED ;

public

: PIN-COUNTER ( n ^ARENA:arena -- n )
   {: pid:n a:^ :}
   a LISTING-PMU {: name:str :}
   name STR:LEN 0<> if
      pid name s" /cpus" a DEVICE a MASK PIN
      pid name a COUNTER exit
   then
   s" cpu" s" /type" a DEVICE FS:EXISTS? 0= if
      NO-PMU
   then
   pid s" cpu" a COUNTER ;

: COUNTED ( n ^ARENA:arena -- n )
   {: fd:n a:^ :}
   a COUNT-BYTES ARENA:ALLOC drop {: text:^ :}
   fd text COUNT-BYTES READ-CALL {: got:n :}
   got 0< if s" read" FFI:ERRNO E-READ ERRNO-FAILED then
   got COUNT-BYTES <> if
      s" read" s" the counter could not stay on its PMU" E-READ FAILED
   then
   text LE:U64@ ;

private

\ Opens the calling thread's counter on the device if it is a core PMU.
: CORE-OPENED ( str ^VEC:vector<n> ^ARENA:arena -- )
   {: name:str fds:^ a:^ :}
   name s" /cpus" a DEVICE FS:EXISTS? 0= if exit then
   0 name a COUNTER fds VEC:PUSH ! ;

: CORES-OPEN ( ^VEC:vector<n> ^ARENA:arena -- )
   {: fds:^ a:^ :}
   [: fds a CORE-OPENED ;] EACH-DEVICE
   fds VEC:COUNT 0<> if exit then
   s" cpu" s" /type" a DEVICE FS:EXISTS? 0= if
      NO-PMU
   then
   0 s" cpu" a COUNTER fds VEC:PUSH ! ;

: SUM ( ^VEC:vector<n> ^ARENA:arena -- n )
   {: fds:^ a:^ :}
   0  fds VEC:COUNT 0 ?do fds i VEC:AT @ a COUNTED + loop ;

: CLOSED ( ^VEC:vector<n> -- )
   {: fds:^ :}
   fds VEC:COUNT 0 ?do fds i VEC:AT @ CLOSE-CALL drop loop ;

: RUN-COUNTED ( ^VEC:vector<n> ^ARENA:arena [ -- ] -- n )
   {: fds:^ a:^ q :}
   fds a CORES-OPEN
   fds a SUM  q execute  fds a SUM swap - ;

public

\ Closes its counters whether q returns or throws.
: INSTRUCTIONS ( ^ARENA:arena [ -- ] -- n )
   {: a:^ q :}
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: fds:^ :}
   [: fds a q RUN-COUNTED ;] catch {: code:n :}
   fds CLOSED
   code 0<> if drop code throw then ;

;package
