\ os-memory.f - the running host's memory facts that are not image ABI
\ constants. PAGE-SIZE reports the host's page size for OS mappings; Habu's
\ guard window uses the fixed STACK-ABI:PAGE-BYTES and PROT-PAGE-MAX instead.
\ AVAILABLE answers the bytes this process can still be given without
\ swapping, read at the call. On Linux it is the least of the /proc/meminfo
\ line `MemAvailable: <n> kB` (proc(5), Linux 3.14 and later), n times 1024,
\ and the cgroup v2 headroom (cgroups(7)) of the cgroup the `0::/<path>`
\ line of /proc/self/cgroup names under /sys/fs/cgroup and of each of its
\ ancestors, the root included: in a cgroup namespace the root is the
\ container's cgroup. A cgroup's headroom is memory.max minus its use, at
\ least 0; its use is memory.current minus memory.stat's `active_file <n>`
\ and `inactive_file <n>` lines, at least 0, so page cache the kernel can
\ reclaim counts as available, as MemAvailable counts it. A memory.max of
\ `max`, or a memory.max or memory.current that is missing, cannot be
\ read, holds no decimal count fitting a cell or has a path past PATH-CAP,
\ sets no limit at its cgroup; such a memory.stat subtracts nothing, and
\ one of its two lines that is missing or holds no such count subtracts
\ nothing; a /proc/self/cgroup that cannot be read or has no
\ `0::/` line leaves MemAvailable's answer. Each of these files is read
\ whole, whatever its size; one that is not a regular file cannot be read.
\ On Windows it is GlobalMemoryStatusEx's ullAvailPhys. On macOS it is, as
\ MemAvailable is, the memory the OS can give without paging out a process's
\ data: the free, speculative, purgeable and file-backed pages
\ host_statistics64's HOST_VM_INFO64 counts, each once, times the kernel page
\ size host_page_size answers; the reference to the host port mach_host_self
\ adds is given back. The processes that are not Apple's share one budget per
\ answer size: past the first 2 to 10 asks in a second, any of them gets the
\ last reading one of them was given, at most a second old (xnu
\ osfmk/kern/host.c, rate_limit_host_statistics). A host with no
\ /proc/meminfo or no MemAvailable line, a count that is not decimal kB
\ fitting a cell once scaled, a failed GlobalMemoryStatusEx, or a failed
\ mach_host_self, host_statistics64, host_page_size, lookup of
\ mach_task_self_ or mach_port_deallocate throws E-AVAILABLE stating which
\ (REASON:TEXT$). /proc/meminfo is read whole, whatever its size; one it
\ cannot open or read, or that is not a regular file, throws FS's code
\ (E-FS-OPEN, E-FS-IO, E-FS-STAT).
\ LIMIT answers the most bytes this process can be given, read at the call.
\ On Linux it is the least of the /proc/meminfo line `MemTotal: <n> kB`, n
\ times 1024, and the memory.max of each cgroup AVAILABLE walks, the root
\ included; a memory.max that sets no limit for AVAILABLE sets none here.
\ On Windows it is GlobalMemoryStatusEx's ullTotalPhys. On macOS it is the
\ machine's memory, as on Linux where no cgroup limits the process:
\ sysconf(_SC_PHYS_PAGES) times the page size; a count below one throws
\ E-LIMIT. A host with no /proc/meminfo or no MemTotal line, a count that is
\ not decimal kB fitting a cell once scaled, or a failed GlobalMemoryStatusEx,
\ throws E-LIMIT stating which (REASON:TEXT$). A /proc/meminfo it cannot
\ read throws FS's code as for AVAILABLE.
\ TOUCHED+ answers which host pages of a range in an anonymous private
\ mapping the process has touched, so a caller reads only those: a byte
\ outside them reads as zero, which holds only in anonymous memory. On Linux
\ it reads the range's /proc/self/pagemap entries (proc(5)), 8 bytes per
\ page at the page's index times 8, a chunk at a time; a page is touched when
\ its entry sets bit 63 (present) or 62 (swapped). Bit 55 (soft-dirty) can be
\ set on a page never touched, so the mask names those two only. A read that
\ fails throws FS's code. On macOS it answers the whole range as one run.
\ On Windows, whose data region commits a page on its first read or write, it
\ answers the runs of VirtualQuery's regions whose State is MEM_COMMIT,
\ adjacent ones merged; a VirtualQuery that answers 0 throws E-TOUCHED.
\ WATCH starts write tracking over the whole host pages of a range in one
\ private anonymous mapping and answers true, or false where the host cannot
\ track. WRITTEN+ appends, in TOUCHED+'s form, the pages of a range written
\ since the last TAKE-WRITTEN+ over them; TAKE-WRITTEN+ appends the same and
\ forgets the whole pages holding the range, though both clip their runs to
\ it. Until the first take both answer the pages touched before WATCH too.
\ Before any WATCH, after one that answered false, and on macOS and Windows,
\ both answer what TOUCHED+ answers.
\ On Linux the first WATCH opens a userfaultfd (userfaultfd(2), user faults
\ only) in asynchronous write-protect mode (UFFD_FEATURE_WP_ASYNC) and
\ /proc/self/pagemap, both close-on-exec: all three succeed and the process
\ tracks, else it cannot and closes what it opened; either lasts for the
\ process. Each WATCH registers its pages for write protection; each ask
\ asks PAGEMAP_SCAN (linux/fs.h) for the written pages that are present or
\ swapped, and a take write-protects them again. WATCH protects nothing
\ itself and leaves that to the first take: protecting the whole range marks
\ its empty entries too, and every later ask then walks the whole mapping
\ instead of the touched pages. While tracking, a register or ask that
\ fails, one over pages no WATCH registered among them, throws E-TOUCHED
\ naming the call and the errno's text, such as `PAGEMAP_SCAN: Operation not
\ permitted`, the errno in FS:ERRNO.
\ STORAGE CLASS. CALLER-OWNED: constants only; AVAILABLE and LIMIT read
\ /proc/meminfo, /proc/self/cgroup and the cgroup files into heap vectors
\ they free before they answer, and the cgroup files' paths, on Windows the
\ status record and on macOS AVAILABLE the VM statistics and page size, into
\ MEM:WITH-BYTES scopes, PAGE-SIZE on Windows the system record into one,
\ TOUCHED+ the entries, or on Windows the region record, into one and its
\ walk into a MEM:WITH-RECORD; WATCH its ioctl arguments, an ask its
\ PAGEMAP_SCAN argument and regions, into one.
\ PROCESS-WIDE: the tracking state and its two descriptors, for the
\ process's life; a build leaves them out.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/vector.f

package OS-MEMORY
private
-9310 constant E-FIRST
-9319 constant E-LAST
public
-9310 s" the host reports no available memory" ERROR:FAULT E-AVAILABLE
-9311 s" the host cannot say which pages of a range are touched" ERROR:FAULT E-TOUCHED
-9312 s" the host reports no total memory" ERROR:FAULT E-LIMIT

private

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: PAGE-SIZE-CALL getpagesize ( -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: SYSCALL-CALL syscall ( n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: IOCTL-CALL ioctl ( n n ^u8 -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: OPEN-CALL open ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: SYSCONF-CALL sysconf ( n -- n ) READ-ONLY ;FUNCTION
\ _SC_PHYS_PAGES is 200 in Apple's Libc include/unistd.h
\ (github.com/apple-oss-distributions/Libc).
200 constant PHYS-PAGES-MACOS
\ host_statistics64(mach_host_self(), HOST_VM_INFO64, info, &count) fills
\ info with xnu's struct vm_statistics64 up to count integer_t, counts of
\ pages, and writes how many it filled to count; the flavor and count are
\ osfmk/mach/host_info.h's, the offsets osfmk/mach/vm_statistics.h's
\ (github.com/apple-oss-distributions/xnu).
FUNCTION: HOST-SELF-CALL mach_host_self ( -- u32 ) READ-ONLY ;FUNCTION
FUNCTION: HOST-STATS-CALL host_statistics64 ( u32 n ^u8 ^u8 -- i32 ) READ-ONLY ;FUNCTION
\ host_page_size(host, &size) writes the kernel's page size, vm_size_t, to
\ size: libSystem answers vm_kernel_page_size (libsyscall/mach/mach_init.c),
\ the unit of the VM statistics, where getpagesize answers the user page size.
FUNCTION: HOST-PAGE-CALL host_page_size ( u32 ^u8 -- i32 ) READ-ONLY ;FUNCTION
\ mach_port_deallocate(task, name) gives back one reference to name's right.
FUNCTION: PORT-FREE-CALL mach_port_deallocate ( u32 u32 -- i32 ) READ-ONLY ;FUNCTION
CAST: >U32-PTR ( n -- ^u32 )
4 constant VM-INFO64         \ HOST_VM_INFO64
38 constant VM-COUNT         \ HOST_VM_INFO64_REV1_COUNT, external_page_count's revision
VM-COUNT 4 * constant VM-BYTES
VM-BYTES constant VM-PAGE    \ host_page_size's size, u64, past the statistics
VM-PAGE 8 + constant VM-AT   \ host_statistics64's count, u32
0 constant VM-FREE           \ free_count, u32; the speculative pages among it
88 constant VM-PURGEABLE     \ purgeable_count, u32
92 constant VM-SPECULATIVE   \ speculative_count, u32
136 constant VM-EXTERNAL     \ external_page_count, u32; the speculative among it

1024 constant KB
$7FFFFFFFFFFFFFFF KB / constant KB-MAX    \ the most kB a cell holds as bytes

: MEMINFO$ ( -- str ) s" /proc/meminfo" ;
\ The keys of /proc/meminfo's lines AVAILABLE and LIMIT read.
: AVAIL-KEY$ ( -- str ) s" MemAvailable:" ;
: TOTAL-KEY$ ( -- str ) s" MemTotal:" ;
[then]

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: SYSTEM-INFO GetSystemInfo ( ^u8 -- ) READ-ONLY ;FUNCTION
FUNCTION: MEMORY-STATUS GlobalMemoryStatusEx ( ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: REGION-QUERY VirtualQuery ( n ^u8 n -- n ) READ-ONLY ;FUNCTION

48 constant INFO-BYTES      \ SYSTEM_INFO
4 constant INFO-PAGE        \ its dwPageSize, u32
64 constant STATUS-BYTES    \ MEMORYSTATUSEX, also its dwLength
8 constant STATUS-TOTAL     \ its ullTotalPhys, u64
16 constant STATUS-AVAIL    \ its ullAvailPhys, u64
48 constant REGION-BYTES    \ MEMORY_BASIC_INFORMATION; BaseAddress at 0
24 constant REGION-SIZE     \ its RegionSize, u64
32 constant REGION-STATE    \ its State, u32
$1000 constant MEM-COMMIT   \ the State of a committed region

: INFO-PAGE@ ( ^u8 NUMBER:alloc-byte-len -- n )
   drop {: buf:^ :}
   buf SYSTEM-INFO  buf INFO-PAGE + LE:U32@ ;

: PAGE-SIZE-CALL ( -- n )
   INFO-BYTES MEM:BYTES-ALLOC-LEN [: INFO-PAGE@ ;] MEM:WITH-BYTES ;

\ The u64 at offset at of the status record in buf; a failed call throws
\ code.
: STATUS@ ( ^u8 NUMBER:alloc-byte-len n n -- n )
   {: buf:^ cap at:n code:n :}
   STATUS-BYTES buf LE:U32!
   buf MEMORY-STATUS 0= if
      s" GlobalMemoryStatusEx failed" code REASON:THROW
   then
   buf at + LE:U64@ ;

: STATUS-READ ( n n -- n ) {: at:n code:n :}
   STATUS-BYTES MEM:BYTES-ALLOC-LEN [: at code STATUS@ ;] MEM:WITH-BYTES ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ True when text holds the key at offset i, at the start of a line.
: KEY-AT? ( str n str -- bool ) {: s:str i:n key:str :}
   i 0 > if s STR:DATA i + 1- c@ STR:LF <> if false exit then then
   s STR:DATA i + s STR:LEN i - >str key STR:STARTS-WITH? ;

\ The offset just past the key at the start of one of the text's lines,
\ or -1.
: KEY-AFTER ( str str -- n ) {: s:str key:str :}
   s STR:LEN 0 ?do
      s i key KEY-AT? if i key STR:LEN + unloop exit then
   loop -1 ;

\ Throws code with the text before, the key's name, then the text after;
\ the name is the key less its colon.
: KEY-FAIL ( str str str n -- )
   {: before:str key:str after:str code:n :}
   REASON:OPEN  before REASON:APPEND
   key STR:DATA key STR:LEN 1- >str REASON:APPEND
   after REASON:APPEND  code REASON:STOP ;

\ The offset just past the key of the text's line it starts; its absence
\ throws code.
: KEY-END ( str str n -- n )
   {: s:str key:str code:n :}
   s key KEY-AFTER dup 0 < if
      s" /proc/meminfo has no " key s"  line" code KEY-FAIL
   then ;

\ The text up to its first LF.
: LINE-OF ( str -- str ) {: s:str :}
   s STR:LF STR:INDEX-OF MATCH option
      none OF s ENDOF
      some OF IDX>N s STR:DATA swap >str ENDOF
   ;MATCH ;

\ The bytes a trimmed `<n> kB` field of the key's line states; a field
\ that is not one throws code.
: FIELD-BYTES ( str str n -- n )
   {: s:str key:str code:n :}
   s s"  kB" STR:ENDS-WITH? 0= if
      s" " key s"  is not in kB" code KEY-FAIL
   then
   s STR:DATA s STR:LEN 3 - >str STR:RTRIM STR:PARSE-POS MATCH option
      none OF s" " key s"  is not a decimal count" code KEY-FAIL ENDOF
      some OF ENDOF
   ;MATCH {: kb:n :}
   kb KB-MAX > if s" " key s"  overflows a cell" code KEY-FAIL then
   kb KB * ;

: TEXT-BYTES ( str str n -- n )
   {: s:str key:str code:n :}
   s key code KEY-END {: at:n :}
   s STR:DATA at + s STR:LEN at - >str LINE-OF STR:TRIM
   key code FIELD-BYTES ;

: READ-BYTES ( ^VEC:vector<u8> str n -- n )
   {: v:^ key:str code:n :}
   MEMINFO$ v FS:READ-FILE+ 0= if
      s" the host has no /proc/meminfo" code REASON:THROW
   then
   v VEC:BYTES key code TEXT-BYTES ;

\ The bytes /proc/meminfo's line of the key states, the file read whole; a
\ missing file or line, or a field that is not decimal kB fitting a cell,
\ throws code.
: MEMINFO-BYTES ( str n -- n ) {: key:str code:n :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: v key code READ-BYTES ;] [: v VEC:DELETE ;] finally ;

\ The task port name libSystem's mach_task_self_ holds. Reading it adds no
\ reference; mach_task_self(), task_self_trap, would add one.
: TASK-PORT ( -- u32 )
   FFI:PROCESS-HANDLE s\" mach_task_self_\z" STR:DATA FFI:DLSYM
   dup 0= if drop s" dlsym of mach_task_self_ failed" E-AVAILABLE REASON:THROW then
   >U32-PTR @ ;

: PORT-FREE ( u32 u32 -- )
   PORT-FREE-CALL 0<> if
      s" mach_port_deallocate failed" E-AVAILABLE REASON:THROW
   then ;

\ The bytes of the free, purgeable and file-backed pages the VM statistics
\ read into buf count, its count cell past them. The speculative pages are
\ in both free_count (vm_statistics.h) and external_page_count (xnu
\ osfmk/vm/vm_resident.c, vm_page_speculate), so they are taken out once.
\ The host port reference mach_host_self adds is given back however
\ host_statistics64 and host_page_size end; mach_host_self answers
\ MACH_PORT_NULL, holding no reference, when it fails (xnu
\ osfmk/kern/ipc_host.c, host_self_trap).
: AVAIL-MACOS ( ^u8 NUMBER:alloc-byte-len -- n )
   drop {: buf:^ :}
   TASK-PORT {: task:u32 :}
   VM-COUNT buf VM-AT + LE:U32!
   HOST-SELF-CALL {: host:u32 :}
   host 0= if s" mach_host_self failed" E-AVAILABLE REASON:THROW then
   [: host VM-INFO64 buf buf VM-AT + HOST-STATS-CALL 0<> if
         s" host_statistics64 failed" E-AVAILABLE REASON:THROW
      then
      host buf VM-PAGE + HOST-PAGE-CALL 0<> if
         s" host_page_size failed" E-AVAILABLE REASON:THROW
      then ;]
   [: task host PORT-FREE ;] finally
   buf VM-FREE + LE:U32@  buf VM-SPECULATIVE + LE:U32@ -
   buf VM-PURGEABLE + LE:U32@ +  buf VM-EXTERNAL + LE:U32@ +
   buf VM-PAGE + LE:U64@ * ;

: SELF-CGROUP$ ( -- str ) s" /proc/self/cgroup" ;
: CGROUP-ROOT$ ( -- str ) s" /sys/fs/cgroup" ;
: V2-KEY$ ( -- str ) s" 0::" ;
: LIMIT$ ( -- str ) s" memory.max" ;
: USED$ ( -- str ) s" memory.current" ;
: STAT$ ( -- str ) s" memory.stat" ;
: ACTIVE$ ( -- str ) s" active_file " ;
: INACTIVE$ ( -- str ) s" inactive_file " ;
\ A cgroup directory's path, then a memory file's path.
PATH-CAP 2 * constant PATHS-BYTES

\ True for FS's code for a file it cannot open, stat or read, or that is
\ not a regular file, or for a path past its room.
: UNREADABLE? ( n -- bool ) {: code:n :}
   code E-FS-OPEN =  code E-FS-IO = or  code E-FS-STAT = or
   code E-FS-CAPACITY = or  code E-FS-PATH = or ;

\ Runs the quotation; one that throws an UNREADABLE? code ends there, any
\ other code goes on.
: OR-UNREADABLE ( [ -- ] -- )
   catch {: code:n :}
   code 0= if exit then
   code UNREADABLE? 0= if code throw then ;

\ Appends the whole file name of the cgroup sub, a path under CGROUP-ROOT$,
\ to the vector, its paths joined in buf; a missing file appends nothing.
: PATHS-READ ( ^u8 NUMBER:alloc-byte-len ^VEC:vector<u8> str str -- )
   {: buf:^ cap v:^ sub:str name:str :}
   CGROUP-ROOT$ sub buf FS:JOIN-PATH {: dir:n :}
   buf dir >str name buf PATH-CAP + FS:JOIN-PATH {: file:n :}
   buf PATH-CAP + file >str v FS:READ-FILE+ drop ;

: CGROUP-READ ( ^VEC:vector<u8> str str -- ) {: v:^ sub:str name:str :}
   PATHS-BYTES MEM:BYTES-ALLOC-LEN [: v sub name PATHS-READ ;]
   MEM:WITH-BYTES ;

\ The decimal count the text holds from offset at to its line's end, or
\ none.
: COUNT-AT ( str n -- option<n> ) {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str LINE-OF STR:TRIM STR:PARSE-POS ;

\ The text of the file name of the cgroup sub, read whole into the vector
\ in place of what it held; empty when the file is missing or cannot be
\ read.
: CGROUP-TEXT ( ^VEC:vector<u8> str str -- str ) {: v:^ sub:str name:str :}
   v 0 VEC:RESIZE-N
   [: v sub name CGROUP-READ ;] OR-UNREADABLE
   v VEC:BYTES ;

\ The decimal count the file holds, or none for `max` or a file that
\ cannot be read.
: CGROUP-COUNT ( ^VEC:vector<u8> str str -- option<n> )
   CGROUP-TEXT 0 COUNT-AT ;

\ The bytes the line of the key states in the memory.stat text, or 0 when
\ it has no such line or the line holds no decimal count fitting a cell.
: STAT-BYTES ( str str -- n ) {: text:str key:str :}
   text key KEY-AFTER {: at:n :}
   at 0 < if 0 exit then
   text at COUNT-AT MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The use of the cgroup sub whose memory.current states n bytes: n less
\ the page cache the kernel can reclaim, memory.stat's active_file and
\ inactive_file bytes, at least 0.
: CGROUP-USE ( n ^VEC:vector<u8> str -- n ) {: used:n v:^ sub:str :}
   v sub STAT$ CGROUP-TEXT {: text:str :}
   used text ACTIVE$ STAT-BYTES - 0 max
   text INACTIVE$ STAT-BYTES - 0 max ;

\ The lesser of n and the headroom left under the limit lim of the cgroup
\ sub, or n when its memory.current cannot be read.
: HEADROOM-MIN ( n n ^VEC:vector<u8> str -- n ) {: lim:n best:n v:^ sub:str :}
   v sub USED$ CGROUP-COUNT MATCH option
      none OF best ENDOF
      some OF v sub CGROUP-USE  lim swap - 0 max  best min ENDOF
   ;MATCH ;

\ The lesser of n and the limit lim of the cgroup sub.
: MAX-MIN ( n n ^VEC:vector<u8> str -- n ) {: lim:n best:n v:^ sub:str :}
   lim best min ;

\ What step answers for the memory.max of the cgroup sub and n, or n when
\ the cgroup sets no limit.
: LEVEL-MIN ( n ^VEC:vector<u8> str [ n n ^VEC:vector<u8> str -- n ] -- n )
   {: best:n v:^ sub:str step :}
   v sub LIMIT$ CGROUP-COUNT MATCH option
      none OF best ENDOF
      some OF best v sub step execute ENDOF
   ;MATCH ;

\ True when the cgroup path ends a cgroup's name at offset i.
: LEVEL-END? ( str n -- bool ) {: rel:str i:n :}
   i rel STR:LEN = if true exit then
   rel STR:DATA i + c@ [char] / = ;

\ Steps n through each cgroup on the path `/a/b` with LEVEL-MIN, from
\ the root down: the root, `a`, then `a/b`.
: WALK-MIN ( n ^VEC:vector<u8> str [ n n ^VEC:vector<u8> str -- n ] -- n )
   {: best:n v:^ rel:str step :}
   best v  rel 0 0 STR:SLICE  step LEVEL-MIN
   rel STR:LEN 1+ 2 ?do
      rel i LEVEL-END? if
         v  rel 1 i 1- STR:SLICE  step LEVEL-MIN
      then
   loop ;

\ Steps n through the cgroups the `0::/` line of the text names.
: TEXT-MIN ( n ^VEC:vector<u8> str [ n n ^VEC:vector<u8> str -- n ] -- n )
   {: best:n v:^ text:str step :}
   text V2-KEY$ KEY-AFTER {: at:n :}
   at 0 < if best exit then
   text STR:DATA at + text STR:LEN at - >str LINE-OF {: rel:str :}
   rel s" /" STR:STARTS-WITH? 0= if best exit then
   best v rel step WALK-MIN ;

\ Steps n through this process's cgroups, /proc/self/cgroup read whole into
\ self and each memory file into v; one that cannot be read leaves n.
: SELF-MIN ( n [ n n ^VEC:vector<u8> str -- n ] ^VEC:vector<u8> ^VEC:vector<u8> -- n )
   {: best:n step self:^ v:^ :}
   [: SELF-CGROUP$ self FS:READ-FILE+ drop ;] OR-UNREADABLE
   best v  self VEC:BYTES  step TEXT-MIN ;

: FILES-MIN ( n [ n n ^VEC:vector<u8> str -- n ] ^VEC:vector<u8> -- n )
   {: best:n step self:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: best step self v SELF-MIN ;] [: v VEC:DELETE ;] finally ;

\ The cgroup walk: at each cgroup of this process that sets a memory.max,
\ n becomes what step answers for that limit, n, the vector holding the
\ cgroup's last file read and its path.
: CGROUP-MIN ( n [ n n ^VEC:vector<u8> str -- n ] -- n ) {: best:n step :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: self:^ :}
   [: best step self FILES-MIN ;] [: self VEC:DELETE ;] finally ;
[then]

\ A walk over a range's pages; offsets are bytes from the range's start.
STRUCTURE walk DERIVE addr
   FIELD lead n    \ the first page's offset, 0 or below
   FIELD len n
   FIELD page n    \ host page bytes
   FIELD runs ^VEC:vector<n>
   FIELD inside bool    \ a run is open
   FIELD from n    \ the open run's first page offset
;STRUCTURE

\ Appends the open run, ending at offset end, clipped to [0, len).
: RUN+ ( ^walk n -- ) {: w:^ end:n :}
   w WALK-FROM @ 0 max w WALK-RUNS @ VEC:PUSH !
   end w WALK-LEN @ min w WALK-RUNS @ VEC:PUSH ! ;

\ Appends the open run, if any, ending at the range's end.
: CLOSE-RUN ( ^walk -- ) {: w:^ :}
   w WALK-INSIDE @ if w w WALK-LEN @ RUN+ then ;

\ Opens a run at offset at when the page is touched, else closes the open one
\ there.
: STEP ( ^walk n bool -- ) {: w:^ at:n hit:bool :}
   w WALK-INSIDE @ {: was:bool :}
   hit was 0= and if at w WALK-FROM ! then
   was hit 0= and if w at RUN+ then
   hit w WALK-INSIDE ! ;

HB-TARGET-WINDOWS? 0= [if]
$C000000000000000 constant TOUCHED-BITS    \ pagemap bits 63 and 62
8 constant ENTRY    \ bytes per pagemap entry
65536 constant CHUNK    \ bytes of entries read at once

: PAGEMAP$ ( -- str ) s" /proc/self/pagemap" ;

: HIT? ( ^u8 n -- bool )
   ENTRY * + LE:U64@ TOUCHED-BITS and 0<> ;

\ The offset of the walk's k-th page.
: PAGE-AT ( ^walk n -- n ) {: w:^ k:n :}
   k w WALK-PAGE @ * w WALK-LEAD @ + ;

\ Steps through the k entries in buf, the first of them the walk's page first.
: ENTRIES ( ^walk ^u8 n n -- ) {: w:^ buf:^ first:n k:n :}
   k 0 ?do
      w  w first i + PAGE-AT  buf i HIT?  STEP
   loop ;

\ Reads the entries of the walk's k pages from page first on into buf, the
\ walk's first page p in the host's numbering, and steps through them.
: CHUNK+ ( ^walk ^u8 n n n -- ) {: w:^ buf:^ p:n first:n k:n :}
   PAGEMAP$ p first + ENTRY * buf k ENTRY * FS:READ-AT
   w buf first k ENTRIES ;

: CHUNKS ( ^u8 NUMBER:alloc-byte-len ^walk n n -- )
   {: buf:^ cap w:^ p:n count:n :}
   count 0 ?do
      w buf p i  CHUNK ENTRY / count i - min  CHUNK+
   CHUNK ENTRY / +loop ;

\ Walks the count pages from host page index p on.
: WALK-PAGES ( ^walk n n -- ) {: w:^ p:n count:n :}
   CHUNK MEM:BYTES-ALLOC-LEN
   [: w p count CHUNKS ;] MEM:WITH-BYTES
   w CLOSE-RUN ;

: TOUCHED-LINUX ( ^walk ^u8 n ^VEC:vector<n> -- )
   {: w:^ at:^ len:n v:^ :}
   PAGE-SIZE-CALL {: ps:n :}
   at PTR>N {: a:n :}
   a ps / {: p:n :}
   p ps * a - w WALK-LEAD !
   len w WALK-LEN !  ps w WALK-PAGE !  v w WALK-RUNS !
   w p  a len + 1 - ps / p - 1 +  WALK-PAGES ;

\ The tracking state: unasked until the first WATCH moves it to tracking or
\ cannot, which last for the process.
ENUM watch-state unasked tracking cannot ;ENUM

STRUCTURE tracker DERIVE addr
   FIELD state watch-state
   FIELD uffd n       \ the userfaultfd's descriptor while tracking
   FIELD pagemap n    \ /proc/self/pagemap's descriptor while tracking
;STRUCTURE

\ A build bakes none: the descriptors are the builder's.
TYPED-VARIABLE TRACKED tracker SCRATCH-ONLY

\ linux/userfaultfd.h and linux/fs.h; an ioctl number is _IOWR's.
: NR-USERFAULTFD ( -- n ) HB-TARGET-X86-64? if 323 else 282 then ;
$80001 constant UFFD-FLAGS       \ O_CLOEXEC | UFFD_USER_MODE_ONLY
$80000 constant PAGEMAP-FLAGS    \ O_RDONLY | O_CLOEXEC
$AA constant UFFD-API
$8000 constant WP-ASYNC          \ UFFD_FEATURE_WP_ASYNC
$C018AA3F constant UFFDIO-API    \ struct uffdio_api: api, features, ioctls
$C020AA00 constant UFFDIO-REGISTER    \ struct uffdio_register: start, len, mode, ioctls
2 constant MODE-WP               \ UFFDIO_REGISTER_MODE_WP
32 constant CALL-BYTES           \ the larger of the two
$C0606610 constant PAGEMAP-SCAN  \ struct pm_scan_arg
96 constant SCAN-BYTES           \ pm_scan_arg, twelve u64 fields
24 constant REGION-LEN           \ struct page_region: start, end, categories
64 constant REGION-MAX           \ page regions one ask answers at most
3 constant TAKE-FLAGS            \ PM_SCAN_WP_MATCHING | PM_SCAN_CHECK_WPASYNC
2 constant PEEK-FLAGS            \ PM_SCAN_CHECK_WPASYNC
2 constant IS-WRITTEN            \ PAGE_IS_WRITTEN
$18 constant IS-HELD             \ PAGE_IS_PRESENT | PAGE_IS_SWAPPED

: PAGEMAPZ$ ( -- str ) s\" /proc/self/pagemap\z" ;

\ Throws E-TOUCHED naming the call, with the errno it left: nothing may run
\ between the failed call and this word.
: IOCTL-FAIL ( str -- ) {: call:str :}
   FFI:ERRNO {: e:n :}
   e FS:CAUSE!  e FS:ERRNO$ {: why:str :}
   REASON:OPEN
   call REASON:APPEND  s" : " REASON:APPEND  why REASON:APPEND
   E-TOUCHED REASON:STOP ;

\ True when the userfaultfd admits asynchronous write protection.
: ASYNC? ( ^u8 NUMBER:alloc-byte-len n -- bool ) {: buf:^ cap fd:n :}
   UFFD-API buf LE:U64!  WP-ASYNC buf 8 + LE:U64!  0 buf 16 + LE:U64!
   fd UFFDIO-API buf IOCTL-CALL 0= ;

\ Opens the userfaultfd and pagemap: true when all succeed, else false with
\ what it opened closed.
: OPENED? ( -- bool )
   NR-USERFAULTFD UFFD-FLAGS SYSCALL-CALL {: uffd:n :}
   uffd 0 < if false exit then
   CALL-BYTES MEM:BYTES-ALLOC-LEN [: uffd ASYNC? ;] MEM:WITH-BYTES
   0= if uffd close false exit then
   PAGEMAPZ$ STR:DATA PAGEMAP-FLAGS OPEN-CALL {: pm:n :}
   pm 0 < if uffd close false exit then
   uffd TRACKED TRACKER-UFFD !  pm TRACKED TRACKER-PAGEMAP !  true ;

: TRACKING? ( -- bool )
   TRACKED TRACKER-STATE @ MATCH watch-state
      unasked OF false ENDOF
      tracking OF true ENDOF
      cannot OF false ENDOF
   ;MATCH ;

\ Moves unasked to tracking or cannot; answers TRACKING?.
: ASK ( -- bool )
   TRACKED TRACKER-STATE @ MATCH watch-state
      unasked OF
         OPENED? if construct watch-state tracking
         else construct watch-state cannot then
         TRACKED TRACKER-STATE !
      ENDOF
      tracking OF ENDOF
      cannot OF ENDOF
   ;MATCH
   TRACKING? ;

\ The first and the end address of the host pages holding the n bytes at
\ address a.
: PAGE-SPAN ( n n -- n n ) {: a:n len:n :}
   PAGE-SIZE-CALL {: ps:n :}
   a ps / ps *  a len + ps 1- + ps / ps * ;

\ Registers the pages from address lo to hi for write protection.
: REGISTER ( ^u8 NUMBER:alloc-byte-len n n -- ) {: buf:^ cap lo:n hi:n :}
   lo buf LE:U64!  hi lo - buf 8 + LE:U64!
   MODE-WP buf 16 + LE:U64!  0 buf 24 + LE:U64!
   TRACKED TRACKER-UFFD @ UFFDIO-REGISTER buf IOCTL-CALL
   0 < if s" UFFDIO_REGISTER" IOCTL-FAIL then ;

\ Appends the run from to to, clipped to [0, len), or extends the last run
\ to it when that run, past the vector's first k cells, ends at from.
: RUN-AT ( ^VEC:vector<n> n n n n -- ) {: v:^ k:n len:n from:n to:n :}
   from 0 max {: f:n :}
   to len min {: t:n :}
   v VEC:COUNT {: c:n :}
   c k > if
      v c 1- VEC:AT @ f = if t v c 1- VEC:AT ! exit then
   then
   f v VEC:PUSH !  t v VEC:PUSH ! ;

\ Writes the pm_scan_arg in buf for the addresses from start to end with the
\ flags, its regions after it.
: SCAN-ARG! ( ^u8 n n n -- ) {: arg:^ start:n end:n flags:n :}
   SCAN-BYTES arg LE:U64!  flags arg 8 + LE:U64!
   start arg 16 + LE:U64!  end arg 24 + LE:U64!  0 arg 32 + LE:U64!
   arg SCAN-BYTES + PTR>N arg 40 + LE:U64!  REGION-MAX arg 48 + LE:U64!
   0 arg 56 + LE:U64!  0 arg 64 + LE:U64!
   IS-WRITTEN arg 72 + LE:U64!  IS-HELD arg 80 + LE:U64!
   IS-WRITTEN arg 88 + LE:U64! ;

\ Appends the run of the page region at r as offsets from address a.
: REGION-RUN ( ^VEC:vector<n> n n n ^u8 -- ) {: v:^ k:n a:n len:n r:^ :}
   v k len  r LE:U64@ a -  r 8 + LE:U64@ a -  RUN-AT ;

\ One ask from address start to end with the flags, the argument and regions
\ in buf: appends their runs as offsets from address a; answers its walk_end.
: SCAN ( n ^u8 ^VEC:vector<n> n n n n n -- n )
   {: start:n buf:^ v:^ k:n a:n len:n end:n flags:n :}
   buf start end flags SCAN-ARG!
   TRACKED TRACKER-PAGEMAP @ PAGEMAP-SCAN buf IOCTL-CALL {: got:n :}
   got 0 < if s" PAGEMAP_SCAN" IOCTL-FAIL then
   got 0 ?do
      v k a len  buf SCAN-BYTES + i REGION-LEN * +  REGION-RUN
   loop
   buf 32 + LE:U64@ ;

: SCANS ( ^u8 NUMBER:alloc-byte-len ^VEC:vector<n> n n n n n n -- )
   {: buf:^ cap v:^ k:n a:n len:n lo:n hi:n flags:n :}
   lo begin dup hi < while
      buf v k a len hi flags SCAN
   repeat drop ;
[then]

HB-TARGET-WINDOWS? [if]
\ The base and the end of the region holding address p, its record in buf.
: REGION ( ^u8 n -- n n ) {: buf:^ p:n :}
   p buf REGION-BYTES REGION-QUERY 0= if
      s" VirtualQuery failed" E-TOUCHED REASON:THROW
   then
   buf LE:U64@  dup buf REGION-SIZE + LE:U64@ + ;

: COMMITTED? ( ^u8 -- bool )
   REGION-STATE + LE:U32@ MEM-COMMIT = ;

\ Steps the walk through the region holding address p, offsets counted from
\ address a; answers the region's end.
: REGION-STEP ( n ^walk ^u8 n -- n ) {: p:n w:^ buf:^ a:n :}
   buf p REGION {: base:n end:n :}
   w  base a -  buf COMMITTED?  STEP
   end ;

\ Steps the walk through the regions from address a to the range's end.
: REGIONS ( ^walk ^u8 n -- ) {: w:^ buf:^ a:n :}
   a w WALK-LEN @ + {: last:n :}
   a begin dup last < while
      w buf a REGION-STEP
   repeat drop
   w CLOSE-RUN ;

: TOUCHED-WINDOWS ( ^walk ^u8 n ^VEC:vector<n> -- )
   {: w:^ at:^ len:n v:^ :}
   len w WALK-LEN !  v w WALK-RUNS !
   REGION-BYTES MEM:BYTES-ALLOC-LEN
   [: drop w swap at PTR>N REGIONS ;] MEM:WITH-BYTES ;
[then]

public

: PAGE-SIZE ( -- n )
   PAGE-SIZE-CALL ;

HB-TARGET-WINDOWS? [if]
: AVAILABLE ( -- n ) STATUS-AVAIL E-AVAILABLE STATUS-READ ;

: LIMIT ( -- n ) STATUS-TOTAL E-LIMIT STATUS-READ ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: AVAILABLE ( -- n )
   HB-TARGET-MACOS? if
      VM-AT 4 + MEM:BYTES-ALLOC-LEN [: AVAIL-MACOS ;] MEM:WITH-BYTES exit
   then
   AVAIL-KEY$ E-AVAILABLE MEMINFO-BYTES  [: HEADROOM-MIN ;] CGROUP-MIN ;

: LIMIT ( -- n )
   HB-TARGET-MACOS? if
      PHYS-PAGES-MACOS SYSCONF-CALL
      dup 1 < if s" sysconf states no physical pages" E-LIMIT REASON:THROW then
      PAGE-SIZE-CALL * exit
   then
   TOTAL-KEY$ E-LIMIT MEMINFO-BYTES  [: MAX-MIN ;] CGROUP-MIN ;
[then]

\ Appends a `from to` pair of offsets from the address, ascending, per run of
\ touched host pages among the n bytes there, each clipped to [0, n).
HB-TARGET-WINDOWS? [if]
: TOUCHED+ ( ^u8 n ^VEC:vector<n> -- ) {: at:^ len:n v:^ :}
   len 0 <= if exit then
   [type] walk [: at len v TOUCHED-WINDOWS ;] MEM:WITH-RECORD ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: TOUCHED+ ( ^u8 n ^VEC:vector<n> -- ) {: at:^ len:n v:^ :}
   len 0 <= if exit then
   HB-TARGET-MACOS? if 0 v VEC:PUSH !  len v VEC:PUSH !  exit then
   [type] walk [: at len v TOUCHED-LINUX ;] MEM:WITH-RECORD ;
[then]

HB-TARGET-WINDOWS? [if]
: WATCH ( ^u8 n -- bool ) drop drop false ;

: TAKE-WRITTEN+ ( ^u8 n ^VEC:vector<n> -- ) TOUCHED+ ;

: WRITTEN+ ( ^u8 n ^VEC:vector<n> -- ) TOUCHED+ ;
[then]

\ Starts write tracking over the n bytes at the address: true when it tracks.
HB-TARGET-WINDOWS? 0= [if]
: WATCH ( ^u8 n -- bool ) {: at:^ len:n :}
   HB-TARGET-MACOS? if false exit then
   ASK 0= if false exit then
   len 0 <= if true exit then
   at PTR>N len PAGE-SPAN {: lo:n hi:n :}
   CALL-BYTES MEM:BYTES-ALLOC-LEN [: lo hi REGISTER ;] MEM:WITH-BYTES
   true ;

private
\ Appends TOUCHED+'s runs of the pages written since the last take, asked
\ with the PAGEMAP_SCAN flags.
: ASK-WRITTEN ( ^u8 n ^VEC:vector<n> n -- ) {: at:^ len:n v:^ flags:n :}
   len 0 <= if exit then
   TRACKING? 0= if at len v TOUCHED+ exit then
   at PTR>N {: a:n :}
   a len PAGE-SPAN {: lo:n hi:n :}
   v VEC:COUNT {: k:n :}
   SCAN-BYTES REGION-MAX REGION-LEN * + MEM:BYTES-ALLOC-LEN
   [: v k a len lo hi flags SCANS ;] MEM:WITH-BYTES ;
public

: TAKE-WRITTEN+ ( ^u8 n ^VEC:vector<n> -- ) TAKE-FLAGS ASK-WRITTEN ;

: WRITTEN+ ( ^u8 n ^VEC:vector<n> -- ) PEEK-FLAGS ASK-WRITTEN ;
[then]

;package
