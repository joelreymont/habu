\ os-memory-test.f - OS-MEMORY:TOUCHED+ over fresh anonymous mappings of four
\ host pages: the pages a store touched come back as one merged run each,
\ clipped to the range asked. On Linux, OS-MEMORY:AVAILABLE against the
\ cgroups the run is in, read from /sys/fs/cgroup: below the memory.max of
\ its own cgroup and of each ancestor below the root, since the run's own
\ memory counts against each, and more than 0 where none states a limit.
\ AVAILABLE reads fixed paths and its parsing is private to a sealed
\ package, so a run under a limit (`systemd-run --user --scope -p
\ MemoryMax=2G`) checks only the bounds, and a run under none only the
\ count.
\ OS-MEMORY:LIMIT on Linux: positive and exactly the least of
\ /proc/meminfo's MemTotal and the memory.max of the run's cgroup and each
\ ancestor, the root included, read by the test from the same files; the run
\ prints the count, so a run under `systemd-run --user --scope -p
\ MemoryMax=1G` shows 1073741824.
\ OS-MEMORY:WATCH, WRITTEN+ and TAKE-WRITTEN+ over a fresh mapping of 64 host
\ pages, pages 1 and 2 touched before WATCH. Where WATCH answers true,
\ TAKE-WRITTEN+ answers those two as one run, then none; then exactly the
\ pages each round of stores wrote, a never-touched page and FS:READ-AT's
\ pages included, the file's bytes left there; a range from mid-page clips
\ its first run to 0. WRITTEN+ answers a written page until a TAKE-WRITTEN+
\ forgets it. A host without tracking, WATCH answering false, runs one case
\ instead: TAKE-WRITTEN+ answers what TOUCHED+ answers. While tracking, an
\ ask over a fresh mapping no WATCH registered throws E-TOUCHED naming
\ PAGEMAP_SCAN and EPERM's text, the kernel's errno for it, and a WATCH over
\ page 0 throws E-TOUCHED naming UFFDIO_REGISTER with EINVAL, the kernel's
\ errno for it. The run prints which it took.
\ On every target OS-MEMORY:AVAILABLE is at most OS-MEMORY:LIMIT, and off
\ Linux, where no cgroup can leave it none, more than 0.
\ Run: bin/hb --load src/lib/os-memory-test.f

require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/vector.f
require src/lib/os-memory.f

package OS-MEMORY-TEST

: PS ( -- n ) OS-MEMORY:PAGE-SIZE ;

: MAP ( -- ^u8 ) 4 PS * MEM-ALLOC-BYTES drop ;

: UNMAP ( ^u8 -- ) 4 PS * MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ Stores a non-zero byte at offset off.
: TOUCH ( ^u8 n -- ) + 1 swap c! ;

: AT= ( ^VEC:vector<n> n n -- ) {: v:^ k:n want:n :}
   v k VEC:AT @ want T= ;

\ TOUCHED+ over the n bytes at the address answers exactly the run from to;
\ the run is read only when the count holds.
: ONE-RUN ( ^u8 n n n -- ) {: at:^ len:n from:n to:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   at len v OS-MEMORY:TOUCHED+
   v VEC:COUNT 2 T=
   v VEC:COUNT 2 = if v 0 from AT=  v 1 to AT= then
   v VEC:DELETE ;

: ONE-PAGE ( -- )
   s" a store in page 2 answers that page" T-LABEL
   MAP {: m:^ :}
   m 2 PS * 7 + TOUCH
   m 4 PS *  2 PS *  3 PS *  ONE-RUN
   m UNMAP ;

: MERGED ( -- )
   s" stores in pages 0 and 1 answer one run" T-LABEL
   MAP {: m:^ :}
   m 0 TOUCH  m PS TOUCH
   m 4 PS *  0  2 PS *  ONE-RUN
   m UNMAP ;

: FRESH ( -- )
   s" a fresh mapping answers no run" T-LABEL
   MAP {: m:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   m 4 PS * v OS-MEMORY:TOUCHED+
   v VEC:COUNT 0 T=
   v VEC:DELETE
   m UNMAP ;

\ Pages 1 and 2 are touched; the range runs from mid page 1 to mid page 2.
: CLIPPED ( -- )
   s" a range from mid-page clips its run" T-LABEL
   MAP {: m:^ :}
   m PS TOUCH  m 2 PS * TOUCH
   m PS + PS 2 / +  PS  0 PS  ONE-RUN
   m UNMAP ;

64 constant PAGES

: BIG ( -- ^u8 ) PAGES PS * MEM-ALLOC-BYTES drop ;

: UNBIG ( ^u8 -- ) PAGES PS * MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ The offset of page k.
: PG ( n -- n ) PS * ;

\ TAKE-WRITTEN+ over the n bytes at the address, into a new vector.
: WRITTEN ( ^u8 n -- ^VEC:vector<n> ) {: at:^ len:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   at len v OS-MEMORY:TAKE-WRITTEN+  v ;

\ TAKE-WRITTEN+ over the whole mapping answers no run.
: NONE ( ^u8 -- )
   PAGES PG WRITTEN {: v:^ :}
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

\ TAKE-WRITTEN+ over the n bytes at the address answers exactly the run from
\ to; the run is read only when the count holds.
: ONE ( ^u8 n n n -- ) {: at:^ len:n from:n to:n :}
   at len WRITTEN {: v:^ :}
   v VEC:COUNT 2 T=
   v VEC:COUNT 2 = if v 0 from AT=  v 1 to AT= then
   v VEC:DELETE ;

\ TAKE-WRITTEN+ over the whole mapping answers exactly the two runs.
: TWO ( ^u8 n n n n -- ) {: at:^ f1:n t1:n f2:n t2:n :}
   at PAGES PG WRITTEN {: v:^ :}
   v VEC:COUNT 4 T=
   v VEC:COUNT 4 = if
      v 0 f1 AT=  v 1 t1 AT=  v 2 f2 AT=  v 3 t2 AT=
   then
   v VEC:DELETE ;

120 constant FILLED    \ the scratch file's every byte, x

\ FS:READ-AT of a one-page file of FILLED bytes into pages 5 and 50.
: READ-INTO ( ^u8 -- ) {: m:^ :}
   PS MEM-ALLOC-BYTES drop {: src:^ :}
   PS 0 ?do FILLED src i + c! loop
   s" os-memory-test" FS:MKTEMP {: path:str made:fd :}
   made FD>N close
   path src PS >str FS:WRITE-ALL
   path 0 m 5 PG + PS FS:READ-AT
   path 0 m 50 PG + PS FS:READ-AT
   path FS:REMOVE-FILE
   src PS MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ WRITTEN+ over the whole mapping answers exactly page k.
: PEEK-ONE ( ^u8 n -- ) {: m:^ k:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   m PAGES PG v OS-MEMORY:WRITTEN+
   v VEC:COUNT 2 T=
   v VEC:COUNT 2 = if v 0 k PG AT=  v 1 k 1+ PG AT= then
   v VEC:DELETE ;

\ WRITTEN+ answers a written page until a TAKE-WRITTEN+ forgets it.
: PEEKED ( ^u8 -- ) {: m:^ :}
   m 30 PG TOUCH
   s" WRITTEN+ answers written page 30" T-LABEL
   m 30 PEEK-ONE
   s" a TAKE-WRITTEN+ after it answers page 30" T-LABEL
   m PAGES PG  30 PG 31 PG  ONE
   s" a WRITTEN+ after the take answers none" T-LABEL
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   m PAGES PG v OS-MEMORY:WRITTEN+
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

\ The cases for a mapping WATCH tracks, pages 1 and 2 touched before it.
: TRACKED ( ^u8 -- ) {: m:^ :}
   s" the first TAKE-WRITTEN+ answers pages 1-2, touched before WATCH, as one run" T-LABEL
   m PAGES PG  1 PG 3 PG  ONE
   s" a second TAKE-WRITTEN+ answers none" T-LABEL
   m NONE
   m 5 PG TOUCH  m 20 PG TOUCH  m 21 PG TOUCH
   s" stores into pages 5, 20 and 21 answer [5, 6) and [20, 22)" T-LABEL
   m  5 PG 6 PG  20 PG 22 PG  TWO
   s" a TAKE-WRITTEN+ after those answers none" T-LABEL
   m NONE
   m 40 PG TOUCH
   s" a store into never-touched page 40 is answered" T-LABEL
   m PAGES PG  40 PG 41 PG  ONE
   m READ-INTO
   s" READ-AT into touched page 5 and never-touched page 50 answers both" T-LABEL
   m  5 PG 6 PG  50 PG 51 PG  TWO
   s" READ-AT leaves the file's bytes in pages 5 and 50" T-LABEL
   m 5 PG + c@ FILLED T=  m 50 PG + PS + 1- c@ FILLED T=
   m 20 PG TOUCH  m 21 PG TOUCH
   s" TAKE-WRITTEN+ from mid-page 20 clips its first run to 0" T-LABEL
   m 20 PG + PS 2 / +  PAGES 20 - PG PS 2 / -  0  2 PG PS 2 / -  ONE
   m PEEKED ;

\ Without PM_SCAN_CHECK_WPASYNC the ask over pages no WATCH registered
\ answers none, and a caller would miss the stores there.
: UNREGISTERED ( -- )
   s" WRITTEN+ over pages no WATCH registered throws E-TOUCHED" T-LABEL
   MAP {: m:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   [: m 4 PS * v OS-MEMORY:WRITTEN+ ;] OS-MEMORY:E-TOUCHED TTHROWSQ
   OS-MEMORY:E-TOUCHED REASON:TEXT$ {: t:str :}
   s" its text names PAGEMAP_SCAN and EPERM's text, its errno EPERM" T-LABEL
   t s" PAGEMAP_SCAN: " STR:STARTS-WITH? TTRUE
   t FS:EPERM FS:ERRNO$ STR:ENDS-WITH? TTRUE
   FS:ERRNO FS:EPERM T=
   s" TAKE-WRITTEN+ there throws E-TOUCHED too" T-LABEL
   [: m 4 PS * v OS-MEMORY:TAKE-WRITTEN+ ;] OS-MEMORY:E-TOUCHED TTHROWS
   v VEC:DELETE
   m UNMAP ;

\ The kernel rejects a register below mmap_min_addr with EINVAL, an errno
\ other than 1, so the case tells errno from the call's -1.
: REGISTER-FAILS ( -- )
   s" WATCH over page 0 throws E-TOUCHED naming UFFDIO_REGISTER, its errno EINVAL" T-LABEL
   [: NULL-PTR BYTE-VIEW PS OS-MEMORY:WATCH drop ;] OS-MEMORY:E-TOUCHED TTHROWS
   OS-MEMORY:E-TOUCHED REASON:TEXT$ s" UFFDIO_REGISTER: " STR:STARTS-WITH? TTRUE
   FS:ERRNO FS:EINVAL T= ;

\ The case for a host that cannot track.
: UNTRACKED ( ^u8 -- ) {: m:^ :}
   s" without tracking, TAKE-WRITTEN+ answers what TOUCHED+ answers" T-LABEL
   m PAGES PG WRITTEN {: w:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: t:^ :}
   m PAGES PG t OS-MEMORY:TOUCHED+
   w VEC:COUNT t VEC:COUNT T=
   w VEC:COUNT t VEC:COUNT min 0 ?do w i t i VEC:AT @ AT= loop
   t VEC:DELETE  w VEC:DELETE ;

: WATCHED ( -- )
   BIG {: m:^ :}
   m 1 PG TOUCH  m 2 PG TOUCH
   m PAGES PG OS-MEMORY:WATCH if
      s" os-memory-test: WATCH tracks: kernel write tracking" type cr
      m TRACKED
      UNREGISTERED
      REGISTER-FAILS
   else
      s" os-memory-test: WATCH cannot track: WRITTEN+ is TOUCHED+" type cr
      s" os-memory-test: skipped: WRITTEN+ over pages no WATCH registered" type cr
      m UNTRACKED
   then
   m UNBIG ;

HB-TARGET-LINUX? [if]
create DIR-BUF PATH-CAP allot
create FILE-BUF PATH-CAP allot
64 constant COUNT-CAP
create COUNT-BUF COUNT-CAP allot    \ a memory.max's text

\ The process's cgroup v2 path, `/a/b`, or an empty text when
\ /proc/self/cgroup, read whole into the vector, is not one `0::/` line.
: OWN-PATH ( ^VEC:vector<u8> -- str ) {: v:^ :}
   s" /proc/self/cgroup" v FS:READ-FILE+ T-ASSERT
   v VEC:BYTES STR:TRIM {: t:str :}
   t s" 0::/" STR:STARTS-WITH? 0= if t STR:DATA 0 >str exit then
   t STR:DATA 3 + t STR:LEN 3 - >str ;

\ The count the memory.max of the cgroup at the path holds, or none for
\ `max` or a cgroup with no memory.max, the root among them.
: LIMIT ( str -- option<n> ) {: rel:str :}
   s" /sys/fs/cgroup"  rel STR:DATA 1+ rel STR:LEN 1- >str
   DIR-BUF FS:JOIN-PATH {: d:n :}
   DIR-BUF d >str s" memory.max" FILE-BUF FS:JOIN-PATH {: f:n :}
   FILE-BUF f >str {: path:str :}
   path FS:FILE? 0= if OPTION:NONE exit then
   path COUNT-BUF COUNT-CAP FS:READ-ALL {: got:n :}
   COUNT-BUF got >str STR:TRIM STR:PARSE-POS ;

\ True when n is below the limit of the cgroup at the path, or the cgroup
\ states none.
: BELOW? ( n str -- bool ) {: got:n rel:str :}
   rel LIMIT MATCH option
      none OF true ENDOF
      some OF got > ENDOF
   ;MATCH ;

\ True when the cgroup at the path states a limit.
: STATES? ( str -- bool )
   LIMIT MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ True when the cgroup at the path or an ancestor states a limit.
: LIMITED? ( str -- bool ) {: rel:str :}
   rel STR:LEN 1 ?do
      rel STR:DATA i + c@ [char] / = if
         rel STR:DATA i >str STATES? if true unloop exit then
      then
   loop
   rel STATES? ;

: NO-LIMIT ( str -- ) {: rel:str :}
   s" AVAILABLE answers a count where no cgroup states a limit" T-LABEL
   rel STR:LEN 0= if exit then
   rel LIMITED? if exit then
   OS-MEMORY:AVAILABLE 0 > T-ASSERT ;

: OWN-LIMIT ( str -- ) {: rel:str :}
   s" AVAILABLE is below the process's cgroup limit" T-LABEL
   rel STR:LEN 0= if exit then
   OS-MEMORY:AVAILABLE rel BELOW? T-ASSERT ;

: NESTED-LIMIT ( str -- ) {: rel:str :}
   s" AVAILABLE is below each ancestor's cgroup limit" T-LABEL
   OS-MEMORY:AVAILABLE {: got:n :}
   rel STR:LEN 1 ?do
      rel STR:DATA i + c@ [char] / = if
         got rel STR:DATA i >str BELOW? T-ASSERT
      then
   loop ;

\ The kB a `MemTotal: <n> kB` line states, or 0 for another line.
: TOTAL-KB ( str -- n ) {: line:str :}
   line s" MemTotal:" STR:STARTS-WITH? 0= if 0 exit then
   line 9 line STR:LEN 12 - STR:SLICE STR:TRIM STR:PARSE-POS
   MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The bytes /proc/meminfo's MemTotal line states, the file read whole.
: MEMTOTAL ( -- n )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /proc/meminfo" v FS:READ-FILE+ T-ASSERT
   v VEC:BYTES {: t:str :}
   0 0 begin t STR:LF rot STR:SPLIT-NEXT while
      >r TOTAL-KB max r>
   repeat 2drop
   v VEC:DELETE
   1024 * ;

\ The lesser of n and the memory.max of the cgroup at the path, if any.
: LEAST ( n str -- n ) {: got:n rel:str :}
   rel LIMIT MATCH option
      none OF got ENDOF
      some OF got min ENDOF
   ;MATCH ;

\ What OS-MEMORY:LIMIT answers for the cgroup path `/a/b`: the least of
\ MemTotal and the memory.max of the root, `/a` and `/a/b`.
: WANT-LIMIT ( str -- n ) {: rel:str :}
   MEMTOTAL  s" /" LEAST
   rel STR:LEN 1 ?do
      rel STR:DATA i + c@ [char] / = if rel STR:DATA i >str LEAST then
   loop
   rel LEAST ;

: LIMIT-CASES ( str -- ) {: rel:str :}
   OS-MEMORY:LIMIT {: lim:n :}
   s" os-memory-test: LIMIT answers " type lim .
   s" LIMIT is positive" T-LABEL
   lim 0 > T-ASSERT
   s" LIMIT is the least of MemTotal and each cgroup's memory.max" T-LABEL
   rel STR:LEN 0= if exit then
   lim rel WANT-LIMIT T= ;

\ Each case against the process's cgroup path, /proc/self/cgroup read once.
: CGROUP-CASES ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v OWN-PATH {: rel:str :}
   rel NO-LIMIT  rel OWN-LIMIT  rel NESTED-LIMIT  rel LIMIT-CASES
   v VEC:DELETE ;
[then]

HB-TARGET-LINUX? 0= [if]
: CGROUP-CASES ( -- ) ;
[then]

\ On Linux each cgroup's headroom is at most its memory.max and MemAvailable
\ at most MemTotal; on macOS the free, file-backed and purgeable pages
\ AVAILABLE counts are separate physical pages.
: IN-LIMIT ( -- )
   OS-MEMORY:AVAILABLE {: got:n :}
   HB-TARGET-LINUX? 0= if
      s" AVAILABLE is positive" T-LABEL
      got 0 > T-ASSERT
   then
   s" AVAILABLE is at most LIMIT" T-LABEL
   got OS-MEMORY:LIMIT > 0= T-ASSERT ;

public

\ macOS answers the whole range, and so does Windows, whose anonymous mapping
\ is committed whole: only CLIPPED holds there.
: RUN ( -- )
   T-RESET
   HB-TARGET-MACOS? HB-TARGET-WINDOWS? or 0= if ONE-PAGE MERGED FRESH then
   CLIPPED IN-LIMIT CGROUP-CASES WATCHED ;

;package

OS-MEMORY-TEST:RUN
T-REPORT
