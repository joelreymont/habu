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
\ Run: bin/hb --load src/lib/os-memory-test.f

require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/heap.f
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

\ TOUCHED+ over the n bytes at the address answers exactly the run from to.
: ONE-RUN ( ^u8 n n n -- ) {: at:^ len:n from:n to:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   at len v OS-MEMORY:TOUCHED+
   v VEC:COUNT 2 T=
   v 0 from AT=  v 1 to AT=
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

HB-TARGET-LINUX? [if]
16384 constant SELF-CAP
create SELF-BUF SELF-CAP allot    \ /proc/self/cgroup's text
create DIR-BUF PATH-CAP allot
create FILE-BUF PATH-CAP allot
64 constant COUNT-CAP
create COUNT-BUF COUNT-CAP allot    \ a memory.max's text

\ The process's cgroup v2 path, `/a/b`, or an empty text when
\ /proc/self/cgroup is not one `0::/` line.
: OWN-PATH ( -- str )
   s" /proc/self/cgroup" SELF-BUF SELF-CAP FS:READ-ALL {: got:n :}
   SELF-BUF got >str STR:TRIM {: t:str :}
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

: NO-LIMIT ( -- )
   s" AVAILABLE answers a count where no cgroup states a limit" T-LABEL
   OWN-PATH {: rel:str :}
   rel STR:LEN 0= if exit then
   rel LIMITED? if exit then
   OS-MEMORY:AVAILABLE 0 > T-ASSERT ;

: OWN-LIMIT ( -- )
   s" AVAILABLE is below the process's cgroup limit" T-LABEL
   OWN-PATH {: rel:str :}
   rel STR:LEN 0= if exit then
   OS-MEMORY:AVAILABLE rel BELOW? T-ASSERT ;

: NESTED-LIMIT ( -- )
   s" AVAILABLE is below each ancestor's cgroup limit" T-LABEL
   OWN-PATH {: rel:str :}
   OS-MEMORY:AVAILABLE {: got:n :}
   rel STR:LEN 1 ?do
      rel STR:DATA i + c@ [char] / = if
         got rel STR:DATA i >str BELOW? T-ASSERT
      then
   loop ;

: CGROUP-CASES ( -- )
   NO-LIMIT OWN-LIMIT NESTED-LIMIT ;
[then]

HB-TARGET-LINUX? 0= [if]
: CGROUP-CASES ( -- ) ;
[then]

public

\ macOS answers the whole range, and so does Windows, whose anonymous mapping
\ is committed whole: only CLIPPED holds there.
: RUN ( -- )
   T-RESET
   HB-TARGET-MACOS? HB-TARGET-WINDOWS? or 0= if ONE-PAGE MERGED FRESH then
   CLIPPED CGROUP-CASES ;

;package

OS-MEMORY-TEST:RUN
T-REPORT
