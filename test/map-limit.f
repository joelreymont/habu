\ map-limit.f - a process at its mapping limit (vm.max_map_count), where Linux
\ refuses a munmap that would split a mapping. FILL maps one-page spans of
\ alternating protection until map-anon is refused, UNFILL lets them go, and
\ RESIDENT and DROPPED? tell what a release left of a span.
HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/memory.f
require src/lib/ffi-abi.f
require src/lib/fs.f

package MAP-LIMIT

1 constant PROT-READ
64 constant MORE-CAP
32 constant NUMBER-CAP              \ the limit's file holds one number

PROCESS-SYMBOLS
FUNCTION: MINCORE mincore ( ^u8 n ^u8 -- i32 ) ;FUNCTION
CAST: >AT ( n -- ^u8 )

variable PAGES                      \ vm.max_map_count
variable RESERVE                    \ the address of PAGES + 2 pages
MORE-CAP TYPED-BUFFER MORE n        \ the spans mapped past it
variable MORE-N
512 BUFFER: SEEN                    \ a byte for each page of a span of 2 MiB, more than any here
NUMBER-CAP BUFFER: NUMBER

public
variable FILLED?                    \ map-anon's ior once FILL is done
PROCESS-SYMBOLS
FUNCTION: PAGE-SIZE getpagesize ( -- i32 ) ;FUNCTION
private

: MAX-MAPS ( -- n )
   s" /proc/sys/vm/max_map_count" NUMBER NUMBER-CAP FS:READ-ALL {: u:n :}
   NUMBER u >str STR:TRIM STR:PARSE-POS MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

: SPAN-BYTES ( -- n ) PAGES @ 2 + PAGE-SIZE * ;

\ Page k of the reserve mapped again with a protection its neighbours have not:
\ false when Linux refuses it, a mapping or two short of its limit or past it.
: SPLIT? ( n -- bool )
   {: k:n :}
   RESERVE @ k PAGE-SIZE * +  PAGE-SIZE PROT-READ
      MEM-MAP-PRIVATE-ANON-FIXED MEM-ANON-FD MEM-OFF-ZERO mmap 0 >= ;

\ One more page anywhere, its protection not the last one's; false when refused.
: MORE? ( -- bool )
   MORE-N @ {: k:n :}
   k MORE-CAP = if s" map-limit.f: raise MORE-CAP" EXIT-STATUS:FAILURE die then
   MEM-ADDR-ANY PAGE-SIZE  k 1 and 0= if PROT-READ else MEM-PROT-NONE then
      MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap {: at:n :}
   at 0 < if false exit then
   at k MORE !  1 MORE-N +!  true ;

public
\ Brings the process to its limit, where map-anon is refused.
: FILL ( -- )
   MAX-MAPS PAGES !
   MEM-ADDR-ANY SPAN-BYTES MEM-PROT-NONE
      MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap RESERVE !
   PAGES @ 2 + 1 ?do i SPLIT? 0= if leave then 2 +loop
   0 MORE-N !
   begin MORE? while repeat
   PAGE-SIZE map-anon nip FILLED? ! ;

\ The spans' own release is of whole mappings.
: UNFILL ( -- )
   RESERVE @ >AT SPAN-BYTES munmap drop
   MORE-N @ 0 ?do i MORE @ >AT PAGE-SIZE munmap drop loop ;

private
: SEE ( ^u8 n -- bool ) SEEN MINCORE 0= ;
: SEEN-N ( n -- n )
   {: bytes:n :}
   0  bytes PAGE-SIZE / 0 ?do SEEN i + c@ 1 and + loop ;

public
\ The pages of a span in memory; one not mapped has none.
: RESIDENT ( ^u8 n -- n )
   {: at:^ bytes:n :}
   at bytes SEE if bytes SEEN-N else 0 then ;

\ Whether a span is mapped with none of its pages in memory: a release that
\ could not unmap it gave them back.
: DROPPED? ( ^u8 n -- bool )
   {: at:^ bytes:n :}
   at bytes SEE if bytes SEEN-N 0= else false then ;

;package
