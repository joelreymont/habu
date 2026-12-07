\ perf-map-test.f - PERF-MAP:LINE$ against `perf script` output captured verbatim
\ (perf 7.2.5-1, aarch64) from
\   perf record -g -o perf.data -- bin/hb --load <program>; perf script -i perf.data
\ A header's pid and period also read as hex, so only a call-chain line's first
\ column may be mapped. A captured address belongs to another binary, so the
\ resolution cases build their lines from the addresses this run ticks.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/engine-id.f
require src/lib/process.f
require src/lib/process-argv.f
require test/pcap-result.f
require tools/image-names.f
require tools/perf-map-core.f

package PERF-MAP-TEST
private

\ Compiled by this process, as a profiled program's words are: it stays hex.
: MARKER ( n -- n ) 1+ ;

CAST: COUNT>N ( [ str str -- n ] -- n )
CAST: MARKER>N ( [ n -- n ] -- n )
' STR:COUNT-SUB COUNT>N constant COUNT-SUB-AT
' MARKER MARKER>N constant MARKER-AT

create HEXBUF 32 allot
variable HV
variable HN

: HEX-CHAR ( n -- n ) {: d:n :}
   d 10 < if [char] 0 d + exit then
   [char] a d 10 - + ;

: HEX+ ( n -- )
   HV !
   0 HN !
   HV @ 0= if [char] 0 SB-APPEND-C exit then
   begin HV @ 0 > while
      HV @ 16 mod HEX-CHAR  HEXBUF HN @ + c!
      HN @ 1+ HN !
      HV @ 16 / HV !
   repeat
   begin HN @ 0 > while
      HN @ 1- HN !
      HEXBUF HN @ + c@ SB-APPEND-C
   repeat ;

\ ---- the captured lines -------------------------------------------------------
: HEADER$ ( -- str )
   s" H 1880406 1097390.792320:     284641  apple_blizzard_pmu/cycles/Pu: " ;

: FOREIGN-FRAME$ ( -- str )
   S\" \tfffeffa417e0 __ctype_init+0x0 (/usr/lib/libc.so.6)" ;

: ENGINE-FRAME$ ( -- str )
   S\" \t          401680 [unknown] (/tmp/hz-prof/H)" ;

\ ---- cases --------------------------------------------------------------------
\ An unindented header carries no address column, so it comes back byte for byte
\ - the pid and the period included.
: T-HEADER-UNTOUCHED ( -- )
   HEADER$ PERF-MAP:LINE$ HEADER$ STR:= TTRUE ;

\ Every byte of a call-chain line survives, not only its mapped address.
: T-FRAME-KEPT ( -- )
   FOREIGN-FRAME$ PERF-MAP:LINE$ {: s:str :}
   s s" __ctype_init+0x0" STR:CONTAINS? TTRUE
   s s" (/usr/lib/libc.so.6)" STR:CONTAINS? TTRUE ;

\ An address this dictionary does not own stays hex, and its line keeps its tail.
: T-FOREIGN-STAYS-HEX ( -- )
   FOREIGN-FRAME$ PERF-MAP:LINE$ {: s:str :}
   s s" fffeffa417e0" STR:CONTAINS? TTRUE ;

: T-ENGINE-FRAME-KEPT ( -- )
   ENGINE-FRAME$ PERF-MAP:LINE$ ENGINE-FRAME$ STR:= TTRUE ;

: FRAME-AT$ ( n -- str ) {: at:n :}       \ a call-chain line at address at
   SB-RESET
   S\" \t          " SB-APPEND
   at HEX+
   s"  [unknown] (bin/hb)" SB-APPEND
   SB$ ;

\ An engine word's address resolves to its package-qualified name, and the rest
\ of the line - symbol column and dso - is left alone.
: T-ENGINE-WORD-RESOLVES ( -- )
   COUNT-SUB-AT FRAME-AT$ PERF-MAP:LINE$ {: s:str :}
   s s" STR:COUNT-SUB [unknown]" STR:CONTAINS? TTRUE
   s s" (bin/hb)" STR:CONTAINS? TTRUE ;

\ An address inside the word names its distance from the start.
: T-ENGINE-OFFSET ( -- )
   COUNT-SUB-AT 8 + FRAME-AT$ PERF-MAP:LINE$
   s" STR:COUNT-SUB+8 [unknown]" STR:CONTAINS? TTRUE ;

: T-PROGRAM-WORD-STAYS-HEX ( -- )
   MARKER-AT FRAME-AT$ PERF-MAP:LINE$  MARKER-AT FRAME-AT$  STR:= TTRUE ;

\ The header pid is a seven-digit run that is also valid hex.
: T-PID-NOT-AN-ADDRESS ( -- )
   HEADER$ PERF-MAP:LINE$ {: s:str :}
   s s" 1880406" STR:CONTAINS? TTRUE ;

\ ---- a map of another image ----------------------------------------------------
\ The stop exits the process, so a copy of this hb runs beside a copy of its map
\ whose image line names another hash.
$4000 constant IO-CAP
19 constant HASH-AT                     \ past `habu-names 1\nimage `
create OUT IO-CAP allot
create ERR IO-CAP allot
create COPY PATH-CAP allot
variable COPY-U

: COPY$ ( -- str ) COPY COPY-U @ >str ;

: HASH-ZERO ( ^VEC:vector<u8> -- )
   VEC:BYTES STR:DATA HASH-AT + {: at:^ :}
   IMAGE-NAMES:IMAGE-HASH$ STR:LEN 0 ?do [char] 0 at i + c! loop ;

: STALE-COPY ( -- )
   s" perf-map-stale" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" hb" COPY FS:JOIN-PATH COPY-U !
   ENGINE-ID:OWN-PATH COPY$ FS:COPY-FILE-STREAM  COPY$ FS:CHMOD-X
   HEAP:ALLOCATOR VEC:NEW-BYTES {: map:^ :}
   ENGINE-ID:OWN-PATH IMAGE-NAMES:MAP$ drop map FS:READ-FILE+ drop
   map HASH-ZERO
   COPY$ IMAGE-NAMES:MAP$ drop map VEC:BYTES FS:WRITE-ALL
   map VEC:DELETE ;

: T-OTHER-IMAGE-STOPS ( -- )
   STALE-COPY
   PROC-ARGV-RESET  s" --load" PROC-ARGV+  s" tools/perf-map.f" PROC-ARGV+
   COPY$ OUT IO-CAP >LEN ERR IO-CAP >LEN PROCESS:WAIT-FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   s" a map of another image stops perf-map" T-LABEL
   rc EXIT-STATUS:NOINPUT T=
   ERR erru >str s" perf-map: cannot read " STR:CONTAINS? TTRUE ;

: RUN ( -- )
   FS:CLEANUP-RESET
   PERF-MAP:ARM
   T-HEADER-UNTOUCHED
   T-FRAME-KEPT
   T-FOREIGN-STAYS-HEX
   T-ENGINE-FRAME-KEPT
   T-ENGINE-WORD-RESOLVES
   T-ENGINE-OFFSET
   T-PROGRAM-WORD-STAYS-HEX
   T-PID-NOT-AN-ADDRESS
   T-OTHER-IMAGE-STOPS
   FS:CLEANUP-RUN
   T-REPORT ;

public
: MAIN ( -- ) RUN ;
;package

PERF-MAP-TEST:MAIN
