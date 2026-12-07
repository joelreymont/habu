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
require src/lib/process-command.f
require test/pcap-result.f
require tools/image-names.f
require tools/perf-map-core.f
require src/lib/time.f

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

: HEX-CHAR ( n -- u8 ) {: d:n :}
   d 10 < if [char] 0 d + >U8 exit then
   [char] a d 10 - + >U8 ;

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

: OWN-MAP ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: map:^ :}
   ENGINE-ID:OWN-PATH IMAGE-NAMES:MAP$ drop map FS:READ-FILE+ drop
   map ;

: ENGINE-COPY ( -- )
   s" perf-map-stale" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" hb" COPY FS:JOIN-PATH COPY-U !
   ENGINE-ID:OWN-PATH COPY$ FS:COPY-FILE-STREAM  COPY$ FS:CHMOD-X ;

: STALE-COPY ( -- )
   ENGINE-COPY
   OWN-MAP {: map:^ :}
   map HASH-ZERO
   COPY$ IMAGE-NAMES:MAP$ drop map VEC:BYTES FS:WRITE-ALL
   map VEC:DELETE ;

: T-OTHER-IMAGE-STOPS ( -- )
   STALE-COPY
   PROC-ARGV-RESET  s" --load" PROC-ARGV+  s" tools/perf-map.f" PROC-ARGV+
   COPY$ OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   s" a map of another image stops perf-map" T-LABEL
   rc EXIT-STATUS:NOINPUT T=
   ERR erru >str s" perf-map: cannot read " STR:CONTAINS? TTRUE ;

\ ---- engine-size and a map of another image -----------------------------------
\ A map with no rows names another hash: CONTAINER rejects it first unless
\ the image check comes before measuring.
: AFTER-LINE ( str -- str )
   STR:LF STR:CUT {: line:str rest:str ok:bool :} rest ;

\ The bytes of text before its suffix tail.
: BEFORE ( str str -- str )
   {: text:str tail:str :}
   text 0 text STR:LEN tail STR:LEN - STR:SLICE ;

\ The engine's map cut after its columns line, with its hash zeroed.
: ROWLESS-MAP ( -- )
   OWN-MAP {: map:^ :}
   map HASH-ZERO
   map VEC:BYTES {: text:str :}
   COPY$ IMAGE-NAMES:MAP$ drop
   text  text AFTER-LINE AFTER-LINE AFTER-LINE  BEFORE FS:WRITE-ALL
   map VEC:DELETE ;

: NO-IMAGE-MAP ( -- )
   OWN-MAP {: map:^ :}
   map VEC:BYTES {: text:str :}
   text AFTER-LINE {: rest:str :}
   COPY$ IMAGE-NAMES:MAP$ drop {: path:str :}
   path  text rest BEFORE FS:WRITE-ALL
   path  rest AFTER-LINE FS:APPEND-FILE
   map VEC:DELETE ;

: SIZE-RUN ( CMD:command str -- CMD:command n )
   {: img:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/engine-size.f" CMD:ARG+
   s" --" CMD:ARG+  img CMD:ARG+
   ENGINE-ID:OWN-PATH TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: SAID-OTHER? ( CMD:command -- CMD:command bool )
   CMD:ERR$
   s" does not name this image: rebuild the image to write its map"
   STR:CONTAINS? ;

: T-SIZE-HASH-DIGITS ( CMD:command -- CMD:command )
   STALE-COPY
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a map naming another image's hash" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-OTHER-MAP ( CMD:command -- CMD:command )
   ENGINE-COPY  ROWLESS-MAP
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a rowless map of another image" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-NO-IMAGE ( CMD:command -- CMD:command )
   ENGINE-COPY  NO-IMAGE-MAP
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a map that names no image" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-OWN-MAP ( CMD:command -- CMD:command )
   ENGINE-ID:OWN-PATH SIZE-RUN {: rc:n :}
   s" engine-size measures the engine with its own map" T-LABEL
   rc 0 T=  CMD:ERR$ STR:LEN 0 T=
   CMD:OUT$ s\" \ntotal\t" STR:CONTAINS? TTRUE ;

: SIZE-CASES ( -- )
   [: T-SIZE-HASH-DIGITS T-SIZE-OTHER-MAP T-SIZE-NO-IMAGE T-SIZE-OWN-MAP ;]
   CMD:WITH-COMMAND ;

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
   SIZE-CASES
   FS:CLEANUP-RUN
   T-REPORT ;

public
: MAIN ( -- ) RUN ;
;package

PERF-MAP-TEST:MAIN
