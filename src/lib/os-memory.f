\ os-memory.f - the running host's memory facts that are not image ABI
\ constants. PAGE-SIZE reports the host's page size for OS mappings; Habu's
\ guard window uses the fixed STACK-ABI:PAGE-BYTES and PROT-PAGE-MAX instead.
\ AVAILABLE answers the bytes the host can give new allocations without
\ swapping, read at the call: Linux's /proc/meminfo line `MemAvailable: <n>
\ kB` (proc(5), Linux 3.14 and later), n times 1024; on Windows
\ GlobalMemoryStatusEx's ullAvailPhys. A host with no such file or line, macOS
\ among them, a count that is not decimal kB fitting a cell once scaled, or a
\ failed GlobalMemoryStatusEx, throws E-AVAILABLE stating which
\ (REASON:TEXT$). A file it cannot open or read, or one over 16 KiB, throws
\ FS's code (E-FS-OPEN, E-FS-IO, E-FS-CAPACITY).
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
\ STORAGE CLASS. CALLER-OWNED: constants only; AVAILABLE reads the file, or on
\ Windows the status record, into a MEM:WITH-BYTES scope, PAGE-SIZE on Windows
\ the system record into one, TOUCHED+ the entries, or on Windows the region
\ record, into one and its walk into a MEM:WITH-RECORD.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/fs.f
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

private

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: PAGE-SIZE-CALL getpagesize ( -- i32 ) ;FUNCTION

16384 constant MEMINFO-CAP    \ bytes; the file is under 2 KiB
1024 constant KB
$7FFFFFFFFFFFFFFF KB / constant KB-MAX    \ the most kB a cell holds as bytes

: MEMINFO$ ( -- str ) s" /proc/meminfo" ;
: KEY$ ( -- str ) s" MemAvailable:" ;
[then]

: FAIL ( str -- )
   E-AVAILABLE REASON:THROW ;

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: SYSTEM-INFO GetSystemInfo ( ^u8 -- ) ;FUNCTION
FUNCTION: MEMORY-STATUS GlobalMemoryStatusEx ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: REGION-QUERY VirtualQuery ( n ^u8 n -- n ) ;FUNCTION

48 constant INFO-BYTES      \ SYSTEM_INFO
4 constant INFO-PAGE        \ its dwPageSize, u32
64 constant STATUS-BYTES    \ MEMORYSTATUSEX, also its dwLength
16 constant STATUS-AVAIL    \ its ullAvailPhys, u64
48 constant REGION-BYTES    \ MEMORY_BASIC_INFORMATION; BaseAddress at 0
24 constant REGION-SIZE     \ its RegionSize, u64
32 constant REGION-STATE    \ its State, u32
$1000 constant MEM-COMMIT   \ the State of a committed region

: INFO-PAGE@ ( ^u8 NUM:alloc-byte-len -- n )
   drop {: buf:^ :}
   buf SYSTEM-INFO  buf INFO-PAGE + LE:U32@ ;

: PAGE-SIZE-CALL ( -- n )
   INFO-BYTES MEM:BYTES-ALLOC-LEN [: INFO-PAGE@ ;] MEM:WITH-BYTES ;

: STATUS-AVAIL@ ( ^u8 NUM:alloc-byte-len -- n )
   drop {: buf:^ :}
   STATUS-BYTES buf LE:U32!
   buf MEMORY-STATUS 0= if s" GlobalMemoryStatusEx failed" FAIL then
   buf STATUS-AVAIL + LE:U64@ ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ True when text holds KEY$ at offset i, at the start of a line.
: KEY-AT? ( str n -- bool ) {: s:str i:n :}
   i 0 > if s STR:DATA i + 1- c@ STR:LF <> if false exit then then
   s STR:DATA i + s STR:LEN i - >str KEY$ STR:STARTS-WITH? ;

\ The offset just past the key of the text's MemAvailable line.
: KEY-END ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do
      s i KEY-AT? if i KEY$ STR:LEN + unloop exit then
   loop
   s" /proc/meminfo has no MemAvailable line" FAIL ;

\ The text up to its first LF.
: LINE-OF ( str -- str ) {: s:str :}
   s STR:LF STR:INDEX-OF MATCH option
      none OF s ENDOF
      some OF IDX>N s STR:DATA swap >str ENDOF
   ;MATCH ;

\ The bytes a trimmed `<n> kB` field states.
: FIELD-BYTES ( str -- n ) {: s:str :}
   s s"  kB" STR:ENDS-WITH? 0= if s" MemAvailable is not in kB" FAIL then
   s STR:DATA s STR:LEN 3 - >str STR:RTRIM STR:PARSE-POS MATCH option
      none OF s" MemAvailable is not a decimal count" FAIL ENDOF
      some OF ENDOF
   ;MATCH {: kb:n :}
   kb KB-MAX > if s" MemAvailable overflows a cell" FAIL then
   kb KB * ;

: TEXT-BYTES ( str -- n ) {: s:str :}
   s KEY-END {: at:n :}
   s STR:DATA at + s STR:LEN at - >str LINE-OF STR:TRIM FIELD-BYTES ;

: READ-BYTES ( ^u8 NUM:alloc-byte-len -- n )
   drop {: buf:^ :}
   MEMINFO$ FS:FILE? 0= if s" the host has no /proc/meminfo" FAIL then
   MEMINFO$ buf MEMINFO-CAP FS:READ-ALL {: got:n :}
   buf got >str TEXT-BYTES ;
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

: CHUNKS ( ^u8 NUM:alloc-byte-len ^walk n n -- )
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
   at NULL-PTR - {: a:n :}
   a ps / {: p:n :}
   p ps * a - w WALK-LEAD !
   len w WALK-LEN !  ps w WALK-PAGE !  v w WALK-RUNS !
   w p  a len + 1 - ps / p - 1 +  WALK-PAGES ;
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
   [: drop w swap at NULL-PTR - REGIONS ;] MEM:WITH-BYTES ;
[then]

public

: PAGE-SIZE ( -- n )
   PAGE-SIZE-CALL ;

HB-TARGET-WINDOWS? [if]
: AVAILABLE ( -- n )
   STATUS-BYTES MEM:BYTES-ALLOC-LEN [: STATUS-AVAIL@ ;] MEM:WITH-BYTES ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: AVAILABLE ( -- n )
   MEMINFO-CAP MEM:BYTES-ALLOC-LEN [: READ-BYTES ;] MEM:WITH-BYTES ;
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

;package
