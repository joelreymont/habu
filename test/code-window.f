\ code-window.f - the code region's RX view is never writable. The region is
\ mapped twice (src/habu/habu2.f EM-MMAP-CODE-REGION): code runs from CODE:START
\ and every store goes to the RW alias, REGION-ALIAS:DELTA-CELL above it. A
\ store that misses the alias faults in the build: `install --force` compiles
\ the prefix through every definer and patch path, the AOT seed and pass 2.
\ A raw store into the RX view faults: the view is one mapping, so a store above
\ CP and one at the region's first address stand for every address in it. The
\ read control pins that the rejection is about writability, not an unmapped
\ address.

require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/string.f
require src/lib/time.f

package CODE-WINDOW-TEST

\ The uncaught fault's record up to its place, and its address after it.
: FAULT-RECORD$ ( -- str )
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n --> " ;
: FAULT-ADDRESS$ ( -- str ) S\" this faulted\n  = address: 0x" ;

: CAPTURE ( str -- str str PROCESS:ending ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN ;

: EXPECT ( str n -- ) {: src:str want:n :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc want T-ENDING-EXITED= ;

\ The memory fault is thrown, uncaught: exit 110 after its record.
: TRAPS ( str -- ) {: src:str :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc 110
   T-ENDING-EXITED=
   err FAULT-RECORD$ STR:STARTS-WITH?  err FAULT-ADDRESS$ STR:CONTAINS?  and TTRUE ;

: ACCEPTS ( str -- )  0 EXPECT ;

: TEST-RX-VIEW ( -- )
   s" a raw store above CP faults: the RX view is not writable" T-LABEL
   s" TRUSTED: CW-FAR ( -- ) 0 cp@ $40000 + ! ; CW-FAR" TRAPS
   s" the same address reads, so the rejection is about writability" T-LABEL
   s" TRUSTED: CW-READ ( -- ) cp@ $40000 + @ drop ; CW-READ" ACCEPTS
   s" the region's first address is not writable either" T-LABEL
   s" TRUSTED: CW-BASE ( -- ) 0 CODE:START ! ; CW-BASE" TRAPS ;

public

: RUN ( -- )
   T-RESET
   TEST-RX-VIEW
   T-REPORT
   s" code-window: ok" type cr ;

;package

CODE-WINDOW-TEST:RUN
