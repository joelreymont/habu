\ Run in a child: a caught failed text keeps its code and gives back its words'
\ ordinals, so a later word may take one; each report charges only the word
\ that ran, and a sample in the kept code belongs to no word.

require src/core/exit-status.f
require src/lib/test/eval.f
require src/habu/profiler.f
require src/lib/fmt.f

variable TRIM-IX
variable TRIM-PC
\ Runs the failed text's kept code after its records are cut.
defer TRIM-RUN ( -- )

\ The code of the word the text named s defined.
: START-OF ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" profiler rewind: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

: FAIL-TEXT ( str -- )
   TEST-EVAL:RC 73 <> if
      s" profiler rewind: text did not fail" EXIT-STATUS:FAILURE die then ;

\ A cut word has no index entry, so no record owns the failed text's kept code.
: VERIFY-UNOWNED ( -- )
   TRIM-PC @ prof-pc>rec -1 <> if
      s" profiler trim: a cut word's kept code is named by a record" EXIT-STATUS:FAILURE die then ;
\ The later word takes the failed text's ordinal; samples in the kept code are
\ charged to no word, so the report names no PROF-TRIM-NEW.
: VERIFY-TRIM ( -- )
   s" PROF-TRIM-NEW" XREF-FIND-CURRENT-INDEX {: new:n :}
   new TRIM-IX @ <> if
      s" profiler trim: the failed text's ordinal was not given back" EXIT-STATUS:FAILURE die then
   VERIFY-UNOWNED
   0 prof-on  TRIM-RUN  prof-off
   prof-json
   s" PROF-TRIM-NEW" START-OF prof-pc>rec new <> if
      s" profiler trim: new pc has no live record" EXIT-STATUS:FAILURE die then
   new prof-row ;
S\" : PROF-TRIM-OLD ( -- ) 100000000 0 ?do i drop loop ;\ns\" PROF-TRIM-OLD\" XREF-FIND-CURRENT-INDEX TRIM-IX !\ns\" PROF-TRIM-OLD\" START-OF TRIM-PC !\n: PROF-TRIM-SET ( -- ) [: PROF-TRIM-OLD ;] is TRIM-RUN ;\nPROF-TRIM-SET\n0 prof-on\nPROF-TRIM-OLD\nprof-off\n73 throw\n" FAIL-TEXT
S\" : PROF-TRIM-NEW ( -- n ) 7 ;\nVERIFY-TRIM\n73 throw\n" FAIL-TEXT
prof-json
VERIFY-UNOWNED

\ A failed text's word keeps the samples it took before the report names them.
S\" 0 prof-on\n: PROF-LATE-TRIM ( -- ) 100000000 0 ?do i drop loop ;\nPROF-LATE-TRIM\nprof-off\n73 throw\n" FAIL-TEXT
prof-json

\ The donor's code stays; the word defined after it gets code of its own and
\ the next report charges it, not the donor.
variable REUSE-PC
S\" : PROF-RECLAIM-DONOR ( -- ) 100000000 0 ?do i drop loop ;\ns\" PROF-RECLAIM-DONOR\" START-OF REUSE-PC !\n0 prof-on\n73 throw\n" FAIL-TEXT
: PROF-RECLAIM-TARGET ( -- n ) 100000000 0 ?do i drop loop 42 ;
: VERIFY-RECLAIM ( -- )
   s" PROF-RECLAIM-TARGET" START-OF REUSE-PC @ <= if
      s" profiler reclaim: code address was reused" EXIT-STATUS:FAILURE die then
   PROF-RECLAIM-TARGET 42 <> if
      s" profiler reclaim: target returned wrong value" EXIT-STATUS:FAILURE die then
   prof-off
   prof-json ;
VERIFY-RECLAIM

\ A profiled session outlives more failed texts' words than the dictionary has
\ slots: each round's sampled word names its IDs, and an ID no sample counted
\ is given again, so 600 rounds of 301 words complete.
create PROF-IDS-TEXT 20000 allot
variable PROF-IDS-N
: PROF-IDS+ ( str -- ) {: s:str :}
   s STR:DATA  PROF-IDS-TEXT PROF-IDS-N @ +  s STR:LEN BYTE-COPY
   s STR:LEN PROF-IDS-N +! ;
: PROF-IDS-MAKE ( -- )
   0 PROF-IDS-N !
   300 0 ?do s" : PROF-IDS-W" PROF-IDS+  i FMT:INT$ PROF-IDS+  s"  ( -- n ) 1 ; " PROF-IDS+ loop
   s" : PROF-IDS-SPIN ( -- ) 3000000 0 ?do i drop loop ; PROF-IDS-SPIN 73 throw" PROF-IDS+ ;
: PROF-IDS-ROUND ( -- ) PROF-IDS-TEXT PROF-IDS-N @ >str FAIL-TEXT ;
: VERIFY-IDS ( -- )
   PROF-IDS-MAKE  0 prof-on
   600 0 ?do PROF-IDS-ROUND loop
   prof-off ;
VERIFY-IDS
