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

\ The uncaught fault's record up to its address.
: FAULT-RECORD$ ( -- str )
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n  = address: 0x" ;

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
   err FAULT-RECORD$ STR:STARTS-WITH? TTRUE ;

: ACCEPTS ( str -- )  0 EXPECT ;

: TEST-RX-VIEW ( -- )
   s" a raw store above CP faults: the RX view is not writable" T-LABEL
   s" TRUSTED: CW-FAR ( -- ) 0 cp@ $40000 + ! ; CW-FAR" TRAPS
   s" the same address reads, so the rejection is about writability" T-LABEL
   s" TRUSTED: CW-READ ( -- ) cp@ $40000 + @ drop ; CW-READ" ACCEPTS
   s" the region's first address is not writable either" T-LABEL
   s" TRUSTED: CW-BASE ( -- ) 0 CODE:START ! ; CW-BASE" TRAPS ;

\ undefine writes a dictionary record: a child sharing the records would hide
\ CW-KEEP from the parent's next token.
: TEST-FORK-REGION ( -- )
   s" a forked child's dictionary writes leave the parent unchanged" T-LABEL
   S\" require src/lib/error.f\nrequire src/lib/process-fork.f\n: CW-KEEP ( -- n ) 17 ;\n: CW-CHILD ( -- ) s\" undefine CW-KEEP\" evaluate-closed ;\n: CW-FORK ( -- ) PROC-FORK:CHECKED dup PID>N 0= if drop ['] CW-CHILD ERROR:CHILD-TOP then PID>N wait-status 0<> if 75 throw then ;\nCW-FORK CW-KEEP .\n"
   dup CAPTURE {: out:str err:str oc :}
   out err oc 0 T-ENDING-EXITED=
   out S\" 17\n" T$=
   err STR:LEN 0 T= ;

\ The word that forks is defined after its task started, past the CP and the
\ record count the task holds. The child's own exit status is the evidence: one
\ whose region lacks that word ends before it reaches CHILD.
: TEST-LATE-FORK ( -- )
   s" a child forked by a word newer than its task runs on in that word" T-LABEL
   S\" require src/lib/task.f\nrequire src/lib/error.f\nrequire src/lib/process-fork.f\n65536 TASK:TASK WORKER\nTASK:SEMAPHORE GO\nTYPED-VARIABLE WORD [ -- ]\n0 GO TASK:SEMAPHORE-INIT\n: WORK ( -- ) GO TASK:WAIT-SEM WORD @ execute 0 TASK:RETURN ;\n' WORK WORKER TASK:ACTIVATE\n: CHILD ( -- ) s\" \" 7 die ;\n: LATE ( -- ) PROC-FORK:CHECKED dup PID>N 0= if drop ['] CHILD ERROR:CHILD-TOP then PID>N wait-status 256 / . ;\n' LATE WORD !\nGO TASK:SIGNAL-SEM\n: JOINED ( -- ) WORKER TASK:JOIN MATCH result ok OF . ENDOF err OF . ENDOF ;MATCH ;\nJOINED\n"
   dup CAPTURE {: out:str err:str oc :}
   out err oc 0 T-ENDING-EXITED=
   out S\" 7\n0\n" T$=
   err STR:LEN 0 T= ;

\ Main defines for as long as the task forks, and each child runs the newest xt
\ its own DATA holds: a colon word's, or one `does>` patched after its record was
\ published. A child without the code, or with it unpatched, misses the 7. The
\ task forks until main has defined during 64 of its forks, however each thread
\ is scheduled.
: TEST-FORK-RACE ( -- )
   s" a child forked while main defines runs the newest word" T-LABEL
   S\" require src/lib/adt/result.f\nrequire src/lib/task.f\nrequire src/lib/error.f\nrequire src/lib/process-fork.f\n65536 TASK:TASK WORKER\nTYPED-VARIABLE WORD [ -- n ]\nvariable MADE\nvariable RACED\nvariable BAD\n: MAKE ( n -- ) create , does> ( -- n ) @ ;\n: ZA ( -- n ) 7 ;\n7 MAKE ZB\n' ZA WORD !\n" SB-RESET SB-APPEND
   S\" : CHILD ( -- ) WORD @ execute 7 <> if s\" \" 9 die then ;\n: ONE ( -- ) MADE @ PROC-FORK:CHECKED dup PID>N 0= if drop ['] CHILD ERROR:CHILD-TOP then swap MADE @ <> if 1 RACED +! then PID>N wait-status 0<> if 1 BAD +! then ;\n: WORK ( -- ) begin RACED @ 64 < while ONE repeat 0 TASK:RETURN ;\n" SB-APPEND
   S\" : DEFINES ( -- ) s\" undefine ZA : ZA ( -- n ) 7 ; ' ZA WORD ! undefine ZB 7 MAKE ZB ' ZB WORD !\" evaluate-closed 1 MADE +! ;\n: RUN ( -- ) ['] WORK WORKER TASK:ACTIVATE begin WORKER TASK:DONE? 0= while DEFINES repeat WORKER TASK:JOIN MATCH result ok OF . ENDOF err OF . ENDOF ;MATCH BAD @ . ;\nRUN\n" SB-APPEND
   SB$ dup CAPTURE {: out:str err:str oc :}
   out err oc 0 T-ENDING-EXITED=
   out S\" 0\n0\n" T$=
   err STR:LEN 0 T= ;

public

: RUN ( -- )
   T-RESET
   TEST-RX-VIEW
   TEST-FORK-REGION
   TEST-LATE-FORK
   TEST-FORK-RACE
   T-REPORT
   s" code-window: ok" type cr ;

;package

CODE-WINDOW-TEST:RUN
