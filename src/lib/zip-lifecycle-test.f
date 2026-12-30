\ zip-lifecycle-test.f - a host fault during CLOSE keeps the host's code and
\ still retires the archive, a halt during disposal takes effect after the
\ archive's node is freed, and what is staged leaves no buffer, keeps an open
\ input's bytes, counts names and survives a failed write.
require src/lib/string.f
require src/lib/zip.f
require src/lib/zip-test-fixture.f
require src/lib/test/assert.f
require src/lib/zip-state.f
require src/lib/zip-types.f
require src/lib/task.f
require src/lib/adt/result.f          \ the join's answer is MATCHed here
require src/lib/test/wait.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/span.f
require src/lib/zip-raw.f
require src/lib/adt/nullable.f

package ZIP-TEST
public
EXPORT ORIGINAL$
;package

package ZIP
using FFI

create BASE PATH-CAP allot
variable BASE-LEN
create PATH-BUF PATH-CAP allot
TYPED-VARIABLE CLOSE-NODE ^archive-rec
variable CLOSE-STARTED
variable CLOSE-FINISHED
variable LOCK-HELD
TASK:MIN-STACK TASK:TASK ZIP-LOCK-HOLDER
TASK:MIN-STACK TASK:TASK ZIP-CLOSER
TASK:SEMAPHORE LOCK-RELEASE


: INPUT$ ( -- str )
   BASE BASE-LEN @ >str s" input.zip" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str ;


: LIFECYCLE-SETUP ( -- )
   s" habu-zip-lifecycle" FS:MKTEMP-DIR {: directory:str :}
   directory STR:DATA BASE directory STR:LEN BYTE-COPY directory STR:LEN BASE-LEN !
   BASE directory STR:LEN >str FS:CLEANUP-TREE+
   INPUT$ ZIP-TEST:ORIGINAL$ FS:WRITE-ALL ;


\ A halt requested while disposal waits takes effect after the node is
\ unregistered and freed, or what it owns is released twice.
: HOLD-ZIP-LOCK ( -- )
   STATE-GET
   1 LOCK-HELD atomic!
   LOCK-RELEASE TASK:WAIT-SEM
   STATE-RELEASE
   1 TASK:RETURN ;

: CLOSE-UNDER-HALT ( -- )
   1 CLOSE-STARTED atomic!
   CLOSE-NODE @ DISCARD-NODE
   1 CLOSE-FINISHED atomic!
   TASK:PAUSE
   2 CLOSE-FINISHED atomic! ;

: HOLDER-JOIN-OK ( result<n,n> -- )
   MATCH result ok OF 1 T= ENDOF err OF 0 T= ENDOF ;MATCH ;

: CLOSER-JOIN-HALTED ( result<n,n> -- )
   MATCH result ok OF 0 T= ENDOF err OF E-TASK-NO-RESULT T= ENDOF ;MATCH ;

: HALT-DURING-CLOSE ( -- )
   INPUT$ OPEN ARCHIVE-NODE CLOSE-NODE !
   0 CLOSE-STARTED atomic! 0 CLOSE-FINISHED atomic! 0 LOCK-HELD atomic!
   0 LOCK-RELEASE TASK:SEMAPHORE-INIT
   ['] HOLD-ZIP-LOCK ZIP-LOCK-HOLDER TASK:ACTIVATE
   LOCK-HELD 1 ZIP-LOCK-HOLDER TEST-WAIT:FOR-CELL
   ['] CLOSE-UNDER-HALT ZIP-CLOSER TASK:ACTIVATE
   [: CLOSE-STARTED atomic@ 0<> ;] TEST-WAIT:POLL
   ZIP-CLOSER TASK:HALT
   LOCK-RELEASE TASK:SIGNAL-SEM
   ZIP-LOCK-HOLDER TASK:JOIN HOLDER-JOIN-OK
   ZIP-CLOSER TASK:JOIN CLOSER-JOIN-HALTED
   CLOSE-FINISHED @ 1 T=
   ARCHIVES @ MATCH nullable none OF true ENDOF some OF drop false ENDOF ;MATCH
   TTRUE
   LOCK-RELEASE TASK:SEMAPHORE-DESTROY ;


: CLOSE-KEEP ( archive -- archive ) dup CLOSE ;

: SNAP-FD-GONE ( -- )
   INPUT$ OPEN {: archive:archive :}
   s" the snapshot's descriptor closes under it" T-LABEL
   archive ARCHIVE-NODE ARCHIVE-REC-SNAP-FD @ OS-FILE:CLOSE-ERRNO 0 T=
   s" CLOSE with the snapshot's descriptor closed is E-FS-IO" T-LABEL
   archive [: CLOSE-KEEP ;] catch E-FS-IO T= drop
   s" CLOSE retired the archive whose snapshot's descriptor was closed" T-LABEL
   archive [: CLOSE-KEEP ;] catch E-HANDLE T= drop ;

100000 constant STAGED-LEN
STAGED-LEN BUFFER: STAGED-BUF

\ STAGED-LEN bytes that differ with n.
: STAGED$ ( n -- str ) {: from:n :}
   STAGED-LEN 0 ?do
      i 7 * i 8 rshift xor from + $FF and >U8 STAGED-BUF i + c!
   loop
   STAGED-BUF STAGED-LEN >str ;

: STAGED-FILL ( n SPAN:span<u8> -- ) {: byte:n dst :}
   dst SPAN:LEN 0 ?do byte >U8 dst i SPAN:U8! loop ;

: BUFFERS+ ( n nullable<buffer-rec> -- n )
   MATCH nullable
      none OF ENDOF
      some OF BUFFER-REC-LINK @ swap 1+ swap RECURSE ENDOF
   ;MATCH ;
: BUFFERS ( archive -- n ) ARCHIVE-NODE ARCHIVE-REC-BUFFERS @ 0 swap BUFFERS+ ;

: STAGED-NO-BUFFER ( -- )
   INPUT$ ZIP-TEST:ORIGINAL$ FS:WRITE-ALL
   INPUT$ EDIT {: archive:archive :}
   archive BUFFERS {: before:n :}
   s" ADD leaves no buffer" T-LABEL
   archive s" big.bin" 0 STAGED$ ADD  archive BUFFERS before T=
   s" REPLACE of a stored member leaves no buffer" T-LABEL
   archive archive 0 ENTRY 1 STAGED$ REPLACE  archive BUFFERS before T=
   s" REPLACE of a deflated member leaves no buffer" T-LABEL
   archive archive 1 ENTRY 2 STAGED$ REPLACE  archive BUFFERS before T=
   s" REPLACE-WITH leaves no buffer" T-LABEL
   archive archive 2 ENTRY STAGED-LEN 65 [: STAGED-FILL ;] REPLACE-WITH
   archive BUFFERS before T=
   archive CLOSE ;

\ The input's bytes, read to its end into a buffer of the archive's.
: INPUT-ALL ( ^archive-rec input n -- str ) {: node:^ from:input len:n :}
   node len BUFFER-ALLOC {: buf:^ :}
   from INPUT-NODE buf len >str COPY-INPUT 2drop
   from CLOSE-ENTRY buf len >str ;

: STAGED-TWICE ( n -- ) {: idx:n :}
   INPUT$ ZIP-TEST:ORIGINAL$ FS:WRITE-ALL
   INPUT$ EDIT {: archive:archive :}
   archive idx ENTRY {: member:entry :}
   archive member 1 STAGED$ REPLACE
   archive member READ 1 STAGED$ T$=
   archive member OPEN-ENTRY {: early:input :}
   archive member 2 STAGED$ REPLACE
   archive member READ 2 STAGED$ T$=
   archive ARCHIVE-NODE early STAGED-LEN INPUT-ALL 1 STAGED$ T$=
   archive CLOSE ;

: NAME-TAKEN ( archive str -- ) {: archive:archive name:str :}
   [: archive name s" x" ADD ;] E-ENTRY TTHROWSQ ;

: DROP-AT ( archive n -- ) {: archive:archive idx:n :}
   archive archive idx ENTRY REMOVE ;

\ ORIGINAL$'s members 3 and 4 are both named dup.
: NAMES-COUNTED ( -- )
   INPUT$ ZIP-TEST:ORIGINAL$ FS:WRITE-ALL
   INPUT$ EDIT {: archive:archive :}
   s" a member removed before the first ADD gives up its name once" T-LABEL
   archive 0 DROP-AT
   archive s" stored.txt" s" new" ADD
   archive s" stored.txt" NAME-TAKEN
   archive 0 DROP-AT
   archive s" stored.txt" NAME-TAKEN
   s" a name two members hold is free once both are removed" T-LABEL
   archive 3 DROP-AT  archive s" dup" NAME-TAKEN
   archive 3 DROP-AT  archive s" dup" NAME-TAKEN
   archive 4 DROP-AT  archive s" dup" s" one" ADD
   archive s" dup" NAME-TAKEN
   archive COMMIT
   INPUT$ OPEN {: result:archive :}
   result COUNT 4 T=
   result result 2 ENTRY READ s" new" T$=
   result result 3 ENTRY READ s" one" T$=
   result CLOSE ;

\ A read-only descriptor stands in for the staged file's while one ADD writes.
: STAGED-WRITE-FAILS ( -- )
   INPUT$ ZIP-TEST:ORIGINAL$ FS:WRITE-ALL
   INPUT$ EDIT {: archive:archive :}
   archive s" a" s" first" ADD
   archive ARCHIVE-NODE ARCHIVE-REC-STAGED-FD {: slot:^ :}
   slot @ INPUT$ FS:>PATHZ OS-FILE:OPEN-RD {: staged:n source:n :}
   source slot !
   [: archive s" b" s" lost" ADD ;] E-FS-IO TTHROWSQ
   staged slot ! source OS-FILE:CLOSE-ERRNO 0 T=
   archive s" b" s" second" ADD
   archive COMMIT
   INPUT$ OPEN {: result:archive :}
   result COUNT 7 T=
   result result 5 ENTRY READ s" first" T$=
   result result 6 ENTRY READ s" second" T$=
   result CLOSE ;

: STAGED-RUN ( -- )
   STAGED-NO-BUFFER
   s" a stored member replaced twice" T-LABEL 0 STAGED-TWICE
   s" a deflated member replaced twice" T-LABEL 1 STAGED-TWICE
   NAMES-COUNTED
   s" an ADD whose write fails stages nothing" T-LABEL
   STAGED-WRITE-FAILS T-LABEL-CLEAR ;

: LIFECYCLE-RUN ( -- )
   T-RESET FS:CLEANUP-RESET LIFECYCLE-SETUP
   SNAP-FD-GONE HALT-DURING-CLOSE STAGED-RUN
   FS:CLEANUP-RUN T-REPORT ;


LIFECYCLE-RUN
;using
;package
