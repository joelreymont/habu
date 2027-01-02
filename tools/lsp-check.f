\ lsp-check.f - the language server's check of one open document through
\ VERIFY-BYTES-AT (tools/check-verify-core.f).
\ Every check reads each other open document in place of its file on disk,
\ under the file's canonical path. STORAGE CLASS. PROCESS-GLOBAL: the check in
\ progress belongs to the server's one task.
\
\ Whatever a document's check comes to, the document's list is published: the
\ records the check wrote; before them, when it did not complete, one saying
\ why; after them, for each rejection in a file another open document holds,
\ whose own check may not make it, the same at the document's act that loads the
\ file.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fd.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/adt/option.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/json/write.f
require tools/check-verify-core.f
require tools/lsp-docs.f
require tools/lsp-line.f
require tools/lsp-defs.f
require tools/lsp-diag.f

package LSP-CHECK
using LSP-DOCS
using LSP-LINE
using JSON

public

\ A guard against a deadlock, or a document whose load does not end, and nothing
\ else: a check of src/lib/sparql/emit.f's whole closure takes about half a
\ second.
60000 constant CHECK-MS

private

10 constant LF

variable SUBJECT                         \ the slot being checked
variable PUBLISHABLE                     \ whether its check completed,
TYPED-VARIABLE VERIFIED bool             \ whether its verdict was verified,
TYPED-VARIABLE ENDED bool                \ whether it ended, so that its records are whole,
variable CURSOR                          \ the byte of its cursor, -1 for none,
TYPED-VARIABLE DEADLINE ms               \ and the time it is given
TYPED-VARIABLE SRC-A ^u8              \ the bytes checked for uses,
variable SRC-U
TYPED-VARIABLE SRC-P ^u8              \ its path,
variable SRC-PU
TYPED-VARIABLE SRC-T ^u8              \ the tail of the word they are of,
variable SRC-TU
variable SRC-OWNER                      \ slot supplying a probe's subject, -1 for disk
40 BUFFER: OUTCOME-B                     \ and what its check came to
variable OUTCOME-U
variable BATCH-CODE
variable BATCH-K
TYPED-VARIABLE SHOWN-B ^VEC:vector<u8> SCRATCH-ONLY \ the records being published,
TYPED-VARIABLE LINE-B ^VEC:vector<u8> SCRATCH-ONLY \ one the server writes,
TYPED-VARIABLE FILE-B ^VEC:vector<u8> SCRATCH-ONLY \ and the file whose load is sought
TYPED-VARIABLE W JSON:writer
TYPED-VARIABLE LOAD-V JSON:value         \ the first load line of that file,
TYPED-VARIABLE LOADED bool               \ if there is one

: ERR ( str -- )
   {: s:str :}
   FD:STDERR s FD:WRITE-FULL ;

\ A check that did not complete says why on one stderr line; the text the
\ program or the verifier wrote follows it, as it follows a completed check's
\ verdict line:
\    lsp: URI: not checked: exit N | signal N | deadline passed
\    lsp: URI: not checked: the verifier's image holds it
\    lsp: URI: not checked: throw N
: HEAD ( -- )
   s" lsp: " ERR
   SUBJECT @ DOC-URI$ ERR
   s" : " ERR ;

: NEWLINE ( -- )  s\" \n" ERR ;

: RELAY ( -- )
   VERIFY-LOG$ {: s:str :}
   s STR:LEN 0= if exit then
   s ERR
   s STR:DATA s STR:LEN + 1- c@ LF <> if NEWLINE then ;

\ A check that completed with this verdict: said only when it wrote text
\ besides its records. It gives no reason it was not checked.
: COMPLETED ( str -- str )
   {: s:str :}
   true PUBLISHABLE !
   VERIFY-LOG$ STR:LEN 0<> if HEAD s ERR NEWLINE RELAY then
   s" " ;

: ENDING$ ( PROCESS:ending -- str )
   SB-RESET s" not checked: " SB-APPEND
   MATCH PROCESS:ending
      exited OF s" exit " SB-APPEND FMT:SB-INT ENDOF
      signaled OF s" signal " SB-APPEND FMT:SB-INT ENDOF
      timeout OF s" deadline passed" SB-APPEND ENDOF
   ;MATCH
   SB$ ;

: THROWN$ ( n -- str )
   SB-RESET s" not checked: throw " SB-APPEND FMT:SB-INT SB$ ;

: OTHERS ( [ str str -- ] -- )  SUBJECT @ swap DOC-EACH-BUT ;

\ Why the check did not complete, empty when it did.
: VERIFY ( -- str )
   SUBJECT @ {: slot:n :}
   slot DOC-TEXT$ slot DOC-PATH$ CURSOR @ [: OTHERS ;] DEADLINE @
   VERIFY-BYTES-AT
   true ENDED !
   MATCH verdict
      verified OF true VERIFIED ! s" verified" COMPLETED ENDOF
      rejected OF s" rejected" COMPLETED ENDOF
      engine-provided OF s" engine-provided" COMPLETED ENDOF
      held OF s" not checked: the verifier's image holds it" ENDOF
      incomplete OF ENDING$ ENDOF
      deferred OF s" deferred" COMPLETED ENDOF
   ;MATCH ;

: OUTCOME! ( str -- )
   {: s:str :}
   s STR:DATA OUTCOME-B s STR:LEN BYTE-COPY
   s STR:LEN OUTCOME-U ! ;

: COMPLETE-OUTCOME ( str -- )
   true PUBLISHABLE ! OUTCOME! ;

\ The check of the bytes as the file at the path, for the uses of the tail,
\ its verdict's name in OUTCOME-B.
: USES-VERDICT ( verdict -- )
   MATCH verdict
      verified OF true VERIFIED ! s" verified" COMPLETE-OUTCOME ENDOF
      rejected OF s" rejected" COMPLETE-OUTCOME ENDOF
      engine-provided OF s" engine-provided" COMPLETE-OUTCOME ENDOF
      held OF s" held" OUTCOME! ENDOF
      incomplete OF
         MATCH PROCESS:ending
            exited OF drop ENDOF
            signaled OF drop ENDOF
            timeout OF ENDOF
         ;MATCH
         s" incomplete" OUTCOME!
      ENDOF
      deferred OF s" deferred" COMPLETE-OUTCOME ENDOF
   ;MATCH ;

: CHECKED ( -- )
   SRC-A @ SRC-U @ >str SRC-P @ SRC-PU @ >str SRC-T @ SRC-TU @ >str
   [: -1 swap DOC-EACH-BUT ;] CHECK-MS >MS
   VERIFY-BYTES-OF USES-VERDICT ;

: PROBED ( [ -- ] -- [ -- ] )
   PUBLISHABLE @ if
      VERIFY-FILES$ VERIFY-DEFS$ VERIFY-USES$ VERIFIED @
      SRC-OWNER @
      LSP-DEFS:DEFS-PROBE
   then
   dup execute ;

\ Runs the check, its end said on standard error: why it did not complete, empty
\ when it did.
: CHECK ( -- str )
   false PUBLISHABLE !
   false VERIFIED !
   false ENDED !
   [: VERIFY ;] catch {: why code:n :}
   code 0= if why else code THROWN$ then {: w:str :}
   w STR:LEN 0<> if HEAD w ERR NEWLINE RELAY then
   w ;

\ ---- what a check publishes ------------------------------------------------------

: SUBJECT$ ( -- str )  SUBJECT @ DOC-CANON$ ;
: FILE$ ( -- str )  FILE-B @ VEC:BYTES ;
: SHOWN+ ( str -- )  SHOWN-B @ VEC:APPEND ;
: LINE+ ( str -- )  SHOWN+ s\" \n" SHOWN+ ;

\ The records of a check that threw are not yet told from its other lines.
: RECORDS$ ( -- str )  ENDED @ if VERIFY-OUT$ else s" " then ;

: NOTICE ( str -- )
   {: why:str :}
   W LINE-B @ JSON:OPEN WRITE-OBJECT-START
   s" severity" s" warning" WRITE-FIELD-S WRITE-COMMA
   s" code" s" W-NOT-CHECKED" WRITE-FIELD-S WRITE-COMMA
   s" message" why WRITE-FIELD-S WRITE-COMMA
   s" file" SUBJECT$ WRITE-FIELD-S
   WRITE-OBJECT-END
   WRITTEN$ LINE+  W JSON:CLOSE ;

\ The string member of this name decoded into FILE-B, empty without one.
: FILE! ( JSON:value str -- )
   FILE-B @ 0 VEC:RESIZE
   FIND MATCH option
      none OF ENDOF
      some OF {: f :} f STRING? if f FILE-B @ APPEND-STRING then ENDOF
   ;MATCH ;

: LOAD-LINE ( str -- )
   {: line:str :}
   LOADED @ if exit then
   line PARSE {: v :}
   v s" path" FILE$ MEMBER= if v LOAD-V !  true LOADED ! then ;

\ The bytes of the operand of the document's act that loads the file in FILE$,
\ itself or through the files it loads; 0 and 0 when no load line names it. A
\ file's first load is written before anything in it, so each step goes back.
: ACT ( -- n n )
   begin
      false LOADED !
      VERIFY-LOADS$ [: LOAD-LINE ;] EACH-LINE
      LOADED @ 0= if 0 0 exit then
      LOAD-V @ s" in" SUBJECT$ MEMBER= 0=
   while
      LOAD-V @ s" in" FILE!
   repeat
   LOAD-V @ s" byte_start" INT-MEMBER drop
   LOAD-V @ s" byte_end" INT-MEMBER drop ;

: TEXT-OF ( ^JSON:writer JSON:value str -- ^JSON:writer )
   STRING-MEMBER if WRITE-RAW else drop then ;

\ The record's message after its file and line.
: PLACED ( ^JSON:writer JSON:value -- ^JSON:writer )
   {: v :}
   s\" \"" WRITE-RAW
   v s" file" TEXT-OF s" :" WRITE-RAW
   v s" line" INT-MEMBER if WRITE-U s" :" WRITE-RAW else drop then
   s"  " WRITE-RAW
   v s" message" TEXT-OF
   s\" \"" WRITE-RAW ;

: PLACE? ( JSON:value -- bool )
   {: name :}
   name s" file" STRING=  name s" line" STRING= or
   name s" column" STRING= or  name s" byte_start" STRING= or
   name s" byte_end" STRING= or  name s" message" STRING= or ;

: OTHER-MEMBER ( ^JSON:writer JSON:value JSON:value -- ^JSON:writer )
   {: name v :}
   name PLACE? if exit then
   WRITE-COMMA name RAW$ v TEXT$ WRITE-FIELD-RAW ;

: AT-ACT ( JSON:value -- )
   {: v :}
   ACT {: from:n to:n :}
   W LINE-B @ JSON:OPEN WRITE-OBJECT-START
   s" file" SUBJECT$ WRITE-FIELD-S WRITE-COMMA
   s" byte_start" from WRITE-FIELD-U WRITE-COMMA
   s" byte_end" to WRITE-FIELD-U WRITE-COMMA
   s" message" WRITE-KEY v PLACED
   v [: OTHER-MEMBER ;] EACH-MEMBER
   WRITE-OBJECT-END
   WRITTEN$ LINE+  W JSON:CLOSE ;

: BORROWED ( str -- )
   {: line:str :}
   line PARSE {: v :}
   v s" severity" s" error" MEMBER= 0= if exit then
   v s" file" FILE!
   FILE$ SUBJECT$ STR:= if exit then
   FILE$ DOC-HOLDING MATCH option
      none OF ENDOF
      some OF drop v AT-ACT ENDOF
   ;MATCH ;

: SHOWS ( str -- )
   {: why:str :}
   why STR:LEN 0<> if why NOTICE then
   RECORDS$ SHOWN+
   RECORDS$ [: BORROWED ;] EACH-LINE ;

: OWN-LOAD ( str -- )
   {: line:str :}
   line PARSE s" in" SUBJECT$ MEMBER= if line LINE+ then ;

\ The document's own loads, for its links.
: LOADS! ( -- )
   SHOWN-B @ 0 VEC:RESIZE
   VERIFY-LOADS$ [: OWN-LOAD ;] EACH-LINE
   SHOWN-B @ VEC:BYTES SUBJECT @ DOC-LOADS! ;

\ A completed check replaces the document's definitions, uses and loads; another
\ end keeps its definitions for workspace symbols.
: KEEPS ( -- )
   SUBJECT @ DOC-CLEAN
   PUBLISHABLE @ 0<> {: complete:bool :}
   complete if LOADS! else s" " SUBJECT @ DOC-LOADS! then
   VERIFY-FILES$ VERIFY-DEFS$ VERIFY-USES$ VERIFY-UNREAD$
   SUBJECT @ complete VERIFIED @ LSP-DEFS:DEFS-KEEP ;

: BUFS! ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES SHOWN-B !
   HEAP:ALLOCATOR VEC:NEW-BYTES LINE-B !
   HEAP:ALLOCATOR VEC:NEW-BYTES FILE-B ! ;

: BUFS-DELETE ( -- )
   SHOWN-B @ VEC:DELETE  LINE-B @ VEC:DELETE  FILE-B @ VEC:DELETE ;

public

\ Checks the document in this slot, given this long, keeps what the check read
\ and publishes its list. At a cursor, a byte no less than 0, the check only
\ offers VERIFY-CANDIDATES$: the document still waits for a check if it did, and
\ keeps its last one's results.
: RUN-AT ( n n ms -- )
   DEADLINE ! CURSOR ! SUBJECT !
   CHECK {: why:str :}
   CURSOR @ 0 >= if exit then
   BUFS!
   why SHOWS
   SUBJECT @ SHOWN-B @ VEC:BYTES LSP-DIAG:PUBLISH
   KEEPS
   BUFS-DELETE ;

\ Checks the bytes as the file at the path, silently; a completed check is the
\ store's probe (LSP-DEFS:DEFS-PROBE) only while GATHER runs.
: USES ( str str str n [ -- ] -- )
   {: s:str p:str t:str owner:n gather :}
   s STR:DATA SRC-A !
   s STR:LEN SRC-U !
   p STR:DATA SRC-P !
   p STR:LEN SRC-PU !
   t STR:DATA SRC-T !
   t STR:LEN SRC-TU !
   owner SRC-OWNER !
   false PUBLISHABLE !
   false VERIFIED !
   [: CHECKED ;] catch {: code:n :}
   code 0<> if
      SB-RESET s" throw " SB-APPEND code FMT:SB-INT SB$ OUTCOME!
   then
   gather [: PROBED ;] catch {: rc:n :} drop
   LSP-DEFS:DEFS-UNPROBE
   LSP-DEFS:PROBE-DISK-CLEAR
   rc 0<> if rc throw then ;

\ Primitive references can check a bounded group in one isolated child.
\ Each result is exposed as the usual single probe while GATHER runs.
: USES-BATCH-BEGIN ( str -- )
   0 BATCH-CODE ! VERIFY-REF-BATCH-BEGIN ;

: USES-BATCH-ADD ( str str -- )
   [: -1 swap DOC-EACH-BUT ;] VERIFY-BATCH-ADD ;

: USES-BATCH-RUN ( -- )
   [: CHECK-MS >MS VERIFY-BATCH-RUN ;] catch BATCH-CODE ! ;

: USES-BATCH-WAVE-BEGIN ( -- ) VERIFY-BATCH-WAVE-BEGIN ;
: USES-BATCH-WAVE-ADD ( -- ) VERIFY-BATCH-WAVE-ADD ;
: USES-BATCH-WAVE-RUN ( -- ) CHECK-MS >MS VERIFY-BATCH-WAVE-RUN ;
: USES-BATCH-WAVE-LOAD ( n -- ) VERIFY-BATCH-WAVE-LOAD BATCH-CODE ! ;

: USES-BATCH-N ( -- n )  VERIFY-BATCH-N ;

: USES-BATCH-CLEAN? ( -- bool )
   BATCH-CODE @ 0<> if false exit then
   VERIFY-BATCH-CLEAN? ;

: USES-BATCH-CHECKED ( -- )
   BATCH-K @ VERIFY-BATCH-RESULT USES-VERDICT ;

\ False leaves the subject untouched so the caller can retry it one-shot.
: USES-BATCH-RESULT ( n n [ -- ] -- bool )
   {: k:n owner:n gather :}
   false PUBLISHABLE !
   false VERIFIED !
   owner SRC-OWNER !
   BATCH-CODE @ 0<> if false exit then
   k BATCH-K !
   [: USES-BATCH-CHECKED ;] catch 0<> if false exit then
   VERIFY-BATCH-COMPLETE? 0= if false exit then
   gather [: PROBED ;] catch {: rc:n :} drop
   LSP-DEFS:DEFS-UNPROBE
   LSP-DEFS:PROBE-DISK-CLEAR
   rc 0<> if rc throw then
   true ;

\ What the last USES check came to: its verdict's name, or `throw N`.
: OUTCOME$ ( -- str )  OUTCOME-B OUTCOME-U @ >str ;


;using
;using
;using
;package
