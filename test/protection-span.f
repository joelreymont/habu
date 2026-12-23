\ protection-span.f - code-ceiling, task user-area bounds and long-body
\ regressions.

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package PROTECTION-TEST

: CAPTURE ( str -- str str PROCESS:ending ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN ;

: EXPECT ( str n -- ) {: src:str want:n :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc want T-ENDING-EXITED= ;

: ACCEPTS ( str -- )
   0 EXPECT ;

: TEST-TASK-USER ( -- )
   s" require src/lib/task.f -1 TASK:+USERS PST-WRAP u8" EXIT-STATUS:UNCAUGHT EXPECT ;

\ An ordinary definition whose body text passes 20000 bytes: PST-LONG calls a
\ word with a 59-byte name 350 times, 60 bytes of text each with its separator.
\ The child's check spells the count.
$8000 constant LONG-CAP
create LONG-SRC LONG-CAP allot
variable LONG-U
: LONG+ ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ LONG-SRC LONG-U @ + i + c! loop
   LONG-U @ s STR:LEN + LONG-U ! ;
: STEP$ ( -- str )
   s" PST-ADD-ONE-TO-THE-COUNT-OF-STEPS-IN-A-LONG-DEFINITION-BODY" ;
: LONG$ ( -- str )
   0 LONG-U !
   s" : " LONG+  STEP$ LONG+  s"  ( n -- n ) 1 + ; : PST-LONG ( -- n ) 0" LONG+
   350 0 ?do s"  " LONG+  STEP$ LONG+ loop
   s"  ; : PST-RUN ( -- ) PST-LONG 350 <> if 1 throw then ; PST-RUN" LONG+
   LONG-SRC LONG-U @ >str ;

\ The body text grows with the definition: one past 20000 bytes of text runs.
: TEST-BODY-TEXT ( -- )
   LONG$ ACCEPTS ;

\ The body-text block's first capacity, filled exactly and then passed: its own
\ process, whose first capture maps the block at that capacity. Every rejection
\ is placed in the text evaluated, none in the body text's copy.
: TEST-BODY-FIRST-CAP ( -- )
   s" require test/fixtures/protection-span-body.f" {: src:str :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc 0 T-ENDING-EXITED=
   err s" evaluates the text below" STR:CONTAINS? TTRUE
   err s" <input>" STR:CONTAINS? TFALSE ;

\ A grown block keeps what the definition being captured placed in it: a
\ `does>` clause that grows the block past the signature it opened with still
\ states what it creates, and a body grown past the next capacity still places
\ the type error of its first line under that line's `+`. Its own process: the
\ sizes count from the block's first capacity.
: GROWN$ ( -- str )
   0 LONG-U !
   s" : " LONG+  STEP$ LONG+
   s"  ( n -- n ) 1 + ; : PST-DOES ( -- ) create 0 , does> ( -- ^n )" LONG+
   140 0 ?do s"  0 " LONG+  STEP$ LONG+  s"  drop" LONG+ loop
   s"  ; PST-DOES PST-MADE : PST-GOOD ( -- ^n ) PST-MADE ;" LONG+
   s"  PST-GOOD @ 0 <> [if] 3 throw [then]" LONG+
   S\" \n: PST-ROWS ( -- n ) 0\n   s\" x\" +" LONG+
   280 0 ?do s"  " LONG+  STEP$ LONG+ loop
   S\" \n   ;\n" LONG+
   LONG-SRC LONG-U @ >str ;

: TEST-BODY-GROWN ( -- )
   GROWN$ {: src:str :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc EXIT-STATUS:REJECTED T-ENDING-EXITED=
   err s" `+` takes n n" STR:CONTAINS? TTRUE
   err S\" evaluated:    s\" x\" + " STR:CONTAINS? TTRUE
   err S\" \n                        ^ takes" STR:CONTAINS? TTRUE ;

\ Its own process, since the fill leaves the image no code space.
: TEST-CODE-FULL ( -- )
   s" require test/fixtures/protection-span-full.f" {: src:str :}
   src CAPTURE {: out:str err:str oc :}
   src out err oc 0 T-ENDING-EXITED=
   err s" the code space is full at `PST0" STR:CONTAINS? TTRUE
   err s" the code space is full at `PST-LONG-NAME`" STR:CONTAINS? TTRUE
   err s" the code space is full at `PST-A`" STR:CONTAINS? TTRUE
   err s" the code space is full at `PST-B`" STR:CONTAINS? TTRUE
   err s" the code space is full at `PST-C`" STR:CONTAINS? TTRUE ;

public

: RUN ( -- )
   T-RESET
   TEST-CODE-FULL
   TEST-TASK-USER
   TEST-BODY-TEXT
   TEST-BODY-FIRST-CAP
   TEST-BODY-GROWN
   T-REPORT
   s" protection-span: ok" type cr ;

;package

PROTECTION-TEST:RUN
