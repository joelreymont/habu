\ More than 129 C entry points, including an entry saved before table growth.
require src/lib/test/assert.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f
require src/lib/codegen.f
require src/lib/adt/result.f

package FFI-CB-GROWTH-TEST
private

PROCESS-SYMBOLS
FUNCTION: QSORT qsort ( ^u8 n n n -- )
;FUNCTION

4 constant ENTRY-N
create ENTRIES ENTRY-N cells allot
variable EARLY-FN
variable LATE-FN
CODEGEN:BUFFER GEN
TASK:MIN-STACK TASK:TASK WORKER

CALLBACK: EARLY ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK

: ORDER ( ^u8 ^u8 -- n ) {: a b :}
   a CELL-VIEW @ b CELL-VIEW @ - ;

' ORDER EARLY-BODY !

: PAD ( n -- ) {: k:n :}
   GEN CODEGEN:RESET
   s" CALLBACK: PAD-" GEN CODEGEN:APPEND-STRING
   k GEN CODEGEN:APPEND-DECIMAL
   s"  ( -- ) ;CALLBACK" GEN CODEGEN:APPEND-STRING
   GEN CODEGEN:CONTENTS evaluate-closed ;

: FILL ( -- )
   130 0 ?do i PAD loop ;

: BIND-EARLY ( -- )
   EARLY TASK:SELF-CONTEXT FFI-CB:ENTRY EARLY-FN ! ;

BIND-EARLY
FILL

CALLBACK: LATE ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
' ORDER LATE-BODY !
CALLBACK: FAULTY ( ^u8 ^u8 -- i32 ) -777 FALLBACK ;CALLBACK

-9972 constant FAULT-CODE          \ the faulting callback's code, outside every lib block

: FAIL ( ^u8 ^u8 -- n ) 2drop FAULT-CODE throw ;
' FAIL FAULTY-BODY !

: SORT ( n -- bool ) {: fn:n :}
   4 ENTRIES ! 3 ENTRIES cell+ ! 2 ENTRIES 2 cells + ! 1 ENTRIES 3 cells + !
   ENTRIES BYTE-VIEW ENTRY-N CELL fn QSORT
   true ENTRY-N 0 ?do ENTRIES i cells + @ i 1+ = and loop ;

: WORK-ENDS-BOUND ( -- )
   LATE TASK:SELF-CONTEXT FFI-CB:ENTRY drop
   17 TASK:RETURN ;

: WORKER-ENTRIES ( -- )
   ['] WORK-ENDS-BOUND WORKER TASK:ACTIVATE
   WORKER TASK:JOIN MATCH result
      ok OF 17 T= ENDOF
      err OF drop false TTRUE ENDOF
   ;MATCH
   LATE TASK:SELF-CONTEXT FFI-CB:ENTRY LATE-FN !
   LATE-FN @ SORT TTRUE
   LATE FFI-CB:UNBIND ;

: THROW-FALLBACK ( -- )
   FAULTY TASK:SELF-CONTEXT FFI-CB:ENTRY {: fn:n :}
   2 ENTRIES ! 1 ENTRIES cell+ !
   ENTRIES BYTE-VIEW 2 CELL fn QSORT
   FAULTY FFI-CB:FAULT@ FAULT-CODE = TTRUE
   FAULTY FFI-CB:UNBIND ;

public

: RUN ( -- )
   LATE TASK:SELF-CONTEXT FFI-CB:ENTRY LATE-FN !
   EARLY-FN @ SORT TTRUE
   LATE-FN @ SORT TTRUE
   EARLY FFI-CB:UNBIND
   LATE FFI-CB:UNBIND
   WORKER-ENTRIES
   THROW-FALLBACK
   T-REPORT ;

;package

FFI-CB-GROWTH-TEST:RUN
