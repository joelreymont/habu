\ ffi-callback-fixture.f - what src/lib/ffi-callback-test.f and the child it
\ spawns (test/ffi-callback-child.f) share: libc's qsort and bsearch, the
\ thread entry points (pthread, or KERNEL32.dll's on Windows), the callbacks C
\ is handed, the cells their bodies report through, and the words that pad the
\ slot tables to their edge. Each file reopens package FFI-CB-TEST.
require src/lib/error.f
require src/lib/string.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f
require src/lib/codegen.f
require src/lib/adt/result.f

package FFI-CB-TEST
using FFI-CB

8 constant ARRAY-N
-9971 constant E-BOOM                \ the throwing comparator's code, outside every lib block
$5EA1 constant SENTINEL-A
$5EB2 constant SENTINEL-B
$1F constant SORTS-ALL               \ SORTS with every case true

HB-TARGET-WINDOWS? [if] LIBRARY ucrtbase.dll [then]
HB-TARGET-WINDOWS? 0= [if] PROCESS-SYMBOLS [then]

FUNCTION: QSORT qsort ( ^u8 n n n -- ) ;FUNCTION

\ The matched element's address as a number, 0 for none.
FUNCTION: BSEARCH bsearch ( ^u8 ^u8 n n n -- n ) ;FUNCTION

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
\ CreateThread: attributes, stack size, start, argument, flags, the id's cell.
FUNCTION: THREAD-CREATE CreateThread ( n n n n n ^u8 -- n ) ;FUNCTION
FUNCTION: SELF-THREAD GetCurrentThreadId ( -- u32 ) ;FUNCTION
[then]
HB-TARGET-WINDOWS? 0= [if]
FUNCTION: THREAD-CREATE pthread_create ( ^u8 n n n -- i32 ) ;FUNCTION
FUNCTION: SELF-THREAD pthread_self ( -- n ) ;FUNCTION
[then]

create OUTER ARRAY-N cells allot         \ the array the calling task sorts
create INNER ARRAY-N cells allot         \ the array a comparator sorts, nested
create THREAD-ARRAY ARRAY-N cells allot  \ the array a second thread sorts

variable CMP-FN                       \ the C entry each ENTRY answered
variable CMP-SELF-FN
variable CMP-VIA-FN
variable CMP-BOOM-FN
variable CMP-UNBIND-FN
variable NESTED                       \ sorts a comparator ran
variable BAD                          \ nested sorts that came back unsorted
variable SELF-DEPTH                   \ 1 inside CMP-SELF's own nested sort
variable BOOMS
variable BOOM-ON
variable UNBIND-CODE                  \ what UNBIND threw inside the comparator
variable INSIDE                       \ 1 once a body is parked
variable GATE                         \ the release a parked body waits for
variable THREAD                       \ pthread_t, or the Windows thread id
variable WHO-THREAD                   \ SELF-THREAD where WHO last ran
variable CMP-CALLER-FN
variable CALLER-WANT                  \ sorters a first comparison waits for
variable CALLER-INSIDE                \ sorters that reached CMP-CALLER
variable CALLER-MET                   \ sorters that saw CALLER-WANT inside
variable CALLER-MISSES                \ comparisons on another sorter's region
variable CALLER-UNBIND-ON             \ non-zero: a comparison tries UNBIND
variable CALLER-UNBIND-CODE
create CALLER-REGIONS 3 cells allot   \ each sorter's region, by hundreds
create CALLER-ENTERED 3 cells allot   \ 1 once that sorter reached CMP-CALLER
create ARRAY-A ARRAY-N cells allot
create ARRAY-B ARRAY-N cells allot

TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B

\ High to low, so a sort has every pair to order: base+ARRAY-N .. base+1.
: ARRAY-FILL ( ^n n -- ) {: arr:^ base:n :}
   ARRAY-N 0 ?do base ARRAY-N + i - arr i cells + ! loop ;

: ARRAY-SORTED? ( ^n n -- bool ) {: arr:^ base:n :}
   true ARRAY-N 0 ?do arr i cells + @ base 1 + i + = and loop ;

: ARRAY-SUM ( ^n -- n ) {: arr:^ :}
   0 ARRAY-N 0 ?do arr i cells + @ + loop ;

: SIGN-OF ( n n -- n ) {: a:n b:n :}
   a b < if -1 exit then
   a b > if 1 exit then
   0 ;

: CELL-ORDER ( ^u8 ^u8 -- n ) {: a b :}
   a CELL-VIEW @ b CELL-VIEW @ SIGN-OF ;

CALLBACK: CMP ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-SELF ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-VIA ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-BOOM ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-UNBIND ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: START ( n -- n ) 0 FALLBACK ;CALLBACK
\ A dispatch of every reader and an r result, never called: no C caller
\ checks u32 or arm64 i32 narrowing, an r result or a full n result.
CALLBACK: MARSHAL ( n i32 u32 ^u8 i32 u32 i32 u32 r r r r r r r r -- r )
   0.5 FFALLBACK ;CALLBACK
CALLBACK: UNSET ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: UNSET-ONE ( ^u8 ^u8 -- i32 ) 1 FALLBACK ;CALLBACK
CALLBACK: WHO ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-CALLER ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
10000 constant CALLER-WAIT-MS

: NEST ( n -- ) {: fn:n :}
   INNER 100 ARRAY-FILL
   INNER BYTE-VIEW ARRAY-N CELL fn QSORT
   INNER 100 ARRAY-SORTED? 0= if 1 BAD atomic-add drop then
   1 NESTED atomic-add drop ;

\ Nests through its own slot: the inner sort's comparisons arrive on the slot
\ this call already holds.
: CMP-SELF-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   SELF-DEPTH @ 0= if
      1 SELF-DEPTH !
      CMP-SELF-FN @ NEST
      0 SELF-DEPTH !
   then
   a b CELL-ORDER ;

\ Nests through a second slot bound to the same context.
: CMP-VIA-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   CMP-FN @ NEST
   a b CELL-ORDER ;

: BOOM ( -- )
   1 BOOMS atomic-add drop
   BOOM-ON @ 0 <> if E-BOOM throw then ;

: CMP-BOOM-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   BOOM
   a b CELL-ORDER ;

: CMP-UNBIND-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   [: CMP-UNBIND UNBIND ;] catch UNBIND-CODE !
   a b CELL-ORDER ;

\ Holds a callback body until the owner opens GATE or halts the task it runs
\ as. It pauses before it looks, so a body that parks here once a halt is
\ pending always reaches a TASK:PAUSE inside the callback with the request set.
: PARK ( -- )
   1 INSIDE atomic!
   begin
      TASK:PAUSE
      GATE atomic@ 0<> TASK:HALTED? or
   until ;

\ Bound and never reached: a thread C started is rejected before its dispatch.
: START-IMPL ( n -- n ) ;

\ A comparator that keeps the thread it runs on.
: WHO-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   SELF-THREAD WHO-THREAD !
   a b CELL-ORDER ;


: CALLER-ENTER ( n -- ) {: band:n :}
   CALLER-ENTERED band cells + @ 0<> if exit then
   1 CALLER-ENTERED band cells + !
   1 CALLER-INSIDE atomic-add drop
   0
   begin
      dup CALLER-WAIT-MS <
      CALLER-INSIDE atomic@ CALLER-WANT @ < and
   while
      1 >MS TASK:SLEEP 1 +
   repeat
   drop
   CALLER-INSIDE atomic@ CALLER-WANT @ >= if 1 CALLER-MET atomic-add drop then ;


\ For a slot on TASK:CALLER-CONTEXT: a value's hundreds name the sorter whose
\ array it is, and the call must run on that sorter's region.
: CMP-CALLER-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   a CELL-VIEW @ 100 / {: band:n :}
   CALLER-REGIONS band cells + @ TASK:SELF-CONTEXT <> if
      1 CALLER-MISSES atomic-add drop
   then
   band CALLER-ENTER
   CALLER-UNBIND-ON @ 0<> if
      0 CALLER-UNBIND-ON !
      [: CMP-CALLER UNBIND ;] catch CALLER-UNBIND-CODE !
   then
   a b CELL-ORDER ;

' CELL-ORDER CMP-BODY !
' CMP-SELF-IMPL CMP-SELF-BODY !
' CMP-VIA-IMPL CMP-VIA-BODY !
' CMP-BOOM-IMPL CMP-BOOM-BODY !
' CMP-UNBIND-IMPL CMP-UNBIND-BODY !
' START-IMPL START-BODY !
' WHO-IMPL WHO-BODY !
' CMP-CALLER-IMPL CMP-CALLER-BODY !
\ UNSET-BODY and UNSET-ONE-BODY are left unset: each dispatch has to reject, not
\ execute the zero.

\ ---- bindings -----------------------------------------------------------------
\ The five comparators on the calling task's own context: the main region on
\ the main task, a worker's region on a worker.
: BIND-SELF ( -- )
   CMP TASK:SELF-CONTEXT ENTRY CMP-FN !
   CMP-SELF TASK:SELF-CONTEXT ENTRY CMP-SELF-FN !
   CMP-VIA TASK:SELF-CONTEXT ENTRY CMP-VIA-FN !
   CMP-BOOM TASK:SELF-CONTEXT ENTRY CMP-BOOM-FN !
   CMP-UNBIND TASK:SELF-CONTEXT ENTRY CMP-UNBIND-FN ! ;

: UNBIND-SELF ( -- )
   CMP UNBIND
   CMP-SELF UNBIND
   CMP-VIA UNBIND
   CMP-BOOM UNBIND
   CMP-UNBIND UNBIND ;

\ ---- the sorts a bound task runs ----------------------------------------------
\ Three sorts under one local, one loop index and one stack cell, each live
\ across the foreign call.
: SORT-PLAIN ( -- bool )
   SENTINEL-A {: keep:n :}
   true
   3 0 ?do
      OUTER i ARRAY-FILL
      SENTINEL-B
      OUTER BYTE-VIEW ARRAY-N CELL CMP-FN @ QSORT
      SENTINEL-B = and
      OUTER i ARRAY-SORTED? and
   loop
   keep SENTINEL-A = and ;

: SORT-NESTED ( n -- bool ) {: fn:n :}
   0 NESTED !  0 BAD !  0 SELF-DEPTH !
   OUTER 20 ARRAY-FILL
   OUTER BYTE-VIEW ARRAY-N CELL fn QSORT
   OUTER 20 ARRAY-SORTED?
   NESTED @ 0 > and
   BAD @ 0= and ;

\ Every comparison throws: C is answered the fallback, the code is kept, and
\ the stack under the call is where it was.
: SORT-BOOM ( -- bool )
   0 BOOMS !  1 BOOM-ON !
   CMP-BOOM CLEAR
   OUTER 10 ARRAY-FILL
   depth {: before:n :}
   OUTER BYTE-VIEW ARRAY-N CELL CMP-BOOM-FN @ QSORT
   depth before =
   0 BOOM-ON !
   CMP-BOOM FAULT@ E-BOOM = and
   BOOMS @ 0 > and
   OUTER ARRAY-SUM 116 = and
   CMP-BOOM CLEAR
   CMP-BOOM FAULT@ 0= and ;

\ The comparator tries to unbind the slot it arrived through.
: SORT-UNBIND ( -- bool )
   0 UNBIND-CODE !
   OUTER 30 ARRAY-FILL
   OUTER BYTE-VIEW ARRAY-N CELL CMP-UNBIND-FN @ QSORT
   OUTER 30 ARRAY-SORTED?
   UNBIND-CODE @ E-TASK-STATE = and ;

: MASK-BIT ( bool n -- n ) {: ok:bool b:n :}
   ok if b else 0 then ;

\ One bit per case, so a worker hands all five back through TASK:RETURN.
: SORTS ( -- n )
   SORT-PLAIN 1 MASK-BIT
   CMP-SELF-FN @ SORT-NESTED 2 MASK-BIT or
   CMP-VIA-FN @ SORT-NESTED 4 MASK-BIT or
   SORT-BOOM 8 MASK-BIT or
   SORT-UNBIND $10 MASK-BIT or ;

\ ---- a thread C starts --------------------------------------------------------
\ pthread_create's own answer: 0, or its errno; on Windows 0, or the Win32
\ error CreateThread left.
HB-TARGET-WINDOWS? [if]
: THREAD-START ( n n -- n ) {: fn:n arg:n :}
   0 0 fn arg 0 THREAD BYTE-VIEW THREAD-CREATE 0<> if 0 exit then
   FFI:ERRNO ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: THREAD-START ( n n -- n ) {: fn:n arg:n :}
   THREAD BYTE-VIEW 0 fn arg THREAD-CREATE ;
[then]

: WAIT-INSIDE ( -- )
   begin INSIDE atomic@ 0= while TASK:PAUSE repeat ;

\ ---- worker bodies -------------------------------------------------------------
: JOINED ( result<n,n> -- n )
   MATCH result
      ok OF ENDOF
      err OF drop -1 ENDOF
   ;MATCH ;

: WORK-UNBINDS ( -- )
   BIND-SELF SORTS UNBIND-SELF TASK:RETURN ;

\ Ends with its five slots bound: the task's end drops them.
: WORK-ENDS ( -- )
   BIND-SELF SORTS TASK:RETURN ;

: CALLER-SORT ( ^n n -- bool ) {: arr:^ band:n :}
   TASK:SELF-CONTEXT CALLER-REGIONS band cells + !
   arr band 100 * ARRAY-FILL
   arr BYTE-VIEW ARRAY-N CELL CMP-CALLER-FN @ QSORT
   arr band 100 * ARRAY-SORTED? ;

: WORK-CALLER-A ( -- ) ARRAY-A 1 CALLER-SORT 1 MASK-BIT TASK:RETURN ;
: WORK-CALLER-B ( -- ) ARRAY-B 2 CALLER-SORT 1 MASK-BIT TASK:RETURN ;

CODEGEN:BUFFER PAD-TEXT
variable PADS

: PAD ( -- )
   PAD-TEXT CODEGEN:RESET
   s" CALLBACK: CBT-PAD-" PAD-TEXT CODEGEN:APPEND-STRING
   PADS @ PAD-TEXT CODEGEN:APPEND-DECIMAL
   s"  ( -- ) ;CALLBACK" PAD-TEXT CODEGEN:APPEND-STRING
   PAD-TEXT CODEGEN:CONTENTS evaluate-closed
   1 PADS +! ;

\ A count that is a power of two fills both tables: the next declaration grows
\ them.
: POW2? ( n -- bool ) dup 1 - and 0= ;
: PAD-TO-EDGE ( -- ) begin DECLARED POW2? 0= while PAD repeat ;

;using
;package
