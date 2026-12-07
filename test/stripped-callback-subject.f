\ A stripped application that hands qsort a callback. A binding is process
\ state, which no image carries, so the entry word binds its two slots, sorts
\ and unbinds. The outer comparator sorts a second array through the inner one,
\ so the image nests a foreign call inside a callback at the tier an
\ application is linked at.
require src/core/exit-status.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f

package STRIPPED-CALLBACK-SUBJECT
private

8 constant ARR-N

HB-TARGET-WINDOWS? [if] LIBRARY ucrtbase.dll [then]
HB-TARGET-WINDOWS? 0= [if] PROCESS-SYMBOLS [then]

FUNCTION: QSORT qsort ( ^u8 n n n -- )
;FUNCTION

create OUTER ARR-N cells allot
create INNER ARR-N cells allot
variable INNER-FN
variable NESTED

CALLBACK: CMP ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK
CALLBACK: CMP-NEST ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK

: ARR-FILL ( ^n n -- ) {: arr:^ base:n :}
   ARR-N 0 ?do base ARR-N + i - arr i cells + ! loop ;

: ARR-SORTED? ( ^n n -- bool ) {: arr:^ base:n :}
   true ARR-N 0 ?do arr i cells + @ base 1 + i + = and loop ;

: SIGN-OF ( n n -- n ) {: a:n b:n :}
   a b < if -1 exit then
   a b > if 1 exit then
   0 ;

: CMP-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   a CELL-VIEW @ b CELL-VIEW @ SIGN-OF ;

: CMP-NEST-IMPL ( ^u8 ^u8 -- n ) {: a b :}
   INNER 100 ARR-FILL
   INNER BYTE-VIEW ARR-N CELL INNER-FN @ QSORT
   INNER 100 ARR-SORTED? if 1 NESTED +! then
   a b CMP-IMPL ;

' CMP-IMPL CMP-BODY !
' CMP-NEST-IMPL CMP-NEST-BODY !

public

: RUN ( -- )
   0 NESTED !
   CMP TASK:SELF-CONTEXT FFI-CB:ENTRY INNER-FN !
   CMP-NEST TASK:SELF-CONTEXT FFI-CB:ENTRY {: outer:n :}
   OUTER 10 ARR-FILL
   OUTER BYTE-VIEW ARR-N CELL outer QSORT
   CMP-NEST FFI-CB:UNBIND
   CMP FFI-CB:UNBIND
   OUTER 10 ARR-SORTED? 0= if
      s" stripped-callback: the array is not sorted" EXIT-STATUS:FAILURE die
   then
   NESTED @ 0= if
      s" stripped-callback: no nested sort came back sorted" EXIT-STATUS:FAILURE die
   then
   s" stripped-callback: ok" type cr ;

;package
