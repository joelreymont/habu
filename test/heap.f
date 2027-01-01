\ HEAP records come from the real definer and runtime: each is zero-filled,
\ typed through its STRUCTURE's accessors, distinct from the next, and keeps
\ its contents across another record's NEW and RELEASE; a record holding a
\ JSON:cursor runs a reader with no cast; a record holds an arena by pointer;
\ a rejected declaration (an element no storage holds, an unknown type) defines
\ nothing; checked code can neither call nor tick TAKE-RECORD or FREE-RECORD
\ outside DYNAMIC-STORAGE; and a record pointer enters no generic-pointer word
\ that reads a cell.
require src/lib/test/assert.f
require src/lib/json.f
require src/lib/arena.f
require src/lib/string.f
require src/lib/json/read.f

package HEAP-CAPTURE

\ A part spelled as the runtime's package, whose words would answer a null
\ record and skip the unmap.
package DYNAMIC-STORAGE
CAST: N>RECORD ( n -- ^a )
public
variable RELEASED
: TAKE-RECORD ( ^n -- ^a ) drop 0 N>RECORD ;
: FREE-RECORD ( ^a ^n -- ) 2drop 1 RELEASED ! ;
;package

STRUCTURE cap DERIVE addr FIELD id n ;STRUCTURE
HEAP CAPS cap

public

: CAPTURE ( -- )
   s" a part spelled as the runtime's package captures no HEAP word" T-LABEL
   CAPS-NEW {: a:^ :}
   a NULL-PTR = TFALSE
   a CAPS-RELEASE
   DYNAMIC-STORAGE:RELEASED @ 0 T= ;

;package

package HEAP-TEST

STRUCTURE note DERIVE addr FIELD id n FIELD text ^u8 ;STRUCTURE
HEAP NOTES note

STRUCTURE part DERIVE addr FIELD reader JSON:cursor FIELD total n ;STRUCTURE
HEAP PARTS part

STRUCTURE holder DERIVE addr FIELD arena ^ARENA:arena ;STRUCTURE
HEAP HOLDERS holder


\ An ordinary word that reads its generic pointee as a cell.
: TAKE ( ^a n -- ) drop @ drop ;

TYPED-VARIABLE EVAL-A ^u8
variable EVAL-U
: EVAL-RUN ( -- ) EVAL-A @ EVAL-U @ >str evaluate-closed ;
: EVAL ( str -- n ) {: s:str :}
   s STR:LEN EVAL-U ! s STR:DATA EVAL-A ! [: EVAL-RUN ;] catch ;

: UNDEFINED? ( str -- bool ) get-current search-wl 0= ;


: RECORDS ( -- )
   s" a record is zero-filled and typed" T-LABEL
   NOTES-NEW {: a:^ :}
   a NOTE-ID @ 0 T=
   a NOTE-TEXT @ NULL-PTR = TTRUE
   7 a NOTE-ID !  s" hi" STR:DATA a NOTE-TEXT !
   a NOTE-ID @ 7 T=
   s" a second record is distinct" T-LABEL
   NOTES-NEW {: b:^ :}
   b NOTE-ID @ 0 T=
   9 b NOTE-ID !
   a NOTE-ID @ 7 T=
   s" a record keeps its contents across another's NEW and RELEASE" T-LABEL
   NOTES-NEW NOTES-RELEASE
   b NOTES-RELEASE
   a NOTE-ID @ 7 T=
   a NOTE-TEXT @ c@ 104 T=
   a NOTES-RELEASE ;


: READ-PART ( ^part -- )
   {: p:^ :}
   p PART-READER s" [40,2]" JSON:READ-INIT
   JSON:READ-NEXT JSON:T-ARR T=
   JSON:READ-NEXT JSON:T-INT T=  JSON:READ-INT p PART-TOTAL !
   JSON:READ-NEXT JSON:T-INT T=  JSON:READ-INT p PART-TOTAL @ + p PART-TOTAL !
   JSON:READ-NEXT JSON:T-ARR-END T=
   JSON:READ-NEXT JSON:T-END T=
   JSON:READ-CLOSE ;


: READER ( -- )
   s" a record holding a JSON:cursor runs a reader" T-LABEL
   PARTS-NEW {: p:^ :}
   p READ-PART
   p PART-TOTAL @ 42 T=
   p PARTS-RELEASE ;


: HOLDER ( -- )
   s" a record holds an arena by pointer" T-LABEL
   HOLDERS-NEW {: h:^ :}
   h HOLDER-ARENA @ NULL-PTR = TTRUE
   ARENA:NEW {: a:^ :}
   a h HOLDER-ARENA !
   h HOLDER-ARENA @ a = TTRUE
   h HOLDER-ARENA @ ARENA:RELEASE
   h HOLDERS-RELEASE ;


: REJECTIONS ( -- )
   s" a rejected declaration defines nothing" T-LABEL
   s" HEAP BAD xt" EVAL 70 T=
   s" BAD-NEW" UNDEFINED? TTRUE
   s" HEAP WORSE no-such-type" EVAL 70 T=
   s" WORSE-NEW" UNDEFINED? TTRUE ;


\ TAKE-RECORD trusts the width its cell holds, so the record runtime words are
\ DYNAMIC-STORAGE's private words: outside it a tick or a call is undefined.
: CALLS ( -- )
   s" checked code neither calls nor ticks the record runtime words" T-LABEL
   s" ' DYNAMIC-STORAGE:TAKE-RECORD drop" EVAL 70 T=
   s" : Z7 ( -- ) NULL-PTR 16 DYNAMIC-STORAGE:FREE-RECORD ;" EVAL 70 T=
   s" Z7" UNDEFINED? TTRUE
   s" a record pointer enters no generic-pointer word that reads a cell" T-LABEL
   s" : Z4 ( ^note -- ) 16 TAKE ;" EVAL 70 T=
   s" Z4" UNDEFINED? TTRUE ;


: RUN ( -- )
   T-RESET
   RECORDS READER HOLDER REJECTIONS CALLS
   HEAP-CAPTURE:CAPTURE
   T-REPORT ;

RUN
;package
