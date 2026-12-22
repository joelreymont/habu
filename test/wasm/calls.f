\ calls.f - WCALLS: execute, catch and finally through xts, quotations and rows,
\ and quotations that read their word's locals.
\ CHECKS throws the number of the first entry whose code is not the one it throws
\ natively; test/wasm/calls-test.f runs CHECKS natively and as a module's MAIN, and
\ each word that ends its run as a module of its own.

require src/lib/reason.f

package WCALLS
private
CAST: >VOID ( n -- [ -- ] )
CAST: >BITS ( [ -- ] -- n )
: MARK ( -- ) 37 throw ;
variable RUNS
: CLEANUP ( -- ) 1 RUNS +! ;
: FAILING ( -- ) CLEANUP RUNS @ 0<> if 47 throw then ;
variable DEPTH0
: W17 ( n n n n n n n n n n n n n n n n n -- n )
   3 * + 3 * + 3 * + 3 * + 3 * + 3 * + 3 * + 3 * +
   3 * + 3 * + 3 * + 3 * + 3 * + 3 * + 3 * + 3 * + ;
: DIRECT ( -- ) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 W17 throw ;
: VIA-EXECUTE ( -- ) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 ['] W17 execute throw ;
: VIA-LANES ( -- ) 5 [: 1 + ;] execute [: 1 2 ;] execute + + throw ;
: CAUGHT ( -- ) 7 [: $8000000000000001 throw ;] catch + throw ;
: RETURNED ( -- ) [: 9 throw ;] catch [: ;] catch + throw ;
: DEPTHS ( -- ) depth DEPTH0 !  1 2 3 depth DEPTH0 @ - throw ;
: FINALLY-KEPT ( -- ) 0 RUNS ! 5 [: 2 * 3 ;] [: CLEANUP ;] finally + RUNS @ 100 * + throw ;
: FINALLY-PASSED ( -- )
   0 RUNS !
   [: [: $8000000000000010 throw ;] [: CLEANUP ;] finally ;] catch RUNS @ + throw ;
: FINALLY-BODY-FIRST ( -- )
   0 RUNS !
   [: [: 41 throw ;] [: FAILING ;] finally ;] catch RUNS @ 100 * + throw ;
: FINALLY-RESTORED ( -- )
   0 RUNS !
   [: [: 41 throw ;] [: [: 9 throw ;] catch RUNS +! ;] finally ;] catch RUNS @ 100 * + throw ;
: FINALLY-THROWN ( -- )
   0 RUNS !
   [: 5 [: 1 + ;] [: FAILING ;] finally drop ;] catch RUNS @ 100 * + throw ;
: FINALLY-DEPTH ( -- )
   0 RUNS !  depth DEPTH0 !
   [: 1 2 3 [: RUNS @ 0= if 4 5 41 throw then ;] [: depth DEPTH0 @ - RUNS ! ;] finally drop drop drop ;] catch RUNS @ 100 * + throw ;
variable RES
: ROWS ( R n [ R n -- S ] -- S ) execute ;
: R2-S1 ( -- ) 1 2 3 [: + + ;] ROWS throw ;
: R0-S1 ( -- ) 3 [: 4 + ;] ROWS throw ;
: AFTER ( R n [ R n -- S ] -- S ) execute [: ;] execute ;
: AFTER-GROW ( -- )
   depth DEPTH0 !
   5 [: dup 3 + ;] AFTER swap 10 * +  depth DEPTH0 @ - 100 * + throw ;
: AFTER-VIA-EXECUTE ( -- )
   depth DEPTH0 !
   5 [: dup 3 + ;] ['] AFTER execute swap 10 * +  depth DEPTH0 @ - 100 * + throw ;
: FIN-BODY ( R n [ R n -- S ] -- S ) execute ;
: FIN-ROWS ( R n [ R n -- S ] -- S )
   {: body :}
   body [: FIN-BODY ;] [: CLEANUP ;] finally ;
: FIN-SHRINK ( -- )
   0 RUNS !  depth DEPTH0 !
   1 2 3 [: + + RES ! ;] FIN-ROWS
   RES @  RUNS @ 1000 * +  depth DEPTH0 @ - 100 * + throw ;
: FIN-GROW ( -- )
   0 RUNS !  depth DEPTH0 !
   5 [: dup 3 + ;] FIN-ROWS swap 10 * +
   RUNS @ 1000 * +  depth DEPTH0 @ - 100 * + throw ;
: ROWS-N ( R n [ R n -- S n ] -- S n ) execute ;
: ROWS-N-SHRINK ( -- )
   depth DEPTH0 !
   1 2 3 [: + + ;] ROWS-N  depth DEPTH0 @ - 100 * + throw ;
: ROWS-N-GROW ( -- )
   depth DEPTH0 !
   5 [: dup 3 + ;] ROWS-N swap 10 * +  depth DEPTH0 @ - 100 * + throw ;
: FIN-N-BODY ( R n [ R n -- S n ] -- S n ) execute ;
: FIN-N ( R n [ R n -- S n ] -- S n ) [: FIN-N-BODY ;] [: ;] finally ;
: FIN-N-SHRINK ( -- )
   depth DEPTH0 !
   1 2 3 [: + + ;] FIN-N  depth DEPTH0 @ - 100 * + throw ;
PERSISTED-PTR-VARIABLE DATA-CELL
s" data cell text" STR:DATA DATA-CELL !
: TEXT ( -- ) DATA-CELL @ c@ 100 *  DATA-CELL @ 13 + c@ + throw ;
: READ-EXECUTE ( -- ) 40 {: a:n :} 2 [: a + ;] execute throw ;
: READ-CATCH ( -- ) 50 {: a:n :} [: a 1 + throw ;] catch throw ;
: READ-NESTED ( -- ) 3 4 {: a:n b:n :} [: [: a 10 * b + ;] execute ;] execute throw ;
: READ-FINALLY ( -- )
   0 RUNS !  5 7 {: a:n b:n :}
   [: a 2 * ;] [: b RUNS ! ;] finally RUNS @ 100 * + throw ;
: READ-FINALLY-THROWN ( -- )
   0 RUNS !  41 3 {: a:n b:n :}
   [: [: a throw ;] [: b RUNS ! ;] finally ;] catch RUNS @ 100 * + throw ;
: READ-SCOPE ( -- )
   0 RUNS !  6 {: a:n :}  a 1 + {: b:n :}
   [: a b * ;] [: a b + RUNS ! ;] finally RUNS @ 100 * + throw ;
: DESCEND ( n -- n )
   {: k:n :}
   k 0= if 0 exit then
   k 1 - RECURSE [: k + ;] execute ;
: READ-DESCEND ( -- ) 10 DESCEND throw ;
: READ-RSTACK ( -- ) 30 {: a:n :} 5 >r [: 7 >r a r> + ;] execute r> + throw ;
: READ-LOOP ( -- )
   0 RUNS !
   4 0 ?do i 1 + {: k:n :} [: k RUNS +! ;] execute loop RUNS @ throw ;
\ The quotation's call-free loop loads the captured float local into a float
\ vreg once, at its entry.
: SUM-CAPTURED ( r n -- r ) {: b:r n:n :}
   [: 0.0 n 0 ?do b f+ loop ;] execute ;
: READ-FLOAT-LOOP ( -- ) 1.5 4 SUM-CAPTURED 6.0 f= if 61 throw then 60 throw ;
: READ-BESIDE ( -- )
   8 {: a:n :}
   [: ;] >BITS 0< if 99 throw then
   a [: a + ;] execute [: 2 * ;] execute throw ;
: LEAVES ( n -- n )
   {: k:n :}
   k 1 and 0<> if [: k ;] execute exit then
   [: k 1 + ;] execute ;
: THROWS ( n -- )
   {: k:n :}
   [: k 1 + throw ;] execute ;
: READ-RELEASE ( -- )
   10000 0 ?do
      i LEAVES drop
      i {: k:n :} [: k THROWS ;] catch k 1 + <> if 98 throw then
   loop 77 throw ;
: THROWN-ZERO ( -- ) [: 1 1 - throw ;] catch throw ;
\ A changing catch's number: its code, the sentinel's match times 100 and
\ its depth change times 10000; the cells its body leaves are stale.
: GROW-KEPT ( -- )
   depth DEPTH0 !
   77 [: 1 2 ;] catch  depth DEPTH0 @ - {: c:n d:n :}
   2drop 77 = bool>n negate 100 * c +  d 10000 * + throw ;
: GROW-THROWN ( -- )
   0 RUNS !  depth DEPTH0 !
   77 [: RUNS @ 0= if 5 throw then 1 2 ;] catch
   depth DEPTH0 @ - {: c:n d:n :}
   2drop 77 = bool>n negate 100 * c +  d 10000 * + throw ;
: SHRINK-KEPT ( -- )
   depth DEPTH0 !
   77 1 2 [: 2drop ;] catch  depth DEPTH0 @ - {: c:n d:n :}
   77 = bool>n negate 100 * c +  d 10000 * + throw ;
: SHRINK-THROWN ( -- )
   0 RUNS !  depth DEPTH0 !
   77 1 2 [: RUNS @ 0= if 6 throw then 2drop ;] catch
   depth DEPTH0 @ - {: c:n d:n :}
   77 = bool>n negate 100 * c +  d 10000 * + throw ;
package OWN
: execute ( n -- n ) 1 + ;
: catch ( n -- n ) 1 + ;
public
: EXECUTED ( -- ) 4 execute throw ;
: CAUGHT ( -- ) 4 catch throw ;
;package
\ The text a finally's body states, past each cleanup src/lib/reason-test.f
\ tries that needs no task. TEXT-LEFT throws the code that left the word, or 1
\ when it left without the text or without the stamp NOTED holds. A cleanup
\ whose own caught text does not answer sets RUNS.
variable NOTED
: STATES ( -- )  s" body" 41 [: NOTED ! ;] REASON:THROW-STAMPED ;
: STATES-43 ( -- )  s" cleanup" 43 REASON:THROW ;
: TEXT-LEFT ( [ -- ] str -- ) {: word text:str :}
   word catch {: c:n :}
   c REASON:TEXT$ text STR:=  c REASON:STAMP NOTED @ =  and if c throw then
   1 throw ;
: BODY-LEFT ( [ -- ] -- ) {: clean :}
   [: [: STATES ;] clean finally ;] s" body" TEXT-LEFT ;
: CATCHES-43 ( -- )
   [: STATES-43 ;] catch REASON:TEXT$ s" cleanup" STR:= 0= if 1 RUNS ! then ;
: DEEPER ( -- )
   [: [: s" deep" 43 REASON:THROW ;] [: s" deepest" 41 REASON:THROW ;] finally ;]
   catch REASON:TEXT$ s" deep" STR:= 0= if 1 RUNS ! then ;
: TEXT-STATED ( -- )  [: STATES-43 ;] BODY-LEFT ;
: TEXT-PLAIN ( -- )  [: MARK ;] BODY-LEFT ;
: TEXT-CAUGHT ( -- )  0 RUNS !  [: CATCHES-43 ;] BODY-LEFT ;
: TEXT-RELEASED ( -- )  [: CATCHES-43 REASON:RELEASE ;] BODY-LEFT ;
: NESTED-BODY ( -- )  [: STATES ;] [: STATES-43 ;] finally ;
: TEXT-NESTED ( -- )
   [: [: NESTED-BODY ;] [: STATES-43 ;] finally ;] s" body" TEXT-LEFT ;
: TEXT-DEEPER ( -- )
   0 RUNS !  [: DEEPER ;] BODY-LEFT ;
: TEXT-NONE ( -- )
   0 NOTED !  [: [: MARK ;] [: s" cleanup" 37 REASON:THROW ;] finally ;]
   s" " TEXT-LEFT ;
: TEXT-CLEANUPS ( -- )  [: [: ;] [: STATES ;] finally ;] s" body" TEXT-LEFT ;
: WANT ( [ -- ] n n -- )
   {: word want:n k:n :}
   word catch want <> if k throw then ;

public

: CHECKS ( -- )
   [: DIRECT ;] 1065406345 1 WANT  [: VIA-EXECUTE ;] 1065406345 2 WANT
   [: VIA-LANES ;] 9 3 WANT  [: CAUGHT ;] -9223372036854775800 4 WANT
   [: RETURNED ;] 9 5 WANT  [: DEPTHS ;] 3 6 WANT
   [: FINALLY-KEPT ;] 113 7 WANT  [: FINALLY-PASSED ;] -9223372036854775791 8 WANT
   [: FINALLY-BODY-FIRST ;] 141 9 WANT  [: FINALLY-RESTORED ;] 941 10 WANT
   [: FINALLY-THROWN ;] 147 11 WANT  [: FINALLY-DEPTH ;] 341 12 WANT
   [: R2-S1 ;] 6 13 WANT  [: R0-S1 ;] 7 14 WANT
   [: AFTER-GROW ;] 158 15 WANT  [: AFTER-VIA-EXECUTE ;] 158 16 WANT
   [: FIN-SHRINK ;] 1106 17 WANT  [: FIN-GROW ;] 1158 18 WANT
   [: ROWS-N-SHRINK ;] 106 19 WANT  [: ROWS-N-GROW ;] 158 20 WANT
   [: FIN-N-SHRINK ;] 106 21 WANT
   [: OWN:EXECUTED ;] 5 22 WANT  [: OWN:CAUGHT ;] 5 23 WANT
   [: TEXT ;] 10116 24 WANT  [: READ-EXECUTE ;] 42 25 WANT
   [: READ-CATCH ;] 51 26 WANT  [: READ-NESTED ;] 34 27 WANT
   [: READ-FINALLY ;] 710 28 WANT  [: READ-FINALLY-THROWN ;] 341 29 WANT
   [: READ-SCOPE ;] 1342 30 WANT  [: READ-DESCEND ;] 55 31 WANT
   [: READ-RSTACK ;] 42 32 WANT  [: READ-LOOP ;] 10 33 WANT
   [: READ-BESIDE ;] 32 34 WANT  [: READ-RELEASE ;] 77 35 WANT
   [: THROWN-ZERO ;] -9854 36 WANT
   [: GROW-KEPT ;] 40100 37 WANT  [: GROW-THROWN ;] 40105 38 WANT
   [: SHRINK-KEPT ;] 20100 39 WANT  [: SHRINK-THROWN ;] 20106 40 WANT
   [: READ-FLOAT-LOOP ;] 61 41 WANT
   [: TEXT-STATED ;] 41 42 WANT  [: TEXT-PLAIN ;] 41 43 WANT
   [: TEXT-CAUGHT ;] 41 44 WANT  RUNS @ 0<> if 45 throw then
   [: TEXT-RELEASED ;] 41 46 WANT  [: TEXT-NESTED ;] 41 47 WANT
   [: TEXT-DEEPER ;] 41 48 WANT  RUNS @ 0<> if 49 throw then
   [: TEXT-NONE ;] 37 50 WANT  [: TEXT-CLEANUPS ;] 41 51 WANT ;

: ZERO ( -- ) 0 >VOID execute ;
: ZERO-CAUGHT ( -- ) 0 >VOID catch throw ;
: ZERO-CLEANUP ( -- ) [: 1 . ;] 0 >VOID finally ;
: HIGH ( -- ) ['] MARK >BITS $100000000 or >VOID execute ;
: HIGH-TAGGED ( -- ) ['] MARK >BITS $8000000100000000 or >VOID execute ;

\ FINALLY-CARRIED's and RETHROW-CARRIED's body keeps a record and passes it;
\ their cleanup throws and catches.
: PROBE-BODY ( -- )
   s" E-PROBE" REJECTION:OPEN  s" probe text" REJECTION:EMIT-STR
   REJECTION:SAVE  9999 REJECTION:PASS ;
: INNER ( -- ) 5000 throw ;
: PROBE-CLEAN ( -- ) ['] INNER catch drop ;
: FINALLY-CARRIED ( -- ) ['] PROBE-BODY ['] PROBE-CLEAN finally ;
: RETHROW-CARRIED ( -- ) ['] PROBE-BODY catch dup 0<> if PROBE-CLEAN throw then drop ;

;package
