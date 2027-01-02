\ top-row.f - the typed top level: the checker's row over the interpret stream.
\ The interpreter calls TOP-LEVEL with ( token-a token-u class ) per
\ interpreted token, a word's before the word runs, or TOP-MOVE in its place
\ for a word that moves a whole value; per token because a line may define a
\ word a later token calls.
\ The checker keeps one row per evaluator stack base and evaluate level; a
\ rejected word or tick throws rc 70.

package CHECK
using QUOT
using BASE
using TERM
using REG
using NUMBER
using NAV
using TOKBUF
using REC

: TR-PUSHED ( n -- n ) {: cls:n :}
   cls TOP-EV-WORD = IF 0 EXIT THEN
   cls TOP-EV-STR = IF 2 EXIT THEN
   1 ;

\ `depth` is the anchor: each event fits the row to the live depth less the
\ cells the event pushed, so a step the row cannot model leaves unknown cells,
\ which a typed consumer rejects.
: TOP-LEVEL ( str n -- )
   {: s:str cls:n :}
   data-base STACK-ABI:BASE-CELL + @ CHECKER-TOP-SEGMENT
   depth cls TR-PUSHED - {: live:n :}
   cls TOP-EV-WORD <>  cls TOP-EV-TICK <>  and IF s cls live CHECKER-TOP-PUSH EXIT THEN
   cls TOP-EV-WORD = IF s live CHECKER-TOP-WORD ELSE s live CHECKER-TOP-TICK THEN
   CHECKER-TOP-SAVE ;

\ Before keyword a u takes the top cell for the name w v: an empty stack, a
\ multi-cell value or a cell its row rejects is rejected, rc 70, before it is taken.
: TOP-TAKE ( str str -- )
   {: kw:str name:str :}
   data-base STACK-ABI:BASE-CELL + @ CHECKER-TOP-SEGMENT
   depth {: live:n :}
   kw name live CHECKER-TOP-TAKE ;

\ Once the constant s has taken the cell TOP-TAKE judged, declares it with that
\ cell's type.
: TOP-CONSTANT ( str -- )
   {: s:str :}
   depth 1 + {: live:n :}
   s live CHECKER-CONSTANT
   CREATED-FACTS ;

\ Gives the constant made last CTL-ACTS, so no word that names it runs, and
\ answers its symbol.
: TOP-CONSTANT-ACTS ( -- n )
   LASTC-LINK-SYM {: sym:n :}
   sym  sym CTL-FLAGS-SYM CTL-ACTS or  sym CTL-MASKS-SYM NORET-ADD-SYM
   data-base LASTC-CELL + 0 ptr-field @ NULLABLE:SOME sym RECORD-CONTROL-AT!
   sym ;

\ The symbol of the word s names when it acts, else 0.
: NAME-ACTS ( str -- n )
   CHECKER-FIND-ACTIVE-SYM {: sym:n :}
   sym CTL-FLAGS-SYM CTL-ACTS and 0= IF 0 ELSE sym THEN ;

\ Judges the engine `drop`, `@` or `!` as a body's (a linear item rejected,
\ rc 70) and steps the row.
: TOP-MOVE ( -- n n )
   data-base STACK-ABI:BASE-CELL + @ CHECKER-TOP-SEGMENT
   depth CHECKER-TOP-MOVE ;

;using
;using
;using
;using
;using
;using
;using
;using
;package
