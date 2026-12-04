\ buffer-decl.f - declares DYNAMIC-BUFFER ENDS and leaves it empty; buffer-filled.f
\ fills it at top level.

package FILE-OBJECTS-BUFFER-DECL
public
DYNAMIC-BUFFER ENDS n
variable N-KEYS

: ADD+ ( n -- ) {: v:n :}
   N-KEYS @ 1+ ENDS-RESERVE
   v N-KEYS @ ENDS !
   1 N-KEYS +! ;
;package
