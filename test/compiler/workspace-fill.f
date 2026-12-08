\ workspace-fill.f - fills CWORK's default table past its capacity.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/test/eval.f
require src/compiler/workspace.f

package CWKT
private

\ The text `value CWORK-VARIABLE <name><i> n`.
: CWK-SRC$ ( n str n -- str ) {: value:n ns:str i:n :}
   SB-RESET  value FMT:SB-INT  s"  CWORK-VARIABLE " SB-APPEND
   ns SB-APPEND  i FMT:SB-INT  s"  n" SB-APPEND  SB$ ;

public

\ Declares CWK-Di with a default for more i than the default table holds.
: CWK-FILL ( -- )
   $101 0 ?do 1 s" CWK-D" i CWK-SRC$ TEST-EVAL:RC drop loop ;

;package
