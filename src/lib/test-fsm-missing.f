\ test-fsm-missing.f - TEST-FSM:TABLE-MODULE on a file without the named table:
\ one failed test and an empty text.

require src/lib/arena.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test-fsm.f

package TEST-FSM-MISSING
private

: ABSENT ( str ^ARENA:arena -- )
   {: file:str ar :}
   file s" WINDOW" s" Window" ar TEST-FSM:TABLE-MODULE
   STR:LEN 0 T= ;

public

: RUN ( str -- )
   T-RESET  [: ABSENT ;] ARENA:WITH  T-REPORT ;

;package
