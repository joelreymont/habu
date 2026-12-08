\ numeric.f - runs the numeric golden rows of test/wasm/numeric-rows.f natively.
\ Each row runs in a process of its own (SUBJECT:RUN): each row will be its own
\ module on Wasm, so no row may affect another's dictionary, stack or base. The
\ process evaluates the row's SOURCE and then NAME, as the Wasm driver builds
\ the module and calls its entry.

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package WASM-NUMERIC-TEST
private

: ROW$ ( str str -- str ) {: name:str src:str :}
   SB-RESET  src SB-APPEND  s\" \n" SB-APPEND  name SB-APPEND  SB$ ;

public

: ROW ( str str str -- )
   {: name:str src:str want:str :}
   name src ROW$ TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   name T-LABEL  src out err oc 0 T-ENDING-EXITED=
   name T-LABEL  out want T$=
   name T-LABEL  err STR:LEN 0 T= ;

;package

T-RESET
using WASM-NUMERIC-TEST
include test/wasm/numeric-rows.f
;using
T-REPORT
