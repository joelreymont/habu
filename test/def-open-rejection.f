\ def-open-rejection.f - a definition the public INTERPRETER:DEF-RECORD opens
\ while another is pending stops in the kernel's def-open: exit 83 and one line,
\ the same on both machines but for the return address that ends it.

require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/string.f
require src/lib/time.f

package DEF-OPEN-REJECTION-TEST

: SRC$ ( -- str )
   S\" : DOR-OPEN ( str -- ) {: s:str :} s s get-current 0 INTERPRETER:DEF-RECORD ;\n: DOR-GO ( -- ) s\" DOR-A\" DOR-OPEN  s\" DOR-B\" DOR-OPEN ;\nDOR-GO\n" ;

\ The line up to the address's 16 digits and its newline.
: LINE$ ( -- str )
   s" E-SEAL-VIOLATION habu: def-open with a bad kind, a marker wid, a definition pending, CP at the code ceiling, no record room, an empty name or one reaching the code ceiling, or a name taken lr 0x" ;

public

: RUN ( -- )
   T-RESET
   s" def-open with a definition pending says so" T-LABEL
   SRC$ TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   SRC$ out err oc 83 T-ENDING-EXITED=
   err LINE$ STR:STARTS-WITH? TTRUE
   err STR:LEN  LINE$ STR:LEN 17 +  T=
   T-REPORT ;

;package

DEF-OPEN-REJECTION-TEST:RUN
