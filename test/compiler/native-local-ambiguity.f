\ A local binding must win over equally named public words imported from two
\ packages.
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package NATIVE-LOCAL-AMBIGUITY

variable RC
variable EXITED

: STORE ( str str PROCESS:ending str -- ) {: out:str err:str oc src:str :}
   oc MATCH PROCESS:ending
      exited OF RC ! true EXITED ! ENDOF
      signaled OF RC ! false EXITED ! ENDOF
      timeout OF src out err T-TIMED-OUT ENDOF
   ;MATCH ;

: RUN-SOURCE ( str -- ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN src STORE ;

: EXPECT-RC ( n -- ) {: want:n :}
   EXITED @ 0= RC @ want <> or if SUBJECT:ERR$ type SUBJECT:OUT$ type then
   EXITED @ TTRUE
   RC @ want T= ;

: EXPECT-OUT ( str -- ) {: exp:str :}
   0 EXPECT-RC
   SUBJECT:ERR$ STR:LEN 0 T=
   SUBJECT:OUT$ exp STR:= TTRUE ;

: SOURCE$ ( -- str )
   S\" package PRE\npublic\n: TARGET ( n -- n ) 9 + ;\n;package\npackage ONE\npublic\n: LAYERS ( n -- n ) 1 + ;\n;package\npackage TWO\npublic\n: LAYERS ( n -- n ) 2 + ;\n;package\npackage SUBJECT\nusing PRE\nusing ONE\nusing TWO\nprivate\n: TARGET ( n n -- n ) {: layers:n :} layers + ;\npublic\n: NLA-RUN ( -- n ) 3 4 TARGET ;\n;package\nSUBJECT:NLA-RUN .\n" ;

public

: RUN ( -- )
   T-RESET
   s" native locals resolve before ambiguous used publics" T-LABEL
   SOURCE$ RUN-SOURCE
   S\" 7\n" EXPECT-OUT
   T-REPORT ;

;package

NATIVE-LOCAL-AMBIGUITY:RUN
