\ native-hookless-reject.f - a definition the checker rejects is rejected naming
\ it and the token rejected, and keeps no entry.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package HOOKLESS-REJECT-TEST
private

$4000 constant CAP

variable RC
\ Texts that outrun a source line.
create TEXT CAP allot                  variable TEXT-U

: TEXT$ ( -- str ) TEXT TEXT-U BUF-LEN@ >str ;
: TEXT+ ( str -- ) TEXT CAP TEXT-U BUF-APPEND ;

: SHOW ( bool -- bool )
   dup 0= if SUBJECT:OUT$ type SUBJECT:ERR$ type then ;

: SAYS ( str -- ) {: s:str :}
   SUBJECT:ERR$ s STR:CONTAINS? SHOW TTRUE ;

: PRINTS ( str -- ) {: s:str :}
   SUBJECT:OUT$ s STR:CONTAINS? SHOW TTRUE ;

: SUBJECT-STORE! ( str str PROCESS:ending str -- ) {: out:str err:str oc src:str :}
   oc MATCH PROCESS:ending
      timeout OF src out err T-TIMED-OUT ENDOF
      exited OF RC ! ENDOF
      signaled OF drop -1 RC ! ENDOF
   ;MATCH ;

: SESSION ( str -- ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN
   src SUBJECT-STORE! ;

\ A TRUSTED: definition whose stored signature does not parse is rejected at
\ that token.
\ Its own process: the uncaught throw ends it, and its exit status is tested.
: BAD-SIGNATURE ( -- )
   s" a rejected stored signature is rejected naming its token" T-LABEL
   s" TRUSTED: TB8 ( -- nosuch:fam ) 1 ;" SESSION
   RC @ 70 T=
   s" error[E-BAD-STORED-SIGNATURE]: the signature of `TB8` cannot be recorded" SAYS
   s" = evaluated: TRUSTED: TB8 ( -- nosuch:fam )" SAYS
   s" no type has this name" SAYS ;

\ A TRUSTED: body whose `@` cannot be applied over a two-cell family value
\ loses that value's width, so nothing can place its cells; a checked does>
\ clause that applies `@` to one is rejected for the type first.
\ Its own process: the rejection's status ends it, and is tested.
: INCOMPLETE-SCAN ( -- )
   s" a scan that loses a wide value's width is rejected" T-LABEL
   TEXT-U BUF-RESET
   s" ENUM hr-v VARIANT none ;VARIANT VARIANT some FIELD x n ;VARIANT ;ENUM " TEXT+
   S\" : HR-TRY ( -- n ) [: s\" TRUSTED: HR-DEF ( n -- ) create , does> ( -- n ) @ construct hr-v some @ ;\" evaluate-closed ;] catch ; " TEXT+
   s" HR-TRY . " TEXT+
   s" TRUSTED: HR-LOST ( n -- n ) construct hr-v some @ ;" TEXT+
   TEXT$ SESSION
   RC @ 70 T=
   s" error[E-MISMATCH]: `@` takes ^a; the stack holds hr-v" SAYS
   S\" 70\n" PRINTS
   s" error[E-NELAB-BUNDLE]: the body of `HR-LOST` loses the width of a multi-cell value" SAYS
   s" = family: hr-v" SAYS ;

\ ---- a rejected definition keeps no entry ------------------------------------
: P-W+ ( -- ) s" package P-FORGET public : W-FORGET ( -- n ) 2 ; ;package " TEXT+ ;
: Q-USING-P+ ( -- ) s" package Q-FORGET public using P-FORGET " TEXT+ ;

\ TRY-FORGET prints the rejection's code, 70. An entry kept
\ from the rejected ( -- n n ) would certify a T-FORGET ( -- n n ) over
\ W-FORGET.
: REJECTED+ ( -- )
   S\" : TRY-FORGET ( -- n ) [: s\" : W-FORGET ( -- n n ) 3 ;\" evaluate-closed ;] catch ; " TEXT+
   s" TRY-FORGET . cr " TEXT+ ;

\ The rejected W-FORGET keeps no entry, so T-FORGET binds P-FORGET:W-FORGET.
: REJECTED-CAUGHT ( -- )
   s" a caught rejection leaves a call to the used package's word" T-LABEL
   TEXT-U BUF-RESET P-W+ Q-USING-P+ REJECTED+
   s" : T-FORGET ( -- n n ) W-FORGET ; ;using ;package Q-FORGET:T-FORGET . . cr" TEXT+
   TEXT$ SESSION
   RC @ 70 T=
   S\" 70\n" PRINTS
   s" error[E-MISMATCH]: T-FORGET ends with n on the stack; its signature promises n n" SAYS
   s" = evaluated: ...; TRY-FORGET . cr : T-FORGET ( -- n n ) W-FORGET ;" SAYS ;

public
: RUN ( -- )
   T-RESET
   BAD-SIGNATURE
   INCOMPLETE-SCAN
   REJECTED-CAUGHT
   T-REPORT ;

;package
HOOKLESS-REJECT-TEST:RUN
