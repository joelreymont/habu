\ Drive the actual interactive compiler from requests, rather than a tty.
require src/habu/interpreter.f
variable NEXT-REQUEST

: APP-READ ( -- str bool )
   NEXT-REQUEST @ 1 NEXT-REQUEST +!
   case
      0 of s" : DEMO ( n -- n )" true endof
      1 of s" dup * ;" true endof
      2 of s" 9 DEMO ." true endof
      3 of s" : DEMO ( n -- n ) drop ;" true endof
      4 of s" 7 DEMO ." true endof
      5 of s" : BROKEN ( n -- n ) drop ;" true endof
      6 of s" undefine DEMO" true endof
      7 of s" : DEMO ( n -- n ) 2 * ;" true endof
      8 of s" 6 DEMO ." true endof
      9 of s" not-known-in-this-session" true endof
     10 of s" 11 DEMO ." true endof
     11 of s" 23" true endof
     12 of s" 1 + ." true endof
     13 of s" 99 95 throw" true endof
     14 of s" depth ." true endof
      drop s" " false exit
   endcase ;

' APP-READ INTERPRETER:REPL-WITH
