\ protection-span-body.f - rejected definitions whose body text runs from below
\ the body-text block's first capacity (src/habu/layout.f BODY-TEXT:FIRST-CAP,
\ 8192 bytes) to past it, a byte longer each, so one fills the block exactly
\ and the next grows it. Each is rejected at the `+` of its first steps, which
\ its diagnostic places in the text evaluated by the runs the block holds: a
\ run a full block lost is placed in the body text's copy, `<input>`. The sweep
\ runs to its end; a definition that was not rejected throws 1. Run in a fresh
\ hb, whose first capture maps the block at that capacity: the small
\ definitions here stay below it.
require src/lib/string.f

variable PSB-U
create PSB-SRC 8448 allot

: PSB+ ( str -- ) {: s:str :}
   s STR:DATA PSB-SRC PSB-U @ + s STR:LEN BYTE-COPY
   PSB-U @ s STR:LEN + PSB-U ! ;

\ The literal of w digits, 1 to 4.
: PSB-LIT ( n -- str ) {: w:n :}
   w 1 = if s" 1" exit then
   w 2 = if s" 11" exit then
   w 3 = if s" 111" exit then
   s" 1111" ;

\ `: PSB-FILL ( -- n ) s" x" 1 +`, m steps of ` 1 +`, a literal of w digits
\ and ` drop ;`: the str under the first `+` rejects it.
: PSB-TEXT ( n n -- str ) {: m:n w:n :}
   0 PSB-U !
   S\" : PSB-FILL ( -- n ) s\" x\" 1 +" PSB+
   m 0 ?do s"  1 +" PSB+ loop
   s"  " PSB+  w PSB-LIT PSB+  s"  drop ;" PSB+
   PSB-SRC PSB-U @ >str ;

: PSB-TRY ( n n -- )
   PSB-TEXT [: evaluate-closed ;] catch 0= if 1 throw then ;

: PSB-SWEEP ( -- ) 2050 2030 do 5 1 do j i PSB-TRY loop loop ;
PSB-SWEEP
