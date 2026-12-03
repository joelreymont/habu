\ record.f - machine-readable test failure records.
\ One TSV line per failing case: TFAIL <layer> <case-id> <label>.
\ Shared so gate logs and repair loops parse one record shape
\ across all test layers.
\
\ STORAGE CLASS. None: the record is written straight to the output.

require src/lib/string.f
require src/lib/fmt.f

\ Tab/CR/LF in a payload would break the one-line TSV record contract, so they
\ are written as spaces.
: TREC-BREAK? ( n -- bool )
   dup STR:TAB = over STR:LF = or swap STR:CR = or ;

\ Where the run of s from i ends: its next tab, CR or LF, or its end.
: TREC-RUN-END ( str n -- n ) {: s:str i:n :}
   i begin
      dup s STR:LEN < if dup s STR:DATA + c@ TREC-BREAK? 0= else false then
   while 1+ repeat ;

: TREC-RUN ( str n -- n ) {: s:str i:n :}
   s i TREC-RUN-END {: j:n :}
   s i j i - STR:SLICE type
   j ;

: TREC-PAYLOAD ( str -- ) {: s:str :}
   0 begin dup s STR:LEN < while
      s swap TREC-RUN
      dup s STR:LEN < if STR:SPACE emit 1+ then
   repeat drop ;

: TREC-TAG$ ( -- str )
   s" TFAIL" ;

: TREC-FAIL ( str n str -- )
   {: ls:str id:n bs:str :}
   TREC-TAG$ type STR:TAB emit
   ls TREC-PAYLOAD STR:TAB emit
   id FMT:.INT STR:TAB emit
   bs TREC-PAYLOAD cr ;
