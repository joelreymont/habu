\ A sequence of at most four bytes, fed in arbitrary parts. The decoder
\ consumes a prefix and answers its byte count; at most three bytes carry
\ to the next call. Caller-owned state, ready again on EOF or a throw.
require src/lib/span.f
require src/lib/error.f
require src/lib/string.f
require src/lib/utf16.f

package ENCODING
private
3 constant HELD-MOST
6 constant JOINED-BYTES

public
STRUCTURE carry OPAQUE DERIVE addr
   FIELD held n
   BUFFER joined JOINED-BYTES
;STRUCTURE

private
: AFTER ( str n -- str )
   {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

package PART
private
: HOLD ( str ^carry -- )
   {: s:str c:^ :}
   s STR:LEN HELD-MOST > if E-STR-BOUNDS throw then
   s c CARRY-JOINED SPAN:COPY
   s STR:LEN c CARRY-HELD ! ;

public
: JOIN ( str ^carry -- str )
   {: s:str c:^ :}
   c CARRY-HELD @ s STR:LEN HELD-MOST min {: held:n more:n :}
   s STR:DATA more >str c CARRY-JOINED held SPAN:SKIP SPAN:COPY
   c CARRY-JOINED held more + SPAN:TAKE SPAN:$ ;

: CONSUME ( str bool ^carry [ str bool -- n ] -- n )
   {: s:str last:bool c:^ step :}
   0 c CARRY-HELD !
   s last step execute {: at:n :}
   at 0< at s STR:LEN > or if E-STR-BOUNDS throw then
   last at s STR:LEN <> and if E-STR-BOUNDS throw then
   last 0= if s at AFTER c HOLD then
   at ;

;package

public
: UTF16-UNCUT ( str [ ^u8 -- n ] -- n )
   {: s:str read :}
   s STR:LEN dup 2 mod - {: len:n :}
   len 0= if 0 exit then
   len s STR:DATA len 2 - + read execute UTF16:HIGH? if 2 - then ;

: FEED ( ^carry str bool [ str bool -- n ] -- )
   {: c:^ s:str last:bool step :}
   s STR:LEN 0= last 0= and if exit then
   c CARRY-HELD @ {: held:n :}
   held 0= if s last c step PART:CONSUME drop exit then
   s c PART:JOIN {: joined:str :}
   joined STR:LEN held - s STR:LEN = if
      joined last c step PART:CONSUME drop exit then
   joined false c step PART:CONSUME held - {: at:n :}
   at 0< if E-STR-BOUNDS throw then
   s at AFTER last c step PART:CONSUME drop ;
;package
