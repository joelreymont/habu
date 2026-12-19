\ uuid.f - UUID, the text form of a UUID (RFC 9562 section 4): 32 hex digits
\ of either case in groups of 8-4-4-4-12, joined by hyphens. LOWER? takes the
\ form that section writes, its digits lower case; >BYTES gives the 16 bytes
\ of its binary form, in the text's order, and >TEXT writes them back in the
\ form LOWER? takes.

require src/lib/error.f
require src/lib/string.f

package UUID
private

\ Codes -10150..-10159, the block after COM's.
-10150 constant E-FIRST
-10159 constant E-LAST

public

\ The length of the text form, in bytes.
36 constant TEXT-BYTES

-10150 s" text that is not a UUID; give 32 hex digits in groups of 8-4-4-4-12 joined by hyphens"
   ERROR:CODE E-TEXT
-10151 s" a span that is not 16 bytes for a UUID's binary form; give one of 16 bytes"
   ERROR:CODE E-BINARY-SIZE

private

16 constant BINARY-BYTES

: HYPHEN-AT? ( n -- bool )
   {: at:n :}
   at 8 = at 13 = or at 18 = or at 23 = or ;

: BYTE-FITS? ( u8 n -- bool )
   {: c:u8 at:n :}
   at HYPHEN-AT? if c [char] - = else c STR:HEX-DIGIT? then ;

: LOWER-FITS? ( u8 n -- bool )
   {: c:u8 at:n :}
   c [char] A >= c [char] F <= and if false exit then
   c at BYTE-FITS? ;

\ Whether S is TEXT-BYTES long and Q passes each byte at its place.
: FORM? ( str [ u8 n -- bool ] -- bool )
   {: s:str q :}
   s STR:LEN TEXT-BYTES <> if false exit then
   TEXT-BYTES 0 ?do
      s STR:DATA i + c@ i q execute 0= if false unloop exit then
   loop true ;

\ The text's place of binary byte K's first digit: each hyphen before it
\ moves it one place.
: PAIR-AT ( n -- n )
   {: k:n :}
   k 2 *
   k 4 >= if 1+ then k 6 >= if 1+ then
   k 8 >= if 1+ then k 10 >= if 1+ then ;

: DIGIT@ ( str n -- n )
   {: s:str at:n :}
   s STR:DATA at + c@ STR:HEX-DIGIT-VALUE ;

\ Writes nibble v as a lower-case hex digit at place at of d.
: DIGIT! ( n str n -- )
   {: v:n d:str at:n :}
   s" 0123456789abcdef" STR:DATA v + c@ d STR:DATA at + c! ;

public

: TEXT? ( str -- bool ) [: BYTE-FITS? ;] FORM? ;

: LOWER? ( str -- bool ) [: LOWER-FITS? ;] FORM? ;

\ Checks both spans before it writes.
: >BYTES ( str str -- )
   {: s:str d:str :}
   s TEXT? 0= if E-TEXT throw then
   d STR:LEN BINARY-BYTES <> if E-BINARY-SIZE throw then
   BINARY-BYTES 0 ?do
      s i PAIR-AT DIGIT@ 4 lshift
      s i PAIR-AT 1+ DIGIT@ or >U8
      d STR:DATA i + c!
   loop ;

\ Writes the 16 bytes' text into the first TEXT-BYTES bytes of d; checks both
\ spans before it writes.
: >TEXT ( str str -- )
   {: b:str d:str :}
   b STR:LEN BINARY-BYTES <> if E-BINARY-SIZE throw then
   d STR:LEN TEXT-BYTES < if E-SPAN-CAPACITY throw then
   TEXT-BYTES 0 ?do
      i HYPHEN-AT? if [char] - >U8 d STR:DATA i + c! then
   loop
   BINARY-BYTES 0 ?do
      b STR:DATA i + c@ 4 rshift d i PAIR-AT DIGIT!
      b STR:DATA i + c@ $F and d i PAIR-AT 1+ DIGIT!
   loop ;

;package
