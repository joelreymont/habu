\ uuid-test.f - UUID:TEXT? accepts the 8-4-4-4-12 hex form in any case and
\ rejects every other length, digit, hyphen place and wrapping; UUID:LOWER?
\ accepts it in lower case only. UUID:RANDOM writes a fresh lower-case version 4
\ UUID and rejects a span too short for one.
\ Run: bin/hb --load src/lib/uuid-test.f

require src/lib/error.f
require src/lib/span.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/uuid.f
require src/lib/uuid-random.f

package UUID-TEST

36 SPAN-BUFFER: FIRST
36 SPAN-BUFFER: SECOND
35 SPAN-BUFFER: SHORT

: ACCEPTS ( -- )
   s" upper, lower and mixed case" T-LABEL
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11" UUID:TEXT? TTRUE
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b11" UUID:TEXT? TTRUE
   s" 258eAFa5-E914-47da-95Ca-c5AB0dc85b11" UUID:TEXT? TTRUE ;

: REJECTS ( -- )
   s" a wrong length" T-LABEL
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B1" UUID:TEXT? TFALSE
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B111" UUID:TEXT? TFALSE
   s" " UUID:TEXT? TFALSE
   s" a non-hex digit" T-LABEL
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B1G" UUID:TEXT? TFALSE
   s" a misplaced or missing hyphen" T-LABEL
   s" 258EAFA-5E914-47DA-95CA-C5AB0DC85B11" UUID:TEXT? TFALSE
   s" 258EAFA50E914-47DA-95CA-C5AB0DC85B11" UUID:TEXT? TFALSE
   s" braces" T-LABEL
   s" {258EAFA5-E914-47DA-95CA-C5AB0DC85B11}" UUID:TEXT? TFALSE ;

: LOWER ( -- )
   s" lower case only" T-LABEL
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b11" UUID:LOWER? TTRUE
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11" UUID:LOWER? TFALSE
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b1F" UUID:LOWER? TFALSE
   s" not a UUID in lower case" T-LABEL
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b1" UUID:LOWER? TFALSE
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b1g" UUID:LOWER? TFALSE
   s" 258eafa50e914-47da-95ca-c5ab0dc85b11" UUID:LOWER? TFALSE ;

\ A random bit let into the version or variant digit shows in half the
\ draws, so each is checked over 64.
: MARKED? ( -- bool )
   FIRST UUID:RANDOM drop
   FIRST 19 SPAN:U8@ {: c:u8 :}
   FIRST 14 SPAN:U8@ [char] 4 =
   c [char] 8 = c [char] 9 = or c [char] a = or c [char] b = or and ;

: RANDOM ( -- )
   s" a random UUID is version 4, variant 10, in lower case" T-LABEL
   FIRST UUID:RANDOM 36 T=
   FIRST SPAN:$ UUID:LOWER? TTRUE
   true 64 0 do MARKED? and loop TTRUE
   s" two random UUIDs differ" T-LABEL
   SECOND UUID:RANDOM drop
   FIRST SPAN:$ SECOND SPAN:$ STR:= TFALSE
   s" a span under 36 bytes" T-LABEL
   [: SHORT UUID:RANDOM drop ;] E-SPAN-CAPACITY TTHROWS ;

: MAIN ( -- )
   T-RESET
   ACCEPTS
   REJECTS
   LOWER
   RANDOM
   T-REPORT ;

MAIN

;package
