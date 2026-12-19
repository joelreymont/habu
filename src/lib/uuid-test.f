\ uuid-test.f - UUID:TEXT? accepts the 8-4-4-4-12 hex form in any case and
\ rejects every other length, digit, hyphen place and wrapping; UUID:LOWER?
\ accepts it in lower case only. UUID:>BYTES writes the 16 bytes a text of
\ either case spells, and rejects other text or a span not 16 bytes, writing
\ nothing. UUID:>TEXT writes 16 bytes back as the lower-case text, and rejects
\ a binary span not 16 bytes or a text span under 36, writing nothing.
\ UUID:RANDOM writes a fresh lower-case version 4 UUID and rejects a
\ span too short for one.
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
16 SPAN-BUFFER: BINARY

: KNOWN ( -- str ) s\" \x25\x8E\xAF\xA5\xE9\x14\x47\xDA\x95\xCA\xC5\xAB\x0D\xC8\x5B\x11" ;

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

: BYTES ( -- )
   s" upper case gives its bytes" T-LABEL
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11" BINARY SPAN:$ UUID:>BYTES
   BINARY SPAN:$ KNOWN STR:= TTRUE
   s" lower case gives the same bytes" T-LABEL
   s" 00000000-0000-0000-0000-000000000000" BINARY SPAN:$ UUID:>BYTES
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b11" BINARY SPAN:$ UUID:>BYTES
   BINARY SPAN:$ KNOWN STR:= TTRUE ;

: BAD-TEXT ( -- )
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B1G" BINARY SPAN:$ UUID:>BYTES ;

: BAD-SIZE ( -- )
   s" 00000000-0000-0000-0000-000000000000"
   BINARY SPAN:$ STR:DATA 15 >str UUID:>BYTES ;

: BYTES-REJECTS ( -- )
   s" text that is not a UUID writes nothing" T-LABEL
   [: BAD-TEXT ;] UUID:E-TEXT TTHROWSQ
   BINARY SPAN:$ KNOWN STR:= TTRUE
   s" a span not 16 bytes writes nothing" T-LABEL
   [: BAD-SIZE ;] UUID:E-BINARY-SIZE TTHROWSQ
   BINARY SPAN:$ KNOWN STR:= TTRUE ;

: ROUND-TRIP ( str str -- )
   {: upper:str lower:str :}
   upper BINARY SPAN:$ UUID:>BYTES
   BINARY SPAN:$ FIRST SPAN:$ UUID:>TEXT
   FIRST SPAN:$ lower T$= ;

: BAD-BINARY ( -- )
   KNOWN STR:DATA 15 >str FIRST SPAN:$ UUID:>TEXT ;

: BAD-ROOM ( -- )
   KNOWN SHORT SPAN:$ UUID:>TEXT ;

: TEXT ( -- )
   s" >BYTES then >TEXT gives the text in lower case" T-LABEL
   s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
   s" 258eafa5-e914-47da-95ca-c5ab0dc85b11" ROUND-TRIP
   s" 01234567-89AB-CDEF-0123-456789ABCDEF"
   s" 01234567-89ab-cdef-0123-456789abcdef" ROUND-TRIP
   s" FFFFFFFF-FFFF-FFFF-FFFF-FFFFFFFFFFFF"
   s" ffffffff-ffff-ffff-ffff-ffffffffffff" ROUND-TRIP
   s" a span not 16 bytes or one under 36 writes nothing" T-LABEL
   [: BAD-BINARY ;] UUID:E-BINARY-SIZE TTHROWSQ
   FIRST SPAN:$ s" ffffffff-ffff-ffff-ffff-ffffffffffff" T$=
   [: BAD-ROOM ;] E-SPAN-CAPACITY TTHROWSQ
   FIRST SPAN:$ s" ffffffff-ffff-ffff-ffff-ffffffffffff" T$= ;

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
   BYTES
   BYTES-REJECTS
   TEXT
   RANDOM
   T-REPORT ;

MAIN

;package
