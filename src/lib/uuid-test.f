\ uuid-test.f - UUID:TEXT? accepts the 8-4-4-4-12 hex form in any case and
\ rejects every other length, digit, hyphen place and wrapping.
\ Run: bin/hb --load src/lib/uuid-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/uuid.f

package UUID-TEST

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

: MAIN ( -- )
   T-RESET
   ACCEPTS
   REJECTS
   T-REPORT ;

MAIN

;package
