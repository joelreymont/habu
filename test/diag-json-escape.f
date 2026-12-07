\ diag-json-escape.f - a --json-errors packet is JSON whatever bytes its
\ source holds. RFC 8259 forbids a raw byte below 0x20 in a string (section
\ 7) and text that is not UTF-8 (section 8.1), and a client rejects the whole
\ packet for either. A control byte is a blank inside a stack effect, so none
\ reaches a token, and `( n<c>jesc-nosuch -- n )` carries each c from 0x00 to
\ 0x1F into an unknown-signature-type packet's source text. A comment after
\ that definition carries UTF-8, well-formed or not, and the packet writes each
\ maximal ill-formed subpart of it as one U+FFFD (Unicode section 3.9). Every
\ line of a stream must parse as strict JSON, its "source_line" must decode to
\ the line written, replacements included, and its "token" to jesc-nosuch
\ alone. A line feed ends the line, so its "source_line" is the token's line,
\ after it. A type name ending on a lead byte comes back in the "found" note as
\ the name, that byte one U+FFFD, with nothing before it.

require src/lib/string.f
require test/gate-common.f
require src/lib/json.f
require src/lib/jsonl.f
require tools/check-core.f
require src/lib/test/runner.f
require src/lib/json/read.f

package DIAG-JSON-ESCAPE

32 constant CONTROL-END                  \ the first byte a JSON string holds raw

128 constant WANT-CAP                    \ bytes of the longest line a case wants
WANT-CAP BUFFER: WANT-BUF
variable WANT-U
variable POS
variable COUNT
TYPED-VARIABLE READER-STORAGE JSON:cursor

\ The "source_line" a case wants, WANT-U bytes in WANT-BUF.
: WANT+ ( str -- ) {: s:str :}
   s STR:DATA WANT-BUF WANT-U @ + s STR:LEN BYTE-COPY
   WANT-U @ s STR:LEN + WANT-U ! ;
: WANT-C ( n -- ) {: c:n :}
   c >U8 WANT-BUF WANT-U @ + c!  WANT-U @ 1 + WANT-U ! ;
: WANT$ ( -- str ) WANT-BUF WANT-U @ >str ;

\ The byte sits between the type names n and jesc-nosuch, so an escape that
\ swallowed or split a neighbour would not decode back to it.
: FIXTURE! ( n -- )
   {: c:n :}
   GE-SRC-RESET  0 WANT-U !
   s" : JESC-BAD ( n" GE-SRC+
   c GE-SRC-C
   s" jesc-nosuch -- n ) dup ;" GE-SRC-LINE
   c GE-LF <> if s" : JESC-BAD ( n" WANT+  c WANT-C then
   s" jesc-nosuch -- n ) dup ;" WANT+ ;

: COMMENTED$ ( -- str ) s" : JESC-BAD ( n jesc-nosuch -- n ) dup ; \ " ;

\ The bytes b end the comment's line, which comes back with w in their place.
: UTF-FIXTURE! ( str str -- ) {: b:str w:str :}
   GE-SRC-RESET  0 WANT-U !
   COMMENTED$ GE-SRC+  b GE-SRC-LINE
   COMMENTED$ WANT+  w WANT+ ;

: HEX-DIGIT ( n -- n ) dup 10 < if 48 else 55 then + ;
: SHOW-BYTE ( n -- ) {: c:n :}
   c 32 >=  c 127 <  and if c emit exit then
   s" \x" type  c 4 rshift HEX-DIGIT emit  c 15 and HEX-DIGIT emit ;

: FAIL ( str -- )
   {: msg:str :}
   s" fixture " type
   GE-SRC-U @ 0 ?do GE-SRC-BUF i + c@ SHOW-BYTE loop cr
   msg GE-FAIL ;

: CHECK-ACT ( -- )
   GE-SRC-BUF GE-SRC-U @ >str s" json-escape.f" LSP-CHECK:SOURCE
   LSP-CHECK:RUN ;

: CHECK-JSON ( -- )
   LSP-CHECK:RESET
   s" json-errors" LSP-CHECK:OPT
   [: CHECK-ACT ;] GE-CAPTURE-ACTION
   GT-RC@ 0= if s" the check tool accepted the rejected fixture" FAIL then ;

\ "token" precedes "source_line" in the packet, and READ-FIND-KEY only reads
\ forward.
: TOKEN-AND-SOURCE ( str -- )
   READER-STORAGE swap JSON:READ-INIT JSON:READ-NEXT drop
   s" token" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" packet has no token field" FAIL then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" packet token field is not a string" FAIL then
   s" jesc-nosuch" JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" packet token field does not decode to jesc-nosuch alone" FAIL
   then JSON:READ-SKIP-VALUE
   s" source_line" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE
      s" packet has no source_line field" FAIL
   then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE
      s" packet source_line field is not a string" FAIL
   then
   WANT$ JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" packet source_line field does not decode to the line written" FAIL
   then JSON:READ-CLOSE ;

: BLANK? ( str -- bool ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ dup 32 = over 9 = or over 13 = or swap 10 = or
      0= if false unloop exit then
   loop true ;

: LINE ( str bool [ str -- ] -- )
   {: s:str first:bool check :}
   READER-STORAGE s JSON:READ-INIT JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE s" packet stream has a non-object" FAIL
   then
   JSON:READ-SKIP-VALUE JSON:READ-FINISH
   first if s check execute then ;

\ Every line of the stream parses strictly; the first object is the packet,
\ which check reads.
: STREAM ( [ str -- ] -- ) {: check :}
   GT-ERR$ {: err:str :}
   0 POS !
   0 COUNT !
   begin POS @ err STR:LEN < while
      err POS @ JSONL:SPLIT-LINE drop {: line:str next:n :}
      line BLANK? 0= if
         line COUNT @ 0= check LINE
         COUNT @ 1+ COUNT !
      then
      next POS !
   repeat
   COUNT @ 0= if s" stream holds no packet" FAIL then ;

: ONE ( n -- )
   FIXTURE!
   CHECK-JSON
   [: TOKEN-AND-SOURCE ;] STREAM ;

: ALL ( -- )
   s" every control byte in a packet's source text" GT-PROGRESS-RUN
   CONTROL-END 0 ?do i ONE loop
   s" every control byte in a packet's source text" GT-PROGRESS-PASS ;

: UTF-ONE ( str str -- )
   UTF-FIXTURE!
   CHECK-JSON
   [: TOKEN-AND-SOURCE ;] STREAM ;

\ Each case: the bytes written, then the bytes "source_line" holds.
: UTF-CASES ( -- )
   S\" \xC3\xA9" S\" \xC3\xA9" UTF-ONE
   S\" \xE9" S\" \xEF\xBF\xBD" UTF-ONE
   S\" \xF0\x9F\x98\x80" S\" \xF0\x9F\x98\x80" UTF-ONE
   S\" \xED\xA0\x80"
   S\" \xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD" UTF-ONE
   S\" \xC0\x80" S\" \xEF\xBF\xBD\xEF\xBF\xBD" UTF-ONE
   S\" \xE2\x82" S\" \xEF\xBF\xBD" UTF-ONE
   S\" \xF4\x90\x80\x80"
   S\" \xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD" UTF-ONE
   S\" \x80" S\" \xEF\xBF\xBD" UTF-ONE
   S\" \xFF" S\" \xEF\xBF\xBD" UTF-ONE ;

: UTF ( -- )
   s" ill-formed UTF-8 in a packet's source text" GT-PROGRESS-RUN
   UTF-CASES
   s" ill-formed UTF-8 in a packet's source text" GT-PROGRESS-PASS ;

: FOUND-NOTE ( str -- )
   READER-STORAGE swap JSON:READ-INIT JSON:READ-NEXT drop
   s" notes" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" packet has no notes field" FAIL then
   JSON:READ-TOKEN JSON:T-OBJ <> if JSON:READ-CLOSE s" packet notes field is not an object" FAIL then
   s" found" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" packet has no found note" FAIL then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" packet found note is not a string" FAIL then
   S\" caf\xEF\xBF\xBD" JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" packet found note does not decode to the type name written" FAIL
   then JSON:READ-CLOSE ;

: LEAD-END ( -- )
   s" a type name ending on a lead byte in a found note" GT-PROGRESS-RUN
   GE-SRC-RESET
   S\" DEFLINEAR caf\xC3" GE-SRC-LINE
   S\" : TX3 ( -- n ) [type] caf\xC3 width>n ;" GE-SRC-LINE
   CHECK-JSON
   [: FOUND-NOTE ;] STREAM
   s" a type name ending on a lead byte in a found note" GT-PROGRESS-PASS ;

public

: RUN ( -- )
   s" hb-diag-json-escape" GT-START
   ALL
   UTF
   LEAD-END
   GT-CLEANUP
   s" PASS: --json-errors control bytes and UTF-8" type cr ;

;package

DIAG-JSON-ESCAPE:RUN
