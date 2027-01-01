\ diag-json-escape.f - a record `hb --check --json` writes is JSON whatever bytes
\ its source holds. RFC 8259 forbids a raw byte below 0x20 in a string (section
\ 7) and text that is not UTF-8 (section 8.1), and a client rejects the whole
\ record for either. A control byte is a blank inside a stack effect, so none
\ reaches a token, and `( n<c>jesc-nosuch -- n )` carries each c from 0x00 to
\ 0x1F into an unknown-signature-type record's source text. A comment after
\ that definition carries UTF-8, well-formed or not, and the record writes each
\ maximal ill-formed subpart of it as one U+FFFD (Unicode section 3.9). Every
\ line of the stream must parse as strict JSON, its "source_line" must decode to
\ the line written, replacements included, and its "token" to jesc-nosuch
\ alone. A line feed ends the line, so its "source_line" is the token's line,
\ after it. A type name ending on a lead byte comes back in the "found" note as
\ the name, that byte one U+FFFD, with nothing before it. One file holds every
\ case: a rejected definition does not hide the next.

require src/lib/string.f
require test/gate-common.f
require src/lib/fs.f
require src/lib/json.f
require src/lib/jsonl.f
require src/lib/test/runner.f
require src/lib/json/read.f

package DIAG-JSON-ESCAPE

32 constant CONTROL-END                  \ the first byte a JSON string holds raw

4096 constant WANT-CAP                   \ bytes of the lines every case wants
WANT-CAP BUFFER: WANT-BUF
variable WANT-U
variable WANT-POS
variable POS
variable COUNT
PATH-CAP BUFFER: PROG
variable PROG-U
TYPED-VARIABLE READER-STORAGE JSON:cursor

\ The "source_line" each case wants, a line each, WANT-U bytes in WANT-BUF.
: WANT-C ( n -- ) {: c:n :}
   WANT-U @ WANT-CAP >= if E-STR-CAPACITY throw then
   c >U8 WANT-BUF WANT-U @ + c!  WANT-U @ 1 + WANT-U ! ;
: WANT+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ WANT-C loop ;
: WANT$ ( -- str ) WANT-BUF WANT-U @ >str ;

\ The byte sits between the type names n and jesc-nosuch, so an escape that
\ swallowed or split a neighbour would not decode back to it.
: CONTROL-CASE ( n -- )
   {: c:n :}
   s" : JESC-BAD ( n" GE-SRC+
   c GE-SRC-C
   s" jesc-nosuch -- n ) dup ;" GE-SRC-LINE
   c GE-LF <> if s" : JESC-BAD ( n" WANT+  c WANT-C then
   s" jesc-nosuch -- n ) dup ;" WANT+  GE-LF WANT-C ;

: COMMENTED$ ( -- str ) s" : JESC-BAD ( n jesc-nosuch -- n ) dup ; \ " ;

\ The bytes b end the comment's line, which comes back with w in their place.
: UTF-CASE ( str str -- ) {: b:str w:str :}
   COMMENTED$ GE-SRC+  b GE-SRC-LINE
   COMMENTED$ WANT+  w WANT+  GE-LF WANT-C ;

\ Each case: the bytes written, then the bytes "source_line" holds.
: UTF-CASES ( -- )
   S\" \xC3\xA9" S\" \xC3\xA9" UTF-CASE
   S\" \xE9" S\" \xEF\xBF\xBD" UTF-CASE
   S\" \xF0\x9F\x98\x80" S\" \xF0\x9F\x98\x80" UTF-CASE
   S\" \xED\xA0\x80"
   S\" \xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD" UTF-CASE
   S\" \xC0\x80" S\" \xEF\xBF\xBD\xEF\xBF\xBD" UTF-CASE
   S\" \xE2\x82" S\" \xEF\xBF\xBD" UTF-CASE
   S\" \xF4\x90\x80\x80"
   S\" \xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD\xEF\xBF\xBD" UTF-CASE
   S\" \x80" S\" \xEF\xBF\xBD" UTF-CASE
   S\" \xFF" S\" \xEF\xBF\xBD" UTF-CASE ;

\ Writes the cases' program, the found note's last, and checks it.
: CHECK-CASES ( -- )
   GE-SRC-RESET  0 WANT-U !
   CONTROL-END 0 ?do i CONTROL-CASE loop
   UTF-CASES
   S\" DEFLINEAR caf\xC3" GE-SRC-LINE
   S\" : TX3 ( -- n ) [type] caf\xC3 width>n ;" GE-SRC-LINE
   s" json-escape.f" PROG GT-PATH PROG-U !
   PROG PROG-U @ >str {: path:str :}
   path GE-SRC-BUF GE-SRC-U @ >str FS:WRITE-ALL
   GE-HB-RESET  s" --check" GE-ARG+  s" --json" GE-ARG+  path GE-ARG+
   GE-HB$ GE-RUN-ENV
   70 s" the check's status" GE-EXPECT-RC ;

: FAIL ( str -- )
   {: msg:str :}
   s" record " type COUNT @ . cr
   msg GE-FAIL ;

\ "token" precedes "source_line" in the record, and READ-FIND-KEY only reads
\ forward.
: TOKEN-AND-SOURCE ( str str -- )
   {: line:str want:str :}
   READER-STORAGE line JSON:READ-INIT JSON:READ-NEXT drop
   s" token" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" record has no token field" FAIL then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" record token field is not a string" FAIL then
   s" jesc-nosuch" JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" record token field does not decode to jesc-nosuch alone" FAIL
   then JSON:READ-SKIP-VALUE
   s" source_line" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE
      s" record has no source_line field" FAIL
   then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE
      s" record source_line field is not a string" FAIL
   then
   want JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" record source_line field does not decode to the line written" FAIL
   then JSON:READ-CLOSE ;

: FOUND-NOTE ( str -- )
   READER-STORAGE swap JSON:READ-INIT JSON:READ-NEXT drop
   s" notes" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" record has no notes field" FAIL then
   JSON:READ-TOKEN JSON:T-OBJ <> if JSON:READ-CLOSE s" record notes field is not an object" FAIL then
   s" found" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" record has no found note" FAIL then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE s" record found note is not a string" FAIL then
   S\" caf\xEF\xBF\xBD" JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" record found note does not decode to the type name written" FAIL
   then JSON:READ-CLOSE ;

\ The stream's next line that is no fact the check writes beside its records.
: NEXT-LINE ( -- str )
   begin
      GT-ERR$ POS @ JSONL:SPLIT-LINE drop {: line:str next:n :}
      next POS !  line
      line S\" {\"fact\":" STR:STARTS-WITH?
   while drop repeat ;

\ The next record, a line that parses strictly as one object.
: NEXT-RECORD ( -- str )
   NEXT-LINE {: line:str :}
   COUNT @ 1+ COUNT !
   READER-STORAGE line JSON:READ-INIT JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE s" the stream holds something else than a record" FAIL
   then
   JSON:READ-SKIP-VALUE JSON:READ-FINISH
   line ;

\ A record for each line wanted.
: SOURCE-LINES ( -- )
   0 WANT-POS !
   begin WANT-POS @ WANT-U @ < while
      WANT$ WANT-POS @ JSONL:SPLIT-LINE drop {: want:str next:n :}
      NEXT-RECORD want TOKEN-AND-SOURCE
      next WANT-POS !
   repeat ;

\ The record that counts the others ends the stream.
: LAST-RECORD ( -- )
   READER-STORAGE NEXT-RECORD JSON:READ-INIT JSON:READ-NEXT drop
   s" code" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" record has no code field" FAIL then
   s" E-CHECK-REJECTED" JSON:READ-STR-EQ? 0= if JSON:READ-CLOSE
      s" a record no case wants" FAIL
   then JSON:READ-CLOSE
   POS @ GT-ERR$ STR:LEN <> if s" the stream holds more after its last record" FAIL then ;

public

: RUN ( -- )
   s" hb-diag-json-escape" GT-START
   CHECK-CASES
   0 POS !  0 COUNT !
   s" every control byte and ill-formed UTF-8 in a record's source text" GT-PROGRESS-RUN
   SOURCE-LINES
   s" every control byte and ill-formed UTF-8 in a record's source text" GT-PROGRESS-PASS
   s" a type name ending on a lead byte in a found note" GT-PROGRESS-RUN
   NEXT-RECORD FOUND-NOTE
   s" a type name ending on a lead byte in a found note" GT-PROGRESS-PASS
   LAST-RECORD
   GT-CLEANUP
   s" PASS: hb --check --json control bytes and UTF-8" type cr ;

;package

DIAG-JSON-ESCAPE:RUN
