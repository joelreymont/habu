\ PDF object syntax on borrowed bytes, with incremental lexical state for
\ streamed content. Cross references and streams are read by location, never
\ by scanning for "obj" in data.
require src/lib/cursor.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmath.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/span.f
require src/lib/zlib.f
require src/lib/lzw.f
require src/lib/base85.f
require src/lib/spool.f
require src/lib/fd.f
require src/lib/le.f
require src/lib/task.f

package PDF
public
-9485 s" invalid PDF object syntax" ERROR:CODE E-SYNTAX
ENUM token-kind
   eof word name literal hex-string array-open array-close dict-open dict-close
;ENUM

private
: SPACE? ( n -- bool ) {: ch:n :} ch 0= ch 9 = or ch 10 = or ch 12 = or ch 13 = or ch 32 = or ;
: DELIMITER? ( n -- bool )
   {: ch:n :} ch -1 = ch SPACE? or ch 40 = or ch 41 = or
   ch 60 = or ch 62 = or ch 91 = or ch 93 = or
   ch 123 = or ch 125 = or ch 47 = or ch 37 = or ;
\ A loop over a document's own data ends at TASK:HALT: it pauses once in
\ 16384 turns, so a short one never does.
: PAUSE-AT ( n -- ) 16383 and 16383 = if TASK:PAUSE then ;
: ADVANCE ( ^CURSOR:cursor -- n ) dup CURSOR:POSITION PAUSE-AT CURSOR:NEXT ;
\ Steps over the byte a PEEK has just answered.
: SKIP ( ^CURSOR:cursor -- )
   {: c:^ :} c CURSOR:POSITION {: at:n :} at PAUSE-AT c at 1+ CURSOR:SEEK ;
: LAYOUT ( ^CURSOR:cursor -- )
   {: c:^ :}
   begin c CURSOR:PEEK {: ch:n :}
      ch SPACE? if c SKIP true
      else ch 37 = if
         begin c CURSOR:PEEK dup 0 >= over 10 <> and swap 13 <> and while c SKIP repeat true
      else false then then
   while repeat ;
: UNTIL-DELIMITER ( ^CURSOR:cursor -- )
   {: c:^ :} begin c CURSOR:PEEK DELIMITER? 0= while c SKIP repeat ;
: BALANCED ( ^CURSOR:cursor -- )
   {: c:^ :}
   1 begin dup 0 > while {: depth:n :}
      c ADVANCE {: ch:n :}
      ch 92 = if c ADVANCE drop depth
      else ch 40 = if depth 1+ else ch 41 = if depth 1- else depth then then then
   repeat drop ;
: HEX? ( n -- bool ) {: ch:n :} ch 48 >= ch 57 <= and ch 65 >= ch 70 <= and or ch 97 >= ch 102 <= and or ;
: HEX-END ( ^CURSOR:cursor -- )
   {: c:^ :} begin c ADVANCE dup 62 <> while
      dup HEX? swap SPACE? or 0= if E-SYNTAX throw then
   repeat drop ;
: KIND ( ^CURSOR:cursor -- token-kind )
   {: c:^ :} c CURSOR:PEEK -1 = if construct token-kind eof exit then
   c ADVANCE {: ch:n :}
   ch 47 = if c UNTIL-DELIMITER construct token-kind name exit then
   ch 40 = if c BALANCED construct token-kind literal exit then
   ch 60 = if c CURSOR:PEEK 60 = if c SKIP construct token-kind dict-open
      else c HEX-END construct token-kind hex-string then exit then
   ch 62 = if c ADVANCE 62 <> if E-SYNTAX throw then construct token-kind dict-close exit then
   ch 91 = if construct token-kind array-open exit then
   ch 93 = if construct token-kind array-close exit then
   ch DELIMITER? if E-SYNTAX throw then
   c UNTIL-DELIMITER construct token-kind word ;

public
\ Returns the exact input spelling, including string and name delimiters,
\ borrowed until its immutable source ends. Comments and whitespace are
\ skipped. EOF is an empty token; an incomplete token is a failure.
: TOKEN ( ^CURSOR:cursor -- str token-kind )
   {: c:^ :}
   c LAYOUT c CURSOR:POSITION {: at:n :}
   c KIND {: kind :} c at c CURSOR:POSITION at - CURSOR:SLICE kind ;

private
ENUM lex-mode idle comment bare named literal less hex greater ;ENUM
public
\ A feed lexer borrows tokens within the current chunk; only unfinished
\ tokens crossing chunks enter its reusable scratch vector.
STRUCTURE lexer OPAQUE DERIVE addr
   FIELD mode lex-mode
   FIELD depth n
   FIELD escaped bool
   FIELD pending ^VEC:vector<u8>
;STRUCTURE
: LEXER ( ^ARENA:arena -- ^lexer )
   {: a:^ :} a ARENA:ALLOCATOR [type] lexer ALLOC:NEW {: l:^ :}
   construct lex-mode idle l LEXER-MODE !
   a ARENA:ALLOCATOR VEC:NEW-BYTES l LEXER-PENDING ! l ;
private
: LEX-EMIT ( ^lexer str token-kind [ str token-kind -- ] -- )
   {: l:^ part:str kind:token-kind sink :}
   l LEXER-PENDING @ {: pend:^ :}
   pend VEC:COUNT 0= if part kind sink execute
   else part pend VEC:APPEND pend VEC:BYTES kind sink execute pend 0 VEC:RESIZE-N then
   construct lex-mode idle l LEXER-MODE ! ;
: LEX-END ( ^lexer str n n token-kind [ str token-kind -- ] -- n n )
   {: l:^ chunk:str start:n end:n kind:token-kind sink :}
   l chunk start end start - STR:SLICE kind sink LEX-EMIT end end ;
: LEX-START ( ^lexer str n [ str token-kind -- ] -- n n )
   {: l:^ chunk:str at:n sink :}
   chunk STR:DATA at + c@ {: ch:n :} at 1+ {: next:n :}
   ch SPACE? if next next exit then
   ch 37 = if construct lex-mode comment l LEXER-MODE ! next next exit then
   ch 91 = if l chunk at next construct token-kind array-open sink LEX-END exit then
   ch 93 = if l chunk at next construct token-kind array-close sink LEX-END exit then
   ch 47 = if construct lex-mode named
   else ch 40 = if 1 l LEXER-DEPTH ! false l LEXER-ESCAPED ! construct lex-mode literal
   else ch 60 = if construct lex-mode less
   else ch 62 = if construct lex-mode greater
   else ch DELIMITER? if E-SYNTAX throw then construct lex-mode bare then then then then
   l LEXER-MODE ! next at ;
: LEX-STEP ( ^lexer str n n [ str token-kind -- ] -- n n )
   {: l:^ chunk:str at:n start:n sink :}
   chunk STR:DATA at + c@ {: ch:n :} at 1+ {: next:n :}
   l LEXER-MODE @ MATCH lex-mode
      idle of l chunk at sink LEX-START endof
      comment of
         ch 10 = ch 13 = or if construct lex-mode idle l LEXER-MODE ! then next next
      endof
      bare of
         ch DELIMITER? if l chunk start at construct token-kind word sink LEX-END else next start then
      endof
      named of
         ch DELIMITER? if l chunk start at construct token-kind name sink LEX-END else next start then
      endof
      literal of
         l LEXER-ESCAPED @ if false l LEXER-ESCAPED ! next start
         else ch 92 = if true l LEXER-ESCAPED ! next start
         else ch 40 = if 1 l LEXER-DEPTH +! next start
         else ch 41 = if -1 l LEXER-DEPTH +!
            l LEXER-DEPTH @ 0= if l chunk start next construct token-kind literal sink LEX-END else next start then
         else next start then then then then
      endof
      less of
         ch 60 = if l chunk start next construct token-kind dict-open sink LEX-END
         else construct lex-mode hex l LEXER-MODE ! at start then
      endof
      hex of
         ch 62 = if l chunk start next construct token-kind hex-string sink LEX-END
         else ch HEX? ch SPACE? or 0= if E-SYNTAX throw then next start then
      endof
      greater of
         ch 62 <> if E-SYNTAX throw then l chunk start next construct token-kind dict-close sink LEX-END
      endof
   ;MATCH ;
: LEX-ACTIVE? ( ^lexer -- bool )
   LEXER-MODE @ MATCH lex-mode
      idle of false endof comment of false endof
      bare of true endof named of true endof literal of true endof
      less of true endof hex of true endof greater of true endof
   ;MATCH ;
public
\ Arbitrary input boundaries, including inside escapes, literals, names,
\ numbers and dictionary delimiters. Token spelling is borrowed only during
\ the sink call; no output is retained. Comments never enter scratch.
: FEED ( ^lexer str [ str token-kind -- ] -- )
   {: l:^ chunk:str sink :}
   0 0 begin over chunk STR:LEN < while {: at:n start:n :}
      l chunk at start sink LEX-STEP
   repeat {: at:n start:n :}
   l LEX-ACTIVE? if chunk start at start - STR:SLICE l LEXER-PENDING @ VEC:APPEND then ;
: FINISH ( ^lexer [ str token-kind -- ] -- )
   {: l:^ sink :}
   l LEXER-MODE @ MATCH lex-mode
      bare of l s" " construct token-kind word sink LEX-EMIT endof
      named of l s" " construct token-kind name sink LEX-EMIT endof
      idle of endof comment of construct lex-mode idle l LEXER-MODE ! endof
      literal of E-SYNTAX throw endof less of E-SYNTAX throw endof
      hex of E-SYNTAX throw endof greater of E-SYNTAX throw endof
   ;MATCH ;

private
16384 constant FRAGMENT-SIZE
: FRAGMENT-KIND ( ^lexer bool -- option<token-kind> )
   {: l:^ all:bool :} l LEXER-MODE @ MATCH lex-mode
      literal OF construct token-kind literal OPTION:SOME ENDOF
      hex OF construct token-kind hex-string OPTION:SOME ENDOF
      idle OF OPTION:NONE ENDOF comment OF OPTION:NONE ENDOF
      bare OF all if construct token-kind word OPTION:SOME else OPTION:NONE then ENDOF
      named OF all if construct token-kind name OPTION:SOME else OPTION:NONE then ENDOF less OF OPTION:NONE ENDOF greater OF OPTION:NONE ENDOF
   ;MATCH ;
: FRAGMENT-PIECE ( ^lexer str bool [ str token-kind bool -- ] -- )
   {: l:^ chunk:str all:bool sink :}
   0 0 begin over chunk STR:LEN < while {: at:n start:n :}
      l chunk at start [: true sink execute ;] LEX-STEP
   repeat {: at:n start:n :}
   l LEX-ACTIVE? 0= if exit then
   chunk start at start - STR:SLICE {: part:str :} l LEXER-PENDING @ {: pend:^ :}
   l all FRAGMENT-KIND MATCH option
      none OF part pend VEC:APPEND ENDOF
      some OF {: kind:token-kind :}
         pend VEC:COUNT 0<> if pend VEC:BYTES kind false sink execute pend 0 VEC:RESIZE-N then
         part STR:LEN 0<> if part kind false sink execute then
      ENDOF
   ;MATCH ;
: FEED-PARTS ( ^lexer str bool [ str token-kind bool -- ] -- )
   {: l:^ chunk:str all:bool sink :}
   0 begin dup chunk STR:LEN < while {: at:n :}
      chunk STR:LEN at - FRAGMENT-SIZE min {: n:n :}
      l chunk at n STR:SLICE all sink FRAGMENT-PIECE at n +
   repeat drop ;
public
\ Literal and hexadecimal token spellings may arrive in consecutive fragments.
\ The final flag marks the last fragment (possibly empty); all other token
\ kinds arrive once, as before. A fragment is valid only during the sink.
\ The source can supply arbitrarily large chunks without retaining the token.
: FEED-FRAGMENTS ( ^lexer str [ str token-kind bool -- ] -- )
   {: l:^ chunk:str sink :} l chunk false sink FEED-PARTS ;
\ Also fragment bare words and names for grammars with bounded tokens.
: FEED-TOKEN-PARTS ( ^lexer str [ str token-kind bool -- ] -- )
   {: l:^ chunk:str sink :} l chunk true sink FEED-PARTS ;
: FINISH-FRAGMENTS ( ^lexer [ str token-kind bool -- ] -- )
   {: l:^ sink :} l [: true sink execute ;] FINISH ;
\ A nonnegative decimal integer for object numbers, offsets and counts.
\ Leading zeros are legal in PDF. Never silently overflow a machine cell.
: UNSIGNED ( str -- n )
   {: s:str :} s STR:LEN 0= if E-SYNTAX throw then
   0 s STR:LEN 0 ?do {: value:n :}
      s STR:DATA i + c@ 48 - {: digit:n :}
      digit 0< digit 9 > or if E-SYNTAX throw then
      value 9223372036854775807 digit - 10 / > if E-SYNTAX throw then
      value 10 * digit +
   loop ;

\ Cross-reference index. Only offsets and generations are kept; object
\ bodies remain in their seekable source. No recovery scan through stream
\ bytes.
public
-9486 s" unsupported PDF cross-reference form" ERROR:CODE E-XREF-FORM
-9487 s" PDF indirect object does not match its cross reference" ERROR:CODE E-REFERENCE
-9488 s" unsupported PDF stream filter or parameters" ERROR:CODE E-STREAM-FORM
-9489 s" encrypted PDF" ERROR:CODE E-ENCRYPTED
STRUCTURE reference FIELD number n FIELD generation n ;STRUCTURE
STRUCTURE object-slot OPAQUE DERIVE addr
   FIELD number n
   FIELD offset n
;STRUCTURE
STRUCTURE object-stream OPAQUE DERIVE addr
   FIELD data str
   FIELD slots ^VEC:vector<object-slot>
;STRUCTURE
STRUCTURE entry OPAQUE DERIVE addr
   FIELD number n
   FIELD generation n
   FIELD offset n
   FIELD kind n
   FIELD section n
   FIELD decoded nullable<object-stream>
;STRUCTURE
STRUCTURE form-defaults OPAQUE DERIVE addr
   FIELD da str
   FIELD dr str
   FIELD alignment str
   FIELD xfa str
   FIELD needs str
;STRUCTURE
STRUCTURE index OPAQUE DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD source str
   FIELD entries ^VEC:vector<entry>
   FIELD root reference
   FIELD size n
   FIELD section n
   FIELD authored-appearances n
   FIELD form-defaults ^form-defaults
;STRUCTURE

private
: AT ( str n -- n ) {: s:str i:n :} s STR:DATA i + c@ ;
: PAST-SPACE ( str n -- n )
   {: s:str i:n :} i begin dup s STR:LEN < if s over AT SPACE? else false then while dup PAUSE-AT 1+ repeat ;
: PAST-DIGITS ( str n -- n )
   {: s:str i:n :} i begin dup s STR:LEN < if s over AT dup 48 >= swap 57 <= and else false then while dup PAUSE-AT 1+ repeat ;
: HOLDS? ( str n str -- bool )
   {: s:str at:n word:str :} word STR:LEN {: len:n :}
   s STR:LEN at - len < if false exit then s at len STR:SLICE word STR:= ;
: MARKER? ( str n -- bool )
   {: s:str at:n :} s at 1- AT SPACE? if s at s" startxref" HOLDS? else false then ;
\ The offset the last startxref gives. What follows its %%EOF is no part of
\ the document, such as what a mail or web server added. An update cut short
\ after its startxref is rejected; cut before it, it looks like such bytes.
: TAIL-OFFSET ( str -- n )
   {: s:str :}
   s 0 s" %PDF-" HOLDS? 0= if E-SYNTAX throw then
   s STR:LEN begin dup 5 <= if E-SYNTAX throw then s over MARKER? 0= while dup PAUSE-AT 1- repeat {: marker:n :}
   s marker 9 + PAST-SPACE {: start:n :} s start PAST-DIGITS {: end:n :}
   s s end PAST-SPACE s" %%EOF" HOLDS? 0= if E-SYNTAX throw then
   s start end start - STR:SLICE UNSIGNED ;
: TEXT ( ^CURSOR:cursor -- str ) TOKEN drop ;
: EXPECT ( ^CURSOR:cursor str -- )
   {: c:^ wanted:str :} c TEXT wanted STR:= 0= if E-SYNTAX throw then ;
public
: INTEGER ( ^CURSOR:cursor -- n ) TEXT UNSIGNED ;
private
: REF ( ^CURSOR:cursor -- reference )
   {: c:^ :} c INTEGER c INTEGER {: num:n gen:n :}
   gen 65535 > num 0= or if E-REFERENCE throw then
   c s" R" EXPECT num gen PDF-REFERENCE:MAKE ;
: SUBSECTION ( ^CURSOR:cursor ^index n n -- )
   {: c:^ ix:^ first:n count:n :}
   count c CURSOR:LEFT > first 9223372036854775807 count - > or if E-SYNTAX throw then
   count 0 ?do
      c INTEGER {: offset:n :} c INTEGER {: gen:n :} c TEXT {: flag:str :}
      flag s" f" STR:= {: free:bool :}
      free 0= flag s" n" STR:= 0= and if E-SYNTAX throw then
      gen 65535 > if E-SYNTAX throw then
      free 0= offset ix INDEX-SOURCE @ STR:LEN >= and if E-REFERENCE throw then
      ix INDEX-ENTRIES @ VEC:PUSH {: e:^ :}
      first i + e ENTRY-NUMBER ! gen e ENTRY-GENERATION ! offset e ENTRY-OFFSET ! free if 0 else 1 then e ENTRY-KIND !
      ix INDEX-SECTION @ e ENTRY-SECTION ! NULLABLE:NONE e ENTRY-DECODED !
   loop ;
\ All effective entries stand in increasing object-number order. Newest
\ sections are read first, and an explicit free entry hides an older one.
: INDEX-ROW ( ^index n -- ^entry ) {: ix:^ at:n :} ix INDEX-ENTRIES @ at VEC:AT ;
: ENTRY-INDEX ( ^index n -- n )
   {: ix:^ num:n :}
   ix INDEX-ENTRIES @ VEC:COUNT {: count:n :}
   0 count [: ix swap INDEX-ROW ENTRY-NUMBER @ num < ;] SORT:PARTITION-POINT {: at:n :}
   at count >= if E-REFERENCE throw then
   ix at INDEX-ROW ENTRY-NUMBER @ num <> if E-REFERENCE throw then at ;
: LOOKUP ( ^index n -- ^entry ) over swap ENTRY-INDEX INDEX-ROW ;
: BEFORE? ( ^VEC:vector<entry> n n -- bool )
   {: es:^ a:n b:n :}
   es a VEC:AT ENTRY-NUMBER @ {: x:n :} es b VEC:AT ENTRY-NUMBER @ {: y:n :}
   x y = if es a VEC:AT ENTRY-SECTION @ {: sa:n :} es b VEC:AT ENTRY-SECTION @ {: sb:n :}
      sa sb = if a b < else sa sb < then else x y < then ;
: MERGE ( ^VEC:vector<entry> ^VEC:vector<n> ^VEC:vector<entry> -- )
   {: es:^ sorted:^ out:^ :}
   -1 -1 sorted VEC:COUNT 0 ?do {: last:n section:n :} i PAUSE-AT
      sorted i VEC:AT @ es swap VEC:AT {: e:^ :}
      e ENTRY-NUMBER @ {: num:n :} e ENTRY-SECTION @ {: sec:n :}
      num last <> if e @ out VEC:PUSH !
      else section sec = if E-SYNTAX throw then then
      num sec
   loop 2drop ;
: SORT-ENTRIES ( ^VEC:vector<entry> ^VEC:vector<n> -- )
   {: es:^ sorted:^ :}
   sorted 0 VEC:AT sorted VEC:COUNT [: es -rot BEFORE? ;] SORT:HEAPIFY!
   sorted VEC:COUNT begin dup 1 > while {: left:n :} left PAUSE-AT
      sorted 0 VEC:AT left [: es -rot BEFORE? ;] SORT:HEAP-POP! drop left 1-
   repeat drop ;
: ORDER ( ^index ^ARENA:arena -- )
   {: ix:^ a:^ :} ix INDEX-ENTRIES @ {: es:^ :}
   true es VEC:COUNT 1 > if es VEC:COUNT 1 ?do i PAUSE-AT
      es i 1- VEC:AT ENTRY-NUMBER @ es i VEC:AT ENTRY-NUMBER @ < and loop then
   if exit then
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: sorted:^ :}
   es VEC:COUNT 0 ?do i PAUSE-AT i sorted VEC:PUSH ! loop
   sorted VEC:COUNT 1 > if es sorted SORT-ENTRIES then
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW {: out:^ :}
   es sorted out MERGE
   out ix INDEX-ENTRIES ! es VEC:DELETE sorted VEC:DELETE ;
: TABLE ( ^CURSOR:cursor ^index -- )
   {: c:^ ix:^ :}
   c TEXT s" xref" STR:= 0= if E-XREF-FORM throw then
   begin c TEXT dup s" trailer" STR:= 0= while
      UNSIGNED c INTEGER {: first:n count:n :} c ix first count SUBSECTION
   repeat drop ;
: DIGITS? ( str -- bool )
   {: s:str :} s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do s i AT dup 48 < swap 57 > or if false unloop exit then loop true ;
\ The byte of S at I, or -1 past its end.
: PEEK-AT ( str n -- n ) {: s:str i:n :} i s STR:LEN < if s i AT else -1 then ;
: PAST-LINE ( str n -- n )
   {: s:str i:n :}
   i begin s over PEEK-AT dup 0 >= over 10 <> and swap 13 <> and while dup PAUSE-AT 1+ repeat ;
\ Past white space, which a comment is too.
: PAST-LAYOUT ( str n -- n )
   {: s:str i:n :}
   s i PAST-SPACE begin s over PEEK-AT 37 = while s swap PAST-LINE s swap PAST-SPACE repeat ;
\ Past the generation and R that make the integer before AT a reference, or AT
\ when it is none. What follows an integer is read twice, never made a token.
: PAST-REF ( str n -- n )
   {: s:str at:n :}
   s at PAST-LAYOUT {: gen:n :} s gen PAST-DIGITS {: end:n :}
   end gen = if at exit then
   s end PAST-LAYOUT {: mark:n :}
   mark end = s mark PEEK-AT 82 <> or if at exit then
   s mark 1+ PEEK-AT DELIMITER? if mark PAUSE-AT mark 1+ else at then ;
\ Past the integer at AT, or AT when another token stands there.
: PAST-INTEGER ( str n -- n )
   {: s:str at:n :}
   s at PAST-DIGITS {: end:n :} s end PEEK-AT DELIMITER? if end else at then ;
: WHOLE ( ^CURSOR:cursor -- str ) {: c:^ :} c 0 c CURSOR:SIZE CURSOR:SLICE ;
\ Skip one already-read value. Containers are balanced iteratively; an
\ indirect reference is recognized without consuming the next dictionary key.
: VALUE-REST ( ^CURSOR:cursor str -- )
   {: c:^ first:str :}
   first s" [" STR:= first s" <<" STR:= or if
      1 begin dup 0 > while {: depth:n :}
         c TOKEN {: tok:str kind :} tok STR:LEN 0= if E-SYNTAX throw then
         tok s" [" STR:= tok s" <<" STR:= or if depth 1+
         else tok s" ]" STR:= tok s" >>" STR:= or if depth 1- else depth then then
      repeat drop exit
   then
   first DIGITS? if c c WHOLE c CURSOR:POSITION PAST-REF CURSOR:SEEK then ;
\ The next key of a dictionary and true, or its >> and false.
: KEY? ( ^CURSOR:cursor -- str bool )
   TEXT {: key:str :} key s" >>" STR:= if key false exit then
   key STR:LEN 0= if E-SYNTAX throw then key 0 AT 47 <> if E-SYNTAX throw then key true ;
\ The value whose first token, FIRST, the cursor has just passed.
: VALUE-FROM ( ^CURSOR:cursor str -- str )
   {: c:^ first:str :}
   first STR:LEN 0= first s" ]" STR:= or first s" >>" STR:= or if E-SYNTAX throw then
   c CURSOR:POSITION first STR:LEN - {: at:n :}
   c first VALUE-REST c at c CURSOR:POSITION at - CURSOR:SLICE ;
public
\ Borrow the next complete object value, not its enclosing whitespace.
\ Containers and indirect references are consumed in one traversal.
: VALUE ( ^CURSOR:cursor -- str ) {: c:^ :} c c TEXT VALUE-FROM ;
\ Stream a dictionary's top-level key/value pairs. Both spans borrow
\ the immutable object; the callback must not move the dictionary cursor.
: DICT-EACH ( ^CURSOR:cursor [ str str -- ] -- )
   {: c:^ sink :} c s" <<" EXPECT
   begin c KEY? while {: key:str :} key c VALUE sink execute
   repeat drop ;
private
: HEX-VALUE ( n -- n )
   {: digit:n :} digit HEX? 0= if E-SYNTAX throw then
   digit 57 <= if digit 48 - exit then digit 32 or 97 - 10 + ;
: NAME-BYTE ( str n -- n n )
   {: name:str at:n :} name at AT {: byte:n :}
   byte 35 <> if byte at 1+ exit then
   at 2 + name STR:LEN >= if E-SYNTAX throw then
   name at 1+ AT HEX-VALUE 16 * name at 2 + AT HEX-VALUE + at 3 + ;
public
\ Compare a PDF name spelling to an ordinary, unescaped name.
: NAME+ ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :}
   0 begin dup raw STR:LEN < while
      raw swap NAME-BYTE {: byte:n next:n :}
      byte >U8 out VEC:PUSH c! next
   repeat drop ;
: NAME= ( str str -- bool )
   {: raw:str wanted:str :} raw wanted STR:= if raw 35 STR:COUNT-CHAR 0= if true exit then then
   0 wanted STR:LEN 0 ?do {: at:n :}
      at raw STR:LEN >= if false unloop exit then
      raw at NAME-BYTE {: byte:n next:n :}
      byte wanted i AT <> if false unloop exit then next
   loop raw STR:LEN = ;
private
STRUCTURE directory OPAQUE DERIVE addr
   FIELD root reference
   FIELD rooted bool
   FIELD total n
   FIELD previous n
   FIELD supplement n
   FIELD typed bool
   FIELD length n
   FIELD w0 n
   FIELD w1 n
   FIELD w2 n
   FIELD widths bool
   FIELD ranges ^VEC:vector<n>
   FIELD flate bool
   FIELD predictor n
   FIELD columns n
;STRUCTURE
: NEW-DIRECTORY ( ^ARENA:arena -- ^directory )
   {: a:^ :} a ARENA:ALLOCATOR [type] directory ALLOC:NEW {: d:^ :}
   -1 d DIRECTORY-PREVIOUS ! -1 d DIRECTORY-SUPPLEMENT ! -1 d DIRECTORY-LENGTH !
   1 d DIRECTORY-PREDICTOR ! -1 d DIRECTORY-COLUMNS !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW d DIRECTORY-RANGES ! d ;
: FILTER ( ^CURSOR:cursor ^directory -- )
   {: c:^ d:^ :} c TEXT {: value:str :}
   value s" [" STR:= if c s" /FlateDecode" EXPECT c s" ]" EXPECT
   else value s" /FlateDecode" STR:= 0= if E-XREF-FORM throw then then
   true d DIRECTORY-FLATE ! ;
: PARAMS ( ^CURSOR:cursor ^directory -- )
   {: c:^ d:^ :} c TEXT {: first:str :}
   first s" null" STR:= if exit then
   first s" [" STR:= {: array:bool :} array if c TEXT else first then s" <<" STR:= 0= if E-XREF-FORM throw then
   begin c KEY? while {: key:str :}
      key s" /Predictor" STR:= if c INTEGER d DIRECTORY-PREDICTOR !
      else key s" /Columns" STR:= if c INTEGER d DIRECTORY-COLUMNS !
      else key s" /Colors" STR:= if c INTEGER 1 <> if E-XREF-FORM throw then
      else key s" /BitsPerComponent" STR:= if c INTEGER 8 <> if E-XREF-FORM throw then
      else c c TEXT VALUE-REST then then then then
   repeat drop array if c s" ]" EXPECT then ;
: RANGES ( ^CURSOR:cursor ^directory -- )
   {: c:^ d:^ :} c s" [" EXPECT
   begin c TEXT dup s" ]" STR:= 0= while UNSIGNED d DIRECTORY-RANGES @ VEC:PUSH ! repeat drop
   d DIRECTORY-RANGES @ VEC:COUNT dup 0= swap 2 mod 0<> or if E-SYNTAX throw then ;
: WIDTHS ( ^CURSOR:cursor ^directory -- )
   {: c:^ d:^ :} d DIRECTORY-WIDTHS @ if E-SYNTAX throw then
   c s" [" EXPECT c INTEGER d DIRECTORY-W0 ! c INTEGER d DIRECTORY-W1 ! c INTEGER d DIRECTORY-W2 ! c s" ]" EXPECT
   true d DIRECTORY-WIDTHS ! ;
: FIELD-VALUE ( ^CURSOR:cursor ^directory str -- )
   {: c:^ d:^ key:str :}
   key s" /Encrypt" NAME= if c VALUE s" null" STR:= 0= if E-ENCRYPTED throw then exit then
   key s" /Root" NAME= if d DIRECTORY-ROOTED @ if E-SYNTAX throw then c REF d DIRECTORY-ROOT ! true d DIRECTORY-ROOTED ! exit then
   key s" /Size" NAME= if d DIRECTORY-TOTAL @ 0<> if E-SYNTAX throw then c INTEGER dup 1 < if E-SYNTAX throw then d DIRECTORY-TOTAL ! exit then
   key s" /Prev" NAME= if d DIRECTORY-PREVIOUS @ -1 <> if E-SYNTAX throw then c INTEGER d DIRECTORY-PREVIOUS ! exit then
   key s" /XRefStm" NAME= if d DIRECTORY-SUPPLEMENT @ -1 <> if E-SYNTAX throw then c INTEGER d DIRECTORY-SUPPLEMENT ! exit then
   key s" /W" NAME= if c d WIDTHS exit then
   key s" /Index" NAME= if d DIRECTORY-RANGES @ VEC:COUNT 0<> if E-SYNTAX throw then c d RANGES exit then
   key s" /Length" NAME= if d DIRECTORY-LENGTH @ -1 <> if E-SYNTAX throw then c INTEGER d DIRECTORY-LENGTH ! exit then
   key s" /Type" NAME= if c TEXT s" /XRef" NAME= d DIRECTORY-TYPED ! exit then
   key s" /Filter" NAME= if c d FILTER exit then
   key s" /DecodeParms" NAME= if c d PARAMS exit then
   c c TEXT VALUE-REST ;
: DICTIONARY ( ^CURSOR:cursor ^directory -- )
   {: c:^ d:^ :} c s" <<" EXPECT
   begin c KEY? while {: key:str :} c d key FIELD-VALUE
   repeat drop ;
: TRAILER ( ^index ^directory -- n )
   {: ix:^ d:^ :}
   d DIRECTORY-TOTAL @ 1 < if E-SYNTAX throw then
   d DIRECTORY-ROOTED @ if ix INDEX-ROOT @ PDF-REFERENCE:UNMAKE drop 0= if d DIRECTORY-ROOT @ ix INDEX-ROOT ! then then
   ix INDEX-SECTION @ 2 / 0= if d DIRECTORY-TOTAL @ ix INDEX-SIZE ! then
   d DIRECTORY-PREVIOUS @ ;
\ Stream rows are decoded into the same numeric index as classic rows.
\ /W widths describe integer fields, /Index the sparse row numbers.
STRUCTURE rows OPAQUE DERIVE addr
   FIELD directory ^directory
   FIELD index ^index
   FIELD next n
   FIELD remaining n
   FIELD range n
   FIELD width n
   FIELD stride n
   FIELD prior SPAN:span<u8>
;STRUCTURE
: RANGE-NEXT ( ^rows -- )
   {: r:^ :} r ROWS-DIRECTORY @ {: d:^ :} d DIRECTORY-RANGES @ {: ranges:^ :}
   r ROWS-RANGE @ {: at:n :}
   at ranges VEC:COUNT >= if 0 r ROWS-REMAINING ! exit then
   ranges at VEC:AT @ {: first:n :} ranges at 1+ VEC:AT @ {: count:n :}
   first d DIRECTORY-TOTAL @ > count d DIRECTORY-TOTAL @ first - > or count 0= or if E-SYNTAX throw then
   first r ROWS-NEXT ! count r ROWS-REMAINING ! at 2 + r ROWS-RANGE ! ;
: ROWS-NEW ( ^index ^directory ^ARENA:arena -- ^rows )
   {: ix:^ d:^ a:^ :}
   d DIRECTORY-TYPED @ d DIRECTORY-WIDTHS @ and 0= d DIRECTORY-LENGTH @ 0< or d DIRECTORY-TOTAL @ 1 < or if E-XREF-FORM throw then
   d DIRECTORY-W0 @ {: w0:n :} d DIRECTORY-W1 @ {: w1:n :} d DIRECTORY-W2 @ {: w2:n :}
   w0 8 > w1 8 > or w2 8 > or if E-XREF-FORM throw then
   w0 w1 + w2 + {: width:n :} width 0= if E-XREF-FORM throw then
   d DIRECTORY-PREDICTOR @ {: predictor:n :}
   predictor 1 <> if predictor 10 < predictor 15 > or d DIRECTORY-FLATE @ 0= or
      d DIRECTORY-COLUMNS @ width <> or if E-XREF-FORM throw then then
   d DIRECTORY-RANGES @ VEC:COUNT 0= if 0 d DIRECTORY-RANGES @ VEC:PUSH ! d DIRECTORY-TOTAL @ d DIRECTORY-RANGES @ VEC:PUSH ! then
   a ARENA:ALLOCATOR [type] rows ALLOC:NEW {: r:^ :}
   d r ROWS-DIRECTORY ! ix r ROWS-INDEX ! width r ROWS-WIDTH !
   width predictor 1 <> if 1+ then r ROWS-STRIDE !
   a width ARENA:ALLOC SPAN:MAKE r ROWS-PRIOR ! r RANGE-NEXT r ;
: PAETH ( n n n -- n )
   {: l:n u:n ul:n :} l u + ul - {: p:n :}
   p l - abs {: a:n :} p u - abs {: b:n :} p ul - abs {: c:n :}
   a b <= a c <= and if l else b c <= if u else ul then then ;
: FILTER-VALUE ( n n n n -- n )
   {: f:n l:n u:n ul:n :}
   f 0= if 0 exit then f 1 = if l exit then f 2 = if u exit then
   f 3 = if l u + 2 / exit then f 4 = if l u ul PAETH exit then E-SYNTAX throw ;
: PREDICT ( str ^rows -- str )
   {: s:str r:^ :} r ROWS-DIRECTORY @ DIRECTORY-PREDICTOR @ 1 = if s exit then
   s 0 AT {: f:n :} s 1 r ROWS-WIDTH @ STR:SLICE {: row:str :}
   r ROWS-PRIOR @ {: prior :}
   0 0 r ROWS-WIDTH @ 0 ?do {: l:n ul:n :}
      prior i SPAN:U8@ {: up:n :}
      row i AT f l up ul FILTER-VALUE + 255 and {: value:n :}
      value >U8 row STR:DATA i + c! value >U8 prior i SPAN:U8!
      value up
   loop 2drop row ;
: FIELD-N ( str n n -- n )
   {: row:str at:n width:n :}
   0 width 0 ?do {: value:n :}
      row at i + AT {: byte:n :}
      value 9223372036854775807 byte - 256 / > if E-XREF-FORM throw then
      value 256 * byte +
   loop ;
: STREAM-ROW ( str ^rows -- )
   {: s:str r:^ :} r ROWS-REMAINING @ 0= if E-SYNTAX throw then
   s r PREDICT {: row:str :} r ROWS-DIRECTORY @ {: d:^ :}
   d DIRECTORY-W0 @ {: w0:n :} d DIRECTORY-W1 @ {: w1:n :} d DIRECTORY-W2 @ {: w2:n :}
   w0 0= if 1 else row 0 w0 FIELD-N then {: kind:n :}
   row w0 w1 FIELD-N {: offset:n :} row w0 w1 + w2 FIELD-N {: gen:n :}
   kind 2 > if E-XREF-FORM throw then
   r ROWS-INDEX @ {: ix:^ :}
   kind 1 = offset ix INDEX-SOURCE @ STR:LEN >= and if E-REFERENCE throw then
   kind 2 <> gen 65535 > and if E-SYNTAX throw then
   ix INDEX-ENTRIES @ VEC:PUSH {: e:^ :}
   r ROWS-NEXT @ e ENTRY-NUMBER ! offset e ENTRY-OFFSET ! gen e ENTRY-GENERATION ! kind e ENTRY-KIND ! ix INDEX-SECTION @ e ENTRY-SECTION ! NULLABLE:NONE e ENTRY-DECODED !
   r ROWS-NEXT dup @ 1+ swap ! r ROWS-REMAINING dup @ 1- swap !
   r ROWS-REMAINING @ 0= if r RANGE-NEXT then ;
: COMPLETE-ROWS ( str ^rows -- n )
   {: s:str r:^ :} r ROWS-STRIDE @ {: width:n :}
   s STR:LEN width / {: count:n :}
   count 0 ?do i PAUSE-AT s i width * width STR:SLICE r STREAM-ROW loop count width * ;
: INFLATED-ROWS ( str ^rows ^ARENA:arena ^ZLIB:zstream -- )
   {: data:str r:^ a:^ z:^ :}
   a 8192 ARENA:ALLOC SPAN:MAKE {: buffer :}
   0 0 begin {: in:n tail:n :} TASK:PAUSE
      data STR:LEN in - 65536 min {: wanted:n :}
      data in wanted STR:SLICE {: part:str :}
      z part buffer tail SPAN:SKIP ZLIB:INFLATE-STEP {: used:n made:n done:bool :}
      buffer tail made + SPAN:TAKE SPAN:$ r COMPLETE-ROWS {: consumed:n :}
      tail made + consumed - {: rest:n :}
      rest 0<> if buffer consumed rest SPAN:SUB SPAN:$ buffer rest SPAN:TAKE SPAN:COPY then
      done if rest 0<> in used + data STR:LEN <> or if E-SYNTAX throw then exit then
      used made + 0= if E-SYNTAX throw then in used + rest
   again ;
: STREAM-DATA ( ^CURSOR:cursor n -- str )
   {: c:^ len:n :} c s" stream" EXPECT
   c CURSOR:NEXT dup 13 = if drop c CURSOR:NEXT then 10 <> if E-SYNTAX throw then
   c len CURSOR:TAKE c s" endstream" EXPECT c s" endobj" EXPECT ;
: STREAM-XREF ( ^CURSOR:cursor ^index ^directory ^ARENA:arena -- )
   {: c:^ ix:^ d:^ a:^ :}
   c INTEGER drop c INTEGER 65535 > if E-SYNTAX throw then c s" obj" EXPECT
   c d DICTIONARY ix d a ROWS-NEW {: r:^ :} c d DIRECTORY-LENGTH @ STREAM-DATA {: data:str :}
   d DIRECTORY-FLATE @ if data r a [: INFLATED-ROWS ;] ZLIB:WITH-INFLATE-FRAMED
   else data r COMPLETE-ROWS data STR:LEN <> if E-SYNTAX throw then then
   r ROWS-REMAINING @ 0<> if E-SYNTAX throw then ;
\ Hybrid files take their table as the main section. Its supplemental
\ stream outranks any duplicate in the table, and both outrank /Prev.
\ A supplemental /Prev is ambiguous across implementations; refuse it.
\ Prev may point forward: a linearized file's newest section stands first.
\ A cycle comes back to the section kept last, the 1st, 2nd, 4th, 8th...
: SECTIONS-IN ( ^CURSOR:cursor ^index n ^ARENA:arena -- )
   {: c:^ ix:^ latest:n scratch:^ :}
   0 ix INDEX-SECTION ! latest latest begin over 0 >= while {: offset:n kept:n :} TASK:PAUSE
      ix INDEX-SECTION @ {: section:n :}
      section 2 / {: before:n :} before before 1+ and 0= if offset else kept then {: kept:n :}
      c offset CURSOR:SEEK c TEXT s" xref" STR:= {: classic:bool :} c offset CURSOR:SEEK
      scratch NEW-DIRECTORY {: d:^ :}
      classic if section 1+ ix INDEX-SECTION ! c ix TABLE c d DICTIONARY
      else c ix d scratch STREAM-XREF then
      ix d TRAILER {: prev:n :}
      d DIRECTORY-SUPPLEMENT @ {: supplement:n :}
      supplement -1 <> if
         classic 0= supplement offset = or if E-XREF-FORM throw then
         section ix INDEX-SECTION ! c supplement CURSOR:SEEK
         scratch NEW-DIRECTORY {: extra:^ :} c ix extra scratch STREAM-XREF
         extra DIRECTORY-PREVIOUS @ -1 <> extra DIRECTORY-SUPPLEMENT @ -1 <> or
         extra DIRECTORY-TOTAL @ d DIRECTORY-TOTAL @ <> or if E-XREF-FORM throw then
      then
      prev kept = if E-XREF-FORM throw then
      scratch ARENA:RESET section 2 + ix INDEX-SECTION ! prev kept
   repeat 2drop ;
: SECTIONS ( ^CURSOR:cursor ^index n -- )
   {: c:^ ix:^ latest:n :} ARENA:NEW {: scratch:^ :}
   [: c ix latest scratch SECTIONS-IN ;] [: scratch ARENA:RELEASE ;] finally ;

public
\ Read the cross-reference index, of tables, streams or both, including
\ previous revisions. Its immutable source must outlive the caller's arena.
: INDEX ( str ^ARENA:arena -- ^index )
   {: s:str a:^ :}
   a ARENA:ALLOCATOR [type] index ALLOC:NEW {: ix:^ :}
   s ix INDEX-SOURCE ! a ix INDEX-ARENA !
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW ix INDEX-ENTRIES !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   s c CURSOR:INIT c ix s TAIL-OFFSET SECTIONS ix a ORDER
   ix INDEX-SIZE @ 1 < if E-SYNTAX throw then
   ix INDEX-ENTRIES @ VEC:COUNT 0 ?do i PAUSE-AT ix i INDEX-ROW ENTRY-NUMBER @ ix INDEX-SIZE @ >= if E-SYNTAX throw then loop
   ix INDEX-ROOT @ PDF-REFERENCE:UNMAKE {: number:n generation:n :}
   ix number LOOKUP {: e:^ :}
   e ENTRY-KIND @ 0= if E-REFERENCE throw then
   e ENTRY-KIND @ 2 = if generation 0<> if E-REFERENCE throw then
   else e ENTRY-GENERATION @ generation <> if E-REFERENCE throw then then ix ;
: ROOT ( ^index -- reference ) INDEX-ROOT @ ;
private
: ENTRY-OF ( ^index reference -- ^entry )
   {: ix:^ ref:reference :} ref PDF-REFERENCE:UNMAKE {: num:n gen:n :}
   ix num LOOKUP {: e:^ :}
   e ENTRY-KIND @ 0= if E-REFERENCE throw then
   e ENTRY-KIND @ 2 = if gen 0<> if E-REFERENCE throw then
   else e ENTRY-GENERATION @ gen <> if E-REFERENCE throw then then e ;
public
\ A live object is either at a file offset (index 0, false) or in an
\ object stream (stream object number, ordinal in that stream, true).
: LOCATION ( ^index reference -- n n bool )
   ENTRY-OF {: e:^ :} e ENTRY-OFFSET @ e ENTRY-KIND @ 2 = if e ENTRY-GENERATION @ true else 0 false then ;
private
: RAW-OBJECT ( ^index ^entry ^CURSOR:cursor -- )
   {: ix:^ e:^ c:^ :}
   e ENTRY-KIND @ 1 <> if E-REFERENCE throw then
   ix INDEX-SOURCE @ c CURSOR:INIT c e ENTRY-OFFSET @ CURSOR:SEEK
   c INTEGER e ENTRY-NUMBER @ <> c INTEGER e ENTRY-GENERATION @ <> or if E-REFERENCE throw then
   c s" obj" EXPECT ;
: DECODE-TO ( fd str -- )
   {: file:fd data:str :} data [: TASK:PAUSE file swap FD:WRITE-FULL ;] ZLIB:INFLATE-FRAMED-EACH drop ;
: DECODING ( str ^ARENA:arena -- str )
   {: data:str a:^ :} a [: data DECODE-TO ;] SPOOL:MAP ;
: OBJECT-SLOTS ( str n n ^ARENA:arena ^ARENA:arena -- ^object-stream )
   {: data:str count:n first:n a:^ scratch:^ :}
   first 0< first data STR:LEN >= or count 1 < or if E-SYNTAX throw then
   count first 2 / > if E-SYNTAX throw then
   a ARENA:ALLOCATOR [type] object-stream ALLOC:NEW {: stream:^ :}
   a ARENA:ALLOCATOR count [type] object-slot VEC:NEW-N stream OBJECT-STREAM-SLOTS !
   data first data STR:LEN first - STR:SLICE stream OBJECT-STREAM-DATA !
   scratch ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :} data 0 first STR:SLICE c CURSOR:INIT
   -1 count 0 ?do {: prior:n :}
      c INTEGER {: num:n :} c INTEGER {: offset:n :}
      num 0= offset prior <= or offset stream OBJECT-STREAM-DATA @ STR:LEN >= or if E-SYNTAX throw then
      i 0= offset 0<> and if E-SYNTAX throw then
      stream OBJECT-STREAM-SLOTS @ i VEC:AT {: row:^ :}
      num row OBJECT-SLOT-NUMBER ! offset row OBJECT-SLOT-OFFSET ! offset
   loop drop
   c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then stream ;
: REF-VALUE ( str ^CURSOR:cursor -- reference )
   {: raw:str c:^ :} raw c CURSOR:INIT c REF {: ref:reference :}
   c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then ref ;
: REF? ( ^CURSOR:cursor -- bool )
   {: c:^ :} c CURSOR:POSITION {: at:n :}
   c LAYOUT c CURSOR:PEEK dup 48 < swap 57 > or if c at CURSOR:SEEK false exit then
   c TEXT DIGITS? if c TEXT DIGITS? if c TEXT s" R" STR:= else false then else false then
   c at CURSOR:SEEK ;
\ RAW is a value's exact spelling, empty when absent. One that does not end in
\ R is direct, and a long array is not read twice.
: DIRECT? ( str -- bool )
   {: raw:str :} raw STR:LEN 0= if true exit then raw raw STR:LEN 1- AT 82 <> ;
: CURSOR-IN ( ^ARENA:arena -- ^CURSOR:cursor ) ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW ;
STRUCTURE stream-fields OPAQUE DERIVE addr
   FIELD length str
   FIELD filter str
   FIELD parms str
;STRUCTURE
: ONCE! ( str ^str -- )
   {: value:str slot:^ :} slot @ STR:LEN 0<> if E-SYNTAX throw then value slot ! ;
: STREAM-FIELD ( str str ^stream-fields -- )
   {: key:str value:str f:^ :}
   key s" /Length" NAME= if value f STREAM-FIELDS-LENGTH ONCE! exit then
   key s" /Filter" NAME= if value f STREAM-FIELDS-FILTER ONCE! exit then
   key s" /DecodeParms" NAME= if value f STREAM-FIELDS-PARMS ONCE! then ;
STRUCTURE object-stream-fields OPAQUE DERIVE addr
   FIELD stream stream-fields
   FIELD kind str
   FIELD count str
   FIELD first str
;STRUCTURE
: OBJECT-STREAM-FIELD ( str str ^object-stream-fields -- )
   {: key:str value:str f:^ :}
   key s" /Type" NAME= if value f OBJECT-STREAM-FIELDS-KIND ONCE! exit then
   key s" /N" NAME= if value f OBJECT-STREAM-FIELDS-COUNT ONCE! exit then
   key s" /First" NAME= if value f OBJECT-STREAM-FIELDS-FIRST ONCE! exit then
   key s" /Encrypt" NAME= if value s" null" STR:= 0= if E-ENCRYPTED throw then exit then
   key value f OBJECT-STREAM-FIELDS-STREAM STREAM-FIELD ;
\ A value of an object stream's own dictionary. A reference there names no
\ object in an object stream (ISO 32000-1, 7.5.7), which could be this one.
: RAW-RESOLVED ( ^index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw DIRECT? if raw exit then
   raw c CURSOR:INIT c REF? 0= if raw exit then
   ix ix raw c REF-VALUE ENTRY-OF c RAW-OBJECT
   c REF? if E-REFERENCE throw then c VALUE ;
\ A filter or its parameters, alone or in an array of one.
: SOLE-VALUE ( ^index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} ix raw c RAW-RESOLVED {: value:str :}
   value 0 PEEK-AT 91 <> if value exit then
   value c CURSOR:INIT c s" [" EXPECT c VALUE {: only:str :} c s" ]" EXPECT
   ix only c RAW-RESOLVED ;
: FLATE? ( ^index str ^CURSOR:cursor -- bool )
   SOLE-VALUE {: name:str :} name STR:LEN 0= if false exit then
   name s" /FlateDecode" NAME= 0= if E-XREF-FORM throw then true ;
: OBJECT-STREAM-PARM ( str str ^index ^CURSOR:cursor -- )
   {: key:str value:str ix:^ c:^ :} key s" /Predictor" NAME= 0= if exit then
   ix value c RAW-RESOLVED UNSIGNED 1 <> if E-XREF-FORM throw then ;
: OBJECT-STREAM-PARMS ( ^index str ^CURSOR:cursor ^CURSOR:cursor -- )
   {: ix:^ raw:str c:^ value:^ :} ix raw value SOLE-VALUE {: dict:str :}
   dict STR:LEN 0= dict s" null" STR:= or if exit then
   dict c CURSOR:INIT c [: ix value OBJECT-STREAM-PARM ;] DICT-EACH ;
: STREAM-IN ( ^index ^entry ^ARENA:arena ^ARENA:arena -- ^object-stream )
   {: ix:^ e:^ a:^ scratch:^ :}
   scratch CURSOR-IN {: c:^ :} scratch CURSOR-IN {: value:^ :}
   scratch ARENA:ALLOCATOR [type] object-stream-fields ALLOC:NEW {: f:^ :}
   ix e c RAW-OBJECT c [: f OBJECT-STREAM-FIELD ;] DICT-EACH
   ix f OBJECT-STREAM-FIELDS-KIND @ value RAW-RESOLVED s" /ObjStm" NAME= 0= if E-XREF-FORM throw then
   f OBJECT-STREAM-FIELDS-STREAM {: s:^ :}
   c ix s STREAM-FIELDS-LENGTH @ value RAW-RESOLVED UNSIGNED STREAM-DATA {: raw:str :}
   ix s STREAM-FIELDS-PARMS @ c value OBJECT-STREAM-PARMS
   ix s STREAM-FIELDS-FILTER @ value FLATE? if raw a DECODING else raw then
   ix f OBJECT-STREAM-FIELDS-COUNT @ value RAW-RESOLVED UNSIGNED
   ix f OBJECT-STREAM-FIELDS-FIRST @ value RAW-RESOLVED UNSIGNED a scratch OBJECT-SLOTS ;
: READ-OBJECT-STREAM ( ^index ^entry ^ARENA:arena -- ^object-stream )
   {: ix:^ e:^ a:^ :} ARENA:NEW {: scratch:^ :}
   [: ix e a scratch STREAM-IN ;] [: scratch ARENA:RELEASE ;] finally ;
: STORED ( ^index n -- ^object-stream )
   {: ix:^ number:n :}
   ix number LOOKUP {: e:^ :}
   e ENTRY-DECODED @ MATCH nullable
      some OF ENDOF
      none OF
         ix INDEX-ARENA @ {: a:^ :} a ARENA:MARK {: mark:n :}
         [: ix e a READ-OBJECT-STREAM dup NULLABLE:SOME e ENTRY-DECODED ! ;]
         [: e ENTRY-DECODED @ NULLABLE:NONE = if a mark ARENA:CUT then ;] finally
      ENDOF
   ;MATCH ;
: COMPRESSED-OBJECT ( ^index ^entry ^CURSOR:cursor -- )
   {: ix:^ e:^ c:^ :}
   ix e ENTRY-OFFSET @ STORED {: stream:^ :}
   stream OBJECT-STREAM-SLOTS @ {: slots:^ :}
   e ENTRY-GENERATION @ {: ordinal:n :} ordinal slots VEC:COUNT >= if E-REFERENCE throw then
   slots ordinal VEC:AT {: row:^ :}
   row OBJECT-SLOT-NUMBER @ e ENTRY-NUMBER @ <> if E-REFERENCE throw then
   row OBJECT-SLOT-OFFSET @ {: at:n :}
   stream OBJECT-STREAM-DATA @ {: bytes:str :}
   ordinal 1+ slots VEC:COUNT < if slots ordinal 1+ VEC:AT OBJECT-SLOT-OFFSET @
   else bytes STR:LEN then {: end:n :}
   bytes at end at - STR:SLICE c CURSOR:INIT ;

public
\ Borrow an ordinary object body. Compressed objects borrow only their
\ exact extent in a once-decoded object stream; they have no endobj.
\ Cache and backing mappings belong to the index's arena, not the cursor.
: OBJECT ( ^index reference ^CURSOR:cursor -- )
   {: ix:^ ref:reference c:^ :} ix ref ENTRY-OF {: e:^ :}
   e ENTRY-KIND @ 2 = if ix e c COMPRESSED-OBJECT else ix e c RAW-OBJECT then ;
public
\ Borrowed page metadata. Inheritable values name the exact source object
\ value; equal inherited resources share the same immutable span. An
\ absent contents or rotate is empty (blank page or default zero).
STRUCTURE page DERIVE addr
   FIELD ref reference
   FIELD ordinal n
   FIELD first n
   FIELD resources str
   FIELD media-box str
   FIELD crop-box str
   FIELD rotate str
   FIELD contents str
;STRUCTURE
private
STRUCTURE page-frame DERIVE addr
   FIELD view page
   FIELD parent reference
   FIELD parent-set bool
   FIELD kind n
   FIELD kids str
   FIELD next n
   FIELD count n
   FIELD start n
;STRUCTURE
: REF= ( reference reference -- bool )
   PDF-REFERENCE:UNMAKE {: b:n bg:n :} PDF-REFERENCE:UNMAKE {: a:n ag:n :} a b = ag bg = and ;
public
\ Open either a direct value or the indirect reference it names. The
\ cursor borrows its immutable source; no new object tree is made. An
\ object that is itself a reference is an error, so no cycle is followed.
: RESOLVE ( ^index str ^CURSOR:cursor -- )
   {: ix:^ raw:str c:^ :} raw c CURSOR:INIT
   c REF? 0= if exit then
   ix raw c REF-VALUE c OBJECT c REF? if E-REFERENCE throw then ;
: REF-OF ( str ^CURSOR:cursor -- reference ) REF-VALUE ;
\ Return a top-level dictionary member by its PDF name. Direct and
\ indirect dictionaries share the same immutable object view.
: MEMBER ( ^index str str ^CURSOR:cursor -- str )
   {: ix:^ raw:str key:str c:^ :}
   raw STR:LEN 0= if s" " exit then ix raw c RESOLVE
   c TEXT s" <<" STR:= 0= if E-SYNTAX throw then
   s" " begin {: found:str :} c TEXT {: name:str :}
      name s" >>" STR:= if found exit then
      name STR:LEN 0= if E-SYNTAX throw then
      c VALUE {: value:str :}
      name key NAME= if found STR:LEN 0<> if E-SYNTAX throw then value else found then
   again ;

private
\ The value a dictionary member stands for; an absent one stays empty.
: RESOLVED ( ^index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw DIRECT? if raw exit then
   ix raw c RESOLVE c VALUE ;
: ABSENT? ( str -- bool ) dup STR:LEN 0= swap s" null" STR:= or ;
: FORM-MEMBER! ( str ^str -- )
   {: value:str slot:^ :} slot @ STR:LEN 0<> if E-SYNTAX throw then value slot ! ;
: FORM-DEFAULT ( str str ^form-defaults -- )
   {: key:str value:str f:^ :}
   key s" /DA" NAME= if value f FORM-DEFAULTS-DA FORM-MEMBER! exit then
   key s" /DR" NAME= if value f FORM-DEFAULTS-DR FORM-MEMBER! exit then
   key s" /Q" NAME= if value f FORM-DEFAULTS-ALIGNMENT FORM-MEMBER! exit then
   key s" /XFA" NAME= if value f FORM-DEFAULTS-XFA FORM-MEMBER! exit then
   key s" /NeedAppearances" NAME= if value f FORM-DEFAULTS-NEEDS FORM-MEMBER! then ;
: APPEARANCE-POLICY ( ^index ^CURSOR:cursor -- n )
   {: ix:^ c:^ :}
   ix ix ix ROOT c OBJECT c VALUE s" /AcroForm" c MEMBER
   ix swap c RESOLVED {: form:str :}
   form ABSENT? if 1 exit then
   ix INDEX-ARENA @ ARENA:ALLOCATOR [type] form-defaults ALLOC:NEW {: f:^ :}
   form c CURSOR:INIT c [: f FORM-DEFAULT ;] DICT-EACH
   ix f FORM-DEFAULTS-XFA @ c RESOLVED ABSENT? 0= if -1 exit then
   ix f FORM-DEFAULTS-NEEDS @ c RESOLVED {: need:str :}
   need ABSENT? need s" false" STR:= or if f ix INDEX-FORM-DEFAULTS ! 1 exit then
   need s" true" STR:= if 2 exit then -1 ;
public
\ The AcroForm is document-wide, and its Fields array can be large. The
\ zeroed index owns an unread, authored (1), regeneration (2), or unsupported (-1) decision.
\ Only an actual visible widget needs this immutable document property.
: APPEARANCES ( ^index ^CURSOR:cursor -- n )
   {: ix:^ c:^ :} ix INDEX-AUTHORED-APPEARANCES @ dup 0= if drop
      ix c APPEARANCE-POLICY dup ix INDEX-AUTHORED-APPEARANCES ! then ;
: AUTHORED-APPEARANCES? ( ^index ^CURSOR:cursor -- bool ) APPEARANCES 1 = ;
\ The inherited form defaults, in their original PDF spelling.
: ACROFORM-DEFAULTS ( ^index ^CURSOR:cursor -- str str str )
   {: ix:^ c:^ :} ix c AUTHORED-APPEARANCES? 0= if E-STREAM-FORM throw then
   ix INDEX-FORM-DEFAULTS @ dup NULL-PTR = if drop s" " s" " s" " exit then
   {: f:^ :} f FORM-DEFAULTS-DA @ f FORM-DEFAULTS-DR @ f FORM-DEFAULTS-ALIGNMENT @ ;
\ The next element of the array the cursor is in, as the value it stands for,
\ or ] at the array's end. A reference is followed as RESOLVE follows it, and
\ the cursor then stands after it in the array.
: ELEMENT ( ^index ^CURSOR:cursor -- str )
   {: ix:^ c:^ :} c WHOLE {: s:str :}
   s c CURSOR:POSITION PAST-LAYOUT {: at:n :} s at PAST-INTEGER {: end:n :}
   end at = if c at CURSOR:SEEK c TEXT {: first:str :}
      first 0 PEEK-AT dup 91 = over 60 = or over 62 = or swap 0 < or if c first VALUE-FROM else first then exit
   then
   s end PAST-REF {: past:n :} s at past at - STR:SLICE {: raw:str :}
   past end = if raw else ix raw c RESOLVE c VALUE s c CURSOR:INIT then
   c past CURSOR:SEEK ;
private
\ A value that is null, or refers to it, leaves what the page inherits.
: INHERITABLE! ( ^index str ^CURSOR:cursor ^str -- )
   {: ix:^ value:str c:^ slot:^ :}
   ix value c RESOLVE c TEXT s" null" STR:= 0= if value slot ! then ;
STRUCTURE catalog OPAQUE DERIVE addr
   FIELD pages reference
   FIELD typed bool
;STRUCTURE
: CATALOG-FIELD ( str str ^index ^catalog ^CURSOR:cursor -- )
   {: key:str value:str ix:^ cat:^ c:^ :}
   key s" /Type" NAME= if cat CATALOG-TYPED @ if E-SYNTAX throw then
      ix value c RESOLVED s" /Catalog" NAME= 0= if E-SYNTAX throw then true cat CATALOG-TYPED ! exit then
   key s" /Pages" NAME= if cat CATALOG-PAGES @ PDF-REFERENCE:UNMAKE drop 0<> if E-SYNTAX throw then
      value c REF-VALUE cat CATALOG-PAGES ! then ;
: PAGE-ROOT ( ^index ^CURSOR:cursor ^CURSOR:cursor ^ARENA:arena -- reference )
   {: ix:^ c:^ value:^ a:^ :}
   a ARENA:ALLOCATOR [type] catalog ALLOC:NEW {: cat:^ :}
   ix ix ROOT c OBJECT c [: ix cat value CATALOG-FIELD ;] DICT-EACH
   cat CATALOG-PAGES @ PDF-REFERENCE:UNMAKE drop 0= cat CATALOG-TYPED @ 0= or if E-SYNTAX throw then
   cat CATALOG-PAGES @ ;
: PAGE-FIELD ( str str ^index ^page-frame ^CURSOR:cursor -- )
   {: key:str value:str ix:^ f:^ c:^ :} f PAGE-FRAME-VIEW {: p:^ :}
   key s" /Type" NAME= if
      f PAGE-FRAME-KIND @ 0<> if E-SYNTAX throw then
      ix value c RESOLVED {: kind:str :}
      kind s" /Page" NAME= if 1 else kind s" /Pages" NAME= if 2 else E-SYNTAX throw then then f PAGE-FRAME-KIND ! exit then
   key s" /Parent" NAME= if f PAGE-FRAME-PARENT-SET @ if E-SYNTAX throw then
      value c REF-VALUE f PAGE-FRAME-PARENT ! true f PAGE-FRAME-PARENT-SET ! exit then
   key s" /Kids" NAME= if f PAGE-FRAME-KIDS @ STR:LEN 0<> if E-SYNTAX throw then
      ix value c RESOLVED f PAGE-FRAME-KIDS ! exit then
   key s" /Count" NAME= if f PAGE-FRAME-COUNT @ -1 <> if E-SYNTAX throw then
      ix value c RESOLVED UNSIGNED f PAGE-FRAME-COUNT ! exit then
   value s" null" STR:= if exit then
   key s" /Resources" NAME= if ix value c p PDF-PAGE:RESOURCES INHERITABLE! exit then
   key s" /MediaBox" NAME= if ix value c p PDF-PAGE:MEDIA-BOX INHERITABLE! exit then
   key s" /CropBox" NAME= if ix value c p PDF-PAGE:CROP-BOX INHERITABLE! exit then
   key s" /Rotate" NAME= if ix value c p PDF-PAGE:ROTATE INHERITABLE! exit then
   key s" /Contents" NAME= if value p PDF-PAGE:CONTENTS ! exit then ;
\ Zero is unseen; the all-ones value is an internal Pages node; every
\ other value is the first ordinal of a Page. Choose the narrowest width
\ that holds the declared count, without an arbitrary maximum page count.
: FIRST-WIDTH ( n -- n )
   dup $FFFF < if drop 2 exit then $FFFFFFFF < if 4 else 8 then ;
: INTERNAL ( n -- n ) case 2 of $FFFF endof 4 of $FFFFFFFF endof -1 swap endcase ;
: FIRST-SLOT ( ^index reference ^u8 n -- ^u8 )
   {: ix:^ ref:reference data:^ width:n :}
   ref PDF-REFERENCE:UNMAKE drop ix swap ENTRY-INDEX width * data + ;
: FIRST@ ( ^u8 n -- n )
   {: slot:^ width:n :} width 2 = if slot LE:U16@ exit then width 4 = if slot LE:U32@ exit then slot LE:U64@ ;
: FIRST! ( n ^u8 n -- )
   {: value:n slot:^ width:n :} width 2 = if value slot LE:U16! exit then width 4 = if value slot LE:U32! exit then value slot LE:U64! ;
: LOAD-NODE ( ^index reference reference page n ^page-frame ^CURSOR:cursor ^CURSOR:cursor -- )
   {: ix:^ ref:reference parent:reference inherited:page total:n f:^ c:^ value:^ :}
   inherited f PAGE-FRAME-VIEW ! f PAGE-FRAME-VIEW {: p:^ :}
   ref p PDF-PAGE:REF ! s" " p PDF-PAGE:CONTENTS !
   0 f PAGE-FRAME-KIND ! false f PAGE-FRAME-PARENT-SET ! -1 f PAGE-FRAME-COUNT !
   s" " f PAGE-FRAME-KIDS ! total f PAGE-FRAME-START !
   ix ref c OBJECT c [: ix f value PAGE-FIELD ;] DICT-EACH
   parent PDF-REFERENCE:UNMAKE drop 0= if f PAGE-FRAME-PARENT-SET @ if E-REFERENCE throw then
   else f PAGE-FRAME-PARENT-SET @ 0= if E-REFERENCE throw then
      f PAGE-FRAME-PARENT @ parent REF= 0= if E-REFERENCE throw then then
   f PAGE-FRAME-KIND @ 1 = if
      f PAGE-FRAME-KIDS @ STR:LEN 0<> if E-SYNTAX throw then
      p PDF-PAGE:MEDIA-BOX @ STR:LEN 0= if E-SYNTAX throw then
      p PDF-PAGE:CROP-BOX @ STR:LEN 0= if p PDF-PAGE:MEDIA-BOX @ p PDF-PAGE:CROP-BOX ! then exit then
   f PAGE-FRAME-KIND @ 2 <> f PAGE-FRAME-COUNT @ 0< or if E-SYNTAX throw then
   f PAGE-FRAME-KIDS @ c CURSOR:INIT c s" [" EXPECT c CURSOR:POSITION f PAGE-FRAME-NEXT ! ;
: EMPTY-PAGE ( -- page )
   0 0 PDF-REFERENCE:MAKE 0 0 s" " s" " s" " s" " s" " PDF-PAGE:MAKE ;
: DECLARED-IN ( ^index ^ARENA:arena -- n )
   {: ix:^ a:^ :} a CURSOR-IN {: c:^ :} a CURSOR-IN {: value:^ :}
   ix c value a PAGE-ROOT {: root:reference :}
   a ARENA:ALLOCATOR [type] page-frame ALLOC:NEW {: f:^ :}
   ix root 0 0 PDF-REFERENCE:MAKE EMPTY-PAGE 0 f c value LOAD-NODE
   f PAGE-FRAME-KIND @ 2 <> if E-SYNTAX throw then f PAGE-FRAME-COUNT @ ;
public
\ The root's declared Count, a header hint only. PAGES-EACH checks the
\ actual tree and count before its caller may commit output.
: DECLARED-PAGES ( ^index -- n )
   {: ix:^ :} ARENA:NEW {: a:^ :}
   [: ix a DECLARED-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: STACK-LAST ( ^VEC:vector<page-frame> -- ^page-frame ) dup VEC:COUNT 1- VEC:AT ;
: PAGES-IN ( ^index [ ^page -- ] ^ARENA:arena -- n )
   {: ix:^ sink a:^ :}
   a CURSOR-IN {: c:^ :} a CURSOR-IN {: value:^ :}
   a ARENA:ALLOCATOR 0 [type] page-frame VEC:NEW {: stack:^ :}
   ix c value a PAGE-ROOT {: root:reference :}
   ix root 0 0 PDF-REFERENCE:MAKE EMPTY-PAGE 0 stack VEC:PUSH c value LOAD-NODE
   stack STACK-LAST PAGE-FRAME-KIND @ 2 <> if E-SYNTAX throw then
   stack STACK-LAST PAGE-FRAME-COUNT @ {: declared:n :}
   declared FIRST-WIDTH {: width:n :} width INTERNAL {: internal:n :}
   ix INDEX-ENTRIES @ VEC:COUNT {: entries:n :}
   entries 9223372036854775807 width / > if E-SYNTAX throw then
   a entries width * ARENA:ALLOC drop {: firsts:^ :}
   0 >U8 firsts entries width * SPAN:MAKE SPAN:FILL
   internal ix root firsts width FIRST-SLOT width FIRST!
   0 begin stack VEC:COUNT 0<> while {: total:n :}
      stack STACK-LAST {: f:^ :}
      f PAGE-FRAME-KIND @ 1 = if
         total 1+ f PAGE-FRAME-VIEW PDF-PAGE:ORDINAL ! f PAGE-FRAME-VIEW sink execute
         stack stack VEC:COUNT 1- VEC:RESIZE-N total 1+
      else
         f PAGE-FRAME-KIDS @ c CURSOR:INIT c f PAGE-FRAME-NEXT @ CURSOR:SEEK
         c LAYOUT c CURSOR:PEEK 93 = if
            c CURSOR:NEXT drop c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then
            total f PAGE-FRAME-START @ - f PAGE-FRAME-COUNT @ <> if E-SYNTAX throw then
            stack stack VEC:COUNT 1- VEC:RESIZE-N total
         else
            0 TASK:HALT-UNWIND c REF {: child:reference :} c CURSOR:POSITION f PAGE-FRAME-NEXT !
            ix child firsts width FIRST-SLOT {: slot:^ :}
            slot width FIRST@ {: prior:n :}
            prior internal = if E-REFERENCE throw then
            f PAGE-FRAME-VIEW @ {: inherited:page :}
            f PAGE-FRAME-VIEW PDF-PAGE:REF @ {: parent:reference :}
            ix child parent inherited total stack VEC:PUSH c value LOAD-NODE
            stack STACK-LAST {: child-frame:^ :}
            child-frame PAGE-FRAME-KIND @ 1 = if
               total declared >= if E-SYNTAX throw then
               prior 0= if total 1+ dup slot width FIRST! else prior then
               child-frame PAGE-FRAME-VIEW PDF-PAGE:FIRST !
            else prior 0<> if E-REFERENCE throw then internal slot width FIRST! then total
         then
      then
   repeat ;
public
\ Iterative ordered traversal with inherited values and one callback per
\ leaf occurrence; a repeated leaf under the same parent has its original
\ ordinal in FIRST. The lent page record is reused; its spans live with the index.
\ Malformed links/counts throw, so a caller commits output only after
\ completion. Scratch is a depth stack and one compact ordinal/state slot
\ per index entry, normally two bytes, with no string keys or hashing.
: PAGES-EACH ( ^index [ ^page -- ] -- n )
   {: ix:^ sink :} ARENA:NEW {: a:^ :}
   [: ix sink a PAGES-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: STREAM-LENGTH ( ^index str ^CURSOR:cursor -- n )
   {: ix:^ raw:str c:^ :}
   raw DIGITS? if raw UNSIGNED exit then
   raw c REF-VALUE {: ref:reference :}
   ix ref c OBJECT c INTEGER {: len:n :}
   ix ref ENTRY-OF ENTRY-KIND @ 1 = if c s" endobj" EXPECT
   else c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then then len ;
: FILTER-ID ( str -- n )
   {: name:str :}
   name s" /FlateDecode" NAME= if 1 exit then
   name s" /ASCIIHexDecode" NAME= if 2 exit then
   name s" /ASCII85Decode" NAME= if 3 exit then
   name s" /RunLengthDecode" NAME= if 4 exit then
   name s" /LZWDecode" NAME= if 5 exit then E-STREAM-FORM throw ;
: CODEC? ( n -- bool ) dup 1 = swap 5 = or ;
: STREAM-FILTER ( ^index str ^CURSOR:cursor -- n n )
   {: ix:^ raw:str c:^ :}
   raw STR:LEN 0= raw s" null" STR:= or if 0 0 exit then
   raw c CURSOR:INIT c TEXT {: first:str :}
   first s" [" STR:= if ix c ELEMENT FILTER-ID {: kind:n :}
      ix c ELEMENT {: next:str :}
      next s" ]" STR:= if kind CODEC? if 0 kind else kind 0 then
      else next FILTER-ID {: codec:n :}
         kind CODEC? codec CODEC? 0= or if E-STREAM-FORM throw then
         c s" ]" EXPECT kind codec then
   else first FILTER-ID dup CODEC? if 0 swap else 0 then then
   c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then ;
: DECODE-PARM ( str str ^index n ^n ^CURSOR:cursor -- )
   {: key:str value:str ix:^ codec:n early:^ c:^ :}
   key s" /Predictor" NAME= if ix value c RESOLVED UNSIGNED 1 <> if E-STREAM-FORM throw then exit then
   key s" /EarlyChange" NAME= if
      codec 5 <> if E-STREAM-FORM throw then
      ix value c RESOLVED UNSIGNED dup 1 > if E-SYNTAX throw then early ! then ;
\ Leaves the cursor at the codec's own dictionary of parameters, if it has one.
: CODEC-PARMS? ( ^index str ^CURSOR:cursor n n -- bool )
   {: ix:^ raw:str c:^ armor:n codec:n :}
   raw STR:LEN 0= raw s" null" STR:= or if false exit then
   raw c CURSOR:INIT c TEXT s" [" STR:= 0= if
      armor 0<> if E-STREAM-FORM throw then c 0 CURSOR:SEEK true exit then
   armor 0<> if ix c ELEMENT s" null" STR:= 0= if E-SYNTAX throw then then
   codec 0<> armor 0= or if ix c ELEMENT else s" null" then {: dict:str :}
   dict s" null" STR:= 0= {: given:bool :} given codec 0= and if E-STREAM-FORM throw then
   c s" ]" EXPECT c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then
   given if dict c CURSOR:INIT then given ;
: STREAM-PARMS ( ^index str ^CURSOR:cursor n n ^ARENA:arena -- n )
   {: ix:^ raw:str c:^ armor:n codec:n a:^ :}
   ix raw c armor codec CODEC-PARMS? 0= if 1 exit then
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: early:^ :} 1 early ! a CURSOR-IN {: value:^ :}
   c [: ix codec early value DECODE-PARM ;] DICT-EACH
   c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then early @ ;
: RAW-EACH ( str [ str -- ] -- n )
   {: raw:str sink :}
   0 begin dup raw STR:LEN < while {: at:n :} TASK:PAUSE
      raw STR:LEN at - 16384 min {: len:n :}
      raw at len STR:SLICE sink execute at len +
   repeat ;
public
: STREAM-SOURCE ( ^index reference ^ARENA:arena -- str str str )
   {: ix:^ ref:reference a:^ :}
   a CURSOR-IN {: c:^ :} a CURSOR-IN {: value:^ :}
   a ARENA:ALLOCATOR [type] stream-fields ALLOC:NEW {: f:^ :}
   ix ix ref ENTRY-OF c RAW-OBJECT
   c [: f STREAM-FIELD ;] DICT-EACH
   ix f STREAM-FIELDS-LENGTH @ value STREAM-LENGTH {: len:n :}
   c len STREAM-DATA
   ix f STREAM-FIELDS-FILTER @ value RESOLVED ix f STREAM-FIELDS-PARMS @ value RESOLVED ;
public
\ The exact encoded bytes, then the values of /Filter and /DecodeParms, empty
\ when absent; an element of either array may still be a reference. All borrow
\ from the index: no decoding or copy, even for image codecs not handled here.
: ENCODED-STREAM ( ^index reference -- str str str )
   {: ix:^ ref:reference :} ARENA:NEW {: a:^ :}
   [: ix ref a STREAM-SOURCE ;] [: a ARENA:RELEASE ;] finally ;
private
STRUCTURE armor-reader OPAQUE DERIVE addr
   FIELD raw str
   FIELD position n
   FIELD kind n
   FIELD done bool
   FIELD group ^u8
   FIELD pending ^u8
   FIELD available n
   FIELD pending-at n
;STRUCTURE
: ARMOR-NEW ( str n ^ARENA:arena -- ^armor-reader )
   {: raw:str kind:n a:^ :} a ARENA:ALLOCATOR [type] armor-reader ALLOC:NEW {: r:^ :}
   raw r ARMOR-READER-RAW ! kind r ARMOR-READER-KIND !
   a 5 ARENA:ALLOC drop r ARMOR-READER-GROUP ! a 128 ARENA:ALLOC drop r ARMOR-READER-PENDING ! r ;
: ARMOR-BYTE ( ^armor-reader -- n )
   {: r:^ :} r ARMOR-READER-POSITION @ {: at:n :} r ARMOR-READER-RAW @ {: raw:str :}
   at raw STR:LEN >= if E-SYNTAX throw then at 1+ r ARMOR-READER-POSITION !
   raw STR:DATA at + c@ ;
: ARMOR-NONSPACE ( ^armor-reader -- n )
   {: r:^ :} begin r ARMOR-BYTE dup SPACE? while drop repeat ;
: ARMOR-END ( ^armor-reader -- )
   {: r:^ :} r ARMOR-READER-RAW @ {: raw:str :}
   raw STR:LEN r ARMOR-READER-POSITION @ ?do raw STR:DATA i + c@ SPACE? 0= if E-SYNTAX throw then loop
   raw STR:LEN r ARMOR-READER-POSITION ! true r ARMOR-READER-DONE ! ;
: HEX-GROUP ( ^armor-reader -- n )
   {: r:^ :} r ARMOR-NONSPACE {: hi:n :}
   hi 62 = if r ARMOR-END 0 exit then hi HEX? 0= if E-SYNTAX throw then
   r ARMOR-NONSPACE {: lo:n :} hi HEX-VALUE 4 lshift
   lo 62 = if r ARMOR-END else lo HEX? 0= if E-SYNTAX throw then lo HEX-VALUE or then
   >U8 r ARMOR-READER-PENDING @ c! 1 ;
: B85-DECODE ( ^armor-reader n -- n )
   {: r:^ n:n :}
   [: r ARMOR-READER-GROUP @ n >str r ARMOR-READER-PENDING @ 4 SPAN:MAKE BASE85:DECODE ;] catch
   dup BASE85:E-FIRST <= over BASE85:E-LAST >= and if drop E-SYNTAX throw then dup 0<> if throw then drop ;
: B85-GROUP ( ^armor-reader -- n )
   {: r:^ :} 0 begin {: n:n :} r ARMOR-NONSPACE {: ch:n :}
      ch 126 = if r ARMOR-BYTE 62 <> if E-SYNTAX throw then r ARMOR-END
         n 0= if 0 exit then n 1 = if E-SYNTAX throw then
         r n B85-DECODE exit then
      ch 122 = if n 0<> if E-SYNTAX throw then
         0 >U8 r ARMOR-READER-PENDING @ 4 SPAN:MAKE SPAN:FILL 4 exit then
      ch 33 < ch 117 > or if E-SYNTAX throw then
      ch >U8 r ARMOR-READER-GROUP @ n + c!
      n 1+ dup 5 = if drop r 5 B85-DECODE exit then
   again ;
: RLE-GROUP ( ^armor-reader -- n )
   {: r:^ :} r ARMOR-BYTE {: count:n :}
   count 128 = if r ARMOR-READER-POSITION @ r ARMOR-READER-RAW @ STR:LEN <> if E-SYNTAX throw then
      true r ARMOR-READER-DONE ! 0 exit then
   count 128 < if count 1+ {: n:n :}
      n 0 ?do r ARMOR-BYTE >U8 r ARMOR-READER-PENDING @ i + c! loop n
   else 257 count - {: n:n :} r ARMOR-BYTE >U8 r ARMOR-READER-PENDING @ n SPAN:MAKE SPAN:FILL n then ;
: ARMOR-READY? ( ^armor-reader -- bool )
   {: r:^ :} r ARMOR-READER-PENDING-AT @ r ARMOR-READER-AVAILABLE @ < if true exit then
   r ARMOR-READER-DONE @ if false exit then
   r ARMOR-READER-KIND @ case
      2 of r HEX-GROUP endof 3 of r B85-GROUP endof 4 of r RLE-GROUP endof E-STREAM-FORM throw
   endcase dup r ARMOR-READER-AVAILABLE ! 0 r ARMOR-READER-PENDING-AT ! 0<> ;
: ARMOR-READ ( ^armor-reader str -- n )
   {: r:^ dst:str :} 0 begin dup dst STR:LEN < while {: made:n :}
      r ARMOR-READY? 0= if made exit then
      r ARMOR-READER-AVAILABLE @ r ARMOR-READER-PENDING-AT @ - dst STR:LEN made - min {: n:n :}
      r ARMOR-READER-PENDING @ r ARMOR-READER-PENDING-AT @ + dst STR:DATA made + n BYTE-COPY
      n r ARMOR-READER-PENDING-AT +! made n +
   repeat ;
public
STRUCTURE stream-reader OPAQUE DERIVE addr
   FIELD raw str
   FIELD position n
   FIELD inflater nullable<ZLIB:zstream>
   FIELD lzw nullable<LZW:decoder>
   FIELD codec n
   FIELD armor nullable<armor-reader>
   FIELD input str
   FIELD input-at n
   FIELD input-size n
   FIELD done bool
;STRUCTURE
private
CAST: >STREAM-READER ( ^u8 -- ^stream-reader )
: DROP-STREAM ( ^u8 -- )
   >STREAM-READER STREAM-READER-INFLATER @ MATCH nullable
      none OF ENDOF some OF ZLIB:INFLATE-CLOSE ENDOF ;MATCH ;
public
\ Borrow encoded source and open one independent pull decoder. The owner
\ releases the libz state even on refusal; raw streams need no decoder.
: STREAM-OPEN ( ^index str str str ^ARENA:arena -- ^stream-reader )
   {: ix:^ raw:str filter:str parms:str a:^ :}
   a CURSOR-IN {: c:^ :} ix filter c STREAM-FILTER {: armor:n codec:n :}
   ix parms c armor codec a STREAM-PARMS {: early:n :}
   a [type] stream-reader width>n [: DROP-STREAM ;] ARENA:ALLOC-DISPOSE drop >STREAM-READER {: reader:^ :}
   raw reader STREAM-READER-RAW !
   codec reader STREAM-READER-CODEC !
   armor 0<> if raw armor a ARMOR-NEW NULLABLE:SOME reader STREAM-READER-ARMOR !
      codec 0<> if a 16384 ARENA:ALLOC >str reader STREAM-READER-INPUT ! then then
   codec 1 = if ZLIB:INFLATE-FRAMED-OPEN NULLABLE:SOME reader STREAM-READER-INFLATER ! then
   codec 5 = if early a LZW:OPEN NULLABLE:SOME reader STREAM-READER-LZW ! then reader ;
private
: COMPRESSED? ( ^stream-reader -- bool )
   STREAM-READER-CODEC @ 0<> ;
: BAD-COMPRESSED ( ^stream-reader -- )
   STREAM-READER-CODEC @ 5 <> if ZLIB:E-DATA throw else E-SYNTAX throw then ;
: COMPRESSED-STEP ( ^stream-reader str SPAN:span<u8> -- n n bool )
   {: r:^ input:str dst:SPAN:span<u8> :}
   r STREAM-READER-LZW @ MATCH nullable
      some OF {: lzw:^ :} [: lzw input dst LZW:STEP ;] catch dup LZW:E-DATA = if drop E-SYNTAX throw then dup 0<> if throw then drop ENDOF
      none OF r STREAM-READER-INFLATER @ MATCH nullable some OF input dst ZLIB:INFLATE-STEP ENDOF none OF E-STREAM-FORM throw ENDOF ;MATCH ENDOF
   ;MATCH ;
: ARMORED-COMPRESSED ( ^stream-reader str ^armor-reader -- n )
   {: r:^ dst:str armor:^ :} r STREAM-READER-INPUT @ {: input:str :}
   0 begin dup dst STR:LEN < while {: made:n :}
      r STREAM-READER-INPUT-AT @ r STREAM-READER-INPUT-SIZE @ = if
         armor input ARMOR-READ r STREAM-READER-INPUT-SIZE ! 0 r STREAM-READER-INPUT-AT ! then
      r STREAM-READER-INPUT-AT @ {: at:n :}
      r input at r STREAM-READER-INPUT-SIZE @ at - STR:SLICE
      dst STR:DATA made + dst STR:LEN made - SPAN:MAKE COMPRESSED-STEP
      {: used:n count:n done:bool :} used r STREAM-READER-INPUT-AT +!
      done if r STREAM-READER-INPUT-AT @ r STREAM-READER-INPUT-SIZE @ <> if r BAD-COMPRESSED then
         armor input 0 1 STR:SLICE ARMOR-READ 0<> if r BAD-COMPRESSED then
         true r STREAM-READER-DONE ! made count + exit then
      used count + 0= if r BAD-COMPRESSED then made count +
   repeat ;
: COMPRESSED-READ ( ^stream-reader str -- n )
   {: reader:^ dst:str :} reader STREAM-READER-RAW @ {: raw:str :}
   0 begin dup dst STR:LEN < while {: count:n :}
      reader STREAM-READER-POSITION @ {: at:n :}
      reader raw at raw STR:LEN at - 65536 min STR:SLICE
      dst STR:DATA count + dst STR:LEN count - SPAN:MAKE COMPRESSED-STEP {: used:n made:n done:bool :}
      used reader STREAM-READER-POSITION +!
      done if reader STREAM-READER-POSITION @ raw STR:LEN <> if reader BAD-COMPRESSED then
         true reader STREAM-READER-DONE ! count made + exit then
      used made + 0= if reader BAD-COMPRESSED then count made +
   repeat ;
public
\ Pull at most the supplied room. Zero means clean end (for nonempty
\ destination); a truncated or trailing encoded stream refuses before EOF.
: STREAM-READ ( ^stream-reader SPAN:span<u8> -- n )
   SPAN:$ {: reader:^ dst:str :}
   reader STREAM-READER-DONE @ if 0 exit then
   reader COMPRESSED? if reader STREAM-READER-ARMOR @ MATCH nullable
      none OF reader dst COMPRESSED-READ ENDOF some OF reader dst rot ARMORED-COMPRESSED ENDOF
   ;MATCH exit then
   reader STREAM-READER-ARMOR @ MATCH nullable
      some OF dst ARMOR-READ exit ENDOF none OF ENDOF ;MATCH
   reader STREAM-READER-RAW @ {: raw:str :} reader STREAM-READER-POSITION @ {: at:n :}
   raw STR:LEN at - dst STR:LEN min {: count:n :}
   raw STR:DATA at + dst STR:DATA count BYTE-COPY count reader STREAM-READER-POSITION +! count ;
private
: DECODE-IN ( ^index str str str [ str -- ] ^ARENA:arena -- n )
   {: ix:^ raw:str filter:str parms:str sink a:^ :}
   ix raw filter parms a STREAM-OPEN {: r:^ :}
   r COMPRESSED? 0= if r STREAM-READER-ARMOR @ MATCH nullable none OF raw sink RAW-EACH exit ENDOF some OF drop ENDOF ;MATCH then
   a 16384 ARENA:ALLOC SPAN:MAKE {: buffer:SPAN:span<u8> :}
   0 begin r buffer STREAM-READ dup 0<> while {: n:n :} TASK:PAUSE
      buffer n SPAN:TAKE SPAN:$ sink execute n +
   repeat drop ;
public
: DECODE-STREAM ( ^index str str str [ str -- ] -- n )
   {: ix:^ raw:str filter:str parms:str sink :} ARENA:NEW {: a:^ :}
   [: ix raw filter parms sink a DECODE-IN ;] [: a ARENA:RELEASE ;] finally ;
\ Read one ordinary stream by reference; decoded chunks are borrowed only
\ during the sink call. Length may be an indirect integer. No decoded body
\ is retained. The exact serialized object extent is checked before output.
: STREAM-EACH ( ^index reference [ str -- ] -- n )
   {: ix:^ ref:reference sink :} ARENA:NEW {: a:^ :}
   [: ix ix ref a STREAM-SOURCE sink a DECODE-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: ARRAY-CONTENTS ( ^index ^CURSOR:cursor [ str -- ] -- n )
   {: ix:^ c:^ sink :}
   0 true begin {: total:n first:bool :}
      c CURSOR:POSITION {: at:n :}
      c TEXT dup s" ]" STR:= if drop total exit then
      STR:LEN 0= if E-SYNTAX throw then
      c at CURSOR:SEEK c REF {: ref:reference :}
      first if total else S\" \n" sink execute total 1+ then
      ix ref sink STREAM-EACH + false
   again ;
: CONTENT-END ( ^index reference ^CURSOR:cursor -- )
   {: ix:^ ref:reference c:^ :}
   ix ref ENTRY-OF ENTRY-KIND @ 1 = if c s" endobj" EXPECT
   else c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then then ;
: CONTENTS-IN ( ^index str [ str -- ] ^ARENA:arena -- n )
   {: ix:^ contents:str sink a:^ :}
   contents STR:LEN 0= contents s" null" STR:= or if 0 exit then
   a CURSOR-IN {: c:^ :} contents c CURSOR:INIT
   c TEXT s" [" STR:= if
      ix c sink ARRAY-CONTENTS c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then exit
   then
   contents c REF-VALUE {: ref:reference :} ix ref c OBJECT
   c TEXT {: first:str :}
   first s" [" STR:= if ix c sink ARRAY-CONTENTS ix ref c CONTENT-END exit then
   first s" null" STR:= if ix ref c CONTENT-END 0 exit then
   first s" <<" STR:= 0= if E-SYNTAX throw then ix ref sink STREAM-EACH ;
public
\ Feed a page's Contents in declared order, whether one stream or an
\ array of streams, with LF between members (ISO 32000-2 Table 31).
\ The count includes these separators; arbitrary decoder chunks add none.
\ Keep one interpreter state across every member of the page.
: CONTENTS-EACH ( ^index ^page [ str -- ] -- n )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p PDF-PAGE:CONTENTS @ sink a CONTENTS-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: CONTENT-TOKENS-IN ( ^index ^page [ str token-kind -- ] ^ARENA:arena -- )
   {: ix:^ p:^ sink a:^ :} a LEXER {: l:^ :}
   ix p [: l swap sink FEED ;] CONTENTS-EACH drop l sink FINISH ;
public
\ Page tokens share one lexer across decoder chunks and logical members.
\ The caller supplies the semantic interpreter; inline-image payloads are
\ not lexical tokens and require their own downstream decoder.
: CONTENT-TOKENS ( ^index ^page [ str token-kind -- ] -- )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p sink a CONTENT-TOKENS-IN ;]
   [: a ARENA:RELEASE ;] finally ;
private
: CONTENT-FRAGMENTS-IN ( ^index ^page bool [ str token-kind bool -- ] ^ARENA:arena -- )
   {: ix:^ p:^ all:bool sink a:^ :} a LEXER {: l:^ :}
   ix p [: l swap all sink FEED-PARTS ;] CONTENTS-EACH drop l sink FINISH-FRAGMENTS ;
public
: CONTENT-FRAGMENTS ( ^index ^page [ str token-kind bool -- ] -- )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p false sink a CONTENT-FRAGMENTS-IN ;] [: a ARENA:RELEASE ;] finally ;
public
: CONTENT-TOKEN-PARTS ( ^index ^page [ str token-kind bool -- ] -- )
   {: ix:^ p:^ sink :} ARENA:NEW {: a:^ :}
   [: ix p true sink a CONTENT-FRAGMENTS-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: REAL-BYTE ( str n -- n ) {: s:str i:n :} s STR:DATA i + c@ ;
: REAL-DIGIT? ( n -- bool ) dup 48 >= swap 57 <= and ;
public
private
: REAL-STEP ( r r bool bool n -- r r bool bool )
   {: value:r factor:r dot:bool digit:bool c:n :}
   c REAL-DIGIT? if
      dot if value c 48 - s>f factor f* f+ factor 0.1 f* dot true
      else value 10.0 c 48 - s>f fma factor dot true then
   else c 46 = dot 0= and if value 0.1 true digit else PDF:E-SYNTAX throw then then ;
public
: REAL ( str -- r )
   {: raw:str :} raw STR:LEN 0= if PDF:E-SYNTAX throw then
   raw 0 REAL-BYTE {: first:n :}
   first 43 = first 45 = or if 1 else 0 then {: start:n :}
   0.0 1.0 false false raw STR:LEN start ?do raw i REAL-BYTE REAL-STEP loop {: value:r factor:r dot:bool digit:bool :}
   digit 0= value FMATH:FINITE? 0= or if PDF:E-SYNTAX throw then
   first 45 = if value fnegate else value then ;
public
STRUCTURE decimal OPAQUE DERIVE addr
   FIELD value r
   FIELD factor r
   FIELD dot bool
   FIELD digit bool
   FIELD first bool
   FIELD negative bool
;STRUCTURE
: DECIMAL-RESET ( ^decimal -- )
   {: d:^ :} 0.0 d DECIMAL-VALUE ! 1.0 d DECIMAL-FACTOR ! false d DECIMAL-DOT ! false d DECIMAL-DIGIT !
   true d DECIMAL-FIRST ! false d DECIMAL-NEGATIVE ! ;
: DECIMAL ( ^ARENA:arena -- ^decimal )
   ARENA:ALLOCATOR [type] decimal ALLOC:NEW dup DECIMAL-RESET ;
: DECIMAL-FEED ( str ^decimal -- )
   {: raw:str d:^ :}
   raw STR:LEN 0= if exit then
   d DECIMAL-FIRST @ if raw 0 REAL-BYTE {: first:n :}
      first 45 = d DECIMAL-NEGATIVE ! false d DECIMAL-FIRST ! first 43 = first 45 = or if 1 else 0 then
   else 0 then {: start:n :}
   d DECIMAL-VALUE @ d DECIMAL-FACTOR @ d DECIMAL-DOT @ d DECIMAL-DIGIT @
   raw STR:LEN start ?do raw i REAL-BYTE REAL-STEP loop
   d DECIMAL-DIGIT ! d DECIMAL-DOT ! d DECIMAL-FACTOR ! d DECIMAL-VALUE ! ;
: DECIMAL-REAL ( ^decimal -- r )
   {: d:^ :} d DECIMAL-DIGIT @ 0= d DECIMAL-VALUE @ FMATH:FINITE? 0= or if PDF:E-SYNTAX throw then
   d DECIMAL-VALUE @ d DECIMAL-NEGATIVE @ if fnegate then ;
;package
