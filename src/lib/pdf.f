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
\ bodies remain in their seekable source.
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
   FIELD section n
   FIELD authored-appearances n
   FIELD form-defaults ^form-defaults
   FIELD plain ^VEC:vector<entry>
   FIELD streams ^VEC:vector<n>
   FIELD found ^VEC:vector<entry>
   FIELD found-root reference
   FIELD scanned bool
   FIELD gathered bool
   FIELD recovered bool
   FIELD encrypted bool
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
\ after its startxref leaves no table to read; cut before it, it looks like
\ such bytes.
: TAIL-OFFSET ( str -- n )
   {: s:str :}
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
   gen 65535 > if E-REFERENCE throw then
   c s" R" EXPECT num gen PDF-REFERENCE:MAKE ;
: SUBSECTION ( ^CURSOR:cursor ^index n n -- )
   {: c:^ ix:^ first:n count:n :}
   count c CURSOR:LEFT > first 9223372036854775807 count - > or if E-SYNTAX throw then
   count 0 ?do
      c INTEGER {: offset:n :} c INTEGER {: gen:n :} c TEXT {: flag:str :}
      flag s" f" STR:= {: free:bool :}
      free 0= flag s" n" STR:= 0= and if E-SYNTAX throw then
      gen 65535 > if E-SYNTAX throw then
      ix INDEX-ENTRIES @ VEC:PUSH {: e:^ :}
      first i + e ENTRY-NUMBER ! gen e ENTRY-GENERATION ! offset e ENTRY-OFFSET ! free if 0 else 1 then e ENTRY-KIND !
      ix INDEX-SECTION @ e ENTRY-SECTION ! NULLABLE:NONE e ENTRY-DECODED !
   loop ;
\ All effective entries stand in increasing object-number order. Newest
\ sections are read first, and an explicit free entry hides an older one.
: INDEX-ROW ( ^index n -- ^entry ) {: ix:^ at:n :} ix INDEX-ENTRIES @ at VEC:AT ;
\ Where the entry of an object number stands in a sorted vector, or -1.
: SEARCH ( ^VEC:vector<entry> n -- n )
   {: es:^ num:n :} es VEC:COUNT {: count:n :}
   0 count [: es swap VEC:AT ENTRY-NUMBER @ num < ;] SORT:PARTITION-POINT {: at:n :}
   at count = if -1 exit then es at VEC:AT ENTRY-NUMBER @ num = if at else -1 then ;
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
: ORDER ( ^VEC:vector<entry> ^ARENA:arena -- ^VEC:vector<entry> )
   {: es:^ a:^ :}
   true es VEC:COUNT 1 > if es VEC:COUNT 1 ?do i PAUSE-AT
      es i 1- VEC:AT ENTRY-NUMBER @ es i VEC:AT ENTRY-NUMBER @ < and loop then
   if es exit then
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: sorted:^ :}
   es VEC:COUNT 0 ?do i PAUSE-AT i sorted VEC:PUSH ! loop
   sorted VEC:COUNT 1 > if es sorted SORT-ENTRIES then
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW {: out:^ :}
   es sorted out MERGE
   es VEC:DELETE sorted VEC:DELETE out ;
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
\ The number and generation in the object header at AT and where its body
\ starts; the number is -1 when no header stands there.
: HEADER-IN ( str n -- n n n )
   {: s:str at:n :} s at PAST-LAYOUT {: a:n :} s a PAST-DIGITS {: b:n :}
   s b PAST-LAYOUT {: c:n :} s c PAST-DIGITS {: d:n :} s d PAST-LAYOUT {: e:n :}
   b a = b a - 18 > or c b = or d c = or d c - 18 > or if -1 0 0 exit then
   s e s" obj" HOLDS? if s e 3 + PEEK-AT DELIMITER? else false then 0= if -1 0 0 exit then
   s a b a - STR:SLICE UNSIGNED s c d c - STR:SLICE UNSIGNED e 3 + ;
\ As much of S from AT on as a header or a number takes, so that many entries
\ that lead to one long run of spaces read little of it.
: WINDOW ( str n -- str )
   {: s:str at:n :} at s STR:LEN >= if s" " else s at s STR:LEN at - 128 min STR:SLICE then ;
: HEADER-AT ( str n -- n n n ) {: s:str at:n :} s at WINDOW 0 HEADER-IN at + ;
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
\ A # that no two hexadecimal digits follow stands for itself, as Poppler and
\ qpdf read it.
: NAME-BYTE ( str n -- n n )
   {: name:str at:n :} name at AT {: byte:n :}
   byte 35 <> at 2 + name STR:LEN >= or if byte at 1+ exit then
   name at 1+ AT {: high:n :} name at 2 + AT {: low:n :}
   high HEX? low HEX? and if high HEX-VALUE 16 * low HEX-VALUE + at 3 + else byte at 1+ then ;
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
   d DIRECTORY-ROOTED @ if ix INDEX-ROOT @ PDF-REFERENCE:UNMAKE drop 0= if d DIRECTORY-ROOT @ ix INDEX-ROOT ! then then
   d DIRECTORY-PREVIOUS @ ;
\ Stream rows are decoded into the same numeric index as classic rows.
\ /W widths describe integer fields, /Index the sparse row numbers. A row past
\ /Size is an object all the same: ISO 32000-1, 7.5.5, calls it missing, but
\ writers miscount (Word's hybrid stream, pdfunite) and every reader takes it.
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
\ An empty range is passed over.
: RANGE-NEXT ( ^rows -- )
   {: r:^ :} r ROWS-DIRECTORY @ DIRECTORY-RANGES @ {: ranges:^ :}
   begin r ROWS-RANGE @ {: at:n :}
      at ranges VEC:COUNT >= if 0 r ROWS-REMAINING ! exit then
      ranges at VEC:AT @ {: first:n :} ranges at 1+ VEC:AT @ {: count:n :}
      count 9223372036854775807 first - > if E-SYNTAX throw then
      first r ROWS-NEXT ! count r ROWS-REMAINING ! at 2 + r ROWS-RANGE ! count 0=
   while at PAUSE-AT repeat ;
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
   r ROWS-INDEX @ {: ix:^ :}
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
\ Where the data of a stream starts whose word stream ends at AT, or -1. It
\ starts on the next line (7.3.8.1); a CR alone ends a line here, and spaces
\ before it count for nothing, as Poppler and qpdf read it.
: DATA-START ( str n -- n )
   {: s:str at:n :}
   at begin s over PEEK-AT dup 32 = swap 9 = or while dup PAUSE-AT 1+ repeat {: eol:n :}
   s eol PEEK-AT {: ch:n :}
   ch 10 = if eol 1+ exit then
   ch 13 = if s eol 1+ PEEK-AT 10 = if eol 2 + else eol 1+ then else -1 then ;
\ The data that starts at AT ends after LEN bytes.
: LENGTH-HOLDS? ( str n n -- bool )
   {: s:str at:n len:n :} len 0< len s STR:LEN at - > or if false exit then
   s at len + WINDOW {: w:str :} w w 0 PAST-SPACE s" endstream" HOLDS? ;
: DATA-AT ( ^CURSOR:cursor -- n )
   {: c:^ :} c s" stream" EXPECT c WHOLE c CURSOR:POSITION DATA-START dup 0< if E-SYNTAX throw then ;
: STREAM-DATA ( ^CURSOR:cursor n -- str )
   {: c:^ len:n :} c WHOLE {: s:str :} c DATA-AT {: at:n :}
   s at len LENGTH-HOLDS? 0= if E-SYNTAX throw then s at len STR:SLICE ;
: STREAM-XREF ( ^CURSOR:cursor ^index ^directory ^ARENA:arena -- )
   {: c:^ ix:^ d:^ a:^ :}
   c INTEGER drop c INTEGER 65535 > if E-SYNTAX throw then c s" obj" EXPECT
   c d DICTIONARY ix d a ROWS-NEW {: r:^ :} c d DIRECTORY-LENGTH @ STREAM-DATA {: data:str :}
   d DIRECTORY-FLATE @ if data r a [: INFLATED-ROWS ;] ZLIB:WITH-INFLATE-FRAMED
   else data r COMPLETE-ROWS data STR:LEN <> if E-SYNTAX throw then then
   r ROWS-REMAINING @ 0<> if E-SYNTAX throw then ;
\ Hybrid files take their table as the main section. Its supplemental
\ stream outranks any duplicate in the table, and both outrank /Prev.
\ A supplemental /Prev is not followed: the table's own is (7.5.8.4).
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
         c ix scratch NEW-DIRECTORY scratch STREAM-XREF
      then
      prev kept = if E-XREF-FORM throw then
      scratch ARENA:RESET section 2 + ix INDEX-SECTION ! prev kept
   repeat 2drop ;
: SECTIONS ( ^CURSOR:cursor ^index n -- )
   {: c:^ ix:^ latest:n :} ARENA:NEW {: scratch:^ :}
   [: c ix latest scratch SECTIONS-IN ;] [: scratch ARENA:RELEASE ;] finally ;

private
\ One filter of a stream's chain. It takes bytes from its window and makes
\ bytes until either runs out; what it has begun stays here. The first one's
\ window is the encoded stream, and each later one's is filled by the last.
\ What stands after a filter's end-of-data is no part of the stream, and the
\ end of the input is a missing end-of-data of the filters that only spell
\ bytes: both are as Poppler and qpdf read them.
STRUCTURE stage OPAQUE DERIVE addr
   FIELD filter n
   FIELD window str
   FIELD position n
   FIELD size n
   FIELD fed bool
   FIELD done bool
   FIELD inflater nullable<ZLIB:zstream>
   FIELD lzw nullable<LZW:decoder>
   FIELD early n
   FIELD group n
   FIELD count n
   FIELD word n
   FIELD held n
   FIELD closing bool
;STRUCTURE
\ Each step answers the bytes used and made, and whether the filter ended.
: PLAIN-STEP ( str str -- n n bool )
   {: in:str out:str :} in STR:LEN out STR:LEN min {: n:n :}
   in STR:DATA out STR:DATA n BYTE-COPY n n in STR:LEN 0= ;
: PUT ( n str n -- ) {: byte:n out:str at:n :} byte >U8 out STR:DATA at + c! ;
: NIBBLE ( ^stage n str n -- n )
   {: s:^ digit:n out:str made:n :}
   s STAGE-COUNT @ 0= if digit s STAGE-GROUP ! 1 s STAGE-COUNT ! made exit then
   s STAGE-GROUP @ 16 * digit + out made PUT 0 s STAGE-COUNT ! made 1+ ;
: HEX-STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :}
   0 0 begin {: at:n made:n :}
      at in STR:LEN = made out STR:LEN = or if at made false exit then
      in at AT {: ch:n :} at 1+
      ch 62 = if s STAGE-COUNT @ 0<> if s 0 out made NIBBLE else made then true exit then
      ch SPACE? if made else s ch HEX-VALUE out made NIBBLE then
   again ;
: HOLD ( ^stage n n -- )
   {: s:^ word:n count:n :} word $FFFFFFFF > if E-SYNTAX throw then
   word s STAGE-WORD ! count s STAGE-HELD ! 0 s STAGE-GROUP ! 0 s STAGE-COUNT ! ;
: B85-DIGIT ( ^stage n -- )
   {: s:^ digit:n :} digit 0< digit 84 > or if E-SYNTAX throw then
   s STAGE-GROUP @ 85 * digit + s STAGE-GROUP ! 1 s STAGE-COUNT +!
   s STAGE-COUNT @ 5 = if s s STAGE-GROUP @ 4 HOLD then ;
\ A last group of n digits spells n-1 bytes, as if u filled it.
: B85-CLOSE ( ^stage -- )
   {: s:^ :} true s STAGE-CLOSING ! s STAGE-COUNT @ {: n:n :}
   n 0= if exit then n 1 = if E-SYNTAX throw then
   s STAGE-GROUP @ 5 n ?do 85 * 84 + loop s swap n 1- HOLD ;
: B85-BYTE ( ^stage n -- )
   {: s:^ ch:n :}
   ch SPACE? if exit then
   ch 126 = if s B85-CLOSE exit then
   ch 122 = if s STAGE-COUNT @ 0<> if E-SYNTAX throw then s 0 4 HOLD exit then
   s ch 33 - B85-DIGIT ;
: RELEASE-BYTE ( ^stage str n -- )
   {: s:^ out:str made:n :} s STAGE-WORD @ {: word:n :}
   word 24 rshift out made PUT word $FFFFFF and 8 lshift s STAGE-WORD ! -1 s STAGE-HELD +! ;
: B85-STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :}
   0 0 begin {: at:n made:n :}
      s STAGE-HELD @ 0<> if
         made out STR:LEN = if at made false exit then s out made RELEASE-BYTE at made 1+
      else at in STR:LEN = if at made false exit then
         in at AT {: ch:n :}
         s STAGE-CLOSING @ ch SPACE? 0= and if ch 62 <> if E-SYNTAX throw then at 1+ made true exit then
         s ch B85-BYTE at 1+ made
      then
   again ;
\ COUNT is what is left of a run: above 0 bytes to copy, below 0 times to
\ repeat GROUP, which is -1 until read.
: RUN-LENGTH ( ^stage n -- )
   {: s:^ ch:n :} ch 128 < if ch 1+ else -1 s STAGE-GROUP ! ch 257 - then s STAGE-COUNT ! ;
: RUN-BYTES ( ^stage str str -- n n )
   {: s:^ in:str out:str :} s STAGE-COUNT @ {: count:n :}
   count 0 > if
      count in STR:LEN min out STR:LEN min {: n:n :}
      in STR:DATA out STR:DATA n BYTE-COPY count n - s STAGE-COUNT ! n n exit then
   s STAGE-GROUP @ 0< if in STR:LEN 0= if 0 0 else in 0 AT s STAGE-GROUP ! 1 0 then exit then
   count negate out STR:LEN min {: n:n :}
   s STAGE-GROUP @ >U8 out STR:DATA n SPAN:MAKE SPAN:FILL count n + s STAGE-COUNT ! 0 n ;
: REST ( str n -- str ) {: s:str at:n :} s at s STR:LEN at - STR:SLICE ;
: RUN-STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :}
   0 0 begin {: at:n made:n :}
      s STAGE-COUNT @ 0= if
         at in STR:LEN = if at made false exit then
         in at AT {: ch:n :} at 1+ made ch 128 = if true exit then
         s ch RUN-LENGTH
      else s in at REST out made REST RUN-BYTES {: used:n n:n :}
         used n + 0= if at made false exit then at used + made n +
      then
   again ;
: BAD-DATA ( ^stage -- ) STAGE-FILTER @ 1 = if ZLIB:E-DATA throw else E-SYNTAX throw then ;
: INFLATE-STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :} s STAGE-INFLATER @ MATCH nullable
      some OF in out STR:DATA out STR:LEN SPAN:MAKE ZLIB:INFLATE-STEP ENDOF
      none OF E-STREAM-FORM throw ENDOF ;MATCH ;
: LZW-STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :} s STAGE-LZW @ MATCH nullable
      some OF {: lzw:^ :} [: lzw in out STR:DATA out STR:LEN SPAN:MAKE LZW:STEP ;] catch
         dup LZW:E-DATA = if drop E-SYNTAX throw then dup 0<> if throw then drop ENDOF
      none OF E-STREAM-FORM throw ENDOF ;MATCH ;
: STEP ( ^stage str str -- n n bool )
   {: s:^ in:str out:str :} s STAGE-FILTER @ {: id:n :}
   id 1 = if s in out INFLATE-STEP exit then id 2 = if s in out HEX-STEP exit then
   id 3 = if s in out B85-STEP exit then id 4 = if s in out RUN-STEP exit then
   id 5 = if s in out LZW-STEP exit then in out PLAIN-STEP ;
: END-MARK ( ^stage -- str )
   {: s:^ :} s STAGE-FILTER @ {: id:n :}
   id 2 = if s" >" exit then id 3 = if s STAGE-CLOSING @ if s" >" else s" ~>" then exit then
   id 4 = s STAGE-COUNT @ 0= and if S\" \x80" else s" " then ;
\ One step of a filter whose input has ENDED or stands in its window. An
\ input that never held a byte is an empty stream, whatever the filter:
\ qpdf writes a blank page's contents so.
: RUN-STAGE ( ^stage bool str -- n )
   {: s:^ ended:bool out:str :} s STAGE-POSITION @ {: at:n :}
   s STAGE-WINDOW @ at s STAGE-SIZE @ at - 65536 min STR:SLICE {: in:str :}
   ended in STR:LEN 0= and {: last:bool :}
   last s STAGE-FED @ 0= and if true s STAGE-DONE ! 0 exit then
   s last if s END-MARK else in then out STEP {: used:n made:n done:bool :}
   last 0= if used s STAGE-POSITION +! then
   used 0<> if true s STAGE-FED ! then
   done if true s STAGE-DONE ! else used made + 0= if s BAD-DATA then then made ;
public
STRUCTURE stream-reader OPAQUE DERIVE addr
   FIELD stages ^VEC:vector<stage>
   FIELD level n
;STRUCTURE
private
CAST: >STREAM-READER ( ^u8 -- ^stream-reader )
: DROP-STREAM ( ^u8 -- )
   >STREAM-READER STREAM-READER-STAGES @ {: ss:^ :}
   ss VEC:COUNT 0 ?do ss i VEC:AT STAGE-INFLATER @ MATCH nullable
      none OF ENDOF some OF ZLIB:INFLATE-CLOSE ENDOF ;MATCH loop ;
: NEW-STAGES ( ^ARENA:arena -- ^VEC:vector<stage> ) ARENA:ALLOCATOR 0 [type] stage VEC:NEW ;
: STAGE+ ( n ^VEC:vector<stage> -- )
   {: id:n ss:^ :} ss VEC:PUSH {: s:^ :} id s STAGE-FILTER ! 1 s STAGE-EARLY ! ;
\ The filters share their windows' bytes, so a long chain holds no more.
: STAGE-OPEN ( ^stage n ^ARENA:arena -- )
   {: s:^ room:n a:^ :}
   room 0<> if a room ARENA:ALLOC >str s STAGE-WINDOW ! then
   s STAGE-FILTER @ 1 = if ZLIB:INFLATE-FRAMED-OPEN NULLABLE:SOME s STAGE-INFLATER ! then
   s STAGE-FILTER @ 5 = if s STAGE-EARLY @ a LZW:OPEN NULLABLE:SOME s STAGE-LZW ! then ;
\ A pull decoder of RAW through the filters of SS, which are not yet open.
: CHAIN ( str ^VEC:vector<stage> ^ARENA:arena -- ^stream-reader )
   {: raw:str ss:^ a:^ :} ss VEC:COUNT 0= if 0 ss STAGE+ then
   a [type] stream-reader width>n [: DROP-STREAM ;] ARENA:ALLOC-DISPOSE drop >STREAM-READER {: r:^ :}
   ss r STREAM-READER-STAGES !
   65536 ss VEC:COUNT / 16384 min 16 max {: room:n :}
   ss VEC:COUNT 0 ?do ss i VEC:AT i 0= if 0 else room then a STAGE-OPEN loop
   ss 0 VEC:AT {: s:^ :} raw s STAGE-WINDOW ! raw STR:LEN s STAGE-SIZE ! r ;
\ A filter below the last fills the next one's window, which is empty.
: FILL-NEXT ( ^stream-reader ^stage bool ^stage -- )
   {: r:^ s:^ ended:bool next:^ :}
   s ended next STAGE-WINDOW @ RUN-STAGE dup next STAGE-SIZE ! 0 next STAGE-POSITION !
   0<> if 1 r STREAM-READER-LEVEL +! then ;
public
\ Pull at most the supplied room. Zero means the stream's end (for nonempty
\ destination); a truncated stream refuses before it. The filter at LEVEL runs
\ next: below it stands its input, above it the ones that wait for its bytes.
: STREAM-READ ( ^stream-reader SPAN:span<u8> -- n )
   SPAN:$ {: r:^ dst:str :} dst STR:LEN 0= if 0 exit then
   r STREAM-READER-STAGES @ {: ss:^ :} ss VEC:COUNT 1- {: top:n :}
   0 begin {: made:n :}
      r STREAM-READER-LEVEL @ {: at:n :} ss at VEC:AT {: s:^ :}
      at 0= if true else ss at 1- VEC:AT STAGE-DONE @ then {: ended:bool :}
      s STAGE-DONE @ if
         at top = if made exit then 1 r STREAM-READER-LEVEL +! made
      else s STAGE-POSITION @ s STAGE-SIZE @ = ended 0= and if -1 r STREAM-READER-LEVEL +! made
      else at top = if s ended dst made REST RUN-STAGE made + dup dst STR:LEN = if exit then
      else r s ended ss at 1+ VEC:AT FILL-NEXT made then then then
   again ;
private
: DECODE-TO ( fd str ^ARENA:arena -- )
   {: file:fd data:str a:^ :} a NEW-STAGES {: ss:^ :} 1 ss STAGE+ data ss a CHAIN {: r:^ :}
   a 16384 ARENA:ALLOC SPAN:MAKE {: buffer:SPAN:span<u8> :}
   begin r buffer STREAM-READ dup 0<> while {: n:n :} TASK:PAUSE
      file buffer n SPAN:TAKE SPAN:$ FD:WRITE-FULL repeat drop ;
: DECODING ( str ^ARENA:arena ^ARENA:arena -- str )
   {: data:str a:^ scratch:^ :} a [: data scratch DECODE-TO ;] SPOOL:MAP ;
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
: ABSENT? ( str -- bool ) dup STR:LEN 0= swap s" null" STR:= or ;
private
\ A file whose table cannot be read, or gives an object wrong, is gone through
\ once from start to end, and the last object of a number holds, as an update
\ appends. Poppler and qpdf do the same, but take an object that stands inside
\ a stream for the file's own; here a stream is stepped over.
STRUCTURE finder OPAQUE DERIVE addr
   FIELD source str
   FIELD entries ^VEC:vector<entry>
   FIELD streams ^VEC:vector<n>
   FIELD lengths nullable<VEC:vector<entry>>
   FIELD root reference
   FIELD catalog reference
   FIELD encrypted bool
   FIELD unsure bool
   FIELD endless bool
   FIELD mark n
   FIELD start n
   FIELD number n
   FIELD generation n
   FIELD body n
   FIELD next n
   FIELD type str
   FIELD length str
   FIELD link str
   FIELD security str
   FIELD cursor ^CURSOR:cursor
   FIELD value ^CURSOR:cursor
;STRUCTURE
: SPACES-BEFORE ( str n n -- n )
   {: s:str from:n at:n :} at begin dup from > if s over 1- AT SPACE? else false then while dup PAUSE-AT 1- repeat ;
: DIGITS-BEFORE ( str n n -- n )
   {: s:str from:n at:n :} at begin dup from > if s over 1- AT dup 48 >= swap 57 <= and else false then while dup PAUSE-AT 1- repeat ;
\ Where the object starts whose word obj stands at AT, or -1; no byte before
\ FROM is looked at.
: HEADER-BEFORE ( str n n -- n )
   {: s:str from:n at:n :} s at s" obj" HOLDS? 0= if -1 exit then
   s from s from s from s from at SPACES-BEFORE DIGITS-BEFORE SPACES-BEFORE DIGITS-BEFORE {: start:n :}
   s start HEADER-IN {: num:n gen:n body:n :} num 0 > body at 3 + = and if start else -1 then ;
: MARK-AT ( str n n -- n )
   {: s:str from:n at:n :} s at AT {: ch:n :}
   ch 111 = if s from at HEADER-BEFORE exit then
   ch 116 = if s at s" trailer" HOLDS? if at exit then then -1 ;
\ The place of the next object or trailer from FROM on, or the file's length.
: NEXT-MARK ( ^finder n -- n )
   {: f:^ from:n :} f FINDER-SOURCE @ {: s:str :}
   from f FINDER-MARK @ <= if f FINDER-MARK @ exit then
   from begin dup s STR:LEN < while {: at:n :} at PAUSE-AT
      s from at MARK-AT {: mark:n :} mark 0 >= if mark f FINDER-MARK ! mark exit then at 1+
   repeat dup f FINDER-MARK ! ;
: CLOSED-AT? ( str n -- bool )
   {: s:str at:n :} s at s" endstream" HOLDS? if true else s at s" endobj" HOLDS? then ;
\ Where a stream of no known length ends: the next endstream, or the endobj
\ of one that lost it. The file's length when none is left.
: STREAM-END ( str n -- n )
   {: s:str from:n :}
   from begin dup s STR:LEN < if s over CLOSED-AT? 0= else false then while dup PAUSE-AT 1+ repeat ;
\ The number at AT, or -1.
: NUMBER-AT ( str n -- n )
   {: s:str at:n :} s at WINDOW {: w:str :}
   w 0 PAST-SPACE {: a:n :} w a PAST-DIGITS {: b:n :}
   b a = b a - 18 > or if -1 else w a b a - STR:SLICE UNSIGNED then ;
\ The value of /Length, or -1 when it is not known. One kept in an object of
\ its own is known once every object is, so the file is then gone through again.
: LENGTH-OF ( ^finder -- n )
   {: f:^ :} f FINDER-LENGTH @ {: raw:str :}
   raw STR:LEN 0= if -1 exit then raw 0 NUMBER-AT {: num:n :}
   raw DIRECT? if num exit then true f FINDER-UNSURE !
   f FINDER-LENGTHS @ MATCH nullable
      none OF -1 ENDOF
      some OF {: es:^ :} es num SEARCH {: at:n :} at 0< if -1 exit then
         f FINDER-SOURCE @ {: s:str :} s es at VEC:AT ENTRY-OFFSET @ HEADER-IN {: id:n gen:n body:n :}
         s body NUMBER-AT ENDOF
   ;MATCH ;
\ Where the stream ends whose data starts at AT: where its length says when an
\ endstream stands there, else at STREAM-END. With none left it is no stream.
: PAST-STREAM ( ^finder n -- n )
   {: f:^ at:n :} f FINDER-SOURCE @ {: s:str :} f LENGTH-OF {: len:n :}
   s at len LENGTH-HOLDS? if at len + exit then
   f FINDER-ENDLESS @ if at exit then
   s at STREAM-END {: end:n :} end s STR:LEN < if end exit then true f FINDER-ENDLESS ! at ;
: FOUND-FIELD ( str str ^finder -- )
   {: key:str value:str f:^ :}
   key s" /Type" NAME= if value f FINDER-TYPE ! exit then
   key s" /Length" NAME= if value f FINDER-LENGTH ! exit then
   key s" /Root" NAME= if value f FINDER-LINK ! exit then
   key s" /Encrypt" NAME= if value f FINDER-SECURITY ! then ;
: TRAILER-FOUND ( ^finder -- )
   {: f:^ :} f FINDER-SECURITY @ ABSENT? 0= if true f FINDER-ENCRYPTED ! then
   f FINDER-LINK @ {: root:str :} root DIRECT? 0= if root f FINDER-VALUE @ REF-VALUE f FINDER-ROOT ! then ;
: KIND-FOUND ( ^finder -- )
   {: f:^ :} f FINDER-TYPE @ {: type:str :} f FINDER-NUMBER @ {: num:n :}
   num 0= type s" /XRef" NAME= or if f TRAILER-FOUND exit then
   type s" /Catalog" NAME= if num f FINDER-GENERATION @ PDF-REFERENCE:MAKE f FINDER-CATALOG ! exit then
   type s" /ObjStm" NAME= if num f FINDER-STREAMS @ VEC:PUSH ! f FINDER-START @ f FINDER-STREAMS @ VEC:PUSH ! then ;
\ The dictionary is read no further than the next mark, so that the ones left
\ open cost no more than the file's length together.
: READ-FOUND ( ^finder -- )
   {: f:^ :} f FINDER-SOURCE @ {: s:str :} f FINDER-BODY @ {: body:n :} f FINDER-CURSOR @ {: c:^ :}
   s body f body NEXT-MARK body - STR:SLICE c CURSOR:INIT
   c TEXT s" <<" STR:= 0= if exit then c 0 CURSOR:SEEK
   c [: f FOUND-FIELD ;] DICT-EACH f KIND-FOUND body c CURSOR:POSITION + f FINDER-NEXT !
   c TEXT s" stream" STR:= if s body c CURSOR:POSITION + DATA-START {: at:n :}
      at 0 >= if f at PAST-STREAM f FINDER-NEXT ! then then ;
\ What reading a damaged file throws.
: DAMAGE? ( n -- bool )
   {: code:n :} code E-SYNTAX = code E-XREF-FORM = or code E-REFERENCE = or
   code CURSOR:E-RANGE = or code CURSOR:E-END = or code ZLIB:E-DATA = or ;
\ The section falls with the place, so that the last object is the newest.
: FOUND+ ( ^finder -- )
   {: f:^ :} f FINDER-ENTRIES @ VEC:PUSH {: e:^ :} f FINDER-START @ {: at:n :}
   f FINDER-NUMBER @ e ENTRY-NUMBER ! f FINDER-GENERATION @ e ENTRY-GENERATION !
   at e ENTRY-OFFSET ! 1 e ENTRY-KIND ! f FINDER-SOURCE @ STR:LEN at - e ENTRY-SECTION ! NULLABLE:NONE e ENTRY-DECODED ! ;
\ An object that cannot be read on is all its header says.
: TAKE-MARK ( ^finder n -- )
   {: f:^ at:n :} at f FINDER-START ! f FINDER-SOURCE @ at HEADER-IN {: num:n gen:n body:n :}
   num 0 > if num f FINDER-NUMBER ! gen f FINDER-GENERATION ! body f FINDER-BODY ! f FOUND+
   else 0 f FINDER-NUMBER ! at 7 + f FINDER-BODY ! then f FINDER-BODY @ f FINDER-NEXT !
   s" " f FINDER-TYPE ! s" " f FINDER-LENGTH ! s" " f FINDER-LINK ! s" " f FINDER-SECURITY !
   [: f READ-FOUND ;] catch {: code:n :} code 0<> if code DAMAGE? 0= if code throw then then ;
: NEW-FINDER ( str nullable<VEC:vector<entry>> ^ARENA:arena -- ^finder )
   {: s:str lengths a:^ :} a ARENA:ALLOCATOR {: al:^ :} al [type] finder ALLOC:NEW {: f:^ :}
   s f FINDER-SOURCE ! lengths f FINDER-LENGTHS ! -1 f FINDER-MARK !
   a CURSOR-IN f FINDER-CURSOR ! a CURSOR-IN f FINDER-VALUE !
   al 0 [type] entry VEC:NEW f FINDER-ENTRIES ! al 0 [type] n VEC:NEW f FINDER-STREAMS ! f ;
: GO-THROUGH ( str nullable<VEC:vector<entry>> ^ARENA:arena -- ^finder )
   NEW-FINDER {: f:^ :}
   0 begin f swap NEXT-MARK {: at:n :} at f FINDER-SOURCE @ STR:LEN < while
      0 TASK:HALT-UNWIND f at TAKE-MARK f FINDER-NEXT @
   repeat f ;
\ The object streams that are still the last object of their number, as places
\ in PLAIN.
: LIVE-STREAMS ( ^index ^finder -- )
   {: ix:^ f:^ :} f FINDER-STREAMS @ {: all:^ :} ix INDEX-PLAIN @ {: es:^ :}
   ix INDEX-ARENA @ ARENA:ALLOCATOR 0 [type] n VEC:NEW {: live:^ :}
   all VEC:COUNT 2 / 0 ?do i PAUSE-AT
      es all i 2 * VEC:AT @ SEARCH {: at:n :}
      es at VEC:AT ENTRY-OFFSET @ all i 2 * 1+ VEC:AT @ = if at live VEC:PUSH ! then
   loop live ix INDEX-STREAMS ! ;
: FIND-IN ( ^index ^ARENA:arena -- )
   {: ix:^ scratch:^ :} ix INDEX-SOURCE @ {: s:str :} ix INDEX-ARENA @ {: a:^ :}
   s NULLABLE:NONE scratch GO-THROUGH {: first:^ :}
   first FINDER-UNSURE @ if s first FINDER-ENTRIES @ scratch ORDER NULLABLE:SOME scratch GO-THROUGH else first then {: f:^ :}
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW {: out:^ :} f FINDER-ENTRIES @ scratch ORDER {: es:^ :}
   es VEC:COUNT 0 ?do i PAUSE-AT es i VEC:AT @ out VEC:PUSH ! loop out ix INDEX-PLAIN ! ix f LIVE-STREAMS
   f FINDER-ROOT @ PDF-REFERENCE:UNMAKE drop 0= if f FINDER-CATALOG @ else f FINDER-ROOT @ then ix INDEX-FOUND-ROOT !
   f FINDER-ENCRYPTED @ ix INDEX-ENCRYPTED ! true ix INDEX-SCANNED ! ;
: FIND-PLAIN ( ^index -- )
   {: ix:^ :} ix INDEX-SCANNED @ if exit then ARENA:NEW {: scratch:^ :}
   [: ix scratch FIND-IN ;] [: scratch ARENA:RELEASE ;] finally ;
: RAW-OBJECT ( ^index ^entry ^CURSOR:cursor -- )
   {: ix:^ e:^ c:^ :}
   ix INDEX-SOURCE @ c CURSOR:INIT c e ENTRY-OFFSET @ CURSOR:SEEK
   c INTEGER e ENTRY-NUMBER @ <> c INTEGER e ENTRY-GENERATION @ <> or if E-REFERENCE throw then
   c s" obj" EXPECT ;
: RAW-HOLDS? ( ^index ^entry n -- bool )
   {: ix:^ e:^ want:n :} e ENTRY-KIND @ 1 <> e ENTRY-GENERATION @ want <> or if false exit then
   e ENTRY-DECODED @ NULLABLE:NONE = 0= if true exit then
   ix INDEX-SOURCE @ e ENTRY-OFFSET @ HEADER-AT {: num:n gen:n body:n :}
   num e ENTRY-NUMBER @ = gen want = and ;
\ The entry of an object that stands in the file itself.
: RAW-ENTRY ( ^index reference -- nullable<entry> )
   {: ix:^ ref:reference :} ref PDF-REFERENCE:UNMAKE {: num:n gen:n :}
   ix INDEX-ENTRIES @ num SEARCH {: k:n :}
   k 0 >= if ix k INDEX-ROW {: e:^ :} ix e gen RAW-HOLDS? if e NULLABLE:SOME exit then
      e ENTRY-KIND @ 0= if NULLABLE:NONE exit then then
   ix FIND-PLAIN ix INDEX-PLAIN @ num SEARCH {: at:n :} at 0< if NULLABLE:NONE exit then
   ix INDEX-PLAIN @ at VEC:AT {: e:^ :} e ENTRY-GENERATION @ gen = if e NULLABLE:SOME else NULLABLE:NONE then ;
\ The value of /Length, or -1 when it is none.
: LENGTH-N ( str -- n ) {: raw:str :} raw DIGITS? raw STR:LEN 19 < and if raw UNSIGNED else -1 then ;
\ The data of the object E, whose word stream the cursor stands before. When
\ its length is wrong it ends at the next endstream, as Poppler and qpdf take
\ it, and the end of line before that is none of it. This is asked only of an
\ object that stands in no other's stream, so that no two share their bytes.
: RAW-DATA ( ^index ^entry ^CURSOR:cursor n -- str )
   {: ix:^ e:^ c:^ len:n :} ix INDEX-SOURCE @ {: s:str :} c DATA-AT {: at:n :}
   s at len LENGTH-HOLDS? if s at len STR:SLICE exit then
   ix FIND-PLAIN ix INDEX-PLAIN @ {: es:^ :} es e ENTRY-NUMBER @ SEARCH {: k:n :}
   k 0< if E-SYNTAX throw then es k VEC:AT ENTRY-OFFSET @ e ENTRY-OFFSET @ <> if E-SYNTAX throw then
   s at STREAM-END {: end:n :} end s STR:LEN = if E-SYNTAX throw then
   end at > if s end 1- AT 10 = if end 1- else end then else end then {: cut:n :}
   cut at > if s cut 1- AT 13 = if cut 1- else cut then else cut then at - {: size:n :}
   s at size STR:SLICE ;
: PRESENT ( nullable<entry> -- ^entry ) MATCH nullable none OF E-REFERENCE throw ENDOF some OF ENDOF ;MATCH ;
STRUCTURE stream-fields OPAQUE DERIVE addr
   FIELD length str
   FIELD filter str
   FIELD parms str
;STRUCTURE
\ Of a key given twice the last value holds, here and in every dictionary, as
\ Poppler and qpdf read it.
: STREAM-FIELD ( str str ^stream-fields -- )
   {: key:str value:str f:^ :}
   key s" /Length" NAME= if value f STREAM-FIELDS-LENGTH ! exit then
   key s" /Filter" NAME= if value f STREAM-FIELDS-FILTER ! exit then
   key s" /DecodeParms" NAME= if value f STREAM-FIELDS-PARMS ! then ;
STRUCTURE object-stream-fields OPAQUE DERIVE addr
   FIELD stream stream-fields
   FIELD kind str
   FIELD count str
   FIELD first str
;STRUCTURE
: OBJECT-STREAM-FIELD ( str str ^object-stream-fields -- )
   {: key:str value:str f:^ :}
   key s" /Type" NAME= if value f OBJECT-STREAM-FIELDS-KIND ! exit then
   key s" /N" NAME= if value f OBJECT-STREAM-FIELDS-COUNT ! exit then
   key s" /First" NAME= if value f OBJECT-STREAM-FIELDS-FIRST ! exit then
   key s" /Encrypt" NAME= if value s" null" STR:= 0= if E-ENCRYPTED throw then exit then
   key value f OBJECT-STREAM-FIELDS-STREAM STREAM-FIELD ;
\ A value of an object stream's own dictionary. A reference there names no
\ object in an object stream (ISO 32000-1, 7.5.7), which could be this one.
: RAW-RESOLVED ( ^index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw DIRECT? if raw exit then
   raw c CURSOR:INIT c REF? 0= if raw exit then
   ix raw c REF-VALUE RAW-ENTRY MATCH nullable
      none OF s" null" exit ENDOF
      some OF {: e:^ :} ix e c RAW-OBJECT ENDOF
   ;MATCH c REF? if E-REFERENCE throw then c VALUE ;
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
   ix e c ix s STREAM-FIELDS-LENGTH @ value RAW-RESOLVED LENGTH-N RAW-DATA {: raw:str :}
   ix s STREAM-FIELDS-PARMS @ c value OBJECT-STREAM-PARMS
   ix s STREAM-FIELDS-FILTER @ value FLATE? if raw a scratch DECODING else raw then
   ix f OBJECT-STREAM-FIELDS-COUNT @ value RAW-RESOLVED UNSIGNED
   ix f OBJECT-STREAM-FIELDS-FIRST @ value RAW-RESOLVED UNSIGNED a scratch OBJECT-SLOTS ;
: READ-OBJECT-STREAM ( ^index ^entry ^ARENA:arena -- ^object-stream )
   {: ix:^ e:^ a:^ :} ARENA:NEW {: scratch:^ :}
   [: ix e a scratch STREAM-IN ;] [: scratch ARENA:RELEASE ;] finally ;
\ The stream a compressed entry E stands in. A found one's is a place in PLAIN,
\ counted down from -1, as the table may name an older stream of that number.
: CONTAINER ( ^index ^entry -- nullable<entry> )
   {: ix:^ e:^ :} e ENTRY-OFFSET @ {: at:n :}
   at 0< if ix INDEX-PLAIN @ -1 at - VEC:AT NULLABLE:SOME else ix at 0 PDF-REFERENCE:MAKE RAW-ENTRY then ;
: STORED ( ^index ^entry -- ^object-stream )
   {: ix:^ e:^ :}
   e ENTRY-DECODED @ MATCH nullable
      some OF ENDOF
      none OF
         ix INDEX-ARENA @ {: a:^ :} a ARENA:MARK {: mark:n :} ix INDEX-SCANNED @ {: scanned:bool :}
         [: ix e a READ-OBJECT-STREAM dup NULLABLE:SOME e ENTRY-DECODED ! ;]
         [: e ENTRY-DECODED @ NULLABLE:NONE = ix INDEX-SCANNED @ scanned xor 0= and if a mark ARENA:CUT then ;] finally
      ENDOF
   ;MATCH ;
: SLOT? ( ^object-stream ^entry -- bool )
   {: stream:^ e:^ :} stream OBJECT-STREAM-SLOTS @ {: slots:^ :} e ENTRY-GENERATION @ {: ordinal:n :}
   ordinal slots VEC:COUNT < if slots ordinal VEC:AT OBJECT-SLOT-NUMBER @ e ENTRY-NUMBER @ = else false then ;
: STORED? ( ^index ^entry -- bool )
   {: ix:^ e:^ :} e ENTRY-DECODED @ MATCH nullable
      some OF drop true ENDOF
      none OF [: ix e STORED drop ;] catch {: code:n :} code 0= if true else code DAMAGE? 0= if code throw then false then ENDOF
   ;MATCH ;
: SLOT-HOLDS? ( ^index ^entry -- bool )
   {: ix:^ e:^ :} ix e CONTAINER MATCH nullable
      none OF false ENDOF
      some OF {: home:^ :} ix home STORED? if ix home STORED e SLOT? else false then ENDOF
   ;MATCH ;
: COMPRESSED-OBJECT ( ^index ^entry ^CURSOR:cursor -- )
   {: ix:^ e:^ c:^ :}
   ix ix e CONTAINER PRESENT STORED {: stream:^ :}
   stream OBJECT-STREAM-SLOTS @ {: slots:^ :} e ENTRY-GENERATION @ {: ordinal:n :}
   slots ordinal VEC:AT OBJECT-SLOT-OFFSET @ {: at:n :}
   stream OBJECT-STREAM-DATA @ {: bytes:str :}
   ordinal 1+ slots VEC:COUNT < if slots ordinal 1+ VEC:AT OBJECT-SLOT-OFFSET @
   else bytes STR:LEN then {: end:n :}
   bytes at end at - STR:SLICE c CURSOR:INIT ;
: FOUND-IN ( ^index n ^VEC:vector<entry> -- )
   {: ix:^ at:n out:^ :} ix INDEX-PLAIN @ at VEC:AT {: home:^ :}
   ix home STORED OBJECT-STREAM-SLOTS @ {: slots:^ :}
   slots VEC:COUNT 0 ?do i PAUSE-AT out VEC:PUSH {: e:^ :}
      slots i VEC:AT OBJECT-SLOT-NUMBER @ e ENTRY-NUMBER ! i e ENTRY-GENERATION ! -1 at - e ENTRY-OFFSET !
      2 e ENTRY-KIND ! home ENTRY-SECTION @ e ENTRY-SECTION ! NULLABLE:NONE e ENTRY-DECODED !
   loop ;
\ Every object there is, the ones in object streams too. A stream that cannot
\ be read is an error: what it held is not known.
: FIND-ALL ( ^index -- )
   {: ix:^ :} ix INDEX-GATHERED @ if exit then ix FIND-PLAIN
   ix INDEX-PLAIN @ {: plain:^ :} ix INDEX-STREAMS @ {: streams:^ :}
   streams VEC:COUNT 0= if plain else
      ix INDEX-ARENA @ {: a:^ :} a ARENA:ALLOCATOR 0 [type] entry VEC:NEW {: all:^ :}
      plain VEC:COUNT 0 ?do i PAUSE-AT plain i VEC:AT @ all VEC:PUSH ! loop
      streams VEC:COUNT 0 ?do TASK:PAUSE ix streams i VEC:AT @ all FOUND-IN loop
      all a ORDER
   then ix INDEX-FOUND ! true ix INDEX-GATHERED ! ;
\ Where the index keeps the object REF names: its row in the table when the
\ table is right about it, then the found ones; -1 when there is none, which
\ makes the reference null (ISO 32000-1, 7.3.10). A free row is none, and so is
\ one of a type a later PDF may bring (7.5.8.3).
: PLACE ( ^index reference -- n )
   {: ix:^ ref:reference :} ref PDF-REFERENCE:UNMAKE {: num:n gen:n :} ix INDEX-ENTRIES @ {: rows:^ :}
   rows num SEARCH {: k:n :}
   k 0 >= if rows k VEC:AT {: e:^ :} e ENTRY-KIND @ {: kind:n :}
      kind 1 = if ix e gen RAW-HOLDS? if k exit then
      else kind 2 <> if -1 exit then gen 0= if ix e SLOT-HOLDS? if k exit then then then then
   num 0= if -1 exit then
   ix FIND-ALL ix INDEX-FOUND @ num SEARCH {: at:n :} at 0< if -1 exit then
   ix INDEX-FOUND @ at VEC:AT {: e:^ :}
   e ENTRY-KIND @ 2 = if 0 else e ENTRY-GENERATION @ then gen = if rows VEC:COUNT at + else -1 then ;
: PLACE-ENTRY ( ^index n -- ^entry )
   {: ix:^ at:n :} ix INDEX-ENTRIES @ VEC:COUNT {: rows:n :}
   at rows < if ix at INDEX-ROW else ix INDEX-FOUND @ at rows - VEC:AT then ;
\ REF is null, but the table lists it, or there is no table to say that it
\ never was: a page or its contents may be lost, so neither is passed over.
: LOST? ( ^index reference -- bool )
   {: ix:^ ref:reference :} ix ref PLACE 0 >= if false exit then
   ix INDEX-RECOVERED @ if true exit then
   ix INDEX-ENTRIES @ ref PDF-REFERENCE:UNMAKE drop SEARCH 0 >= ;
\ A table that cannot be read, or whose root is nowhere, says nothing of the
\ others. With no trailer to name it, the last catalog is the root.
: RECOVER ( ^index -- )
   {: ix:^ :} ix INDEX-ARENA @ ARENA:ALLOCATOR 0 [type] entry VEC:NEW ix INDEX-ENTRIES ! true ix INDEX-RECOVERED !
   ix FIND-PLAIN ix INDEX-ENCRYPTED @ if E-ENCRYPTED throw then
   ix INDEX-FOUND-ROOT @ {: root:reference :} root ix INDEX-ROOT !
   ix root PLACE 0< if E-SYNTAX throw then ;
: READ-TABLE ( ^index ^CURSOR:cursor -- )
   {: ix:^ c:^ :} ix INDEX-SOURCE @ c CURSOR:INIT
   c ix ix INDEX-SOURCE @ TAIL-OFFSET SECTIONS ix INDEX-ENTRIES @ ix INDEX-ARENA @ ORDER ix INDEX-ENTRIES ! ;
\ What a server or mail program put before the header is no part of the file,
\ whose places count from the header, looked for in the first 1024 bytes.
: FROM-HEADER ( str -- str )
   {: s:str :} s 0 s STR:LEN 1024 min STR:SLICE s" %PDF-" STR:FIND-SUB MATCH option
      none OF s ENDOF
      some OF IDX>N {: at:n :} s at s STR:LEN at - STR:SLICE ENDOF
   ;MATCH ;
public
\ Read the cross-reference index, of tables, streams or both, including
\ previous revisions. Its immutable source must outlive the caller's arena.
: INDEX ( str ^ARENA:arena -- ^index )
   {: s:str a:^ :}
   a ARENA:ALLOCATOR [type] index ALLOC:NEW {: ix:^ :} s FROM-HEADER ix INDEX-SOURCE ! a ix INDEX-ARENA !
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW ix INDEX-ENTRIES ! a CURSOR-IN {: c:^ :}
   [: ix c READ-TABLE ;] catch {: code:n :}
   code 0<> if code DAMAGE? 0= if code throw then ix RECOVER ix exit then
   ix ix INDEX-ROOT @ PLACE 0< if ix RECOVER then ix ;
: ROOT ( ^index -- reference ) INDEX-ROOT @ ;
\ A live object is either at a file offset (index 0, false) or in an
\ object stream (stream object number, ordinal in that stream, true).
: LOCATION ( ^index reference -- n n bool )
   {: ix:^ ref:reference :} ix ref PLACE {: at:n :} at 0< if E-REFERENCE throw then ix at PLACE-ENTRY {: e:^ :}
   e ENTRY-KIND @ 2 = if ix e CONTAINER PRESENT ENTRY-NUMBER @ e ENTRY-GENERATION @ true else e ENTRY-OFFSET @ 0 false then ;
\ Borrow an ordinary object body, or null for a reference to none. Compressed
\ objects borrow only their exact extent in a once-decoded object stream; they
\ have no endobj. Cache and backing mappings belong to the index's arena, not
\ the cursor.
: OBJECT ( ^index reference ^CURSOR:cursor -- )
   {: ix:^ ref:reference c:^ :} ix ref PLACE {: at:n :} at 0< if s" null" c CURSOR:INIT exit then
   ix at PLACE-ENTRY {: e:^ :} e ENTRY-KIND @ 2 = if ix e c COMPRESSED-OBJECT else ix e c RAW-OBJECT then ;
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
\ KIND is 1 for a page, 2 for a node and 0 for a kid that is null. PLACE is the
\ object's index entry.
STRUCTURE page-frame DERIVE addr
   FIELD view page
   FIELD place n
   FIELD type str
   FIELD list str
   FIELD kids str
   FIELD kind n
   FIELD next n
;STRUCTURE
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
      name key NAME= if value else found then
   again ;

private
\ The value a dictionary member stands for; an absent one stays empty.
: RESOLVED ( ^index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw DIRECT? if raw exit then
   ix raw c RESOLVE c VALUE ;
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
\ The catalog is the trailer's /Root whatever its /Type says.
: PAGE-ROOT ( ^index ^CURSOR:cursor ^CURSOR:cursor -- reference )
   {: ix:^ c:^ value:^ :} ix ix ROOT c OBJECT ix c VALUE s" /Pages" c MEMBER value REF-VALUE ;
: PAGE-FIELD ( str str ^index ^page-frame ^CURSOR:cursor -- )
   {: key:str value:str ix:^ f:^ c:^ :} f PAGE-FRAME-VIEW {: p:^ :}
   key s" /Type" NAME= if ix value c RESOLVED f PAGE-FRAME-TYPE ! exit then
   key s" /Kids" NAME= if value f PAGE-FRAME-LIST ! exit then
   value s" null" STR:= if exit then
   key s" /Resources" NAME= if ix value c p PDF-PAGE:RESOURCES INHERITABLE! exit then
   key s" /MediaBox" NAME= if ix value c p PDF-PAGE:MEDIA-BOX INHERITABLE! exit then
   key s" /CropBox" NAME= if ix value c p PDF-PAGE:CROP-BOX INHERITABLE! exit then
   key s" /Rotate" NAME= if ix value c p PDF-PAGE:ROTATE INHERITABLE! exit then
   key s" /Contents" NAME= if value p PDF-PAGE:CONTENTS ! exit then ;
\ A page or node without a right /Type (7.7.3.2) is told by its /Kids.
: NODE-KIND ( ^page-frame -- n )
   {: f:^ :} f PAGE-FRAME-TYPE @ {: type:str :}
   type s" /Page" NAME= if 1 exit then f PAGE-FRAME-LIST @ STR:LEN 0<> if 2 exit then
   type s" /Pages" NAME= if E-SYNTAX throw then 1 ;
: PAGE-BOXES ( ^page -- )
   {: p:^ :} p PDF-PAGE:MEDIA-BOX @ STR:LEN 0= if E-SYNTAX throw then
   p PDF-PAGE:CROP-BOX @ STR:LEN 0= if p PDF-PAGE:MEDIA-BOX @ p PDF-PAGE:CROP-BOX ! then ;
: EMPTY-PAGE ( reference -- page ) 0 0 s" " s" " s" " s" " s" " PDF-PAGE:MAKE ;
\ What a page or node says itself; INHERIT then gives it the rest.
: READ-NODE ( ^index reference ^page-frame ^CURSOR:cursor ^CURSOR:cursor -- )
   {: ix:^ ref:reference f:^ c:^ value:^ :}
   ref EMPTY-PAGE f PAGE-FRAME-VIEW ! s" " f PAGE-FRAME-TYPE ! s" " f PAGE-FRAME-LIST !
   ix ref c OBJECT c CURSOR:POSITION {: at:n :}
   c TEXT s" null" STR:= if 0 f PAGE-FRAME-KIND ! exit then c at CURSOR:SEEK
   c [: ix f value PAGE-FIELD ;] DICT-EACH
   f NODE-KIND dup f PAGE-FRAME-KIND ! 1 = if exit then
   ix f PAGE-FRAME-LIST @ c RESOLVED dup f PAGE-FRAME-KIDS !
   c CURSOR:INIT c s" [" EXPECT c CURSOR:POSITION f PAGE-FRAME-NEXT ! ;
: INHERIT! ( str ^str -- ) {: value:str slot:^ :} slot @ STR:LEN 0= if value slot ! then ;
: INHERIT ( ^page ^page -- )
   {: from:^ p:^ :}
   from PDF-PAGE:RESOURCES @ p PDF-PAGE:RESOURCES INHERIT! from PDF-PAGE:MEDIA-BOX @ p PDF-PAGE:MEDIA-BOX INHERIT!
   from PDF-PAGE:CROP-BOX @ p PDF-PAGE:CROP-BOX INHERIT! from PDF-PAGE:ROTATE @ p PDF-PAGE:ROTATE INHERIT! ;
: DECLARED-IN ( ^index ^ARENA:arena -- n )
   {: ix:^ a:^ :} a CURSOR-IN {: c:^ :}
   ix ix c a CURSOR-IN PAGE-ROOT c OBJECT c VALUE {: dict:str :}
   ix ix dict s" /Count" c MEMBER c RESOLVED UNSIGNED ;
public
\ The count the root node says it has, which a file can say wrong: PAGES-EACH
\ counts the pages there are.
: DECLARED-PAGES ( ^index -- n )
   {: ix:^ :} ARENA:NEW {: a:^ :}
   [: ix a DECLARED-IN ;] [: a ARENA:RELEASE ;] finally ;
private
\ What the walk has made of an index entry: FIRST is the ordinal of a page's
\ first place and PARENT the place after its parent's, or FIRST is one of the
\ two below. Zero is unseen. KEPT is the place after the page's in the walk's
\ KEPT, where a page that stands again is, so that it is read twice at most.
STRUCTURE page-slot DERIVE addr
   FIELD first u32
   FIELD parent u32
   FIELD kept u32
;STRUCTURE
$FFFFFFFF constant NODE-OPEN
$FFFFFFFE constant NODE-SPENT
\ The walk of a page tree. Each object is a node once and each /Kids array one
\ node's, so the pages are no more than the references the file holds.
STRUCTURE page-walk DERIVE addr
   FIELD index ^index
   FIELD stack ^VEC:vector<page-frame>
   FIELD slots ^VEC:vector<page-slot>
   FIELD kept ^VEC:vector<page>
   FIELD cursor ^CURSOR:cursor
   FIELD value ^CURSOR:cursor
   FIELD total n
;STRUCTURE
: NEW-WALK ( ^index ^ARENA:arena -- ^page-walk )
   {: ix:^ a:^ :} a ARENA:ALLOCATOR {: al:^ :} al [type] page-walk ALLOC:NEW {: w:^ :}
   ix w PAGE-WALK-INDEX ! a CURSOR-IN w PAGE-WALK-CURSOR ! a CURSOR-IN w PAGE-WALK-VALUE !
   al 0 [type] page-frame VEC:NEW w PAGE-WALK-STACK ! al 0 [type] page VEC:NEW w PAGE-WALK-KEPT !
   al ix INDEX-ENTRIES @ VEC:COUNT [type] page-slot VEC:NEW-N w PAGE-WALK-SLOTS ! w ;
: STACK-LAST ( ^VEC:vector<page-frame> -- ^page-frame ) dup VEC:COUNT 1- VEC:AT ;
: STACK-DROP ( ^VEC:vector<page-frame> -- ) dup VEC:COUNT 1- VEC:RESIZE-N ;
\ An object that the table gives wrong has its place after the table's rows.
: SLOT-AT ( ^page-walk n -- ^page-slot )
   {: w:^ at:n :} w PAGE-WALK-SLOTS @ {: slots:^ :}
   at slots VEC:COUNT >= if slots at 1+ VEC:RESIZE-N then slots at VEC:AT ;
: CLAIM-KIDS ( ^page-walk str -- )
   {: w:^ raw:str :} raw DIRECT? if exit then
   w w PAGE-WALK-INDEX @ raw w PAGE-WALK-VALUE @ REF-VALUE PLACE SLOT-AT PAGE-SLOT-FIRST {: slot:^ :}
   slot @ 0<> if E-REFERENCE throw then NODE-SPENT slot ! ;
\ A page met again under the same node is the same page; under another one it
\ inherits what that node gives.
: FIRST-PLACE ( ^page-walk ^page-slot n -- n )
   {: w:^ slot:^ parent:n :} w PAGE-WALK-TOTAL @ 1+ {: here:n :}
   slot PAGE-SLOT-FIRST @ 0= if here >U32 slot PAGE-SLOT-FIRST ! parent >U32 slot PAGE-SLOT-PARENT ! here exit then
   slot PAGE-SLOT-PARENT @ parent = if slot PAGE-SLOT-FIRST @ else here then ;
\ The page or node REF at SLOT, read or as it was kept.
: LOAD-NODE ( ^page-walk reference ^page-slot ^page-frame -- )
   {: w:^ ref:reference slot:^ f:^ :} w PAGE-WALK-KEPT @ {: kept:^ :}
   slot PAGE-SLOT-KEPT @ 0<> if kept slot PAGE-SLOT-KEPT @ 1- VEC:AT @ f PAGE-FRAME-VIEW ! 1 f PAGE-FRAME-KIND ! exit then
   w PAGE-WALK-INDEX @ ref f w PAGE-WALK-CURSOR @ w PAGE-WALK-VALUE @ READ-NODE
   f PAGE-FRAME-KIND @ 1 = slot PAGE-SLOT-FIRST @ 0<> and if
      f PAGE-FRAME-VIEW @ kept VEC:PUSH ! kept VEC:COUNT >U32 slot PAGE-SLOT-KEPT ! then ;
\ A node that stands open above is a loop, which Poppler and qpdf pass over.
: ENTER ( ^page-walk reference -- )
   {: w:^ ref:reference :} w PAGE-WALK-INDEX @ ref PLACE {: at:n :}
   at 0< if w PAGE-WALK-INDEX @ ref LOST? if E-REFERENCE throw then exit then w at SLOT-AT {: slot:^ :}
   slot PAGE-SLOT-FIRST @ NODE-OPEN = if exit then
   slot PAGE-SLOT-FIRST @ NODE-SPENT = if E-REFERENCE throw then
   w PAGE-WALK-STACK @ {: stack:^ :} stack VEC:COUNT {: above:n :}
   stack VEC:PUSH {: f:^ :} at f PAGE-FRAME-PLACE ! w ref slot f LOAD-NODE
   f PAGE-FRAME-KIND @ {: kind:n :} kind 0= if stack STACK-DROP exit then
   above 0= if 0 else stack above 1- VEC:AT {: parent:^ :}
      parent PAGE-FRAME-VIEW f PAGE-FRAME-VIEW INHERIT parent PAGE-FRAME-PLACE @ 1+ then {: home:n :}
   kind 1 = if f PAGE-FRAME-VIEW PAGE-BOXES w slot home FIRST-PLACE f PAGE-FRAME-VIEW PDF-PAGE:FIRST ! exit then
   NODE-OPEN slot PAGE-SLOT-FIRST ! w f PAGE-FRAME-LIST @ CLAIM-KIDS ;
\ The next kid of the node F, or the node's end.
: NEXT-KID ( ^page-walk ^page-frame -- )
   {: w:^ f:^ :} w PAGE-WALK-CURSOR @ {: c:^ :}
   f PAGE-FRAME-KIDS @ c CURSOR:INIT c f PAGE-FRAME-NEXT @ CURSOR:SEEK
   c LAYOUT c CURSOR:PEEK 93 = if
      NODE-SPENT w f PAGE-FRAME-PLACE @ SLOT-AT PAGE-SLOT-FIRST ! w PAGE-WALK-STACK @ STACK-DROP exit then
   c REF {: kid:reference :} c CURSOR:POSITION f PAGE-FRAME-NEXT !
   w kid ENTER ;
: PAGES-IN ( ^index [ ^page -- ] ^ARENA:arena -- n )
   {: ix:^ sink a:^ :} ix a NEW-WALK {: w:^ :} w PAGE-WALK-STACK @ {: stack:^ :}
   w ix w PAGE-WALK-CURSOR @ w PAGE-WALK-VALUE @ PAGE-ROOT ENTER
   stack VEC:COUNT 0= if E-SYNTAX throw then
   begin stack VEC:COUNT 0<> while
      stack STACK-LAST {: f:^ :}
      f PAGE-FRAME-KIND @ 1 = if
         1 w PAGE-WALK-TOTAL +! w PAGE-WALK-TOTAL @ f PAGE-FRAME-VIEW PDF-PAGE:ORDINAL !
         f PAGE-FRAME-VIEW sink execute stack STACK-DROP
      else 0 TASK:HALT-UNWIND w f NEXT-KID then
   repeat w PAGE-WALK-TOTAL @ ;
public
\ Iterative ordered traversal with inherited values and one callback per
\ leaf occurrence. The pages are the ones /Kids leads to, each with what the
\ nodes on the way down give it: neither /Count nor /Parent is read, as no
\ reader needs either to be right. A repeated leaf under the same node has its
\ original ordinal in FIRST. The lent page record is reused; its spans live
\ with the index. A malformed tree throws, so a caller commits output only
\ after completion. Scratch is a depth stack and one slot per index entry.
: PAGES-EACH ( ^index [ ^page -- ] -- n )
   {: ix:^ sink :} ARENA:NEW {: a:^ :}
   [: ix sink a PAGES-IN ;] [: a ARENA:RELEASE ;] finally ;
private
: FILTER-ID ( str -- n )
   {: name:str :}
   name s" /FlateDecode" NAME= if 1 exit then
   name s" /ASCIIHexDecode" NAME= if 2 exit then
   name s" /ASCII85Decode" NAME= if 3 exit then
   name s" /RunLengthDecode" NAME= if 4 exit then
   name s" /LZWDecode" NAME= if 5 exit then E-STREAM-FORM throw ;
: FILTER+ ( ^index str ^CURSOR:cursor ^VEC:vector<stage> -- )
   {: ix:^ raw:str c:^ ss:^ :}
   raw STR:LEN 0= raw s" null" STR:= or if exit then
   raw c CURSOR:INIT c TEXT {: first:str :}
   first s" [" STR:= if
      begin ix c ELEMENT dup s" ]" STR:= 0= while FILTER-ID ss STAGE+ repeat drop
   else first FILTER-ID ss STAGE+ then
   c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then ;
\ The filters that only spell bytes take no parameters.
: DECODE-PARM ( str str ^index ^stage ^CURSOR:cursor -- )
   {: key:str value:str ix:^ s:^ c:^ :}
   key s" /Predictor" NAME= if ix value c RESOLVED UNSIGNED 1 <> if E-STREAM-FORM throw then exit then
   key s" /EarlyChange" NAME= if
      s STAGE-FILTER @ 5 <> if E-STREAM-FORM throw then
      ix value c RESOLVED UNSIGNED dup 1 > if E-SYNTAX throw then s STAGE-EARLY ! then ;
: STAGE-PARMS ( ^index str ^stage ^ARENA:arena -- )
   {: ix:^ raw:str s:^ a:^ :} raw s" null" STR:= if exit then
   a CURSOR-IN {: c:^ :} a CURSOR-IN {: value:^ :} raw c CURSOR:INIT
   s STAGE-FILTER @ dup 1 = swap 5 = or if c [: ix s value DECODE-PARM ;] DICT-EACH
   else c s" <<" EXPECT c s" <<" VALUE-REST then
   c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then ;
\ An array gives each filter its own, null or a dictionary, and a filter past
\ its end has none; a dictionary alone is a sole filter's.
: PARMS+ ( ^index str ^CURSOR:cursor ^VEC:vector<stage> ^ARENA:arena -- )
   {: ix:^ raw:str c:^ ss:^ a:^ :}
   raw STR:LEN 0= raw s" null" STR:= or if exit then
   raw c CURSOR:INIT c TEXT s" [" STR:= 0= if
      ss VEC:COUNT 1 <> if E-STREAM-FORM throw then ix raw ss 0 VEC:AT a STAGE-PARMS exit then
   0 begin {: at:n :} ix c ELEMENT {: dict:str :} dict s" ]" STR:= 0= while
      at ss VEC:COUNT >= if E-STREAM-FORM throw then
      ix dict ss at VEC:AT a STAGE-PARMS at 1+
   repeat c TOKEN drop STR:LEN 0<> if E-STREAM-FORM throw then ;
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
   ix ref PLACE {: at:n :} at 0< if E-SYNTAX throw then
   ix at PLACE-ENTRY {: e:^ :} e ENTRY-KIND @ 2 = if E-SYNTAX throw then
   ix e c RAW-OBJECT c [: f STREAM-FIELD ;] DICT-EACH
   ix e c ix f STREAM-FIELDS-LENGTH @ value RESOLVED LENGTH-N RAW-DATA
   ix f STREAM-FIELDS-FILTER @ value RESOLVED ix f STREAM-FIELDS-PARMS @ value RESOLVED ;
public
\ The exact encoded bytes, then the values of /Filter and /DecodeParms, empty
\ when absent; an element of either array may still be a reference. All borrow
\ from the index: no decoding or copy, even for image codecs not handled here.
: ENCODED-STREAM ( ^index reference -- str str str )
   {: ix:^ ref:reference :} ARENA:NEW {: a:^ :}
   [: ix ref a STREAM-SOURCE ;] [: a ARENA:RELEASE ;] finally ;
public
\ Borrow encoded source and open one independent pull decoder. The owner
\ releases the libz state even on refusal; raw streams need no decoder.
: STREAM-OPEN ( ^index str str str ^ARENA:arena -- ^stream-reader )
   {: ix:^ raw:str filter:str parms:str a:^ :}
   a CURSOR-IN {: c:^ :} a NEW-STAGES {: ss:^ :}
   ix filter c ss FILTER+ ix parms c ss a PARMS+ raw ss a CHAIN ;
private
: DECODE-IN ( ^index str str str [ str -- ] ^ARENA:arena -- n )
   {: ix:^ raw:str filter:str parms:str sink a:^ :}
   ix raw filter parms a STREAM-OPEN {: r:^ :}
   r STREAM-READER-STAGES @ 0 VEC:AT STAGE-FILTER @ 0= if raw sink RAW-EACH exit then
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
: CONTENTS-IN ( ^index str [ str -- ] ^ARENA:arena -- n )
   {: ix:^ contents:str sink a:^ :}
   contents STR:LEN 0= contents s" null" STR:= or if 0 exit then
   a CURSOR-IN {: c:^ :} contents c CURSOR:INIT
   c TEXT s" [" STR:= if
      ix c sink ARRAY-CONTENTS c TOKEN drop STR:LEN 0<> if E-SYNTAX throw then exit
   then
   contents c REF-VALUE {: ref:reference :} ix ref c OBJECT
   c TEXT {: first:str :}
   first s" [" STR:= if ix c sink ARRAY-CONTENTS exit then
   first s" null" STR:= if ix ref LOST? if E-REFERENCE throw then 0 exit then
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
