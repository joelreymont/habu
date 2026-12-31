\ PDF object syntax on borrowed bytes. The lexer owns no token text and
\ uses no recursive calls even for balanced literal strings. Cross references
\ and streams are read by location, never by scanning for "obj" in data.
require src/lib/cursor.f
require src/lib/error.f
require src/lib/string.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/sort.f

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
: LAYOUT ( ^CURSOR:cursor -- )
   {: c:^ :}
   begin c CURSOR:PEEK {: ch:n :}
      ch SPACE? if c CURSOR:NEXT drop true
      else ch 37 = if
         begin c CURSOR:PEEK dup 0 >= over 10 <> and swap 13 <> and while c CURSOR:NEXT drop repeat true
      else false then then
   while repeat ;
: UNTIL-DELIMITER ( ^CURSOR:cursor -- )
   {: c:^ :} begin c CURSOR:PEEK DELIMITER? 0= while c CURSOR:NEXT drop repeat ;
: BALANCED ( ^CURSOR:cursor -- )
   {: c:^ :}
   1 begin dup 0 > while {: depth:n :}
      c CURSOR:NEXT {: ch:n :}
      ch 92 = if c CURSOR:NEXT drop depth
      else ch 40 = if depth 1+ else ch 41 = if depth 1- else depth then then then
   repeat drop ;
: HEX? ( n -- bool ) {: ch:n :} ch 48 >= ch 57 <= and ch 65 >= ch 70 <= and or ch 97 >= ch 102 <= and or ;
: HEX-END ( ^CURSOR:cursor -- )
   {: c:^ :} begin c CURSOR:NEXT dup 62 <> while
      dup HEX? swap SPACE? or 0= if E-SYNTAX throw then
   repeat drop ;
: KIND ( ^CURSOR:cursor -- token-kind )
   {: c:^ :} c CURSOR:PEEK -1 = if construct token-kind eof exit then
   c CURSOR:NEXT {: ch:n :}
   ch 47 = if c UNTIL-DELIMITER construct token-kind name exit then
   ch 40 = if c BALANCED construct token-kind literal exit then
   ch 60 = if c CURSOR:PEEK 60 = if c CURSOR:NEXT drop construct token-kind dict-open
      else c HEX-END construct token-kind hex-string then exit then
   ch 62 = if c CURSOR:NEXT 62 <> if E-SYNTAX throw then construct token-kind dict-close exit then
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

\ Classic cross-reference index. Only offsets and generations are kept;
\ object bodies remain in their seekable source. No recovery scan through
\ stream bytes. Incremental and compressed xrefs follow in the same index.
public
-9486 s" unsupported PDF cross-reference form" ERROR:CODE E-XREF-FORM
-9487 s" PDF indirect object does not match its cross reference" ERROR:CODE E-REFERENCE
STRUCTURE reference FIELD number n FIELD generation n ;STRUCTURE
STRUCTURE entry OPAQUE DERIVE addr
   FIELD number n
   FIELD generation n
   FIELD offset n
   FIELD free bool
   FIELD section n
;STRUCTURE
STRUCTURE index OPAQUE DERIVE addr
   FIELD source str
   FIELD entries ^VEC:vector<entry>
   FIELD root reference
   FIELD size n
   FIELD section n
;STRUCTURE

private
: AT ( str n -- n ) {: s:str i:n :} s STR:DATA i + c@ ;
: BACK-SPACE ( str n -- n )
   {: s:str i:n :} i begin dup 0 > if s over 1- AT SPACE? else false then while 1- repeat ;
: BACK-NUMBER ( str n -- n )
   {: s:str i:n :} i begin dup 0 > if s over 1- AT dup 48 >= swap 57 <= and else false then while 1- repeat ;
: TAIL-OFFSET ( str -- n )
   {: s:str :}
   s STR:LEN 8 < if E-SYNTAX throw then
   s 0 5 STR:SLICE s" %PDF-" STR:= 0= if E-SYNTAX throw then
   s s STR:LEN BACK-SPACE {: last:n :}
   last 5 < if E-SYNTAX throw then
   s last 5 - 5 STR:SLICE s" %%EOF" STR:= 0= if E-SYNTAX throw then
   s last 5 - BACK-SPACE {: end:n :} end last 5 - = if E-SYNTAX throw then
   s end BACK-NUMBER {: start:n :}
   start end = if E-SYNTAX throw then
   s start BACK-SPACE {: marker:n :}
   marker start = marker 9 < or if E-SYNTAX throw then
   marker 9 > if s marker 10 - AT SPACE? 0= if E-SYNTAX throw then then
   s marker 9 - 9 STR:SLICE s" startxref" STR:= 0= if E-SYNTAX throw then
   s start end start - STR:SLICE UNSIGNED ;
: TEXT ( ^CURSOR:cursor -- str ) TOKEN drop ;
: EXPECT ( ^CURSOR:cursor str -- )
   {: c:^ wanted:str :} c TEXT wanted STR:= 0= if E-SYNTAX throw then ;
: INTEGER ( ^CURSOR:cursor -- n ) TEXT UNSIGNED ;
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
      first i + e ENTRY-NUMBER ! gen e ENTRY-GENERATION ! offset e ENTRY-OFFSET ! free e ENTRY-FREE !
      ix INDEX-SECTION @ e ENTRY-SECTION !
   loop ;
\ All effective entries stand in increasing object-number order. Newest
\ sections are read first, and an explicit free entry hides an older one.
: INDEX-ROW ( ^index n -- ^entry ) {: ix:^ at:n :} ix INDEX-ENTRIES @ at VEC:AT ;
: LOOKUP ( ^index n -- ^entry )
   {: ix:^ num:n :}
   ix INDEX-ENTRIES @ VEC:COUNT {: count:n :}
   0 count [: ix swap INDEX-ROW ENTRY-NUMBER @ num < ;] SORT:PARTITION-POINT {: at:n :}
   at count >= if E-REFERENCE throw then ix at INDEX-ROW {: e:^ :}
   e ENTRY-NUMBER @ num <> if E-REFERENCE throw then e ;
: BEFORE? ( ^VEC:vector<entry> n n -- bool )
   {: es:^ a:n b:n :}
   es a VEC:AT ENTRY-NUMBER @ {: x:n :} es b VEC:AT ENTRY-NUMBER @ {: y:n :}
   x y = if a b < else x y < then ;
: MERGE ( ^VEC:vector<entry> ^VEC:vector<n> ^VEC:vector<entry> -- )
   {: es:^ sorted:^ out:^ :}
   -1 -1 sorted VEC:COUNT 0 ?do {: last:n section:n :}
      sorted i VEC:AT @ es swap VEC:AT {: e:^ :}
      e ENTRY-NUMBER @ {: num:n :} e ENTRY-SECTION @ {: sec:n :}
      num last <> if e @ out VEC:PUSH !
      else section sec = if E-SYNTAX throw then then
      num sec
   loop 2drop ;
: ORDER ( ^index ^ARENA:arena -- )
   {: ix:^ a:^ :} ix INDEX-ENTRIES @ {: es:^ :}
   true es VEC:COUNT 1 > if es VEC:COUNT 1 ?do
      es i 1- VEC:AT ENTRY-NUMBER @ es i VEC:AT ENTRY-NUMBER @ < and loop then
   if exit then
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: sorted:^ :}
   es VEC:COUNT 0 ?do i sorted VEC:PUSH ! loop
   sorted VEC:COUNT 1 > if sorted 0 VEC:AT sorted VEC:COUNT
      [: es -rot BEFORE? ;] SORT:SORT! then
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW {: out:^ :}
   es sorted out MERGE
   out ix INDEX-ENTRIES ! es VEC:DELETE sorted VEC:DELETE ;
: TABLE ( ^CURSOR:cursor ^index -- )
   {: c:^ ix:^ :}
   c TEXT s" xref" STR:= 0= if E-XREF-FORM throw then
   begin c TEXT dup s" trailer" STR:= 0= while
      UNSIGNED c INTEGER {: first:n count:n :} c ix first count SUBSECTION
   repeat drop ;
\ Skip one already-read value. Containers are balanced iteratively; an
\ indirect reference is recognized without consuming the next dictionary key.
: DIGITS? ( str -- bool )
   {: s:str :} s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do s i AT dup 48 < swap 57 > or if false unloop exit then loop true ;
: VALUE-REST ( ^CURSOR:cursor str -- )
   {: c:^ first:str :}
   first s" [" STR:= first s" <<" STR:= or if
      1 begin dup 0 > while {: depth:n :}
         c TOKEN {: tok:str kind :} tok STR:LEN 0= if E-SYNTAX throw then
         tok s" [" STR:= tok s" <<" STR:= or if depth 1+
         else tok s" ]" STR:= tok s" >>" STR:= or if depth 1- else depth then then
      repeat drop exit
   then
   first DIGITS? if c CURSOR:POSITION {: at:n :} c TEXT DIGITS? if
      c TEXT s" R" STR:= if exit then then c at CURSOR:SEEK then ;
: TRAILER ( ^CURSOR:cursor ^index -- n )
   {: c:^ ix:^ :} c s" <<" EXPECT
   false false -1 begin {: rooted:bool sized:bool prev:n :}
      c TEXT {: key:str :}
      key s" >>" STR:= if sized 0= if E-SYNTAX throw then prev exit then
      key STR:LEN 1 < if E-SYNTAX throw then key 0 AT 47 <> if E-SYNTAX throw then
      key s" /XRefStm" STR:= if E-XREF-FORM throw then
      key s" /Prev" STR:= if prev -1 <> if E-SYNTAX throw then rooted sized c INTEGER
      else key s" /Root" STR:= if rooted if E-SYNTAX throw then
         c REF {: root :} ix INDEX-ROOT @ PDF-REFERENCE:UNMAKE drop 0= if root ix INDEX-ROOT ! then
         true sized prev
      else key s" /Size" STR:= if sized if E-SYNTAX throw then c INTEGER {: size:n :}
         size 1 < if E-SYNTAX throw then ix INDEX-SECTION @ 0= if size ix INDEX-SIZE ! then
         rooted true prev
      else c c TEXT VALUE-REST rooted sized prev then then then
   again ;
: SECTIONS ( ^CURSOR:cursor ^index n -- )
   {: c:^ ix:^ latest:n :}
   0 ix INDEX-SECTION ! latest begin dup 0 >= while {: offset:n :}
      c offset CURSOR:SEEK c ix TABLE c ix TRAILER {: prev:n :}
      prev offset >= if E-XREF-FORM throw then
      ix INDEX-SECTION dup @ 1+ swap ! prev
   repeat drop ;

public
\ Read a classic cross-reference index including previous revisions. Its
\ immutable source must outlive the caller's arena.
: INDEX ( str ^ARENA:arena -- ^index )
   {: s:str a:^ :}
   a ARENA:ALLOCATOR [type] index ALLOC:NEW {: ix:^ :}
   s ix INDEX-SOURCE !
   a ARENA:ALLOCATOR 0 [type] entry VEC:NEW ix INDEX-ENTRIES !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   s c CURSOR:INIT c ix s TAIL-OFFSET SECTIONS ix a ORDER
   ix INDEX-SIZE @ 1 < if E-SYNTAX throw then
   ix INDEX-ENTRIES @ VEC:COUNT 0 ?do ix i INDEX-ROW ENTRY-NUMBER @ ix INDEX-SIZE @ >= if E-SYNTAX throw then loop
   ix INDEX-ROOT @ PDF-REFERENCE:UNMAKE {: number:n generation:n :}
   ix number LOOKUP {: e:^ :}
   e ENTRY-FREE @ e ENTRY-GENERATION @ generation <> or if E-REFERENCE throw then ix ;
: ROOT ( ^index -- reference ) INDEX-ROOT @ ;
\ A cursor at an object's body; verify header identity before answering. The
\ source and index remain immutable; the caller supplies the cursor record.
: OBJECT ( ^index reference ^CURSOR:cursor -- )
   {: ix:^ ref:reference c:^ :}
   ref PDF-REFERENCE:UNMAKE {: num:n gen:n :}
   ix num LOOKUP {: e:^ :}
   e ENTRY-FREE @ e ENTRY-GENERATION @ gen <> or if E-REFERENCE throw then
   ix INDEX-SOURCE @ c CURSOR:INIT c e ENTRY-OFFSET @ CURSOR:SEEK
   c INTEGER num <> c INTEGER gen <> or if E-REFERENCE throw then c s" obj" EXPECT ;
;package
