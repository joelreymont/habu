\ XML 1.0 scalar/entity decoding retains byte offsets in its input view.
require src/lib/prelude.f
require src/lib/utf8-scalar.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/xml/reject.f

package XML
public
\ XML scalar/parser errors: -9201..-9208, -9212..-9214, -9216 and -9217.
-9201 s" an output would pass the largest size"
   ERROR:CODE E-CAPACITY
-9202 s" a length, start or count is negative or past its input"
   ERROR:CODE E-RANGE
-9203 s" the document is not well-formed XML" ERROR:CODE E-MALFORMED
-9204 s" the input ended inside a construct or with an element still open" ERROR:CODE E-TRUNCATED
-9205 s" the input holds a byte sequence that is not valid UTF-8" ERROR:CODE E-UTF8
-9206 s" the input holds a character XML 1.0 does not allow" ERROR:CODE E-SCALAR
-9207 s" a character or entity reference is malformed, out of range or names an entity the document does not declare"
   ERROR:CODE E-ENTITY
-9208 s" a name breaks XML namespaces: a malformed qualified name, an undeclared prefix, a reserved prefix or uri bound wrongly, a prefix bound to the empty uri, or two attributes with one expanded name"
   ERROR:CODE E-NAMESPACE
-9212 s" an XML reader word ran out of turn: on a failed reader, with no current name, start tag or open element"
   ERROR:FAULT E-STATE
-9213 s" the document's DOCTYPE holds declarations, which the reader does not read" ERROR:CODE E-DTD
-9214 s" the document's encoding or XML declaration is not one the reader takes" ERROR:CODE E-ENCODING

private
$7FFFFFFFFFFFFFFF constant MAX-SIZE
0 constant DECODE-TEXT
1 constant DECODE-ATTR
2 constant DECODE-RAW

\ Each helper below rejects at the failing byte of the span it is given, an entity
\ reference at its `&`, counted from at, the place of the span's first byte.
: BYTE@ ( str place n -- n )
   {: source:str at:place index:n :}
   index 0 < index source STR:LEN >= or if
      source at index 0 max source STR:LEN min
      s" the rest of the document"
      s" write the rest of the document" E-TRUNCATED REJECT-FROM
   then
   source STR:DATA index + c@ ;

: BYTES= ( str str -- bool )
   {: first:str second:str :}
   first STR:LEN second STR:LEN <> if false exit then
   0 begin dup first STR:LEN < while
      dup first STR:DATA + c@ over second STR:DATA + c@ <> if
         drop false exit
      then
      1+
   repeat drop true ;

: XML-SPACE? ( n -- bool )
   dup $20 > if drop false exit then
   dup $20 = over $9 = or over $A = or swap $D = or ;

\ What a byte may be passed as without decoding a character, one bit each: a
\ name's first byte, a name's byte, a byte that stands for itself in a quoted
\ value, in text, and in a comment, CDATA or a processing instruction where it
\ also starts no end mark, and one DECODE-INTO copies in each mode. The last
\ two take every byte from $80 on, which NEXT has checked by then. ENDS-NAME is
\ of the input's end and of each byte below $80 XML 1.0 allows but in no name.
1 constant NAME-FIRST
2 constant IN-NAME
4 constant IN-VALUE
8 constant IN-TEXT
16 constant IN-MARKUP
32 constant KEPT-ATTR
64 constant KEPT-TEXT
128 constant ENDS-NAME

: LETTER-BIT ( n -- n )
   {: byte:n :}
   byte $20 or $61 >= byte $20 or $7A <= and byte $5F = or
   if NAME-FIRST else 0 then ;

: NAME-BITS ( n -- n )
   {: byte:n :}
   byte $30 >= byte $3A <= and byte $2D = or byte $2E = or
   byte LETTER-BIT 0<> or if IN-NAME else 0 then
   byte LETTER-BIT or ;

: PLAIN-BITS ( n -- n )
   {: byte:n :}
   byte $2D = byte $3F = or byte $5D = or if 0 else IN-MARKUP then
   byte $26 = byte $3C = or if exit then
   byte $22 = byte $27 = or if 0 else IN-VALUE then or
   byte $5D = if 0 else IN-TEXT then or ;

: BYTE-BITS ( n -- u8 )
   {: byte:n :}
   byte $9 = byte $A = or if
      IN-TEXT IN-MARKUP or KEPT-TEXT or ENDS-NAME or >U8 exit
   then
   byte $D = if ENDS-NAME exit then
   byte $20 < if 0 exit then
   byte $26 = if 0 else KEPT-ATTR KEPT-TEXT or then
   byte $80 >= if >U8 exit then
   byte PLAIN-BITS or
   byte NAME-BITS dup 0= if drop ENDS-NAME then or >U8 ;

\ The bits of -1, which stands for the input's end, then of each byte.
: BITS, ( -- ) ENDS-NAME c, 256 0 do i BYTE-BITS c, loop ;
create BITS BITS,

\ Whether the byte, or -1, is of the class.
: IS? ( n n -- bool ) {: byte:n class:n :}
   BITS 1+ byte + c@ class and 0<> ;

\ The offset of the first byte of the span from at on that is not of the
\ class, the span's length when there is none.
: RUN-PAST ( str n n -- n )
   {: s:str at:n class:n :}
   s STR:LEN {: end:n :}
   BITS 1+ {: bits:^ :}
   at begin dup end < while
      dup s STR:DATA + c@ bits + c@ class and 0= if exit then
      1+
   repeat ;

\ The offset after the character of two or three bytes at at when the span goes
\ on for three bytes and the first two show that UTF-8 and XML 1.0 allow it; at
\ itself for anything else, the leads $ED and $EF of some neither allows included.
: WIDE-PAST ( str n -- n )
   {: s:str at:n :}
   at 3 + s STR:LEN > if at exit then
   s STR:DATA at + {: from:^ :}
   from c@ {: lead:n :}
   lead $C2 < lead $ED = or lead $EE > or if at exit then
   from 1+ c@ {: second:n :}
   second lead $E0 = if $A0 else $80 then < second $BF > or if at exit then
   lead $E0 < if at 2 + exit then
   from 2 + c@ $C0 and $80 = if at 3 + else at then ;

\ RUN-PAST that passes the characters WIDE-PAST does too.
: PLAIN-PAST ( str n n -- n )
   {: s:str at:n class:n :}
   at begin
      s swap class RUN-PAST {: end:n :}
      end s STR:LEN >= if end exit then
      s STR:DATA end + c@ $80 < if end exit then
      s end WIDE-PAST
      dup end = if exit then
   again ;

: XML-SCALAR? ( n -- bool )
   {: scalar:n :}
   scalar $9 = scalar $A = or scalar $D = or
   scalar $20 >= scalar $D7FF <= and or
   scalar $E000 >= scalar $FFFD <= and or
   scalar $10000 >= scalar $10FFFF <= and or ;

: SCALAR-EXPECTED$ ( -- str ) s" a character XML 1.0 allows" ;
: SCALAR-FIX$ ( -- str )
   s" remove the character, or write one XML 1.0 allows" ;

\ Rejects the scalar at off in the span unless XML 1.0 allows it.
: REQUIRE-SCALAR ( str place n n -- )
   {: source:str at:place off:n scalar:n :}
   scalar XML-SCALAR? 0= if
      source at off SCALAR-EXPECTED$ SCALAR-FIX$ E-SCALAR
      REJECT-FROM
   then ;

\ The offset of the first byte above $7F, or n when there is none.
: HIGH-BYTE ( str -- n )
   {: source:str :}
   source STR:LEN 0 ?do source STR:DATA i + c@ $7F > if i unloop exit then loop
   source STR:LEN ;

: ASCII-EXPECTED$ ( -- str ) s" a US-ASCII character" ;
: ASCII-FIX$ ( -- str )
   s\" write it as a character reference such as `&#233;`, or save the document as UTF-8 and declare `encoding=\qUTF-8\q`" ;

: ASCII-WIRE ( str -- )
   {: source:str :}
   source HIGH-BYTE {: off:n :}
   off source STR:LEN < if
      source WHOLE off ASCII-EXPECTED$ ASCII-FIX$ E-ENCODING
      REJECT-FROM
   then ;

: SCALAR-AT ( str place n -- n n )
   {: source:str at:place cursor:n :}
   source at cursor BYTE@ {: byte:n :}
   byte $20 >= byte $80 < and if byte cursor 1+ exit then
   source cursor
   UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF
         2drop source at cursor s" a UTF-8 character"
         s" write the text in UTF-8" E-UTF8 REJECT-FROM
      ENDOF
   ;MATCH
   {: scalar:n next:n :}
   source at cursor scalar REQUIRE-SCALAR
   scalar next ;

: DIGIT-REJECT ( str place n -- )
   {: source:str at:place amp:n :}
   source at amp
   s" a character reference such as `&#65;` or `&#x41;`"
   s" write the character's number in decimal after `&#`, or in hex after `&#x`, and end the reference with `;`"
   E-ENTITY REJECT-FROM ;

: NAME-REJECT ( str place n -- )
   {: source:str at:place amp:n :}
   source at amp
   s" `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`"
   s" write `&amp;` for a literal `&`, and end each reference with `;`"
   E-ENTITY REJECT-FROM ;

\ The value of a digit of the reference at amp.
: HEX-DIGIT ( str place n n -- n )
   {: source:str at:place amp:n byte:n :}
   byte STR:HEX-DIGIT? 0= if source at amp DIGIT-REJECT then
   byte STR:HEX-DIGIT-VALUE ;

\ The value of the reference at amp after one more digit.
: NUMERIC-STEP ( str place n n n n -- n )
   {: source:str at:place amp:n value:n digit:n radix:n :}
   digit radix >= if source at amp DIGIT-REJECT then
   value $10FFFF digit - radix / > if
      source at amp s" a character number at most `&#x10FFFF;`"
      s" write the number of a Unicode character" E-ENTITY REJECT-FROM
   then
   value radix * digit + ;

\ The scalar of the character reference at amp and the offset after its `;`.
: NUMERIC-ENTITY ( str place n -- n n )
   {: source:str at:place amp:n :}
   source at amp 2 + BYTE@ $78 = if
      amp 3 + $10
   else
      amp 2 + 10
   then
   {: digits:n radix:n :}
   0 digits
   begin
      {: value:n cursor:n :}
      source at cursor BYTE@ $3B = if
         cursor digits = if source at amp DIGIT-REJECT then
         source at amp value REQUIRE-SCALAR
         value cursor 1+ exit
      then
      source at amp source at cursor BYTE@ HEX-DIGIT
      {: digit:n :}
      source at amp value digit radix NUMERIC-STEP
      cursor 1+
   again ;

\ The scalar a predefined entity names, given the reference at amp and its `;`
\ at end; 0 for another name.
: PREDEFINED ( str n n -- n )
   {: source:str amp:n end:n :}
   source STR:DATA amp 1+ + end amp - 1- >str {: name:str :}
   name s" lt" BYTES= if $3C exit then
   name s" gt" BYTES= if $3E exit then
   name s" amp" BYTES= if $26 exit then
   name s" apos" BYTES= if $27 exit then
   name s" quot" BYTES= if $22 exit then
   0 ;

: NAMED-SCALAR ( str place n n -- n )
   {: source:str at:place amp:n end:n :}
   source amp end PREDEFINED {: scalar:n :}
   scalar 0= if source at amp NAME-REJECT then
   scalar ;

\ Whether the `&` at amp starts a reference to a character or a predefined
\ entity.
: REF? ( str n -- bool )
   {: source:str amp:n :}
   source STR:LEN amp 6 + min amp 1+ ?do
      source STR:DATA i + c@ {: byte:n :}
      byte $23 = if true unloop exit then
      byte $3B = if source amp i PREDEFINED 0<> unloop exit then
   loop
   false ;

: SEMICOLON? ( n str place -- bool )
   {: cursor:n source:str at:place :}
   source at cursor BYTE@ $3B = ;

: ENTITY-AT ( str place n -- n n )
   {: source:str at:place start:n :}
   source at start 1+ BYTE@ $23 = if
      source at start NUMERIC-ENTITY exit
   then
   start 1+
   begin
      dup source at SEMICOLON? 0=
   while
      dup start - 5 > if source at start NAME-REJECT then
      1+
   repeat
   {: end:n :}
   source at start end NAMED-SCALAR
   end 1+ ;

: NORMALIZED ( str n n n -- n n )
   {: source:str mode:n scalar:n next:n :}
   scalar $D = if
      next source STR:LEN < if
         source STR:DATA next + c@ $A = if next 1+ else next then
      else next then
      $A swap
   else scalar next then
   {: value:n after:n :}
   mode DECODE-ATTR = value XML-SPACE? and if
      $20 after
   else value after then ;

: DECODE-AT ( str place n n -- n n )
   {: source:str at:place cursor:n mode:n :}
   mode DECODE-RAW <> if
      source at cursor BYTE@ $26 = if
         source at cursor ENTITY-AT exit
      then
   then
   source mode source at cursor SCALAR-AT NORMALIZED ;

\ DECODE-AT for a value NEXT has read, which rejects nothing: an `&` that starts
\ no reference names what only an unread DTD declares and stands for itself.
: VALUE-AT ( str n n -- n n )
   {: source:str cursor:n mode:n :}
   mode DECODE-RAW <> source STR:DATA cursor + c@ $26 = and if
      source cursor REF? 0= if $26 cursor 1+ exit then
   then
   source WHOLE cursor mode DECODE-AT ;

: PUT-BYTE ( n ^u8 -- ^u8 )
   {: byte:n destination :}
   byte >U8 destination c!
   destination 1+ ;

\ Appends a value NEXT has read, decoded. No character decodes to more bytes
\ than it is written in, so the vector grows before the first is appended.
: DECODE-INTO ( str n ^VEC:vector<u8> -- )
   {: source:str mode:n v:^ :}
   v v VEC:COUNT source STR:LEN + VEC:RESERVE-N
   mode DECODE-ATTR = if KEPT-ATTR else KEPT-TEXT then {: class:n :}
   0 begin
      {: at:n :}
      source at class RUN-PAST {: end:n :}
      source STR:DATA at + end at - >str v VEC:APPEND
      end source STR:LEN = if exit then
      source end mode VALUE-AT {: scalar:n next:n :}
      scalar v UTF8:APPEND-SCALAR
      next
   again ;

;package
