\ hex.f - RFC 4648 section 8 base16: two digits of 0-9 and A-F for each byte,
\ high digit first; no spaces, prefix or padding. ENCODE+ writes lowercase
\ letters; DECODE+ reads either case, as section 8 allows.
\ DECODE+ checks the whole input before writing.
\ A rejection's code carries the text `L:C: expected X, found Y; fix`, L:C the
\ rejected byte's line and column in the input, or its end's for E-LENGTH.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/error.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/reason.f
require src/core/rejection.f

package HEX
public

-10220 constant E-FIRST
-10229 constant E-LAST
-10220 s" a byte that is no hex digit" ERROR:CODE E-DIGIT
-10221 s" an odd count of hex digits" ERROR:CODE E-LENGTH

private

: END$ ( -- str ) s" the end of the input" ;

: GRAPHIC? ( n -- bool ) {: c:n :} c $21 >= c $7E <= and ;

: PUT-FOUND ( str n -- ) {: s:str off:n :}
   off s STR:LEN = if END$ REASON:APPEND exit then
   s STR:DATA off + c@ {: c:n :}
   c GRAPHIC? if s STR:DATA off + 1 >str false REASON:QUOTE exit then
   c REASON:BYTE ;

\ Throws code with the header's text, es as X, placed at off in s.
: REJECT ( str n str n -- ) {: s:str off:n es:str code:n :}
   s STR:DATA s STR:DATA off + 1 1 0 REJECTION:POSITION drop {: line:n col:n :}
   REASON:OPEN
   line col REASON:AT REASON:EXPECTED es REASON:APPEND
   REASON:FOUND s off PUT-FOUND
   REASON:FIX s" write two hex digits for each byte" REASON:APPEND
   code REASON:STOP ;

: BYTE@ ( str n -- n ) swap STR:DATA + c@ ;

\ The bytes s decodes to; the first byte that is no hex digit, then an odd
\ length, is rejected.
: CHECKED ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do
      s i BYTE@ STR:HEX-DIGIT? 0= if
         s i s" a hex digit: 0-9, A-F or a-f" E-DIGIT REJECT
      then
   loop
   s STR:LEN 1 and 0<> if
      s s STR:LEN s" an even count of hex digits" E-LENGTH REJECT
   then
   s STR:LEN 2 / ;

\ The byte the two digits at off in s spell, high digit first.
: PAIR ( str n -- n ) {: s:str off:n :}
   s off BYTE@ STR:HEX-DIGIT-VALUE 4 lshift
   s off 1+ BYTE@ STR:HEX-DIGIT-VALUE or ;

\ Writes at out the u bytes the checked digits of s spell.
: PUT ( str n ^u8 -- ) {: s:str u:n out :}
   u 0 ?do s i 2 * PAIR >U8 out i + c! loop ;

\ The lowercase digit of the nibble d.
: DIGIT ( n -- n ) s" 0123456789abcdef" STR:DATA + c@ ;

\ Writes at out two digits for each byte of src, high digit first.
: PUT-DIGITS ( str ^u8 -- ) {: src:str out :}
   src STR:LEN 0 ?do
      src i BYTE@ 4 rshift DIGIT >U8 out i 2 * + c!
      src i BYTE@ 15 and DIGIT >U8 out i 2 * 1+ + c!
   loop ;

public

\ The source may not lie in the vector this appends to: growth may move it.
\ A length past half the largest cell is rejected before it is doubled, which
\ would wrap.
: ENCODE+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src STR:LEN MEM-MAX-N 2 / > if E-VEC-CAPACITY throw then
   src v src STR:LEN 2 * VEC:EXTEND-N SPAN:$ STR:DATA PUT-DIGITS ;

\ The source may not lie in the vector this appends to: growth may move it. A
\ rejected input leaves the vector as it was.
: DECODE+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src CHECKED {: len:n :}
   src len v len VEC:EXTEND-N SPAN:$ STR:DATA PUT ;

;package
