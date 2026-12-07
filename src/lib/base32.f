\ base32.f - RFC 4648 base32 (section 6's alphabet A-Z, 2-7) read as an
\ authenticator app reads an otpauth:// secret: letters of either case, spaces
\ anywhere, `=` padding optional at the end. The last digit's unused low bits
\ are dropped, as those apps drop them, so two texts may decode alike.
\ DECODE+ checks the whole input before writing.
\ A rejection's code carries the text `L:C: expected X, found Y; fix`, L:C the
\ rejected byte's line and column in the input, or its end's for E-LENGTH.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/error.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/reason.f
require src/core/rejection.f

package BASE32
public

-10190 constant E-FIRST
-10199 constant E-LAST
-10190 s" a byte that is no base32 digit, space or end padding" ERROR:CODE E-CHAR
-10191 s" a last group of 1, 3 or 6 digits, or padding that does not fill it" ERROR:CODE E-LENGTH

private

$3D constant PAD-CHAR            \ '='
$20 constant SPACE-CHAR
$FF constant OCTET
8 constant GROUP-DIGITS          \ 8 digits carry 40 bits, 5 bytes

\ RFC 4648 section 6, Table 3: the digit for each five-bit value, in order.
: ALPHABET ( -- str )
   s" ABCDEFGHIJKLMNOPQRSTUVWXYZ234567" ;

\ By byte, its five bits in Table 3; -1 for a byte outside it.
256 TYPED-BUFFER VALUES n

\ Setting bit 5 maps A-Z to a-z and leaves 2-7, which hold it, as they are.
: SET ( n n -- ) {: v:n c:n :}
   v c VALUES !
   v c $20 or VALUES ! ;

: INVERT ( -- )
   256 0 do -1 i VALUES ! loop
   ALPHABET STR:LEN 0 do i ALPHABET STR:DATA i + c@ SET loop ;

INVERT

: VALUE@ ( n -- n ) VALUES @ ;


: END$ ( -- str ) s" the end of the input" ;

: GRAPHIC? ( n -- bool ) {: c:n :} c $21 >= c $7E <= and ;

: PUT-FOUND ( str n -- ) {: s:str off:n :}
   off s STR:LEN = if END$ REASON:APPEND exit then
   s STR:DATA off + c@ {: c:n :}
   c GRAPHIC? if s STR:DATA off + 1 >str false REASON:QUOTE exit then
   c REASON:BYTE ;

: FIX$ ( -- str )
   s" write A-Z and 2-7, padded to eight digits or not at all" ;

\ Throws code with the header's text, es as X, placed at off in s.
: REJECT ( str n str n -- ) {: s:str off:n es:str code:n :}
   s STR:DATA s STR:DATA off + 1 1 0 REJECTION:POSITION drop {: line:n col:n :}
   REASON:OPEN
   line col REASON:AT REASON:EXPECTED es REASON:APPEND
   REASON:FOUND s off PUT-FOUND
   REASON:FIX FIX$ REASON:APPEND
   code REASON:STOP ;

: REJECT-DIGIT ( str n -- ) {: s:str off:n :}
   s off s" a base32 digit, a space or `=`" E-CHAR REJECT ;

: REJECT-PAD ( str n -- ) {: s:str off:n :}
   s off s" `=` or a space: padding ends the input" E-CHAR REJECT ;

: REJECT-LENGTH ( str -- ) {: s:str :}
   s s STR:LEN
   s" 0, 2, 4, 5 or 7 digits in the last group of eight, which padding fills"
   E-LENGTH REJECT ;

\ The offset of the first `=` in s, or its length.
: PAD-AT ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ PAD-CHAR = if i unloop exit then
   loop
   s STR:LEN ;

: BYTE@ ( str n -- n ) swap STR:DATA + c@ ;

\ k, plus one when the byte at off in s is a digit; any byte but a digit
\ or a space is rejected.
: DIGIT+ ( n str n -- n ) {: k:n s:str off:n :}
   s off BYTE@ {: c:n :}
   c VALUE@ 0 >= if k 1+ exit then
   c SPACE-CHAR <> if s off REJECT-DIGIT then
   k ;

\ k, plus one when the byte at off in s is a `=`; any byte but a `=` or a
\ space is rejected.
: PAD+ ( n str n -- n ) {: k:n s:str off:n :}
   s off BYTE@ {: c:n :}
   c PAD-CHAR = if k 1+ exit then
   c SPACE-CHAR <> if s off REJECT-PAD then
   k ;

\ The digits in the first u bytes of s.
: DIGITS ( str n -- n ) {: s:str u:n :}
   0 u 0 ?do s i DIGIT+ loop ;

\ The `=` from offset at on.
: PADS ( str n -- n ) {: s:str at:n :}
   0 s STR:LEN at ?do s i PAD+ loop ;

\ The bytes s decodes to, once checked.
: CHECKED ( str -- n ) {: s:str :}
   s PAD-AT {: at:n :}
   s at DIGITS {: k:n :}
   s at PADS {: pads:n :}
   k GROUP-DIGITS mod {: tail:n :}
   tail 1 = tail 3 = or tail 6 = or if s REJECT-LENGTH then
   pads 0<> k pads + GROUP-DIGITS mod 0<> and if s REJECT-LENGTH then
   k 5 * 8 / ;

\ Writes a whole byte once eight bits wait, keeping the bits after it.
: FLUSH ( n n ^u8 -- n n ^u8 ) {: acc:n bits:n out :}
   bits 8 < if acc bits out exit then
   bits 8 - {: rest:n :}
   acc rest rshift OCTET and out c!
   acc 1 rest lshift 1- and rest out 1+ ;

\ The byte c's five bits taken into acc, a space taken as nothing.
: TAKE ( n n ^u8 n -- n n ^u8 ) {: acc:n bits:n out c:n :}
   c VALUE@ {: v:n :}
   v 0< if acc bits out exit then
   acc 5 lshift v or bits 5 + out FLUSH ;

\ Writes at out the bytes the digits of the first u bytes of s make; the
\ bits left over are the last digit's unused ones.
: PUT ( str n ^u8 -- ) {: s:str u:n out :}
   0 0 out
   u 0 ?do s i BYTE@ TAKE loop
   drop drop drop ;

public

\ The source may not lie in the vector this appends to: growth may move it. A
\ rejected input leaves the vector as it was.
: DECODE+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src CHECKED {: len:n :}
   src src PAD-AT v len VEC:EXTEND SPAN:$ STR:DATA PUT ;

;package
