\ base64.f - RFC 4648 standard base64 and unpadded base64url (section 5's -_).
\ DECODE accepts exactly what ENCODE writes, so every byte string has one
\ encoding: no whitespace or wrapping, padding only at the end of the last group
\ and no bit set below its last byte; the URL decoder rejects either standard
\ symbol. Both decoders check the whole input before writing.
\ A rejection's code carries the text `L:C: expected X, found Y; fix`, L:C the
\ rejected byte's line and column in the input, or its end's for E-BASE64-LENGTH.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/error.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/reason.f
require src/core/rejection.f

package BASE64
private

$3D constant PAD-CHAR            \ '='
$3F constant SEXTET              \ the six bits one character carries
$FF constant OCTET
$0F constant ONE-BYTE-SPARE      \ "xx==" carries 12 bits for 8: the second character's low 4
$03 constant TWO-BYTE-SPARE      \ "xxx=" carries 18 bits for 16: the third character's low 2
26 constant LOWER-FIRST          \ the value of 'a' in Table 1
52 constant DIGIT-FIRST          \ the value of '0' in Table 1
62 constant SYMBOL-FIRST         \ '+', or Table 2's '-'; '/' or '_' is next

\ RFC 4648 section 4, Table 1: the character for each six-bit value, in order.
: ALPHABET ( -- str )
   s" ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" ;

: URL-ALPHABET ( -- str )
   s" ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" ;

: SEXTET>CHAR ( n -- n ) {: v:n :}
   ALPHABET STR:DATA v + c@ ;

: URL-SEXTET>CHAR ( n -- n ) {: v:n :}
   URL-ALPHABET STR:DATA v + c@ ;


\ A character's six bits by its range in Table 1, or as the symbol sym62 or
\ sym63; -1 for any other byte.
: TABLE-SEXTET ( n n n -- n )
   {: c:n sym62:n sym63:n :}
   c [char] A >= c [char] Z <= and if c [char] A - exit then
   c [char] a >= c [char] z <= and if c [char] a - LOWER-FIRST + exit then
   c [char] 0 >= c [char] 9 <= and if c [char] 0 - DIGIT-FIRST + exit then
   c sym62 = if SYMBOL-FIRST exit then
   c sym63 = if SYMBOL-FIRST 1+ exit then
   -1 ;


: CHAR>SEXTET ( n -- n )  [char] + [char] / TABLE-SEXTET ;
: URL-CHAR>SEXTET ( n -- n )  [char] - [char] _ TABLE-SEXTET ;


: END$ ( -- str ) s" the end of the input" ;

: GRAPHIC? ( n -- bool ) {: c:n :} c $21 >= c $7E <= and ;

: PUT-FOUND ( str n -- ) {: s:str off:n :}
   off s STR:LEN = if END$ REASON:APPEND exit then
   s STR:DATA off + c@ {: c:n :}
   c GRAPHIC? if s STR:DATA off + 1 >str false REASON:QUOTE exit then
   c REASON:BYTE ;

\ Throws code with the header's text, ea as X and fa as the fix, placed at off
\ in the input a u.
: REJECT ( str n str str n -- )
   {: s:str off:n es:str fs:str code:n :}
   s STR:DATA s STR:DATA off + 1 1 0 REJECTION:POSITION drop {: line:n col:n :}
   REASON:OPEN
   line col REASON:AT REASON:EXPECTED es REASON:APPEND
   REASON:FOUND s off PUT-FOUND
   REASON:FIX fs REASON:APPEND
   code REASON:STOP ;

: FIX$ ( bool -- str )
   if s" write the data as BASE64:ENCODE-URL writes it" exit then
   s" write the data as BASE64:ENCODE writes it" ;

: EXPECTED$ ( bool -- str )
   if s" a character of A-Z, a-z, 0-9, - or _" exit then
   s" a character of A-Z, a-z, 0-9, + or /" ;

: REJECT-CHAR ( str n bool -- ) {: s:str off:n url:bool :}
   s off url EXPECTED$ url FIX$ E-BASE64-CHAR REJECT ;

: REJECT-PAD ( str n bool -- ) {: s:str off:n url:bool :}
   s off url EXPECTED$
   url if s" leave `=` out: DECODE-URL takes no padding"
   else s" use `=` only to end the last group" then
   E-BASE64-PAD REJECT ;

: REJECT-SPARE ( str n bool -- ) {: s:str off:n url:bool :}
   s off s" a character whose unused low bits are zero"
   url FIX$ E-BASE64-PAD REJECT ;

: REJECT-LENGTH ( str bool -- ) {: s:str url:bool :}
   s s STR:LEN
   url if s" a length that leaves 0, 2 or 3 characters in the last group of four"
   else s" a length that is a multiple of four" then
   url FIX$ E-BASE64-LENGTH REJECT ;

\ The six bits of the byte at off in the input a u, by Table 2 when url; '=' is
\ padding out of place, and any other byte outside the table a bad character.
: CHECKED-SEXTET ( str n bool -- n ) {: s:str off:n url:bool :}
   s STR:DATA off + c@ {: c:n :}
   url if c URL-CHAR>SEXTET else c CHAR>SEXTET then {: v:n :}
   v 0< if
      c PAD-CHAR = if s off url REJECT-PAD else s off url REJECT-CHAR then
   then
   v ;

: GATHER ( str -- n ) {: p:str :}
   0 p STR:LEN 0 ?do p STR:DATA i + c@ 16 i 8 * - lshift or loop ;

\ k bytes make k + 1 characters, and '=' fills the group out to four.
: SCATTER ( n ^u8 n -- ) {: v out k:n :}
   4 0 do
      i k <= if v 18 i 6 * - rshift SEXTET and SEXTET>CHAR else PAD-CHAR then
      out i + c!
   loop ;

: URL-SCATTER ( n ^u8 n -- ) {: v out k:n :}
   k 1+ 0 ?do
      v 18 i 6 * - rshift SEXTET and URL-SEXTET>CHAR out i + c!
   loop ;

: PAD? ( ^u8 -- bool )
   c@ PAD-CHAR = ;

\ The bytes the group at g in the input a u decodes to, once checked: 3, or for
\ the last group 2 when it ends "=" and 1 when "==", its spare bits zero.
: GROUP ( str n bool -- n ) {: s:str g:n last:bool :}
   s g false CHECKED-SEXTET drop
   s g 1+ false CHECKED-SEXTET {: v1:n :}
   last s STR:DATA g + 3 + PAD? and if
      s STR:DATA g + 2 + PAD? if
         v1 ONE-BYTE-SPARE and 0<> if s g 1+ false REJECT-SPARE then
         1 exit
      then
      s g 2 + false CHECKED-SEXTET TWO-BYTE-SPARE and
      0<> if s g 2 + false REJECT-SPARE then
      2 exit
   then
   s g 3 + false CHECKED-SEXTET drop
   s g 2 + false CHECKED-SEXTET drop
   3 ;

: CHECKED ( str -- n ) {: s:str :}
   s STR:LEN 3 and 0<> if s false REJECT-LENGTH then
   s STR:LEN 4 / {: groups:n :}
   0 groups 0 ?do s i 4 * i 1+ groups = GROUP + loop ;

: URL-CHECKED ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s i true CHECKED-SEXTET drop loop
   s STR:LEN 3 and 2 = if
      s STR:DATA s STR:LEN 1- + c@ URL-CHAR>SEXTET ONE-BYTE-SPARE and
      0<> if s s STR:LEN 1- true REJECT-SPARE then
   then
   s STR:LEN 3 and 3 = if
      s STR:DATA s STR:LEN 1- + c@ URL-CHAR>SEXTET TWO-BYTE-SPARE and
      0<> if s s STR:LEN 1- true REJECT-SPARE then
   then ;

: BITS ( ^u8 n -- n ) {: g k:n :}
   0 k 1+ 0 ?do g i + c@ CHAR>SEXTET 18 i 6 * - lshift or loop ;

: URL-BITS ( ^u8 n -- n ) {: g k:n :}
   0 k 1+ 0 ?do g i + c@ URL-CHAR>SEXTET 18 i 6 * - lshift or loop ;

: PUT ( n ^u8 n -- ) {: v out k:n :}
   k 0 ?do v 16 i 8 * - rshift OCTET and out i + c! loop ;

\ The bytes of src's checked groups, len in all, written at out.
: PUT-GROUPS ( str ^u8 n -- ) {: src:str out len:n :}
   src STR:LEN 4 / 0 ?do
      len i 3 * - 3 min {: k:n :}
      src STR:DATA i 4 * + k BITS out i 3 * + k PUT
   loop ;

\ The bytes a base64url text decodes to; a length one past a whole group is
\ rejected.
: URL-LEN ( str -- n ) {: s:str :}
   s STR:LEN {: u:n :}
   u 3 and 1 = if s true REJECT-LENGTH then
   u 4 / 3 * u 3 and dup 0<> if 1- then + ;

\ The bytes of src's checked base64url groups, len in all, written at out.
: URL-PUT-GROUPS ( str ^u8 n -- ) {: src:str out len:n :}
   src STR:LEN {: u:n :}
   u 4 / u 3 and 0<> if 1+ then 0 ?do
      len i 3 * - 3 min {: k:n :}
      src STR:DATA i 4 * + k URL-BITS out i 3 * + k PUT
   loop ;

\ cap becomes the input bytes it can encode, three per four, before it meets u:
\ u scaled up instead wraps near the maximum cell and can pass any cap.
: ENCODE-LEN ( n n n -- n ) {: u:n cap:n code:n :}
   u 0 < if E-SPAN-LENGTH throw then
   cap 4 / 3 * u < if code throw then
   u 2 + 3 / 4 * ;

\ Complete groups are checked before they are multiplied by four, then the
\ last group's 2 or 3 characters against what cap has left.
: URL-ENCODE-LEN ( n n n -- n ) {: u:n cap:n code:n :}
   u 0 < if E-SPAN-LENGTH throw then
   u 3 / cap 4 / > if code throw then
   u 3 / 4 * {: full:n :}
   u 3 mod {: tail:n :}
   tail 0<> if tail 1+ else 0 then {: extra:n :}
   extra cap full - > if code throw then
   full extra + ;

public

\ A group is gathered whole before its characters are scattered, so one group
\ may be encoded in place.
: ENCODE ( str SPAN:span<u8> -- n ) {: src:str s :}
   src STR:LEN s SPAN:$ STR:LEN E-SPAN-CAPACITY ENCODE-LEN {: len:n :}
   s SPAN:$ STR:DATA {: out :}
   src STR:LEN 2 + 3 / {: groups:n :}
   groups 0 ?do
      src STR:LEN i 3 * - 3 min {: k:n :}
      src STR:DATA i 3 * + k >str GATHER out i 4 * + k SCATTER
   loop
   len ;

: DECODE ( str SPAN:span<u8> -- n ) {: src:str s :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   \ Each group of four decodes to three bytes and the last to at least one, so
   \ a span too small for that is rejected before the input is read.
   src STR:LEN 4 / 3 * 2 - s SPAN:$ STR:LEN >
   if E-SPAN-CAPACITY throw then
   src CHECKED {: len:n :}
   s SPAN:$ STR:LEN len < if E-SPAN-CAPACITY throw then
   src s SPAN:$ STR:DATA len PUT-GROUPS
   len ;

: ENCODE-URL ( str SPAN:span<u8> -- n ) {: src:str s :}
   s SPAN:$ STR:LEN src STR:LEN swap E-SPAN-CAPACITY URL-ENCODE-LEN {: len:n :}
   s SPAN:$ STR:DATA {: out :}
   src STR:LEN 2 + 3 / 0 ?do
      src STR:LEN i 3 * - 3 min {: k:n :}
      src STR:DATA i 3 * + k >str GATHER
      out i 4 * + k URL-SCATTER
   loop
   len ;

\ The source may not lie in the vector these append to: growth may move it. A
\ rejected length or input leaves the vector as it was.
: ENCODE+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src v src STR:LEN MEM-MAX-N E-VEC-CAPACITY ENCODE-LEN VEC:EXTEND ENCODE drop ;
: ENCODE-URL+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src v src STR:LEN MEM-MAX-N E-VEC-CAPACITY URL-ENCODE-LEN VEC:EXTEND ENCODE-URL drop ;
: DECODE+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src CHECKED {: len:n :}
   src v len VEC:EXTEND SPAN:$ STR:DATA len PUT-GROUPS ;
: DECODE-URL+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src URL-LEN {: len:n :}
   src URL-CHECKED
   src v len VEC:EXTEND SPAN:$ STR:DATA len URL-PUT-GROUPS ;

: DECODE-URL ( str SPAN:span<u8> -- n ) {: src:str s :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   src URL-LEN {: len:n :}
   s SPAN:$ STR:LEN len < if E-SPAN-CAPACITY throw then
   src URL-CHECKED
   src s SPAN:$ STR:DATA len URL-PUT-GROUPS
   len ;

;package
