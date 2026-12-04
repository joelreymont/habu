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

\ RFC 4648 section 4, Table 1: the character for each six-bit value, in order.
: ALPHABET ( -- str )
   s" ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" ;

: URL-ALPHABET ( -- str )
   s" ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" ;

: SEXTET>CHAR ( n -- n ) {: v:n :}
   ALPHABET STR:DATA v + c@ ;

: URL-SEXTET>CHAR ( n -- n ) {: v:n :}
   URL-ALPHABET STR:DATA v + c@ ;


\ By byte, its six bits in Table 1, or Table 2 for URL-SEXTETS; -1 for a byte
\ outside the table.
256 TYPED-BUFFER SEXTETS n
256 TYPED-BUFFER URL-SEXTETS n

: INVERT ( str ^n -- ) {: a:str t:^ :}
   256 0 do -1 t i cells + ! loop
   a STR:LEN 0 do i t a STR:DATA i + c@ cells + ! loop ;

ALPHABET 0 SEXTETS INVERT
URL-ALPHABET 0 URL-SEXTETS INVERT

: TABLE ( bool -- ^n )
   if 0 URL-SEXTETS exit then 0 SEXTETS ;

: SEXTET@ ( n ^n -- n ) swap cells + @ ;

\ The 24 bits of the four characters at p by table t; negative when one has
\ no entry, since -1 shifted left keeps the sign bit.
: QUAD ( ^u8 ^n -- n ) {: p t:^ :}
   p c@ t SEXTET@ 18 lshift
   p 1+ c@ t SEXTET@ 12 lshift or
   p 2 + c@ t SEXTET@ 6 lshift or
   p 3 + c@ t SEXTET@ or ;


: END$ ( -- str ) s" the end of the input" ;

: GRAPHIC? ( n -- bool ) {: c:n :} c $21 >= c $7E <= and ;

: PUT-FOUND ( str n -- ) {: s:str off:n :}
   off s STR:LEN = if END$ REASON:APPEND exit then
   s STR:DATA off + c@ {: c:n :}
   c GRAPHIC? if s STR:DATA off + 1 >str false REASON:QUOTE exit then
   c REASON:BYTE ;

\ Throws code with the header's text, es as X and fs as the fix, placed at off
\ in s.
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

\ The byte at off in s has no entry in the table url selects.
: REJECT-BYTE ( str n bool -- ) {: s:str off:n url:bool :}
   s STR:DATA off + c@ PAD-CHAR =
   if s off url REJECT-PAD else s off url REJECT-CHAR then ;

\ The six bits of the byte at off in s, by Table 2 when url.
: CHECKED-SEXTET ( str n bool -- n ) {: s:str off:n url:bool :}
   s STR:DATA off + c@ url TABLE SEXTET@ {: v:n :}
   v 0< if s off url REJECT-BYTE then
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

\ The bytes the group at g in s decodes to, once checked: 3, or for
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
   groups 0= if 0 exit then
   s STR:DATA {: p :}
   false TABLE {: t:^ :}
   \ GROUP rejects a group QUAD finds a bad character in, in its own order.
   groups 1- 0 ?do
      p i 4 * + t QUAD 0< if s i 4 * false GROUP drop then
   loop
   groups 1- 3 * s groups 1- 4 * true GROUP + ;

\ The low bits of the last character a base64url text of length n leaves unused.
: SPARE ( n -- n ) 3 and {: r:n :}
   r 2 = if ONE-BYTE-SPARE exit then
   r 3 = if TWO-BYTE-SPARE exit then
   0 ;

: URL-CHECKED ( str -- ) {: s:str :}
   s STR:LEN {: u:n :}
   u 0= if exit then
   s STR:DATA {: p :}
   true TABLE {: t:^ :}
   u 1- 0 ?do
      p i + c@ t SEXTET@ 0< if s i true REJECT-BYTE then
   loop
   s u 1- true CHECKED-SEXTET u SPARE and
   0<> if s u 1- true REJECT-SPARE then ;

\ The k * 8 bits of the k + 1 characters at g by table t.
: BITS ( ^u8 ^n n -- n ) {: g t:^ k:n :}
   0 k 1+ 0 ?do g i + c@ t SEXTET@ 18 i 6 * - lshift or loop ;

: PUT ( n ^u8 n -- ) {: v out k:n :}
   k 0 ?do v 16 i 8 * - rshift OCTET and out i + c! loop ;

: PUT3 ( n ^u8 -- ) {: v out :}
   v 16 rshift out c!
   v 8 rshift OCTET and out 1+ c!
   v OCTET and out 2 + c! ;

\ The len bytes src's checked characters decode to by table t, written at out.
: PUT-GROUPS ( str ^n ^u8 n -- ) {: src:str t:^ out len:n :}
   src STR:DATA {: p :}
   len 3 / {: whole:n :}
   whole 0 ?do p i 4 * + t QUAD out i 3 * + PUT3 loop
   len 3 mod {: k:n :}
   k 0= if exit then
   p whole 4 * + t k BITS out whole 3 * + k PUT ;

\ The bytes a base64url text decodes to; a length one past a whole group is
\ rejected.
: URL-LEN ( str -- n ) {: s:str :}
   s STR:LEN {: u:n :}
   u 3 and 1 = if s true REJECT-LENGTH then
   u 4 / 3 * u 3 and dup 0<> if 1- then + ;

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
   src false TABLE s SPAN:$ STR:DATA len PUT-GROUPS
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
   src false TABLE v len VEC:EXTEND SPAN:$ STR:DATA len PUT-GROUPS ;
: DECODE-URL+ ( str ^VEC:vector<u8> -- )
   {: src:str v:^ :}
   src URL-LEN {: len:n :}
   src URL-CHECKED
   src true TABLE v len VEC:EXTEND SPAN:$ STR:DATA len PUT-GROUPS ;

: DECODE-URL ( str SPAN:span<u8> -- n ) {: src:str s :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   src URL-LEN {: len:n :}
   s SPAN:$ STR:LEN len < if E-SPAN-CAPACITY throw then
   src URL-CHECKED
   src true TABLE s SPAN:$ STR:DATA len PUT-GROUPS
   len ;

;package
