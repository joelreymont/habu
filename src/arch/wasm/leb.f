\ leb.f - WLEB, the Wasm backend's LEB128 (docs/xcomp.md "Linking"). Writers
\ write the shortest LEB at the start of the caller's span and answer its length;
\ padded writers always write the widest (5 bytes for a u32, 10 for an s64) so a
\ call field (after `call` or `call_indirect`) or an address field (after
\ `i64.const`) can be rewritten in place. Every rejection comes before a byte is
\ written. Readers take any LEB Wasm admits and answer the value and its length.

require src/lib/error.f
require src/lib/span.f

package WLEB
public

\ WLEB's codes open the Wasm back end's block -9800..-9834, which the back end
\ mints in its own files under src/arch/wasm/; -9804 is reserved.
-9800 constant E-WLEB-FIRST
-9804 constant E-WLEB-LAST
-9800 s" an LEB is still marked for more at its type's last byte" ERROR:CODE E-OVERLONG
-9801 s" the bytes end inside an LEB" ERROR:CODE E-TRUNCATED
-9802 s" a value to write or read is outside its LEB type" ERROR:CODE E-RANGE
-9803 s" a field is not a padded LEB of its width" ERROR:CODE E-UNPADDED

private

$7F constant GROUP-BITS               \ the seven value bits of a byte
$80 constant MORE-BIT                 \ set on every byte of an LEB but its last
$40 constant SIGN-BIT                 \ a signed LEB's last byte's sign
$FE00000000000000 constant SIGN-FILL  \ the seven bits ASR7 copies a sign into
$FFFFFFFF constant U32-MAX
$7FFFFFFF constant S32-MAX

: U32? ( n -- bool )
   {: v:n :}
   v 0 >= v U32-MAX <= and ;

: S32? ( n -- bool )
   {: v:n :}
   v S32-MAX invert >= v S32-MAX <= and ;

: WIDEST ( n -- n )
   6 + 7 / ;

: ASR7 ( n -- n )
   {: v:n :}
   v 7 rshift v 0< if SIGN-FILL or then ;

: ULEN ( n -- n )
   1 swap
   begin dup GROUP-BITS invert and 0<> while
      7 rshift swap 1+ swap
   repeat drop ;

: SLEN ( n -- n )
   1 swap
   begin dup -64 < over 63 > or while
      ASR7 swap 1+ swap
   repeat drop ;

: PUT ( n bool n SPAN:span<u8> -- n )
   {: v:n signed:bool len:n s :}
   s SPAN:$ dup STR:LEN len < if E-SPAN-CAPACITY throw then
   STR:DATA {: p :}
   v len 0 ?do
      dup GROUP-BITS and i 1+ len < if MORE-BIT or then >U8 p i + c!
      signed if ASR7 else 7 rshift then
   loop drop
   len ;

: EXTENT ( str n -- n )
   {: s:str most:n :}
   0 begin
      dup most = if E-OVERLONG throw then
      dup s STR:LEN = if E-TRUNCATED throw then
      s STR:DATA over + c@ MORE-BIT and 0<>
   while 1+ repeat
   1+ ;

\ b is the last byte an N-bit LEB may have and rest the bits of N it holds: the
\ bits above rest are zero, or copies of the sign.
: FITS? ( n n bool -- bool )
   {: b:n rest:n signed:bool :}
   signed if
      b rest 1- rshift dup 0= swap GROUP-BITS rest 1- rshift = or
   else
      b rest rshift 0=
   then ;

: DECODE ( str n bool -- n n )
   {: s:str bits:n signed:bool :}
   s STR:LEN 0 < if E-SPAN-LENGTH throw then
   bits WIDEST {: most:n :}
   s most EXTENT {: len:n :}
   s STR:DATA len + 1- c@ {: last:n :}
   len most = if
      last bits most 1- 7 * - signed FITS? 0= if E-RANGE throw then
   then
   0 len 0 ?do s STR:DATA i + c@ GROUP-BITS and i 7 * lshift or loop
   signed last SIGN-BIT and 0<> and len 7 * 64 < and if
      -1 len 7 * lshift or
   then
   len ;

: FIELD ( str n n bool -- n )
   {: s:str at:n bits:n signed:bool :}
   at 0 < at s STR:LEN > or if E-SPAN-RANGE throw then
   s STR:DATA at +  s STR:LEN at -  >str  bits signed DECODE
   bits WIDEST <> if E-UNPADDED throw then ;

public

\ ---- the shortest LEB ----------------------------------------------------
: U32! ( n SPAN:span<u8> -- n )
   {: v:n s :}
   v U32? 0= if E-RANGE throw then
   v false v ULEN s PUT ;

: S32! ( n SPAN:span<u8> -- n )
   {: v:n s :}
   v S32? 0= if E-RANGE throw then
   v true v SLEN s PUT ;

: S64! ( n SPAN:span<u8> -- n )
   {: v:n s :}
   v true v SLEN s PUT ;

: U32@ ( str -- u32 n )
   32 false DECODE swap >U32 swap ;

: S32@ ( str -- n n )
   32 true DECODE ;

: S64@ ( str -- n n )
   64 true DECODE ;

\ ---- padded fields ------------------------------------------------------
\ A padded reader answers the field at an offset; it and a patch reject a field
\ that is not a padded LEB of its width.
: U32-PAD! ( n SPAN:span<u8> -- n )
   {: v:n s :}
   v U32? 0= if E-RANGE throw then
   v false 32 WIDEST s PUT ;

: S64-PAD! ( n SPAN:span<u8> -- n )
   {: v:n s :}
   v true 64 WIDEST s PUT ;

: U32-PAD@ ( str n -- u32 )
   32 false FIELD >U32 ;

: S64-PAD@ ( str n -- n )
   64 true FIELD ;

: U32-PATCH ( n SPAN:span<u8> n -- )
   {: v:n s at:n :}
   s SPAN:$ at U32-PAD@ drop
   v s at SPAN:SKIP U32-PAD! drop ;

: S64-PATCH ( n SPAN:span<u8> n -- )
   {: v:n s at:n :}
   s SPAN:$ at S64-PAD@ drop
   v s at SPAN:SKIP S64-PAD! drop ;

;package
