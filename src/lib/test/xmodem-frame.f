\ xmodem-frame.f - the bytes of XMODEM's wire for tests, written from the
\ protocol and not from src/lib/xmodem.f: control bytes and packets. The CRC
\ folds whole bytes, so it shares no arithmetic with a bit-by-bit division.
\ STORAGE CLASS. CALLER-OWNED: every word appends to the caller's vector.
require src/lib/string.f
require src/lib/vector.f

package TEST-XMODEM
public

$01 constant SOH
$02 constant STX
$04 constant EOT
$06 constant ACK
$15 constant NAK
$18 constant CAN
$43 constant REQUEST-CRC
$1A constant PAD

: PUT ( n ^VEC:vector<u8> -- )
   {: value:n v:^ :}
   value $FF and >U8 v VEC:PUSH c! ;

\ n bytes that count up from 0 and wrap.
: COUNTING+ ( n ^VEC:vector<u8> -- )
   {: size:n v:^ :}
   size 0 ?do i v PUT loop ;

\ The data, filled up to a block of n bytes.
: PADDED+ ( str n ^VEC:vector<u8> -- )
   {: data:str block:n v:^ :}
   data v VEC:APPEND
   block data STR:LEN - 0 ?do PAD v PUT loop ;

private

: CRC+ ( n n -- n )
   {: crc:n byte:n :}
   crc 8 rshift byte xor {: high:n :}
   high high 4 rshift xor {: fold:n :}
   crc 8 lshift  fold 12 lshift xor
   fold 5 lshift xor  fold xor  $FFFF and ;

: CRC ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ CRC+ loop ;

: SUM ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ + loop ;

: HEADER+ ( n n ^VEC:vector<u8> -- )
   {: sequence:n block:n v:^ :}
   block 128 = if SOH else STX then v PUT
   sequence v PUT  $FF sequence - v PUT ;

public

\ The packet of the data, its sequence in 0..255 and its block 128 or 1024,
\ ended by a CRC, high byte first, for true and by a byte sum for false.
: FRAME+ ( str n n bool ^VEC:vector<u8> -- )
   {: data:str sequence:n block:n crc:bool v:^ :}
   sequence block v HEADER+
   v VEC:COUNT {: start:n :}
   data block v PADDED+
   v VEC:BYTES STR:DATA start + block >str {: payload:str :}
   crc if
      payload CRC {: check:n :}
      check 8 rshift v PUT  check v PUT
   else payload SUM v PUT then ;

;package
