\ XMODEM packet framing after the XMODEM/YMODEM Protocol Reference: single file,
\ 1K and CAN, no YMODEM batch; no transport, file or device policy (peer tests:
\ test/xmodem.py). CRC: polynomial $1021, initial zero, no reflection or final
\ XOR, high byte first; the checksum is the payload sum modulo 256. Unused
\ payload bytes are $1A. STORAGE CLASS. CALLER-OWNED: ENCODE writes the caller's
\ vector; DECODE borrows the packet.
require src/lib/error.f
require src/lib/type/deftype.f
require src/lib/span.f
require src/lib/vector.f

package XMODEM
public

DEFTYPE SEQUENCE
DEFTYPE PAYLOAD-SIZE
DEFTYPE CHECK-KIND

E-XMODEM-OPERAND constant E-OPERAND
E-XMODEM-FRAME constant E-FRAME

$01 constant SOH
$02 constant STX
$04 constant EOT
$06 constant ACK
$15 constant NAK
$18 constant CAN
$43 constant REQUEST-CRC

private

CAST: BLEN>N ( NUM:byte-len -- n )
\ Each caller has shown the cell nonnegative.
CAST: N>BLEN ( n -- NUM:byte-len )


: CHECK-SEQUENCE ( n -- )
   dup 0 < swap $FF > or if E-OPERAND throw then ;


: CHECK-BLOCK ( n -- )
   dup 128 = swap 1024 = or 0= if E-OPERAND throw then ;


: CHECK-KIND ( n -- )
   dup 0 < swap 1 > or if E-OPERAND throw then ;


: LENGTH ( n -- NUM:byte-len )
   NUM:BYTE-LEN MATCH option
      none OF E-OPERAND throw ENDOF
      some OF ENDOF
   ;MATCH ;


: CRC-BYTE ( n n -- n )
   8 lshift xor
   8 0 do
      dup $8000 and 0 <> if 1 lshift $1021 xor else 1 lshift then
      $FFFF and
   loop ;


: CHECK-VALUE ( str n -- n ) {: data:str kind:n :}
   0 data STR:LEN 0 ?do
      data STR:DATA i + c@ kind 1 = if CRC-BYTE else + $FF and then
   loop ;


: START-BYTE ( n -- u8 )
   128 = if SOH else STX then >U8 ;


: WIRE-BLOCK ( n -- n )
   dup SOH = if drop 128 exit then
   STX = if 1024 exit then E-FRAME throw ;


: CHECK-ENCODE ( n n n n -- ) {: size:n sequence:n block:n kind:n :}
   sequence CHECK-SEQUENCE block CHECK-BLOCK kind CHECK-KIND
   size 0 < size block > or if E-OPERAND throw then ;


: HEADER+ ( n n ^VEC:vector<u8> -- )
   {: sequence:n block:n output:^ :}
   block START-BYTE output VEC:PUSH c!
   sequence >U8 output VEC:PUSH c!
   sequence $FF xor >U8 output VEC:PUSH c! ;


: PAYLOAD+ ( str n ^VEC:vector<u8> -- )
   {: data:str block:n output:^ :}
   data output VEC:APPEND
   block data STR:LEN - 0 ?do $1A output VEC:PUSH c! loop ;


: TRAILER+ ( n n ^VEC:vector<u8> -- )
   {: block:n kind:n output:^ :}
   output VEC:BYTES STR:DATA 3 + block >str kind CHECK-VALUE {: check:n :}
   kind 1 = if check 8 rshift >U8 output VEC:PUSH c! then
   check >U8 output VEC:PUSH c! ;


: TRAILER@ ( ^u8 n -- n ) {: data kind:n :}
   data c@ kind 1 = if 8 lshift data 1 + c@ or then ;


: CHECK-DECODE ( str n -- n ) {: data:str kind:n :}
   kind CHECK-KIND
   data STR:LEN 4 < if E-FRAME throw then
   data STR:DATA c@ WIRE-BLOCK {: block:n :}
   data STR:LEN block 4 + kind + <> if E-FRAME throw then
   data STR:DATA 1 + c@ data STR:DATA 2 + c@ xor $FF <> if E-FRAME throw then
   data STR:DATA 3 + block >str kind CHECK-VALUE
   data STR:DATA 3 + block + kind TRAILER@ <> if E-FRAME throw then block ;

public

: BYTES ( n -- NUM:byte-len ) LENGTH ;
: SEQUENCE ( n -- sequence ) dup CHECK-SEQUENCE >SEQUENCE ;
: BLOCK ( n -- payload-size ) dup CHECK-BLOCK >PAYLOAD-SIZE ;
: SUM ( -- check-kind ) 0 >CHECK-KIND ;
: CRC ( -- check-kind ) 1 >CHECK-KIND ;


: PACKET-BYTES ( payload-size check-kind -- NUM:byte-len )
   CHECK-KIND>N swap PAYLOAD-SIZE>N {: kind:n block:n :}
   kind CHECK-KIND block CHECK-BLOCK block 4 + kind + N>BLEN ;


\ The borrowed payload must not alias the output vector, which ENCODE empties
\ first. Input length may be zero.
: ENCODE ( str sequence payload-size check-kind ^VEC:vector<u8> -- )
   {: data:str sequence:sequence block:payload-size kind:check-kind output:^ :}
   data STR:LEN sequence SEQUENCE>N block PAYLOAD-SIZE>N kind CHECK-KIND>N CHECK-ENCODE
   output block kind PACKET-BYTES BLEN>N VEC:RESERVE output 0 VEC:RESIZE
   sequence SEQUENCE>N block PAYLOAD-SIZE>N output HEADER+
   data block PAYLOAD-SIZE>N output PAYLOAD+
   block PAYLOAD-SIZE>N kind CHECK-KIND>N output TRAILER+ ;


\ Validates one entire packet, then borrows its full 128/1024-byte payload.
\ XMODEM carries no exact binary length; never strip 0x1A from this span.
: DECODE ( str check-kind -- str sequence )
   {: data:str kind:check-kind :}
   data kind CHECK-KIND>N CHECK-DECODE {: block:n :}
   data STR:DATA 3 + block >str data STR:DATA 1 + c@ >SEQUENCE ;

;package
