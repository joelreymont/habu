\ xmodem-test.f - package XMODEM's codec against packets TEST-XMODEM builds from
\ the protocol, themselves checked against one literal packet whose CRC and sum
\ Python's binascii.crc_hqx and sum computed.
\ Run: bin/hb --load src/lib/xmodem-test.f
require src/lib/test/assert.f
require src/lib/test/xmodem-frame.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/xmodem.f

package XMODEM-TEST
private

CAST: BLEN>N ( NUMBER:byte-len -- n )

TYPED-VARIABLE DATA ^VEC:vector<u8>    \ the payload a case sends
TYPED-VARIABLE WIRE ^VEC:vector<u8>    \ the packet the protocol asks for
TYPED-VARIABLE MADE ^VEC:vector<u8>    \ ENCODE's output

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: EMPTY ( ^VEC:vector<u8> -- ^VEC:vector<u8> ) dup 0 VEC:RESIZE ;

: FRAME! ( str n n bool -- ) WIRE @ EMPTY TEST-XMODEM:FRAME+ ;

: COUNTING ( n -- str )
   DATA @ EMPTY TEST-XMODEM:COUNTING+  DATA @ VEC:BYTES ;

: TEXT$ ( -- str )
   s" The quick brown fox jumps over the lazy dog; 0123456789 packets of XMODEM end with a check value." ;

\ TEXT$ as packet 1 without its trailer: 31 padding bytes fill the block.
: LITERAL+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   S\" \x01\x01\xFE" v VEC:APPEND  TEXT$ v VEC:APPEND
   S\" \x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A" v VEC:APPEND
   S\" \x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A" v VEC:APPEND
   S\" \x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A\x1A" v VEC:APPEND ;

: LITERAL-CASE ( -- )
   s" the test's CRC packet is the one computed elsewhere" T-LABEL
   MADE @ EMPTY LITERAL+  S\" \xEA\x74" MADE @ VEC:APPEND
   TEXT$ 1 128 true FRAME!
   WIRE @ VEC:BYTES MADE @ VEC:BYTES STR:= TTRUE

   s" ... and so is its checksum packet" T-LABEL
   MADE @ EMPTY LITERAL+  S\" \x8E" MADE @ VEC:APPEND
   TEXT$ 1 128 false FRAME!
   WIRE @ VEC:BYTES MADE @ VEC:BYTES STR:= TTRUE ;

: KIND ( bool -- XMODEM:check-kind )
   if XMODEM:CRC else XMODEM:SUM then ;

: CARRIED ( str n n bool -- )
   {: data:str sequence:n block:n crc:bool :}
   data sequence block crc FRAME!

   s" ENCODE writes the protocol's packet over what its output held" T-LABEL
   data sequence XMODEM:SEQUENCE block XMODEM:BLOCK crc KIND MADE @ XMODEM:ENCODE
   MADE @ VEC:BYTES WIRE @ VEC:BYTES STR:= TTRUE

   s" DECODE answers the packet's whole block and its sequence" T-LABEL
   WIRE @ VEC:BYTES crc KIND XMODEM:DECODE XMODEM:SEQUENCE>N sequence T=
   WIRE @ VEC:BYTES STR:DATA 3 + block >str STR:= TTRUE ;

: VALID-CASE ( n bool -- )
   {: block:n crc:bool :}
   s" " 1 block crc CARRIED
   s" 123456789" 255 block crc CARRIED
   block COUNTING 0 block crc CARRIED ;

\ The casts make the values the checked constructors reject.
: ENCODE-REJECTS ( str n n n -- )
   {: data:str sequence:n block:n kind:n :}
   s" preserved" MADE @ EMPTY VEC:APPEND
   [: data sequence XMODEM:>SEQUENCE block XMODEM:>PAYLOAD-SIZE
      kind XMODEM:>CHECK-KIND MADE @ XMODEM:ENCODE ;]
   E-XMODEM-OPERAND TTHROWSQ
   MADE @ VEC:BYTES s" preserved" T$= ;

: OPERAND-CASE ( -- )
   s" ENCODE rejects a bad operand and leaves its output alone" T-LABEL
   s" a"   -1  128  1 ENCODE-REJECTS
   s" a"  256  128  1 ENCODE-REJECTS
   s" a"    1  127  1 ENCODE-REJECTS
   s" a"    1  129  1 ENCODE-REJECTS
   s" a"    1    0  1 ENCODE-REJECTS
   s" a"    1  128 -1 ENCODE-REJECTS
   s" a"    1  128  2 ENCODE-REJECTS
   129 COUNTING   1  128 1 ENCODE-REJECTS
   1025 COUNTING  1 1024 1 ENCODE-REJECTS ;

: DECODE-REJECTS ( str n n -- )
   {: packet:str kind:n error:n :}
   [: packet kind XMODEM:>CHECK-KIND XMODEM:DECODE drop drop ;] error TTHROWSQ ;

: FLIP ( n n -- )
   {: at:n mask:n :}
   WIRE @ at VEC:AT {: p :}
   p c@ mask xor >U8 p c! ;

\ The packet with the masked bits of one byte flipped, and then whole again.
: CHANGED-REJECTS ( n n n -- )
   {: at:n mask:n kind:n :}
   at mask FLIP
   WIRE @ VEC:BYTES kind E-XMODEM-FRAME DECODE-REJECTS
   at mask FLIP ;

: FRAME-CASE ( -- )
   128 COUNTING 1 128 true FRAME!
   WIRE @ VEC:BYTES {: packet:str :}

   s" DECODE rejects a packet cut short anywhere" T-LABEL
   packet STR:LEN 0 do
      packet STR:DATA i >str 1 E-XMODEM-FRAME DECODE-REJECTS
   loop

   s" DECODE rejects a packet with any one byte changed" T-LABEL
   packet STR:LEN 0 do i 1 1 CHANGED-REJECTS loop

   s" DECODE rejects a 128-byte packet that starts as a 1024-byte one" T-LABEL
   0 3 1 CHANGED-REJECTS

   s" DECODE rejects a packet read under the other check" T-LABEL
   packet 0 E-XMODEM-FRAME DECODE-REJECTS

   s" DECODE rejects an unknown check kind" T-LABEL
   packet 2 E-XMODEM-OPERAND DECODE-REJECTS

   s" DECODE rejects a byte after the packet" T-LABEL
   0 WIRE @ TEST-XMODEM:PUT
   WIRE @ VEC:BYTES 1 E-XMODEM-FRAME DECODE-REJECTS

   s" DECODE rejects a wrong checksum" T-LABEL
   s" binary" 7 1024 false FRAME!
   WIRE @ VEC:COUNT 1- 1 0 CHANGED-REJECTS ;

: SIZE-CASE ( -- )
   s" PACKET-BYTES counts the header, the block and the trailer" T-LABEL
   1024 XMODEM:BLOCK XMODEM:CRC XMODEM:PACKET-BYTES BLEN>N 1029 T=
   128 XMODEM:BLOCK XMODEM:SUM XMODEM:PACKET-BYTES BLEN>N 132 T= ;

public

: RUN ( -- )
   T-RESET
   FRESH DATA !  FRESH WIRE !  FRESH MADE !
   LITERAL-CASE
   128 true VALID-CASE  128 false VALID-CASE
   1024 true VALID-CASE  1024 false VALID-CASE
   OPERAND-CASE
   FRAME-CASE
   SIZE-CASE
   DATA @ VEC:DELETE  WIRE @ VEC:DELETE  MADE @ VEC:DELETE
   T-REPORT
   s" xmodem-test: ok" type cr ;

;package

XMODEM-TEST:RUN
