\ ITU-T T.4/T.6 terminating and make-up run codewords. Compile once to
\ read-only prefix trees, no per-decoder tables.
require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/spool.f
require src/lib/span.f
require src/lib/le.f
package CCITT
public
-10400 s" invalid CCITT fax data" ERROR:CODE E-DATA
-10401 s" unsupported CCITT fax mode" ERROR:CODE E-MODE
private
512 TYPED-BUFFER WHITE-TREE n
512 TYPED-BUFFER BLACK-TREE n
variable WHITE-NODES
variable BLACK-NODES
1 WHITE-NODES ! 1 BLACK-NODES !
: CODE+ ( str n ^n ^n -- )
   {: code:str run:n tree:^ count:^ :}
   0 code STR:LEN 0 ?do {: node:n :}
      tree node 2 * code STR:DATA i + c@ 48 - + cells + {: slot:^ :}
      i code STR:LEN 1- = if
         slot @ 0<> if E-DATA throw then run 1+ negate slot ! 0
      else slot @ dup 0= if drop count @ dup 256 >= if E-DATA throw then
            dup slot ! 1 count +! then
         dup 0< if E-DATA throw then
      then
   loop drop ;
: SERIES+ ( str n n ^n ^n -- )
   {: raw:str first:n step:n tree:^ count:^ :}
   0 first begin {: at:n run:n :}
      raw 32 at STR:SPLIT-NEXT {: code:str next:n more:bool :}
      more 0= if exit then code run tree count CODE+ next run step +
   again ;
s" 00110101 000111 0111 1000 1011 1100 1110 1111 10011 10100 00111 01000 001000 000011 110100 110101" 0 1 0 WHITE-TREE WHITE-NODES SERIES+
s" 101010 101011 0100111 0001100 0001000 0010111 0000011 0000100 0101000 0101011 0010011 0100100 0011000 00000010 00000011 00011010" 16 1 0 WHITE-TREE WHITE-NODES SERIES+
s" 00011011 00010010 00010011 00010100 00010101 00010110 00010111 00101000 00101001 00101010 00101011 00101100 00101101 00000100 00000101 00001010" 32 1 0 WHITE-TREE WHITE-NODES SERIES+
s" 00001011 01010010 01010011 01010100 01010101 00100100 00100101 01011000 01011001 01011010 01011011 01001010 01001011 00110010 00110011 00110100" 48 1 0 WHITE-TREE WHITE-NODES SERIES+
s" 0000110111 010 11 10 011 0011 0010 00011 000101 000100 0000100 0000101 0000111 00000100 00000111 000011000" 0 1 0 BLACK-TREE BLACK-NODES SERIES+
s" 0000010111 0000011000 0000001000 00001100111 00001101000 00001101100 00000110111 00000101000 00000010111 00000011000 000011001010 000011001011 000011001100 000011001101 000001101000 000001101001" 16 1 0 BLACK-TREE BLACK-NODES SERIES+
s" 000001101010 000001101011 000011010010 000011010011 000011010100 000011010101 000011010110 000011010111 000001101100 000001101101 000011011010 000011011011 000001010100 000001010101 000001010110 000001010111" 32 1 0 BLACK-TREE BLACK-NODES SERIES+
s" 000001100100 000001100101 000001010010 000001010011 000000100100 000000110111 000000111000 000000100111 000000101000 000001011000 000001011001 000000101011 000000101100 000001011010 000001100110 000001100111" 48 1 0 BLACK-TREE BLACK-NODES SERIES+
s" 11011 10010 010111 0110111 00110110 00110111 01100100 01100101 01101000 01100111 011001100 011001101 011010010 011010011" 64 64 0 WHITE-TREE WHITE-NODES SERIES+
s" 011010100 011010101 011010110 011010111 011011000 011011001 011011010 011011011 010011000 010011001 010011010 011000 010011011" 960 64 0 WHITE-TREE WHITE-NODES SERIES+
s" 0000001111 000011001000 000011001001 000001011011 000000110011 000000110100 000000110101 0000001101100 0000001101101 0000001001010 0000001001011 0000001001100 0000001001101 0000001110010" 64 64 0 BLACK-TREE BLACK-NODES SERIES+
s" 0000001110011 0000001110100 0000001110101 0000001110110 0000001110111 0000001010010 0000001010011 0000001010100 0000001010101 0000001011010 0000001011011 0000001100100 0000001100101" 960 64 0 BLACK-TREE BLACK-NODES SERIES+
s" 00000001000 00000001100 00000001101 000000010010 000000010011 000000010100 000000010101 000000010110 000000010111 000000011100 000000011101 000000011110 000000011111" 1792 64 0 WHITE-TREE WHITE-NODES SERIES+
s" 00000001000 00000001100 00000001101 000000010010 000000010011 000000010100 000000010101 000000010110 000000010111 000000011100 000000011101 000000011110 000000011111" 1792 64 0 BLACK-TREE BLACK-NODES SERIES+
\ Native scanline decoding: the prior row retains changing positions only.
16384 constant REF-WINDOW
STRUCTURE reader OPAQUE DERIVE addr
   FIELD raw str
   FIELD lsb bool
   FIELD bit-position n
   FIELD columns n
   FIELD prior ^SPOOL:stream
   FIELD current ^SPOOL:stream
   FIELD entry ^u8
   FIELD cache str
   FIELD cache-from n
   FIELD cache-size n
   FIELD ref-at n
;STRUCTURE
: NEW ( str n bool ^ARENA:arena -- ^reader )
   {: raw:str columns:n two:bool a:^ :}
   columns 0 <= if E-DATA throw then
   a ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :}
   raw r READER-RAW ! columns r READER-COLUMNS !
   two if a SPOOL:OPEN r READER-PRIOR ! a SPOOL:OPEN r READER-CURRENT !
      a 8 ARENA:ALLOC drop r READER-ENTRY !
      a REF-WINDOW ARENA:ALLOC >str r READER-CACHE ! then r ;
: BIT ( ^reader -- n )
   {: r:^ :} r READER-BIT-POSITION @ {: bit:n :}
   bit 8 / {: byte:n :} r READER-RAW @ {: raw:str :}
   byte raw STR:LEN >= if E-DATA throw then
   bit 1+ r READER-BIT-POSITION !
   raw STR:DATA byte + c@ r READER-LSB @ if bit 7 and else 7 bit 7 and - then rshift 1 and ;
: ALIGN ( ^reader -- )
   {: r:^ :} begin r READER-BIT-POSITION @ 7 and 0<> while r BIT 0<> if E-DATA throw then repeat ;
: EOL? ( ^reader -- bool )
   {: r:^ :} r READER-BIT-POSITION @ {: start:n :}
   0 begin r BIT 0= while 1+ repeat 11 >= if true else start r READER-BIT-POSITION ! false then ;
: EOL ( ^reader -- ) EOL? 0= if E-DATA throw then ;
: CODE ( ^reader bool -- n )
   {: r:^ black:bool :} black if 0 BLACK-TREE else 0 WHITE-TREE then {: tree:^ :}
   0 begin r BIT over 2 * + cells tree + @ swap drop
      dup 0= if E-DATA throw then dup 0< if negate 1- exit then
   again ;
: RUN-LENGTH ( ^reader bool n -- n )
   {: r:^ black:bool room:n :}
   0 begin {: total:n :}
      r black CODE {: value:n :} value room total - > if E-DATA throw then
      total value + value 64 < if exit then
   again ;
: TRANSITION ( ^reader n -- )
   {: r:^ x:n :} x r READER-COLUMNS @ >= if exit then
   r READER-CURRENT @ dup NULL-PTR = if drop exit then {: current:^ :}
   x r READER-ENTRY @ LE:U64!
   r READER-ENTRY @ 8 >str current SPOOL:APPEND ;
: REFILL ( ^reader n -- )
   {: r:^ byte:n :}
   byte REF-WINDOW / REF-WINDOW * {: at:n :}
   r READER-PRIOR @ SPOOL:SIZE at - REF-WINDOW min {: n:n :}
   r READER-PRIOR @ at r READER-CACHE @ STR:DATA n SPAN:MAKE SPOOL:READ-AT
   at r READER-CACHE-FROM ! n r READER-CACHE-SIZE ! ;
: REF-POS ( ^reader n -- n )
   {: r:^ item:n :} r READER-PRIOR @ SPOOL:SIZE 8 / item <= if r READER-COLUMNS @ exit then
   item 8 * {: byte:n :}
   byte r READER-CACHE-FROM @ < byte r READER-CACHE-FROM @ - r READER-CACHE-SIZE @ >= or
   if r byte REFILL then
   r READER-CACHE @ STR:DATA byte r READER-CACHE-FROM @ - + LE:U64@ ;
: REFERENCE ( ^reader n bool bool -- n n )
   {: r:^ x:n black:bool start:bool :}
   r READER-REF-AT @ begin {: item:n :}
      r item REF-POS {: pos:n :}
      pos r READER-COLUMNS @ = pos x > or start pos x = and or if
         item r READER-REF-AT !
         item 1 and black if 0<> else 0= then if item else item 1+ then {: b:n :}
         r b REF-POS r b 1+ REF-POS exit then
      item 1+
   again ;
: ROW-SWAP ( ^reader -- )
   {: r:^ :} r READER-PRIOR @ dup NULL-PTR = if drop exit then
   r READER-CURRENT @ r READER-PRIOR ! dup SPOOL:RESET r READER-CURRENT !
   0 r READER-REF-AT ! 0 r READER-CACHE-SIZE ! 0 r READER-CACHE-FROM ! ;
: ONE-DIMENSION ( ^reader [ bool n -- ] -- )
   {: r:^ sink :}
   0 false true begin {: x:n black:bool start:bool :}
      x r READER-COLUMNS @ = if exit then
      r black r READER-COLUMNS @ x - RUN-LENGTH {: n:n :}
      n 0= start 0= and if E-DATA throw then black n sink execute
      x n + dup r swap TRANSITION black 0= false
   again ;
\ -3..3 vertical displacement; 4 pass; 5 horizontal.
: MODE ( ^reader -- n )
   {: r:^ :} r BIT 0<> if 0 exit then
   r BIT 0<> if r BIT 0<> if 1 else -1 then exit then
   r BIT 0<> if 5 exit then r BIT 0<> if 4 exit then
   r BIT 0<> if r BIT 0<> if 2 else -2 then exit then
   r BIT 0<> if r BIT 0<> if 3 else -3 then exit then
   r BIT 0<> if E-MODE throw then E-DATA throw ;
: HORIZONTAL ( ^reader n bool bool [ bool n -- ] -- n )
   {: r:^ x:n black:bool start:bool sink :}
   r black r READER-COLUMNS @ x - RUN-LENGTH {: n:n :}
   n 0= start 0= and if E-DATA throw then
   black n sink execute x n + {: a1:n :} r a1 TRANSITION
   r black 0= r READER-COLUMNS @ a1 - RUN-LENGTH {: m:n :}
   m 0= a1 r READER-COLUMNS @ <> and if E-DATA throw then
   black 0= m sink execute a1 m + dup r swap TRANSITION ;
: TWO-DIMENSION ( ^reader [ bool n -- ] -- )
   {: r:^ sink :}
   0 false true begin {: x:n black:bool start:bool :}
      x r READER-COLUMNS @ = if exit then
      r MODE {: mode:n :}
      mode 5 = if r x black start sink HORIZONTAL black false
      else r x black start REFERENCE {: b1:n b2:n :}
         mode 4 = if b2 x <= if E-DATA throw then black b2 x - sink execute b2 black false
         else mode 0 > if b1 r READER-COLUMNS @ mode - > if E-DATA throw then then
            b1 mode + {: a1:n :} a1 x < a1 r READER-COLUMNS @ > or a1 x = start 0= and or if E-DATA throw then
            black a1 x - sink execute r a1 TRANSITION a1 black 0= false then
      then
   again ;
: FAX-END ( ^reader n -- )
   {: r:^ k:n :}
   k 0< if 2 else 6 then 0 ?do r EOL k 0 > if r BIT 1 <> if E-DATA throw then then loop
   r READER-BIT-POSITION @ 7 + 8 / r READER-RAW @ STR:LEN <> if E-DATA throw then ;
: EXHAUSTED ( ^reader n -- )
   {: r:^ k:n :}
   r READER-BIT-POSITION @ 7 + 8 / r READER-RAW @ STR:LEN = if r ALIGN else r k FAX-END then ;
: RUNS-IN ( str n n n bool bool bool bool bool [ bool n -- ] ^ARENA:arena -- )
   {: raw:str columns:n rows:n k:n eol:bool align:bool eob:bool exhaust:bool lsb:bool sink a:^ :}
   rows 0 <= if E-DATA throw then raw columns k 0<> a NEW {: r:^ :}
   lsb r READER-LSB !
   rows 0 ?do
      align if r ALIGN then r EOL? 0= eol and if E-DATA throw then
      k 0= if r sink ONE-DIMENSION
      else k 0< if false else r BIT 1 = then {: one:bool :}
         k 0 > i 0= and one 0= and if E-DATA throw then
         one if r sink ONE-DIMENSION else r sink TWO-DIMENSION then r ROW-SWAP then
   loop
   eob if r k FAX-END else exhaust if r k EXHAUSTED then then ;
public
: RUNS-ORDER ( str n n n bool bool bool bool bool [ bool n -- ] -- )
   {: raw:str columns:n rows:n k:n eol:bool align:bool eob:bool exhaust:bool lsb:bool sink :}
   ARENA:NEW {: a:^ :}
   [: raw columns rows k eol align eob exhaust lsb sink a RUNS-IN ;] [: a ARENA:RELEASE ;] finally ;
\ Exact known image dimensions, signed K (0 1D, negative 2D, positive mixed),
\ EOL/byte-align/EOB flags. Borrow each semantic run in raster order.
\ No decoded scanline or width-sized heap is allocated.
: RUNS ( str n n n bool bool bool bool [ bool n -- ] -- )
   {: raw:str columns:n rows:n k:n eol:bool align:bool eob:bool exhaust:bool sink :}
   raw columns rows k eol align eob exhaust false sink RUNS-ORDER ;
;package
