require src/lib/ccitt.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/span.f
require src/lib/test/assert.f
require src/lib/property.f
package CCITT-TEST
EXPORT CCITT:RUNS-IN
private
: PACK ( str ^ARENA:arena -- str )
   {: bits:str a:^ :}
   a ARENA:ALLOCATOR bits STR:LEN 7 + 8 / [type] u8 VEC:NEW-N {: out:^ :}
   bits STR:LEN 0 ?do
      bits STR:DATA i + c@ 49 = if out i 8 / VEC:AT {: p:^ :} p c@ 128 i 7 and rshift or >U8 p c! then
   loop out VEC:BYTES ;
: RUN+ ( bool n ^VEC:vector<u8> -- )
   {: black:bool n:n out:^ :}
   black if 35 else 46 then >U8 {: byte:u8 :}
   n 0 ?do byte out VEC:PUSH c! loop ;
: CHECK-IN ( str str n n n bool bool bool ^ARENA:arena -- )
   {: bits:str expected:str width:n height:n k:n eol:bool align:bool eob:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   bits a PACK width height k eol align eob false [: out RUN+ ;] CCITT:RUNS
   out VEC:BYTES expected T$= ;
: CHECK ( str str n n n bool bool bool -- )
   {: bits:str expected:str width:n height:n k:n eol:bool align:bool eob:bool :}
   ARENA:NEW {: a:^ :} [: bits expected width height k eol align eob a CHECK-IN ;] [: a ARENA:RELEASE ;] finally ;
: EXACT ( -- )
   s" 100100110101000101110001000000000001000000000001" s" ........################........" 8 4 -1 false false true CHECK
   s" 001100011101101110000100000101000000000001000000000001" s" ...##.......##....##...." 8 3 -1 false false true CHECK
   s" 1001100110101000101" s" ........########" 8 2 0 false false false CHECK
   s" 0000000000011001100000000000100110101000101000000000001000000000001000000000001000000000001000000000001000000000001"
   s" ........########" 8 2 0 true false true CHECK
   s" 100110000011010100010100" s" ........########" 8 2 0 false true false CHECK
   s" 00000000000111001100000000000101000000000001100000000000110000000000011000000000001100000000000110000000000011"
   s" ................" 8 2 2 true false true CHECK
   [: s" 00000001" s" ........" 8 1 -1 false false false CHECK ;] CCITT:E-DATA TTHROWSQ
   [: s" 1" s" ........" 8 1 -1 false false true CHECK ;] CCITT:E-DATA TTHROWSQ ;
: CHECK-ALTERNATE ( bool n ^n n -- )
   {: black:bool n:n at:^ width:n :}
   n 0= if exit then n 1 T= at @ width mod 1 and black if 1 else 0 then T= n at +! ;
: WIDE-IN ( n ^ARENA:arena ^ARENA:arena -- n )
   {: width:n a:^ owner:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: bits:^ :}
   width 2 / 0 ?do s" 001000111010" bits VEC:APPEND loop
   width 0 ?do s" 1" bits VEC:APPEND loop
   s" 000000000001000000000001" bits VEC:APPEND
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :}
   bits VEC:BYTES a PACK width 2 -1 false false true false [: at width CHECK-ALTERNATE ;] owner RUNS-IN
   at @ width 2 * T= owner ARENA:PEAK ;
: WIDE ( n -- n )
   {: width:n :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: width a owner WIDE-IN ;] [: a ARENA:RELEASE owner ARENA:RELEASE ;] finally ;
: WHITE-RUN ( bool n -- )
   {: black:bool n:n :} black 0= TTRUE n 1000000000 T= ;
: ORACLE-RUN ( bool n ^n -- )
   {: black:bool length:n at:^ :}
   length 0 ?do at @ 37 / {: y:n :} at @ 37 mod {: x:n :}
      x 13 * y 7 * + x y * + 17 mod 8 < if black TTRUE else black 0= TTRUE then 1 at +!
   loop ;
: ORACLE-CHECK ( str n bool bool ^ARENA:arena -- )
   {: raw:str k:n eol:bool eob:bool a:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :}
   raw 37 19 k eol false eob false [: at ORACLE-RUN ;] CCITT:RUNS at @ 703 T= ;
: ORACLE ( ^ARENA:arena -- )
   {: a:^ :}
   S\" \x26\xa8\xbe\x5f\x2f\x98\xcb\xe5\xf2\xf9\x8f\x0d\x5b\x61\xab\x6c\x31\x09\x43\x10\x94\x30\x64\xd4\xc3\x10\x41\x92\x35\x11\x3a\x86\xe4\xd4\x66\x82\x9a\x33\x8c\x11\x78\x18\x20\x52\x3c\x1d\x04\x62\x0e\x82\x0a\x81\x17\xdb\xa0\x81\x17\xdb\xa0\x82\xb0\x81\x14\xfa\x48\x20\x81\x14\xfa\x48\x2a\x08\x20\x98\x27\x54\x90\x41\x04\xc1\x3a\xa4\x82\x8a\x41\x05\x7d\x52\x49\x04\x15\xf5\x49\x2a\x49\x20\x82\xfa\x49\x24\x92\x08\x2f\xa4\x92\x54\x92\xff\xf4\x92\xff\xf4\x95\xa4\x92\xfb\x49\x24\x92\xfb\x49\x2a\x49\x2a\xee\xd2\x4a\xbb\xb5\x69\x2a\xb6\x13\x49\x55\xb0\x9d\x04\x92\xec\x24\x97\x61\x61\xab\x6c\x35\x6d\x86\x00\x20\x02" -1 false true a ORACLE-CHECK
   S\" \x00\x01\x35\x4f\xbe\xfc\x6f\xbe\xfc\x6e\x00\x01\x35\xa2\x8e\x28\xa3\x88\x00\x01\xb7\x6f\x1d\xbb\x00\x01\x35\x3a\x0b\x42\x00\x01\x16\x00\x01\x35\x1d\x05\xa3\x00\x01\xc7\x6f\x1d\xb8\x00\x01\x1e\x8e\x28\xa3\x8a\x30\x01\x35\x4f\xc6\xfb\xef\xc6\xfb\xee\x00\x01\x1f\x74\xfb\xa7\xc7\xdd\x3e\xe9\xf1\xf0\x01\x35\x4e\x9d\x3a\x1f\x1f\x1d\x3a\x74\xe8\x7c\x7c\x74\xe0\x01\x74\x3a\x1f\x1d\x0e\x9d\x0e\x9d\x0e\x87\xc7\x43\xa7\x43\xa7\x40\x01\x1d\x0e\x87\x43\xa1\xd0\xe8\x74\x3a\x74\x3a\x1d\x0e\x87\x43\xa1\xd0\xe9\xd0\xe0\x01\x35\x43\xa7\x43\xa1\xd0\xe8\x74\x3a\x1d\x0e\x9d\x0e\x87\x43\xa1\xd0\xe8\x74\x3a\x00\x01\x1d\x3a\x1d\x3a\x1d\x0f\x8e\x87\x4e\x87\x4e\x87\x43\xe3\xa1\xd0\xe0\x01\x35\x4e\x87\xc7\xc7\x4e\x9d\x3a\x1f\x1f\x1d\x3a\x74\xe0\x01\x1f\x1f\x74\xfb\xa7\xc7\xdd\x3e\xe9\xf0\x01\x35\x4f\xbe\xfc\x6f\xbe\xfc\x6e\x00\x01\x35\xa2\x8e\x28\xa3\x88" 0 true false a ORACLE-CHECK
   S\" \x00\x01\x9a\xa7\xdf\x7e\x37\xdf\x7e\x37\x00\x01\x43\x56\xd8\x6a\xdb\x0c\x00\x01\xdb\xb7\x8e\xdd\x80\x01\x13\x53\x0c\x41\x06\x48\xd4\x00\x01\x8b\x00\x01\x13\x51\x9a\x0a\x68\xc0\x01\xe3\xb7\x8e\xdc\x00\x01\x11\xe0\xe8\x23\x10\x74\x10\x50\x01\x9a\xa7\xe3\x7d\xf7\xe3\x7d\xf7\x00\x01\x30\x81\x14\xfa\x48\x20\x81\x14\xfa\x48\x28\x00\x01\x9a\xa7\x4e\x9d\x0f\x8f\x8e\x9d\x3a\x74\x3e\x3e\x3a\x70\x01\x0a\x41\x05\x7d\x52\x49\x04\x15\xf5\x49\x28\x00\x01\x8e\x87\x43\xa1\xd0\xe8\x74\x3a\x1d\x3a\x1d\x0e\x87\x43\xa1\xd0\xe8\x74\xe8\x70\x01\x24\x97\xff\xa4\x97\xff\xa4\xa0\x01\x8e\x9d\x0e\x9d\x0e\x87\xc7\x43\xa7\x43\xa7\x43\xa1\xf1\xd0\xe8\x70\x01\x24\x92\xae\xed\x24\xab\xbb\x50\x01\x8f\x8f\xba\x7d\xd3\xe3\xee\x9f\x74\xf8\x00\x01\x20\x92\x5d\x84\x92\xec\x28\x00\x01\x9a\xd1\x47\x14\x51\xc4" 2 true false a ORACLE-CHECK ;
: SHIFT-CODE ( n -- str )
   case -3 of s" 0000010" endof -2 of s" 000010" endof -1 of s" 010" endof
      0 of s" 1" endof 1 of s" 011" endof 2 of s" 000011" endof 3 of s" 0000011" endof CCITT:E-DATA throw endcase ;
: SHIFT-IN ( n n n ^ARENA:arena -- bool )
   {: left:n width:n delta:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: bits:^ :}
   s" 001" bits VEC:APPEND left case 3 of s" 1000" endof 4 of s" 1011" endof 5 of s" 1100" endof CCITT:E-DATA throw endcase bits VEC:APPEND
   width case 1 of s" 010" endof 2 of s" 11" endof 3 of s" 10" endof 4 of s" 011" endof 5 of s" 0011" endof CCITT:E-DATA throw endcase bits VEC:APPEND
   s" 1" bits VEC:APPEND delta SHIFT-CODE bits VEC:APPEND delta SHIFT-CODE bits VEC:APPEND
   s" 1000000000001000000000001" bits VEC:APPEND
   al VEC:NEW-BYTES {: actual:^ :} al VEC:NEW-BYTES {: expected:^ :}
   bits VEC:BYTES a PACK 16 2 -1 false false true false [: actual RUN+ ;] CCITT:RUNS
   2 0 ?do 16 0 ?do left j delta * + {: x:n :}
      i x >= i x width + < and 1 expected RUN+
   loop loop actual VEC:BYTES expected VEC:BYTES STR:= ;
: SHIFT? ( -- bool )
   3 5 PROP:BETWEEN 1 5 PROP:BETWEEN {: left:n width:n :}
   width negate -3 max width 1- 3 min PROP:BETWEEN {: delta:n :}
   ARENA:NEW {: a:^ :}
   [: left width delta a SHIFT-IN ;] [: a ARENA:RELEASE ;] finally ;
TYPED-VARIABLE CONFIG PROP:config
: RUN ( -- )
   EXACT 8192 WIDE 32768 WIDE 2dup T= s" fax working arena bytes: " type . . cr
   100 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED ! CONFIG ['] SHIFT? PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :}
   [: a ORACLE s" 11000000000001000000000001" a PACK 1000000000 2 -1 false false true false ['] WHITE-RUN CCITT:RUNS ;]
   [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
