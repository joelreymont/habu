\ Small exact JPEG generator: baseline, DC-only 8x8 blocks, one Huffman
\ table for each coefficient class, constant channel values known independently
\ of the codec. No external fixture or encoder is needed.
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f

package JPEG-FIXTURE
private
STRUCTURE bits DERIVE addr
   FIELD out ^VEC:vector<u8>
   FIELD byte n
   FIELD count n
;STRUCTURE
: BYTE+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n >U8 v VEC:PUSH c! ;
: U16+ ( n ^VEC:vector<u8> -- )
   {: n:n v:^ :} n 8 rshift v BYTE+ n 255 and v BYTE+ ;
: ENTROPY+ ( n ^bits -- )
   {: bit:n b:^ :} b BITS-BYTE @ 1 lshift bit or b BITS-BYTE !
   1 b BITS-COUNT +! b BITS-COUNT @ 8 = if
      b BITS-BYTE @ b BITS-OUT @ BYTE+
      b BITS-BYTE @ 255 = if 0 b BITS-OUT @ BYTE+ then
      0 b BITS-COUNT ! 0 b BITS-BYTE !
   then ;
: BITS+ ( n n ^bits -- )
   {: n:n count:n b:^ :}
   count 0 ?do n count i - 1- rshift 1 and b ENTROPY+ loop ;
: CATEGORY ( n -- n )
   abs 0 begin over 0<> while 1+ swap 1 rshift swap repeat nip ;
: DC+ ( n ^bits -- )
   {: diff:n b:^ :} diff CATEGORY {: width:n :} width 4 b BITS+
   width 0<> if diff 0< if 1 width lshift 1- diff + else diff then width b BITS+ then
   0 1 b BITS+ ;
public
\ A constant gray (1 channel), or three-component neutral gray JPEG.
\ Width, height and exact decoded sample are independent generator inputs.
: GRAY ( n n n n ^ARENA:arena -- ^VEC:vector<u8> )
   {: w:n h:n channels:n gray:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: v:^ :}
   S\" \xff\xd8\xff\xdb\x00\x43\x00" v VEC:APPEND
   64 0 ?do 1 v BYTE+ loop
   S\" \xff\xc0" v VEC:APPEND channels 3 * 8 + v U16+
   8 v BYTE+ h v U16+ w v U16+ channels v BYTE+
   channels 0 ?do i 1+ v BYTE+ $11 v BYTE+ 0 v BYTE+ loop
   S\" \xff\xc4\x00\x31\x00" v VEC:APPEND
   16 0 ?do i 3 = if 12 else 0 then v BYTE+ loop
   12 0 ?do i v BYTE+ loop
   $10 v BYTE+ 1 v BYTE+ 15 0 ?do 0 v BYTE+ loop 0 v BYTE+
   S\" \xff\xda" v VEC:APPEND channels 2 * 6 + v U16+ channels v BYTE+
   channels 0 ?do i 1+ v BYTE+ 0 v BYTE+ loop
   0 v BYTE+ 63 v BYTE+ 0 v BYTE+
   al [type] bits ALLOC:NEW {: b:^ :} v b BITS-OUT !
   w 7 + 8 / h 7 + 8 / * 0 ?do
      channels 0 ?do
         j 0= i 0= and if gray 128 - 8 * else 0 then b DC+
      loop
   loop
   begin b BITS-COUNT @ 0<> while 1 b ENTROPY+ repeat
   S\" \xff\xd9" v VEC:APPEND v ;
;package
