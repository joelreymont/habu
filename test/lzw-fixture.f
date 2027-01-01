\ Independent MSB-first code author. The literal generator derives width
\ from count since clear, not from decoder state/dictionary mechanics.
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/vector.f

package LZW-FIXTURE
private
STRUCTURE writer DERIVE addr
   FIELD out ^VEC:vector<u8>
   FIELD bits n
   FIELD count n
;STRUCTURE
: NEW ( ^ARENA:arena -- ^writer )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] writer ALLOC:NEW {: w:^ :} al VEC:NEW-BYTES w WRITER-OUT ! w ;
: CODE+ ( n n ^writer -- )
   {: code:n width:n w:^ :}
   w WRITER-BITS @ width lshift code or w WRITER-BITS !
   width w WRITER-COUNT +!
   begin w WRITER-COUNT @ 8 >= while
      w WRITER-COUNT @ 8 - {: n:n :}
      w WRITER-BITS @ n rshift 255 and >U8 w WRITER-OUT @ VEC:PUSH c!
      w WRITER-BITS @ 1 n lshift 1- and w WRITER-BITS ! n w WRITER-COUNT !
   repeat ;
: FINISH ( ^writer -- str )
   {: w:^ :} w WRITER-COUNT @ 0<> if
      w WRITER-BITS @ 8 w WRITER-COUNT @ - lshift >U8 w WRITER-OUT @ VEC:PUSH c!
   then w WRITER-OUT @ VEC:BYTES ;
: WIDTH ( n n -- n )
   {: emitted:n early:n :}
   258 emitted 1- 0 max + early + {: next:n :}
   next 512 < if 9 else next 1024 < if 10 else next 2048 < if 11 else 12 then then then ;
public
: LITERALS ( str n n ^ARENA:arena -- str )
   {: bytes:str early:n segment:n a:^ :} a NEW {: w:^ :}
   256 9 w CODE+ 0 0 begin {: at:n emitted:n :}
      at bytes STR:LEN = if 257 emitted early WIDTH w CODE+ w FINISH exit then
      emitted segment = if 256 emitted early WIDTH w CODE+ 0 else emitted then {: n:n :}
      bytes STR:DATA at + c@ n early WIDTH w CODE+ at 1+ n 1+
   again ;
: REPEATED ( n n ^ARENA:arena -- str )
   {: count:n early:n a:^ :} a NEW {: w:^ :}
   256 9 w CODE+ 65 9 w CODE+
   count 1- 0 ?do 258 i + i 1+ early WIDTH w CODE+ loop
   257 count early WIDTH w CODE+ w FINISH ;
;package
