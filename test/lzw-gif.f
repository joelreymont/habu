\ Independent GIF LSB-first literal writer, width derived from emitted
\ count rather than decoder dictionary state. Covers full-table freeze.
require src/lib/lzw.f
require src/lib/test/assert.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/span.f
require test/lzw-fixture.f
package GIF-LZW-TEST
private
: WIDTH ( n n -- n ) {: minimum:n count:n :}
   1 minimum lshift 2 + count 1- 0 max + {: next:n :}
   minimum 1+ begin dup 12 < while dup 1 swap lshift next > if exit then 1+ repeat ;
: CODE+ ( n n ^n ^n ^VEC:vector<u8> -- ) {: code:n width:n bits:^ count:^ out:^ :}
   bits @ code count @ lshift or bits ! width count +!
   begin count @ 8 >= while
      bits @ 255 and >U8 out VEC:PUSH c! bits @ 8 rshift bits ! -8 count +!
   repeat ;
: LITERALS ( str n ^ARENA:arena -- str ) {: pixels:str minimum:n ar:^ :}
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: bits:^ :}
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   1 minimum lshift {: clear:n :}
   clear minimum 1+ bits count out CODE+
   pixels STR:LEN 0 ?do pixels STR:DATA i + c@ minimum i WIDTH bits count out CODE+ loop
   clear 1+ minimum pixels STR:LEN WIDTH bits count out CODE+
   count @ 0<> if bits @ >U8 out VEC:PUSH c! then out VEC:BYTES ;
: READ ( str str ^LZW:decoder ^ARENA:arena -- ) {: raw:str want:str d:^ ar:^ :}
   ar 13 ARENA:ALLOC SPAN:MAKE {: dst:SPAN:span<u8> :}
   0 0 begin {: at:n made:n :}
      d raw at raw STR:LEN at - 1 min STR:SLICE dst LZW:STEP {: used:n n:n done:bool :}
      made n + want STR:LEN <= TTRUE
      dst n SPAN:TAKE SPAN:$ want made n STR:SLICE T$=
      done if at used + raw STR:LEN T= made n + want STR:LEN T= exit then
      used n + 0<> TTRUE at used + made n +
   again ;
: WIDTH-CASES ( ^ARENA:arena -- ) {: ar:^ :}
   9 2 ?do
      ar ARENA:ALLOCATOR VEC:NEW-BYTES {: wanted:^ :}
      5000 0 ?do i 1 j lshift 1- and >U8 wanted VEC:PUSH c! loop
      wanted VEC:BYTES {: data:str :}
      data i ar LITERALS data i ar LZW:OPEN-GIF ar READ
   loop ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   ar WIDTH-CASES
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: large:^ :}
   5000 0 ?do i 255 and >U8 large VEC:PUSH c! loop
   2 0 ?do large VEC:BYTES i 3839 ar LZW-FIXTURE:LITERALS large VEC:BYTES i ar LZW:OPEN ar READ loop
   \ Clear, 0, next code 6, next 7, EOD, low bits first. 0 + 00 + 000.
   s\" \x84\x5F" s\" \x00\x00\x00\x00\x00\x00" 2 ar LZW:OPEN-GIF ar READ
   s" 123456789" 0 6 ar LZW-FIXTURE:LITERALS s" 123456789" 0 ar LZW:OPEN ar READ
   s" 123456789" 1 6 ar LZW-FIXTURE:LITERALS s" 123456789" 1 ar LZW:OPEN ar READ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
GIF-LZW-TEST:MAIN
