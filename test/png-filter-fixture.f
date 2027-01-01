\ Independent forward encoder for known sample rows. It uses the original
\ unfiltered left/prior values, never the decoder's reconstructed values.
require src/lib/string.f
require src/lib/vector.f

package PNG-FILTER-FIXTURE
private
: PREDICT ( n n n n -- n )
   {: a:n b:n c:n mode:n :}
   mode case
      0 of 0 endof 1 of a endof 2 of b endof 3 of a b + 2 / endof
      4 of
         \ Equivalent Paeth distances from a+b-c to each candidate.
         b c - abs {: da:n :} a c - abs {: db:n :} a b + c 2 * - abs {: dc:n :}
         da db <= da dc <= and if a else db dc <= if b else c then then
      endof
      0 swap
   endcase ;
public
: ROW+ ( str str n n ^VEC:vector<u8> -- )
   {: row:str previous:str bpp:n mode:n out:^ :}
   row STR:DATA {: current:^ :} previous STR:DATA {: prior:^ :}
   row STR:LEN 0 ?do
      current i + c@
      i bpp >= if current i bpp - + c@ else 0 then
      previous STR:LEN 0= if 0 else prior i + c@ then
      i bpp >= previous STR:LEN 0<> and if prior i bpp - + c@ else 0 then
      mode PREDICT - 255 and >U8 out VEC:PUSH c!
   loop ;
;package
