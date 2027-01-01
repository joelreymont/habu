\ PNG byte filters. Undo each row in place, borrowing its prior row only
\ when needed. No allocation, image, stream framing or retained state.
require src/lib/string.f
require src/lib/error.f

package PNG-FILTER
private
: PAETH ( n n n -- n )
   {: left:n up:n corner:n :} left up + corner - {: p:n :}
   p left - abs {: a:n :} p up - abs {: b:n :} p corner - abs {: c:n :}
   a b <= a c <= and if left exit then b c <= if up else corner then ;
: ADD ( ^u8 n -- )
   {: at:^ delta:n :} at c@ delta + 255 and >U8 at c! ;
: SUB ( str n -- )
   {: row:str bpp:n :} row STR:DATA {: current:^ :}
   row STR:LEN bpp min {: start:n :} row STR:LEN start ?do current i + current i bpp - + c@ ADD loop ;
: UP ( str str -- )
   {: row:str previous:str :} row STR:DATA {: current:^ :} previous STR:DATA {: prior:^ :}
   row STR:LEN 0 ?do current i + prior i + c@ ADD loop ;
: MIXED ( str str n bool -- )
   {: row:str previous:str bpp:n paeth:bool :}
   row STR:DATA {: current:^ :} previous STR:DATA {: prior:^ :}
   row STR:LEN 0 ?do
      i bpp >= if current i bpp - + c@ else 0 then {: left:n :}
      prior i + c@ {: up:n :}
      paeth if left up i bpp >= if prior i bpp - + c@ else 0 then PAETH
      else left up + 2 / then current i + swap ADD
   loop ;
public
: UNFILTER ( str str n n -- )
   {: row:str previous:str bpp:n filter:n :}
   bpp 0 <= filter 0< or filter 4 > or if E-MEM-SIZE throw then
   filter 0= if exit then
   filter 1 = if row bpp SUB exit then
   row STR:LEN previous STR:LEN <> if E-MEM-SIZE throw then
   filter 2 = if row previous UP else row previous bpp filter 4 = MIXED then ;
\ Undo one fragment of a row. The caller retains only bpp bytes of left
\ and upper-left history, plus the corresponding previous-row fragment.
: UNFILTER-PART ( str str n n n ^u8 ^u8 -- )
   {: row:str prior:str bpp:n mode:n offset:n left:^ corner:^ :}
   row STR:DATA {: cur:^ :}
   row STR:LEN 0 ?do
      offset i + {: at:n :} at bpp mod {: lane:n :}
      at bpp < if 0 0 else left lane + c@ corner lane + c@ then {: l:n ul:n :}
      prior STR:LEN 0= if 0 else prior STR:DATA i + c@ then {: up:n :}
      mode case
         0 of 0 endof 1 of l endof 2 of up endof 3 of l up + 2 / endof
         l up ul PAETH swap
      endcase cur i + swap ADD
      cur i + c@ left lane + c! up >U8 corner lane + c!
   loop ;
;package
