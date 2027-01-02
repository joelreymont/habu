\ Borrow specifically selected sfnt cmap subtables (ISO 32000-1 9.6.6.4).
\ The decoded font already belongs to the caller; no table copy or cache.
require src/lib/pdf.f
require src/lib/be.f
require src/lib/string.f

package PDF-SFNT
private
: RANGE ( str n n -- str )
   {: bytes:str at:n count:n :}
   at 0< count 0< or at bytes STR:LEN > or count bytes STR:LEN at - > or if PDF:E-SYNTAX throw then
   bytes at count STR:SLICE ;
: U16 ( str n -- n ) 2 RANGE STR:DATA BE:U16@ ;
: U32 ( str n -- n ) 4 RANGE STR:DATA BE:U32@ ;
: S16 ( str n -- n ) 2 RANGE STR:DATA BE:S16@ ;
: FORMAT4 ( str -- )
   {: tab:str :}
   tab 6 U16 {: twice:n :} twice 2 < twice 1 and 0<> or if PDF:E-SYNTAX throw then
   twice 2 / {: n:n :}
   tab STR:LEN 16 n 8 * + < if PDF:E-SYNTAX throw then
   tab 14 n 2 * + U16 0<> if PDF:E-SYNTAX throw then
   -1 n 0 ?do {: previous:n :}
      tab 14 i 2 * + U16 {: end:n :}
      tab 16 n 2 * + i 2 * + U16 {: start:n :}
      start previous <= end previous <= or start end > or if PDF:E-SYNTAX throw then
      16 n 6 * + i 2 * + {: at:n :}
      tab at U16 {: offset:n :}
      offset 1 and 0<> if PDF:E-SYNTAX throw then
      offset 0<> if
         at offset + {: first:n :}
         first 16 n 8 * + < first end start - 2 * + 2 + tab STR:LEN > or if PDF:E-SYNTAX throw then
      then end
   loop $FFFF <> if PDF:E-SYNTAX throw then ;
: FORMAT6 ( str -- )
   {: tab:str :} tab 6 U16 {: first:n :} tab 8 U16 {: count:n :}
   first count + 65536 > tab STR:LEN 10 count 2 * + < or if PDF:E-SYNTAX throw then ;
: FORMAT12 ( str -- )
   {: tab:str :} tab 12 U32 {: n:n :}
   tab 2 U16 0<> if PDF:E-SYNTAX throw then
   tab STR:LEN 16 - 12 / n < if PDF:E-SYNTAX throw then
   -1 n 0 ?do {: previous:n :}
      16 i 12 * + {: at:n :}
      tab at U32 {: start:n :} tab at 4 + U32 {: end:n :} tab at 8 + U32 {: gid:n :}
      start previous <= end start < or end $10FFFF > or gid end start - + 65535 > or if PDF:E-SYNTAX throw then
      end
   loop drop ;
: VALIDATE ( str -- )
   {: tab:str :}
   tab 0 U16 case
      0 of tab STR:LEN 262 <> if PDF:E-SYNTAX throw then endof
      4 of tab FORMAT4 endof
      6 of tab FORMAT6 endof
      12 of tab FORMAT12 endof
      PDF:E-STREAM-FORM throw
   endcase ;
public
\ The font's bytes from its cmap table on, empty for no such table. They do
\ not end where the table's stated length does: fonts are in use that state it
\ a few bytes short of their last subtable, which the file holds.
: CMAP ( str -- str )
   {: font:str :} font 0 U32 {: signature:n :}
   signature $10000 <> signature $74727565 <> and signature $4F54544F <> and if PDF:E-STREAM-FORM throw then
   font 4 U16 {: n:n :}
   font STR:LEN 12 n 16 * + < if PDF:E-SYNTAX throw then
   s" " n 0 ?do {: found:str :}
      12 i 16 * + {: at:n :}
      font at U32 $636D6170 = if
         found STR:LEN 0<> if PDF:E-SYNTAX throw then
         font at 12 + U32 4 < if PDF:E-SYNTAX throw then
         font at 8 + U32 {: from:n :} font from font STR:LEN from - RANGE
      else found then
   loop ;
: SUBTABLE ( str n n -- str )
   {: cmap:str platform:n encoding:n :}
   cmap STR:LEN 0= if s" " exit then
   cmap 0 U16 0<> if PDF:E-SYNTAX throw then
   cmap 2 U16 {: n:n :}
   cmap STR:LEN 4 n 8 * + < if PDF:E-SYNTAX throw then
   -1 n 0 ?do {: found:n :}
      4 i 8 * + {: at:n :}
      cmap at U16 platform = cmap at 2 + U16 encoding = and if
         cmap at 4 + U32 {: offset:n :}
         found 0 >= found offset <> and if PDF:E-SYNTAX throw then offset
      else found then
   loop {: offset:n :}
   offset 0< if s" " exit then offset 4 n 8 * + < if PDF:E-SYNTAX throw then
   cmap offset U16 {: form:n :}
   form 0= form 4 = or form 6 = or if cmap offset 2 + U16
   else form 12 = if cmap offset 4 + U32 else PDF:E-STREAM-FORM throw then then {: length:n :}
   cmap offset length RANGE {: tab:str :} tab VALIDATE tab ;
private
: GLYPH4 ( str n -- n )
   {: tab:str code:n :} code 65535 > if 0 exit then
   tab 6 U16 2 / {: n:n :}
   0 n begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :}
      code tab 14 mid 2 * + U16 > if mid 1+ hi else lo mid then
   repeat drop {: segment:n :}
   segment n >= if 0 exit then
   tab 16 n 2 * + segment 2 * + U16 {: start:n :}
   code start < if 0 exit then
   tab 16 n 4 * + segment 2 * + S16 {: delta:n :}
   16 n 6 * + segment 2 * + {: at:n :} tab at U16 {: offset:n :}
   offset 0= if code delta + 65535 and exit then
   tab at offset + code start - 2 * + U16 dup 0<> if delta + 65535 and then ;
: GLYPH12 ( str n -- n )
   {: tab:str code:n :} tab 12 U32 {: n:n :}
   0 n begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :}
      code tab 16 mid 12 * + 4 + U32 > if mid 1+ hi else lo mid then
   repeat drop {: group:n :}
   group n >= if 0 exit then
   16 group 12 * + {: at:n :} tab at U32 {: start:n :}
   code start < if 0 exit then tab at 8 + U32 code start - + ;
public
\ Lookup is on the already validated borrowed table, not a font-wide
\ Unicode preference. Zero is the unmapped/.notdef glyph ID.
: GLYPH ( str n -- n )
   {: tab:str code:n :} tab STR:LEN 0= code 0< or code $10FFFF > or if 0 exit then
   tab 0 U16 case
      0 of code 255 > if 0 else tab STR:DATA 6 + code + c@ then endof
      4 of tab code GLYPH4 endof
      6 of tab 6 U16 {: first:n :} code first < code first - tab 8 U16 >= or if 0 else tab 10 code first - 2 * + U16 then endof
      12 of tab code GLYPH12 endof
      PDF:E-STREAM-FORM throw
   endcase ;
private
\ Whether a code tells a letter: no control and none of private use.
: LETTER? ( n -- bool )
   {: code:n :}
   code 32 >= code 127 < code 159 > or and code $E000 < code $F8FF > or and ;
: LETTER4 ( str n n -- n )
   {: tab:str segment:n gid:n :}
   tab 6 U16 2 / {: n:n :} segment 2 * {: at:n :}
   tab 14 at + U16 {: end:n :} tab 16 n 2 * + at + U16 {: start:n :}
   tab 16 n 6 * + at + U16 0= if
      gid tab 16 n 4 * + at + S16 - 65535 and {: code:n :}
      code start >= code end <= and code LETTER? and if code else -1 then exit
   then
   end 1+ start ?do i LETTER? if
      tab i GLYPH gid = if i unloop exit then then loop -1 ;
: LETTER12 ( str n n -- n )
   {: tab:str group:n gid:n :} 16 group 12 * + {: at:n :}
   gid tab at 8 + U32 - {: offset:n :} tab at U32 offset + {: code:n :}
   offset 0 >= code tab at 4 + U32 <= and code LETTER? and if code else -1 then ;
\ The lowest letter a subtable gives a glyph, or -1: the glyph's text where the
\ subtable is one of Unicode.
: LETTER-OF ( str n -- n )
   {: tab:str gid:n :} tab STR:LEN 0= gid 0 <= or if -1 exit then
   tab 0 U16 {: form:n :}
   form 4 = if tab 6 U16 2 / 0 ?do tab i gid LETTER4 dup 0 >= if unloop exit then drop loop -1 exit then
   form 12 = if tab 12 U32 0 ?do tab i gid LETTER12 dup 0 >= if unloop exit then drop loop -1 exit then
   form 6 = if tab 6 U16 tab 8 U16 else 0 256 then {: first:n count:n :}
   first count + first ?do i LETTER? if tab i GLYPH gid = if i unloop exit then then loop -1 ;
;package
