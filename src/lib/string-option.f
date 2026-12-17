\ string-option.f - the STR words that answer option<a> and the string builders.
\ They load after the kernel: option<a> is an ENUM, and kernel files build ENUM
\ with STR's folded comparison. The BUF-* builders throw error.f's
\ E-STR-CAPACITY instead of truncating.
\
\ The SB builder's text starts in the first room of its band in the task's
\ DATA. A growth past it at least doubles the room into a block of the task's
\ own block heap, after one cell naming the block it grew from, none for the
\ first; a later growth refits the block in place when it can, else takes a
\ new one. The room or block a text leaves is kept, so an SB$ text stays
\ readable until the task ends, and its bytes stay as built until an SB-RESET
\ is followed by a write.
\ STORAGE CLASS: the SB builder is TASK-LOCAL (its band in the task's DATA,
\ its blocks in the task's heap, freed when the task's region is released);
\ the BUF-* family is CALLER-OWNED, the builder for one shared by two tasks;
\ the rest is pure.

s" src/lib/error.f" required
s" src/lib/adt/option.f" required
s" src/lib/string.f" required

package STR
private EXPORT BOOT:data-base
EXPORT STRING-ABI:ROOM-BYTES
EXPORT STRING-ABI:TEXT-OFF
EXPORT STRING-ABI:MORE-OFF
EXPORT STRING-ABI:LEN-OFF
EXPORT STRING-ABI:ROOM-OFF
public
\ Here a bare = or < is STR's string word, so integer tests avoid both.

: INDEX-OF ( str n -- option<idx> ) {: s:str c:n :}   \ SOME first index of byte c, else NONE
   0 begin s STR:LEN over > while
      dup s STR:DATA + c@ c <> 0= if >IDX OPTION:SOME exit then
      1+
   repeat drop OPTION:NONE ;

private
: SIGNIFICANT ( str -- str ) {: s:str :}   \ digits s holds after its leading zeros, at least one
   0 begin s STR:LEN 1- over > if dup s STR:DATA + c@ ZERO <> 0= else FALSE then while
      1+
   repeat s STR:DATA over + s STR:LEN rot - >str ;
public

: PARSE-POS ( str -- option<n> ) {: s:str :}   \ SOME parsed nonnegative bounded i64, else NONE
   s DIGITS? 0= if OPTION:NONE exit then
   s SIGNIFICANT MAX-I64$ I64-DIGITS >str DIGITS<= 0= if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      swap BASE * over s STR:DATA + c@ DIGIT-VALUE + swap
      1+
   repeat drop OPTION:SOME ;

: PARSE-NEG ( str -- option<n> ) {: s:str :}   \ SOME parsed negative bounded i64, else NONE
   s DIGITS? 0= if OPTION:NONE exit then
   s SIGNIFICANT MIN-I64$ I64-DIGITS >str DIGITS<= 0= if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      swap BASE * over s STR:DATA + c@ DIGIT-VALUE - swap
      1+
   repeat drop OPTION:SOME ;

: >NUMBER? ( str -- option<n> ) {: s:str :}   \ SOME optional-sign bounded i64, else NONE
   s STR:LEN 0= if OPTION:NONE exit then
   s STR:DATA c@ MINUS <> 0= if
      s STR:LEN 1 <> 0= if OPTION:NONE exit then
      s STR:DATA 1+ s STR:LEN 1- >str PARSE-NEG exit
   then
   s STR:DATA c@ PLUS <> 0= if
      s STR:LEN 1 <> 0= if OPTION:NONE exit then
      s STR:DATA 1+ s STR:LEN 1- >str PARSE-POS exit
   then
   s PARSE-POS ;

\ Sixteen digits fill the cell, so the top digit sets the sign bit and
\ FFFFFFFFFFFFFFFF is -1: the bit pattern, not a bounded magnitude.
: HEX>NUMBER? ( str -- option<n> )   \ SOME the cell the 1..16 hex digits spell, else NONE
   {: s:str :}
   s STR:LEN 0= if OPTION:NONE exit then
   s STR:LEN HEX-MAX-DIGITS > if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      dup s STR:DATA + c@ dup HEX-DIGIT? 0= if drop 2drop OPTION:NONE exit then
      HEX-DIGIT-VALUE rot HEX-BASE * + swap
      1+
   repeat drop OPTION:SOME ;

\ An offset into the whole text; NONE for a start outside [0, length].
: FIND-SUB-FROM ( str str n -- option<idx> )   \ SOME first offset of b in a at or after start, else NONE
   {: s:str t:str start:n :}
   start 0< start s STR:LEN > or if OPTION:NONE exit then
   t STR:LEN 0= if start >IDX OPTION:SOME exit then
   s t start FALSE TWO-WAY {: j:n :}
   j 0< if OPTION:NONE exit then
   j >IDX OPTION:SOME ;

: FIND-SUB ( str str -- option<idx> )   \ SOME first offset of b in a (empty needle -> SOME 0), else NONE
   0 FIND-SUB-FROM ;

: CONTAINS? ( str str -- bool )
   FIND-SUB MATCH option
     none OF FALSE ENDOF
     some OF drop TRUE ENDOF
   ;MATCH ;

: CONTAINS-CI? ( str str -- bool )   \ whether a holds b, letters compared as =CI compares them
   {: s:str t:str :}
   t STR:LEN 0= if TRUE exit then
   s t 0 TRUE TWO-WAY 0< 0= ;

private
CAST: >LINK-CELL ( ^u8 -- ^nullable<u8> )
CAST: >N-CELL ( ^u8 -- ^n )

\ The builder's cells in the DATA region at a base.
: TEXT-AT ( ^u8 -- ^n ) TEXT-OFF + >N-CELL ;
: MORE-AT ( ^u8 -- ^n ) MORE-OFF + >N-CELL ;
: LEN-AT ( ^u8 -- ^n ) LEN-OFF + >N-CELL ;

: SB-BASE ( -- ^u8 ) data-base BYTE-VIEW ;
: SB-DIST ( -- ^n ) SB-BASE TEXT-AT ;
: SB-MORE ( -- ^n ) SB-BASE MORE-AT ;
: SB-LEN ( -- ^n ) SB-BASE LEN-AT ;
: FIRST-ROOM ( -- ^u8 ) SB-BASE ROOM-OFF + ;

\ A zeroed band's text is empty and lies in the first room, so no task start
\ sets a cell.
: SB-TEXT ( -- ^u8 ) FIRST-ROOM SB-DIST @ + ;
: SB-ROOM ( -- n ) SB-MORE @ ROOM-BYTES + ;

: IN-BLOCK? ( -- bool ) SB-DIST @ 0<> ;

: BLOCK-OF ( ^u8 -- ^u8 ) 1 cells - ;
: TEXT-OF ( ^u8 -- ^u8 ) 1 cells + ;

: REFIT? ( n -- bool )
   {: room:n :}
   IN-BLOCK? 0= if false exit then
   SB-TEXT BLOCK-OF SB-ROOM 1 cells + room 1 cells + BLOCK-HEAP:REFIT ;

\ A failed TAKE throws before any cell changes. A taken block is zeroed, so
\ the first block's link is none and the chain never names the first room.
: MOVE-TO ( n -- )
   1 cells + BLOCK-HEAP:TAKE {: b:^ :}
   IN-BLOCK? if SB-TEXT BLOCK-OF NULLABLE:SOME b >LINK-CELL ! then
   SB-TEXT b TEXT-OF SB-LEN @ BYTE-COPY
   b TEXT-OF FIRST-ROOM - SB-DIST ! ;

: GROW ( n -- )
   SB-ROOM 2 * max {: room:n :}
   room REFIT? 0= if room MOVE-TO then
   room ROOM-BYTES - SB-MORE ! ;

\ The text's length after n more bytes, with room for them.
: MAKE-ROOM ( n -- n )
   SB-LEN @ + dup SB-ROOM > if dup GROW then ;

\ Frees a block, answering the one it grew from and whether there was one.
\ Its link is read first: a FREE reuses the cell or unmaps its region.
: FREE-NEXT ( nullable<u8> -- nullable<u8> bool )
   MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF {: b:^ :}  b >LINK-CELL @  b BLOCK-HEAP:FREE  true ENDOF
   ;MATCH ;

\ Clears the builder of the DATA region at a base, then frees every block
\ its text has held.
: SB-RELEASE ( ^u8 -- )
   {: base:^ :}
   base TEXT-AT @ {: dist:n :}
   0 base TEXT-AT !  0 base MORE-AT !  0 base LEN-AT !
   dist 0= if exit then
   base ROOM-OFF + dist + BLOCK-OF NULLABLE:SOME
   begin FREE-NEXT 0= until drop ;

global

: SB-RESET ( -- )
   0 SB-LEN ! ;

: SB-APPEND ( str -- ) {: s:str :}
   s STR:LEN MAKE-ROOM {: new:n :}
   s STR:DATA SB-TEXT SB-LEN @ + s STR:LEN BYTE-COPY
   new SB-LEN ! ;

: SB-APPEND-C ( n -- ) {: c :}
   1 MAKE-ROOM {: new:n :}
   c >U8 SB-TEXT SB-LEN @ + c!
   new SB-LEN ! ;

: SB$ ( -- str )
   SB-TEXT SB-LEN @ >str ;
;package

: STR-LEN ( n -- len )
   >LEN ;

: STR-OFF ( n -- off )
   >OFF ;

: STR-COUNT ( n -- count )
   >COUNT ;

: BUF-CHECK-LEN ( len len ^len -- )
   {: add cap lenp:^ :}
   lenp @ LEN>N cap LEN>N > if E-STR-CAPACITY throw then
   add LEN>N cap LEN>N lenp @ LEN>N - > if E-STR-CAPACITY throw then ;

: BUF-RESET ( ^len -- )
   0 >LEN swap ! ;

: BUF-LEN@ ( ^len -- n )
   @ LEN>N ;

: BUF-APPEND-LEN ( str ^u8 len ^len -- )
   {: src:str dst:^ cap lenp:^ :}
   src STR:LEN STR-LEN cap lenp BUF-CHECK-LEN
   src STR:DATA dst lenp @ LEN>N + src STR:LEN BYTE-COPY
   lenp @ LEN>N src STR:LEN + >LEN lenp ! ;

: BUF-APPEND ( str ^u8 n ^len -- )
   {: src:str dst:^ cap lenp:^ :}
   src dst cap STR-LEN lenp BUF-APPEND-LEN ;

: BUF-APPEND-C ( n ^u8 n ^len -- )
   {: c dst:^ cap lenp:^ :}
   1 >LEN cap STR-LEN lenp BUF-CHECK-LEN
   c >U8 dst lenp @ LEN>N + c!
   lenp @ LEN>N 1+ >LEN lenp ! ;
