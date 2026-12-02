\ jsonl-test.f - the JSONL memory splitter through the public API: drawn
\ lines joined into a text split back into themselves, and the rejections.
\ Run: bin/hb --load src/lib/jsonl-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/unicode/visible.f
require src/lib/test/assert.f
require src/lib/jsonl.f

package JSONL-TEST
private

: REJECTIONS ( -- )
   [: s" a" STR:DATA -1 >str 0 JSONL:SPLIT-LINE drop drop drop ;] JSONL:E-SOURCE TTHROWSQ
   [: NULL-PTR 1 >str 0 JSONL:SPLIT-LINE drop drop drop ;] JSONL:E-SOURCE TTHROWSQ
   [: s" a" -1 JSONL:SPLIT-LINE drop drop drop ;] JSONL:E-SOURCE TTHROWSQ ;

\ The round trip: drawn lines, each ended by LF but a nonempty last one whose
\ LF is drawn cut, split back into themselves and the position after each;
\ at and past the text's end no line starts. ENDS holds the offset at which
\ each line's bytes end.

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
TYPED-VARIABLE TEXT ^VEC:vector<u8>
TYPED-VARIABLE ENDS ^VEC:vector<n>
TYPED-VARIABLE SHOWN ^VEC:vector<u8>

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ The bytes a line draws, the simplest first; a draw past them is any byte
\ but LF.
: POOL ( -- str ) s\" a\r{" ;

: BYTE ( -- n )
   POOL STR:LEN 1+ PROP:RND% {: k:n :}
   k POOL STR:LEN < if POOL STR:DATA k + c@ exit then
   255 PROP:RND% dup STR:LF >= if 1+ then ;

: DRAW-LINE ( -- )
   begin 4 PROP:RND% 0<> while BYTE TEXT @ VEC:PUSH c! repeat
   TEXT @ VEC:COUNT ENDS @ VEC:PUSH !
   STR:LF TEXT @ VEC:PUSH c! ;

\ Drops the final LF, when drawn, unless it ends an empty line.
: CUT ( -- )
   TEXT @ VEC:BYTES {: s:str :}
   s STR:LEN 0= if exit then
   s STR:LEN 1 = if exit then
   s STR:DATA s STR:LEN 2 - + c@ STR:LF = if exit then
   2 PROP:RND% 0<> if TEXT @ s STR:LEN 1- VEC:RESIZE then ;

: DRAW-TEXT ( -- str )
   TEXT @ 0 VEC:RESIZE  ENDS @ 0 VEC:RESIZE
   begin 6 PROP:RND% 0<> while DRAW-LINE repeat
   CUT  TEXT @ VEC:BYTES ;

: NOTE-TEXT ( str -- )
   {: text:str :}
   SHOWN @ 0 VEC:RESIZE  text SHOWN @ UNICODE-VISIBLE:APPEND
   s" text `" PROP:NOTE  SHOWN @ VEC:BYTES PROP:NOTE  s" `; " PROP:NOTE ;

\ Drawn line at of the text and the position after it.
: WANT ( str n -- str n )
   {: text:str at:n :}
   at 0= if 0 else ENDS @ at 1- VEC:AT @ 1+ then {: from:n :}
   ENDS @ at VEC:AT @ {: to:n :}
   text from to from - STR:SLICE  to 1+ text STR:LEN min ;

\ The line at pos is drawn line at; answers the position after it.
: LINE-OK? ( str n n -- n bool )
   {: text:str pos:n at:n :}
   text at WANT {: want:str next:n :}
   text pos JSONL:SPLIT-LINE {: line:str got:n found:bool :}
   got  found  line want STR:= and  got next = and ;

\ At pos, or a drawn offset past it, no line starts.
: END-OK? ( str n -- bool )
   {: text:str pos:n :}
   3 PROP:RND% {: k:n :}
   s" past the end by " k PROP:NOTE-N
   text pos k + JSONL:SPLIT-LINE {: line:str got:n found:bool :}
   found 0=  line STR:LEN 0= and  got pos k + = and ;

: SPLITS-OK? ( -- bool )
   DRAW-TEXT {: text:str :}
   text NOTE-TEXT
   0  ENDS @ VEC:COUNT 0 ?do
      text swap i LINE-OK? 0= if drop false unloop exit then
   loop
   text swap END-OK? ;

: ROUND-TRIP ( -- )
   s" drawn lines split back into themselves" T-LABEL
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   FRESH TEXT !  FRESH SHOWN !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ENDS !
   PROPERTY-RUN [: SPLITS-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   TEXT @ VEC:DELETE  SHOWN @ VEC:DELETE  ENDS @ VEC:DELETE ;

public
: RUN ( -- )
   REJECTIONS ROUND-TRIP ;
;package

T-RESET
JSONL-TEST:RUN
T-REPORT
s" jsonl-test: ok" type cr
