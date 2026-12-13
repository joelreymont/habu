\ Pure source token classes shared by the loader and the interpreter's reader.
\ STORAGE CLASS. CALLER-OWNED: pure predicates over the caller's bytes; no
\ module state.
require src/lib/string.f

package SOURCE-SYNTAX
public

: PARSING-KEYWORD? ( str -- bool ) {: s:str :}
   s s" char" STR:=CI if STR:TRUE exit then
   s s" [char]" STR:=CI if STR:TRUE exit then
   s s" '" STR:= if STR:TRUE exit then
   s s" [']" STR:= ;

\ In a body only the bracketed keywords and `postpone` parse, once no live
\ local claims the token; `char` and `'` there are names.
: BODY-PARSING-KEYWORD? ( str -- bool ) {: s:str :}
   s s" [char]" STR:=CI if STR:TRUE exit then
   s s" postpone" STR:=CI if STR:TRUE exit then
   s s" [']" STR:= ;

\ The engine opens a definition body at these.
: BODY-OPENER? ( str -- bool ) {: s:str :}
   s s" :" STR:= if STR:TRUE exit then
   s s" TRUSTED:" STR:=CI if STR:TRUE exit then
   s s" kernel:" STR:=CI ;

\ Keywords only while the engine interprets: in a body `create` is a call and
\ the others are undefined, so a scanner asks these outside a definition.
: DEFINER-KEYWORD? ( str -- bool ) {: s:str :}
   s s" cast:" STR:=CI if STR:TRUE exit then
   s s" linear:" STR:=CI if STR:TRUE exit then
   s s" defer" STR:=CI if STR:TRUE exit then
   s s" create" STR:=CI if STR:TRUE exit then
   s s" variable" STR:=CI if STR:TRUE exit then
   s s" constant" STR:=CI ;

private
\ The block spellings, the openers first: an id is a spelling's place here.
: BLOCK-WORDS ( -- str )
   s" if begin do ?do case of match [: then until repeat again loop +loop endof endcase ;match ;]" ;
8 constant BLOCK-OPENER-N

\ The end of the spelling that starts at s.
: BLOCK-END ( n -- n )
   begin dup BLOCK-WORDS STR:LEN < while
      BLOCK-WORDS STR:DATA over + c@ 32 = if exit then  1+
   repeat ;

\ The number of spellings and the length of the longest.
: BLOCK-SHAPE ( -- n n )
   0 0 0 begin dup BLOCK-WORDS STR:LEN < while
      {: n:n most:n s:n :}
      s BLOCK-END {: e:n :}
      n 1+  most e s - max  e 1+
   repeat drop ;
BLOCK-SHAPE constant BLOCK-LONGEST constant BLOCK-N

\ An open-addressed table, a power of two at least eight times the spellings'
\ count, so a token that is none mostly finds its home empty: a slot holds
\ id + 1, 0 when empty, at or past the spelling's home.
: BLOCK-ROOM ( -- n )
   1 begin dup BLOCK-N 8 * < while 2 * repeat ;
BLOCK-ROOM constant BLOCK-CAP
BLOCK-CAP TYPED-BUFFER BLOCK-SLOT n
BLOCK-N TYPED-BUFFER BLOCK-START n
BLOCK-N TYPED-BUFFER BLOCK-LEN n

: BLOCK-SPELL ( n -- str ) {: id:n :}
   BLOCK-WORDS STR:DATA  id BLOCK-START @ +  id BLOCK-LEN @ >str ;

\ A nonempty spelling's slot: its length and its first and last bytes, spread
\ by a Fibonacci multiply. Setting bit 5 folds a letter's case, as STR:=CI
\ does, and maps any other byte alike in both spellings.
: BLOCK-HOME ( str -- n ) {: s:str :}
   s STR:DATA c@ $20 or 16 lshift
   s STR:DATA s STR:LEN 1- + c@ $20 or 8 lshift or  s STR:LEN or
   $9E3779B97F4A7C15 *  28 rshift  BLOCK-CAP 1- and ;

\ Records spelling id, which starts at s, and places it in the table.
: BLOCK-LINK ( n n -- ) {: s:n id:n :}
   s id BLOCK-START !
   s BLOCK-END s -  id BLOCK-LEN !
   id BLOCK-SPELL BLOCK-HOME
   begin dup BLOCK-SLOT @ 0 <> while 1+ BLOCK-CAP 1- and repeat
   id 1+ swap BLOCK-SLOT ! ;

: BLOCK-SPLIT ( -- )
   BLOCK-CAP 0 ?do  0 i BLOCK-SLOT !  loop
   0 BLOCK-N 0 ?do  dup i BLOCK-LINK  BLOCK-END 1+  loop drop ;
BLOCK-SPLIT

\ The id of block spelling t, folding case, or -1.
: BLOCK-ID ( str -- n ) {: t:str :}
   t STR:LEN 0=  t STR:LEN BLOCK-LONGEST >  or if -1 exit then
   t BLOCK-HOME
   begin dup BLOCK-SLOT @ dup 0 <> while
      1- {: at:n id:n :}
      id BLOCK-LEN @ t STR:LEN = if id BLOCK-SPELL t STR:=CI if id exit then then
      at 1+ BLOCK-CAP 1- and
   repeat 2drop -1 ;

public
\ Block tokens alter local lifetime only after byte-exact local lookup.
: BLOCK-OPENER? ( str -- bool )
   BLOCK-ID {: id:n :}  id 0 >=  id BLOCK-OPENER-N <  and ;

: BLOCK-CLOSER? ( str -- bool )
   BLOCK-ID BLOCK-OPENER-N >= ;

: ENTRY-OPENER? ( str -- bool ) {: s:str :}
   s s" EPRIM:" STR:=CI if STR:TRUE exit then
   s s" EPPRIM:" STR:=CI ;

\ Both closers write the open entry, so either ends an entry of either family.
: ENTRY-CLOSER? ( str -- bool ) {: s:str :}
   s s" EPRIM;" STR:=CI if STR:TRUE exit then
   s s" ECLOSE-PRIVATE" STR:=CI ;

: ENTRY-ATOM? ( str -- bool ) {: s:str :}
   s STR:LEN 3 >= if s STR:DATA 3 >str s" PE-" STR:=CI if STR:TRUE exit then then
   s STR:LEN 4 >= if s STR:DATA 4 >str s" ;PE-" STR:=CI if STR:TRUE exit then then
   s s" ETRUSTED-ONLY" STR:=CI if STR:TRUE exit then
   s s" EIMMEDIATE" STR:=CI if STR:TRUE exit then
   s s" EFIXED-ABI" STR:=CI ;

: ENTRY-REF? ( str -- bool ) s" REF" STR:=CI ;

;package
