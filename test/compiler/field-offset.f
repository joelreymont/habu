\ field-offset.f - a literal added to an address or a value, which the compiler
\ keeps as an offset until a load or store encodes it or another use adds it,
\ gives what adding it at once would. Arm64 encodes up to 4095 widths.
require src/lib/test/assert.f

package FIELD-OFFSET-TEST

5000 constant CELLS-N
100 constant MID                      \ the cell the offsets count from
CELLS-N TYPED-BUFFER ROOM n
CELLS-N TYPED-BUFFER REALS r

: BYTES ( -- ^u8 ) MID ROOM byte-view ;
CAST: >U16S ( ^u8 -- ^u16 )
CAST: >U32S ( ^u8 -- ^u32 )
CAST: R>BITS ( r -- n )
CAST: BITS>R ( n -- r )

\ The byte FILL-ROOM puts at offset off from MID.
: PATTERN ( n -- n ) {: off:n :}
   off 167 * off 8 rshift xor 13 + $FF and ;

: FILL-ROOM ( -- )
   BYTES {: a:^u8 :}
   CELLS-N MID - cells  MID cells negate do
      i PATTERN a i + c!
   loop ;

\ The w bytes at a plus off, low first, each read alone at a computed address.
: PEEK ( ^u8 n n -- n ) {: a:^u8 off:n w:n :}
   0 w 0 ?do  a off i + + c@  i 8 * lshift or  loop ;

\ ---- loads: the check reads the address again ----------------------------------
: MATCHES ( n ^u8 n n -- ) PEEK T= ;

: LOADS-1 ( ^u8 -- ) {: p:^u8 :}
   p 0 + c@  p 0 1 MATCHES
   p 1 + c@  p 1 1 MATCHES
   p 4095 + c@  p 4095 1 MATCHES
   p 4096 + c@  p 4096 1 MATCHES
   p 3 - c@  p -3 1 MATCHES ;

: LOADS-2 ( ^u16 -- ) {: p:^u16 :}
   p 0 + w@  p byte-view 0 2 MATCHES
   p 2 + w@  p byte-view 2 2 MATCHES
   p 8190 + w@  p byte-view 8190 2 MATCHES
   p 8192 + w@  p byte-view 8192 2 MATCHES
   p 5 + w@  p byte-view 5 2 MATCHES
   p 6 - w@  p byte-view -6 2 MATCHES ;

: LOADS-4 ( ^u32 -- ) {: p:^u32 :}
   p 0 + l@  p byte-view 0 4 MATCHES
   p 4 + l@  p byte-view 4 4 MATCHES
   p 16380 + l@  p byte-view 16380 4 MATCHES
   p 16384 + l@  p byte-view 16384 4 MATCHES
   p 6 + l@  p byte-view 6 4 MATCHES
   p 12 - l@  p byte-view -12 4 MATCHES ;

: LOADS-8 ( ^n -- ) {: p:^n :}
   p 0 + @  p byte-view 0 8 MATCHES
   p 8 + @  p byte-view 8 8 MATCHES
   p 32760 + @  p byte-view 32760 8 MATCHES
   p 32768 + @  p byte-view 32768 8 MATCHES
   p 12 + @  p byte-view 12 8 MATCHES
   p 24 - @  p byte-view -24 8 MATCHES
   p -24 + @  p byte-view -24 8 MATCHES
   p 8 + 8 - @  p byte-view 0 8 MATCHES ;

\ ---- stores: the bytes on both sides stay --------------------------------------
: KEPT ( n -- ) {: off:n :} BYTES off 1 PEEK off PATTERN T= ;

: STORED ( n ^u8 n n -- ) {: v:n p:^u8 off:n w:n :}
   p off w PEEK v T=
   off 1- KEPT  off w + KEPT
   FILL-ROOM ;

: STORES-1 ( n ^u8 -- ) {: v:n p:^u8 :}
   v p 0 + c!  v p 0 1 STORED
   v p 1 + c!  v p 1 1 STORED
   v p 4095 + c!  v p 4095 1 STORED
   v p 4096 + c!  v p 4096 1 STORED
   v p 3 - c!  v p -3 1 STORED ;

: STORES-2 ( n ^u16 -- ) {: v:n p:^u16 :}
   v p 0 + w!  v p byte-view 0 2 STORED
   v p 2 + w!  v p byte-view 2 2 STORED
   v p 8190 + w!  v p byte-view 8190 2 STORED
   v p 8192 + w!  v p byte-view 8192 2 STORED
   v p 5 + w!  v p byte-view 5 2 STORED
   v p 6 - w!  v p byte-view -6 2 STORED ;

: STORES-4 ( n ^u32 -- ) {: v:n p:^u32 :}
   v p 0 + l!  v p byte-view 0 4 STORED
   v p 4 + l!  v p byte-view 4 4 STORED
   v p 16380 + l!  v p byte-view 16380 4 STORED
   v p 16384 + l!  v p byte-view 16384 4 STORED
   v p 6 + l!  v p byte-view 6 4 STORED
   v p 12 - l!  v p byte-view -12 4 STORED ;

: STORES-8 ( n ^n -- ) {: v:n p:^n :}
   v p 0 + !  v p byte-view 0 8 STORED
   v p 8 + !  v p byte-view 8 8 STORED
   v p 32760 + !  v p byte-view 32760 8 STORED
   v p 32768 + !  v p byte-view 32768 8 STORED
   v p 12 + !  v p byte-view 12 8 STORED
   v p 24 - !  v p byte-view -24 8 STORED
   v 8 + p 8 + !  v 8 + p byte-view 8 8 STORED ;

: MEMORY ( -- )
   FILL-ROOM
   BYTES LOADS-1  BYTES >U16S LOADS-2  BYTES >U32S LOADS-4
   MID ROOM LOADS-8
   $A5 BYTES STORES-1
   $A55A BYTES >U16S STORES-2
   $A55A1234 BYTES >U32S STORES-4
   $25A51234DEADBEEF MID ROOM STORES-8 ;

\ ---- float cells ---------------------------------------------------------------
: REAL ( n -- r ) s>f 0.5 f+ ;

: LOADS-REAL ( ^r n -- ) {: p:^r k:n :}
   p 0 + @  k REAL f= TTRUE
   p 8 + @  k 1+ REAL f= TTRUE
   p 32760 + @  k 4095 + REAL f= TTRUE
   p 32768 + @  k 4096 + REAL f= TTRUE
   p 24 - @  k 3 - REAL f= TTRUE
   p 8 + @ p 16 + @ f+  k 2 * 4 + s>f f= TTRUE ;

: STORES-REAL ( r ^r n -- ) {: v:r p:^r k:n :}
   v p 8 + !  k 1+ REALS @ v f= TTRUE
   v p 32760 + !  k 4095 + REALS @ v f= TTRUE
   v p 32768 + !  k 4096 + REALS @ v f= TTRUE
   v p 24 - !  k 3 - REALS @ v f= TTRUE
   v v f+ p 12 + !  p 12 + @ v v f+ f= TTRUE ;

: FLOATS ( -- )
   CELLS-N 0 ?do i REAL i REALS ! loop
   MID REALS MID LOADS-REAL
   2.25 MID REALS MID STORES-REAL ;

\ ---- values --------------------------------------------------------------------
: DUPED ( ^n -- n n ) 8 + dup @ swap 8 + @ ;
: BOTH ( ^n -- n ) 8 + dup PTR>N swap @ + ;
: SELF ( ^n -- ) dup 16 + PTR>N swap 8 + ! ;

: MIXED ( n -- n ) dup 8 + over 16 + * swap - ;
: SQUARE ( n -- n ) 8 + dup * ;
: UNDER ( n -- n ) dup 8 + - ;
: FROM ( n -- n ) 5 swap 8 + - ;
: CANCEL ( n -- n ) 8 + 8 - ;
: FAR ( n -- n ) $7FFFFFFF + $7FFFFFFF + 1 + $100000000 - ;
: FARTHER ( n -- n ) $8000000000000000 + 3 - $8000000000000000 - ;
: LOCAL-READ ( n -- n ) {: x:n :} x 8 + x * x 3 - + ;
: BOUND ( n -- n ) dup 8 + swap 3 - {: a:n b:n :} a 1000 * b + ;

\ More entries than any target has registers, so the deepest go to memory.
: MANY ( n -- n )
   dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+
   dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+ dup 1+
   + + + + + + + + + + + + + + + + + ;

: OF-REAL ( r -- n ) 0.5 f+ R>BITS 8 + ;
: AS-REAL ( n -- r ) 8 + BITS>R 0.0 f+ ;

: TWO-R ( n -- n n ) dup 8 + 2>r 2r> ;
: TWO-R-OVER ( n -- n n ) dup 8 + swap 2>r 2r> ;

: VALUES ( -- )
   FILL-ROOM
   MID ROOM DUPED  BYTES 16 8 MATCHES  BYTES 8 8 MATCHES
   MID ROOM BOTH  BYTES 8 + PTR>N -  BYTES 8 8 MATCHES
   MID ROOM SELF  MID 1+ ROOM @  MID 2 + ROOM PTR>N T=
   10 MIXED 458 T=
   10 SQUARE 324 T=
   10 UNDER -8 T=
   10 FROM -13 T=
   10 CANCEL 10 T=
   10 FAR 9 T=
   10 FARTHER 7 T=
   10 LOCAL-READ 187 T=
   10 BOUND 18007 T=
   10 MANY 333 T=
   2.25 OF-REAL  2.75 R>BITS -  8 T=
   2.75 R>BITS AS-REAL R>BITS  2.75 R>BITS -  8 T=
   10 TWO-R 18 T= 10 T=
   10 TWO-R-OVER 10 T= 18 T= ;

\ ---- control -------------------------------------------------------------------
\ The offset is added between the compare and its branch.
: JOIN ( n -- n ) dup 8 + swap 10 < if 3 + else 16 - then ;
: JOIN-TWO ( n -- n ) dup 8 + over 10 < if 3 + swap else 16 - swap 1+ then - ;

\ The flag `if` takes and the entry under it share a register.
: FLAGGED ( bool -- n ) dup bool>n 8 + swap if 1+ else 2 + then ;

: BACK ( n -- n ) begin dup 40 < while 8 + repeat ;
: BACK-UNTIL ( n -- n ) begin 8 + dup 40 > until ;
: BACK-FLAG ( n -- n ) begin 8 + dup 40 > over 90 <> and until ;
: WALK ( ^n n -- n ) {: n:n :}
   0 swap n 0 ?do dup 8 + @ rot + swap 8 + loop drop ;
: COUNTED ( n -- n ) 10 0 ?do 8 + loop ;
: BOUNDS ( n -- n ) 0 swap dup 5 + swap ?do i + loop ;
: STEPPED ( n -- n ) 0 swap 20 0 ?do swap i + 1+ swap dup 2 + +loop drop ;
: LEFT ( n -- n ) 10 0 ?do 8 + dup 40 > if leave then loop ;

: CHOSEN ( n n -- n ) {: x:n y:n :}
   x 3 + case
      y 3 + of 1 endof
      y 5 + of 2 endof
      3 swap
   endcase ;

\ A word that recurses is called, never copied in.
: SUM-TO ( n n -- n ) over 0= if nip exit then  over + swap 1- swap RECURSE ;
: CALLED ( n -- n ) dup 8 + swap 2 - 100 SUM-TO + ;

: CONTROL ( -- )
   5 JOIN 16 T=  10 JOIN 2 T=
   5 JOIN-TWO 11 T=  10 JOIN-TWO -9 T=
   true FLAGGED 8 T=  false FLAGGED 10 T=
   1 BACK 41 T=  50 BACK 50 T=
   1 BACK-UNTIL 41 T=
   1 BACK-FLAG 41 T=  82 BACK-FLAG 98 T=
   1 COUNTED 81 T=
   7 BOUNDS 45 T=
   3 STEPPED 34 T=
   1 LEFT 41 T=
   7 7 CHOSEN 1 T=  9 7 CHOSEN 2 T=  8 7 CHOSEN 3 T=
   6 CALLED 124 T=
   CELLS-N 0 ?do i i ROOM ! loop
   MID ROOM 4 WALK 410 T= ;

\ ---- the atomics ---------------------------------------------------------------
: ATOMICS ( ^n -- ) {: p:^n :}
   70 p 8 + atomic!  p 8 + atomic@ 70 T=
   5 p 8 + atomic-add 70 T=
   75 90 p 8 + atomic-cas 75 T=
   p 8 + @ 90 T= ;

T-RESET
MEMORY
FLOATS
VALUES
CONTROL
MID ROOM ATOMICS
T-REPORT
;package
