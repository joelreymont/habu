\ raw-cell-value-rejections.f - a value fetched from an undeclared cell holds any
\ cell's bits, so it is an `n` where a narrower integer or an address is wanted,
\ whatever fetched it or carried it there; `c,` takes a byte as `c!` does.
require src/lib/test/assert.f
require src/lib/string.f

\ File-global: the programs below compile at run time, in the scope a real
\ program writes them in.
variable RCV-V
create RCV-BUF 64 allot
: RCV-U8 ( u8 -- ) drop ;
: RCV-CHAR ( char -- ) drop ;
: RCV-U16 ( u16 -- ) drop ;
: RCV-U32 ( u32 -- ) drop ;
: RCV-ADDR ( addr -- ) drop ;
: RCV-SAME ( a a -- a ) drop ;
: RCV-BYTE-FD ( u8 fd -- ) 2drop ;
: RCV-FETCH ( ^a -- a ) @ ;
: RCV-STORE ( a ^a -- ) ! ;
: RCV-FETCH-ADDR ( ^addr -- addr ) @ ;

package RAW-CELL-VALUE-TEST

private

: HAS? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TTRUE ;

\ The program is rejected, and its record says says.
: REJECTED ( str str -- ) {: src:str says:str :}
   src T-LABEL
   REJECTION:CAPTURE
   [: src evaluate-closed ;] 70 TTHROWSQ
   says HAS?
   REJECTION:BUFFER-OFF ;

: PASSES ( str -- ) {: src:str :}
   src T-LABEL
   [: src evaluate-closed ;] 0 TTHROWSQ ;

: CASE-NARROW ( -- )
   s" : RCV-A1 ( -- ) RCV-V @ RCV-U8 ;"
      s" `RCV-U8` takes u8; the stack holds n" REJECTED
   s" : RCV-A2 ( -- ) RCV-V @ RCV-CHAR ;"
      s" `RCV-CHAR` takes char; the stack holds n" REJECTED
   s" : RCV-A3 ( -- ) RCV-V @ RCV-U16 ;"
      s" convert it with `>U16`, or declare the cell, as `TYPED-VARIABLE NAME u16`" REJECTED
   s" : RCV-A4 ( -- ) RCV-V @ RCV-U32 ;"
      s" `RCV-U32` takes u32; the stack holds n" REJECTED
   s" : RCV-A5 ( -- ) RCV-V @ RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" : RCV-A6 ( -- u8 ) RCV-V @ ;"
      s" ends with n on the stack; its signature promises u8" REJECTED ;

: CASE-CARRIED ( -- )
   s" : RCV-B1 ( -- ) RCV-V @ {: x :} x RCV-U8 ;"
      s" `RCV-U8` takes u8; the stack holds n" REJECTED
   s" : RCV-B2 ( bool -- ) if RCV-V @ else RCV-BUF @ then RCV-U8 ;"
      s" `RCV-U8` takes u8; the stack holds n" REJECTED
   s" : RCV-B3 ( -- u8 ) RCV-V @ RCV-BUF c@ RCV-SAME ;"
      s" ends with n on the stack; its signature promises u8" REJECTED
   s" : RCV-B4 ( u8 u8 -- u8 ) RCV-V atomic-cas ;"
      s" ends with n on the stack; its signature promises u8" REJECTED ;

\ A generic fetch's value is the cell's own variable.
: CASE-FETCHED ( -- )
   s" : RCV-F1 ( -- ) RCV-V RCV-FETCH RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" : RCV-F2 ( -- ) RCV-V RCV-FETCH-ADDR RCV-ADDR ;"
      s" `RCV-FETCH-ADDR` takes ^addr; the stack holds ^n" REJECTED
   s" : RCV-F3 ( -- ) RCV-V [: @ ;] execute RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" : RCV-F4 RCV-V RCV-FETCH ;" PASSES
   s" : RCV-F5 ( -- ) RCV-F4 RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" 300 RCV-V ! RCV-V RCV-FETCH constant RCV-F6" PASSES
   s" : RCV-F7 ( -- ) RCV-F6 RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" : RCV-F8 ( n -- ) create , does> ( -- a ) RCV-FETCH ; 5 RCV-F8 RCV-F9" PASSES
   s" : RCV-F10 ( -- ) RCV-F9 RCV-ADDR ;"
      s" `RCV-ADDR` takes addr; the stack holds n" REJECTED
   s" : RCV-F11 ( bool addr -- addr ) swap if drop RCV-V RCV-FETCH then ;"
      s" ends with n on the stack; its signature promises addr" REJECTED
   s" : RCV-F12 ( -- i64 ) RCV-V RCV-FETCH ; : RCV-F13 ( -- fd ) RCV-F4 ;" PASSES
   s" : RCV-F14 ( addr -- ) dup RCV-V ! RCV-V RCV-STORE ;" PASSES ;

\ The help names the fixes the place allows.
: CASE-HELP ( -- )
   s" : RCV-G1 ( -- u8 ) RCV-BUF c@ RCV-V @ ;"
      s" help: leave u8 after `@`, or declare ( -- u8 n )" REJECTED
   s" : RCV-G2 ( n -- ) {: x :} RCV-V @ x RCV-BYTE-FD ;"
      s" help: give `RCV-BYTE-FD` u8 fd: convert or replace" REJECTED
   s" : RCV-G3 ( fd -- ) {: x :} RCV-V @ x RCV-BYTE-FD ;"
      S\" convert it with `>U8`, or call a word that takes `n`\n" REJECTED
   s" : RCV-G4 ( -- ) RCV-V @ RCV-CHAR ;"
      s" convert it with `>U8`, or declare the cell, as `TYPED-VARIABLE NAME char`" REJECTED
   s" : RCV-G5 ( u8 -- u8 ) 3 0 do drop RCV-V @ loop ;"
      S\" convert it with `>U8`\n" REJECTED
   s" : RCV-G6 ( u8 -- u8 ) begin dup 0= while drop RCV-V @ repeat ;"
      S\" convert it with `>U8`\n" REJECTED
   s" : RCV-G7 ( u8 -- u8 ) begin drop RCV-V @ dup 0= until ;"
      S\" convert it with `>U8`\n" REJECTED
   s" : RCV-G8 ( -- ) RCV-V @ [: RCV-U8 ;] execute ;"
      S\" convert it with `>U8`\n" REJECTED
   s" : RCV-G9 ( -- ) RCV-V @ [: RCV-U8 ;] catch 2drop ;"
      S\" convert it with `>U8`\n" REJECTED ;

\ What holds the value outlives its definition: an effect record says `n`.
: CASE-RECORDED ( -- )
   s" : RCV-C1 RCV-V @ ;" PASSES
   s" : RCV-C2 ( -- ) RCV-C1 RCV-U8 ;"
      s" `RCV-U8` takes u8; the stack holds n" REJECTED
   s" 300 RCV-V ! RCV-V @ constant RCV-C3" PASSES
   s" : RCV-C4 ( -- ) RCV-C3 RCV-U8 ;"
      s" literal `300` does not fit `u8`" REJECTED
   s" : RCV-C5 ( n -- ) create , does> ( -- a ) @ ; 5 RCV-C5 RCV-C6" PASSES
   s" : RCV-C7 ( -- ) RCV-C6 RCV-U8 ;"
      s" `RCV-U8` takes u8; the stack holds n" REJECTED ;

: CASE-PASSES ( -- )
   s" : RCV-D1 ( -- n ) RCV-V @ ; : RCV-D2 ( -- i64 ) RCV-V @ ;" PASSES
   s" : RCV-D3 ( -- bool ) RCV-V @ ; : RCV-D4 ( -- fd ) RCV-V @ ;" PASSES
   s" : RCV-D5 ( -- ) RCV-V @ if then RCV-V @ dup RCV-SAME drop ;" PASSES
   s" : RCV-D6 ( -- ) RCV-V @ >U8 RCV-U8 RCV-V @ >U32 RCV-U32 ;" PASSES
   s" : RCV-D7 ( -- u8 ) RCV-BUF c@ ; : RCV-D8 ( u8 -- ) RCV-V ! ;" PASSES
   s" : RCV-D9 ( bool -- n ) if RCV-V @ else RCV-BUF c@ then ;" PASSES
   s" : RCV-D10 ( n -- bool ) RCV-V @ = ; : RCV-D11 ( -- ) RCV-V @ 0 ?do loop ;" PASSES
   s" : RCV-D12 ( -- ) RCV-V @ >U8 RCV-CHAR ;" PASSES ;

: CASE-BYTE-APPEND ( -- )
   s" create RCV-E1 65 c, 255 c, : RCV-E2 ( u8 -- ) c, 7 c, ;" PASSES
   s" : RCV-E3 ( n -- ) c, ;" s" `c,` takes u8; the stack holds n" REJECTED
   s" : RCV-E4 ( -- ) 300 c, ;" s" literal `300` does not fit `u8`" REJECTED
   s" : RCV-E5 ( -- ) -1 c, ;" s" literal `-1` does not fit `u8`" REJECTED ;

public

: RUN ( -- )
   T-RESET
   CASE-NARROW
   CASE-CARRIED
   CASE-FETCHED
   CASE-HELP
   CASE-RECORDED
   CASE-PASSES
   CASE-BYTE-APPEND
   T-REPORT ;

;package

RAW-CELL-VALUE-TEST:RUN
