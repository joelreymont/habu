\ native-wide-mem.f - production multi-cell typed loads and stores.

require test/compiler/native-eval-fixture.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/ieee754.f
require src/lib/adt/option.f

package NWM
private

public

\ ---- the families the cases move ---------------------------------------------
\ One cell, two and three. ONE shows the width is read rather than a wide
\ lowering taken unconditionally: a one-field record's `@` must keep compiling.
STRUCTURE w1
  FIELD a n
;STRUCTURE

STRUCTURE w2
  FIELD a n
  FIELD b n
;STRUCTURE

STRUCTURE w3
  FIELD a n
  FIELD b n
  FIELD c n
;STRUCTURE

\ A table-column record, field for field: a header span, its length, and an
\ alignment code. Its first field being a POINTER is what makes an exchanged
\ slot a wrong string.
STRUCTURE col
  FIELD ha ^u8
  FIELD hn n
  FIELD al n
;STRUCTURE

\ Twenty cells, more than any target's virtual stack holds, so a load of it
\ evicts while its cells are still being read.
STRUCTURE w20
  FIELD f0 n
  FIELD f1 n
  FIELD f2 n
  FIELD f3 n
  FIELD f4 n
  FIELD f5 n
  FIELD f6 n
  FIELD f7 n
  FIELD f8 n
  FIELD f9 n
  FIELD f10 n
  FIELD f11 n
  FIELD f12 n
  FIELD f13 n
  FIELD f14 n
  FIELD f15 n
  FIELD f16 n
  FIELD f17 n
  FIELD f18 n
  FIELD f19 n
;STRUCTURE

\ Twenty cells, four bools among them, two in adjacent bytes: more than any
\ target's virtual stack holds, so a whole fetch evicts and a whole store fills.
STRUCTURE w20b DERIVE addr
  FIELD f0 n
  FIELD b0 bool
  FIELD f1 n
  FIELD f2 n
  FIELD f3 n
  FIELD f4 n
  FIELD b1 bool
  FIELD f5 n
  FIELD f6 n
  FIELD f7 n
  FIELD f8 n
  FIELD f9 n
  FIELD b2 bool
  FIELD b3 bool
  FIELD f10 n
  FIELD f11 n
  FIELD f12 n
  FIELD f13 n
  FIELD f14 n
  FIELD f15 n
;STRUCTURE

\ A TAGGED family: a value read out of memory must leave a bundle a dispatch
\ accepts.
SUMTYPE bx
  VARIANT b0 ;VARIANT
  VARIANT b2 n n ;VARIANT
;SUMTYPE

\ A PARAMETRIC family this package owns, instantiated with a two-cell argument:
\ `opt2<pt>` occupies three cells where its declaration reserves two, so only
\ the checker knows its width. A value built with pads added at the site is
\ stored whole and read back whole.
STRUCTURE pt
  FIELD x n
  FIELD y n
;STRUCTURE

ENUM opt2<a>
   VARIANT n2 ;VARIANT
   VARIANT s2 FIELD value a ;VARIANT
;ENUM

private

\ ---- where the values live ---------------------------------------------------
\ One slot per family is enough for every case; the index is still a parameter
\ everywhere, because an accessor that took none would compile the address as a
\ constant and stop being the indexed shape a column store writes.
4 TYPED-BUFFER W1-AT w1
4 TYPED-BUFFER W2-AT w2
4 TYPED-BUFFER W3-AT w3
4 TYPED-BUFFER W20-AT w20
4 TYPED-BUFFER W20B-AT w20b
4 TYPED-BUFFER COL-AT col
4 TYPED-BUFFER BX-AT bx
4 TYPED-BUFFER OP-AT opt2<pt>
variable SC                            \ one ordinary cell: the scalar access's own home

create BYTE-SLOT 1 allot
variable REAL-SLOT

: E-BYTE-RT ( u8 -- u8 ) BYTE-SLOT c! BYTE-SLOT c@ ;
: E-REAL-RT ( r -- r ) REAL-SLOT ! REAL-SLOT @ ;

\ A narrow test view of one physical cell of W2 as a scalar. The checked wide
\ accessors below remain the production path under test.
CAST: W2>CELLS ( ^w2 -- ^n )
: W2-SCALAR-AT ( n -- ^n )
   0 W2-AT W2>CELLS swap cells + ;

: W2-SCALAR! ( n n -- )
   W2-SCALAR-AT ! ;

: W2-SCALAR@ ( n -- n )
   W2-SCALAR-AT @ ;

CAST: W20>CELLS ( ^w20 -- ^n )
: W20-CELL ( n n -- ^n ) swap W20-AT W20>CELLS swap cells + ;

\ ---- the production programs under test --------------------------------------
: E-L1 ( n -- n )
   W1-AT @ NWM-W1:UNMAKE 3 * ;

: E-L2 ( n -- n )
   W2-AT @ NWM-W2:UNMAKE 3 * swap 5 * + ;

: E-L3 ( n -- n )
   W3-AT @ NWM-W3:UNMAKE 5 * swap 11 * + swap 17 * + ;

: E-S1 ( n n -- )
   {: x:n k:n :} x NWM-W1:MAKE k W1-AT ! ;

: E-S2 ( n n n -- )
   {: x:n y:n k:n :} x y NWM-W2:MAKE k W2-AT ! ;

: E-S3 ( n n n n -- )
   {: x:n y:n z:n k:n :} x y z NWM-W3:MAKE k W3-AT ! ;

\ Store and read back in one body, which is what a round trip through the same
\ compilation proves: the cells came back in the order they went in.
: E-RT2 ( n n n -- n )
   {: x:n y:n k:n :} x y NWM-W2:MAKE k W2-AT !  k E-L2 ;

\ Read, change one cell, write back, read again. It is the shape every mutable
\ record in the tree is used through, and the one where a load and a store that
\ disagreed about the order would still answer a plausible number.
: E-LMS ( n n -- n )
   {: d:n k:n :}
   k W3-AT @ NWM-W3:UNMAKE {: a:n b:n c:n :}
   a d + b c NWM-W3:MAKE k W3-AT !
   k E-L3 ;

\ ---- a column store's three-cell entries -----------------------------------
: E-COL+ ( str n n -- )
   {: s:str al:n k:n :}
   s STR:DATA s STR:LEN al NWM-COL:MAKE k COL-AT ! ;

: E-COL-HDR ( n -- str )
   COL-AT @ NWM-COL:UNMAKE drop >str ;

: E-COL-AL ( n -- n )
   COL-AT @ NWM-COL:UNMAKE nip nip ;

\ ---- a bundle read out of memory and dispatched over -------------------------
: E-MKBX ( n -- bx )
   dup 0 > if  dup 3 *  swap 5 *  NWM-BX:B2  else  drop NWM-BX:B0  then ;

: E-SBX ( n n -- )
   {: v:n k:n :} v E-MKBX k BX-AT ! ;

: E-LBX ( n -- n )
   BX-AT @ MATCH bx
      b0 OF 0 ENDOF
      b2 OF 7 * swap 11 * + ENDOF
   ;MATCH ;

\ ---- a construction wider than its declaration, stored and read back ---------
: E-MKOP ( n -- opt2<pt> )
   dup 0 > if  dup 3 *  swap 5 *  NWM-PT:MAKE NWM-OPT2:S2  else  drop NWM-OPT2:N2  then ;

: E-SOP ( n n -- )
   {: v:n k:n :} v E-MKOP k OP-AT ! ;

: E-LOP ( n -- n )
   OP-AT @ MATCH opt2
      n2 OF 0 ENDOF
      s2 OF NWM-PT:UNMAKE 7 * swap 11 * + ENDOF
   ;MATCH ;

\ ---- the four bodies that move the access's own offset -----------------------
\ TWO ACCESSES OF DIFFERENT WIDTHS IN ONE BODY. Their widths are filed under
\ their own tokens, so a reader keyed on the definition, on the family or on the
\ order the accesses appear in gives one of them the other's number and moves the
\ wrong cells with every count agreeing.
: E-MIX ( n -- n )
   dup W2-AT @ NWM-W2:UNMAKE 3 * swap 5 * +
   swap W3-AT @ NWM-W3:UNMAKE 7 * swap 11 * + swap 13 * +
   + ;

\ A SCALAR ACCESS BESIDE A WIDE ONE. The scalar `@` has no width fact at all, so
\ what it must get is the absent answer - one cell - and it must get it while a
\ wide fact for another token is in the same table.
: E-SCW ( n n -- n )
   {: v:n k:n :}
   v SC !
   SC @ 3 *
   k W2-AT @ NWM-W2:UNMAKE 5 * swap 7 * + + ;

\ A COMMENT IN FRONT OF THE ACCESS. A parenthesised comment is not a token and
\ the tape has no entry for it, but its BYTES are in the text the checker read -
\ so it moves the access's offset and moves it for the checker and the tape
\ alike. The comment writes `@` and `!` so a reader that scanned text rather
\ than consulting the table would find the wrong one first.
: E-CMT ( n -- n )
   ( this comment writes @ and ! and is not a token )
   W2-AT @ NWM-W2:UNMAKE 3 * swap 5 * + ;

\ A STRING LITERAL IN FRONT OF IT, for the same reason and one step harder: the
\ reader SPENDS the payload rather than tokenising it, so the literal is one tape
\ entry whose bytes are many.
: E-STR ( n -- n )
   s" @ ! @ ! @" drop
   W2-AT @ NWM-W2:UNMAKE 3 * swap 5 * + ;


\ ---- a record wider than the virtual stack, loaded above a shared vreg -------
\ AN ADDRESS AN ENTRY BELOW STILL HOLDS. `dup @` loads through the vreg the
\ copy under it shares, and the load evicts that copy before its last cell.
: E-DUP-COPY ( n n -- )
   {: from:n to:n :}
   from W20-AT dup @ to W20-AT ! drop ;

\ TWO ENTRIES IN ONE VREG AT DIFFERENT OFFSETS UNDER THE LOAD. Evicting the lower
\ one adds its offset into a fresh vreg while the load holds the address's.
: E-PAIR-COPY ( n n n -- n )
   {: k:n from:n to:n :}
   from W20-AT {: src:^w20 :}  to W20-AT {: dst:^w20 :}
   k 8 + k src @ dst ! + ;


\ ---- bools among a wide record's cells ---------------------------------------
\ 256 out of an undeclared cell is a true bool whose low byte is 0, so a whole
\ store gives b0's byte $FF only by writing its truth.
variable W20B-RAW

: E-W20B-MAKE ( n -- ) {: k:n :}
   256 W20B-RAW !
   3 W20B-RAW @ 10 17 24 31 false 38 45 52 59 66 true false 73 80 87 94 101 108
   NWM-W20B:MAKE k W20B-AT ! ;

: E-W20B-COPY ( n n -- ) {: from:n to:n :} from W20B-AT @ to W20B-AT ! ;

: W20B-BYTE ( ^bool -- n ) byte-view c@ ;

\ `true xor` answers 0 only for a fetched -1, so b2 read from a whole fetch is a
\ flag, never its byte.
: E-W20B-B2 ( n -- bool )
   W20B-AT @ NWM-W20B:UNMAKE  2drop 2drop 2drop drop  {: b2:bool :}
   2drop 2drop 2drop 2drop 2drop 2drop  b2 true xor ;

\ Dynamic compilation is needed only for the checker-rejection probe.
: EV-RC ( str -- n )
   NATIVE-EVAL:DEFINE-RC ;

: LOAD-CASE ( -- )
   s" one-, two- and three-cell loads preserve cell order" T-LABEL
   7 0 E-S1  0 E-L1 21 T=
   3 4 0 E-S2  0 E-L2 27 T=
   2 3 4 0 E-S3  0 E-L3 87 T= ;

: NARROW-STORE-CASE ( -- )
   s" guarded byte and real stores preserve their values" T-LABEL
   $AB E-BYTE-RT $AB T=
   $8000000000000000 IEEE754:BITS>F64 E-REAL-RT
   IEEE754:F64>BITS $8000000000000000 T=
   $7FF8000000001234 IEEE754:BITS>F64 E-REAL-RT
   IEEE754:F64>BITS $7FF8000000001234 T= ;

: STORE-CASE ( -- )
   s" wide stores replace every cell" T-LABEL
   9 9 0 E-S2
   3 4 0 E-S2  0 E-L2 27 T=
   9 9 9 0 E-S3
   2 3 4 0 E-S3  0 E-L3 87 T= ;

: PHYSICAL-CASE ( -- )
   s" scalar-seeded slots are read in declared wide-field order" T-LABEL
   3 0 W2-SCALAR!
   4 1 W2-SCALAR!
   0 E-L2 27 T=

   s" a wide store writes those same physical scalar slots" T-LABEL
   7 11 0 E-S2
   0 W2-SCALAR@ 7 T=
   1 W2-SCALAR@ 11 T= ;

: ROUNDTRIP-CASE ( -- )
   s" store-load and read-change-write-read round trips work" T-LABEL
   3 4 0 E-RT2 27 T=
   2 3 4 0 E-S3
   5 0 E-LMS 172 T= ;

: COL-CASE ( -- )
   s" a pointer-bearing three-cell column record round trips" T-LABEL
   s" hdr" 1 0 E-COL+
   0 E-COL-HDR s" hdr" T$=
   0 E-COL-AL 1 T= ;

: DISPATCH-CASE ( -- )
   s" a stored sum bundle feeds MATCH" T-LABEL
   6 0 E-SBX  0 E-LBX 408 T=
   0 0 E-SBX  0 E-LBX 0 T= ;

: WIDE-INST-CASE ( -- )
   s" a stored construction wider than its declaration round trips" T-LABEL
   6 0 E-SOP  0 E-LOP 408 T=
   0 0 E-SOP  0 E-LOP 0 T= ;

: OFFSET-CASE ( -- )
   s" distinct accesses keep their own checker-filed widths" T-LABEL
   3 4 0 E-S2
   2 3 4 0 E-S3
   0 E-MIX 114 T=
   5 0 E-SCW 56 T=
   0 E-CMT 27 T=
   0 E-STR 27 T= ;

: DUP-WIDE-CASE ( -- )
   s" a record wider than the virtual stack copies through a shared address" T-LABEL
   20 0 ?do i 7 * 3 + 0 i W20-CELL ! 0 1 i W20-CELL ! loop
   0 1 E-DUP-COPY
   20 0 ?do 1 i W20-CELL @ i 7 * 3 + T= loop ;

: PAIR-WIDE-CASE ( -- )
   s" a record wider than the virtual stack copies above a shared vreg" T-LABEL
   20 0 ?do i 5 * 1+ 2 i W20-CELL ! 0 3 i W20-CELL ! loop
   5 2 3 E-PAIR-COPY 18 T=
   20 0 ?do 3 i W20-CELL @ i 5 * 1+ T= loop ;

: BOOL-WIDE-CASE ( -- )
   s" a record wider than the virtual stack moves its bools whole" T-LABEL
   0 E-W20B-MAKE
   0 W20B-AT NWM-W20B:B0 W20B-BYTE $FF T=
   \ A bool byte of 1 reads as true, so the copy writes $FF.
   1 0 W20B-AT NWM-W20B:B2 byte-view c!
   0 E-W20B-B2 bool>n 0 T=
   0 1 E-W20B-COPY
   1 W20B-AT {: r:^w20b :}
   r NWM-W20B:F0 @ 3 T= r NWM-W20B:F1 @ 10 T= r NWM-W20B:F2 @ 17 T= r NWM-W20B:F3 @ 24 T=
   r NWM-W20B:F4 @ 31 T= r NWM-W20B:F5 @ 38 T= r NWM-W20B:F6 @ 45 T= r NWM-W20B:F7 @ 52 T=
   r NWM-W20B:F8 @ 59 T= r NWM-W20B:F9 @ 66 T= r NWM-W20B:F10 @ 73 T= r NWM-W20B:F11 @ 80 T=
   r NWM-W20B:F12 @ 87 T= r NWM-W20B:F13 @ 94 T= r NWM-W20B:F14 @ 101 T= r NWM-W20B:F15 @ 108 T=
   r NWM-W20B:B0 @ bool>n -1 T=  r NWM-W20B:B1 @ bool>n 0 T=
   r NWM-W20B:B2 @ bool>n -1 T=  r NWM-W20B:B3 @ bool>n 0 T=
   r NWM-W20B:B0 W20B-BYTE $FF T=  r NWM-W20B:B1 W20B-BYTE 0 T=
   r NWM-W20B:B2 W20B-BYTE $FF T=  r NWM-W20B:B3 W20B-BYTE 0 T= ;

: REJECTED-CASE ( -- )
   s" a cell load through a byte pointer remains a checker rejection" T-LABEL
   s" : NWM-BYTEP ( ^u8 n -- n ) drop @ ;" EV-RC 70 T= ;

public

: MAIN ( -- )
   T-RESET
   LOAD-CASE
   STORE-CASE
   NARROW-STORE-CASE
   PHYSICAL-CASE
   ROUNDTRIP-CASE
   COL-CASE
   DISPATCH-CASE
   WIDE-INST-CASE
   OFFSET-CASE
   DUP-WIDE-CASE
   PAIR-WIDE-CASE
   BOOL-WIDE-CASE
   REJECTED-CASE
   T-REPORT
   s" native-wide-mem: ok" type cr ;

;package

NWM:MAIN

\ Scoped store names remain ordinary calls; an earlier primitive call keeps
\ its original binding after the package introduces a same-spelled word.
package NWM-SHADOW
variable CELL-SLOT
create BYTE-SLOT 1 allot
: CELL! ( n -- ) CELL-SLOT ! ;
: BYTE! ( u8 -- ) BYTE-SLOT c! ;
: ! ( n ^n -- ) 2drop ;
: c! ( u8 ^u8 -- ) 2drop ;
public
: CHECK ( -- )
   7 CELL! 99 CELL-SLOT ! CELL-SLOT @ 7 T=
   $AB BYTE! $CD BYTE-SLOT c! BYTE-SLOT c@ $AB T= ;
;package
NWM-SHADOW:CHECK
T-REPORT
