\ layout-buffer.f - generative typed ADT storage and provenance regressions.

require src/lib/test/assert.f
require src/habu/address-cells.f

T-RESET

SUMTYPE lb-res<a,b>
   VARIANT ok a ;VARIANT
   VARIANT err b ;VARIANT
;SUMTYPE

SUMTYPE lb-other<a>
   VARIANT some a ;VARIANT
;SUMTYPE

DEFLINEAR lb-linear
SUMTYPE lb-owned
   VARIANT hold lb-linear ;VARIANT
;SUMTYPE

3 LAYOUT-BUFFER LB-BUF lb-res<n,n>

\ The payload deep and the variant tag on top.
: LB-UN ( lb-res<n,n> -- n n )
   MATCH lb-res ok OF 0 ENDOF err OF 1 ENDOF ;MATCH ;

: LB-GET ( n -- n n )
   LB-BUF @ LB-UN ;

: LB-PUT ( n n -- ) {: value:n index:n :}
   value LB--RES:OK index LB-BUF ! ;

: LB-LOW ( -- )
   -1 LB-BUF drop ;

: LB-HIGH ( -- )
   3 LB-BUF drop ;

: LB-LOW-RC ( -- n )
   [: LB-LOW ;] catch ;

: LB-HIGH-RC ( -- n )
   [: LB-HIGH ;] catch ;

variable LB-RAW
create LB-RAW-WIDE 2 cells allot

s" LB-CAST ( ^a -- ^lb-res<n,n> )" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-VAR-P ( -- ^lb-res<n,n> ) LB-RAW" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-CREATE-P ( -- ^lb-res<n,n> ) LB-RAW-WIDE" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-CELL+ ( ^lb-res<n,n> -- ^lb-res<n,n> ) cell+" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-BYTE ( ^lb-res<n,n> -- ^u8 )" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-WRONG-STORE ( lb-other<n> ^lb-res<n,n> -- ) !" CHECK-QUIET-CANDIDATE! 0 T=
s" LB-WRONG-FETCH ( ^lb-res<n,n> -- lb-other<n> ) @" CHECK-QUIET-CANDIDATE! 0 T=

0 LB-GET 0 T= 0 T=
7 0 LB-PUT  8 1 LB-PUT  9 2 LB-PUT
0 LB-GET 0 T= 7 T=
1 LB-GET 0 T= 8 T=
2 LB-GET 0 T= 9 T=

false [if] \ off until dot habu-add-the-checks-a49d054d
LB-LOW-RC E-LAYOUT-BOUNDS T=
LB-HIGH-RC E-LAYOUT-BOUNDS T=
[then]

TYPED-VARIABLE LB-EVAL-A ^u8
variable LB-EVAL-U

: LB-EVAL-RUN ( -- )
   LB-EVAL-A @ LB-EVAL-U @ >str evaluate-closed ;

: LB-EVAL ( str -- n ) {: s:str :}
   s STR:LEN LB-EVAL-U ! s STR:DATA LB-EVAL-A !
   [: LB-EVAL-RUN ;] catch ;

s" 0 LAYOUT-BUFFER LB-ZERO lb-res<n,n>" LB-EVAL 70 T=
s" -1 LAYOUT-BUFFER LB-NEG lb-res<n,n>" LB-EVAL 70 T=
s" $7FFFFFFFFFFFFFFF LAYOUT-BUFFER LB-EXTENT lb-res<n,n>" LB-EVAL 70 T=
s" 1 LAYOUT-BUFFER LB-OPEN lb-res<a,a>" LB-EVAL 70 T=
s" 1 LAYOUT-BUFFER LB-LINEAR lb-owned" LB-EVAL 70 T=

\ A second peek at a token on the next line reads none either, and the token
\ runs as the next statement.
variable LB-PEEK-U1
variable LB-PEEK-U2
variable LB-PEEK-RAN
: LB-PEEK2 ( -- )
   LBUF:STORAGE-LINE-TOKEN STR:LEN LB-PEEK-U1 !
   LBUF:STORAGE-LINE-TOKEN STR:LEN LB-PEEK-U2 ! ;
: LB-PEEK-NEXT ( -- ) 1 LB-PEEK-RAN ! ;
s\" LB-PEEK2\nLB-PEEK-NEXT" LB-EVAL 0 T=
LB-PEEK-U1 @ 0 T=
LB-PEEK-U2 @ 0 T=
LB-PEEK-RAN @ 1 T=

PTR-VARIABLE LB-DP

: LB-DUPLICATE ( -- )
   s" 1 LAYOUT-BUFFER LB-BUF lb-res<n,n>" evaluate-closed ;

: LB-DUP-RC ( -- n )
   REJECTION:QUIET@ 1 + REJECTION:QUIET!  [: LB-DUPLICATE ;] catch  REJECTION:QUIET@ 1 - REJECTION:QUIET! ;

here LB-DP 0 ptr-field !
LB-DUP-RC 70 T=
here LB-DP 0 ptr-field @ = TTRUE

here LB-DP 0 ptr-field !
s" 1 LAYOUT-BUFFER A:B:C lb-res<n,n>" LB-EVAL 70 T=

\ Nominal scalars (arity-0 TK-CELL): LAYOUT-BUFFER is the introduction.
NEWTYPE lbtk
NEWTYPE lbtk2

4 LAYOUT-BUFFER LBTK-AT lbtk

\ A test id is any integer; the casts give it the nominal it is stored as.
CAST: N>LBTK ( n -- lbtk )
CAST: LBTK>N ( lbtk -- n )

: LBTK-GET ( n -- n )  LBTK-AT @ LBTK>N ;
: LBTK-PUT ( n n -- ) {: v:n i:n :}  v N>LBTK i LBTK-AT ! ;
: LBTK-LOW ( -- )  -1 LBTK-AT drop ;
: LBTK-HIGH ( -- )  4 LBTK-AT drop ;
: LBTK-LOW-RC ( -- n )  [: LBTK-LOW ;] catch ;
: LBTK-HIGH-RC ( -- n )  [: LBTK-HIGH ;] catch ;

\ zero image reads as family id 0 (every raw cell is a valid nominal id)
0 LBTK-GET 0 T=
3 LBTK-GET 0 T=
7 0 LBTK-PUT  9 3 LBTK-PUT
0 LBTK-GET 7 T=
3 LBTK-GET 9 T=
false [if] \ off until dot habu-add-the-checks-a49d054d
\ bounds stay owned by the generated accessor
LBTK-LOW-RC E-LAYOUT-BOUNDS T=
LBTK-HIGH-RC E-LAYOUT-BOUNDS T=
[then]

\ checker seam: typed round-trip certifies; raw and foreign-family reject
s" LBTK-STORE ( lbtk ^lbtk -- ) !" CHECK-QUIET-CANDIDATE! -1 T=
s" LBTK-FETCH ( ^lbtk -- lbtk ) @" CHECK-QUIET-CANDIDATE! -1 T=
s" LBTK-RAW-STORE ( n ^lbtk -- ) !" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-RAW-FETCH ( ^lbtk -- n ) @" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-WRONG-STORE ( lbtk2 ^lbtk -- ) !" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-WRONG-FETCH ( ^lbtk -- lbtk2 ) @" CHECK-QUIET-CANDIDATE! 0 T=
\ pointee governance: no raw pointer acquires nominal identity
variable LBTK-RAW-CELL
s" LBTK-VAR-P ( -- ^lbtk ) LBTK-RAW-CELL" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-VAR-P2 ( -- ^lbtk2 ) LBTK-RAW-CELL" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-CAST ( ^a -- ^lbtk )" CHECK-QUIET-CANDIDATE! 0 T=
\ Arithmetic transports an existing nominal pointer; it does not introduce one.
s" LBTK-CELL+ ( ^lbtk -- ^lbtk ) cell+" CHECK-QUIET-CANDIDATE! -1 T=
\ value laundering through the typed cell rejects
s" LBTK-LAUNDER ( n -- lbtk ) 0 LBTK-AT ! 0 LBTK-AT @" CHECK-QUIET-CANDIDATE! 0 T=
\ A fetch from a raw `here` cell is a TVK-RAW var that cannot bind a nominal
\ family in value position, so a `here`-laundered nominal scalar rejects; a
\ plain scalar round-trip through the same raw cell still certifies.
s" LBTK-HERE-MINT ( n -- lbtk ) here ! here @" CHECK-QUIET-CANDIDATE! 0 T=
s" LBTK-HERE-N ( n -- n ) here ! here @" CHECK-QUIET-CANDIDATE! -1 T=

\ rejected nominal-scalar declarations roll back allocation and define nothing
\ (LAYOUT-BUFFER never touches the TFAM registry; dictionary + data space are
\ the mutable state, pinned here like the layout-family duplicate case above)
: LBTK-ZERO-DECL ( -- )  s" 0 LAYOUT-BUFFER LBTK-ZERO lbtk" evaluate-closed ;
: LBTK-ZERO-RC ( -- n )  [: LBTK-ZERO-DECL ;] catch ;
: LBTK-DUP-DECL ( -- )  s" 1 LAYOUT-BUFFER LBTK-AT lbtk" evaluate-closed ;
: LBTK-DUP-RC ( -- n )
   REJECTION:QUIET@ 1 + REJECTION:QUIET!  [: LBTK-DUP-DECL ;] catch  REJECTION:QUIET@ 1 - REJECTION:QUIET! ;
: LBTK-ZERO-ABSENT? ( -- bool )  s" LBTK-ZERO" 0 search-wl 0= ;
here LB-DP 0 ptr-field !
LBTK-ZERO-RC 70 T=
here LB-DP 0 ptr-field @ = TTRUE
LBTK-ZERO-ABSENT? TTRUE
here LB-DP 0 ptr-field !
LBTK-DUP-RC 70 T=
here LB-DP 0 ptr-field @ = TTRUE

\ STRUCTURE positive: MAKE, typed store, fetch and UNMAKE round-trip through
\ memory.
ENUM lbhue red green blue ;ENUM

STRUCTURE lbrec
  FIELD hue lbhue
  FIELD cnt n
;STRUCTURE

3 LAYOUT-BUFFER LBP-BUF lbrec

: LBP-HUE-CODE ( lbhue -- n )
   MATCH lbhue
     red OF 0 ENDOF
     green OF 1 ENDOF
     blue OF 2 ENDOF
   ;MATCH ;
: LBP-PUT ( lbrec n -- ) LBP-BUF ! ;
: LBP-HUE@ ( n -- n ) LBP-BUF @ LBREC:UNMAKE drop LBP-HUE-CODE ;
: LBP-CNT@ ( n -- n ) LBP-BUF @ LBREC:UNMAKE nip ;

: LBP-ONE! ( -- ) LBHUE:GREEN 42 LBREC:MAKE 0 LBP-PUT ;
LBP-ONE!
0 LBP-HUE@ 1 T=
0 LBP-CNT@ 42 T=

\ Distinct values at three indices stay independent, and a compiled walk over
\ every slot asserts the stored values.
: LBP-FILL ( -- )
   LBHUE:RED 10 LBREC:MAKE 0 LBP-PUT
   LBHUE:GREEN 20 LBREC:MAKE 1 LBP-PUT
   LBHUE:BLUE 30 LBREC:MAKE 2 LBP-PUT ;
: LBP-WALK-SUM ( -- n )   \ fold hue-code*100 + cnt across all slots
   0 3 0 ?do
      i LBP-HUE@ 100 * i LBP-CNT@ + +
   loop ;
LBP-FILL
0 LBP-HUE@ 0 T=   0 LBP-CNT@ 10 T=
1 LBP-HUE@ 1 T=   1 LBP-CNT@ 20 T=
2 LBP-HUE@ 2 T=   2 LBP-CNT@ 30 T=
LBP-WALK-SUM 360 T=

\ A stored record's narrow fields share a cell: each element declares the
\ pointer's cell at its storage offset as an address, and no other cell.
STRUCTURE lbnar
  FIELD a u32
  FIELD b u32
  FIELD p ^n
;STRUCTURE

: LBN-ENTRIES ( -- n ) ADDRESS-CELLS:LIVE-SPAN nip ;
: LBN-OFFSET ( n -- n ) ADDRESS-CELLS:ENTRY@ RELOC:XTCELL-OFF-MASK and ;
PERSISTED-PTR-VARIABLE LBN-BEFORE
LBN-ENTRIES constant LBN-BASE-N
2 LAYOUT-BUFFER LBN-BUF lbnar
LBN-ENTRIES LBN-BASE-N 2 + T=

\ Entry k's offset from LBN-BEFORE's entry, and element k's pointer's from
\ LBN-BEFORE: the two u32 share the element's first 8 bytes.
: LBN-AT ( n -- n ) LBN-BASE-N + LBN-OFFSET  LBN-BASE-N 1- LBN-OFFSET - ;
: LBN-PTR-AT ( n -- n ) LBN-BUF PTR>N 8 +  LBN-BEFORE PTR>N - ;
0 LBN-AT 0 LBN-PTR-AT T=
1 LBN-AT 1 LBN-PTR-AT T=

\ A declaring package's own words named as the storage accessors' calls capture
\ none of them: LBFW's accessors answer what LBFC's do, and no fake runs.
package LBFW
public
variable HITS
private
: HIT ( -- ) 1 HITS +! ;
: DS-RESERVE ( n ^^a ^n n -- ) HIT DYNAMIC-STORAGE:RESERVE ;
: DS-RELEASE ( ^^a ^n -- ) HIT DYNAMIC-STORAGE:RELEASE ;
package DYNAMIC-STORAGE
public
: BOUNDS ( n n -- n ) HIT 2drop 0 ;
: RESERVE ( n ^^a ^n n -- ) DS-RESERVE ;
: RELEASE ( ^^a ^n -- ) DS-RELEASE ;
;package
package LBUF
public
: LDEFER-BIND ( n ^n n -- ) HIT 2drop drop ;
: LDEFER-GROW ( n ^n n -- ) HIT 2drop drop ;
;package
: throw ( n -- ) HIT drop ;
: 0= ( n -- bool ) HIT 0<> ;
: >= ( n n -- bool ) HIT < ;
: < ( n n -- bool ) HIT > ;
: @ ( ^n -- n ) HIT drop 0 ;
: * ( n n -- n ) HIT + ;
: + ( a n -- a ) HIT drop ;
: swap ( a b -- b a ) {: x y :} HIT y x ;
public
3 LAYOUT-BUFFER LB lb-res<n,n>
3 TYPED-BUFFER TB n
DEFER-LAYOUT-BUFFER DL lb-res<n,n>
DYNAMIC-BUFFER DB n
;package

package LBFC
public
3 LAYOUT-BUFFER LB lb-res<n,n>
3 TYPED-BUFFER TB n
DEFER-LAYOUT-BUFFER DL lb-res<n,n>
DYNAMIC-BUFFER DB n
;package

\ Stores 1, 2 and 3 at indices 0 to 2 and reads them back as one number.
: LBF-CELLS ( [ n -- ^n ] -- n ) {: at :}
   3 0 ?do i 1 + i at execute ! loop
   0 3 0 ?do 10 * i at execute @ + loop ;
: LBF-RES ( [ n -- ^lb-res<n,n> ] -- n ) {: at :}
   3 0 ?do i 1 + LB--RES:OK i at execute ! loop
   0 3 0 ?do 10 * i at execute @ LB-UN drop + loop ;
: LBF-AT-RC ( n [ n -- ^n ] -- n ) {: k:n at :}
   [: k at execute drop ;] catch ;
: LBF-RES-RC ( n [ n -- ^lb-res<n,n> ] -- n ) {: k:n at :}
   [: k at execute drop ;] catch ;

\ Each answers LBFW's then LBFC's.
: LBF-TB ( -- n n ) [: LBFW:TB ;] LBF-CELLS  [: LBFC:TB ;] LBF-CELLS ;
: LBF-TB-PAST ( -- n n )
   3 [: LBFW:TB ;] LBF-AT-RC  3 [: LBFC:TB ;] LBF-AT-RC ;
: LBF-LB ( -- n n ) [: LBFW:LB ;] LBF-RES  [: LBFC:LB ;] LBF-RES ;
: LBF-LB-PAST ( -- n n )
   3 [: LBFW:LB ;] LBF-RES-RC  3 [: LBFC:LB ;] LBF-RES-RC ;
: LBF-DL ( -- n n ) [: LBFW:DL ;] LBF-RES  [: LBFC:DL ;] LBF-RES ;
: LBF-DL-PAST ( n -- n n ) {: k:n :}
   k [: LBFW:DL ;] LBF-RES-RC  k [: LBFC:DL ;] LBF-RES-RC ;
: LBF-DB ( -- n n ) [: LBFW:DB ;] LBF-CELLS  [: LBFC:DB ;] LBF-CELLS ;

LBF-TB T=
LBF-TB-PAST T=
LBF-LB T=
LBF-LB-PAST T=
3 LBFW:DL-BIND  3 LBFC:DL-BIND
LBF-DL T=
3 LBF-DL-PAST T=
-1 LBF-DL-PAST T=
4 LBFW:DL-GROW  4 LBFC:DL-GROW
LBF-DL T=
3 LBFW:DB-RESERVE  3 LBFC:DB-RESERVE
LBF-DB T=
LBFW:DB-RELEASE  LBFC:DB-RELEASE
LBFW:HITS @ 0 T=

T-REPORT
