\ kernel-homes.f - the tree's arm64 engine kernel writes x21 to x24
\ (ENGINE-GPR:A64-HOME0) only in the start-up before K0, the signal handlers
\ [CRASHH, HANDLERS-END), the throw's switch [SWITCH, SWITCHED), which loads
\ them back from the catch frame, and the entries from C, task-entry and
\ (CALLBACK-THUNK), which save C's. A kernel build writes the object, read here
\ by src/habu/kernel-format.f's layout. Its text is the code before NCOUNT,
\ where the primitive table the kernel lays last begins, its cells in no data
\ span; each instruction word of it outside the data spans is decoded with the
\ disassembler's tables, and one no row decodes fails as a write.
\ STACK-ABI:CATCH-BYTES, written as a number, must be CATCH-HOMES plus the
\ homes' cells.

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/fs.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/arch/arm64/disasm.f
require src/compiler/target/model.f
require tools/hb-build-core.f

package KERNEL-HOMES
private

DYNAMIC-BUFFER OBJ u8
variable AT                              \ the next unread byte

: OBJ@ ( n -- n ) {: off:n :}  0 OBJ off + LE:U64@ ;
: NEXT ( -- n ) AT @ OBJ@  8 AT +! ;
: SKIP ( n -- ) 7 + -8 and AT +! ;
: TABLE-SKIP ( n -- ) NEXT * 8 * AT +! ;

\ The name at AT, past it.
: NAME ( -- str ) NEXT {: u:n :}  0 OBJ AT @ + u >str  u SKIP ;

variable CODE-AT   variable CODE-U
variable LABELS-AT
variable SPANS-AT  variable SPANS-N
variable PRIMS-AT  variable PRIMS-N
variable SYMS-AT   variable SYMS-N

\ The object at the path, its sections' offsets: magic, checksum, then the
\ code, labels, references, data spans, fixups, primitives, scope sites and
\ symbols.
: READ ( str -- ) {: path:str :}
   path FS:FILE-SIZE {: size:n :}
   size OBJ-RESERVE
   path 0  0 OBJ size FS:READ-AT
   40 AT !
   NEXT CODE-U !  AT @ CODE-AT !  CODE-U @ SKIP
   AT @ 8 + LABELS-AT !  1 TABLE-SKIP
   3 TABLE-SKIP
   AT @ OBJ@ SPANS-N !  AT @ 8 + SPANS-AT !  2 TABLE-SKIP
   3 TABLE-SKIP
   NEXT PRIMS-N !  AT @ PRIMS-AT !
   PRIMS-N @ 0 ?do 24 AT +! NAME drop loop
   1 TABLE-SKIP
   NEXT SYMS-N !  AT @ SYMS-AT ! ;

: LABEL-BYTE ( n -- n ) 8 * LABELS-AT @ + OBJ@ 4 * ;

: SYM ( str -- n ) {: want:str :}
   SYMS-AT @ AT !
   SYMS-N @ 0 ?do
      NAME want STR:= if NEXT unloop exit then  8 AT +!
   loop
   s" kernel-homes: the kernel object has no symbol " type want type cr
   s" kernel-homes: a symbol is missing" EXIT-STATUS:FAILURE die ;

: SYM-BYTE ( str -- n ) SYM LABEL-BYTE ;

\ Primitive k's first and end byte, then its name.
: PRIM ( n -- n n str ) {: k:n :}
   PRIMS-AT @ AT !
   k 0 ?do 24 AT +! NAME drop loop
   NEXT LABEL-BYTE  NEXT LABEL-BYTE  8 AT +!  NAME ;

5 constant NBANDS
NBANDS 2 * TYPED-BUFFER BANDS n          \ each band's first and end byte

: BAND! ( n n n -- ) {: first:n end:n k:n :}  first k 2 * BANDS !  end k 2 * 1+ BANDS ! ;

: PRIM-BAND ( str n -- ) {: want:str k:n :}
   PRIMS-N @ 0 ?do
      i PRIM want STR:= if k BAND! unloop exit then  2drop
   loop
   s" kernel-homes: the kernel object has no primitive " type want type cr
   s" kernel-homes: a primitive is missing" EXIT-STATUS:FAILURE die ;

: BANDS-SET ( -- )
   0  s" K0" SYM 4 *  0 BAND!
   s" CRASHH" SYM-BYTE  s" HANDLERS-END" SYM-BYTE  1 BAND!
   s" SWITCH" SYM-BYTE  s" SWITCHED" SYM-BYTE  2 BAND!
   s" task-entry" 3 PRIM-BAND
   s" (CALLBACK-THUNK)" 4 PRIM-BAND ;

: IN? ( n n n -- bool ) {: x:n first:n end:n :}  x first >=  x end <  and ;

: BANDED? ( n -- bool ) {: at:n :}
   false  NBANDS 0 ?do  at i 2 * BANDS @  i 2 * 1+ BANDS @  IN? or  loop ;

\ Data spans count words.
: DATA? ( n -- bool ) {: at:n :}
   false
   SPANS-N @ 0 ?do
      i 16 * SPANS-AT @ + {: s:n :}
      at  s OBJ@ 4 *  s 8 + OBJ@ 4 *  IN? or
   loop ;

: HOMES ( -- n )
   0  ENGINE-GPR:A64-HOMES 0 ?do  1 ENGINE-GPR:A64-HOME0 i + lshift or  loop ;

\ The kernel primitive whose code holds the byte, for the report.
: OWNER. ( n -- ) {: at:n :}
   PRIMS-N @ 0 ?do
      i PRIM {: first:n end:n name:str :}
      at first end IN? if  name type s" +" type at first - FMT:.INT  unloop exit  then
   loop
   s" kernel byte " type at FMT:.INT ;

: CHECK-WORD ( n -- ) {: at:n :}
   0 OBJ  CODE-AT @ at + +  LE:U32@ {: w:n :}
   T-NEXT
   w A64DIS:WRITES HOMES and 0<> if
      T-FAIL
      s" kernel-homes: " type at OWNER.
      s"  writes x21 to x24 outside the code that may: " type  w A64DIS:DIS1 cr
   then ;

: WALK ( -- )
   s" NCOUNT" SYM-BYTE 0 ?do
      i BANDED? 0=  i DATA? 0= and if i CHECK-WORD then
   4 +loop ;

public

: RUN ( -- )
   T-RESET
   STACK-ABI:CATCH-BYTES  STACK-ABI:CATCH-HOMES ENGINE-GPR:A64-HOMES cells +  T=
   true RTARGET:HOST-TARGET HB-BUILD-CORE:KERNEL-BUILD
   HB-BUILD-CORE:KERNEL$ READ
   BANDS-SET  WALK
   T-REPORT ;

;package

KERNEL-HOMES:RUN
