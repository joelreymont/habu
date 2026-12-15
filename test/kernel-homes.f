\ kernel-homes.f - the tree's arm64 engine kernel writes x21 to x24
\ (ENGINE-GPR:A64-HOME0) only in the start-up before K0, the signal handlers
\ [CRASHH, HANDLERS-END), the throw's switch [SWITCH, SWITCHED), which loads
\ them back from the catch frame, and the entries from C, task-entry and
\ (CALLBACK-THUNK), which save C's. A kernel build writes the object, read here
\ by src/habu/kernel-format.f's layout to its last byte, so a layout change this
\ reader misses fails the test. The walk covers the whole text and steps over
\ each data span in order; the disassembler's tables must tell what every other
\ word writes, and outside the code above none may write a home.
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
variable SIZE                            \ the object's bytes
variable AT                              \ the next unread byte

\ Stops the test: the object is not laid out as READ walks it.
: LAYOUT-BAD ( -- )
   s" kernel-homes: the kernel object's sections do not end at its size: byte " type
   AT @ FMT:.INT  s"  of " type  SIZE @ FMT:.INT cr
   s" kernel-homes: the kernel object's layout is not the one this test reads" EXIT-STATUS:FAILURE die ;

: OBJ@ ( n -- n ) {: off:n :}  0 OBJ off + LE:U64@ ;
: NEXT ( -- n ) AT @ 8 + SIZE @ > if LAYOUT-BAD then  AT @ OBJ@  8 AT +! ;

\ A count or a length, which no field of the object exceeds.
: NEXT-N ( -- n ) NEXT {: n:n :}  n 0<  n SIZE @ > or if LAYOUT-BAD then  n ;

: SKIP ( n -- ) 7 + -8 and AT +!  AT @ SIZE @ > if LAYOUT-BAD then ;

\ A section of entries of n cells each: its first entry's offset and its count.
: TABLE ( n -- n n ) {: each:n :}  NEXT-N {: count:n :}  AT @  count each * 8 * SKIP  count ;
: TABLE-SKIP ( n -- ) TABLE 2drop ;

\ The name at AT, past it.
: NAME ( -- str ) NEXT-N {: u:n :}  0 OBJ AT @ + u >str  u SKIP ;

variable CODE-AT   variable CODE-U
variable LABELS-AT
variable SPANS-AT  variable SPANS-N
variable PRIMS-AT  variable PRIMS-N
variable SYMS-AT   variable SYMS-N

\ The object at the path, its sections' offsets, walked to its end: magic,
\ checksum, then the code, labels, references, data spans, fixups,
\ primitives, scope sites, symbols, presets, the Mach-O, ELF and PE imports
\ and the checker entries.
: READ ( str -- ) {: path:str :}
   path FS:FILE-SIZE SIZE !
   SIZE @ OBJ-RESERVE
   path 0  0 OBJ SIZE @ FS:READ-AT
   40 AT !
   NEXT-N CODE-U !  AT @ CODE-AT !  CODE-U @ SKIP
   1 TABLE drop LABELS-AT !
   3 TABLE-SKIP
   2 TABLE SPANS-N ! SPANS-AT !
   3 TABLE-SKIP
   NEXT-N PRIMS-N !  AT @ PRIMS-AT !
   PRIMS-N @ 0 ?do 24 SKIP NAME drop loop
   1 TABLE-SKIP
   NEXT-N SYMS-N !  AT @ SYMS-AT !
   SYMS-N @ 0 ?do NAME drop 8 SKIP loop
   2 TABLE-SKIP
   3 0 ?do NEXT-N SKIP loop
   NEXT-N SKIP
   AT @ SIZE @ <> if LAYOUT-BAD then ;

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

\ Data spans count words and ascend; SPAN-K is the first the walk has not passed.
variable SPAN-K
: SPAN@ ( n n -- n ) {: k:n field:n :}  k 16 * SPANS-AT @ + field + OBJ@ 4 * ;

\ The byte at, or past the data spans that hold it.
: PAST-DATA ( n -- n )
   begin
      SPAN-K @ SPANS-N @ < if SPAN-K @ 0 SPAN@ over <= else false then
   while
      SPAN-K @ 8 SPAN@ max  1 SPAN-K +!
   repeat ;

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
   w A64DIS:WRITES {: writes:n :}
   T-NEXT
   writes -1 = if
      T-FAIL
      s" kernel-homes: " type at OWNER.
      s"  is in no data span and the disassembler cannot tell what it writes: " type  w A64DIS:DIS1 cr
      exit
   then
   at BANDED? 0=  writes HOMES and 0<> and if
      T-FAIL
      s" kernel-homes: " type at OWNER.
      s"  writes x21 to x24 outside the code that may: " type  w A64DIS:DIS1 cr
   then ;

: WALK ( -- )
   0 SPAN-K !
   0 begin PAST-DATA dup CODE-U @ < while  dup CHECK-WORD  4 +  repeat drop ;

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
