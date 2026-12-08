\ workspace.f - fixed compiler working storage in one transient mapping, made
\ with its defaults stored on first read; scratch, so a save holds none.
\ Each declaration makes its accessor as a typed child whose body holds its
\ offset in the mapping, then its element's bytes.
require src/core/exit-status.f
require src/core/rejection.f
require src/core/layout-buffer.f
require src/lib/adt/nullable.f

package CWORK
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-TOP-ONLY
$100000 constant LIMIT
TYPED-VARIABLE AREA-A nullable<u8> SCRATCH-ONLY
variable USED
$100 constant DEFAULT-CAP
create DEFAULT-OFF DEFAULT-CAP cells allot
create DEFAULT-VALUE DEFAULT-CAP cells allot
variable DEFAULT-N

\ The offset the next bytes take; USED moves only once they are laid.
: FIT ( n -- n ) {: bytes:n :}
   USED @ CELL 1- + CELL / CELL * {: off:n :}
   off LIMIT > if
      s" compiler workspace: the mapping is full at LIMIT bytes" EXIT-STATUS:FULL die
   then
   bytes LIMIT off - > if
      s" compiler workspace: the mapping is full at LIMIT bytes" EXIT-STATUS:FULL die
   then
   off ;

: DEFAULT ( n n -- ) {: off:n value:n :}
   off DEFAULT-OFF DEFAULT-N @ cells + !
   value DEFAULT-VALUE DEFAULT-N @ cells + !
   DEFAULT-N @ 1+ DEFAULT-N !
   AREA-A @ MATCH nullable
      none OF ENDOF
      some OF {: base:^u8 :} value base off + CELL-VIEW ! ENDOF
   ;MATCH ;

: AREA-NEW ( -- ^u8 )
   LIMIT map-anon 0 <> if
      drop LIMIT s" the compiler workspace" REJECTION:MAP-PASS then
   {: base:^u8 :}
   DEFAULT-N @ 0 ?do
      i cells DEFAULT-VALUE + @
      base i cells DEFAULT-OFF + @ + CELL-VIEW !
   loop
   base ;

: AREA ( -- ^u8 )
   AREA-A @ MATCH nullable
      none OF AREA-NEW dup NULLABLE:SOME AREA-A ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ The routines a child's body calls with its body.
: WORK ( ^n -- ^u8 ) {: body:^ :}
   AREA body @ + ;

: WORK-AT ( n ^n -- ^u8 ) {: i:n body:^ :}
   body WORK  i body CELL + @ * + ;

0 constant BUFFER-KIND
1 constant SPAN-KIND
2 constant VARIABLE-KIND

EXPORT PROVIDED-XT:STORAGE-LINE
EXPORT PROVIDED-XT:CELL-LINE
EXPORT PROVIDED-XT:CHILD-RUN
CAST: AS-WORK-ENTRY ( [ ^n -- ^u8 ] -- n )
CAST: AS-WORKS-ENTRY ( [ n ^n -- ^u8 ] -- n )

: DEFINER$ ( n -- str ) {: kind:n :}
   kind BUFFER-KIND = if s" CWORK-BUFFER" exit then
   kind SPAN-KIND = if s" CWORK-SPAN" exit then
   s" CWORK-VARIABLE" ;

\ The bytes a declaration of OPERAND elements of W bytes takes.
: EXTENT ( n n n -- n ) {: operand:n kind:n w:n :}
   kind VARIABLE-KIND = if w exit then
   operand 0 <= if
      s" compiler workspace: a declaration has no elements" EXIT-STATUS:REJECTED die
   then
   operand LIMIT w / > if
      s" compiler workspace: the mapping is full at LIMIT bytes" EXIT-STATUS:FULL die
   then
   operand w * ;

\ The target's USED and AREA-A place the storage; the building hb makes the
\ child.
: ACCESSOR ( str str n -- ) {: ns:str ts:str kind:n :}
   kind BUFFER-KIND = if
      ns CHILD-ABI:WORKS ['] WORK-AT AS-WORKS-ENTRY ts CHILD-RUN drop exit
   then
   ns CHILD-ABI:WORK ['] WORK AS-WORK-ENTRY ts CHILD-RUN drop ;

\ A variable's element is whole cells, a buffer's or span's may be a `u8`,
\ `u16` or `u32`.
\ The line reader reports a rejected type and answers 0 bytes.
: DECLARE ( n n -- ) {: operand:n kind:n :}
   kind DEFINER$ kind VARIABLE-KIND = if CELL-LINE else STORAGE-LINE then
   {: ns:str ts:str w:n :}
   w 0= if exit then
   operand kind w EXTENT {: bytes:n :}
   kind VARIABLE-KIND = operand 0<> and
   DEFAULT-N @ DEFAULT-CAP >= and if
      s" compiler workspace: the default table is full at DEFAULT-CAP entries"
      EXIT-STATUS:FULL die
   then
   bytes FIT {: off:n :}
   ns ts kind ACCESSOR
   off ,  w ,
   off bytes + USED !
   kind VARIABLE-KIND = operand 0<> and if off operand DEFAULT then ;

global
: CWORK-BUFFER ( n -- ) BUFFER-KIND DECLARE ;
INTRINSIC-TOP-ONLY INTRINSIC
: CWORK-SPAN ( n -- ) SPAN-KIND DECLARE ;
INTRINSIC-TOP-ONLY INTRINSIC
: CWORK-VARIABLE ( n -- ) VARIABLE-KIND DECLARE ;
INTRINSIC-TOP-ONLY INTRINSIC
;package
