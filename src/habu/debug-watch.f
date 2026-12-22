\ debug-watch.f - REPL watch cells shared by stepper.f and debug.f, which with
\ this file make package DEBUG. hb loads it in tools/hb-build-core.f
\ RUNTIME-FILES. Each thread has its own table, a heap block that doubles when
\ full; header cells of the thread's region hold its address and count.

require src/core/block-heap.f

package DEBUG
EXPORT BOOT:data-base

CAST: >BPW-TABLE ( ^u8 -- ^^n )

: BPW-PRINT-ADDR ( ^n -- )
   PTR>N . ;

\ The cell holds the table's ADDRESS, so it is reached through `ptr-field`:
\ nothing fetched straight out of a base address is an address.
: BPW-BASE@ ( -- ^^n )
   data-base BPWBASE-CELL + 0 ptr-field @ ;

: BPW-BASE! ( ^^n -- )
   data-base BPWBASE-CELL + 0 ptr-field ! ;

: BPW-N@ ( -- n )
   data-base BPWN-CELL + @ ;

: BPW-N! ( n -- )
   data-base BPWN-CELL + ! ;

: BPW-SLOT ( n -- ^^n )
   BPW-BASE@ swap ptr-field ;

\ The copies precede the new base and the base precedes the free, so a trap on
\ this thread, the only reader of its region's table, reads a whole one.
: BPW-GROW ( -- )
   BPW-N@ 2 * 1 max {: cap:n :}
   BPW-BASE@ {: old:^ :}
   cap cells BLOCK-HEAP:TAKE >BPW-TABLE {: new:^ :}
   BPW-N@ 0 ?do i BPW-SLOT @  new i ptr-field ! loop
   new BPW-BASE!
   old NULL-PTR <> if old byte-view BLOCK-HEAP:FREE then ;

: BPW-FIND ( ^n -- n )
   {: addr:^ :}
   0 begin dup BPW-N@ < while
      dup BPW-SLOT @ addr = if exit then
      1+
   repeat
   drop -1 ;

public

: BPW-CLEAR ( -- )
   BPW-BASE@ {: old:^ :}
   0 BPW-N!  NULL-PTR BPW-BASE!
   old NULL-PTR <> if old byte-view BLOCK-HEAP:FREE then ;

: BPW+ ( ^n -- )
   {: addr:^ :}
   addr BPW-FIND 0 >= if exit then
   \ No cell keeps the room: a table holds at least the count rounded up to a
   \ power of two, so at 0 or a power of two BPW-GROW makes or replaces it.
   BPW-N@ dup 1- and 0= if BPW-GROW then
   addr BPW-N@ BPW-SLOT !
   BPW-N@ 1+ BPW-N! ;

: BPW- ( ^n -- )
   BPW-FIND {: idx:n :}
   idx 0 < if exit then
   BPW-N@ 1- {: last:n :}
   last idx <> if last BPW-SLOT @ idx BPW-SLOT ! then
   last BPW-N! ;

: BPW. ( -- )
   0 begin dup BPW-N@ < while
      dup BPW-SLOT @ dup BPW-PRINT-ADDR @ .
      1+
   repeat drop ;

: BPW-INSTALL ( -- )
   BPW-CLEAR ;

;package
