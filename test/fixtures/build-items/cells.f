\ cells.f - the address cells a build declares: more than the band holds (a
\ buffer of 70000 quotation cells, the last one stored by the build), a defer
\ the build stores twice, and the kind the build's table gives each cell a
\ typed or layout definer lays, read while the build runs.

require src/habu/address-cells.f

package BITEM-CELLS
private

70000 TYPED-BUFFER QS [ n -- n ]
69999 constant LAST
: STORE ( -- ) [: 41 + ;] LAST QS ! ;
STORE

defer TWICE ( -- n )
: SET ( -- ) [: 6 ;] is TWICE  [: 7 ;] is TWICE ;
SET

\ The two u32 share the element's first cell; p is its second.
STRUCTURE bitem-pair
  FIELD a u32
  FIELD b u32
  FIELD p ^n
;STRUCTURE

TYPED-VARIABLE CALLBACK [ n -- n ]
3 TYPED-BUFFER CALLBACKS [ n -- n ]
TYPED-VARIABLE NUMBER n
2 LAYOUT-BUFFER PAIRS bitem-pair

CAST: N>BYTES ( n -- ^u8 )
CAST: N>CELL ( n -- ^n )

\ The build's top level runs on hb's main thread, whose DATA starts at DATA-VA.
: SPACE-BASE ( -- n ) DATA-VA BOOT:IMAGE-BASE-CELL + N>CELL @ ;
: ENTRIES ( -- ^n n )
   SPACE-BASE N>BYTES  here NULL-PTR - SPACE-BASE -  >str ADDRESS-CELLS:DATA-SPAN ;

\ The kind the open image's table gives the cell at address a: 0 none, 1 xt,
\ 2 data pointer.
: KIND ( n -- n ) {: a:n :}
   a SPACE-BASE - {: off:n :}
   ENTRIES {: entries:^ count:n :}
   count 0 ?do
      entries i cells + @ {: entry:n :}
      entry RELOC:XTCELL-OFF-MASK and off = if
         entry RELOC:XTCELL-DATA-TAG and 0<> if 2 else 1 then unloop exit
      then
   loop
   0 ;

: +KIND ( n n -- n ) KIND swap 10 * + ;

\ One digit per cell: CALLBACK, CALLBACKS' three, NUMBER, then each PAIRS
\ element's two cells.
: CELL-KINDS ( -- n )
   0  CALLBACK NULL-PTR - +KIND
   3 0 do i CALLBACKS NULL-PTR - +KIND loop
   NUMBER NULL-PTR - +KIND
   2 0 do  i PAIRS NULL-PTR - {: at:n :}  at +KIND  at CELL + +KIND  loop ;
CELL-KINDS constant KINDS

public
: PRINT ( -- )
   1 LAST QS @ execute .
   TWICE .
   KINDS . ;
;package

: MAIN ( -- ) BITEM-CELLS:PRINT ;
