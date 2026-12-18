\ The engine owns address-cell declarations. Readers acquire a fresh span:
\ appending an entry may move its backing storage, but never changes an entry's index.

package ADDRESS-CELLS
public

\ The open image's table mutex, at this offset in its DATA, outside the header
\ and entry backing. The MATCH stack ends before $1A0.
$1A8 constant LOCK-CELL
\ Derived process storage, never an address declaration or part of the entry
\ schema: the one unused cell between BPTRAMP ($36C0) and the breakpoint records
\ ($36D0..$37D0).
$36C8 constant INDEX-CELL
0 constant INDEX-SLOTS
8 constant INDEX-COUNT
16 constant INDEX-HEADER
$7FFFFFFFFFFFFFFF INDEX-HEADER - CELL / constant INDEX-MAX-SLOTS
\ The high six bytes spell HBADDR; the low 16 bits identify header schema 1.
$4842414444520001 constant MAGIC
8 constant MAGIC-FIELD
16 constant BASE-FIELD
24 constant CAP-FIELD
32 constant MODE-FIELD
40 constant HEADER-BYTES
RELOC:XTCELL-N-CELL HEADER-BYTES + constant BOOT-OFF
RELOC:XTCELL-END BOOT-OFF - CELL / constant BOOT-CAP
$7FFFFFFFFFFFFFFF CELL / constant MAX-ENTRIES

private

: REJECT ( -- ) s" address-cells: invalid storage header" EXIT-STATUS:INTERNAL die ;

\ The header's base and the index cell hold an outside mapping's address as an integer.
CAST: N>MAPPING ( n -- ^n )

: HEADER-MODE ( ^n -- n )
   {: h:^ :}
   h MODE-FIELD + @ ;

\ A mode-1 table's entries, in the outside mapping the kernel's growth made.
: OWN-ENTRIES ( ^n -- ^n )
   {: h:^ :}
   h BASE-FIELD + @ N>MAPPING ;

public
\ Unmaps the index the cell holds and zeroes the cell. On a table markers reach, the caller holds
\ its mutex through this AND the entry/header mutation after, so no marker rebuilds the view between.
: INDEX-RELEASE ( ^n -- )
   {: held:^ :}
   held @ dup 0= if drop exit then {: address:n :}
   address N>MAPPING INDEX-SLOTS + @ {: slots:n :}
   slots cells INDEX-HEADER + {: bytes:n :}
   address N>MAPPING bytes munmap 0 <> if E-MEM-UNMAP throw then
   0 held ! ;

\ Unmaps a mode-1 table's entries, cap cells as the kernel's growth mapped them; a
\ mode-0 header, or one not yet laid (all zero), holds none.
: ENTRIES-RELEASE ( ^n -- )
   {: h:^ :}
   h MODE-FIELD + @ 0= if exit then
   h OWN-ENTRIES h CAP-FIELD + @ cells munmap
   0 <> if E-MEM-UNMAP throw then ;
private

\ Subtraction precedes addition/multiplication, including on malformed input.
: WITHIN ( n n n -- ) {: off:n cap:n bytes:n :}
   off 0 < off bytes > or if REJECT then
   cap bytes off - CELL / > if REJECT then ;

\ The header in DATA bytes [data, data+bytes): its entries and count.
: READ-HEADER ( str -- ^n n )
   {: data:str :}
   data STR:DATA RELOC:XTCELL-N-CELL + cell-view {: h:^ :}
   h HEADER-MODE {: mode:n :}
   h CAP-FIELD + @ {: cap:n :}
   mode 0= if
      h BASE-FIELD + @ {: base:n :}
      base cap data STR:LEN WITHIN
      data STR:DATA base + cell-view h @ exit
   then
   h OWN-ENTRIES h @ ;

public

\ Reads a DATA copy's table: its entries lie in the copy or, once grown, in a mapping
\ this process made.
: DATA-SPAN ( str -- ^n n ) {: data:str :}
   data STR:LEN RELOC:XTCELL-N-CELL HEADER-BYTES + < if REJECT then
   data READ-HEADER ;

;package
