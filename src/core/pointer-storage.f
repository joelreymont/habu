\ pointer-storage.f - scratch storage and the global cells that hold an address.

\ The DATA cell at an offset the engine layout reserves, declared as a cell that
\ holds a byte pointer. `ptr-field` (src/habu/prims.f) is the declared door
\ from an address to a pointer cell, so no cast stands behind this word. The
\ null, NULL-PTR, is an engine primitive (src/habu/prims.f) and needs no cell.
package POINTER-STORAGE
private
EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell-mark
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:cell-mark-room
\ A definer takes the table's room for the n cells it will declare before its
\ `create`: a table that cannot grow then throws while no word is made.
: ROOM ( n -- ) here swap cell-mark-room ;
\ The cells n bytes of scratch take: SCRATCH-ALLOT declares each, and a definer
\ that lays scratch asks the table's room for as many.
: SCRATCH-CELLS ( n -- n ) 7 + 3 rshift ;
: DATA-CELL ( n -- ^^u8 ) data-base swap + 0 ptr-field ;
\ `off RESERVED-PTR-U8-CELL NAME`: NAME gives the DATA cell the engine layout
\ reserves at `off`, found from data-base on each read, never baked absolute.
: RESERVED-PTR-U8-CELL ( n -- )
   create , does> ( -- ^^u8 ) @ DATA-CELL ;

\ Each declares a definer's created body as the cell its clause names.
CAST: >ADDRESS-CELL ( ^u8 -- ^^a )
CAST: >OPTION-CELL ( ^u8 -- ^nullable<a> )

\ A TABLE-BASE that keeps its base across a save.
: PERSISTED-TABLE-BASE ( -- )
   1 ROOM create here 0 , ptr-cell-mark does> ( -- ^^a ) >ADDRESS-CELL ;

\ An OPTION-CELL that keeps its address across a save.
: PERSISTED-OPTION-CELL ( -- )
   1 ROOM create here 0 , ptr-cell-mark does> ( -- ^nullable<a> ) >OPTION-CELL ;

\ n address slots, each read only below a count that its writer raises.
: PERSISTED-ADDRESS-SLOTS ( n -- )
   dup ROOM create here over cells allot
   swap 0 ?do dup i cells + ptr-cell-mark loop drop
   does> ( -- ^^u8 ) >ADDRESS-CELL ;

\ n slots, each none until stored.
: PERSISTED-OPTION-SLOTS ( n -- )
   dup ROOM create here over cells allot
   swap 0 ?do dup i cells + ptr-cell-mark loop drop
   does> ( n -- ^nullable<u8> ) swap cells + >OPTION-CELL ;
public
\ The DATA cell holding the newest datum's address, 0 before the first.
$3820 constant DATUM-CELL
\ Aligns here past one byte, so the datum laid next never starts where the data
\ before it ends: an address where data ends lies in that data's extent.
: ALIGN-APART ( -- ) 1 allot align ;
global
\ Scratch storage (docs/forth-card.md § 4): n bytes, rounded up to cells, at an aligned `here`.
\ allot runs before any mark, so an unfit size marks nothing; a negative size asks allot for the largest.
: SCRATCH-ALLOT ( n -- )
   dup 0 < if drop -1 1 rshift then
   SCRATCH-CELLS  align here over cells allot
   swap 0 ?do dup i cells + scratch-cell-mark loop drop ;

\ Starts a nameless datum at top level, an extent of its own up to the next
\ definition or datum; its scratch first cell links the datums from DATUM-CELL.
: datum ( -- )
   POINTER-STORAGE:ALIGN-APART here CELL-VIEW {: at:^ :}
   1 cells SCRATCH-ALLOT
   data-base POINTER-STORAGE:DATUM-CELL + 0 ptr-field {: newest:^ :}
   newest @  at 0 ptr-field !
   at newest ! ;

\ A scratch slot (SCRATCH-ALLOT) is saved as null; a slot whose value must survive an image or
\ capture uses a PERSISTED- definer.
\ The clause casts the created body: `create` leaves a raw address, and a raw
\ pointee rejects a pointer.
: PERSISTED-PTR-VARIABLE ( -- )
   1 ROOM create here 0 , ptr-cell-mark
   does> ( -- ^^a ) >ADDRESS-CELL ;

\ A PTR-U8-TABLE whose cells keep their addresses across a save.
: PERSISTED-PTR-U8-TABLE ( n -- )
   dup ROOM create here over cells allot
   swap 0 ?do dup i cells + ptr-cell-mark loop drop
   does> ( -- ^^u8 ) >ADDRESS-CELL ;

\ A persisted cell holding a PTR-U8-TABLE's base: the head of an arena that
\ starts in a boot table and is repointed at a grown allocation.
: PERSISTED-PTR-U8-TABLE-VARIABLE ( -- )
   1 ROOM create here 0 , ptr-cell-mark
   does> ( -- ^^^u8 ) >ADDRESS-CELL ;

private
\ A growable table's base, paired with a scratch capacity; read only below the
\ capacity, so a zero base is never reached.
: TABLE-BASE ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT does> ( -- ^^a ) >ADDRESS-CELL ;

\ n TABLE-BASEs in a row, for tables chosen by an index.
: TABLE-BASES ( n -- )
   dup ROOM create cells SCRATCH-ALLOT does> ( -- ^^a ) >ADDRESS-CELL ;

\ A cell that is none until stored, read through MATCH.
: OPTION-CELL ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT does> ( -- ^nullable<a> ) >OPTION-CELL ;

\ A TABLE-BASE whose entries are byte pointers.
: PTR-TABLE-BASE ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT does> ( -- ^^^u8 ) >ADDRESS-CELL ;

\ n slots, each a copy of an address cell, written before it is read.
: ADDRESS-SLOTS ( n -- )
   dup ROOM create cells SCRATCH-ALLOT does> ( -- ^^u8 ) >ADDRESS-CELL ;
global

\ SCRATCH-VARIABLE's clause reads a scalar, so the created body stays `^a`.
\ A pointer cell's clause casts that body to the declared pointer.
: SCRATCH-VARIABLE ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT does> ( -- ^a ) ;

: PTR-VARIABLE ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT
   does> ( -- ^^a ) >ADDRESS-CELL ;

\ ---- a cell whose pointee the declaration chooses -----------------------------
\ `create` mints the clause's type variables raw, and a raw pointee rejects a pointer, so
\ SCRATCH-VARIABLE and PTR-VARIABLE never hold a pointer table's base; a spelled-out one is exact.

\ TYPED-VARIABLE works only after the boot prefix, where the checker's own pointer tables are
\ declared, so these are `does>` definers.

\ A table of byte pointers: `n` cells, each holding a `^u8`. `n PTR-U8-TABLE
\ NAME` publishes NAME as the table's BASE, so `i cells NAME + 0 ptr-field` takes
\ the field of a declared pointer cell rather than of raw dictionary storage.
: PTR-U8-TABLE ( n -- )
   dup ROOM create cells SCRATCH-ALLOT
   does> ( -- ^^u8 ) >ADDRESS-CELL ;

: PTR-U8-TABLE-VARIABLE ( -- )
   1 ROOM create 1 cells SCRATCH-ALLOT
   does> ( -- ^^^u8 ) >ADDRESS-CELL ;
;package
