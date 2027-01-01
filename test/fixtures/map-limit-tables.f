\ map-limit-tables.f - a build at its process's mapping limit grows the engine's
\ own tables: a definition's text, the index of the address cells it declares,
\ then their rows. Each old table lies inside a larger mapping, so Linux refuses
\ to unmap it and only its pages go. The program prints map-anon's ior at the
\ limit, a digit for each old table, 1 when it was so, then runs quotations
\ kept in cells the build declared at the limit.
HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/memory.f
require src/lib/string.f
require src/lib/fmt.f
require src/habu/address-cells.f
require test/map-limit.f

using MAP-LIMIT
package MAP-LIMIT-TABLES

16385 constant HOLE-PAGES           \ more than every table grown here; not whole huge
                                    \ pages, which Linux would align
$200000 constant HUGE               \ a huge page's bytes, on 4 KiB pages
0 constant TEXT
1 constant ROWS
2 constant INDEX
3 constant TABLES

CAST: >BYTES ( n -- ^u8 )
CAST: >CELL ( n -- ^n )

variable HOLE                       \ the first byte of the hole
variable REST                       \ and its bytes below the tables
TABLES TYPED-BUFFER OLD-AT n
TABLES TYPED-BUFFER OLD-U n
variable LONG-U

\ The engine's own cells, and those of the build's space.
: HOST@ ( n -- n ) DATA-VA + >CELL @ ;
: SPACE ( -- n ) BOOT:IMAGE-BASE-CELL HOST@ ;
: HEADER@ ( n -- n ) RELOC:XTCELL-N-CELL + SPACE + >CELL @ ;

: ROWS-AT ( -- n ) ADDRESS-CELLS:BASE-FIELD HEADER@ ;
: ROWS-CAP ( -- n ) ADDRESS-CELLS:CAP-FIELD HEADER@ ;
: INDEX-AT ( -- n ) SPACE ADDRESS-CELLS:INDEX-CELL + >CELL @ ;
: INDEX-SLOTS ( -- n ) INDEX-AT ADDRESS-CELLS:INDEX-SLOTS + >CELL @ ;
: INDEX-CAP ( -- n ) INDEX-SLOTS 2 / ;
: TEXT-CAP ( -- n ) BODY-TEXT:CAP-CELL HOST@ ;

\ The cells to declare for the table to hold n.
: MORE-CELLS ( n -- n ) 0 HEADER@ - ;

\ The cells that grow both tables, and those that grow the next one.
: BOTH-N ( -- n ) ROWS-CAP INDEX-CAP max 1+ MORE-CELLS ;
: NEXT-N ( -- n ) ROWS-CAP INDEX-CAP min 1+ MORE-CELLS ;

\ A definition whose text is longer than the block holds.
: LONG$ ( -- str )
   TEXT-CAP LONG-U !
   SB-RESET  s" : LONG-" SB-APPEND  LONG-U @ FMT:SB-INT
   S\"  ( -- n ) s\" " SB-APPEND
   LONG-U @ 0 ?do s" x" SB-APPEND loop
   S\" \" STR:LEN ;" SB-APPEND  SB$ ;

\ ---- the hole --------------------------------------------------------------

: PAGE-AT ( -- n ) PAGE-SIZE map-anon drop PTR>N ;

\ Linux puts a span in the highest gap that holds it, so these pages fill every
\ gap above an address and the last lies below it.
: PLUG-ABOVE ( n -- ) {: at:n :} begin PAGE-AT at < until ;

\ The engine's spans go to the hole from here on, each against the one above.
: HOLE-OPEN ( -- )
   HOLE-PAGES PAGE-SIZE * {: bytes:n :}
   bytes map-anon drop PTR>N {: at:n :}
   at PLUG-ABOVE
   at PAGE-SIZE + HOLE !
   HOLE @ >BYTES  bytes PAGE-SIZE 2 * -  munmap drop ;

: OLD ( n n n -- ) {: at:n bytes:n k:n :}
   at k OLD-AT !  bytes PAGE-SIZE 1- + PAGE-SIZE negate and  k OLD-U ! ;

: OLD-TABLES ( -- )
   BODY-TEXT:BASE-CELL HOST@  BODY-TEXT:SIZE-CELL HOST@  TEXT OLD
   ROWS-AT  ROWS-CAP cells  ROWS OLD
   INDEX-AT  INDEX-SLOTS cells ADDRESS-CELLS:INDEX-HEADER +  INDEX OLD ;

: LOWEST ( -- n ) TEXT OLD-AT @  ROWS OLD-AT @ min  INDEX OLD-AT @ min ;

\ The tables lie inside one mapping once the gaps about them are filled. The
\ hole's rest is a mapping of its own while FILL runs; without it the process
\ has one mapping fewer than its limit refuses: a span may be mapped and none
\ may be split.
: AT-LIMIT ( -- )
   OLD-TABLES  LOWEST PLUG-ABOVE
   LOWEST PAGE-SIZE - HOLE @ - REST !
   HOLE @ REST @ MEM-PROT-NONE
      MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap HOLE @ <> if
      s" map-limit-tables.f: the tables lie outside the hole" EXIT-STATUS:FAILURE die
   then
   FILL
   HOLE @ >BYTES REST @ munmap drop ;

\ Linux aligns a span of whole huge pages, which the rows' next one is: the gap
\ above it would make it a mapping more.
: HUGE-ALIGN ( -- )
   INDEX-AT {: below:n :}
   begin PAGE-AT {: at:n :}  at below <  at HUGE 1- and 0=  and until ;

: LEFT ( n -- n ) {: k:n :}
   k OLD-AT @ >BYTES k OLD-U @ DROPPED? if 1 else 0 then ;

: LEFT-ALL ( -- n ) TEXT LEFT 100 *  INDEX LEFT 10 * +  ROWS LEFT + ;

HOLE-OPEN
LONG$ evaluate
BOTH-N TYPED-BUFFER BEFORE [ -- n ]
AT-LIMIT
LONG$ evaluate
NEXT-N TYPED-BUFFER FIRST [ -- n ]
HUGE-ALIGN
NEXT-N TYPED-BUFFER SECOND [ -- n ]
UNFILL
FILLED? @ constant REFUSED
LEFT-ALL constant DROPPED

: STORE ( -- ) [: 41 ;] 0 FIRST !  [: 42 ;] 0 SECOND ! ;
STORE

public
: PRINT ( -- )
   REFUSED .  DROPPED .  0 FIRST @ execute .  0 SECOND @ execute . ;
;package
;using

: MAIN ( -- ) MAP-LIMIT-TABLES:PRINT ;
