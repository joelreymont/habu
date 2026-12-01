\ event.f - BROWSER-EVENT: a browser module's side of the turn protocol's events
\ (src/lib/browser/turn.js). A module built by tools/hb-build.f answers hello
\ with EVENT's address and the turn protocol revision its events and records
\ were written to, which must equal turn.js's PROTOCOL; the host writes each
\ event's nine cells there before the run that reads it, and copies delivered
\ bytes into pages it reserved through the module's reserve export. HANDLE frees
\ each delivery its turn does not TAKE. STORAGE CLASS.
\ MODULE-OWNED: EVENT, written by the host between runs.

require src/lib/error.f

package BROWSER-EVENT
private

CAST: >BYTES ( n -- ^u8 )
CAST: CELLS>BYTES ( ^n -- ^u8 )

\ Nine cells: kind, a, b, c, d, buttons, mods, x, y; zero, which is start, until
\ the host writes one.
9 TYPED-BUFFER EVENT-BUF n

\ This turn's delivery is the module's: HANDLE clears it before the dispatch and
\ frees nothing while it is set.
TYPED-VARIABLE TAKEN bool

: DELIVERS? ( n -- bool )
   {: kind:n :}
   kind 1 =  kind 3 = or  kind 4 = or  kind 8 = or
   kind 11 = or  kind 12 = or  kind 13 = or  kind 14 = or
   kind 16 = or  kind 17 = or  kind 19 = or  kind 20 = or  kind 21 = or
   kind 22 = or ;

public

: EVENT ( -- ^u8 )  0 EVENT-BUF CELLS>BYTES ;

\ Cell n of the event, 0 to 8.
: EVENT@ ( n -- n )
   EVENT-BUF @ ;

: DELIVERY ( -- str )
   0 EVENT@ DELIVERS? if  1 EVENT@ >BYTES 2 EVENT@ >str
   else  0 >BYTES 0 >str  then ;

\ HANDLE leaves this turn's delivery to the caller to FREE on every exit of the
\ turn, a throw after TAKE included; one never freed keeps its pages.
: TAKE ( -- str )
   true TAKEN !  DELIVERY ;

\ A rejected unmap, of bytes no reserve handed out, is E-MEM-UNMAP. FREE writes
\ the allocator's free-list entry into the pages, so a record that must show
\ delivered bytes names a copy in module storage, or a taken delivery.
: FREE ( ^u8 n -- )
   {: a:^ u:n :}
   u 0= if exit then
   a u munmap 0<> if E-MEM-UNMAP throw then ;

: HANDLE ( [ -- ] -- )
   false TAKEN !
   [: TAKEN @ 0= if DELIVERY dup STR:DATA swap STR:LEN FREE then ;]
   finally ;

;package
