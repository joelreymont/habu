\ fixed-body.f - COMP:body, which pattern a fixed body uses. A fixed body is the
\ machine code the compiler stamps from a pattern for a word with no source
\ text: a constant pushes its number, create and variable push their data
\ address, defer jumps through its cell, CAST: passes the value through, a
\ field child's offset adds its number to the top cell, an index child's index
\ pops n and adds n times its number to the pointer below, a routine pushes
\ its data address and calls its fixed routine, a getter pushes its field's
\ cells read from the base of the view on top and a setter stores them there,
\ a bytes child adds its BUFFER field's offset to the top cell and pushes its
\ byte count, an element child pops n and pushes its elements' base plus n
\ times its stride, a movable child the same from the base its first cell
\ holds, a user child pushes the address its number of bytes below the end of
\ the calling thread's task-variable area, a users child pops n and pushes that
\ address plus n times its stride; compiled is an ordinary body. A new kind
\ goes last: a kind's number is its order.

require src/lib/prelude.f

package COMP
public
ENUM body DERIVE eq compiled value address deferred cast offset index routine getter setter bytes element movable user users ;ENUM
;package
