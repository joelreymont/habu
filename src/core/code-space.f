\ code-space.f - CODE-SPACE owns the code ceiling. A definition placed past
\ the ceiling would write code the image cannot hold.
\
\ RES-FALSE is bound after CHECK defines it: this file loads before checker.f,
\ and FITS-AFTER? runs only after that bind.

\ ---- the code ceiling ----------------------------------------------------------
package CODE-SPACE
EXPORT CODE:RESERVE

\ A long name copied to CP takes one whole target code slot.
: SLOT ( -- n )
   HB-TARGET-X86-64? IF 16 ELSE 4 THEN ;

public

\ Bound by checker.f once RES-FALSE exists. FITS-AFTER? is the only caller.
defer FALSE-XT ( -- bool )

: CEILING ( -- n ) CODE:END RESERVE - ;

\ The bytes n bytes written at CP take: whole target code slots.
: SLOTS ( n -- n )
   SLOT {: slot:n :}
   slot 1 - + slot negate and ;

: SPAN ( n -- n )
   dup DNAME-INL <= IF drop 0 EXIT THEN
   SLOTS ;

private

\ A name of u bytes copied at `at` and used bytes after it fit when they end at
\ or below the ceiling and a long name's copy ends below it, as def-open's name
\ test demands. Signed comparisons, as the engine's head makes them: `U>` loads
\ after this file.
: FITS-AFTER? ( n n n -- bool ) {: u:n used:n at:n :}
   u SPAN {: span:n :}
   CEILING at - {: room:n :}
   span 0 > IF room span > 0= IF FALSE-XT EXIT THEN THEN
   span used + room > 0= ;

public

\ Whether the name, empty when its copy is placed, and used bytes of code after
\ it at at fit below the ceiling.
: FITS? ( str n n -- bool ) {: name:str used:n at:n :}
   name STR:LEN used at FITS-AFTER? ;

\ Rejects the name and used bytes after it at at, placed at t, unless they
\ fit. A definition places at least one byte.
: ROOM ( str str n n -- ) {: name:str t:str used:n at:n :}
   name used at FITS? IF EXIT THEN
   s" E-CODE-SPACE-FULL" REJECTION:OPEN
   s" the code space is full at `" REJECTION:EMIT-STR
   t REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   t REJECTION:AT  s" no code space left" REJECTION:EMIT-STR
   REJECTION:HELP
   s" load fewer or smaller definitions into this image" REJECTION:EMIT-STR
   EXIT-STATUS:FULL REJECTION:STOP ;
;package
