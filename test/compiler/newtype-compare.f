\ newtype-compare.f - `=` and `<>` take two values of one one-cell opaque
\ family, a bare NEWTYPE's or a NEWTYPE's over a one-cell base, and answer
\ whether their cells are equal. Two families, a family and its base, two
\ bools and two records of one BUFFER field stay rejected, and the rejection
\ names every form of `=`.
\ Rejections run through `evaluate-closed`, the path `bin/hb --load` takes; a
\ rejection is a throw.
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/test/eval.f

\ Public: the rejected callers compile at run time, outside the package.
package NEWEQ

public

NEWTYPE ticket
NEWTYPE seat
NEWTYPE meters n
STRUCTURE bytes3 BUFFER b 3 ;STRUCTURE

: TICKET= ( ticket ticket -- bool ) = ;
: TICKET<> ( ticket ticket -- bool ) <> ;
: METERS= ( meters meters -- bool ) = ;

private

CAST: >TICKET ( n -- ticket )
CAST: >METERS ( n -- meters )

: ARM ( -- )   \ capture the next diagnostic as JSON instead of printing it
   REJECTION:CAPTURE  true REJECTION:JSON ! ;

: DISARM ( -- )
   false REJECTION:JSON !  REJECTION:BUFFER-OFF ;

: HAS? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TTRUE ;

: CASE-SAME ( -- )
   s" two values of one NEWTYPE compare by their cells" T-LABEL
   1 >TICKET 1 >TICKET TICKET= TTRUE
   1 >TICKET 2 >TICKET TICKET= TFALSE
   1 >TICKET 2 >TICKET TICKET<> TTRUE
   1 >TICKET 1 >TICKET TICKET<> TFALSE
   3 >METERS 3 >METERS METERS= TTRUE
   3 >METERS 4 >METERS METERS= TFALSE ;

: CASE-FAMILIES ( -- )
   s" two families do not compare" T-LABEL
   ARM
   [: s" : NEWEQ-R1 ( NEWEQ:ticket NEWEQ:seat -- bool ) = ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`=` takes n n or ^a ^a or a a; the stack holds neweq:ticket neweq:seat\"" HAS?
   DISARM ;

: CASE-BASE ( -- )
   s" a NEWTYPE does not compare with its base" T-LABEL
   ARM
   [: s" : NEWEQ-R2 ( NEWEQ:meters n -- bool ) <> ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`<>` takes n n or ^a ^a or a a; the stack holds neweq:meters n\"" HAS?
   DISARM ;

: CASE-BOOL ( -- )
   s" two bools take no form of `=`" T-LABEL
   ARM
   [: s" : NEWEQ-R3 ( bool bool -- bool ) = ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`=` takes n n or ^a ^a or a a; the stack holds bool bool\"" HAS?
   DISARM ;

: CASE-BUFFER ( -- )
   s" a record of one buffer takes no form of `=`" T-LABEL
   ARM
   [: s" : NEWEQ-R4 ( NEWEQ:bytes3 NEWEQ:bytes3 -- bool ) = ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`=` takes n n or ^a ^a or a a; the stack holds neweq:bytes3 neweq:bytes3\"" HAS?
   DISARM ;

public

: RUN ( -- )
   T-RESET
   CASE-SAME
   CASE-FAMILIES
   CASE-BASE
   CASE-BOOL
   CASE-BUFFER
   T-REPORT ;

;package

NEWEQ:RUN
