\ check/reg.f - CHECKER-REG owns the declaration record and the scratch span.
\ A store grown past its cap would write outside the checker arena.

package CHECK
private
package REG
using BASE
\ DECL-CELL is the record the engine certifies through; TARGET-DECL-CELL is the
\ image's own record: inside a build a store to it reaches the image being
\ written, never the builder's checker.
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
public
NCOMP-DISPATCH:DECL-CELL RESERVED-PTR-U8-CELL SOURCE-OWNER-A
private
public
NCOMP-DISPATCH:TARGET-DECL-CELL RESERVED-PTR-U8-CELL TARGET-OWNER-A
private
public
CHECKER-OWNER-ABI:RAW-OFF constant RAW-OFF
private
public
CHECKER-OWNER-ABI:EFFECT-OFF constant EFFECT-OFF
private
public
CHECKER-OWNER-ABI:DEFER-OFF constant DEFER-OFF
private
public
CHECKER-OWNER-ABI:CAST-OFF constant CAST-OFF
private
public
CHECKER-OWNER-ABI:LINEAR-OFF constant LINEAR-OFF
private
public
CHECKER-OWNER-ABI:USING-OFF constant USING-OFF
private
public
CHECKER-OWNER-ABI:PACKAGE-OFF constant PACKAGE-OFF
private
public
CHECKER-OWNER-ABI:PUBLIC-OFF constant PUBLIC-OFF
private
public
CHECKER-OWNER-ABI:PRIVATE-OFF constant PRIVATE-OFF
private
public
CHECKER-OWNER-ABI:END-PACKAGE-OFF constant END-PACKAGE-OFF
private
public
CHECKER-OWNER-ABI:EXPORT-OFF constant EXPORT-OFF
private
public
CHECKER-OWNER-ABI:REC-WIDE-PUBLISH-OFF constant REC-WIDE-PUBLISH-OFF
private
\ One cell per offset through the last field, freed fields included.
CHECKER-OWNER-EXT:OWNER-BYTES constant OWNER-BYTES
\ A record whose header cells lie in its own datum, before the address its name
\ answers.
: HEADED ( -- ) create does> ( -- ^a ) CHECKER-OWNER-ABI:HEADER-BYTES + ;
\ The captured declaration owner is validated by address and descriptor, not by
\ its dictionary name.
public
HEADED DECLARATIONS
   CHECKER-OWNER-ABI:MAGIC , OWNER-BYTES ,
   OWNER-BYTES allot
private
;using
;package

;package
package CHECK
private
package REG
using BASE
EXPORT BOOT:data-base
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:xt!
\ Grows a store whose boot buffer lies in DATA, so it holds numbers and no
\ address. One in an open build's space is the program's: it grows there at
\ `here`, so the linker writes it with the file that grew it. Any other grows
\ into fresh memory (REG-GROW1), which a written program cannot name.
public
: GROW ( ^^u8 n n -- ) {: pv:^ ob:n nb:n :}
   data-base BOOT:IMAGE-BASE-CELL + @ {: image:n :}
   pv @ PTR>N {: at:n :}
   image 0 =  at image < or  at here PTR>N >= or IF pv ob nb REG-GROW1 EXIT THEN
   align here {: dst:^ :}
   nb CELL + 1- CELL / cells allot
   pv @ dst ob CELL + 1- CELL / ARENA-CELLS-COPY
   pv @ ob ARENA-ABANDON
   dst pv ! ;
private
;using
;package

;package
package CHECK
private
package REG
using BASE
\ Rejects with message m, label l and help h; given no token, the record
\ stands at the token being read.
: SCRATCH-REJECT ( str str str -- )
   {: m:str l:str h:str :}
   s" E-SCRATCH" REJECTION:OPEN  m REJECTION:EMIT-STR
   NULL-PTR 0 >str REJECTION:AT  l REJECTION:EMIT-STR
   REJECTION:HELP  h REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

public
: SCRATCH{ ( -- )
   SCRATCH-OPEN @ NULLABLE:SOME? IF
      s" `SCRATCH{` inside an open scratch span"
      s" a span is already open"
      s" close the open span with `}SCRATCH` first" SCRATCH-REJECT
   THEN
   align here NULLABLE:SOME SCRATCH-OPEN ! ;
private

public
: }SCRATCH ( -- )
   SCRATCH-OPEN @ MATCH nullable
      none OF
         s" `}SCRATCH` with no open scratch span"
         s" no `SCRATCH{` before this"
         s" open the span with `SCRATCH{`" SCRATCH-REJECT
      ENDOF
      some OF {: start:^u8 :}
         here PTR>N start PTR>N - CELL / 0 ?do
            start i cells + scratch-cell-mark
         loop
      ENDOF
   ;MATCH
   NULLABLE:NONE SCRATCH-OPEN ! ;
private
;using
;package

;package
package CHECK
private
package REG
using BASE
\ REG-PTR-CELLS is CHECKER-REG's private cast
CAST: REG-PTR-CELLS ( ^u8 -- ^^u8 )
\ Bound by check-walk.f once TS-AT exists. TS-PTR is the only caller.
public
defer TS-AT-XT ( n n -- ^n )
private
public
: TS-PTR ( n n -- ^^u8 ) TS-AT-XT BYTE-VIEW REG-PTR-CELLS ;
private
;using
;package

;package
