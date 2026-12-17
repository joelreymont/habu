\ task-area.f - main's task-variable area. The link writes its end into every
\ image's header, this engine's included, at the DATA ceiling, and the
\ dictionary's ceiling under the variables the image claimed; each later claim
\ lowers the ceiling to its variable, whose accessor, and a word that only reads
\ it, are copy words.

require src/lib/task.f
require src/compiler/native/dict.f
require src/lib/test/assert.f

package TASK-AREA
private

\ Main's DATA is mapped at the fixed DATA-VA.
CAST: >CELL ( n -- ^n )
CAST: >XT ( [ R -- S ] -- n )

: HEADER@ ( n -- n ) DATA-VA + >CELL @ ;

\ Where main's area ends: DATA's top less the profiler band.
: AREA-END ( -- n ) DATA-VA DATA-SIZE + PROF-CNT-BYTES - ;

: CEILING ( -- n ) BOOT:DP-CEILING-CELL HEADER@ ;

\ The bytes the image's claims took: the cell its NEXT-CELL names.
: CLAIMED ( -- n ) USER-BAND:NEXT-CELL HEADER@ >CELL @ ;

variable BEFORE
CEILING BEFORE !
TASK:+USER ONE n
3 TASK:+USERS THREE n
variable AFTER
CEILING AFTER !

: ONE@ ( -- n ) ONE @ ;

\ Whether a mention of the word whose xt is xt compiles its steps.
: COPY? ( n -- bool ) {: xt:n :}
   false ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-START xt = if drop rec NDICT:COPY? then
   loop ;

public

: RUN ( -- )
   T-RESET
   s" the header's area cell is the DATA ceiling" T-LABEL
   USER-BAND:AREA-CELL HEADER@ AREA-END T=
   s" the dictionary ceiling lies under the claimed bytes" T-LABEL
   CEILING AREA-END CLAIMED - T=
   s" a cell and three cells lower the ceiling by four cells" T-LABEL
   BEFORE @ AFTER @ - 4 cells T=
   s" the newest variable starts at the ceiling" T-LABEL
   0 THREE NULL-PTR - AFTER @ T=
   s" the older variable lies above it" T-LABEL
   ONE NULL-PTR - 3 cells AFTER @ + T=
   s" a variable's accessor is a copy word" T-LABEL
   ['] ONE >XT COPY? TTRUE
   s" a word that only reads it is a copy word" T-LABEL
   ['] ONE@ >XT COPY? TTRUE
   s" the reader reads the variable" T-LABEL
   41 ONE !  ONE@ 41 T=
   T-REPORT ;

;package

TASK-AREA:RUN
