\ task-area.f - the end of main's task-variable area. The link writes it into
\ every image's header, this engine's included, at the DATA ceiling, and leaves
\ the dictionary's ceiling there while nothing claims a variable.

require src/lib/test/assert.f

package TASK-AREA
private

\ Main's DATA is mapped at the fixed DATA-VA.
CAST: >CELL ( n -- ^n )

: HEADER@ ( n -- n ) DATA-VA + >CELL @ ;

\ Where main's area ends: DATA's top less the profiler band.
: AREA-END ( -- n ) DATA-VA DATA-SIZE + PROF-CNT-BYTES - ;

public

: RUN ( -- )
   T-RESET
   s" the header's area cell is the DATA ceiling" T-LABEL
   USER-BAND:AREA-CELL HEADER@ AREA-END T=
   s" the dictionary ceiling is the area's end while nothing claims" T-LABEL
   BOOT:DP-CEILING-CELL HEADER@ AREA-END T=
   T-REPORT ;

;package

TASK-AREA:RUN
