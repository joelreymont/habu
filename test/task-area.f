\ task-area.f - main's task-variable area. The link writes its end into every
\ image's header, this engine's included, at the DATA ceiling, and DP's
\ ceiling under the variables the image claimed; each later claim lowers the
\ ceiling to its variable, but one of 64 bytes or less, which joins the page of
\ those before it. Its accessor, and a word that only reads it, are copy words.

require src/lib/task.f
require src/lib/fmt.f
require src/lib/string-option.f
require src/compiler/native/dict.f
require src/lib/test/assert.f

package TASK-AREA
private

\ Main's DATA is mapped at the fixed DATA-VA.
CAST: >CELL ( n -- ^n )
CAST: >XT ( [ R -- S ] -- n )

: HEADER@ ( n -- n ) DATA-VA + >CELL @ ;

\ Where main's area ends: at the dictionary, which ends DATA.
: AREA-END ( -- n ) dbase@ ;

: CEILING ( -- n ) BOOT:DP-CEILING-CELL HEADER@ ;

\ The bytes the image's claims took: the cell its NEXT-CELL names.
: CLAIMED ( -- n ) USER-BAND:NEXT-CELL HEADER@ >CELL @ ;

\ 64 claims of 64 bytes fill what is left of the page of such variables and open
\ one more. The first 64 leave that page a multiple of 64 bytes, wherever hb's
\ own variables end, so the next 64 lower the ceiling by one page and ONE and TWO
\ fit together.
: PAGE-CLAIM ( n -- )
   SB-RESET  s" 64 TASK:+USERS PG-" SB-APPEND  FMT:SB-INT  s"  u8" SB-APPEND
   SB$ evaluate-closed ;
: PAGE-CLAIMS ( n -- ) {: from:n :} from 64 + from ?do i PAGE-CLAIM loop ;
0 PAGE-CLAIMS
variable FIRST
CEILING FIRST !
64 PAGE-CLAIMS
variable PAGED
CEILING PAGED !

TASK:+USER ONE n
variable BEFORE
CEILING BEFORE !
9 TASK:+USERS NINE n
variable AFTER
CEILING AFTER !
TASK:+USER TWO n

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
   s" DP's ceiling lies under the claimed bytes" T-LABEL
   CEILING AREA-END CLAIMED - T=
   s" 64 claims of 64 bytes lower the ceiling by one page" T-LABEL
   FIRST @ PAGED @ - 4096 T=
   s" nine cells lower the ceiling by nine cells" T-LABEL
   BEFORE @ AFTER @ - 9 cells T=
   s" and start at it" T-LABEL
   0 NINE NULL-PTR - AFTER @ T=
   s" the cells claimed before and after them lie together" T-LABEL
   ONE NULL-PTR - TWO NULL-PTR - - 1 cells T=
   s" and lower it no further" T-LABEL
   CEILING AFTER @ T=
   s" a variable's accessor is a copy word" T-LABEL
   ['] ONE >XT COPY? TTRUE
   s" a word that only reads it is a copy word" T-LABEL
   ['] ONE@ >XT COPY? TTRUE
   s" the reader reads the variable" T-LABEL
   41 ONE !  ONE@ 41 T=
   T-REPORT ;

;package

TASK-AREA:RUN
