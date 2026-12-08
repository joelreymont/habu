\ tmp-path-child.f - one TMP-PATH call.
\
\ Run: TMPDIR=<root> bin/hb --load test/tmp-path-child.f -- <case>
\ The case is the name's length: `exact` fills PATH-CAP with the root
\ and its slash, `over` is one byte more, `negative` is -1 and `huge` is
\ the maximum cell.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/memory.f

package TMP-PATH-CHILD

$61 constant LOWER-A

create NAME PATH-CAP allot

: NAME-FILL ( -- )
   PATH-CAP 0 ?do LOWER-A NAME i + c! loop ;

: ROOM ( -- n )
   PATH-CAP s" TMPDIR" GETENV drop STR:LEN - 1 - ;

: NAME-U ( str -- n ) {: s:str :}
   s s" exact" STR:= if ROOM exit then
   s s" over" STR:= if ROOM 1 + exit then
   s s" negative" STR:= if -1 exit then
   s s" huge" STR:= if MEM-MAX-N exit then
   s" tmp-path-child: unknown case" EXIT-STATUS:USAGE die ;

public

: RUN ( -- )
   NAME-FILL
   NAME 0 SCRIPT-ARGV$ NAME-U >str TMP-PATH type cr ;

;package

TMP-PATH-CHILD:RUN
