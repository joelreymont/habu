\ locate.f - prints where a word is defined.
\ Run: hb --load tools/locate.f -- NAME

require src/core/exit-status.f
require src/habu/source-search.f

package LOCATE

: COMMAND ( -- )
   SCRIPT-ARGC 1 <> if
      s" usage: hb --load tools/locate.f -- NAME" EXIT-STATUS:USAGE die
   then
   0 SCRIPT-ARGV$ SOURCE-SEARCH:LOCATE-NAME ;

COMMAND
;package
