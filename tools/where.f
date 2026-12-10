\ where.f - prints where a word is defined and used.
\ Run: hb --load tools/where.f -- NAME

require src/core/exit-status.f
require src/habu/source-search.f

package WHERE

: COMMAND ( -- )
   SCRIPT-ARGC 1 <> if
      s" usage: hb --load tools/where.f -- NAME" EXIT-STATUS:USAGE die
   then
   0 SCRIPT-ARGV$ SOURCE-SEARCH:WHERE-NAME ;

COMMAND
;package
