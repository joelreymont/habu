split-str
\ scrape/mark.f - text a fetcher finds by its marks, where the text has no
\ structure: a script's source, a javascript: href's arguments, a label in a
\ text; and whether an id or a date is spelled as its site spells it (LIKE?).
\ A mark a reader needs and does not find fails the bound run (IN-RUN), E-FEED.
require src/lib/prelude.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/date.f
require src/lib/arena.f
require src/lib/regex.f
require src/lib/scrape/run.f

package SCRAPE-MARK

private

\ ma mu is a source literal, never a page's text, so the fault's words may
\ quote it.
: NO-MARK ( str -- ) {: ma:^ mu:n :}
   s" mark" s" the text lacks " ma mu SCRAPE-RUN:MARK-FEED ;

public

: FOUND ( str str -- n )
   STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;


: AFTER$ ( str str -- str ) {: a:^ u:n ma:^ mu:n :}
   a u ma mu FOUND {: at:n :}
   at 0 < if ma mu NO-MARK then
   a at mu + + u at - mu - ;


: UNTIL$ ( str str -- str ) {: a:^ u:n ma:^ mu:n :}
   a u ma mu FOUND {: at:n :}
   at 0 < if ma mu NO-MARK then
   a at ;


: HAS? ( str str -- bool )
   FOUND 0 >= ;


: BYTE-AT? ( str n n -- bool ) {: a:^ u:n at:n c:n :}
   at u >= if false exit then
   a at + c@ c = ;


: MARK-AT ( str str -- n ) {: a:^ u:n ma:^ mu:n :}
   a u ma mu STR:FIND-SUB MATCH option
      none OF ma mu NO-MARK ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;


: MARK-FROM ( str str n -- n ) {: a:^ u:n ma:^ mu:n from:n :}
   from u >= if -1 exit then
   a from + u from - ma mu STR:FIND-SUB MATCH option
      none OF -1 exit ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: i:n :}
   from i + ;


\ Whether the `len` bytes at `at` are all ASCII digits.
: DIGITS-AT? ( str n n -- bool ) {: a:^ u:n at:n len:n :}
   at len + u > if false exit then
   len 0 ?do a at i + + c@ DATE:DIGIT? 0= if false unloop exit then loop
   true ;


\ The text after the first open mark and before the first close mark after
\ it, as `s" ('" s" '," BETWEEN$` cuts a javascript: call's first argument.
: BETWEEN$ ( str str str -- str ) {: a:^ u:n oa:^ ou:n ca:^ cu:n :}
   a u oa ou AFTER$ ca cu UNTIL$ ;

\ Whether the whole of the first text matches the second, a REGEX pattern.
: LIKE? ( str str -- bool )
   [: REGEX:COMPILE REGEX:WHOLE? ;] ARENA:WITH ;

;package
