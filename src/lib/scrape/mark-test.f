\ mark-test.f - scrape/mark.f's marks found, cut and missed in a run, and
\ LIKE?'s whole-text patterns; nothing is requested.
\ Run: bin/hb --load src/lib/scrape/mark-test.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/regex.f
require src/lib/scrape/run.f
require src/lib/scrape/mark.f

package SCRAPE-MARK-TEST

private

\ ---- marks a reader needs --------------------------------------------------------

: NO-AFTER ( -- )   s" id=7" s" key=" SCRAPE-MARK:AFTER$ drop ;
: NO-UNTIL ( -- )   s" id=7" s" ;" SCRAPE-MARK:UNTIL$ drop ;
: NO-MARK-AT ( -- )   s" id=7" s" key=" SCRAPE-MARK:MARK-AT drop ;

: FOUND-CASES ( -- )
   s" FOUND answers a mark's offset" T-LABEL
   s" a id=7" s" id=" SCRAPE-MARK:FOUND 2 T=
   s" FOUND answers -1 for an absent mark" T-LABEL
   s" a id=7" s" key=" SCRAPE-MARK:FOUND -1 T=
   s" HAS? finds a present mark" T-LABEL
   s" a id=7" s" id=" SCRAPE-MARK:HAS? TTRUE
   s" HAS? finds no absent mark" T-LABEL
   s" a id=7" s" key=" SCRAPE-MARK:HAS? TFALSE ;

: CUT-CASES ( -- )
   s" AFTER$ answers the text after the mark" T-LABEL
   s" a id=7;b" s" id=" SCRAPE-MARK:AFTER$ s" 7;b" T$=
   s" AFTER$ fails on an absent mark" T-LABEL
   [: NO-AFTER ;] SCRAPE-RUN:E-FEED TTHROWSQ
   s" an absent mark is the run's last fault" T-LABEL
   SCRAPE-RUN:LAST-FAULT$ s" mark: the text lacks key=" T$=
   s" UNTIL$ answers the text before the mark" T-LABEL
   s" a id=7;b" s" ;" SCRAPE-MARK:UNTIL$ s" a id=7" T$=
   s" UNTIL$ fails on an absent mark" T-LABEL
   [: NO-UNTIL ;] SCRAPE-RUN:E-FEED TTHROWSQ ;

: AT-CASES ( -- )
   s" MARK-AT answers a mark's offset" T-LABEL
   s" a id=7" s" id=" SCRAPE-MARK:MARK-AT 2 T=
   s" MARK-AT fails on an absent mark" T-LABEL
   [: NO-MARK-AT ;] SCRAPE-RUN:E-FEED TTHROWSQ
   s" MARK-FROM finds the mark at or after the offset" T-LABEL
   s" x=1 x=2" s" x=" 1 SCRAPE-MARK:MARK-FROM 4 T=
   s" MARK-FROM answers -1 for no mark after the offset" T-LABEL
   s" x=1 x=2" s" x=" 5 SCRAPE-MARK:MARK-FROM -1 T=
   s" BYTE-AT? finds the byte at the offset" T-LABEL
   s" a'b" 1 $27 SCRAPE-MARK:BYTE-AT? TTRUE
   s" BYTE-AT? finds no byte past the text" T-LABEL
   s" a'b" STR:DATA 2 >str 2 $62 SCRAPE-MARK:BYTE-AT? TFALSE
   s" DIGITS-AT? finds the digits at the offset" T-LABEL
   s" ref 2026-12" 4 4 SCRAPE-MARK:DIGITS-AT? TTRUE
   s" DIGITS-AT? finds a non-digit among the bytes" T-LABEL
   s" ref 2026-12" 4 5 SCRAPE-MARK:DIGITS-AT? TFALSE
   s" DIGITS-AT? finds no digits past the text" T-LABEL
   s" ref 2026" STR:DATA 7 >str 4 4 SCRAPE-MARK:DIGITS-AT? TFALSE ;


\ ---- BETWEEN$ --------------------------------------------------------------------

: NO-CLOSE ( -- )   s" go('id" s" ('" s" '," SCRAPE-MARK:BETWEEN$ drop ;
: NO-OPEN ( -- )   s" go 'id'," s" ('" s" '," SCRAPE-MARK:BETWEEN$ drop ;

: BETWEEN-CASES ( -- )
   s" BETWEEN$ cuts after the open and before the close after it" T-LABEL
   s" a', go('id-7', 'x')" s" ('" s" '," SCRAPE-MARK:BETWEEN$ s" id-7" T$=
   s" BETWEEN$ fails without the close" T-LABEL
   [: NO-CLOSE ;] SCRAPE-RUN:E-FEED TTHROWSQ
   s" BETWEEN$ fails without the open" T-LABEL
   [: NO-OPEN ;] SCRAPE-RUN:E-FEED TTHROWSQ ;


\ ---- LIKE? -----------------------------------------------------------------------

: UNBALANCED ( -- )   s" b" s" a)|(b" SCRAPE-MARK:LIKE? drop ;

: LIKE-CASES ( -- )
   s" LIKE? takes a text of the alphabet" T-LABEL
   s" Ab-12" s" [0-9A-Za-z-]+" SCRAPE-MARK:LIKE? TTRUE
   s" LIKE? refuses a text with one byte outside the alphabet" T-LABEL
   s" Ab_12" s" [0-9A-Za-z-]+" SCRAPE-MARK:LIKE? TFALSE
   s" LIKE? refuses a text whose prefix alone matches" T-LABEL
   s" 2026-12-10" s" [0-9]{4}-[0-9]{2}" SCRAPE-MARK:LIKE? TFALSE
   s" LIKE? rejects a pattern that closes a group it never opened" T-LABEL
   [: UNBALANCED ;] REGEX:E-PATTERN TTHROWSQ ;


: CASES ( -- )
   FOUND-CASES CUT-CASES AT-CASES BETWEEN-CASES LIKE-CASES ;

public

: RUN ( -- )
   T-RESET
   SCRAPE-RUN:RUN-OPEN {: r :}
   r [: CASES ;] SCRAPE-RUN:IN-RUN
   r SCRAPE-RUN:RUN-CLOSE
   T-REPORT
   s" scrape-mark-test: ok" type cr ;

;package

SCRAPE-MARK-TEST:RUN
