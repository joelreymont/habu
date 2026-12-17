\ collate-test.f - COLLATE:COMPARE and COLLATE:KEY on readable cases of the
\ CLDR root order: letters before case, accents after their base letter,
\ lower case before upper at a tie, Han by implicit weights before an
\ unassigned scalar.

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/unicode.f
require src/lib/collate.f

package COLLATE-TEST

: BEFORE ( str str -- )
   COLLATE:COMPARE -1 T= ;

: SAME ( str str -- )
   COLLATE:COMPARE 0 T= ;

: ORDER-CASES ( -- )
   s" alpha" s" Zulu" BEFORE
   s" C" s\" \xC4\x8C" BEFORE
   s\" \xC4\x8C" s" D" BEFORE
   s" a" s" A" BEFORE
   s" A" s" b" BEFORE
   s" resume" s" Resume" BEFORE
   s" Resume" s\" r\xC3\xA9sum\xC3\xA9" BEFORE
   s\" \xE4\xB8\x80" s\" \xCD\xB8" BEFORE
   s\" e\xCC\x81" s\" \xC3\xA9" SAME ;

\ The key of "a": primary 2380, then secondary 0020, then tertiary 0002.
: KEY-CASE ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" a" v COLLATE:KEY
   v VEC:BYTES s\" \x23\x80\z\z\z\x20\z\z\z\x02" T$=
   [: s\" a\xCC" v COLLATE:KEY ;] UNICODE:E-UTF8 TTHROWSQ
   v VEC:DELETE ;

ORDER-CASES
KEY-CASE
T-REPORT
;package
