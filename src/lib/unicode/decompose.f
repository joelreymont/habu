\ decompose.f - pinned Unicode 16.0.0 decomposition mappings: a scalar's
\ decomposition type and its one-level mapping, UnicodeData.txt field 5, as
\ UTF-8. A mapping's scalars are not decomposed further, and a scalar whose
\ decomposition is computed rather than listed (a Hangul syllable) has none.
\
\ STORAGE CLASS. PROCESS-WIDE read-only tables
\ (src/lib/unicode/decompose-data.f, generated); any task may query. No
\ allocation.

require src/lib/string.f
require src/lib/unicode/table.f
require src/lib/unicode/decompose-data.f

package UNICODE-DECOMPOSE

private

5 constant ENTRY-WIDTH

public

\ Decomposition types: none, canonical (no tag), then one per UAX #44 tag.
0 constant DT-NONE
1 constant DT-CANONICAL
2 constant DT-FONT
3 constant DT-NO-BREAK
4 constant DT-INITIAL
5 constant DT-MEDIAL
6 constant DT-FINAL
7 constant DT-ISOLATED
8 constant DT-CIRCLE
9 constant DT-SUPER
10 constant DT-SUB
11 constant DT-VERTICAL
12 constant DT-WIDE
13 constant DT-NARROW
14 constant DT-SMALL
15 constant DT-SQUARE
16 constant DT-FRACTION
17 constant DT-COMPAT

\ DT-NONE and an empty str for a scalar with no mapping and for a value that is no scalar.
: MAPPING ( n -- n str ) {: cp:n :}
   cp UNICODE-DECOMPOSE-DATA:MAPPINGS ENTRY-WIDTH UNICODE-TABLE:RANGE-ENTRY
   0= if drop DT-NONE s" " exit then
   {: entry:^ :}
   entry 2 cells + @
   UNICODE-DECOMPOSE-DATA:BYTES STR:DATA entry 3 cells + @ +
   entry 4 cells + @ >str ;

;package
