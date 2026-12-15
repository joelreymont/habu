\ country-test.f - ISO 3166-1 alpha-3 to alpha-2: codes in either case,
\ Greece as ISO writes it, codes the table lacks, and the table's size, counted
\ by asking for every three-letter code.
\ Run: bin/hb --load src/lib/country-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/country.f

package COUNTRY-TEST

: ANSWERS ( str str -- ) {: code:str want:str :}
   code T-LABEL
   code COUNTRY:ALPHA-3>ALPHA-2 want T$= ;

: CODES ( -- )
   s" FRA" s" FR" ANSWERS
   s" aut" s" AT" ANSWERS
   s" GRC" s" GR" ANSWERS
   s" ZZZ" s" " ANSWERS
   s" " s" " ANSWERS ;

3 BUFFER: PROBE

\ Whether the table holds the n-th three-letter code from AAA, whose letters
\ are n's three base-26 digits.
: ANSWERED? ( n -- bool ) {: n:n :}
   n 676 / [char] A + >U8 PROBE c!
   n 26 / 26 mod [char] A + >U8 PROBE 1+ c!
   n 26 mod [char] A + >U8 PROBE 2 + c!
   PROBE 3 >str COUNTRY:ALPHA-3>ALPHA-2 STR:LEN 0<> ;

\ iso-codes 4.16.0's json/iso_3166-1.json lists 249 countries, every alpha-3
\ code three letters A to Z.
: SIZE ( -- )
   s" table size" T-LABEL
   0  26 26 * 26 * 0 ?do i ANSWERED? if 1+ then loop
   249 T= ;

public

: RUN ( -- )
   T-RESET
   CODES SIZE ;

;package

COUNTRY-TEST:RUN
T-REPORT
