\ cron-test.f - CRON:PARSE and CRON:NEXT: each field form, names in any case,
\ 7 as Sunday, crontab's day rule and its `*` exception, NEXT across each
\ boundary of the calendar and a non-leap century, strictness, and every
\ refusal's text.
\ Run: bin/hb --load src/lib/cron-test.f

require src/lib/string.f
require src/lib/reason.f
require src/lib/date.f
require src/lib/cron.f
require src/lib/test/assert.f

package CRON-TEST
private

\ Epoch seconds of a UTC date and time.
: AT ( n n n n n n -- n )
   {: y:n m:n d:n h:n mi:n s:n :}
   y m d DATE:YMD>DAYS DATE:SECONDS-DAY *  h 3600 * +  mi 60 * +  s + ;

: NEXTS ( str n n -- )
   {: text:str from:n want:n :}
   text T-LABEL
   text CRON:PARSE from CRON:NEXT want T= ;

: REFUSES ( str str -- )
   {: text:str said:str :}
   text T-LABEL
   [: text CRON:PARSE drop ;] CRON:E-SCHEDULE TTHROWSQ
   CRON:E-SCHEDULE REASON:TEXT$ said T$=
   REASON:RELEASE ;

: FORMS ( -- )
   s" 5 * * * *" 2026 12 4 10 7 0 AT 2026 12 4 11 5 0 AT NEXTS
   s" 0 0 1 mar *" 2026 12 4 0 0 0 AT 2027 3 1 0 0 0 AT NEXTS
   s" 0 0 1 MAR *" 2026 12 4 0 0 0 AT 2027 3 1 0 0 0 AT NEXTS
   s" 0 12 * * Fri" 2026 12 4 12 0 0 AT 2026 12 11 12 0 0 AT NEXTS
   s" 0 9-17 * * *" 2026 12 4 17 30 0 AT 2026 12 5 9 0 0 AT NEXTS
   s" 15,45 * * * *" 2026 12 4 10 20 0 AT 2026 12 4 10 45 0 AT NEXTS
   s" */15 * * * *" 2026 12 4 10 46 0 AT 2026 12 4 11 0 0 AT NEXTS
   s" 10-30/10 * * * *" 2026 12 4 10 31 0 AT 2026 12 4 11 10 0 AT NEXTS
   s" 10-30/10 * * * *" 2026 12 4 10 11 0 AT 2026 12 4 10 20 0 AT NEXTS
   s" 50/5 * * * *" 2026 12 4 10 56 0 AT 2026 12 4 11 50 0 AT NEXTS
   s" 50/5 * * * *" 2026 12 4 10 51 0 AT 2026 12 4 10 55 0 AT NEXTS
   S\" \t 5 * *\t* \t*  " 2026 12 4 10 7 0 AT 2026 12 4 11 5 0 AT NEXTS ;

\ 2026-12-04 is a Friday.
: WEEKDAYS ( -- )
   s" 0 0 * * 7" 2026 12 4 0 0 0 AT 2026 12 6 0 0 0 AT NEXTS
   s" 0 0 * * 0" 2026 12 4 0 0 0 AT 2026 12 6 0 0 0 AT NEXTS
   s" 0 0 * * sun" 2026 12 4 0 0 0 AT 2026 12 6 0 0 0 AT NEXTS
   s" 0 0 * * 6-7" 2026 12 6 0 0 0 AT 2026 12 12 0 0 0 AT NEXTS ;

\ Both day fields restricted: either names the day. A field starting `*`
\ is unrestricted however few days it names, so both must.
: DAY-RULE ( -- )
   s" 0 0 13 * fri" 2026 12 5 0 0 0 AT 2026 12 11 0 0 0 AT NEXTS
   s" 0 0 13 * fri" 2026 12 11 0 0 0 AT 2026 12 13 0 0 0 AT NEXTS
   s" 0 0 */10 * mon" 2026 12 4 0 0 0 AT 2026 12 21 0 0 0 AT NEXTS
   s" 0 0 13 * */7" 2026 12 4 0 0 0 AT 2026 12 13 0 0 0 AT NEXTS
   s" 0 0 30 2 mon" 2026 12 4 0 0 0 AT 2027 2 1 0 0 0 AT NEXTS
   s" 0 0 29 2 */7" 2026 12 4 0 0 0 AT 2032 2 29 0 0 0 AT NEXTS ;

: BOUNDARIES ( -- )
   s" * * * * *" 2026 12 4 10 7 30 AT 2026 12 4 10 8 0 AT NEXTS
   s" 0 * * * *" 2026 12 4 10 59 0 AT 2026 12 4 11 0 0 AT NEXTS
   s" 30 1 * * *" 2026 12 4 23 45 0 AT 2026 12 5 1 30 0 AT NEXTS
   s" 0 0 1 * *" 2026 11 15 0 0 0 AT 2026 12 1 0 0 0 AT NEXTS
   s" 0 0 1 1 *" 2026 12 4 0 0 0 AT 2027 1 1 0 0 0 AT NEXTS
   s" 0 0 31 * *" 2026 1 31 0 0 0 AT 2026 3 31 0 0 0 AT NEXTS
   s" 0 0 31 * *" 2026 3 31 0 0 0 AT 2026 5 31 0 0 0 AT NEXTS
   s" 0 0 29 2 *" 2096 3 1 0 0 0 AT 2104 2 29 0 0 0 AT NEXTS
   s" * * * * *" 1969 12 31 23 59 30 AT 0 NEXTS ;

\ A matching minute itself is never answered.
: STRICT ( -- )
   s" 0 12 * * *" 2026 12 4 12 0 0 AT 2026 12 5 12 0 0 AT NEXTS
   s" 0 12 * * *" 2026 12 4 11 59 59 AT 2026 12 4 12 0 0 AT NEXTS ;

: COUNTS ( -- )
   s" * * * *"
   s" expected five fields: minute, hour, day of month, month and day of week, found 4 in `* * * *`"
   REFUSES
   s" * * * * * *"
   s" expected five fields: minute, hour, day of month, month and day of week, found 6 in `* * * * * *`"
   REFUSES
   s" @daily"
   s" expected five fields: minute, hour, day of month, month and day of week, found 1 in `@daily`"
   REFUSES ;

: RANGES ( -- )
   s" 60 * * * *"
   s" minute: expected a number from 0 to 59, found `60`" REFUSES
   s" * 24 * * *"
   s" hour: expected a number from 0 to 23, found `24`" REFUSES
   s" * * 0 * *"
   s" day of month: expected a number from 1 to 31, found `0`" REFUSES
   s" * * * 1-13 *"
   s" month: expected a number from 1 to 12 or a name from jan to dec, found `1-13`"
   REFUSES
   s" * * * * 8"
   s" day of week: expected a number from 0 to 7 or a name from sun to sat, found `8`"
   REFUSES
   s" 18446744073709551621 * * * *"
   s" minute: expected a number from 0 to 59, found `18446744073709551621`"
   REFUSES
   s" 0 0 L * *"
   s" day of month: expected a number from 1 to 31, found `L`" REFUSES ;

: NAMES ( -- )
   s" * * * foo *"
   s" month: expected a number from 1 to 12 or a name from jan to dec, found `foo`"
   REFUSES
   s" * * * * fry"
   s" day of week: expected a number from 0 to 7 or a name from sun to sat, found `fry`"
   REFUSES
   s" jan * * * *"
   s" minute: expected a number from 0 to 59, found `jan`" REFUSES ;

: STEPS ( -- )
   s" */0 * * * *"
   s" minute: expected a step of 1 or more after `/`, found `*/0`" REFUSES
   s" */ * * * *"
   s" minute: expected a step of 1 or more after `/`, found `*/`" REFUSES
   s" * */x * * *"
   s" hour: expected a step of 1 or more after `/`, found `*/x`" REFUSES ;

: SHAPES ( -- )
   s" * 5-3 * * *"
   s" hour: expected a range whose start is at most its end, found `5-3`" REFUSES
   s" * * * dec-jan *"
   s" month: expected a range whose start is at most its end, found `dec-jan`"
   REFUSES
   s" 1,,2 * * * *"
   s" minute: expected an item before and after each comma, found `1,,2`" REFUSES ;

\ With day of week `*`-prefixed, only the day of month and month decide.
: NO-DAY ( -- )
   s" 0 0 30 2 *"
   s" day of month: expected a day that a month of `2` has, found `30`" REFUSES
   s" 0 0 31 4,6,9,11 *"
   s" day of month: expected a day that a month of `4,6,9,11` has, found `31`"
   REFUSES
   s" 0 0 30,31 feb */7"
   s" day of month: expected a day that a month of `feb` has, found `30,31`"
   REFUSES ;

public

: RUN ( -- )
   T-RESET
   FORMS WEEKDAYS DAY-RULE BOUNDARIES STRICT
   COUNTS RANGES NAMES STEPS SHAPES NO-DAY ;

;package

CRON-TEST:RUN
T-REPORT
