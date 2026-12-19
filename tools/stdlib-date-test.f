\ stdlib-date-test.f - focused tests for src/lib/date.f on the words of
\ src/lib/test/assert.f: the test shares one dictionary with the loaded
\ framework, so a private T= here is a duplicate definition.

require src/lib/error.f
require src/lib/string.f
require src/lib/date.f
require src/lib/test/assert.f
require src/lib/task.f
require src/lib/fmt.f
require src/lib/property.f
require src/lib/adt/result.f

32 constant DATE-TEST-BUF-LEN

create DATE-TEST-BUF DATE-TEST-BUF-LEN allot

create DATE-WORK-BUF-A DATE-TEST-BUF-LEN allot
create DATE-WORK-BUF-B DATE-TEST-BUF-LEN allot
TASK:MIN-STACK TASK:TASK DATE-WORKER-A
TASK:MIN-STACK TASK:TASK DATE-WORKER-B
TASK:SEMAPHORE DATE-READY
TASK:SEMAPHORE DATE-START
20000 constant DATE-ROUNDS

: DATE-ROUND ( n n n n str n str ^u8 -- bool )
   {: y:n m:n d:n days:n dates:str seconds:n times:str buf:^ :}
   y m d DATE:YMD>DAYS days <> if 0 0= 0= exit then
   days DATE:DAYS>YMD {: goty:n gotm:n gotd:n :}
   goty y <> gotm m <> or gotd d <> or if 0 0= 0= exit then
   dates DATE:PARSE-YMD MATCH option
     none OF 0 0= 0= exit ENDOF
     some OF days <> if 0 0= 0= exit then ENDOF
   ;MATCH
   days buf DATE-TEST-BUF-LEN DATE:FORMAT-YMD dates STR:= 0= if 0 0= 0= exit then
   seconds buf DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC times STR:= ;

: DATE-WORK-A ( -- )
   DATE-READY TASK:SIGNAL-SEM
   DATE-START TASK:WAIT-SEM
   0 0=
   DATE-ROUNDS 0 ?do
      1900 2 28 -25509 s" 1900-02-28" 0 s" 1970-01-01T00:00:00Z" DATE-WORK-BUF-A
      DATE-ROUND and
   loop
   if 0 else 1 then TASK:RETURN ;

: DATE-WORK-B ( -- )
   DATE-READY TASK:SIGNAL-SEM
   DATE-START TASK:WAIT-SEM
   0 0=
   DATE-ROUNDS 0 ?do
      2024 2 29 19782 s" 2024-02-29" 90061 s" 1970-01-02T01:01:01Z" DATE-WORK-BUF-B
      DATE-ROUND and
   loop
   if 0 else 1 then TASK:RETURN ;

: DATE-JOIN-OK ( result<n,n> -- )
   MATCH result
     ok OF 0 T= ENDOF
     err OF 0 T= ENDOF
   ;MATCH ;

: DATE-CONCURRENT ( -- )
   0 DATE-READY TASK:SEMAPHORE-INIT
   0 DATE-START TASK:SEMAPHORE-INIT
   ['] DATE-WORK-A DATE-WORKER-A TASK:ACTIVATE
   ['] DATE-WORK-B DATE-WORKER-B TASK:ACTIVATE
   DATE-READY TASK:WAIT-SEM
   DATE-READY TASK:WAIT-SEM
   DATE-START TASK:SIGNAL-SEM
   DATE-START TASK:SIGNAL-SEM
   DATE-WORKER-A TASK:JOIN DATE-JOIN-OK
   DATE-WORKER-B TASK:JOIN DATE-JOIN-OK
   DATE-START TASK:SEMAPHORE-DESTROY
   DATE-READY TASK:SEMAPHORE-DESTROY ;

: DATE-PARSE= ( str n -- )
   {: s:str days:n :}
   s DATE:PARSE-YMD MATCH option
     none OF 0 0= 0= TTRUE ENDOF                      \ an unexpected NONE fails
     some OF days T= ENDOF
   ;MATCH ;

: DATE-PARSE-BAD ( str -- )
   DATE:PARSE-YMD MATCH option
     none OF 0 0= TTRUE ENDOF
     some OF drop 0 0= 0= TTRUE ENDOF                 \ an unexpected SOME fails
   ;MATCH ;

: DATE-HMS= ( str n -- )
   {: s:str seconds:n :}
   s DATE:PARSE-HMS MATCH option
     none OF 0 0= 0= TTRUE ENDOF                      \ an unexpected NONE fails
     some OF seconds T= ENDOF
   ;MATCH ;

: DATE-HMS-BAD ( str -- )
   DATE:PARSE-HMS MATCH option
     none OF 0 0= TTRUE ENDOF
     some OF drop 0 0= 0= TTRUE ENDOF                 \ an unexpected SOME fails
   ;MATCH ;

: DATE-FORMAT= ( n str -- )
   {: days:n s:str :}
   days DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-YMD
   s T$= ;

: DATE-TIMESTAMP= ( n str -- )
   {: seconds:n s:str :}
   seconds DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC
   s T$= ;

: DATE-EPOCH-TEXT= ( option<n> str -- )
   {: s:str :}   \ PARSE-EPOCH-UTC of s answers the option beneath it
   MATCH option
     none OF
        s DATE:PARSE-EPOCH-UTC MATCH option
          none OF true TTRUE ENDOF
          some OF drop false TTRUE ENDOF              \ an unexpected SOME fails
        ;MATCH
     ENDOF
     some OF
        {: want:n :}
        s DATE:PARSE-EPOCH-UTC MATCH option
          none OF false TTRUE ENDOF                   \ an unexpected NONE fails
          some OF want T= ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: DATE-EPOCH-YMD= ( n n n n -- )
   {: seconds:n y:n m:n d:n :}
   seconds DATE:EPOCH>YMD {: gy:n gm:n gd:n :}
   gy y T=  gm m T=  gd d T= ;

: DATE-N-BAD ( -- )
   s" 98x6" STR:DATA 0 4 DATE:N MATCH option
     none OF -1 ENDOF
     some OF drop 0 ENDOF
   ;MATCH  -1 T= ;

: DATE-YEAR-AT ( n -- n )   \ epoch seconds of June 1st of a year
   6 1 DATE:YMD>DAYS DATE:SECONDS-DAY * ;

: DATE-HTTP-AT= ( str n n -- )
   {: s:str now:n want:n :}
   s now DATE:PARSE-HTTP MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF want T= ENDOF
   ;MATCH ;

: DATE-HTTP= ( str n -- ) 2026 DATE-YEAR-AT swap DATE-HTTP-AT= ;

: DATE-HTTP-BAD-AT ( str n -- )
   DATE:PARSE-HTTP MATCH option
     none OF true TTRUE ENDOF
     some OF drop false TTRUE ENDOF                   \ an unexpected SOME fails
   ;MATCH ;

: DATE-HTTP-BAD ( str -- ) 2026 DATE-YEAR-AT DATE-HTTP-BAD-AT ;

T-RESET

DATE-N-BAD

\ Ordinary parse fixtures do not exercise Gregorian century exceptions.
2000 DATE:LEAP-YEAR? TTRUE
1900 DATE:LEAP-YEAR? 0= TTRUE
2026 13 1 DATE:VALID-YMD? 0= TTRUE

s" 1970-01-01" 0 DATE-PARSE=
s" 2026-06-16" 20620 DATE-PARSE=
s" 2024-02-29" 19782 DATE-PARSE=
s" 2026-6-16" DATE-PARSE-BAD
s" 2026-02-29" DATE-PARSE-BAD
s" 2026-12-32" DATE-PARSE-BAD
s" 2026/06/16" DATE-PARSE-BAD

0 s" 1970-01-01" DATE-FORMAT=
20620 s" 2026-06-16" DATE-FORMAT=
-25509 s" 1900-02-28" DATE-FORMAT=

0 s" 1970-01-01T00:00:00Z" DATE-TIMESTAMP=
90061 s" 1970-01-02T01:01:01Z" DATE-TIMESTAMP=
90061 1970 1 2 DATE-EPOCH-YMD=
-1 1969 12 31 DATE-EPOCH-YMD=
253402300799 9999 12 31 DATE-EPOCH-YMD=

\ FORMAT-YMD writes four year digits, so it formats years 0 through 9999 and
\ rejects any other year rather than writing its low four digits.
2932896 s" 9999-12-31" DATE-FORMAT=
-719468 s" 0000-03-01" DATE-FORMAT=
253402300799 s" 9999-12-31T23:59:59Z" DATE-TIMESTAMP=
: DATE-YMD-AT ( n -- ) DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-YMD drop ;
: DATE-YMD-PAST-9999 ( -- ) 2932897 DATE-YMD-AT ;
: DATE-YMD-FAR ( -- ) 3000000 DATE-YMD-AT ;
: DATE-YMD-FAR-BACK ( -- ) -1000000 DATE-YMD-AT ;
' DATE-YMD-PAST-9999 catch E-TIME-RANGE T=
' DATE-YMD-FAR catch E-TIME-RANGE T=
' DATE-YMD-FAR-BACK catch E-TIME-RANGE T=
\ Days before 0000-03-01 fall in the era before year 0; the era step floors, so
\ year 0's January and February round-trip and the day before them is year -1.
s" 0000-01-01" -719528 DATE-PARSE=
s" 0000-02-29" -719469 DATE-PARSE=
-719528 s" 0000-01-01" DATE-FORMAT=
-719469 s" 0000-02-29" DATE-FORMAT=
: DATE-YMD-BEFORE-0 ( -- ) -719529 DATE-YMD-AT ;
: DATE-EPOCH-PAST-9999 ( -- ) 253402300800 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC drop ;
' DATE-YMD-BEFORE-0 catch E-TIME-RANGE T=
' DATE-EPOCH-PAST-9999 catch E-TIME-RANGE T=

: DATE-YMD-SHORT ( -- ) 0 DATE-TEST-BUF DATE:LEN 1- DATE:FORMAT-YMD drop ;
: DATE-EPOCH-BEFORE-0 ( -- ) DATE:EPOCH-MIN 1- DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC drop ;
: DATE-EPOCH-SHORT ( -- ) 0 DATE-TEST-BUF DATE:TIME-LEN 1- DATE:FORMAT-EPOCH-UTC drop ;
' DATE-YMD-SHORT catch E-TIME-CAPACITY T=
' DATE-EPOCH-BEFORE-0 catch E-TIME-RANGE T=
\ Seconds before 1970 floor to their day, back to year 0's first second.
-1 s" 1969-12-31T23:59:59Z" DATE-TIMESTAMP=
-86400 s" 1969-12-31T00:00:00Z" DATE-TIMESTAMP=
-86401 s" 1969-12-30T23:59:59Z" DATE-TIMESTAMP=
DATE:EPOCH-MIN s" 0000-01-01T00:00:00Z" DATE-TIMESTAMP=
DATE:EPOCH-MAX s" 9999-12-31T23:59:59Z" DATE-TIMESTAMP=
DATE:EPOCH-MAX 1+ 253402300800 T=

: DATE-INSTANT-US= ( n str -- )
   {: us:n s:str :}
   us DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-INSTANT-US
   s T$= ;
: DATE-LEAP-DAY-US ( -- n ) 2024 2 29 DATE:YMD>DAYS DATE:SECONDS-DAY * 1000000 * ;
0 s" 1970-01-01T00:00:00+00:00" DATE-INSTANT-US=
42 s" 1970-01-01T00:00:00.000042+00:00" DATE-INSTANT-US=
DATE-LEAP-DAY-US 45296120000 + s" 2024-02-29T12:34:56.12+00:00" DATE-INSTANT-US=
DATE-LEAP-DAY-US DATE:SECONDS-DAY 1000000 * + 1- s" 2024-02-29T23:59:59.999999+00:00" DATE-INSTANT-US=
-1 s" 1969-12-31T23:59:59.999999+00:00" DATE-INSTANT-US=

s" 00:00:00" 0 DATE-HMS=
s" 23:59:59" 86399 DATE-HMS=
s" 12:34:56" 45296 DATE-HMS=
s" 24:00:00" 86400 DATE-HMS=
s" 24:00:01" DATE-HMS-BAD
s" 24:01:00" DATE-HMS-BAD
s" 25:00:00" DATE-HMS-BAD
s" 12:60:00" DATE-HMS-BAD
s" 12:00:60" DATE-HMS-BAD
s" 1:00:00" DATE-HMS-BAD
s" 12:00:000" DATE-HMS-BAD
s" 12-00-00" DATE-HMS-BAD
s" 12:00:0a" DATE-HMS-BAD

: DATE-HM12= ( str n -- )
   {: s:str seconds:n :}
   s DATE:PARSE-HM12 MATCH option
     none OF 0 0= 0= TTRUE ENDOF                      \ an unexpected NONE fails
     some OF seconds T= ENDOF
   ;MATCH ;

: DATE-HM12-BAD ( str -- )
   DATE:PARSE-HM12 MATCH option
     none OF 0 0= TTRUE ENDOF
     some OF drop 0 0= 0= TTRUE ENDOF                 \ an unexpected SOME fails
   ;MATCH ;

s" 12:00 AM" 0 DATE-HM12=
s" 12:59 AM" 3540 DATE-HM12=
s" 01:00 AM" 3600 DATE-HM12=
s" 11:59 AM" 43140 DATE-HM12=
s" 12:00 PM" 43200 DATE-HM12=
s" 01:00 PM" 46800 DATE-HM12=
s" 11:59 PM" 86340 DATE-HM12=
s" 00:30 AM" DATE-HM12-BAD
s" 13:00 PM" DATE-HM12-BAD
s" 12:60 AM" DATE-HM12-BAD
s" 1:00 PM" DATE-HM12-BAD
s" 01:00 am" DATE-HM12-BAD
s" 01:00PM" DATE-HM12-BAD
s" 01:00 XM" DATE-HM12-BAD
s" 01-00 AM" DATE-HM12-BAD
s" " DATE-HM12-BAD
s" 01:00 AM " DATE-HM12-BAD

\ FORMAT-HMS writes what PARSE-HMS reads, and the day's end as 24:00:00.
: DATE-HMS-TEXT= ( n str -- )
   {: seconds:n s:str :}
   seconds DATE-TEST-BUF DATE:HMS-LEN DATE:FORMAT-HMS  s T$= ;
0 s" 00:00:00" DATE-HMS-TEXT=
45296 s" 12:34:56" DATE-HMS-TEXT=
86399 s" 23:59:59" DATE-HMS-TEXT=
86400 s" 24:00:00" DATE-HMS-TEXT=
86400 DATE-TEST-BUF DATE:HMS-LEN DATE:FORMAT-HMS 86400 DATE-HMS=
: DATE-HMS-BEFORE-0 ( -- ) -1 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-HMS drop ;
: DATE-HMS-PAST-DAY ( -- ) 86401 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-HMS drop ;
: DATE-HMS-SHORT ( -- ) 0 DATE-TEST-BUF DATE:HMS-LEN 1- DATE:FORMAT-HMS drop ;
' DATE-HMS-BEFORE-0 catch E-TIME-RANGE T=
' DATE-HMS-PAST-DAY catch E-TIME-RANGE T=
' DATE-HMS-SHORT catch E-TIME-CAPACITY T=
' DATE-EPOCH-SHORT catch E-TIME-CAPACITY T=

\ PARSE-EPOCH-UTC reads back what FORMAT-EPOCH-UTC writes, and nothing else.
0 OPTION:SOME  0 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC
   DATE-EPOCH-TEXT=
-1 OPTION:SOME  -1 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC
   DATE-EPOCH-TEXT=
951782400 OPTION:SOME  951782400 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC
   DATE-EPOCH-TEXT=
253402300799 OPTION:SOME  253402300799 DATE-TEST-BUF DATE-TEST-BUF-LEN DATE:FORMAT-EPOCH-UTC
   DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01t00:00:00Z" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T00:00:00z" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T00:00:00" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T00:00:00+00:00" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T00:00:60Z" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T24:00:00Z" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-02-30T00:00:00Z" DATE-EPOCH-TEXT=
OPTION:NONE s" 1970-01-01T00:00:00Z " DATE-EPOCH-TEXT=

1900 2 28 -25509 s" 1900-02-28" 0 s" 1970-01-01T00:00:00Z" DATE-WORK-BUF-A DATE-ROUND TTRUE
2024 2 29 19782 s" 2024-02-29" 90061 s" 1970-01-02T01:01:01Z" DATE-WORK-BUF-B DATE-ROUND TTRUE
DATE-CONCURRENT

\ The three forms RFC 9110 section 5.6.7 gives, each 1994-11-06T08:49:37Z.
s" Sun, 06 Nov 1994 08:49:37 GMT" 784111777 DATE-HTTP=
s" Sunday, 06-Nov-94 08:49:37 GMT" 784111777 DATE-HTTP=
s" Sun Nov  6 08:49:37 1994" 784111777 DATE-HTTP=
\ A two-digit asctime day, a day name the date lacks, a leap second
\ and the range's first and last seconds.
s" Sun Nov 06 08:49:37 1994" 784111777 DATE-HTTP=
s" Wednesday, 06-Nov-94 08:49:37 GMT" 784111777 DATE-HTTP=
s" Sun, 06 Nov 1994 08:49:60 GMT" 784111799 DATE-HTTP=
s" Fri, 31 Dec 9999 23:59:59 GMT" 253402300799 DATE-HTTP=
s" Thu, 01 Jan 1970 00:00:00 GMT" 0 DATE-HTTP=
s" Fri Dec 31 23:59:59 9999" 253402300799 DATE-HTTP=
\ RFC 850's year is the latest that puts the timestamp at most 50 years ahead.
s" Thursday, 01-Jan-70 00:00:00 GMT" 2019 DATE-YEAR-AT 0 DATE-HTTP-AT=
s" Tuesday, 01-Jan-69 00:00:00 GMT" 2019 DATE-YEAR-AT 3124224000 DATE-HTTP-AT=
s" Tuesday, 01-Jan-69 00:00:00 GMT" 3124224000 DATE-HTTP=
s" Wednesday, 01-Jan-76 00:00:00 GMT" 3345062400 DATE-HTTP=
s" Saturday, 01-Jan-77 00:00:00 GMT" 220924800 DATE-HTTP=
s" Monday, 01-Jan-20 00:00:00 GMT" 2080 DATE-YEAR-AT 4733510400 DATE-HTTP-AT=
s" Monday, 01-Jun-76 00:00:00 GMT" 3358195200 DATE-HTTP=
s" Tuesday, 01-Jun-76 00:00:01 GMT" 202435201 DATE-HTTP=
s" Sunday, 01-Jan-61 00:00:00 GMT" 2010 DATE-YEAR-AT DATE-HTTP-BAD-AT
s" Saturday, 01-Jan-00 00:00:00 GMT" 10000 DATE-YEAR-AT DATE-HTTP-BAD-AT
\ A now before 1970 that is not a whole day: 1969-12-31T12:00:00Z.
s" Wednesday, 31-Dec-19 13:00:00 GMT" -43200 DATE-HTTP-BAD-AT
s" Tuesday, 31-Dec-19 11:00:00 GMT" -43200 1577790000 DATE-HTTP-AT=
\ 2100 has no 29 February, so 00 is 2000.
s" Tuesday, 29-Feb-00 00:00:00 GMT" 2050 DATE-YEAR-AT 951782400 DATE-HTTP-AT=

s" " DATE-HTTP-BAD
s" 120" DATE-HTTP-BAD
s" 1994-11-06T08:49:37Z" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:37 GMT " DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:37 GM" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:37" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:37 UTC" DATE-HTTP-BAD
s" Sunday, 06-Nov-94 08:49:37" DATE-HTTP-BAD
s" Sun Nov  6 08:49:37 1994 " DATE-HTTP-BAD
\ A day name must suit the form.
s" Sux, 06 Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06-Nov-94 08:49:37 GMT" DATE-HTTP-BAD
s" Sundax, 06-Nov-94 08:49:37 GMT" DATE-HTTP-BAD
s" , 06-Nov-94 08:49:37 GMT" DATE-HTTP-BAD
s" Snu Nov  6 08:49:37 1994" DATE-HTTP-BAD
s" sun, 06 Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
\ Dates that do not exist, clocks out of range and years before 1970.
s" Thu, 31 Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 00 Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sunday, 29-Feb-25 08:49:37 GMT" DATE-HTTP-BAD
s" Sun Nov  0 08:49:37 1994" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 24:00:00 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:60:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:61 GMT" DATE-HTTP-BAD
s" Wed, 31 Dec 1969 23:59:59 GMT" DATE-HTTP-BAD
s" Wed Dec 31 23:59:59 1969" DATE-HTTP-BAD
\ Month names are case-sensitive.
s" Sun, 06 nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sunday, 06-NOV-94 08:49:37 GMT" DATE-HTTP-BAD
s" Sun nov  6 08:49:37 1994" DATE-HTTP-BAD
\ A stray character in each field or separator.
s" Sun, 0x Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nox 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 19x4 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 0x:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:4x:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08:49:3x GMT" DATE-HTTP-BAD
s" Sun; 06 Nov 1994 08:49:37 GMT" DATE-HTTP-BAD
s" Sun, 06 Nov 1994 08-49:37 GMT" DATE-HTTP-BAD
s" Sunday, 0x-Nov-94 08:49:37 GMT" DATE-HTTP-BAD
s" Sunday, 06-Nov-9x 08:49:37 GMT" DATE-HTTP-BAD
s" Sunday, 06 Nov-94 08:49:37 GMT" DATE-HTTP-BAD
s" Sunday, 06-Nov-94 08:49:3x GMT" DATE-HTTP-BAD
s" Sun Nov  x 08:49:37 1994" DATE-HTTP-BAD
s" Sun Nov x6 08:49:37 1994" DATE-HTTP-BAD
s" Sun Nov  6 08:49:37 199x" DATE-HTTP-BAD
s" Sun Nov  6 0x:49:37 1994" DATE-HTTP-BAD
s" Sun Nov- 6 08:49:37 1994" DATE-HTTP-BAD

: DATE-INSTANT= ( str str -- )
   {: s:str utc:str :}   \ s is the instant utc writes
   s DATE:PARSE-INSTANT MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF utc DATE-TIMESTAMP= ENDOF
   ;MATCH ;

: DATE-INSTANT-MS= ( str str n -- )
   {: s:str utc:str ms:n :}   \ s is ms past the second utc writes, PARSE-INSTANT's
   s DATE:PARSE-INSTANT MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF
        {: second:n :}
        second utc DATE-TIMESTAMP=
        s DATE:PARSE-INSTANT-MS MATCH option
          none OF false TTRUE ENDOF
          some OF second 1000 * ms + T= ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: DATE-INSTANT-BAD ( str -- )
   {: s:str :}   \ both PARSE-INSTANT and PARSE-INSTANT-MS answer NONE
   s DATE:PARSE-INSTANT MATCH option
     none OF true TTRUE ENDOF
     some OF drop false TTRUE ENDOF                   \ an unexpected SOME fails
   ;MATCH
   s DATE:PARSE-INSTANT-MS MATCH option
     none OF true TTRUE ENDOF
     some OF drop false TTRUE ENDOF
   ;MATCH ;

s" 2026-10-02T14:31:00Z" s" 2026-10-02T14:31:00Z" DATE-INSTANT=
s" 2026-10-02T14:31:00.1234567Z" s" 2026-10-02T14:31:00Z" DATE-INSTANT=
s" 2026-10-02T14:31:00+02:00" s" 2026-10-02T12:31:00Z" DATE-INSTANT=
s" 2026-10-02T14:31:00.5-05:30" s" 2026-10-02T20:01:00Z" DATE-INSTANT=
s" 2026-01-01T00:30:00+01" s" 2025-12-31T23:30:00Z" DATE-INSTANT=
s" 2026-12-31T23:30:00-01" s" 2027-01-01T00:30:00Z" DATE-INSTANT=
s" 2026-10-02T14:31:00+23:59" s" 2026-10-01T14:32:00Z" DATE-INSTANT=
s" 2016-12-31T23:59:60Z" s" 2017-01-01T00:00:00Z" DATE-INSTANT=
s" 1969-12-31T23:59:59Z" s" 1969-12-31T23:59:59Z" DATE-INSTANT=
s" 2026-12-18T14:52:03.417Z" s" 2026-12-18T14:52:03Z" 417 DATE-INSTANT-MS=
s" 2026-12-18T14:52:03.4Z" s" 2026-12-18T14:52:03Z" 400 DATE-INSTANT-MS=
s" 2026-12-18T14:52:03.41799Z" s" 2026-12-18T14:52:03Z" 417 DATE-INSTANT-MS=
s" 2026-12-18T14:52:03Z" s" 2026-12-18T14:52:03Z" 0 DATE-INSTANT-MS=
s" 2026-12-18T14:52:03.05+02:00" s" 2026-12-18T12:52:03Z" 50 DATE-INSTANT-MS=
s" 1969-12-31T23:59:59.5Z" s" 1969-12-31T23:59:59Z" 500 DATE-INSTANT-MS=
s" " DATE-INSTANT-BAD
s" 2026-10-02" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00.5" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00.Z" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00z" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00Z " DATE-INSTANT-BAD
s" 2026-10-02 14:31:00Z" DATE-INSTANT-BAD
s" 2026-10-02T14.31:00Z" DATE-INSTANT-BAD
s" 2026-10-02T14:31.00Z" DATE-INSTANT-BAD
s" 2026-09-31T14:31:00Z" DATE-INSTANT-BAD
s" 2026-10-02T24:00:00Z" DATE-INSTANT-BAD
s" 2026-10-02T14:60:00Z" DATE-INSTANT-BAD
s" 2026-10-02T14:31:61Z" DATE-INSTANT-BAD
\ Offsets out of range or of another form.
s" 2026-10-02T14:31:00+24:00" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00-24" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+02:60" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+2" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+0200" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+02-00" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+0x:00" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+02:0x" DATE-INSTANT-BAD
s" 2026-10-02T14:31:00+02:00Z" DATE-INSTANT-BAD

: DATE-BY= ( str str str -- )
   {: s:str pattern:str ymd:str :}   \ s by the pattern is the day ymd writes
   s pattern DATE:PARSE-FORMAT MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF ymd DATE-FORMAT= ENDOF
   ;MATCH ;

: DATE-BY-BAD ( str str -- )
   DATE:PARSE-FORMAT MATCH option
     none OF true TTRUE ENDOF
     some OF drop false TTRUE ENDOF                   \ an unexpected SOME fails
   ;MATCH ;

\ Dates as tender sites write them.
s" 30.09.2026" s" DD.MM.YYYY" s" 2026-09-30" DATE-BY=
s" 02/10/2026" s" DD/MM/YYYY" s" 2026-10-02" DATE-BY=
s" 10/02/2026" s" MM/DD/YYYY" s" 2026-10-02" DATE-BY=
s" 09-Dec-26" s" DD-MONTH-YY" s" 2026-12-09" DATE-BY=
s" 07 Sep 2026" s" DD MONTH YYYY" s" 2026-09-07" DATE-BY=
s" 10 September 2026" s" D MONTH YYYY" s" 2026-09-10" DATE-BY=
s" 5 May 2022" s" D MONTH YYYY" s" 2022-05-05" DATE-BY=
s" October 15, 2026" s" MONTH D, YYYY" s" 2026-10-15" DATE-BY=
s" 05 OCTOBER 2026" s" D MONTH YYYY" s" 2026-10-05" DATE-BY=
s" 5 oct 2026" s" D MONTH YYYY" s" 2026-10-05" DATE-BY=
s" 29.02.2024" s" DD.MM.YYYY" s" 2024-02-29" DATE-BY=
s" 31-Dec-99" s" DD-MONTH-YY" s" 2099-12-31" DATE-BY=

: DATE-MONTH-BY= ( str n -- )
   {: s:str m:n :}
   s s" MONTH DD YYYY" DATE:PARSE-FORMAT MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF 2026 m 1 DATE:YMD>DAYS T= ENDOF
   ;MATCH ;
s" January 01 2026" 1 DATE-MONTH-BY=
s" February 01 2026" 2 DATE-MONTH-BY=
s" March 01 2026" 3 DATE-MONTH-BY=
s" April 01 2026" 4 DATE-MONTH-BY=
s" May 01 2026" 5 DATE-MONTH-BY=
s" June 01 2026" 6 DATE-MONTH-BY=
s" July 01 2026" 7 DATE-MONTH-BY=
s" August 01 2026" 8 DATE-MONTH-BY=
s" September 01 2026" 9 DATE-MONTH-BY=
s" October 01 2026" 10 DATE-MONTH-BY=
s" November 01 2026" 11 DATE-MONTH-BY=
s" December 01 2026" 12 DATE-MONTH-BY=

\ Days off the calendar.
s" 31.09.2026" s" DD.MM.YYYY" DATE-BY-BAD
s" 31 September 2026" s" D MONTH YYYY" DATE-BY-BAD
s" 29-Feb-26" s" DD-MONTH-YY" DATE-BY-BAD
s" 00.09.2026" s" DD.MM.YYYY" DATE-BY-BAD
s" 10/13/2026" s" DD/MM/YYYY" DATE-BY-BAD
\ Text after the date or missing from it, and a wrong separator.
s" 02/10/2026 14:31:00" s" DD/MM/YYYY" DATE-BY-BAD
s" 15 October 2026," s" D MONTH YYYY" DATE-BY-BAD
s" 30.09.20261" s" DD.MM.YYYY" DATE-BY-BAD
s" 30.09.202" s" DD.MM.YYYY" DATE-BY-BAD
s" 30.09." s" DD.MM.YYYY" DATE-BY-BAD
s" " s" DD.MM.YYYY" DATE-BY-BAD
s" 30/09/2026" s" DD.MM.YYYY" DATE-BY-BAD
s" 30.09-2026" s" DD.MM.YYYY" DATE-BY-BAD
\ A part of another width or no such name.
s" 5.09.2026" s" DD.MM.YYYY" DATE-BY-BAD
s" 015 October 2026" s" D MONTH YYYY" DATE-BY-BAD
s"  October 2026" s" D MONTH YYYY" DATE-BY-BAD
s" 09-Dec-2026" s" DD-MONTH-YY" DATE-BY-BAD
s" 09-Dec-x6" s" DD-MONTH-YY" DATE-BY-BAD
s" 09-Dex-26" s" DD-MONTH-YY" DATE-BY-BAD
s" 15 Octobe 2026" s" D MONTH YYYY" DATE-BY-BAD
s" 3x.09.2026" s" DD.MM.YYYY" DATE-BY-BAD
\ A pattern that lacks a part reads no text.
s" 30.09." s" DD.MM." DATE-BY-BAD
s" 09.2026" s" MM.YYYY" DATE-BY-BAD
s" 30 2026" s" DD YYYY" DATE-BY-BAD
s" " s" " DATE-BY-BAD

\ A month of one digit or two.
s" 3/5/2025" s" M/D/YYYY" s" 2025-03-05" DATE-BY=
s" 12/25/2025" s" M/D/YYYY" s" 2025-12-25" DATE-BY=
s" 03/5/2025" s" M/D/YYYY" s" 2025-03-05" DATE-BY=
s" 13/5/2025" s" M/D/YYYY" DATE-BY-BAD
s" 103/5/2025" s" M/D/YYYY" DATE-BY-BAD
s" /5/2025" s" M/D/YYYY" DATE-BY-BAD

: DATE-UK ( -- str )   \ Ukrainian month names, in the genitive
   S\" січня\nлютого\nберезня\nквітня\nтравня\nчервня\nлипня\nсерпня\nвересня\nжовтня\nлистопада\nгрудня" ;

: DATE-NAMED= ( str str str str -- )
   {: s:str pattern:str names:str ymd:str :}
   s pattern names DATE:PARSE-NAMED MATCH option
     none OF false TTRUE ENDOF                        \ an unexpected NONE fails
     some OF ymd DATE-FORMAT= ENDOF
   ;MATCH ;

: DATE-NAMED-BAD ( str str str -- )
   DATE:PARSE-NAMED MATCH option
     none OF true TTRUE ENDOF
     some OF drop false TTRUE ENDOF                   \ an unexpected SOME fails
   ;MATCH ;

\ A caller's month names, whole or their first three letters, in any case.
s" 5 травня 2025" s" D MONTH YYYY" DATE-UK s" 2025-05-05" DATE-NAMED=
s" 5 тра 2025" s" D MONTH YYYY" DATE-UK s" 2025-05-05" DATE-NAMED=
s" 14 ЛЮТОГО 2026" s" D MONTH YYYY" DATE-UK s" 2026-02-14" DATE-NAMED=
s" 31 Грудня 2025" s" D MONTH YYYY" DATE-UK s" 2025-12-31" DATE-NAMED=
s" 1 січ 2026" s" D MONTH YYYY" DATE-UK s" 2026-01-01" DATE-NAMED=
\ Names the caller did not give, a cut name, a day off the calendar.
s" 5 May 2025" s" D MONTH YYYY" DATE-UK DATE-NAMED-BAD
s" 5 травн 2025" s" D MONTH YYYY" DATE-UK DATE-NAMED-BAD
s" 30 лютого 2025" s" D MONTH YYYY" DATE-UK DATE-NAMED-BAD
\ Names that are not twelve lines, none empty, read no text.
s" 5 May 2025" s" D MONTH YYYY"
S\" January\nFebruary\nMarch\nApril\nMay\nJune\nJuly\nAugust\nSeptember\nOctober\nNovember"
DATE-NAMED-BAD
s" 5 May 2025" s" D MONTH YYYY"
S\" January\nFebruary\nMarch\nApril\nMay\nJune\nJuly\nAugust\nSeptember\nOctober\nNovember\n"
DATE-NAMED-BAD

: DATE-CZ ( -- str )   \ Czech month names; June's opens July's
   S\" leden\núnor\nbřezen\nduben\nkvěten\nčerven\nčervenec\nsrpen\nzáří\nříjen\nlistopad\nprosinec" ;

\ The longest name the text opens with is its month; three letters two names
\ share read none.
s" 1 červenec 2025" s" D MONTH YYYY" DATE-CZ s" 2025-07-01" DATE-NAMED=
s" 1 červen 2025" s" D MONTH YYYY" DATE-CZ s" 2025-06-01" DATE-NAMED=
s" 1 čer 2025" s" D MONTH YYYY" DATE-CZ DATE-NAMED-BAD

: DATE-WEEKDAY= ( n n n n -- )
   {: y:n m:n d:n want:n :}
   y m d DATE:YMD>DAYS DATE:DAYS>WEEKDAY want T= ;

: DATE-EASTER= ( n n n -- )
   {: y:n m:n d:n :}
   y DATE:EASTER  y m d DATE:YMD>DAYS T= ;

1970 1 1 4 DATE-WEEKDAY=
2000 1 1 6 DATE-WEEKDAY=
1900 1 1 1 DATE-WEEKDAY=
1969 12 31 3 DATE-WEEKDAY=

1818 3 22 DATE-EASTER=
1943 4 25 DATE-EASTER=
1961 4 2 DATE-EASTER=
2000 4 23 DATE-EASTER=
2008 3 23 DATE-EASTER=
2019 4 21 DATE-EASTER=
2024 3 31 DATE-EASTER=
2025 4 20 DATE-EASTER=
2038 4 25 DATE-EASTER=
2100 3 28 DATE-EASTER=
2285 3 22 DATE-EASTER=
1583 4 10 DATE-EASTER=

2000 constant DATE-PROP-CASES
1826250 constant DATE-PROP-SPAN      \ days in 5000 years of 365
TYPED-VARIABLE DATE-PROP-RUN PROP:config

: DATE-PROP-OPEN ( -- )
   DATE-PROP-CASES DATE-PROP-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED DATE-PROP-RUN PROP-CONFIG:SEED ! ;

: DATE-PROP-NOTE ( str n -- )
   {: what:str n:n :}
   SB-RESET what SB-APPEND n FMT:SB-INT SB$ PROP:NOTE ;

: DATE-WEEKDAY? ( n -- bool ) dup 1 >= swap 7 <= and ;

\ The day after d falls on the next weekday, Sunday wrapping to Monday.
: DATE-WEEKDAY-OK? ( -- bool )
   DATE-PROP-SPAN negate DATE-PROP-SPAN PROP:BETWEEN {: d:n :}
   s" day " d DATE-PROP-NOTE
   d DATE:DAYS>WEEKDAY  d 1+ DATE:DAYS>WEEKDAY {: w:n next:n :}
   w DATE-WEEKDAY?  next DATE-WEEKDAY? and
   next  w 7 = if 1 else w 1+ then  = and ;

\ Gauss's Easter algorithm with the Gregorian corrections: the day number
\ of the year's Easter Sunday.
: DATE-GAUSS-MOON ( n -- n n )   \ the year's M and N
   100 / {: k:n :}
   13 8 k * + 25 / {: p:n :}
   k 4 / {: q:n :}
   15 p - k + q - 30 mod  4 k + q - 7 mod ;

: DATE-GAUSS-EASTER ( n -- n )
   {: y:n :}
   y DATE-GAUSS-MOON {: mm:n nn:n :}
   19 y 19 mod * mm + 30 mod {: d:n :}
   y 4 mod 2 *  y 7 mod 4 * +  d 6 * +  nn +  7 mod {: e:n :}
   d 29 =  d 28 =  11 mm * 11 + 30 mod 19 < and  or
   e 6 = and {: week-early:bool :}
   y 3 22 DATE:YMD>DAYS d + e +
   week-early if 7 - then ;

\ Easter falls on a Sunday from March 22 to April 25, as Gauss has it.
: DATE-EASTER-OK? ( -- bool )
   9999 1583 - 1+ PROP:RND% 1583 + {: y:n :}
   s" year " y DATE-PROP-NOTE
   y DATE:EASTER {: e:n :}
   e DATE:DAYS>WEEKDAY 7 =
   e  y 3 22 DATE:YMD>DAYS >= and
   e  y 4 25 DATE:YMD>DAYS <= and
   e  y DATE-GAUSS-EASTER = and ;

: DATE-PROPERTIES ( -- )
   DATE-PROP-OPEN
   s" weekday successor" T-LABEL
   DATE-PROP-RUN [: DATE-WEEKDAY-OK? ;] PROP:CHECK TTRUE
   s" easter" T-LABEL
   DATE-PROP-RUN [: DATE-EASTER-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

DATE-PROPERTIES

T-REPORT
