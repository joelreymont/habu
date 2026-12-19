\ date.f - Gregorian UTC dates, in `package DATE`, the one date module for the
\ stdlib and the tool CLIs. PARSE-YMD accepts exactly YYYY-MM-DD, PARSE-HMS
\ exactly HH:MM:SS (hours 00-23, minutes and seconds 00-59) and the day's end
\ 24:00:00, which PARSE-EPOCH-UTC rejects. PARSE-HM12 accepts exactly HH:MM AM
\ or HH:MM PM (hours 01-12, minutes 00-59, the marker in capitals), 12 AM the
\ day's first hour.
\ PARSE-HTTP accepts the three forms RFC 9110 section 5.6.7 makes a recipient
\ accept: IMF-fixdate, RFC 850 and asctime. Each form is a template whose `_`
\ bytes hold fields and whose other bytes must match. A day name is checked
\ against the form, never the date; a leap second 60 reads as 59.
\ RFC 850's two-digit year is the latest year whose timestamp exists and is
\ no more than 50 calendar years after now.
\ PARSE-INSTANT-MS accepts YYYY-MM-DDTHH:MM:SS, an optional point and digits,
\ then Z or an offset +HH:MM, -HH:MM, +HH or -HH of hours 00-23 and minutes
\ 00-59; a second 60 is the next minute's first. Its milliseconds are the
\ fraction's first three digits, fewer padded with zeros and later ones dropped,
\ so the answer never passes the stated time. PARSE-INSTANT answers that
\ instant floored to seconds.
\ PARSE-FORMAT reads a whole text by a pattern, such as DD.MM.YYYY or
\ MONTH D, YYYY. A pattern's parts, in capitals, are
\   DD     a day of two digits       D      a day of one digit or two
\   MM     a month of two digits     M      a month of one digit or two
\   YYYY   a year of four digits     MONTH  a month's English name, whole or its
\   YY     a year of two digits,            first three letters, in any case
\          2000 to 2099
\ and every other byte matches itself. A pattern names the day, the month and
\ the year once each; one that lacks any of them reads no text.
\ PARSE-NAMED reads as PARSE-FORMAT, its MONTH by the twelve names the caller
\ gives in calendar order, joined by newlines; other names, an empty one or a
\ newline after the last among them, read no text. The month is the name that
\ opens the text longest, and three letters two names share read none. A
\ letter of a name is a UTF-8 scalar, and case is its Unicode simple case
\ folding.
\ FORMAT-YMD and FORMAT-EPOCH-UTC throw E-TIME-CAPACITY for a buffer shorter than
\ LEN / TIME-LEN and E-TIME-RANGE for a year outside 0..9999, which four digits
\ cannot write: FORMAT-EPOCH-UTC writes the seconds EPOCH-MIN..EPOCH-MAX.
\ FORMAT-INSTANT-US writes epoch microseconds as RFC 3339 UTC in PostgreSQL's
\ form, YYYY-MM-DDTHH:MM:SS.ffffff+00:00, the fraction's trailing zeros dropped
\ and a whole second's point left out, with FORMAT-EPOCH-UTC's rejections for
\ a buffer shorter than INSTANT-US-LEN, its longest text, or a second out of range.
\ FORMAT-HMS writes a second of the day, 0..SECONDS-DAY, as HH:MM:SS, the day's
\ end as 24:00:00; it throws E-TIME-CAPACITY for a buffer shorter than HMS-LEN
\ and E-TIME-RANGE for any other second.
\ FORMAT-REFORM-YMD writes a day in the calendar of the 1582 reform, proleptic
\ Julian before 1582-10-15 and Gregorian from it, with FORMAT-YMD's rejections.
\ DAYS>WEEKDAY answers a day number's ISO weekday, 1 Monday to 7 Sunday;
\ EASTER a year's Gregorian Easter Sunday as a day number.
\ STORAGE CLASS. CALLER-OWNED: output goes to the caller's buffer; no module state.

require src/lib/error.f
require src/lib/adt/option.f
require src/lib/string.f
require src/lib/utf8-scalar.f
require src/lib/unicode/table.f
require src/lib/unicode/simple-fold-data.f

package DATE

public
10 constant LEN
20 constant TIME-LEN
32 constant INSTANT-US-LEN
8 constant HMS-LEN
private
4 constant DATE-YEAR-LEN
9999 constant DATE-YEAR-MAX             \ the largest year DATE-YEAR-LEN digits write
2 constant DATE-PART-LEN
4 constant DATE-YEAR-DASH
7 constant DATE-MONTH-DASH
10 constant DATE-T-POS
11 constant DATE-HOUR-POS
13 constant DATE-HOUR-COLON
14 constant DATE-MINUTE-POS
16 constant DATE-MINUTE-COLON
17 constant DATE-SECOND-POS
19 constant DATE-Z-POS
45 constant DATE-DASH
58 constant DATE-COLON
84 constant DATE-T-CHAR
90 constant DATE-Z-CHAR
48 constant DATE-ZERO
10 constant DATE-BASE

1 constant DATE-JAN
2 constant DATE-FEB
3 constant DATE-MAR
4 constant DATE-APR
5 constant DATE-MAY
6 constant DATE-JUN
7 constant DATE-JUL
8 constant DATE-AUG
9 constant DATE-SEP
10 constant DATE-OCT
11 constant DATE-NOV
12 constant DATE-DEC

28 constant DATE-FEB-DAYS
29 constant DATE-FEB-LEAP-DAYS
30 constant DATE-SHORT-MONTH-DAYS
31 constant DATE-LONG-MONTH-DAYS

4 constant DATE-LEAP-YEARS
100 constant DATE-CENTURY-YEARS
365 constant DATE-DAYS-YEAR
400 constant DATE-ERA-YEARS
146097 constant DATE-DAYS-ERA
146096 constant DATE-LAST-DAY-ERA
719468 constant DATE-UNIX-EPOCH-DAY
153 constant DATE-MP-SCALE
2 constant DATE-MP-BIAS
5 constant DATE-MP-DIVISOR
3 constant DATE-MAR-BIAS
9 constant DATE-JAN-FEB-BIAS
10 constant DATE-MP-LIMIT
1460 constant DATE-YOE-LEAP-CORR
36524 constant DATE-YOE-CENTURY-CORR
1461 constant DATE-DAYS-JULIAN-CYCLE    \ four Julian years
1460 constant DATE-JULIAN-LAST-DAY      \ a cycle's last day
2 constant DATE-JULIAN-SHIFT            \ Julian 0000-03-01 is Gregorian 0000-02-28
7 constant DATE-WEEK-DAYS
3 constant DATE-EPOCH-WEEKDAY           \ 1970-01-01's ISO weekday, Thursday, less one
\ The anonymous Gregorian computus's coefficients, named for the term they make.
19 constant DATE-EASTER-A-MOD
8 constant DATE-EASTER-F-BIAS
25 constant DATE-EASTER-F-DIVISOR
3 constant DATE-EASTER-G-DIVISOR
15 constant DATE-EASTER-H-BIAS
30 constant DATE-EASTER-H-MOD
32 constant DATE-EASTER-L-BIAS
11 constant DATE-EASTER-M-H
22 constant DATE-EASTER-M-L
451 constant DATE-EASTER-M-DIVISOR
22 constant DATE-EASTER-MARCH-DAY       \ the earliest Easter Sunday, March 22
60 constant DATE-SECONDS-MINUTE
3600 constant DATE-SECONDS-HOUR
1000 constant DATE-MS-SECOND
3 constant DATE-MS-DIGITS
1000000 constant DATE-US-SECOND
6 constant DATE-US-DIGITS
46 constant DATE-POINT
public
86400 constant SECONDS-DAY
private

public

: DIGIT? ( n -- bool )
   dup DATE-ZERO 1- > swap DATE-ZERO DATE-BASE + < and ;

: LEAP-YEAR? ( n -- bool ) {: y:n :}
   y DATE-LEAP-YEARS mod 0=  y DATE-CENTURY-YEARS mod 0= 0= and
   y DATE-ERA-YEARS mod 0= or ;

: MONTH-DAYS ( n n -- n ) {: y:n m:n :}
   m DATE-JAN = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-FEB = IF y LEAP-YEAR? IF DATE-FEB-LEAP-DAYS ELSE DATE-FEB-DAYS THEN exit THEN
   m DATE-MAR = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-APR = IF DATE-SHORT-MONTH-DAYS exit THEN
   m DATE-MAY = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-JUN = IF DATE-SHORT-MONTH-DAYS exit THEN
   m DATE-JUL = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-AUG = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-SEP = IF DATE-SHORT-MONTH-DAYS exit THEN
   m DATE-OCT = IF DATE-LONG-MONTH-DAYS exit THEN
   m DATE-NOV = IF DATE-SHORT-MONTH-DAYS exit THEN
   m DATE-DEC = IF DATE-LONG-MONTH-DAYS exit THEN
   0 ;

: VALID-YMD? ( n n n -- bool ) {: y:n m:n d:n :}
   m DATE-JAN < IF 0 0= 0= exit THEN
   m DATE-DEC > IF 0 0= 0= exit THEN
   d DATE-JAN < IF 0 0= 0= exit THEN
   d y m MONTH-DAYS > IF 0 0= 0= exit THEN
   0 0= ;

: YMD>DAYS ( n n n -- n ) {: y:n m:n d:n :}
   m DATE-FEB <= IF y 1- ELSE y THEN {: yy:n :}
   yy 0 < IF yy DATE-ERA-YEARS 1- - ELSE yy THEN DATE-ERA-YEARS / {: era:n :}   \ floor
   yy era DATE-ERA-YEARS * - {: yoe:n :}
   m DATE-FEB > IF m DATE-MAR-BIAS - ELSE m DATE-JAN-FEB-BIAS + THEN {: mp:n :}
   DATE-MP-SCALE mp * DATE-MP-BIAS + DATE-MP-DIVISOR / d + 1 - {: doy:n :}
   yoe DATE-DAYS-YEAR *  yoe DATE-LEAP-YEARS / +  yoe DATE-CENTURY-YEARS / -  doy + {: doe:n :}
   era DATE-DAYS-ERA * doe + DATE-UNIX-EPOCH-DAY - ;

private
\ The date of day doy of the year y that starts on March 1.
: MARCH-DOY>YMD ( n n -- n n n ) {: y:n doy:n :}
   DATE-MP-DIVISOR doy * DATE-MP-BIAS + DATE-MP-SCALE / {: mp:n :}
   doy  DATE-MP-SCALE mp * DATE-MP-BIAS + DATE-MP-DIVISOR /  - 1 + {: d:n :}
   mp DATE-MP-LIMIT < IF mp DATE-MAR-BIAS + ELSE mp DATE-JAN-FEB-BIAS - THEN {: m:n :}
   m DATE-FEB <= IF y 1+ ELSE y THEN m d ;
public

: DAYS>YMD ( n -- n n n ) {: days:n :}
   days DATE-UNIX-EPOCH-DAY + {: z:n :}
   z 0 < IF z DATE-LAST-DAY-ERA - ELSE z THEN DATE-DAYS-ERA / {: era:n :}   \ floor
   z era DATE-DAYS-ERA * - {: doe:n :}
   doe  doe DATE-YOE-LEAP-CORR / -  doe DATE-YOE-CENTURY-CORR / +  doe DATE-LAST-DAY-ERA / -  DATE-DAYS-YEAR / {: yoe:n :}
   yoe era DATE-ERA-YEARS * + {: y:n :}
   doe  DATE-DAYS-YEAR yoe *  yoe DATE-LEAP-YEARS / +  yoe DATE-CENTURY-YEARS / -  - {: doy:n :}
   y doy MARCH-DOY>YMD ;

\ The ISO weekday of a day number, 1 Monday to 7 Sunday.
: DAYS>WEEKDAY ( n -- n )
   DATE-EPOCH-WEEKDAY + DATE-WEEK-DAYS mod
   dup 0 < if DATE-WEEK-DAYS + then 1+ ;

private
\ The terms h and l of the anonymous Gregorian computus ("Meeus/Jones/Butcher")
\ of a year from 1 on.
: EASTER-H ( n -- n ) {: y:n :}
   y DATE-CENTURY-YEARS / {: b:n :}
   b DATE-EASTER-F-BIAS + DATE-EASTER-F-DIVISOR / {: f:n :}
   b f - 1+ DATE-EASTER-G-DIVISOR / {: g:n :}
   y DATE-EASTER-A-MOD mod DATE-EASTER-A-MOD *  b +
   b DATE-LEAP-YEARS / -  g -  DATE-EASTER-H-BIAS +
   DATE-EASTER-H-MOD mod ;

: EASTER-L ( n n -- n ) {: y:n h:n :}
   y DATE-CENTURY-YEARS / DATE-LEAP-YEARS mod {: e:n :}
   y DATE-CENTURY-YEARS mod {: c:n :}
   e  c DATE-LEAP-YEARS /  + 2 *  DATE-EASTER-L-BIAS +
   h -  c DATE-LEAP-YEARS mod -  DATE-WEEK-DAYS mod ;
public

\ The day number of the year's Gregorian Easter Sunday.
: EASTER ( n -- n ) {: y:n :}
   y EASTER-H {: h:n :}
   y h EASTER-L {: l:n :}
   y DATE-EASTER-A-MOD mod  h DATE-EASTER-M-H * +
   l DATE-EASTER-M-L * +  DATE-EASTER-M-DIVISOR / {: m:n :}
   y DATE-MAR DATE-EASTER-MARCH-DAY YMD>DAYS
   h + l +  m DATE-WEEK-DAYS * - ;

private
1582 10 15 YMD>DAYS constant DATE-REFORM-DAY   \ the first Gregorian day

: DAYS>JULIAN-YMD ( n -- n n n ) {: days:n :}
   days DATE-UNIX-EPOCH-DAY + DATE-JULIAN-SHIFT + {: z:n :}
   z 0 < IF z DATE-JULIAN-LAST-DAY - ELSE z THEN
   DATE-DAYS-JULIAN-CYCLE / {: cycle:n :}   \ floor
   z cycle DATE-DAYS-JULIAN-CYCLE * - {: doc:n :}
   doc  doc DATE-JULIAN-LAST-DAY / -  DATE-DAYS-YEAR / {: yoc:n :}
   cycle DATE-LEAP-YEARS * yoc +
   doc yoc DATE-DAYS-YEAR * - MARCH-DOY>YMD ;
public

: N ( ^u8 n n -- option<n> )
   {: a:^ pos:n len:n :}   \ SOME parsed field, NONE on a non-digit
   0 len 0 ?do
      a pos + i + c@ dup DIGIT? 0= IF drop drop unloop OPTION:NONE exit THEN
      DATE-ZERO - swap DATE-BASE * +
   loop OPTION:SOME ;

private
: YMD-DAY ( n n n -- option<n> )
   {: y:n m:n d:n :}   \ SOME Unix epoch day, NONE off the calendar or before year 0
   y 0 < IF OPTION:NONE exit THEN
   y m d VALID-YMD? IF y m d YMD>DAYS OPTION:SOME ELSE OPTION:NONE THEN ;
public

: PARSE-YMD ( str -- option<n> )
   {: s:str :}   \ SOME Unix epoch day, NONE on bad YYYY-MM-DD
   s STR:LEN LEN <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-YEAR-DASH + c@ DATE-DASH <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-MONTH-DASH + c@ DATE-DASH <> IF OPTION:NONE exit THEN
   s STR:DATA 0 DATE-YEAR-LEN N MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: y:n :}
        s STR:DATA DATE-YEAR-DASH 1+ DATE-PART-LEN N MATCH option
          none OF OPTION:NONE ENDOF
          some OF
             {: m:n :}
             s STR:DATA DATE-MONTH-DASH 1+ DATE-PART-LEN N MATCH option
               none OF OPTION:NONE ENDOF
               some OF {: d:n :} y m d YMD-DAY ENDOF
             ;MATCH
          ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: WIDTH! ( n n ^u8 n -- )
   {: n:n width:n dst:^ pos:n :}
   n width 0 ?do
      dup DATE-BASE mod DATE-ZERO + >U8  dst pos + width 1- i - + c!
      DATE-BASE /
   loop drop ;

private
: WRITE-YMD ( n n n ^u8 n -- str )
   {: y:n m:n d:n dst:^ cap:n :}
   cap LEN < IF E-TIME-CAPACITY throw THEN
   y 0 < y DATE-YEAR-MAX > or IF E-TIME-RANGE throw THEN
   y DATE-YEAR-LEN dst 0 WIDTH!
   DATE-DASH dst DATE-YEAR-DASH + c!
   m DATE-PART-LEN dst DATE-YEAR-DASH 1+ WIDTH!
   DATE-DASH dst DATE-MONTH-DASH + c!
   d DATE-PART-LEN dst DATE-MONTH-DASH 1+ WIDTH!
   dst LEN >str ;
public

: FORMAT-YMD ( n ^u8 n -- str )
   {: days:n dst:^ cap:n :}
   days DAYS>YMD dst cap WRITE-YMD ;

: FORMAT-REFORM-YMD ( n ^u8 n -- str )
   {: days:n dst:^ cap:n :}
   days DATE-REFORM-DAY < IF days DAYS>JULIAN-YMD ELSE days DAYS>YMD THEN
   dst cap WRITE-YMD ;

: FORMAT-EPOCH-UTC ( n ^u8 n -- str )
   {: seconds:n dst:^ cap:n :}
   cap TIME-LEN < IF E-TIME-CAPACITY throw THEN
   seconds 0 < IF seconds SECONDS-DAY 1- - ELSE seconds THEN SECONDS-DAY / {: days:n :}   \ floor
   days dst cap FORMAT-YMD drop
   seconds days SECONDS-DAY * - {: rem:n :}
   DATE-T-CHAR dst DATE-T-POS + c!
   rem DATE-SECONDS-HOUR / DATE-PART-LEN dst DATE-HOUR-POS WIDTH!
   rem DATE-SECONDS-HOUR mod {: minute-rem:n :}
   DATE-COLON dst DATE-HOUR-COLON + c!
   minute-rem DATE-SECONDS-MINUTE / DATE-PART-LEN dst DATE-MINUTE-POS WIDTH!
   minute-rem DATE-SECONDS-MINUTE mod {: second:n :}
   DATE-COLON dst DATE-MINUTE-COLON + c!
   second DATE-PART-LEN dst DATE-SECOND-POS WIDTH!
   DATE-Z-CHAR dst DATE-Z-POS + c!
   dst TIME-LEN >str ;

private
\ A fraction of a second in microseconds, 1..999999, its trailing zeros
\ dropped: the digits left and their count.
: TRIMMED ( n -- n n )
   DATE-US-DIGITS swap
   BEGIN dup DATE-BASE mod 0= WHILE DATE-BASE / swap 1- swap REPEAT
   swap ;

\ Writes UTC's offset +00:00 at place at of dst: the text from dst to its end.
: UTC-OFFSET! ( ^u8 n -- str )
   {: dst:^ at:n :}
   s" +00:00" {: z:str :}
   z STR:DATA dst at + z STR:LEN BYTE-COPY
   dst at z STR:LEN + >str ;
public

: FORMAT-INSTANT-US ( n ^u8 n -- str )
   {: us:n dst:^ cap:n :}
   cap INSTANT-US-LEN < IF E-TIME-CAPACITY throw THEN
   us 0 < IF us DATE-US-SECOND 1- - ELSE us THEN DATE-US-SECOND / {: seconds:n :}   \ floor
   us seconds DATE-US-SECOND * - {: frac:n :}
   seconds dst cap FORMAT-EPOCH-UTC drop
   frac 0= IF dst DATE-Z-POS UTC-OFFSET! exit THEN
   DATE-POINT dst DATE-Z-POS + c!
   frac TRIMMED {: x:n width:n :}
   x width dst DATE-Z-POS 1+ WIDTH!
   dst DATE-Z-POS 1+ width + UTC-OFFSET! ;

0 1 1 YMD>DAYS SECONDS-DAY * constant EPOCH-MIN                    \ 0000-01-01T00:00:00Z
9999 12 31 YMD>DAYS 1+ SECONDS-DAY * 1- constant EPOCH-MAX        \ 9999-12-31T23:59:59Z

private
3 constant DATE-NAME-LEN                \ a short month or day name
95 constant DATE-HOLE                   \ `_`, a field byte in a template
1970 constant DATE-EPOCH-YEAR
50 constant DATE-YEARS-AHEAD
100 constant DATE-DAY-SPAN              \ more than any two-digit day
23 constant DATE-HOUR-MAX
59 constant DATE-MINUTE-MAX
59 constant DATE-SECOND-MAX
60 constant DATE-LEAP-SECOND
32 constant DATE-SPACE
12 constant DATE-HALF-DAY-HOURS
3 constant DATE-CLOCK-MINUTE            \ offsets in HH:MM:SS and HH:MM AM
6 constant DATE-CLOCK-SECOND
2 constant DATE-STAMP-DAY               \ offsets after the day name
5 constant DATE-STAMP-MONTH
9 constant DATE-STAMP-YEAR
4 constant DATE-ASCTIME-MONTH
8 constant DATE-ASCTIME-DAY
11 constant DATE-ASCTIME-CLOCK
20 constant DATE-ASCTIME-YEAR

: IMF-TEMPLATE ( -- str ) s" ___, __ ___ ____ __:__:__ GMT" ;
: RFC850-TEMPLATE ( -- str ) s" , __-___-__ __:__:__ GMT" ;
: ASCTIME-TEMPLATE ( -- str ) s" ___ ___ __ __:__:__ ____" ;

: TEMPLATE? ( str n str -- bool )
   {: s:str k:n t:str :}   \ t matches the text from byte k on
   k 0 <  s STR:LEN k t STR:LEN + <> or IF false exit THEN
   t STR:LEN 0 ?do
      t STR:DATA i + c@ dup DATE-HOLE <>
      swap s STR:DATA k + i + c@ <> and IF unloop false exit THEN
   loop true ;

: DAY-NAME= ( str bool str -- bool )
   {: s:str short:bool name:str :}
   short IF s name STR:DATA DATE-NAME-LEN >str STR:= exit THEN
   s name STR:= ;

: DAY-NAME? ( str bool -- bool )
   {: s:str short:bool :}   \ short: the name's first three bytes
   s short s" Monday" DAY-NAME=
   s short s" Tuesday" DAY-NAME= or
   s short s" Wednesday" DAY-NAME= or
   s short s" Thursday" DAY-NAME= or
   s short s" Friday" DAY-NAME= or
   s short s" Saturday" DAY-NAME= or
   s short s" Sunday" DAY-NAME= or ;

: MONTHS ( -- str )
   S\" January\nFebruary\nMarch\nApril\nMay\nJune\nJuly\nAugust\nSeptember\nOctober\nNovember\nDecember" ;

: NAME-LINE ( str n -- str )
   {: names:str m:n :}   \ line m of the names, 1 the first
   0 m 1 ?do names STR:LF rot STR:SPLIT-NEXT drop nip loop
   names STR:LF rot STR:SPLIT-NEXT 2drop ;

: SHORT-MONTH$ ( n -- str )   MONTHS swap NAME-LINE 0 DATE-NAME-LEN STR:SLICE ;

: MONTH-NAME ( ^u8 n -- option<n> )
   {: a:^ pos:n :}   \ SOME month 1..12 whose short name is at pos
   DATE-DEC 1+ DATE-JAN ?do
      a pos + DATE-NAME-LEN >str i SHORT-MONTH$ STR:=
      IF i unloop OPTION:SOME exit THEN
   loop OPTION:NONE ;

: HMS ( n n n n -- option<n> )
   {: h:n mi:n s:n last:n :}   \ SOME seconds into the day, a second past last read as last
   h DATE-HOUR-MAX >  mi DATE-MINUTE-MAX > or
   s DATE-LEAP-SECOND > or IF OPTION:NONE exit THEN
   h DATE-SECONDS-HOUR *  mi DATE-SECONDS-MINUTE * +
   s last min + OPTION:SOME ;

: CLOCK ( ^u8 n n -- option<n> )
   {: a:^ pos:n last:n :}   \ SOME seconds into the day of HH:MM:SS at pos, as HMS
   a pos DATE-PART-LEN N MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: h:n :}
        a pos DATE-CLOCK-MINUTE + DATE-PART-LEN N MATCH option
          none OF OPTION:NONE ENDOF
          some OF
             {: mi:n :}
             a pos DATE-CLOCK-SECOND + DATE-PART-LEN N MATCH option
               none OF OPTION:NONE ENDOF
               some OF {: s:n :} h mi s last HMS ENDOF
             ;MATCH
          ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: CLOCK-TEXT ( str -- option<n> )
   {: s:str :}   \ SOME seconds into the day of hours 00-23, NONE on bad HH:MM:SS
                 \ or a second 60
   s STR:LEN HMS-LEN <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-CLOCK-MINUTE 1- + c@ DATE-COLON <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-CLOCK-SECOND 1- + c@ DATE-COLON <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-CLOCK-SECOND DATE-PART-LEN N MATCH option
     none OF OPTION:NONE ENDOF
     some OF DATE-SECOND-MAX > IF OPTION:NONE ELSE s STR:DATA 0 DATE-SECOND-MAX CLOCK THEN ENDOF
   ;MATCH ;

: HM12 ( n n bool -- option<n> )
   {: h:n mi:n pm:bool :}   \ SOME seconds into the day of h:mi, NONE off the clock
   h 1 <  h DATE-HALF-DAY-HOURS > or IF OPTION:NONE exit THEN
   h DATE-HALF-DAY-HOURS mod  pm IF DATE-HALF-DAY-HOURS + THEN
   mi 0 0 HMS ;

public
: FORMAT-HMS ( n ^u8 n -- str )
   {: seconds:n dst:^ cap:n :}
   cap HMS-LEN < IF E-TIME-CAPACITY throw THEN
   seconds 0 < seconds SECONDS-DAY > or IF E-TIME-RANGE throw THEN
   seconds DATE-SECONDS-HOUR / DATE-PART-LEN dst 0 WIDTH!
   DATE-COLON dst DATE-CLOCK-MINUTE 1- + c!
   seconds DATE-SECONDS-HOUR mod DATE-SECONDS-MINUTE / DATE-PART-LEN dst DATE-CLOCK-MINUTE WIDTH!
   DATE-COLON dst DATE-CLOCK-SECOND 1- + c!
   seconds DATE-SECONDS-MINUTE mod DATE-PART-LEN dst DATE-CLOCK-SECOND WIDTH!
   dst HMS-LEN >str ;

: PARSE-HMS ( str -- option<n> )
   {: s:str :}   \ SOME seconds into the day, 24:00:00 the day's end; NONE on bad
                 \ HH:MM:SS, a second 60 or any other hour past 23
   s s" 24:00:00" STR:= IF SECONDS-DAY OPTION:SOME exit THEN
   s CLOCK-TEXT ;

: PARSE-HM12 ( str -- option<n> )
   {: s:str :}   \ SOME seconds into the day; NONE on any text but HH:MM AM or
                 \ HH:MM PM of hours 01-12 and minutes 00-59
   s STR:LEN HMS-LEN <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-CLOCK-MINUTE 1- + c@ DATE-COLON <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-CLOCK-SECOND 1- + c@ DATE-SPACE <> IF OPTION:NONE exit THEN
   s DATE-CLOCK-SECOND DATE-PART-LEN STR:SLICE {: m:str :}
   m s" PM" STR:= {: pm:bool :}
   pm 0=  m s" AM" STR:= 0= and IF OPTION:NONE exit THEN
   s STR:DATA 0 DATE-PART-LEN N MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: h:n :}
        s STR:DATA DATE-CLOCK-MINUTE DATE-PART-LEN N MATCH option
          none OF OPTION:NONE ENDOF
          some OF {: mi:n :} h mi pm HM12 ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: PARSE-EPOCH-UTC ( str -- option<n> )
   {: s:str :}   \ SOME epoch seconds, NONE on text FORMAT-EPOCH-UTC does not write
   s STR:LEN TIME-LEN <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-T-POS + c@ DATE-T-CHAR <> IF OPTION:NONE exit THEN
   s STR:DATA DATE-Z-POS + c@ DATE-Z-CHAR <> IF OPTION:NONE exit THEN
   s STR:DATA LEN >str PARSE-YMD MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: days:n :}
        s STR:DATA DATE-HOUR-POS + HMS-LEN >str CLOCK-TEXT MATCH option
          none OF OPTION:NONE ENDOF
          some OF days SECONDS-DAY * + OPTION:SOME ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;
private

: MOMENT ( n n n n -- option<n> )
   {: y:n m:n d:n s:n :}   \ SOME epoch seconds, s seconds into the day
   y DATE-EPOCH-YEAR <  y DATE-YEAR-MAX > or IF OPTION:NONE exit THEN
   y m d VALID-YMD? 0= IF OPTION:NONE exit THEN
   y m d YMD>DAYS SECONDS-DAY * s + OPTION:SOME ;

: YEAR-KEY ( n n n -- n )
   {: m:n d:n s:n :}   \ orders month m, day d, second s within a year
   m DATE-DAY-SPAN * d + SECONDS-DAY * s + ;

: DAY-SECOND ( n -- n n )
   {: t:n :}   \ the floored day of epoch seconds t and its second
   t SECONDS-DAY mod {: r:n :}
   r 0 < IF r SECONDS-DAY + ELSE r THEN {: s:n :}
   t s - SECONDS-DAY / s ;

: FULL-YEAR ( n n n n n -- n )
   {: yy:n m:n d:n s:n now:n :}   \ the year of two digits yy at m d s, now in epoch seconds
   now DAY-SECOND {: sec:n :} DAYS>YMD {: cy:n cm:n cd:n :}
   cy DATE-YEARS-AHEAD + {: top:n :}
   top  top yy - DATE-CENTURY-YEARS mod - {: y:n :}
   m d s YEAR-KEY  cm cd sec YEAR-KEY >  y top = and
   y m d VALID-YMD? 0= or
   IF y DATE-CENTURY-YEARS - ELSE y THEN ;

: STAMP ( ^u8 n n n [ n n n n n -- n ] -- option<n> )
   {: a:^ base:n width:n now:n year :}   \ year: ( yy m d s now -- y )
   a base DATE-STAMP-DAY + DATE-PART-LEN N MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: d:n :}
        a base DATE-STAMP-MONTH + MONTH-NAME MATCH option
          none OF OPTION:NONE ENDOF
          some OF
             {: m:n :}
             base DATE-STAMP-YEAR + {: at:n :}
             a at width N MATCH option
               none OF OPTION:NONE ENDOF
               some OF
                  {: yy:n :}
                  a at width + 1+ DATE-SECOND-MAX CLOCK MATCH option
                    none OF OPTION:NONE ENDOF
                    some OF
                       {: s:n :}
                       yy m d s now year execute m d s MOMENT
                    ENDOF
                  ;MATCH
               ENDOF
             ;MATCH
          ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: IMF ( ^u8 -- option<n> )
   {: a:^ :}
   a DATE-NAME-LEN >str true DAY-NAME? 0= IF OPTION:NONE exit THEN
   a DATE-NAME-LEN DATE-YEAR-LEN 0 [: 2drop 2drop ;] STAMP ;

: RFC850 ( str n -- option<n> )
   {: day:str now:n :}
   day false DAY-NAME? 0= IF OPTION:NONE exit THEN
   day STR:DATA day STR:LEN DATE-PART-LEN now [: FULL-YEAR ;] STAMP ;

: ASCTIME-DAY ( ^u8 -- option<n> )
   {: a:^ :}   \ two digits, or a space and one
   a DATE-ASCTIME-DAY + c@ STR:SPACE =
   IF a DATE-ASCTIME-DAY 1+ 1 N exit THEN
   a DATE-ASCTIME-DAY DATE-PART-LEN N ;

: ASCTIME ( ^u8 -- option<n> )
   {: a:^ :}
   a DATE-NAME-LEN >str true DAY-NAME? 0= IF OPTION:NONE exit THEN
   a DATE-ASCTIME-MONTH MONTH-NAME MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: m:n :}
        a ASCTIME-DAY MATCH option
          none OF OPTION:NONE ENDOF
          some OF
             {: d:n :}
             a DATE-ASCTIME-YEAR DATE-YEAR-LEN N MATCH option
               none OF OPTION:NONE ENDOF
               some OF
                  {: y:n :}
                  a DATE-ASCTIME-CLOCK DATE-SECOND-MAX CLOCK MATCH option
                    none OF OPTION:NONE ENDOF
                    some OF {: s:n :} y m d s MOMENT ENDOF
                  ;MATCH
               ENDOF
             ;MATCH
          ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

public

: PARSE-HTTP ( str n -- option<n> )
   {: s:str now:n :}   \ SOME epoch seconds; now serves RFC 850's year
   s 0 IMF-TEMPLATE TEMPLATE? IF s STR:DATA IMF exit THEN
   s 0 ASCTIME-TEMPLATE TEMPLATE? IF s STR:DATA ASCTIME exit THEN
   s STR:LEN RFC850-TEMPLATE STR:LEN - {: k:n :}
   s k RFC850-TEMPLATE TEMPLATE? IF s STR:DATA k >str now RFC850 exit THEN
   OPTION:NONE ;

private
-1 constant DATE-UNREAD                 \ a number no digits or name gave
2000 constant DATE-SHORT-CENTURY        \ the century of a pattern's YY
3 constant DATE-OFFSET-MINUTE           \ the minutes of HH:MM

: INSTANT-TEMPLATE ( -- str ) s" ____-__-__T__:__:__" ;
: OFFSET-TEMPLATE ( -- str ) s" __:__" ;

: AFTER ( str n -- str )
   {: s:str n:n :}   \ the text past its first n bytes, empty for a shorter one
   s STR:LEN n min {: k:n :}
   s k s STR:LEN k - STR:SLICE ;

: LEADING-NUMBER ( str n -- n )
   {: s:str width:n :}   \ the first width digits' number, or DATE-UNREAD
   s STR:LEN width < IF DATE-UNREAD exit THEN
   s STR:DATA 0 width N MATCH option
     none OF DATE-UNREAD ENDOF
     some OF ENDOF
   ;MATCH ;

: FRACTION ( str -- n str )
   {: s:str :}   \ the milliseconds of a point and digits, and the text past them;
                 \ a point without digits stays
   s s" ." STR:STARTS-WITH? 0= IF 0 s exit THEN
   1 begin
      dup s STR:LEN < IF s STR:DATA over + c@ DIGIT? ELSE false THEN
   while 1+ repeat {: end:n :}
   end 1 = IF 0 s exit THEN
   0 DATE-MS-DIGITS 0 ?do
      DATE-BASE *  i 1+ end < IF s STR:DATA i 1+ + c@ DATE-ZERO - + THEN
   loop
   s end AFTER ;

: OFFSET-SIZE ( str -- option<n> )
   {: s:str :}   \ SOME seconds of HH or HH:MM
   s STR:LEN DATE-PART-LEN = {: hours:bool :}
   hours  s 0 OFFSET-TEMPLATE TEMPLATE?  or 0= IF OPTION:NONE exit THEN
   s DATE-PART-LEN LEADING-NUMBER {: h:n :}
   hours IF 0 ELSE s DATE-OFFSET-MINUTE AFTER DATE-PART-LEN LEADING-NUMBER THEN {: mi:n :}
   h DATE-UNREAD =  mi DATE-UNREAD = or IF OPTION:NONE exit THEN
   h mi 0 DATE-SECOND-MAX HMS ;

: OFFSET ( str -- option<n> )
   {: s:str :}   \ SOME seconds east of UTC
   s s" Z" STR:= IF 0 OPTION:SOME exit THEN
   s s" +" STR:STARTS-WITH? IF s 1 AFTER OFFSET-SIZE exit THEN
   s s" -" STR:STARTS-WITH? 0= IF OPTION:NONE exit THEN
   s 1 AFTER OFFSET-SIZE MATCH option
     none OF OPTION:NONE ENDOF
     some OF negate OPTION:SOME ENDOF
   ;MATCH ;

public
: PARSE-INSTANT-MS ( str -- option<n> )
   {: s:str :}   \ SOME epoch milliseconds, NONE on text not in the header's form
   s STR:LEN DATE-Z-POS <= IF OPTION:NONE exit THEN
   s 0 DATE-Z-POS STR:SLICE 0 INSTANT-TEMPLATE TEMPLATE? 0= IF OPTION:NONE exit THEN
   s 0 LEN STR:SLICE PARSE-YMD MATCH option
     none OF OPTION:NONE ENDOF
     some OF
        {: days:n :}
        s STR:DATA DATE-HOUR-POS DATE-LEAP-SECOND CLOCK MATCH option
          none OF OPTION:NONE ENDOF
          some OF
             {: second:n :}
             s DATE-Z-POS AFTER FRACTION {: ms:n rest:str :}
             rest OFFSET MATCH option
               none OF OPTION:NONE ENDOF
               some OF
                  {: east:n :}
                  days SECONDS-DAY * second + east - DATE-MS-SECOND * ms + OPTION:SOME
               ENDOF
             ;MATCH
          ENDOF
        ;MATCH
     ENDOF
   ;MATCH ;

: PARSE-INSTANT ( str -- option<n> )
   PARSE-INSTANT-MS MATCH option   \ SOME epoch seconds
     none OF OPTION:NONE ENDOF
     some OF
        {: ms:n :}
        ms 0 < IF ms DATE-MS-SECOND 1- - ELSE ms THEN DATE-MS-SECOND / OPTION:SOME   \ floor
     ENDOF
   ;MATCH ;
private

: FOLD-SCALAR ( n -- n )
   {: c:n :}
   c UNICODE-SIMPLE-FOLD-DATA:SIMPLE-FOLD-MAPPINGS UNICODE-TABLE:PAIR
   0= IF drop c THEN ;

: FOLDED ( str n -- n n )
   {: s:str at:n :}   \ the folded scalar at at and the cursor past it; a byte
                      \ that is no UTF-8 is its own negative, which no scalar is
   s at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF swap FOLD-SCALAR swap ENDOF
      raw-byte OF swap negate swap ENDOF
   ;MATCH ;

: SAME-SCALAR ( n n str str -- n n bool )
   {: si:n ti:n s:str t:str :}   \ the cursors past the scalars at si and ti,
                                 \ and whether the two fold alike
   s si FOLDED {: a:n sn:n :}
   t ti FOLDED {: b:n tn:n :}
   sn tn a b = ;

: OPENS-FOLDED ( str str n -- n )
   {: s:str t:str k:n :}   \ the bytes of s that match t's first k letters, or
                           \ all of a shorter t, in any case; 0 for none
   0 0 k 0 ?do
      dup t STR:LEN = IF drop unloop exit THEN
      over s STR:LEN = IF 2drop unloop 0 exit THEN
      s t SAME-SCALAR 0= IF 2drop unloop 0 exit THEN
   loop drop ;

: NAME-WIDTH ( str str -- n )
   {: s:str name:str :}   \ the bytes of s that the name, whole or its first
                          \ three letters, opens it with; 0 for none
   s name name STR:LEN OPENS-FOLDED dup 0 > IF exit THEN drop
   s name DATE-NAME-LEN OPENS-FOLDED ;

: LONGER ( n n n n -- n n )
   {: m:n w:n i:n v:n :}   \ the month and bytes of the longer reading, month m's
                           \ w or month i's v; DATE-UNREAD for two months alike
   v w > IF i v exit THEN
   v w = v 0 > and IF DATE-UNREAD w exit THEN
   m w ;

: OPENING-MONTH ( str str -- n n )
   {: s:str names:str :}   \ the month the text opens with and its name's length
   DATE-UNREAD 0
   DATE-DEC 1+ DATE-JAN ?do
      i  s names i NAME-LINE NAME-WIDTH  LONGER
   loop ;

: PART-WIDTH ( str -- n )   \ the digits a part D or M reads
   1 AFTER 1 LEADING-NUMBER DATE-UNREAD = IF 1 ELSE DATE-PART-LEN THEN ;

: SHORT-YEAR ( str -- n )
   DATE-PART-LEN LEADING-NUMBER dup DATE-UNREAD <> IF DATE-SHORT-CENTURY + THEN ;

\ The day of text s by pattern p and the month names, given the parts read
\ before; a part that does not read leaves DATE-UNREAD, which no day has.
: READ-PARTS ( str str str n n n -- option<n> )
   {: s:str p:str names:str y:n m:n d:n :}
   p STR:LEN 0= IF
      s STR:LEN 0= IF y m d YMD-DAY ELSE OPTION:NONE THEN exit
   THEN
   p s" YYYY" STR:STARTS-WITH? IF
      s DATE-YEAR-LEN AFTER  p DATE-YEAR-LEN AFTER  names
      s DATE-YEAR-LEN LEADING-NUMBER m d RECURSE exit
   THEN
   p s" YY" STR:STARTS-WITH? IF
      s DATE-PART-LEN AFTER  p DATE-PART-LEN AFTER  names
      s SHORT-YEAR m d RECURSE exit
   THEN
   p s" MONTH" STR:STARTS-WITH? IF
      s names OPENING-MONTH {: month:n width:n :}
      s width AFTER  p s" MONTH" STR:LEN AFTER  names
      y month d RECURSE exit
   THEN
   p s" MM" STR:STARTS-WITH? IF
      s DATE-PART-LEN AFTER  p DATE-PART-LEN AFTER  names
      y s DATE-PART-LEN LEADING-NUMBER d RECURSE exit
   THEN
   p s" M" STR:STARTS-WITH? IF
      s PART-WIDTH {: width:n :}
      s width AFTER  p 1 AFTER  names
      y s width LEADING-NUMBER d RECURSE exit
   THEN
   p s" DD" STR:STARTS-WITH? IF
      s DATE-PART-LEN AFTER  p DATE-PART-LEN AFTER  names
      y m s DATE-PART-LEN LEADING-NUMBER RECURSE exit
   THEN
   p s" D" STR:STARTS-WITH? IF
      s PART-WIDTH {: width:n :}
      s width AFTER  p 1 AFTER  names
      y m s width LEADING-NUMBER RECURSE exit
   THEN
   s p 0 1 STR:SLICE STR:STARTS-WITH? 0= IF OPTION:NONE exit THEN
   s 1 AFTER  p 1 AFTER  names y m d RECURSE ;

: NAMES? ( str -- bool )
   {: names:str :}   \ twelve lines, none empty
   names STR:LF STR:COUNT-CHAR DATE-DEC 1- <> IF false exit THEN
   DATE-DEC 1+ DATE-JAN ?do
      names i NAME-LINE STR:LEN 0= IF unloop false exit THEN
   loop true ;
public

\ SOME Unix epoch day of a text by a pattern and the month names.
: PARSE-NAMED ( str str str -- option<n> )
   {: s:str p:str names:str :}
   names NAMES? 0= IF OPTION:NONE exit THEN
   s p names DATE-UNREAD DATE-UNREAD DATE-UNREAD READ-PARTS ;

: PARSE-FORMAT ( str str -- option<n> )   \ SOME Unix epoch day of a text by a pattern
   MONTHS PARSE-NAMED ;

\ The UTC year, month and day of epoch seconds, before 1970 too.
: EPOCH>YMD ( n -- n n n )   DAY-SECOND drop DAYS>YMD ;

;package
