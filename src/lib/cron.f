\ cron.f - crontab(5) schedules in UTC, in `package CRON`. PARSE reads a
\ schedule's five fields; NEXT answers the first minute after an instant that
\ a schedule names.
\ CONTRACT. A schedule is five fields separated by spaces or tabs, blanks
\ allowed before and after them: minute 0-59, hour 0-23, day of month 1-31,
\ month 1-12 or jan-dec, and day of week 0-7 or sun-sat, 0 and 7 both Sunday.
\ A name is three letters in any case and stands wherever a value of its
\ field does, never as a step. A field is a comma list of items; an item is
\ `*`, a value or a range `a-b` with a <= b, each optionally followed by `/n`
\ with n >= 1: `*/n` and `a-b/n` step from the range's start, `a/n` from a
\ through the field's maximum. There is no seconds field, no @-macro, no `?`, `L`, `W` or `#` and
\ no time zone: every instant is UTC.
\ crontab's day rule: a day field is restricted when its text does not start
\ with `*`. When both day fields are restricted a day matches when either
\ field matches it; otherwise it matches when both do.
\ PARSE throws E-SCHEDULE for any other text, its REASON text naming the field
\ at fault and quoting the offending text, or quoting the whole text when the
\ count of fields is wrong, and for a schedule that names no day that exists,
\ as `0 0 30 2 *` does. Every month and day
\ of the Gregorian calendar falls on each weekday within its 400-year cycle,
\ so a schedule PARSE accepts names a minute in every 400 years and NEXT
\ always answers; Feb 29 on one weekday recurs up to 40 years apart. NEXT
\ takes a schedule PARSE answered, never zero-filled storage, and an instant
\ from DATE:EPOCH-MIN through DATE:EPOCH-MAX.
\ NEXT steps through the months the schedule names and the days in them,
\ never minute by minute.
\ STORAGE CLASS. CALLER-OWNED: a schedule is a six-cell value that holds no
\ memory to free; the module keeps no state.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/date.f

package CRON
public
-10160 constant E-FIRST
-10169 constant E-LAST
-10160 s" a crontab schedule that is not five valid fields, or that names no day that exists"
   ERROR:CODE E-SCHEDULE

\ Bit k of a field's cell is set when the field names k, day of week's 7
\ folded into 0; either is set when both day fields are restricted.
STRUCTURE schedule OPAQUE
   FIELD minutes n
   FIELD hours n
   FIELD days n
   FIELD months n
   FIELD weekdays n
   FIELD either bool
;STRUCTURE

private

\ The fields, in the order a schedule writes them.
0 constant MINUTE
1 constant HOUR
2 constant MONTH-DAY
3 constant MONTH
4 constant WEEKDAY
5 constant FIELDS

60 constant SECONDS-MINUTE
60 constant MINUTES-HOUR
24 constant HOURS-DAY
31 constant DAYS-MOST
12 constant MONTHS-YEAR
7 constant WEEK-DAYS                    \ also day of week's largest value
3 constant NAME-LEN
1000 constant NUMBER-CAP                \ above every field's largest value
2000 constant LEAP-YEAR                 \ its February has a 29th

: MINUTES ( schedule -- n )   SCHEDULE-UNMAKE {: mi h d mo w e :} mi ;
: HOURS ( schedule -- n )     SCHEDULE-UNMAKE {: mi h d mo w e :} h ;
: DAYS ( schedule -- n )      SCHEDULE-UNMAKE {: mi h d mo w e :} d ;
: MONTHS ( schedule -- n )    SCHEDULE-UNMAKE {: mi h d mo w e :} mo ;
: WEEKDAYS ( schedule -- n )  SCHEDULE-UNMAKE {: mi h d mo w e :} w ;
: EITHER ( schedule -- bool ) SCHEDULE-UNMAKE {: mi h d mo w e :} e ;

: BIT? ( n n -- bool )
   {: bits:n k:n :}
   bits k rshift 1 and 0<> ;

: FIELD$ ( n -- str )
   {: f:n :}
   f MINUTE = if s" minute" exit then
   f HOUR = if s" hour" exit then
   f MONTH-DAY = if s" day of month" exit then
   f MONTH = if s" month" exit then
   s" day of week" ;

: LO ( n -- n )
   {: f:n :}
   f MONTH-DAY = f MONTH = or if 1 else 0 then ;

: HI ( n -- n )
   {: f:n :}
   f MINUTE = if MINUTES-HOUR 1- exit then
   f HOUR = if HOURS-DAY 1- exit then
   f MONTH-DAY = if DAYS-MOST exit then
   f MONTH = if MONTHS-YEAR exit then
   WEEK-DAYS ;

\ The field's names, NAME-LEN letters each, the first naming its least value.
: NAMES$ ( n -- str )
   {: f:n :}
   f MONTH = if s" janfebmaraprmayjunjulaugsepoctnovdec" exit then
   f WEEKDAY = if s" sunmontuewedthufrisat" exit then
   NULL$ ;

\ --- Refusals ---

: OPEN-FIELD ( n -- )
   REASON:OPEN  FIELD$ REASON:APPEND  s" : " REASON:APPEND
   REASON:EXPECTED ;

: FOUND ( str -- )
   REASON:FOUND  REASON:SHOWN REASON:QUOTE ;

\ Appends the field's first and last names, when it has names.
: NAMED ( n -- )
   {: f:n :}
   f NAMES$ {: names:str :}
   names STR:LEN 0= if exit then
   s"  or a name from " REASON:APPEND
   names 0 NAME-LEN STR:SLICE REASON:APPEND  s"  to " REASON:APPEND
   names  names STR:LEN NAME-LEN -  NAME-LEN STR:SLICE REASON:APPEND ;

: REJECT-VALUE ( n str -- )
   {: f:n item:str :}
   f OPEN-FIELD  s" a number from " REASON:APPEND
   f LO FMT:INT$ REASON:APPEND  s"  to " REASON:APPEND
   f HI FMT:INT$ REASON:APPEND  f NAMED
   item FOUND  E-SCHEDULE REASON:STOP ;

: REJECT-STEP ( n str -- )
   {: f:n item:str :}
   f OPEN-FIELD  s" a step of 1 or more after `/`" REASON:APPEND
   item FOUND  E-SCHEDULE REASON:STOP ;

: REJECT-RANGE ( n str -- )
   {: f:n item:str :}
   f OPEN-FIELD  s" a range whose start is at most its end" REASON:APPEND
   item FOUND  E-SCHEDULE REASON:STOP ;

: REJECT-EMPTY ( n str -- )
   {: f:n text:str :}
   f OPEN-FIELD  s" an item before and after each comma" REASON:APPEND
   text FOUND  E-SCHEDULE REASON:STOP ;

: REJECT-COUNT ( str n -- )
   {: s:str k:n :}
   REASON:OPEN  REASON:EXPECTED
   s" five fields: minute, hour, day of month, month and day of week"
   REASON:APPEND
   REASON:FOUND  k FMT:INT$ REASON:APPEND  s"  in " REASON:APPEND
   s REASON:SHOWN REASON:QUOTE  E-SCHEDULE REASON:STOP ;

\ The day of month field's text first, then the month field's.
: REJECT-NO-DAY ( str str -- )
   {: days:str months:str :}
   MONTH-DAY OPEN-FIELD  s" a day that a month of " REASON:APPEND
   months REASON:SHOWN REASON:QUOTE  s"  has" REASON:APPEND
   days FOUND  E-SCHEDULE REASON:STOP ;

\ --- Text ---

: BLANK? ( n -- bool )
   dup STR:SPACE = swap STR:TAB = or ;

: SKIP-BLANKS ( str n -- n )
   {: s:str at:n :}
   at begin dup s STR:LEN < while
      dup s STR:DATA + c@ BLANK? 0= if exit then
      1+
   repeat ;

: SKIP-WORD ( str n -- n )
   {: s:str at:n :}
   at begin dup s STR:LEN < while
      dup s STR:DATA + c@ BLANK? if exit then
      1+
   repeat ;

: FIELD-COUNT ( str -- n )
   {: s:str :}
   0 0 begin
      {: k:n at:n :}
      s at SKIP-BLANKS {: from:n :}
      from s STR:LEN = if k exit then
      k 1+  s from SKIP-WORD
   again ;

\ Field k, counted from 0, of a text FIELD-COUNT counts more than k in.
: FIELD-TEXT ( str n -- str )
   {: s:str k:n :}
   0 k 0 ?do {: at:n :} s  s at SKIP-BLANKS  SKIP-WORD loop
   {: at:n :}
   s at SKIP-BLANKS {: from:n :}
   s from  s from SKIP-WORD from -  STR:SLICE ;

\ The first offset at or after from that holds byte c, the length when none.
: INDEX ( str n n -- n )
   {: s:str c:n from:n :}
   from begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

: HEAD ( str n -- str )
   {: s:str k:n :}
   s STR:DATA k >str ;

\ The bytes after offset k, which is inside the text.
: AFTER ( str n -- str )
   {: s:str k:n :}
   s k 1+  s STR:LEN k - 1-  STR:SLICE ;

\ The digits' value, NUMBER-CAP for any larger.
: NUMBER ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do
      STR:BASE *  s STR:DATA i + c@ STR:DIGIT-VALUE +  NUMBER-CAP min
   loop ;

\ The index among the names of the name the text spells in any case, else -1.
: NAME-INDEX ( str str -- n )
   {: s:str names:str :}
   s STR:LEN NAME-LEN <> if -1 exit then
   names STR:LEN NAME-LEN / 0 ?do
      s  names i NAME-LEN * NAME-LEN STR:SLICE  STR:=CI
      if i unloop exit then
   loop -1 ;

\ --- Fields ---

\ The value the text names in the field, else -1.
: VALUE-OF ( str n -- n )
   {: s:str f:n :}
   s STR:DIGITS? if
      s NUMBER {: v:n :}
      v f LO >= v f HI <= and if v else -1 then exit
   then
   s f NAMES$ NAME-INDEX {: k:n :}
   k 0 < if -1 exit then
   k f LO + ;

\ The value the text names in the field; the item holding it is quoted when
\ it names none.
: READ-VALUE ( str n str -- n )
   {: s:str f:n item:str :}
   s f VALUE-OF {: v:n :}
   v 0 < if f item REJECT-VALUE then
   v ;

: STEP? ( str -- bool )
   {: s:str :}
   s STR:DIGITS? if s NUMBER 0 > exit then
   false ;

: READ-STEP ( str n str -- n )
   {: s:str f:n item:str :}
   s STEP? 0= if f item REJECT-STEP then
   s NUMBER ;

\ The least and largest value the item's text before any `/` names; a lone
\ value stepped runs through the field's largest.
: BOUNDS ( str n str bool -- n n )
   {: base:str f:n item:str stepped:bool :}
   base s" *" STR:= if f LO f HI exit then
   base [char] - 0 INDEX {: dash:n :}
   dash base STR:LEN = if
      base f item READ-VALUE {: a:n :}
      a  stepped if f HI else a then exit
   then
   base dash HEAD f item READ-VALUE {: a:n :}
   base dash AFTER f item READ-VALUE {: b:n :}
   a b > if f item REJECT-RANGE then
   a b ;

\ Bits lo, lo + step and on, through hi.
: SPAN-BITS ( n n n -- n )
   {: lo:n hi:n step:n :}
   0 hi 1+ lo ?do 1 i lshift or step +loop ;

: ITEM ( str n -- n )
   {: item:str f:n :}
   item [char] / 0 INDEX {: slash:n :}
   slash item STR:LEN < {: stepped:bool :}
   stepped if item slash AFTER f item READ-STEP else 1 then {: step:n :}
   item slash HEAD f item stepped BOUNDS step SPAN-BITS ;

: FIELD-BITS ( str n -- n )
   {: s:str f:n :}
   0 0 begin
      {: bits:n from:n :}
      s [char] , from INDEX {: end:n :}
      s from end from - STR:SLICE {: item:str :}
      item STR:LEN 0= if f s REJECT-EMPTY then
      bits item f ITEM or
      end s STR:LEN = if exit then
      end 1+
   again ;

: BITS ( str n -- n )
   {: s:str f:n :}
   s f FIELD-TEXT f FIELD-BITS ;

: FOLD ( n -- n )   \ day of week's 7 into 0
   {: bits:n :}
   bits WEEK-DAYS BIT? if bits 1 or else bits then
   1 WEEK-DAYS lshift invert and ;

: RESTRICTED? ( str -- bool )
   {: s:str :}
   s STR:DATA c@ [char] * <> ;

\ Whether a month the schedule names has a day its day of month names.
: SOME-DAY? ( schedule -- bool )
   {: sc:schedule :}
   MONTHS-YEAR 1+ 1 ?do
      sc MONTHS i BIT? if
         sc DAYS  1 LEAP-YEAR i DATE:MONTH-DAYS 1+ lshift 1-  and
         0<> if true unloop exit then
      then
   loop false ;

: CHECK-DAYS ( schedule str -- )
   {: sc:schedule s:str :}
   sc EITHER if exit then
   sc SOME-DAY? if exit then
   s MONTH-DAY FIELD-TEXT  s MONTH FIELD-TEXT  REJECT-NO-DAY ;

\ --- Matching ---

: FLOOR-MOD ( n n -- n )   \ b above 0
   {: a:n b:n :}
   a b mod dup 0 < if b + then ;

: FLOOR/ ( n n -- n )   \ b above 0
   {: a:n b:n :}
   a  a b FLOOR-MOD -  b / ;

: FIRST-MINUTE-BIT ( n n -- n bool )
   {: bits:n from:n :}
   MINUTES-HOUR from ?do
      bits i BIT? if i true unloop exit then
   loop 0 false ;

\ The first minute of the day at or after minute from that the schedule's
\ hours and minutes name.
: FIRST-MINUTE ( schedule n -- n bool )
   {: sc:schedule from:n :}
   from MINUTES-HOUR / {: h0:n :}
   sc HOURS h0 BIT? if
      sc MINUTES  from MINUTES-HOUR mod  FIRST-MINUTE-BIT
      if h0 MINUTES-HOUR * + true exit then drop
   then
   HOURS-DAY h0 1+ ?do
      sc HOURS i BIT? if
         sc MINUTES 0 FIRST-MINUTE-BIT drop
         i MINUTES-HOUR * + true unloop exit
      then
   loop 0 false ;

\ Whether the schedule's day fields name the day, by crontab's day rule.
: DAY? ( schedule n n n -- bool )
   {: sc:schedule y:n m:n d:n :}
   sc DAYS d BIT?
   y m d DATE:YMD>DAYS DATE:DAYS>WEEKDAY WEEK-DAYS mod {: wd:n :}
   sc WEEKDAYS wd BIT?
   sc EITHER if or else and then ;

\ The epoch second of the first minute the schedule names on the day y m d,
\ at or after minute from of the day, and whether there is one.
: ON-DAY ( schedule n n n n -- n bool )
   {: sc:schedule y:n m:n d:n from:n :}
   sc y m d DAY? 0= if 0 false exit then
   sc from FIRST-MINUTE {: at:n found:bool :}
   y m d DATE:YMD>DAYS DATE:SECONDS-DAY *  at SECONDS-MINUTE * +  found ;

\ The same for the first such minute in month m of year y, from minute from
\ of day first on.
: IN-MONTH ( schedule n n n n -- n bool )
   {: sc:schedule y:n m:n first:n from:n :}
   sc MONTHS m BIT? 0= if 0 false exit then
   y m DATE:MONTH-DAYS 1+ first ?do
      sc y m i  i first = if from else 0 then  ON-DAY
      if true unloop exit then drop
   loop 0 false ;

\ The same for month k, counted as year * 12 + month - 1, from its start.
: FROM-MONTH ( schedule n -- n bool )
   {: sc:schedule k:n :}
   sc  k MONTHS-YEAR FLOOR/  k MONTHS-YEAR FLOOR-MOD 1+  1 0 IN-MONTH ;

public

\ Reads a schedule of five crontab fields as the CONTRACT states; throws
\ E-SCHEDULE for a text it does not accept.
: PARSE ( str -- schedule )
   {: s:str :}
   s FIELD-COUNT {: k:n :}
   k FIELDS <> if s k REJECT-COUNT then
   s MINUTE BITS  s HOUR BITS  s MONTH-DAY BITS  s MONTH BITS
   s WEEKDAY BITS FOLD
   s MONTH-DAY FIELD-TEXT RESTRICTED?  s WEEKDAY FIELD-TEXT RESTRICTED?  and
   SCHEDULE-MAKE {: sc:schedule :}
   sc s CHECK-DAYS
   sc ;

\ The first whole minute strictly after epoch second n that the schedule
\ names, in epoch seconds, UTC.
: NEXT ( schedule n -- n )
   {: sc:schedule t:n :}
   t SECONDS-MINUTE FLOOR/ 1+ SECONDS-MINUTE * {: start:n :}
   start DATE:SECONDS-DAY FLOOR/ {: day:n :}
   start day DATE:SECONDS-DAY * - SECONDS-MINUTE / {: from:n :}
   day DATE:DAYS>YMD {: y:n m:n d:n :}
   sc y m d from IN-MONTH if exit then drop
   y MONTHS-YEAR * m 1- + begin
      1+ {: k:n :}
      sc k FROM-MONTH if exit then drop
      k
   again ;

;package
