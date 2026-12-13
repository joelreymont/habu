\ date-zone/posix.f - DATE's zone record on macOS and Linux, read from the
\ host's tz database: under the directory TZDIR names when set and non-empty,
\ else /usr/share/zoneinfo. The file is TZif version 2 or later (RFC 8536):
\ the version 1 block is skipped and the 64-bit block read. The record keeps
\ the transitions, each type's UT offset and daylight flag, and the footer's
\ rule. An instant before the first transition has type 0. One at or after
\ the last, or any when there are none, takes its offset from the footer;
\ with an empty footer, the last transition's type, or type 0.
\ Where the footer gives the offset, the standard offset is its std; elsewhere
\ it is that of the latest transition at or before the instant whose type is
\ standard; with none, the first standard type's, else type 0's.
\ The footer is POSIX TZ (IEEE 1003.1 section 8.3) as RFC 8536 section 3.3
\ extends it: `std offset [dst [offset] ,start[/time],end[/time]]`. A name is
\ 3 or more letters, or 3 or more letters, digits, `+` and `-` inside `<>`. An
\ offset `[+|-]h[:mm[:ss]]` counts west of UT, its hours 0 to 24; dst's
\ defaults to an hour east of std's. A rule's day is `Jn` (1 to 365, February
\ 29 never counted), `n` (0 to 365) or `Mm.w.d` (week 5 the last, day 0
\ Sunday); its local time has hours -167 to 167, 02:00 when absent. A dst
\ without rules is rejected.
\ With dst, the latest start or end at or before an instant decides: a start
\ enters dst, its local time under std's offset; an end leaves it, under
\ dst's. They are sought from two years before the instant's UTC year to one
\ after: an event lies within 10 days of its year.
\ HOST-LOOKUP reads TZ from the starting environment. Unset, the zone is the
\ file /etc/localtime, or UTC where no such path exists; empty or `:`, UTC. A
\ leading `:` is dropped; then a value starting with `/` is a zone file's
\ path. A value that names a file in the database is a zone name, and so is
\ one that cannot be a POSIX TZ rule: with no digit, or with a `/` before
\ any `,`; a name is checked and looked up as ZONE does. Any other value is
\ a POSIX TZ string read as a footer is, with no transitions. A value none
\ of these accepts is rejected, where glibc would answer UTC.
\ A zone file the host does not let LOOKUP or HOST-LOOKUP read throws FS's
\ code.
\ COUNTRY-LOOKUP and ZONES-LOOKUP read zone.tab in the same directory: a line
\ holds a code, coordinates and a zone name, tab-separated, and one starting
\ `#` is a comment. A zone.tab the host does not let them read throws FS's
\ code, with a text naming the file.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/be.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f

package DATE

private
ENUM form julian ordinal weekday ;ENUM

\ A footer rule: its day by form, in day (the n of `Jn` or `n`, the d of
\ `Mm.w.d`), month and week, and its local time in seconds.
STRUCTURE shift DERIVE addr
   FIELD form form
   FIELD day n
   FIELD month n
   FIELD week n
   FIELD time n
;STRUCTURE

public

\ ruled: the footer gives the offset past the last transition; the rest is
\ the footer's, UT offsets in seconds.
STRUCTURE zone OPAQUE DERIVE addr
   FIELD times ^VEC:vector<n>           \ transition instants, ascending
   FIELD kinds ^VEC:vector<u8>          \ each transition's type
   FIELD offsets ^VEC:vector<n>         \ each type's UT offset in seconds
   FIELD daylights ^VEC:vector<u8>      \ each type's tt_isdst, 0 standard
   FIELD ruled bool
   FIELD std-offset n
   FIELD daylight bool
   FIELD dst-offset n
   FIELD start ^shift
   FIELD end ^shift
;STRUCTURE

private
ARENA ZONES zone
ARENA SHIFTS shift

\ A TZif header's fields, from its start.
4 constant ZONE-MAGIC-LEN
4 constant ZONE-VERSION-POS
20 constant ZONE-ISUT-POS
24 constant ZONE-ISSTD-POS
28 constant ZONE-LEAP-POS
32 constant ZONE-TIME-POS
36 constant ZONE-TYPE-POS
40 constant ZONE-CHAR-POS
44 constant ZONE-HEADER-LEN
4 constant ZONE-V1-TIME-LEN
8 constant ZONE-TIME-LEN
4 constant ZONE-LEAP-LEN                \ a leap record's correction
6 constant ZONE-TYPE-LEN                \ UT offset i32, DST flag, name index
4 constant ZONE-DST-POS                 \ a type's DST flag
10 constant ZONE-NEWLINE

3 constant ZONE-NAME-MIN
3 constant ZONE-DIGITS-MOST             \ 365, the widest number a footer holds
24 constant ZONE-OFFSET-HOURS
167 constant ZONE-RULE-HOURS
7200 constant ZONE-RULE-TIME
3600 constant ZONE-DST-SHIFT
365 constant ZONE-JULIAN-MAX
60 constant ZONE-MARCH-JULIAN           \ `J60` is March 1
5 constant ZONE-WEEKS                   \ week 5 is a month's last

: SYSTEM-DIR$ ( -- str ) s" /usr/share/zoneinfo" ;

: DIR$ ( -- str )
   s" TZDIR" GETENV drop dup STR:LEN 0= if drop SYSTEM-DIR$ then ;

: REJECT-LONG ( str -- )
   NAME-FOUND s" , whose path is longer than the host allows" REASON:APPEND
   s" pass the zone's IANA name, or set TZDIR to a shorter directory" NAME-FIX ;

\ `for NAME in DIR`: PATH is DIR$, `/`, then NAME, and DIR$ is the same for
\ the whole process.
: FOR-IN ( str -- ) {: path:str :}
   DIR$ STR:LEN {: d:n :}
   s" for " REASON:APPEND
   path d 1+ path STR:LEN d - 1- STR:SLICE REASON:SHOWN REASON:QUOTE
   s"  in " REASON:APPEND path 0 d STR:SLICE REASON:SHOWN REASON:QUOTE ;

: PATH-FOUND ( str str -- ) {: what:str path:str :}
   REASON:OPEN
   REASON:EXPECTED s" a zone file " REASON:APPEND path FOR-IN
   REASON:FOUND what REASON:APPEND
   REASON:FIX
   s" check the name, or set TZDIR to the directory " REASON:APPEND
   s" that holds the time zone database" REASON:APPEND
   E-ZONE REASON:STOP ;

: FIX-STOP ( str -- )
   REASON:FIX REASON:APPEND E-ZONE REASON:STOP ;

: FILE-FIX$ ( -- str )
   s" reinstall the zone file, which is cut short or corrupt" ;

: FILE-FIX ( -- ) FILE-FIX$ FIX-STOP ;

: TZ-FIX$ ( -- str )
   s" set TZ to a zone name, a zone file's path or a POSIX TZ rule" ;

\ A zone file's path that is no database name.
: FILE-FOUND ( str str -- ) {: what:str path:str :}
   REASON:OPEN
   REASON:EXPECTED s" a zone file at " REASON:APPEND path false REASON:QUOTE
   REASON:FOUND what REASON:APPEND TZ-FIX$ FIX-STOP ;

: REJECT-PATH-LONG ( str -- ) {: path:str :}
   REASON:OPEN
   REASON:EXPECTED s" a zone file at " REASON:APPEND
   path REASON:SHOWN REASON:QUOTE
   REASON:FOUND s" a path longer than the host allows" REASON:APPEND
   TZ-FIX$ FIX-STOP ;

\ `byte K of PATH`
: AT-BYTE ( n str -- ) {: at:n path:str :}
   s"  at byte " REASON:APPEND at FMT:INT$ REASON:APPEND
   s"  of " REASON:APPEND path false REASON:QUOTE ;

: REJECT-SHORT ( n n n str -- ) {: want:n at:n got:n path:str :}
   REASON:OPEN
   REASON:EXPECTED want FMT:INT$ REASON:APPEND s"  bytes" REASON:APPEND
   at path AT-BYTE
   REASON:FOUND got FMT:INT$ REASON:APPEND FILE-FIX ;

\ The file holds len bytes from byte at.
: NEED ( str n n str -- ) {: b:str at:n len:n path:str :}
   b STR:LEN at - 0 max {: got:n :}
   got len < if len at got path REJECT-SHORT then ;

: TZDIR-FIX$ ( -- str )
   s" point TZDIR at a database of compiled zone files" ;

: CHECK-MAGIC ( str n str str -- ) {: b:str at:n path:str fix:str :}
   b STR:LEN at - 0 max ZONE-MAGIC-LEN min {: held:n :}
   b STR:DATA at + held >str {: m:str :}
   m s" TZif" STR:= if exit then
   REASON:OPEN
   REASON:EXPECTED s" `TZif`" REASON:APPEND at path AT-BYTE
   REASON:FOUND m false REASON:QUOTE fix FIX-STOP ;

: CHECK-VERSION ( str str -- ) {: b:str path:str :}
   b STR:DATA ZONE-VERSION-POS + c@ 0<> if exit then
   REASON:OPEN
   REASON:EXPECTED s" version 2 or later" REASON:APPEND
   ZONE-VERSION-POS path AT-BYTE
   REASON:FOUND s" version 1" REASON:APPEND
   REASON:FIX s" install a tz database that zic built with 64-bit data"
   REASON:APPEND E-ZONE REASON:STOP ;

\ A count of the header at byte at.
: COUNT@ ( str n n -- u32 ) {: b:str at:n field:n :}
   b STR:DATA at + field + BE:U32@ >U32 ;

\ The bytes of the data block after the header at byte at, with transition
\ instants of len bytes.
: DATA-LEN ( str n n -- n ) {: b:str at:n len:n :}
   b at ZONE-TIME-POS COUNT@ len 1+ *
   b at ZONE-TYPE-POS COUNT@ ZONE-TYPE-LEN * +
   b at ZONE-CHAR-POS COUNT@ +
   b at ZONE-LEAP-POS COUNT@ len ZONE-LEAP-LEN + * +
   b at ZONE-ISSTD-POS COUNT@ +
   b at ZONE-ISUT-POS COUNT@ + ;

: CHECK-TYPES ( str n str -- ) {: b:str at:n path:str :}
   b at ZONE-TYPE-POS COUNT@ 0<> if exit then
   REASON:OPEN
   REASON:EXPECTED s" at least one local time type" REASON:APPEND
   at ZONE-TYPE-POS + path AT-BYTE
   REASON:FOUND s" 0" REASON:APPEND FILE-FIX ;

: REJECT-INDEX ( n n n str -- ) {: types:n at:n got:n path:str :}
   REASON:OPEN
   REASON:EXPECTED s" a type index below " REASON:APPEND
   types FMT:INT$ REASON:APPEND at path AT-BYTE
   REASON:FOUND got FMT:INT$ REASON:APPEND FILE-FIX ;

: NEWLINE-AT ( str n str -- ) {: b:str at:n path:str :}
   at b STR:LEN < if b STR:DATA at + c@ ZONE-NEWLINE = if exit then then
   REASON:OPEN
   REASON:EXPECTED s" a newline" REASON:APPEND at path AT-BYTE
   REASON:FOUND
   at b STR:LEN < if b STR:DATA at + c@ REASON:BYTE
   else s" the end of the file" REASON:APPEND then
   FILE-FIX ;

\ The byte offset of the newline that closes the footer, which opens with
\ the newline at byte at.
: FOOTER-END ( str n str -- n ) {: b:str at:n path:str :}
   b at path NEWLINE-AT
   at 1+ begin
      dup b STR:LEN < if b STR:DATA over + c@ ZONE-NEWLINE <> else false then
   while 1+ repeat {: end:n :}
   b end path NEWLINE-AT
   end ;

\ The offsets in the 64-bit block, its header at byte head.
: TIMES-AT ( n -- n ) ZONE-HEADER-LEN + ;

: KINDS-AT ( str n -- n ) {: b:str head:n :}
   b head ZONE-TIME-POS COUNT@ ZONE-TIME-LEN * head TIMES-AT + ;

: TYPES-AT ( str n -- n ) {: b:str head:n :}
   b head KINDS-AT b head ZONE-TIME-POS COUNT@ + ;

\ Every transition's type index is below the type count.
: CHECK-INDEXES ( str n str -- ) {: b:str head:n path:str :}
   b head KINDS-AT  b head ZONE-TYPE-POS COUNT@ {: at:n types:n :}
   b head ZONE-TIME-POS COUNT@ 0 ?do
      b STR:DATA at + i + c@ {: k:n :}
      k types >= if types at i + k path REJECT-INDEX then
   loop ;

\ Transition i's instant.
: TIME-AT ( str n n -- n ) {: b:str head:n i:n :}
   b STR:DATA head TIMES-AT + i ZONE-TIME-LEN * + BE:U64@ ;

: REJECT-ORDER ( n n n str -- ) {: prev:n at:n got:n path:str :}
   REASON:OPEN
   REASON:EXPECTED s" a transition time later than " REASON:APPEND
   prev FMT:INT$ REASON:APPEND at path AT-BYTE
   REASON:FOUND got FMT:INT$ REASON:APPEND FILE-FIX ;

\ Every transition's instant is later than the one before.
: CHECK-ORDER ( str n str -- ) {: b:str head:n path:str :}
   b head ZONE-TIME-POS COUNT@ {: count:n :}
   count 2 < if exit then
   count 1 ?do
      b head i 1- TIME-AT  b head i TIME-AT {: prev:n t:n :}
      head TIMES-AT i ZONE-TIME-LEN * + {: at:n :}
      t prev <= if prev at t path REJECT-ORDER then
   loop ;

\ The checked file's 64-bit header offset; every rejection is E-ZONE.
: CHECK ( str str str -- n ) {: b:str path:str fix:str :}
   b 0 path fix CHECK-MAGIC
   b 0 ZONE-HEADER-LEN path NEED
   b path CHECK-VERSION
   b 0 ZONE-V1-TIME-LEN DATA-LEN ZONE-HEADER-LEN + {: head:n :}
   b head ZONE-HEADER-LEN path NEED
   b head path FILE-FIX$ CHECK-MAGIC
   b head path CHECK-TYPES
   b head TIMES-AT b head ZONE-TIME-LEN DATA-LEN path NEED
   b head path CHECK-INDEXES
   b head path CHECK-ORDER
   head ;

: TIMES-NEW ( ^ARENA:arena str n -- ^VEC:vector<n> )
   {: arena:^ b:str head:n :}
   b head ZONE-TIME-POS COUNT@ {: count:u32 :}
   arena ARENA:ALLOCATOR count [type] n VEC:NEW {: v:^ :}
   count 0 ?do b head i TIME-AT v i VEC:AT ! loop v ;

: KINDS-NEW ( ^ARENA:arena str n -- ^VEC:vector<u8> )
   {: arena:^ b:str head:n :}
   b head ZONE-TIME-POS COUNT@ {: count:n :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   b STR:DATA b head KINDS-AT + count >str v VEC:APPEND v ;

\ Type i's bytes.
: TYPE-AT ( str n n -- ^u8 ) {: b:str head:n i:n :}
   b STR:DATA b head TYPES-AT + i ZONE-TYPE-LEN * + ;

: OFFSETS-NEW ( ^ARENA:arena str n -- ^VEC:vector<n> )
   {: arena:^ b:str head:n :}
   b head ZONE-TYPE-POS COUNT@ {: count:u32 :}
   arena ARENA:ALLOCATOR count [type] n VEC:NEW {: v:^ :}
   count 0 ?do b head i TYPE-AT BE:S32@ v i VEC:AT ! loop v ;

: DAYLIGHTS-NEW ( ^ARENA:arena str n -- ^VEC:vector<u8> )
   {: arena:^ b:str head:n :}
   b head ZONE-TYPE-POS COUNT@ {: count:u32 :}
   arena ARENA:ALLOCATOR count [type] u8 VEC:NEW {: v:^ :}
   count 0 ?do b head i TYPE-AT ZONE-DST-POS + c@ v i VEC:AT c! loop v ;

\ The footer being read: text is the file up to the footer's closing newline,
\ so next, the byte to read, is an offset in the file. A TZ rule is read as
\ a footer whose text is TZ's value; a rejection calls the text's end ending
\ and states fix.
STRUCTURE reader DERIVE addr
   FIELD text str
   FIELD next n
   FIELD path str
   FIELD ending str
   FIELD fix str
;STRUCTURE

HEAP READERS reader

: ENDED? ( ^reader -- bool ) {: r:^ :}
   r READER-NEXT @ r READER-TEXT @ STR:LEN = ;

\ The next byte, 0 past the end.
: PEEK ( ^reader -- n ) {: r:^ :}
   r ENDED? if 0 exit then
   r READER-TEXT @ STR:DATA r READER-NEXT @ + c@ ;

: ADVANCE ( ^reader -- ) {: r:^ :}
   r READER-NEXT @ 1+ r READER-NEXT ! ;

\ Whether the next byte is c, read when it is.
: TAKE? ( ^reader n -- bool ) {: r:^ c:n :}
   r PEEK c <> if false exit then
   r ADVANCE true ;

: FOUND-AT ( ^reader -- ) {: r:^ :}
   r ENDED? if r READER-ENDING @ REASON:APPEND exit then
   r PEEK REASON:BYTE ;

\ Rejects the next byte; what says what was expected there.
: REJECT-AT ( ^reader str -- ) {: r:^ what:str :}
   REASON:OPEN
   REASON:EXPECTED what REASON:APPEND
   r READER-NEXT @ r READER-PATH @ AT-BYTE
   REASON:FOUND r FOUND-AT r READER-FIX @ FIX-STOP ;

: EXPECT-BYTE ( ^reader n str -- ) {: r:^ c:n what:str :}
   r c TAKE? 0= if r what REJECT-AT then ;

\ The bytes read since byte from.
: SINCE$ ( ^reader n -- str ) {: r:^ from:n :}
   r READER-TEXT @ STR:DATA from + r READER-NEXT @ from - >str ;

: REJECT-RANGE ( ^reader n n n -- ) {: r:^ lo:n hi:n from:n :}
   REASON:OPEN
   REASON:EXPECTED s" a number from " REASON:APPEND lo FMT:INT$ REASON:APPEND
   s"  to " REASON:APPEND hi FMT:INT$ REASON:APPEND
   from r READER-PATH @ AT-BYTE
   REASON:FOUND r from SINCE$ REASON:SHOWN REASON:QUOTE
   r READER-FIX @ FIX-STOP ;

\ The next digits' value, wrapped past a cell.
: DIGITS ( ^reader -- n ) {: r:^ :}
   r PEEK DIGIT? 0= if r s" a digit" REJECT-AT then
   0 begin r PEEK DIGIT? while
      DATE-BASE * r PEEK DATE-ZERO - +  r ADVANCE
   repeat ;

\ The next digits as a number from lo to hi; a longer run than
\ ZONE-DIGITS-MOST may have wrapped.
: NUMBER ( ^reader n n -- n ) {: r:^ lo:n hi:n :}
   r READER-NEXT @ {: from:n :}
   r DIGITS {: v:n :}
   r READER-NEXT @ from - ZONE-DIGITS-MOST >  v lo < or  v hi > or
   if r lo hi from REJECT-RANGE then
   v ;

: SIGN ( ^reader -- n ) {: r:^ :}
   r [char] - TAKE? if -1 exit then
   r [char] + TAKE? drop 1 ;

\ `:mm` or `:ss` in seconds of its unit, 0 when absent.
: PART ( ^reader n -- n ) {: r:^ unit:n :}
   r [char] : TAKE? 0= if 0 exit then
   r 0 DATE-MINUTE-MAX NUMBER unit * ;

\ `[+|-]h[:mm[:ss]]` in seconds, its hours at most hi.
: TZ-TIME ( ^reader n -- n ) {: r:^ hi:n :}
   r SIGN {: sign:n :}
   r 0 hi NUMBER DATE-SECONDS-HOUR *
   r DATE-SECONDS-MINUTE PART +  r 1 PART + sign * ;

: LETTER? ( n -- bool ) {: c:n :}
   c STR:ALNUM? c DIGIT? 0= and ;

: QUOTED? ( n -- bool ) {: c:n :}
   c STR:ALNUM? c [char] + = or c [char] - = or ;

\ Reads ZONE-NAME-MIN or more bytes ok accepts.
: RUN ( ^reader [ n -- bool ] str -- ) {: r:^ ok what:str :}
   r READER-NEXT @ {: from:n :}
   begin r PEEK ok execute while r ADVANCE repeat
   r READER-NEXT @ from - ZONE-NAME-MIN < if r what REJECT-AT then ;

: TZ-NAME ( ^reader -- ) {: r:^ :}
   r [char] < TAKE? if
      r [: QUOTED? ;] s" a letter, digit, `+` or `-`" RUN
      r [char] > s" `>`" EXPECT-BYTE exit
   then
   r [: LETTER? ;] s" a letter" RUN ;

: JULIAN ( ^reader ^shift -- ) {: r:^ s:^ :}
   FORM-JULIAN s SHIFT-FORM !
   r 1 ZONE-JULIAN-MAX NUMBER s SHIFT-DAY ! ;

: ORDINAL ( ^reader ^shift -- ) {: r:^ s:^ :}
   FORM-ORDINAL s SHIFT-FORM !
   r 0 ZONE-JULIAN-MAX NUMBER s SHIFT-DAY ! ;

: WEEKDAY ( ^reader ^shift -- ) {: r:^ s:^ :}
   FORM-WEEKDAY s SHIFT-FORM !
   r DATE-JAN DATE-DEC NUMBER s SHIFT-MONTH !
   r [char] . s" `.`" EXPECT-BYTE
   r 1 ZONE-WEEKS NUMBER s SHIFT-WEEK !
   r [char] . s" `.`" EXPECT-BYTE
   r 0 DATE-WEEK-DAYS 1- NUMBER s SHIFT-DAY ! ;

\ `,` and a rule.
: SHIFT-READ ( ^ARENA:arena ^reader -- ^shift ) {: arena:^ r:^ :}
   r [char] , s" `,`" EXPECT-BYTE
   arena SHIFTS-NEW {: s:^ :}
   r [char] J TAKE? if r s JULIAN else
   r [char] M TAKE? if r s WEEKDAY else r s ORDINAL then then
   r [char] / TAKE? if r ZONE-RULE-HOURS TZ-TIME else ZONE-RULE-TIME then
   s SHIFT-TIME !  s ;

\ dst's name, offset and rules.
: DST-READ ( ^ARENA:arena ^zone ^reader -- ) {: arena:^ z:^ r:^ :}
   r TZ-NAME
   r PEEK [char] , = if z ZONE-STD-OFFSET @ ZONE-DST-SHIFT +
   else r ZONE-OFFSET-HOURS TZ-TIME negate then z ZONE-DST-OFFSET !
   arena r SHIFT-READ z ZONE-START !
   arena r SHIFT-READ z ZONE-END !
   true z ZONE-DAYLIGHT ! ;

: FOOTER-READ ( ^ARENA:arena ^zone ^reader -- ) {: arena:^ z:^ r:^ :}
   r ENDED? if exit then
   r TZ-NAME  r ZONE-OFFSET-HOURS TZ-TIME negate z ZONE-STD-OFFSET !
   true z ZONE-RULED !
   r ENDED? if exit then
   arena z r DST-READ
   r ENDED? 0= if r r READER-ENDING @ REJECT-AT then ;

\ The footer after the data block ending at byte tail.
: READER-NEW ( str n str -- ^reader ) {: b:str tail:n path:str :}
   b tail path FOOTER-END {: end:n :}
   READERS-NEW {: r:^ :}
   b STR:DATA end >str r READER-TEXT !
   tail 1+ r READER-NEXT !  path r READER-PATH !
   s" the end of the footer" r READER-ENDING !  FILE-FIX$ r READER-FIX !  r ;

: RULE-READ ( ^ARENA:arena ^zone ^reader -- ) {: arena:^ z:^ r:^ :}
   [: arena z r FOOTER-READ ;] [: r READERS-RELEASE ;] finally ;

: BUILD ( ^ARENA:arena str str str -- ^zone )
   {: arena:^ b:str path:str fix:str :}
   b path fix CHECK {: head:n :}
   head TIMES-AT b head ZONE-TIME-LEN DATA-LEN + {: tail:n :}
   arena ZONES-NEW {: z:^ :}
   arena b head TIMES-NEW z ZONE-TIMES !
   arena b head KINDS-NEW z ZONE-KINDS !
   arena b head OFFSETS-NEW z ZONE-OFFSETS !
   arena b head DAYLIGHTS-NEW z ZONE-DAYLIGHTS !
   arena z b tail path READER-NEW RULE-READ
   z ;

: LOAD ( ^ARENA:arena str ^VEC:vector<u8> [ str str -- ] str -- ^zone )
   {: arena:^ path:str bytes:^ found fix:str :}
   path FS:DIR? if s" a directory" path found execute then
   path bytes FS:READ-FILE+ 0= if s" none" path found execute then
   arena bytes VEC:BYTES path fix BUILD ;

\ found rejects a path that holds no file, given what it holds; fix says how
\ to reach a zone file when the path holds another file.
: READ ( ^ARENA:arena str [ str str -- ] str -- ^zone )
   {: arena:^ p:str found fix:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: bytes:^ :}
   [: arena p bytes found fix LOAD ;] [: bytes VEC:DELETE ;] finally ;

: PATH! ( ^VEC:vector<u8> str -- ) {: v:^ name:str :}
   DIR$ v VEC:APPEND s" /" v VEC:APPEND name v VEC:APPEND ;

: CHECK-PATH ( str str -- ) {: path:str name:str :}
   path FS:PATHZ? 0= if name REJECT-LONG then ;

\ One halving of [lo, hi), which holds the number of transitions at or before
\ instant t.
: HALVE ( ^VEC:vector<n> n n n -- n n ) {: v:^ t:n lo:n hi:n :}
   lo hi + 2 / {: mid:n :}
   v mid VEC:AT @ t <= if mid 1+ hi else lo mid then ;

: PASSED ( ^zone n -- n ) {: z:^ t:n :}
   z ZONE-TIMES @ {: v:^ :}
   0 v VEC:COUNT begin 2dup < while v t 2swap HALVE repeat drop ;

\ Day j of year y, February 29 never counted.
: JULIAN-DAYS ( n n -- n ) {: y:n j:n :}
   y DATE-JAN 1 YMD>DAYS j + 1-
   y LEAP-YEAR? j ZONE-MARCH-JULIAN >= and if 1+ then ;

\ Weekday d, 0 Sunday, of week w of month m of year y.
: WEEKDAY-DAYS ( n n n n -- n ) {: y:n m:n w:n d:n :}
   y m 1 YMD>DAYS {: first:n :}
   d first DAYS>WEEKDAY - DATE-WEEK-DAYS + DATE-WEEK-DAYS mod first +
   w 1- DATE-WEEK-DAYS * +
   dup first y m MONTH-DAYS + >= if DATE-WEEK-DAYS - then ;

: RULE-DAYS ( ^shift n -- n ) {: s:^ y:n :}
   s SHIFT-DAY @ {: day:n :}
   s SHIFT-FORM @ MATCH form
      julian OF y day JULIAN-DAYS ENDOF
      ordinal OF y DATE-JAN 1 YMD>DAYS day + ENDOF
      weekday OF y s SHIFT-MONTH @ s SHIFT-WEEK @ day WEEKDAY-DAYS ENDOF
   ;MATCH ;

\ The instant rule s names in year y, its local time under UT offset o.
: SHIFT-INSTANT ( ^shift n n -- n ) {: s:^ y:n o:n :}
   s y RULE-DAYS SECONDS-DAY * s SHIFT-TIME @ + o - ;

: START-AT ( ^zone n -- n ) {: z:^ y:n :}
   z ZONE-START @ y z ZONE-STD-OFFSET @ SHIFT-INSTANT ;

: END-AT ( ^zone n -- n ) {: z:^ y:n :}
   z ZONE-END @ y z ZONE-DST-OFFSET @ SHIFT-INSTANT ;

\ The event at instant e, entering dst when on, if at or before t and no
\ earlier than the latest so far; else the latest so far.
: LATER ( n n bool n bool -- n bool ) {: t:n best:n was:bool e:n on:bool :}
   e t <=  e best >= and if e on exit then
   best was ;

: IN-DST? ( ^zone n -- bool ) {: z:^ t:n :}
   t DAY-SECOND drop DAYS>YMD 2drop {: y:n :}
   z y 2 - START-AT true
   y 2 + y 2 - ?do
      {: best:n was:bool :}
      t best was z i START-AT true LATER {: b:n w:bool :}
      t b w z i END-AT false LATER
   loop nip ;

: RULE-OFFSET ( ^zone n -- n ) {: z:^ t:n :}
   z ZONE-DAYLIGHT @ if z t IN-DST? if z ZONE-DST-OFFSET @ exit then then
   z ZONE-STD-OFFSET @ ;

\ Whether the footer answers once k transitions have passed.
: FOOTER? ( ^zone n -- bool ) {: z:^ k:n :}
   z ZONE-RULED @  k z ZONE-TIMES @ VEC:COUNT = and ;

: OFFSET-AT ( ^zone n -- n ) {: z:^ t:n :}
   z t PASSED {: k:n :}
   z k FOOTER? if
      z t RULE-OFFSET exit
   then
   k 0= if 0 else z ZONE-KINDS @ k 1- VEC:AT c@ then
   z ZONE-OFFSETS @ swap VEC:AT @ ;

: STANDARD? ( ^zone n -- bool ) {: z:^ type:n :}
   z ZONE-DAYLIGHTS @ type VEC:AT c@ 0= ;

: FIRST-STANDARD ( ^zone -- n ) {: z:^ :}
   z ZONE-OFFSETS @ VEC:COUNT 0 ?do
      z i STANDARD? if i unloop exit then
   loop 0 ;

\ k is how many transitions lie at or before the instant.
: STANDARD-TYPE ( ^zone n -- n ) {: z:^ k:n :}
   k 0 ?do
      z ZONE-KINDS @ k 1- i - VEC:AT c@ {: type:n :}
      z type STANDARD? if type unloop exit then
   loop z FIRST-STANDARD ;

: STANDARD-AT ( ^zone n -- n ) {: z:^ t:n :}
   z t PASSED {: k:n :}
   z k FOOTER? if
      z ZONE-STD-OFFSET @ exit
   then
   z ZONE-OFFSETS @  z k STANDARD-TYPE VEC:AT @ ;

: LOOKUP ( ^ARENA:arena str -- ^zone ) {: arena:^ name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: path:^ :}
   [: path name PATH! path VEC:BYTES name CHECK-PATH
      arena path VEC:BYTES ['] PATH-FOUND TZDIR-FIX$ READ ;]
   [: path VEC:DELETE ;] finally ;

\ A zone of no transitions whose one type has offset 0.
: BARE ( ^ARENA:arena -- ^zone ) {: arena:^ :}
   arena ZONES-NEW {: z:^ :}
   arena ARENA:ALLOCATOR 0 [type] n VEC:NEW z ZONE-TIMES !
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW z ZONE-KINDS !
   arena ARENA:ALLOCATOR 1 [type] n VEC:NEW {: v:^ :}
   0 v 0 VEC:AT !  v z ZONE-OFFSETS !
   arena ARENA:ALLOCATOR 1 [type] u8 VEC:NEW z ZONE-DAYLIGHTS !  z ;

: TZ-READER ( str n -- ^reader ) {: tz:str from:n :}
   READERS-NEW {: r:^ :}
   tz r READER-TEXT !  from r READER-NEXT !  s" TZ" r READER-PATH !
   s" the end of the rule" r READER-ENDING !  TZ-FIX$ r READER-FIX !  r ;

: RULED ( ^ARENA:arena str n -- ^zone ) {: arena:^ tz:str from:n :}
   arena BARE {: z:^ :}
   arena z tz from TZ-READER RULE-READ  z ;

\ Whether the name names a file in the database.
: LISTED? ( str -- bool ) {: name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: path:^ :}
   [: path name PATH! path VEC:BYTES
      dup FS:PATHZ? if FS:FILE? else drop false then ;]
   [: path VEC:DELETE ;] finally ;

: RULE? ( str -- bool ) {: s:str :}
   s [char] , 0 STR:SPLIT-NEXT 2drop [char] / STR:COUNT-CHAR 0<> if
      false exit
   then
   s STR:LEN 0 ?do s STR:DATA i + c@ DIGIT? if unloop true exit then loop
   false ;

\ TZ's value tz, read from byte from: 1 past a leading `:`, else 0.
: HOST-FORM ( ^ARENA:arena str n -- ^zone ) {: arena:^ tz:str from:n :}
   tz from tz STR:LEN from - STR:SLICE {: v:str :}
   v STR:LEN 0= if arena BARE exit then
   v STR:DATA c@ [char] / = if
      v FS:PATHZ? 0= if v REJECT-PATH-LONG then
      arena v ['] FILE-FOUND TZ-FIX$ READ exit
   then
   v LISTED?  v RULE? 0= or if v CHECK-NAME arena v LOOKUP exit then
   arena tz from RULED ;

: HOST-LOOKUP ( ^ARENA:arena -- ^zone ) {: arena:^ :}
   s" TZ" GETENV {: tz:str set:bool :}
   set 0= if
      s" /etc/localtime" FS:EXISTS? 0= if arena BARE exit then
      arena s" /etc/localtime" ['] FILE-FOUND TZ-FIX$ READ exit
   then
   tz s" :" STR:STARTS-WITH? if arena tz 1 HOST-FORM exit then
   arena tz 0 HOST-FORM ;

9 constant ZONE-FIELD-END               \ a tab ends a zone.tab field

\ zone.tab's path, under DIR$, appended to v.
: TAB-PATH! ( ^VEC:vector<u8> -- ) {: v:^ :}
   DIR$ v VEC:APPEND s" /zone.tab" v VEC:APPEND ;

\ Ends the text with zone.tab's fix and throws code n.
: TAB-FIX ( n -- )
   REASON:FIX s" install the host's tz database, " REASON:APPEND
   s" or set TZDIR to one that holds zone.tab" REASON:APPEND
   REASON:STOP ;

\ Throws E-ZONE: zone.tab at the path holds what.
: TAB-REJECT ( str str -- ) {: what:str path:str :}
   REASON:OPEN
   REASON:EXPECTED s" the zone list " REASON:APPEND
   path false REASON:QUOTE
   REASON:FOUND what REASON:APPEND E-ZONE TAB-FIX ;

\ zone.tab's bytes appended to bytes; a read FS rejects throws FS's code
\ with FS's text, which names the file, and the fix.
: TAB-LOAD ( str ^VEC:vector<u8> -- )
   {: path:str bytes:^ :}
   path FS:DIR? if s" a directory" path TAB-REJECT then
   [: path bytes FS:READ-FILE+ ;] catch {: c:n :}
   c REASON:CAUGHT$ {: why:str :}
   c 0<> if REASON:OPEN why REASON:APPEND c TAB-FIX then
   0= if s" none" path TAB-REJECT then ;

\ zone.tab's bytes appended to bytes.
: TAB! ( ^VEC:vector<u8> -- ) {: bytes:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: path:^ :}
   [: path TAB-PATH! path VEC:BYTES bytes TAB-LOAD ;]
   [: path VEC:DELETE ;] finally ;

\ A line's code and zone name, its first and third fields; empty for a
\ blank line or a comment, which starts with `#`.
: ENTRY ( str -- str str ) {: line:str :}
   line STR:LEN 0= line s" #" STR:STARTS-WITH? or if s" " s" " exit then
   line ZONE-FIELD-END 0 STR:SPLIT-NEXT drop {: code:str next:n :}
   line ZONE-FIELD-END next STR:SPLIT-NEXT drop nip {: after:n :}
   line ZONE-FIELD-END after STR:SPLIT-NEXT 2drop code swap ;

\ The code of the line in tab that lists the zone, empty when none does.
: COUNTRY-IN ( str str -- str ) {: tab:str name:str :}
   0 begin tab ZONE-NEWLINE rot STR:SPLIT-NEXT while
      swap ENTRY name STR:= if nip exit then drop
   repeat 2drop s" " ;

\ Pushes the line's zone, copied into the arena, when it lists it under want.
: KEEP-ZONE ( str ^ARENA:arena ^VEC:vector<str> str -- )
   {: line:str arena:^ v:^ want:str :}
   line ENTRY {: code:str zone:str :}
   zone STR:LEN 0= code want STR:= 0= or if exit then
   zone arena ARENA:COPY v VEC:PUSH ! ;

: COUNTRY-LOOKUP ( ^ARENA:arena str -- str ) {: arena:^ name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: bytes:^ :}
   [: bytes TAB! bytes VEC:BYTES name COUNTRY-IN arena ARENA:COPY ;]
   [: bytes VEC:DELETE ;] finally ;

: ZONES-LOOKUP ( ^ARENA:arena str -- ^VEC:vector<str> )
   {: arena:^ code:str :}
   arena ARENA:ALLOCATOR 0 [type] str VEC:NEW {: v:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: bytes:^ :}
   [: bytes TAB!
      bytes VEC:BYTES ZONE-NEWLINE
      [: arena v code KEEP-ZONE ;] STR:EACH-SPLIT ;]
   [: bytes VEC:DELETE ;] finally
   v ;

;package
