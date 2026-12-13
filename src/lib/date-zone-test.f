\ date-zone-test.f - DATE:ZONE, DATE:HOST-ZONE, DATE:LOCAL>EPOCH,
\ DATE:LOCAL>EPOCH-ONCE, DATE:EPOCH>LOCAL, DATE:STANDARD-OFFSET,
\ DATE:ZONE-COUNTRY and DATE:COUNTRY-ZONES in child engines: GETENV reads
\ the environment a process started with, so the TZDIR and TZ a case needs
\ are set when its child starts. One child reads test/fixtures/zoneinfo,
\ one reads it by a long path, another the host's database with TZDIR
\ unset, and one per form of TZ answers HOST-ZONE beside ZONE. A child
\ prints a line per case, a local time's answer, an instant's local time, a
\ standard offset, a zone's country, a country's zones, or a rejection's
\ code and text, and its output is compared whole.

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/codegen.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/time.f

package DATE-ZONE-TEST
private

CODEGEN:BUFFER PROG
CODEGEN:BUFFER WANT
CODEGEN:BUFFER SAVED

: P+ ( str -- )  PROG CODEGEN:APPEND-STRING ;
: P-LINE ( -- )  10 PROG CODEGEN:APPEND-BYTE ;
: P# ( n -- )  PROG CODEGEN:APPEND-DECIMAL s"  " P+ ;
: L+ ( str -- )  P+ P-LINE ;
: W+ ( str -- )  WANT CODEGEN:APPEND-STRING ;
: W-LINE ( -- )  10 WANT CODEGEN:APPEND-BYTE ;

\ The child's words: AT prints a zone's answer for a local time, OCCURS-AT
\ that answer's occurs alone, LOCAL-AT the local time of a UTC instant, STD its
\ standard offset, HOST-AT that local time at HOST-ZONE, REJECTS the code and
\ REASON text ZONE throws for a name, HOST-REJECTS those HOST-ZONE throws,
\ COUNTRY a zone's country, ZONES a country's zones, HAS whether those hold
\ a zone, and TAB-REJECTS the code and text ZONE-COUNTRY throws.
: PRELUDE ( -- )
   PROG CODEGEN:RESET  WANT CODEGEN:RESET
   s" require src/lib/string.f" L+
   s" require src/lib/vector.f" L+
   s" require src/lib/date.f" L+
   s" require src/lib/date-zone.f" L+
   s" require src/lib/arena.f" L+
   s" require src/lib/reason.f" L+
   s" create UTC DATE:TIME-LEN allot" L+
   s" : UTC. ( n -- )" L+
   s"    space UTC DATE:TIME-LEN DATE:FORMAT-EPOCH-UTC type ;" L+
   s" : OCCURS$ ( DATE:occurs -- str ) MATCH DATE:occurs" L+
   S\"    once OF s\" once\" ENDOF twice OF s\" twice\" ENDOF" L+
   S\"    never OF s\" never\" ENDOF ;MATCH ;" L+
   s" : AT ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:LOCAL>EPOCH" L+
   s"    {: first:n second:n o:DATE:occurs :}" L+
   s"    name type space o OCCURS$ type first UTC. second UTC. cr" L+
   s"    a ARENA:RELEASE ;" L+
   s" : OCCURS-AT ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:LOCAL>EPOCH" L+
   s"    nip nip {: o:DATE:occurs :}" L+
   s"    name type space o OCCURS$ type cr a ARENA:RELEASE ;" L+
   s" : ONCE-AT ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:LOCAL>EPOCH-ONCE" L+
   s"    name type space MATCH option" L+
   S\"       some OF s\" some\" type UTC. ENDOF none OF s\" none\" type ENDOF" L+
   s"    ;MATCH cr a ARENA:RELEASE ;" L+
   s" : LOCAL-AT ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:EPOCH>LOCAL" L+
   S\"    name type s\"  local\" type UTC. cr a ARENA:RELEASE ;" L+
   s" : STD ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:STANDARD-OFFSET" L+
   S\"    name type s\"  standard \" type FMT:INT$ type cr" L+
   s"    a ARENA:RELEASE ;" L+
   s" : HOST-AT ( n n n n n -- ) {: y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a DATE:HOST-ZONE DATE:EPOCH>LOCAL" L+
   S\"    s\" host local\" type UTC. cr a ARENA:RELEASE ;" L+
   s" : REJECTS ( str -- ) {: name:str :}" L+
   s"    ARENA:NEW {: a:^ :}" L+
   s"    [: a name DATE:ZONE drop ;] catch {: code:n :}" L+
   s"    code REASON:TEXT$ {: why:str :}" L+
   S\"    name type s\" : \" type code ERROR:NAME$ type" L+
   S\"    s\" : \" type why type cr a ARENA:RELEASE ;" L+
   s" : HOST-REJECTS ( -- )" L+
   s"    ARENA:NEW {: a:^ :}" L+
   s"    [: a DATE:HOST-ZONE drop ;] catch {: code:n :}" L+
   s"    code REASON:TEXT$ {: why:str :}" L+
   S\"    s\" host: \" type code ERROR:NAME$ type" L+
   S\"    s\" : \" type why type cr a ARENA:RELEASE ;" L+
   s" : COUNTRY ( str -- ) {: name:str :}" L+
   S\"    ARENA:NEW {: a:^ :} name type s\"  country \" type" L+
   s"    a name DATE:ZONE-COUNTRY type cr a ARENA:RELEASE ;" L+
   s" : ZONES ( str -- ) {: code:str :}" L+
   s"    ARENA:NEW {: a:^ :} a code DATE:COUNTRY-ZONES {: v:^ :}" L+
   S\"    code type s\"  zones\" type" L+
   s"    v VEC:COUNT 0 ?do space v i VEC:AT @ type loop" L+
   s"    cr a ARENA:RELEASE ;" L+
   s" : HAS ( str str -- ) {: code:str name:str :}" L+
   s"    ARENA:NEW {: a:^ :} a code DATE:COUNTRY-ZONES {: v:^ :}" L+
   s"    false v VEC:COUNT 0 ?do v i VEC:AT @ name STR:= or loop" L+
   S\"    code type s\"  has \" type name type space" L+
   S\"    if s\" yes\" else s\" no\" then type cr a ARENA:RELEASE ;" L+
   s" : TAB-REJECTS ( str -- ) {: name:str :}" L+
   s"    ARENA:NEW {: a:^ :}" L+
   s"    [: a name DATE:ZONE-COUNTRY drop ;] catch {: code:n :}" L+
   s"    code REASON:TEXT$ {: why:str :}" L+
   S\"    name type s\" : \" type code ERROR:NAME$ type" L+
   S\"    s\" : \" type why type cr a ARENA:RELEASE ;" L+ ;

\ A local time at a zone, and the answer the child must print.
: LOCAL ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" AT" P+ P-LINE
   name W+ s"  " W+ want W+ W-LINE ;

\ A local time at a zone, and the occurs alone the child must print.
: OCCURS ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" OCCURS-AT" P+ P-LINE
   name W+ s"  " W+ want W+ W-LINE ;

\ A local time at a zone, and the instant it holds once, or none, the child
\ must print.
: ONCE ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" ONCE-AT" P+ P-LINE
   name W+ s"  " W+ want W+ W-LINE ;

\ A UTC instant at a zone, and the local time the child must print for it.
: INSTANT ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" LOCAL-AT" P+ P-LINE
   name W+ s"  local " W+ want W+ W-LINE ;

\ A UTC instant at a zone, and the standard offset the child must print for it.
: STANDARD ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" STD" P+ P-LINE
   name W+ s"  standard " W+ want W+ W-LINE ;

\ A zone, and the country the child must print for it.
: COUNTRY ( str str -- ) {: name:str want:str :}
   S\" s\" " P+ name P+ S\" \" COUNTRY" P+ P-LINE
   name W+ s"  country " W+ want W+ W-LINE ;

\ A country, and the zones the child must print for it, in order.
: ZONES ( str str -- ) {: code:str want:str :}
   S\" s\" " P+ code P+ S\" \" ZONES" P+ P-LINE
   code W+ s"  zones " W+ want W+ W-LINE ;

\ A country and a zone, and whether the child must find the zone among the
\ country's.
: HAS ( str str str -- ) {: code:str name:str want:str :}
   S\" s\" " P+ code P+ S\" \" s\" " P+ name P+ S\" \" HAS" P+ P-LINE
   code W+ s"  has " W+ name W+ s"  " W+ want W+ W-LINE ;

\ A name ZONE rejects; the REASON text it must state follows, ended by W-LINE.
: REJECTS ( str -- ) {: name:str :}
   S\" s\" " P+ name P+ S\" \" REJECTS" P+ P-LINE
   name W+ s" : E-ZONE: " W+ ;

\ The expected part of a missing zone file's text, for NAME in the fixtures.
: FOR-IN ( str -- )
   s" expected a zone file for `" W+ W+
   s" ` in `test/fixtures/zoneinfo`" W+ ;

\ The fixture file's path, quoted.
: AT-PATH ( str -- )
   s" `test/fixtures/zoneinfo/" W+ W+ s" `" W+ ;

: SOUGHT ( -- )
   s" expected a name inside the time zone database, found " W+ ;

: MISSING ( -- )
   s" ; check the name, or set TZDIR to the directory " W+
   s" that holds the time zone database" W+ W-LINE ;

: CORRUPT ( -- )
   s" ; reinstall the zone file, which is cut short or corrupt" W+
   W-LINE ;

: RESULT-CODE ( result<n,n> -- n )
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;

: COMPARE ( CMD:command -- CMD:command )
   PROG CODEGEN:CONTENTS CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-RC RESULT-CODE
   {: rc:n :}
   CMD:ERR$ s" " T$=
   rc 0 T=
   CMD:OUT$ WANT CODEGEN:CONTENTS T$= ;

: ANSWERS ( -- )
   s" Europe/Berlin" 2026 3 29 2 30
   s" never 2026-03-29T01:30:00Z 2026-03-29T00:30:00Z" LOCAL
   s" Europe/Berlin" 2026 10 25 2 30
   s" twice 2026-10-25T00:30:00Z 2026-10-25T01:30:00Z" LOCAL
   s" Europe/Berlin" 2026 7 1 12 0
   s" once 2026-07-01T10:00:00Z 2026-07-01T10:00:00Z" LOCAL
   s" Europe/Berlin" 2026 1 15 12 0
   s" once 2026-01-15T11:00:00Z 2026-01-15T11:00:00Z" LOCAL
   s" America/New_York" 2026 11 1 1 30
   s" twice 2026-11-01T05:30:00Z 2026-11-01T06:30:00Z" LOCAL
   s" Asia/Kolkata" 2026 6 1 12 0
   s" once 2026-06-01T06:30:00Z 2026-06-01T06:30:00Z" LOCAL
   s" Australia/Lord_Howe" 2026 10 4 2 15
   s" never 2026-10-03T15:45:00Z 2026-10-03T15:15:00Z" LOCAL
   s" Etc/UTC" 2026 6 1 12 0
   s" once 2026-06-01T12:00:00Z 2026-06-01T12:00:00Z" LOCAL
   s" Europe/Berlin" 2040 3 25 2 30
   s" never 2040-03-25T01:30:00Z 2040-03-25T00:30:00Z" LOCAL
   s" Europe/Berlin" 2040 10 28 2 30
   s" twice 2040-10-28T00:30:00Z 2040-10-28T01:30:00Z" LOCAL
   s" Europe/Berlin" 2026 3 29 2 30 s" none" ONCE
   s" Europe/Berlin" 2026 10 25 2 30 s" none" ONCE
   s" Europe/Berlin" 2026 7 1 12 0 s" some 2026-07-01T10:00:00Z" ONCE
   s" Europe/Berlin" 2026 1 15 11 0 s" 2026-01-15T12:00:00Z" INSTANT
   s" Europe/Berlin" 2026 3 29 0 59 s" 2026-03-29T01:59:00Z" INSTANT
   s" Europe/Berlin" 2026 3 29 1 0 s" 2026-03-29T03:00:00Z" INSTANT
   s" Europe/Berlin" 2026 10 25 0 30 s" 2026-10-25T02:30:00Z" INSTANT
   s" Europe/Berlin" 2026 10 25 1 30 s" 2026-10-25T02:30:00Z" INSTANT
   s" Australia/Lord_Howe" 2026 10 3 15 45 s" 2026-10-04T02:45:00Z" INSTANT
   s" Slim/Sydney" 2040 7 1 2 0 s" 2040-07-01T12:00:00Z" INSTANT
   s" Slim/Tehran" 2026 6 1 7 30 s" 2026-06-01T12:00:00Z" INSTANT
   s" Europe/Berlin" 0 1 1 0 30 s" never" OCCURS
   s" Europe/Berlin" 0 1 1 1 0 s" once" OCCURS
   s" America/New_York" 9999 12 31 23 30 s" never" OCCURS
   s" America/New_York" 9999 12 31 18 0 s" once" OCCURS ;

\ Slim/ holds what `zic -b slim` builds from slim.zi: no transition
\ after 2008, so each answer here comes from the footer's rule.
: SLIM-BERLIN ( -- )
   s" Slim/Berlin" 2026 3 29 2 30
   s" never 2026-03-29T01:30:00Z 2026-03-29T00:30:00Z" LOCAL
   s" Slim/Berlin" 2026 10 25 2 30
   s" twice 2026-10-25T00:30:00Z 2026-10-25T01:30:00Z" LOCAL
   s" Slim/Berlin" 2026 7 1 12 0
   s" once 2026-07-01T10:00:00Z 2026-07-01T10:00:00Z" LOCAL
   s" Slim/Berlin" 2040 3 25 2 30
   s" never 2040-03-25T01:30:00Z 2040-03-25T00:30:00Z" LOCAL
   s" Slim/Berlin" 2040 10 28 2 30
   s" twice 2040-10-28T00:30:00Z 2040-10-28T01:30:00Z" LOCAL
   s" Slim/Berlin" 2040 1 15 12 0
   s" once 2040-01-15T11:00:00Z 2040-01-15T11:00:00Z" LOCAL ;

: SLIM-SYDNEY ( -- )
   s" Slim/Sydney" 2026 4 5 2 30
   s" twice 2026-04-04T15:30:00Z 2026-04-04T16:30:00Z" LOCAL
   s" Slim/Sydney" 2026 10 4 2 30
   s" never 2026-10-03T16:30:00Z 2026-10-03T15:30:00Z" LOCAL
   s" Slim/Sydney" 2026 1 15 12 0
   s" once 2026-01-15T01:00:00Z 2026-01-15T01:00:00Z" LOCAL
   s" Slim/Sydney" 2040 4 1 2 30
   s" twice 2040-03-31T15:30:00Z 2040-03-31T16:30:00Z" LOCAL
   s" Slim/Sydney" 2040 10 7 2 30
   s" never 2040-10-06T16:30:00Z 2040-10-06T15:30:00Z" LOCAL
   s" Slim/Sydney" 2040 7 1 12 0
   s" once 2040-07-01T02:00:00Z 2040-07-01T02:00:00Z" LOCAL ;

\ `<+0330>-3:30<+0430>,J80/24,J264/24`: in leap 2040, J80 is still March 21.
: SLIM-TEHRAN ( -- )
   s" Slim/Tehran" 2040 3 22 0 30
   s" never 2040-03-21T21:00:00Z 2040-03-21T20:00:00Z" LOCAL
   s" Slim/Tehran" 2026 9 21 23 30
   s" twice 2026-09-21T19:00:00Z 2026-09-21T20:00:00Z" LOCAL
   s" Slim/Tehran" 2026 6 1 12 0
   s" once 2026-06-01T07:30:00Z 2026-06-01T07:30:00Z" LOCAL ;

\ Each zone's standard offset, the expected values Python's zoneinfo gives as
\ utcoffset minus dst: in daylight time, from the footer, and in Monrovia's
\ standard time of -0:44:30, an offset that is not whole minutes.
: STANDARDS ( -- )
   s" America/New_York" 2026 7 1 12 0 s" -18000" STANDARD
   s" Australia/Lord_Howe" 2026 12 1 0 0 s" 37800" STANDARD
   s" Slim/Sydney" 2040 1 1 0 0 s" 36000" STANDARD
   s" Africa/Monrovia" 1971 6 1 12 0 s" -2670" STANDARD ;

5000 constant LONG-LEN                  \ past the longest path FS spells
32 constant QUOTED-LEN                  \ the bytes a cut quote shows

: AS ( n -- )  0 ?do s" a" W+ loop ;

\ A name of LONG-LEN `a`s, built in the child.
: LONG-REJECTION ( -- )
   s" create LONG " P+ LONG-LEN P# s" allot" L+
   s" : LONG$ ( -- str ) " P+ LONG-LEN P#
   s" 0 ?do [char] a LONG i + c! loop LONG " P+ LONG-LEN P# s" >str ;" L+
   s" LONG$ REJECTS" L+
   LONG-LEN AS s" : E-ZONE: " W+ SOUGHT s" `" W+ QUOTED-LEN AS
   s" ...`, whose path is longer than the host allows; " W+
   s" pass the zone's IANA name, " W+
   s" or set TZDIR to a shorter directory" W+ W-LINE ;

: NAME-REJECTIONS ( -- )
   s" " REJECTS
   s" expected a time zone name such as `Europe/Berlin`, " W+
   s" found an empty name; pass the zone's IANA name" W+ W-LINE
   s" /etc/localtime" REJECTS
   SOUGHT s" `/etc/localtime`, which starts with `/`; " W+
   s" drop the leading `/`" W+ W-LINE
   s" Europe/../Etc/UTC" REJECTS
   SOUGHT s" `Europe/../Etc/UTC`, which holds a `..` segment; " W+
   s" name the zone without `..`" W+ W-LINE
   s" Europe Berlin" REJECTS
   s" expected ASCII letters, digits, `_`, `+`, `-` or `/` " W+
   s" in a zone name, found byte $20 at offset 6 of " W+
   s" `Europe Berlin`; spell the zone's IANA name, " W+
   s" such as `America/New_York`" W+ W-LINE
   LONG-REJECTION ;

: PATH-REJECTIONS ( -- )
   s" Europe/Nowhere" REJECTS
   s" Europe/Nowhere" FOR-IN s" , found none" W+ MISSING
   s" Europe" REJECTS
   s" Europe" FOR-IN s" , found a directory" W+ MISSING
   s" Europe/Berlin/x" REJECTS
   s" Europe/Berlin/x" FOR-IN s" , found none" W+ MISSING ;

\ Bad/ holds corrupted copies: Short is Europe/Berlin cut in its 64-bit
\ block; Version1, Types and Footer are Etc/UTC with version byte 0, a type
\ count of 0 and no closing newline; Index is Asia/Kolkata with a transition's
\ type index set to its type count; Rule is Slim/Sydney with start month 13;
\ Order is Asia/Kolkata with its fourth and fifth transitions swapped.
: FILE-REJECTIONS ( -- )
   s" Bad/Magic" REJECTS
   s" expected `TZif` at byte 0 of " W+ s" Bad/Magic" AT-PATH
   s" , found `this`; point TZDIR at a database of " W+
   s" compiled zone files" W+ W-LINE
   s" Bad/Version1" REJECTS
   s" expected version 2 or later at byte 4 of " W+
   s" Bad/Version1" AT-PATH
   s" , found version 1; install a tz database that zic " W+
   s" built with 64-bit data" W+ W-LINE
   s" Bad/Short" REJECTS
   s" expected 1377 bytes at byte 893 of " W+ s" Bad/Short" AT-PATH
   s" , found 307" W+ CORRUPT
   s" Bad/Index" REJECTS
   s" expected a type index below 5 at byte 218 of " W+
   s" Bad/Index" AT-PATH s" , found 5" W+ CORRUPT
   s" Bad/Types" REJECTS
   s" expected at least one local time type at byte 90 of " W+
   s" Bad/Types" AT-PATH s" , found 0" W+ CORRUPT
   s" Bad/Footer" REJECTS
   s" expected a newline at byte 113 of " W+ s" Bad/Footer" AT-PATH
   s" , found the end of the file" W+ CORRUPT
   s" Bad/Rule" REJECTS
   s" expected a number from 1 to 12 at byte 129 of " W+
   s" Bad/Rule" AT-PATH s" , found `13`" W+ CORRUPT
   s" Bad/Order" REJECTS
   s" expected a transition time later than -872058600 " W+
   s" at byte 192 of " W+
   s" Bad/Order" AT-PATH s" , found -891581400" W+ CORRUPT ;

\ What zone.tab and ICU answer alike: Etc/UTC is no country's, Kolkata is
\ India's, and French Guiana is GF's alone.
: TAB-SHARED ( -- )
   s" Europe/Paris" s" FR" COUNTRY
   s" Asia/Kolkata" s" IN" COUNTRY
   s" Etc/UTC" s" " COUNTRY
   s" FR" s" Europe/Paris" s" yes" HAS
   s" FR" s" America/Cayenne" s" no" HAS ;

\ The host's zone.tab lists no backward link, and lists Spain's zones in
\ its own order.
: TAB-ANSWERS ( -- )
   TAB-SHARED
   s" Europe/Kiev" s" " COUNTRY
   s" ES" s" Europe/Madrid Africa/Ceuta Atlantic/Canary" ZONES ;

: FIXTURES ( CMD:command -- CMD:command )
   s" TZDIR" s" test/fixtures/zoneinfo" CMD:ENV+
   PRELUDE ANSWERS SLIM-BERLIN SLIM-SYDNEY SLIM-TEHRAN STANDARDS
   NAME-REJECTIONS PATH-REJECTIONS FILE-REJECTIONS
   s" the fixture database answers each local time and rejection" T-LABEL
   COMPARE ;

\ The fixture database, which holds no zone.tab, named by a path longer
\ than QUOTED-LEN: the rejection names zone.tab's path whole.
: TAB-LONG ( CMD:command -- CMD:command )
   s" TZDIR" s" test/fixtures/zoneinfo/../zoneinfo/../zoneinfo" CMD:ENV+
   PRELUDE
   S\" s\" Europe/Paris\" TAB-REJECTS" L+
   s" Europe/Paris: E-ZONE: expected the zone list " W+
   s" `test/fixtures/zoneinfo/../zoneinfo/../zoneinfo/zone.tab`, " W+
   s" found none; install the host's tz database, " W+
   s" or set TZDIR to one that holds zone.tab" W+ W-LINE
   s" with TZDIR a long path, the zone.tab rejection names it whole" T-LABEL
   COMPARE ;

: HOST ( CMD:command -- CMD:command )
   s" TZDIR" CMD:UNSETENV
   PRELUDE
   s" Europe/Berlin" 2026 7 1 12 0
   s" once 2026-07-01T10:00:00Z 2026-07-01T10:00:00Z" LOCAL
   HB-TARGET-WINDOWS? if TAB-SHARED else TAB-ANSWERS then
   s" with TZDIR unset, the host's database answers" T-LABEL
   COMPARE ;

\ HOST-ZONE's local time for a UTC instant, without its answer.
: P-HOST ( n n n n n -- ) {: y:n m:n d:n h:n mi:n :}
   y P# m P# d P# h P# mi P# s" HOST-AT" P+ P-LINE ;

\ HOST-ZONE's and ZONE's local times at noon UTC on a winter and a summer day,
\ which must both be winter's and summer's.
: SEASONS ( str str str -- ) {: name:str winter:str summer:str :}
   2026 1 15 12 0 P-HOST  s" host local " W+ winter W+ W-LINE
   name 2026 1 15 12 0 winter INSTANT
   2026 7 1 12 0 P-HOST  s" host local " W+ summer W+ W-LINE
   name 2026 7 1 12 0 summer INSTANT ;

\ Lord Howe's half-hour shift is no other zone's, so a HOST-ZONE that ignores
\ TZ fails these.
: LORD-HOWE ( -- )
   s" Australia/Lord_Howe" s" 2026-01-15T23:00:00Z" s" 2026-07-01T22:30:00Z"
   SEASONS ;

\ A child whose TZ is tz, with the fixture database; it answers as Lord Howe.
: AS-LORD-HOWE ( CMD:command str -- CMD:command ) {: tz:str :}
   s" TZDIR" s" test/fixtures/zoneinfo" CMD:ENV+  s" TZ" tz CMD:ENV+
   PRELUDE LORD-HOWE COMPARE ;

: TZ-EMPTY ( CMD:command -- CMD:command )
   s" TZ" s" " CMD:ENV+
   PRELUDE
   s" Etc/UTC" s" 2026-01-15T12:00:00Z" s" 2026-07-01T12:00:00Z" SEASONS
   s" with TZ empty, HOST-ZONE answers UTC" T-LABEL
   COMPARE ;

: TZ-COLON ( CMD:command -- CMD:command )
   s" with TZ `:Australia/Lord_Howe`, HOST-ZONE answers as ZONE" T-LABEL
   s" :Australia/Lord_Howe" AS-LORD-HOWE ;

create REAL-BUF FS:PATHZ-CAP allot

: TZ-PATH ( CMD:command -- CMD:command )
   s" test/fixtures/zoneinfo/Australia/Lord_Howe" FS:>PATHZ
   REAL-BUF FS:PATHZ-CAP SPAN:MAKE realpath {: u:n :}
   s" a fixture's path resolves" T-LABEL  u 0 > TTRUE
   s" with TZ a zone file's path, HOST-ZONE answers as ZONE" T-LABEL
   REAL-BUF u >str AS-LORD-HOWE ;

: TZ-NAME ( CMD:command -- CMD:command )
   s" with TZ `Australia/Lord_Howe`, HOST-ZONE answers as ZONE" T-LABEL
   s" Australia/Lord_Howe" AS-LORD-HOWE ;

\ Lord Howe's rule.
: TZ-RULE ( CMD:command -- CMD:command )
   s" with TZ a POSIX rule, HOST-ZONE answers by the rule" T-LABEL
   s" <+1030>-10:30<+11>-11,M10.1.0,M4.1.0" AS-LORD-HOWE ;

: TZ-REJECTED ( CMD:command -- CMD:command )
   s" TZ" s" :CET-1CEST," CMD:ENV+
   PRELUDE s" HOST-REJECTS" L+
   s" host: E-ZONE: expected a digit at byte 11 of `TZ`, " W+
   s" found the end of the rule; " W+
   s" set TZ to a zone name, a zone file's path or a POSIX TZ rule" W+ W-LINE
   s" with TZ a broken POSIX rule, HOST-ZONE rejects it" T-LABEL
   COMPARE ;

\ The program of TZ-UNSET, whose output becomes SAVED.
: TZ-LOCALTIME ( CMD:command -- CMD:command )
   s" TZ" s" /etc/localtime" CMD:ENV+
   PRELUDE 2026 1 15 12 0 P-HOST 2026 7 1 12 0 P-HOST
   PROG CODEGEN:CONTENTS CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-RC RESULT-CODE
   {: rc:n :}
   s" with TZ `/etc/localtime`, HOST-ZONE answers" T-LABEL
   CMD:ERR$ s" " T$=  rc 0 T=
   SAVED CODEGEN:RESET  CMD:OUT$ SAVED CODEGEN:APPEND-STRING ;

: TZ-UNSET ( CMD:command -- CMD:command )
   s" TZ" CMD:UNSETENV
   PRELUDE 2026 1 15 12 0 P-HOST 2026 7 1 12 0 P-HOST
   SAVED CODEGEN:CONTENTS W+
   s" with TZ unset, HOST-ZONE answers as `/etc/localtime`" T-LABEL
   COMPARE ;

: TZ-CASES ( -- )
   [: TZ-EMPTY ;] CMD:WITH-COMMAND
   [: TZ-COLON ;] CMD:WITH-COMMAND
   [: TZ-PATH ;] CMD:WITH-COMMAND
   [: TZ-NAME ;] CMD:WITH-COMMAND
   [: TZ-RULE ;] CMD:WITH-COMMAND
   [: TZ-REJECTED ;] CMD:WITH-COMMAND
   [: TZ-LOCALTIME ;] CMD:WITH-COMMAND
   [: TZ-UNSET ;] CMD:WITH-COMMAND ;

public

\ Windows' zones come from ICU, which reads neither TZif files nor TZ: only
\ HOST runs there.
: MAIN ( -- )
   HB-TARGET-WINDOWS? 0= if
      [: FIXTURES ;] CMD:WITH-COMMAND  [: TAB-LONG ;] CMD:WITH-COMMAND
   then
   [: HOST ;] CMD:WITH-COMMAND
   HB-TARGET-WINDOWS? 0= if TZ-CASES then
   T-LABEL-CLEAR
   T-REPORT ;

;package

DATE-ZONE-TEST:MAIN
