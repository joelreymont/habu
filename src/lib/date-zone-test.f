\ date-zone-test.f - DATE:ZONE, DATE:LOCAL>EPOCH and DATE:EPOCH>LOCAL in
\ child engines: GETENV
\ reads the environment a process started with, so the TZDIR a case needs is
\ set when its child starts. One child reads test/fixtures/zoneinfo, the other
\ the host's database with TZDIR unset. A child prints a line per case, a
\ local time's answer, an instant's local time or a rejection's code and text,
\ and its output is compared whole.

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/codegen.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/adt/result.f

package DATE-ZONE-TEST
private

CODEGEN:BUFFER PROG
CODEGEN:BUFFER WANT

: P+ ( str -- )  PROG CODEGEN:APPEND-STRING ;
: P-LINE ( -- )  10 PROG CODEGEN:APPEND-BYTE ;
: P# ( n -- )  PROG CODEGEN:APPEND-DECIMAL s"  " P+ ;
: L+ ( str -- )  P+ P-LINE ;
: W+ ( str -- )  WANT CODEGEN:APPEND-STRING ;
: W-LINE ( -- )  10 WANT CODEGEN:APPEND-BYTE ;

\ The child's words: AT prints a zone's answer for a local time, LOCAL-AT the
\ local time of a UTC instant, REJECTS the code and REASON text ZONE throws
\ for a name.
: PRELUDE ( -- )
   PROG CODEGEN:RESET  WANT CODEGEN:RESET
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
   s" : LOCAL-AT ( str n n n n n -- ) {: name:str y:n m:n d:n h:n mi:n :}" L+
   s"    y m d DATE:YMD>DAYS DATE:SECONDS-DAY * h 3600 * + mi 60 * +" L+
   s"    ARENA:NEW {: a:^ :} a name DATE:ZONE DATE:EPOCH>LOCAL" L+
   S\"    name type s\"  local\" type UTC. cr a ARENA:RELEASE ;" L+
   s" : REJECTS ( str -- ) {: name:str :}" L+
   s"    ARENA:NEW {: a:^ :}" L+
   s"    [: a name DATE:ZONE drop ;] catch {: code:n :}" L+
   s"    code REASON:TEXT$ {: why:str :}" L+
   S\"    name type s\" : \" type code ERROR:NAME$ type" L+
   S\"    s\" : \" type why type cr a ARENA:RELEASE ;" P+ P-LINE ;

\ A local time at a zone, and the answer the child must print.
: LOCAL ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" AT" P+ P-LINE
   name W+ s"  " W+ want W+ W-LINE ;

\ A UTC instant at a zone, and the local time the child must print for it.
: INSTANT ( str n n n n n str -- )
   {: name:str y:n m:n d:n h:n mi:n want:str :}
   S\" s\" " P+ name P+ S\" \" " P+
   y P# m P# d P# h P# mi P# s" LOCAL-AT" P+ P-LINE
   name W+ s"  local " W+ want W+ W-LINE ;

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
   ENGINE-CANDIDATE:PATH$ PROCESS:WAIT-FOREVER CMD:RUN-RC RESULT-CODE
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
   s" Europe/Berlin" 2026 1 15 11 0 s" 2026-01-15T12:00:00Z" INSTANT
   s" Europe/Berlin" 2026 3 29 0 59 s" 2026-03-29T01:59:00Z" INSTANT
   s" Europe/Berlin" 2026 3 29 1 0 s" 2026-03-29T03:00:00Z" INSTANT
   s" Europe/Berlin" 2026 10 25 0 30 s" 2026-10-25T02:30:00Z" INSTANT
   s" Europe/Berlin" 2026 10 25 1 30 s" 2026-10-25T02:30:00Z" INSTANT
   s" Australia/Lord_Howe" 2026 10 3 15 45 s" 2026-10-04T02:45:00Z" INSTANT
   s" Slim/Sydney" 2040 7 1 2 0 s" 2040-07-01T12:00:00Z" INSTANT
   s" Slim/Tehran" 2026 6 1 7 30 s" 2026-06-01T12:00:00Z" INSTANT ;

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

: FIXTURES ( CMD:command -- CMD:command )
   s" TZDIR" s" test/fixtures/zoneinfo" CMD:ENV+
   PRELUDE ANSWERS SLIM-BERLIN SLIM-SYDNEY SLIM-TEHRAN
   NAME-REJECTIONS PATH-REJECTIONS FILE-REJECTIONS
   s" the fixture database answers each local time and rejection" T-LABEL
   COMPARE ;

: HOST ( CMD:command -- CMD:command )
   s" TZDIR" CMD:UNSETENV
   PRELUDE
   s" Europe/Berlin" 2026 7 1 12 0
   s" once 2026-07-01T10:00:00Z 2026-07-01T10:00:00Z" LOCAL
   s" with TZDIR unset, the host's database answers" T-LABEL
   COMPARE ;

public

: MAIN ( -- )
   [: FIXTURES ;] CMD:WITH-COMMAND
   [: HOST ;] CMD:WITH-COMMAND
   T-LABEL-CLEAR
   T-REPORT ;

;package

DATE-ZONE-TEST:MAIN
