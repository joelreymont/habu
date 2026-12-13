\ date-zone.f - local time at an IANA zone, in `package DATE`.
\ ZONE accepts a name that is non-empty, does not start with `/`, holds no
\ `..` segment and spells only ASCII letters, digits, `_`, `+`, `-` and `/`;
\ the host's form looks it up. The form is date-zone/posix.f on macOS and
\ Linux and date-zone/windows.f on Windows; it is included, not required, so
\ a file that requires this one may name its `zone`.
\ LOCAL>EPOCH takes n, the local date and time counted as if UTC. Let o1 be the
\ offset in effect at instant n - 86400 and o2 at n + 86400; each o whose
\ instant n - o lies in EPOCH-MIN..EPOCH-MAX, the seconds FORMAT-EPOCH-UTC
\ writes, and has offset o is a reading. Two distinct readings are `twice`,
\ the earlier first; one is `once`, given twice; none is `never`, n - o1 then
\ n - o2. Transitions closer than two days apart are outside this rule.
\ LOCAL>EPOCH-ONCE answers the instant where the zone holds n once, none where
\ it holds it twice or never.
\ EPOCH>LOCAL answers instant n's local date and time counted as if UTC: n
\ plus the offset in effect at n. STANDARD-OFFSET answers the standard,
\ non-daylight, UT offset in seconds in effect at instant n.
\ HOST-ZONE answers the host's own time zone, read as the form's header states.
\ ZONE-COUNTRY and COUNTRY-ZONES answer which country the tz database's
\ zone.tab lists a zone under and which zones it lists under a country; the
\ Windows form answers them from ICU, as its header states.
\ STORAGE CLASS. CALLER-OWNED: what ZONE, HOST-ZONE, ZONE-COUNTRY and
\ COUNTRY-ZONES answer lives in the caller's arena, and they free their
\ scratch on every path; no module state. PROCESS-WIDE: the Windows form's
\ FUNCTION: bindings; its per-call ICU cells live in MEM:WITH-BYTES scopes.

HB-TARGET-MACOS? HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/date.f

package DATE

private
: NAME-FOUND ( str -- )
   REASON:OPEN
   REASON:EXPECTED s" a name inside the time zone database" REASON:APPEND
   REASON:FOUND REASON:SHOWN REASON:QUOTE ;

: NAME-FIX ( str -- )
   REASON:FIX REASON:APPEND E-ZONE REASON:STOP ;

: REJECT-EMPTY ( -- )
   REASON:OPEN
   REASON:EXPECTED
   s" a time zone name such as `Europe/Berlin`" REASON:APPEND
   REASON:FOUND s" an empty name" REASON:APPEND
   s" pass the zone's IANA name" NAME-FIX ;

: REJECT-ROOTED ( str -- )
   NAME-FOUND s" , which starts with `/`" REASON:APPEND
   s" drop the leading `/`" NAME-FIX ;

: REJECT-UP ( str -- )
   NAME-FOUND s" , which holds a `..` segment" REASON:APPEND
   s" name the zone without `..`" NAME-FIX ;

: REJECT-BYTE ( str n -- ) {: s:str at:n :}
   REASON:OPEN
   REASON:EXPECTED
   s" ASCII letters, digits, `_`, `+`, `-` or `/` in a zone name" REASON:APPEND
   s STR:DATA at + c@ at REASON:FOUND-BYTE
   s"  of " REASON:APPEND s REASON:SHOWN REASON:QUOTE
   s" spell the zone's IANA name, such as `America/New_York`" NAME-FIX ;

: NAME-BYTE? ( n -- bool ) {: c:n :}
   c STR:ALNUM?  c [char] _ = or  c [char] + = or
   c [char] - = or  c [char] / = or ;

\ Whether a `..` segment starts at byte i.
: UP-AT? ( str n -- bool ) {: s:str i:n :}
   s STR:DATA {: a:^ :}
   i 0= if true else a i + 1- c@ [char] / = then
   i 2 + s STR:LEN <= and 0= if false exit then
   a i + c@ [char] . =  a i + 1+ c@ [char] . = and
   i 2 + s STR:LEN = if exit then
   a i + 2 + c@ [char] / = and ;

: UP? ( str -- bool ) {: s:str :}
   s STR:LEN 0 ?do s i UP-AT? if unloop true exit then loop false ;

: CHECK-BYTES ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ NAME-BYTE? 0= if s i REJECT-BYTE then
   loop ;

: CHECK-NAME ( str -- ) {: s:str :}
   s STR:LEN 0= if REJECT-EMPTY then
   s STR:DATA c@ [char] / = if s REJECT-ROOTED then
   s UP? if s REJECT-UP then
   s CHECK-BYTES ;

;package

HB-TARGET-WINDOWS? [if] include src/lib/date-zone/windows.f [then]
HB-TARGET-WINDOWS? 0= [if] include src/lib/date-zone/posix.f [then]

package DATE

private
: READING? ( ^zone n n -- bool ) {: z:^ t:n o:n :}
   t o - {: i:n :}
   i EPOCH-MIN < i EPOCH-MAX > or if false exit then
   z i OFFSET-AT o = ;

public
ENUM occurs DERIVE eq once twice never ;ENUM

: ZONE ( ^ARENA:arena str -- ^zone ) {: arena:^ name:str :}
   name CHECK-NAME arena name LOOKUP ;

: HOST-ZONE ( ^ARENA:arena -- ^zone ) HOST-LOOKUP ;

\ The ISO 3166 alpha-2 code zone.tab lists the named zone under, in the
\ arena; empty when it lists no such name, a backward link included.
: ZONE-COUNTRY ( ^ARENA:arena str -- str ) {: arena:^ name:str :}
   name CHECK-NAME arena name COUNTRY-LOOKUP ;

\ The zone names zone.tab lists under the code, in its order, in the arena;
\ empty for a code it lists none under.
: COUNTRY-ZONES ( ^ARENA:arena str -- ^VEC:vector<str> ) ZONES-LOOKUP ;

: LOCAL>EPOCH ( n ^zone -- n n occurs ) {: t:n z:^ :}
   z t SECONDS-DAY - OFFSET-AT {: o1:n :}
   z t SECONDS-DAY + OFFSET-AT {: o2:n :}
   z t o1 READING? {: r1:bool :}
   z t o2 READING? {: r2:bool :}
   t o1 - t o2 - {: a:n b:n :}
   r1 r2 and o1 o2 <> and if a b min a b max DATE-OCCURS:TWICE exit then
   r1 if a a DATE-OCCURS:ONCE exit then
   r2 if b b DATE-OCCURS:ONCE exit then
   a b DATE-OCCURS:NEVER ;

: LOCAL>EPOCH-ONCE ( n ^zone -- option<n> )
   LOCAL>EPOCH {: one:n two:n o:occurs :}
   o DATE-OCCURS:ONCE DATE-OCCURS:EQ 0= if OPTION:NONE exit then
   one OPTION:SOME ;

: EPOCH>LOCAL ( n ^zone -- n ) {: t:n z:^ :}
   z t OFFSET-AT t + ;

: STANDARD-OFFSET ( n ^zone -- n ) {: t:n z:^ :}
   z t STANDARD-AT ;

;package
