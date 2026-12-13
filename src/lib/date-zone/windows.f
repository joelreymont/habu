\ date-zone/windows.f - DATE's zone record on Windows, asked of ICU in
\ icu.dll. LOOKUP accepts exactly the names in ICU's list of system zone IDs
\ and keeps the name as UTF-16. OFFSET-AT opens a Gregorian calendar on that
\ ID, sets the instant and answers ZONE_OFFSET plus DST_OFFSET; STANDARD-AT
\ answers ZONE_OFFSET alone. No transition is copied out of ICU. Each ICU
\ sequence is checked once at its end: ICU calls return at once on a failed
\ status, and a status above 0 throws E-ZONE-ICU. The zone data ships with
\ Windows and may be older than a Linux host's tzdata: a zone whose rules
\ changed since answers the older rules, and ICU's list holds legacy names,
\ such as Asia/Calcutta, that have no TZif file.
\ ICU takes an instant as a double of milliseconds, exact to 2^53 ms. Past
\ that, EXACT moves the instant back by whole 400-year Gregorian cycles: past
\ its last transition ICU's offset repeats with that cycle. An instant before
\ the first transition answers the zone's first offset however it rounds.
\ HOST-LOOKUP looks up the ID of ICU's default zone, which follows Windows'
\ time zone setting.
\ COUNTRY-LOOKUP and ZONES-LOOKUP answer from ICU's canonical location
\ zones, in ICU's order, where the POSIX form reads zone.tab: a zone's
\ country is that of ICU's canonical ID for the name
\ (ucal_getCanonicalTimeZoneID), so an alias such as Asia/Kolkata or
\ US/Eastern answers its region, and a country's zones carry ICU's names,
\ such as Asia/Calcutta and Europe/Kiev.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/memory.f
require src/lib/le.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/arena.f
require src/lib/reason.f

package DATE

private

LIBRARY icu.dll

\ UErrorCode, the enums and int32_t are i32; a status is in and out.
FUNCTION: ICU-ZONES ucal_openTimeZoneIDEnumeration ( i32 nullable<u8> nullable<u8> ^u8 -- ^u8 )
   READ-ONLY
;FUNCTION
FUNCTION: ICU-NEXT uenum_next ( ^u8 ^u8 ^u8 -- nullable<u8> ) READ-ONLY ;FUNCTION
FUNCTION: ICU-ZONES-CLOSE uenum_close ( ^u8 -- ) READ-ONLY ;FUNCTION
FUNCTION: ICU-OPEN ucal_open ( ^u8 i32 nullable<u8> i32 ^u8 -- ^u8 ) READ-ONLY ;FUNCTION
FUNCTION: ICU-MILLIS! ucal_setMillis ( ^u8 r ^u8 -- ) READ-ONLY ;FUNCTION
FUNCTION: ICU-FIELD ucal_get ( ^u8 i32 ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: ICU-CLOSE ucal_close ( ^u8 -- ) READ-ONLY ;FUNCTION
FUNCTION: ICU-ERROR$ u_errorName ( i32 -- ^u8 ) READ-ONLY ;FUNCTION
FUNCTION: ICU-DEFAULT ucal_getDefaultTimeZone ( nullable<u8> i32 ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: ICU-REGIONS uregion_getAvailable ( i32 ^u8 -- ^u8 )
   READ-ONLY
;FUNCTION
FUNCTION: ICU-CANONICAL ucal_getCanonicalTimeZoneID ( ^u8 i32 ^u8 i32 nullable<u8> ^u8 -- i32 )
   READ-ONLY
;FUNCTION

0 constant ZONE-TYPE-ANY
2 constant ZONE-TYPE-LOCATION          \ UCAL_ZONE_TYPE_CANONICAL_LOCATION
1 constant ZONE-TERRITORY              \ URGN_TERRITORY
1 constant ZONE-GREGORIAN
15 constant ZONE-OFFSET-FIELD          \ ms
16 constant ZONE-DST-FIELD             \ ms
4 constant ZONE-STATUS-LEN
4 constant ZONE-LENGTH-AT              \ an ID's length, after the status
8 constant ZONE-CELLS-LEN
15 constant ZONE-OVERFLOW              \ U_BUFFER_OVERFLOW_ERROR
1 constant ZONE-UNKNOWN                \ U_ILLEGAL_ARGUMENT_ERROR
128 constant ZONE-ID-UNITS             \ ICU's bound on a zone ID
\ 2^53 ms in whole seconds.
9007199254740 constant ZONE-EXACT-SECONDS
DATE-DAYS-ERA SECONDS-DAY * constant ZONE-ERA-SECONDS

public

STRUCTURE zone OPAQUE DERIVE addr
   FIELD id ^VEC:vector<u8>             \ the name's UTF-16LE units
;STRUCTURE

private
ARENA ZONES zone

: REJECT-ICU ( n str -- ) {: status:n calls:str :}
   REASON:OPEN
   REASON:EXPECTED calls REASON:APPEND s"  to succeed" REASON:APPEND
   REASON:FOUND status ICU-ERROR$ dup ZLEN >str REASON:APPEND
   s"  (" REASON:APPEND status FMT:INT$ REASON:APPEND s" )" REASON:APPEND
   REASON:FIX s" free memory, or repair Windows' icu.dll" REASON:APPEND
   E-ZONE-ICU REASON:STOP ;

: STATUS-CHECK ( ^u8 str -- ) {: cells:^ calls:str :}
   cells LE:S32@ {: status:n :}
   status 0 > if status calls REJECT-ICU then ;

: REJECT-UNKNOWN ( str -- )
   NAME-FOUND s" , which ICU's list of zones does not hold" REASON:APPEND
   s" check the name; a zone newer than this Windows' ICU data needs a Windows update"
   NAME-FIX ;

: NEXT-ID ( ^u8 ^u8 -- nullable<u8> ) {: en:^ cells:^ :}
   en cells ZONE-LENGTH-AT + cells ICU-NEXT ;

\ Whether the next ID is name, and whether the enumeration had one.
: NEXT-IS? ( ^u8 str ^u8 -- bool bool ) {: en:^ name:str cells:^ :}
   en cells NEXT-ID MATCH nullable
      none OF false false ENDOF
      some OF cells ZONE-LENGTH-AT + LE:S32@ >str name STR:= true ENDOF
   ;MATCH ;

: LISTED? ( ^u8 str ^u8 -- bool ) {: en:^ name:str cells:^ :}
   begin en name cells NEXT-IS? while
      if true exit then
   repeat ;

: SCAN ( ^u8 str -- bool ) {: cells:^ name:str :}
   0 cells LE:U32!
   ZONE-TYPE-ANY NULLABLE:NONE NULLABLE:NONE cells ICU-ZONES {: en:^ :}
   [: en name cells LISTED? ;] [: en ICU-ZONES-CLOSE ;] finally
   cells s" `ucal_openTimeZoneIDEnumeration` and `uenum_next`" STATUS-CHECK ;

: KNOWN? ( str -- bool ) {: name:str :}
   ZONE-CELLS-LEN MEM:BYTES-ALLOC-LEN
   [: drop name SCAN ;] MEM:WITH-BYTES ;

: ASK-IN ( ^u8 ^zone r [ ^u8 ^u8 -- n ] -- n )
   {: cells:^ z:^ ms:r read :}
   0 cells LE:U32!
   z ZONE-ID @ VEC:BYTES {: id:str :}
   id STR:DATA id STR:LEN 2 /
   NULLABLE:NONE ZONE-GREGORIAN cells ICU-OPEN
   {: cal:^ :}
   [: cal ms cells ICU-MILLIS!  cal cells read execute ;]
   [: cal ICU-CLOSE ;] finally
   cells s" `ucal_open`, `ucal_setMillis` and `ucal_get`" STATUS-CHECK
   1000 / ;

: EXACT ( n -- n ) {: t:n :}
   t ZONE-EXACT-SECONDS <= if t exit then
   t ZONE-EXACT-SECONDS - 1- ZONE-ERA-SECONDS / 1+ ZONE-ERA-SECONDS *
   t swap - ;

\ What read answers, in ms, from a calendar set to instant t, in seconds.
: ASK ( ^zone n [ ^u8 ^u8 -- n ] -- n ) {: z:^ t:n read :}
   t EXACT s>f 1000.0 f* {: ms:r :}
   ZONE-STATUS-LEN MEM:BYTES-ALLOC-LEN
   [: drop z ms read ASK-IN ;] MEM:WITH-BYTES ;

: ZONE+DST ( ^u8 ^u8 -- n ) {: cal:^ cells:^ :}
   cal ZONE-OFFSET-FIELD cells ICU-FIELD
   cal ZONE-DST-FIELD cells ICU-FIELD + ;

: ZONE-ONLY ( ^u8 ^u8 -- n ) {: cal:^ cells:^ :}
   cal ZONE-OFFSET-FIELD cells ICU-FIELD ;

: OFFSET-AT ( ^zone n -- n ) ['] ZONE+DST ASK ;

: STANDARD-AT ( ^zone n -- n ) ['] ZONE-ONLY ASK ;

: LOOKUP ( ^ARENA:arena str -- ^zone ) {: arena:^ name:str :}
   name KNOWN? 0= if name REJECT-UNKNOWN then
   arena ZONES-NEW {: z:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   name v UTF16:APPEND-UTF8>LE
   v z ZONE-ID !  z ;

\ The default zone's ID's length in UTF-16 units. Asked with no room, ICU
\ answers it with U_BUFFER_OVERFLOW_ERROR, which is expected and cleared.
: ID-UNITS ( ^u8 -- n ) {: cells:^ :}
   0 cells LE:U32!
   NULLABLE:NONE 0 cells ICU-DEFAULT {: len:n :}
   cells LE:S32@ ZONE-OVERFLOW = if 0 cells LE:U32! then
   cells s" `ucal_getDefaultTimeZone`" STATUS-CHECK  len ;

\ The default zone's ID of units UTF-16 units as UTF-16LE, after the status
\ in cells.
: DEFAULT-ID ( ^u8 n -- str ) {: cells:^ units:n :}
   0 cells LE:U32!
   cells ZONE-STATUS-LEN + NULLABLE:SOME
   units cells ICU-DEFAULT {: len:n :}
   cells s" `ucal_getDefaultTimeZone`" STATUS-CHECK
   cells ZONE-STATUS-LEN + len 2 * >str ;

: DEFAULT-NAME ( ^VEC:vector<u8> -- ) {: name:^ :}
   ZONE-STATUS-LEN MEM:BYTES-ALLOC-LEN [: drop ID-UNITS ;] MEM:WITH-BYTES
   {: units:n :}
   ZONE-STATUS-LEN units 2 * + MEM:BYTES-ALLOC-LEN
   [: drop units DEFAULT-ID name UTF16:APPEND-LE>UTF8 ;] MEM:WITH-BYTES ;

: HOST-LOOKUP ( ^ARENA:arena -- ^zone ) {: arena:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: name:^ :}
   [: name DEFAULT-NAME arena name VEC:BYTES LOOKUP ;]
   [: name VEC:DELETE ;] finally ;

\ The enumeration's next ID, and whether it had one.
: NEXT-STR ( ^u8 ^u8 -- str bool ) {: en:^ cells:^ :}
   en cells NEXT-ID MATCH nullable
      none OF s" " false ENDOF
      some OF cells ZONE-LENGTH-AT + LE:S32@ >str true ENDOF
   ;MATCH ;

\ The first ID left in the enumeration that act answers true for, and
\ whether there is one; the ID lives until the enumeration moves on.
: FIND-ID ( ^u8 ^u8 [ str -- bool ] -- str bool ) {: en:^ cells:^ act :}
   begin en cells NEXT-STR while
      dup act execute if true exit then drop
   repeat false ;

\ Whether act answers true for an ID among the canonical location zones
\ of the region, whose code's bytes end in a zero.
: ZONE-FIND? ( ^u8 ^u8 [ str -- bool ] -- bool )
   {: region:^ cells:^ act :}
   ZONE-TYPE-LOCATION region NULLABLE:SOME NULLABLE:NONE cells
   ICU-ZONES {: en:^ :}
   [: en cells act FIND-ID nip ;] [: en ICU-ZONES-CLOSE ;] finally
   cells s" `ucal_openTimeZoneIDEnumeration` and `uenum_next`"
   STATUS-CHECK ;

\ Whether the region's zones hold the name.
: IN-REGION? ( str str ^u8 -- bool )
   {: region:str name:str cells:^ :}
   region STR:DATA cells [: name STR:= ;] ZONE-FIND? ;

: COUNTRY-SCAN ( ^u8 ^ARENA:arena str -- str )
   {: cells:^ arena:^ name:str :}
   0 cells LE:U32!
   ZONE-TERRITORY cells ICU-REGIONS {: en:^ :}
   [: en cells [: name cells IN-REGION? ;] FIND-ID
      if arena ARENA:COPY else drop s" " then ;]
   [: en ICU-ZONES-CLOSE ;] finally
   cells s" `uregion_getAvailable` and `uenum_next`" STATUS-CHECK ;

\ ICU's canonical ID for the name's UTF-16LE units appended to id as UTF-8,
\ after the status in cells; nothing for a name ICU does not know, which
\ ICU answers with U_ILLEGAL_ARGUMENT_ERROR.
: CANONICAL-IN ( ^u8 str ^VEC:vector<u8> -- ) {: cells:^ units:str id:^ :}
   0 cells LE:U32!
   units STR:DATA units STR:LEN 2 /
   cells ZONE-STATUS-LEN + ZONE-ID-UNITS NULLABLE:NONE cells ICU-CANONICAL
   {: len:n :}
   cells LE:S32@ ZONE-UNKNOWN = if exit then
   cells s" `ucal_getCanonicalTimeZoneID`" STATUS-CHECK
   cells ZONE-STATUS-LEN + len 2 * >str id UTF16:APPEND-LE>UTF8 ;

\ ICU's canonical ID for the name appended to id.
: CANONICAL ( str ^VEC:vector<u8> -- ) {: name:str id:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: units:^ :}
   [: name units UTF16:APPEND-UTF8>LE
      ZONE-STATUS-LEN ZONE-ID-UNITS 2 * + MEM:BYTES-ALLOC-LEN
      [: drop units VEC:BYTES id CANONICAL-IN ;] MEM:WITH-BYTES ;]
   [: units VEC:DELETE ;] finally ;

\ The country of ICU's canonical ID for the name; empty when ICU does not
\ know the name.
: COUNTRY-LOOKUP ( ^ARENA:arena str -- str ) {: arena:^ name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: id:^ :}
   [: name id CANONICAL
      id VEC:COUNT 0= if s" " else
         ZONE-CELLS-LEN MEM:BYTES-ALLOC-LEN
         [: drop arena id VEC:BYTES COUNTRY-SCAN ;] MEM:WITH-BYTES
      then ;]
   [: id VEC:DELETE ;] finally ;

\ Pushes the ID, copied into the arena, and goes on.
: KEEP-ID ( str ^ARENA:arena ^VEC:vector<str> -- bool )
   {: id:str arena:^ v:^ :}
   id arena ARENA:COPY v VEC:PUSH !  false ;

\ The code's bytes and a zero follow the cells.
: ZONES-ASK ( ^u8 ^ARENA:arena str ^VEC:vector<str> -- )
   {: cells:^ arena:^ code:str v:^ :}
   cells ZONE-CELLS-LEN + {: region:^ :}
   code STR:DATA region code STR:LEN BYTE-COPY
   0 region code STR:LEN + c!
   0 cells LE:U32!
   region cells [: arena v KEEP-ID ;] ZONE-FIND? drop ;

: ZONES-LOOKUP ( ^ARENA:arena str -- ^VEC:vector<str> )
   {: arena:^ code:str :}
   arena ARENA:ALLOCATOR 0 [type] str VEC:NEW {: v:^ :}
   ZONE-CELLS-LEN code STR:LEN + 1+ MEM:BYTES-ALLOC-LEN
   [: drop arena code v ZONES-ASK ;] MEM:WITH-BYTES  v ;

;package
