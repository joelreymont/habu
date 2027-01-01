\ response.f - PAGE, EACH-RECORD, COUNT-OPTION$, V2?, RECORD, COPY-ENTITY,
\ WIRE-ENTITY, EACH-WIRED, EACH-MISSING, CALL-ARGS, CALL-BODY, EACH-EXPANDED,
\ COPY-KEY, DATE-TIME>MS, MS>DATE-TIME, OTHER-VALUE?, part, BATCH-BODY,
\ EACH-BATCH-PART, PART-HEADER and EACH-BATCH-RESPONSE; part of package
\ ODATA (src/lib/odata.f), which states the contract.
\ COPY-ENTITY uses no recursion: JSON:WALK gives the record's events in text
\ order, and each open container is a frame on a stack that starts in the
\ call's scratch and doubles into a mapping. A name sets the innermost frame's
\ slot, what the member's value is read as; an array's frame has one slot for
\ every element. A value is handled by the slot it fills: a record's member
\ by the record's type, an expanded navigation by frames of its target type, a
\ complex value by frames of its complex type, and other values are copied.
\ A container a slot rejects is read past in a frame that rejects it at its
\ close, the first event that carries the container's value.
\ WIRE-ENTITY uses no recursion, as COPY-ENTITY does: JSON:WALK gives the
\ record's events in text order, and each open container is a frame on a
\ vector of frames. A name sets the innermost record frame's slot by the
\ property or navigation it names; a value is written by the slot it fills.
\ A container its slot rejects is read past in a frame that rejects it at its
\ close, the first event that carries the container's value.
\ EACH-WIRED runs WIRE-ENTITY's event words, so it rejects what WIRE-ENTITY
\ rejects, with a writer whose text it drops after each event, and runs
\ its quotation after a name sets a property as a record frame's member,
\ with the frame's set. Each frame takes, when it opens, its records' set
\ and the paths they must name: the root the given set and its paths; a
\ navigation's record or array, from the record naming it, the set
\ NAVIGATION-TARGET answers and the navigation's paths, none when that
\ record has no set; a record in an array the array's; any other none.
\ Its place is running text: a name in a record cuts it back to the record's
\ place and adds `.` and the name, alone at the root, and a record in an array
\ cuts it back to the array's place and adds `[i]`.
\ EACH-MISSING walks as EACH-WIRED does, with the same place, sets and
\ paths. At a record frame's close, before WIRE-EVENT pops it, the place is
\ cut back to the record's and each path naming a property of its type that
\ the record, the close's value, lacks is given.
\ Each wire form follows the version's JSON format: V2 the OData V2 JSON
\ Format (odata.org), section 4 "Primitive Types", which writes Edm.Byte,
\ Edm.SByte, Edm.Int64, Edm.Decimal, Edm.Double, Edm.Single, Edm.Guid and
\ Edm.Time as JSON strings of their literal forms, Edm.Int16 and Edm.Int32 as
\ JSON numbers, Edm.Binary as a base64 string and Edm.DateTime as
\ `/Date(ms)/`, but Edm.Byte and Edm.SByte go out as numbers, as SAP Gateway
\ reads and writes them: it rejects the string; Edm.DateTimeOffset, which the
\ section gives the URI literal form, is written `/Date(ms)/` too, the UTC
\ instant SAP writes as `/Date(ms+0000)/`; V4 the OData JSON Format 4.01,
\ section 7.1 "Primitive Value", which writes every integer, decimal and
\ floating type as a JSON number but INF, -INF and NaN as strings, and
\ Edm.Binary, Edm.Date, Edm.DateTimeOffset, Edm.Duration, Edm.Guid,
\ Edm.TimeOfDay and an enumeration as strings of the OData ABNF's binaryValue
\ (base64url), dateValue, dateTimeOffsetValue, durationValue, guidValue,
\ timeOfDayValue and enumValue. A complex value is an object of its members
\ (V2 section 13, V4 section 7.2), a collection an array (V4 sections 7.3 and
\ 7.4), and a deep insert writes a navigation as its expanded form (V4 section
\ 8.4): an object for a to-one one and an array of objects for a to-many one,
\ V2's an array as its section 9 "Inline Representation of Associated Entries"
\ writes it, in no `results` object.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/date.f
require src/lib/number.f
require src/lib/fmt.f
require src/lib/uuid.f
require src/lib/base64.f
require src/lib/adt/option.f
require src/lib/reason.f
require src/core/rejection.f
require src/lib/json.f
require src/lib/odata/metadata.f
require src/lib/odata/key.f
require src/lib/json/value.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/copy.f
require src/lib/json/feed.f
require src/lib/xml/scalar.f
require src/lib/net/http-param.f

package ODATA
private

\ Rejects the value as E-RESPONSE.
: RESPONSE-REJECT ( JSON:value str str -- )
   {: v es:str fs:str :}
   [: v es fs JSON:REJECT ;] catch {: code:n :}
   code JSON:E-MEMBER = if
      JSON:E-MEMBER REASON:TEXT$ E-RESPONSE REASON:THROW
   then
   code throw ;

: KIND-FIX$ ( -- str ) s" write that kind of value here" ;
: REPEAT-FIX$ ( -- str ) s" remove the repeated member, keeping one" ;
: MISSING-FIX$ ( -- str ) s" add the member to the object" ;

\ RESPONSE-REJECT with the four texts joined as the expected text.
: JOINED-REJECT ( JSON:value str str str str str -- )
   {: v a:str b:str c:str d:str f:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   [: a out VEC:APPEND  b out VEC:APPEND
      c out VEC:APPEND  d out VEC:APPEND
      v out VEC:BYTES f RESPONSE-REJECT ;]
   [: out VEC:DELETE ;] finally ;

\ The value is not WANT, which WHAT needs.
: UNEXPECTED ( JSON:value str str -- )
   {: v what:str want:str :}
   v want s"  for " what s" " KIND-FIX$ JOINED-REJECT ;

\ The name is a second member of WHAT, under another of its names.
: TWICE ( JSON:value str -- )
   {: name what:str :}
   name what s"  once" s" " s" " REPEAT-FIX$ JOINED-REJECT ;

\ The object, which needs the member named, lacks it.
: ABSENT ( JSON:value str str -- )
   {: v name:str place:str :}
   v s" the member `" name s" ` in the " place
   MISSING-FIX$ JOINED-REJECT ;

\ One PAGE call's state: `records` holds a value once `found`.
STRUCTURE envelope DERIVE addr
   FIELD version version
   FIELD records JSON:value
   FIELD found bool
   FIELD link ^VEC:vector<u8>
   FIELD linked bool
   FIELD count n
   FIELD counted bool
;STRUCTURE

CAST: >ENVELOPE ( ^u8 -- ^envelope )

: TAKE ( JSON:value ^envelope -- )
   {: v e:^ :}
   v e ENVELOPE-RECORDS !
   true e ENVELOPE-FOUND ! ;

: NEED-RECORDS ( ^envelope JSON:value str -- )
   {: e:^ v name:str :}
   e ENVELOPE-FOUND @ if exit then
   v name s" envelope" ABSENT ;

\ The value of one to 18 decimal digits, which no cell overflows.
: DIGITS ( str -- option<n> )
   {: s:str :}
   s STR:LEN 18 > if OPTION:NONE exit then
   s STR:PARSE-POS ;

\ The count's text, read from the value V.
: TAKE-COUNT ( str ^envelope JSON:value str -- )
   {: text:str e:^ v what:str :}
   text DIGITS MATCH option
      none OF
         v s" a non-negative integer for " what s" " s" "
         s" write the count as one to 18 decimal digits" JOINED-REJECT
      ENDOF
      some OF
         e ENVELOPE-COUNT ! true e ENVELOPE-COUNTED !
      ENDOF
   ;MATCH ;

: COUNT-ONCE ( ^envelope JSON:value str -- )
   {: e:^ name what:str :}
   e ENVELOPE-COUNTED @ if name what TWICE then ;

: V2-COUNT ( JSON:value ^envelope -- )
   {: v e:^ :}
   v JSON:STRING? 0= if
      v s" member `__count`" s" a string of digits" UNEXPECTED
   then
   v [: e v s" member `__count`" TAKE-COUNT ;] JSON:WITH-STRING ;

: FLOAT-MARK? ( n -- bool )
   dup [char] . = over [char] e = or swap [char] E = or ;

\ A number written with no fraction and no exponent.
: INT? ( JSON:value -- bool )
   {: v :}
   v JSON:NUMBER? 0= if false exit then
   v JSON:TEXT$ {: t:str :}
   t STR:LEN 0 ?do t STR:DATA i + c@ FLOAT-MARK? if unloop false exit then loop
   true ;

: V4-COUNT ( JSON:value JSON:value ^envelope str -- )
   {: name v e:^ what:str :}
   e name what COUNT-ONCE
   v INT? 0= if v what s" an integer" UNEXPECTED then
   v JSON:TEXT$ e v what TAKE-COUNT ;

: NEXT-LINK ( JSON:value JSON:value ^envelope str -- )
   {: name v e:^ what:str :}
   e ENVELOPE-LINKED @ if name what TWICE then
   true e ENVELOPE-LINKED !
   v JSON:STRING? 0= if v what s" a string" UNEXPECTED then
   v e ENVELOPE-LINK @ JSON:APPEND-STRING ;

: ARRAY-MEMBER ( JSON:value ^envelope str -- )
   {: v e:^ what:str :}
   v JSON:ARRAY? 0= if v what s" an array of records" UNEXPECTED then
   v e TAKE ;

: RESULTS-MEMBER ( JSON:value JSON:value ^envelope -- )
   {: name v e:^ :}
   name s" results" JSON:STRING= if
      v e s" member `results`" ARRAY-MEMBER exit
   then
   name s" __count" JSON:STRING= if v e V2-COUNT exit then
   name s" __next" JSON:STRING= if
      name v e s" member `__next`" NEXT-LINK
   then ;

: PAGE-D ( JSON:value ^envelope -- )
   {: v e:^ :}
   v JSON:ARRAY? if v e TAKE exit then
   v JSON:OBJECT? if
      v [: e RESULTS-MEMBER ;] JSON:EACH-MEMBER
      e v s" results" NEED-RECORDS exit
   then
   v s" member `d`" s" an array or an object" UNEXPECTED ;

: V2-PAGE-MEMBER ( JSON:value JSON:value ^envelope -- )
   {: name v e:^ :}
   name s" d" JSON:STRING= if v e PAGE-D then ;

: V4-COUNT-MEMBER ( JSON:value JSON:value ^envelope -- )
   {: name v e:^ :}
   name s" @odata.count" JSON:STRING= if
      name v e s" member `@odata.count`" V4-COUNT exit
   then
   name s" @count" JSON:STRING= if
      name v e s" member `@count`" V4-COUNT
   then ;

: V4-LINK-MEMBER ( JSON:value JSON:value ^envelope -- )
   {: name v e:^ :}
   name s" @odata.nextLink" JSON:STRING= if
      name v e s" member `@odata.nextLink`" NEXT-LINK exit
   then
   name s" @nextLink" JSON:STRING= if
      name v e s" member `@nextLink`" NEXT-LINK
   then ;

: V4-PAGE-MEMBER ( JSON:value JSON:value ^envelope -- )
   {: name v e:^ :}
   name s" value" JSON:STRING= if
      v e s" member `value`" ARRAY-MEMBER exit
   then
   name v e V4-COUNT-MEMBER
   name v e V4-LINK-MEMBER ;

: TOP-OBJECT ( JSON:value -- )
   {: v :}
   v JSON:OBJECT? 0= if v s" the body" s" an object" UNEXPECTED then ;

: ENVELOPE-V2? ( ^envelope -- bool ) ENVELOPE-VERSION @ V2-VERSION? ;

: NEW-ENVELOPE ( ^u8 ^metadata ^VEC:vector<u8> -- ^envelope )
   {: room:^ m:^ link:^ :}
   room >ENVELOPE {: e:^ :}
   m METADATA-VERSION @ e ENVELOPE-VERSION !
   false e ENVELOPE-FOUND !
   link e ENVELOPE-LINK !
   false e ENVELOPE-LINKED !
   0 e ENVELOPE-COUNT !
   false e ENVELOPE-COUNTED !
   e ;

: COUNT-OF ( ^envelope -- option<n> )
   {: e:^ :}
   e ENVELOPE-COUNTED @ if e ENVELOPE-COUNT @ OPTION:SOME exit then
   OPTION:NONE ;

: PAGE-IN ( ^u8 ^metadata JSON:value ^VEC:vector<u8> -- JSON:value option<n> )
   {: room:^ m:^ body link:^ :}
   room m link NEW-ENVELOPE {: e:^ :}
   body TOP-OBJECT
   e ENVELOPE-V2? if
      body [: e V2-PAGE-MEMBER ;] JSON:EACH-MEMBER
      e body s" d" NEED-RECORDS
   else
      body [: e V4-PAGE-MEMBER ;] JSON:EACH-MEMBER
      e body s" value" NEED-RECORDS
   then
   e ENVELOPE-RECORDS @ e COUNT-OF ;

\ V2's `d`, an object.
: RECORD-D ( JSON:value -- JSON:value )
   {: body :}
   body s" d" JSON:FIND MATCH option
      none OF body s" d" s" envelope" ABSENT ENDOF
      some OF
         {: d :}
         d JSON:OBJECT? 0= if d s" member `d`" s" an object" UNEXPECTED then
         d
      ENDOF
   ;MATCH ;

\ An open container: a record, an array of records, a V2 results object, a V2
\ navigation's object not yet named, a copy, one read past or one rejected.
ENUM nest entity entities results expanded object array skip wrong ;ENUM

\ What a value is read as: the root, a copied member, an element, a dropped,
\ timed, complex or navigation member, `results`, or an array's record.
ENUM slot root plain element dropped timed complex nav results record
;ENUM

\ A wrong frame rejects its container as its `fault`; `done` is set at a
\ results object's `results` member. An entity, entities, results or expanded
\ frame has its `type`; an object, array, skip or wrong frame has none.
STRUCTURE frame DERIVE addr
   FIELD nest nest
   FIELD type nullable<entity-type>
   FIELD slot slot
   FIELD fault slot
   FIELD property ^property
   FIELD navigation ^navigation
   FIELD done bool
;STRUCTURE

\ The bytes ISO writes at most.
24 constant ISO-BYTES

STRUCTURE copy DERIVE addr
   FIELD frames ^u8
   FIELD room n
   FIELD depth n
   FIELD mapping SPAN:span<u8>
   FIELD type ^entity-type
   BUFFER text ISO-BYTES
;STRUCTURE

16 constant FIRST-FRAMES

CAST: >COPY ( ^u8 -- ^copy )
CAST: >FRAMES ( ^u8 -- ^frame )

: NTH-FRAME ( ^copy n -- ^frame )
   {: c:^ i:n :}
   c COPY-FRAMES @ i FRAME-CELLS * cells + >FRAMES ;

: TOP ( ^copy -- ^frame ) dup COPY-DEPTH @ 1- NTH-FRAME ;

\ A new mapping of WANT bytes holding the HAVE bytes at FROM; the old
\ mapping is freed.
: MOVED ( str n SPAN:span<u8> -- SPAN:span<u8> )
   {: from:str want:n old:SPAN:span<u8> :}
   want MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: grown:SPAN:span<u8> :}
   from grown SPAN:COPY
   old MEM:FREE-SPAN
   grown ;

: GROW ( ^copy -- )
   {: c:^ :}
   c COPY-ROOM @ FRAME-CELLS * cells {: have:n :}
   c COPY-FRAMES @ have >str have 2 * c COPY-MAPPING @ MOVED
   {: grown:SPAN:span<u8> :}
   grown c COPY-MAPPING !
   grown SPAN:$ STR:DATA c COPY-FRAMES !
   c COPY-ROOM @ 2 * c COPY-ROOM ! ;

: DROP-FRAMES ( ^copy -- ) COPY-MAPPING @ MEM:FREE-SPAN ;

\ A frame read after a PUSH is read afresh: a PUSH may move the frames.
: PUSH ( ^copy nest nullable<entity-type> slot -- )
   {: c:^ kind:nest t s:slot :}
   c COPY-DEPTH @ c COPY-ROOM @ = if c GROW then
   1 c COPY-DEPTH +!
   c TOP {: f:^ :}
   kind f FRAME-NEST !  t f FRAME-TYPE !  s f FRAME-SLOT !
   false f FRAME-DONE ! ;

: POP ( ^copy -- ) -1 swap COPY-DEPTH +! ;

\ The innermost frame's slot, the root's before any.
: SLOT@ ( ^copy -- slot )
   {: c:^ :}
   c COPY-DEPTH @ 0= if SLOT-ROOT exit then
   c TOP FRAME-SLOT @ ;

: OPEN-RECORD ( ^JSON:writer ^copy ^entity-type -- ^JSON:writer )
   {: c:^ t:^ :}
   JSON:WRITE-OBJECT-START c NEST-ENTITY t NULLABLE:SOME SLOT-DROPPED PUSH ;

: OPEN-RECORDS ( ^JSON:writer ^copy ^entity-type -- ^JSON:writer )
   {: c:^ t:^ :}
   JSON:WRITE-ARRAY-START c NEST-ENTITIES t NULLABLE:SOME SLOT-RECORD PUSH ;

: OPEN-OBJECT ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   JSON:WRITE-OBJECT-START c NEST-OBJECT NULLABLE:NONE SLOT-DROPPED PUSH ;

: OPEN-ARRAY ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   JSON:WRITE-ARRAY-START c NEST-ARRAY NULLABLE:NONE SLOT-ELEMENT PUSH ;

: PUSH-SKIP ( ^copy -- ) NEST-SKIP NULLABLE:NONE SLOT-DROPPED PUSH ;

\ Reads the container past, to reject it as FAULT at its close; the
\ innermost frame holds its member.
: PUSH-WRONG ( ^copy slot -- )
   {: c:^ s:slot :}
   c TOP FRAME-PROPERTY @ {: p:^ :}
   c TOP FRAME-NAVIGATION @ {: n:^ :}
   c PUSH-SKIP
   c TOP {: f:^ :}
   NEST-WRONG f FRAME-NEST !  s f FRAME-FAULT !
   p f FRAME-PROPERTY !  n f FRAME-NAVIGATION ! ;

: PUSH-EXPANDED ( ^copy ^navigation -- )
   {: c:^ n:^ :}
   c NEST-EXPANDED n NAVIGATION-TARGET-TYPE @ NULLABLE:SOME SLOT-DROPPED PUSH
   n c TOP FRAME-NAVIGATION ! ;

\ V2's `__metadata` and every V4 member whose name holds `@`.
: DROPPED? ( ^entity-type str -- bool )
   {: t:^ name:str :}
   t TYPE-V2? if name s" __metadata" STR:= exit then
   name STR:LEN 0 ?do name STR:DATA i + c@ [char] @ = if unloop true exit then loop
   false ;

\ NAME before its ending TAIL, and whether it ends so.
: BEFORE-TAIL ( str str -- str bool )
   {: name:str tail:str :}
   name tail STR:ENDS-WITH? 0= if name false exit then
   name 0 name STR:LEN tail STR:LEN - STR:SLICE true ;

\ The list whose next link the V4 member NAME holds, `<list>@odata.nextLink`
\ or 4.01 `<list>@nextLink`, and whether it holds one.
: LINK-LIST ( str -- str bool )
   {: name:str :}
   name s" @odata.nextLink" BEFORE-TAIL if true exit then drop
   name s" @nextLink" BEFORE-TAIL ;

\ A V4 record's member holding a list's next link.
: CUT? ( ^entity-type str -- bool )
   {: t:^ name:str :}
   t TYPE-V2? if false exit then
   name LINK-LIST nip ;

\ Rejects, at its name V, a member holding a next link: the service cut its
\ list short.
: CUT-REJECT ( JSON:value -- )
   s" an expanded list the service sent whole"
   s" read the list by a request of its own, which PAGE pages"
   RESPONSE-REJECT ;

\ A declared V2 Edm.DateTime or Edm.DateTimeOffset.
: DATED? ( ^entity-type ^property -- bool )
   {: t:^ p:^ :}
   t TYPE-V2? 0= if false exit then
   p PROPERTY-TYPE @ {: ty:str :}
   ty s" Edm.DateTime" STR:= ty s" Edm.DateTimeOffset" STR:= or ;

: TIME? ( ^property -- bool ) PROPERTY-TYPE @ s" Edm.Time" STR:= ;

\ A declared V2 Edm.DateTime, Edm.DateTimeOffset or Edm.Time.
: TIMED? ( ^entity-type ^property -- bool )
   {: t:^ p:^ :}
   t p DATED? if true exit then
   t TYPE-V2? if p TIME? else false then ;

: COMPLEX? ( ^property -- bool ) PROPERTY-COMPLEX-TYPE @ NULLABLE:SOME? ;

86400000 constant MS-DAY
-1 12 30 DATE:YMD>DAYS MS-DAY * constant MS-FIRST   \ Julian 0000-01-01
10000 1 1 DATE:YMD>DAYS MS-DAY * constant MS-END

\ Ends in a sign and four digits, with ticks before them.
: ZONED? ( str -- bool )
   {: s:str :}
   s STR:LEN 6 < if false exit then
   s STR:DATA s STR:LEN + 5 - c@ {: sign:n :}
   sign [char] + = sign [char] - = or 0= if false exit then
   s STR:DATA s STR:LEN + 4 - 4 >str STR:DIGITS? ;

\ The offset of `+mmmm` or `-mmmm` in milliseconds, 0 when there is none.
: ZONE-MS ( str -- n )
   {: s:str :}
   s ZONED? 0= if 0 exit then
   s STR:DATA s STR:LEN + 4 - 4 >str DIGITS MATCH option
      none OF 0 ENDOF
      some OF 60000 * ENDOF
   ;MATCH
   s STR:DATA s STR:LEN + 5 - c@ [char] - = if negate then ;

\ The UTC milliseconds of `ms`, `-ms`, `ms+mmmm` or `ms-mmmm`, the offset's
\ minutes taken off; none outside the years 0 to 9999.
: TICKS ( str -- option<n> )
   {: s:str :}
   s ZONED? if s STR:LEN 5 - else s STR:LEN then {: v:n :}
   v 0 > if s STR:DATA c@ [char] - = else false then {: neg:bool :}
   neg if 1 else 0 then {: lead:n :}
   s STR:DATA lead + v lead - >str STR:PARSE-POS MATCH option
      none OF OPTION:NONE ENDOF
      some OF
         neg if negate then s ZONE-MS - {: ms:n :}
         ms MS-FIRST >= ms MS-END < and if ms OPTION:SOME
         else OPTION:NONE then
      ENDOF
   ;MATCH ;

public

\ The UTC milliseconds of `/Date(ms)/`, `/Date(ms+mmmm)/` or `/Date(ms-mmmm)/`.
: DATE-TIME>MS ( str -- option<n> )
   {: s:str :}
   s s" /Date(" STR:STARTS-WITH? s s" )/" STR:ENDS-WITH? and 0= if
      OPTION:NONE exit
   then
   s" /Date(" STR:LEN {: open:n :}
   s STR:DATA open + s STR:LEN open - 2 - >str TICKS ;

\ Appends `/Date(n)/`, the UTC form V2 reads.
: MS>DATE-TIME ( n ^VEC:vector<u8> -- )
   {: ms:n v:^ :}
   s" /Date(" v VEC:APPEND  ms FMT:INT$ v VEC:APPEND  s" )/" v VEC:APPEND ;

private

\ Quotient and remainder, the remainder in 0 to d - 1.
: FLOORED ( n n -- n n )
   {: n:n d:n :}
   n d mod dup 0 < if d + then {: r:n :}
   n r - d / r ;

\ ISO 8601 UTC, written into OUT: the time of day formatted on day 0, then
\ the day over it.
: ISO ( n ^u8 -- str )
   {: ms:n out:^ :}
   ms MS-DAY FLOORED {: day:n rest:n :}
   rest 1000 / out DATE:TIME-LEN DATE:FORMAT-EPOCH-UTC drop
   day out DATE:LEN DATE:FORMAT-REFORM-YMD drop
   rest 1000 mod {: milli:n :}
   DATE:TIME-LEN 1- {: zone:n :}
   milli 0= if out DATE:TIME-LEN >str exit then
   [char] . out zone + c!
   milli 3 out zone 1+ DATE:WIDTH!
   [char] Z out zone + 4 + c!
   out zone 5 + >str ;

: DATE-WANT$ ( bool -- str )
   if s" /Date(ms)/ or null for member `" exit then
   s" /Date(ms)/ for member `" ;

: DATE-FIX$ ( bool -- str )
   if
      s" write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999, or null"
      exit
   then
   s" write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999" ;

\ NULL is true where the member may be null.
: DATE-REJECT ( JSON:value ^property bool -- )
   {: v p:^ null:bool :}
   v null DATE-WANT$ p PROPERTY-NAME @
   s" ` of type " p PROPERTY-TYPE @ null DATE-FIX$
   JOINED-REJECT ;

: TIME-WANT$ ( bool -- str )
   if s" PThhHmmMssS or null for member `" exit then
   s" PThhHmmMssS for member `" ;

: TIME-FIX$ ( bool -- str )
   if
      s" write the value as a duration of 24 hours at most, such as PT10H29M27S, or null"
      exit
   then
   s" write the value as a duration of 24 hours at most, such as PT10H29M27S" ;

\ NULL is true where the member may be null.
: TIME-REJECT ( JSON:value ^property bool -- )
   {: v p:^ null:bool :}
   v null TIME-WANT$ p PROPERTY-NAME @
   s" ` of type " p PROPERTY-TYPE @ null TIME-FIX$
   JOINED-REJECT ;

\ Rejects the value of a member TIMED? holds, which may be null.
: TIMED-REJECT ( JSON:value ^property -- )
   {: v p:^ :}
   p TIME? if v p true TIME-REJECT else v p true DATE-REJECT then ;

\ The index after the digits from AT on, AT itself for none.
: DIGITS-END ( str n -- n )
   {: s:str at:n :}
   at begin
      dup s STR:LEN < if dup s STR:DATA + c@ STR:DIGIT? else false then
   while 1+ repeat ;

\ The index after `.` and one or more digits at AT, AT itself for none.
: FRACTION-END ( str n -- n )
   {: s:str at:n :}
   at s STR:LEN < if s STR:DATA at + c@ [char] . = else false then 0= if
      at exit
   then
   s at 1+ DIGITS-END {: end:n :}
   end at 1+ > if end else at then ;

\ The value of the digits, a day's seconds for any larger, so no cell
\ overflows.
: CAPPED ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do
      10 * s STR:DATA i + c@ [char] 0 - + DATE:SECONDS-DAY min
   loop ;

\ An optional `1*digit C`, `1*digit [. 1*digit] S` for C `S`, at AT: the
\ index after it and TOTAL plus its value in UNIT seconds; AT and TOTAL for
\ none.
: TIME-PART ( str n n u8 n -- str n n )
   {: s:str at:n total:n c:u8 unit:n :}
   s at DIGITS-END {: end:n :}
   c [char] S = if s end FRACTION-END else end then {: stop:n :}
   stop s STR:LEN < if s STR:DATA stop + c@ c = else false then
   end at > and 0= if s at total exit then
   s STR:DATA at + end at - >str CAPPED unit * total + {: sum:n :}
   s stop 1+ sum ;

\ The seconds' fraction with its point, before the closing `S`, of a text
\ TIME-PART reads; empty for none.
: FRACTION$ ( str -- str )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ [char] . = if
         s STR:DATA i + s STR:LEN i - 1- >str unloop exit
      then
   loop
   s STR:DATA 0 >str ;

\ Whether a digit is 1 to 9.
: NONZERO? ( u8 -- bool )
   {: c:u8 :}
   c [char] 1 >= c [char] 9 <= and ;

\ Whether a text holds no digit but 0.
: ZEROS? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ NONZERO? if false unloop exit then
   loop
   true ;

\ The whole seconds into the day of `PT[nH][nM][n[.f]S]`, one part at least,
\ 24 hours at most, the end of the day with no fraction past it; none for any
\ other text.
: TIME-SECONDS ( str -- option<n> )
   {: s:str :}
   s s" PT" STR:STARTS-WITH? 0= if OPTION:NONE exit then
   s 2 0 [char] H 3600 TIME-PART [char] M 60 TIME-PART [char] S 1 TIME-PART
   {: rest:str at:n sum:n :}
   at 2 > at rest STR:LEN = and 0= if OPTION:NONE exit then
   sum DATE:SECONDS-DAY < if sum OPTION:SOME exit then
   sum DATE:SECONDS-DAY = s FRACTION$ ZEROS? and 0= if
      OPTION:NONE exit
   then
   sum OPTION:SOME ;

: BLANK-DIGIT? ( u8 -- bool )
   {: c:u8 :}
   c [char] 0 = c STR:SPACE = or ;

\ The index after the spaces and zeros from AT on.
: BLANKS-END ( str n -- n )
   {: s:str at:n :}
   at begin
      dup s STR:LEN < if dup s STR:DATA + c@ BLANK-DIGIT? else false then
   while 1+ repeat ;

\ The index after spaces and zeros ending in C at AT, or -1 for none or for
\ AT -1.
: BLANK-PART ( str n u8 -- str n )
   {: s:str at:n c:u8 :}
   at 0 < if s -1 exit then
   s at BLANKS-END {: end:n :}
   end s STR:LEN < if s STR:DATA end + c@ c = else false then
   if s end 1+ exit then
   s -1 ;

\ SAP's blank time, such as `PT0 H  M  S`: hours, minutes and seconds in
\ spaces and zeros, a space among them, as SAP writes a time field of spaces.
: BLANK-TIME? ( str -- bool )
   {: s:str :}
   s s" PT" STR:STARTS-WITH? 0= if false exit then
   s 2 [char] H BLANK-PART [char] M BLANK-PART [char] S BLANK-PART
   {: rest:str at:n :}
   at rest STR:LEN = 0= if false exit then
   s STR:SPACE STR:INDEX-OF MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ `hh:mm:ss` of N seconds into the day, written into OUT.
: HMS-TEXT ( n ^u8 -- str )
   {: n:n out:^ :}
   n 3600 / 2 out 0 DATE:WIDTH!  [char] : out 2 + c!
   n 3600 mod 60 / 2 out 3 DATE:WIDTH!  [char] : out 5 + c!
   n 60 mod 2 out 6 DATE:WIDTH!
   out 8 >str ;

\ A V2 Edm.Time's duration text as a time of day `hh:mm:ss`, its fraction as
\ given, `24:00:00` the end of the day; SAP's blank time as null where NULL.
: TIME-TEXT ( ^JSON:writer str JSON:value ^property ^u8 bool -- ^JSON:writer )
   {: text:str v p:^ out:^ null:bool :}
   text TIME-SECONDS MATCH option
      none OF
         text BLANK-TIME? null and 0= if v p null TIME-REJECT then
         JSON:WRITE-NULL
      ENDOF
      some OF
         out HMS-TEXT {: hms:str :}
         JSON:WRITE-STRING-START hms JSON:WRITE-STRING-PART
         text FRACTION$ JSON:WRITE-STRING-PART JSON:WRITE-STRING-END
      ENDOF
   ;MATCH ;

: NAV-KEY ( ^JSON:writer ^navigation -- ^JSON:writer )
   {: n:^ :}
   JSON:WRITE-COMMA n NAVIGATION-NAME @ JSON:WRITE-KEY ;

: NAV-WANT ( ^navigation -- str )
   {: n:^ :}
   n TO-MANY? 0= if s" null or a record" exit then
   n NAVIGATION-TARGET-TYPE @ TYPE-V2? 0= if
      s" null or an array of records" exit
   then
   s" null, an array of records or an object with `results`" ;

: NAV-REJECT ( JSON:value ^navigation -- )
   {: v n:^ :}
   v n NAV-WANT s"  for navigation `" n NAVIGATION-NAME @ s" `"
   KIND-FIX$ JOINED-REJECT ;

: RESULTS-REJECT ( JSON:value -- )
   s" an array of records for member `results`" KIND-FIX$
   RESPONSE-REJECT ;

: RECORD-REJECT ( JSON:value -- )
   s" a record object in an array of records" KIND-FIX$
   RESPONSE-REJECT ;

: NO-RESULTS ( JSON:value -- )
   s" the member `results` in a results object" MISSING-FIX$
   RESPONSE-REJECT ;

: COMPLEX-WANT ( ^property -- str )
   PROPERTY-MANY @ if s" null or an array of records" exit then
   s" null or a record" ;

: COMPLEX-REJECT ( JSON:value ^property -- )
   {: v p:^ :}
   v p COMPLEX-WANT s"  for member `" p PROPERTY-NAME @ s" `"
   KIND-FIX$ JOINED-REJECT ;

\ Rejects the value read as the slot, whose member the frame holds.
: WRONG ( JSON:value slot ^frame -- )
   {: v s:slot f:^ :}
   s MATCH slot
      timed OF v f FRAME-PROPERTY @ TIMED-REJECT ENDOF
      complex OF v f FRAME-PROPERTY @ COMPLEX-REJECT ENDOF
      nav OF v f FRAME-NAVIGATION @ NAV-REJECT ENDOF
      results OF v RESULTS-REJECT ENDOF
      record OF v RECORD-REJECT ENDOF
      root OF ENDOF
      plain OF ENDOF
      element OF ENDOF
      dropped OF ENDOF
   ;MATCH ;

: KEY-DATE-TEXT ( ^JSON:writer str JSON:value ^property ^u8 bool -- ^JSON:writer )
   {: text:str v p:^ out:^ null:bool :}
   text DATE-TIME>MS MATCH option
      none OF v p null DATE-REJECT ENDOF
      some OF out ISO JSON:WRITE-STRING ENDOF
   ;MATCH ;

: KEY-DATE ( ^JSON:writer JSON:value ^property ^u8 bool -- ^JSON:writer )
   {: v p:^ out:^ null:bool :}
   v JSON:STRING? 0= if v p null DATE-REJECT then
   v [: v p out null KEY-DATE-TEXT ;] JSON:WITH-STRING ;

: KEY-TIME ( ^JSON:writer JSON:value ^property ^u8 bool -- ^JSON:writer )
   {: v p:^ out:^ null:bool :}
   v JSON:STRING? 0= if v p null TIME-REJECT then
   v [: v p out null TIME-TEXT ;] JSON:WITH-STRING ;

\ The text of a non-null value of a member TIMED? holds.
: KEY-TIMED ( ^JSON:writer JSON:value ^property ^u8 bool -- ^JSON:writer )
   {: v p:^ out:^ null:bool :}
   p TIME? if v p out null KEY-TIME exit then
   v p out null KEY-DATE ;

: TIMED ( ^JSON:writer JSON:value ^frame ^copy -- ^JSON:writer )
   {: v f:^ c:^ :}
   v JSON:NULL? if JSON:WRITE-NULL exit then
   v f FRAME-PROPERTY @ c COPY-TEXT SPAN:$ STR:DATA true KEY-TIMED ;

: COPIED ( ^JSON:writer JSON:value -- ^JSON:writer )
   {: w v :}
   v w JSON:COPY-VALUE ;

\ A scalar, read as the innermost frame's slot.
: SCALAR ( ^JSON:writer JSON:value ^copy -- ^JSON:writer )
   {: v c:^ :}
   c TOP {: f:^ :}
   f FRAME-SLOT @ {: s:slot :}
   s MATCH slot
      plain OF v COPIED ENDOF
      element OF JSON:WRITE-COMMA v COPIED ENDOF
      timed OF v f c TIMED ENDOF
      complex OF
         v JSON:NULL? if JSON:WRITE-NULL else v s f WRONG then
      ENDOF
      nav OF
         v JSON:NULL? 0= if v s f WRONG then
         f FRAME-NAVIGATION @ NAV-KEY JSON:WRITE-NULL
      ENDOF
      results OF v s f WRONG ENDOF
      record OF v s f WRONG ENDOF
      root OF ENDOF
      dropped OF ENDOF
   ;MATCH ;

: NAV-OBJECT ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c TOP FRAME-NAVIGATION @ {: n:^ :}
   n NAVIGATION-TARGET-TYPE @ {: t:^ :}
   t TYPE-V2? if c n PUSH-EXPANDED exit then
   n TO-MANY? if c SLOT-NAV PUSH-WRONG exit then
   n NAV-KEY c t OPEN-RECORD ;

: NAV-ARRAY ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c TOP FRAME-NAVIGATION @ {: n:^ :}
   n TO-MANY? 0= if c SLOT-NAV PUSH-WRONG exit then
   n NAV-KEY c n NAVIGATION-TARGET-TYPE @ OPEN-RECORDS ;

\ The complex type of a complex slot's property, which COMPLEX? held.
: COMPLEX-TYPE ( ^property -- ^entity-type )
   PROPERTY-COMPLEX-TYPE @ MATCH nullable
      none OF s" response.f: a complex slot's property has no complex type" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

: COMPLEX-OBJECT ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c TOP FRAME-PROPERTY @ {: p:^ :}
   p COMPLEX-TYPE {: t:^ :}
   p PROPERTY-MANY @ 0= if c t OPEN-RECORD exit then
   t TYPE-V2? if c NEST-RESULTS t NULLABLE:SOME SLOT-DROPPED PUSH exit then
   c SLOT-COMPLEX PUSH-WRONG ;

: COMPLEX-ARRAY ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c TOP FRAME-PROPERTY @ {: p:^ :}
   p PROPERTY-MANY @ 0= if c SLOT-COMPLEX PUSH-WRONG exit then
   c p COMPLEX-TYPE OPEN-RECORDS ;

\ The type of an entity, entities, results or expanded frame.
: RECORD-TYPE ( ^frame -- ^entity-type )
   FRAME-TYPE @ MATCH nullable
      none OF s" response.f: a record's frame has no type" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

: TOP-TYPE ( ^copy -- ^entity-type ) TOP RECORD-TYPE ;

\ An object opened as the innermost frame's slot.
: OBJECT-OPENED ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c SLOT@ MATCH slot
      root OF c c COPY-TYPE @ OPEN-RECORD ENDOF
      plain OF c OPEN-OBJECT ENDOF
      element OF JSON:WRITE-COMMA c OPEN-OBJECT ENDOF
      dropped OF c PUSH-SKIP ENDOF
      timed OF c SLOT-TIMED PUSH-WRONG ENDOF
      complex OF c COMPLEX-OBJECT ENDOF
      nav OF c NAV-OBJECT ENDOF
      results OF c SLOT-RESULTS PUSH-WRONG ENDOF
      record OF JSON:WRITE-COMMA c c TOP-TYPE OPEN-RECORD ENDOF
   ;MATCH ;

\ An array opened as the innermost frame's slot; the root is an object.
: ARRAY-OPENED ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c SLOT@ MATCH slot
      root OF ENDOF
      plain OF c OPEN-ARRAY ENDOF
      element OF JSON:WRITE-COMMA c OPEN-ARRAY ENDOF
      dropped OF c PUSH-SKIP ENDOF
      timed OF c SLOT-TIMED PUSH-WRONG ENDOF
      complex OF c COMPLEX-ARRAY ENDOF
      nav OF c NAV-ARRAY ENDOF
      results OF c c TOP-TYPE OPEN-RECORDS ENDOF
      record OF c SLOT-RECORD PUSH-WRONG ENDOF
   ;MATCH ;

\ The frame takes the slot of the member named, its key written.
: KEYED ( ^JSON:writer str ^frame slot -- ^JSON:writer )
   {: name:str f:^ s:slot :}
   s f FRAME-SLOT !
   JSON:WRITE-COMMA name JSON:WRITE-KEY ;

: PROPERTY-KEYED ( ^JSON:writer ^frame slot -- ^JSON:writer )
   {: f:^ s:slot :}
   f FRAME-PROPERTY @ PROPERTY-NAME @ f s KEYED ;

\ A member NAME of a record of the frame's type, a navigation or else copied
\ as it is; the frame holds the navigation.
: NAVIGATION-MEMBER ( ^JSON:writer str ^frame -- ^JSON:writer )
   {: name:str f:^ :}
   f RECORD-TYPE name FIND-NAVIGATION MATCH nullable
      none OF name f SLOT-PLAIN KEYED ENDOF
      some OF f FRAME-NAVIGATION !  SLOT-NAV f FRAME-SLOT ! ENDOF
   ;MATCH ;

\ A member NAME of a record of the frame's type, its property P held by the
\ frame.
: PROPERTY-MEMBER ( ^JSON:writer str ^property ^frame -- ^JSON:writer )
   {: name:str p:^ f:^ :}
   p f FRAME-PROPERTY !
   f RECORD-TYPE p TIMED? if f SLOT-TIMED PROPERTY-KEYED exit then
   p COMPLEX? if f SLOT-COMPLEX PROPERTY-KEYED exit then
   name f NAVIGATION-MEMBER ;

\ A member of a record of the frame's type, by its decoded name and its name
\ as written.
: MEMBER ( ^JSON:writer str JSON:value ^frame -- ^JSON:writer )
   {: name:str v f:^ :}
   f RECORD-TYPE {: t:^ :}
   SLOT-DROPPED f FRAME-SLOT !
   t name CUT? if v CUT-REJECT then
   t name DROPPED? if exit then
   t name FIND-PROPERTY MATCH nullable
      none OF name f NAVIGATION-MEMBER ENDOF
      some OF name swap f PROPERTY-MEMBER ENDOF
   ;MATCH ;

\ A member of a copied object, copied as it is.
: OBJECT-MEMBER ( ^JSON:writer str ^frame -- ^JSON:writer ) SLOT-PLAIN KEYED ;

\ A V2 results object's member: `results` is read, `__next` rejected, others
\ dropped.
: RESULTS-NAME ( JSON:value ^frame -- )
   {: v f:^ :}
   v s" __next" JSON:STRING= if v CUT-REJECT then
   v s" results" JSON:STRING= 0= if SLOT-DROPPED f FRAME-SLOT ! exit then
   SLOT-RESULTS f FRAME-SLOT !
   true f FRAME-DONE ! ;

\ A V2 navigation's object becomes, after its key, a results object or a
\ record.
: OPEN-EXPANDED ( ^JSON:writer ^copy -- ^JSON:writer )
   {: c:^ :}
   c TOP {: f:^ :}
   f FRAME-NAVIGATION @ {: n:^ :}
   n NAV-KEY
   n TO-MANY? if NEST-RESULTS f FRAME-NEST ! exit then
   JSON:WRITE-OBJECT-START NEST-ENTITY f FRAME-NEST ! ;

\ A first member named `__deferred` drops the navigation.
: EXPANDED-NAME ( ^JSON:writer JSON:value ^copy -- ^JSON:writer )
   {: v c:^ :}
   c TOP {: f:^ :}
   v s" __deferred" JSON:STRING= if NEST-SKIP f FRAME-NEST ! exit then
   c OPEN-EXPANDED
   f FRAME-NAVIGATION @ TO-MANY? if v f RESULTS-NAME exit then
   v [: v f MEMBER ;] JSON:WITH-STRING ;

: NAMED ( ^JSON:writer JSON:value ^copy -- ^JSON:writer )
   {: v c:^ :}
   c TOP {: f:^ :}
   f FRAME-NEST @ MATCH nest
      entity OF v [: v f MEMBER ;] JSON:WITH-STRING ENDOF
      object OF v [: f OBJECT-MEMBER ;] JSON:WITH-STRING ENDOF
      results OF v f RESULTS-NAME ENDOF
      expanded OF v c EXPANDED-NAME ENDOF
      entities OF ENDOF
      array OF ENDOF
      skip OF ENDOF
      wrong OF ENDOF
   ;MATCH ;

: RESULTS-END ( JSON:value ^frame -- )
   {: v f:^ :}
   f FRAME-DONE @ if exit then
   v NO-RESULTS ;

: EXPANDED-END ( ^JSON:writer JSON:value ^copy -- ^JSON:writer )
   {: v c:^ :}
   c OPEN-EXPANDED
   c TOP {: f:^ :}
   f FRAME-NAVIGATION @ TO-MANY? if v f RESULTS-END exit then
   JSON:WRITE-OBJECT-END ;

\ The innermost frame's container, whose value is V, closes.
: CLOSED ( ^JSON:writer JSON:value ^copy -- ^JSON:writer )
   {: v c:^ :}
   c TOP {: f:^ :}
   f FRAME-NEST @ MATCH nest
      entity OF JSON:WRITE-OBJECT-END ENDOF
      object OF JSON:WRITE-OBJECT-END ENDOF
      entities OF JSON:WRITE-ARRAY-END ENDOF
      array OF JSON:WRITE-ARRAY-END ENDOF
      results OF v f RESULTS-END ENDOF
      expanded OF v c EXPANDED-END ENDOF
      skip OF ENDOF
      wrong OF v f FRAME-FAULT @ f WRONG ENDOF
   ;MATCH
   c POP ;

\ One event of the walk, handled by the innermost frame.
: COPY-EVENT ( ^JSON:writer JSON:event ^copy -- ^JSON:writer bool )
   {: e c:^ :}
   e MATCH JSON:event
      open-object OF c OBJECT-OPENED ENDOF
      open-array OF c ARRAY-OPENED ENDOF
      name OF c NAMED ENDOF
      scalar OF c SCALAR ENDOF
      close OF c CLOSED ENDOF
   ;MATCH
   true ;

: NEW-COPY ( ^u8 ^entity-type -- ^copy )
   {: room:^ t:^ :}
   room >COPY {: c:^ :}
   room COPY-CELLS cells + c COPY-FRAMES !
   FIRST-FRAMES c COPY-ROOM !
   0 c COPY-DEPTH !
   room 0 SPAN:MAKE c COPY-MAPPING !
   t c COPY-TYPE !
   c ;

: COPY-IN ( ^JSON:writer ^u8 JSON:value ^entity-type -- ^JSON:writer )
   {: room:^ v t:^ :}
   v JSON:OBJECT? 0= if
      v s" a record object" KIND-FIX$ RESPONSE-REJECT
   then
   room t NEW-COPY {: c:^ :}
   [: v [: c COPY-EVENT ;] JSON:WALK ;] [: c DROP-FRAMES ;] finally ;

: ONE-RECORD ( JSON:value [ JSON:value -- ] -- )
   {: v body :}
   v JSON:OBJECT? 0= if v RECORD-REJECT then
   v body execute ;

: EACH-OBJECT ( JSON:value [ JSON:value -- ] -- )
   {: v body :}
   v [: body ONE-RECORD ;] JSON:EACH ;

\ FOUND when some, else the member M when SOUGHT, else none.
: FIRST ( option<JSON:value> JSON:value bool -- option<JSON:value> )
   {: found m sought:bool :}
   found MATCH option
      some OF OPTION:SOME ENDOF
      none OF sought if m OPTION:SOME else OPTION:NONE then ENDOF
   ;MATCH ;

\ The first member `results` of a V2 results object so far; a member
\ `__next` rejects the object.
: RESULT-FOUND ( option<JSON:value> JSON:value JSON:value -- option<JSON:value> )
   {: found name m :}
   name s" __next" JSON:STRING= if name CUT-REJECT then
   found m name s" results" JSON:STRING= FIRST ;

: EACH-RESULT ( JSON:value [ JSON:value -- ] -- )
   {: v body :}
   OPTION:NONE v [: RESULT-FOUND ;] JSON:EACH-MEMBER MATCH option
      none OF v NO-RESULTS ENDOF
      some OF
         {: r :}
         r JSON:ARRAY? 0= if r RESULTS-REJECT then
         r body EACH-OBJECT
      ENDOF
   ;MATCH ;

: V2-NAV? ( ^navigation -- bool ) NAVIGATION-TARGET-TYPE @ TYPE-V2? ;

\ An object whose first member is named `__deferred`.
: DEFERRED? ( JSON:value -- bool )
   false swap [: drop s" __deferred" JSON:STRING= nip false ;]
   JSON:EACH-MEMBER-WHILE ;

: UNEXPANDED? ( JSON:value ^navigation -- bool )
   {: v n:^ :}
   v JSON:NULL? if true exit then
   v JSON:OBJECT? n V2-NAV? and if v DEFERRED? exit then
   false ;

: EXPANDED-ONE ( JSON:value ^navigation [ JSON:value -- ] -- )
   {: v n:^ body :}
   v JSON:OBJECT? 0= if v n NAV-REJECT then
   v body execute ;

: EXPANDED-MANY ( JSON:value ^navigation [ JSON:value -- ] -- )
   {: v n:^ body :}
   v JSON:ARRAY? if v body EACH-OBJECT exit then
   v JSON:OBJECT? n V2-NAV? and if v body EACH-RESULT exit then
   v n NAV-REJECT ;

\ The navigation's member value, read as COPY-ENTITY reads it.
: EXPANDED ( JSON:value ^navigation [ JSON:value -- ] -- )
   {: v n:^ body :}
   v n UNEXPANDED? if exit then
   n TO-MANY? if v n body EXPANDED-MANY exit then
   v n body EXPANDED-ONE ;

\ Whether the decoded NAME holds the next link of the navigation's list.
: LINK-OF? ( str ^navigation -- bool )
   {: name:str n:^ :}
   name LINK-LIST 0= if drop false exit then
   n NAVIGATION-NAME$ STR:= ;

\ The first member of the navigation so far; for V4, a member holding its
\ next link rejects the record.
: NAV-FOUND ( option<JSON:value> JSON:value JSON:value ^navigation -- option<JSON:value> )
   {: found name m n:^ :}
   n V2-NAV? 0= if
      name [: n LINK-OF? ;] JSON:WITH-STRING if name CUT-REJECT then
   then
   found m name n NAVIGATION-NAME$ JSON:STRING= FIRST ;

: KEY-UNEXPECTED ( JSON:value ^property -- )
   {: v p:^ :}
   v s" a key value" s"  for member `" p PROPERTY-NAME @ s" `"
   KIND-FIX$ JOINED-REJECT ;

: KEYLESS? ( JSON:value -- bool )
   {: v :}
   v JSON:NULL? v JSON:OBJECT? or v JSON:ARRAY? or ;

\ The text KEY reads for the key value, as a string.
: KEY-TEXT ( ^JSON:writer JSON:value ^entity-type ^property ^u8 -- ^JSON:writer )
   {: v t:^ p:^ out:^ :}
   v KEYLESS? if v p KEY-UNEXPECTED then
   t p TIMED? if v p out false KEY-TIMED exit then
   v JSON:STRING? if
      v [: JSON:WRITE-STRING ;] JSON:WITH-STRING exit
   then
   v JSON:TEXT$ JSON:WRITE-STRING ;

: KEY-MEMBER ( ^JSON:writer ^property JSON:value ^entity-type ^u8 -- ^JSON:writer )
   {: p:^ v t:^ out:^ :}
   p PROPERTY-NAME @ {: name:str :}
   v name JSON:FIND MATCH option
      none OF v name s" record" ABSENT ENDOF
      some OF
         {: m :}
         JSON:WRITE-COMMA name JSON:WRITE-KEY
         m t p out KEY-TEXT
      ENDOF
   ;MATCH ;

: KEYS-IN ( ^JSON:writer ^u8 JSON:value ^entity-type -- ^JSON:writer )
   {: w out:^ v t:^ :}
   v JSON:OBJECT? 0= if
      v s" a record object" KIND-FIX$ RESPONSE-REJECT
   then
   w JSON:WRITE-OBJECT-START drop
   t [: w swap v t out KEY-MEMBER drop ;] EACH-KEY
   w JSON:WRITE-OBJECT-END ;

\ Rejections. Each throws E-BODY with the text `expected X, found Y; fix`.

: BODY-REJECT ( [ -- ] -- ) REASON:OPEN execute E-BODY REASON:STOP ;

: SAY ( str -- ) REASON:APPEND ;

: SAY-QUOTED ( str -- ) false REASON:QUOTE ;

: FOUND-VALUE ( JSON:value -- ) REASON:FOUND JSON:TEXT$ QUOTE ;

: OBJECT-FIX ( ^entity-type -- )
   s" an object of members of " SAY ENTITY-TYPE-NAME @ SAY-QUOTED ;

: OBJECTS-FIX ( ^entity-type -- )
   s" an array of objects of members of " SAY
   ENTITY-TYPE-NAME @ SAY-QUOTED ;

: FLOATING-FORM ( -- )
   s" a number with an optional sign, fraction and exponent, such as `1.5e3`, or `INF`, `-INF` or `NaN`"
   SAY ;

: STAMP-FORM ( -- )
   s" an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z` or a date `yyyy-mm-dd`, such as `2026-12-01T00:00:00Z`"
   SAY ;

: ZONED-FORM ( -- )
   s" an ISO 8601 timestamp `yyyy-mm-ddThh:mm[:ss[.f]]` ending in `Z` or an offset `+hh:mm` or `-hh:mm`, such as `2026-12-01T00:00:00+01:00`"
   SAY ;

\ The form a value of kind K takes, in V2 when the flag is true.
: KIND-FORM ( ^property key-kind bool -- )
   {: p:^ k:key-kind v2:bool :}
   k MATCH key-kind
      string OF
         p PROPERTY-MAX-LENGTH @ MATCH option
            none OF s\" a string, such as `\"A-1\"`" SAY ENDOF
            some OF s" a string" SAY AT-MOST ENDOF
         ;MATCH
      ENDOF
      boolean OF s" `true` or `false`" SAY ENDOF
      byte OF BYTE-RANGE RANGE-FORM ENDOF
      sbyte OF SBYTE-RANGE RANGE-FORM ENDOF
      int16 OF INT16-RANGE RANGE-FORM ENDOF
      int32 OF INT32-RANGE RANGE-FORM ENDOF
      int64 OF INT64-RANGE RANGE-FORM ENDOF
      decimal OF
         s" a number with an optional sign and fraction, such as `-1.50`" SAY
      ENDOF
      double OF FLOATING-FORM ENDOF
      single OF FLOATING-FORM ENDOF
      guid OF
         s" a GUID, 8-4-4-4-12 hex digits joined by `-`, such as `0050568d-393c-1ed4-9d97-e2a6e1c5e8a1`"
         SAY
      ENDOF
      binary OF v2 BINARY-FORM ENDOF
      date-time OF STAMP-FORM ENDOF
      date-time-offset OF v2 if STAMP-FORM else ZONED-FORM then ENDOF
      time OF
         s" a time of day `hh:mm:ss[.f]`, `24:00:00` the end of the day, such as `10:30:00`"
         SAY
      ENDOF
      date OF
         s" an ISO 8601 date `yyyy-mm-dd`, such as `2026-12-01`" SAY
      ENDOF
      time-of-day OF CLOCK-FORM ENDOF
      duration OF
         s" an ISO 8601 duration `[-]P[nD][T[nH][nM][n[.f]S]]` with one part at least, such as `P1DT2H`"
         SAY
      ENDOF
      enumeration OF
         p PROPERTY-ENUM-TYPE @ MATCH nullable
            none OF ENDOF
            some OF ENUM-FORM ENDOF
         ;MATCH
      ENDOF
      undeclared OF s" response.f: a written property's type is undeclared" EXIT-STATUS:INTERNAL die ENDOF
   ;MATCH ;

: FORM ( ^property -- )
   {: p:^ :}
   p PROPERTY-KIND @ MATCH option
      none OF s" response.f: a written property has no kind" EXIT-STATUS:INTERNAL die ENDOF
      some OF p swap p PROPERTY-OWNER @ TYPE-V2? KIND-FORM ENDOF
   ;MATCH ;

: MEMBER-NAMED ( str -- ) s" member " SAY SAY-QUOTED ;

\ `member `NAME`` for P, or `parameter `NAME` of `OPERATION`` for an
\ operation's, whose holder is named after it.
: SUBJECT ( ^property -- )
   {: p:^ :}
   p PROPERTY-PARAMETER @ 0= if p PROPERTY-NAME @ MEMBER-NAMED exit then
   s" parameter " SAY p PROPERTY-NAME @ SAY-QUOTED
   s"  of " SAY p PROPERTY-OWNER @ ENTITY-TYPE-NAME @ SAY-QUOTED ;

\ `expected a `TYPE` value WHERE SUBJECT, found `V`; give `.
: VALUE-START ( JSON:value str str ^property -- )
   {: v type:str where:str p:^ :}
   s" expected a " SAY type SAY-QUOTED
   where SAY p SUBJECT
   v FOUND-VALUE
   REASON:FIX s" give " SAY ;

\ V does not fit P's type, or is null where P is not nullable; an element of
\ P's collection when EACH is true.
: VALUE-WRONG ( JSON:value ^property bool -- )
   {: v p:^ each:bool :}
   p PROPERTY-NAME @ {: name:str :}
   [: each if
         v p PROPERTY-TYPE @ COLLECTION drop s"  value in " p VALUE-START
         s" each element of " SAY
      else
         v p PROPERTY-TYPE @ s"  value for " p VALUE-START
      then
      name SAY-QUOTED s"  " SAY p FORM ;] BODY-REJECT ;

: COMPLEX-WRONG ( JSON:value ^property -- )
   {: v p:^ :}
   p PROPERTY-NAME @ {: name:str :}
   [: v p PROPERTY-TYPE @ s"  value for " p VALUE-START
      name SAY-QUOTED s"  " SAY p COMPLEX-TYPE OBJECT-FIX ;] BODY-REJECT ;

\ A collection's array: of objects of a complex type, or of values of a
\ primitive one.
: MANY-WRONG ( JSON:value ^property -- )
   {: v p:^ :}
   p PROPERTY-NAME @ {: name:str :}
   [: v p PROPERTY-TYPE @ s"  value for " p VALUE-START
      name SAY-QUOTED s"  " SAY
      p COMPLEX? if p COMPLEX-TYPE OBJECTS-FIX
      else s" an array of values, each " SAY p FORM then ;] BODY-REJECT ;

: NAV-WRONG ( JSON:value ^navigation -- )
   {: v n:^ :}
   n NAVIGATION-NAME @ {: name:str :}
   n NAVIGATION-TARGET-TYPE @ {: t:^ :}
   [: s" expected " SAY
      n TO-MANY? if s" an array of records of " else s" a record of " then
      SAY t ENTITY-TYPE-NAME @ SAY-QUOTED
      s"  for navigation " SAY name SAY-QUOTED
      v FOUND-VALUE
      REASON:FIX s" give " SAY name SAY-QUOTED s"  " SAY
      n TO-MANY? if t OBJECTS-FIX else t OBJECT-FIX then ;] BODY-REJECT ;

\ An element of the array of records of T member NAME holds: a navigation's,
\ or, T complex, which no navigation targets, the collection property P's.
: RECORD-WRONG ( JSON:value str ^entity-type ^property -- )
   {: v name:str t:^ p:^ :}
   [: s" expected a record of " SAY t ENTITY-TYPE-NAME @ SAY-QUOTED
      s"  in " SAY
      t ENTITY-TYPE-COMPLEX @ if p SUBJECT else name MEMBER-NAMED then
      v FOUND-VALUE
      REASON:FIX s" give each element of " SAY name SAY-QUOTED s"  " SAY
      t OBJECT-FIX ;] BODY-REJECT ;

: NOT-RECORD ( JSON:value ^entity-type -- )
   {: v t:^ :}
   [: s" expected a record of " SAY t ENTITY-TYPE-NAME @ SAY-QUOTED
      v FOUND-VALUE
      REASON:FIX s" give WIRE-ENTITY " SAY t OBJECT-FIX ;] BODY-REJECT ;

: LACKED ( str ^entity-type -- )
   {: name:str t:^ :}
   [: s" expected a property or navigation property of " SAY
      t ENTITY-TYPE-NAME @ SAY-QUOTED
      REASON:FOUND s" member " SAY name QUOTE
      REASON:FIX s" remove " SAY name QUOTE
      s" , or name a member " SAY t ENTITY-TYPE-NAME @ SAY-QUOTED
      s"  declares or inherits" SAY ;] BODY-REJECT ;

: UNWRITTEN ( ^property -- )
   {: p:^ :}
   [: s" expected a type WIRE-ENTITY writes for member " SAY
      p PROPERTY-NAME @ SAY-QUOTED
      REASON:FOUND p PROPERTY-TYPE @ SAY-QUOTED
      REASON:FIX s" leave " SAY p PROPERTY-NAME @ SAY-QUOTED
      s"  out: WIRE-ENTITY does not write that type" SAY ;] BODY-REJECT ;

: UNDECLARED ( ^property -- )
   {: p:^ :}
   [: s" expected a type the document declares for " SAY p SUBJECT
      REASON:FOUND p PROPERTY-TYPE @ SAY-QUOTED
      REASON:FIX s" give METADATA a document that declares " SAY
      p PROPERTY-TYPE @ SAY-QUOTED ;] BODY-REJECT ;

\ Text checks. A chain of key.f's scanners throws E-KEY where the text does
\ not fit; FITS? answers whether it fits.

: FITS? ( str [ str -- ] -- bool )
   {: s:str q :}
   [: s q execute ;] catch {: code:n :}
   code E-KEY = if false exit then
   code 0<> if code throw then
   true ;

\ The value of LEN digits at AT, which a scanner has read.
: DIGITS@ ( str n n -- n )
   {: s:str at:n len:n :}
   0 len 0 ?do 10 * s STR:DATA at + i + c@ [char] 0 - + loop ;

\ Two digits at AT, their value at most MOST.
: UPTO ( str n n -- str n )
   {: s:str at:n most:n :}
   s at s" dd" SHAPE {: t:str next:n :}
   s at 2 DIGITS@ most <= FITS
   t next ;

\ A Gregorian date `yyyy-mm-dd` at AT.
: YMD ( str n -- str n )
   {: s:str at:n :}
   s at s" dddd-dd-dd" SHAPE {: t:str next:n :}
   s STR:DATA at + DATE:LEN >str DATE:PARSE-YMD MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH FITS
   t next ;

\ The ABNF's timeOfDayValue `hh:mm[:ss[.f]]`, a second 60 included.
: DAYTIME ( str n -- str n )
   23 UPTO [char] : PAST 59 UPTO {: s:str at:n :}
   s at [char] : PEEK? 0= if s at exit then
   s at 1+ 60 UPTO FRACTION ;

\ `Z`, or `+hh:mm` or `-hh:mm`.
: UTC-OFFSET ( str n -- str n )
   {: s:str at:n :}
   s at [char] Z PEEK? if s at 1+ exit then
   s at [char] - PEEK? s at [char] + PEEK? or FITS
   s at 1+ 23 UPTO [char] : PAST 59 UPTO ;

\ An optional `.` and one to three digits.
: MILLIS ( str n -- str n )
   {: s:str at:n :}
   s at [char] . PEEK? 0= if s at exit then
   s at 1+ DIGIT-RUN {: t:str end:n :}
   end at - 4 <= FITS
   t end ;

: V4-DATE? ( str -- bool ) [: 0 YMD WHOLE ;] FITS? ;
: V4-CLOCK? ( str -- bool ) [: 0 DAYTIME WHOLE ;] FITS? ;
: V4-STAMP? ( str -- bool )
   [: 0 YMD [char] T PAST DAYTIME UTC-OFFSET WHOLE ;] FITS? ;
: V4-DURATION? ( str -- bool ) [: DURATION ;] FITS? ;

\ The epoch day of Y M D in the reform calendar: Gregorian from 1582-10-15,
\ Julian before it, whose day is the Gregorian day of the same numbers plus
\ the calendars' difference in the year from March on.
: REFORM-DAYS ( n n n -- n )
   {: y:n m:n d:n :}
   y m d DATE:YMD>DAYS {: g:n :}
   y 10000 * m 100 * + d + 15821015 >= if g exit then
   m 2 <= if y 1- else y then {: yy:n :}
   yy 100 FLOORED drop yy 400 FLOORED drop - 2 - g + ;

\ The milliseconds of the date at the text's start, MS into the day; none
\ for a month, day or date the reform calendar does not have, found by
\ writing the day back.
: REFORM-MS ( str n ^VEC:vector<u8> -- option<n> )
   {: s:str ms:n out:^ :}
   s 5 2 DIGITS@ {: m:n :}  s 8 2 DIGITS@ {: d:n :}
   m 1 < m 12 > or d 1 < or d 31 > or if OPTION:NONE exit then
   s 0 4 DIGITS@ m d REFORM-DAYS {: day:n :}
   out DATE:LEN VEC:RESIZE
   day out VEC:BYTES STR:DATA DATE:LEN DATE:FORMAT-REFORM-YMD
   s STR:DATA DATE:LEN >str STR:= 0= if OPTION:NONE exit then
   day MS-DAY * ms + OPTION:SOME ;

\ The milliseconds into the day of `yyyy-mm-ddThh:mm:ss[.fff]Z`.
: CLOCK-MS ( str -- n )
   {: s:str :}
   s 11 2 DIGITS@ 3600 *  s 14 2 DIGITS@ 60 * +  s 17 2 DIGITS@ +
   1000 * {: ms:n :}
   s STR:LEN 20 = if ms exit then
   s STR:LEN 21 - {: k:n :}
   s 20 k DIGITS@ 3 k - 0 ?do 10 * loop ms + ;

\ The UTC milliseconds of `yyyy-mm-dd`, at midnight, or of
\ `yyyy-mm-ddThh:mm:ss[.fff]Z`, in the reform calendar; none for any other.
: UTC-MS ( str ^VEC:vector<u8> -- option<n> )
   {: s:str out:^ :}
   s [: 0 s" dddd-dd-dd" SHAPE WHOLE ;] FITS? if s 0 out REFORM-MS exit then
   s [: 0 s" dddd-dd-ddT" SHAPE 23 UPTO [char] : PAST 59 UPTO
      [char] : PAST 59 UPTO MILLIS [char] Z PAST WHOLE ;] FITS? 0= if
      OPTION:NONE exit
   then
   s s CLOCK-MS out REFORM-MS ;

\ V2's time of day `hh:mm:ss[.f]`, or `24:00:00` and a fraction of zeros.
: V2-CLOCK? ( str -- bool )
   {: s:str :}
   s [: 0 s" dd:dd:dd" SHAPE FRACTION WHOLE ;] FITS? 0= if false exit then
   s 0 2 DIGITS@ {: h:n :}  s 3 2 DIGITS@ {: m:n :}  s 6 2 DIGITS@ {: sec:n :}
   h 24 = if
      m 0= sec 0= and s STR:DATA 8 + s STR:LEN 8 - >str ZEROS? and exit
   then
   h 24 < m 60 < and sec 60 < and ;

\ Standard base64 with its padding, V2's Edm.Binary.
: STANDARD-CHECK ( str ^u8 NUMBER:alloc-byte-len -- )
   MEM:ALLOCATION>SPAN [: BASE64:DECODE ;] DECODED-LEN drop ;

: BASE64? ( str -- bool )
   [: dup STR:LEN DECODE-ROOM [: STANDARD-CHECK ;] MEM:WITH-BYTES ;] FITS? ;

\ base64url, its `=` padding optional, V4's Edm.Binary.
: URL-TEXT ( str -- )
   {: s:str :}
   s s STR:LEN 3 and 0= s STR:LEN 0 > and if UNPAD UNPAD then
   dup STR:LEN DECODE-ROOM [: URL-CHECK ;] MEM:WITH-BYTES ;

: BASE64URL? ( str -- bool ) [: URL-TEXT ;] FITS? ;

\ One member name of E, or a flags type's names joined by `,`.
: MEMBERS? ( ^enum-type str -- bool )
   {: e:^ s:str :}
   e ENUM-TYPE-FLAGS @ if s [: e swap FLAGS ;] FITS? exit then
   e s MEMBER-OF? ;

: SPECIAL? ( str -- bool )
   {: s:str :}
   s s" INF" STR:= s s" -INF" STR:= or s s" NaN" STR:= or ;

\ The index past the zeros from AT on that a digit follows.
: LEAD-END ( str n -- n )
   {: s:str at:n :}
   at begin
      dup 1+ s STR:LEN < if
         dup s STR:DATA + c@ [char] 0 =
         over 1+ s STR:DATA + c@ STR:DIGIT? and
      else false then
   while 1+ repeat ;

\ A number's text as a JSON number: no `+` and no zero leading a digit.
: NUMBER-RAW ( ^JSON:writer str ^VEC:vector<u8> -- ^JSON:writer )
   {: s:str out:^ :}
   out 0 VEC:RESIZE
   s 0 [char] - PEEK? if s" -" out VEC:APPEND then
   s 0 [char] - PEEK? s 0 [char] + PEEK? or if 1 else 0 then {: at:n :}
   s at LEAD-END {: from:n :}
   s STR:DATA from + s STR:LEN from - >str out VEC:APPEND
   out VEC:BYTES JSON:WRITE-RAW ;

\ The frames.

\ An open container: a record, an array of records, a primitive
\ collection's array, one read past inside a rejected one, or one rejected.
ENUM wire-nest DERIVE eq record list values skip wrong ;ENUM

\ What a value is read as: a primitive property's value, a complex one's, a
\ collection's, a navigation's, an element of an array of records or of a
\ primitive collection, or nothing, read past.
ENUM wire-slot DERIVE eq
   value complex many nav record element skipped
;ENUM

\ A frame holds the member being read, its name and its property or
\ navigation; a record or records frame has the records' type; a wrong
\ frame rejects its container as its `fault`.
STRUCTURE wire-frame DERIVE addr
   FIELD nest wire-nest
   FIELD type ^entity-type
   FIELD slot wire-slot
   FIELD fault wire-slot
   FIELD name str
   FIELD property ^property
   FIELD navigation ^navigation
   FIELD count n   \ the records opened in a records frame
   FIELD place n   \ the length of EACH-WIRED's place once the frame opened
   FIELD set nullable<entity-set>   \ the records' set
   FIELD required nullable<path>    \ and the paths they must name
;STRUCTURE

STRUCTURE wire DERIVE addr
   FIELD frames ^VEC:vector<wire-frame>
   FIELD type ^entity-type
   FIELD text ^VEC:vector<u8>
;STRUCTURE

CAST: >WIRE ( ^u8 -- ^wire )

: DEPTH ( ^wire -- n ) WIRE-FRAMES @ VEC:COUNT ;

: INNER ( ^wire -- ^wire-frame )
   WIRE-FRAMES @ {: v:^ :} v v VEC:COUNT 1- VEC:AT ;

\ A new innermost frame, a copy of the one around it; frames read before it
\ are read afresh, as it may move them.
: PUSH-FRAME ( ^wire -- ^wire-frame )
   WIRE-FRAMES @ {: v:^ :}
   v VEC:PUSH {: f:^ :}
   v VEC:COUNT 1 > if v v VEC:COUNT 2 - VEC:AT @ f ! then
   f ;

: DESCEND ( ^wire wire-nest ^entity-type wire-slot -- )
   {: c:^ kind:wire-nest t:^ s:wire-slot :}
   c PUSH-FRAME {: f:^ :}
   kind f WIRE-FRAME-NEST !  t f WIRE-FRAME-TYPE !  s f WIRE-FRAME-SLOT !
   0 f WIRE-FRAME-COUNT ! ;

: READ-PAST ( ^wire wire-nest wire-slot -- )
   {: c:^ kind:wire-nest fault:wire-slot :}
   c PUSH-FRAME {: f:^ :}
   kind f WIRE-FRAME-NEST !  fault f WIRE-FRAME-FAULT !
   WIRE-SLOT-SKIPPED f WIRE-FRAME-SLOT ! ;

: READ-WRONG ( ^wire wire-slot -- ) WIRE-NEST-WRONG swap READ-PAST ;
: READ-SKIP ( ^wire -- ) WIRE-NEST-SKIP WIRE-SLOT-SKIPPED READ-PAST ;

\ Rejects V, read as the slot S of the frame's member.
: FAULT ( JSON:value ^wire-frame wire-slot -- )
   {: v f:^ s:wire-slot :}
   f WIRE-FRAME-PROPERTY @ {: p:^ :}
   s MATCH wire-slot
      value OF v p false VALUE-WRONG ENDOF
      element OF v p true VALUE-WRONG ENDOF
      complex OF v p COMPLEX-WRONG ENDOF
      many OF v p MANY-WRONG ENDOF
      nav OF v f WIRE-FRAME-NAVIGATION @ NAV-WRONG ENDOF
      record OF
         v f WIRE-FRAME-NAME @ f WIRE-FRAME-TYPE @ p RECORD-WRONG
      ENDOF
      skipped OF ENDOF
   ;MATCH ;

\ Rejects V as the frame's slot.
: WRONG-IN ( JSON:value ^wire-frame -- )
   {: v f:^ :}
   v f f WIRE-FRAME-SLOT @ FAULT ;

: MEMBER-KEY ( ^JSON:writer ^wire-frame -- ^JSON:writer )
   {: f:^ :}
   JSON:WRITE-COMMA f WIRE-FRAME-NAME @ JSON:WRITE-KEY ;

: V2-FRAME? ( ^wire-frame -- bool )
   WIRE-FRAME-PROPERTY @ PROPERTY-OWNER @ TYPE-V2? ;

\ Values.

\ Runs BODY on the value's text: a string's decoded, another's as written.
: WITH-TEXT ( R JSON:value [ R &str -- S ] -- S )
   {: v body :}
   v JSON:STRING? if v body JSON:WITH-STRING exit then
   v JSON:TEXT$ body execute ;

: NUMERIC? ( JSON:value -- bool )
   {: v :}
   v JSON:STRING? v JSON:NUMBER? or ;

\ A string whose decoded text OK? takes, written as given.
: GIVEN ( ^JSON:writer JSON:value ^wire-frame [ str -- bool ] -- ^JSON:writer )
   {: v f:^ ok? :}
   v JSON:STRING? 0= if v f WRONG-IN then
   v [: ok? execute ;] JSON:WITH-STRING {: good:bool :}
   good 0= if v f WRONG-IN then
   v COPIED ;

: BOOLEAN-VALUE ( ^JSON:writer JSON:value ^wire-frame -- ^JSON:writer )
   {: v f:^ :}
   v JSON:BOOL? 0= if v f WRONG-IN then
   v COPIED ;

\ An integer from LO to HI, none for other text.
: IN-RANGE ( str n n -- option<n> )
   {: s:str lo:n hi:n :}
   s STR:>NUMBER? MATCH option
      none OF OPTION:NONE ENDOF
      some OF
         {: n:n :}
         n lo >= n hi <= and if n OPTION:SOME else OPTION:NONE then
      ENDOF
   ;MATCH ;

\ An integer from LO to HI, a JSON number or a string of its digits,
\ written as a JSON string when QUOTED, else as a number.
: INTEGER-VALUE ( ^JSON:writer JSON:value ^wire-frame n n bool -- ^JSON:writer )
   {: v f:^ lo:n hi:n quoted:bool :}
   v NUMERIC? 0= if v f WRONG-IN then
   v [: lo hi IN-RANGE ;] WITH-TEXT MATCH option
      none OF v f WRONG-IN ENDOF
      some OF
         {: n:n :}
         quoted if n FMT:INT$ JSON:WRITE-STRING else n JSON:WRITE-INT then
      ENDOF
   ;MATCH ;

\ A number SCAN reads, `INF`, `-INF` or `NaN` too when SPECIAL: V2 writes
\ its text as a string, V4 as a JSON number, the three as strings.
: NUMERAL-TEXT ( ^JSON:writer str JSON:value ^wire-frame ^wire [ str -- ] bool -- ^JSON:writer )
   {: s:str v f:^ c:^ scan special:bool :}
   v JSON:STRING? s SPECIAL? and special and if s JSON:WRITE-STRING exit then
   s scan FITS? 0= if v f WRONG-IN then
   f V2-FRAME? if s JSON:WRITE-STRING exit then
   s c WIRE-TEXT @ NUMBER-RAW ;

: NUMERAL ( ^JSON:writer JSON:value ^wire-frame ^wire [ str -- ] bool -- ^JSON:writer )
   {: v f:^ c:^ scan special:bool :}
   v NUMERIC? 0= if v f WRONG-IN then
   v [: v f c scan special NUMERAL-TEXT ;] WITH-TEXT ;

: STAMP-WRITTEN ( ^JSON:writer n ^VEC:vector<u8> -- ^JSON:writer )
   {: ms:n out:^ :}
   out 0 VEC:RESIZE  ms out MS>DATE-TIME
   out VEC:BYTES JSON:WRITE-STRING ;

\ V2's Edm.DateTime or Edm.DateTimeOffset, written `/Date(ms)/`.
: STAMP-VALUE ( ^JSON:writer JSON:value ^wire-frame ^wire -- ^JSON:writer )
   {: v f:^ c:^ :}
   v JSON:STRING? 0= if v f WRONG-IN then
   v [: c WIRE-TEXT @ UTC-MS ;] JSON:WITH-STRING MATCH option
      none OF v f WRONG-IN ENDOF
      some OF c WIRE-TEXT @ STAMP-WRITTEN ENDOF
   ;MATCH ;

: PART ( ^JSON:writer str n n -- ^JSON:writer )
   {: s:str at:n len:n :}
   s STR:DATA at + len >str JSON:WRITE-STRING-PART ;

\ V2's Edm.Time `hh:mm:ss[.f]`, written `PThhHmmMss[.f]S`.
: DURATION-TEXT ( ^JSON:writer str JSON:value ^wire-frame -- ^JSON:writer )
   {: s:str v f:^ :}
   s V2-CLOCK? 0= if v f WRONG-IN then
   JSON:WRITE-STRING-START s" PT" JSON:WRITE-STRING-PART
   s 0 2 PART s" H" JSON:WRITE-STRING-PART
   s 3 2 PART s" M" JSON:WRITE-STRING-PART
   s 6 s STR:LEN 6 - PART s" S" JSON:WRITE-STRING-PART
   JSON:WRITE-STRING-END ;

: TIME-VALUE ( ^JSON:writer JSON:value ^wire-frame -- ^JSON:writer )
   {: v f:^ :}
   v JSON:STRING? 0= if v f WRONG-IN then
   v [: v f DURATION-TEXT ;] JSON:WITH-STRING ;

: ENUM-VALUE ( ^JSON:writer JSON:value ^wire-frame -- ^JSON:writer )
   {: v f:^ :}
   f WIRE-FRAME-PROPERTY @ PROPERTY-ENUM-TYPE @ MATCH nullable
      none OF s" response.f: an enumeration property has no enumeration type" EXIT-STATUS:INTERNAL die ENDOF
      some OF {: e:^ :} v f [: e swap MEMBERS? ;] GIVEN ENDOF
   ;MATCH ;

\ V4's Edm.DateTimeOffset as given, V2's as `/Date(ms)/`.
: OFFSET-VALUE ( ^JSON:writer JSON:value ^wire-frame ^wire -- ^JSON:writer )
   {: v f:^ c:^ :}
   f V2-FRAME? if v f c STAMP-VALUE exit then
   v f [: V4-STAMP? ;] GIVEN ;

: BINARY-VALUE ( ^JSON:writer JSON:value ^wire-frame -- ^JSON:writer )
   {: v f:^ :}
   f V2-FRAME? if v f [: BASE64? ;] GIVEN exit then
   v f [: BASE64URL? ;] GIVEN ;

\ A value of the frame's property, no null, of the kind K.
: KIND-VALUE ( ^JSON:writer JSON:value ^wire-frame ^wire key-kind -- ^JSON:writer )
   {: v f:^ c:^ k:key-kind :}
   f V2-FRAME? {: v2:bool :}
   k MATCH key-kind
      string OF
         v f [: f WIRE-FRAME-PROPERTY @ swap LONGER? 0= ;] GIVEN
      ENDOF
      boolean OF v f BOOLEAN-VALUE ENDOF
      byte OF v f BYTE-RANGE false INTEGER-VALUE ENDOF
      sbyte OF v f SBYTE-RANGE false INTEGER-VALUE ENDOF
      int16 OF v f INT16-RANGE false INTEGER-VALUE ENDOF
      int32 OF v f INT32-RANGE false INTEGER-VALUE ENDOF
      int64 OF v f INT64-RANGE v2 INTEGER-VALUE ENDOF
      decimal OF v f c [: DECIMAL ;] false NUMERAL ENDOF
      double OF v f c [: FLOAT ;] true NUMERAL ENDOF
      single OF v f c [: FLOAT ;] true NUMERAL ENDOF
      guid OF v f [: UUID:TEXT? ;] GIVEN ENDOF
      binary OF v f BINARY-VALUE ENDOF
      date-time OF v f c STAMP-VALUE ENDOF
      date-time-offset OF v f c OFFSET-VALUE ENDOF
      time OF v f TIME-VALUE ENDOF
      date OF v f [: V4-DATE? ;] GIVEN ENDOF
      time-of-day OF v f [: V4-CLOCK? ;] GIVEN ENDOF
      duration OF v f [: V4-DURATION? ;] GIVEN ENDOF
      enumeration OF v f ENUM-VALUE ENDOF
      undeclared OF s" response.f: a written property's type is undeclared" EXIT-STATUS:INTERNAL die ENDOF
   ;MATCH ;

\ A value of the frame's primitive property, or an element of its
\ collection: null where the property is not declared Nullable="false".
: SCALAR-VALUE ( ^JSON:writer JSON:value ^wire-frame ^wire -- ^JSON:writer )
   {: v f:^ c:^ :}
   f WIRE-FRAME-PROPERTY @ {: p:^ :}
   v JSON:NULL? if
      p PROPERTY-NULLABLE @ 0= if v f WRONG-IN then
      JSON:WRITE-NULL exit
   then
   p PROPERTY-KIND @ MATCH option
      none OF s" response.f: a written property has no kind" EXIT-STATUS:INTERNAL die ENDOF
      some OF {: k:key-kind :} v f c k KIND-VALUE ENDOF
   ;MATCH ;

\ A complex property's scalar: null where it is not declared Nullable="false".
: NULL-ONLY ( ^JSON:writer JSON:value ^wire-frame -- ^JSON:writer )
   {: v f:^ :}
   v JSON:NULL? f WIRE-FRAME-PROPERTY @ PROPERTY-NULLABLE @ and 0= if
      v f WRONG-IN
   then
   f MEMBER-KEY JSON:WRITE-NULL ;

\ Comparison.

: TEXTS ( JSON:value JSON:value [ &str &str -- bool ] -- bool )
   {: a b body :}
   a [: b [: body execute ;] WITH-TEXT ;] WITH-TEXT ;

\ Whether both options hold numbers, and other ones.
: OTHER-SOME? ( option<n> option<n> -- bool )
   {: a:option<n> b:option<n> :}
   a MATCH option
      none OF false ENDOF
      some OF
         {: x:n :}
         b MATCH option
            none OF false ENDOF
            some OF x <> ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: BOOLS-OTHER? ( JSON:value JSON:value -- bool )
   {: a b :}
   a JSON:BOOL? b JSON:BOOL? and 0= if false exit then
   a JSON:>BOOL if b JSON:>BOOL 0= exit then
   b JSON:>BOOL ;

: STRINGS-OTHER? ( JSON:value JSON:value -- bool )
   {: a b :}
   a JSON:STRING? b JSON:STRING? and 0= if false exit then
   a b [: STR:= 0= ;] TEXTS ;

: GUIDS-OTHER? ( str str -- bool )
   {: a:str b:str :}
   a UUID:TEXT? b UUID:TEXT? and 0= if false exit then
   a b STR:=CI 0= ;

: RANGE-OTHER? ( str str n n -- bool )
   {: a:str b:str lo:n hi:n :}
   a lo hi IN-RANGE b lo hi IN-RANGE OTHER-SOME? ;

\ Whether both are integers from LO to HI, and other ones.
: INTEGERS-OTHER? ( JSON:value JSON:value n n -- bool )
   {: a b lo:n hi:n :}
   a b [: lo hi RANGE-OTHER? ;] TEXTS ;

\ Whether text B's number differs from X's; a text NUMBER:FROM rejects
\ throws.
: NUMBER-OTHER? ( ^NUMBER:number str -- bool )
   {: x:^ b:str :}
   b HEAP:ALLOCATOR NUMBER:FROM {: y:^ :}
   x y NUMBER:SAME? 0=  y NUMBER:DELETE ;

: NUMBERS-OTHER? ( str str -- bool )
   {: a:str b:str :}
   a HEAP:ALLOCATOR NUMBER:FROM {: x:^ :}
   [: x b NUMBER-OTHER? ;] [: x NUMBER:DELETE ;] finally ;

\ Whether both are Edm.Decimal numerals, and of other values; false for
\ one NUMBER:FROM rejects as E-TEXT.
: DECIMALS-OTHER? ( str str -- bool )
   {: a:str b:str :}
   a [: DECIMAL ;] FITS? b [: DECIMAL ;] FITS? and 0= if
      false exit
   then
   false [: drop a b NUMBERS-OTHER? ;] catch {: code:n :}
   code 0= if exit then
   drop code NUMBER:E-TEXT <> if code throw then
   false ;

\ The UTC milliseconds of a date yyyy-mm-dd, at midnight, or of a
\ timestamp DATE:PARSE-INSTANT-MS reads.
: V4-INSTANT ( str -- option<n> )
   {: s:str :}
   s DATE:PARSE-YMD MATCH option
      none OF s DATE:PARSE-INSTANT-MS ENDOF
      some OF MS-DAY * OPTION:SOME ENDOF
   ;MATCH ;

: V2-INSTANT ( str -- option<n> )
   {: s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   [: s out UTC-MS ;] [: out VEC:DELETE ;] finally ;

\ The UTC milliseconds of `/Date(ms)/` or of an ISO 8601 text, V2's in
\ the reform calendar WIRE-ENTITY writes it by, V4's in the Gregorian.
: INSTANT ( str bool -- option<n> )
   {: s:str v2:bool :}
   s DATE-TIME>MS MATCH option
      none OF v2 if s V2-INSTANT else s V4-INSTANT then ENDOF
      some OF OPTION:SOME ENDOF
   ;MATCH ;

: INSTANTS-OTHER? ( str str bool -- bool )
   {: a:str b:str v2:bool :}
   a v2 INSTANT b v2 INSTANT OTHER-SOME? ;

: STAMPS-OTHER? ( ^property JSON:value JSON:value -- bool )
   {: p:^ a b :}
   p PROPERTY-OWNER @ TYPE-V2? {: v2:bool :}
   a b [: v2 INSTANTS-OTHER? ;] TEXTS ;

\ The whole seconds into the day of V2's duration, or of `hh:mm[:ss[.f]]`
\ V2-CLOCK? or V4-CLOCK? takes.
: CLOCK-SECONDS ( str -- option<n> )
   {: s:str :}
   s s" PT" STR:STARTS-WITH? if s TIME-SECONDS exit then
   s V2-CLOCK? s V4-CLOCK? or 0= if OPTION:NONE exit then
   s 0 2 DIGITS@ 3600 *  s 3 2 DIGITS@ 60 * +
   s STR:LEN 5 > if s 6 2 DIGITS@ + then OPTION:SOME ;

: CLOCKS-OTHER? ( str str -- bool )
   {: a:str b:str :}
   a CLOCK-SECONDS b CLOCK-SECONDS OTHER-SOME? ;

\ Whether A and B, neither null, are known to differ as values of kind K;
\ a Double or Single held in binary need not read back as the decimal sent.
: KIND-OTHER? ( ^property JSON:value JSON:value key-kind -- bool )
   {: p:^ a b k:key-kind :}
   k MATCH key-kind
      string OF a b STRINGS-OTHER? ENDOF
      boolean OF a b BOOLS-OTHER? ENDOF
      guid OF a b [: GUIDS-OTHER? ;] TEXTS ENDOF
      byte OF a b BYTE-RANGE INTEGERS-OTHER? ENDOF
      sbyte OF a b SBYTE-RANGE INTEGERS-OTHER? ENDOF
      int16 OF a b INT16-RANGE INTEGERS-OTHER? ENDOF
      int32 OF a b INT32-RANGE INTEGERS-OTHER? ENDOF
      int64 OF a b INT64-RANGE INTEGERS-OTHER? ENDOF
      decimal OF a b [: DECIMALS-OTHER? ;] TEXTS ENDOF
      date-time OF p a b STAMPS-OTHER? ENDOF
      date-time-offset OF p a b STAMPS-OTHER? ENDOF
      date OF p a b STAMPS-OTHER? ENDOF
      time OF a b [: CLOCKS-OTHER? ;] TEXTS ENDOF
      time-of-day OF a b [: CLOCKS-OTHER? ;] TEXTS ENDOF
      double OF false ENDOF
      single OF false ENDOF
      binary OF false ENDOF
      duration OF false ENDOF
      enumeration OF false ENDOF
      undeclared OF false ENDOF
   ;MATCH ;

public

\ Whether A and B, values of P, are known to differ as values of its type.
: OTHER-VALUE? ( ^property JSON:value JSON:value -- bool )
   {: p:^ a b :}
   a JSON:NULL? {: an:bool :}  b JSON:NULL? {: bn:bool :}
   an bn or if an bn and 0= exit then
   p PROPERTY-KIND @ MATCH option
      none OF false ENDOF
      some OF {: k:key-kind :} p a b k KIND-OTHER? ENDOF
   ;MATCH ;

private

\ Members.

\ Rejects a property of a type WIRE-ENTITY does not write or the document
\ does not declare.
: WRITTEN ( ^property -- )
   {: p:^ :}
   p PROPERTY-KIND @ MATCH option
      none OF p UNWRITTEN ENDOF
      some OF KEY-KIND-UNDECLARED KEY-KIND-EQ if p UNDECLARED then ENDOF
   ;MATCH ;

: VALUE-SLOT ( ^property -- wire-slot )
   {: p:^ :}
   p COMPLEX? 0= if p WRITTEN then
   p PROPERTY-MANY @ if WIRE-SLOT-MANY exit then
   p COMPLEX? if WIRE-SLOT-COMPLEX exit then
   WIRE-SLOT-VALUE ;

: PROPERTY-SLOT ( ^property ^wire-frame -- )
   {: p:^ f:^ :}
   p f WIRE-FRAME-PROPERTY !
   p PROPERTY-NAME @ f WIRE-FRAME-NAME !
   p VALUE-SLOT f WIRE-FRAME-SLOT ! ;

: NAVIGATION-SLOT ( str ^wire-frame -- )
   {: name:str f:^ :}
   f WIRE-FRAME-TYPE @ {: t:^ :}
   t name FIND-NAVIGATION MATCH nullable
      none OF name t LACKED ENDOF
      some OF
         {: n:^ :}
         n f WIRE-FRAME-NAVIGATION !
         n NAVIGATION-NAME @ f WIRE-FRAME-NAME !
         WIRE-SLOT-NAV f WIRE-FRAME-SLOT !
      ENDOF
   ;MATCH ;

\ The member NAME of a record of the frame's type.
: BODY-MEMBER ( str ^wire-frame -- )
   {: name:str f:^ :}
   f WIRE-FRAME-TYPE @ name FIND-PROPERTY MATCH nullable
      none OF name f NAVIGATION-SLOT ENDOF
      some OF f PROPERTY-SLOT ENDOF
   ;MATCH ;

\ Events.

: OPEN-NAV ( ^JSON:writer ^wire ^wire-frame -- ^JSON:writer )
   {: c:^ f:^ :}
   f WIRE-FRAME-NAVIGATION @ {: n:^ :}
   n TO-MANY? if c WIRE-SLOT-NAV READ-WRONG exit then
   f MEMBER-KEY JSON:WRITE-OBJECT-START
   c WIRE-NEST-RECORD n NAVIGATION-TARGET-TYPE @ WIRE-SLOT-SKIPPED DESCEND ;

: OPEN-NAVS ( ^JSON:writer ^wire ^wire-frame -- ^JSON:writer )
   {: c:^ f:^ :}
   f WIRE-FRAME-NAVIGATION @ {: n:^ :}
   n TO-MANY? 0= if c WIRE-SLOT-NAV READ-WRONG exit then
   f MEMBER-KEY JSON:WRITE-ARRAY-START
   c WIRE-NEST-LIST n NAVIGATION-TARGET-TYPE @ WIRE-SLOT-RECORD DESCEND ;

\ A collection property's array: records of its complex type, or values.
: OPEN-MANY ( ^JSON:writer ^wire ^wire-frame -- ^JSON:writer )
   {: c:^ f:^ :}
   f WIRE-FRAME-PROPERTY @ {: p:^ :}
   f MEMBER-KEY JSON:WRITE-ARRAY-START
   p COMPLEX? if
      c WIRE-NEST-LIST p COMPLEX-TYPE WIRE-SLOT-RECORD DESCEND exit
   then
   c WIRE-NEST-VALUES f WIRE-FRAME-TYPE @ WIRE-SLOT-ELEMENT DESCEND ;

: OPEN-COMPLEX ( ^JSON:writer ^wire ^wire-frame -- ^JSON:writer )
   {: c:^ f:^ :}
   f MEMBER-KEY JSON:WRITE-OBJECT-START
   c WIRE-NEST-RECORD f WIRE-FRAME-PROPERTY @ COMPLEX-TYPE
   WIRE-SLOT-SKIPPED DESCEND ;

: OPEN-RECORD-IN ( ^JSON:writer ^wire ^wire-frame -- ^JSON:writer )
   {: c:^ f:^ :}
   1 f WIRE-FRAME-COUNT +!
   JSON:WRITE-COMMA JSON:WRITE-OBJECT-START
   c WIRE-NEST-RECORD f WIRE-FRAME-TYPE @ WIRE-SLOT-SKIPPED DESCEND ;

\ An object opened as the innermost frame's slot, the record at the root.
: OBJECT-IN ( ^JSON:writer ^wire -- ^JSON:writer )
   {: c:^ :}
   c DEPTH 0= if
      JSON:WRITE-OBJECT-START
      c WIRE-NEST-RECORD c WIRE-TYPE @ WIRE-SLOT-SKIPPED DESCEND exit
   then
   c INNER {: f:^ :}
   f WIRE-FRAME-SLOT @ MATCH wire-slot
      value OF c WIRE-SLOT-VALUE READ-WRONG ENDOF
      complex OF c f OPEN-COMPLEX ENDOF
      many OF c WIRE-SLOT-MANY READ-WRONG ENDOF
      nav OF c f OPEN-NAV ENDOF
      record OF c f OPEN-RECORD-IN ENDOF
      element OF c WIRE-SLOT-ELEMENT READ-WRONG ENDOF
      skipped OF c READ-SKIP ENDOF
   ;MATCH ;

\ An array opened as the innermost frame's slot; the root is an object.
: ARRAY-IN ( ^JSON:writer ^wire -- ^JSON:writer )
   {: c:^ :}
   c INNER {: f:^ :}
   f WIRE-FRAME-SLOT @ MATCH wire-slot
      value OF c WIRE-SLOT-VALUE READ-WRONG ENDOF
      complex OF c WIRE-SLOT-COMPLEX READ-WRONG ENDOF
      many OF c f OPEN-MANY ENDOF
      nav OF c f OPEN-NAVS ENDOF
      record OF c WIRE-SLOT-RECORD READ-WRONG ENDOF
      element OF c WIRE-SLOT-ELEMENT READ-WRONG ENDOF
      skipped OF c READ-SKIP ENDOF
   ;MATCH ;

: NAME-IN ( ^JSON:writer JSON:value ^wire -- ^JSON:writer )
   {: v c:^ :}
   c INNER {: f:^ :}
   f WIRE-FRAME-NEST @ MATCH wire-nest
      record OF v [: f BODY-MEMBER ;] JSON:WITH-STRING ENDOF
      list OF ENDOF
      values OF ENDOF
      skip OF ENDOF
      wrong OF ENDOF
   ;MATCH ;

: SCALAR-IN ( ^JSON:writer JSON:value ^wire -- ^JSON:writer )
   {: v c:^ :}
   c INNER {: f:^ :}
   f WIRE-FRAME-SLOT @ MATCH wire-slot
      value OF f MEMBER-KEY v f c SCALAR-VALUE ENDOF
      element OF JSON:WRITE-COMMA v f c SCALAR-VALUE ENDOF
      complex OF v f NULL-ONLY ENDOF
      many OF v f WRONG-IN ENDOF
      nav OF v f WRONG-IN ENDOF
      record OF v f WRONG-IN ENDOF
      skipped OF ENDOF
   ;MATCH ;

\ The innermost frame's container, whose value is V, closes.
: CLOSE-IN ( ^JSON:writer JSON:value ^wire -- ^JSON:writer )
   {: v c:^ :}
   c INNER {: f:^ :}
   f WIRE-FRAME-NEST @ MATCH wire-nest
      record OF JSON:WRITE-OBJECT-END ENDOF
      list OF JSON:WRITE-ARRAY-END ENDOF
      values OF JSON:WRITE-ARRAY-END ENDOF
      skip OF ENDOF
      wrong OF v f f WIRE-FRAME-FAULT @ FAULT ENDOF
   ;MATCH
   c WIRE-FRAMES @ {: v:^ :} v v VEC:COUNT 1- VEC:RESIZE-N ;

: WIRE-EVENT ( ^JSON:writer JSON:event ^wire -- ^JSON:writer bool )
   {: e c:^ :}
   e MATCH JSON:event
      open-object OF c OBJECT-IN ENDOF
      open-array OF c ARRAY-IN ENDOF
      name OF c NAME-IN ENDOF
      scalar OF c SCALAR-IN ENDOF
      close OF c CLOSE-IN ENDOF
   ;MATCH
   true ;

: NEW-WIRE ( ^u8 ^entity-type ^VEC:vector<u8> -- ^wire )
   {: room:^ t:^ text:^ :}
   room >WIRE {: c:^ :}
   HEAP:ALLOCATOR 0 [type] wire-frame VEC:NEW c WIRE-FRAMES !
   t c WIRE-TYPE !
   text c WIRE-TEXT !
   c ;

: WIRE-WALK ( ^JSON:writer JSON:value ^wire -- ^JSON:writer )
   {: v c:^ :}
   v [: c WIRE-EVENT ;] JSON:WALK ;

: WIRE-RUN ( R ^u8 ^entity-type ^VEC:vector<u8> [ R ^wire -- S ] -- S )
   {: room:^ t:^ text:^ body :}
   room t text NEW-WIRE {: c:^ :}
   [: c body execute ;] [: c WIRE-FRAMES @ VEC:DELETE ;] finally ;

\ Runs BODY with a wire state whose root records are of T, in the call's
\ scratch, its frames and a vector for the texts it writes freed on every
\ path.
: WITH-WIRE ( R ^entity-type [ R ^wire -- S ] -- S )
   {: t:^ body :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   [: WIRE-CELLS cells MEM:BYTES-ALLOC-LEN
      [: drop t text body WIRE-RUN ;] MEM:WITH-BYTES ;]
   [: text VEC:DELETE ;] finally ;

\ V is the member P names in a record of P's owner, whose frame is the
\ first.
: MEMBER-IN ( ^JSON:writer JSON:value ^property ^wire -- ^JSON:writer )
   {: v p:^ c:^ :}
   c WIRE-NEST-RECORD p PROPERTY-OWNER @ WIRE-SLOT-SKIPPED DESCEND
   p c INNER PROPERTY-SLOT
   v c WIRE-WALK ;

\ EACH-WIRED.

\ Whether the member a name just set in the frame is a property; a frame
\ read past sets none.
: NAMES-PROPERTY? ( ^wire-frame -- bool )
   WIRE-FRAME-SLOT @ {: s:wire-slot :}
   s WIRE-SLOT-VALUE WIRE-SLOT-EQ
   s WIRE-SLOT-COMPLEX WIRE-SLOT-EQ or
   s WIRE-SLOT-MANY WIRE-SLOT-EQ or ;

: RECORD? ( ^wire-frame -- bool )
   WIRE-FRAME-NEST @ WIRE-NEST-RECORD WIRE-NEST-EQ ;

: LIST? ( ^wire-frame -- bool )
   WIRE-FRAME-NEST @ WIRE-NEST-LIST WIRE-NEST-EQ ;

\ The frame around the innermost one.
: UPPER ( ^wire -- ^wire-frame )
   WIRE-FRAMES @ {: v:^ :} v v VEC:COUNT 2 - VEC:AT ;

\ Whether the innermost frame is a record in an array of records.
: IN-LIST? ( ^wire -- bool )
   {: c:^ :}
   c DEPTH 2 < if false exit then
   c INNER RECORD? c UPPER LIST? and ;

\ Gives the frame an open event pushed the place's length: a record in an
\ array first cuts the place back to the array's and adds `[i]`.
: PLACE-OPEN ( ^VEC:vector<u8> ^wire -- )
   {: at:^ c:^ :}
   c IN-LIST? if
      at c UPPER WIRE-FRAME-PLACE @ VEC:RESIZE-N
      s" [" at VEC:APPEND
      c UPPER WIRE-FRAME-COUNT @ 1- FMT:INT$ at VEC:APPEND
      s" ]" at VEC:APPEND
   then
   at VEC:COUNT c INNER WIRE-FRAME-PLACE ! ;

\ Moves the place to the member a name just set in the innermost frame.
: PLACE-NAME ( ^VEC:vector<u8> ^wire -- )
   {: at:^ c:^ :}
   c INNER {: f:^ :}
   f RECORD? 0= if exit then
   at f WIRE-FRAME-PLACE @ VEC:RESIZE-N
   at VEC:COUNT 0<> if s" ." at VEC:APPEND then
   f WIRE-FRAME-NAME @ at VEC:APPEND ;

: NO-PATHS ( ^wire-frame -- )
   {: f:^ :}
   NULLABLE:NONE f WIRE-FRAME-SET !  NULLABLE:NONE f WIRE-FRAME-REQUIRED ! ;

\ F, a frame opened for the navigation U's record names, takes the set it
\ leads to and the paths its records must name.
: NAVIGATED ( ^wire-frame ^wire-frame -- )
   {: u:^ f:^ :}
   u WIRE-FRAME-SET @ MATCH nullable
      none OF f NO-PATHS ENDOF
      some OF
         {: s:^entity-set :} u WIRE-FRAME-NAVIGATION @ {: n:^ :}
         s n NAVIGATION-TARGET f WIRE-FRAME-SET !
         s n NAVIGATION-REQUIRED f WIRE-FRAME-REQUIRED !
      ENDOF
   ;MATCH ;

\ The frame an open event pushed takes its set and paths, S's at the root;
\ a record in an array keeps the array's, which PUSH-FRAME copied.
: PATHS-OPEN ( ^entity-set ^wire -- )
   {: s:^ c:^ :}
   c INNER {: f:^ :}
   c DEPTH 1 = if
      s NULLABLE:SOME f WIRE-FRAME-SET !
      s INSERT-REQUIRED f WIRE-FRAME-REQUIRED ! exit
   then
   c UPPER {: u:^ :}
   u WIRE-FRAME-SLOT @ {: k:wire-slot :}
   k WIRE-SLOT-NAV WIRE-SLOT-EQ if u f NAVIGATED exit then
   k WIRE-SLOT-RECORD WIRE-SLOT-EQ if exit then
   f NO-PATHS ;

\ Runs BODY on the property a name just set as the innermost frame's
\ member, with the frame's type and set and the place AT.
: GIVE-PROPERTY ( R ^wire ^VEC:vector<u8> [ R ^property ^entity-type nullable<entity-set> str -- R ] -- R )
   {: c:^ at:^ body :}
   c INNER {: f:^ :}
   f NAMES-PROPERTY? 0= if exit then
   f WIRE-FRAME-PROPERTY @ f WIRE-FRAME-TYPE @ f WIRE-FRAME-SET @
   at VEC:BYTES body execute ;

\ The place AT and the frames' sets and paths after event E, and BODY on
\ the property a name sets.
: AFTER-EVENT ( R JSON:event ^wire ^VEC:vector<u8> ^entity-set [ R ^property ^entity-type nullable<entity-set> str -- R ] -- R )
   {: e c:^ at:^ s:^ body :}
   e MATCH JSON:event
      name OF drop at c PLACE-NAME c at body GIVE-PROPERTY ENDOF
      open-object OF at c PLACE-OPEN s c PATHS-OPEN ENDOF
      open-array OF at c PLACE-OPEN s c PATHS-OPEN ENDOF
      scalar OF drop ENDOF
      close OF drop ENDOF
   ;MATCH ;

: CLOSE? ( JSON:event -- bool )
   MATCH JSON:event
      open-object OF false ENDOF
      open-array OF false ENDOF
      name OF drop false ENDOF
      scalar OF drop false ENDOF
      close OF drop true ENDOF
   ;MATCH ;

\ WIRE-EVENT on E, the text it wrote dropped from OUT, and HOOK on E with
\ the place AT: before WIRE-EVENT for a close, so it sees the frame closing,
\ after it for any other.
: EACH-EVENT ( R JSON:event ^wire ^JSON:writer ^VEC:vector<u8> ^VEC:vector<u8> [ R JSON:event ^wire ^VEC:vector<u8> -- R ] -- R bool )
   {: e c:^ w out:^ at:^ hook :}
   e CLOSE? if e c at hook execute then
   w e c WIRE-EVENT drop drop
   out 0 VEC:RESIZE
   e CLOSE? 0= if e c at hook execute then
   true ;

\ Walks V with the wire state, W, a writer into OUT, and the place AT.
: WRITER-WALK ( R ^JSON:writer ^wire JSON:value ^VEC:vector<u8> ^VEC:vector<u8> [ R JSON:event ^wire ^VEC:vector<u8> -- R ] -- R )
   {: w c:^ v out:^ at:^ hook :}
   w out JSON:OPEN drop
   v [: c w out at hook EACH-EVENT ;] JSON:WALK ;

\ Walks V with the wire state, the place AT and a writer whose text
\ EACH-EVENT drops, the writer and its vector freed on every path.
: PLACED-WALK ( R ^wire JSON:value ^VEC:vector<u8> [ R JSON:event ^wire ^VEC:vector<u8> -- R ] -- R )
   {: c:^ v at:^ hook :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   [: [type] JSON:writer [: c v out at hook WRITER-WALK ;] MEM:WITH-RECORD ;]
   [: out VEC:DELETE ;] finally ;

\ PLACED-WALK with the place's text, freed on every path.
: EACH-WALK ( R ^wire JSON:value [ R JSON:event ^wire ^VEC:vector<u8> -- R ] -- R )
   {: c:^ v hook :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: at:^ :}
   [: c v at hook PLACED-WALK ;] [: at VEC:DELETE ;] finally ;

\ EACH-MISSING.

\ BODY on the property of T the path P names, when V, a record, lacks it.
: LEFT-OUT ( R JSON:value ^entity-type str [ R ^property str -- R ] ^path -- R )
   {: v t:^ at:str body p:^ :}
   t p PATH-TEXT @ FIND-PROPERTY MATCH nullable
      none OF ENDOF
      some OF
         {: q:^property :}
         v q PROPERTY-NAME @ JSON:MEMBER? 0= if q at body execute then
      ENDOF
   ;MATCH ;

\ BODY on each property the record V of the frame F lacks that F's paths
\ name, with the place AT cut back to the record's.
: GIVE-MISSING ( R JSON:value ^wire-frame ^VEC:vector<u8> [ R ^property str -- R ] -- R )
   {: v f:^ at:^ body :}
   at f WIRE-FRAME-PLACE @ VEC:RESIZE-N
   f WIRE-FRAME-REQUIRED @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            {: p:^path :}
            v f WIRE-FRAME-TYPE @ at VEC:BYTES body p LEFT-OUT
            p PATH-NEXT @ true
         ENDOF
      ;MATCH
   while repeat drop ;

\ At a close of the record frame of the wire state C, BODY on each member
\ its paths name that it lacks.
: CLOSE-RECORD ( R JSON:value ^wire ^VEC:vector<u8> [ R ^property str -- R ] -- R )
   {: v c:^ at:^ body :}
   c INNER {: f:^ :}
   f RECORD? 0= if exit then
   v f at body GIVE-MISSING ;

\ The place AT and the frames' paths after event E, and at a record's
\ close BODY on each member it lacks.
: MISSING-EVENT ( R JSON:event ^wire ^VEC:vector<u8> ^entity-set [ R ^property str -- R ] -- R )
   {: e c:^ at:^ s:^ body :}
   e MATCH JSON:event
      name OF drop at c PLACE-NAME ENDOF
      open-object OF at c PLACE-OPEN s c PATHS-OPEN ENDOF
      open-array OF at c PLACE-OPEN s c PATHS-OPEN ENDOF
      scalar OF drop ENDOF
      close OF c at body CLOSE-RECORD ENDOF
   ;MATCH ;

public

\ The records array of a collection response, the decoded next link written
\ into the vector, left empty for none, and the count, none when absent.
: PAGE ( ^metadata JSON:value ^VEC:vector<u8> -- JSON:value option<n> )
   {: m:^ body link:^ :}
   link 0 VEC:RESIZE
   ENVELOPE-CELLS cells MEM:BYTES-ALLOC-LEN
   [: drop m body link PAGE-IN ;] MEM:WITH-BYTES ;

\ Calls the quotation with each record the record's expanded navigation
\ holds, in order.
: EACH-EXPANDED ( JSON:value ^navigation [ JSON:value -- ] -- )
   {: v n:^ body :}
   v JSON:OBJECT? 0= if v s" the record" s" an object" UNEXPECTED then
   OPTION:NONE v [: n NAV-FOUND ;] JSON:EACH-MEMBER MATCH option
      none OF ENDOF
      some OF n body EXPANDED ENDOF
   ;MATCH ;

\ The query option that asks the service for the count PAGE answers.
: COUNT-OPTION$ ( ^metadata -- str )
   METADATA-VERSION @ MATCH version
      v2 OF s" $inlinecount=allpages" ENDOF
      v4 OF s" $count=true" ENDOF
   ;MATCH ;

\ Whether the model is a V2 service's, for a query option the versions spell
\ apart: V2 `$expand=a/b`, V4 `$expand=a($expand=b)`.
: V2? ( ^metadata -- bool ) METADATA-VERSION @ V2-VERSION? ;

\ The record of a single-entity response.
: RECORD ( ^metadata JSON:value -- JSON:value )
   {: m:^ body :}
   body TOP-OBJECT
   m METADATA-VERSION @ V2-VERSION? 0= if body exit then
   body RECORD-D ;

\ Writes the plain form of the record, one of the type.
: COPY-ENTITY ( JSON:value ^JSON:writer ^entity-type -- ^JSON:writer )
   {: v w t:^ :}
   w COPY-CELLS FIRST-FRAMES FRAME-CELLS * + cells MEM:BYTES-ALLOC-LEN
   [: drop v t COPY-IN ;] MEM:WITH-BYTES ;

\ Writes the record's key object, in the form KEY's callback gives back.
: COPY-KEY ( JSON:value ^JSON:writer ^entity-type -- ^JSON:writer )
   {: v w t:^ :}
   w ISO-BYTES MEM:BYTES-ALLOC-LEN
   [: drop v t KEYS-IN ;] MEM:WITH-BYTES ;

\ Writes the wire form of the record, a plain record of the type, as a
\ request body.
: WIRE-ENTITY ( JSON:value ^JSON:writer ^entity-type -- ^JSON:writer )
   {: v w t:^ :}
   v JSON:OBJECT? 0= if v t NOT-RECORD then
   w t [: v swap WIRE-WALK ;] WITH-WIRE ;

\ Runs the quotation on each property the record, a plain record of the
\ set, names, as WIRE-ENTITY walks it, with the set of the record naming
\ it and the property's place.
: EACH-WIRED ( R JSON:value ^entity-set [ R ^property ^entity-type nullable<entity-set> &str -- R ] -- R )
   {: v s:^ body :}
   s ENTITY-SET-TYPE @ {: t:^ :}
   v JSON:OBJECT? 0= if v t NOT-RECORD then
   t [: v [: s body AFTER-EVENT ;] EACH-WALK ;] WITH-WIRE ;

\ Runs the quotation on each property the record, a plain record of the
\ set, leaves out that the set's or a navigation's InsertRestrictions
\ requires, with the place of the record lacking it.
: EACH-MISSING ( R JSON:value ^entity-set [ R ^property &str -- R ] -- R )
   {: v s:^ body :}
   s ENTITY-SET-TYPE @ {: t:^ :}
   v JSON:OBJECT? 0= if v t NOT-RECORD then
   t [: v [: s body MISSING-EVENT ;] EACH-WALK ;] WITH-WIRE ;

\ EACH-RECORD, a page read from a fill a piece at a time. JSON:FEED checks
\ every byte, so the bytes kept or stepped over below are sound; PAGE reads
\ the envelope, the page's text without its records, and JSON:PARSE each
\ record, which rejects its repeated names.
\
\   stage     input                          output              next
\   outside   bytes past a `[` or to the
\             piece's end                    to the envelope     outside
\             the records array's `[`        PAGE on what the
\                                            envelope holds      between
\   between   white space and commas                             between
\             `]`, not taken                                     outside
\             a value's first byte           to the record       nested, scalar
\   nested    bytes to the close or closing
\             quote that ends the value      to the record,
\                                            which is given      between
\             bytes to the piece's end       to the record       nested
\   scalar    bytes before a blank, `,` or
\             `]`                            to the record,
\                                            which is given      between
\             bytes to the piece's end       to the record       scalar
\   any       a byte FEED rejects, the page's
\             end but in `outside` past the
\             body's close                   the throw           none
\
\ A byte FEED rejects past a nested record's first is rejected again by PARSE
\ in the record; every other place is the page's, for which RESTATE adds the
\ records' lines and bytes to one PAGE counts in the envelope.

private

ENUM stage DERIVE eq outside between nested scalar ;ENUM

STRUCTURE intake DERIVE addr
   FIELD model ^metadata
   FIELD parser JSON:parser
   FIELD stage stage
   FIELD depth n       \ the envelope's open containers
   FIELD opened bool   \ the records array's `[` was the last byte fed
   FIELD piece ^VEC:vector<u8>
   FIELD envelope ^VEC:vector<u8>
   FIELD record ^VEC:vector<u8>
   FIELD nesting n     \ the record's open containers
   FIELD quoted bool   \ in a string of the record
   FIELD escaped bool  \ on the byte after a backslash
   FIELD gap n         \ the records' offset in the envelope, 0 before them
   FIELD lines n       \ the line ends in the records left out
   FIELD tail n        \ the bytes left out after the last of them
;STRUCTURE

10 constant LINE-FEED
$4000 constant PIECE-BYTES

: WHITE? ( n -- bool )
   dup 32 = over 9 = or over LINE-FEED = or swap 13 = or ;

\ The name leading to the records from the envelope's innermost object.
: STEP$ ( ^intake -- str )
   {: w:^ :}
   w INTAKE-MODEL @ V2? 0= if s" value" exit then
   w INTAKE-DEPTH @ 1 = if s" d" else s" results" then ;

\ Whether an object may lead to the records: the body, and V2's `d`.
: LEADS? ( ^intake -- bool )
   {: w:^ :}
   w INTAKE-DEPTH @  w INTAKE-MODEL @ V2? if 2 else 1 then < ;

: LEAD-ON ( ^intake -- ) 1 swap INTAKE-DEPTH +! ;

\ Follows the envelope down to an array the records may lie in; everything
\ else is passed over.
: ENVELOPE-TOKEN ( JSON:token ^intake -- bool )
   {: t w:^ :}
   t MATCH JSON:token
      open-object OF w LEADS? dup if w LEAD-ON then ENDOF
      open-array OF w LEAD-ON true w INTAKE-OPENED ! true ENDOF
      name OF w STEP$ JSON:STRING= ENDOF
      scalar OF drop false ENDOF
      text OF 2drop false ENDOF
      close-object OF -1 w INTAKE-DEPTH +! false ENDOF
      close-array OF -1 w INTAKE-DEPTH +! false ENDOF
   ;MATCH ;

: OUTSIDE? ( ^intake -- bool )
   INTAKE-STAGE @ STAGE-OUTSIDE STAGE-EQ ;

: PAGE-TOKEN ( JSON:token ^intake -- bool )
   {: t w:^ :}
   w OUTSIDE? if t w ENVELOPE-TOKEN else false then ;

\ Checks the page's next bytes; the bool is true with its last.
: FED ( ^intake str bool -- )
   {: w:^ s:str last:bool :}
   w INTAKE-PARSER s last [: w PAGE-TOKEN ;] JSON:FEED ;

\ FED for bytes of a nested record, rejected in the record's text.
: RECORD-FED ( ^intake str bool -- )
   {: w:^ s:str last:bool :}
   [: w s last FED ;] catch {: code:n :}
   code 0= if exit then
   code JSON:INPUT-FAULT? if
      s w INTAKE-RECORD @ VEC:APPEND
      w INTAKE-RECORD @ VEC:BYTES JSON:PARSE drop
   then
   code throw ;

\ Counts the lines and bytes the envelope leaves out.
: LEAVE-OUT ( ^intake str -- )
   {: w:^ s:str :}
   s STR:DATA s STR:LEN {: p:^ len:n :}
   len w INTAKE-TAIL +!
   len 0 ?do
      p i + c@ LINE-FEED = if
         1 w INTAKE-LINES +!  len i - 1- w INTAKE-TAIL !
      then
   loop ;

\ The number the text starts with and what follows the byte after it.
: PLACE-PART ( str -- n str )
   {: s:str :}
   0 0 begin
      {: n:n i:n :}
      s STR:DATA i + c@ {: c:n :}
      c STR:DIGIT? 0= if n  s i 1+  s STR:LEN i - 1-  STR:SLICE exit then
      n 10 * c [char] 0 - +  i 1+
   again ;

\ The page's place of a place in the envelope.
: PAGE-PLACE ( ^intake n n -- n n )
   {: w:^ line:n col:n :}
   w INTAKE-ENVELOPE @ VEC:BYTES STR:DATA {: p:^ :}
   p  p w INTAKE-GAP @ +  1 1 0 REJECTION:POSITION drop
   {: gline:n gcol:n :}
   line gline <  line gline = col gcol < and  or if line col exit then
   line w INTAKE-LINES @ +
   line gline <> if col exit then
   w INTAKE-TAIL @ col +  w INTAKE-LINES @ 0<> if gcol - 1+ then ;

\ Throws the code PARSE or PAGE rejected the envelope with, its text placed
\ in the page.
: RESTATE ( ^intake n -- )
   {: w:^ code:n :}
   code JSON:E-MEMBER = code E-RESPONSE = or 0= if code throw then
   w INTAKE-GAP @ 0= if code throw then
   code REASON:TEXT$ PLACE-PART {: line:n more:str :}
   more PLACE-PART {: col:n rest:str :}
   REASON:OPEN
   w line col PAGE-PLACE REASON:AT
   rest STR:LTRIM REASON:APPEND
   code REASON:STOP ;

\ PAGE's link and count of a page's text.
: PAGE-COUNT ( ^metadata str ^VEC:vector<u8> -- option<n> )
   {: m:^ s:str link:^ :}
   m s JSON:PARSE link PAGE {: records total:option<n> :} total ;

: ENVELOPE-READ ( ^intake ^VEC:vector<u8> -- option<n> )
   {: w:^ link:^ :}
   OPTION:NONE [: drop
      w INTAKE-MODEL @  w INTAKE-ENVELOPE @ VEC:BYTES  link PAGE-COUNT ;]
   catch {: code:n :}
   code 0= if exit then
   drop w code RESTATE ;

: CLOSER ( ^intake n -- )
   >U8 swap INTAKE-ENVELOPE @ VEC:PUSH c! ;

\ Rejects what PAGE would before the records, whose `[` the envelope ends in:
\ it is read closed, then left open again.
: ENTER-RECORDS ( ^intake ^VEC:vector<u8> -- )
   {: w:^ link:^ :}
   false w INTAKE-OPENED !
   w INTAKE-ENVELOPE @ VEC:COUNT {: at:n :}
   w [char] ] CLOSER
   w INTAKE-DEPTH @ 1- 0 ?do w [char] } CLOSER loop
   w link ENVELOPE-READ {: total:option<n> :}
   w INTAKE-ENVELOPE @ at VEC:RESIZE-N
   at w INTAKE-GAP !
   STAGE-BETWEEN w INTAKE-STAGE ! ;

\ Each stage's word takes the piece from the byte at the index and answers the
\ index it stopped at.

: ENVELOPE-PART ( ^intake str n ^VEC:vector<u8> -- n )
   {: w:^ s:str i:n link:^ :}
   s i  s STR:LEN i -  STR:SLICE {: left:str :}
   left [char] [ STR:INDEX-OF MATCH option
      none OF left STR:LEN ENDOF
      some OF idx>n 1+ ENDOF
   ;MATCH {: u:n :}
   left 0 u STR:SLICE {: part:str :}
   w part false FED
   part w INTAKE-ENVELOPE @ VEC:APPEND
   w INTAKE-OPENED @ if w link ENTER-RECORDS then
   i u + ;

\ Begins a record with its first byte.
: BEGIN-RECORD ( ^intake n -- )
   {: w:^ b:n :}
   w INTAKE-RECORD @ {: v:^ :}
   v 0 VEC:RESIZE  b >U8 v VEC:PUSH c!
   b [char] { = b [char] [ = or {: open:bool :}
   b [char] " = {: quote:bool :}
   open if 1 else 0 then w INTAKE-NESTING !
   quote w INTAKE-QUOTED !
   false w INTAKE-ESCAPED !
   open quote or if STAGE-NESTED else STAGE-SCALAR then w INTAKE-STAGE ! ;

\ The index of the first byte from i on that is no white space or comma.
: GAP-END ( str n -- n )
   {: s:str i:n :}
   s STR:DATA s STR:LEN {: p:^ len:n :}
   i begin
      dup len < if p over + c@ dup WHITE? swap [char] , = or else false then
   while 1+ repeat ;

: BETWEEN-PART ( ^intake str n -- n )
   {: w:^ s:str i:n :}
   s i GAP-END {: k:n :}
   k s STR:LEN = if 0 else s STR:DATA k + c@ then {: b:n :}
   k s STR:LEN =  b [char] ] =  or if k else k 1+ then {: end:n :}
   s i end i - STR:SLICE {: part:str :}
   w part false FED
   w part LEAVE-OUT
   end k > if w b BEGIN-RECORD end exit then
   b [char] ] = if STAGE-OUTSIDE w INTAKE-STAGE ! then
   end ;

\ The index after the closing quote of the string i is in, or the length.
: QUOTED-END ( ^intake str n -- n )
   {: w:^ s:str i:n :}
   s STR:DATA s STR:LEN {: p:^ len:n :}
   i w INTAKE-ESCAPED @ if 1+ false w INTAKE-ESCAPED ! then
   begin dup len < while
      p over + c@ {: b:n :}
      b [char] " = if 1+ false w INTAKE-QUOTED ! exit then
      b [char] \ = if 2 + else 1+ then
   repeat
   len > w INTAKE-ESCAPED !
   len ;

\ The index after the nested record's end, or the length, and whether it ends
\ there. Or-ing $20 reads `[` as `{` and `]` as `}`.
: NESTED-END ( ^intake str n -- n bool )
   {: w:^ s:str i:n :}
   s STR:DATA s STR:LEN {: p:^ len:n :}
   w INTAKE-NESTING @ i begin
      {: deep:n at:n :}
      deep 0= w INTAKE-QUOTED @ 0= and if at true exit then
      at len >= if deep w INTAKE-NESTING ! len false exit then
      w INTAKE-QUOTED @ if deep  w s at QUOTED-END else
         p at + c@ $20 or {: b:n :}
         b [char] " = if true w INTAKE-QUOTED ! then
         deep  b [char] { = if 1+ then  b [char] } = if 1- then
         at 1+
      then
   again ;

\ Runs the quotation on the record, whole and checked by FEED.
: GIVE-RECORD ( R ^intake [ R JSON:value -- R ] -- R )
   {: w:^ body :}
   STAGE-BETWEEN w INTAKE-STAGE !
   w INTAKE-RECORD @ VEC:BYTES JSON:PARSE body execute ;

: NESTED-PART ( R ^intake str n [ R JSON:value -- R ] -- R n )
   {: w:^ s:str i:n body :}
   w s i NESTED-END {: end:n ended:bool :}
   s i end i - STR:SLICE {: part:str :}
   w part false RECORD-FED
   part w INTAKE-RECORD @ VEC:APPEND
   w part LEAVE-OUT
   ended if w body GIVE-RECORD then
   end ;

: SCALAR-END ( str n -- n )
   {: s:str i:n :}
   s STR:DATA s STR:LEN {: p:^ len:n :}
   i begin
      dup len < if
         p over + c@ {: b:n :}
         b WHITE? b [char] , = or b [char] ] = or 0=
      else false then
   while 1+ repeat ;

: SCALAR-PART ( R ^intake str n [ R JSON:value -- R ] -- R n )
   {: w:^ s:str i:n body :}
   s i SCALAR-END {: end:n :}
   s i end i - STR:SLICE {: part:str :}
   w part false FED
   part w INTAKE-RECORD @ VEC:APPEND
   w part LEAVE-OUT
   end s STR:LEN < if w body GIVE-RECORD then
   end ;

: STAGE-PART ( R ^intake str n ^VEC:vector<u8> [ R JSON:value -- R ] -- R n )
   {: w:^ s:str i:n link:^ body :}
   w INTAKE-STAGE @ MATCH stage
      outside OF w s i link ENVELOPE-PART ENDOF
      between OF w s i BETWEEN-PART ENDOF
      nested OF w s i body NESTED-PART ENDOF
      scalar OF w s i body SCALAR-PART ENDOF
   ;MATCH ;

\ The page's end, which FEED takes only past the body's close.
: END-PAGE ( ^intake ^VEC:vector<u8> -- option<n> )
   {: w:^ link:^ :}
   w s" " true
   w INTAKE-STAGE @ STAGE-NESTED STAGE-EQ if RECORD-FED else FED then
   w link ENVELOPE-READ ;

\ The fill's next bytes, none at the page's end.
: NEXT-PIECE ( ^intake ^n [ ^n &SPAN:span<u8> -- n ] -- str )
   {: w:^ ctx:^ fill :}
   w INTAKE-PIECE @ VEC:SPAN {: room:SPAN:span<u8> :}
   ctx room fill execute {: u:n :}
   u 0< u room SPAN:LEN > or if XML:E-RANGE throw then
   room SPAN:$ STR:DATA u >str ;

: INTAKE-OPEN ( ^metadata ^intake -- )
   {: m:^ w:^ :}
   m w INTAKE-MODEL !
   STAGE-OUTSIDE w INTAKE-STAGE !
   HEAP:ALLOCATOR VEC:NEW-BYTES w INTAKE-PIECE !
   HEAP:ALLOCATOR VEC:NEW-BYTES w INTAKE-ENVELOPE !
   HEAP:ALLOCATOR VEC:NEW-BYTES w INTAKE-RECORD !
   w INTAKE-PIECE @ PIECE-BYTES VEC:RESIZE ;

\ A vector not made is zero, which DELETE ignores.
: INTAKE-CLOSE ( ^intake -- )
   {: w:^ :}
   w INTAKE-PARSER JSON:FEED-CLOSE
   w INTAKE-PIECE @ VEC:DELETE
   w INTAKE-ENVELOPE @ VEC:DELETE
   w INTAKE-RECORD @ VEC:DELETE ;

: RECORDS-IN ( R ^intake ^n [ ^n &SPAN:span<u8> -- n ] ^VEC:vector<u8> [ R JSON:value -- R ] -- R option<n> )
   {: w:^ ctx:^ fill link:^ body :}
   begin
      w ctx fill NEXT-PIECE {: s:str :}
      s STR:LEN 0<>
   while
      0 begin dup s STR:LEN < while
         {: i:n :} w s i link body STAGE-PART
      repeat drop
   repeat
   w link END-PAGE ;

\ The vectors are made where finally frees them.
: INTAKE-RUN ( R ^metadata ^intake ^n [ ^n &SPAN:span<u8> -- n ] ^VEC:vector<u8> [ R JSON:value -- R ] -- R option<n> )
   {: m:^ w:^ ctx:^ fill link:^ body :}
   [: m w INTAKE-OPEN  w ctx fill link body RECORDS-IN ;]
   [: w INTAKE-CLOSE ;] finally ;

public

\ Runs the quotation on each record of the collection response the fill gives,
\ in order, the value lent for that call; then the next link written into the
\ vector and the count, as PAGE answers them.
: EACH-RECORD ( R ^metadata ^n [ ^n &SPAN:span<u8> -- n ] ^VEC:vector<u8> [ R &JSON:value -- R ] -- R option<n> )
   {: m:^ ctx:^ fill link:^ body :}
   [type] intake
   [: m swap ctx fill link body INTAKE-RUN ;] MEM:WITH-RECORD ;

\ CALL-ARGS and CALL-BODY, an operation's arguments in its call's URL or
\ body. A parameter's value is checked as WIRE-ENTITY checks a property of
\ its type, with the checks and rejections above; CALL-ARGS then writes it
\ with key.f's literal writers, CALL-BODY as WIRE-ENTITY writes it.

private

: OPERATION-KIND$ ( ^operation -- str )
   {: o:^ :}
   o OPERATION-V2? if s" function import" exit then
   o OPERATION-ACTION @ if s" action" else s" function" then ;

\ O called by the word that does not take it; OTHER takes it.
: MISCALLED ( ^operation str str -- )
   {: o:^ want:str other:str :}
   [: s" expected " SAY want SAY
      REASON:FOUND o OPERATION-KIND$ SAY s"  " SAY o OPERATION-NAME @ QUOTE
      REASON:FIX s" give its parameters to " SAY other SAY ;] BODY-REJECT ;

: PARAMETERS-FIX ( ^operation -- )
   s" an object of parameters of " SAY OPERATION-NAME @ QUOTE ;

: NOT-ARGS ( JSON:value ^operation str -- )
   {: v o:^ word:str :}
   [: s" expected " SAY o PARAMETERS-FIX
      v FOUND-VALUE
      REASON:FIX s" give " SAY word SAY s"  " SAY o PARAMETERS-FIX ;]
   BODY-REJECT ;

: NO-PARAMETER ( str ^operation -- )
   {: name:str o:^ :}
   [: s" expected a parameter of " SAY o OPERATION-NAME @ QUOTE
      REASON:FOUND s" member " SAY name QUOTE
      REASON:FIX s" remove " SAY name QUOTE
      s" , or name a parameter " SAY o OPERATION-NAME @ QUOTE
      s"  declares" SAY ;] BODY-REJECT ;

\ A nullable P missing is a collection, whose Nullable is its items': the
\ collection itself is never null.
: MISSING ( ^property ^operation -- )
   {: p:^ o:^ :}
   [: s" expected a value for parameter " SAY p PROPERTY-NAME @ QUOTE
      s"  of " SAY o OPERATION-NAME @ QUOTE
      REASON:FOUND NONE$ SAY
      REASON:FIX s" give " SAY p PROPERTY-NAME @ QUOTE s"  a value: " SAY
      p PROPERTY-NULLABLE @ if s" a collection is never null"
      else s" it is not nullable" then SAY ;] BODY-REJECT ;

\ WORD does not write P's type; leaving P out is the fix when OUT, the call
\ may leave P out.
: ARG-UNWRITTEN ( ^property str bool -- )
   {: p:^ word:str out:bool :}
   [: s" expected a type " SAY word SAY s"  writes for parameter " SAY
      p PROPERTY-NAME @ QUOTE
      REASON:FOUND p PROPERTY-TYPE @ QUOTE
      REASON:FIX out if
         s" leave " SAY p PROPERTY-NAME @ QUOTE s"  out: " SAY
      then
      word SAY s"  does not write that type" SAY ;] BODY-REJECT ;

\ Arguments' checks: each answers when the call may go on.

: FIND-PARAMETER? ( ^operation str -- bool )
   {: o:^ name:str :}
   false o OPERATION-PARAMETERS @
   [: PARAMETER-NAME$ name STR:= or ;] WALK-PARAMETERS ;

: PARAMETER-NAMED ( str ^operation -- )
   {: name:str o:^ :}
   o name FIND-PARAMETER? 0= if name o NO-PARAMETER then ;

\ NAME, a member's name as written, names a parameter of O.
: NAMES-PARAMETER ( JSON:value ^operation -- )
   {: name o:^ :}
   name [: o PARAMETER-NAMED ;] JSON:WITH-STRING ;

\ Whether O's call may go without R: V2's if nullable; V4's if optional, an
\ action's if nullable, a function's if nullable and single, as `NAME=null`.
: OMITTABLE? ( ^parameter ^operation -- bool )
   {: r:^ o:^ :}
   o OPERATION-V2? if r PARAMETER-NULLABLE? exit then
   r PARAMETER-OPTIONAL? if true exit then
   o OPERATION-ACTION @ if r PARAMETER-NULLABLE? exit then
   r PARAMETER-NULLABLE? r PARAMETER-PROPERTY @ PROPERTY-MANY @ 0= and ;

\ R may be left out, or V gives it.
: GIVEN-PARAMETER ( ^parameter ^operation JSON:value -- )
   {: r:^ o:^ v :}
   r o OMITTABLE? if exit then
   r PARAMETER-PROPERTY @ {: p:^ :}
   v p PROPERTY-NAME @ JSON:MEMBER? if exit then
   p o MISSING ;

\ V is an object of O's parameters, each given that may not be left out; WORD
\ is the word called.
: CHECK-ARGS ( JSON:value ^operation str -- )
   {: v o:^ word:str :}
   v JSON:OBJECT? 0= if v o word NOT-ARGS then
   v [: drop o NAMES-PARAMETER ;] JSON:EACH-MEMBER
   o [: o v GIVEN-PARAMETER ;] EACH-PARAMETER ;

\ URI literals. Each kind's value is checked as WIRE-ENTITY checks it,
\ then written as key.f writes a key value of that kind.

: ARG-WRONG ( JSON:value ^property -- ) false VALUE-WRONG ;

: GUID-LITERAL ( ^predicate str -- )
   {: pr:^ s:str :} pr s" guid" s V2-TAGGED ;

: DURATION-LITERAL ( ^predicate str -- )
   {: pr:^ s:str :} pr s" duration" s TAGGED ;

\ The text OK? takes of the string V, written by WRITE.
: GIVEN-TEXT ( str ^predicate JSON:value ^property [ str -- bool ] [ ^predicate str -- ] -- )
   {: s:str pr:^ v p:^ ok? write :}
   s ok? execute 0= if v p ARG-WRONG then
   pr s write execute ;

: GIVEN-ARG ( ^predicate JSON:value ^property [ str -- bool ] [ ^predicate str -- ] -- )
   {: pr:^ v p:^ ok? write :}
   v JSON:STRING? 0= if v p ARG-WRONG then
   v [: pr v p ok? write GIVEN-TEXT ;] JSON:WITH-STRING ;

: BOOLEAN-ARG ( ^predicate JSON:value ^property -- )
   {: pr:^ v p:^ :}
   v JSON:BOOL? 0= if v p ARG-WRONG then
   pr v JSON:TEXT$ ESCAPED ;

\ An integer from LO to HI, a number or a string of its digits, written in
\ its shortest form, SUFFIX after it in V2.
: INTEGER-ARG ( ^predicate JSON:value ^property n n str -- )
   {: pr:^ v p:^ lo:n hi:n suffix:str :}
   v NUMERIC? 0= if v p ARG-WRONG then
   v [: lo hi IN-RANGE ;] WITH-TEXT MATCH option
      none OF v p ARG-WRONG ENDOF
      some OF {: n:n :} pr n FMT:INT$ suffix V2-SUFFIXED ENDOF
   ;MATCH ;

\ A number SCAN reads, `INF`, `-INF` or `NaN` too when SPECIAL, SUFFIX
\ after it in V2.
: NUMERAL-ARG-TEXT ( str ^predicate JSON:value ^property [ str -- ] bool str -- )
   {: s:str pr:^ v p:^ scan special:bool suffix:str :}
   v JSON:STRING? s SPECIAL? and special and 0= if
      s scan FITS? 0= if v p ARG-WRONG then
   then
   pr s suffix V2-SUFFIXED ;

: NUMERAL-ARG ( ^predicate JSON:value ^property [ str -- ] bool str -- )
   {: pr:^ v p:^ scan special:bool suffix:str :}
   v NUMERIC? 0= if v p ARG-WRONG then
   v [: pr v p scan special suffix NUMERAL-ARG-TEXT ;] WITH-TEXT ;

\ V2's TAG'yyyy-mm-ddThh:mm:ss[.f]', its `Z` kept when ZONE, of a stamp
\ UTC-MS reads: a date alone is its midnight.
: STAMP-TEXT ( ^predicate str str bool -- )
   {: pr:^ tag:str s:str zone:bool :}
   s STR:LEN DATE:LEN = {: alone:bool :}
   alone if s else s STR:DATA s STR:LEN 1- >str then {: day:str :}
   pr tag RAW pr s" '" RAW pr day ESCAPED
   alone if pr s" T00:00:00" ESCAPED then
   zone if pr s" Z" RAW then
   pr s" '" RAW ;

: STAMP-ARG-TEXT ( str ^predicate ^VEC:vector<u8> JSON:value ^property str bool -- )
   {: s:str pr:^ text:^ v p:^ tag:str zone:bool :}
   s text UTC-MS MATCH option
      none OF v p ARG-WRONG ENDOF
      some OF drop ENDOF
   ;MATCH
   pr tag s zone STAMP-TEXT ;

: STAMP-ARG ( ^predicate ^VEC:vector<u8> JSON:value ^property str bool -- )
   {: pr:^ text:^ v p:^ tag:str zone:bool :}
   v JSON:STRING? 0= if v p ARG-WRONG then
   v [: pr text v p tag zone STAMP-ARG-TEXT ;] JSON:WITH-STRING ;

: OFFSET-ARG ( ^predicate ^VEC:vector<u8> JSON:value ^property -- )
   {: pr:^ text:^ v p:^ :}
   pr PREDICATE-V2 @ if pr text v p s" datetimeoffset" true STAMP-ARG exit then
   pr v p [: V4-STAMP? ;] [: ESCAPED ;] GIVEN-ARG ;

: BINARY-ARG ( ^predicate JSON:value ^property -- )
   {: pr:^ v p:^ :}
   pr PREDICATE-V2 @ if pr v p [: BASE64? ;] [: BINARY ;] GIVEN-ARG exit then
   pr v p [: BASE64URL? ;] [: BINARY ;] GIVEN-ARG ;

: ENUM-ARG ( ^predicate JSON:value ^property -- )
   {: pr:^ v p:^ :}
   p PROPERTY-ENUM-TYPE @ MATCH nullable
      none OF s" response.f: an enumeration property has no enumeration type" EXIT-STATUS:INTERNAL die ENDOF
      some OF
         {: e:^ :}
         pr v p [: e swap MEMBERS? ;] [: e swap ENUM-LITERAL ;] GIVEN-ARG
      ENDOF
   ;MATCH ;

\ A value, no null, of the kind K.
: KIND-ARG ( ^predicate ^VEC:vector<u8> JSON:value ^property key-kind -- )
   {: pr:^ text:^ v p:^ k:key-kind :}
   k MATCH key-kind
      string OF pr v p [: p swap LONGER? 0= ;] [: QUOTED ;] GIVEN-ARG ENDOF
      boolean OF pr v p BOOLEAN-ARG ENDOF
      byte OF pr v p BYTE-RANGE s" " INTEGER-ARG ENDOF
      sbyte OF pr v p SBYTE-RANGE s" " INTEGER-ARG ENDOF
      int16 OF pr v p INT16-RANGE s" " INTEGER-ARG ENDOF
      int32 OF pr v p INT32-RANGE s" " INTEGER-ARG ENDOF
      int64 OF pr v p INT64-RANGE s" L" INTEGER-ARG ENDOF
      decimal OF pr v p [: DECIMAL ;] false s" M" NUMERAL-ARG ENDOF
      double OF pr v p [: FLOAT ;] true s" d" NUMERAL-ARG ENDOF
      single OF pr v p [: FLOAT ;] true s" f" NUMERAL-ARG ENDOF
      guid OF pr v p [: UUID:TEXT? ;] [: GUID-LITERAL ;] GIVEN-ARG ENDOF
      binary OF pr v p BINARY-ARG ENDOF
      date-time OF pr text v p s" datetime" false STAMP-ARG ENDOF
      date-time-offset OF pr text v p OFFSET-ARG ENDOF
      time OF pr v p [: V2-CLOCK? ;] [: TIME ;] GIVEN-ARG ENDOF
      date OF pr v p [: V4-DATE? ;] [: ESCAPED ;] GIVEN-ARG ENDOF
      time-of-day OF pr v p [: V4-CLOCK? ;] [: ESCAPED ;] GIVEN-ARG ENDOF
      duration OF
         pr v p [: V4-DURATION? ;] [: DURATION-LITERAL ;] GIVEN-ARG
      ENDOF
      enumeration OF pr v p ENUM-ARG ENDOF
      undeclared OF s" response.f: a written property's type is undeclared" EXIT-STATUS:INTERNAL die ENDOF
   ;MATCH ;

\ V, of the kind K, as a URI literal: null only where P is nullable.
: KIND-OR-NULL ( ^predicate ^VEC:vector<u8> JSON:value ^property key-kind -- )
   {: pr:^ text:^ v p:^ k:key-kind :}
   k KEY-KIND-UNDECLARED KEY-KIND-EQ if p UNDECLARED then
   v JSON:NULL? if
      p PROPERTY-NULLABLE @ 0= if v p ARG-WRONG then
      pr s" null" RAW exit
   then
   pr text v p k KIND-ARG ;

\ V, the value of the parameter whose property is P, as a URI literal; a
\ complex or collection type, or one with no kind, has none here.
: LITERAL-ARG ( ^predicate ^VEC:vector<u8> JSON:value ^property bool -- )
   {: pr:^ text:^ v p:^ out:bool :}
   p PROPERTY-MANY @ p COMPLEX? or if p s" CALL-ARGS" out ARG-UNWRITTEN then
   p PROPERTY-KIND @ MATCH option
      none OF p s" CALL-ARGS" out ARG-UNWRITTEN ENDOF
      some OF {: k:key-kind :} pr text v p k KIND-OR-NULL ENDOF
   ;MATCH ;

\ `&` (V2) or `,` (V4) before every `NAME=` but the first.
: ARG-NAME ( ^predicate ^property -- )
   {: pr:^ p:^ :}
   pr PREDICATE-WRITTEN @ 0 > if
      pr pr PREDICATE-V2 @ if s" &" else s" ," then RAW
   then
   pr p PROPERTY-NAME @ ESCAPED pr s" =" RAW
   1 pr PREDICATE-WRITTEN +! ;

\ `NAME=literal` for a parameter V gives; else a V4 function's is `NAME=null`
\ unless Core.OptionalParameter, which alone OData 4.01 lets a call omit.
: ARGS-PART ( ^parameter ^operation ^predicate ^VEC:vector<u8> JSON:value -- )
   {: r:^ o:^ pr:^ text:^ v :}
   r PARAMETER-PROPERTY @ {: p:^ :}
   v p PROPERTY-NAME @ JSON:FIND MATCH option
      none OF
         pr PREDICATE-V2 @ r PARAMETER-OPTIONAL? or 0= if
            pr p ARG-NAME pr s" null" RAW
         then
      ENDOF
      some OF
         {: a :} pr p ARG-NAME pr text a p r o OMITTABLE? LITERAL-ARG
      ENDOF
   ;MATCH ;

: ARGS-WITH ( JSON:value ^operation ^predicate ^VEC:vector<u8> -- )
   {: v o:^ pr:^ text:^ :}
   pr PREDICATE-V2 @ 0= if pr s" (" RAW then
   o [: o pr text v ARGS-PART ;] EACH-PARAMETER
   pr PREDICATE-V2 @ 0= if pr s" )" RAW then ;

: WRITE-ARGS ( JSON:value ^operation ^VEC:vector<u8> ^u8 NUMBER:alloc-byte-len -- )
   drop {: v o:^ out:^ at:^ :}
   at >PREDICATE {: pr:^ :}
   out pr PREDICATE-OUT !
   o OPERATION-V2? pr PREDICATE-V2 !
   0 pr PREDICATE-WRITTEN !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   [: v o pr text ARGS-WITH ;] [: text VEC:DELETE ;] finally ;

\ Rejects a value for R, O's parameter, of an entity type or of another type
\ WIRE-ENTITY does not write.
: BODY-WRITES ( ^parameter ^operation -- )
   {: r:^ o:^ :}
   r PARAMETER-PROPERTY @ {: p:^ :}
   p COMPLEX? if exit then
   p PROPERTY-KIND @ MATCH option
      none OF p s" CALL-BODY" r o OMITTABLE? ARG-UNWRITTEN ENDOF
      some OF drop ENDOF
   ;MATCH ;

\ R's type is one CALL-BODY writes, when V gives R.
: BODY-TYPE ( ^parameter ^operation JSON:value -- )
   {: r:^ o:^ v :}
   r PARAMETER-PROPERTY @ {: p:^ :}
   v p PROPERTY-NAME @ JSON:MEMBER? if r o BODY-WRITES then ;

\ The value R's member of V holds, when V has one, after the members before
\ it, read by C with its frames cleared.
: BODY-PART ( ^JSON:writer ^parameter JSON:value ^wire -- ^JSON:writer )
   {: r:^ v c:^ :}
   r PARAMETER-PROPERTY @ {: p:^ :}
   v p PROPERTY-NAME @ JSON:FIND MATCH option
      none OF ENDOF
      some OF
         c WIRE-FRAMES @ 0 VEC:RESIZE
         p c MEMBER-IN
      ENDOF
   ;MATCH ;

: BODY-PARTS ( ^JSON:writer JSON:value ^operation ^wire -- ^JSON:writer )
   {: v o:^ c:^ :}
   o OPERATION-PARAMETERS @ [: v c BODY-PART ;] WALK-PARAMETERS ;

public

\ Appends the arguments of a V2 function import, `Name=literal&...`, or of a
\ V4 function, `(Name=literal,...)`, from an object of their plain values.
: CALL-ARGS ( JSON:value ^operation ^VEC:vector<u8> -- )
   {: v o:^ out:^ :}
   o OPERATION-ACTION @ if
      o s" a V2 function import or a V4 function for CALL-ARGS" s" CALL-BODY"
      MISCALLED
   then
   v o s" CALL-ARGS" CHECK-ARGS
   out VEC:COUNT {: n:n :}
   [: v o out PREDICATE-BYTES MEM:BYTES-ALLOC-LEN
      [: WRITE-ARGS ;] MEM:WITH-BYTES ;] catch {: code:n :}
   code 0<> if out n VEC:RESIZE-N code throw then ;

\ Writes a V4 action's body from an object of its parameters' plain values.
: CALL-BODY ( JSON:value ^operation ^JSON:writer -- ^JSON:writer )
   {: v o:^ w :}
   o OPERATION-ACTION @ 0= if
      o s" a V4 action for CALL-BODY" s" CALL-ARGS" MISCALLED
   then
   v o s" CALL-BODY" CHECK-ARGS
   o [: o v BODY-TYPE ;] EACH-PARAMETER
   w JSON:WRITE-OBJECT-START
   o OPERATION-HOLDER @ [: v o rot BODY-PARTS ;] WITH-WIRE
   JSON:WRITE-OBJECT-END ;

\ BATCH-BODY and EACH-BATCH-RESPONSE, a $batch request's body and its
\ response's, in the multipart/mixed form of RFC 2046 section 5.1 that OData
\ V2 Batch Processing sections 2.2 and 4.2 and OData 4.01 Part 1 section
\ 11.7.7 both take: a delimiter line is `--` and the boundary, the CRLF before
\ it the delimiter's own; a part's headers end at a blank line, and so does
\ an embedded HTTP message's head, or at the part's end, as a 204's does
\ when its blank line's CRLF is the delimiter's.

public

\ One request of a batch: its method, its path relative to the service
\ root, its JSON body, empty for none, and its If-Match value, empty for
\ none.
STRUCTURE part DERIVE addr
   FIELD method str
   FIELD path str
   FIELD body str
   FIELD if-match str
;STRUCTURE

private

: CRLF$ ( -- str ) s\" \r\n" ;

: PUT ( ^VEC:vector<u8> str -- ^VEC:vector<u8> )
   {: out:^ s:str :}
   s out VEC:APPEND out ;

: CRLF ( ^VEC:vector<u8> -- ^VEC:vector<u8> ) CRLF$ PUT ;

: HEADER ( ^VEC:vector<u8> str str -- ^VEC:vector<u8> )
   {: out:^ name:str value:str :}
   out name PUT s" : " PUT value PUT CRLF ;

\ The header, left out when its value is empty.
: GIVEN-HEADER ( ^VEC:vector<u8> str str -- ^VEC:vector<u8> )
   {: out:^ name:str value:str :}
   value STR:LEN 0= if out exit then
   out name value HEADER ;

\ What goes before the given boundary to make the changeset's. Its first
\ byte is not the given one's, so neither boundary starts the other: RFC
\ 2046 lets a reader take a line that starts with a boundary for its
\ delimiter.
: CHANGESET$ ( str -- str )
   s" c" STR:STARTS-WITH? if s" _changeset_" else s" changeset_" then ;

: DELIMIT ( ^VEC:vector<u8> str str -- ^VEC:vector<u8> )
   {: out:^ pre:str g:str :}
   out s" --" PUT pre PUT g PUT ;

\ Part i, from 0, as an application/http request; the CRLF after its body
\ is the next delimiter's.
: REQUEST ( ^VEC:vector<u8> ^part n -- ^VEC:vector<u8> )
   {: out:^ p:^ i:n :}
   out s" Content-Type" s" application/http" HEADER
   s" Content-Transfer-Encoding" s" binary" HEADER
   s" Content-ID" i 1+ FMT:INT$ HEADER CRLF
   p ODATA-PART:METHOD @ PUT s"  " PUT p ODATA-PART:PATH @ PUT
   s"  HTTP/1.1" PUT CRLF
   s" Accept" s" application/json" HEADER
   p ODATA-PART:BODY @ STR:LEN 0<> if
      s" Content-Type" s" application/json" HEADER
      s" Content-Length" p ODATA-PART:BODY @ STR:LEN FMT:INT$ HEADER
   then
   s" If-Match" p ODATA-PART:IF-MATCH @ GIVEN-HEADER CRLF
   p ODATA-PART:BODY @ PUT ;

: METHOD? ( str -- bool )
   {: m:str :}
   m s" POST" STR:= m s" PATCH" STR:= or m s" MERGE" STR:= or
   m s" PUT" STR:= or m s" DELETE" STR:= or ;

: FOUND-TEXT ( str -- )
   {: s:str :}
   REASON:FOUND s STR:LEN 0= if s" none" SAY exit then
   s QUOTE ;

: NO-PARTS ( -- )
   [: s" expected a part for BATCH-BODY" SAY REASON:FOUND s" none" SAY
      REASON:FIX s" give BATCH-BODY one part at least" SAY ;] BODY-REJECT ;

\ Part i, from 0, has method M, which BATCH-BODY does not send.
: BAD-METHOD ( str n -- )
   {: m:str i:n :}
   [: s" expected the method `POST`, `PATCH`, `MERGE`, `PUT` or `DELETE` for part "
      SAY i 1+ FMT:INT$ SAY
      m FOUND-TEXT
      REASON:FIX s" give part " SAY i 1+ FMT:INT$ SAY
      s"  one of those methods" SAY ;] BODY-REJECT ;

: CHECK-PARTS ( ^VEC:vector<part> -- )
   {: v:^ :}
   v VEC:COUNT 0= if NO-PARTS then
   v VEC:COUNT 0 ?do
      v i VEC:AT ODATA-PART:METHOD @ {: m:str :}
      m METHOD? 0= if m i BAD-METHOD then
   loop ;

\ The batch's body text from FROM to TO.
: BETWEEN ( str n n -- str )
   {: b:str from:n to:n :}
   b STR:DATA from + to from - >str ;

: FOUND-AT ( option<idx> -- n )
   MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ The offset of the first CRLF from FROM before TO, else TO.
: LINE-END ( str n n -- n )
   {: b:str from:n to:n :}
   b STR:DATA to >str CRLF$ from STR:FIND-SUB-FROM FOUND-AT
   dup 0< if drop to then ;

: LINE-AT ( str n n -- str )
   {: b:str from:n to:n :}
   b from b from to LINE-END BETWEEN ;

\ Rejections of a response. Each throws E-RESPONSE with the text `L:C:
\ expected X, found Y; fix`, L:C the place in the body, the Content-Type's
\ without it.

: RESPONSE-FIX ( str -- ) REASON:FIX SAY E-RESPONSE REASON:STOP ;

\ Opens the text at byte AT of the body, up to its expected part.
: PLACE-AT ( str n -- )
   {: b:str at:n :}
   REASON:OPEN
   b STR:DATA dup at + 1 1 0 REJECTION:POSITION drop REASON:AT
   REASON:EXPECTED ;

: FOUND-LINE ( str n n -- )
   {: b:str from:n to:n :}
   from to >= if s" " FOUND-TEXT exit then
   b from to LINE-AT FOUND-TEXT ;

: OF-BOUNDARY ( str -- ) s"  of boundary " SAY QUOTE ;

: TYPE-REJECT ( str -- )
   {: ct:str :}
   REASON:OPEN REASON:EXPECTED
   s" a Content-Type " SAY s" multipart/mixed" SAY-QUOTED
   s"  with a " SAY s" boundary" SAY-QUOTED s"  parameter" SAY
   ct FOUND-TEXT
   s" answer the batch as multipart/mixed with its boundary" RESPONSE-FIX ;

: NO-OPENING ( str n str -- )
   {: b:str at:n g:str :}
   b at PLACE-AT s" a delimiter line" SAY g OF-BOUNDARY
   s"  opening the parts" SAY s" " FOUND-TEXT
   s" open the parts with a line of `--` and the boundary" RESPONSE-FIX ;

: NO-PART ( str n n str -- )
   {: b:str at:n to:n g:str :}
   b at PLACE-AT s" a part after the first delimiter" SAY g OF-BOUNDARY
   b at to FOUND-LINE
   s" give the multipart one part at least" RESPONSE-FIX ;

: LINE-REJECT ( str n n str -- )
   {: b:str at:n to:n g:str :}
   b at PLACE-AT s" CRLF ending the delimiter line" SAY g OF-BOUNDARY
   b at to FOUND-LINE
   s" end the delimiter line with CRLF after the boundary" RESPONSE-FIX ;

: UNENDED ( str n str -- )
   {: b:str at:n g:str :}
   b at PLACE-AT s" a delimiter line" SAY g OF-BOUNDARY
   s"  after the part" SAY s" " FOUND-TEXT
   s" end each part with a delimiter line, the last with `--` after the boundary"
   RESPONSE-FIX ;

: SECOND-PART ( str n -- )
   {: b:str at:n :}
   b at PLACE-AT
   s" one changeset or one error response in the batch" SAY
   REASON:FOUND s" a second part" SAY
   s" answer the batch's one changeset in one part" RESPONSE-FIX ;

: PART-REJECT ( str n str -- )
   {: b:str at:n t:str :}
   b at PLACE-AT s" a part of Content-Type " SAY
   s" multipart/mixed" SAY-QUOTED s"  or " SAY
   s" application/http" SAY-QUOTED t FOUND-TEXT
   s" answer the changeset as one of those" RESPONSE-FIX ;

: CHANGESET-REJECT ( str n str -- )
   {: b:str at:n t:str :}
   b at PLACE-AT s" a " SAY s" boundary" SAY-QUOTED
   s"  parameter in the changeset's Content-Type" SAY t FOUND-TEXT
   s" give the changeset's Content-Type its boundary" RESPONSE-FIX ;

: HTTP-REJECT ( str n str -- )
   {: b:str at:n t:str :}
   b at PLACE-AT s" a part of Content-Type " SAY
   s" application/http" SAY-QUOTED s"  in the changeset" SAY t FOUND-TEXT
   s" answer each request of the changeset in an `application/http` part"
   RESPONSE-FIX ;

\ The part at AT has the Content-ID ID, which is not digits for a number
\ from 1 to SENT, the number of parts the request sent.
: ID-REJECT ( str n str n -- )
   {: b:str at:n id:str sent:n :}
   b at PLACE-AT s" a part whose " SAY s" Content-ID" SAY-QUOTED
   s"  is digits for a number from 1 to " SAY sent FMT:INT$ SAY
   REASON:FOUND id STR:LEN 0= if s" an empty value" SAY else id QUOTE then
   s" give each response the Content-ID of its request" RESPONSE-FIX ;

\ The part at AT has the Content-ID ID, which an earlier part has.
: REPEAT-REJECT ( str n n -- )
   {: b:str at:n id:n :}
   b at PLACE-AT s" one part for each " SAY s" Content-ID" SAY-QUOTED
   REASON:FOUND s" a second part for " SAY id FMT:INT$ QUOTE
   s" each response answers one request: give it that request's Content-ID"
   RESPONSE-FIX ;

: HEADER-REJECT ( str n n -- )
   {: b:str at:n to:n :}
   b at PLACE-AT s" a header line " SAY s" name: value" SAY-QUOTED
   b at to FOUND-LINE
   s" give each header line a name of ASCII letters, digits and !#$%&'*+-.^_`|~, then `:` and its value"
   RESPONSE-FIX ;

: VALUE-REJECT ( str n n -- )
   {: b:str at:n to:n :}
   b at PLACE-AT s" a header value without CR, LF or NUL" SAY
   b at to FOUND-LINE
   s" end each header line with CRLF and keep CR, LF and NUL out of its value"
   RESPONSE-FIX ;

: STATUS-REJECT ( str n n -- )
   {: b:str at:n to:n :}
   b at PLACE-AT s" a status line such as " SAY
   s" HTTP/1.1 201 Created" SAY-QUOTED b at to FOUND-LINE
   s" start each response with its status line" RESPONSE-FIX ;

\ A Content-Type's media type, trimmed.
: MEDIA ( str -- str )
   [char] ; STR:CUT drop drop STR:TRIM ;

\ A Content-Type's `boundary` value, and whether it is not empty.
: BOUNDARY-OF ( str -- str bool )
   s" boundary" HTTP-PARAM:RAW$ dup STR:LEN 0 > ;

: BATCH-BOUNDARY ( str -- str )
   {: ct:str :}
   ct MEDIA ct BOUNDARY-OF {: media:str g:str has:bool :}
   media s" multipart/mixed" STR:=CI has and 0= if ct TYPE-REJECT then
   g ;

\ Whether the text T stands at AT in S.
: TEXT-AT? ( n str str -- bool )
   {: at:n s:str t:str :}
   at t STR:LEN + s STR:LEN > if false exit then
   s STR:DATA at + t STR:LEN >str t STR:= ;

: DELIMITER? ( n str str -- bool )
   {: at:n s:str g:str :}
   at s s" --" TEXT-AT? at 2 + s g TEXT-AT? and ;

: DASHES-FROM ( n str -- n )
   {: at:n s:str :}
   s s\" \r\n--" at STR:FIND-SUB-FROM FOUND-AT ;

\ The offset of the first CRLF, `--` and boundary from FROM before TO, else
\ -1.
: DELIMITER-AT ( str n n str -- n )
   {: b:str from:n to:n g:str :}
   b STR:DATA to >str {: s:str :}
   from begin
      s DASHES-FROM
      dup 0< if false else dup 4 + s g TEXT-AT? 0= then
   while 1+ repeat ;

\ The offset of the first byte from AT that is no space or tab.
: PADDED ( n str -- n )
   {: at:n s:str :}
   at begin
      dup s STR:LEN < if
         s STR:DATA over + c@ dup 32 = swap 9 = or
      else false then
   while 1+ repeat ;

\ The offset past the delimiter line at AT, and whether it closes the
\ parts; transport padding, spaces and tabs, may stand before its CRLF.
: PAST-DELIMITER ( str n n str -- n bool )
   {: b:str at:n to:n g:str :}
   b STR:DATA to >str {: s:str :}
   at 2 + g STR:LEN + {: end:n :}
   end s s" --" TEXT-AT? if end 2 + true exit then
   end s PADDED {: pad:n :}
   pad s CRLF$ TEXT-AT? 0= if b at to g LINE-REJECT then
   pad 2 + false ;

\ The offset of the first part: past the first delimiter line, at FROM or
\ after the preamble's CRLF.
: OPENING ( str n n str -- n )
   {: b:str from:n to:n g:str :}
   from b STR:DATA to >str g DELIMITER? if from else
      b from to g DELIMITER-AT dup 0 >= if 2 + then
   then {: at:n :}
   at 0< if b from g NO-OPENING then
   b at to g PAST-DELIMITER {: next:n closed:bool :}
   closed if b at to g NO-PART then
   next ;

\ The end of the part at AT, the offset past the delimiter line after it,
\ and whether that line closes the parts.
: PART-END ( str n n str -- n n bool )
   {: b:str at:n to:n g:str :}
   b at to g DELIMITER-AT {: end:n :}
   end 0< if b at g UNENDED then
   end b end 2 + to g PAST-DELIMITER ;

\ The end of the head at FROM, at its blank line or at TO, and the offset
\ of the body after it.
: HEAD-END ( str n n -- n n )
   {: b:str from:n to:n :}
   from begin dup to < while
      b over to LINE-END
      2dup = if nip dup 2 + exit then
      nip 2 +
   repeat drop to to ;

\ Whether the byte is no RFC 9110 tchar: no visible ASCII, or a delimiter.
: NON-TCHAR? ( n -- bool )
   {: c:n :}
   c 33 < c 126 > or if true exit then
   s\" \"(),/:;<=>?@[\\]{}" c STR:INDEX-OF MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Whether the text is an RFC 9110 token: one tchar at least.
: TOKEN? ( str -- bool )
   {: s:str :}
   0 begin
      dup s STR:LEN < if s STR:DATA over + c@ NON-TCHAR? 0= else false then
   while 1+ repeat
   dup s STR:LEN = swap 0 > and ;

\ Whether the text holds a CR, LF or NUL, which RFC 9110 section 5.5 has a
\ recipient reject in a field value.
: BREAKS? ( str -- bool )
   {: s:str :}
   false s STR:LEN 0 ?do
      s STR:DATA i + c@ dup 0= over 10 = or swap 13 = or or
   loop ;

\ The offset of the line after the header line at FROM; a line that is no
\ `name: value` header is rejected: one that does not start with its name,
\ such as an obsolete folded continuation (RFC 9112 section 5.2), or whose
\ value BREAKS?.
: HEADER-NEXT ( str n n -- n )
   {: b:str from:n to:n :}
   b from to LINE-END {: end:n :}
   b from end BETWEEN [char] : STR:CUT {: key:str value:str has:bool :}
   has key STR:RTRIM TOKEN? and 0= if b from to HEADER-REJECT then
   value BREAKS? if b from to VALUE-REJECT then
   end 2 + ;

\ The name and the trimmed value of the header line at FROM.
: HEADER-AT ( str n n -- str str )
   LINE-AT [char] : STR:CUT drop {: key:str value:str :}
   key STR:TRIM value STR:TRIM ;

: HEADER-NAMED? ( str n n str -- bool )
   {: b:str at:n to:n name:str :}
   b at to HEADER-AT drop name STR:=CI ;

\ Rejects the first of the lines FROM to TO that is no `name: value` header.
: HEADER-LINES ( str n n -- )
   {: b:str from:n to:n :}
   from begin dup to < while b over to HEADER-NEXT nip repeat drop ;

\ The trimmed value of the first header NAME in the lines FROM to TO, and
\ whether one is there; a line that is no `name: value` header is rejected.
: HEADER-VALUE ( str n n str -- str bool )
   {: b:str from:n to:n name:str :}
   b from to HEADER-LINES
   from begin
      dup to < if b over to name HEADER-NAMED? 0= else false then
   while b over to LINE-END 2 + nip repeat {: at:n :}
   at to >= if b STR:DATA 0 >str false exit then
   b at to HEADER-AT nip true ;

\ The number the Content-ID header in the head lines FROM to TO holds, 0
\ for none; one that is not digits for a number from 1 to SENT, the number
\ of parts the request sent, is rejected at FROM.
: CONTENT-ID ( str n n n -- n )
   {: b:str from:n to:n sent:n :}
   b from to s" Content-ID" HEADER-VALUE {: id:str has:bool :}
   has 0= if 0 exit then
   id STR:PARSE-POS MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH {: num:n :}
   num 1 < num sent > or if b from id sent ID-REJECT then
   num ;

\ Marks the request number ID answered in SEEN, a flag for each part sent,
\ rejecting at FROM a number an earlier part has; 0, none, is not marked.
: ANSWERED ( str n n ^VEC:vector<bool> -- )
   {: b:str from:n id:n seen:^ :}
   id 0= if exit then
   seen id 1- VEC:AT {: p:^ :}
   p @ if b from id REPEAT-REJECT then
   true p ! ;

\ Whether the text holds a control byte but a tab, which no RFC 9112
\ status line holds.
: CONTROL? ( str -- bool )
   {: s:str :}
   false s STR:LEN 0 ?do
      s STR:DATA i + c@ dup 32 < over 9 <> and swap 127 = or or
   loop ;

\ The code of a status line `HTTP/x.y nnn reason`, and whether the line is
\ one.
: STATUS-OF ( str -- n bool )
   {: line:str :}
   line s" HTTP/" STR:STARTS-WITH? 0= if 0 false exit then
   line CONTROL? if 0 false exit then
   line 32 STR:CUT {: version:str rest:str has:bool :}
   rest STR:LEN 3 < if 0 false exit then
   rest STR:LEN 3 > if
      rest STR:DATA 3 + c@ 32 <> if 0 false exit then
   then
   rest STR:DATA 3 >str STR:PARSE-POS MATCH option
      none OF 0 false ENDOF
      some OF true ENDOF
   ;MATCH ;

\ Calls the quotation with the request number ID, then the status, head
\ (the lines after the status line) and body of the HTTP response FROM to TO.
: RESPONSE ( n str n n [ n n str str -- ] -- )
   {: id:n b:str from:n to:n q :}
   b from to HEAD-END {: head:n start:n :}
   b from head LINE-END {: end:n :}
   b from end BETWEEN STATUS-OF {: status:n ok:bool :}
   ok 0= if b from to STATUS-REJECT then
   end 2 + head min {: lines:n :}
   b lines head HEADER-LINES
   id status b lines head BETWEEN b start to BETWEEN q execute ;

\ The Content-Type of the part FROM to TO, the end of its head, and the
\ offset of its body.
: PART-TYPE ( str n n -- str n n )
   {: b:str from:n to:n :}
   b from to HEAD-END {: head:n start:n :}
   b from head s" Content-Type" HEADER-VALUE drop head start ;

: CHANGESET-PART ( n n str ^VEC:vector<bool> [ n n str str -- ] -- )
   {: from:n to:n b:str seen:^ q :}
   b from to PART-TYPE {: t:str head:n start:n :}
   t MEDIA s" application/http" STR:=CI 0= if b from t HTTP-REJECT then
   b from head seen VEC:COUNT CONTENT-ID {: id:n :}
   b from id seen ANSWERED
   id b start to q RESPONSE ;

\ Calls the quotation with each response of the changeset FROM to TO.
: CHANGESET ( str n n str ^VEC:vector<bool> [ n n str str -- ] -- )
   {: b:str from:n to:n d:str seen:^ q :}
   b from to d OPENING
   begin
      b over to d PART-END >r >r
      b seen q CHANGESET-PART
      r> r>
   until drop ;

: READ-PARTS ( ^VEC:vector<bool> str str [ n n str str -- ] -- )
   {: seen:^ ct:str b:str q :}
   ct BATCH-BOUNDARY {: g:str :}
   b STR:LEN {: len:n :}
   b 0 len g OPENING {: from:n :}
   b from len g PART-END {: to:n next:n closed:bool :}
   closed 0= if b next SECOND-PART then
   b from to PART-TYPE nip {: t:str start:n :}
   t MEDIA t BOUNDARY-OF {: media:str d:str has:bool :}
   media s" application/http" STR:=CI if 0 b start to q RESPONSE exit then
   media s" multipart/mixed" STR:=CI 0= if b from t PART-REJECT then
   has 0= if b from t CHANGESET-REJECT then
   b start to d seen q CHANGESET ;

\ Reads the response to a request of SENT parts, with a flag for each.
: READ-BATCH ( n str str [ n n str str -- ] -- )
   {: sent:n ct:str b:str q :}
   HEAP:ALLOCATOR sent [type] bool VEC:NEW-N {: seen:^ :}
   [: seen ct b q READ-PARTS ;] [: seen VEC:DELETE ;] finally ;

public

\ Appends a $batch request body of one changeset holding the parts, in
\ order, for the boundary.
: BATCH-BODY ( ^VEC:vector<part> str ^VEC:vector<u8> -- )
   {: v:^ g:str out:^ :}
   v CHECK-PARTS
   g CHANGESET$ {: pre:str :}
   out s" --" PUT g PUT CRLF
   s" Content-Type: multipart/mixed; boundary=" PUT pre PUT g PUT CRLF CRLF
   v VEC:COUNT 0 ?do pre g DELIMIT CRLF v i VEC:AT i REQUEST CRLF loop
   pre g DELIMIT s" --" PUT CRLF s" --" PUT g PUT s" --" PUT CRLF drop ;

\ Calls the quotation with the request number, status, head and body of each
\ response of the $batch body B, of SENT parts and Content-Type CT, in order.
: EACH-BATCH-PART ( n str str [ n n str str -- ] -- )
   {: sent:n ct:str b:str q :}
   sent ct b [: ( n n str str -- ) drop drop drop drop ;] READ-BATCH
   sent ct b q READ-BATCH ;

\ The trimmed value of the first header NAME, in any case, in the head, and
\ whether one is there.
: PART-HEADER ( str str -- str bool )
   {: h:str name:str :}
   h 0 h STR:LEN name HEADER-VALUE ;

\ Calls the quotation with the request number, status, ETag and body of
\ each response of a $batch response, as EACH-BATCH-PART does.
: EACH-BATCH-RESPONSE ( n str str [ n n str str -- ] -- )
   {: q :}
   [: ( n n str str -- ) swap s" ETag" PART-HEADER drop swap q execute ;]
   EACH-BATCH-PART ;

;package
