\ zip-raw.f - byte-preserving ZIP framing.
\ STORAGE CLASS. CALLER-OWNED: works on the archive handle's own buffers.
\ TASK-LOCAL: the patch bytes, src/lib/zip-state.f's PATCH slot.
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/span.f
require src/lib/utf8-scalar.f
require src/lib/zip-state.f
require src/lib/zip-types.f
require src/lib/zlib.f
require src/lib/os-file.f

package ZIP
using FFI

$04034B50 constant LOCAL-SIG
$02014B50 constant CENTRAL-SIG
$06054B50 constant END-SIG
$06064B50 constant END64-SIG
$07064B50 constant LOCATOR-SIG
$08074B50 constant DESCRIPTOR-SIG
$FFFFFFFF constant U32-MAX
$FFFF constant U16-MAX
$1E constant LOCAL-BYTES
$2E constant CENTRAL-BYTES
$16 constant END-BYTES
$38 constant END64-BYTES
$14 constant LOCATOR-BYTES
18 constant MEMBER-CELLS

: CENTRAL-OFF ( ^n -- ^n ) 0 cells + ;
: CENTRAL-LEN ( ^n -- ^n ) 1 cells + ;
: LOCAL-OFF ( ^n -- ^n ) 2 cells + ;
: LOCAL-LEN ( ^n -- ^n ) 3 cells + ;
: PACKED-SIZE ( ^n -- ^n ) 4 cells + ;
: PLAIN-SIZE ( ^n -- ^n ) 5 cells + ;
: ZIP64-OFFSET ( ^n -- ^n ) 6 cells + ;
\ A replacement's bytes, plain and as COMMIT writes them, by their offsets in
\ the staged file: the same bytes under method 0, deflated under method 8.
: REPLACE-OFF ( ^n -- ^n ) 7 cells + ;
: REPLACE-LEN ( ^n -- ^n ) 8 cells + ;
: REPLACE-CRC ( ^n -- ^n ) 9 cells + ;
: NEW-LOCAL ( ^n -- ^n ) 10 cells + ;
: PAYLOAD-OFF ( ^n -- ^n ) 11 cells + ;
: REMOVED ( ^n -- ^n ) 12 cells + ;
: REMOVED? ( ^n -- bool ) REMOVED @ 0<> ;
: MEMBER-DISK ( ^n -- ^n ) 13 cells + ;
: PACKED-OFF ( ^n -- ^n ) 14 cells + ;
: PACKED-LEN ( ^n -- ^n ) 15 cells + ;
: PACKED-METHOD ( ^n -- ^n ) 16 cells + ;
: REPLACED ( ^n -- ^n ) 17 cells + ;
: REPLACED? ( ^n -- bool ) REPLACED @ 0<> ;

\ A member ADD staged: a member's cells, only the replacement's and NEW-LOCAL in
\ use, then the next one staged and its name.
MEMBER-CELLS 3 + constant ADDED-CELLS
: ADDED-LINK ( ^n -- ^^n ) MEMBER-CELLS ptr-field ;
: ADDED-NAME-PTR ( ^n -- ^^u8 ) MEMBER-CELLS 1+ ptr-field ;
: ADDED-NAME-LEN ( ^n -- ^n ) MEMBER-CELLS 2 + cells + ;
: ADDED-NAME ( ^n -- str ) dup ADDED-NAME-PTR @ swap ADDED-NAME-LEN @ >str ;

: SAFE+ ( n n -- n ) + dup SIZE-CHECK ;
: SAFE* ( n n -- n ) {: left:n right:n :}
   left SIZE-CHECK right SIZE-CHECK
   right 0 <> if left MAX-SIZE right / > if E-SIZE throw then then
   left right * ;

: LE@ ( str -- n ) {: data:str :}
   0 data STR:LEN 0 ?do data STR:DATA i + c@ i 8 * lshift or loop ;
: LE! ( n ^u8 n -- ) {: value:n data:^ width:n :}
   width 0 ?do value i 8 * rshift >U8 data i + c! loop ;
: U16@ ( ^u8 -- n ) 2 >str LE@ ;
: U32@ ( ^u8 -- n ) 4 >str LE@ ;
: U64@ ( ^u8 -- n ) 8 >str LE@ dup SIZE-CHECK ;
: U16! ( n ^u8 -- ) 2 LE! ;
: U32! ( n ^u8 -- ) 4 LE! ;
: U64! ( n ^u8 -- ) 8 LE! ;

: RAW-RANGE ( ^archive-rec n n -- ) {: node:^ off:n len:n :}
   off SIZE-CHECK len SIZE-CHECK
   off node ARCHIVE-REC-RAW-LEN @ > if E-READ throw then
   len node ARCHIVE-REC-RAW-LEN @ off - > if E-READ throw then ;

: RAW-READ ( ^archive-rec n n ^u8 -- ) {: node:^ off:n len:n dst:^ :}
   0 begin dup len < while
      dup {: done:n :}
      node ARCHIVE-REC-SNAP-FD @ dst done + len done - off done +
      OS-FILE:PREAD {: got:n :}
      got 0 < if E-FS-IO throw then
      got 0= got len done - > or if E-READ throw then
      got +
   repeat drop ;

: SNAPSHOT-SPAN ( ^archive-rec n n -- ^u8 ) {: node:^ off:n len:n :}
   off node ARCHIVE-REC-DIRECTORY-OFF @ >= if
      off node ARCHIVE-REC-DIRECTORY-OFF @ - {: delta:n :}
      delta node ARCHIVE-REC-DIRECTORY-SIZE @ <= if
         len node ARCHIVE-REC-DIRECTORY-SIZE @ delta - <= if
            node ARCHIVE-REC-DIRECTORY-PTR @ delta + exit
         then
      then
   then
   len $10000 > if E-READ throw then
   node off len node ARCHIVE-REC-RAW-SCRATCH @ RAW-READ
   node ARCHIVE-REC-RAW-SCRATCH @ ;
: RAW-SPAN ( ^archive-rec n n -- ^u8 ) {: node:^ off:n len:n :}
   node off len RAW-RANGE
   node ARCHIVE-REC-RAW-PTR @ MATCH nullable
      none OF node off len SNAPSHOT-SPAN ENDOF
      some OF off + ENDOF
   ;MATCH ;
\ The mapped snapshot's first byte; parsing runs only while it is mapped.
: RAW-BASE ( ^archive-rec -- ^u8 )
   ARCHIVE-REC-RAW-PTR @
   MATCH nullable none OF E-READ throw ENDOF some OF ENDOF ;MATCH ;
: RAW-U16 ( ^archive-rec n -- n ) 2 RAW-SPAN U16@ ;
: PARTS ( ^archive-rec -- n ) ARCHIVE-REC-PART-COUNT @ 1 max ;
\ The snapshot offset of part disk's first byte, from which the offsets the
\ records give on that part count (APPNOTE 4.4.16); one file is part 0.
: PART-START ( ^archive-rec n -- n ) {: node:^ disk:n :}
   disk 0 < disk node PARTS >= or if E-READ throw then
   disk 0= if 0 exit then
   node ARCHIVE-REC-PART-STARTS @ disk SPAN:CELL@ ;
: RAW-U32 ( ^archive-rec n -- n ) 4 RAW-SPAN U32@ ;
: RAW-U64 ( ^archive-rec n -- n ) 8 RAW-SPAN U64@ ;
: SIGNATURE! ( ^archive-rec n n -- ) {: node:^ off:n sig:n :}
   node off RAW-U32 sig <> if E-READ throw then ;

: END-MATCH? ( ^archive-rec n -- bool ) {: node:^ off:n :}
   node off RAW-U32 END-SIG <> if false exit then
   node off $14 + RAW-U16 off + END-BYTES + node ARCHIVE-REC-RAW-LEN @ = ;
: FIND-END ( ^archive-rec -- n ) {: node:^ :}
   node ARCHIVE-REC-RAW-LEN @ END-BYTES - dup 0 < if E-OPEN throw then
   begin dup node ARCHIVE-REC-RAW-LEN @ END-BYTES - U16-MAX - 0 max >= while
      node over END-MATCH? if exit then 1-
   repeat E-OPEN throw ;

: HAS-END64? ( ^archive-rec -- bool ) {: node:^ :}
   node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES < if false exit then
   node node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - RAW-U32 LOCATOR-SIG = ;
: END64-MATCH? ( ^archive-rec n -- bool ) {: node:^ off:n :}
   node off RAW-U32 END64-SIG <> if false exit then
   node off 4 + 8 RAW-SPAN 8 >str LE@
   node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - off - $C - = ;

: LOCATOR-OFFSET ( ^archive-rec -- n ) {: node:^ :}
   node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - {: loc:n :}
   node loc 8 + RAW-U64 node node loc 4 + RAW-U32 PART-START SAFE+ ;

: DIRECT-END64? ( ^archive-rec n -- bool ) {: node:^ off:n :}
   off node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - END64-BYTES - >
   if false exit then
   node off END64-MATCH? ;

: DIRECTORY-STRUCTURE? ( ^archive-rec n n n -- bool )
   {: node:^ start:n size:n count:n :}
   count 0 < if false exit then
   count size CENTRAL-BYTES / > if false exit then
   0 count 0 ?do
      dup {: used:n :}
      size used - CENTRAL-BYTES < if drop false unloop exit then
      node start used + CENTRAL-BYTES RAW-SPAN {: central:^ :}
      central U32@ CENTRAL-SIG <> if drop false unloop exit then
      central $1C + U16@ central $1E + U16@ +
         central $20 + U16@ + CENTRAL-BYTES + +
      dup size > if drop false unloop exit then
   loop size = ;

: PREFIX-END64? ( ^archive-rec n -- bool ) {: node:^ off:n :}
   node off END64-MATCH? 0= if false exit then
   node LOCATOR-OFFSET {: located:n :}
   off located < if false exit then
   node off $28 + 8 RAW-SPAN 8 >str LE@ {: size:n :}
   size 0 < size located > or if false exit then
   node off $14 + RAW-U32 dup node PARTS >= if drop false exit then
   node swap PART-START node off $30 + 8 RAW-SPAN 8 >str LE@ +
   located size - <> if false exit then
   node off $20 + 8 RAW-SPAN 8 >str LE@ {: count:n :}
   node off size - size count DIRECTORY-STRUCTURE? ;

: FIND-END64 ( ^archive-rec -- n ) {: node:^ :}
   node LOCATOR-OFFSET dup node swap DIRECT-END64? if exit then drop
   node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - END64-BYTES -
   begin dup 0 >= while
      node over PREFIX-END64? if exit then 1-
   repeat E-READ throw ;

\ A split archive's last part holds only the directory entries written to it.
: ENTRIES-CHECK ( n n ^archive-rec -- ) {: here:n total:n node:^ :}
   node PARTS 1 = if here total <> else here total > then
   if E-READ throw then ;

\ The base: the directory's offset in the snapshot less its offset recorded
\ on its part. Only a split archive's first part could carry a prefix, which
\ would shift its records alone, so a split archive with one is E-OPEN.
: BASE! ( ^archive-rec n n -- ) {: node:^ disk:n recorded:n :}
   node ARCHIVE-REC-DIRECTORY-OFF @ node disk PART-START - recorded -
   {: base:n :}
   base node ARCHIVE-REC-ZIP-BASE !
   node PARTS 1 > base 0<> and if E-OPEN throw then ;

\ The end record is on the last part, and names the part the directory
\ starts on.
: END-CLASSIC ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-END-OFF @ {: off:n :}
   node off 4 + RAW-U16 1+ node PARTS <> if E-PARTS throw then
   node off 8 + RAW-U16 node off $A + RAW-U16 node ENTRIES-CHECK
   node off $A + RAW-U16 node ARCHIVE-REC-MEMBER-COUNT !
   node off $C + RAW-U32 node ARCHIVE-REC-DIRECTORY-SIZE !
   off node ARCHIVE-REC-DIRECTORY-SIZE @ - node ARCHIVE-REC-DIRECTORY-OFF !
   node node off 6 + RAW-U16 node off $10 + RAW-U32 BASE! ;

: END-FIELD-MATCH? ( n n n -- bool )
   {: found:n expected:n sentinel:n :}
   found expected = found sentinel = or ;

: LOCATOR-CHECK ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-END-OFF @ LOCATOR-BYTES - {: loc:n :}
   node loc $10 + RAW-U32 node PARTS <> if E-PARTS throw then
   node loc 4 + RAW-U32 node PARTS >= if E-OPEN throw then ;

: END-WIDE ( ^archive-rec -- ) {: node:^ :}
   node LOCATOR-CHECK
   node FIND-END64 {: off:n :}
   off node ARCHIVE-REC-END64-OFF !
   node off $10 + RAW-U32 {: last:n :}
   node off $14 + RAW-U32 {: first:n :}
   node off $18 + RAW-U64 {: here:n :}
   last 1+ node PARTS <> if E-READ throw then
   here node off $20 + RAW-U64 node ENTRIES-CHECK
   node off $20 + RAW-U64 node ARCHIVE-REC-MEMBER-COUNT !
   node off $28 + RAW-U64 node ARCHIVE-REC-DIRECTORY-SIZE !
   node ARCHIVE-REC-END-OFF @ {: classic:n :}
   node classic 4 + RAW-U16 last U16-MAX END-FIELD-MATCH? 0= if E-OPEN throw then
   node classic 6 + RAW-U16 first U16-MAX END-FIELD-MATCH? 0= if E-OPEN throw then
   node classic 8 + RAW-U16 here U16-MAX
      END-FIELD-MATCH? 0= if E-OPEN throw then
   node classic $A + RAW-U16 node ARCHIVE-REC-MEMBER-COUNT @ U16-MAX
      END-FIELD-MATCH? 0= if E-OPEN throw then
   node classic $C + RAW-U32 node ARCHIVE-REC-DIRECTORY-SIZE @ U32-MAX
      END-FIELD-MATCH? 0= if E-OPEN throw then
   node classic $10 + RAW-U32 node off $30 + RAW-U64 U32-MAX
      END-FIELD-MATCH? 0= if E-OPEN throw then
   off node ARCHIVE-REC-DIRECTORY-SIZE @ - node ARCHIVE-REC-DIRECTORY-OFF !
   node first node off $30 + RAW-U64 BASE! ;

: MEMBER-AT ( ^archive-rec n -- ^n ) {: node:^ idx:n :}
   node ARCHIVE-REC-MEMBERS @ idx MEMBER-CELLS * cells + ;
\ zlib's crc32 reads at most U32-MAX bytes a call; a member may be longer.
: CRC-STEP ( n str -- n str ) {: crc:n data:str :}
   data STR:LEN U32-MAX min {: step:n :}
   crc >U32 data STR:DATA step >str ZLIB:CRC32-FEED
   data STR:DATA step + data STR:LEN step - >str ;
\ The finalized CRC-32 of bytes whose earlier part's CRC-32 is n, followed by
\ these bytes: a member's CRC-32 is fed piece by piece from 0.
: CRC-FEED ( n str -- n )
   begin dup STR:LEN 0 > while CRC-STEP repeat drop ;
: CRC32 ( str -- n ) 0 swap CRC-FEED ;

: CENTRAL-PTR ( ^archive-rec ^n -- ^u8 )
   CENTRAL-OFF @ CENTRAL-BYTES RAW-SPAN ;
: CENTRAL-NAME ( ^archive-rec ^n -- str )
   CENTRAL-PTR dup CENTRAL-BYTES + swap $1C + U16@ >str ;
: EXTRA-SPAN ( ^archive-rec ^n -- str )
   CENTRAL-PTR {: data:^ :}
   data CENTRAL-BYTES + data $1C + U16@ + data $1E + U16@ >str ;

: EXTRA-CHECK ( str -- ) {: data:str :}
   data STR:LEN 4 < if E-READ throw then
   data STR:DATA 2 + U16@ data STR:LEN 4 - > if E-READ throw then ;
: EXTRA-VALIDATE ( str -- )
   begin dup STR:LEN 0 > while
      dup STR:LEN 4 < if E-OPEN throw then
      dup STR:DATA 2 + U16@ over STR:LEN 4 - > if E-OPEN throw then
      dup STR:DATA 2 + U16@ 4 + {: step:n :}
      dup STR:DATA step + swap STR:LEN step - >str
   repeat drop ;
: EXTRA-FIND ( str n -- str ) {: data:str tag:n :}
   data begin dup STR:LEN 0 > while
      dup EXTRA-CHECK dup STR:DATA U16@ tag = if exit then
      dup STR:DATA 2 + U16@ 4 + {: step:n :}
      dup STR:DATA step + swap STR:LEN step - >str
   repeat ;

$7075 constant UNICODE-PATH-TAG

\ Info-ZIP's Unicode Path field (APPNOTE 4.6.9): version 1, the CRC-32 of the
\ header's name, then a nonempty UTF-8 name; any other field declares nothing.
: UNICODE-PATH ( ^archive-rec ^n -- str bool ) {: node:^ member:^ :}
   node member EXTRA-SPAN UNICODE-PATH-TAG EXTRA-FIND {: field:str :}
   field STR:LEN 0= if field false exit then
   field STR:DATA 2 + U16@ 5 - {: len:n :}
   field STR:DATA 4 + {: body:^ :}
   len 1 < if field false exit then
   body c@ 1 <> if field false exit then
   body 1 + U32@ node member CENTRAL-NAME CRC32 <> if field false exit then
   body 5 + len >str true ;

: UNICODE-CHECK ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node member UNICODE-PATH {: path:str found:bool :}
   found if path UTF8:VALID? 0= if E-OPEN throw then then ;

: WIDE-FIELD ( str -- str n ) {: data:str :}
   data STR:LEN 8 < if E-READ throw then
   data STR:DATA 8 + data STR:LEN 8 - >str data STR:DATA U64@ ;
: WIDE-DISK ( str ^n -- str ) {: data:str member:^ :}
   data STR:LEN 4 < if E-READ throw then
   data STR:DATA U32@ member MEMBER-DISK !
   data STR:DATA 4 + data STR:LEN 4 - >str ;
: PARSE-WIDE ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node member CENTRAL-PTR {: central:^ :}
   node member EXTRA-SPAN 1 EXTRA-FIND {: extra:str :}
   central $18 + U32@ U32-MAX =
   central $14 + U32@ U32-MAX = or
   central $2A + U32@ U32-MAX = or
   central $22 + U16@ U16-MAX = or {: needed:bool :}
   extra STR:LEN 0= if
      needed if E-OPEN throw then
      exit
   then
   needed 0= if exit then
   extra STR:DATA 2 + U16@ {: size:n :}
   extra STR:DATA 4 + size >str
   central $18 + U32@ U32-MAX = if WIDE-FIELD member PLAIN-SIZE ! then
   central $14 + U32@ U32-MAX = if WIDE-FIELD member PACKED-SIZE ! then
   central $2A + U32@ U32-MAX = if
      dup STR:DATA node RAW-BASE - member ZIP64-OFFSET !
      WIDE-FIELD member LOCAL-OFF !
   then
   central $22 + U16@ U16-MAX = if member WIDE-DISK then
   dup STR:LEN 0<> if
      size 24 <> size 28 <> and if E-OPEN throw then
      extra STR:DATA 4 + U64@ member PLAIN-SIZE @ <> if E-OPEN throw then
      extra STR:DATA $C + U64@ member PACKED-SIZE @ <> if E-OPEN throw then
      extra STR:DATA $14 + U64@ member LOCAL-OFF @ <> if E-OPEN throw then
      size 28 = if
         extra STR:DATA $1C + U32@ member MEMBER-DISK @ <> if E-OPEN throw then
      then
   then drop ;

: MEMBER-CENTRAL ( ^archive-rec ^n n -- n ) {: node:^ member:^ off:n :}
   node off RAW-U32 CENTRAL-SIG <> if E-OPEN throw then
   off member CENTRAL-OFF !
   node member CENTRAL-PTR {: data:^ :}
   CENTRAL-BYTES data $1C + U16@ + data $1E + U16@ + data $20 + U16@ +
   dup member CENTRAL-LEN ! off + {: next:n :}
   node off member CENTRAL-LEN @ RAW-SPAN drop
   data $14 + U32@ member PACKED-SIZE !
   data $18 + U32@ member PLAIN-SIZE !
   data $2A + U32@ member LOCAL-OFF !
   data $22 + U16@ member MEMBER-DISK !
   node member EXTRA-SPAN EXTRA-VALIDATE
   data 8 + U16@ $800 and 0<> if
      node member CENTRAL-NAME UTF8:VALID? 0= if E-OPEN throw then
      data CENTRAL-BYTES + data $1C + U16@ + data $1E + U16@ +
         data $20 + U16@ >str UTF8:VALID? 0= if E-OPEN throw then
   else node member UNICODE-CHECK then
   node member PARSE-WIDE next ;

: WIDE-DESCRIPTOR? ( ^archive-rec ^n -- bool ) {: node:^ member:^ :}
   node member LOCAL-OFF @ LOCAL-BYTES RAW-SPAN {: local:^ :}
   local $12 + U32@ U32-MAX = local $16 + U32@ U32-MAX = or
   member PACKED-SIZE @ U32-MAX >= or member PLAIN-SIZE @ U32-MAX >= or ;

: DESCRIPTOR-MATCH? ( ^archive-rec ^n n bool -- bool )
   {: node:^ member:^ off:n wide:bool :}
   node off RAW-U32 node member CENTRAL-PTR $10 + U32@ <> if false exit then
   wide if
      node off 4 + 8 RAW-SPAN 8 >str LE@ member PACKED-SIZE @ =
      node off $C + 8 RAW-SPAN 8 >str LE@ member PLAIN-SIZE @ = and
   else
      node off 4 + RAW-U32 member PACKED-SIZE @ =
      node off 8 + RAW-U32 member PLAIN-SIZE @ = and
   then ;

\ The length of the member's descriptor at off with sizes of that width, its
\ signature included; 0 when none is there.
: DESCRIPTOR-AT ( ^archive-rec ^n n bool -- n )
   {: node:^ member:^ off:n wide:bool :}
   wide if $14 else $C then {: len:n :}
   node off RAW-U32 DESCRIPTOR-SIG = if
      node member off 4 + wide DESCRIPTOR-MATCH? if len 4 + exit then
   then
   node member off wide DESCRIPTOR-MATCH? if len else 0 then ;

\ Some writers declare 8-byte sizes and write 4. The declared width is tried
\ first: an empty member's 8-byte descriptor starts as a 4-byte one does.
: DESCRIPTOR-LEN ( ^archive-rec ^n n -- n )
   {: node:^ member:^ off:n :}
   node member WIDE-DESCRIPTOR? {: wide:bool :}
   node member off wide DESCRIPTOR-AT dup 0<> if exit then drop
   node member off wide 0= DESCRIPTOR-AT
   dup 0= if E-READ throw then ;

: MEMBER-LOCAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   member LOCAL-OFF @ node ARCHIVE-REC-ZIP-BASE @ SAFE+
   node member MEMBER-DISK @ PART-START SAFE+ {: off:n :}
   off member LOCAL-OFF ! node off LOCAL-SIG SIGNATURE!
   node off LOCAL-BYTES RAW-SPAN {: data:^ :}
   LOCAL-BYTES data $1A + U16@ + data $1C + U16@ +
   off + member PAYLOAD-OFF !
   LOCAL-BYTES data $1A + U16@ + data $1C + U16@ +
   member PACKED-SIZE @ SAFE+ {: len:n :}
   data 6 + U16@ 8 and 0 <> if
      len node member off len SAFE+ DESCRIPTOR-LEN SAFE+
   else len then member LOCAL-LEN !
   node off member LOCAL-LEN @ RAW-SPAN drop
   off node ARCHIVE-REC-PREFIX-SIZE @ min node ARCHIVE-REC-PREFIX-SIZE ! ;

: PARSE-MEMBERS ( ^archive-rec -- ) {: node:^ :}
   node node ARCHIVE-REC-MEMBER-COUNT @ MEMBER-CELLS cells SAFE* BUFFER-ALLOC
      CELL-VIEW node ARCHIVE-REC-MEMBERS !
   node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-PREFIX-SIZE !
   node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      dup node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-DIRECTORY-SIZE @ +
         CENTRAL-BYTES - > if E-OPEN throw then
      node i MEMBER-AT {: member:^ :}
      node member rot MEMBER-CENTRAL
      dup node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-DIRECTORY-SIZE @ +
         > if E-OPEN throw then
      node member MEMBER-LOCAL
   loop dup node ARCHIVE-REC-DIRECTORY-TAIL !
   node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-DIRECTORY-SIZE @ SAFE+ <>
      if E-OPEN throw then ;

: PARSE-RAW ( ^archive-rec -- )
   {: node:^ :}
   node FIND-END node ARCHIVE-REC-END-OFF !
   node HAS-END64? if node END-WIDE else node END-CLASSIC then
   node ARCHIVE-REC-ZIP-BASE @ SIZE-CHECK
   node node node ARCHIVE-REC-DIRECTORY-OFF @
      node ARCHIVE-REC-DIRECTORY-SIZE @ RAW-SPAN
      node ARCHIVE-REC-DIRECTORY-SIZE @ >str COPY-IN STR:DATA
   node ARCHIVE-REC-DIRECTORY-PTR !
   node PARSE-MEMBERS ;

: EMIT-BYTES ( ^archive-rec str -- )
   {: node:^ data:str :}
   node ARCHIVE-REC-OUT-LEN @ data STR:LEN SAFE+ {: next:n :}
   node ARCHIVE-REC-TEMP-FD @ >FD data FD:WRITE-FULL
   next node ARCHIVE-REC-OUT-LEN ! ;
: EMIT-FILE ( ^archive-rec n n n -- )
   {: node:^ fd:n off:n len:n :}
   0 begin dup len < while
      dup {: cursor:n :}
      len cursor - $4000 min {: want:n :}
      fd node ARCHIVE-REC-COPY-BUF @ want off cursor +
      OS-FILE:PREAD {: got:n :}
      got 0 <= got want > or if E-COMMIT throw then
      node node ARCHIVE-REC-COPY-BUF @ got >str EMIT-BYTES got +
   repeat drop ;
: EMIT-RAW ( ^archive-rec n n -- )
   {: node:^ off:n len:n :}
   node off len RAW-RANGE
   node node ARCHIVE-REC-SNAP-FD @ off len EMIT-FILE ;
: EMIT-PACKED ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node node ARCHIVE-REC-STAGED-FD @
      member PACKED-OFF @ member PACKED-LEN @ EMIT-FILE ;
: EMIT-NUMBER ( ^archive-rec n n -- )
   {: node:^ value:n width:n :}
   value PATCH width LE!
   node PATCH width >str EMIT-BYTES ;
: EMIT-U16 ( ^archive-rec n -- ) 2 EMIT-NUMBER ;
: EMIT-U32 ( ^archive-rec n -- ) 4 EMIT-NUMBER ;
: EMIT-U64 ( ^archive-rec n -- ) 8 EMIT-NUMBER ;
: READ-PATCH ( ^archive-rec n n -- ) {: node:^ off:n len:n :}
   0 begin dup len < while
      dup {: done:n :}
      node ARCHIVE-REC-TEMP-FD @ PATCH done + len done - off done +
      OS-FILE:PREAD
      {: got:n :}
      got 0 <= got len done - > or if E-COMMIT throw then
      got +
   repeat drop ;
: WRITE-AT ( n str n -- ) {: fd:n bytes:str off:n :}
   0 begin dup bytes STR:LEN < while
      dup {: done:n :}
      bytes STR:LEN done - {: ask:n :}
      fd bytes STR:DATA done + ask >str off done + OS-FILE:PWRITE {: got:n :}
      got 0 < if OS-FILE:ERRNO E-FS-IO FS:ERRNO-STOP then
      got 0= got ask > or if E-FS-IO throw then
      got +
   repeat drop ;
: OUT-AT ( ^archive-rec n n -- ^u8 )
   {: node:^ off:n len:n :}
   len SCRATCH-BYTES > if E-COMMIT throw then
   node off len READ-PATCH PATCH ;
: PATCH-FLUSH ( ^archive-rec n n -- ) {: node:^ off:n len:n :}
   node ARCHIVE-REC-TEMP-FD @ PATCH len >str off WRITE-AT ;
: OUTPUT-SIZE ( ^n -- n )
   dup REPLACED? if REPLACE-LEN else PLAIN-SIZE then @ ;
: OUTPUT-COMPRESSED ( ^n -- n )
   dup REPLACED? if PACKED-LEN else PACKED-SIZE then @ ;
: SIZE64? ( ^n -- bool )
   dup OUTPUT-SIZE U32-MAX >= swap OUTPUT-COMPRESSED U32-MAX >= or ;
: OFFSET64? ( ^n -- bool ) NEW-LOCAL @ U32-MAX >= ;
: CENTRAL64? ( ^n -- bool ) dup SIZE64? swap OFFSET64? or ;

: STAMPED? ( ^archive-rec -- bool ) ARCHIVE-REC-STAMPED @ 0<> ;

\ A DOS time and date (APPNOTE 4.4.6), the date in n's high 16 bits, written
\ at a record's time field and the date field after it.
: TIME! ( n ^u8 -- ) {: stamp:n at:^ :}
   stamp $FFFF and at U16! stamp 16 rshift at 2 + U16! ;

: STAMP-TIME ( ^archive-rec ^u8 -- ) {: node:^ at:^ :}
   node STAMPED? if node ARCHIVE-REC-STAMP @ at TIME! then ;

\ The fields a stamped archive's records leave out, which hold nothing but
\ times: NTFS's (APPNOTE 4.5.5) and Info-ZIP's extended timestamp (APPNOTE 4.6.1).
$000A constant NTFS-TAG
$5455 constant TIMESTAMP-TAG

: TIME-FIELD? ( ^archive-rec n -- bool ) {: node:^ tag:n :}
   tag NTFS-TAG = tag TIMESTAMP-TAG = or node STAMPED? and ;

\ Each field of data but those whose tag skip? takes.
: EMIT-FIELDS ( ^archive-rec str [ n -- bool ] -- ) {: node:^ data:str skip? :}
   data begin dup STR:LEN 0 > while
      dup EXTRA-CHECK dup STR:DATA 2 + U16@ 4 + {: step:n :}
      dup STR:DATA U16@ skip? execute 0= if
         node over STR:DATA step >str EMIT-BYTES
      then
      dup STR:DATA step + swap STR:LEN step - >str
   repeat drop ;

\ A replaced member's fields but its ZIP64 field, which its writer makes anew,
\ and on a stamped archive its time fields.
: EMIT-EXTRAS ( ^archive-rec str -- ) {: node:^ data:str :}
   node data [: dup 1 = swap node swap TIME-FIELD? or ;] EMIT-FIELDS ;

: EMIT-WIDE-SIZES ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node member OUTPUT-SIZE EMIT-U64
   node member OUTPUT-COMPRESSED EMIT-U64 ;
\ A local record's ZIP64 field (APPNOTE 4.5.3), which holds both sizes.
: LOCAL-WIDE ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   member SIZE64? 0= if exit then
   node 1 EMIT-U16 node $10 EMIT-U16 node member EMIT-WIDE-SIZES ;
: LOCAL-EXTRAS ( ^archive-rec ^n ^u8 -- ) {: node:^ member:^ data:^ :}
   data $1C + U16@ {: extra-len:n :}
   node node member LOCAL-OFF @ LOCAL-BYTES + data $1A + U16@ +
      extra-len RAW-SPAN
   extra-len >str EMIT-EXTRAS
   node member LOCAL-WIDE ;

: PATCH-CONTENT ( ^n ^u8 n -- ) {: member:^ data:^ delta:n :}
   data 6 delta + + U16@ $800 and data 6 delta + + U16!
   member PACKED-METHOD @ data 8 delta + + U16!
   member REPLACE-CRC @ data $E delta + + U32!
   member PACKED-LEN @ U32-MAX min data $12 delta + + U32!
   member REPLACE-LEN @ U32-MAX min data $16 delta + + U32! ;

: WIDE-VERSION ( bool -- n ) if $2D else $14 then ;

\ A kept member's local record on a stamped archive: its own bytes but the
\ time and the time fields.
: STAMP-LOCAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node member LOCAL-OFF @ LOCAL-BYTES RAW-SPAN {: original:^ :}
   original $1A + U16@ original $1C + U16@ {: name-len:n extra-len:n :}
   node original LOCAL-BYTES >str EMIT-BYTES
   member LOCAL-OFF @ LOCAL-BYTES + {: name-off:n :}
   node name-off name-len EMIT-RAW
   node ARCHIVE-REC-OUT-LEN @ {: extras:n :}
   node node name-off name-len + extra-len RAW-SPAN extra-len >str
      [: node swap TIME-FIELD? ;] EMIT-FIELDS
   node start LOCAL-BYTES OUT-AT {: header:^ :}
   node ARCHIVE-REC-OUT-LEN @ extras - header $1C + U16!
   node header $A + STAMP-TIME
   node start LOCAL-BYTES PATCH-FLUSH
   LOCAL-BYTES name-len + extra-len + {: head:n :}
   node member LOCAL-OFF @ head + member LOCAL-LEN @ head - EMIT-RAW ;

: WRITE-LOCAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node ARCHIVE-REC-OUT-LEN @ node ARCHIVE-REC-ZIP-BASE @ - dup SIZE-CHECK
      member NEW-LOCAL !
   member REPLACED? 0= if
      node STAMPED? if node member STAMP-LOCAL exit then
      node member LOCAL-OFF @ member LOCAL-LEN @ EMIT-RAW exit
   then
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node member LOCAL-OFF @ LOCAL-BYTES RAW-SPAN {: original:^ :}
   node original LOCAL-BYTES >str EMIT-BYTES
   node member LOCAL-OFF @ LOCAL-BYTES + original $1A + U16@ EMIT-RAW
   node ARCHIVE-REC-OUT-LEN @ {: extras:n :}
   node member original LOCAL-EXTRAS
   node start LOCAL-BYTES OUT-AT {: header:^ :}
   node ARCHIVE-REC-OUT-LEN @ extras - dup U16-MAX > if E-SIZE throw then
      header $1C + U16!
   member header 0 PATCH-CONTENT
   member SIZE64? WIDE-VERSION header 4 + U16!
   node header $A + STAMP-TIME
   node start LOCAL-BYTES PATCH-FLUSH
   node member EMIT-PACKED ;

\ The bytes of a central record's ZIP64 field: none, or its tag and length,
\ then the sizes and the offset the record's own fields cannot hold.
: WIDE-BYTES ( ^n -- n ) {: member:^ :}
   member CENTRAL64? 0= if 0 exit then
   member SIZE64? if $14 else 4 then member OFFSET64? if 8 + then ;
: CENTRAL-WIDE ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   member CENTRAL64? 0= if exit then
   node 1 EMIT-U16 node member WIDE-BYTES 4 - EMIT-U16
   member SIZE64? if node member EMIT-WIDE-SIZES then
   member OFFSET64? if node member NEW-LOCAL @ EMIT-U64 then ;
: CENTRAL-EXTRAS ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node node member EXTRA-SPAN EMIT-EXTRAS node member CENTRAL-WIDE ;

: PATCH-CENTRAL ( ^archive-rec ^n n n -- )
   {: node:^ member:^ start:n extras:n :}
   node start CENTRAL-BYTES OUT-AT {: header:^ :}
   extras dup U16-MAX > if E-SIZE throw then header $1E + U16!
   member NEW-LOCAL @ U32-MAX min header $2A + U32!
   member OUTPUT-COMPRESSED U32-MAX min header $14 + U32!
   member OUTPUT-SIZE U32-MAX min header $18 + U32!
   0 header $22 + U16!
   member CENTRAL64? if $2D header 6 + U16! then
   member SIZE64? if
      U32-MAX header $14 + U32! U32-MAX header $18 + U32!
   then
   member REPLACED? if member header 2 PATCH-CONTENT then
   node header $C + STAMP-TIME
   node start CENTRAL-BYTES PATCH-FLUSH ;

: REBUILD-CENTRAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node member CENTRAL-PTR {: original:^ :}
   node original CENTRAL-BYTES original $1C + U16@ + >str EMIT-BYTES
   node ARCHIVE-REC-OUT-LEN @ {: extra-start:n :}
   node member CENTRAL-EXTRAS
   node ARCHIVE-REC-OUT-LEN @ extra-start - {: extras:n :}
   node original CENTRAL-BYTES + original $1C + U16@ + original $1E + U16@ +
   original $20 + U16@ >str EMIT-BYTES
   node member start extras PATCH-CENTRAL ;

: OFFSET-INSERTION ( ^u8 ^u8 -- n ) {: central:^ extra:^ :}
   extra central - 4 +
   central $18 + U32@ U32-MAX = if 8 + then
   central $14 + U32@ U32-MAX = if 8 + then ;

\ A kept member whose new offset needs the ZIP64 offset its record lacks.
: PROMOTE? ( ^n -- bool ) dup OFFSET64? swap ZIP64-OFFSET @ 0= and ;

\ Field's bytes with the new local offset at split, in place of skip bytes.
: SPLICE ( ^archive-rec ^n str n n -- )
   {: node:^ member:^ field:str split:n skip:n :}
   node field STR:DATA split >str EMIT-BYTES
   node member NEW-LOCAL @ EMIT-U64
   node field STR:DATA split + skip + field STR:LEN split - skip - >str
      EMIT-BYTES ;

\ A kept member's ZIP64 field: the new offset in place of the one it holds, or
\ inserted after its sizes when it holds none and the new offset needs it.
: KEPT-WIDE ( ^archive-rec ^n str -- ) {: node:^ member:^ field:str :}
   node member CENTRAL-PTR {: central:^ :}
   field STR:DATA central - {: at:n :}
   member ZIP64-OFFSET @ 0<> if
      node member field member ZIP64-OFFSET @ member CENTRAL-OFF @ - at - 8
         SPLICE exit
   then
   member PROMOTE? if
      node 1 EMIT-U16 node field STR:DATA 2 + U16@ 8 + EMIT-U16
      node member field STR:DATA 4 + field STR:LEN 4 - >str
         central field STR:DATA OFFSET-INSERTION at - 4 - 0 SPLICE exit
   then
   node field EMIT-BYTES ;

\ The extra fields of a kept member's central record: all but a stamped
\ archive's time fields, the first ZIP64 field carrying the new offset.
: KEPT-FIELDS ( ^archive-rec ^n str -- ) {: node:^ member:^ data:str :}
   node member EXTRA-SPAN 1 EXTRA-FIND STR:DATA {: wide:^ :}
   data begin dup STR:LEN 0 > while
      dup EXTRA-CHECK dup STR:DATA 2 + U16@ 4 + {: step:n :}
      dup STR:DATA step >str {: field:str :}
      field STR:DATA wide = if node member field KEPT-WIDE
      else
         node field STR:DATA U16@ TIME-FIELD? 0= if node field EMIT-BYTES then
      then
      dup STR:DATA step + swap STR:LEN step - >str
   repeat drop ;

\ A kept member's central record: its own bytes with the new offset, in a
\ ZIP64 field appended when the record has none and needs one, and on a
\ stamped archive the stamp's time and no time fields.
: KEPT-CENTRAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node member CENTRAL-PTR {: original:^ :}
   original $1C + U16@ original $1E + U16@ {: name-len:n extra-len:n :}
   original CENTRAL-BYTES + name-len + {: extra:^ :}
   node original CENTRAL-BYTES name-len + >str EMIT-BYTES
   node ARCHIVE-REC-OUT-LEN @ {: extras:n :}
   node member extra extra-len >str KEPT-FIELDS
   member PROMOTE? node member EXTRA-SPAN 1 EXTRA-FIND STR:LEN 0= and if
      node 1 EMIT-U16 node 8 EMIT-U16 node member NEW-LOCAL @ EMIT-U64
   then
   node ARCHIVE-REC-OUT-LEN @ extras - {: extras-len:n :}
   node extra extra-len + original $20 + U16@ >str EMIT-BYTES
   node start CENTRAL-BYTES OUT-AT {: header:^ :}
   extras-len dup U16-MAX > if E-SIZE throw then header $1E + U16!
   member ZIP64-OFFSET @ 0= if
      member NEW-LOCAL @ U32-MAX min header $2A + U32!
   then
   member PROMOTE? if header 6 + U16@ $2D max header 6 + U16! then
   node header $C + STAMP-TIME
   node start CENTRAL-BYTES PATCH-FLUSH ;

: WRITE-CENTRAL ( ^archive-rec ^n -- ) {: node:^ member:^ :}
   member REPLACED? if node member REBUILD-CENTRAL exit then
   node member KEPT-CENTRAL ;

\ Flag bit 11 (APPNOTE 4.4.4) declares a name UTF-8.
: NAME-FLAGS ( ^n -- n ) ADDED-NAME STR:ASCII? if 0 else $800 then ;

\ 1980-01-01, the first DOS date.
$21 constant FIRST-DATE

\ What an added member's two records share, from the flags to the name's length:
\ STORE, and a fixed time or STAMP's, so that equal changes commit equal bytes.
: ADDED-FIELDS ( ^archive-rec ^n ^u8 -- ) {: node:^ added:^ at:^ :}
   added NAME-FLAGS at U16! 0 at 2 + U16!
   FIRST-DATE 16 lshift at 4 + TIME! node at 4 + STAMP-TIME
   added REPLACE-CRC @ at 8 + U32!
   added REPLACE-LEN @ U32-MAX min dup at $C + U32! at $10 + U32!
   added ADDED-NAME-LEN @ at $14 + U16! ;

: ADDED-LOCAL ( ^archive-rec ^n -- ) {: node:^ added:^ :}
   node ARCHIVE-REC-OUT-LEN @ node ARCHIVE-REC-ZIP-BASE @ - dup SIZE-CHECK
      added NEW-LOCAL !
   LOCAL-SIG PATCH U32!
   added SIZE64? WIDE-VERSION PATCH 4 + U16!
   node added PATCH 6 + ADDED-FIELDS
   added SIZE64? if $14 else 0 then PATCH $1C + U16!
   node PATCH LOCAL-BYTES >str EMIT-BYTES
   node added ADDED-NAME EMIT-BYTES node added LOCAL-WIDE
   node added EMIT-PACKED ;

\ APPNOTE 4.4.2's host 3, whose external attributes hold the mode in their high
\ 16 bits: a regular file, 0644.
3 constant HOST-UNIX
$81A40000 constant FILE-ATTRIBUTES

: ADDED-CENTRAL ( ^archive-rec ^n -- ) {: node:^ added:^ :}
   CENTRAL-SIG PATCH U32!
   added CENTRAL64? WIDE-VERSION {: version:n :}
   version HOST-UNIX 8 lshift or PATCH 4 + U16!
   version PATCH 6 + U16!
   node added PATCH 8 + ADDED-FIELDS
   added WIDE-BYTES PATCH $1E + U16!
   0 PATCH $20 + U16! 0 PATCH $22 + U16! 0 PATCH $24 + U16!
   FILE-ATTRIBUTES PATCH $26 + U32!
   added NEW-LOCAL @ U32-MAX min PATCH $2A + U32!
   node PATCH CENTRAL-BYTES >str EMIT-BYTES
   node added ADDED-NAME EMIT-BYTES node added CENTRAL-WIDE ;

: EACH-ADDED ( ^archive-rec [ ^archive-rec ^n -- ] -- ) {: node:^ emit :}
   node ARCHIVE-REC-ADDED @ begin dup NULL? 0= while
      node over emit execute ADDED-LINK @
   repeat drop ;

: ADDED-COUNT ( ^archive-rec -- n )
   0 swap ARCHIVE-REC-ADDED @ begin dup NULL? 0= while
      swap 1+ swap ADDED-LINK @
   repeat drop ;

: WRITE-MEMBERS ( ^archive-rec -- ) {: node:^ :}
   node 0 node ARCHIVE-REC-PREFIX-SIZE @ EMIT-RAW
   node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      node i MEMBER-AT {: member:^ :}
      member REMOVED? 0= if node member WRITE-LOCAL then
   loop
   node [: ADDED-LOCAL ;] EACH-ADDED
   node ARCHIVE-REC-OUT-LEN @ node ARCHIVE-REC-OUT-DIRECTORY !
   node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      node i MEMBER-AT {: member:^ :}
      member REMOVED? 0= if node member WRITE-CENTRAL then
   loop
   node [: ADDED-CENTRAL ;] EACH-ADDED
   node node ARCHIVE-REC-DIRECTORY-TAIL @
   node ARCHIVE-REC-DIRECTORY-OFF @ node ARCHIVE-REC-DIRECTORY-SIZE @ +
      node ARCHIVE-REC-DIRECTORY-TAIL @ - EMIT-RAW ;

: OUTPUT-COUNT ( ^archive-rec -- n ) {: node:^ :}
   node ADDED-COUNT node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      node i MEMBER-AT REMOVED? 0= if 1+ then
   loop ;

: NEED-END64? ( ^archive-rec n -- bool ) {: node:^ dirsize:n :}
   node ARCHIVE-REC-END64-OFF @ 0 <> node OUTPUT-COUNT U16-MAX >= or
   dirsize U32-MAX >= or
   node ARCHIVE-REC-OUT-DIRECTORY @ node ARCHIVE-REC-ZIP-BASE @ -
   U32-MAX >= or ;

: NEW-END64 ( ^archive-rec -- ) {: node:^ :}
   node END64-SIG EMIT-U32 node $2C EMIT-U64
   node $2D EMIT-U16 node $2D EMIT-U16 node 0 EMIT-U64
   node 0 EMIT-U64 node 0 EMIT-U64 node 0 EMIT-U64 node 0 EMIT-U64 ;

: WRITE-END64 ( ^archive-rec n -- ) {: node:^ dirsize:n :}
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node ARCHIVE-REC-END64-OFF @ 0 <> if
      node node ARCHIVE-REC-END64-OFF @ node ARCHIVE-REC-END-OFF @
         LOCATOR-BYTES - node ARCHIVE-REC-END64-OFF @ - EMIT-RAW
   else node NEW-END64 then
   node start END64-BYTES OUT-AT {: header:^ :}
   node OUTPUT-COUNT header $18 + U64! node OUTPUT-COUNT header $20 + U64!
   dirsize header $28 + U64!
   node ARCHIVE-REC-OUT-DIRECTORY @ node ARCHIVE-REC-ZIP-BASE @ -
      header $30 + U64!
   node start END64-BYTES PATCH-FLUSH
   node LOCATOR-SIG EMIT-U32 node 0 EMIT-U32
   node start node ARCHIVE-REC-ZIP-BASE @ - EMIT-U64 node 1 EMIT-U32 ;

: WRITE-END ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-OUT-LEN @ node ARCHIVE-REC-OUT-DIRECTORY @ - {: dirsize:n :}
   node dirsize NEED-END64? if node dirsize WRITE-END64 then
   node ARCHIVE-REC-OUT-LEN @ {: start:n :}
   node node ARCHIVE-REC-END-OFF @
      node ARCHIVE-REC-RAW-LEN @ node ARCHIVE-REC-END-OFF @ - EMIT-RAW
   node start END-BYTES OUT-AT {: header:^ :}
   node OUTPUT-COUNT U16-MAX min dup header 8 + U16! header $A + U16!
   dirsize U32-MAX min header $C + U32!
   node ARCHIVE-REC-OUT-DIRECTORY @ node ARCHIVE-REC-ZIP-BASE @ - U32-MAX min
      header $10 + U32!
   node start END-BYTES PATCH-FLUSH ;

: BUILD-OUTPUT ( ^archive-rec -- )
   dup WRITE-MEMBERS WRITE-END ;

: TEMP-WRITE ( ^archive-rec bool -- )
   {: node:^ durable:bool :}
   durable if
      node ARCHIVE-REC-TEMP-FD @ OS-FILE:FULL-SYNC 0<>
      if E-COMMIT throw then
   then
   node ARCHIVE-REC-TEMP-FD @ -1 node ARCHIVE-REC-TEMP-FD !
   OS-FILE:CLOSE-ERRNO 0 <> if E-COMMIT throw then ;
\ Read-write: OUT-AT reads back the records it patches.
: FILL-FILE ( ^archive-rec str bool -- ^archive-rec )
   {: node:^ path:str durable:bool :}
   path FS:>PATHZ FS:O-RDWR FS:O-TRUNC or 0 OS-FILE:OPEN
   dup 0 < if E-COMMIT throw then node ARCHIVE-REC-TEMP-FD !
   0 node ARCHIVE-REC-OUT-LEN ! node BUILD-OUTPUT
   node durable TEMP-WRITE node ;
: COMMIT-WORK ( ^archive-rec -- ^archive-rec )
   {: node:^ :}
   node node ARCHIVE-REC-PATH-PTR @ node ARCHIVE-REC-PATH-LEN @ >str
      [: false FILL-FILE ;]
   FS:REPLACE-STAGED ;

\ A kept member encrypted (flag bit 0) with a data descriptor (bit 3): its
\ password check byte is its DOS time's high byte (Info-ZIP's, which CPython
\ reads too), so a stamp would make its password fail.
: TIME-LOCKED? ( ^archive-rec ^n -- bool ) {: node:^ member:^ :}
   member REMOVED? member REPLACED? or if false exit then
   node member CENTRAL-PTR 8 + U16@ 9 and 9 = ;

\ A stamped archive with such a member is ZIP:E-LOCKED.
: STAMP-CHECK ( ^archive-rec -- ) {: node:^ :}
   node STAMPED? 0= if exit then
   node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      node node i MEMBER-AT TIME-LOCKED? if E-LOCKED throw then
   loop ;

\ catch restores the stacks' depth, not their contents: cleanup uses node. It
\ turns every code but E-FS-SYNC into E-COMMIT, so STAMP-CHECK runs before it.
: COMMIT-CAUGHT ( ^archive-rec [ ^archive-rec -- ^archive-rec ] -- )
   {: node:^ work :}
   node STAMP-CHECK
   -1 node ARCHIVE-REC-TEMP-FD !
   node work catch {: code:n :}
   drop
   code 0 <> if
      node ARCHIVE-REC-TEMP-FD @ 0 >= if
         node ARCHIVE-REC-TEMP-FD @ OS-FILE:CLOSE
      then
      code E-FS-SYNC = if code throw then
      E-COMMIT throw
   then ;

: COMMIT-RAW ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-DIRTY @ 0= if exit then
   node [: COMMIT-WORK ;] COMMIT-CAUGHT ;

: COMMIT-AS-RAW ( ^archive-rec str -- ) {: node:^ path:str :}
   node [: path true FILL-FILE ;] COMMIT-CAUGHT ;

;using
;package
