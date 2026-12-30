\ zip.f - indexed ZIP reading and byte-preserving replacement, removal and
\ addition; ZLIB inflates a deflated member and deflates what replaces it. Every
\ word checks the archive is live (ZIP:E-HANDLE) and the entry its own
\ (ZIP:E-ENTRY). No error quotes a member. ZIP:E-OPEN, E-READ and E-SIZE reject
\ the archive's bytes, and E-SIZE a caller's length too; E-LOCKED (encrypted)
\ and E-METHOD (neither stored nor deflated) reject a member, not the archive,
\ and E-LOCKED a stamped COMMIT. A host fault ZIP sees keeps the host's code
\ (FS:TEMP-FILE's, E-FS-OPEN, E-FS-IO), and a libz fault ZLIB's.
\ STORAGE CLASS. TASK-LOCAL: the drain bytes, src/lib/zip-state.f's TASK:+USER
\ slot. A handle owns its buffers, entries, inputs and unnamed files, the
\ snapshot's and the staged one, and has one task owner; an input owns its
\ inflater. PROCESS-WIDE: the identity registry and serial, src/lib/zip-state.f.
require src/lib/fs.f
require src/lib/fs-anchored.f
require src/lib/arena.f
require src/lib/map.f
require src/lib/map-core.f
require src/lib/adt/option.f
require src/lib/zip-raw.f
require src/lib/zlib.f
require src/lib/heap.f
require src/lib/span.f
require src/core/compile-reads.f
require src/lib/fd.f
require src/lib/ffi-abi.f
require src/lib/zip-state.f
require src/lib/zip-types.f
require src/lib/utf8-scalar.f
require src/lib/os-file.f
require src/lib/vector.f

package ZIP
using FFI
using MEM

: PATH-CHECK ( n -- )
   {: len:n :}
   len SIZE-CHECK len 0= if E-PATH throw then ;

: DISCARD-FAILED ( ^archive-rec n -- ) {: node:^ code:n :}
   node [: dup DISCARD-NODE ;] catch 2drop
   code throw ;

$4000 constant FILE-CHUNK

\ The snapshot file made, and the buffer a source is copied into it through.
: SNAPSHOT-OPEN ( ^archive-rec -- )
   {: node:^ :}
   s" habu-zip-source" FS:TEMP-FILE FD>N node ARCHIVE-REC-SNAP-FD !
   node FILE-CHUNK BUFFER-ALLOC node ARCHIVE-REC-COPY-BUF ! ;

: SOURCE-STEP ( ^archive-rec ^u8 n -- n ) {: node:^ buf:^ cap:n :}
   node ARCHIVE-REC-SOURCE-FD @ buf cap SPAN:MAKE OS-FILE:READ {: got:n :}
   got 0 < got cap > or if E-FS-IO throw then
   got 0 > if node ARCHIVE-REC-SNAP-FD @ >FD buf got >str FD:WRITE-FULL then
   got ;

: COPY-SOURCE ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-COPY-BUF @ {: buf:^ :}
   node ARCHIVE-REC-RAW-LEN @
   begin node buf FILE-CHUNK SOURCE-STEP dup 0 > while SAFE+ repeat
   drop node ARCHIVE-REC-RAW-LEN ! ;

: CLOSE-SOURCE-FD ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-SOURCE-FD @ {: fd:n :}
   -1 node ARCHIVE-REC-SOURCE-FD !
   fd OS-FILE:CLOSE-ERRNO 0<> if E-FS-IO throw then ;

\ The file at the path appended to the snapshot; the node names it after.
: PART-COPY ( ^archive-rec str -- ) {: node:^ path:str :}
   path STR:LEN CSTR-ROOM {: room:n :}
   path node room BUFFER-ALLOC room SPAN:MAKE CSTR node ARCHIVE-REC-PATH-PTR !
   path STR:LEN node ARCHIVE-REC-PATH-LEN !
   node ARCHIVE-REC-PATH-PTR @ COMPILE-READS:FILE+ OS-FILE:OPEN-RD {: src:n :}
   src 0 < if path FS:OPEN-FAIL then src node ARCHIVE-REC-SOURCE-FD !
   node COPY-SOURCE node CLOSE-SOURCE-FD ;

: SNAPSHOT-PARSE ( ^archive-rec -- ) {: node:^ :}
   node ARCHIVE-REC-RAW-LEN @ dup END-BYTES < if E-OPEN throw then
   node ARCHIVE-REC-SNAP-FD @ swap OS-FILE:MAP-READ MATCH nullable
      none OF E-FS-IO throw ENDOF
      some OF ENDOF
   ;MATCH {: mapped:^ :}
   mapped NULLABLE:SOME node ARCHIVE-REC-RAW-PTR !
   node PARSE-RAW
   node $10000 BUFFER-ALLOC node ARCHIVE-REC-RAW-SCRATCH !
   mapped node ARCHIVE-REC-RAW-LEN @ OS-FILE:UNMAP-FILE 0<>
   if E-FS-IO throw then
   NULLABLE:NONE node ARCHIVE-REC-RAW-PTR ! ;

: OPEN-WORK ( ^archive-rec str n -- ^archive-rec str n )
   {: node:^ path:str flags:n :}
   flags node ARCHIVE-REC-MODE !
   node SNAPSHOT-OPEN
   node path PART-COPY
   node SNAPSHOT-PARSE
   node path flags ;

: OPEN-CHECKED ( str n -- archive )
   {: path:str flags:n :}
   path STR:LEN PATH-CHECK REGISTER {: archive:archive :}
   archive ARCHIVE-NODE {: node:^ :}
   node path flags [: OPEN-WORK ;] catch >r drop drop drop r>
   {: code:n :}
   code 0<> if node code DISCARD-FAILED then
   archive ;

\ Each part appended in order, its first byte's offset kept as its start.
: PARTS-COPY ( ^archive-rec ^VEC:vector<str> -- ) {: node:^ parts:^ :}
   parts VEC:COUNT {: count:n :}
   node count cells BUFFER-ALLOC count cells SPAN:MAKE SPAN:>CELLS
   node ARCHIVE-REC-PART-STARTS !
   count node ARCHIVE-REC-PART-COUNT !
   count 0 ?do
      node ARCHIVE-REC-RAW-LEN @ node ARCHIVE-REC-PART-STARTS @ i SPAN:CELL!
      node parts i VEC:AT @ PART-COPY
   loop ;

: PARTS-WORK ( ^archive-rec ^VEC:vector<str> -- ^archive-rec ^VEC:vector<str> )
   {: node:^ parts:^ :}
   READONLY-FLAG node ARCHIVE-REC-MODE !
   node SNAPSHOT-OPEN
   node parts PARTS-COPY
   node SNAPSHOT-PARSE
   node parts ;

: PARTS-CHECK ( ^VEC:vector<str> -- ) {: parts:^ :}
   parts VEC:COUNT 0= if E-PARTS throw then
   parts VEC:COUNT 0 ?do parts i VEC:AT @ STR:LEN PATH-CHECK loop ;

: PARTS-CHECKED ( ^VEC:vector<str> -- archive )
   {: parts:^ :}
   parts PARTS-CHECK REGISTER {: archive:archive :}
   archive ARCHIVE-NODE {: node:^ :}
   node parts [: PARTS-WORK ;] catch >r drop drop r>
   {: code:n :}
   code 0<> if node code DISCARD-FAILED then
   archive ;

: COUNT-NODE ( ^archive-rec -- n ) ARCHIVE-REC-MEMBER-COUNT @ ;

: INDEX-CHECK ( ^archive-rec n -- ) {: node:^ idx:n :}
   idx 0 < if E-ENTRY throw then
   idx node COUNT-NODE >= if E-ENTRY throw then ;

: NEW-ENTRY ( ^archive-rec n -- entry )
   {: archive:^ idx:n :}
   archive idx INDEX-CHECK NEXT-ID {: ident:n :}
   archive ident idx ADD-ENTRY
   ident >ENTRY ;

\ Code page 437's scalars for the bytes $80-$FF (APPNOTE Appendix D); the
\ bytes below $80 are ASCII.
create CP437-HIGH
   $00C7 , $00FC , $00E9 , $00E2 , $00E4 , $00E0 , $00E5 , $00E7 ,
   $00EA , $00EB , $00E8 , $00EF , $00EE , $00EC , $00C4 , $00C5 ,
   $00C9 , $00E6 , $00C6 , $00F4 , $00F6 , $00F2 , $00FB , $00F9 ,
   $00FF , $00D6 , $00DC , $00A2 , $00A3 , $00A5 , $20A7 , $0192 ,
   $00E1 , $00ED , $00F3 , $00FA , $00F1 , $00D1 , $00AA , $00BA ,
   $00BF , $2310 , $00AC , $00BD , $00BC , $00A1 , $00AB , $00BB ,
   $2591 , $2592 , $2593 , $2502 , $2524 , $2561 , $2562 , $2556 ,
   $2555 , $2563 , $2551 , $2557 , $255D , $255C , $255B , $2510 ,
   $2514 , $2534 , $252C , $251C , $2500 , $253C , $255E , $255F ,
   $255A , $2554 , $2569 , $2566 , $2560 , $2550 , $256C , $2567 ,
   $2568 , $2564 , $2565 , $2559 , $2558 , $2552 , $2553 , $256B ,
   $256A , $2518 , $250C , $2588 , $2584 , $258C , $2590 , $2580 ,
   $03B1 , $00DF , $0393 , $03C0 , $03A3 , $03C3 , $00B5 , $03C4 ,
   $03A6 , $0398 , $03A9 , $03B4 , $221E , $03C6 , $03B5 , $2229 ,
   $2261 , $00B1 , $2265 , $2264 , $2320 , $2321 , $00F7 , $2248 ,
   $00B0 , $2219 , $00B7 , $221A , $207F , $00B2 , $25A0 , $00A0 ,

\ Code page 775's scalars for the bytes $80-$FF (Unicode's
\ VENDORS/MICSFT/PC/CP775.TXT); the bytes below $80 are ASCII.
create CP775-HIGH
   $0106 , $00FC , $00E9 , $0101 , $00E4 , $0123 , $00E5 , $0107 ,
   $0142 , $0113 , $0156 , $0157 , $012B , $0179 , $00C4 , $00C5 ,
   $00C9 , $00E6 , $00C6 , $014D , $00F6 , $0122 , $00A2 , $015A ,
   $015B , $00D6 , $00DC , $00F8 , $00A3 , $00D8 , $00D7 , $00A4 ,
   $0100 , $012A , $00F3 , $017B , $017C , $017A , $201D , $00A6 ,
   $00A9 , $00AE , $00AC , $00BD , $00BC , $0141 , $00AB , $00BB ,
   $2591 , $2592 , $2593 , $2502 , $2524 , $0104 , $010C , $0118 ,
   $0116 , $2563 , $2551 , $2557 , $255D , $012E , $0160 , $2510 ,
   $2514 , $2534 , $252C , $251C , $2500 , $253C , $0172 , $016A ,
   $255A , $2554 , $2569 , $2566 , $2560 , $2550 , $256C , $017D ,
   $0105 , $010D , $0119 , $0117 , $012F , $0161 , $0173 , $016B ,
   $017E , $2518 , $250C , $2588 , $2584 , $258C , $2590 , $2580 ,
   $00D3 , $00DF , $014C , $0143 , $00F5 , $00D5 , $00B5 , $0144 ,
   $0136 , $0137 , $013B , $013C , $0146 , $0112 , $0145 , $2019 ,
   $00AD , $00B1 , $201C , $00BE , $00B6 , $00A7 , $00F7 , $201E ,
   $00B0 , $2219 , $00B7 , $00B9 , $00B3 , $00B2 , $25A0 , $00A0 ,

\ Code page 852's scalars for the bytes $80-$FF (Unicode's
\ VENDORS/MICSFT/PC/CP852.TXT); the bytes below $80 are ASCII.
create CP852-HIGH
   $00C7 , $00FC , $00E9 , $00E2 , $00E4 , $016F , $0107 , $00E7 ,
   $0142 , $00EB , $0150 , $0151 , $00EE , $0179 , $00C4 , $0106 ,
   $00C9 , $0139 , $013A , $00F4 , $00F6 , $013D , $013E , $015A ,
   $015B , $00D6 , $00DC , $0164 , $0165 , $0141 , $00D7 , $010D ,
   $00E1 , $00ED , $00F3 , $00FA , $0104 , $0105 , $017D , $017E ,
   $0118 , $0119 , $00AC , $017A , $010C , $015F , $00AB , $00BB ,
   $2591 , $2592 , $2593 , $2502 , $2524 , $00C1 , $00C2 , $011A ,
   $015E , $2563 , $2551 , $2557 , $255D , $017B , $017C , $2510 ,
   $2514 , $2534 , $252C , $251C , $2500 , $253C , $0102 , $0103 ,
   $255A , $2554 , $2569 , $2566 , $2560 , $2550 , $256C , $00A4 ,
   $0111 , $0110 , $010E , $00CB , $010F , $0147 , $00CD , $00CE ,
   $011B , $2518 , $250C , $2588 , $2584 , $0162 , $016E , $2580 ,
   $00D3 , $00DF , $00D4 , $0143 , $0144 , $0148 , $0160 , $0161 ,
   $0154 , $00DA , $0155 , $0170 , $00FD , $00DD , $0163 , $00B4 ,
   $00AD , $02DD , $02DB , $02C7 , $02D8 , $00A7 , $00F7 , $00B8 ,
   $00B0 , $00A8 , $02D9 , $0171 , $0158 , $0159 , $25A0 , $00A0 ,

: PAGE-HIGH ( code-page -- ^n )
   MATCH code-page
      cp437 OF CP437-HIGH ENDOF
      cp775 OF CP775-HIGH ENDOF
      cp852 OF CP852-HIGH ENDOF
   ;MATCH ;

: PAGE-SCALAR ( n code-page -- n )
   {: byte:n page:code-page :}
   byte $80 < if byte exit then
   byte $80 - cells page PAGE-HIGH + @ ;

: PAGE-LEN ( str code-page -- n )
   {: raw:str page:code-page :}
   0 raw STR:LEN 0 ?do
      raw STR:DATA i + c@ page PAGE-SCALAR UTF8:SCALAR-WIDTH +
   loop ;

: PAGE-COPY ( ^archive-rec str code-page -- str )
   {: node:^ raw:str page:code-page :}
   raw page PAGE-LEN {: len:n :}
   node len 1 max ARENA-RESERVE {: dst:^ :}
   dst raw STR:LEN 0 ?do
      raw STR:DATA i + c@ page PAGE-SCALAR swap UTF8:SCALAR!
   loop drop dst len >str ;

: BYTES-COPY ( ^archive-rec str -- str ) {: node:^ name:str :}
   node name STR:LEN 1 max ARENA-RESERVE {: dst:^ :}
   name STR:DATA dst name STR:LEN BYTE-COPY dst name STR:LEN >str ;

\ OPEN checked a flagged name and a matching Unicode Path name as UTF-8.
: NAME-DECODE ( ^archive-rec n code-page -- str )
   {: node:^ idx:n page:code-page :}
   node idx MEMBER-AT {: member:^ :}
   node member CENTRAL-NAME {: raw:str :}
   node member CENTRAL-PTR 8 + U16@ $800 and 0<> if
      node raw BYTES-COPY exit
   then
   node member UNICODE-PATH {: path:str found:bool :}
   found if node path BYTES-COPY exit then
   raw UTF8:VALID? if node raw BYTES-COPY exit then
   node raw page PAGE-COPY ;

\ The hosts of APPNOTE 4.4.2.2 whose file systems hold no \ in a name.
0 constant HOST-MS-DOS
6 constant HOST-HPFS
10 constant HOST-NTFS
14 constant HOST-VFAT

\ The host is the high byte of the central record's version made by.
: DOS-HOST? ( ^u8 -- bool )
   4 + U16@ 8 rshift {: host:n :}
   host HOST-MS-DOS = host HOST-HPFS = or
   host HOST-NTFS = or host HOST-VFAT = or ;

\ Rewrites the archive-owned copy NAME-DECODE made.
: SLASHES ( str -- str ) {: name:str :}
   name STR:LEN 0 ?do
      name STR:DATA i + c@ [char] \ = if [char] / name STR:DATA i + c! then
   loop name ;

\ APPNOTE 4.4.17.1 separates a path's parts with / only; archivers on a DOS
\ host wrote \ there.
: NAME-COPY ( ^archive-rec n code-page -- str )
   {: node:^ idx:n page:code-page :}
   node idx page NAME-DECODE
   node node idx MEMBER-AT CENTRAL-PTR DOS-HOST? if SLASHES then ;

: NAME-COUNT ( ^n str -- n )
   MAP:GET MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH ;

\ A name new to the map must live as long as the map.
: COUNT-NAME ( ^n str n -- ) {: names:^ name:str by:n :}
   names name NAME-COUNT by + names name MAP:SET ;

\ One more than the members: MAP:ROOM cannot double a capacity of 0.
: KEPT-NAMES ( ^archive-rec -- ^n ) {: node:^ :}
   node ARCHIVE-REC-ARENA @ ARENA:ALLOCATOR
      node ARCHIVE-REC-MEMBER-COUNT @ 1+ 2 * >COUNT MAP:IN {: names:^ :}
   node ARCHIVE-REC-MEMBER-COUNT @ 0 ?do
      node i MEMBER-AT REMOVED? 0= if
         names node i ZIP-CODE--PAGE:CP437 NAME-COPY 1 COUNT-NAME
      then
   loop names ;

: NAMES ( ^archive-rec -- ^n ) {: node:^ :}
   node ARCHIVE-REC-NAMES @ NULL? if
      node KEPT-NAMES node ARCHIVE-REC-NAMES !
   then node ARCHIVE-REC-NAMES @ ;

: NAME-ADD ( ^archive-rec str -- ) {: node:^ name:str :}
   node ARCHIVE-REC-NAMES node ARCHIVE-REC-ARENA @ ARENA:ALLOCATOR MAP:ROOM
   node ARCHIVE-REC-NAMES @ name 1 COUNT-NAME ;

\ Names not yet counted need no change: the count leaves removed members out.
: NAME-DROP ( ^archive-rec n -- ) {: node:^ idx:n :}
   node ARCHIVE-REC-NAMES @ NULL? if exit then
   node ARCHIVE-REC-NAMES @
      node idx ZIP-CODE--PAGE:CP437 NAME-COPY -1 COUNT-NAME ;

\ OPEN rejects a flagged name that is not UTF-8, and APPNOTE 4.4.17.1 bars a
\ leading slash.
: NAME-CHECK ( ^archive-rec str -- ) {: node:^ name:str :}
   name STR:LEN U16-MAX > if E-SIZE throw then
   name STR:LEN 0= if E-ENTRY throw then
   name STR:DATA c@ [char] / = if E-ENTRY throw then
   name UTF8:VALID? 0= if E-ENTRY throw then
   node NAMES name NAME-COUNT 0<> if E-ENTRY throw then ;

\ The central record's flags and method (APPNOTE 4.4.4, 4.4.5): flag bit 0
\ marks an encrypted member, method 0 a stored one, 8 a deflated one.
: MEMBER-KIND ( ^archive-rec ^n -- n ) {: owner:^ member:^ :}
   member REPLACED? if 0 exit then
   owner member CENTRAL-PTR {: central:^ :}
   central 8 + U16@ 1 and 0<> if E-LOCKED throw then
   central $A + U16@ {: method:n :}
   method 0= if 2 exit then
   method 8 = if 3 exit then
   E-METHOD throw ;

: STREAM-OPEN ( ^input-rec -- ^input-rec ) {: node:^ :}
   ZLIB:INFLATE-RAW-OPEN node INPUT-REC-STREAM ! node ;

: OPEN-INPUT ( ^archive-rec n -- input ) {: owner:^ idx:n :}
   owner idx MEMBER-AT {: member:^ :}
   owner member MEMBER-KIND {: kind:n :}
   NEXT-ID {: ident:n :}
   INPUT-RECS-NEW {: node:^ :}
   kind 3 = if
      PACKED-ROOM HEAP-BYTES NULLABLE:SOME node INPUT-REC-PACKED !
      node [: STREAM-OPEN ;] catch {: code:n :}
      drop code 0<> if node INPUT-FREE code throw then
   then
   ident node INPUT-REC-ID !
   owner node INPUT-REC-OWNER !
   0 node INPUT-REC-CRC !
   kind node INPUT-REC-KIND !
   member REPLACED? if
      member REPLACE-OFF @ node INPUT-REC-PAYLOAD !
      member REPLACE-LEN @ node INPUT-REC-LEN !
      member REPLACE-CRC @ node INPUT-REC-EXPECT !
   else
      member PAYLOAD-OFF @ node INPUT-REC-PAYLOAD !
      member PACKED-SIZE @ node INPUT-REC-COMPRESSED !
      member PLAIN-SIZE @ node INPUT-REC-LEN !
      owner member CENTRAL-PTR $10 + U32@ node INPUT-REC-EXPECT !
   then
   node REGISTER-INPUT ;

: OPEN-SOURCE-INPUT ( ^archive-rec -- input )
   {: owner:^ :}
   NEXT-ID {: ident:n :}
   INPUT-RECS-NEW {: node:^ :}
   ident node INPUT-REC-ID !
   owner node INPUT-REC-OWNER ! owner ARCHIVE-REC-RAW-LEN @ node INPUT-REC-LEN !
   1 node INPUT-REC-KIND !
   node REGISTER-INPUT ;

: INPUT-END ( ^input-rec -- ) {: node:^ :}
   node INPUT-REC-OFF @ node INPUT-REC-LEN @ <> if E-READ throw then
   node INPUT-REC-KIND @ 2 = if
      node INPUT-REC-OFF @ node INPUT-REC-COMPRESSED @ <> if E-READ throw then
   then
   node INPUT-REC-KIND @ 3 = if
      node INPUT-REC-PHASE @ STREAM-ENDED <> if E-READ throw then
      node INPUT-REC-FED @ node INPUT-REC-COMPRESSED @ <> if E-READ throw then
      node INPUT-REC-POS @ node INPUT-REC-FILL @ <> if E-READ throw then
   then
   node INPUT-REC-KIND @ 1 <> if
      node INPUT-REC-CRC @ node INPUT-REC-EXPECT @ <> if E-READ throw then
   then
   DONE node INPUT-REC-PHASE ! ;

: REFILL ( ^input-rec -- ) {: node:^ :}
   node INPUT-REC-COMPRESSED @ node INPUT-REC-FED @ - PACKED-ROOM min
   {: len:n :}
   node INPUT-REC-OWNER @ node INPUT-REC-PAYLOAD @ node INPUT-REC-FED @ + len
      node INPUT-PACKED RAW-READ
   node INPUT-REC-FED @ len + node INPUT-REC-FED !
   0 node INPUT-REC-POS ! len node INPUT-REC-FILL ! ;

\ Invalid deflate data is the member's bytes disagreeing with its records.
: DATA-THROW ( n -- ) dup ZLIB:E-DATA = if drop E-READ throw then throw ;

: INFLATE-PIECE ( ^input-rec ^u8 n -- n n bool ) {: node:^ dst:^ cap:n :}
   node INPUT-REC-STREAM @
   node INPUT-PACKED node INPUT-REC-POS @ +
      node INPUT-REC-FILL @ node INPUT-REC-POS @ - >str
   dst cap SPAN:MAKE [: ZLIB:INFLATE-STEP ;] catch
   dup 0<> if nip nip nip DATA-THROW then drop ;

\ 0 at the stream's end or where libz cannot move on, which INPUT-END rejects.
: INFLATE-BYTES ( ^input-rec ^u8 n -- n ) {: node:^ dst:^ cap:n :}
   begin node INPUT-REC-PHASE @ LIVE = while
      node INPUT-REC-POS @ node INPUT-REC-FILL @ = if node REFILL then
      node dst cap INFLATE-PIECE {: used:n made:n end:bool :}
      node INPUT-REC-POS @ used + node INPUT-REC-POS !
      end if STREAM-ENDED node INPUT-REC-PHASE ! then
      made 0<> if made exit then
      used 0= if 0 exit then
   repeat 0 ;

\ The snapshot's bytes, kind 1's from its start, and the staged file's are read
\ at the input's own offset, so inputs share the archive's descriptors.
: BYTES-AT ( n ^u8 n n -- n ) {: fd:n dst:^ len:n at:n :}
   len 0= if 0 exit then
   fd dst len at OS-FILE:PREAD ;
: SNAPSHOT-BYTES ( ^input-rec ^u8 n n -- n ) {: node:^ dst:^ len:n at:n :}
   node INPUT-REC-OWNER @ ARCHIVE-REC-SNAP-FD @ dst len at BYTES-AT ;
: STAGED-BYTES ( ^input-rec ^u8 n n -- n ) {: node:^ dst:^ len:n at:n :}
   node INPUT-REC-OWNER @ ARCHIVE-REC-STAGED-FD @ dst len at BYTES-AT ;

: INPUT-BYTES ( ^input-rec ^u8 n -- n ) {: node:^ dst:^ cap:n :}
   node INPUT-REC-KIND @ 1 = if
      node dst node INPUT-REC-LEN @ node INPUT-REC-OFF @ - cap min
         node INPUT-REC-OFF @ SNAPSHOT-BYTES exit
   then
   node INPUT-REC-KIND @ 2 = if
      node INPUT-REC-LEN @ node INPUT-REC-OFF @ -
      node INPUT-REC-COMPRESSED @ node INPUT-REC-OFF @ - min cap min {: len:n :}
      node dst len node INPUT-REC-PAYLOAD @ node INPUT-REC-OFF @ +
         SNAPSHOT-BYTES exit
   then
   node INPUT-REC-KIND @ 3 = if node dst cap INFLATE-BYTES exit then
   node dst node INPUT-REC-LEN @ node INPUT-REC-OFF @ - cap min
      node INPUT-REC-PAYLOAD @ node INPUT-REC-OFF @ + STAGED-BYTES ;


\ The most one read takes: macOS read and pread answer -1 (EINVAL) to a count
\ above INT_MAX, so a larger span is filled over several calls.
$7FFFFFFF constant PIECE-MAX


: READ-INNER ( ^input-rec SPAN:span<u8> -- n )
   {: node:^ dst :}
   node INPUT-REC-PHASE @ DONE = if 0 exit then
   dst SPAN:$ {: whole:str :}
   whole STR:DATA whole STR:LEN PIECE-MAX min {: data:^ cap:n :}
   cap 0= if 0 exit then
   node data cap INPUT-BYTES {: got:n :}
   \ Only pread, for every kind but 3, answers a negative count: the host's.
   got 0 < if E-FS-IO throw then
   got cap > if E-READ throw then
   got 0= if node INPUT-END 0 exit then
   node INPUT-REC-OFF @ got SAFE+
   dup node INPUT-REC-LEN @ > if E-READ throw then
   node INPUT-REC-OFF !
   node INPUT-REC-KIND @ 1 <> if
      node INPUT-REC-CRC @ data got >str CRC-FEED node INPUT-REC-CRC !
   then got ;


\ Discards the input, then throws code n when it is not 0, else what ending
\ the input threw.
: DISCARD-THROW ( ^input-rec n -- ) {: node:^ code:n :}
   node UNREGISTER-INPUT
   node [: dup SHUT-INPUT ;] catch nip {: close-code:n :}
   node INPUT-FREE
   code 0<> if code throw then
   close-code 0<> if close-code throw then ;

: READ-IN-TRY ( ^input-rec SPAN:span<u8> -- ^input-rec SPAN:span<u8> )
   {: node:^ dst :}
   node dst READ-INNER node INPUT-REC-LAST ! node dst ;

: READ-IN-CHECKED ( input SPAN:span<u8> -- n ) {: handle:input dst :}
   handle INPUT-NODE {: node:^ :}
   node dst [: READ-IN-TRY ;] catch >r 2drop r> {: code:n :}
   code 0<> if node code DISCARD-THROW then
   node INPUT-REC-LAST @ ;

: CLOSE-IN-WORK ( ^input-rec -- ^input-rec ) {: node:^ :}
   node INPUT-REC-KIND @ 1 = if node exit then
   begin node DRAIN SCRATCH-BYTES SPAN:MAKE READ-INNER 0<> while
   repeat node ;

: CLOSE-IN-CHECKED ( input -- )
   INPUT-NODE {: node:^ :}
   node [: CLOSE-IN-WORK ;] catch {: code:n :}
   drop node code DISCARD-THROW ;

: COPY-INPUT ( ^input-rec str -- ^input-rec str )
   {: node:^ buf:str :}
   0 begin dup buf STR:LEN < while
      dup {: off:n :}
      node buf STR:DATA off + buf STR:LEN off - SPAN:MAKE READ-INNER
      dup 0= if E-READ throw then +
   repeat drop
   node buf STR:DATA 1 SPAN:MAKE READ-INNER 0<> if E-READ throw then
   node buf ;

: READ-COPY ( ^archive-rec n -- str ) {: node:^ idx:n :}
   node idx MEMBER-AT {: member:^ :}
   node member MEMBER-KIND drop
   member OUTPUT-SIZE {: len:n :}
   node len BUFFER-ALLOC {: buf:^ :}
   node idx OPEN-INPUT INPUT-NODE {: input:^ :}
   input buf len >str [: COPY-INPUT ;] catch >r drop drop r>
   {: code:n :}
   input code DISCARD-THROW
   buf len >str ;

: WRITABLE ( ^archive-rec -- )
   ARCHIVE-REC-MODE @ READONLY-FLAG and 0 <> if E-READONLY throw then ;

: STAGED-FD ( ^archive-rec -- n ) {: node:^ :}
   node ARCHIVE-REC-STAGED-FD @ 0 < if
      s" habu-zip-staged" FS:TEMP-FILE FD>N node ARCHIVE-REC-STAGED-FD !
   then node ARCHIVE-REC-STAGED-FD @ ;

\ The length moves last, so bytes a failed write left are written over.
: STAGE-BYTES ( ^archive-rec str -- n ) {: node:^ bytes:str :}
   node ARCHIVE-REC-STAGED-LEN @ {: off:n :}
   off bytes STR:LEN SAFE+ {: next:n :}
   node STAGED-FD bytes off WRITE-AT
   next node ARCHIVE-REC-STAGED-LEN ! off ;

\ Past it libz's bound on a deflated length may not fit its 32 bits.
$7FFFFFFF constant DEFLATE-MOST

\ Whether COMMIT writes data in a member's place deflated: when the member is.
: DEFLATES? ( ^archive-rec ^n str -- bool ) {: node:^ member:^ data:str :}
   node member CENTRAL-PTR $A + U16@ 8 = data STR:LEN DEFLATE-MOST <= and ;

\ Data deflated into the staged file: its offset and length there.
: PACK ( ^archive-rec str -- n n ) {: node:^ data:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: data v ZLIB:DEFLATE-RAW node v VEC:BYTES STAGE-BYTES v VEC:COUNT ;]
      [: v VEC:DELETE ;] finally ;

\ Stages data in a member's place: the cells change once its bytes, and their
\ deflated form where method is 8, are in the staged file.
: STAGE ( ^archive-rec ^n str n -- )
   {: node:^ member:^ data:str method:n :}
   node data STAGE-BYTES {: off:n :}
   method 8 = if node data PACK else off data STR:LEN then
      member PACKED-LEN ! member PACKED-OFF !
   method member PACKED-METHOD !
   off member REPLACE-OFF ! data STR:LEN member REPLACE-LEN !
   data CRC32 member REPLACE-CRC !
   1 member REPLACED ! 1 node ARCHIVE-REC-DIRTY ! ;

: STAGE-REPLACE ( ^archive-rec ^n str -- ) {: node:^ member:^ data:str :}
   node member data
      node member data DEFLATES? if 8 else 0 then STAGE ;

: REPLACE-COPY ( ^archive-rec n str -- ) {: node:^ idx:n data:str :}
   node WRITABLE
   node idx MEMBER-AT {: member:^ :}
   member REMOVED? if E-ENTRY throw then
   node member data STAGE-REPLACE ;

: ADDED-TAIL ( ^archive-rec -- ^^n ) {: node:^ :}
   node ARCHIVE-REC-LAST-ADDED @ NULL? if node ARCHIVE-REC-ADDED exit then
   node ARCHIVE-REC-LAST-ADDED @ ADDED-LINK ;

: ADD-COPY ( ^archive-rec str str -- ) {: node:^ name:str data:str :}
   node WRITABLE node name NAME-CHECK
   node ADDED-CELLS cells ARENA-RESERVE CELL-VIEW {: added:^ :}
   node name BYTES-COPY {: kept:str :}
   kept STR:DATA added ADDED-NAME-PTR ! kept STR:LEN added ADDED-NAME-LEN !
   node added data 0 STAGE node kept NAME-ADD
   NULL-PTR added ADDED-LINK ! added node ADDED-TAIL !
   added node ARCHIVE-REC-LAST-ADDED ! ;

: REPLACE-FILL ( ^archive-rec n n a [ a SPAN:span<u8> -- ] -- )
   {: node:^ idx:n len:n ctx fill :}
   node WRITABLE node idx MEMBER-AT {: member:^ :}
   member REMOVED? if E-ENTRY throw then
   node len BUFFER-ALLOC {: buf:^ :}
   [: ctx buf len SPAN:MAKE fill execute
      node member buf len >str STAGE-REPLACE ;]
      [: node buf BUFFER-RELEASE ;] finally ;

\ The snapshot, mapped once and kept until the archive is discarded.
: MAPPED ( ^archive-rec -- ^u8 ) {: node:^ :}
   node ARCHIVE-REC-RAW-PTR @ MATCH nullable
      some OF ENDOF
      none OF
         node ARCHIVE-REC-SNAP-FD @ node ARCHIVE-REC-RAW-LEN @
         OS-FILE:MAP-READ MATCH nullable
            none OF E-FS-IO throw ENDOF
            some OF ENDOF
         ;MATCH {: mapped:^ :}
         mapped NULLABLE:SOME node ARCHIVE-REC-RAW-PTR ! mapped
      ENDOF
   ;MATCH ;

public

\ OPEN is read-only, EDIT editable (COMMIT-AS for a new output); each reads an
\ unnamed temp-file snapshot made once; a failed open releases what it made.
: OPEN ( str -- archive ) READONLY-FLAG OPEN-CHECKED ;
: EDIT ( str -- archive ) 0 OPEN-CHECKED ;
: OPEN-FILE ( str -- archive ) OPEN ;
: EDIT-FILE ( str -- archive ) EDIT ;
\ OPEN of an archive split into parts, given their paths in the order they
\ were written (<name>.z01 first, <name>.zip last): the snapshot holds them
\ end to end. A count of parts other than the archive's is ZIP:E-PARTS, so
\ OPEN of one part of a split archive is too.
: OPEN-PARTS ( ^VEC:vector<str> -- archive ) PARTS-CHECKED ;
\ The original snapshot, which pending changes do not alter. SOURCE$, NAME$ and
\ READ answer archive-owned copies valid until a successful COMMIT or CLOSE.
: SOURCE$ ( archive -- str )
   ARCHIVE-NODE {: node:^ :}
   node MAPPED node ARCHIVE-REC-RAW-LEN @ >str ;
: COUNT ( archive -- n ) ARCHIVE-NODE COUNT-NODE ;
\ Entries are zero-based indices, so duplicate names stay distinct; there is no
\ fixed entry limit.
: ENTRY ( archive n -- entry ) swap ARCHIVE-NODE swap NEW-ENTRY ;

\ NAME$ with the code page given in place of 437.
: NAME-IN$ ( archive entry code-page -- str )
   {: archive:archive entry:entry page:code-page :}
   archive ARCHIVE-NODE dup entry ENTRY-INDEX page NAME-COPY ;

\ Always UTF-8: flag bit 11's bytes, else a matching version 1 Unicode
\ Path field's name, else the bytes if UTF-8, else read as code page 437.
\ Each \ is / in a name made on an MS-DOS, OS/2 HPFS, NTFS or VFAT host.
: NAME$ ( archive entry -- str ) ZIP-CODE--PAGE:CP437 NAME-IN$ ;

\ Sees a pending replacement.
: READ ( archive entry -- str )
   swap ARCHIVE-NODE dup rot ENTRY-INDEX READ-COPY ;

\ The central directory size OPEN validated, ZIP64 included; a pending
\ replacement answers the bytes COMMIT writes for it.
: COMPRESSED-SIZE ( archive entry -- n )
   swap ARCHIVE-NODE dup rot ENTRY-INDEX MEMBER-AT OUTPUT-COMPRESSED ;

\ Each input has its own cursor.
: OPEN-ENTRY ( archive entry -- input )
   swap ARCHIVE-NODE dup rot ENTRY-INDEX OPEN-INPUT ;

: OPEN-SOURCE ( archive -- input ) ARCHIVE-NODE OPEN-SOURCE-INPUT ;

\ Only retypes a caller-owned aligned cell, which can retain an archive through
\ its lifetime.
: ARCHIVE-SLOT ( ^n -- ^archive ) >ARCHIVE-SLOT ;

\ Only retypes a caller-owned aligned cell, which can hold an input across a raw
\ callback context.
: INPUT-SLOT ( ^n -- ^input ) >INPUT-SLOT ;

\ Checks length, and a member's CRC, through EOF, a mismatch being ZIP:E-READ;
\ any failure retires the input.
: READ-IN ( input SPAN:span<u8> -- n ) READ-IN-CHECKED ;
\ Drains and verifies an unfinished member.
: CLOSE-ENTRY ( input -- ) CLOSE-IN-CHECKED ;

\ Copies its input at once, an empty member too.
: REPLACE ( archive entry str -- ) {: archive:archive entry:entry data:str :}
   archive ARCHIVE-NODE {: node:^ :}
   node node entry ENTRY-INDEX data REPLACE-COPY ;

\ Stages omission on an EDIT handle, idempotently. Until COMMIT or CLOSE, COUNT,
\ indices, names and reads keep the opened view, and replacing a removed entry
\ is ZIP:E-ENTRY.
: REMOVE ( archive entry -- ) {: archive:archive entry:entry :}
   archive ARCHIVE-NODE {: node:^ :}
   node entry ENTRY-INDEX {: idx:n :}
   node WRITABLE node idx MEMBER-AT {: member:^ :}
   member REMOVED? 0= if node idx NAME-DROP then
   1 member REMOVED !
   1 node ARCHIVE-REC-DIRTY ! ;

\ Copies name and bytes at once; the opened view gains no entry. ZIP:E-ENTRY for
\ a name empty, not UTF-8, staged, starting with / or a kept member's NAME$.
: ADD ( archive str str -- ) {: archive:archive name:str data:str :}
   archive ARCHIVE-NODE name data ADD-COPY ;

\ Stages that COMMIT gives every entry, kept, replaced or added, the DOS date in
\ n's high 16 bits and time in its low 16 (APPNOTE 4.4.6) in both its records,
\ and drops its extended timestamp and NTFS fields; a kept entry's other bytes
\ are copied, and one whose local extra fields do not parse is ZIP:E-COMMIT.
\ n outside 0..$FFFFFFFF is ZIP:E-SIZE.
\ A kept member encrypted with a data descriptor, whose password check reads
\ its time, is ZIP:E-LOCKED.
: STAMP ( archive n -- ) {: archive:archive stamp:n :}
   archive ARCHIVE-NODE {: node:^ :}
   node WRITABLE
   stamp 0 < stamp U32-MAX > or if E-SIZE throw then
   stamp node ARCHIVE-REC-STAMP ! 1 node ARCHIVE-REC-STAMPED !
   1 node ARCHIVE-REC-DIRTY ! ;

\ Hands the callback a span of exactly the length asked, freed after it ends.
: REPLACE-WITH ( archive entry n a [ a SPAN:span<u8> -- ] -- )
   {: archive:archive entry:entry len:n ctx fill :}
   archive ARCHIVE-NODE {: node:^ :}
   node node entry ENTRY-INDEX len ctx fill REPLACE-FILL ;

\ Replaces path, compact: mode and untouched local records kept, a replacement
\ deflated when its member was, the rest STORE, ADD's last. Success retires it;
\ ZIP:E-COMMIT, E-FS-SYNC and E-LOCKED do not.
: COMMIT ( archive -- )
   ARCHIVE-NODE dup COMMIT-RAW DISCARD-NODE ;

\ An EDIT handle's COMMIT, changes or none, into path's existing file, emptied
\ and synced on return; only that file is written. E-COMMIT leaves it undefined.
: COMMIT-AS ( archive str -- ) {: archive:archive path:str :}
   archive ARCHIVE-NODE {: node:^ :}
   node WRITABLE path STR:LEN PATH-CHECK
   node path COMMIT-AS-RAW node DISCARD-NODE ;

\ Discards pending changes.
: CLOSE ( archive -- ) ARCHIVE-NODE DISCARD-NODE ;

;using
;using
;package
