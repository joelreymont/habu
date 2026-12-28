\ db-crash-test.f - the store after a power cut anywhere in a commit. A child
\ process makes commits under strace; from the calls it made on the store's
\ files (each write's file, place and bytes, each sync, rename and removal)
\ the files a power cut can leave are built, and each is opened:
\ - its tree and bodies pass every check and hold exactly the last commit
\   acknowledged or the one under way, whole;
\ - a further commit beside a reader's open snapshot leaves that reader's view,
\   and the store opened again holds both.
\ What a cut can leave, at each call before a sync and at the end:
\ - Of the writes since a file's last sync any set, by blocks of 512 bytes, each
\   whole or not at all: fsync(2) alone says that bytes reached the disk, and
\   nothing orders those before it. A block that did not holds what it held,
\   and where the file ended before it zeros or anything. The file ends at its
\   last block that did, or where the program had it end.
\ - Of the names made, linked, renamed and removed since the directory's last sync the
\   first few, in order, each whole: fsync(2) of a file says nothing of its
\   name; rename(2) leaves the new name the old file or the new one, never none;
\   and a journalled file system keeps a directory's changes in order. Also all
\   but one of them, whichever: nothing in fsync(2) promises that order, and a
\   log of single names (btrfs) need not keep it.
\ Every set is tried where the blocks are few, else none, all, prefixes,
\ suffixes, all but one, one alone and drawn ones.
\ A second cut: from each cut before a commit's pages were synced one state, some
\ of the lost commit's blocks behind the root, is the store a second child
\ makes the next commits on, and their cuts are tried the same way.
\ Also the disk that lost what it said was synced: any of a commit's blocks
\ reads as zeros or anything, and the store then holds the right commit or
\ says that it is damaged, never another content.
\ Two names of one file stay one file in a state. The first case, which has no
\ store, holds that: a file made whole beside its name, then linked under it.
\ Not seen: what takes two processes at once, such as a rename that replaces a
\ file another process has just made (db-lock-wait-test.f holds the lock file's).
\ The later form of the store adds commits to CASES; what turns writes into
\ states knows nothing of the store.
\ States are built in /dev/shm, whose fsync waits for no disk: each state has
\ its own commit, and on a disk nearly all of the run was those syncs.
\ Linux only (strace). Run: bin/hb --load src/lib/db-crash-test.f, and with
\ `-- long` more sets of each kind. `-- run DIR` and `-- again DIR N` are the
\ children.
require src/lib/db.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/le.f
require src/lib/fmt.f
require src/lib/error.f
require src/lib/reason.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/property.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-env.f
require src/os/script-argv.f

package DB-CRASH-TEST
private
EXPORT DB:GC-ATTEMPT

\ ---- texts and paths ----
TYPED-VARIABLE WHY str
\ The state or the trace is wrong, and why.
: BAD ( str -- ) WHY ! -1 throw ;
: MUST ( bool str -- ) {: why:str :} 0= if why BAD then ;
: SELF$ ( -- str ) s" src/lib/db-crash-test.f" ;
create DIR PATH-CAP allot
variable DIR-U
create AT PATH-CAP allot
variable AT-U
create STATE-AT PATH-CAP allot
variable STATE-U
create PATH-AT PATH-CAP allot
create LINK-AT PATH-CAP allot
create PAGES-AT PATH-CAP allot
create ROOT-AT PATH-CAP allot
create TRACE-AT PATH-CAP allot
variable TRACE-U
create ERR-AT PATH-CAP allot
variable ERR-U
create STRACE-AT PATH-CAP allot
variable STRACE-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
\ The case's directory, where the child's store is, and the one states are built in.
: AT$ ( -- str ) AT AT-U @ >str ;
: STATE$ ( -- str ) STATE-AT STATE-U @ >str ;
: TRACE$ ( -- str ) TRACE-AT TRACE-U @ >str ;
: ERR$ ( -- str ) ERR-AT ERR-U @ >str ;
: STRACE$ ( -- str ) STRACE-AT STRACE-U @ >str ;
: IN-FILE ( str str -- str ) {: dir:str name:str :}
   dir name PATH-AT FS:JOIN-PATH PATH-AT swap >str ;
\ The paths of the store in dir, whose database borrows them.
TYPED-VARIABLE STORE DB:database
: STORE-IN ( str -- str str ) {: dir:str :}
   dir s" pages" PAGES-AT FS:JOIN-PATH PAGES-AT swap >str
   dir s" root" ROOT-AT FS:JOIN-PATH ROOT-AT swap >str ;
\ The database's map of an earlier store is dropped too.
: OPENED-IN ( str -- ) STORE-IN STORE DB:CONFIGURE ;
: BYTES-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;
: CELLS-NEW ( -- ^VEC:vector<n> ) HEAP:ALLOCATOR 0 [type] n VEC:NEW ;

\ ---- what each commit leaves the store holding ----
\ A slot is a key: PLAINS of plain values below 0, then BODIES of bodies above.
\ A version's row holds each slot's stamp, 0 where the key is absent: which
\ write it was, over the length of a body.
100 constant PLAINS
12 constant BODIES
PLAINS BODIES + constant SLOTS
16777216 constant LENGTHS
TYPED-VARIABLE ROWS ^VEC:vector<n>
TYPED-VARIABLE TEXT ^VEC:vector<u8>
variable VERSION
variable STAMPS
variable CHILD?
variable WRITING?   \ whether the program's commits go to a store
: KEY-OF ( n -- n ) PLAINS - dup 0 >= if 1+ then ;
: SLOT-OF ( n -- n ) dup 0 > if 1- then PLAINS + ;
: CELL-OF ( n n -- ^n ) {: v:n slot:n :} ROWS @ v SLOTS * slot + VEC:AT ;
: STAMP@ ( n n -- n ) CELL-OF @ ;
\ Row v made that of from.
: LIKE ( n n -- ) {: v:n from:n :}
   ROWS @ v 1+ SLOTS * VEC:ENSURE-N
   SLOTS 0 do from i STAMP@ v i CELL-OF ! loop ;
: NEXT-STAMP ( n -- n ) 1 STAMPS +!  STAMPS @ LENGTHS * + ;
: KIND-OF ( n -- n ) LENGTHS / 7 mod 1+ ;
\ A body's bytes, which its stamp and slot draw; valid until the next.
: BODY$ ( n n -- str ) {: stamp:n slot:n :}
   stamp LENGTHS mod {: len:n :}
   TEXT @ len 8 + VEC:ENSURE-N
   stamp slot 1+ * $5851F42D4C957F2D * 1 or
   len 8 / 1+ 0 do
      dup 13 lshift xor dup 7 rshift xor dup 17 lshift xor
      dup TEXT @ i 8 * VEC:AT LE:U64!
   loop drop
   TEXT @ 0 VEC:AT len >str ;
: STAMP! ( n n -- ) {: stamp:n slot:n :} stamp VERSION @ slot CELL-OF ! ;
\ The program's words, each in the row, and in the open transaction too.
: PLAIN ( n -- ) {: slot:n :}
   0 NEXT-STAMP {: stamp:n :} stamp slot STAMP!
   WRITING? @ 0<> if slot KEY-OF stamp DB:PUT then ;
: BODY ( n n -- ) {: nth:n len:n :}
   PLAINS nth + {: slot:n :} len NEXT-STAMP {: stamp:n :} stamp slot STAMP!
   WRITING? @ 0<> if slot KEY-OF stamp KIND-OF stamp slot BODY$ DB:PUT-BODY then ;
: GONE ( n -- ) {: slot:n :}
   0 slot STAMP!
   WRITING? @ 0<> if slot KEY-OF DB:DELETE s" a deleted key was absent" MUST then ;

variable CURSOR
variable SHOWS      \ the version compared with
variable ALIKE?
: UNLIKE ( -- ) 0 ALIKE? ! ;
: SAME-ENTRY ( n n n -- bool ) {: slot:n key:n val:n :}
   SHOWS @ slot STAMP@ {: stamp:n :}
   key 0 < if stamp val = exit then
   stamp 0= if false exit then
   key val DB:BODY-INFO drop stamp KIND-OF =
   key val stamp slot BODY$ DB:BODY-MATCH? and ;
\ No key of the row lies from CURSOR up to slot.
: SKIPPED? ( n -- bool ) {: slot:n :}
   slot CURSOR @ ?do SHOWS @ i STAMP@ 0<> if false unloop exit then loop true ;
: ENTRY ( n n -- ) {: key:n val:n :}
   ALIKE? @ 0= if exit then
   key SLOT-OF {: slot:n :}
   key 0= slot CURSOR @ < or slot SLOTS >= or if UNLIKE exit then
   slot SKIPPED? slot key val SAME-ENTRY and 0= if UNLIKE exit then
   slot 1+ CURSOR ! ;
\ Whether the open tree holds version v, no key more or less.
: SHOWS? ( n -- bool )
   SHOWS ! 0 CURSOR ! 1 ALIKE? !
   $8000000000000000 $7FFFFFFFFFFFFFFF ['] ENTRY DB:RANGE
   $7FFFFFFFFFFFFFFF DB:GET nip if UNLIKE then
   ALIKE? @ 0<> dup if drop SLOTS SKIPPED? then ;

\ ---- the files and what is not on the disk yet ----
\ A file by its two contents: what is on the disk and what the program wrote.
STRUCTURE file DERIVE addr
   FIELD disk ^VEC:vector<u8>
   FIELD now ^VEC:vector<u8>
   FIELD place n              \ where write(2) goes next
;STRUCTURE
\ A name of the case's directory, and the file it names, -1 for none: on the
\ disk, to the program and in the state being built.
STRUCTURE name DERIVE addr
   FIELD text ^VEC:vector<u8>
   FIELD disk n
   FIELD now n
   FIELD seen n
   FIELD was n                \ the file it named when it was last taken away
;STRUCTURE
\ A write not synced: len bytes of POOL from from on, at place in the file, all
\ in one block and up to its end or the file's; a len of -1 cuts the file at
\ place or extends it to there.
STRUCTURE part DERIVE addr
   FIELD file n
   FIELD place n
   FIELD len n
   FIELD from n
   FIELD kept bool            \ in the state being built
;STRUCTURE
\ A change of the directory not synced: gone names nothing after it and made
\ names file, -1 for no name. A link has no gone, a removal no made.
STRUCTURE change DERIVE addr
   FIELD gone n
   FIELD made n
   FIELD file n
;STRUCTURE
512 constant BLOCK
TYPED-VARIABLE FILES ^VEC:vector<file>
TYPED-VARIABLE NAMES ^VEC:vector<name>
TYPED-VARIABLE PARTS ^VEC:vector<part>
TYPED-VARIABLE SAID ^VEC:vector<part>   \ the commit's writes, synced ones too
TYPED-VARIABLE CHANGES ^VEC:vector<change>
TYPED-VARIABLE POOL ^VEC:vector<u8>
: FILE# ( n -- ^file ) FILES @ swap VEC:AT ;
: NAME# ( n -- ^name ) NAMES @ swap VEC:AT ;
: PART# ( n -- ^part ) PARTS @ swap VEC:AT ;
: TEXT-OF ( n -- str ) NAME# NAME-TEXT @ VEC:BYTES ;
: SET-BYTES ( str ^VEC:vector<u8> -- ) dup 0 VEC:RESIZE-N VEC:APPEND ;
: NEW-FILE ( -- n )
   FILES @ VEC:PUSH {: f:^file :}
   BYTES-NEW f FILE-DISK !  BYTES-NEW f FILE-NOW !  0 f FILE-PLACE !
   FILES @ VEC:COUNT 1- ;
: NAMED ( str -- n ) {: text:str :}
   NAMES @ VEC:COUNT 0 ?do i TEXT-OF text STR:= if i unloop exit then loop
   NAMES @ VEC:PUSH {: e:^name :}
   BYTES-NEW e NAME-TEXT !  text e NAME-TEXT @ VEC:APPEND
   -1 e NAME-DISK !  -1 e NAME-NOW !  -1 e NAME-SEEN !  -1 e NAME-WAS !
   NAMES @ VEC:COUNT 1- ;
: FORGET ( -- )
   FILES @ VEC:COUNT 0 ?do i FILE# FILE-DISK @ VEC:DELETE i FILE# FILE-NOW @ VEC:DELETE loop
   NAMES @ VEC:COUNT 0 ?do i NAME# NAME-TEXT @ VEC:DELETE loop
   FILES @ 0 VEC:RESIZE NAMES @ 0 VEC:RESIZE PARTS @ 0 VEC:RESIZE
   SAID @ 0 VEC:RESIZE CHANGES @ 0 VEC:RESIZE POOL @ 0 VEC:RESIZE ;

\ v made len bytes long, what is new in it zeros.
: LONG-AS ( ^VEC:vector<u8> n -- ) VEC:RESIZE-N ;
\ The bytes put in v from place on, v long enough for them.
: PUT-AT ( str ^VEC:vector<u8> n -- ) {: bytes:str v:^VEC:vector<u8> place:n :}
   bytes STR:LEN 0= if exit then
   v v VEC:COUNT place bytes STR:LEN + max LONG-AS
   bytes STR:DATA v place VEC:AT bytes STR:LEN BYTE-COPY ;
: PART$ ( ^part -- str ) {: p:^part :} POOL @ p PART-FROM @ VEC:AT p PART-LEN @ >str ;
\ The part's write done in v.
: DONE-IN ( ^part ^VEC:vector<u8> -- ) {: p:^part v:^VEC:vector<u8> :}
   p PART-LEN @ 0 < if v p PART-PLACE @ LONG-AS else p PART$ v p PART-PLACE @ PUT-AT then ;
\ The part, kept too as one of the commit's.
: PART+ ( n n n n -- ) {: file:n place:n len:n bytes:n :}
   2 0 do
      i 0= if PARTS else SAID then @ VEC:PUSH {: p:^part :}
      file p PART-FILE !  place p PART-PLACE !  len p PART-LEN !  bytes p PART-FROM !
   loop ;
\ The block at place of the file, as the program has it, waiting for its sync.
: BLOCK+ ( n n -- ) {: file:n place:n :}
   file FILE# FILE-NOW @ {: v:^VEC:vector<u8> :}
   v VEC:COUNT place - BLOCK min {: len:n :}
   POOL @ VEC:COUNT {: at:n :}
   v place VEC:AT len >str POOL @ VEC:APPEND
   file place len at PART+ ;
: WRITTEN ( n n str -- ) {: file:n place:n bytes:str :}
   bytes file FILE# FILE-NOW @ place PUT-AT
   place BLOCK / place bytes STR:LEN + BLOCK 1- + BLOCK / swap ?do file i BLOCK * BLOCK+ loop ;
: CUT-AT ( n n -- ) {: file:n len:n :}
   file FILE# FILE-NOW @ len LONG-AS  file len -1 0 PART+ ;
\ The file's sync: its waiting parts on the disk.
: SYNCED ( n -- ) {: file:n :}
   0 PARTS @ VEC:COUNT 0 ?do {: kept:n :}
      i PART# {: p:^part :}
      p PART-FILE @ file = if p file FILE# FILE-DISK @ DONE-IN kept
      else p @ kept PART# ! kept 1+ then
   loop PARTS @ swap VEC:RESIZE-N ;
: CHANGE+ ( n n n -- ) {: gone:n made:n file:n :}
   gone 0 >= if gone NAME# {: e:^name :} e NAME-NOW @ e NAME-WAS !  -1 e NAME-NOW ! then
   made 0 >= if file made NAME# NAME-NOW ! then
   CHANGES @ VEC:PUSH {: c:^change :}
   gone c CHANGE-GONE !  made c CHANGE-MADE !  file c CHANGE-FILE ! ;
variable MISSING      \ a change among those done that is not, -1 for none
\ The names as they are on the disk and after the first few changes.
: SEEN-AFTER ( n -- ) {: few:n :}
   NAMES @ VEC:COUNT 0 ?do i NAME# {: e:^name :} e NAME-DISK @ e NAME-SEEN ! loop
   few 0 ?do i MISSING @ <> if
      CHANGES @ i VEC:AT {: c:^change :}
      c CHANGE-GONE @ dup 0 >= if NAME# NAME-SEEN -1 swap ! else drop then
      c CHANGE-MADE @ dup 0 >= if NAME# NAME-SEEN c CHANGE-FILE @ swap ! else drop then
   then loop ;
: DIR-SYNCED ( -- )
   CHANGES @ VEC:COUNT SEEN-AFTER
   NAMES @ VEC:COUNT 0 ?do i NAME# {: e:^name :} e NAME-SEEN @ e NAME-DISK ! loop
   CHANGES @ 0 VEC:RESIZE ;

\ ---- a state's files ----
\ What a lost block reads as, where the disk has nothing older there, and
\ where the file ends.
0 constant SHORT      \ zeros; the file ends at its last block that landed
1 constant ZEROS      \ zeros; the file as long as the program had it
2 constant JUNK       \ any bytes; the same length
3 constant FILLS
variable FILL
variable LYING?       \ the disk lost what it said was synced
TYPED-VARIABLE OUT ^VEC:vector<u8>
TYPED-VARIABLE SHOWN-PARTS ^VEC:vector<n>  \ the parts of files the state names
: LOSS ( -- ^VEC:vector<part> ) LYING? @ 0<> if SAID else PARTS then @ ;
: LOSS# ( n -- ^part ) LOSS swap VEC:AT ;
: FILLED ( n n -- ) {: from:n to:n :}
   to from ?do
      FILL @ JUNK = if i 1+ $2545F4914F6CDD1D * 56 rshift else 0 then >U8
      OUT @ i VEC:AT c!
   loop ;
\ The file at least len long, what is new in it filled.
: REACHED ( n -- ) {: len:n :}
   OUT @ VEC:COUNT {: had:n :}
   len had <= if exit then
   OUT @ len LONG-AS had len FILLED ;
: LANDED ( ^part -- ) {: p:^part :}
   p PART-LEN @ 0 >= if p PART-PLACE @ REACHED then p OUT @ DONE-IN ;
\ The part lost though synced: its bytes are gone from the file's.
: UNDONE ( ^part -- ) {: p:^part :}
   p PART-LEN @ 0 < if exit then
   p PART-PLACE @ {: from:n :} from p PART-LEN @ + OUT @ VEC:COUNT min {: to:n :}
   to from > if from to FILLED then ;
: PART-IN ( ^part -- ) {: p:^part :}
   LYING? @ 0<> if p PART-KEPT @ 0= if p UNDONE then exit then
   p PART-KEPT @ if p LANDED then ;
\ The file's bytes in the state, into OUT.
: BUILD ( n -- ) {: file:n :}
   file FILE# FILE-DISK @ VEC:BYTES OUT @ SET-BYTES
   LOSS VEC:COUNT 0 ?do
      i LOSS# {: p:^part :} p PART-FILE @ file = if p PART-IN then
   loop
   FILL @ SHORT <> if file FILE# FILE-NOW @ VEC:COUNT REACHED then ;
: CLEARED ( str -- ) {: dir:str :} dir FS:EXISTS? if dir FS:REMOVE-TREE then dir FS:MAKE-DIR ;
\ An earlier name of the file that name nth has in the state, -1 for none.
: FIRST-NAME ( n -- n ) {: nth:n :}
   nth 0 ?do i NAME# NAME-SEEN @ nth NAME# NAME-SEEN @ = if i unloop exit then loop -1 ;
\ Name nth made in dir: its file's bytes, or a link to its file made before.
: NAME-MADE ( str n -- ) {: dir:str nth:n :}
   nth FIRST-NAME {: first:n :}
   first 0 < if
      nth NAME# NAME-SEEN @ BUILD dir nth TEXT-OF IN-FILE OUT @ VEC:BYTES FS:WRITE-ALL exit
   then
   dir first TEXT-OF LINK-AT FS:JOIN-PATH LINK-AT swap >str dir nth TEXT-OF IN-FILE FS:MAKE-LINK ;
: STATE-FILES ( str -- ) {: dir:str :}
   dir CLEARED
   NAMES @ VEC:COUNT 0 ?do i NAME# NAME-SEEN @ 0 >= if dir i NAME-MADE then loop ;

\ ---- a state opened ----
variable ACKED        \ the last version acknowledged and the one under way
variable BEGUN
variable HELD         \ the version the state shows
variable LINE-N
variable FAULTS
variable OPENED
variable ABSENT
variable REFUSED
variable LYINGS
variable FURTHER-ROW  \ past the program's rows: a state's further commit
: FIRST-BODY ( n -- n ) {: v:n :}
   SLOTS PLAINS ?do v i STAMP@ 0<> if i unloop exit then loop -1 ;
: FURTHER ( -- )
   3 PLAIN 97 PLAIN
   HELD @ FIRST-BODY dup 0 >= if GONE else drop then
   BODIES 1- 5000 BODY ;
: COMMIT-FURTHER ( ^DB:session -- ) ['] FURTHER DB:UPDATE ;
\ A further commit by another session of the database.
: GO-ON ( -- )
   FURTHER-ROW @ HELD @ LIKE
   1 WRITING? ! STORE ['] COMMIT-FURTHER DB:WITH-SESSION 0 WRITING? ! ;
: HOLDS ( -- )
   DB:VERIFY
   BEGUN @ SHOWS? if BEGUN @ else
      ACKED @ SHOWS? s" the store shows neither the acknowledged commit nor the one under way" MUST
      ACKED @
   then HELD !
   LYING? @ 0<> if exit then
   GO-ON
   HELD @ SHOWS? s" a further commit changed what an open snapshot shows" MUST ;
: HOLDS-FURTHER ( -- )
   DB:VERIFY FURTHER-ROW @ SHOWS? s" the store opened again does not show the further commit" MUST ;
: LOOK ( [ -- ] -- ) {: body :}
   STATE$ OPENED-IN  STORE [: body DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ A store whose creation was not acknowledged may lack either file.
: UNNAMED? ( str -- bool ) NAMED NAME# NAME-SEEN @ 0 < ;
: NO-STORE? ( -- bool ) ACKED @ 0= s" root" UNNAMED? s" pages" UNNAMED? or and ;
: STATE-HOLDS ( -- )
   STATE$ STATE-FILES  1 OPENED +!
   NO-STORE? if 1 ABSENT +! exit then
   ['] HOLDS LOOK  ['] HOLDS-FURTHER LOOK ;
\ The store of a disk that lied: the right commit, or damage said.
: STATE-SAID ( -- )
   STATE$ STATE-FILES  1 LYINGS +!
   [: ['] HOLDS LOOK ;] catch {: code:n :}
   code 0= if exit then
   code DB:E-CORRUPT = if 1 REFUSED +! else code throw then ;

\ The case with no store: `tagged` appears whole, written and synced as
\ `beside`; then it gets a second name and its first block is written anew.
variable STORE?
1200 constant TAG-LEN
: TAG$ ( n -- str ) LENGTHS * TAG-LEN + 0 BODY$ ;
: STANDS? ( str -- bool ) STATE$ swap IN-FILE FS:EXISTS? ;
: INO-OF ( str -- n ) STATE$ swap IN-FILE FS:TRY-STAT s" a name of the state is absent" MUST FS:STAT-INO@ ;
\ The bytes of tagged from `from` on, len of them, are those of tag nth.
: TAG-PART? ( n n n -- bool ) {: nth:n from:n len:n :}
   OUT @ VEC:BYTES from len STR:SLICE nth TAG$ from len STR:SLICE STR:= ;
: TAGGED-WHOLE ( -- )
   OUT @ 0 VEC:RESIZE STATE$ s" tagged" IN-FILE OUT @ FS:READ-FILE+ drop
   OUT @ VEC:COUNT TAG-LEN = s" a linked file is not of its length" MUST
   1 BLOCK TAG-LEN BLOCK - TAG-PART? s" a linked file is not whole" MUST
   1 0 BLOCK TAG-PART? ACKED @ 2 < and  2 0 BLOCK TAG-PART? BEGUN @ 2 >= and or
   s" a linked file's first block is neither the old nor the new" MUST ;
: ONE-FILE ( str -- ) INO-OF s" tagged" INO-OF = s" two names of one file are two files" MUST ;
: LINK-HOLDS ( -- )
   STATE$ STATE-FILES  1 OPENED +!
   s" beside" STANDS? s" second" STANDS? {: beside:bool second:bool :}
   beside ACKED @ 1 >= and 0= s" a removed name came back after its directory's sync" MUST
   second BEGUN @ 2 < and 0= s" a name stands before it was made" MUST
   second 0= ACKED @ 2 >= and 0= s" a second name is lost" MUST
   s" tagged" STANDS? 0= if ACKED @ 0= s" a linked name is lost" MUST exit then
   TAGGED-WHOLE
   beside if s" beside" ONE-FILE then  second if s" second" ONE-FILE then ;

\ ---- which states ----
0 constant EVERY-SET
1 constant NONE-SET
2 constant ALL-SET
3 constant PREFIX-SET
4 constant SUFFIX-SET
5 constant BUT-ONE-SET
6 constant ALONE-SET
7 constant DRAWN-SET
8 constant KINDS
: KIND$ ( n -- str ) {: kind:n :}
   kind EVERY-SET = if s" every set" exit then
   kind NONE-SET = if s" none" exit then
   kind ALL-SET = if s" all" exit then
   kind PREFIX-SET = if s" prefix" exit then
   kind SUFFIX-SET = if s" suffix" exit then
   kind BUT-ONE-SET = if s" all but one" exit then
   kind ALONE-SET = if s" one alone" exit then
   s" drawn" ;
create COUNTS KINDS cells allot
variable FEW          \ blocks at most of which every set is tried
variable PLACES       \ prefixes, suffixes and the like tried at most, of each kind
variable DRAWS
variable AFTER        \ the directory's changes in the state
create CASE-AT 32 allot
variable CASE-U
: CASE$ ( -- str ) CASE-AT CASE-U @ >str ;
: SAY-N ( str n -- ) swap type FMT:.INT ;
: SHOWN# ( n -- ^part ) SHOWN-PARTS @ swap VEC:AT @ LOSS# ;
: SHOWN-N ( -- n ) SHOWN-PARTS @ VEC:COUNT ;
: PART. ( ^part -- ) {: p:^part :}
   p PART-KEPT @ if s"    on the disk: " else s"    lost: " then type
   s" file " p PART-FILE @ SAY-N  s"  place " p PART-PLACE @ SAY-N  s"  len " p PART-LEN @ SAY-N cr ;
: STATE. ( n -- ) {: kind:n :}
   CASE$ type s" , commit " BEGUN @ SAY-N s" , acknowledged " ACKED @ SAY-N
   s" , at line " LINE-N @ SAY-N s"  of the trace, " type kind KIND$ type
   LYING? @ 0<> if s" , synced blocks lost" type then
   s" , lost blocks read as " type
   FILL @ JUNK = if s" junk" else FILL @ ZEROS = if s" zeros" else s" zeros, the file short" then then type
   s" , directory changes done " AFTER @ SAY-N s"  of " CHANGES @ VEC:COUNT SAY-N
   MISSING @ 0 >= if s"  without change " MISSING @ 1+ SAY-N then cr
   NAMES @ VEC:COUNT 0 ?do
      i NAME# NAME-SEEN @ dup 0 >= if s"    " type i TEXT-OF type s"  is file " type FMT:.INT cr else drop then
   loop
   SHOWN-N 0 ?do i SHOWN# PART. loop ;
: FAULT. ( n n -- ) {: kind:n code:n :}
   1 FAULTS +!
   s" FAULT: " type code -1 = if WHY @ type else
      code ERROR:NAME$ type s"  " code SAY-N s" : " type code REASON:CAUGHT$ type
   then cr kind STATE.
   FAULTS @ 10 >= if s" ten states fail, the rest is not tried" BAD then ;
: LOST? ( -- bool ) SHOWN-N 0 ?do i SHOWN# PART-KEPT @ 0= if true unloop exit then loop false ;
\ The state the marked parts make, for each way a lost block can read.
: STATE ( n -- ) {: kind:n :}
   LOST? if FILLS else 1 then 0 do
      i FILL !  1 COUNTS kind cells + +!
      LYING? @ 0<> if ['] STATE-SAID else STORE? @ 0<> if ['] STATE-HOLDS else ['] LINK-HOLDS then then
      catch {: code:n :}
      0 WRITING? !
      code 0<> if kind code FAULT. then
   loop ;
: MARK-ALL ( bool -- ) {: kept:bool :} SHOWN-N 0 ?do kept i SHOWN# PART-KEPT ! loop ;
: MARK ( bool n n -- ) {: kept:bool from:n to:n :} to from ?do kept i SHOWN# PART-KEPT ! loop ;
: SUBSETS ( -- )
   1 SHOWN-N lshift 0 do
      i SHOWN-N 0 ?do dup 1 i lshift and 0<> i SHOWN# PART-KEPT ! loop drop
      EVERY-SET STATE
   loop ;
: AROUND ( n -- ) {: at:n :}
   at 0 > if
      false MARK-ALL true 0 at MARK PREFIX-SET STATE
      false MARK-ALL true at SHOWN-N MARK SUFFIX-SET STATE
   then
   true MARK-ALL false at at 1+ MARK BUT-ONE-SET STATE
   false MARK-ALL true at at 1+ MARK ALONE-SET STATE ;
: DRAW ( -- )
   16 PROP:RND% {: share:n :}
   SHOWN-N 0 ?do 16 PROP:RND% share <= i SHOWN# PART-KEPT ! loop
   DRAWN-SET STATE ;
: SAMPLES ( -- )
   false MARK-ALL NONE-SET STATE  true MARK-ALL ALL-SET STATE
   SHOWN-N PLACES @ min {: places:n :}
   places 0 ?do SHOWN-N i * places / AROUND loop
   DRAWS @ 0 ?do DRAW loop ;
: SHOWN? ( n -- bool ) {: file:n :}
   NAMES @ VEC:COUNT 0 ?do i NAME# NAME-SEEN @ file = if true unloop exit then loop false ;
\ The parts of the files the names seen reach.
: GATHER ( -- )
   SHOWN-PARTS @ 0 VEC:RESIZE
   LOSS VEC:COUNT 0 ?do i LOSS# PART-FILE @ SHOWN? if i SHOWN-PARTS @ VEC:PUSH ! then loop ;
: SETS ( -- ) GATHER SHOWN-N FEW @ <= if SUBSETS else SAMPLES then ;
\ The stores a second child goes on with: `was-N` is the state as the cut left
\ it, `again-N` the same for the child, and HELD-ROWS what it shows, by slots.
variable SECOND?      \ whether the cuts now tried are second ones
variable SECONDS
TYPED-VARIABLE HELD-ROWS ^VEC:vector<n>
create KEPT-AT PATH-CAP allot
: KEPT-DIR ( str n -- str ) {: stem:str nth:n :}
   OUT @ 0 VEC:RESIZE stem OUT @ VEC:APPEND nth FMT:INT$ OUT @ VEC:APPEND
   DIR$ OUT @ VEC:BYTES KEPT-AT FS:JOIN-PATH KEPT-AT swap >str ;
: KEEP-ROW ( -- ) SLOTS 0 do ACKED @ i STAMP@ HELD-ROWS @ VEC:PUSH ! loop ;
\ Every other block of the lost commit, or each second time all of them, landed.
: KEEP-ONE ( -- )
   SECOND? @ 0<> SHOWN-N 2 < or ACKED @ 0= or STORE? @ 0= or if exit then
   SECONDS @ {: nth:n :} 1 SECONDS +!
   SHOWN-N 0 ?do i 1 and 0<> nth 1 and 0<> or i SHOWN# PART-KEPT ! loop
   nth FILLS mod FILL !
   s" was-" nth KEPT-DIR STATE-FILES  s" again-" nth KEPT-DIR STATE-FILES  KEEP-ROW ;
\ Every state of a cut now.
: CUT-HERE ( -- )
   CHANGES @ VEC:COUNT {: all:n :}
   all AFTER !
   all 1- 0 max 0 ?do i MISSING ! all SEEN-AFTER SETS loop  -1 MISSING !
   all 1+ 0 do i AFTER ! i SEEN-AFTER SETS loop  KEEP-ONE ;
\ Of the commit's writes to one place the last is the one a disk can lose.
: LAST-WRITES ( -- )
   0 SAID @ VEC:COUNT 0 ?do {: kept:n :}
      SAID @ i VEC:AT {: p:^part :} true
      SAID @ VEC:COUNT i 1+ ?do
         SAID @ i VEC:AT {: q:^part :}
         p PART-FILE @ q PART-FILE @ = p PART-PLACE @ q PART-PLACE @ = and if drop false then
      loop
      p PART-LEN @ 0 >= and if p @ SAID @ kept VEC:AT ! kept 1+ else kept then
   loop SAID @ swap VEC:RESIZE-N ;
: LIED-HERE ( -- )
   LAST-WRITES  1 LYING? !
   CHANGES @ VEC:COUNT dup AFTER ! SEEN-AFTER SETS
   0 LYING? ! ;

\ ---- the trace ----
\ Every string and path is written in hex by strace's -xx.
TYPED-VARIABLE TRACE ^VEC:vector<u8>
TYPED-VARIABLE ONE ^VEC:vector<u8>
TYPED-VARIABLE TWO ^VEC:vector<u8>
TYPED-VARIABLE REST str     \ the line from the cursor on
variable TRACE-NEXT
variable QUIET?
: SKIP ( n -- ) {: k:n :} REST @ k REST @ STR:LEN k - STR:SLICE REST ! ;
: UPTO ( n -- str ) {: ch:n :}
   REST @ ch 0 STR:SPLIT-NEXT drop {: got:str next:n :}
   next REST @ STR:LEN <= s" a line of the trace ends early" MUST  next SKIP got ;
: HEX-BYTE ( ^u8 -- u8 ) {: p:^u8 :}
   p 2 + c@ STR:HEX-DIGIT-VALUE 16 * p 3 + c@ STR:HEX-DIGIT-VALUE + >U8 ;
: PLAIN-TEXT ( str ^VEC:vector<u8> -- ) {: hex:str v:^VEC:vector<u8> :}
   v hex STR:LEN 4 / VEC:RESIZE-N
   hex STR:LEN 4 / 0 ?do hex STR:DATA i 4 * + HEX-BYTE v i VEC:AT c! loop ;
\ The path of the next descriptor shown.
: FD-PATH ( ^VEC:vector<u8> -- str ) {: v:^VEC:vector<u8> :}
   [char] < UPTO drop [char] > UPTO v PLAIN-TEXT v VEC:BYTES ;
: QUOTED ( ^VEC:vector<u8> -- str ) {: v:^VEC:vector<u8> :}
   [char] " UPTO drop [char] " UPTO v PLAIN-TEXT v VEC:BYTES ;
: DIGITS ( str -- n )
   STR:PARSE-POS MATCH option none OF s" a number is missing from the trace" BAD ENDOF some OF ENDOF ;MATCH ;
: DIGIT-AT? ( n -- bool ) {: at:n :}
   at REST @ STR:LEN < if REST @ STR:DATA at + c@ STR:DIGIT? else false then ;
\ The number after the next comma.
: ARG ( -- n )
   [char] , UPTO drop 1 SKIP
   0 begin dup DIGIT-AT? while 1+ repeat
   {: len:n :} REST @ 0 len STR:SLICE DIGITS len SKIP ;
\ What the call answered.
: ANSWER ( -- ) [char] = UPTO drop 1 SKIP ;
: STARTS? ( str -- bool ) REST @ swap STR:STARTS-WITH? ;
: HAS? ( str -- bool ) REST @ swap STR:COUNT-SUB 0<> ;
\ Whether a path is of the case's directory, and its name there.
: OURS ( str -- str bool ) {: path:str :}
   path AT$ STR:STARTS-WITH? 0= if s" " false exit then
   AT$ STR:LEN {: n:n :}
   path STR:LEN n 1+ > 0= if s" " false exit then
   path n 1+ path STR:LEN n - 1- STR:SLICE true ;
\ Whether a name of the case's directory is the file's.
: HAS-NAME? ( n -- bool ) {: file:n :}
   NAMES @ VEC:COUNT 0 ?do i NAME# NAME-NOW @ file = if true unloop exit then loop false ;
\ The file of a descriptor's path, -1 for one that has no name there. A path
\ shows the name the file was opened by, after that is gone too.
: FILE-OF ( str -- n )
   OURS 0= if drop -1 exit then
   NAMED NAME# {: e:^name :} e NAME-NOW @ {: file:n :}
   file 0 < e NAME-WAS @ 0 >= and if e NAME-WAS @ HAS-NAME? if e NAME-WAS @ exit then then
   file 0 < if s" (deleted)" STARTS? s" the trace writes a file it never made" MUST then file ;
\ A name given to a call: from the case's directory or from the root.
: NAME-IN ( str str -- n ) {: dir:str given:str :}
   given s" /" STR:STARTS-WITH? if given OURS s" a name lies outside the store's directory" MUST NAMED exit then
   dir AT$ STR:= s" a name lies outside the store's directory" MUST given NAMED ;
: ABOUT-US? ( str -- bool ) {: path:str :} path AT$ STR:STARTS-WITH? ;

: BEFORE-SYNC ( -- ) QUIET? @ 0= if CUT-HERE then ;
: ON-SYNC ( -- )
   ONE @ FD-PATH {: path:str :}
   path AT$ STR:= if BEFORE-SYNC DIR-SYNCED exit then
   path FILE-OF {: file:n :} file 0 >= if BEFORE-SYNC file SYNCED then ;
: ON-PWRITE ( -- )
   ONE @ FD-PATH {: path:str :} TWO @ QUOTED {: bytes:str :}
   path FILE-OF {: file:n :} file 0 < if exit then
   ARG drop ARG {: place:n :} ANSWER REST @ DIGITS {: put:n :}
   file place bytes 0 put STR:SLICE WRITTEN ;
: ON-CUT ( -- )
   ONE @ FD-PATH FILE-OF {: file:n :} file 0 >= if file ARG CUT-AT then ;
\ An open of a name the directory lacks made it.
: ON-OPEN ( -- )
   s" O_TMPFILE" HAS? s" O_TRUNC" HAS? or if ANSWER ONE @ FD-PATH ABOUT-US? s" O_TRUNC" HAS? and 0= s" the store opened a file to cut it" MUST exit then
   s" O_CREAT" HAS? {: makes:bool :}
   ANSWER ONE @ FD-PATH OURS 0= if drop exit then NAMED {: at:n :}
   at NAME# NAME-NOW @ 0 < if
      makes s" the trace opens a file it never made" MUST
      -1 at NEW-FILE CHANGE+
   then
   0 at NAME# NAME-NOW @ FILE# FILE-PLACE ! ;
\ Whether the call, its name read, takes a directory's descriptor before each
\ name, as renameat(2) does and rename(2) does not.
: AT-FORM? ( -- bool )
   [char] ( UPTO {: call:str :} call s" at" STR:ENDS-WITH? call s" at2" STR:ENDS-WITH? or ;
\ The next name given and the directory it is in, empty where the call has none.
: GIVEN ( bool -- str str ) if ONE @ FD-PATH else s" " then TWO @ QUOTED ;
: TWO-NAMES ( -- n n )
   AT-FORM? {: at:bool :} at GIVEN NAME-IN {: from:n :} at GIVEN NAME-IN {: to:n :}
   from NAME# NAME-NOW @ 0 >= s" the trace takes a name it never made" MUST from to ;
: ON-RENAME ( -- )
   s" RENAME_EXCHANGE" HAS? 0= s" the store exchanged two names" MUST
   TWO-NAMES {: from:n to:n :} from to from NAME# NAME-NOW @ CHANGE+ ;
: ON-LINK ( -- ) TWO-NAMES {: from:n to:n :} -1 to from NAME# NAME-NOW @ CHANGE+ ;
: ON-UNLINK ( -- )
   AT-FORM? GIVEN {: given:str :}
   dup ABOUT-US? given ABOUT-US? or 0= if drop exit then
   given NAME-IN -1 -1 CHANGE+ ;

\ The child's lines: `begin N` and `ack N` around each commit, `quiet` and
\ `loud` around commits whose cuts are not tried, `end` after the case's last.
: MARKED ( str -- bool ) {: line:str :}
   line s" end" STR:STARTS-WITH? if BEFORE-SYNC false exit then
   line s" quiet" STR:STARTS-WITH? if 1 QUIET? ! true exit then
   line s" loud" STR:STARTS-WITH? if 0 QUIET? ! true exit then
   line s" begin " STR:STARTS-WITH? if
      line 6 line STR:LEN 7 - STR:SLICE DIGITS BEGUN !  SAID @ 0 VEC:RESIZE true exit
   then
   line s" ack " STR:STARTS-WITH? s" the child wrote another line" MUST
   line 4 line STR:LEN 5 - STR:SLICE DIGITS ACKED !
   QUIET? @ 0= STORE? @ 0<> and if LIED-HERE then true ;
\ A write to standard output is the child's line; answers false at the last.
: ON-WRITE ( -- bool )
   s" 1<" STARTS? {: line?:bool :}
   ONE @ FD-PATH {: path:str :} TWO @ QUOTED {: bytes:str :}
   line? if bytes MARKED exit then
   path FILE-OF {: file:n :} file 0 < if true exit then
   ANSWER REST @ DIGITS {: put:n :}
   file FILE# FILE-PLACE {: at:^n :}
   file at @ bytes 0 put STR:SLICE WRITTEN  put at +!  true ;
\ The call done to the files; answers false at the case's end.
: CALL ( -- bool )
   s" write(" STARTS? if 6 SKIP ON-WRITE exit then
   s"  = -1 " HAS? if true exit then
   s" pwrite64(" STARTS? if ON-PWRITE true exit then
   s" fsync(" STARTS? s" fdatasync(" STARTS? or if ON-SYNC true exit then
   s" ftruncate(" STARTS? if ON-CUT true exit then
   s" openat(" STARTS? if ON-OPEN true exit then
   s" rename" STARTS? if ON-RENAME true exit then
   s" link" STARTS? if ON-LINK true exit then
   s" unlink" STARTS? if ON-UNLINK true exit then
   s" +++ " STARTS? s" --- " STARTS? or if true exit then
   s" fallocate(" STARTS? if ONE @ FD-PATH FILE-OF 0 < s" the store reserved a named file" MUST true exit then
   s" the trace holds a call this test does not know" BAD ;
\ The next line of the trace, its thread's id taken off.
: NEXT-LINE ( -- )
   TRACE @ VEC:BYTES 10 TRACE-NEXT @ STR:SPLIT-NEXT s" the trace ends before its case" MUST
   TRACE-NEXT ! REST ! 1 LINE-N +!
   s" unfinished" HAS? 0= s" two threads' calls cross in the trace" MUST
   32 UPTO drop
   begin s"  " STARTS? while 1 SKIP repeat ;
\ What the program had in each file is what the disk now holds, so no write
\ went by unseen.
: SAME-FILES ( -- )
   NAMES @ VEC:COUNT 0 ?do
      i NAME# NAME-NOW @ {: file:n :}  AT$ i TEXT-OF IN-FILE {: path:str :}
      file 0 < if path FS:EXISTS? 0= s" a file stands that the trace removed" MUST else
         OUT @ 0 VEC:RESIZE path OUT @ FS:READ-FILE+ s" a file the trace made is absent" MUST
         OUT @ VEC:BYTES file FILE# FILE-NOW @ VEC:BYTES STR:= s" a file holds other bytes than the trace's writes" MUST
      then
   loop ;
: FOLLOWED ( n -- )
   dup ACKED ! BEGUN !  1 VERSION +! VERSION @ FURTHER-ROW !  0 QUIET? !
   begin NEXT-LINE CALL 0= until
   SAME-FILES ;

\ ---- the commits ----
\ The program runs twice: in the child, into a store; and in the test, for the
\ rows alone, before the case's part of the trace is followed.
: SAY ( str -- ) CHILD? @ 0<> if FD:STDOUT swap FD:WRITE-FULL else drop then ;
: SAY-STEP ( str -- ) {: what:str :}
   CHILD? @ 0= if exit then
   OUT @ 0 VEC:RESIZE what OUT @ VEC:APPEND VERSION @ FMT:INT$ OUT @ VEC:APPEND
   S\" \n" OUT @ VEC:APPEND OUT @ VEC:BYTES SAY ;
\ One commit between its two lines, its row begun as the last one's.
: STEP ( [ -- ] -- ) {: body :}
   VERSION @ {: from:n :} 1 VERSION +! VERSION @ from LIKE
   s" begin " SAY-STEP body execute s" ack " SAY-STEP ;
: WITH-STORE ( [ ^DB:session -- ] -- ) {: body :} STORE body DB:WITH-SESSION ;
: UPDATED ( [ -- ] -- ) {: body :}
   CHILD? @ 0= if body execute exit then
   1 WRITING? ! STORE [: body DB:UPDATE ;] DB:WITH-SESSION 0 WRITING? ! ;
: COMMITS ( [ -- ] -- ) {: body :} [: body UPDATED ;] STEP ;
\ A commit in a write already open.
: IN-WRITE ( [ -- ] -- ) {: body :}
   [: CHILD? @ 0= if body execute exit then
      1 WRITING? ! body DB:WITH-TRANSACTION 0 WRITING? ! ;] STEP ;
create RAW DB:HANDLE-BYTES allot
: CREATED ( -- )
   [: CHILD? @ 0= if exit then
      RAW [: AT$ STORE-IN DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;] STEP ;
: CASE-NAMED ( str -- ) {: name:str :} name STR:DATA CASE-AT name STR:LEN BYTE-COPY name STR:LEN CASE-U ! ;
: QUIETLY ( [ -- ] -- ) S\" quiet\n" SAY execute S\" loud\n" SAY ;
\ A case: its directory, its commits in the child, and in the test their
\ states.
: RUN-CASE ( str [ -- ] -- ) {: name:str body :}
   name CASE-NAMED  DIR$ name AT FS:JOIN-PATH AT-U !
   0 VERSION ! 0 STAMPS ! ROWS @ 0 VEC:RESIZE ROWS @ SLOTS VEC:RESIZE-N
   CHILD? @ 0<> if AT$ FS:MAKE-DIR AT$ OPENED-IN then
   body execute S\" end\n" SAY
   CHILD? @ 0= if FORGET 0 FOLLOWED then ;

: PLAIN-FROM ( n n -- ) {: from:n many:n :} many 0 do from i + PLAIN loop ;
: PAIR ( -- ) [: 20 PLAIN 0 300 BODY ;] IN-WRITE [: 21 PLAIN 1 PLAINS + GONE ;] IN-WRITE ;
: GROWTH ( -- )
   CREATED
   [: 10 3 PLAIN-FROM ;] COMMITS
   [: 0 80 PLAIN-FROM ;] COMMITS
   [: 40 PLAIN ;] COMMITS
   [: 0 100 BODY ;] COMMITS
   [: 1 9000 BODY 2 700 BODY 3 4085 BODY ;] COMMITS
   [: 5 GONE PLAINS GONE ;] COMMITS
   CHILD? @ 0<> if STORE [: ['] PAIR DB:WRITE ;] DB:WITH-SESSION else PAIR then ;

\ BULK-BUILD's next key and value: a plain key of every slot, in order.
variable BULK-SLOT
: NEXT-BULK ( -- n n )
   BULK-SLOT @ {: slot:n :} 1 BULK-SLOT +!
   0 NEXT-STAMP {: stamp:n :} stamp slot STAMP!  slot KEY-OF stamp ;
: BULK ( -- )
   0 BULK-SLOT !
   WRITING? @ 0<> if PLAINS ['] NEXT-BULK DB:BULK-BUILD else PLAINS 0 do NEXT-BULK 2drop loop then
   0 40 BODY 1 6000 BODY ;
: BULKS ( -- )
   CREATED ['] BULK COMMITS [: 50 PLAIN 2 10 BODY ;] COMMITS ;

\ The commit undone as by a cut that lost its root alone: the pages it wrote
\ stay behind the root.
TYPED-VARIABLE ROOT-WAS ^VEC:vector<u8>
: ROOT-KEPT ( -- )
   CHILD? @ 0= if exit then
   ROOT-WAS @ 0 VEC:RESIZE AT$ s" root" IN-FILE ROOT-WAS @ FS:READ-FILE+ s" the root is absent" MUST ;
: ROOT-BACK ( -- )
   VERSION @ dup 2 - LIKE
   CHILD? @ 0= if exit then
   AT$ s" root" IN-FILE ROOT-WAS @ VEC:BYTES FS:ATOMIC-WRITE-PRIVATE-SYNCED AT$ OPENED-IN ;
: LEFTOVERS ( -- )
   [: CREATED [: 0 90 PLAIN-FROM 0 5000 BODY ;] COMMITS
      ROOT-KEPT [: 30 PLAIN 60 PLAIN 0 12000 BODY 1 900 BODY ;] COMMITS
      ['] ROOT-BACK STEP ;] QUIETLY
   [: 31 PLAIN 0 9000 BODY ;] COMMITS
   [: 61 PLAIN ;] COMMITS ;

\ The store as one copied without its lock file, which the collector then makes
\ just before the pair it writes.
: UNLOCKED ( -- )
   CHILD? @ 0= if exit then
   AT$ s" root.native-lock" IN-FILE FS:REMOVE-FILE AT$ FS:SYNC-DIR ;
\ The collector's copy selected: the store must be of 1024 pages and mostly dead.
: COMPACTED ( -- )
   CHILD? @ 0= if exit then
   STORE GC-ATTEMPT drop
   AT$ s" root" IN-FILE FS:FILE-SIZE 32 = s" the collector selected no copy" MUST ;
: SWITCH ( -- )
   [: CREATED [: 0 40 PLAIN-FROM 0 700 BODY 1 600000 BODY ;] COMMITS
      [: PLAINS 1+ GONE ;] COMMITS UNLOCKED ;] QUIETLY
   ['] COMPACTED STEP
   [: 7 PLAIN 2 5000 BODY ;] COMMITS ;
\ The case with no store. Its second step writes through the descriptor opened
\ as beside, a name gone by then.
TYPED-VARIABLE BESIDE fd
: SYNC-IN ( -- ) AT$ FS:SYNC-DIR ;
: LINKED-TO ( str str -- ) {: old:str new:str :}
   AT$ old LINK-AT FS:JOIN-PATH LINK-AT swap >str AT$ new IN-FILE FS:MAKE-LINK ;
: TAGGED ( -- )
   CHILD? @ 0= if exit then
   AT$ s" beside" IN-FILE 384 FS:CREATE-NEW dup BESIDE !  1 TAG$ FD:WRITE-FULL  BESIDE @ FD:SYNC
   s" beside" s" tagged" LINKED-TO  AT$ s" beside" IN-FILE FS:REMOVE-FILE SYNC-IN ;
: RETAGGED ( -- )
   CHILD? @ 0= if exit then
   s" tagged" s" second" LINKED-TO
   BESIDE @ FD>N 2 TAG$ 0 BLOCK STR:SLICE 0 OS-FILE:PWRITE BLOCK = s" a write fell short" MUST  BESIDE @ FD:SYNC  SYNC-IN ;
: LINKED ( -- ) ['] TAGGED STEP ['] RETAGGED STEP ;
: CASES ( -- )
   0 STORE? ! s" linked" ['] LINKED RUN-CASE 1 STORE? !
   s" growth" ['] GROWTH RUN-CASE
   s" bulk" ['] BULKS RUN-CASE
   s" leftovers" ['] LEFTOVERS RUN-CASE
   s" switch" ['] SWITCH RUN-CASE ;

\ The commits after a recovery, on whatever the first cut left.
: SECOND-COMMITS ( -- )
   [: 3 PLAIN 97 PLAIN BODIES 1- 5000 BODY ;] COMMITS
   [: 3 GONE BODIES 2 - 700 BODY ;] COMMITS ;
\ A file of the kept state, on the disk before the second child began.
: KEPT-FILE ( str str -- ) {: name:str dir:str :}
   NEW-FILE {: file:n :} file FILE# {: f:^file :}
   dir name IN-FILE f FILE-DISK @ FS:READ-FILE+ s" a kept state's file is absent" MUST
   f FILE-DISK @ VEC:BYTES f FILE-NOW @ VEC:APPEND
   name NAMED NAME# {: e:^name :} file e NAME-DISK !  file e NAME-NOW ! ;
: KEPT-FILES ( str -- ) {: dir:str :} FORGET dir [: dir KEPT-FILE ;] FS-LIST:EACH ;
\ Row 1 is what the kept state shows; its stamps are none the commits draw.
: HELD-ROW ( n -- ) {: nth:n :}
   1 0 LIKE  CHILD? @ 0<> if exit then
   SLOTS 0 do HELD-ROWS @ nth SLOTS * i + VEC:AT @ 1 i CELL-OF ! loop ;
: AT! ( str -- ) {: path:str :} path STR:DATA AT path STR:LEN BYTE-COPY path STR:LEN AT-U ! ;
: SECOND ( n -- ) {: nth:n :}
   s" again-" nth KEPT-DIR AT!
   AT$ FS:BASENAME CASE-NAMED
   ROWS @ 0 VEC:RESIZE ROWS @ SLOTS VEC:RESIZE-N  nth HELD-ROW
   1 VERSION ! 1000 STAMPS !
   CHILD? @ 0<> if AT$ OPENED-IN then
   SECOND-COMMITS S\" end\n" SAY
   CHILD? @ 0= if s" was-" nth KEPT-DIR KEPT-FILES 1 FOLLOWED then ;
: SECOND-CASES ( n -- ) 0 ?do i SECOND loop ;

\ ---- the run ----
: VECTORS ( -- )
   CELLS-NEW ROWS ! CELLS-NEW HELD-ROWS ! BYTES-NEW TEXT ! BYTES-NEW POOL ! BYTES-NEW OUT ! CELLS-NEW SHOWN-PARTS !
   BYTES-NEW TRACE ! BYTES-NEW ONE ! BYTES-NEW TWO ! BYTES-NEW ROOT-WAS !
   HEAP:ALLOCATOR 0 [type] file VEC:NEW FILES !  HEAP:ALLOCATOR 0 [type] name VEC:NEW NAMES !
   HEAP:ALLOCATOR 0 [type] part VEC:NEW PARTS !  HEAP:ALLOCATOR 0 [type] part VEC:NEW SAID !
   HEAP:ALLOCATOR 0 [type] change VEC:NEW CHANGES ! ;
: DIR! ( str -- ) {: path:str :} path STR:DATA DIR path STR:LEN BYTE-COPY path STR:LEN DIR-U ! ;
: MEMORY$ ( -- str ) s" /dev/shm" FS:EXISTS? if s" /dev/shm" else DIR$ then ;
\ strace names a descriptor's file by its true path.
: SETUP ( -- )
   s" hb-db-crash" FS:MKTEMP-DIR SOURCE-ROOT:CANONICAL drop DIR!
   MEMORY$ s" hb-db-crash" FS:MKTEMP-DIR-IN {: made:str :}
   made STR:DATA STATE-AT made STR:LEN BYTE-COPY made STR:LEN STATE-U !
   DIR$ s" trace" TRACE-AT FS:JOIN-PATH TRACE-U !
   DIR$ s" errors" ERR-AT FS:JOIN-PATH ERR-U ! ;
: STRACE? ( -- bool )
   s" strace" STRACE-AT FIND-EXECUTABLE MATCH option
      none OF false ENDOF
      some OF STRACE-U ! true ENDOF
   ;MATCH ;
\ Every call that can change a file or a directory or sync one.
: CHANGING$ ( -- str )
   s" trace=openat,open,creat,write,pwrite64,writev,pwritev,pwritev2,ftruncate,truncate,fallocate,copy_file_range,sendfile,splice,fsync,fdatasync,sync_file_range,syncfs,sync,msync,rename,renameat,renameat2,unlink,unlinkat,link,linkat,symlinkat" ;
: TRACED ( str -- PROCESS:request ) {: verb:str :}
   STRACE$ PROCESS:NEW s" -f" PROCESS:ARG s" -qq" PROCESS:ARG s" -y" PROCESS:ARG s" -xx" PROCESS:ARG
   s" -s" PROCESS:ARG s" 16777216" PROCESS:ARG s" -e" PROCESS:ARG CHANGING$ PROCESS:ARG
   s" -o" PROCESS:ARG TRACE$ PROCESS:ARG
   PROCESS:OWN-PATH PROCESS:ARG s" --load" PROCESS:ARG SELF$ PROCESS:ARG s" --" PROCESS:ARG
   verb PROCESS:ARG DIR$ PROCESS:ARG SECONDS @ FMT:INT$ PROCESS:ARG ;
\ The child acting verb, its trace read; its lines are read from there alone.
: CHILD-RUN ( str -- ) {: verb:str :}
   ERR$ FS:EXISTS? if ERR$ FS:REMOVE-FILE then
   ERR$ 384 FS:CREATE-NEW {: err:fd :}
   verb TRACED FD:STDOUT err PROCESS:FD FD:STDERR err PROCESS:FD
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N {: rc:n :}
   err FD>N OS-FILE:CLOSE
   rc 0<> if OUT @ 0 VEC:RESIZE ERR$ OUT @ FS:READ-FILE+ drop OUT @ VEC:BYTES type s" the child failed" BAD then
   0 TRACE-NEXT ! 0 LINE-N ! TRACE @ 0 VEC:RESIZE
   TRACE$ TRACE @ FS:READ-FILE+ s" strace wrote no trace" MUST ;
: LIMITS ( bool -- )
   if 11 FEW ! 1000000 PLACES ! 200 DRAWS !
   else 6 FEW ! 6 PLACES ! 12 DRAWS ! then ;
variable FIRSTS       \ the states opened before the second cuts
: COUNTS. ( -- )
   s" states " OPENED @ LYINGS @ + SAY-N s"  (" type
   KINDS 0 do i 0<> if s" , " type then i KIND$ type s"  " COUNTS i cells + @ SAY-N loop
   s" ); with no store yet " ABSENT @ SAY-N
   s" ; second cuts of " SECONDS @ SAY-N s"  stores " type OPENED @ FIRSTS @ - FMT:.INT
   s" ; synced blocks lost " LYINGS @ SAY-N s" , called damage " REFUSED @ SAY-N cr ;
: TEST ( -- )
   STRACE? s" strace is not on PATH: the calls of a commit are read by it" MUST
   SETUP PROP:DEFAULT-SEED 1 PROP:RUN-RESET
   [: s" run" CHILD-RUN CASES OPENED @ FIRSTS !
      1 SECOND? ! s" again" CHILD-RUN SECONDS @ SECOND-CASES COUNTS. FAULTS @ 0= s" a power cut can leave a store that is not right" MUST ;]
   [: s" " OPENED-IN DIR$ FS:REMOVE-TREE
      STATE$ FS:EXISTS? if STATE$ FS:REMOVE-TREE then ;] finally ;
: CHILD ( -- )
   1 CHILD? ! 1 SCRIPT-ARGV$ DIR!
   0 SCRIPT-ARGV$ s" run" STR:= if CASES else 2 SCRIPT-ARGV$ DIGITS SECOND-CASES then ;
: LONG? ( -- bool ) SCRIPT-ARGC 0 > if 0 SCRIPT-ARGV$ s" long" STR:= else false then ;
: SAID-WHY ( [ -- ] -- )
   catch {: code:n :} code -1 = if s" db-crash-test: " type WHY @ type cr then
   code 0<> if code throw then ;
: MAIN ( -- )
   HB-TARGET-LINUX? 0= if exit then
   VECTORS -1 MISSING !
   SCRIPT-ARGC 1 > if ['] CHILD SAID-WHY exit then
   LONG? LIMITS ['] TEST SAID-WHY ;
MAIN
;package
