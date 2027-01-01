\ compile-reads.f - what a compile reads besides its source: the roots it looked
\ up and what they resolved to, the environment variables and named roots it
\ read, the dictionary and family names it looked up and the files it read.
\ A recording is one mapping of reads. Each read is three cells (kind, first
\ length, second length), the first bytes, the second bytes, then zero bytes to
\ the next cell boundary: ROOT-READ holds an absolute spelling and its canonical
\ directory, ENV-READ a name and its value, ENV-ABSENT a name and no bytes,
\ FILE-READ a path and the three cells of its file's STAMP, FILE-LREAD a path
\ and the three cells of its LSTAMP, CALL-READ
\ the index of a record the require check judged and the count of requires made
\ by then, each a cell, NAMED-READ a root's name and the directory `--root` gave
\ it, NAMED-ABSENT a name no `--root` gave and no bytes, ENGINE-READ the engine
\ root a compile looked up and no bytes. A hash of each read indexes a
\ recording, so a repeated read is found without a scan. Dictionary and
\ family probes are pairs of the folded-name hash and transient wordlist;
\ the linker resolves the stable wordlist and deduplicates keys at a part boundary.
\ FILE+, LFILE+, ENV+, NAMED+ and MISS, which a library calls at a read, leave
\ the stack as they found it, so a program that records nothing may skip the
\ call; each stays a call, never copied into its caller, so there is a call
\ to skip.
package COMPILE-READS
public

1 constant ROOT-READ
2 constant ENV-READ
3 constant ENV-ABSENT
5 constant FILE-READ
6 constant FILE-LREAD
8 constant CALL-READ
9 constant NAMED-READ
10 constant NAMED-ABSENT
11 constant ENGINE-READ

private

$1000 constant ROOM-MIN                    \ a first mapping's bytes
$200 constant SLOTS-MIN                    \ a first index's slots; a power of 2

\ The process's record, by SRCLOC:READS-CELL (hb's in a build): a recording
\ and its index. Only main writes it; other threads MISS.
0 constant REC-STATE
CELL constant REC-MAP
2 cells constant REC-CAP
3 cells constant REC-USED
4 cells constant REC-IDX
5 cells constant REC-SLOTS
6 cells constant REC-FILLED
12 cells constant REC-BYTES
0 constant ST-OFF
1 constant ST-RECORDING
2 constant ST-MISSED
create READS-REC REC-BYTES SCRATCH-ALLOT   \ a saved program starts with it empty
EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell!
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
SRCLOC:READS-CELL RESERVED-PTR-U8-CELL READS-CELL
SRCLOC:PROBES-CELL RESERVED-PTR-U8-CELL PROBES-CELL
READS-REC PROBES-CELL ptr-cell!
READS-REC READS-CELL ptr-cell!             \ a build's store goes to its image
CAST: REC-CELLS ( ^u8 -- ^^u8 )
: REC ( -- ^u8 ) READS-CELL @ ;
: STATUS ( -- ^n ) REC REC-STATE + CELL-VIEW ;
: MAP ( -- ^^u8 ) REC REC-CELLS REC-MAP CELL / ptr-field ;
: CAP ( -- ^n ) REC REC-CAP + CELL-VIEW ;
: USED ( -- ^n ) REC REC-USED + CELL-VIEW ;
: IDX ( -- ^^u8 ) REC REC-CELLS REC-IDX CELL / ptr-field ;
: SLOTS ( -- ^n ) REC REC-SLOTS + CELL-VIEW ;
: FILLED ( -- ^n ) REC REC-FILLED + CELL-VIEW ;
: PROBE-MAP ( -- ^^u8 ) PROBES-CELL @ REC-CELLS SRCLOC:READS-PROBE-MAP CELL / ptr-field ;
: PROBE-CAP ( -- ^n ) PROBES-CELL @ SRCLOC:READS-PROBE-CAP + CELL-VIEW ;
: PROBE-N ( -- ^n ) PROBES-CELL @ SRCLOC:READS-PROBE-N + CELL-VIEW ;
: PROBE-XT ( -- ^n ) PROBES-CELL @ SRCLOC:READS-PROBE-XT + CELL-VIEW ;
: SUSPENDED ( -- ^n ) PROBES-CELL @ SRCLOC:READS-PROBE-SUSPENDED + CELL-VIEW ;
: NATIVE? ( -- bool ) PROBES-CELL @ PTR>N 0<> ;

: SAVED ( -- n ^u8 n n ^u8 n n ^u8 n n n )
   STATUS @ MAP @ CAP @ USED @ IDX @ SLOTS @ FILLED @
   NATIVE? if PROBE-MAP @ PROBE-CAP @ PROBE-N @ SUSPENDED @
   else MAP @ 0 0 0 then ;

: RESTORE ( n ^u8 n n ^u8 n n ^u8 n n n -- )
   NATIVE? if SUSPENDED ! PROBE-N ! PROBE-CAP ! PROBE-MAP !
   else 2drop 2drop then
   FILLED ! SLOTS ! IDX ! USED ! CAP ! MAP ! STATUS ! ;

: UNMAP ( ^u8 n -- ) {: a:^ u:n :}
   u 0= if exit then
   a u munmap 0 < if s" compile reads: cannot release a recording" EXIT-STATUS:IOERR die then ;

\ MAP and IDX are read only below CAP and SLOTS, so their bases stay unread.
: EMPTY ( -- )
   0 CAP !  0 USED !  0 SLOTS !  0 FILLED !
   NATIVE? if 0 PROBE-CAP ! 0 PROBE-N ! 0 SUSPENDED ! then ;

: RELEASE ( -- )
   MAP @ CAP @ UNMAP  IDX @ SLOTS @ cells UNMAP
   NATIVE? if PROBE-MAP @ PROBE-CAP @ UNMAP then  EMPTY ;

: PAD ( n -- n ) CELL 1- + CELL / CELL * ;
: AT ( n -- ^u8 ) MAP @ + ;
: CELL@ ( n -- n ) AT CELL-VIEW @ ;

\ This file's own stat buffer, main thread only: FILE+ and LFILE+ MISS on any
\ other, and STAMP and LSTAMP run under a load or a link.
create STAT-BUF FS-ABI:STAT-BYTES SCRATCH-ALLOT

: STAT-CELL@ ( n -- n ) STAT-BUF + CELL-VIEW @ ;

: STAT-TYPE ( -- n )
   STAT-BUF FS-ABI:STAT-MODE-OFF + {: m:^ :}
   m c@  m 1 + c@ 256 * or  FS-ABI:S-IFMT and ;

create STAMP-BUF 3 cells SCRATCH-ALLOT   \ STAMP+'s second bytes
create CALL-BUF 2 cells SCRATCH-ALLOT    \ CALL+'s first, then second bytes

\ The bytes from the start of the read at off to the start of the next.
: SPAN ( n -- n ) {: off:n :}
   off CELL + CELL@ off 2 cells + CELL@ + PAD 3 cells + ;

: SAME? ( n n str str -- bool )
   {: off:n kind:n as:str bs:str :}
   as STR:LEN bs STR:LEN {: u:n v:n :}
   off CELL@ kind =  off CELL + CELL@ u = and  off 2 cells + CELL@ v = and if
      off 3 cells + AT u >str as STR:=
      off 3 cells + u + AT v >str bs STR:= and exit
   then
   0 0= 0= ;

: HASH ( n str str -- n )
   {: kind:n as:str bs:str :}
   FNV:BASIS kind FNV:STEP  as FNV:BYTES  bs FNV:BYTES ;

: HASH-AT ( n -- n )
   {: off:n :}
   off CELL + CELL@ {: u:n :}
   off CELL@  off 3 cells + AT u >str
   off 3 cells + u + AT  off 2 cells + CELL@ >str HASH ;

\ Slot i of the index holds a read's offset plus 1, or 0 when empty.
: SLOT ( n -- ^n ) cells IDX @ + CELL-VIEW ;
: HOME ( n -- n ) SLOTS @ 1- and ;
: NEXT ( n -- n ) 1+ HOME ;

: VACANT ( n -- n )
   HOME begin dup SLOT @ 0= 0= while NEXT repeat ;

: STOP? ( n n str str -- bool )
   {: i:n kind:n as:str bs:str :}
   i SLOT @ {: s:n :}
   s 0= if 0 0= exit then
   s 1- kind as bs SAME? ;

\ The slot holding this read, else the empty slot it would take.
: PROBE ( n str str -- n )
   {: kind:n as:str bs:str :}
   kind as bs HASH HOME
   begin dup kind as bs STOP? 0= while NEXT repeat ;

: INSERT ( n -- )
   {: off:n :}
   off 1+  off HASH-AT VACANT SLOT ! ;

\ A failed map marks the recording missed and throws E-MEM-MAP carrying its
\ record.
: FRESH ( n str -- ^u8 )
   {: bytes:n m:str :}
   bytes map-anon 0= 0= if
      ST-MISSED STATUS !
      drop bytes m REJECTION:MAP-PASS
   then ;

\ APPEND grows the index before a read would fill over half its slots, so
\ VACANT and PROBE always reach an empty slot.
: GROW ( -- )
   SLOTS @ 2 * SLOTS-MIN max {: want:n :}
   want cells s" an index of a compile's reads" FRESH
   {: fresh:^ :}
   IDX @ SLOTS @ cells UNMAP
   fresh IDX !  want SLOTS !
   0 begin dup USED @ < while dup INSERT dup SPAN + repeat drop ;

: ROOM ( n -- ) {: need:n :}
   need CAP @ <= if exit then
   CAP @ 2 * need max ROOM-MIN max {: cap:n :}
   cap s" a recording of a compile's reads" FRESH
   {: fresh:^ :}
   MAP @ fresh USED @ >span ARENA-COPY
   MAP @ CAP @ UNMAP
   fresh MAP !
   cap CAP ! ;

\ Native probes write pairs of folded-name hash and wid into this mapping. Its
\ capacity grows only at the boundary; the native writer calls this word when full.
: PROBE-ROOM ( -- )
   PROBE-CAP @ 2 * ROOM-MIN max {: cap:n :}
   cap s" dictionary probes of a compile" FRESH {: fresh:^ :}
   PROBE-MAP @ fresh PROBE-N @ >span ARENA-COPY
   PROBE-MAP @ PROBE-CAP @ UNMAP
   fresh PROBE-MAP !  cap PROBE-CAP ! ;

CAST: XT>N ( [ -- ] -- n )

: OFF-MAIN? ( -- bool ) data-base TASK-TCB-CELL + @ 0= 0= ;

public

\ Marks a recording incomplete: a read on a thread whose DATA holds a TCB (a
\ task's or a callback's), one whose path it cannot name, a process start, or a
\ load made with a directory SOURCE-ROOT:PUSHPATH saved.
: MISS ( -- )
   STATUS @ ST-RECORDING = if
      ST-RECORDING ST-MISSED STATUS atomic-cas drop then ; keep-call

: MISSED? ( -- bool ) STATUS @ ST-MISSED = ;

private

\ A read of kind with first bytes as and second bytes bs.
: APPEND ( n str str -- )
   {: kind:n as:str bs:str :}
   as STR:LEN bs STR:LEN {: u:n v:n :}
   OFF-MAIN? if MISS exit then
   STATUS @ ST-OFF = if exit then
   FILLED @ 1+ 2 * SLOTS @ > if GROW then
   kind as bs PROBE {: place:n :}
   place SLOT @ 0= 0= if exit then
   USED @ {: off:n :}
   u v + PAD 3 cells + {: size:n :}
   off size + ROOM
   kind off AT CELL-VIEW !
   u off CELL + AT CELL-VIEW !
   v off 2 cells + AT CELL-VIEW !
   as STR:DATA off 3 cells + AT u >span ARENA-COPY
   bs STR:DATA off 3 cells + u + AT v >span ARENA-COPY
   size 3 cells - u v + ?do 0 off 3 cells + i + AT c! loop
   off size + USED !
   off 1+ place SLOT !  FILLED @ 1+ FILLED ! ;

\ Runs q with the record swapped for a fresh one in state st.
\ The saved record stays in locals: a file q loads counts the stack's cells as
\ its own residue (E-EVAL-RESIDUE).
: SCOPE ( n [ -- ] -- )
   {: st:n q :}
   SAVED
   {: old-st:n old-map:^ old-cap:n old-used:n
      old-idx:^ old-slots:n old-filled:n old-probes:^ old-probe-cap:n old-probe-n:n old-suspended:n :}
   st STATUS !  EMPTY
   NATIVE? if ['] PROBE-ROOM XT>N PROBE-XT ! then
   q catch {: rc:n :}
   RELEASE
   old-st old-map old-cap old-used
   old-idx old-slots old-filled old-probes old-probe-cap old-probe-n old-suspended RESTORE
   rc 0= 0= if rc throw then ;

public

\ Runs q with a fresh, empty, active recording; recordings nest, and an inner
\ one's reads are not the outer one's.
: RECORD ( [ -- ] -- ) {: q :} ST-RECORDING q SCOPE ;

\ Runs q with no recording active.
: UNRECORDED ( [ -- ] -- ) {: q :} ST-OFF q SCOPE ;

\ A checked piece already accounted for the names in its persisted facts.
\ Reading those facts into a cache does not observe a new dependency.
: REPLAYING ( [ -- ] -- ) {: q :}
   NATIVE? 0= OFF-MAIN? or STATUS @ ST-RECORDING <> or if q execute exit then
   1 SUSPENDED +!
   q [: -1 SUSPENDED +! ;] finally ;

\ The active recording's bytes, valid until its next append or its end.
: READS$ ( -- str )
   STATUS @ ST-OFF = if s" " exit then
   MAP @ USED @ >str ;

\ The observed dictionary probes, each two cells (folded-name hash, wordlist).
: PROBES$ ( -- str )
   NATIVE? 0= STATUS @ ST-OFF = or if s" " exit then
   PROBE-MAP @ PROBE-N @ >str ;

\ A root's absolute spelling and its canonical directory.
: ROOT+ ( str str -- ) {: as:str bs:str :}
   ROOT-READ as bs APPEND ;

\ An environment variable's name, value and whether it is set.
: ENV+ ( str str bool -- str str bool )
   {: as:str bs:str set:bool :}
   set if
      ENV-READ as bs APPEND
   else
      ENV-ABSENT as s" " APPEND
   then  as bs set ;

\ A named root's name, its directory and whether `--root` gave it.
: NAMED+ ( str str bool -- str str bool )
   {: as:str bs:str set:bool :}
   set if
      NAMED-READ as bs APPEND
   else
      NAMED-ABSENT as s" " APPEND
   then  as bs set ;

\ The engine root, as a compile looked it up.
: ENGINE+ ( str -- ) {: s:str :}
   ENGINE-READ s s STR:DATA 0 >str APPEND ;

\ Folded spelling, identical to the native dictionary's hash.
: NAME-HASH ( n str -- n )
   {: h:n s:str :}
   h s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c 65 >= c 90 <= and if c 32 + else c then FNV:STEP
   loop ;

private

: OBSERVING? ( -- bool )
   OFF-MAIN? if MISS false exit then
   STATUS @ ST-RECORDING =
   NATIVE? if SUSPENDED @ 0= and then ;

\ Older hosts build one new engine using their existing recording format.
\ The new engine itself never uses these name records.
create LEGACY-WID CELL SCRATCH-ALLOT
: LEGACY-NAME+ ( str n -- ) {: s:str wid:n :}
   wid LEGACY-WID CELL-VIEW !
   7 s LEGACY-WID CELL >str APPEND ;

: LEGACY-PAIR+ ( str str n -- ) {: p:str s:str wid:n :}
   p STR:LEN 0= if s wid LEGACY-NAME+ exit then
   p STR:LEN s STR:LEN + 1 + {: len:n :}
   len s" canonical name for the bootstrap host" FRESH {: dst:^ :}
   p STR:DATA dst p STR:LEN >span ARENA-COPY
   58 dst p STR:LEN + c!
   s STR:DATA dst p STR:LEN + 1 + s STR:LEN >span ARENA-COPY
   [: dst len >str wid LEGACY-NAME+ ;] [: dst len UNMAP ;] finally ;

: HASHED+ ( n n -- )
   {: h:n wid:n :}
   PROBE-N @ PROBE-CAP @ >= if PROBE-ROOM then
   PROBE-MAP @ PROBE-N @ + {: at:^ :}
   h at CELL-VIEW !  wid at CELL + CELL-VIEW !
   2 cells PROBE-N +! ;

public

\ A nonnative resolver's observed name, or a binding supplied without lookup.
: NAME+ ( str n -- ) {: s:str wid:n :}
   OBSERVING? if
      NATIVE? if FNV:BASIS s NAME-HASH wid HASHED+ else s wid LEGACY-NAME+ then
   then ;

\ An observed family or qualified name without building a temporary string.
: PAIR+ ( str str n -- ) {: p:str s:str wid:n :}
   OBSERVING? if
      NATIVE? 0= if p s wid LEGACY-PAIR+ exit then
      FNV:BASIS p NAME-HASH
      p STR:LEN 0<> if 58 FNV:STEP then
      s NAME-HASH wid HASHED+
   then ;

\ The record at dictionary index idx, which the require check judged after
\ asks requires were made; both cells little-endian.
: CALL+ ( n n -- ) {: idx:n asks:n :}
   OFF-MAIN? if MISS exit then
   STATUS @ ST-OFF = if exit then
   idx CALL-BUF CELL-VIEW !  asks CALL-BUF CELL + CELL-VIEW !
   CALL-READ CALL-BUF CELL >str  CALL-BUF CELL + CELL >str APPEND ;

private

EXPORT CHECKER-RESOLVE:bare-search-wl
EXPORT CHECKER-RESOLVE:bare-scope-find
EXPORT CHECKER-RESOLVE:bare-tok-imm?

global

\ The name's code cell in wordlist wid, or 0; a dependency of the part that asks.
: search-wl ( str n -- n ) {: s:str wid:n :}
   s wid bare-search-wl ;

\ The search order's binding of the name, a dependency as the part's text is.
: scope-find ( str -- nullable<n> nullable<n> nullable<n> n ) {: s:str :}
   s bare-scope-find ;

\ The name's immediate flag (2) or 0, a dependency as scope-find's name is.
: tok-imm? ( str -- n ) {: s:str :}
   s bare-tok-imm? ;

private

\ The stamp of the stat whose return code is rc, which filled STAT-BUF.
: STAT-STAMP ( n -- n n n ) {: rc:n :}
   rc 0 < if 0 0 -1 exit then
   FS-ABI:STAT-CTIME-SEC-OFF STAT-CELL@
   FS-ABI:STAT-CTIME-NS-OFF STAT-CELL@  STAT-TYPE 32 lshift or
   FS-ABI:STAT-SIZE-OFF STAT-CELL@ ;

public

\ The file at the NUL-terminated path: its change time seconds, its type (mode
\ and S_IFMT) shifted 32 bits over its change time nanoseconds, and its size; 0 0
\ -1 when it is missing. A directory's change time moves when an entry is added,
\ removed or renamed.
: STAMP ( ^u8 -- n n n ) STAT-BUF stat64 STAT-STAMP ;

\ STAMP of the path itself, a symlink's own and never its target's.
: LSTAMP ( ^u8 -- n n n ) STAT-BUF lstat64 STAT-STAMP ;

\ Whether a STAMP or LSTAMP still holding means the file reads the same: true for
\ a missing file, a regular file, a directory or a symlink, whose change time
\ moves with what a read answers; false for any other kind (a FIFO, a device).
: STABLE? ( n n n -- bool )
   drop nip 32 rshift {: t:n :}
   t 0=  t FS-ABI:S-IFREG = or  t FS-ABI:S-IFDIR = or  t FS-ABI:S-IFLNK = or ;

private

: STAMP+ ( n str n n n -- )
   {: kind:n s:str sec:n ns:n size:n :}
   sec STAMP-BUF CELL-VIEW !
   ns STAMP-BUF CELL + CELL-VIEW !
   size STAMP-BUF 2 cells + CELL-VIEW !
   kind s STAMP-BUF 3 cells >str APPEND ;

public

\ The NUL-terminated path a word reads, recorded up to its NUL with its STAMP
\ while a recording is active; on a thread other than main, MISS.
: FILE+ ( ^u8 -- ^u8 ) {: z:^ :}
   OFF-MAIN? if MISS z exit then
   STATUS @ ST-OFF = if z exit then
   FILE-READ z dup ZLEN >str
   z STAT-BUF stat64 STAT-STAMP STAMP+  z ;

\ FILE+ of a path a word reads without following a symlink at its end, which
\ LSTAMP stats.
: LFILE+ ( ^u8 -- ^u8 ) {: z:^ :}
   OFF-MAIN? if MISS z exit then
   STATUS @ ST-OFF = if z exit then
   FILE-LREAD z dup ZLEN >str
   z STAT-BUF lstat64 STAT-STAMP STAMP+  z ;

;package
