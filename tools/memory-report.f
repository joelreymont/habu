\ memory-report.f - prints the memory profile `hb --memory-profile FILE` wrote,
\ laid out as src/habu/memory-profiler.f's header says.
\ Run: hb --load tools/memory-report.f -- FILE
\ It prints whether the program ended or was killed, then, for the peak
\ snapshot and the last, Rss, VmHWM, the live asked bytes and events, the
\ containers that tile Rss, and the resident bytes of recorded memory by the
\ word that allocated it, each with its callers, largest first; then the
\ asked bytes live at the last event by allocating word. A word's row is the
\ root's child of a node's chain. A frame's bytes are those of the chains
\ through it: its own, where a chain ends, and each caller's; it divides them
\ when two of these hold some, as a generic grower does. A frame is the
\ library's when its word's source is below src/lib/ or none, as a kernel
\ primitive's such as `finally`, which only runs what its caller gave it: the
\ .map beside the running engine, read only when its image hash is the
\ engine's, gives the source of a word of the image, the profile a loaded
\ word's; with no such .map, which the report says, none is.
\ The frames out to a word's outermost frame of the same word, such as a
\ quotation's definer, are the word's own: a row's caller is the first frame
\ out from that one that neither divides them nor is the library's, passing
\ over those that do or are, and the library's frames it passes follow it,
\ outermost first, after `via`; a chain whose every frame is passed over names
\ its node's. It rejects, before printing, a file another engine wrote, one whose
\ snapshot's containers do not sum to its Rss, and one whose records do not
\ hold together: every read is checked against the used bytes, and a node's
\ parent comes before it.
require src/core/exit-status.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/sort.f
require src/lib/string.f
require src/lib/engine-id.f
require tools/image-names.f

package MEMORY-REPORT
private

CAST: >CELL ( n -- ^n )
CAST: >BYTES ( n -- ^u8 )
: >N ( ^u8 -- n ) NULL-PTR - ;

\ The file's header and records, as the profiler writes them.
$3246504D454D4248 constant MAGIC   \ "HBMEMPF2"
8  constant H-USED
16 constant H-ENDED
24 constant H-EVENTS
32 constant H-STAMP-LEN
40 constant H-STAMP
64 constant STAMP-CAP
104 constant H-LIVE
112 constant H-LAST
120 constant H-PEAK
160 constant H-BYTES
1  constant T-NODE
2  constant T-WORD
3  constant T-SNAP
32 constant NODE-BYTES
8  constant N-PARENT
16 constant N-WORD
24 constant N-LIVE
8  constant W-LEN
16 constant W-START
24 constant W-FILE-LEN
32 constant W-NAME
7  constant S-HEAD      \ a snapshot's head cells; S-CONS and S-NODES count
5  constant S-CONS
6  constant S-NODES
10 constant K-WORD
13 constant K-SHARED

variable BUF      \ the file's used bytes
variable USED
variable ROWS     \ (leaf, caller, via, bytes) rows, NROW of them
variable NROW
variable WROWS    \ (leaf, bytes) rows, NWROW of them
variable NWROW
variable ORDER    \ indices or offsets being sorted
variable NORDER
variable CALLERS  \ a word's caller rows being sorted
variable NCALLER
variable TOTALS   \ by node: the bytes of the chains through it
variable PARTS    \ by node: its own bytes and its callers that hold some, counted
variable NSLOT    \ the cells of each
variable KB       \ nonzero: amounts print in kB
variable SUM      \ a snapshot's containers' bytes
variable WORD-SUM \ its K-WORD containers' bytes
variable S-END    \ the end of the snapshot's payload
variable LIBS     \ by word record: 1 the library's, 2 not, 0 not yet known
variable MAP-OK   \ nonzero: the engine's .map is read
variable BASE     \ where the .map's code offsets count from

: PATH$ ( -- str ) 0 SCRIPT-ARGV$ ;

\ ---- rejections --------------------------------------------------------------

\ Opens a rejection of the file; its message follows.
: REJECT ( str -- ) {: msg:str :}
   s" E-MEMORY-REPORT" REJECTION:OPEN  msg REJECTION:EMIT-STR
   s" file" REJECTION:NOTE  PATH$ REJECTION:EMIT-STR ;

: NOTE-N ( str n -- ) {: key:str v:n :}
   key REJECTION:NOTE  v FMT:INT$ REJECTION:EMIT-STR ;

\ Ends the rejection with its help and status rc.
: STOP ( str n -- ) {: help:str rc:n :}
   REJECTION:HELP  help REJECTION:EMIT-STR  rc REJECTION:END ;

\ The record at byte at is not what was expected there.
: DAMAGED ( n str -- ) {: at:n what:str :}
   s" the memory profile's records do not hold together" REJECT
   s" at byte" at NOTE-N
   s" expected" REJECTION:NOTE  what REJECTION:EMIT-STR
   s" only `hb --memory-profile FILE` writes the file: run the program under it again"
   EXIT-STATUS:DATAERR STOP ;

\ ---- reading the file ---------------------------------------------------------

: AT ( n -- n ) {: off:n :}
   off 0<  off 8 + USED @ >  or if off s" a cell within the used bytes" DAMAGED then
   BUF @ off + >CELL @ ;

: BYTES ( n n -- str ) {: off:n len:n :} BUF @ off + >BYTES len >str ;

\ The first len bytes of the file read into BUF.
: READ ( n -- ) {: len:n :}
   len MEM-ALLOC-PTR >N BUF !  len USED !
   PATH$ 0 BUF @ >BYTES len FS:READ-AT ;

: MISSING ( -- )
   s" no memory profile is there" REJECT
   s" give the FILE `hb --memory-profile FILE` wrote"
   EXIT-STATUS:NOINPUT STOP ;

: NOT-PROFILE ( str -- ) {: why:str :}
   s" the file is not a memory profile" REJECT
   s" found" REJECTION:NOTE  why REJECTION:EMIT-STR
   s" give the FILE `hb --memory-profile FILE` wrote"
   EXIT-STATUS:DATAERR STOP ;

\ The header read, then the used bytes the header gives.
: LOAD ( -- )
   PATH$ FS:FILE? 0= if MISSING then
   PATH$ FS:FILE-SIZE {: size:n :}
   size H-BYTES < if s" fewer bytes than a profile's header" NOT-PROFILE then
   H-BYTES READ
   0 AT MAGIC <> if s" another file's first eight bytes" NOT-PROFILE then
   H-USED AT {: used:n :}
   used H-BYTES <  used size > or if H-USED s" a used count within the file" DAMAGED then
   used READ ;

\ The running engine's stamp, cut as the profiler cuts it.
: OUR-STAMP ( -- str )
   ENGINE-ID:KEY$ {: key:str :}
   key STR:DATA  key STR:LEN STAMP-CAP min  >str ;

: ENGINE ( -- )
   H-STAMP-LEN AT {: len:n :}
   len 0<  len STAMP-CAP > or if H-STAMP-LEN s" a stamp of at most 64 bytes" DAMAGED then
   H-STAMP len BYTES {: theirs:str :}
   theirs OUR-STAMP STR:= if exit then
   s" another engine wrote the memory profile" REJECT
   s" its engine" REJECTION:NOTE  theirs REJECTION:EMIT-STR
   s" this engine" REJECTION:NOTE  OUR-STAMP REJECTION:EMIT-STR
   s" report it with the hb that ran the program; a stamp is that file's inode, modification time and size"
   EXIT-STATUS:DATAERR STOP ;

\ ---- records -------------------------------------------------------------------

: WORD-REC ( n -- n ) {: w:n :}
   w W-LEN + AT {: len:n :}
   w W-FILE-LEN + AT {: flen:n :}
   len 0<  flen 0< or  len USED @ > or  flen USED @ > or
   w W-NAME + len + flen + USED @ > or
   if w s" a word's name and file within the used bytes" DAMAGED then
   w W-NAME + len + flen + 7 + -8 and ;

\ The record after the one at off.
: NEXT ( n -- n ) {: off:n :}
   off AT {: kind:n :}
   kind T-NODE = if off NODE-BYTES + exit then
   kind T-WORD = if off WORD-REC exit then
   kind T-SNAP <> if off s" a node, word or snapshot record" DAMAGED then
   off 8 + AT {: room:n :}
   room 0<  off 16 + room + USED @ > or if off s" a snapshot within the used bytes" DAMAGED then
   off 16 + room + ;

: RECORDS ( -- )
   H-BYTES begin dup USED @ < while NEXT repeat drop ;

: CHECKED-WORD ( n -- n ) {: w:n :}
   w AT T-WORD <> if w s" a word record" DAMAGED then
   w WORD-REC drop  w ;

\ The name of word record w, a placeholder for 0, no Habu word.
: NAME ( n -- str ) {: w:n :}
   w 0= if s" (no Habu word)" exit then
   w CHECKED-WORD W-NAME +  w W-LEN + AT  BYTES ;

\ Word record w's source: its file's path for a loaded word, else the .map's.
: SOURCE$ ( n -- str ) {: w:n :}
   w CHECKED-WORD W-FILE-LEN + AT {: flen:n :}
   flen 0<> if w W-NAME + w W-LEN + AT + flen BYTES exit then
   w W-START + AT BASE @ - IMAGE-NAMES:SOURCE-AT drop ;

\ Whether source s is the library's: below src/lib/, or none (`-`).
: LIB-SOURCE? ( str -- bool ) {: s:str :}
   s s" src/lib/" STR:STARTS-WITH?  s s" -" STR:= or ;

\ Whether word record w, 0 for no Habu word, is the library's.
: LIB? ( n -- bool ) {: w:n :}
   w 0=  MAP-OK @ 0= or if false exit then
   LIBS @ w CHECKED-WORD 8 / cells + >CELL {: slot:^ :}
   slot @ 0= if
      w SOURCE$ LIB-SOURCE? if 1 else 2 then slot !
   then
   slot @ 1 = ;

\ The running engine's .map, read when its image hash is the engine's: MAP-OK
\ set and BASE, where its code offsets count from.
: MAP ( -- )
   IMAGE-NAMES:OWN-BASE {: base:n ok:bool :}
   ok 0= if exit then
   base BASE !  1 MAP-OK ! ;

: NODE ( n -- ) {: node:n :}
   node H-BYTES <  node AT T-NODE <> or if node s" a node record" DAMAGED then ;

: PARENT ( n -- n ) {: node:n :}
   node NODE  node N-PARENT + AT {: p:n :}
   p node >= if node s" a parent recorded before its child" DAMAGED then
   p ;

: FRAME-WORD ( n -- n ) N-WORD + AT ;

: SLOT ( n n -- ^n ) {: base:n node:n :} node NODE-BYTES / cells base + >CELL ;

: CLEAR ( -- )
   NSLOT @ 0 ?do  0 TOTALS @ i cells + >CELL !  0 PARTS @ i cells + >CELL !  loop ;

\ x's total grown by bytes, a caller that first holds some counted as one of
\ its parent's parts: x's parent.
: UP ( n n -- n ) {: x:n bytes:n :}
   x PARENT {: p:n :}
   TOTALS @ x SLOT {: t:^ :}
   t @ 0=  p 0<> and if 1  PARTS @ p SLOT  +! then
   t @ bytes + t !
   p ;

\ bytes held at node added to the totals of its chain's frames.
: TALLY ( n n -- ) {: node:n bytes:n :}
   bytes 0= if exit then
   node NODE  1  PARTS @ node SLOT  +!
   node begin bytes UP dup 0= until drop ;

\ x when its bytes are one part's and it is not the library's, else cand: and
\ x's parent.
: PASS ( n n -- n n ) {: cand:n x:n :}
   PARTS @ x SLOT @ 1 =  x FRAME-WORD LIB? 0= and if x else cand then  x PARENT ;

\ The root's child of node's chain.
: LEAF ( n -- n ) begin dup PARENT dup 0<> while nip repeat drop ;

\ The frame of node's chain farthest out whose word is w.
: OUTERMOST ( n n -- n ) {: node:n w:n :}
   node begin dup NODE  dup N-WORD + AT w <> while PARENT repeat ;

\ The word in node's chain that called the primitive, the caller the header
\ names, 0 for none, and the frame inside the caller, where the library's
\ frames it passed start. The tallies of the chains with bytes come first.
: CHAIN-ENDS ( n -- n n n ) {: node:n :}
   node PARENT 0= if node FRAME-WORD 0 0 exit then
   node LEAF FRAME-WORD {: w:n :}
   node w OUTERMOST {: top:n :}
   top node = if w 0 0 exit then
   node node begin PASS dup top = until drop {: c:n :}
   w  c FRAME-WORD  c PARENT ;

\ The first of the library's frames from x in, stopping at a frame of word w:
\ 0 for none.
: NEXT-LIB ( n n -- n ) {: x:n w:n :}
   x 0= if 0 exit then
   x FRAME-WORD w = if 0 exit then
   x FRAME-WORD LIB? if x exit then
   x PARENT w recurse ;

\ Whether the library's frames from a in and from b in, to a frame of word w,
\ are of the same words.
: SAME-VIA? ( n n n -- bool ) {: a0:n b0:n w:n :}
   a0 w NEXT-LIB {: a:n :}
   b0 w NEXT-LIB {: b:n :}
   a 0=  b 0= or if a b = exit then
   a FRAME-WORD  b FRAME-WORD <> if false exit then
   a PARENT  b PARENT  w recurse ;

\ ---- rows by word ---------------------------------------------------------------

: ROW ( n -- n ) 4 cells * ROWS @ + ;
: ROW@ ( n n -- n ) cells swap ROW + >CELL @ ;
: WROW ( n -- n ) 2 cells * WROWS @ + ;
: WROW@ ( n n -- n ) cells swap WROW + >CELL @ ;

: SAME-ROW? ( n n n n -- bool ) {: i:n leaf:n caller:n via:n :}
   i 0 ROW@ leaf =  i 1 ROW@ caller = and 0= if false exit then
   i 2 ROW@ via leaf SAME-VIA? ;

: ROW+ ( n n n n -- ) {: leaf:n caller:n via:n bytes:n :}
   NROW @ 0 ?do
      i leaf caller via SAME-ROW? if
         i ROW 3 cells + >CELL  dup @ bytes + swap !  unloop exit
      then
   loop
   NROW @ ROW {: r:n :}
   leaf r >CELL !  caller r CELL + >CELL !  via r 2 cells + >CELL !
   bytes r 3 cells + >CELL !
   1 NROW +! ;

\ bytes held under node added to its word's and caller's row.
: NODE+ ( n n -- ) {: node:n bytes:n :}
   bytes 0= if exit then
   node CHAIN-ENDS bytes ROW+ ;

: WROW+ ( n n -- ) {: leaf:n bytes:n :}
   NWROW @ 0 ?do
      i 0 WROW@ leaf = if
         i WROW CELL + >CELL  dup @ bytes + swap !  unloop exit
      then
   loop
   NWROW @ WROW {: r:n :}
   leaf r >CELL !  bytes r CELL + >CELL !
   1 NWROW +! ;

: WORDS ( -- )
   0 NWROW !  NROW @ 0 ?do i 0 ROW@  i 3 ROW@ WROW+ loop ;

: ORDER! ( n n -- ) cells ORDER @ + >CELL ! ;
: ORDER@ ( n -- n ) cells ORDER @ + >CELL @ ;
: CALLER@ ( n -- n ) cells CALLERS @ + >CELL @ ;

: WROW-FIRST? ( n n -- bool ) {: a:n b:n :} a 1 WROW@  b 1 WROW@ > ;
: ROW-FIRST? ( n n -- bool ) {: a:n b:n :} a 3 ROW@  b 3 ROW@ > ;

\ ---- printing ----------------------------------------------------------------

\ n right-aligned in w columns.
: PAD ( n n -- ) {: v:n w:n :}
   v FMT:INT$ {: s:str :}
   w s STR:LEN - 0 max 0 ?do space loop  s type ;

\ kB rounded up: a row holding any bytes never reads 0.
: AMOUNT ( n -- ) {: bytes:n :}
   KB @ 0<> if bytes 1023 + 1024 / 10 PAD s"  kB" type exit then
   bytes 13 PAD ;

: INDENT ( n -- ) 0 ?do space loop ;

\ The library's frames from x in to a frame of word w, after `via`.
: VIA ( n n -- ) {: x:n w:n :}
   x w NEXT-LIB {: f:n :}
   f 0= if exit then
   s"  via" type
   f begin dup 0<> while
      space  dup FRAME-WORD NAME type  PARENT w NEXT-LIB
   repeat drop ;

\ Row i's caller, under its word.
: CALLER-LINE ( n -- ) {: i:n :}
   4 INDENT  i 3 ROW@ AMOUNT  s"   " type  i 1 ROW@
   dup 0= if drop s" (no caller recorded)" type else NAME type then
   i 2 ROW@  i 0 ROW@ VIA cr ;

\ The rows of word leaf, its callers, largest first.
: CALLERS-OF ( n -- ) {: leaf:n :}
   0 NCALLER !
   NROW @ 0 ?do
      i 0 ROW@ leaf = if i  NCALLER @ cells CALLERS @ + >CELL !  1 NCALLER +! then
   loop
   CALLERS @ >CELL NCALLER @ [: ROW-FIRST? ;] SORT:STABLE-SORT!
   NCALLER @ 0 ?do i CALLER@ CALLER-LINE loop ;

: WORD-LINE ( n -- ) {: i:n :}
   2 INDENT  i 1 WROW@ AMOUNT  s"   " type  i 0 WROW@ NAME type cr
   i 0 WROW@ CALLERS-OF ;

\ The rows gathered so far, by word, largest first.
: BY-WORD ( -- )
   WORDS
   NWROW @ 0 ?do i i ORDER! loop
   ORDER @ >CELL NWROW @ [: WROW-FIRST? ;] SORT:STABLE-SORT!
   NWROW @ 0 ?do i ORDER@ WORD-LINE loop ;

\ ---- snapshots ----------------------------------------------------------------

: S@ ( n n -- n ) cells swap 16 + + AT ;

: KIND$ ( n -- str )
   case
      1 of s" image" endof
      2 of s" dictionary range" endof
      3 of s" code region" endof
      4 of s" DATA below here" endof
      5 of s" DATA from here" endof
      6 of s" table" endof
      7 of s" [stack]" endof
      8 of s" file" endof
      9 of s" [heap]" endof
      10 of s" by allocating word, below" endof
      11 of s" anonymous, no recorded call" endof
      13 of s" shared with a child being started" endof
      s" profile" swap
   endcase ;

\ The container at off checked and counted: the next one's offset.
: CONTAINER ( n -- n ) {: off:n :}
   off 3 cells + AT {: nlen:n :}
   nlen 0<  off 4 cells + nlen + S-END @ > or
   if off s" a container within its snapshot" DAMAGED then
   off AT {: kind:n :}
   kind 1 <  kind K-SHARED > or if off s" a container kind from 1 to 13" DAMAGED then
   off CELL + AT {: bytes:n :}
   bytes SUM +!
   kind K-WORD = if bytes WORD-SUM +! else off  NORDER @ ORDER!  1 NORDER +! then
   off 4 cells + nlen + 7 + -8 and ;

\ Snapshot rec's containers walked, their offsets in ORDER but the K-WORD
\ ones', which WORD-SUM holds: the offset of its node rows.
: CONTAINERS ( n -- n ) {: rec:n :}
   rec H-BYTES <  rec AT T-SNAP <> or if rec s" a snapshot record" DAMAGED then
   rec 0 S@ {: size:n :}
   size S-HEAD cells <  size rec 8 + AT > or  size USED @ rec - 16 - > or
   if rec s" a snapshot's bytes within its record and the used bytes" DAMAGED then
   rec 16 + size + S-END !
   rec S-CONS S@ {: ncon:n :}
   ncon 0<  ncon 4 cells * size > or if rec s" a container count that fits its snapshot" DAMAGED then
   0 SUM !  0 WORD-SUM !  0 NORDER !
   rec 16 + S-HEAD cells +  ncon 0 ?do CONTAINER loop ;

\ Node row i at off: its node and bytes.
: ROW-AT ( n n -- n n ) 2 cells * +  dup AT swap CELL + AT ;

\ The node rows at off, nodes of them, added to ROWS.
: NODE-ROWS ( n n -- ) {: off:n nodes:n :}
   nodes 0<  off nodes 2 cells * + S-END @ > or
   if off s" node rows within their snapshot" DAMAGED then
   0 NROW !  CLEAR
   nodes 0 ?do  off i ROW-AT TALLY  loop
   nodes 0 ?do  off i ROW-AT NODE+  loop ;

: UNTILED ( n str -- ) {: rec:n which:str :}
   s" a snapshot's containers do not sum to its Rss" REJECT
   s" snapshot" REJECTION:NOTE  which REJECTION:EMIT-STR
   s" , the record at byte " REJECTION:EMIT-STR  rec FMT:INT$ REJECTION:EMIT-STR
   s" containers' bytes" SUM @ NOTE-N
   s" Rss bytes" rec 1 S@ NOTE-N
   s" the profiler writes containers that tile Rss, so the file changed after it was written or src/habu/memory-profiler.f's snapshot is wrong: run the program under `hb --memory-profile FILE` again, and a second mismatch is the profiler's"
   EXIT-STATUS:DATAERR STOP ;

\ Snapshot rec checked whole: its containers, their sum, its node rows.
: CHECK ( n str -- ) {: rec:n which:str :}
   rec CONTAINERS {: rows:n :}
   SUM @  rec 1 S@ <> if rec which UNTILED then
   rows  rec S-NODES S@  NODE-ROWS ;

\ A container's bytes; offset 0 stands for the K-WORD containers together.
: CON-BYTES ( n -- n )
   dup 0= if drop WORD-SUM @ exit then
   CELL + AT ;

: CON-FIRST? ( n n -- bool ) {: a:n b:n :} a CON-BYTES  b CON-BYTES > ;

: CON-LINE ( n -- ) {: off:n :}
   2 INDENT  off CON-BYTES AMOUNT  s"   " type
   off 0= if K-WORD KIND$ type cr exit then
   off AT KIND$ type
   off 3 cells + AT {: nlen:n :}
   nlen 0<> if s"   " type  off 4 cells + nlen BYTES type then
   cr ;

: KB. ( n -- ) 1024 / FMT:INT$ type ;

: SNAP-HEAD ( n str -- ) {: rec:n which:str :}
   which type  s"  snapshot: " type
   rec 1 S@ KB.  s"  kB resident, VmHWM " type
   rec 2 S@ KB.  s"  kB, " type
   rec 3 S@ FMT:INT$ type  s"  live asked bytes, " type
   rec 4 S@ FMT:INT$ type  s"  events" type cr ;

: SNAPSHOT ( n str -- ) {: rec:n which:str :}
   rec which SNAP-HEAD
   -1 KB !
   rec CONTAINERS {: rows:n :}
   WORD-SUM @ 0<> if 0 NORDER @ ORDER!  1 NORDER +! then
   ORDER @ >CELL NORDER @ [: CON-FIRST? ;] SORT:STABLE-SORT!
   s"   containers, summing to the resident total:" type cr
   NORDER @ 0 ?do i ORDER@ CON-LINE loop
   rows  rec S-NODES S@  NODE-ROWS
   s"   resident by allocating word, with its callers:" type cr
   BY-WORD ;

: LIVE-TALLY ( n -- ) {: off:n :}
   off AT T-NODE = if off  off N-LIVE + AT  TALLY then ;

: LIVE-NODE ( n -- ) {: off:n :}
   off AT T-NODE = if off  off N-LIVE + AT  NODE+ then ;

\ The asked bytes live at the last event, from every node's record.
: LIVE ( -- )
   0 NROW !  0 KB !  CLEAR
   H-BYTES begin dup USED @ < while dup LIVE-TALLY NEXT repeat drop
   H-BYTES begin dup USED @ < while dup LIVE-NODE NEXT repeat drop
   s" live asked bytes by allocating word at the last event, with its callers:"
   type cr
   BY-WORD ;

: HEAD ( -- )
   s" memory profile " type  PATH$ type cr
   H-ENDED AT 0<> if
      s"   the program ended: its exit actions ran"
   else
      s"   the program was killed: its exit actions did not run, so the last snapshot can be older than the last event"
   then type cr
   2 INDENT  H-EVENTS AT FMT:INT$ type  s"  events, " type
   H-LIVE AT FMT:INT$ type  s"  live asked bytes at the last event" type cr
   MAP-OK @ 0= if
      s"   no .map of this engine beside " type  ENGINE-ID:OWN-PATH type
      s" : no frame is passed over as the library's" type cr
   then ;

\ Room for the rows: a node row is 16 bytes of the file, a container or node
\ record 32, so none outnumbers the used bytes over 16; a node's tallies are at
\ its offset over NODE-BYTES, a word's library mark at its offset over 8.
: SETUP ( -- )
   USED @ 16 / 2 + {: n:n :}
   n 4 cells * MEM-ALLOC-PTR >N ROWS !
   n 2 cells * MEM-ALLOC-PTR >N WROWS !
   n cells MEM-ALLOC-PTR >N ORDER !
   n cells MEM-ALLOC-PTR >N CALLERS !
   USED @ NODE-BYTES / 1+ NSLOT !
   NSLOT @ cells MEM-ALLOC-PTR >N TOTALS !
   NSLOT @ cells MEM-ALLOC-PTR >N PARTS !
   USED @ 8 / 1+ {: nw:n :}
   nw cells MEM-ALLOC-PTR >N LIBS ! ;

: SNAPSHOTS ( n n -- ) {: last:n peak:n :}
   last 0= if s" no snapshot: the program ended before its first" type cr exit then
   cr peak s" peak" SNAPSHOT
   cr last peak = if s" last snapshot: the peak's" type cr exit then
   last s" last" SNAPSHOT ;

: REPORT ( -- )
   SCRIPT-ARGC 1 <> if
      s" usage: hb --load tools/memory-report.f -- FILE" EXIT-STATUS:USAGE die
   then
   LOAD ENGINE RECORDS SETUP MAP
   H-LAST AT {: last:n :}
   H-PEAK AT {: peak:n :}
   last 0<> if last s" last" CHECK then
   peak 0<> if peak s" peak" CHECK then
   HEAD  last peak SNAPSHOTS
   cr LIVE ;

REPORT
;package
