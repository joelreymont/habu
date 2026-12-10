\ memory-profiler.f - the memory profiler, package MEMORY-PROFILER: under
\ `hb --memory-profile FILE` each successful map-anon, mmap, munmap, mremap,
\ calloc, realloc and free is recorded with its caller chain into FILE, which a
\ SIGKILL leaves as it was at the last event.
\
\ FILE is a shared mapping of one sparse reservation, grown by ftruncate and
\ never copied. A header comes first, records after it, each written whole
\ before the header's used count moves past it, so a reader trusts only the
\ bytes below that count:
\   header  magic, used, ended (1 once the exit actions ran), events, the
\           engine's stamp (ENGINE-ID:KEY$) as its length and 64 bytes, which
\           a reader compares with the engine it ran
\   word    T-WORD, its name's length, its package-qualified name, padded to a cell
\   node    T-NODE, its parent node (0, the root), its word (0, no Habu word),
\           the asked bytes live under it
\ A node is a caller chain read inner to outer: the root's children are the
\ words that called a primitive, a node's children the words that called its
\ word. An event adds its asked bytes to, or takes them from, the node of its
\ whole chain by one store. A word's name is copied when a return address into
\ its code is first seen, while that code lives.
\
\ The private index holds what the file does not, in tables of open addressing
\ with linear probing, each in its own NORESERVE reservation and at most half
\ full: return address to word, record ordinal to word, (parent, word) to
\ node, and heap block to (bytes, node). An entry is its key cells, then its
\ value cells, the last never 0 in a used entry; a node's entry is the node
\ alone, its key read from its record. A full table doubles into the
\ reservation's next part, and its old part is mapped fresh, which frees its
\ pages; a table emptied starts again at the reservation's start. A removed
\ entry is filled by the entries after it whose probe would miss across it.
\ The spans: each live mapping's [start, start + asked bytes) and node, cut as
\ the kernel cuts mappings, by munmap, mremap's source, and any new mapping laid
\ over them. A realloc or mremap is a release and a new take by its caller.
\
\ Callers: on arm64 the frame records' chain; on x86-64 a scan of the stack
\ for cells that can be return addresses, which may include stale ones. The
\ leaf, the allocating word, is exact but for a heap take on x86-64, whose
\ chain starts with no word, so the scan gives its leaf too.
\
\ The hook runs under one ticket lock; the thread holding it records none of
\ its own calls. A rewind of code empties the return address and record
\ tables under the lock, so a name is copied again for the code that follows.
\ STORAGE CLASS. PROCESS-WIDE: one file, one index and one lock; a forked child
\ records nothing: the hook records only in the process that started it.
require src/core/exit-status.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/os-memory.f
require src/lib/at-exit.f
require src/lib/engine-id.f

package MEMORY-PROFILER
private
EXPORT BOOT:data-base
EXPORT BOOT:xt!
EXPORT XREF:XREF-NAME-A
EXPORT XREF:XREF-PKG-PRIVATE

CAST: >CELL ( n -- ^n )
CAST: >BYTES ( n -- ^u8 )

\ The reservations bound what one run records: a run that fills one dies.
$1000000000 constant FILE-RESERVE
$400000000 constant TABLE-RESERVE
$400000000 constant SPAN-RESERVE
$100000 constant FILE-STEP
3 constant PROT-RW
1 constant MAP-SHARED
$1042 constant MAP-RESERVE      \ private, anonymous, no reserve
$1052 constant MAP-FRESH        \ MAP-RESERVE and fixed

\ The file's header and records.
$3146504D454D4248 constant MAGIC   \ "HBMEMPF1"
0  constant H-MAGIC
8  constant H-USED
16 constant H-ENDED
24 constant H-EVENTS
32 constant H-STAMP-LEN
40 constant H-STAMP
64 constant STAMP-CAP
104 constant H-BYTES
1  constant T-NODE
2  constant T-WORD
32 constant NODE-BYTES
8  constant N-PARENT
16 constant N-WORD
24 constant N-LIVE
8  constant W-LEN
16 constant W-NAME

\ The index's header: the lock, then the tables.
0  constant I-NEXT      \ the lock's next ticket
8  constant I-SERVE     \ the ticket that may run; only its holder writes it
16 constant I-OWNER     \ the holder's DATA, 0 for none
64 constant I-RETS
112 constant I-ORDS
160 constant I-KIDS
208 constant I-HEAP
256 constant I-BYTES

\ A table's fields.
0  constant T-BASE      \ the table's address in its reservation
8  constant T-BITS      \ log2 of its slots
16 constant T-COUNT
24 constant T-RES       \ the reservation's start
32 constant T-EB        \ an entry's bytes, a multiple of 8
40 constant T-KC        \ its key cells, 1 or 2; 0, a node whose record holds (parent, word)
24 constant SPAN-BYTES

SCRATCH-VARIABLE FBASE      \ the file's mapping, 0 while nothing records
SCRATCH-VARIABLE FD-N
SCRATCH-VARIABLE FSIZE
SCRATCH-VARIABLE IBASE
SCRATCH-VARIABLE SBASE
SCRATCH-VARIABLE PAGE
SCRATCH-VARIABLE PID        \ the process that started recording

: F-CELL ( n -- ^n ) FBASE @ + >CELL ;
: I-CELL ( n -- ^n ) IBASE @ + >CELL ;
: SELF ( -- n ) data-base BYTE-VIEW NULL-PTR BYTE-VIEW - ;
: MINE? ( -- bool ) getpid PID @ = ;

: FULL ( -- )
   s" hb: the memory profile filled its reservation" EXIT-STATUS:FULL die ;

: LOCKED? ( -- bool )
   I-OWNER I-CELL @ SELF = if false exit then
   1 I-NEXT I-CELL atomic-add {: ticket:n :}
   begin I-SERVE I-CELL atomic@ ticket = until
   SELF I-OWNER I-CELL !  true ;

: UNLOCK ( -- )
   0 I-OWNER I-CELL !
   I-SERVE I-CELL dup @ 1+ swap atomic! ;

: RESERVE ( n -- n ) {: len:n :}
   0 len PROT-RW MAP-RESERVE -1 0 mmap ;

\ The len bytes at a, whole pages, made fresh: their pages are freed.
: RELEASE ( n n -- ) {: a:n len:n :}
   a len PROT-RW MAP-FRESH -1 0 mmap -1 = if
      s" hb: the memory profile cannot free its index" EXIT-STATUS:FULL die
   then ;

\ ---- tables ------------------------------------------------------------------

$9E3779B97F4A7C15 constant MIX     \ 2^64 over the golden ratio, odd

: T@ ( n n -- n ) + >CELL @ ;
: T! ( n n n -- ) + >CELL ! ;
: SLOTS ( n -- n ) T-BITS T@ 1 swap lshift ;
: T-BYTES ( n -- n ) dup SLOTS swap T-EB T@ * ;
: ENTRY ( n n -- n ) {: t:n i:n :} t T-BASE T@  i t T-EB T@ * + ;
: USED? ( n n -- bool ) {: t:n a:n :} a t T-EB T@ + CELL - >CELL @ 0<> ;
\ The cell after an entry's key.
: VAL ( n n -- ^n ) {: a:n t:n :} a t T-KC T@ cells + >CELL ;

\ A first table's slots times 8 bytes is a page, so every table's place and
\ length are whole pages.
: BITS0 ( -- n ) 0 begin 1 over lshift 8 * PAGE @ < while 1+ repeat ;

: NODE-KEY ( n -- n n ) {: node:n :}
   node N-PARENT + F-CELL @  node N-WORD + F-CELL @ ;

\ The key of the entry at a; the second cell is the value's when the key is one.
: KEY ( n n -- n n ) {: a:n t:n :}
   t T-KC T@ 0= if a >CELL @ NODE-KEY exit then
   a >CELL @  a CELL + >CELL @ ;

: HOME ( n n n -- n ) {: k1:n k2:n t:n :}
   k1 MIX *  t T-KC T@ 1 <> if k2 xor MIX * then
   64 t T-BITS T@ - rshift ;

: SAME? ( n n n n -- bool ) {: a:n k1:n k2:n t:n :}
   a t KEY {: e1:n e2:n :}
   e1 k1 <> if false exit then
   t T-KC T@ 1 = if true exit then
   e2 k2 = ;

\ i, and whether slot i is empty or holds the key.
: STOP? ( n n n n -- n bool ) {: i:n k1:n k2:n t:n :}
   t i ENTRY {: a:n :}
   i  t a USED? 0= if true exit then
   a k1 k2 t SAME? ;

\ The entry holding the key, else the empty one where it would go.
: PROBE ( n n n -- n ) {: k1:n k2:n t:n :}
   t SLOTS 1- {: mask:n :}
   k1 k2 t HOME
   begin k1 k2 t STOP? 0= while 1+ mask and repeat
   t swap ENTRY ;

: COPY ( n n n -- ) {: from:n to:n t:n :}
   from >BYTES  to >BYTES  t T-EB T@ BYTE-COPY ;

: CLEAR ( n n -- ) {: a:n t:n :}
   t T-EB T@ 0 ?do 0 a i + >CELL ! CELL +loop ;

: REHASH ( n n -- ) {: t:n a:n :}
   t a USED? 0= if exit then
   a  a t KEY t PROBE  t COPY ;

: GROW ( n -- ) {: t:n :}
   t T-BASE T@ {: old:n :}
   t SLOTS {: count:n :}
   t T-BYTES {: len:n :}
   old len + {: new:n :}
   new len 2 * +  t T-RES T@ TABLE-RESERVE + > if FULL then
   new t T-BASE T!  t T-BITS T@ 1+ t T-BITS T!
   count 0 ?do t  old i t T-EB T@ * +  REHASH loop
   old len RELEASE ;

\ The entry for the key, made with its key cells when new; the caller writes
\ its value, the last cell not 0.
: PUT ( n n n -- n ) {: k1:n k2:n t:n :}
   t T-COUNT T@ 1+ 2 *  t SLOTS > if t GROW then
   k1 k2 t PROBE {: a:n :}
   t a USED? if a exit then
   t T-KC T@ 0<> if k1 a >CELL ! then
   t T-KC T@ 2 = if k2 a CELL + >CELL ! then
   t T-COUNT T@ 1+ t T-COUNT T!
   a ;

\ The entry holding the key, 0 when none does.
: FIND ( n n n -- n ) {: k1:n k2:n t:n :}
   k1 k2 t PROBE {: a:n :}
   t a USED? if a else 0 then ;

\ Entry j moved into the hole when its home lies cyclically outside (hole, j],
\ so its probe would stop at the hole: the hole after, and j.
: SHIFT ( n n n -- n n ) {: t:n hole:n j:n :}
   t SLOTS 1- {: mask:n :}
   t j ENTRY {: a:n :}
   a t KEY t HOME {: k:n :}
   j k - mask and  j hole - mask and  < if hole j exit then
   a  t hole ENTRY  t COPY
   j j ;

: REMOVE ( n n -- ) {: t:n a:n :}
   t SLOTS 1- {: mask:n :}
   a t T-BASE T@ -  t T-EB T@ / {: at:n :}
   at  at 1+ mask and
   begin t over ENTRY t swap USED? while  t -rot SHIFT  1+ mask and  repeat
   drop  t swap ENTRY t CLEAR
   t T-COUNT T@ 1- t T-COUNT T! ;

\ The table emptied: its pages freed, its size the first.
: EMPTY ( n -- ) {: t:n :}
   t T-BASE T@  t T-BYTES  RELEASE
   t T-RES T@ t T-BASE T!  BITS0 t T-BITS T!  0 t T-COUNT T! ;

: TABLE ( n n n -- ) {: t:n eb:n kc:n :}
   TABLE-RESERVE RESERVE {: res:n :}
   res -1 = if FULL then
   res t T-RES T!  res t T-BASE T!  BITS0 t T-BITS T!  0 t T-COUNT T!
   eb t T-EB T!  kc t T-KC T! ;

: RETS ( -- n ) I-RETS IBASE @ + ;
: ORDS ( -- n ) I-ORDS IBASE @ + ;
: KIDS ( -- n ) I-KIDS IBASE @ + ;
: HEAP ( -- n ) I-HEAP IBASE @ + ;

\ ---- the file ----------------------------------------------------------------

\ The file's used count moved by len bytes, the file grown to hold them: the
\ offset they start at.
: F-TAKE ( n -- n ) {: len:n :}
   H-USED F-CELL @ {: at:n :}
   at len + {: end:n :}
   end FSIZE @ > if
      end FILE-RESERVE > if FULL then
      end FSIZE @ 2 * max  FILE-STEP 1- +  FILE-STEP negate and  FILE-RESERVE min {: size:n :}
      FD-N @ size OS-FILE:FTRUNCATE 0<> if
         s" hb: the memory profile cannot grow its file" EXIT-STATUS:IOERR die
      then
      size FSIZE !
   then
   at ;

: F-COMMIT ( n n -- ) + H-USED F-CELL ! ;
\ Whether record i's code holds pc.
: HOLDS? ( n n -- bool ) {: pc:n i:n :}
   i XREF-REC {: rec:^ :}
   rec XREF-START {: st:n :}
   rec XREF-CODE-BYTES 0 >  st pc <= and  pc st rec XREF-CODE-BYTES + < and ;

\ The record whose code holds pc, the latest when two do, else -1.
: OWNER ( n -- n ) {: pc:n :}
   -1 ndict@ 0 ?do pc i HOLDS? if drop i then loop ;

\ Whether record i is the package whose wordlist is wid.
: PKG? ( n n -- bool ) {: wid:n i:n :}
   i XREF-REC {: rec:^ :}
   rec XREF-WORDLIST WL:NAMESPACE = 0= if false exit then
   rec XREF-PKG-PUBLIC wid =  rec XREF-PKG-PRIVATE wid = or ;

\ The first package record holding rec's wordlist, else -1.
: PKG-OF ( ^n -- n )
   XREF-WORDLIST {: wid:n :}
   wid 0 <= if -1 exit then
   -1 ndict@ 0 ?do dup 0< if wid i PKG? if drop i then then loop ;

\ Copy rec's name to dst: the byte after it.
: NAME-COPY ( ^n n -- n ) {: rec:^ dst:n :}
   rec XREF-NAME-A  dst >BYTES  rec XREF-NAME-LEN BYTE-COPY
   dst rec XREF-NAME-LEN + ;

\ A word record for record ord, named PACKAGE:NAME: its offset.
: WORD-NEW ( n -- n ) {: ord:n :}
   ord XREF-REC {: rec:^ :}
   rec PKG-OF {: q:n :}
   q 0< if 0 else q XREF-REC XREF-NAME-LEN 1+ then {: qlen:n :}
   rec XREF-NAME-LEN qlen + {: len:n :}
   W-NAME len + 7 + -8 and {: size:n :}
   size F-TAKE {: at:n :}
   FBASE @ at + {: a:n :}
   T-WORD a >CELL !  len a W-LEN + >CELL !
   a W-NAME + {: dst:n :}
   q 0< 0= if
      q XREF-REC dst NAME-COPY {: colon:n :}
      $3A colon >BYTES c!
      colon 1+
   else dst then
   rec swap NAME-COPY drop
   at size F-COMMIT  at ;

\ The word whose code a return address lies in, 0 when it lies in none.
: WORD-OF ( n -- n ) {: ret:n :}
   ret 0 RETS PUT RETS VAL {: slot:^ :}
   slot @ 0<> if slot @ 0 max exit then
   ret 1- OWNER {: ord:n :}
   ord 0< if -1 slot ! 0 exit then
   ord 0 ORDS PUT ORDS VAL {: os:^ :}
   os @ 0= if ord WORD-NEW os ! then
   os @ dup slot ! ;

\ The node for word under parent.
: INTERN ( n n -- n ) {: parent:n w:n :}
   parent w KIDS PUT KIDS VAL {: slot:^ :}
   slot @ 0<> if slot @ exit then
   NODE-BYTES F-TAKE {: at:n :}
   FBASE @ at + {: a:n :}
   T-NODE a >CELL !  parent a N-PARENT + >CELL !  w a N-WORD + >CELL !
   at NODE-BYTES F-COMMIT
   at dup slot ! ;

\ The chain moved out by word w: unchanged for no word or the last one met.
: LINK ( n n n -- n n ) {: node:n last:n w:n :}
   w 0=  w last =  or if node last exit then
   node w INTERN  w ;

HB-TARGET-ARM64? [if]
\ A frame record: [fp] the caller's record, [fp + 8] the return address into
\ the caller. The walk ends at a return address into no Habu word or a record
\ not above the last one.
: FRAME ( n n n -- n n n bool ) {: node:n last:n fp:n :}
   fp 0=  fp 7 and 0<>  or if node last fp false exit then
   fp CELL + >CELL @ WORD-OF {: w:n :}
   w 0= if node last fp false exit then
   node last w LINK {: n2:n l2:n :}
   fp >CELL @ {: next:n :}
   next fp <= if n2 l2 fp false exit then
   n2 l2 next true ;

: WALK ( n n n -- n ) begin FRAME 0= until drop drop ;
[then]

HB-TARGET-X86-64? [if]
\ Whether c lies in the len bytes at lo past a call rel32's 5 bytes.
: IN? ( n n n -- bool ) {: c:n lo:n len:n :}
   c lo 5 + >=  c lo len + <  and ;

\ Whether a cell can be a return address: in the code region or the engine's
\ text, which holds the words hb carries, and after a call rel32 or a call
\ through a register.
: RET? ( n -- bool ) {: c:n :}
   c dbase@ CODE-CEILING IN?
   c  DATA-VA RBASE-CELL + >CELL @  DATA-VA TEXT-SIZE-CELL + >CELL @  IN?  or
   0= if false exit then
   c 5 - >BYTES c@ $E8 = if true exit then
   c 2 - >BYTES c@ $FF =  c 1- >BYTES c@ $F8 and $D0 =  and ;

\ The scan's end: the main stack's top for a place on it, else the end of
\ sp's 4 KiB block, as the sampling profiler scans.
: SCAN-END ( n -- n ) {: sp:n :}
   DATA-VA MAIN-STACK-TOP-CELL + >CELL @ {: top:n :}
   sp top <  top sp - $800000 <  and if top exit then
   sp $FFF or 1+ ;

\ fp is the calling word's stack pointer; every cell above it that can be a
\ return address names a caller, stale ones included.
: WALK ( n n n -- n ) {: node:n last:n fp:n :}
   node last
   fp SCAN-END fp ?do i >CELL @ dup RET? if WORD-OF LINK else drop then CELL +loop
   drop ;
[then]

\ The node of the chain from ret, in the calling word, out through fp.
: CHAIN ( n n -- n ) {: ret:n fp:n :}
   0 0 ret WORD-OF LINK  fp WALK
   dup 0= if drop 0 0 INTERN then ;

: LIVE+! ( n n -- ) {: node:n bytes:n :}
   N-LIVE node + F-CELL {: live:^ :}
   live @ bytes + live ! ;

: SPAN ( n -- n ) SPAN-BYTES * CELL + SBASE @ + ;
: SPANS ( -- ^n ) SBASE @ >CELL ;

: SPAN-ADD ( n n n -- ) {: s:n e:n node:n :}
   SPANS @ {: count:n :}
   count 1+ SPAN-BYTES * CELL + SPAN-RESERVE > if FULL then
   count SPAN {: a:n :}
   s a >CELL !  e a CELL + >CELL !  node a 2 cells + >CELL !
   count 1+ SPANS ! ;

: SPAN-DROP ( n -- ) {: idx:n :}
   SPANS @ 1- {: last:n :}
   last SPAN {: from:n :}
   idx SPAN {: to:n :}
   3 0 ?do  from i cells + >CELL @  to i cells + >CELL !  loop
   last SPANS ! ;

\ [lo, hi) leaves span idx: its bytes there leave its node.
: CUT-ONE ( n n n -- ) {: lo:n hi:n idx:n :}
   idx SPAN {: a:n :}
   a >CELL @ {: s:n :}
   a CELL + >CELL @ {: e:n :}
   a 2 cells + >CELL @ {: node:n :}
   s hi <  lo e <  and 0= if exit then
   node  s lo max  e hi min - LIVE+!
   s lo <  e hi >  and if lo a CELL + >CELL !  hi e node SPAN-ADD exit then
   s lo < if lo a CELL + >CELL ! exit then
   e hi > if hi a >CELL ! exit then
   idx SPAN-DROP ;

\ [lo, hi) leaves every span; a span dropped is replaced by the last, already
\ passed, and a span split adds one past the walk.
: CUT ( n n -- ) {: lo:n hi:n :}
   SPANS @ {: count:n :}
   count 0 ?do lo hi count 1- i - CUT-ONE loop ;

: PAGE-UP ( n -- n ) PAGE @ 1- +  PAGE @ negate and ;

\ A mapping of len asked bytes at s, laid over whatever was recorded there.
: MAPPED ( n n n -- ) {: s:n len:n node:n :}
   s  s len PAGE-UP +  CUT
   s  s len +  node SPAN-ADD
   node len LIVE+! ;

\ A heap entry: the block, its asked bytes, its node.
: HEAP-DROP ( n -- ) {: p:n :}
   p 0 HEAP FIND {: a:n :}
   a 0= if exit then
   a 2 cells + >CELL @  a CELL + >CELL @ negate  LIVE+!
   HEAP a REMOVE ;

: HEAP-ADD ( n n n -- ) {: p:n bytes:n node:n :}
   p HEAP-DROP
   p 0 HEAP PUT {: a:n :}
   bytes a CELL + >CELL !  node a 2 cells + >CELL !
   node bytes LIVE+! ;

: RECORD ( n n n n n n n n n n -- )
   {: kind:n a0:n a1:n a2:n a3:n a4:n a5:n ans:n ret:n fp:n :}
   1 H-EVENTS F-CELL +!
   kind PROVIDED-XT:MEM-MUNMAP = if a0  a0 a1 PAGE-UP +  CUT exit then
   kind PROVIDED-XT:MEM-FREE = if a0 HEAP-DROP exit then
   kind PROVIDED-XT:MEM-REALLOC = if
      a0 HEAP-DROP  ans 0= if exit then
   then
   kind PROVIDED-XT:MEM-MREMAP = if a0  a0 a1 PAGE-UP +  CUT then
   ret fp CHAIN {: node:n :}
   kind PROVIDED-XT:MEM-MAP-ANON = if ans a0 node MAPPED exit then
   kind PROVIDED-XT:MEM-MMAP = if ans a1 node MAPPED exit then
   kind PROVIDED-XT:MEM-MREMAP = if ans a2 node MAPPED exit then
   kind PROVIDED-XT:MEM-CALLOC = if ans a0 a1 * node HEAP-ADD exit then
   ans a1 node HEAP-ADD ;

\ PROVIDED-XT:MEMORY-CELL's word.
: HOOK ( n n n n n n n n n n -- )
   MINE? if LOCKED? else false then if RECORD UNLOCK exit then
   drop drop drop drop drop drop drop drop drop drop ;

: ENDED ( -- ) MINE? if 1 H-ENDED F-CELL ! then ;

: STAMP ( -- ) ENGINE-ID:KEY$ {: key:str :}
   key STR:LEN STAMP-CAP min {: len:n :}
   len H-STAMP-LEN F-CELL !
   key STR:DATA  H-STAMP FBASE @ + >BYTES  len BYTE-COPY ;

public

\ Runs before code is rewound to cp or ndict falls to nd, the one not moving
\ passed as it is: return addresses and records may then name other words.
: REWOUND ( n n -- ) {: cp:n nd:n :}
   FBASE @ 0= if exit then
   MINE? 0= if exit then
   cp cp@ U<  nd ndict@ <  or 0= if exit then
   LOCKED? 0= if exit then
   RETS EMPTY  ORDS EMPTY  UNLOCK ;

\ Records the process's memory into the file at path z, made empty: false
\ when it cannot be made or mapped.
: START ( ^u8 -- bool ) {: z:^ :}
   z FS:O-RDWR FS:O-CREAT or FS:O-TRUNC or FS:MODE-0644 OS-FILE:OPEN {: fd:n :}
   fd 0< if false exit then
   fd >FD FD:FD-CLOEXEC!
   fd FILE-STEP OS-FILE:FTRUNCATE 0<> if fd OS-FILE:CLOSE false exit then
   0 FILE-RESERVE PROT-RW MAP-SHARED fd 0 mmap {: f:n :}
   f -1 = if fd OS-FILE:CLOSE false exit then
   OS-MEMORY:PAGE-SIZE PAGE !
   I-BYTES RESERVE {: ix:n :}
   SPAN-RESERVE RESERVE {: sp:n :}
   ix -1 =  sp -1 = or if FULL then
   f FBASE !  fd FD-N !  FILE-STEP FSIZE !  ix IBASE !  sp SBASE !
   RETS 16 1 TABLE  ORDS 16 1 TABLE  KIDS 8 0 TABLE  HEAP 24 1 TABLE
   H-BYTES H-USED F-CELL !
   MAGIC H-MAGIC F-CELL !
   STAMP
   getpid PID !
   [: ENDED ;] AT-EXIT:ADD
   ['] HOOK data-base PROVIDED-XT:MEMORY-CELL + xt!
   true ;

;package
