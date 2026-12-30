\ memory-profiler.f - the memory profiler, package MEMORY-PROFILER: under
\ `hb --memory-profile FILE` each successful map-anon, mmap, munmap, mremap,
\ calloc, realloc, free and block-note is recorded with its caller chain into
\ FILE, which a SIGKILL leaves as it was at the last event.
\
\ FILE is a shared mapping of one sparse reservation, grown by ftruncate and
\ never copied. A header comes first, records after it, each written whole
\ before the header's used count moves past it, so a reader trusts only the
\ bytes below that count:
\   header  magic, used, ended (1 once the exit actions ran), events, the
\           engine's stamp (ENGINE-ID:KEY$) as its length and 64 bytes, which
\           a reader compares with the engine it ran
\   word    T-WORD, its name's length, its code's start, its file's length,
\           its package-qualified name, then its file, padded to a cell: none
\           for a word of the image, whose file the engine's .map gives, or of
\           no file; for a loaded word the path REQUIRES holds, one below the
\           engine root as it is, one below another root joined to it
\   node    T-NODE, its parent node (0, the root), its word (0, no Habu word),
\           the asked bytes live under it
\   snap    T-SNAP, its payload's room, then: the payload's bytes, Rss, VmHWM,
\           live asked bytes, events, the counts of containers and of nodes,
\           each container (kind, bytes, word, name's length, name padded to
\           a cell), each node with owned resident bytes (node, bytes)
\ The header also holds the live asked bytes, the last snapshot's record, the
\ peak's (the largest Rss), the three snapshot records' and the stray unmaps,
\ munmaps whose range held no recorded span; a snapshot is written to the one
\ holding neither the last nor the peak, then named, so a kill mid-write
\ loses neither.
\ A node is a caller chain read inner to outer: the root's children are the
\ words that called a primitive, a node's children the words that called its
\ word. An event adds its asked bytes to, or takes them from, the node of its
\ whole chain by one store. A word's name is copied when a return address into
\ its code is first seen, while that code lives.
\
\ The private index holds what the file does not, in tables of open addressing
\ with linear probing, each in its own NORESERVE reservation and at most half
\ full: return address to word, record ordinal to word, (parent, word) to
\ node, and heap block to (bytes, home, node). An entry is its key cells, then
\ its value cells, the last never 0 in a used entry; a node's entry is the node
\ alone, its key read from its record. A full table doubles into the
\ reservation's next part, and its old part is mapped fresh, which frees its
\ pages; a table emptied starts again at the reservation's start. A removed
\ entry is filled by the entries after it whose probe would miss across it.
\ The spans: each live mapping's [start, start + asked bytes) and node, cut as
\ the kernel cuts mappings, by munmap, mremap's source, and any new mapping laid
\ over them. A realloc or mremap is a release and a new take by its caller.
\ A block a word notes (block-note) is a heap block whose home is the node of
\ the span holding it, 0 for a calloc block: while it lives its asked bytes
\ move from the home to its node; a note of 0 bytes releases it.
\
\ Callers: the frame records' chain, on both machines. Every hooked primitive,
\ the heap's included, passes the return address into the allocating word,
\ the leaf, and that word's record, which holds the return address into its
\ caller and its caller's record. On x86-64 a return address into a code
\ unit that keeps no frame record is one the crash handler pushed when that
\ unit faulted; the unit's own return address is in the cell above it.
\
\ A snapshot, taken by the hook when the resident pages pass 9/8 of their
\ count at the last one and by the exit action, reads /proc/self/smaps and
\ tiles each mapping's Rss into containers, the kinds K-IMAGE to K-SHARED
\ below. A mapping in the code region, the DATA window, the brk heap or
\ anonymous memory is split by pagemap, read over the ranges PAGEMAP_SCAN finds pages in: a page
\ counts where it is present and either owned, shared with no other process
\ (bit 56), or a file's (bit 61), which a page smaps counts as Rss always is,
\ or, in a mapping whose smaps Swap is 0, swapped (bit 62);
\ the shared zero page is neither, and the scan skips it. Owned pages are
\ given in order (the dictionary band, DATA below `here`, recorded spans, live
\ heap blocks, the profile's own) while the mapping's Rss lasts, a span every
\ page it touches and a heap block only its own bytes of each, so blocks that
\ share a page are given it once, a homed block's taken from its home, whose
\ span was given them, at most what the home holds; then the pages a forked
\ child shares, which none of these counts: an anonymous mapping's smaps
\ Shared_Clean and Shared_Dirty bytes, and in the code region and the DATA
\ window, where smaps also counts the file pages another process maps, the
\ present pages pagemap finds neither owned nor a file's; and the rest goes to
\ the mapping's last container, so the containers sum to Rss exactly. A
\ DYNAMIC-BUFFER's record names the span its base starts: the record is stamped
\ DNAME-BUFFER and its code, given 0, pushes the base its head cell holds, its
\ own. Any other span's pages, and a heap block's, are its node's and its leaf
\ word's: a cell that holds a span's start may be a cursor or an old copy, never
\ its owner.
\
\ The hook runs under one lock; the thread holding it records none of
\ its own calls. A rewind of code empties the return address and record
\ tables under the lock, so a name is copied again for the code that follows.
\ STORAGE CLASS. PROCESS-WIDE: one file, one index and one lock; a forked child
\ records nothing: the hook records only in the process that started it.
require src/core/exit-status.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/fmt.f
require src/lib/os-memory.f
require src/lib/os-task.f
require src/lib/at-exit.f
require src/lib/engine-id.f
require src/compiler/native/dict.f

package MEMORY-PROFILER
private
EXPORT BOOT:data-base
EXPORT BOOT:xt!
EXPORT XREF:XREF-NAME-A
EXPORT XREF:XREF-PKG-PRIVATE
EXPORT REQUIRES:FILE$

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
$3246504D454D4248 constant MAGIC   \ "HBMEMPF2"
0  constant H-MAGIC
8  constant H-USED
16 constant H-ENDED
24 constant H-EVENTS
32 constant H-STAMP-LEN
40 constant H-STAMP
64 constant STAMP-CAP
104 constant H-LIVE      \ the asked bytes live under every node
112 constant H-LAST     \ the last snapshot's record, 0 before the first
120 constant H-PEAK     \ the snapshot's record with the largest Rss
128 constant H-SLOTS    \ the three snapshot records' offsets, 0 for none yet
152 constant H-STRAY    \ the munmaps whose range held no recorded span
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

\ The index's header: the lock, then the tables, each six cells.
0  constant I-OWNER     \ the holder's DATA, 0 for none
8  constant I-MUTEX     \ the lock's OS-TASK mutex
I-MUTEX OS-TASK:LOCK-BYTES + constant I-RETS
I-RETS 48 + constant I-ORDS
I-ORDS 48 + constant I-KIDS
I-KIDS 48 + constant I-HEAP
I-HEAP 48 + constant I-RES      \ node to its resident bytes, for one snapshot
I-RES 48 +  constant I-TBL      \ a span's start to its buffer's name's offset and length
I-TBL 48 +  constant I-BYTES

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

: MUTEX ( -- ^u8 ) I-MUTEX IBASE @ + >BYTES ;

\ A waiter sleeps in the kernel, keeping no CPU from the holder. Neither word
\ allocates, since the memory hook runs both.
: LOCKED? ( -- bool )
   I-OWNER I-CELL @ SELF = if false exit then
   MUTEX OS-TASK:LOCK {: rc:n :}
   rc 0<> if rc s" hb: the memory profile's lock failed" OS-TASK:DIE-ERRNO then
   SELF I-OWNER I-CELL !  true ;

: UNLOCK ( -- )
   0 I-OWNER I-CELL !
   MUTEX OS-TASK:UNLOCK {: rc:n :}
   rc 0<> if rc s" hb: the memory profile's unlock failed" OS-TASK:DIE-ERRNO then ;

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
: RES ( -- n ) I-RES IBASE @ + ;
: TBL ( -- n ) I-TBL IBASE @ + ;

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

\ Whether record j spans record i's code, as an alias of it does.
: SAME-CODE? ( n n -- bool ) {: i:n j:n :}
   i XREF-REC {: a:^ :}  j XREF-REC {: b:^ :}
   a XREF-START b XREF-START =  a XREF-CODE-BYTES b XREF-CODE-BYTES = and ;

\ Whether record i, holding pc, names it before best, -1 for none: the latest
\ record does but for an alias, whose word comes first.
: BETTER? ( n n -- bool ) {: best:n i:n :}
   best 0< if true exit then
   best i SAME-CODE? 0= ;

\ The record whose code holds pc, else -1.
: OWNER ( n -- n ) {: pc:n :}
   -1 ndict@ 0 ?do pc i HOLDS? if dup i BETTER? if drop i then then loop ;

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

\ s copied to dst: the byte after it.
: STR-COPY ( str n -- n ) {: s:str dst:n :}
   s STR:DATA  dst >BYTES  s STR:LEN BYTE-COPY
   dst s STR:LEN + ;

\ A word record for record ord, named PACKAGE:NAME: its offset.
: WORD-NEW ( n -- n ) {: ord:n :}
   ord XREF-REC {: rec:^ :}
   rec PKG-OF {: q:n :}
   q 0< if 0 else q XREF-REC XREF-NAME-LEN 1+ then {: qlen:n :}
   rec XREF-NAME-LEN qlen + {: len:n :}
   ord FILE$ {: root:str path:str :}
   root STR:LEN 0= if 0 else root STR:LEN 1+ then  path STR:LEN + {: flen:n :}
   W-NAME len + flen + 7 + -8 and {: size:n :}
   size F-TAKE {: at:n :}
   FBASE @ at + {: a:n :}
   T-WORD a >CELL !  len a W-LEN + >CELL !
   rec XREF-START a W-START + >CELL !  flen a W-FILE-LEN + >CELL !
   a W-NAME + {: dst:n :}
   q 0< 0= if
      q XREF-REC dst NAME-COPY {: colon:n :}
      $3A colon >BYTES c!
      colon 1+
   else dst then
   rec swap NAME-COPY {: end:n :}
   root STR:LEN 0<> if
      root end STR-COPY {: slash:n :}
      $2F slash >BYTES c!
      path slash 1+ STR-COPY drop
   else path end STR-COPY drop then
   at size F-COMMIT  at ;

\ Record ord's word, its name copied at its first sight.
: ORD-WORD ( n -- n ) {: ord:n :}
   ord 0 ORDS PUT ORDS VAL {: os:^ :}
   os @ 0= if ord WORD-NEW os ! then
   os @ ;

HB-TARGET-ARM64? 0= [if]
$E5894855 constant RECORD-OPENS     \ push rbp; mov rbp, rsp, as a little-endian u32
\ mov r11, r13; xor r13d, r13d, the six bytes linux-x86-64/rows.f CB-SAVE-VM,
\ puts before its RECORD-OPENS, as a little-endian 48-bit value.
$ED3145EB894D constant DATA-CLEARS

\ Whether the code unit holding pc in record ord keeps no frame record: it
\ starts neither push rbp; mov rbp, rsp nor DATA-CLEARS and then those. Its
\ units trailer gives the starts.
: UNRECORDED? ( n n -- bool ) {: pc:n ord:n :}
   ord XREF-REC {: rec:^ :}
   rec XREF-START {: start:n :}
   rec NDICT:UNITS-AT {: u:n :}
   start
   u 0<> if
      u NDICT:UNITS-MORE 0 ?do
         u i NDICT:UNIT-START {: s:n :}
         s start >=  s pc <= and if drop s then
      loop
   then
   {: at:n :}
   at >CELL @ $FFFFFFFF and RECORD-OPENS = if false exit then
   at >CELL @ $FFFFFFFFFFFF and DATA-CLEARS =
   at 6 + >CELL @ $FFFFFFFF and RECORD-OPENS =  and 0= ;
[then]
HB-TARGET-ARM64? [if]
: UNRECORDED? ( n n -- bool ) 2drop false ;
[then]

\ The word whose code a return address lies in, 0 when it lies in none. Its
\ table slot holds the word, -1 for none, or -1 less the word for a unit with
\ no frame record.
: WORD-OF ( n -- n ) {: ret:n :}
   ret 0 RETS PUT RETS VAL {: slot:^ :}
   slot @ -1 < if slot @ negate 1- exit then
   slot @ 0<> if slot @ 0 max exit then
   ret 1- OWNER {: ord:n :}
   ord 0< if -1 slot ! 0 exit then
   ord ORD-WORD {: w:n :}
   ret 1- ord UNRECORDED? if w 1+ negate else w then slot !
   w ;

\ Whether WORD-OF found a return address in a unit with no frame record.
: UNRECORDED-RET? ( n -- bool ) 0 RETS PUT RETS VAL @ -1 < ;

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

\ A frame record: [fp] the caller's record, [fp + 8] the return address into
\ the caller, and above it its own when that is a faulted unit's with no
\ record. The walk ends at a return address into no Habu word or a record not
\ above the last one.
: FRAME ( n n n -- n n n bool ) {: node:n last:n fp:n :}
   fp 0=  fp 7 and 0<>  or if node last fp false exit then
   fp CELL + >CELL @ {: ret:n :}
   ret WORD-OF {: w:n :}
   w 0= if node last fp false exit then
   node last w LINK
   ret UNRECORDED-RET? if  fp 2 cells + >CELL @ WORD-OF LINK  then
   {: n2:n l2:n :}
   fp >CELL @ {: next:n :}
   next fp <= if n2 l2 fp false exit then
   n2 l2 next true ;

: WALK ( n n n -- n ) begin FRAME 0= until drop drop ;

\ The node of the chain from ret, in the calling word, out through fp.
: CHAIN ( n n -- n ) {: ret:n fp:n :}
   0 0 ret WORD-OF LINK  fp WALK
   dup 0= if drop 0 0 INTERN then ;

: LIVE+! ( n n -- ) {: node:n bytes:n :}
   N-LIVE node + F-CELL {: live:^ :}
   live @ bytes + live !
   H-LIVE F-CELL @ bytes + H-LIVE F-CELL ! ;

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

\ The node of the span holding address p, 0 for none.
: SPAN-NODE ( n -- n ) {: p:n :}
   SPANS @ 0 ?do
      i SPAN >CELL @ p <=  p i SPAN CELL + >CELL @ <  and if
         i SPAN 2 cells + >CELL @ unloop exit
      then
   loop 0 ;

\ A heap entry: the block, its asked bytes, its home, its node.
: HEAP-DROP ( n -- ) {: p:n :}
   p 0 HEAP FIND {: a:n :}
   a 0= if exit then
   a CELL + >CELL @ {: bytes:n :}
   a 2 cells + >CELL @ {: home:n :}
   a 3 cells + >CELL @  bytes negate  LIVE+!
   home 0<> if home bytes LIVE+! then
   HEAP a REMOVE ;

: HEAP-ADD ( n n n n -- ) {: p:n bytes:n home:n node:n :}
   p HEAP-DROP
   p 0 HEAP PUT {: a:n :}
   bytes a CELL + >CELL !  home a 2 cells + >CELL !  node a 3 cells + >CELL !
   home 0<> if home bytes negate LIVE+! then
   node bytes LIVE+! ;

\ ---- snapshots ---------------------------------------------------------------

\ A snapshot's work areas, each AREA bytes of one NORESERVE reservation; an
\ area's pages are touched before smaps is read, so the reads find them resident.
$40000000 constant AREA
AREA 6 * constant WORK-RESERVE
AREA 4 * constant NAMES-OFF   \ the names' area, as a text offset
$10000 constant PM-BYTES
$C0606610 constant PM-SCAN    \ PAGEMAP_SCAN, linux/fs.h's _IOWR of struct pm_scan_arg
96 constant SCAN-BYTES        \ pm_scan_arg, twelve u64 fields
24 constant RGN-BYTES         \ page_region: start, end, categories
8 constant IS-PRESENT         \ PAGE_IS_PRESENT
16 constant IS-SWAPPED        \ PAGE_IS_SWAPPED
32 constant IS-ZERO           \ PAGE_IS_PFNZERO
\ A mapping: start, end, Rss bytes, its name's offset in the text, its length,
\ its shared bytes, its swap bytes.
56 constant VMA-BYTES
\ A container: kind, bytes, word, its name's offset in the text, its length.
40 constant CON-BYTES

\ The container kinds; a snapshot's containers sum to its Rss.
1  constant K-IMAGE       \ the engine's image file outside DATA, by path
2  constant K-DICT        \ the code region's dictionary band
3  constant K-CODE        \ the code region's code band
4  constant K-DATA        \ the DATA window below `here`
5  constant K-DATA-FREE   \ the DATA window from `here` up
6  constant K-TABLE       \ a DYNAMIC-BUFFER's owned pages, by its word
7  constant K-STACK
8  constant K-FILE        \ any other named mapping, by its name
9  constant K-HEAP        \ the brk heap's pages no live heap block holds
10 constant K-WORD        \ recorded anonymous memory's owned pages, by its leaf word
11 constant K-ANON        \ anonymous memory no recorded call holds
12 constant K-PROFILE     \ the profile's own file and index
13 constant K-SHARED      \ pages a forked child shares, neither owned nor a file's

SCRATCH-VARIABLE WBASE
SCRATCH-VARIABLE TXT-CAP    \ the text area's bytes touched
SCRATCH-VARIABLE VMA-CAP
SCRATCH-VARIABLE CON-CAP
SCRATCH-VARIABLE NVMA
SCRATCH-VARIABLE NCON
SCRATCH-VARIABLE PM-FD
SCRATCH-VARIABLE REMAIN     \ the Rss of the mapping in hand not yet given
SCRATCH-VARIABLE SWAP-HELD  \ IS-SWAPPED when the mapping in hand's swapped pages count, else 0
SCRATCH-VARIABLE IMG-OFF    \ the image's path in the text, its length
SCRATCH-VARIABLE IMG-LEN
SCRATCH-VARIABLE SNAP-RESIDENT  \ the last snapshot's Rss, in pages
SCRATCH-VARIABLE STATM-FD   \ /proc/self/statm, open while recording
SCRATCH-VARIABLE NAME-CAP   \ the names' area's bytes touched
SCRATCH-VARIABLE NAME-END   \ the names' area's bytes written
SCRATCH-VARIABLE RGN-CAP    \ the scan area's bytes touched

CAST: AS-ELEMENT ( n -- [ n -- n ] )

: TXT ( n -- n ) WBASE @ + ;
: VMAS ( -- n ) AREA WBASE @ + ;
: CONS ( -- n ) AREA 2 * WBASE @ + ;
: PMBUF ( -- n ) AREA 3 * WBASE @ + ;
: NAMES ( -- n ) NAMES-OFF WBASE @ + ;
\ PAGEMAP_SCAN's argument, then the page regions it answers.
: RGNS ( -- n ) AREA 5 * WBASE @ + ;
: CH ( n -- n ) TXT >BYTES c@ ;

\ The pages of [a, a + len) made resident.
: TOUCH ( n n -- ) {: a:n len:n :}
   len 0 ?do 0 a i + >BYTES c! PAGE @ +loop ;

\ An area's touched bytes cap, raised to at least need.
: ROOM ( n n n -- n ) {: base:n cap:n need:n :}
   need cap <= if cap exit then
   need AREA > if FULL then
   need cap 2 * max PAGE-UP AREA min {: to:n :}
   base cap +  to cap -  TOUCH
   to ;

: NO-PROC ( -- )
   s" hb: the memory profile cannot read /proc/self" EXIT-STATUS:IOERR die ;

\ One read into the text from offset at: at moved past it, and whether to read on.
: READ-STEP ( n n -- n bool ) {: fd:n at:n :}
   at TXT-CAP @ >= if at false exit then
   fd  at TXT >BYTES  TXT-CAP @ at - SPAN:MAKE OS-FILE:READ {: got:n :}
   got 0< if NO-PROC then
   got 0= if at false exit then
   at got + true ;

\ The file at path z read whole into the text: its length, whose room grows
\ and the read starts again while the file fills it.
: READ-ONCE ( ^u8 -- n ) {: z:^ :}
   z OS-FILE:OPEN-RD {: fd:n :}
   fd 0< if NO-PROC then
   0 begin fd swap READ-STEP 0= until
   fd OS-FILE:CLOSE ;

: READ-TXT ( ^u8 -- n ) {: z:^ :}
   begin z READ-ONCE dup TXT-CAP @ >= while
      drop  WBASE @ TXT-CAP @  TXT-CAP @ 2 * ROOM TXT-CAP !
   repeat ;

: HEX? ( n -- bool ) {: c:n :}
   c $30 >= c $39 <= and  c $61 >= c $66 <= and  or ;

\ The hex number at off, and the offset after it.
: READ-HEX ( n -- n n )
   0 swap begin dup CH HEX? while
      dup CH dup $61 >= if $57 else $30 then -  rot 4 lshift + swap 1+
   repeat ;

: BLANK? ( n -- bool ) dup $20 = swap $09 = or ;
: SKIP-SPACES ( n -- n ) begin dup CH BLANK? while 1+ repeat ;
: SKIP-FIELD ( n -- n )
   begin dup CH dup $20 <> swap $0A <> and while 1+ repeat SKIP-SPACES ;

\ The decimal number after the spaces at off.
: READ-DEC ( n -- n )
   SKIP-SPACES 0 swap begin dup CH dup $30 >= swap $39 <= and while
      dup CH $30 - rot 10 * + swap 1+
   repeat drop ;

\ The offset of the line after the one at off, len the text's.
: EOL ( n n -- n ) {: off:n len:n :}
   off begin dup len < if dup CH $0A <> else false then while 1+ repeat 1+ ;

: TXT= ( n str -- bool ) {: off:n s:str :}
   off TXT >BYTES s STR:LEN >str s STR:= ;

: VMA ( n -- n ) VMA-BYTES * VMAS + ;
: V@ ( n n -- n ) swap VMA + >CELL @ ;

\ A mapping's line at off, its name the line's rest after five fields.
: VMA-LINE ( n n -- ) {: off:n next:n :}
   VMAS VMA-CAP @  NVMA @ 1+ VMA-BYTES * ROOM VMA-CAP !
   NVMA @ VMA {: a:n :}
   off READ-HEX 1+ READ-HEX {: s:n e:n at:n :}
   at SKIP-SPACES SKIP-FIELD SKIP-FIELD SKIP-FIELD SKIP-FIELD {: name:n :}
   s a >CELL !  e a CELL + >CELL !  0 a 16 + >CELL !
   name a 24 + >CELL !  next 1- name - 0 max a 32 + >CELL !  0 a 40 + >CELL !
   0 a 48 + >CELL !
   NVMA @ 1+ NVMA ! ;

\ The kB figure after s on the line at off added to the last mapping's field at.
: VMA-KB ( n str n -- ) {: off:n s:str at:n :}
   off s TXT=  NVMA @ 0 >  and 0= if exit then
   NVMA @ 1- VMA at + >CELL {: f:^ :}
   off s STR:LEN + READ-DEC 1024 *  f @ +  f ! ;

\ The line at off, a mapping's, its Rss, its shared pages or its swap: the
\ next line's offset.
: PARSE-LINE ( n n -- n ) {: off:n len:n :}
   off len EOL {: next:n :}
   off CH HEX? if off next VMA-LINE then
   off s" Rss:" 16 VMA-KB
   off s" Shared_Clean:" 40 VMA-KB
   off s" Shared_Dirty:" 40 VMA-KB
   off s" Swap:" 48 VMA-KB
   next ;

\ The mappings smaps lists, each with its Rss.
: PARSE ( n -- ) {: len:n :}
   0 NVMA !
   0 begin dup len < while len PARSE-LINE repeat drop ;

: KB-LINE ( n n n str -- n n ) {: kb:n off:n len:n s:str :}
   off len EOL {: next:n :}
   off s TXT= if off s STR:LEN + READ-DEC 1024 * else kb then
   next ;

\ The kB figure on status's line named by s, in bytes.
: STATUS-KB ( n str -- n ) {: len:n s:str :}
   0 0 begin dup len < while len s KB-LINE repeat drop ;

\ ---- pagemap: present (bit 63) and owned (56) or a file's page (61), or
\ swapped (62) where SWAP-HELD says, as Rss counts; present and neither, shared
\ with a forked child

: OWNED? ( n -- bool ) {: e:n :}
   e 63 rshift 0<>  e 56 rshift 1 and  e 61 rshift 1 and  or 0<>  and
   e 62 rshift 1 and 0<>  SWAP-HELD @ 0<>  and  or ;

: SHARED? ( n -- bool ) {: e:n :}
   e 63 rshift 0<>  e 56 rshift 1 and  e 61 rshift 1 and  or 0=  and ;

: COUNTS? ( n bool -- bool ) {: e:n shared:bool :}
   shared if e SHARED? else e OWNED? then ;

\ The owned, or shared, pages among k from page p on.
: CHUNK ( n n bool -- n ) {: p:n k:n shared:bool :}
   PM-FD @  PMBUF >BYTES  k 8 *  p 8 *  OS-FILE:PREAD  k 8 * <> if NO-PROC then
   0 k 0 ?do PMBUF i cells + >CELL @ shared COUNTS? if 1+ then loop ;

\ The owned, or shared, pages among count from page p on.
: RUN ( n n bool -- n ) {: p:n count:n shared:bool :}
   PM-BYTES 8 / {: step:n :}
   0 count 0 ?do  p i +  count i - step min  shared CHUNK +  step +loop ;

\ Writes the pm_scan_arg asking for the present, or SWAP-HELD's swapped, pages
\ from lo to hi that are not the zero page, its regions filling the rest of the
\ scan area's touched bytes.
: SCAN-ARG! ( n n -- ) {: lo:n hi:n :}
   RGNS {: a:n :}
   SCAN-BYTES a >CELL !  0 a 8 + >CELL !  lo a 16 + >CELL !  hi a 24 + >CELL !
   0 a 32 + >CELL !  a SCAN-BYTES + a 40 + >CELL !
   RGN-CAP @ SCAN-BYTES - RGN-BYTES / a 48 + >CELL !  0 a 56 + >CELL !
   IS-ZERO a 64 + >CELL !  IS-ZERO a 72 + >CELL !
   IS-PRESENT SWAP-HELD @ or {: held:n :}
   held a 80 + >CELL !  held a 88 + >CELL ! ;

: ASK-SCAN ( -- n ) PM-FD @ PM-SCAN RGNS >BYTES ioctl ;

\ One PAGEMAP_SCAN from lo to hi: its regions' owned, or shared, pages, and hi,
\ or, when they fill their room, the last one's end: walk_end can lag them.
: SCAN-STEP ( n n bool -- n n ) {: lo:n hi:n shared:bool :}
   lo hi SCAN-ARG!
   ASK-SCAN {: got:n :}
   got 0< if NO-PROC then
   0 got 0 ?do
      RGNS SCAN-BYTES + i RGN-BYTES * + {: r:n :}
      r >CELL @ PAGE @ /  r CELL + >CELL @ r >CELL @ - PAGE @ /  shared RUN +
   loop
   got  RGNS 48 + >CELL @  <> if hi exit then
   RGNS SCAN-BYTES + got 1- RGN-BYTES * + CELL + >CELL @
   RGNS RGN-CAP @  RGN-CAP @ 2 * AREA min  ROOM RGN-CAP ! ;

\ The owned, or shared, bytes in the pages [lo, hi) touches.
: SCAN ( n n bool -- n ) {: lo:n hi:n shared:bool :}
   hi lo <= if 0 exit then
   hi PAGE-UP {: end:n :}
   0  lo PAGE @ negate and
   begin dup end < while end shared SCAN-STEP >r + r> repeat
   drop PAGE @ * ;

: PAGES ( n n -- n ) false SCAN ;
: SHARED-IN ( n n -- n ) true SCAN ;

\ ---- containers --------------------------------------------------------------

: CON ( n -- n ) CON-BYTES * CONS + ;

: SAME-CON? ( n n n n n -- bool ) {: i:n kind:n w:n noff:n nlen:n :}
   i CON {: a:n :}
   a >CELL @ kind <>  a 16 + >CELL @ w <> or  a 32 + >CELL @ nlen <> or
   if false exit then
   nlen 0= if true exit then
   a 24 + >CELL @ TXT >BYTES nlen >str  noff TXT >BYTES nlen >str  STR:= ;

\ bytes added to the container of kind, word and name.
: CON+ ( n n n n n -- ) {: bytes:n kind:n w:n noff:n nlen:n :}
   bytes 0= if exit then
   NCON @ 0 ?do
      i kind w noff nlen SAME-CON? if
         i CON CELL + >CELL dup @ bytes + swap !  unloop exit
      then
   loop
   CONS CON-CAP @  NCON @ 1+ CON-BYTES * ROOM CON-CAP !
   NCON @ CON {: a:n :}
   kind a >CELL !  bytes a CELL + >CELL !  w a 16 + >CELL !
   noff a 24 + >CELL !  nlen a 32 + >CELL !
   NCON @ 1+ NCON ! ;

\ Owned bytes found in the mapping in hand, given while its Rss lasts.
: GIVE ( n -- n ) REMAIN @ min dup REMAIN @ swap - REMAIN ! ;

\ The word of node's chain that called the primitive.
: LEAF ( n -- n )
   begin dup N-PARENT + F-CELL @ dup 0<> while nip repeat drop
   N-WORD + F-CELL @ ;

\ An entry brought to 0 is removed: its 0 last cell would read as empty.
: RES+ ( n n -- ) {: node:n bytes:n :}
   bytes 0= if exit then
   node 0 RES PUT {: a:n :}
   a RES VAL {: v:^ :}
   v @ bytes + v !
   v @ 0= if RES a REMOVE then ;

\ Span i's owned pages within [lo, hi): to its named table, else to its node.
: SPAN-IN ( n n n -- ) {: lo:n hi:n i:n :}
   i SPAN {: a:n :}
   a >CELL @ {: s:n :}
   s lo max  a CELL + >CELL @ PAGE-UP hi min  PAGES GIVE {: bytes:n :}
   bytes 0= if exit then
   s 0 TBL FIND {: t:n :}
   t 0<> if t 2 cells + >CELL @ 0 > if
      bytes K-TABLE 0  t CELL + >CELL @  t 2 cells + >CELL @  CON+ exit
   then then
   a 2 cells + >CELL @ {: node:n :}
   node bytes RES+
   bytes K-WORD  node LEAF  0 0 CON+ ;

\ The owned bytes of [s, e): of a page that counts, only the bytes inside it.
: BYTES-IN ( n n -- n ) {: s:n e:n :}
   e s <= if 0 exit then
   s e PAGES {: all:n :}
   e PAGE-UP  s PAGE @ negate and -  all = if e s - exit then
   all
   s s 1+ PAGES 0<> if s PAGE @ 1- and - then
   e 1- e PAGES 0<> if e negate PAGE @ 1- and - then ;

\ Heap entry a's owned bytes within [lo, hi), to its node: from its home's
\ resident bytes and container, at most what the home holds, else by GIVE.
: BLOCK-IN ( n n n -- ) {: lo:n hi:n a:n :}
   HEAP a USED? 0= if exit then
   a >CELL @ {: p:n :}
   p lo max  p a CELL + >CELL @ + hi min  BYTES-IN {: in:n :}
   in 0= if exit then
   a 2 cells + >CELL @ {: home:n :}
   home 0= if in GIVE else
      home 0 RES FIND  dup 0<> if RES VAL @ then  in min
   then {: bytes:n :}
   bytes 0= if exit then
   home 0<> if
      home bytes negate RES+
      bytes negate K-WORD  home LEAF  0 0 CON+
   then
   a 3 cells + >CELL @ {: node:n :}
   node bytes RES+
   bytes K-WORD  node LEAF  0 0 CON+ ;

: BLOCKS-IN ( n n -- ) {: lo:n hi:n :}
   HEAP SLOTS 0 ?do lo hi HEAP i ENTRY BLOCK-IN loop ;

\ The profile's own anonymous pages within [lo, hi).
: OWN-IN ( n n n n -- n ) {: lo:n hi:n a:n len:n :}
   a lo max  a len + hi min  PAGES ;

: TABLE-OWN ( n n n -- n ) {: lo:n hi:n t:n :}
   lo hi  t T-BASE T@  t T-BYTES  OWN-IN ;

: PROFILE-IN ( n n -- n ) {: lo:n hi:n :}
   lo hi IBASE @ I-BYTES OWN-IN
   lo hi SBASE @  SPANS @ SPAN-BYTES * CELL +  OWN-IN +
   lo hi RETS TABLE-OWN +  lo hi ORDS TABLE-OWN +  lo hi KIDS TABLE-OWN +
   lo hi HEAP TABLE-OWN +  lo hi RES TABLE-OWN +  lo hi TBL TABLE-OWN +
   lo hi WBASE @ TXT-CAP @ OWN-IN +
   lo hi VMAS VMA-CAP @ OWN-IN +
   lo hi CONS CON-CAP @ OWN-IN +
   lo hi PMBUF PM-BYTES OWN-IN +
   lo hi RGNS RGN-CAP @ OWN-IN +
   lo hi NAMES NAME-CAP @ OWN-IN + ;

\ An anonymous mapping, with the bytes smaps counts shared in it.
: ANON ( n n n -- ) {: lo:n hi:n shared:n :}
   SPANS @ 0 ?do lo hi i SPAN-IN loop
   lo hi BLOCKS-IN
   lo hi PROFILE-IN GIVE K-PROFILE 0 0 0 CON+
   shared GIVE K-SHARED 0 0 0 CON+
   REMAIN @ K-ANON 0 0 0 CON+ ;

: WITHIN? ( n n n -- bool ) {: x:n lo:n len:n :} x lo >=  x lo len + < and ;
: HERE-N ( -- n ) here BYTE-VIEW NULL-PTR BYTE-VIEW - ;

\ The code region's read-write view, which holds its pages a second time.
: ALIAS ( -- n ) dbase@  DATA-VA REGION-ALIAS:DELTA-CELL + >CELL @  + ;

\ A view of the code region at base: its dictionary band, then its code band.
: BANDS ( n n n -- ) {: s:n e:n base:n :}
   s  e base CODE:START dbase@ - + min  PAGES GIVE K-DICT 0 0 0 CON+
   s e SHARED-IN GIVE K-SHARED 0 0 0 CON+
   REMAIN @ K-CODE 0 0 0 CON+ ;

\ Mapping i's Rss given to its containers.
: TILE ( n -- ) {: i:n :}
   i 0 V@ {: s:n :}  i 1 cells V@ {: e:n :}
   i 3 cells V@ {: noff:n :}  i 4 cells V@ {: nlen:n :}
   i 2 cells V@ REMAIN !
   \ pagemap shows a page being moved as swapped, smaps counts it in Rss: with no Swap, each is one.
   i 6 cells V@ 0= if IS-SWAPPED else 0 then SWAP-HELD !
   s FBASE @ FILE-RESERVE WITHIN? if REMAIN @ K-PROFILE 0 0 0 CON+ exit then
   s dbase@ CODE:END dbase@ - WITHIN? if s e dbase@ BANDS exit then
   s ALIAS CODE:END dbase@ - WITHIN? if s e ALIAS BANDS exit then
   s DATA-VA DATA-SIZE WITHIN? if
      s  e HERE-N PAGE-UP min  PAGES GIVE K-DATA 0 0 0 CON+
      s e SHARED-IN GIVE K-SHARED 0 0 0 CON+
      REMAIN @ K-DATA-FREE 0 0 0 CON+ exit
   then
   nlen 0= if s e  i 5 cells V@  ANON exit then
   noff s" [heap]" TXT= if s e BLOCKS-IN  REMAIN @ K-HEAP 0 0 0 CON+ exit then
   noff s" [stack]" TXT= if REMAIN @ K-STACK 0 0 0 CON+ exit then
   nlen IMG-LEN @ =  noff TXT >BYTES nlen >str  IMG-OFF @ TXT >BYTES nlen >str  STR:=  and if
      REMAIN @ K-IMAGE 0 noff nlen CON+ exit
   then
   REMAIN @ K-FILE 0 noff nlen CON+ ;

\ The image's path: the name of the mapping that holds the engine's text.
: IMAGE ( -- )
   DATA-VA RBASE-CELL + >CELL @ {: text:n :}
   0 IMG-LEN !
   NVMA @ 0 ?do
      text  i 0 V@  i 1 cells V@ over -  WITHIN? if
         i 3 cells V@ IMG-OFF !  i 4 cells V@ IMG-LEN !
      then
   loop ;

\ The len bytes at a written after the names: their text offset.
: NAME+ ( ^u8 n -- n ) {: a:^ len:n :}
   NAMES NAME-CAP @  NAME-END @ len +  ROOM NAME-CAP !
   a  NAMES NAME-END @ + >BYTES  len BYTE-COPY
   NAME-END @ NAMES-OFF +  len NAME-END +! ;

\ Record ord names table entry e (base, the name's offset and length, -1
\ before a record names it).
: NAMED ( n n -- ) {: e:n ord:n :}
   ord ORD-WORD FBASE @ + {: w:n :}
   w W-LEN + >CELL @ {: len:n :}
   w W-NAME + >BYTES len NAME+  e CELL + >CELL !
   len  e 2 cells + >CELL ! ;

\ Record i's table, when it is a DYNAMIC-BUFFER's head whose base starts a span.
: TABLE-REC ( n -- ) {: i:n :}
   i XREF-REC {: rec:^ :}
   rec XREF-RETIRED? if exit then
   rec XREF-FLAGS DNAME-BUFFER and 0= if exit then
   rec XREF-START {: entry:n :}
   entry 0= if exit then
   0 entry AS-ELEMENT execute 0 TBL FIND {: e:n :}
   e 0= if exit then
   e i NAMED ;

\ Span i's start, which no buffer's record names yet.
: SPAN-BASE ( n -- ) {: i:n :}
   i SPAN >CELL @ 0 TBL PUT {: e:n :}
   -1 e 2 cells + >CELL ! ;

: TABLES ( -- )
   TBL EMPTY  0 NAME-END !
   SPANS @ 0 ?do i SPAN-BASE loop
   ndict@ 0 ?do i TABLE-REC loop ;

\ ---- the snapshot record ------------------------------------------------------

7 cells constant S-HEAD    \ used, rss, hwm, live, events, containers, nodes
: CON-SIZE ( n -- n ) CON 32 + >CELL @ 7 + -8 and 4 cells + ;

: SNAP-SIZE ( -- n )
   S-HEAD  NCON @ 0 ?do i CON-SIZE + loop  RES T-COUNT T@ 2 * cells + ;

\ Whether slot i holds neither the last snapshot nor the peak.
: FREE? ( n -- bool )
   H-SLOTS swap cells + F-CELL @ {: at:n :}
   at 0=  at H-LAST F-CELL @ <>  at H-PEAK F-CELL @ <> and  or ;

\ Slot i's record, with room for a payload of size bytes: a new record, twice
\ that, when it has none or too little.
: FIT ( n n -- n ) {: i:n size:n :}
   H-SLOTS i cells + F-CELL {: slot:^ :}
   slot @ {: at:n :}
   at 0<> if at 8 + F-CELL @ size >= if at exit then then
   size 2 * 16 + 7 + -8 and {: len:n :}
   len F-TAKE {: new:n :}
   T-SNAP new F-CELL !  len 16 - new 8 + F-CELL !
   new len F-COMMIT
   new slot !  new ;

\ The record a snapshot of size bytes is written to: one of three, never the
\ last's or the peak's, so a kill while it is written loses neither.
: SPARE ( n -- n ) {: size:n :}
   0 FREE? if 0 size FIT exit then
   1 FREE? if 1 size FIT exit then
   2 size FIT ;

: PUT-CELL ( n n -- n ) over F-CELL ! CELL + ;

: CON-OUT ( n n -- n ) {: at:n i:n :}
   i CON {: a:n :}
   at  a >CELL @ PUT-CELL  a CELL + >CELL @ PUT-CELL  a 16 + >CELL @ PUT-CELL
   a 32 + >CELL @ {: nlen:n :}
   nlen PUT-CELL {: to:n :}
   a 24 + >CELL @ TXT >BYTES  FBASE @ to + >BYTES  nlen BYTE-COPY
   to nlen + 7 + -8 and ;

: RES-OUT ( n n -- n ) {: at:n i:n :}
   RES i ENTRY {: a:n :}
   RES a USED? 0= if at exit then
   at  a >CELL @ PUT-CELL  a CELL + >CELL @ PUT-CELL ;

: WRITE-SNAP ( n n -- ) {: rss:n hwm:n :}
   SNAP-SIZE {: size:n :}
   size SPARE {: rec:n :}
   rec 16 +  size PUT-CELL  rss PUT-CELL  hwm PUT-CELL  H-LIVE F-CELL @ PUT-CELL
   H-EVENTS F-CELL @ PUT-CELL  NCON @ PUT-CELL  RES T-COUNT T@ PUT-CELL
   NCON @ 0 ?do i CON-OUT loop
   RES SLOTS 0 ?do i RES-OUT loop drop
   rec H-LAST F-CELL !
   H-PEAK F-CELL @ {: peak:n :}
   peak 0=  if true else rss  peak 24 + F-CELL @ >= then
   if rec H-PEAK F-CELL ! then ;

: SMAPS-Z ( -- ^u8 ) s\" /proc/self/smaps\z" STR:DATA ;
: STATUS-Z ( -- ^u8 ) s\" /proc/self/status\z" STR:DATA ;
: PAGEMAP-Z ( -- ^u8 ) s\" /proc/self/pagemap\z" STR:DATA ;
: STATM-Z ( -- ^u8 ) s\" /proc/self/statm\z" STR:DATA ;

\ The process's resident pages, statm's second field. Its pread overwrites
\ the text, which holds nothing between snapshots.
: RESIDENT ( -- n )
   STATM-FD @  0 TXT >BYTES  256  0 OS-FILE:PREAD  1 < if NO-PROC then
   0 SKIP-FIELD READ-DEC ;

\ Reads the process's mappings and their pages, and writes the containers
\ that tile its Rss and each node's owned resident bytes.
: SNAPSHOT ( -- )
   TABLES  RES EMPTY
   VMAS VMA-CAP @  NVMA @ 2 * VMA-BYTES * ROOM VMA-CAP !
   CONS CON-CAP @  NCON @ 2 * CON-BYTES * ROOM CON-CAP !
   0 NCON !
   PAGEMAP-Z OS-FILE:OPEN-RD PM-FD !
   PM-FD @ 0< if NO-PROC then
   STATUS-Z READ-TXT s" VmHWM:" STATUS-KB {: hwm:n :}
   SMAPS-Z READ-TXT PARSE
   IMAGE
   0  NVMA @ 0 ?do i TILE  i 2 cells V@ + loop {: rss:n :}
   PM-FD @ OS-FILE:CLOSE
   rss PAGE @ / SNAP-RESIDENT !
   rss hwm WRITE-SNAP ;

\ 9/8 keeps the peak record at least 8/9 of the most resident pages any
\ event saw.
: DUE? ( -- bool ) RESIDENT  SNAP-RESIDENT @ 9 * 8 /  > ;

\ Whether [lo, hi) holds no recorded span: a munmap of it releases memory
\ mapped before START, or none.
: STRAY? ( n n -- bool ) {: lo:n hi:n :}
   SPANS @ 0 ?do
      i SPAN >CELL @ hi <  lo i SPAN CELL + >CELL @ <  and
      if false unloop exit then
   loop true ;

: RECORD ( n n n n n n n n n n -- )
   {: kind:n a0:n a1:n a2:n a3:n a4:n a5:n ans:n ret:n fp:n :}
   1 H-EVENTS F-CELL +!
   kind PROVIDED-XT:MEM-MUNMAP = if
      a0  a0 a1 PAGE-UP +  STRAY? if 1 H-STRAY F-CELL +! then
      a0  a0 a1 PAGE-UP +  CUT exit
   then
   kind PROVIDED-XT:MEM-FREE = if a0 HEAP-DROP exit then
   kind PROVIDED-XT:MEM-BLOCK =  a1 0=  and if a0 HEAP-DROP exit then
   kind PROVIDED-XT:MEM-REALLOC = if
      a0 HEAP-DROP  ans 0= if exit then
   then
   kind PROVIDED-XT:MEM-MREMAP = if a0  a0 a1 PAGE-UP +  CUT then
   ret fp CHAIN {: node:n :}
   kind PROVIDED-XT:MEM-MAP-ANON = if ans a0 node MAPPED exit then
   kind PROVIDED-XT:MEM-MMAP = if ans a1 node MAPPED exit then
   kind PROVIDED-XT:MEM-MREMAP = if ans a2 node MAPPED exit then
   kind PROVIDED-XT:MEM-CALLOC = if ans a0 a1 * 0 node HEAP-ADD exit then
   kind PROVIDED-XT:MEM-BLOCK = if a0 a1 a0 SPAN-NODE node HEAP-ADD exit then
   ans a1 0 node HEAP-ADD ;

\ PROVIDED-XT:MEMORY-CELL's word.
: HOOK ( n n n n n n n n n n -- )
   MINE? if LOCKED? else false then if
      RECORD  DUE? if SNAPSHOT then  UNLOCK exit
   then
   drop drop drop drop drop drop drop drop drop drop ;

: ENDED ( -- )
   MINE? 0= if exit then
   LOCKED? if SNAPSHOT UNLOCK then
   1 H-ENDED F-CELL ! ;

: STAMP ( -- ) ENGINE-ID:KEY$ {: key:str :}
   key STR:LEN STAMP-CAP min {: len:n :}
   len H-STAMP-LEN F-CELL !
   key STR:DATA  H-STAMP FBASE @ + >BYTES  len BYTE-COPY ;

\ A kernel before Linux 6.7 has no PAGEMAP_SCAN and answers ENOTTY.
\ Any other failure is a defect in Habu.
: SCAN-CHECK ( -- )
   PAGEMAP-Z OS-FILE:OPEN-RD PM-FD !
   PM-FD @ 0< if NO-PROC then
   RGNS  RGNS PAGE @ +  SCAN-ARG!
   ASK-SCAN 0< if
      FS:ERRNO {: e:n :}
      e OS-FILE:ENOTTY = if
         s" hb: the memory profile needs Linux 6.7's PAGEMAP_SCAN" EXIT-STATUS:UNAVAILABLE die
      then
      2 s" hb: the memory profile's PAGEMAP_SCAN failed with errno " write drop
      e FMT:INT$ EXIT-STATUS:INTERNAL die
   then
   PM-FD @ OS-FILE:CLOSE ;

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
   WORK-RESERVE RESERVE {: wk:n :}
   ix -1 =  sp -1 = or  wk -1 = or if FULL then
   f FBASE !  fd FD-N !  FILE-STEP FSIZE !  ix IBASE !  sp SBASE !  wk WBASE !
   MUTEX OS-TASK:LOCK-INIT
   STATM-Z OS-FILE:OPEN-RD {: sm:n :}
   sm 0< if NO-PROC then
   sm >FD FD:FD-CLOEXEC!  sm STATM-FD !
   PMBUF PM-BYTES TOUCH
   RGNS 0 PAGE @ ROOM RGN-CAP !
   SCAN-CHECK
   WBASE @ 0 $10000 ROOM TXT-CAP !
   RETS 16 1 TABLE  ORDS 16 1 TABLE  KIDS 8 0 TABLE  HEAP 32 1 TABLE
   RES 16 1 TABLE  TBL 24 1 TABLE
   H-BYTES H-USED F-CELL !
   MAGIC H-MAGIC F-CELL !
   getpid PID !
   ['] HOOK data-base PROVIDED-XT:MEMORY-CELL + xt!
   STAMP
   [: ENDED ;] AT-EXIT:ADD
   true ;

;package
