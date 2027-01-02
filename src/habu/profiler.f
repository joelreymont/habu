\ profiler.f - the sampling profiler's typed words, package PROFILER: typed
\ Habu baked into every native build and compiled by its tier 0, reading and
\ writing the band and the arena laid out below.
\ STORAGE CLASS. PROCESS-WIDE: the band is in the main DATA at a fixed
\ address, the top of the region, and the arena whose base the band holds is
\ mapped once per process.
require src/core/exit-status.f
require src/habu/prof-abi.f
require src/lib/ffi-abi.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/os-limit.f
require src/compiler/native/dict.f
HB-TARGET-LINUX? [if] require src/habu/memory-profiler.f [then]

package PROFILER
using PROF-ABI
private
EXPORT BOOT:DICT-RECORDS

0  constant PROF-TOT        \ sample intervals elapsed: each sample weighs the intervals since ARN-LAST
8  constant PROF-LIM        \ report + exit(EXIT-STATUS:PROF-LIMIT) at this many,
                            \ 0 = sample until prof-off
16 constant PROF-OTHER      \ Habu-code samples outside any dict word (main loop, helpers)
24 constant PROF-FOREIGN    \ samples in a context that is not Habu code, charged to no word
32 constant PROF-DBASE      \ the dictionary base, recorded by prof-on
40 constant PROF-ARENA      \ the profiler arena, mapped once per process
48 constant PROF-ARMED      \ the clock: ARMED-RUNS, ARMED-HELD, or 0 while stopped
1  constant ARMED-RUNS      \ the timer runs and the handler counts each tick
2  constant ARMED-HELD      \ a word holding the control lock stopped the timer to start it again
\ On Darwin a tick can arrive after setitimer has disarmed the timer (5 of 1000
\ stops under 48 busy loops), so SAMPLE counts only at ARMED-RUNS.
56 constant PROF-IN         \ the handlers between their increment and decrement, on any thread;
                            \ a word that leaves ARMED-RUNS waits for 0
\ The public control words' ticket lock: words run in the order they asked.
64 constant PROF-CTL-NEXT   \ the next ticket to hand out
72 constant PROF-CTL-SERVE  \ the ticket that may run; only its holder writes it

\ The arena, mapped once per process: every table sits at a build-time offset
\ from PROF-ARENA. A dictionary walk cost 240,021 instructions per tick at ndict 15,835.
240 constant ARN-HDR        \ arena header bytes, then the caller table
0  constant ARN-COUNT       \ index entries
8  constant ARN-LO          \ lowest code address in the index
16 constant ARN-HI          \ one past the highest
24 constant ARN-NDICT       \ the record count the index was built from
32 constant ARN-NEW         \ deferred samples a sync found no live record for
40 constant ARN-DROP        \ caller edges dropped: the probe window was full
48 constant ARN-FRAMES      \ caller frames attributed out of the machine stack
56 constant ARN-WALK        \ cells a sample's walk off the main stack may read
64 constant ARN-USEC        \ sampling interval in microseconds, 0 = the 1000 default
72 constant ARN-SPILL       \ new-code samples the deferred buffer had no room for
80 constant ARN-DEFER       \ deferred slots waiting for the next report to name them
88 constant ARN-OLDHI       \ the high mark before a rebuild: what the handler could name
96 constant ARN-IDS         \ profile identities issued this session, at most DICT-RECORDS
104 constant ARN-CHUNKS      \ linked chunks holding copied names
\ prof-on leaves both 0 when the host does not say the owner's stack: no SP lies in [0, 0).
112 constant ARN-STACK-TOP   \ the owner's stack top
120 constant ARN-STACK-LOW   \ its lowest address
128 constant ARN-LAST        \ mono-ns at the last sample, or at arming
136 constant ARN-TICKS       \ the sampling interval in nanoseconds, at least 1000
144 constant ARN-SEQ         \ the stamps' serial: each sample taken or replayed adds one
152 constant ARN-FCALLED     \ the weight of foreign samples charged to a calling word
160 constant ARN-CARRY       \ nanoseconds elapsed and not yet counted; a hold can lift it past ARN-TICKS
168 constant ARN-OWNER       \ the thread pointer of the thread that ran prof-on
176 constant ARN-OWNER-TID   \ that thread's kernel handle (Mach thread port, Linux tid), 0 for none
\ A task has its own DATA region, so the handler tells the owner's Habu code by
\ this, not by DATA-VA.
184 constant ARN-OWNER-DATA  \ the owner's DATA (x20 on aarch64, r13 on x86-64)
192 constant ARN-TIMER       \ the owner's timer id, held while ARN-OWNER-TID is non-zero
\ The index is a mapping of its own, entries then as many for the sort's second
\ half, sized at each build for the code units it maps.
200 constant ARN-IDX-AT      \ the index's address, 0 before the first build
208 constant ARN-IDX-CAP     \ the entries it has room for
216 constant ARN-ORDS        \ one past the highest ordinal given an ID this session
\ The qualifier table is a mapping SNAPSHOT makes and releases.
224 constant ARN-QUAL-AT
232 constant ARN-QUAL-MASK   \ its slots less one
32 constant PROF-ENT        \ index entry bytes
0  constant ENT-START
8  constant ENT-END
16 constant ENT-IDX         \ stable profile ID, which owns the counter
24 constant ENT-INCL        \ inclusive samples since the last rebuild, folded by it

$10000 constant PROF-CALL-SLOTS
$FFFF  constant PROF-CALL-MASK          \ the slot index, PROF-CALL-SLOTS wide
32 constant PROF-REC-BITS               \ a caller-table key's halves: an ID each, or the caller's
$FFFFFFFF constant PROF-REC-MASK        \ PROF-CALLER-NONE
DICT-RECORDS constant PROF-CALLER-NONE  \ no ID reaches it: the unknown caller
24 constant PROF-CALL-ENT               \ key+1, the count, then the ARN-SEQ that last counted it
8  constant PROF-CALL-PROBE
$9E3779B97F4A7C15 constant PROF-HASH    \ golden-ratio multiplier; the top 16 bits index
64 constant PROF-WALK-CELLS             \ off the owner's stack: the walk's reach, in cells
$FFF constant PROF-PAGE-MASK            \ off the owner's stack: never past SP's 4 KiB block
$800000 constant PROF-STACK-BYTES       \ the main stack's limit when getrlimit has none
\ A deferred sample is eight cells. A 92-second self-build at 1 kHz put 13,991
\ of 92,000 samples here, so $40000 slots hold about eighteen such builds.
\ Four records' return addresses name a caller's caller past two entry units
\ (REPLAY-CALLER), each of which only calls its own word's body.
64 constant PROF-DEFER-ENT              \ pc, then:
8  constant PROF-SLOT-LINK              \ aarch64: x30; x86-64: [rsp]
16 constant PROF-SLOT-NEXT              \ x86-64: [rsp + 8]; aarch64: 0
24 constant PROF-SLOT-FRAME             \ the first frame record's return address, 0 for none
32 constant PROF-SLOT-OUTER             \ the second's, 0 for none
40 constant PROF-SLOT-THIRD             \ the third's, 0 for none
48 constant PROF-SLOT-FOURTH            \ the fourth's, 0 for none
56 constant PROF-SLOT-WEIGHT
$40000 constant PROF-DEFER-SLOTS
64 constant PROF-ROWS                   \ rows one report prints: enough that a compiler phase's roots,
                                        \ which carry a large inclusive share on a small exclusive one, reach the report
5  constant PROF-CALLERS                \ caller lines under each row: the top few, not every one
PROF-CALL-SLOTS PROF-CALL-ENT * constant ARN-CALL-BYTES
32 constant PROF-QUAL-BITS
PROF-DEFER-SLOTS PROF-DEFER-ENT * constant ARN-DEF-BYTES
ARN-HDR constant ARN-CALL                      \ the caller table
ARN-CALL ARN-CALL-BYTES + constant ARN-DEF     \ the deferred samples
ARN-DEF ARN-DEF-BYTES + constant ARN-BYTES
\ An ID keeps its copied name after its ordinal is reused; RID-OWNER -1 marks
\ a trimmed or reclaimed record, which has no index entry.
40 constant PROF-ID-ENT
0  constant RID-OWNER
8  constant RID-NAME
16 constant RID-LEN
24 constant RID-START
32 constant RID-END
\ The tables with an entry for each ID or ordinal the dictionary's range holds,
\ PROF-REC-BYTES in all, at their offsets in the band. Their pages are sparse:
\ no word may loop over the entries a session has not used.
DICT-RECORDS cells constant TAB-BYTES
PROF-STATE-BYTES constant TAB-CNT              \ exclusive samples, one per ID
TAB-CNT TAB-BYTES + constant TAB-INCL          \ inclusive samples, one per ID
TAB-INCL TAB-BYTES + constant TAB-STAMP        \ the sample serial each ID was last counted in
TAB-STAMP TAB-BYTES + constant TAB-LIVE        \ each ordinal's ID plus one, 0 for none
TAB-LIVE TAB-BYTES + constant TAB-RECS         \ each ID's record
\ Exact-length name copies live in mmap chunks linked from ARN-CHUNKS. A name
\ larger than the ordinary chunk gets a chunk large enough for that name.
$10000 constant PROF-NAME-CHUNK
0  constant CHUNK-NEXT
8  constant CHUNK-USED
16 constant CHUNK-LEN
24 constant CHUNK-DATA

CAST: N>CELL ( n -- ^n )

DATA-VA DATA-SIZE PROF-BAND-AT constant BAND

\ During a build DATA-VA is not the target's DATA, so these are the target's.
target
: BAND-CELL ( n -- ^n ) BAND + N>CELL ;
: ARENA-CELL ( n -- ^n ) PROF-ARENA BAND-CELL @ + N>CELL ;

public

\ fork() leaves the child's timer off; the counts stay for a report. The owner's
\ handle is cleared, never released: a Mach port name is the parent's.
: CHILD-RESET ( -- )
   0 PROF-IN BAND-CELL atomic!
   0 PROF-ARMED BAND-CELL atomic!
   PROF-CTL-NEXT BAND-CELL @ PROF-CTL-SERVE BAND-CELL atomic!
   PROF-ARENA BAND-CELL @ 0<> if
      0 ARN-OWNER ARENA-CELL atomic!
      0 ARN-OWNER-TID ARENA-CELL atomic!
   then ;
host

\ THE TABLES. The index holds ARN-COUNT entries sorted by start; FIND's binary
\ search takes the last entry whose start is at or below pc, which names pc
\ only when pc is below its end. EDGE keys a (callee ID, caller ID) pair as
\ id << PROF-REC-BITS | caller, plus one so no key is 0, an empty slot; the
\ top 16 bits of key * PROF-HASH pick the first slot, and the next
\ PROF-CALL-PROBE - 1 slots, wrapping, are probed in turn. A pair that finds
\ neither its key nor an empty slot adds its weight to ARN-DROP. A sample
\ counts once in an entry's inclusive count and once in a pair's: the ID's or
\ the slot's stamp is set to ARN-SEQ, the sample's serial, and a stamp already
\ equal to it is a word or a pair the walk met twice. The caller table and
\ the deferred samples have fixed sizes, which bound a sample's work; a
\ report states what they dropped. FIND, EDGE, INCL-ONCE and
\ DEFER-SAMPLE run in a sample, with the region register zero: they use no
\ return stack, do loop, throw or region cell. Addresses are below 2^63, so the
\ signed order is theirs.
private
target

: ARENA@ ( n -- n ) ARENA-CELL @ ;
: ARENA! ( n n -- ) ARENA-CELL ! ;
: ARENA+! ( n n -- ) ARENA-CELL +! ;

\ Index entry i and the cell at a field offset of an entry.
: IDX-ENTRY ( n -- n ) PROF-ENT * ARN-IDX-AT ARENA-CELL @ + ;
: ENT-FIELD ( n n -- ^n ) + N>CELL ;
: ENT-ID@ ( n -- n ) ENT-IDX ENT-FIELD @ ;

\ How many entries start at or below pc.
: UPPER-BOUND ( n -- n )
   {: pc:n :}
   0 IDX-ENTRY ENT-START + {: base:n :}
   0 ARN-COUNT ARENA@
   begin 2dup < while
      2dup + 1 rshift
      dup PROF-ENT * base + N>CELL @ pc > if
         nip
      else
         rot drop 1+ swap
      then
   repeat
   drop ;

: INDEXED? ( n -- bool )
   {: pc:n :}
   ARN-COUNT ARENA@ 0<>
   pc ARN-LO ARENA@ >= and
   pc ARN-HI ARENA@ < and ;

: FIND ( n -- n )
   {: pc:n :}
   pc INDEXED? 0= if 0 exit then
   pc UPPER-BOUND dup 0= if exit then
   1- IDX-ENTRY dup ENT-END ENT-FIELD @ pc > if exit then
   drop 0 ;

HB-TARGET-ARM64? 0= [if]
\ THE RETURN ADDRESS on x86-64 of the word whose indexed unit pc lies in: at
\ [rsp] in a unit with no frame record, up to and at its push rbp, and where
\ pc leaves a closed record (a ret, a jump to a unit's start or a ret byte, a
\ jump through a register right after a leave or pop rbp); at [rsp + 8] just
\ past the push rbp; else at [rbp + 8]. A return address into a unit with no
\ record is one the crash handler pushed when that unit faulted: the unit's
\ own is in the cell above it.
CAST: N>U8S ( n -- ^u8 )
$E5894855 constant RECORD-OPENS     \ push rbp; mov rbp, rsp, as a little-endian u32
\ mov r11, r13; xor r13d, r13d, the six bytes linux-x86-64/rows.f CB-SAVE-VM,
\ puts before its RECORD-OPENS, as a little-endian 48-bit value.
$ED3145EB894D constant DATA-CLEARS

: BYTE@ ( n -- n ) N>U8S c@ ;

\ A rel8 or rel32 jump's target.
: JUMP-TARGET ( n -- n )
   {: pc:n :}
   pc BYTE@ $EB = if pc 2 +  pc 1+ BYTE@ dup $80 and 0<> if 256 - then  + exit then
   pc 5 +  pc 1+ N>U8S LE:U32@ dup $80000000 and 0<> if $100000000 - then  + ;

\ A unit's start or a ret byte.
: EXIT-TARGET? ( n -- bool )
   {: t:n :}
   t FIND {: e:n :}
   e 0<> if e ENT-START ENT-FIELD @ t = if true exit then then
   t BYTE@ $C3 = ;

\ jmp r/m64, with or without a REX prefix.
: REG-JUMP? ( n -- bool )
   {: pc:n :}
   pc BYTE@ $F0 and $40 = if pc 1+ else pc then {: o:n :}
   o BYTE@ $FF =  o 1+ BYTE@ 3 rshift 7 and 4 =  and ;

\ pc leaves a closed record.
: LEAVING? ( n -- bool )
   {: pc:n :}
   pc BYTE@ {: b:n :}
   b $C3 = if true exit then
   b $E9 =  b $EB = or if pc JUMP-TARGET EXIT-TARGET? exit then
   pc REG-JUMP? 0= if false exit then
   pc 1- BYTE@ {: c:n :}
   c $5D =  c $C9 = or ;

\ The push rbp of entry e's frame record: the unit's first instruction, or
\ the one after DATA-CLEARS; 0 when the unit opens none.
: PUSH-AT ( n -- n )
   ENT-START ENT-FIELD @ {: start:n :}
   start N>U8S LE:U32@ RECORD-OPENS = if start exit then
   start 6 + {: push:n :}
   start N>CELL @ $FFFFFFFFFFFF and DATA-CLEARS =
   push N>U8S LE:U32@ RECORD-OPENS =  and if push exit then
   0 ;

\ Whether entry e's unit opens a frame record.
: RECORDED? ( n -- bool ) PUSH-AT 0<> ;

\ The cell holding the return address of the word pc lies in, in entry e's
\ unit: 0 for [rsp], 1 for [rsp + 8], 2 for [rbp + 8].
: LINK-CELL ( n n -- n )
   {: pc:n e:n :}
   e PUSH-AT {: push:n :}
   push 0= if 0 exit then
   pc push <= if 0 exit then
   pc push 1+ = if 1 exit then
   pc LEAVING? if 0 exit then
   2 ;

\ That return address: a, b and r are [rsp], [rsp + 8] and the first frame
\ record's.
: LINK-PICK ( n n n n n -- n )
   {: pc:n e:n a:n b:n r:n :}
   pc e LINK-CELL {: k:n :}
   k 0= if a exit then
   k 1 = if b exit then
   r ;

\ A return address into a unit with no frame record.
: UNRECORDED? ( n -- bool )
   1- FIND {: e:n :}
   e 0= if false exit then
   e RECORDED? 0= ;
[then]

\ A caller-table slot's cells.
: SLOT-KEY ( n -- ^n ) PROF-CALL-ENT * ARN-CALL + ARENA-CELL ;
: SLOT-COUNT ( n -- ^n ) PROF-CALL-ENT * ARN-CALL + CELL + ARENA-CELL ;
: SLOT-STAMP ( n -- ^n ) PROF-CALL-ENT * ARN-CALL + 2 cells + ARENA-CELL ;

: SLOT-ONCE ( n n -- )
   {: w:n slot:n :}
   ARN-SEQ ARENA@  slot SLOT-STAMP
   2dup @ = if 2drop exit then
   !  w slot SLOT-COUNT +! ;

\ False when another pair holds the slot.
: SLOT-ADD? ( n n n -- bool )
   {: key:n w:n slot:n :}
   slot SLOT-KEY @ 0= if key slot SLOT-KEY ! then
   slot SLOT-KEY @ key <> if false exit then
   w slot SLOT-ONCE true ;

: PROBE ( n n n n -- )
   {: key:n w:n slot:n left:n :}
   left 0= if w ARN-DROP ARENA+! exit then
   key w slot SLOT-ADD? if exit then
   key w  slot 1+ PROF-CALL-MASK and  left 1- RECURSE ;

: EDGE-KEY ( n n -- n ) swap PROF-REC-BITS lshift or 1+ ;

\ A callee the index does not name (id < 0) has no edge.
: EDGE ( n n n -- )
   {: id:n caller:n w:n :}
   id 0< if exit then
   id caller EDGE-KEY {: key:n :}
   key w  key PROF-HASH * 48 rshift  PROF-CALL-PROBE PROBE ;

: STAMP ( n -- ^n ) cells TAB-STAMP + BAND-CELL ;
: INCL-CELL ( n -- ^n ) cells TAB-INCL + BAND-CELL ;

: INCL-ONCE ( n n -- )
   {: entry:n w:n :}
   ARN-SEQ ARENA@  entry ENT-ID@ STAMP
   2dup @ = if 2drop exit then
   !  w entry ENT-INCL ENT-FIELD +! ;

\ A deferred slot's cell at an offset within it.
: DEF-CELL ( n n -- ^n )
   swap PROF-DEFER-ENT * + ARN-DEF + ARENA-CELL ;

: DEFER-PUT ( n n n n n n n n n -- )
   {: pc:n link:n next:n frame:n outer:n third:n fourth:n w:n slot:n :}
   pc slot 0 DEF-CELL !
   link slot PROF-SLOT-LINK DEF-CELL !
   next slot PROF-SLOT-NEXT DEF-CELL !
   frame slot PROF-SLOT-FRAME DEF-CELL !
   outer slot PROF-SLOT-OUTER DEF-CELL !
   third slot PROF-SLOT-THIRD DEF-CELL !
   fourth slot PROF-SLOT-FOURTH DEF-CELL !
   w slot PROF-SLOT-WEIGHT DEF-CELL ! ;

: DEFER-SAMPLE ( n n n n n n n n -- )
   {: pc:n link:n next:n frame:n outer:n third:n fourth:n w:n :}
   ARN-DEFER ARENA@ {: slot:n :}
   slot PROF-DEFER-SLOTS >= if w ARN-SPILL ARENA+! exit then
   pc link next frame outer third fourth w slot DEFER-PUT  1 ARN-DEFER ARENA+! ;

\ The entry's inclusive count moves into its ID's INCL-CELL.
: ENTRY-FOLD ( n -- )
   {: entry:n :}
   entry ENT-INCL ENT-FIELD @  entry ENT-ID@ INCL-CELL +!
   0 entry ENT-INCL ENT-FIELD ! ;

\ The clock is stopped; folded, the entries are free to move in a rebuild.
: FOLD ( -- ) ARN-COUNT ARENA@ 0 ?do i IDX-ENTRY ENTRY-FOLD loop ;

\ Zero the arena cells from one offset up to another.
: CELLS-CLEAR ( n n -- ) swap ?do 0 i ARENA! CELL +loop ;

\ Run by ON and RESET, never by INDEX-BUILD, which a report runs again over
\ a phase already counted.
: COUNTERS-CLEAR ( -- )
   0 ARN-NEW ARENA!  0 ARN-DROP ARENA!  0 ARN-FRAMES ARENA!
   0 ARN-SPILL ARENA!  0 ARN-DEFER ARENA!  0 ARN-FCALLED ARENA!
   0 ARN-CARRY ARENA!       \ a phase's weights sum to its own armed time
   PROF-WALK-CELLS ARN-WALK ARENA!
   ARN-COUNT ARENA@ 0 ?do 0 i IDX-ENTRY ENT-INCL ENT-FIELD ! loop ;

\ Every caller edge of the last phase goes before this one counts.
: CALL-CLEAR ( -- ) ARN-CALL dup ARN-CALL-BYTES + CELLS-CLEAR ;

\ No exit action runs: one that called a profiler word would wait on the
\ control lock this thread holds.
: DIE ( str -- ) EXIT-STATUS:SYSTEM die-closed ;
host

\ THE INDEX. A profile ID names one dictionary record for the session: LIVE
\ maps an ordinal to its ID plus one, 0 for none, and TAB-RECS holds each ID's
\ owner, copied name and code span, so a row keeps its name after the record
\ goes. SNAPSHOT gives an ID to every ordinal below ndict with none and copies
\ its name as "QUAL:NAME", QUAL the name of the package record whose public or
\ private wid is the record's wordlist. To find it, QUAL-INDEX first maps each
\ wid to its first package record, open-addressed from the low bits of
\ wid * PROF-HASH: a cell packs wid, low 32 bits, and its index + 1, high, and
\ zero is empty. Names go into mmap chunks of PROF-NAME-CHUNK bytes, or one
\ big enough for a longer name. INDEX-BUILD makes one entry per code unit
\ of each ID with code, a definition's and each quotation's or clause's its
\ units trailer starts (NDICT:UNITS-AT), all with the ID; it counts them
\ first and maps the index afresh when it has less room. INDEX-SORT then
\ merges runs of 1, 2, 4, ... entries by start, between the index and the
\ scratch half, ties taking the earlier run's entry, so records that share a
\ start stay in dictionary order and FIND lands on the last of them. REPLAY
\ names the deferred samples through the new index: each is the exclusive and
\ inclusive sample of its word, and the word its return address lies in, one
\ byte back, is its caller. On arm64 that is x30's, but a word that has made
\ a call can find itself there: its caller is then the word its frame record
\ returns into, unless that is the word itself; on x86-64 LINK-PICK picks the
\ cell. A return address into an entry unit, which called its word's body,
\ passes on to the entry unit's own record. The sample's own walk began at the
\ first frame record: a caller it named in the old index has its counts there;
\ any other, one that starts at or above ARN-OLDHI, where the old index
\ stopped, or one whose return address lies below that record, takes its
\ inclusive sample here and its edge to its own caller, the word the next
\ record returns into, which takes its own when new.
private

EXPORT XREF:XREF-NAME-A
EXPORT XREF:XREF-PKG-PRIVATE

CAST: N>BYTES ( n -- ^u8 )

target

: IDS-FULL$ ( -- str ) s" hb: profiler profile IDs exhausted" ;
: NAME-MAP$ ( -- str ) s" hb: profiler cannot map name snapshot" ;
: NAME-FREE$ ( -- str ) s" hb: profiler cannot release name snapshot" ;

: ARENA-AT ( n -- n ) PROF-ARENA BAND-CELL @ + ;
: LIVE ( n -- ^n ) cells TAB-LIVE + BAND-CELL ;
: CNT-CELL ( n -- ^n ) cells TAB-CNT + BAND-CELL ;

\ ID id's cell at a field offset of its record.
: ID-CELL ( n n -- ^n ) swap PROF-ID-ENT * + TAB-RECS + BAND-CELL ;

\ Zero the first n cells of the table at an offset in the band.
: TABLE-CLEAR ( n n -- )
   {: tab:n n:n :}
   n 0 ?do 0 i cells tab + BAND-CELL ! loop ;

\ The memory a snapshot maps, for names and for the qualifier table.
: NAME-MAP ( n -- n )
   map-anon 0<> if NAME-MAP$ DIE then PTR>N ;
: NAME-FREE ( n n -- )
   swap N>CELL swap munmap 0< if NAME-FREE$ DIE then ;

: CHUNK-CELL ( n n -- ^n ) + N>CELL ;

: CHUNK-DROP ( n -- )
   {: c:n :}
   c CHUNK-NEXT CHUNK-CELL @ ARN-CHUNKS ARENA!
   c  c CHUNK-LEN CHUNK-CELL @  NAME-FREE ;

: SESSION-START ( -- )
   0 ARN-IDS ARENA!
   begin ARN-CHUNKS ARENA@ dup 0<> while CHUNK-DROP repeat drop
   TAB-LIVE ARN-ORDS ARENA@ TABLE-CLEAR  0 ARN-ORDS ARENA! ;

: QUAL-SLOT ( n -- ^n ) cells ARN-QUAL-AT ARENA@ + N>CELL ;
: QUAL-HASH ( n -- n ) PROF-HASH * ARN-QUAL-MASK ARENA@ and ;
: QUAL-NEXT ( n -- n ) 1+ ARN-QUAL-MASK ARENA@ and ;

\ Whether a cell holds another wid than wid.
: QUAL-OTHER? ( n n -- bool )
   {: c:n wid:n :}
   c 0<>  c $FFFFFFFF and wid <>  and ;

\ The slot that holds wid, else the empty one its probe ends at.
: QUAL-PROBE ( n -- n )
   {: wid:n :}
   wid QUAL-HASH
   begin dup QUAL-SLOT @ wid QUAL-OTHER? while QUAL-NEXT repeat ;

\ Map wid to package record q, unless an earlier record holds it.
: QUAL-PUT ( n n -- )
   {: wid:n q:n :}
   wid 0= if exit then
   wid QUAL-PROBE QUAL-SLOT dup @ 0<> if drop exit then
   q 1+ PROF-QUAL-BITS lshift wid or swap ! ;

: QUAL-ADD ( n -- )
   {: q:n :}
   q XREF-REC {: rec:^ :}
   rec XREF-WORDLIST WL:NAMESPACE <> if exit then
   rec XREF-PKG-PUBLIC q QUAL-PUT
   rec XREF-PKG-PRIVATE q QUAL-PUT ;

\ The least power of two at or above four slots a record: with at most two
\ wids each, the table is half full at most.
: QUAL-SLOTS ( -- n )
   1 begin dup ndict@ 4 * < while 2 * repeat ;

: QUAL-INDEX ( -- )
   QUAL-SLOTS  dup cells NAME-MAP ARN-QUAL-AT ARENA!  1- ARN-QUAL-MASK ARENA!
   ndict@ 0 ?do i QUAL-ADD loop ;

: QUAL-DROP ( -- )
   ARN-QUAL-AT ARENA@  ARN-QUAL-MASK ARENA@ 1+ cells  NAME-FREE ;

\ The package record a record's wordlist belongs to, else -1.
: QUAL-OF ( ^n -- n )
   XREF-WORDLIST dup 0 <= if drop -1 exit then
   QUAL-PROBE QUAL-SLOT @ dup 0= if drop -1 exit then
   PROF-QUAL-BITS rshift 1- ;

\ The bytes the qualifier and its colon take, 0 for none.
: QUAL-LEN ( n -- n )
   dup 0< if drop 0 exit then
   XREF-REC XREF-NAME-LEN 1+ ;

\ A new chunk, made the newest, with len bytes taken; their address.
: CHUNK-NEW ( n -- n )
   {: len:n :}
   len CHUNK-DATA + PROF-NAME-CHUNK max {: size:n :}
   size NAME-MAP {: c:n :}
   ARN-CHUNKS ARENA@ c CHUNK-NEXT CHUNK-CELL !
   size c CHUNK-LEN CHUNK-CELL !
   len CHUNK-DATA + c CHUNK-USED CHUNK-CELL !
   c ARN-CHUNKS ARENA!
   c CHUNK-DATA + ;

\ The address of len bytes taken from the newest chunk, or a new one.
: NAME-ROOM ( n -- n )
   {: len:n :}
   ARN-CHUNKS ARENA@ {: c:n :}
   c 0= if len CHUNK-NEW exit then
   c CHUNK-USED CHUNK-CELL {: used:^ :}
   used @ len +  c CHUNK-LEN CHUNK-CELL @ > if len CHUNK-NEW exit then
   used @ c +  len used +! ;

\ Copy a record's name to dst; the byte after it.
: NAME-COPY ( ^n n -- n )
   {: rec:^ dst:n :}
   rec XREF-NAME-A  dst N>BYTES  rec XREF-NAME-LEN BYTE-COPY
   dst rec XREF-NAME-LEN + ;

\ Copy package record q's name and a colon to dst, none for q -1; the byte after.
: QUAL-COPY ( n n -- n )
   {: q:n dst:n :}
   q 0< if dst exit then
   q XREF-REC dst NAME-COPY
   $3A over N>BYTES c!  1+ ;

\ Record ord's qualified name, copied: its address and length.
: NAME-SAVE ( n -- n n )
   {: ord:n :}
   ord XREF-REC {: rec:^ :}
   rec QUAL-OF {: q:n :}
   rec XREF-NAME-LEN q QUAL-LEN + {: len:n :}
   len NAME-ROOM {: dst:n :}
   rec  q dst QUAL-COPY  NAME-COPY drop
   dst len ;

: ID-TAKE ( -- n )
   ARN-IDS ARENA@ {: id:n :}
   id DICT-RECORDS >= if IDS-FULL$ DIE then
   1 ARN-IDS ARENA+!  id ;

: ID-NEW ( n -- )
   {: ord:n :}
   ID-TAKE {: id:n :}
   ord NAME-SAVE  id RID-LEN ID-CELL !  id RID-NAME ID-CELL !
   ord id RID-OWNER ID-CELL !
   0 id RID-START ID-CELL !  0 id RID-END ID-CELL !
   id 1+ ord LIVE !
   ord 1+ ARN-ORDS ARENA@ max ARN-ORDS ARENA! ;

\ The first ordinal below ndict with no ID, else ndict.
: PENDING ( -- n )
   0 begin dup ndict@ < while
      dup LIVE @ 0= if exit then
      1+
   repeat ;

\ The qualifier table is built only when an ordinal needs a name.
: SNAPSHOT ( -- )
   PENDING dup ndict@ >= if drop exit then
   QUAL-INDEX
   ndict@ swap ?do i LIVE @ 0= if i ID-NEW then loop
   QUAL-DROP ;

: INDEX-CLEAR ( -- )
   0 ARN-COUNT ARENA!  -1 ARN-LO ARENA!  0 ARN-HI ARENA! ;

\ Append the entry of ID id over [start, end).
: ENTRY+ ( n n n -- )
   {: start:n end:n id:n :}
   ARN-COUNT ARENA@ IDX-ENTRY {: e:n :}
   start e ENT-START ENT-FIELD !  end e ENT-END ENT-FIELD !
   id e ENT-IDX ENT-FIELD !  0 e ENT-INCL ENT-FIELD !
   1 ARN-COUNT ARENA+!
   \ The unsigned order: an empty index's ARN-LO is all ones.
   start ARN-LO ARENA@ U< if start ARN-LO ARENA! then
   end ARN-HI ARENA@ > if end ARN-HI ARENA! then ;

\ ID id's code span, 0 0 for none: a retired ID, a package record and a
\ record with no code have none.
: ID-CODE ( n -- n n )
   {: id:n :}
   id RID-OWNER ID-CELL @ {: owner:n :}
   owner 0< if 0 0 exit then
   owner XREF-REC {: rec:^ :}
   rec XREF-CODE-BYTES {: len:n :}
   len 0= if 0 0 exit then
   rec XREF-START {: start:n :}
   start 0= if 0 0 exit then
   start  start len + ;

: ID-REC ( n -- ^n ) RID-OWNER ID-CELL @ XREF-REC ;

\ How many units ID id's code holds: its first, then each its units trailer
\ starts inside the span (a does> companion shares its definer's trailer).
: ID-UNITS ( n -- n )
   {: id:n :}
   id ID-CODE {: start:n end:n :}
   start 0= if 0 exit then
   id ID-REC NDICT:UNITS-AT {: u:n :}
   1  u 0= if exit then
   u NDICT:UNITS-MORE 0 ?do
      u i NDICT:UNIT-START {: s:n :}
      s start >  s end <  and if 1+ then
   loop ;

\ One entry per unit of ID id's code, each with id's ID.
: ID-SPAN ( n -- )
   {: id:n :}
   id RID-OWNER ID-CELL @ 0< if exit then          \ a free ID's RID-END links the next
   0 id RID-START ID-CELL !  0 id RID-END ID-CELL !
   id ID-CODE {: start:n end:n :}
   start 0= if exit then
   start id RID-START ID-CELL !  end id RID-END ID-CELL !
   id ID-REC NDICT:UNITS-AT {: u:n :}
   start
   u 0<> if
      u NDICT:UNITS-MORE 0 ?do
         u i NDICT:UNIT-START {: s:n :}
         s over >  s end <  and if  s id ENTRY+  s  then
      loop
   then
   end id ENTRY+ ;

: IDX-MAP$ ( -- str ) s" hb: profiler cannot map its index" ;
: IDX-FREE$ ( -- str ) s" hb: profiler cannot release its index" ;

\ The bytes n entries and the sort's as many take, in whole pages.
: IDX-BYTES ( n -- n ) PROF-ENT * 2 * PROF-PAGE-MASK + PROF-PAGE-MASK invert and ;

\ Room for n entries: a fresh mapping when the index has less.
: IDX-ROOM ( n -- )
   {: n:n :}
   n ARN-IDX-CAP ARENA@ <= if exit then
   ARN-IDX-AT ARENA@ {: old:n :}
   old 0<> if
      old N>CELL  ARN-IDX-CAP ARENA@ IDX-BYTES  munmap 0< if IDX-FREE$ DIE then
   then
   n IDX-BYTES {: bytes:n :}
   bytes map-anon 0<> if IDX-MAP$ DIE then PTR>N ARN-IDX-AT ARENA!
   bytes PROF-ENT 2 * / ARN-IDX-CAP ARENA! ;

: INDEX-BUILD ( -- )
   0  ARN-IDS ARENA@ 0 ?do i ID-UNITS + loop  IDX-ROOM
   INDEX-CLEAR
   ARN-IDS ARENA@ 0 ?do i ID-SPAN loop
   ndict@ ARN-NDICT ARENA! ;

: CELLS-COPY ( n n n -- )
   {: src:n dst:n len:n :}
   len 0 ?do src i + N>CELL @  dst i + N>CELL ! CELL +loop ;

: ENT-COPY ( n n -- ) PROF-ENT CELLS-COPY ;

\ The merge's next entry is the first run's.
: A-NEXT? ( n n n n -- bool )
   {: a:n b:n mid:n hi:n :}
   a mid >= if false exit then
   b hi >= if true exit then
   a ENT-START ENT-FIELD @  b ENT-START ENT-FIELD @  <= ;

\ Move a run's next entry to out; the cursors after it.
: TAKE-A ( n n n -- n n )
   {: a:n b:n out:n :}
   a out ENT-COPY  a PROF-ENT +  b ;

: TAKE-B ( n n n -- n n )
   {: a:n b:n out:n :}
   b out ENT-COPY  a  b PROF-ENT + ;

\ Merge the runs [lo, mid) and [mid, hi) into out, whose cursor is a + b + k.
: MERGE ( n n n n -- )
   {: lo:n mid:n hi:n out:n :}
   out lo - mid - {: k:n :}
   lo mid
   hi lo - PROF-ENT / 0 ?do
      2dup mid hi A-NEXT? if
         2dup + k + TAKE-A
      else
         2dup + k + TAKE-B
      then
   loop
   2drop ;

\ The run pair at lo, w bytes each, within end: lo, mid and hi.
: RUNS ( n n n -- n n n )
   {: lo:n end:n w:n :}
   lo w + end min {: mid:n :}
   lo mid  mid w + end min ;

: PASS ( n n n n -- )
   {: src:n dst:n total:n w:n :}
   total 0 ?do
      src i +  src total +  w RUNS  dst i + MERGE
   w 2 * +loop ;

\ One pass; the next pass's source, destination and run width.
: SORT-PASS ( n n n n -- n n n )
   {: src:n dst:n w:n total:n :}
   src dst total w PASS  dst src w 2 * ;

: SORT-LAND ( n n -- )
   {: src:n total:n :}
   src 0 IDX-ENTRY = if exit then
   src 0 IDX-ENTRY total CELLS-COPY ;

: INDEX-SORT ( -- )
   ARN-COUNT ARENA@ {: count:n :}
   count 1 <= if exit then
   count PROF-ENT * {: total:n :}
   0 IDX-ENTRY  ARN-IDX-CAP ARENA@ IDX-ENTRY  PROF-ENT
   begin dup total < while total SORT-PASS repeat
   2drop total SORT-LAND ;

\ An entry stays while its ID has a span; its inclusive count is folded.
: ENTRY-KEEP ( n -- )
   {: e:n :}
   e ENT-ID@ RID-START ID-CELL @ 0= if exit then
   e ENT-START ENT-FIELD @  e ENT-END ENT-FIELD @  e ENT-ID@ ENTRY+ ;

\ Run after a sync, which folded every inclusive count.
: PRUNE ( -- )
   ARN-COUNT ARENA@  INDEX-CLEAR
   0 ?do i IDX-ENTRY ENTRY-KEEP loop ;

: INCL+ ( n n -- ) swap INCL-CELL +! ;

\ The entry of the word a deferred slot's cell returns into, 0 for none.
: SLOT-ENTRY ( n n -- n ) DEF-CELL @ 1- FIND ;

HB-TARGET-ARM64? [if]
\ The return address into a deferred sample's caller, its word in entry e of
\ ID id: x30's, unless that is id's own, which has made a call: then its
\ frame record's.
: SLOT-LINK ( n n n -- n )
   {: slot:n e:n id:n :}
   slot PROF-SLOT-LINK SLOT-ENTRY {: c:n :}
   c 0<> if
      c ENT-ID@ id = if slot PROF-SLOT-FRAME DEF-CELL @ exit then
   then
   slot PROF-SLOT-LINK DEF-CELL @ ;

[then]

HB-TARGET-ARM64? 0= [if]
: SLOT-LINK ( n n n -- n )
   {: slot:n e:n id:n :}
   slot 0 DEF-CELL @  e
   slot PROF-SLOT-LINK DEF-CELL @  slot PROF-SLOT-NEXT DEF-CELL @
   slot PROF-SLOT-FRAME DEF-CELL @  LINK-PICK ;

[then]

: NEW-ENTRY? ( n -- bool ) ENT-START ENT-FIELD @ ARN-OLDHI ARENA@ >= ;

\ A caller the sample's own walk did not count: its inclusive sample and its
\ edge to next, an ID or PROF-CALLER-NONE.
: CREDIT ( n n n -- )
   {: cid:n next:n w:n :}
   cid w INCL+  cid next w EDGE ;

\ Whether entry e is an entry unit, unit 0 of a word whose body, unit 1, has a
\ register shape: one that gives back results calls its body, so a return
\ address in it is the body's, whose caller is the entry unit's.
: ENTRY-UNIT? ( n -- bool )
   {: e:n :}
   e ENT-ID@ {: id:n :}
   id RID-OWNER ID-CELL @ 0< if false exit then
   e ENT-START ENT-FIELD @  id RID-START ID-CELL @ <> if false exit then
   id ID-REC NDICT:UNITS-AT NDICT:UNIT-SHAPE or 0<> ;

\ The entry a return address lies in, 0 for none or 0.
: RET-AT ( n -- n ) dup 0= if exit then 1- FIND ;

\ Slot's return address k: 0 the link, 1 to 4 the first four frame records';
\ 0, unknown, past them.
: SLOT-RET ( n n n -- n )
   {: slot:n link:n k:n :}
   k 0= if link exit then
   k 1 = if slot PROF-SLOT-FRAME DEF-CELL @ exit then
   k 2 = if slot PROF-SLOT-OUTER DEF-CELL @ exit then
   k 3 = if slot PROF-SLOT-THIRD DEF-CELL @ exit then
   k 4 = if slot PROF-SLOT-FOURTH DEF-CELL @ exit then
   0 ;

\ Whether slot's return address k lies in an entry unit.
: ENTRY-RET? ( n n n -- bool )
   {: slot:n link:n k:n :}
   k 5 >= if false exit then
   slot link k SLOT-RET RET-AT {: e:n :}
   e 0= if false exit then
   e ENTRY-UNIT? ;

\ The first of slot's return addresses from k on that lies in no entry unit:
\ one that does is passed on to the next record's, the entry unit's own.
: PAST-ENTRY ( n n n -- n )
   {: slot:n link:n k:n :}
   slot link k ENTRY-RET? 0= if k exit then
   slot link k 1+ RECURSE ;

\ The caller ID of a deferred sample of ID id in entry e, else
\ PROF-CALLER-NONE. The sample's own walk began at the first frame record's
\ return address: the caller's, when the link is a record's, so the caller's
\ caller's is the next record's; else the caller's caller's is the first's.
: REPLAY-CALLER ( n n n n -- n )
   {: slot:n e:n id:n w:n :}
   slot e id SLOT-LINK {: l0:n :}
   l0 slot PROF-SLOT-FRAME DEF-CELL @ = if 1 else 0 then {: k0:n :}
   slot l0 k0 PAST-ENTRY {: k:n :}
   slot l0 k SLOT-RET RET-AT {: c:n :}
   c 0= if PROF-CALLER-NONE exit then
   c ENT-ID@ {: cid:n :}
   cid id = if PROF-CALLER-NONE exit then
   k 0<> {: walked:bool :}
   slot l0  slot l0 k 1+ PAST-ENTRY  SLOT-RET RET-AT {: d:n :}
   d 0<> if d ENT-ID@ else PROF-CALLER-NONE then {: did:n :}
   c NEW-ENTRY? 0=  walked did cid = or  and if cid exit then
   did cid = if PROF-CALLER-NONE else did then {: next:n :}
   cid next w CREDIT
   d 0<> if
      d NEW-ENTRY?  did id <> and  did cid <> and if did PROF-CALLER-NONE w CREDIT then
   then
   cid ;

: REPLAY-SLOT ( n -- )
   {: slot:n :}
   1 ARN-SEQ ARENA+!
   slot PROF-SLOT-WEIGHT DEF-CELL @ {: w:n :}
   slot 0 DEF-CELL @ FIND {: e:n :}
   e 0= if w ARN-NEW ARENA+! exit then
   e ENT-ID@ {: id:n :}
   w id CNT-CELL +!  id w INCL+
   id  slot e id w REPLAY-CALLER  w EDGE ;

: REPLAY ( -- )
   ARN-DEFER ARENA@ 0 ?do i REPLAY-SLOT loop
   0 ARN-DEFER ARENA! ;

\ Name the code compiled since the last sync and the samples taken in it.
\ Run from Habu code only, never from a sample.
: SYNC ( -- )
   PROF-ARENA BAND-CELL @ 0= if exit then
   ARN-HI ARENA@ ARN-OLDHI ARENA!
   FOLD SNAPSHOT INDEX-BUILD INDEX-SORT REPLAY ;

: ID-RETIRE ( n -- )
   {: id:n :}
   -1 id RID-OWNER ID-CELL !
   0 id RID-START ID-CELL !  0 id RID-END ID-CELL ! ;

: ORD-RETIRE ( n -- )
   {: ord:n :}
   ord LIVE @ 1- {: id:n :}
   id 0< if exit then
   0 ord LIVE !  id ID-RETIRE ;

\ The ordinal keeps its ID, so SNAPSHOT does not name the stale span again
\ before the ordinal itself is retired.
: SPAN-RETIRE ( n n n -- )
   {: id:n cp:n top:n :}
   id RID-START ID-CELL @ {: s:n :}
   s 0= if exit then
   s top >= if exit then
   id RID-END ID-CELL @ cp <= if exit then
   id ID-RETIRE ;

\ Needs the arena. No sample may name code at or above cp, nor a record at
\ or above nd.
: RETIRE ( n n -- )
   {: cp:n nd:n :}
   ndict@ nd ?do i ORD-RETIRE loop
   cp@ {: top:n :}
   ARN-IDS ARENA@ 0 ?do i cp top SPAN-RETIRE loop ;
host

\ THE REPORT. The text report is a header line, then two sections of at most
\ PROF-ROWS rows: ranked by exclusive count, then, after a `by inclusive`
\ line, by inclusive count. The header names samples (sampling intervals
\ elapsed, the unit of every count but frames), words (the exclusive
\ column's sum), other (Habu code in no word: the main loop, engine helpers,
\ gaps between spans), new (deferred samples whose pc no live record owns),
\ defer (deferred samples not yet named), spill (deferred samples the buffer
\ had no room for), foreign (samples outside Habu code, charged to no word),
\ foreign charged to callers (foreign samples a calling word took, already in
\ words), frames (caller frames attributed), dropped (caller edges a full
\ probe window could not key), indexed (index entries), usec and attributed
\ (IDs with either count). words + other + new + defer + spill + foreign ==
\ samples; a report at the limit does not sync, so its deferred samples are
\ still in defer. A row is exclusive, its percent of samples, inclusive, its
\ percent, then the qualified name; under it at most PROF-CALLERS lines
\ `<- count percent caller`, a percent of the row's inclusive count, with
\ `(unknown)` for the samples whose caller the walk could not name. Rows and
\ callers rank by repeated maximum: the largest count ranking after the last
\ one printed, a tie going to the lower ID or slot. JSON carries the header's
\ fields, every ID with a count and every caller edge, its "word" the callee,
\ nothing truncated.
\ The output buffer is PROCESS-WIDE: a report runs under the control lock or
\ at a limit exit, which never returns. Counts are below 2^63 / 1000.
private

4096 constant OUT-BYTES
create OUT-BUF OUT-BYTES SCRATCH-ALLOT
variable OUT-LEN
-1 constant WHOLE
variable OUT-CAUSE                    \ WHOLE, or the errno of the write that cut the report short
20 constant NUM-BYTES                 \ the digits of 2^64 - 1
create NUM-BUF NUM-BYTES SCRATCH-ALLOT
-1 1 rshift constant MAX-N

target

: OUT ( n -- ^u8 ) OUT-BUF + ;

\ The bytes written from an offset in the buffer; 0 or below for none.
: WRITE-FROM ( n -- n )
   {: off:n :}
   1  off OUT  OUT-LEN @ off -  >str  write ;

\ Once a write fails or writes nothing, the rest of the report is dropped.
: FLUSH ( -- )
   0 begin dup OUT-LEN @ <  OUT-CAUSE @ WHOLE =  and while
      dup WRITE-FROM dup 0 > if + else drop  FS:ERRNO OUT-CAUSE ! then
   repeat
   drop  0 OUT-LEN ! ;

\ Every report runs between OUT-OPEN and OUT-END, which answers its OUT-CAUSE.
: OUT-OPEN ( -- ) WHOLE OUT-CAUSE ! ;
: OUT-END ( -- n ) FLUSH OUT-CAUSE @ ;

: BYTE ( u8 -- )
   OUT-LEN @ OUT-BYTES = if FLUSH then
   OUT-LEN @ OUT c!  1 OUT-LEN +! ;

: SAY ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ BYTE loop ;

: NL ( -- ) 10 BYTE ;
: DQ ( -- ) $22 BYTE ;

\ The byte holding the digit n places from NUM-BUF's end.
: DIGIT-AT ( n -- ^u8 ) NUM-BYTES swap - NUM-BUF + ;

\ The decimal digits of n end at NUM-BUF's end; answers how many.
: DIGITS ( n -- n )
   0 begin
      1+  over 10 mod $30 + >U8  over DIGIT-AT c!
      swap 10 / swap
   over 0= until
   nip ;

\ n in decimal, right-aligned in a width and never truncated.
: NUM ( n n -- )
   {: v:n w:n :}
   v DIGITS {: c:n :}
   w c - 0 ?do $20 BYTE loop
   c DIGIT-AT c >str SAY ;

\ A count's share of a total as "100.0" in six columns; 0.0 of a zero total.
: PCT ( n n -- )
   {: c:n t:n :}
   t 0= if 0 else c 1000 * t / then
   dup 10 / 4 NUM  $2E BYTE  10 mod 1 NUM ;

: FIELD ( str n -- )
   {: s:str v:n :}
   s SAY  v 1 NUM ;

\ The JSON key or the text label.
: LABEL ( str str bool -- str )
   {: j:str t:str json:bool :}
   json if j else t then ;

: REC ( n -- n ) PROF-ID-ENT * TAB-RECS + BAND + ;
: CNT ( n -- n ) CNT-CELL @ ;
: INCL ( n -- n ) INCL-CELL @ ;
: RANK ( n bool -- n ) if INCL else CNT then ;

\ The copied qualified name of a profile ID.
: NAME ( n -- )
   REC dup RID-NAME ENT-FIELD @ N>BYTES
   swap RID-LEN ENT-FIELD @ >str SAY ;

: CALLER-NAME ( n -- )
   dup PROF-CALLER-NONE = if drop s" (unknown)" SAY exit then
   NAME ;

: SLOT-CALLER ( n -- n ) SLOT-KEY @ 1- PROF-REC-MASK and ;

\ Whether (count, key) ranks after the threshold (count, key) printed last.
: AFTER? ( n n n n -- bool )
   {: c:n k:n tc:n tk:n :}
   c tc <  c tc =  k tk >  and  or ;

\ The best (count, key) so far, or (count, key) when it ranks above it and
\ after the threshold.
: BETTER ( n n n n n n -- n n )
   {: bc:n bk:n c:n k:n tc:n tk:n :}
   c bc >  c k tc tk AFTER?  and if c k else bc bk then ;

: WORDSUM ( -- n n )
   0 0 ARN-IDS ARENA@ 0 ?do
      swap i CNT + swap
      i CNT i INCL or 0<> if 1+ then
   loop ;

: DEFER-WEIGHT ( -- n )
   0 ARN-DEFER ARENA@ 0 ?do i PROF-SLOT-WEIGHT DEF-CELL @ + loop ;

: HEAD-SAMPLES ( n n bool -- )
   {: tot:n words:n json:bool :}
   s\" {\"samples\":" s" profiler samples " json LABEL tot FIELD
   s\" ,\"words\":" s"  words " json LABEL words FIELD
   s\" ,\"other\":" s"  other " json LABEL
   PROF-OTHER BAND-CELL @ FIELD
   s\" ,\"new\":" s"  new " json LABEL ARN-NEW ARENA@ FIELD
   s\" ,\"defer\":" s"  defer " json LABEL DEFER-WEIGHT FIELD
   s\" ,\"spill\":" s"  spill " json LABEL ARN-SPILL ARENA@ FIELD
   s\" ,\"foreign\":" s"  foreign " json LABEL
   PROF-FOREIGN BAND-CELL @ FIELD ;

: HEAD-TABLES ( n bool -- )
   {: attr:n json:bool :}
   s\" ,\"foreign charged to callers\":"
   s"  foreign charged to callers " json LABEL ARN-FCALLED ARENA@ FIELD
   s\" ,\"frames\":" s"  frames " json LABEL ARN-FRAMES ARENA@ FIELD
   s\" ,\"dropped\":" s"  dropped " json LABEL ARN-DROP ARENA@ FIELD
   s\" ,\"indexed\":" s"  indexed " json LABEL ARN-COUNT ARENA@ FIELD
   s\" ,\"usec\":" s"  usec " json LABEL ARN-USEC ARENA@ FIELD
   s\" ,\"attributed\":" s"  attributed " json LABEL attr FIELD
   json if exit then
   NL ;

: TEXT-ROW ( n n -- )
   {: id:n tot:n :}
   id CNT 8 NUM  id CNT tot PCT
   id INCL 8 NUM  id INCL tot PCT
   s"   " SAY  id NAME  NL ;

: CALLER-LINE ( n n n -- )
   {: c:n slot:n denom:n :}
   s"          <- " SAY  c 8 NUM  c denom PCT
   s"  " SAY  slot SLOT-CALLER CALLER-NAME  NL ;

\ The row's best (count, slot) after the threshold; count 0 for none.
: NEXT-CALLER ( n n n -- n n )
   {: id:n tc:n ts:n :}
   ARN-CALL ARENA-AT {: base:n :}
   0 0 PROF-CALL-SLOTS 0 ?do
      i PROF-CALL-ENT * base + N>CELL @ 0<> if
         id i SLOT-KEY @ 1- PROF-REC-BITS rshift = if
            i SLOT-COUNT @ i tc ts BETTER
         then
      then
   loop ;

: CALLERS ( n n -- )
   {: id:n denom:n :}
   MAX-N -1 PROF-CALLERS 0 ?do
      id -rot NEXT-CALLER
      over 0= if leave then
      2dup denom CALLER-LINE
   loop
   2drop ;

\ The ID's best (count, ID) after the threshold; count 0 for none.
: NEXT-ROW ( n n bool -- n n )
   {: tc:n ti:n incl:bool :}
   0 0 ARN-IDS ARENA@ 0 ?do i incl RANK i tc ti BETTER loop ;

: RANKED-ROW ( n n -- )
   {: id:n tot:n :}
   id tot TEXT-ROW  id id INCL CALLERS ;

: SECTION ( n bool -- )
   {: tot:n incl:bool :}
   MAX-N -1 PROF-ROWS 0 ?do
      incl NEXT-ROW
      over 0= if leave then
      dup tot RANKED-ROW
   loop
   2drop ;

: TEXT-SECTIONS ( n -- )
   dup false SECTION  s" by inclusive" SAY NL  true SECTION ;

: COMMA ( bool -- ) if s" ," SAY then ;

\ A profile ID's name, "(unknown)" for none, as a JSON string's body: " and \
\ escaped, each byte below 32 as \u00XX.
: JSON-NAME ( n -- )
   dup PROF-CALLER-NONE = if drop s" (unknown)" SAY exit then
   REC dup RID-NAME ENT-FIELD @ N>BYTES
   swap RID-LEN ENT-FIELD @ >str {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@
      dup $22 =  over $5C =  or if $5C BYTE then
      dup $20 < if
         s" \u00" SAY  dup 16 / $30 + >U8 BYTE
         15 and dup 10 < if $30 else $57 then + >U8
      then BYTE
   loop ;

: JSON-ROW ( bool n -- bool )
   {: more:bool id:n :}
   id CNT id INCL or 0= if more exit then
   more COMMA  s\" {\"word\":\"" SAY  id JSON-NAME  DQ
   s\" ,\"excl\":" SAY  id CNT 1 NUM
   s\" ,\"incl\":" SAY  id INCL 1 NUM  s" }" SAY  true ;

: JSON-ROWS ( -- )
   s\" ,\"rows\":[" SAY
   false ARN-IDS ARENA@ 0 ?do i JSON-ROW loop drop
   s" ]" SAY ;

: JSON-EDGE ( bool n -- bool )
   {: more:bool slot:n :}
   slot SLOT-KEY @ dup 0= if drop more exit then
   1- {: k:n :}
   more COMMA  s\" {\"word\":\"" SAY
   k PROF-REC-BITS rshift JSON-NAME  DQ
   s\" ,\"caller\":\"" SAY  k PROF-REC-MASK and JSON-NAME  DQ
   s\" ,\"n\":" SAY  slot SLOT-COUNT @ 1 NUM  s" }" SAY  true ;

: JSON-EDGES ( -- )
   s\" ,\"edges\":[" SAY
   false PROF-CALL-SLOTS 0 ?do i JSON-EDGE loop drop
   s\" ]}\n" SAY ;

: UNARMED ( bool -- )
   if s\" {\"samples\":0,\"armed\":false}\n"
   else s\" profiler not armed\n" then SAY ;

: REPORT ( bool -- n )
   {: json:bool :}
   OUT-OPEN
   PROF-ARENA BAND-CELL @ 0= if json UNARMED OUT-END exit then
   PROF-TOT BAND-CELL @ {: tot:n :}
   FOLD  WORDSUM {: words:n attr:n :}
   tot words json HEAD-SAMPLES  attr json HEAD-TABLES
   json if JSON-ROWS JSON-EDGES else tot TEXT-SECTIONS then
   OUT-END ;

\ Whether the ID is issued and not retired: a retired record's start is 0.
: ROW-ISSUED? ( n -- bool )
   {: id:n :}
   PROF-ARENA BAND-CELL @ 0= if false exit then
   id 0<  id ARN-IDS ARENA@ >=  or if false exit then
   id REC RID-START ENT-FIELD @ 0<> ;

: ROW-REPORT ( n -- n )
   {: id:n :}
   OUT-OPEN
   id ROW-ISSUED? if
      FOLD  id PROF-TOT BAND-CELL @ RANKED-ROW
   else
      s" profiler: no row for that record" SAY NL
   then
   OUT-END ;

\ Its deepest data stack is 11 cells, under the 64 the SIGALRM entry gives
\ it: a caller line's percent digits. A sample cannot throw, so a report cut
\ short exits with the status an uncaught E-FS-IO has.
: LIMIT-EXIT ( -- )
   false REPORT {: cause:n :}
   s" "
   cause WHOLE = if EXIT-STATUS:PROF-LIMIT else EXIT-STATUS:UNCAUGHT then
   die-closed ;
host

\ THE SAMPLER. The SIGALRM entry calls SAMPLE with the interrupted pc, sp,
\ link register and frame pointer (x30 and x29; 0 and rbp on x86-64; in a
\ throw's switch the catcher's staged pc, link and frame pointer), region
\ register and dictionary base, the region register zeroed, so SAMPLE and
\ every word it calls keep the rules FIND keeps.
\ Admission is spec/ProfClock.tla's handshake: PROF-ARMED, read by atomic@,
\ must be ARMED-RUNS; PROF-IN is raised by an atomic add and PROF-ARMED read
\ again, and every way out lowers PROF-IN but the limit's: the limit report
\ runs still counted in, so no control word changes the counters under it.
\ A word that leaves ARMED-RUNS stores the new state, then waits for PROF-IN
\ to read 0, so either the sample reads the new state and leaves, or the word
\ waits for it. Only the owner thread samples. Linux's timer signals the
\ owner alone; macOS's is the process-wide ITIMER_REAL, whose SIGALRM the
\ kernel gives any thread that does not block it. Another thread forwards
\ SIGALRM to ARN-OWNER-TID unless that is its own handle, as a Linux tid
\ reissued after the owner ended can be, and writes no profiler state.
\ A sample weighs the whole intervals since ARN-LAST on the mono-ns clock,
\ in ARN-TICKS nanoseconds, with ARN-CARRY's remainder: the weights sum to
\ the time armed, however many ticks one late signal stands for. A sample
\ that weighs 0 moves ARN-SEQ only.
\ The walk names callers from the interrupted return address, then follows
\ the frame records from the frame pointer, each above the last and below the
\ walk's end: the stack's top on the owner's
\ stack, else the end of sp's 4 KiB block, which is mapped because sp is. On
\ arm64 the return address is x30; on x86-64 the entry passes none and
\ LINK-PICK reads it by the interrupted unit's shape. Each word the walk names
\ and the one it names next are an edge (callee -> caller), counted once per
\ sample, so no edge exceeds its callee's inclusive count; a caller compiled
\ after the index, or none at all, is PROF-CALLER-NONE. An engine helper with
\ a record of its own is a row like a word's. Habu code in no indexed unit is
\ other and C foreign: arm64 walks both from x30; on x86-64, where C may use
\ rbp for anything, neither names a caller. A sample in code compiled after
\ the index keeps its pc, return-address cells and weight for REPLAY, both
\ machines alike.
\ The timer is one-shot: a sample the owner took re-arms it ARN-TICKS ahead
\ while still counted in, so the next tick comes an interval after this
\ sample ends and a control word's later stop wins.
private
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL

DATA-VA RBASE-CELL + constant RBASE-AT
DATA-VA TEXT-SIZE-CELL + constant TEXT-SIZE-AT
\ The handler reads main's header at DATA-VA, never through data-base.
DATA-VA START-CELL + constant CODE-START-AT
DATA-VA END-CELL + constant CODE-END-AT

target

: BAND@ ( n -- n ) BAND-CELL @ ;
: BAND+! ( n n -- ) BAND-CELL +! ;

: RUNS? ( -- bool ) PROF-ARMED BAND-CELL atomic@ ARMED-RUNS = ;
: IN+ ( n -- ) PROF-IN BAND-CELL atomic-add drop ;

: ADMIT? ( -- bool )
   RUNS? 0= if false exit then
   1 IN+
   RUNS? if true exit then
   -1 IN+ false ;

: OWNER? ( -- bool ) thread-self ARN-OWNER ARENA@ = ;
: FORWARD ( -- )
   thread-handle {: self:n :}
   ARN-OWNER-TID ARENA@ dup self <> if SIGALRM thread-signal else drop then
   self thread-release ;

: WEIGH ( -- n )
   mono-ns {: now:n :}
   now ARN-LAST ARENA@ -  ARN-CARRY ARENA@ + {: d:n :}
   now ARN-LAST ARENA!
   1 ARN-SEQ ARENA+!
   d ARN-TICKS ARENA@ / {: w:n :}
   d  w ARN-TICKS ARENA@ * -  ARN-CARRY ARENA!
   w ;

\ pc lies in [base, base + len).
: SPANS? ( n n n -- bool )
   {: pc:n base:n len:n :}
   pc base - dup 0< 0= swap len < and ;

: REGION? ( n -- bool )
   CODE-START-AT N>CELL @  CODE-END-AT N>CELL @  CODE-START-AT N>CELL @ -  SPANS? ;
\ Habu code compiled after the index.
: NEW? ( n -- bool ) dup REGION? swap ARN-HI ARENA@ >= and ;
: KERNEL? ( n -- bool ) RBASE-AT N>CELL @ TEXT-SIZE-AT N>CELL @ SPANS? ;
: HABU? ( n -- bool ) dup REGION? swap KERNEL? or ;

\ The entry of the word a return address returns into.
: RET-ENTRY ( n -- n ) 1- FIND ;

: BLOCK-END ( n -- n )
   {: sp:n :}
   sp ARN-WALK ARENA@ cells +  sp PROF-PAGE-MASK or 1+  min ;

\ The walk's end: the owner's stack top, else the end of sp's block.
: SCAN-END ( n -- n )
   {: sp:n :}
   sp ARN-STACK-LOW ARENA@ >=  sp ARN-STACK-TOP ARENA@ < and if
      ARN-STACK-TOP ARENA@ exit
   then
   sp BLOCK-END ;

\ seed is the ID the walk named last, -1 for none; answers the next seed.
: FRAME ( n n n -- n )
   {: seed:n ret:n w:n :}
   ret RET-ENTRY {: entry:n :}
   entry 0= if
      ret 1- NEW? 0= if seed exit then
      seed PROF-CALLER-NONE w EDGE  -1 exit
   then
   entry ENT-ID@ {: caller:n :}
   caller seed = if seed exit then
   1 ARN-FRAMES ARENA+!
   entry w INCL-ONCE  seed caller w EDGE
   caller ;

\ A record starts at or above the last one's end, lo, so the walk ends.
\ end - fp, not fp + 16, so a garbage fp cannot wrap past end.
: RECORD? ( n n n -- bool )
   {: lo:n fp:n end:n :}
   lo fp <=  end fp - 2 cells >=  and ;

\ NEXT-RET moves a walk's place, past the last record and the frame pointer,
\ to the next record, and answers its return address, 0 for none.
: NEXT-RET ( n n n -- n n n )
   {: lo:n fp:n end:n :}
   lo fp end RECORD? 0= if lo fp 0 exit then
   fp 2 cells +  fp N>CELL @  fp CELL + N>CELL @ ;

\ The first four frame records' return addresses, 0 for none.
: RECORD-RETS ( n n -- n n n n )
   {: fp:n sp:n :}
   sp SCAN-END {: end:n :}
   sp fp end NEXT-RET {: lo1:n fp1:n r1:n :}
   r1 0= if 0 0 0 0 exit then
   lo1 fp1 end NEXT-RET {: lo2:n fp2:n r2:n :}
   r2 0= if r1 0 0 0 exit then
   lo2 fp2 end NEXT-RET {: lo3:n fp3:n r3:n :}
   r3 0= if r1 r2 0 0 exit then
   r1 r2 r3  lo3 fp3 end NEXT-RET nip nip ;

HB-TARGET-ARM64? [if]
: STEP ( n n n n n n -- n n n )
   {: seed:n lo:n fp:n ret:n end:n w:n :}
   seed ret w FRAME  lo fp ;
[then]

HB-TARGET-ARM64? 0= [if]
\ A return address into a faulted unit with no record has the unit's own in
\ the cell above it, lo, where the walk then goes on.
: STEP ( n n n n n n -- n n n )
   {: seed:n lo:n fp:n ret:n end:n w:n :}
   seed ret w FRAME {: s:n :}
   ret UNRECORDED? 0=  end lo - CELL <  or if s lo fp exit then
   s  lo N>CELL @  w FRAME  lo CELL +  fp ;
[then]

\ Name the callers of seed from a place up to end.
: CLIMB ( n n n n n -- )
   {: end:n w:n :}
   begin end NEXT-RET dup 0<> while end w STEP repeat
   drop 2drop  PROF-CALLER-NONE w EDGE ;

\ id is the sampled word's ID, -1 when it has none; link 0 names no caller,
\ above, when not 0, is the return address of link's word.
: WALK ( n n n n n n -- )
   {: id:n link:n above:n fp:n sp:n w:n :}
   id link w FRAME  above w FRAME  sp fp  sp SCAN-END  w CLIMB ;

\ The sample is the entry's word's own; answers its ID for the walk.
: CHARGE ( n n -- n )
   {: entry:n w:n :}
   entry ENT-ID@ {: id:n :}
   w id CNT-CELL +!
   entry w INCL-ONCE
   id ;

HB-TARGET-ARM64? [if]

\ The place past a foreign sample's nearest indexed word and that word's
\ entry, 0 when the walk's bounds hold none.
: FCALLER ( n n n n -- n n n )
   {: link:n end:n :}
   link RET-ENTRY dup 0<> if exit then drop
   begin end NEXT-RET dup 0<> while
      RET-ENTRY dup 0<> if exit then drop
   repeat ;

: OTHER ( n n n n -- )
   {: link:n fp:n sp:n w:n :}
   w PROF-OTHER BAND+!
   -1 link 0 fp sp w WALK ;

: FOREIGN ( n n n n -- )
   {: link:n fp:n sp:n w:n :}
   sp SCAN-END {: end:n :}
   sp fp link end FCALLER {: lo:n next:n entry:n :}
   entry 0= if w PROF-FOREIGN BAND+! exit then
   w ARN-FCALLED ARENA+!
   entry w CHARGE  lo next end w CLIMB ;

\ The return address of a sample in entry e: x30; none above it.
: LINK ( n n n n n -- n n )
   {: pc:n sp:n link:n fp:n e:n :}
   link 0 ;

\ A deferred sample's return-address cells: x30, none, the first four
\ records'.
: DEFER-CELLS ( n n n -- n n n n n n )
   {: link:n fp:n sp:n :}
   link 0  fp sp RECORD-RETS ;
[then]

HB-TARGET-ARM64? 0= [if]

\ Habu code in no indexed unit, or C, which may use rbp for anything: a
\ sample there names no caller.
: OTHER ( n n n n -- )
   {: link:n fp:n sp:n w:n :}
   w PROF-OTHER BAND+! ;

: FOREIGN ( n n n n -- )
   {: link:n fp:n sp:n w:n :}
   w PROF-FOREIGN BAND+! ;

\ A deferred sample's return-address cells: [rsp], [rsp + 8], the first four
\ records'.
: DEFER-CELLS ( n n n -- n n n n n n )
   {: link:n fp:n sp:n :}
   sp N>CELL @  sp CELL + N>CELL @  fp sp RECORD-RETS ;

\ The return address of a sample in entry e, by LINK-CELL, and the one in
\ the cell above it when it returns into a faulted unit with no record; a
\ record's is the walk's.
: LINK ( n n n n n -- n n )
   {: pc:n sp:n link:n fp:n e:n :}
   pc e LINK-CELL {: k:n :}
   k 2 = if fp sp RECORD-RETS 2drop drop 0 exit then
   sp k cells + {: at:n :}
   at N>CELL @ {: ret:n :}
   ret UNRECORDED? 0= if ret 0 exit then
   ret  at CELL + N>CELL @ ;
[then]

: HABU-CONTEXT? ( n n -- bool )
   {: region:n dbase:n :}
   region ARN-OWNER-DATA ARENA@ =  dbase PROF-DBASE BAND@ = and ;

\ True for Habu code; else C. Code compiled after the index is deferred: the
\ sample's walk names the callers the frame records hold, and REPLAY picks
\ the return address, as it can only by the unit pc lies in.
: UNNAMED ( n n n n n -- bool )
   {: pc:n link:n fp:n sp:n w:n :}
   pc NEW? if
      pc  link fp sp DEFER-CELLS  w DEFER-SAMPLE
      -1 0 0 fp sp w WALK true exit
   then
   pc HABU? if link fp sp w OTHER true exit then
   link fp sp w FOREIGN false ;

\ True for Habu code, the only kind that may reach the limit.
: ATTRIBUTE ( n n n n n n n -- bool )
   {: pc:n sp:n link:n fp:n region:n dbase:n w:n :}
   region dbase HABU-CONTEXT? 0= if link fp sp w FOREIGN false exit then
   pc FIND {: entry:n :}
   entry 0= if pc link fp sp w UNNAMED exit then
   pc sp link fp entry LINK {: ret:n above:n :}
   entry w CHARGE  ret above fp sp w WALK  true ;

: LIMIT? ( n bool -- bool )
   {: w:n habu:bool :}
   w PROF-TOT BAND+!
   PROF-LIM BAND@ {: lim:n :}
   lim 0= if false exit then
   PROF-TOT BAND@ lim < if false exit then
   habu ;

\ An admitted owner's sample.
: TAKE ( n n n n n n -- bool )
   {: pc:n sp:n link:n fp:n region:n dbase:n :}
   WEIGH {: w:n :}
   w 0= if false exit then
   pc sp link fp region dbase w ATTRIBUTE
   w swap LIMIT? ;

\ True: the limit is reached, and the entry runs the limit word.
: SAMPLE ( n n n n n n -- bool )
   {: pc:n sp:n link:n fp:n region:n dbase:n :}
   ADMIT? 0= if false exit then
   OWNER? 0= if FORWARD -1 IN+ false exit then
   pc sp link fp region dbase TAKE if true exit then
   ARN-TICKS ARENA@ ARN-TIMER ARENA@ timer-set
   -1 IN+ false ;
host


\ THE CONTROL SIDE. The control words run under a ticket lock: LOCK takes a
\ ticket from PROF-CTL-NEXT and waits until PROF-CTL-SERVE reads it, UNLOCK
\ serves the next. A sample touches neither cell, so the owner's sample never
\ waits on its own thread. Every control word holds the lock from LOCK to
\ one UNLOCK on every path; RATE frees it before its throw; SAMPLE never
\ takes it. The lock is not reentrant: no word holding it may lower CP or
\ ndict, since REWIND, which runs first, takes it.
\ The clock is PROF-ARMED: ARMED-RUNS while the timer runs and each sample
\ counts, ARMED-HELD while a word holding the lock has stopped it to start it
\ again, 0 once stopped. A word leaving ARMED-RUNS stores the new state, then
\ waits until PROF-IN reads 0, so no sample is part way through; on the
\ owner's thread it reads 0 at once. A hold adds the time since the last
\ sample to ARN-CARRY; a resume starts only a held clock, its first expiry
\ the interval less the carry, so a stopped clock stays stopped. Times are
\ mono-ns nanoseconds.
\ The owner is the thread that ran prof-on. On the main thread the walk's
\ bounds are the stack top boot stored and that top less the soft
\ RLIMIT_STACK; another owner's are its pthread stack's, so a walk on a task
\ reaches the task's entry: PROF-WALK-CELLS above sp hold one `finally` frame
\ of 34 cells, not two, and the walk would lose every caller above.
private

EXPORT BOOT:data-base
EXPORT BOOT:xt!

DATA-VA MAIN-THREAD-CELL + constant MAIN-THREAD
DATA-VA MAIN-STACK-TOP-CELL + constant MAIN-TOP

target

: LOCK ( -- )
   1 PROF-CTL-NEXT BAND-CELL atomic-add {: ticket:n :}
   begin PROF-CTL-SERVE BAND-CELL atomic@ ticket = until ;

\ Only the holder writes PROF-CTL-SERVE.
: UNLOCK ( -- )
   PROF-CTL-SERVE BAND-CELL dup @ 1+ swap atomic! ;

: LEAVE-RUNS ( n -- )
   PROF-ARMED BAND-CELL atomic!
   begin PROF-IN BAND-CELL atomic@ 0= until ;

\ ARMED-RUNS goes in before the timer starts, so a sample that reads it
\ reads the session's cells. ns is the first expiry.
: CLOCK-ARM ( n -- )
   ARMED-RUNS PROF-ARMED BAND-CELL atomic!  ARN-TIMER ARENA@ timer-set ;

: CLOCK-STOP ( -- )
   PROF-ARENA BAND-CELL @ 0= if exit then
   ARN-OWNER-TID ARENA@ 0= if exit then
   0 ARN-TIMER ARENA@ timer-set ;

\ An ARN-USEC of 0 is the 1000 us default, written back.
: CLOCK-MARK ( -- )
   ARN-USEC ARENA@ dup 0= if drop 1000 dup ARN-USEC ARENA! then
   1000 * ARN-TICKS ARENA!
   mono-ns ARN-LAST ARENA! ;

: CLOCK-HOLD ( -- )
   PROF-ARMED BAND-CELL atomic@ ARMED-RUNS = if
      ARMED-HELD LEAVE-RUNS
      PROF-ARENA BAND-CELL @ 0<> if
         mono-ns ARN-LAST ARENA@ - ARN-CARRY ARENA+!
      then
   then
   CLOCK-STOP ;

\ A carry of a whole interval or more leaves 1 us to the first expiry.
: CLOCK-RESUME ( -- )
   PROF-ARMED BAND-CELL atomic@ ARMED-HELD <> if exit then
   CLOCK-MARK
   ARN-CARRY ARENA@ ARN-TICKS ARENA@ 2dup < if
      swap -
   else
      2drop 1000
   then
   CLOCK-ARM ;

: ARENA-MAP-TEXT ( -- str ) s" hb: prof-on: cannot map the profiler arena" ;
: TIMER-AIM-TEXT ( -- str ) s" hb: prof-on: cannot create the profiler's timer" ;

: ARENA-MAP ( -- )
   PROF-ARENA BAND-CELL @ 0<> if exit then
   MEM-ADDR-ANY ARN-BYTES MEM-PROT-RW MEM-MAP-PRIVATE-ANON
   MEM-ANON-FD MEM-OFF-ZERO mmap
   dup 0< if ARENA-MAP-TEXT DIE then
   PROF-ARENA BAND-CELL ! ;

\ ARN-OWNER-TID is 0 before the handle and the timer go back, so a
\ forwarding sample reads no thread.
: OWNER-RELEASE ( -- )
   PROF-ARENA BAND-CELL @ 0= if exit then
   ARN-OWNER-TID ARENA@  0 ARN-OWNER-TID ARENA!
   dup 0<> if ARN-TIMER ARENA@ timer-drop  thread-release else drop then ;

\ The soft limit, or PROF-STACK-BYTES when it is above the top as unsigned:
\ RLIM_INFINITY is on both hosts, and a negative limit is above every top.
: STACK-LIMIT ( n n -- n )
   {: soft:n top:n :}
   soft 0<  soft top > or if PROF-STACK-BYTES else soft then ;

: MAIN-BOUNDS ( n -- )
   {: soft:n :}
   MAIN-TOP N>CELL @ {: top:n :}
   top ARN-STACK-TOP ARENA!
   top  soft top STACK-LIMIT -  ARN-STACK-LOW ARENA! ;

\ The calling thread's stack top and lowest address, 0 0 when the host
\ rejects the read.
PROCESS-SYMBOLS
FUNCTION: SELF-CALL pthread_self ( -- n ) ;FUNCTION

HB-TARGET-LINUX? [if]
64 constant ATTR-BYTES      \ glibc's pthread_attr_t: 64 bytes on aarch64, 56 on x86-64
FUNCTION: GETATTR-CALL pthread_getattr_np ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: GETSTACK-CALL pthread_attr_getstack ( ^u8 ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: DESTROY-CALL pthread_attr_destroy ( ^u8 -- i32 ) ;FUNCTION

\ buf: the attributes, then the stack's lowest address and its size.
: READ-BOUNDS ( ^u8 NUMBER:alloc-byte-len -- n n )
   drop {: buf :}
   SELF-CALL buf GETATTR-CALL 0<> if 0 0 exit then
   buf  buf ATTR-BYTES +  buf ATTR-BYTES + CELL +  GETSTACK-CALL {: rc:n :}
   buf DESTROY-CALL drop
   rc 0<> if 0 0 exit then
   buf ATTR-BYTES + CELL-VIEW @ {: low:n :}
   low  buf ATTR-BYTES + CELL + CELL-VIEW @ +  low ;

: THREAD-BOUNDS ( -- n n )
   ATTR-BYTES 2 cells + MEM:BYTES-ALLOC-LEN [: READ-BOUNDS ;] MEM:WITH-BYTES ;
[then]

HB-TARGET-MACOS? [if]
FUNCTION: STACKADDR-CALL pthread_get_stackaddr_np ( n -- n ) ;FUNCTION
FUNCTION: STACKSIZE-CALL pthread_get_stacksize_np ( n -- n ) ;FUNCTION

: THREAD-BOUNDS ( -- n n )
   SELF-CALL {: t:n :}
   t STACKADDR-CALL  dup t STACKSIZE-CALL - ;
[then]

\ soft is the soft RLIMIT_STACK. ARN-OWNER-DATA is the owner's DATA.
: OWNER ( n -- )
   {: soft:n :}
   OWNER-RELEASE
   timer-aim dup 0< if TIMER-AIM-TEXT DIE then ARN-TIMER ARENA!
   thread-handle ARN-OWNER-TID ARENA!
   data-base PTR>N ARN-OWNER-DATA ARENA!
   thread-self dup ARN-OWNER ARENA!
   MAIN-THREAD N>CELL @ = if
      soft MAIN-BOUNDS
   else
      THREAD-BOUNDS ARN-STACK-LOW ARENA!  ARN-STACK-TOP ARENA!
   then ;

\ PROF-TOT, its buckets and, for every ID issued since SESSION-START, its counts
\ and its stamp. Needs the arena.
: BAND-CLEAR ( -- )
   0 PROF-TOT BAND-CELL !  0 PROF-OTHER BAND-CELL !
   0 PROF-FOREIGN BAND-CELL !
   ARN-IDS ARENA@ {: ids:n :}
   TAB-CNT ids TABLE-CLEAR  TAB-INCL ids TABLE-CLEAR  TAB-STAMP ids TABLE-CLEAR ;

\ soft is the soft RLIMIT_STACK. The clock is stopped through the clears
\ and the rebuild; CLOCK-ARM starts it. BAND-CLEAR runs over the last session's
\ IDs, which SESSION-START forgets.
: START ( n n -- )
   {: n:n soft:n :}
   0 LEAVE-RUNS
   n PROF-LIM BAND-CELL !  dbase@ PROF-DBASE BAND-CELL !
   ARENA-MAP  BAND-CLEAR  soft OWNER
   SESSION-START SNAPSHOT INDEX-BUILD INDEX-SORT
   COUNTERS-CLEAR CALL-CLEAR
   sample-signal  CLOCK-MARK  ARN-TICKS ARENA@ CLOCK-ARM ;

\ GET throws before the lock is taken.
: ON ( n -- )
   OS-LIMIT:STACK OS-LIMIT:GET drop
   LOCK START UNLOCK ;

\ The handler, the index and every count stay for a report.
: OFF ( -- )
   LOCK  0 LEAVE-RUNS  CLOCK-STOP  OWNER-RELEASE  UNLOCK ;

\ The index stays, so the next phase skips the sort.
: RESET ( -- )
   LOCK  CLOCK-HOLD
   PROF-ARENA BAND-CELL @ 0<> if BAND-CLEAR COUNTERS-CLEAR CALL-CLEAR then
   CLOCK-RESUME  UNLOCK ;

\ Takes a report's OUT-CAUSE; the caller has freed the lock, which no throw frees.
: ?SENT ( n -- )
   {: cause:n :}
   cause WHOLE = if exit then
   cause E-FS-IO FS:ERRNO-STOP ;

\ The held clock keeps a sample out between the report's reads of PROF-TOT
\ and the counts.
: SYNCED-REPORT ( bool -- )
   LOCK  CLOCK-HOLD  SYNC  REPORT  CLOCK-RESUME  UNLOCK  ?SENT ;

: TEXT ( -- ) false SYNCED-REPORT ;
: JSON ( -- ) true SYNCED-REPORT ;

\ The ID of ordinal n, -1 for none.
: ROW-ID ( n -- n )
   {: n:n :}
   PROF-ARENA BAND-CELL @ 0= if -1 exit then
   n 0<  n ndict@ >=  or if -1 exit then
   n LIVE @ 1- ;

: ROW ( n -- )
   LOCK  CLOCK-HOLD  SYNC  ROW-ID ROW-REPORT  CLOCK-RESUME  UNLOCK  ?SENT ;

\ n is in microseconds; a resume reads it, so it binds the next interval.
: RATE ( n -- )
   {: n:n :}
   LOCK
   TIMER-MAX-USEC n U< if UNLOCK E-PROF-RATE throw then
   ARENA-MAP  n ARN-USEC ARENA!  UNLOCK ;

\ The record whose indexed word holds pc, -1 for none or a retired one.
: PC-OWNER ( n -- n )
   PROF-ARENA BAND-CELL @ 0= if drop -1 exit then
   FIND dup 0= if drop -1 exit then
   ENT-ID@ RID-OWNER ID-CELL @ ;

: PC>REC ( n -- n ) LOCK PC-OWNER UNLOCK ;

\ Whether an ordinal at or above nd has an ID.
: LIVE-FROM? ( n -- bool )
   begin dup ndict@ < while
      dup LIVE @ 0<> if drop true exit then
      1+
   repeat
   drop false ;

\ Every indexed span ends at or below cp@, ARN-HI at the highest, so one
\ meets [cp, cp@) exactly when cp is below ARN-HI.
: INDEX-MEETS? ( n -- bool ) ARN-HI ARENA@ U< ;

\ Whether a deferred slot's cell holds an address in [cp, cp@).
: CELL-IN? ( n n n -- bool )
   {: slot:n cell:n cp:n :}
   slot cell DEF-CELL @  cp  cp@ cp -  SPANS? ;

\ A replay names the callers from any of its return-address cells.
: SLOT-IN? ( n n -- bool )
   {: slot:n cp:n :}
   slot 0 cp CELL-IN?
   slot PROF-SLOT-LINK cp CELL-IN? or
   slot PROF-SLOT-NEXT cp CELL-IN? or
   slot PROF-SLOT-FRAME cp CELL-IN? or
   slot PROF-SLOT-OUTER cp CELL-IN? or
   slot PROF-SLOT-THIRD cp CELL-IN? or
   slot PROF-SLOT-FOURTH cp CELL-IN? or ;

: DEFER-IN? ( n -- bool )
   {: cp:n :}
   0 begin dup ARN-DEFER ARENA@ < while
      dup cp SLOT-IN? if drop true exit then
      1+
   repeat
   drop false ;

\ A deferred pc names no ordinal until a sync, so a falling ndict meets
\ every deferred sample.
: DEFERRED? ( n n -- bool )
   {: cp:n nd:n :}
   ARN-DEFER ARENA@ 0= if false exit then
   nd ndict@ < if true exit then
   cp DEFER-IN? ;

\ An ordinal with no ID has no span RETIRE can see until a sync names it, so
\ a falling CP syncs while one is pending.
: PENDING-MEETS? ( n -- bool )
   cp@ U< 0= if false exit then
   PENDING ndict@ < ;

: REWIND? ( n n -- bool )
   {: cp:n nd:n :}
   cp PENDING-MEETS? if true exit then
   nd LIVE-FROM? if true exit then
   cp INDEX-MEETS? if true exit then
   cp nd DEFERRED? ;

\ RETIRE needs the arena.
: RECLAIM ( n n -- )
   {: cp:n nd:n :}
   PROF-ARENA BAND-CELL @ 0= if exit then
   ARN-IDS ARENA@ 0= if exit then
   cp nd REWIND? 0= if exit then
   CLOCK-HOLD  SYNC  cp nd RETIRE  PRUNE  CLOCK-RESUME ;

\ Runs before cp! sets CP to cp, whichever way it moves, or ndict falls to nd,
\ the one not moving passed as it is: the samples are named before their code goes.
: REWIND ( n n -- ) LOCK RECLAIM UNLOCK ;

\ REWIND-CELL's word: on Linux the memory profiler also names code by address.
HB-TARGET-LINUX? [if]
: REWOUND ( n n -- ) 2dup REWIND  MEMORY-PROFILER:REWOUND ;
[then]
HB-TARGET-LINUX? 0= [if]
: REWOUND ( n n -- ) REWIND ;
[then]

\ n is the fork's answer, 0 in the child, whose clock stays held; the parent's
\ carry takes the fork's time, which is the program's.
: HELD-FORK ( [ -- n ] -- n )
   CLOCK-HOLD  mono-ns {: t:n :}  execute
   dup 0<>  PROF-ARMED BAND-CELL atomic@ ARMED-HELD =  and if
      mono-ns t - ARN-CARRY ARENA+!  CLOCK-RESUME
   then ;

public

\ Runs the fork with the control lock and the clock held, so the child copies
\ no control word's or sample's stores part way.
: ACROSS-FORK ( [ -- n ] -- n )
   LOCK [: HELD-FORK ;] [: UNLOCK ;] finally ;

global

\ At n sample intervals it reports and exits EXIT-STATUS:PROF-LIMIT, or
\ EXIT-STATUS:UNCAUGHT when the report could not be written; 0 samples until
\ prof-off.
: prof-on ( n -- ) ON ;
: prof-off ( -- ) OFF ;
: prof-reset ( -- ) RESET ;
\ The sampling interval in microseconds, from the next interval on.
: prof-rate ( n -- ) RATE ;
\ A report writes all of itself to fd 1 or throws E-FS-IO, its cause in FS:ERRNO.
: prof-report ( -- ) TEXT ;
: prof-json ( -- ) JSON ;
\ The report row for dictionary record n.
: prof-row ( n -- ) ROW ;
\ The record whose indexed word holds pc, -1 when none owns it.
: prof-pc>rec ( n -- n ) PC>REC ;
host

public

\ A build runs it, so the stores reach the target written.
: INSTALL ( -- )
   ['] SAMPLE data-base PROVIDED-XT:SAMPLE-CELL + xt!
   ['] LIMIT-EXIT data-base PROVIDED-XT:LIMIT-CELL + xt!
   ['] REWOUND data-base PROVIDED-XT:REWIND-CELL + xt! ;

;package
