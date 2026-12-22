\ linker.f - the cross-build: WITH opens a data space for the build's target, runs the body there and closes it, and
\ each part of a file links its object or compiles (docs/architecture.md "Builds").

require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/le.f
require src/lib/os-memory.f
require src/lib/sort.f
require src/lib/build-out.f
require src/lib/fmt.f
require src/lib/reason.f
require src/habu/layout.f
require src/os/fixed-layout.f
require src/habu/fnv.f
require src/habu/boot-cells.f
require src/habu/xref.f
require src/habu/prims.f                \ PRIM-SPEC: the owned primitives' specs
require src/habu/address-cells.f
require src/habu/interpreter.f
require src/habu/intern.f
require src/core/include.f
require src/core/compile-reads.f
require src/compiler/target/model.f
require src/compiler/target/native-binding.f
require src/compiler/native/abi.f
require src/compiler/native/shadow.f
require src/compiler/native/publish.f
require src/habu/link-band.f
require src/habu/address-carrier.f
require src/compiler/binding.f
require src/compiler/native/dict.f
require src/compiler/native/emission.f
require src/compiler/target.f
require src/habu/link-code.f
require src/habu/link-kernel.f
require src/lib/at-exit.f
require src/lib/ffi-abi.f

package LINKER
private
EXPORT BOOT:ptr-cell!
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:xt!

\ The linker's failed build: -9690..-9699, minted here, in the package its codes
\ belong to (docs/forth-card.md § 6).
-9690 constant E-LINKER-FIRST
-9699 constant E-LINKER-LAST

\ The open's last completed step. Past open, loading: a file's load runs, key to last BUILT entry, its requests' loads
\ included; returned: its body returned; failed: a load threw; caught: a caught text failed and left words or data.
ENUM step none mapped shadowed moved checked required objects routed open loading returned failed caught ;ENUM
TYPED-VARIABLE PROGRESS step

public
-9690 s" a file of this build failed: the build loads no other file and writes no object or program" ERROR:CODE E-FAILED
-9691 s" a file of this build changed an earlier record or code, or stored into a cell no file holds" ERROR:CODE E-STORE
-9692 s" a store into a cell of hb's header that the target's data holds: its DATA-START is below hb's" ERROR:CODE E-HEAP-STORE
-9693 s" a file of this build made a wordlist no package of it holds" ERROR:CODE E-WORDLIST
private

EXPORT CHECK:READ-ALIAS
EXPORT CHECK:READ-FACTS
EXPORT CHECK:READ-UNDEFINE
EXPORT CHECK:AMENDED
EXPORT CHECK:PRIMITIVE-FACTS
EXPORT CHECK:OWNED-FACTS
EXPORT CHECK:FACTS@
EXPORT CHECK:WORDLIST-PACKAGE
EXPORT INTERPRETER:PUBLISH-ALIAS
EXPORT CODE-RECLAIM:TRUNCATE
EXPORT REQUIRE-REG:REQUIRE-KNOWN?
EXPORT SOURCE-EVENT:EVENT-DEPTH@
EXPORT SOURCE-EVENT:EVENT-SPELLED@
EXPORT SOURCE-EVENT:EVENT-TOK@
EXPORT XREF:REVIVE-BELOW
EXPORT XREF:RETIRE-IF-TASKS
EXPORT XREF:XREF-PKG-PRIVATE

TYPED-VARIABLE ENGINE? bool          \ the mode is "engine"
TYPED-VARIABLE KERNEL? bool          \ the mode is "kernel" or "prims": hb's own layout, no program
TYPED-VARIABLE PRIMS? bool            \ the mode is "prims": hb's own primitive specs
DYNAMIC-BUFFER HELD u8               \ the primitive specs LINKER:PRIM-SPECS holds for the next kernel build, HELD-U long
variable HELD-U
TYPED-VARIABLE STARTED? bool         \ the build's shared start has ended (STARTED)
TYPED-VARIABLE TARGET RTARGET:resolved-target   \ the target the build's program runs on
\ The machines of an object's even and odd emissions: SHADOW fixes them while the shadow it
\ opens stands.
TYPED-VARIABLE EVEN-ARCH CTARGET:arch
TYPED-VARIABLE ODD-ARCH CTARGET:arch
TYPED-VARIABLE BASE nullable<u8> SCRATCH-ONLY   \ the space's first byte, once MAP maps it
variable SPACE-SIZE                  \ the space's size; MAP maps ROUTED-BYTES more below BASE
variable FIRST-REC                   \ ndict@ at the open: records from here are the space's
variable OPEN-DP                     \ here's distance once open; header data is [BASE, OPEN-DP)
variable OPEN-TASKS                  \ hb's live tasks at the open (TASKS-LIVE-CELL)
variable OPEN-SENT                   \ REJECTION:SENT at the open
TYPED-VARIABLE BODY [ -- renders nominal roots ]
variable COMPILED-N                  \ files the last build compiled
variable LINKED-N                    \ files the last build linked
TYPED-VARIABLE PRIOR-RUNNER [ str str str [ n n -- nominal ] -- renders nominal roots ]

\ The host cells a build changes; RESTORE puts them back.
variable SAVED-DP
variable SAVED-FLOOR
variable SAVED-CEILING
variable SAVED-DPHW
variable SAVED-DATA-FLOOR
variable SAVED-GLOBAL-WL
variable SAVED-NAMESPACE-WL
variable SAVED-TYPES-WL
variable SAVED-COMMA-RUN
variable SAVED-COMMA-END
variable SAVED-COMMA-BASE
variable SAVED-DATUM
variable SAVED-LASTC
variable SAVED-CURRENT
variable SAVED-WIDN                  \ read before MOVE-IN mints the space's wordlists
variable SAVED-FLAGS                 \ hb's newest record's flags (NEWEST-FLAGS)
\ hb's GENIO-ABI band: a device a build selects has its handler in the space.
GENIO-ABI:END GENIO-ABI:OUT-CELL - BUFFER: SAVED-ROUTING
\ hb's package-access policy band: a build's body may admit its own packages and seal.
POLICY-REQUIRE-CELL cell+ POLICY-NDICT-CELL - constant POLICY-BAND-BYTES
POLICY-BAND-BYTES BUFFER: SAVED-POLICY
DYNAMIC-BUFFER SAVED-ROOT u8         \ hb's source root, SAVED-ROOT-U long: a build's body may set its own
variable SAVED-ROOT-U

\ The u bytes at lo go back to hb's window as its reservation had them, fresh and lazy: true when
\ they did. A munmap would leave a hole in the window.
HB-TARGET-WINDOWS? 0= [if]
$40 constant NORESERVE               \ macOS MAP_NORESERVE
: RENEW ( n n -- bool ) {: lo:n u:n :}
   lo u MEM-PROT-RW MEM-MAP-PRIVATE-ANON-FIXED NORESERVE or MEM-ANON-FD MEM-OFF-ZERO mmap lo = ;
[then]

\ DATA's handler commits a decommitted page again, zeroed, on its next touch.
HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: VIRTUAL-FREE VirtualFree ( n n n -- i32 ) ;FUNCTION
$4000 constant MEM-DECOMMIT
: RENEW ( n n -- bool ) MEM-DECOMMIT VIRTUAL-FREE 0<> ;
[then]

: HOST ( n -- ^n )
   {: off:n :}
   data-base BYTE-VIEW off + CELL-VIEW ;

: HOST@ ( n -- n ) HOST @ ;
: HOST! ( n n -- ) HOST ! ;
: DATA-N ( -- n ) data-base PTR>N ;

\ MAP sets BASE before a build reads the space.
: SPACE-BASE ( -- ^u8 )
   BASE @ MATCH nullable
      none OF s" linker.f: the space is read before MAP maps it" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

\ The space's address, 0 before MAP.
: BASE@ ( -- n )
   BASE @ MATCH nullable
      none OF 0 ENDOF
      some OF PTR>N ENDOF
   ;MATCH ;

\ The space's byte at address v.
: SPACE-ADDR ( n -- ^u8 ) BASE@ - SPACE-BASE + ;

: SPACE-AT ( n -- ^n )
   {: off:n :}
   SPACE-BASE off + CELL-VIEW ;

\ The open space's bytes, [BASE, DP).
: SPACE-DATA ( -- str )
   SPACE-BASE  DP-CELL HOST@ BASE@ - >str ;

: CELL-ENTRIES ( -- ^n n ) SPACE-DATA ADDRESS-CELLS:DATA-SPAN ;

\ An entry's cell offset from the space's start, and its kind (layout.f).
: ENTRY-OFF ( n -- n ) RELOC:XTCELL-OFF-MASK and ;
: SCRATCH-ENTRY? ( n -- bool ) RELOC:XTCELL-SCRATCH-TAG and 0<> ;
: DATA-ENTRY? ( n -- bool ) RELOC:XTCELL-DATA-TAG and 0<> ;
: XT-ENTRY? ( n -- bool )
   RELOC:XTCELL-DATA-TAG RELOC:XTCELL-SCRATCH-TAG or and 0= ;

: CELL-VALUE ( n -- n ) ENTRY-OFF SPACE-AT @ ;

\ Runs only while IMAGE-BASE-CELL is 0 (before IMAGE-IN or after IMAGE-OUT), so no marker reaches
\ the space's table and its index and grown entries are released unlocked.
: UNMAP ( -- )
   ADDRESS-CELLS:INDEX-CELL SPACE-AT ADDRESS-CELLS:INDEX-RELEASE
   RELOC:XTCELL-N-CELL SPACE-AT ADDRESS-CELLS:ENTRIES-RELEASE
   BASE@ ROUTED-BYTES -  SPACE-SIZE @ ROUTED-BYTES +  RENEW 0= if E-MEM-UNMAP throw then ;

\ A build for another target than hb's own.
: CROSS? ( -- bool ) TARGET @ RTARGET:HOST-TARGET RTARGET:SAME? 0= ;

\ The emissions NSHADOW:PUBLISH files per definition: a cross build's target and host copies, or one.
: COPIES ( -- n ) CROSS? if 2 else 1 then ;

\ The space's DATA starts and stops DP where the kernel the link adopts
\ reads them (NATIVE:READ); a kernel build's, or one no object was read for (a
\ Wasm build's, whose WPROF mirrors hb's band through DATA-START), where hb's does.
: OBJECT-LAYOUT? ( -- bool ) KERNEL? @ 0= NATIVE:READ? and ;

: LAYOUT-START ( -- n )
   OBJECT-LAYOUT? if s" DATA-START" NATIVE:SYM exit then
   DATA-START ;

: LAYOUT-CEILING ( -- n )
   OBJECT-LAYOUT? if s" DP-CEILING-OFF" NATIVE:SYM exit then
   DATA-SIZE PROF-CNT-BYTES - ;

\ From BASE, the DP ceiling a compile's allots are checked against: the target's, or the space's end where that is lower.
: ALLOT-BOUND ( -- n ) LAYOUT-CEILING SPACE-SIZE @ min ;

\ ---- the object ----------------------------------------------------------------
\ LOADERS stacks an entry per file whose compile or link is running: its key, then 1
\ for a link, 0 for a compile. LOADS holds each load's path, its offset in KEY-PATHS, 8 bytes; a
\ key is that offset and the count of the build's earlier loads of the path. BUILT holds an entry per
\ piece compiled or linked: its file's key, its number in the file, its time
\ (COMPILED-TIME as it compiled), its first and end record index, its first and end
\ emission, the data pointer as the piece starts and ends, 1 when the piece holds a
\ header-data address (HOLDS-HEADER), else 0, then the piece's stores time (PIECE-STORES-TIME).
\ A FILES entry is a BUILT entry's first FILES-ENTRY-BYTES bytes, its time 0 while no use names
\ the piece whole (REF-FILE).
16 constant KEY-BYTES
KEY-BYTES 80 + constant BUILT-BYTES
KEY-BYTES constant BUILT-PIECE
BUILT-PIECE 8 + constant BUILT-TIME
BUILT-TIME 8 + constant BUILT-FIRST
BUILT-FIRST 16 + constant BUILT-EM
BUILT-EM 16 + constant BUILT-DP
BUILT-DP 16 + constant BUILT-HEADER
BUILT-HEADER 8 + constant BUILT-STORES
KEY-BYTES 16 + constant FILES-ENTRY-BYTES
KEY-BYTES 8 + constant LOADER-BYTES
TYPED-VARIABLE LOADERS nullable<VEC:vector<u8>>
TYPED-VARIABLE LOADS nullable<VEC:vector<u8>>
TYPED-VARIABLE BUILT nullable<VEC:vector<u8>>
TYPED-VARIABLE REFS nullable<VEC:vector<u8>>  \ the object's FILES entries
\ The object's WORDS entries (WORD-ENTRY+), one per earlier word it uses: its FILES entry k from 1, its sum and count
\ (REC-IDS) and its time (WORD-TIMES); WORD-RECS holds each entry's record index.
TYPED-VARIABLE WORD-ENTRIES nullable<VEC:vector<u8>>
TYPED-VARIABLE WORD-RECS nullable<VEC:vector<u8>>
\ The object's EXTENTS entries, one per earlier extent a data reference names (USED-EXT+): its FILES
\ entry k from 1, its kind, sum and count and its time (BUILT-EXTS).
TYPED-VARIABLE USED-EXTS nullable<VEC:vector<u8>>
40 constant USED-EXT-BYTES
TYPED-VARIABLE REQUESTS nullable<VEC:vector<u8>> \ the object's REQUESTS entries
TYPED-VARIABLE PIECES nullable<VEC:vector<u8>> \ the object's PIECES
TYPED-VARIABLE TIMES nullable<VEC:vector<u8>> \ the object's TIMES: the part's block (TIMES+)
TYPED-VARIABLE NAMED-ENTRIES nullable<VEC:vector<u8>> \ the BUILT entries the compiling part's source and spelled texts name whole, 8 bytes each
TYPED-VARIABLE NAMED-RECS nullable<VEC:vector<u8>> \ the records with a time the running scan hit, 8 bytes each, in hit order
TYPED-VARIABLE SPELLS nullable<VEC:vector<u8>> \ the object's NAMES: SPELL-HIT's sums, each open a 0 then its sum
TYPED-VARIABLE RAN-RECS nullable<VEC:vector<u8>> \ the records the compiling part ran, 8 bytes each (RAN-RECORD)
\ Each DYNAMIC-BUFFER word the build compiled or linked, 16 bytes: its record and its buffer's head's address.
TYPED-VARIABLE BUFFER-RECS nullable<VEC:vector<u8>>
\ The object's REACHED: per piece whose data or stores RAN-FILES+ reached, its FILES entry and its stores time, 8 bytes each.
TYPED-VARIABLE REACHED nullable<VEC:vector<u8>>
TYPED-VARIABLE PENDING-PATHS nullable<VEC:vector<u8>> \ the paths the checked part's earlier acts provided, each a FIELD+
TYPED-VARIABLE REQ-PATH nullable<VEC:vector<u8>> \ the path a linked request spells
PATH-CAP BUFFER: UNDER-PATH          \ RESOLVE-UNDER's answer under another root
variable UNDER-PATH-N
TYPED-VARIABLE ENTRY-ROOT nullable<VEC:vector<u8>> \ the root current as the part started (MARKS)
TYPED-VARIABLE EXIT-ROOT nullable<VEC:vector<u8>> \ the root current as the part ended
TYPED-VARIABLE PART-READS nullable<VEC:vector<u8>> \ the reads the part's compile made (READS-KEEP)
TYPED-VARIABLE PART-TEXTS nullable<VEC:vector<u8>> \ the texts the part's compile spelled and the names it looked up (READS-KEEP)
\ Per record of another file the part's compile called (READS-KEEP), its index and the part's held requires before its
\ first call, 8 bytes each.
TYPED-VARIABLE CALL-RECS nullable<VEC:vector<u8>>
TYPED-VARIABLE CALLS nullable<VEC:vector<u8>> \ the object's CALLS (CALLS-LAY)
TYPED-VARIABLE OBJECT nullable<VEC:vector<u8>> \ the object WRITE-OBJECT lays or READ-OBJECT reads
TYPED-VARIABLE PRIOR nullable<VEC:vector<u8>> \ the compiling file's object as the last build left it
\ What the build's one open of the object at READ-PATH found: found holds it in OBJECT with memory keys, missing none.
ENUM last-read unread found missing ;ENUM
TYPED-VARIABLE LAST-READ last-read
TYPED-VARIABLE READ-PATH nullable<VEC:vector<u8>> \ the object path READ-OBJECT read, empty for none
TYPED-VARIABLE OBJ-GROUP nullable<VEC:vector<u8>> \ the objects the build stages, published when it ends
variable OBJ-OWNER \ the data base of the thread that runs the build
TYPED-VARIABLE CODE-COPY nullable<VEC:vector<u8>> \ an emission's bytes as the link fills and places them
TYPED-VARIABLE LATE nullable<VEC:vector<u8>>  \ the file's late private wordlists
TYPED-VARIABLE LOAD-PATHS nullable<VEC:vector<u8>> \ each load's key, then its path below its root as a FIELD+
TYPED-VARIABLE KEY-PATHS nullable<VEC:vector<u8>> \ each loaded or named file's path once, a FIELD+; a key's first cell is its offset
TYPED-VARIABLE OBJ-PATHS nullable<VEC:vector<u8>> \ the object's PATHS as WRITE-OBJECT lays it
TYPED-VARIABLE OBJ-NAME nullable<VEC:vector<u8>> \ an object's name below BUILD-OUT:OBJ$'s directory
\ INPUTS: a record per part the build linked or compiled and per loader event made while no load was open other than the
\ request that starts a load, which is that load's first part's (TOP-EV), in the order they ran, each number 8 bytes and
\ each path a FIELD+, each record its kind first. A part's (INPUT-PART): its canonical source path; its stamp
\ (STAMP-BYTES); its entry root, exit root and compile reads (INPUT); the request no part made that loaded it (TOP-EV):
\ its kind, -1 for none, -2 for one not seen, the root current as it was made and its spelled path; its act count, then
\ per act its kind, spelled path, root and the canonical path the spelling resolves to under that root; its request's
\ kind, -1 for none, spelled and loaded paths. An UNLINKABLE part's record keeps its source path; its size is -1, its
\ roots and reads empty, its requests -1 and its acts none. An event's (EV-INPUT): the root current as it was made, its
\ spelled path and the canonical path it found.
TYPED-VARIABLE INPUTS nullable<VEC:vector<u8>>
0 constant INPUT-PART
1 constant INPUT-SKIP                \ a require the registry held
2 constant INPUT-PROVIDE
DYNAMIC-BUFFER BUILT-PATHS n         \ BUILT entry r's path: its FIELD+'s offset in LOAD-PATHS
KEY-BYTES BUFFER: FILE-KEY
\ An object's INPUT: the source's stamp (STAMP-BYTES), then the part's entry root, its exit root and its compile's
\ reads (COMPILE-READS), each a FIELD+. An UNLINKABLE part's stamp is 0 0 -1 and its three fields are empty.
3 8 * constant STAMP-BYTES
STAMP-BYTES BUFFER: INPUT-STAMP      \ the source's stamp (INPUT!)

DYNAMIC-BUFFER ENTRY-OFFS n          \ a read object's entries' offsets in OBJECT (PART-FRESH?)
DYNAMIC-BUFFER GRANTS n              \ the built packages a checked piece gives a private wordlist, by record
variable GRANTS-N
DYNAMIC-BUFFER EM-OFFS n             \ a read object's emissions' offsets in OBJECT, each at its S
DYNAMIC-BUFFER FILES-BUILT n           \ its FILES entry k, from 1, as that file's BUILT entry index
DYNAMIC-BUFFER ALIASES n             \ the linked file's aliases, each its record index, then its source's
variable ALIASES-N

\ The owned primitives' and run words' records the open lays (OWNED-RECORDS), OWNED-CELLS cells each:
\ hb's record's index, then the offset in OWNED-TEXT and length of its package, name and facts text.
7 constant OWNED-CELLS
DYNAMIC-BUFFER OWNED n
variable OWNED-N
DYNAMIC-BUFFER OWNED-TEXT u8
variable OWNED-TEXT-N

\ As the file's compile starts (COPY-BELOW): the pages holding BELOW at their offsets from BASE, the records [FIRST-REC - 1,
\ FILE-REC) and NSHADOW:PATCHES. Only COPY-RANGE takes the space's written pages, so each page it skips already matches.
DYNAMIC-BUFFER OLD-SPACE u8
TYPED-VARIABLE OLD-RECS nullable<VEC:vector<u8>>
variable OLD-PATCHES
DYNAMIC-BUFFER STORED n              \ the stores' cells' addresses (FIND-STORES)
variable STORED-N
DYNAMIC-BUFFER DIFF-RECS n           \ ascending OLD-REC indexes whose copy differs from the record (DIFF-RECS!)
variable DIFF-RECS-N
\ The running piece's anchors (ANCHOR+), 3 cells each: the address, its
\ rank at one address (1 a record, 2 a string), the record's index or the string's body.
DYNAMIC-BUFFER ANCHORS n
variable ANCHORS-N
DYNAMIC-BUFFER ORDER n               \ EXTENTS!'s sorts: anchor numbers, then string extents
\ The running piece's extents in address order (EXTENTS!, OWN-IDS!), EXT-CELLS cells: start address, kind, sum,
\ count; PIECES span, TOP-FILE (EXTENT+); EXT-ENTRIES slot, count (GROUP-ENTRIES); bytes; time (TIMES+); anchor's record or -1.
12 constant EXT-CELLS
DYNAMIC-BUFFER EXTS n
variable EXTS-N
\ Touched runs as from/to pairs, refilled by each reader: the running piece's from FILE-DP (DATA+), or a
\ range's written pages from BASE (RANGE-RUNS); and the first one ZEROS? has not passed in DATA+.
TYPED-VARIABLE TOUCHED nullable<VEC:vector<n>>
variable TOUCHED-AT
DYNAMIC-BUFFER PICKED n              \ the piece's cell entries in the space's order, each then its extent (GROUP-ENTRIES)
DYNAMIC-BUFFER EXT-ENTRIES n            \ the same entries grouped by extent
DYNAMIC-BUFFER LAST-HELD n           \ a file's record r's last held facts entry, -1 for none (FACTS+)
\ Per word as PIECE+ writes it, SPAN-CELLS cells: entry offset and length, emission or -1, text offset and length (0 0
\ for none), TOP-FILE, the bits of the outside entries that name it (NAMED-RETIRED, NAMED-LATE), RECORD+'s answer.
8 constant SPAN-CELLS
1 constant NAMED-RETIRED             \ a retirement entry (FACT+)
2 constant NAMED-LATE                \ a late private wordlist (LATE+)
DYNAMIC-BUFFER WORD-SPANS n
DYNAMIC-BUFFER EM-SPANS n
variable WORDS-N                     \ the piece's words
variable TOP-FILE                     \ the highest FILES entry REF-FILE answered since it was zeroed
DYNAMIC-BUFFER WORD-TIMES n          \ the build's word times by record index, 0 for none (REC-TIME)
\ Record r's identity, which no earlier part changes: its NAME-SUM at 2r, 0 for no name, its
\ count at 2r + 1, from 0, among the earlier records of its part with that sum (IDENTIFY).
DYNAMIC-BUFFER REC-IDS n
variable IDENTIFIED                  \ every record below it that a piece holds has its identity
\ Slot s holds at 6s the key's first cell plus 1 (0 while empty), its second, a file key's part or a key -2 or -3's
\ kind, sum, count, value; at most half full, so a probe ends. A link reads the -2 slots its PART-FRESH? filled (OWN-IDS!).
DYNAMIC-BUFFER PLACES n
DYNAMIC-BUFFER OLD-PLACES n          \ PLACES' slots as it grows
variable PLACES-CAP                  \ its slots, a power of two
variable PLACES-N                    \ its filled slots
variable OWN-SERIAL                  \ the last check's number (OWN-IDS!)
\ Record r's mark: the serial of the object that last gave it a WORDS entry (WORD-ENTRY+), 0 for none.
\ Each OBJECT-OPEN takes the next of SERIALS, which only grows, so no object takes another's mark.
DYNAMIC-BUFFER LISTED-BY n
\ Record r's mark: the CALL-STAMP of the READS-KEEP that last gave it a CALL-RECS entry, 0 for none.
DYNAMIC-BUFFER CALLED-BY n
variable CALL-STAMP
variable PART-ASKS                   \ REQUIRES:ASKS as the compiling part started (OBJECT-OPEN)
\ Build-table entry b's mark: the serial of the object that last gave it an EXTENTS entry (USED-EXT+).
DYNAMIC-BUFFER USED-BY n
\ BUILT entry r's mark at 2r, the serial of the object that last asked for its FILES entry (REF-FILE), and that entry from 1
\ at 2r + 1; only OBJECT-OPEN, under a new serial, and REF-FILE's append change FILES entries, so the mark names its entry.
DYNAMIC-BUFFER REF-OF n
\ Record r's BUILT entry plus 1, 0 for a record no entry holds (BUILT+); its cells from FIRST-REC up
\ to REC-BUILT-N are written.
DYNAMIC-BUFFER REC-BUILT n
variable REC-BUILT-N
\ The build table (BUILT+), per built part's extent: BUILT entry, kind, sum, count, start address, length, time;
\ a part's extents in address order, then its laid texts (TEXT-EXTS+). ENTRY-EXTS: entry r's first at 2r, count at 2r + 1.
7 constant BUILT-EXT-CELLS
DYNAMIC-BUFFER BUILT-EXTS n
variable BUILT-EXTS-N
DYNAMIC-BUFFER ENTRY-EXTS n
variable SERIALS
variable OBJECT-SERIAL
\ Record r's mark: the serial of the object that last took it as a seed (RAN-RECORD).
DYNAMIC-BUFFER RAN-BY n
4 8 * constant WORD-ENTRY-BYTES
DYNAMIC-BUFFER RETIRED n             \ the piece's retired records (RETIRED!): index, then wordlist cell
variable RETIRED-N                   \ its records
DYNAMIC-BUFFER COPY-CELLS n          \ the image copy WRITE patches (link-copy.f), zero-padded cells
\ The space's touched host pages up to its DP, from and to offset pairs from BASE, ascending.
TYPED-VARIABLE SPACE-RUNS nullable<VEC:vector<n>> SCRATCH-ONLY
\ The copy's touched host pages as cell runs, pairs [from, to) of cell indices, ascending.
TYPED-VARIABLE COPY-RUNS nullable<VEC:vector<n>> SCRATCH-ONLY
DYNAMIC-BUFFER CARRIER u8            \ an ELF image's carrier's bytes (link-data.f)
variable CARRIER-N
DYNAMIC-BUFFER LISTED n              \ the DATA list's offsets, sorted before WRITE lays them (link-data.f)
variable LISTED-N
\ Each header cell a piece stored, compiled or linked: the cell's offset from the space and
\ the piece's BUILT entry.
DYNAMIC-BUFFER HSTORE-AT n
DYNAMIC-BUFFER HSTORE-ENTRY n
variable HSTORES-N
\ Each store a piece made below its own data (STORER+) and each earlier record it changed (CHANGER+): pair p holds at
\ 2p the BUILT entry holding the cell or the record, -1 for header data, and at 2p + 1 the piece's entry.
DYNAMIC-BUFFER STORERS n
variable STORERS-N                   \ its pairs
\ BUILT entry r's marks from RAN-FILES+'s walk: 1 an extent of its data reached, 2 its stores
\ reached (WALK-STORERS).
DYNAMIC-BUFFER WALKED n
DYNAMIC-BUFFER REACH n               \ the cells the walk reached, each once, in EDGES' form (EDGE+)
variable REACH-N
\ A record's, emission's or build-table entry's cell holds REACH-STAMP once the running walk reached
\ it; each walk takes the next stamp, so no cell is cleared.
DYNAMIC-BUFFER REC-SEEN n
DYNAMIC-BUFFER EM-SEEN n
DYNAMIC-BUFFER EXT-SEEN n
variable REACH-STAMP
TYPED-VARIABLE HEADER-SEEN bool      \ the walk reached a header-data reference
DYNAMIC-BUFFER EDGES n               \ the build's references, compiled or linked, in order (EDGE+)
variable EDGES-N                     \ its cells
DYNAMIC-BUFFER REC-EDGES n           \ record r's EDGES: the first at 2r, the count at 2r + 1
DYNAMIC-BUFFER EM-EDGES n            \ the same by emission number
DYNAMIC-BUFFER ENTRY-EDGES n           \ the same by BUILT entry, for its STORES values
DYNAMIC-BUFFER EXT-EDGES n           \ the same by build-table entry, for its cell entries

\ ndict@, CHECK:HELD-FACTS, NSHADOW:RECORDS, NSHADOW:EMISSIONS, here's address, WIDN-CELL,
\ the loader's SOURCE-EVENT:COUNT, INTERPRETER:RUN-COUNT and INTERPRETER:DECL-COUNT as a file's load or its piece after
\ a request starts (MARKS).
variable FILE-REC
variable FILE-HELD
variable FILE-TFAM                   \ TFAM-N@ as the running piece starts
variable FILE-TYPES                  \ CHECK:TYPE-END as the running piece starts
variable FILE-VRECS                  \ CHECK:VREC-N as the running piece starts
variable FILE-SHADOW
variable FILE-EM
variable FILE-DP
TYPED-VARIABLE FILE-SRC str SCRATCH-ONLY   \ the compiling file's source (LOAD)
variable FILE-PART                   \ the part compiling or linking, from 0
variable FILE-OFF                    \ the offset in the source the compiling or linking part starts at
variable FILE-WID                    \ the first wordlist id the file's compile can mint
variable FILE-EVENT                  \ the first event of the loader's log the piece made
\ The loader's log event of the request no part made that loaded the running part, -1 for a part another started, -2
\ when the log holds no such request (TOP-REQUEST).
variable TOP-EV
\ The first loader event EVENTS-LOG has yet to log; LOAD moves it past a top-level load's own events as the load ends.
variable LOGGED-EV
variable FILE-RUN                    \ the first entry of INTERPRETER's run log the piece made
variable FILE-DECL                   \ the first entry of INTERPRETER's declaration log the piece made
variable FILE-END                    \ here's distance as the piece ends
\ The running piece holds a header-data address outside its STORES entries' cells: a tag-4
\ reference written (DATA-REF+) or resolved (RESOLVE).
TYPED-VARIABLE HOLDS-HEADER bool
TYPED-VARIABLE UNDER-KNOWN bool     \ whether RESOLVE-UNDER's path under another root is known
\ The running piece changes a record below FILE-REC (CHANGER+). FACT+ sets it too, for the records PIECE-PLACE's
\ `false LINK-FACTS` hands CHANGER+ (LINK-RETIRED, LINK-TEXT) only after COMPILED-TIME reads this.
TYPED-VARIABLE CHANGED-EARLIER bool
variable FILE-CELLS                  \ the space's address-cell entries as the file's compile starts
PATH-CAP BUFFER: FILE-PATH           \ the file's path, which a rejected reference names
variable FILE-PATH-N
variable STORES-AT                   \ the offset in OBJECT of STORES' count, of the piece placed or object read
variable FACTS-AT                    \ the offset in OBJECT of FACTS' count, of the piece placed or object read
variable ACTS-AT                     \ the offset in OBJECT of ACTS' count, of the piece placed or object read
variable REQS-AT                     \ the offset in OBJECT of REQUESTS, of the object written or read
variable REQS-N                      \ its REQUESTS entries: 1 when a request ends the part, else 0 (REQUESTS-CK)
variable CALLS-AT                    \ the offset in OBJECT of CALLS, of the object read
variable CALLS-U                     \ its length
DYNAMIC-BUFFER ACT-IDS n             \ the checked part's held requires its file's own text made: their file ids, in order (CALLS-HOLD?)
variable ACT-IDS-N
\ The compiling part never links (WRITE-OBJECT): no stamp, text an evaluated text includes, a start or end off TOP-SCOPE?, an unclean cut
\ ending it or the part before (NEST), a load it asked for the runner never ran (ACTS+), data ending at or past
\ DATA-LOW from hb's data, where an address's form changes (PIECE-END).
TYPED-VARIABLE UNLINKABLE bool
\ What LOAD's loop over the file's parts does next: link part FILE-PART at FILE-OFF, compile it,
\ or, once NEST cut the compiling part at a clean request, go back to linking the next.
ENUM turn link compile cut ;ENUM
TYPED-VARIABLE TURN turn

\ The magic, the sum (SEAL), key, part number and time, FILE-OFF, then per section INPUT FILES REQUESTS NAMES REACHED PATHS
\ CALLS WORDS EXTENTS TIMES PIECES an offset and length (0 0 for an empty FILES to REACHED, CALLS, WORDS or EXTENTS), then
\ the sections.
SEALED-AT constant KEY-AT                   \ the header's key, after the magic and the sum
KEY-AT KEY-BYTES + 24 + constant PAIRS-AT   \ the header's first pair, INPUT's
PAIRS-AT 11 2 * 8 * + constant HEADER-BYTES
\ CALLS: per record of another file's piece or of hb the part's compile called, its reference (ID-REF), then the
\ part's held requires made before its first call; 32 bytes each.
32 constant CALL-ENTRY-BYTES
\ WORDS, EXTENTS and TIMES, which hold times, precede PIECES, which test/file-objects.f compares
\ across out roots.
HEADER-BYTES 32 - constant TIMES-FIELD      \ the header's TIMES pair
HEADER-BYTES 16 - constant PIECES-FIELD     \ the header's last pair: PIECES' offset, then its length
\ TIMES: word count, per word WORD-CELLS cells (time, entry, emission and text spans, its bound record's time or 0, the
\ outside entries' bits, sum, count); extent count, per extent EXT-BYTES (time, span offset and length, kind, sum, count);
\ then the stores entry: stores time, STORES span offset and length.
11 constant WORD-CELLS
WORD-CELLS 8 * constant WORD-BYTES
48 constant EXT-BYTES

\ A record's kind in PIECES.
0 constant KIND-DEF
1 constant KIND-PACKAGE
2 constant KIND-ALIAS
3 constant KIND-DOES                 \ a `does>` definer's `;does` record
4 constant KIND-PRIVATE              \ a package gaining its private wordlist after its record
5 constant KIND-SEALED               \ an earlier file's package this file sealed
6 constant KIND-TYPE                 \ a type entry: a type's record in the types wordlist

\ NAMES maps each name the build's records define, by NAME-SUM, to the record (INDEX-RECS) and, when private, its
\ package's key (NAME-PKG). HIT marks what the running source names: timed records in HIT-STAMPS, whole pieces in HITS.
DYNAMIC-BUFFER NAMES n               \ slot s: the sum at 3s, 0 while empty, the record (INDEX-RECS), the package key
DYNAMIC-BUFFER OLD-NAMES n           \ NAMES' slots as it grows
variable NAMES-CAP                   \ its slots, a power of two
variable NAMES-N                     \ its filled slots
variable INDEXED                     \ the record index NAMES holds every record below
DYNAMIC-BUFFER OPENED n              \ the keys of the packages the running file's source opens
variable OPENED-N
DYNAMIC-BUFFER HITS n                \ BUILT entry r's mark: 0, or named whole by the running file's source
TYPED-VARIABLE BODY-HIT bool         \ the source names a record the build's body made
\ Record r's stamp: HIT-STAMP once the running scan hit it, HIT-STAMP + 1 once WORDS-CK found it
\ listed; any other value is a mark of an earlier scan, since HITS-CLEAR adds 2 to HIT-STAMP.
DYNAMIC-BUFFER HIT-STAMPS n
variable HIT-STAMP
variable HIT-N                       \ the records the running scan hit and WORDS-CK has not found listed
\ The sums SPELLS holds since its last open, the running run: slot s holds a sum at 2s and its
\ run's id at 2s+1, and a slot of an earlier run is empty.
DYNAMIC-BUFFER RUN-SUMS n
variable RUN-CAP                     \ its slots, a power of two
variable RUN-N                       \ the running run's filled slots
variable RUN-ID                      \ the running run's id, from 1
variable RUN-AT                      \ the offset in SPELLS of the running run's first sum

: SLOT-SUM ( n -- ^n ) 3 * NAMES ;
: SLOT-ENTRY ( n -- ^n ) 3 * 1 + NAMES ;
: SLOT-PKG ( n -- ^n ) 3 * 2 + NAMES ;

\ NAMES with cap slots, all empty.
: NAMES-CLEAR ( n -- )
   {: cap:n :}
   cap 3 * NAMES-RESERVE
   cap 3 * 0 ?do 0 i NAMES ! loop
   cap NAMES-CAP !  0 NAMES-N ! ;

\ RUN-SUMS with cap slots, all empty: no run's id is 0.
: RUN-CLEAR ( n -- )
   {: cap:n :}
   cap 2 * RUN-SUMS-RESERVE
   cap 2 * 0 ?do 0 i RUN-SUMS ! loop
   cap RUN-CAP !  0 RUN-N ! ;

: BYTES-NEW ( ^nullable<VEC:vector<u8>> -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NULLABLE:SOME swap ! ;

\ The vector cell c holds, made when it holds none.
: BYTES@ ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

: RUNS-NEW ( ^nullable<VEC:vector<n>> -- )
   HEAP:ALLOCATOR 0 [type] n VEC:NEW NULLABLE:SOME swap ! ;

\ The runs cell c holds, made when it holds none.
: RUNS@ ( ^nullable<VEC:vector<n>> -- ^VEC:vector<n> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] n VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ The cell holds none after, so a second delete does nothing.
: BYTES-DELETE ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: RUNS-DELETE ( ^nullable<VEC:vector<n>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: DISPOSE-OBJECTS ( -- )
   WORD-SPANS-RELEASE  EM-SPANS-RELEASE  WORD-TIMES-RELEASE  LISTED-BY-RELEASE  USED-BY-RELEASE  REC-IDS-RELEASE  PLACES-RELEASE  OLD-PLACES-RELEASE  REF-OF-RELEASE  REC-BUILT-RELEASE  TIMES BYTES-DELETE
   RAN-BY-RELEASE  WALKED-RELEASE  REACH-RELEASE  REC-SEEN-RELEASE  EM-SEEN-RELEASE  EXT-SEEN-RELEASE  HSTORE-AT-RELEASE  HSTORE-ENTRY-RELEASE  STORERS-RELEASE
   EDGES-RELEASE  REC-EDGES-RELEASE  EM-EDGES-RELEASE  ENTRY-EDGES-RELEASE  EXT-EDGES-RELEASE  LISTED-RELEASE  COPY-CELLS-RELEASE  CARRIER-RELEASE  LAST-HELD-RELEASE  RETIRED-RELEASE  STORED-RELEASE
   ANCHORS-RELEASE  ORDER-RELEASE  EXTS-RELEASE  PICKED-RELEASE  EXT-ENTRIES-RELEASE  BUILT-EXTS-RELEASE  ENTRY-EXTS-RELEASE
   ENTRY-OFFS-RELEASE  GRANTS-RELEASE  EM-OFFS-RELEASE
   FILES-BUILT-RELEASE
   ALIASES-RELEASE
   BUILT-PATHS-RELEASE  LOAD-PATHS BYTES-DELETE  KEY-PATHS BYTES-DELETE  OBJ-PATHS BYTES-DELETE  OBJ-NAME BYTES-DELETE  CODE-COPY BYTES-DELETE  OLD-RECS BYTES-DELETE  OLD-SPACE-RELEASE  DIFF-RECS-RELEASE
   LATE BYTES-DELETE  PRIOR BYTES-DELETE  READ-PATH BYTES-DELETE  OBJECT BYTES-DELETE  REQ-PATH BYTES-DELETE  INPUTS BYTES-DELETE
   ENTRY-ROOT BYTES-DELETE  EXIT-ROOT BYTES-DELETE  PART-READS BYTES-DELETE  PART-TEXTS BYTES-DELETE
   CALL-RECS BYTES-DELETE  CALLS BYTES-DELETE  CALLED-BY-RELEASE  ACT-IDS-RELEASE
   PENDING-PATHS BYTES-DELETE  REACHED BYTES-DELETE  RAN-RECS BYTES-DELETE  BUFFER-RECS BYTES-DELETE
   SPELLS BYTES-DELETE  NAMED-RECS BYTES-DELETE  NAMED-ENTRIES BYTES-DELETE  PIECES BYTES-DELETE  REQUESTS BYTES-DELETE  WORD-RECS BYTES-DELETE  WORD-ENTRIES BYTES-DELETE  USED-EXTS BYTES-DELETE  REFS BYTES-DELETE
   BUILT BYTES-DELETE  LOADS BYTES-DELETE  LOADERS BYTES-DELETE  RUN-SUMS-RELEASE  HIT-STAMPS-RELEASE  HITS-RELEASE  OPENED-RELEASE
   OLD-NAMES-RELEASE  NAMES-RELEASE  OWNED-RELEASE  OWNED-TEXT-RELEASE
   TOUCHED RUNS-DELETE  SPACE-RUNS RUNS-DELETE  COPY-RUNS RUNS-DELETE ;

: INIT-BUFFERS ( -- )
   LOADERS BYTES-NEW
   LOADS BYTES-NEW
   BUILT BYTES-NEW
   REFS BYTES-NEW
   WORD-ENTRIES BYTES-NEW
   USED-EXTS BYTES-NEW
   WORD-RECS BYTES-NEW
   REQUESTS BYTES-NEW
   PIECES BYTES-NEW
   TIMES BYTES-NEW
   NAMED-ENTRIES BYTES-NEW
   NAMED-RECS BYTES-NEW
   SPELLS BYTES-NEW
   RAN-RECS BYTES-NEW
   BUFFER-RECS BYTES-NEW
   REACHED BYTES-NEW
   PENDING-PATHS BYTES-NEW
   REQ-PATH BYTES-NEW
   INPUTS BYTES-NEW
   ENTRY-ROOT BYTES-NEW
   EXIT-ROOT BYTES-NEW
   PART-READS BYTES-NEW
   PART-TEXTS BYTES-NEW
   CALL-RECS BYTES-NEW
   CALLS BYTES-NEW
   OBJECT BYTES-NEW
   PRIOR BYTES-NEW
   READ-PATH BYTES-NEW
   CODE-COPY BYTES-NEW
   LATE BYTES-NEW
   LOAD-PATHS BYTES-NEW
   KEY-PATHS BYTES-NEW
   OBJ-PATHS BYTES-NEW
   OBJ-NAME BYTES-NEW
   OLD-RECS BYTES-NEW
   TOUCHED RUNS-NEW
   SPACE-RUNS RUNS-NEW
   COPY-RUNS RUNS-NEW
   0 HSTORES-N !  0 STORERS-N !  0 STORED-N !  0 ALIASES-N !  0 GRANTS-N !
   0 EDGES-N !  0 BUILT-EXTS-N !
   1024 NAMES-CLEAR  1024 RUN-CLEAR  FIRST-REC @ INDEXED !  0 IDENTIFIED !  0 OWN-SERIAL !  FIRST-REC @ REC-BUILT-N !
   1024 6 * PLACES-RESERVE  1024 6 * 0 ?do 0 i PLACES ! loop  1024 PLACES-CAP !  0 PLACES-N ! ;

\ All or none: DISPOSE-OBJECTS deletes the vectors INIT-BUFFERS made before it threw.
: INIT-OBJECTS ( -- )
   0 ENTRY-N !  0 ENTRY-CAP !
   ['] INIT-BUFFERS catch {: rc:n :}
   rc 0<> if DISPOSE-OBJECTS rc throw then ;

: BYTES$ ( ^VEC:vector<u8> -- str ) VEC:BYTES ;

\ OBJECT's bytes, which every field read of OBJECT reads: READ-OBJECT, WRITE-OBJECT and PRIOR-READ,
\ the only words that move them, take them again (OBJ-TAKE) before they return, as RD-OPEN does.
TYPED-VARIABLE OBJ-BYTES str SCRATCH-ONLY

\ Answers OBJECT's length.
: OBJ-TAKE ( -- n ) OBJECT BYTES@ BYTES$ dup OBJ-BYTES !  STR:LEN ;

: OBJ-PTR ( n -- ^u8 ) OBJ-BYTES @ STR:DATA swap + ;

\ n as eight bytes, low byte first.
: U64+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :}
   buf VEC:COUNT {: at:n :}
   buf at 8 + VEC:ENSURE-N
   v  buf at VEC:AT  LE:U64! ;

\ A key field: its length as a U64+, then its bytes, which lie outside the vector: U64+ can move its block.
: FIELD+ ( str ^VEC:vector<u8> -- ) {: s:str buf:^ :}
   s STR:LEN buf U64+  s buf VEC:APPEND ;

\ The offset of the path's FIELD+ in the vector of FIELD+s, added when it holds none.
: PATH-IN ( str ^VEC:vector<u8> -- n )
   {: s:str buf:^ :}
   buf BYTES$ {: p:str :}
   0 begin dup p STR:LEN < while
      {: at:n :}
      p STR:DATA at + LE:U64@ {: len:n :}
      p STR:DATA at + 8 + len >str  s  STR:= if at exit then
      at 8 + len +
   repeat
   drop  s buf FIELD+  p STR:LEN ;

\ The path the key at the address names (KEY-PATHS).
: CANON$ ( ^u8 -- str )
   LE:U64@ {: at:n :}
   KEY-PATHS BYTES@ BYTES$ STR:DATA {: a:^ :}
   a at + 8 +  a at + LE:U64@ >str ;

\ The key of the file whose compile or link is running, empty for the build's body.
: LOADER$ ( -- str )
   LOADERS BYTES@ BYTES$ {: a:str :}
   a STR:LEN 0= if a exit then
   a STR:DATA a STR:LEN LOADER-BYTES - +  KEY-BYTES >str ;

\ The running file is being linked, so a file it requests links too.
: LINKING? ( -- bool )
   LOADERS BYTES@ BYTES$ {: a:str :}
   a STR:LEN 0= if false exit then
   a STR:DATA a STR:LEN 8 - + LE:U64@ 1 = ;

\ The build's earlier loads of the path at the offset in KEY-PATHS (LOADS).
: SEEN ( n -- n )
   {: at:n :}
   LOADS BYTES@ BYTES$ {: entries:str :}
   0  entries STR:LEN 8 / 0 ?do
      entries STR:DATA i 8 * + LE:U64@ at = if 1 + then
   loop ;

\ FILE-KEY for a load of the path: its offset in KEY-PATHS, then its earlier loads (SEEN); the
\ offset goes onto LOADS.
: KEY! ( str -- )
   {: path:str :}
   path KEY-PATHS BYTES@ PATH-IN {: at:n :}
   at FILE-KEY LE:U64!
   at SEEN FILE-KEY 8 + LE:U64!
   at LOADS BYTES@ U64+ ;

\ FILE-KEY onto the stack, true for a link.
: PUSH-KEY ( bool -- )
   {: link:bool :}
   FILE-KEY KEY-BYTES >str LOADERS BYTES@ VEC:APPEND
   link if 1 else 0 then LOADERS BYTES@ U64+ ;

\ The stack's top back into FILE-KEY, and off the stack.
: POP-KEY ( -- )
   LOADER$ {: top:str :}
   top STR:DATA FILE-KEY top STR:LEN BYTE-COPY
   LOADERS BYTES@  LOADERS BYTES@ VEC:COUNT LOADER-BYTES -  VEC:RESIZE-N ;

: PATH! ( str -- )
   {: path:str :}
   path STR:LEN PATH-CAP min {: u:n :}
   path STR:DATA FILE-PATH u BYTE-COPY  u FILE-PATH-N ! ;

\ FILE-KEY's load into LOAD-PATHS, with the path below the root that resolved it, as the
\ program's map names the file.
: PATH+ ( str str -- )
   SOURCE-ROOT:RELATIVE {: rel:str :}
   FILE-KEY KEY-BYTES >str LOAD-PATHS BYTES@ VEC:APPEND
   rel LOAD-PATHS BYTES@ FIELD+ ;

\ The offset in LOAD-PATHS of FILE-KEY's path; a piece's BUILT entry follows its file's load.
: KEY-PATH ( -- n )
   LOAD-PATHS BYTES@ BYTES$ {: a:str :}
   0 begin dup a STR:LEN < while
      a STR:DATA over + KEY-BYTES >str  FILE-KEY KEY-BYTES >str  STR:= if KEY-BYTES + exit then
      KEY-BYTES +  a STR:DATA over + LE:U64@ +  8 +
   repeat ;

\ The basis, in lower-case hex: the SHA-256 of the primitive specs PRIMS-IN stated, where a compile lays its data from
\ and the bound its allots are checked against; builds that differ in it share no object.
32 BUFFER: BASIS-SUM
64 BUFFER: BASIS-HEX

: BASIS! ( -- )
   LAYOUT-START BASIS-N+  ALLOT-BOUND BASIS-N+
   BASIS-CTX BASIS-SUM SHA256-END
   BASIS-SUM BASIS-HEX SHA256>HEX ;

\ The object of FILE-KEY's part FILE-PART. A source named a.f.2 or a.f+1 shares the name of a.f's second load or
\ second part: each fails the other's object at HEADER-CK's key and compiles.
: OBJECT$ ( -- str )
   OBJ-NAME BYTES@ 0 VEC:RESIZE
   TARGET @ RTARGET:PROFILE$ OBJ-NAME BYTES@ VEC:APPEND  s" /" OBJ-NAME BYTES@ VEC:APPEND
   BASIS-HEX 64 >str OBJ-NAME BYTES@ VEC:APPEND
   \ The modes share the objects of the shared start's parts (STARTED?); a later part follows its build's own loads, so
   \ the mode names it too: an engine build and a REPL build are both mode engine and still share it.
   STARTED? @ if
      s" /" OBJ-NAME BYTES@ VEC:APPEND
      ENGINE? @ if s" engine" else KERNEL? @ if s" kernel" else s" app" then then OBJ-NAME BYTES@ VEC:APPEND
   then
   FILE-KEY CANON$ PATH-ROOT-NAME {: root:str rest:str :}
   root STR:LEN 0 > if  s" /" OBJ-NAME BYTES@ VEC:APPEND  root OBJ-NAME BYTES@ VEC:APPEND  then
   rest OBJ-NAME BYTES@ VEC:APPEND
   FILE-KEY 8 + LE:U64@ {: n:n :}
   n 0 > if  s" ." OBJ-NAME BYTES@ VEC:APPEND  n 1 + FMT:INT$ OBJ-NAME BYTES@ VEC:APPEND  then
   FILE-PART @ {: k:n :}
   k 0 > if  s" +" OBJ-NAME BYTES@ VEC:APPEND  k FMT:INT$ OBJ-NAME BYTES@ VEC:APPEND  then
   s" .hfo" OBJ-NAME BYTES@ VEC:APPEND
   OBJ-NAME BYTES@ BYTES$ BUILD-OUT:OBJ$ ;

\ The object path's directory made, so the object can be written there.
: OBJECT-DIR ( str -- )
   {: p:str :}
   p STR:LEN begin dup 0 > if p STR:DATA over 1 - + c@ FS:SLASH <> else false then while 1 - repeat
   1 - {: du:n :}
   p STR:DATA du >str FS:MAKE-DIRS ;

\ ---- the records ---------------------------------------------------------------
\ No address reaches PIECES, so larger earlier files leave its bytes alone (test/file-objects.f).

: BUILT-N ( -- n ) BUILT BYTES@ BYTES$ STR:LEN BUILT-BYTES / ;

: BUILT-AT ( n -- ^u8 )
   {: entry:n :}
   BUILT BYTES@ BYTES$ STR:DATA entry BUILT-BYTES * + ;

: HOLDS? ( n n -- bool )
   {: idx:n entry:n :}
   entry BUILT-AT BUILT-FIRST + {: at:^ :}
   at LE:U64@ idx <=  at 8 + LE:U64@ idx >  and ;

\ The BUILT entry that holds the record index, and true; 0 false when none does.
: REC-BUILT@ ( n -- n bool )
   {: idx:n :}
   idx FIRST-REC @ <  idx REC-BUILT-N @ >=  or if 0 false exit then
   idx REC-BUILT @ {: r:n :}
   r 0= if 0 false exit then
   r 1 - true ;

\ The BUILT entry that holds the record index.
: BUILT-OF ( n -- n ) REC-BUILT@ drop ;

\ The BUILT entry whose [first, end) data pointer holds v, and true; false when none.
: DP-ENTRY ( n -- n bool )
   {: v:n :}
   BUILT-N 0 ?do
      i BUILT-AT BUILT-DP + {: at:^ :}
      at LE:U64@ v <=  at 8 + LE:U64@ v >  and if i true unloop exit then
   loop
   0 false ;

: TOPPED ( n -- n ) dup TOP-FILE @ max TOP-FILE ! ;

\ The object's FILES entry from 0 naming the BUILT entry's piece by its file's key and its number, the
\ count of entries for none: REF-OF's entry when its mark is the object's serial, else the first match.
: FIND-REF ( n -- n )
   {: entry:n :}
   entry 1 + 2 * REF-OF-RESERVE
   entry 2 * REF-OF @ OBJECT-SERIAL @ = if  entry 2 * 1 + REF-OF @ 1 -  exit then
   entry BUILT-AT {: at:^ :}
   REFS BYTES@ BYTES$ {: refs:str :}
   refs STR:LEN FILES-ENTRY-BYTES / {: n:n :}
   n 0 ?do
      refs STR:DATA i FILES-ENTRY-BYTES * +  KEY-BYTES 8 + >str  at KEY-BYTES 8 + >str  STR:= if i unloop exit then
   loop
   n ;

\ The FILES entry from 1 naming the BUILT entry's piece, added on first use and marked in REF-OF. Its time is the piece's
\ once a use is whole, else 0: only WORDS and EXTENTS entries and REACHED's stores times decide.
: REF-FILE ( n bool -- n )
   {: entry:n whole:bool :}
   entry BUILT-AT {: at:^ :}
   REFS BYTES@ BYTES$ {: refs:str :}
   refs STR:LEN FILES-ENTRY-BYTES / {: n:n :}
   entry FIND-REF {: i:n :}
   OBJECT-SERIAL @ entry 2 * REF-OF !  i 1 + entry 2 * 1 + REF-OF !
   i n < if
      refs STR:DATA i FILES-ENTRY-BYTES * + {: r:^ :}
      whole  r BUILT-TIME + LE:U64@ 0=  and if
         at BUILT-TIME + LE:U64@  r BUILT-TIME +  LE:U64!
      then
      i 1 + TOPPED exit
   then
   at FILES-ENTRY-BYTES >str REFS BYTES@ VEC:APPEND
   whole 0= if  0  REFS BYTES@ BYTES$ STR:DATA  n FILES-ENTRY-BYTES * +  BUILT-TIME +  LE:U64!  then
   n 1 + TOPPED ;

\ Record r's time in WORD-TIMES, 0 for none.
: REC-TIME ( n -- n )
   {: r:n :}
   r 1 + WORD-TIMES-RESERVE  r WORD-TIMES @ ;

\ Record r's sum and count in REC-IDS, which IDENTIFY wrote.
: REC-ID ( n -- n n )
   {: r:n :}
   r 2 * REC-IDS @  r 2 * 1 + REC-IDS @ ;

\ The object's WORDS entry for record idx of FILES entry k's piece, unless the object already has one
\ for the record (LISTED-BY).
: WORD-ENTRY+ ( n n -- )
   {: k:n idx:n :}
   idx 1 + LISTED-BY-RESERVE
   idx LISTED-BY @ OBJECT-SERIAL @ = if exit then
   OBJECT-SERIAL @ idx LISTED-BY !
   idx REC-ID {: sum:n count:n :}
   k WORD-ENTRIES BYTES@ U64+  sum WORD-ENTRIES BYTES@ U64+  count WORD-ENTRIES BYTES@ U64+  idx REC-TIME WORD-ENTRIES BYTES@ U64+
   idx WORD-RECS BYTES@ U64+ ;

\ An earlier record's FILES entry, whole (REF-FILE) for a word with no time for its WORDS entry to
\ check.
: WORD-REF ( n -- n )
   {: idx:n :}
   idx BUILT-OF {: entry:n :}
   entry  idx REC-TIME 0=  REF-FILE ;

\ The file of a reference to hb's own record, which no FILES entry number takes.
-1 constant HB-FILE

\ A record reference, three cells: this file's record as 0, sum and count (REC-ID), which no earlier part changes; an
\ earlier piece's as its FILES entry, sum and count, plus a WORDS entry; hb's as HB-FILE, index and 0, which only facts read.
: ID-REF ( n -- n n n )
   {: idx:n :}
   idx FIRST-REC @ < if  HB-FILE idx 0 exit  then
   idx REC-ID {: sum:n count:n :}
   idx FILE-REC @ >= if  0 sum count exit  then
   idx WORD-REF {: k:n :}
   k idx WORD-ENTRY+
   k sum count ;

: ID-REF+ ( n -- )
   ID-REF {: k:n sum:n count:n :}
   k PIECES BYTES@ U64+  sum PIECES BYTES@ U64+  count PIECES BYTES@ U64+ ;

\ ---- dependencies by name -------------------------------------------------------
\ A spelled record with a time gets a WORDS entry; one without names its piece whole, as do the pieces that changed it.

\ FNV-1a over the name folded to upper case, so a sum matches every spelling a
\ lookup may take as the name; never 0.
: NAME-SUM ( str -- n )
   {: s:str :}
   FNV:BASIS32  s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c 97 >=  c 122 <=  and if c 32 - else c then FNV:STEP32
   loop
   dup 0= if 1 + then ;

\ Whether slot s of PLACES holds a key other than the key's two cells, third cell, sum and count.
: SLOT-OTHER? ( n n n n n n -- bool )
   {: s:n path:n seen:n third:n sum:n count:n :}
   s 6 * PLACES {: entry:^ :}
   entry @ {: first:n :}
   first 0= if false exit then
   first path 1 + <>  entry 1 cells + @ seen <>  or
   entry 2 cells + @ third <>  or
   entry 3 cells + @ sum <>  or  entry 4 cells + @ count <>  or ;

\ The slot of PLACES that holds the key's two cells, that third cell, sum and count, else the empty
\ slot the probe from their hash ends at.
: PLACE-SLOT ( n n n n n -- n )
   {: path:n seen:n third:n sum:n count:n :}
   PLACES-CAP @ 1 - {: mask:n :}
   sum  path $9E3779B1 * +  seen $C2B2AE3D * +  count $85EBCA77 * +  third $27D4EB2F * +  mask and
   begin dup path seen third sum count SLOT-OTHER? while 1 + mask and repeat ;

\ The value in the slot PLACE-SLOT answers for the key, third cell and identity, -1 for none.
: PLACE-VALUE ( n n n n n -- n )
   PLACE-SLOT 6 * PLACES {: entry:^ :}
   entry @ 0= if -1 exit then
   entry 5 cells + @ ;

\ The record with that sum and count of the part whose FILES entry is at the address, -1 for none.
: PLACE ( ^u8 n n -- n )
   {: key:^ sum:n count:n :}
   key LE:U64@  key 8 + LE:U64@  key KEY-BYTES + LE:U64@  sum count PLACE-VALUE ;

\ The running part's record with that sum and count, -1 for none.
: PART-REC ( n n -- n )
   {: sum:n count:n :}
   FILE-KEY LE:U64@  FILE-KEY 8 + LE:U64@  FILE-PART @  sum count PLACE-VALUE ;

\ The number in its piece of the checked piece's record with that sum and count (OWN-IDS!), -1 for
\ none.
: OWN-REC ( n n -- n )
   {: sum:n count:n :}
   -2 OWN-SERIAL @ 0 sum count PLACE-VALUE ;

\ The number in its part of the checked part's extent of that kind, sum and count (OWN-IDS!), -1
\ for none.
: OWN-EXT ( n n n -- n )
   {: kind:n sum:n count:n :}
   -2 OWN-SERIAL @ kind sum count PLACE-VALUE ;

\ The BUILT-EXTS entry of the BUILT entry's extent of that kind, sum and count (BUILT+), -1 for none.
: ENTRY-EXT ( n n n n -- n )
   {: entry:n kind:n sum:n count:n :}
   -3 entry kind sum count PLACE-VALUE ;

\ Cell f of extent e.
: EXT ( n n -- ^n ) swap EXT-CELLS * + EXTS ;

\ The extent holding the address: the last whose start is at most it, -1 for none.
: EXT-OF ( n -- n )
   {: at:n :}
   0 EXTS-N @ [: 0 EXT @ at <= ;] SORT:PARTITION-POINT 1 - ;

\ Cell f of BUILT-EXTS entry b.
: BUILT-EXT ( n n -- ^n ) swap BUILT-EXT-CELLS * + BUILT-EXTS ;

\ The BUILT-EXTS entry of the BUILT entry's extent holding the address: the last whose start is at most
\ it, -1 for none.
: ENTRY-EXT-OF ( n n -- n )
   {: at:n entry:n :}
   entry 2 * ENTRY-EXTS @ {: first:n :}
   first  first entry 2 * 1 + ENTRY-EXTS @ +
   [: 4 BUILT-EXT @ at <= ;] SORT:PARTITION-POINT
   1 -  dup first < if drop -1 then ;


\ PLACES grown to have room for n more slots at half full; growing drops a finished check's slots
\ (first cell -1), and PLACES-N counts the slots put back.
: PLACES-ROOM ( n -- )
   {: n:n :}
   PLACES-CAP @ {: cap:n :}
   n PLACES-N @ +  2 * {: need:n :}
   cap begin dup need < while 2 * repeat {: grown:n :}
   grown cap > if
      cap 6 * OLD-PLACES-RESERVE
      cap 6 * 0 ?do  i PLACES @  i OLD-PLACES !  loop
      grown 6 * PLACES-RESERVE
      grown 6 * 0 ?do  0 i PLACES !  loop
      grown PLACES-CAP !
      0 PLACES-N !
      cap 0 ?do
         i 6 * {: o:n :}
         o OLD-PLACES @ {: first:n :}
         first 0<>  first -1 <>  and if
            first 1 -  o 1 + OLD-PLACES @  o 2 + OLD-PLACES @  o 3 + OLD-PLACES @  o 4 + OLD-PLACES @
            PLACE-SLOT 6 * {: s:n :}
            6 0 ?do  o i + OLD-PLACES @  s i + PLACES !  loop
            1 PLACES-N +!
         then
      loop
   then ;


\ The value v into the empty slot PLACE-SLOT answers.
: PLACE! ( n n n n n n -- )
   {: path:n seen:n third:n sum:n count:n v:n :}
   path seen third sum count PLACE-SLOT 6 * {: s:n :}
   path 1 + s PLACES !  seen s 1 + PLACES !  third s 2 + PLACES !  sum s 3 + PLACES !
   count s 4 + PLACES !  v s 5 + PLACES !
   1 PLACES-N +! ;


\ The running piece's records from FILE-REC or IDENTIFIED into REC-IDS and PLACES, each counted among part FILE-PART's
\ records.
: IDENTIFY ( -- )
   FILE-REC @ IDENTIFIED @ max {: start:n :}
   ndict@ 2 * REC-IDS-RESERVE
   FILE-KEY LE:U64@  FILE-KEY 8 + LE:U64@ {: path:n seen:n :}
   ndict@ start - 0 max PLACES-ROOM
   ndict@ start ?do
      i XREF-REC XREF-NAME$ {: a:str :}
      a STR:LEN 0= if 0 else a NAME-SUM then {: sum:n :}
      0 begin sum over PART-REC 0 >= while 1 + repeat {: count:n :}
      sum i 2 * REC-IDS !  count i 2 * 1 + REC-IDS !
      path seen FILE-PART @ sum count i PLACE!
   loop
   ndict@ IDENTIFIED ! ;

: SAME? ( n n n n -- bool )
   {: s:n sum:n entry:n pkg:n :}
   s SLOT-SUM @ sum =  s SLOT-ENTRY @ entry =  and  s SLOT-PKG @ pkg =  and ;

: TAKEN? ( n n n n -- bool )
   {: s:n sum:n entry:n pkg:n :}
   s SLOT-SUM @ 0<>  s sum entry pkg SAME? 0=  and ;

\ The slot holding the name, else the first empty one from the sum's.
: SLOT-OF ( n n n -- n )
   {: sum:n entry:n pkg:n :}
   NAMES-CAP @ 1 - {: mask:n :}
   sum mask and
   begin dup sum entry pkg TAKEN? while 1 + mask and repeat ;

: PUT-NAME ( n n n -- )
   {: sum:n entry:n pkg:n :}
   sum entry pkg SLOT-OF {: s:n :}
   s SLOT-SUM @ 0<> if exit then
   sum s SLOT-SUM !  entry s SLOT-ENTRY !  pkg s SLOT-PKG !  1 NAMES-N +! ;

\ NAMES with twice its slots, its names put again.
: GROW-NAMES ( -- )
   NAMES-CAP @ {: cap:n :}
   cap 3 * OLD-NAMES-RESERVE
   cap 3 * 0 ?do i NAMES @  i OLD-NAMES ! loop
   cap 2 * NAMES-CLEAR
   cap 0 ?do
      i 3 * OLD-NAMES @ {: sum:n :}
      sum 0<> if sum  i 3 * 1 + OLD-NAMES @  i 3 * 2 + OLD-NAMES @  PUT-NAME then
   loop ;

\ Half NAMES' slots at most are filled, so a probe always ends.
: NAME+ ( n n n -- )
   NAMES-N @ 1 + 2 *  NAMES-CAP @ > if GROW-NAMES then  PUT-NAME ;

\ A package's name up to its first ':', the top-level package a part belongs to.
: TOP-NAME ( str -- str )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ 58 = if s STR:DATA i >str unloop exit then loop
   s ;

\ A name's bytes after its last ':', length 0 when it has none or ends in one.
: TAIL-NAME ( str -- str )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA s STR:LEN + i - 1 - c@ 58 = if s STR:DATA s STR:LEN + i - i >str unloop exit then loop
   s STR:DATA 0 >str ;

\ The key of the package whose private wordlist holds the record, its top-level name's
\ NAME-SUM; 0 for a record any file may name.
: NAME-PKG ( n -- n )
   {: idx:n :}
   idx XREF-REC XREF-WORDLIST {: wid:n :}
   wid WORDLIST-PACKAGE {: p:n hit:bool :}
   hit 0= if 0 exit then
   p XREF-REC XREF-PKG-PRIVATE wid <> if 0 exit then
   p XREF-REC XREF-NAME$ TOP-NAME NAME-SUM ;

EXPORT BOOT:TYPES-WL

\ The record's name into NAMES with the value. A packaged type's entry is named
\ `A:turn`, but `using A`, `package A` and `A:box<A:turn>` spell only `turn`:
\ its tail is filed too.
: REC-NAME+ ( n n -- )
   {: idx:n v:n :}
   idx XREF-REC XREF-NAME$ {: a:str :}
   a STR:LEN 0= if exit then
   idx NAME-PKG {: pkg:n :}
   a NAME-SUM v pkg NAME+
   idx XREF-REC XREF-WORDLIST TYPES-WL <> if exit then
   a TAIL-NAME {: t:str :}
   t STR:LEN 0<> if t NAME-SUM v pkg NAME+ then ;

\ The records [INDEXED, end) of the entry into NAMES, each as -1 when the entry is negative, the
\ build's body; -2 - entry, its piece named whole, when it has no time (REC-TIME); else its index.
: INDEX-RECS ( n n -- )
   {: end:n entry:n :}
   end INDEXED @ ?do
      entry 0< if -1 else i REC-TIME 0= if -2 entry - else i then then {: v:n :}
      i v REC-NAME+
   loop
   end INDEXED ! ;

\ True for a public name's key, 0, and for a package the running scan opened.
: OPENED? ( n -- bool )
   {: pkg:n :}
   pkg 0= if true exit then
   OPENED-N @ 0 ?do i OPENED @ pkg = if true unloop exit then loop
   false ;

: OPENED+ ( n -- )
   OPENED-N @ 1 + OPENED-RESERVE
   OPENED-N @ OPENED !  1 OPENED-N +! ;

\ A NAMES slot's record hit: the build's body's in BODY-HIT, a piece named whole in HITS, else
\ the record once per scan in HIT-STAMPS, HIT-N and NAMED-RECS.
: HIT-SLOT ( n -- )
   {: v:n :}
   v -1 = if true BODY-HIT ! exit then
   v -1 < if 1  -2 v -  HITS ! exit then
   v 1 + HIT-STAMPS-RESERVE
   v HIT-STAMPS @ HIT-STAMP @ = if exit then
   HIT-STAMP @ v HIT-STAMPS !  1 HIT-N +!  v NAMED-RECS BYTES@ U64+ ;

\ Marks every record NAMES holds the sum for, a private name's only once its package is open.
: HIT ( n -- )
   {: sum:n :}
   NAMES-CAP @ 1 - {: mask:n :}
   sum mask and
   begin dup SLOT-SUM @ 0<> while
      dup SLOT-SUM @ sum = if
         dup SLOT-PKG @ OPENED? if dup SLOT-ENTRY @ HIT-SLOT then
      then
      1 + mask and
   repeat drop ;

: RUN-TAKEN? ( n n -- bool )
   {: s:n sum:n :}
   s 2 * 1 + RUN-SUMS @ RUN-ID @ =  s 2 * RUN-SUMS @ sum <>  and ;

\ The running run's slot holding the sum, else the first empty one from the sum's.
: RUN-SLOT ( n -- n )
   {: sum:n :}
   RUN-CAP @ 1 - {: mask:n :}
   sum mask and
   begin dup sum RUN-TAKEN? while 1 + mask and repeat ;

\ The sum into the running run, and true when it was not there.
: RUN-SUM+ ( n -- bool )
   {: sum:n :}
   sum RUN-SLOT {: s:n :}
   s 2 * 1 + RUN-SUMS @ RUN-ID @ = if false exit then
   sum s 2 * RUN-SUMS !  RUN-ID @ s 2 * 1 + RUN-SUMS !  1 RUN-N +!  true ;

\ RUN-SUMS with twice its slots, holding the running run's sums from SPELLS.
: GROW-RUN ( -- )
   RUN-CAP @ 2 * RUN-CLEAR
   SPELLS BYTES@ BYTES$ {: a:str :}
   a STR:LEN RUN-AT @ - 8 / 0 ?do a STR:DATA RUN-AT @ + i 8 * + LE:U64@ RUN-SUM+ drop loop ;

: RUN! ( -- ) 1 RUN-ID +!  0 RUN-N !  SPELLS BYTES@ BYTES$ STR:LEN RUN-AT ! ;

\ SPELL-TEXT's HIT: SPELLS gains the sum once per run, as a repeat with no open between marks
\ nothing more. Half RUN-SUMS' slots at most are filled, so a probe always ends.
: SPELL-HIT ( n -- )
   {: sum:n :}
   RUN-N @ 1 + 2 *  RUN-CAP @ > if GROW-RUN then
   sum RUN-SUM+ if  sum SPELLS BYTES@ U64+  sum HIT  then ;

\ SPELL-TEXT's OPENED+ of a sum OPENED? lacks: SPELLS gains 0, which no NAME-SUM is, then the sum, and a run starts.
: SPELL-OPEN ( n -- )
   {: sum:n :}
   sum OPENED? if exit then
   0 SPELLS BYTES@ U64+  sum SPELLS BYTES@ U64+  sum OPENED+  RUN! ;

\ A byte that ends a spelled name: white space, or ':' and '"', which join a package to its
\ word and a string's quote to its first word.
: BLANK? ( n -- bool ) {: c:n :}  c 32 =  c 9 = or  c 10 = or  c 13 = or ;
: CUT? ( n -- bool ) {: c:n :}  c BLANK?  c 58 = or  c 34 = or ;

\ A byte that ends a type argument in a span: '<', '>' and ','.
: ARG-CUT? ( n -- bool ) {: c:n :}  c 60 =  c 62 = or  c 44 = or ;

variable PART-AT                     \ SPELL-TEXT's running part's first byte
variable ARG-FROM                    \ its running argument's
variable WORD-AT                     \ its running word's
TYPED-VARIABLE JOINED bool           \ the running word holds a ':' or '"'
TYPED-VARIABLE FIRST-WORD bool       \ no word has ended on the running line
TYPED-VARIABLE SKIP bool             \ the running line is a comment
TYPED-VARIABLE AFTER-PACKAGE bool    \ the last word ended was `package`

\ SPELL-HIT for the source's bytes [from, to) when there are any.
: HIT-SPAN ( ^u8 n n -- )
   {: src:^ from:n to:n :}
   to from > if src from +  to from - >str  NAME-SUM SPELL-HIT then ;

\ True when the word [from, to) is `\` and its line's first: the line is a comment. A `\` later
\ in a line may be text a parsing word takes (`[char] \ STR:INDEX-OF`), so it starts none.
: COMMENT? ( ^u8 n n -- bool )
   {: src:^ from:n to:n :}
   FIRST-WORD @  to from - 1 =  and if src from + c@ 92 = else false then ;

\ The word [from, to), not empty: the package it names opens when it follows `package`.
: OPENS ( ^u8 n n -- )
   {: src:^ from:n to:n :}
   src from +  to from - >str {: a:str :}
   AFTER-PACKAGE @ if a NAME-SUM SPELL-OPEN then
   a s" package" STR:=CI AFTER-PACKAGE ! ;

\ The running word ends at byte i, the blank c.
: WORD-END ( ^u8 n n -- )
   {: src:^ i:n c:n :}
   src WORD-AT @ i COMMENT?  c 10 <>  and if true SKIP ! exit then
   src PART-AT @ i HIT-SPAN
   ARG-FROM @ PART-AT @ > if src ARG-FROM @ i HIT-SPAN then
   JOINED @ if src WORD-AT @ i HIT-SPAN then
   i WORD-AT @ > if src WORD-AT @ i OPENS  false FIRST-WORD ! then
   c 10 = if true FIRST-WORD ! then
   i 1 + PART-AT !  i 1 + ARG-FROM !  i 1 + WORD-AT !  false JOINED ! ;

\ SPELL-HIT for each name outside comment lines: a span between CUT? bytes, a
\ run of it between ARG-CUT? bytes (`box<turn>`: box<turn>, box, turn) and a
\ joined word (`P:W`: P, W, P:W).
: SPELL-TEXT ( str -- )
   {: src:str :}
   0 PART-AT !  0 ARG-FROM !  0 WORD-AT !  false JOINED !
   true FIRST-WORD !  false SKIP !  false AFTER-PACKAGE !   \ a text's last word opens nothing in the next
   src STR:LEN 0 ?do
      src STR:DATA i + c@ {: c:n :}
      SKIP @ if
         c 10 = if
            false SKIP !  true FIRST-WORD !
            i 1 + PART-AT !  i 1 + ARG-FROM !  i 1 + WORD-AT !
         then
      else
         c BLANK? if src STR:DATA i c WORD-END else
            c CUT? if
               src STR:DATA PART-AT @ i HIT-SPAN
               ARG-FROM @ PART-AT @ > if src STR:DATA ARG-FROM @ i HIT-SPAN then
               i 1 + PART-AT !  i 1 + ARG-FROM !  true JOINED !
            else
               c ARG-CUT? if src STR:DATA ARG-FROM @ i HIT-SPAN  i 1 + ARG-FROM ! then
            then
         then
      then
   loop
   SKIP @ 0= if src STR:DATA src STR:LEN 32 WORD-END then ;

\ A scan of the text from an empty SPELLS; SPELL-TEXT after it appends another text's names.
: SPELLED ( str -- )
   {: src:str :}
   0 OPENED-N !  SPELLS BYTES@ 0 VEC:RESIZE  RUN!
   src SPELL-TEXT ;

\ A new scan: no entry marked, nor the build's body, nor a record (HIT-STAMPS).
: HITS-CLEAR ( -- )
   BUILT-N 1 + HITS-RESERVE
   BUILT-N 0 ?do 0 i HITS ! loop
   false BODY-HIT !
   2 HIT-STAMP +!  0 HIT-N !  NAMED-RECS BYTES@ 0 VEC:RESIZE ;

\ After KEY!, before LINK-PART: INPUT-STAMP, the active file's stamp (SOURCE-ROOT:ACTIVE-STAMP),
\ and HITS-CLEAR, NAMES first taking the records the build's body made since the last file.
: INPUT! ( -- )
   SOURCE-ROOT:ACTIVE-STAMP {: sec:n ns:n size:n :}
   sec INPUT-STAMP LE:U64!  ns INPUT-STAMP 8 + LE:U64!  size INPUT-STAMP 16 + LE:U64!
   FILE-REC @ -1 INDEX-RECS
   HITS-CLEAR ;

\ False for bytes no file stamp covers: READ-OS did not read them (size -1) or
\ their file's stamp is not COMPILE-READS:STABLE?. Such a file never links.
: STAMPED? ( -- bool )
   INPUT-STAMP LE:U64@  INPUT-STAMP 8 + LE:U64@  INPUT-STAMP 16 + LE:U64@
   {: sec:n ns:n size:n :}
   size -1 <>  sec ns size COMPILE-READS:STABLE?  and ;

\ After PART-NAMES' scan, before WRITE-OBJECT: NAMED-ENTRIES from HITS, the pieces the source and its texts name whole, which
\ a requested file's load overwrites.
: NAMED! ( -- )
   NAMED-ENTRIES BYTES@ 0 VEC:RESIZE
   BUILT-N 0 ?do i HITS @ 0<> if i NAMED-ENTRIES BYTES@ U64+ then loop ;

\ A record the source spells: its FILES entry and WORDS entry (WORD-REF), unless the object lists it.
: NAMED-REC+ ( n -- )
   {: idx:n :}
   idx 1 + LISTED-BY-RESERVE
   idx LISTED-BY @ OBJECT-SERIAL @ = if exit then
   idx WORD-REF  idx WORD-ENTRY+ ;

\ Whether emission e is a cross build's host copy, which the build's process runs and no output holds.
: HOST-COPY? ( n -- bool )
   {: e:n :}
   CROSS?  e NSHADOW:HOST@ e =  and ;

\ The record that owns emission e: its first shadow entry's, a definition's, whose emission is e or,
\ for a host copy (HOST-COPY?), the target copy before it. Emissions rise with the entry (SHADOW-ENTRY).
: EM-OWNER ( n -- n )
   {: h:n :}
   h HOST-COPY? if h 1 - else h then {: e:n :}
   0 NSHADOW:RECORDS
   [: NSHADOW:EMISSION@ e < ;] SORT:PARTITION-POINT
   NSHADOW:RECORD@ ;

\ An earlier piece's emission e: its owning record's entries (NAMED-REC+), so a
\ reader of e's code compiles when that record's time changes.
: EM-NAMED+ ( n -- )
   EM-OWNER {: r:n :}
   r REC-BUILT@ nip if r NAMED-REC+ then ;

\ After the files PIECES and REQUESTS reference: FILES gains a whole entry for each piece the source
\ names whole, then each record of NAMED-RECS gains its entries (NAMED-REC+).
: NAMED+ ( -- )
   NAMED-ENTRIES BYTES@ BYTES$ {: a:str :}
   a STR:LEN 8 / 0 ?do a STR:DATA i 8 * + LE:U64@ true REF-FILE drop loop
   NAMED-RECS BYTES@ BYTES$ {: r:str :}
   r STR:LEN 8 / 0 ?do r STR:DATA i 8 * + LE:U64@ NAMED-REC+ loop ;


\ ---- dependencies by run --------------------------------------------------------
\ A part that ran an earlier word depends on what that word reaches through EDGES (docs/architecture.md "Builds").

\ A run log entry's record index onto RAN-RECS, unless the object took it already (RAN-BY); hb's
\ records are no seed.
: RAN-RECORD ( n -- )
   {: idx:n :}
   idx FIRST-REC @ < if exit then
   idx 1 + RAN-BY-RESERVE
   idx RAN-BY @ OBJECT-SERIAL @ = if exit then
   OBJECT-SERIAL @ idx RAN-BY !
   idx RAN-RECS BYTES@ U64+ ;


\ After PIECE+: the records of the words the piece ran onto RAN-RECS, its own among them.
: RAN+ ( -- ) INTERPRETER:RUN-COUNT FILE-RUN @ ?do i INTERPRETER:RUN-RECORD@ RAN-RECORD loop ;


\ The cell's id and kind (EDGE+).
: CELL-ID ( n -- n n ) dup 4 /  swap 3 and ;


\ FILES entry k's EXTENTS entry for build-table entry b, unless the object already has one for it
\ (USED-BY).
: USED-EXT+ ( n n -- )
   {: k:n b:n :}
   b 1 + USED-BY-RESERVE
   b USED-BY @ OBJECT-SERIAL @ = if exit then
   OBJECT-SERIAL @ b USED-BY !
   k USED-EXTS BYTES@ U64+  b 1 BUILT-EXT @ USED-EXTS BYTES@ U64+  b 2 BUILT-EXT @ USED-EXTS BYTES@ U64+
   b 3 BUILT-EXT @ USED-EXTS BYTES@ U64+  b 6 BUILT-EXT @ USED-EXTS BYTES@ U64+ ;

\ The FILES entry of the BUILT entry holding build-table entry b, asked for by b's EXTENTS entry; whole for a
\ laid text, whose EXTENTS entry (time 0) is missed once an earlier file lays that text first (TEXT-EXTS+).
: EXT-FILE ( n n -- n )
   {: b:n entry:n :}
   b 6 BUILT-EXT @ 0= {: laid:bool :}
   entry laid REF-FILE {: k:n :}
   k b USED-EXT+
   k ;


\ Whether the running walk reaches the record, emission or extent cell for the first time; it stamps the cell's
\ REC-SEEN, EM-SEEN or EXT-SEEN with REACH-STAMP.
: FIRST-SEEN? ( n -- bool )
   CELL-ID {: id:n kind:n :}
   kind 0 = if
      id 1 + REC-SEEN-RESERVE
      id REC-SEEN @ REACH-STAMP @ = if false exit then
      REACH-STAMP @ id REC-SEEN !  true exit
   then
   kind 1 = if
      id 1 + EM-SEEN-RESERVE
      id EM-SEEN @ REACH-STAMP @ = if false exit then
      REACH-STAMP @ id EM-SEEN !  true exit
   then
   id 1 + EXT-SEEN-RESERVE
   id EXT-SEEN @ REACH-STAMP @ = if false exit then
   REACH-STAMP @ id EXT-SEEN !  true ;


\ A reached cell onto REACH once; an earlier piece's record, emission
\ (EM-NAMED+) or extent gets its entries, the extent marking its entry WALKED.
\ The running piece's extents, from BUILT-EXTS-N on, have no build-table entry yet: they are followed and list nothing.
: SEE ( n -- )
   {: cell:n :}
   cell CELL-ID {: id:n kind:n :}
   kind 3 = if true HEADER-SEEN ! exit then
   kind 0 =  id FIRST-REC @ <  and if exit then
   cell FIRST-SEEN? 0= if exit then
   kind 2 = if
      id BUILT-EXTS-N @ < if
         id 0 BUILT-EXT @ {: entry:n :}
         entry WALKED @ 1 or  entry WALKED !
         id entry EXT-FILE drop
      then
   then
   REACH-N @ 1 + REACH-RESERVE
   cell REACH-N @ REACH !  1 REACH-N +!
   kind 0 =  id FILE-REC @ <  and if
      id REC-BUILT@ nip if id NAMED-REC+ then
   then
   kind 1 =  id FILE-EM @ <  and if id EM-NAMED+ then ;


\ The EDGES span from first, count cells, each given to SEE.
: SEE-SPAN ( n n -- )
   {: first:n count:n :}
   first count +  first ?do i EDGES @ SEE loop ;


\ A reached cell's references, their first EDGES cell and count: a record's REC-EDGES span, an emission's EM-EDGES
\ span, an extent's EXT-EDGES span.
: CELL-EDGES ( n -- n n )
   CELL-ID {: id:n kind:n :}
   kind 0 = if
      id 1 + 2 * REC-EDGES-RESERVE
      id 2 * REC-EDGES @  id 2 * 1 + REC-EDGES @  exit
   then
   kind 1 = if
      id 1 + 2 * EM-EDGES-RESERVE
      id 2 * EM-EDGES @  id 2 * 1 + EM-EDGES @  exit
   then
   id 1 + 2 * EXT-EDGES-RESERVE
   id 2 * EXT-EDGES @  id 2 * 1 + EXT-EDGES @ ;

: FOLLOW ( n -- ) CELL-EDGES SEE-SPAN ;


\ REACH's cells from k on, each followed; REACH-N once every cell is followed.
: FOLLOW-REST ( n -- n )
   begin dup REACH-N @ < while  dup REACH @ FOLLOW  1 +  repeat ;


: HEADER-HELD? ( n -- bool ) BUILT-AT BUILT-HEADER + LE:U64@ 0<> ;

\ The compiling file holds a header-data address: its running piece, or an earlier piece of it.
: OWN-HEADER? ( -- bool )
   HOLDS-HEADER @ if true exit then
   BUILT-N 0 ?do
      i BUILT-AT KEY-BYTES >str  FILE-KEY KEY-BYTES >str  STR:=  i HEADER-HELD?  and if true unloop exit then
   loop
   false ;


\ Each STORERS piece with stores not yet reached whose holder is WALKED, or is header data once own is true or the walk
\ reached a header-data reference: its stores marked reached, their ENTRY-EDGES span given to SEE. True if it marked one.
: WALK-STORERS ( bool -- bool )
   {: own:bool :}
   own if true else HEADER-SEEN @ then {: header:bool :}
   false  STORERS-N @ 0 ?do
      i 2 * STORERS @  i 2 * 1 + STORERS @ {: held:n entry:n :}
      held -1 = if header else held WALKED @ 0<> then  entry WALKED @ 2 and 0=  and if
         entry WALKED @ 2 or  entry WALKED !
         entry 1 + 2 * ENTRY-EDGES-RESERVE
         entry 2 * ENTRY-EDGES @  entry 2 * 1 + ENTRY-EDGES @  SEE-SPAN
         drop true
      then
   loop ;


\ The walk from RAN-RECS' records, after NAMED+; REACHED takes each WALKED piece's FILES entry and its stores time
\ (BUILT-STORES), 0 unless its stores are reached, then -1 when header storers count; REACHED-CK reads it before requests.
: RAN-FILES+ ( -- )
   REACHED BYTES@ 0 VEC:RESIZE
   RAN-RECS BYTES@ BYTES$ STR:LEN 0= if exit then
   OWN-HEADER? {: own:bool :}
   BUILT-N 1 + WALKED-RESERVE
   BUILT-N 1 + 0 ?do 0 i WALKED ! loop
   1 REACH-STAMP +!  0 REACH-N !  false HEADER-SEEN !
   RAN-RECS BYTES@ BYTES$ STR:LEN 8 / 0 ?do  RAN-RECS BYTES@ BYTES$ STR:DATA i 8 * + LE:U64@ 4 * SEE  loop
   0 begin  FOLLOW-REST  own WALK-STORERS 0=  until drop
   BUILT-N 0 ?do
      i WALKED @ {: marks:n :}
      marks 0<> if
         i false REF-FILE REACHED BYTES@ U64+
         marks 2 and 0<> if  i BUILT-AT BUILT-STORES + LE:U64@  else 0 then  REACHED BYTES@ U64+
      then
   loop
   own HEADER-SEEN @ or if -1 REACHED BYTES@ U64+ then ;


\ One reference onto EDGES as 4 * id + kind: 0 a record by index, 1 an emission by shadow number, 2 an extent by its
\ build-table entry (the running piece's extent e will be BUILT-EXTS-N plus e), 3 the header data.
: EDGE+ ( n -- )
   {: cell:n :}
   EDGES-N @ {: n:n :}
   n 1 + EDGES-RESERVE  cell n EDGES !  n 1 + EDGES-N ! ;

: REC-EDGE+ ( n -- ) 4 * EDGE+ ;
: EM-EDGE+ ( n -- ) 4 * 1 + EDGE+ ;
: DATA-EDGE+ ( n -- ) 4 * 2 + EDGE+ ;
: HEADER-EDGE+ ( -- ) 3 EDGE+ ;


\ An owner's span of EDGES, from the EDGES-N its references began at to EDGES-N now.
: REC-EDGES! ( n n -- )
   {: r:n start:n :}
   r 1 + 2 * REC-EDGES-RESERVE
   start r 2 * REC-EDGES !  EDGES-N @ start -  r 2 * 1 + REC-EDGES ! ;


: EM-EDGES! ( n n -- )
   {: e:n start:n :}
   e 1 + 2 * EM-EDGES-RESERVE
   start e 2 * EM-EDGES !  EDGES-N @ start -  e 2 * 1 + EM-EDGES ! ;


: ENTRY-EDGES! ( n n -- )
   {: entry:n start:n :}
   entry 1 + 2 * ENTRY-EDGES-RESERVE
   start entry 2 * ENTRY-EDGES !  EDGES-N @ start -  entry 2 * 1 + ENTRY-EDGES ! ;


: EXT-EDGES! ( n n -- )
   {: b:n start:n :}
   b 1 + 2 * EXT-EDGES-RESERVE
   start b 2 * EXT-EDGES !  EDGES-N @ start -  b 2 * 1 + EXT-EDGES ! ;


\ The reference tag naming an extent of the kind by its identity: 3 a word's, 6 a string's or laid text's, 8 a
\ datum's; the head, kind 3, has none.
: KIND>TAG ( n -- n )
   {: kind:n :}
   kind 1 = if 3 exit then
   kind 2 = if 6 exit then
   8 ;

\ The extent kind a reference tag names by identity (KIND>TAG), 0 for any other tag.
: TAG>KIND ( n -- n )
   {: tag:n :}
   tag 3 = if 1 exit then
   tag 6 = if 2 exit then
   tag 8 = if 4 exit then
   0 ;

\ An address in the running part's data: its extent's tag (KIND>TAG) and its offset in the extent (EXT-OF), the head's
\ tag 7 and its offset from FILE-DP. Its edge names the extent holding it, the head included; none when no extent does.
: OWN-DATA-REF+ ( n -- )
   {: v:n :}
   v EXT-OF {: e:n :}
   e 0 >= if
      BUILT-EXTS-N @ e + DATA-EDGE+
      e 1 EXT @ {: kind:n :}
      kind 3 <> if
         kind KIND>TAG PIECES BYTES@ U64+  0 PIECES BYTES@ U64+
         e 2 EXT @ PIECES BYTES@ U64+  e 3 EXT @ PIECES BYTES@ U64+  v e 0 EXT @ - PIECES BYTES@ U64+ exit
      then
   then
   7 PIECES BYTES@ U64+  0 PIECES BYTES@ U64+  v FILE-DP @ - PIECES BYTES@ U64+ ;

\ An address in the BUILT entry's data, and true: the tag of the build-table entry holding it (ENTRY-EXT-OF, KIND>TAG) or the
\ head's tag 7, then the offset; its FILES entry and edge name that entry. False, writing nothing, if none holds it.
: ENTRY-DATA-REF+ ( n n -- bool )
   {: v:n entry:n :}
   v entry ENTRY-EXT-OF {: b:n :}
   b 0< if false exit then
   b 1 BUILT-EXT @  b 4 BUILT-EXT @ {: kind:n start:n :}
   v  start b 5 BUILT-EXT @ +  >= if false exit then
   b entry EXT-FILE {: k:n :}
   b DATA-EDGE+
   kind 3 = if  7 PIECES BYTES@ U64+  k PIECES BYTES@ U64+  v start - PIECES BYTES@ U64+  true exit  then
   kind KIND>TAG PIECES BYTES@ U64+  k PIECES BYTES@ U64+
   b 2 BUILT-EXT @ PIECES BYTES@ U64+  b 3 BUILT-EXT @ PIECES BYTES@ U64+  v start - PIECES BYTES@ U64+  true ;

\ A data address's reference, and true: the running piece's data (OWN-DATA-REF+), an earlier piece's data a BUILT entry
\ names (ENTRY-DATA-REF+) or the open's header data; else false.
: DATA-REF+ ( n -- bool )
   {: v:n :}
   v FILE-DP @ >=  v FILE-END @ <  and if  v OWN-DATA-REF+ true exit  then
   v DP-ENTRY {: entry:n hit:bool :}
   hit if  v entry ENTRY-DATA-REF+ exit  then
   v BASE@ >=  v OPEN-DP @ <  and if
      true HOLDS-HEADER !  HEADER-EDGE+  4 PIECES BYTES@ U64+  v BASE@ - PIECES BYTES@ U64+ true exit
   then
   false ;


\ ---- a rejected reference -------------------------------------------------------
\ A value no reference can name ends the build with one LINKER:E-ADDRESS rejection, naming the cell or site and value,
\ placed at a cell's holder's declaration when this piece made that record, else at the file. Scans run only then.

\ The record whose code holds a, as its name and a's offset in it, hb's below FIRST-REC.
: CODE-VALUE. ( n -- )
   {: a:n :}
   ndict@ 0 ?do
      i XREF-REC XREF-START {: s:n :}
      a s >=  a s i XREF-REC XREF-CODE-BYTES + <  and if
         i FIRST-REC @ < if s" hb's " REJECTION:EMIT-STR then
         i XREF-REC XREF-NAME$ REJECTION:EMIT-STR  s"  +" REJECTION:EMIT-STR  a s - REJECTION:EMIT-N
         unloop exit
      then
   loop
   s" code at " REJECTION:EMIT-STR  a REJECTION:EMIT-N  s"  in no record" REJECTION:EMIT-STR ;


\ Where the data address v lies: the build's space outside every extent, hb's DATA, or
\ neither. The space lies inside hb's DATA, so it is tested first.
: DATA-VALUE. ( n -- )
   {: v:n :}
   v BASE@ >=  v BASE@ SPACE-SIZE @ + <  and if
      s" the build's space +" REJECTION:EMIT-STR  v BASE@ - REJECTION:EMIT-N
      s" , in no record's extent" REJECTION:EMIT-STR exit
   then
   v DATA-N >=  v DATA-N DATA-SIZE + <  and if
      s" hb's data +" REJECTION:EMIT-STR  v DATA-N - REJECTION:EMIT-N exit
   then
   v REJECTION:EMIT-N  s" , outside hb's data and the build's space" REJECTION:EMIT-STR ;

: VALUE. ( n bool -- ) if CODE-VALUE. else DATA-VALUE. then ;


\ The highest value at most at among emission e's data address values, -1 for none.
: EM-BELOW ( n n -- n )
   {: e:n at:n :}
   -1  e NSHADOW:ADDR-SITES 0 ?do
      e i NSHADOW:ADDR-SITE-KIND@ NEMIT:ADDR-DATA = if
         e i SITE-VALUE {: w:n :}
         w at <= if w max then
      then
   loop ;


\ The record nearest below the cell at by the data addresses the build's emissions hold:
\ the first emission filed with the highest such address at most at, as its record's name
\ and at's offset from that address; nothing when none is at most at.
: OWNER. ( n -- )
   {: at:n :}
   -1 -1  NSHADOW:EMISSIONS 0 ?do
      i at EM-BELOW {: w:n :}
      w over > if 2drop i w then
   loop {: e:n v:n :}
   e 0< if exit then
   s"  in " REJECTION:EMIT-STR  e ROUTINE.  s"  +" REJECTION:EMIT-STR  at v - REJECTION:EMIT-N ;


: FILE-NOTE ( -- ) s" file" REJECTION:NOTE  FILE-PATH FILE-PATH-N @ >str REJECTION:EMIT-STR ;
: FOUND-NOTE ( n bool -- ) s" found" REJECTION:NOTE  VALUE. ;

\ The token the newest entry for record n in the piece's declaration log holds, empty when none does.
: DECL$ ( n -- str )
   {: r:n :}
   s" "  INTERPRETER:DECL-COUNT FILE-DECL @ ?do
      i INTERPRETER:DECL@ {: x:n d:str :}
      x r = if drop d then
   loop ;

\ Places the rejection at record n's declaration with the label, else names the file.
: DECL-AT ( n str -- )
   {: r:n l:str :}
   r DECL$ {: d:str :}
   d STR:LEN 0= if FILE-NOTE exit then
   d REJECTION:AT  l REJECTION:EMIT-STR ;


\ Rejects the file with code c, message m and help h.
: REJECT-FILE ( str str str -- )
   {: c:str m:str h:str :}
   c REJECTION:OPEN  m REJECTION:EMIT-STR
   FILE-NOTE
   REJECTION:HELP  h REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


\ Emission e's site holding v, a code address when code is true.
: REJECT-SITE ( n n n bool -- )
   {: e:n site:n v:n code:bool :}
   s" LINKER:E-ADDRESS" REJECTION:OPEN
   s" the file's code names an address made while the build ran" REJECTION:EMIT-STR
   FILE-NOTE
   s" site" REJECTION:NOTE  e ROUTINE.  s"  +" REJECTION:EMIT-STR  site REJECTION:EMIT-N
   v code FOUND-NOTE
   REJECTION:HELP  s" make the address when the program starts" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


\ The space's cell at holding v, a code address when code is true.
: REJECT-CELL ( n n bool -- )
   {: at:n v:n code:bool :}
   at EXT-OF {: e:n :}
   e 0< if -1 else e 11 EXT @ then {: r:n :}
   s" LINKER:E-ADDRESS" REJECTION:OPEN
   s" a cell the file keeps holds an address made while the build ran" REJECTION:EMIT-STR
   r 0< if FILE-NOTE else r s" this storage keeps the address" DECL-AT then
   s" cell" REJECTION:NOTE  s" space +" REJECTION:EMIT-STR  at BASE@ - REJECTION:EMIT-N
   r 0< if
      at OWNER.
   else
      s"  in " REJECTION:EMIT-STR  r XREF-REC XREF-NAME$ REJECTION:EMIT-STR
      s"  +" REJECTION:EMIT-STR  at e 0 EXT @ - REJECTION:EMIT-N
   then
   v code FOUND-NOTE
   REJECTION:HELP
   s" make the address when the program starts, or clear the cell before the file ends"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


EXPORT CHECK:HELD-FACTS
EXPORT CHECK:HELD-FACT@
EXPORT CHECK:HELD-RETIRED
EXPORT CHECK:HELD-RETIRED@

\ RETIRED from the piece's held retirements, in held order (CHECK:HOLD-RETIRED).
: RETIRED! ( -- )
   0 RETIRED-N !
   HELD-FACTS FILE-HELD @ ?do
      i HELD-FACT@ {: ix:n a:str :}
      ix HELD-RETIRED = if
         i HELD-RETIRED@ drop {: idx:n wid:n :}
         RETIRED-N @ 1 + 2 * RETIRED-RESERVE
         idx  RETIRED-N @ 2 * RETIRED !   wid  RETIRED-N @ 2 * 1 + RETIRED !
         1 RETIRED-N +!
      then
   loop ;

\ The first of RETIRED's entries retiring record idx, and true; false when the piece retired none.
: RETIRED-AT ( n -- n bool )
   {: idx:n :}
   RETIRED-N @ 0 ?do
      i 2 * RETIRED @ idx = if i true unloop exit then
   loop
   0 false ;

\ The wordlist cell record idx was made with, before the piece retired it.
: MADE-WID ( n -- n )
   {: idx:n :}
   idx RETIRED-AT {: k:n hit:bool :}
   hit if k 2 * 1 + RETIRED @ exit then
   idx XREF-REC XREF-WORDLIST ;

: PKG? ( n -- bool ) MADE-WID BOOT:NAMESPACE-WL = ;

\ A package record of this file whose private wordlist it minted right after its
\ public one: made with a private section, or given one with nothing minted between.
: OWN-PRIVATE? ( n -- bool )
   {: idx:n :}
   idx FILE-REC @ < if false exit then
   idx XREF-REC {: rec:^ :}
   rec XREF-PKG-PRIVATE {: w:n :}
   w 0<>  w rec XREF-PKG-PUBLIC 1 + =  and ;

\ The wordlist's role: 0 global, 1 primitives, 2 package names, 5 types, or 3 or 4 a package's public or private one
\ followed by the package's record reference (ID-REF+), which is the build's and below the record.
: WORDLIST+ ( n -- )
   {: idx:n :}
   idx MADE-WID {: wid:n :}
   wid BOOT:GLOBAL-WL = if 0 PIECES BYTES@ U64+ exit then
   wid WL:PRIMITIVES = if 1 PIECES BYTES@ U64+ exit then
   wid BOOT:NAMESPACE-WL = if 2 PIECES BYTES@ U64+ exit then
   wid TYPES-WL = if 5 PIECES BYTES@ U64+ exit then
   wid WORDLIST-PACKAGE {: pkg:n hit:bool :}
   hit 0=  pkg FIRST-REC @ <  or  pkg idx >=  or if E-COMP-STATE throw then
   pkg XREF-REC XREF-PKG-PUBLIC wid = if 3 else 4 then PIECES BYTES@ U64+
   pkg ID-REF+ ;

variable SHADOW-AT                   \ SHADOW-ENTRY's cursor in the shadow entries

: SHADOW-LIVE? ( -- bool ) SHADOW-AT @ NSHADOW:RECORDS < ;

\ Record idx's shadow entry, or -1. Entries are in publication order, so their record indices rise and the cursor,
\ asked in index order, only advances.
: SHADOW-ENTRY ( n -- n )
   {: idx:n :}
   begin
      SHADOW-LIVE? if SHADOW-AT @ NSHADOW:RECORD@ idx < else false then
   while
      1 SHADOW-AT +!
   repeat
   SHADOW-LIVE? if
      SHADOW-AT @ NSHADOW:RECORD@ idx = if SHADOW-AT @ exit then
   then
   -1 ;

\ The lowest of the build's records before record idx with its start, or -1.
: SAME-START ( n -- n )
   {: idx:n :}
   idx XREF-REC XREF-START {: start:n :}
   idx FIRST-REC @ ?do
      i XREF-REC XREF-START start = if i unloop exit then
   loop
   -1 ;

: KIND ( n n -- n )
   {: entry:n wid:n :}
   entry 0 >= if
      entry NSHADOW:ENTRY@ 0 > if KIND-DOES else KIND-DEF then exit
   then
   wid BOOT:NAMESPACE-WL = if KIND-PACKAGE exit then
   wid TYPES-WL = if KIND-TYPE exit then
   KIND-ALIAS ;


\ Record r's emission, a cross build's target copy; -1 when no shadow entry is r's or r is a does>
\ companion, which owns none.
: OWNER-EM ( n -- n )
   {: r:n :}
   0 NSHADOW:RECORDS
   [: NSHADOW:RECORD@ r < ;] SORT:PARTITION-POINT
   {: entry:n :}
   entry NSHADOW:RECORDS >= if -1 exit then
   entry NSHADOW:RECORD@ r <> if -1 exit then
   entry NSHADOW:ENTRY@ 0<> if -1 exit then
   entry NSHADOW:EMISSION@ ;

\ A code address's reference, and true: a record's entry, a quotation's function, or hb's own code, tested last since
\ a record's host copy may lie inside hb's code range; false, writing nothing, for any other address.
: CODE-REF+ ( n -- bool )
   {: a:n :}
   a REC-AT {: r:n :}
   r 0 >= if
      r NSHADOW:RECORD@ REC-EDGE+  0 PIECES BYTES@ U64+  r NSHADOW:RECORD@ ID-REF+ true exit
   then
   a NSHADOW:SOURCE-FUNCTION {: qe:n qf:n :}
   qe 0 >= if
      qe EM-EDGE+  2 PIECES BYTES@ U64+  qe EM-OWNER ID-REF+  qf PIECES BYTES@ U64+ true exit
   then
   a NATIVE:HOST-KERNEL? if 1 PIECES BYTES@ U64+  a rbase - PIECES BYTES@ U64+ true exit then
   false ;

\ A step of code op holding address v, whose 8 bytes in PIECES start at offset at: the bytes zero, then
\ v's reference, a call step's (STEP-CALL) a code reference to a record's entry or body unit, else a data one.
: STEP-REF+ ( n n n -- )
   {: at:n op:n v:n :}
   0  PIECES BYTES@ at VEC:AT  LE:U64!
   op NDICT:STEP-CALL = if v CODE-REF+ else v DATA-REF+ then 0= if E-COMP-STATE throw then ;

\ The record's dispatch cell, a defer's trailer cell, as a data reference, 5 for none; then a
\ copy word's steps trailer as a field, empty for any other word, each address step's 8 bytes zero,
\ and after it each address step's reference in order (MAKE-DEF).
: DISPATCH+ ( ^n -- )
   {: rec:^ :}
   rec NDICT:TRAILER-CELL {: cell:n :}
   cell 0= if 5 PIECES BYTES@ U64+ else
      cell DATA-REF+ 0= if E-COMP-STATE throw then
   then
   rec XREF-FLAGS DNAME-COPY and 0= if  s" " PIECES BYTES@ FIELD+ exit  then
   \ The trailer follows the field's 8-byte length.
   PIECES BYTES@ VEC:COUNT 8 + {: base:n :}
   rec NDICT:COPY-TRAILER {: t:str :}
   t PIECES BYTES@ FIELD+
   t [: rot base + -rot STEP-REF+ ;] NDICT:EACH-ADDR-STEP ;

EXPORT CHECKER-RESOLVE:REC>INDEX
EXPORT CHECKER-RESOLVE:FOUND>INDEX

\ The record index of the build's TYPE-WORD in TFAM.
: TYPE-SOURCE ( -- n )
   s" TFAM" BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF -1 ENDOF
      some OF s" TYPE-WORD" swap XREF-PKG-PRIVATE CHECKER-RESOLVE:WL-PROBE FOUND>INDEX ENDOF
   ;MATCH {: src:n :}
   src FIRST-REC @ < if
      s" E-COMP-STATE"  s" a type entry needs the build's own TYPE-WORD in package TFAM"
      s" load src/core/type-family.f in the build before the file that declares the type" REJECT-FILE
   then
   src ;

\ The kind, name, flags without the name length and EXT, wordlist, then the kind's fields; KIND-PRIVATE and
\ KIND-SEALED entries are LATE+'s and SEAL+'s. Answers the build's record an alias or type entry binds, else -1.
: RECORD+ ( n -- n )
   {: idx:n :}
   idx XREF-REC {: rec:^ :}
   idx SHADOW-ENTRY {: entry:n :}
   entry idx MADE-WID KIND {: kind:n :}
   kind PIECES BYTES@ U64+
   rec XREF-NAME$ PIECES BYTES@ FIELD+
   rec XREF-FLAGS  DNAME-LEN-MASK DNAME-EXT or invert and  PIECES BYTES@ U64+
   idx WORDLIST+
   kind KIND-DEF = if rec DISPATCH+  -1 exit then
   kind KIND-DOES = if entry NSHADOW:ENTRY@ PIECES BYTES@ U64+  -1 exit then
   kind KIND-PACKAGE = if
      idx OWN-PRIVATE? if 1 else 0 then PIECES BYTES@ U64+  -1 exit
   then
   kind KIND-TYPE = if TYPE-SOURCE exit then
   idx SAME-START {: src:n :}
   src ID-REF+  src ;

\ Word w's cell c in WORD-SPANS.
: WORD-SPAN ( n n -- ^n )
   {: w:n c:n :}
   w SPAN-CELLS * c + WORD-SPANS ;

\ The bit into cell 6 of the word record idx is, when it is a record of the running piece.
: NAMED-BY! ( n n -- )
   {: idx:n bit:n :}
   idx FILE-REC @ < if exit then
   idx FILE-REC @ - 6 WORD-SPAN {: at:^ :}
   at @ bit or  at ! ;

\ The edges to a definition's copies, emission e and, in a cross build, its host copy e + 1: a run
\ executes the host copy.
: COPY-EDGES+ ( n -- )
   {: e:n :}
   e EM-EDGE+  CROSS? if e 1 + EM-EDGE+ then ;

\ RECORD+, then the entry's span, emission (a cross build's target copy), highest FILES entry
\ and bound record into WORD-SPANS; PIECE+ zeroed cell 6.
: WORD-RECORD+ ( n -- )
   {: idx:n :}
   idx FILE-REC @ - {: w:n :}
   PIECES BYTES@ BYTES$ STR:LEN {: at:n :}
   0 TOP-FILE !
   EDGES-N @ {: start:n :}
   idx RECORD+ {: bound:n :}
   idx SHADOW-ENTRY {: entry:n :}
   entry idx MADE-WID KIND {: kind:n :}
   kind KIND-DEF =  kind KIND-DOES =  or {: coded:bool :}
   coded if entry NSHADOW:EMISSION@ FILE-EM @ - else -1 then {: em:n :}
   bound 0 >= if bound REC-EDGE+ then
   coded if  entry NSHADOW:EMISSION@ COPY-EDGES+  then
   idx start REC-EDGES!
   at  w 0 WORD-SPAN !
   PIECES BYTES@ BYTES$ STR:LEN at -  w 1 WORD-SPAN !
   em  w 2 WORD-SPAN !
   0 w 3 WORD-SPAN !  0 w 4 WORD-SPAN !
   TOP-FILE @  w 5 WORD-SPAN !
   bound  w 7 WORD-SPAN ! ;

\ The late private wordlists in id order, 16 bytes each: the id, then the package.
: LATE-N ( -- n ) LATE BYTES@ BYTES$ STR:LEN 16 / ;

: LATE-AT ( n -- ^u8 )
   {: k:n :}
   LATE BYTES@ BYTES$ STR:DATA k 16 * + ;

: LATE-W ( n -- n ) LATE-AT LE:U64@ ;
: LATE-P ( n -- n ) LATE-AT 8 + LE:U64@ ;

: LATE! ( n n n -- )
   {: w:n p:n k:n :}
   k LATE-AT {: at:^ :}
   w at LE:U64!  p at 8 + LE:U64! ;

: LATE-SHIFT ( n -- )
   {: k:n :}
   k LATE-W  k LATE-P  k 1 + LATE! ;

\ The id and package into their place by id.
: LATE-INSERT ( n n -- )
   {: w:n p:n :}
   LATE-N {: n:n :}
   0  n 0 ?do i LATE-W w < if 1 + then loop {: k:n :}
   w LATE BYTES@ U64+  p LATE BYTES@ U64+
   n k ?do  n k + 1- i - LATE-SHIFT  loop
   w p k LATE! ;

\ True for a build's package record whose private wordlist this file's compile
\ minted (id at least FILE-WID), unless OWN-PRIVATE? holds for it.
: LATE? ( n -- bool )
   {: p:n :}
   p PKG? 0= if false exit then
   p XREF-REC XREF-PKG-PRIVATE FILE-WID @ >=  p OWN-PRIVATE? 0=  and ;

\ The build's package record whose late private wordlist (LATE?) is wid, else -1.
\ A package keeps one record when reopened, so wid names at most one.
: LATE-OF ( n -- n )
   {: wid:n :}
   wid WORDLIST-PACKAGE {: p:n hit:bool :}
   hit 0= if -1 exit then
   p FIRST-REC @ < if -1 exit then
   p XREF-REC XREF-PKG-PRIVATE wid <> if -1 exit then
   p LATE? 0= if -1 exit then
   p ;


\ The wordlist ids the file's records account for: a package record's public one,
\ its own private one (OWN-PRIVATE?), and each late private one, among the ids
\ minted since FILE-WID.
: MINTED ( -- n )
   0
   ndict@ FILE-REC @ ?do
      i PKG? if
         1 +
         i OWN-PRIVATE? if 1 + then
      then
   loop
   WIDN-CELL HOST@ FILE-WID @ ?do
      i LATE-OF 0 >= if 1 + then
   loop ;

: LATE-COLLECT ( -- )
   WIDN-CELL HOST@ FILE-WID @ ?do
      i LATE-OF dup 0 >= if i swap LATE-INSERT else drop then
   loop ;

: LATE+ ( n -- )
   LATE-P {: p:n :}
   KIND-PRIVATE PIECES BYTES@ U64+  p ID-REF+  p NAMED-LATE NAMED-BY! ;

\ Writes into PIECES each late private wordlist from the kth whose id is below
\ the mark, and answers the next k.
: LATE-BELOW ( n n -- n )
   {: mark:n :}
   begin
      dup LATE-N < if dup LATE-W mark < else false then
   while
      dup LATE+  1 +
   repeat ;

: LATE-REST ( n -- ) LATE-N swap ?do i LATE+ loop ;

\ A record's mark: a package record's public id, the first it mints; any other
\ record's wordlist id plus one, so that wordlist comes before it.
: RECORD-MARK ( n -- n )
   {: idx:n :}
   idx PKG? if idx XREF-REC XREF-PKG-PUBLIC exit then
   idx MADE-WID 1 + ;

\ Whether a is the entry or a later unit's start of one of hb's own words, which every build's
\ process holds where this hb's image puts it. A package's entry holds a wordlist id where a
\ word's holds its entry.
: HB-ENTRY? ( n -- bool )
   {: a:n :}
   FIRST-REC @ 0 ?do
      i XREF-REC XREF-WORDLIST XREF:PACKAGE-WL? 0= if
         i XREF-REC a STARTS? if true unloop exit then
      then
   loop
   false ;

\ hb's own code a site of emission e may name as an offset from rbase: the kernel's, a run word's, and in a host
\ copy (HOST-COPY?) any of hb's words, as a target word's host copy calls NDEFINITION:TARGET-ERROR.
: HB-CODE? ( n bool -- bool )
   {: a:n host:bool :}
   a NATIVE:HOST-KERNEL? if true exit then
   a PROVIDED-OF 0 >= if true exit then
   host if a HB-ENTRY? else false then ;

\ The reference of emission e's site holding v: a function of e itself (OWN-FUNCTION) as a
\ quotation's, naming e's own record; else CODE-REF+; else hb's own code (HB-CODE?).
: SITE-REF+ ( n n -- bool )
   {: e:n v:n :}
   e v OWN-FUNCTION {: f:n :}
   f 0 >= if  e EM-EDGE+  2 PIECES BYTES@ U64+  e EM-OWNER ID-REF+  f PIECES BYTES@ U64+ true exit  then
   v CODE-REF+ if true exit then
   v  e HOST-COPY?  HB-CODE? 0= if false exit then
   1 PIECES BYTES@ U64+  v rbase - PIECES BYTES@ U64+ true ;


\ One emission of CODE+, the address values in its bytes cleared.
: EMISSION-CODE+ ( n -- )
   {: e:n :}
   e NSHADOW:SIZE {: s:n :}
   e NSHADOW:BYTES {: src:^ :}
   e NSHADOW:PATCH-SITE@ {: p:n :}
   e NSHADOW:CALL-SITES {: calls:n :}
   s PIECES BYTES@ U64+
   src s >str PIECES BYTES@ VEC:APPEND
   PIECES BYTES@ BYTES$ STR:LEN s - {: off:n :}
   e NSHADOW:FUNCTIONS {: f:n :}
   f PIECES BYTES@ U64+
   f 0 ?do e i NSHADOW:FUNCTION-OFFSET@ PIECES BYTES@ U64+ loop
   e NSHADOW:SHAPE@ {: in:n out:n :}
   in PIECES BYTES@ U64+  out PIECES BYTES@ U64+
   0  calls 0 ?do e i NSHADOW:PATCH-CALL? 0= if 1 + then loop  PIECES BYTES@ U64+
   calls 0 ?do
      e i NSHADOW:PATCH-CALL? 0= if
         e i NSHADOW:CALL-KIND@ {: kind:n :}
         e i NSHADOW:CALL-SITE@ PIECES BYTES@ U64+
         kind NEMIT:TAIL = if 1 else 0 then PIECES BYTES@ U64+
         e i NSHADOW:CALL-TARGET@ {: t:n :}
         e t SITE-REF+ 0= if e  e i NSHADOW:CALL-SITE@  t true REJECT-SITE then
      then
   loop
   e NSHADOW:ADDR-SITES PIECES BYTES@ U64+
   e NSHADOW:ADDR-SITES 0 ?do
      e i NSHADOW:ADDR-SITE@ {: at:n :}
      e i NSHADOW:ADDR-SITE-KIND@ {: kind:n :}
      e i SITE-VALUE {: v:n :}
      0  e NSHADOW:ARCH@  PIECES BYTES@ BYTES$ STR:DATA off +  s  at  kind  ADDRESS!
      at PIECES BYTES@ U64+
      kind NEMIT:ADDR-CODE = {: code:bool :}
      code if
         0 PIECES BYTES@ U64+  e v SITE-REF+
      else
         1 PIECES BYTES@ U64+  v DATA-REF+
      then
      0= if e at v code REJECT-SITE then
   loop
   p PIECES BYTES@ U64+
   p 0 >= if
      calls 0 > if calls 1 - else -1 then {: k:n :}
      k 0 >= if e k NSHADOW:PATCH-CALL? else false then if
         e k NSHADOW:CALL-TARGET@ {: t:n :}
         e t SITE-REF+ 0= if e p t true REJECT-SITE then
      else
         5 PIECES BYTES@ U64+
      then
   then ;

\ EMISSION-CODE+, then its span and the highest FILES entry it names into EM-SPANS, three cells.
: EM-CODE+ ( n -- )
   {: e:n :}
   e FILE-EM @ - 3 * {: at3:n :}
   at3 3 + EM-SPANS-RESERVE
   PIECES BYTES@ BYTES$ STR:LEN {: at:n :}
   0 TOP-FILE !
   EDGES-N @ {: start:n :}
   e EMISSION-CODE+
   e start EM-EDGES!
   at  at3 EM-SPANS !
   PIECES BYTES@ BYTES$ STR:LEN at -  at3 1 + EM-SPANS !
   TOP-FILE @  at3 2 + EM-SPANS ! ;


\ CODE, after the piece's entries, then DATA (DATA+); every number is 8 bytes, low
\ byte first:
\   E                      emissions this file's compile filed, from the file's first; a cross
\                          build's in pairs (COPIES), a definition's target copy in the target's
\                          site encodings and then its host copy (NSHADOW:HOST@)
\   per emission, in number order:
\     S                    size in bytes
\     S raw bytes          unpadded, as the compile sealed them, except that each address
\                          value is written as 0 in its machine's encoding
\     F, then F offsets    function starts
\     N, M                 the register shape its record's units trailer records, the in and out
\                          pass values (NEMIT:SHAPE)
\     C, then C call entries  site, kind (0 call, 1 tail), reference; sites strictly ascending, and
\                          no does> slot entry
\     A, then A addr entries  site, kind (0 code, 1 data), reference; sites strictly ascending
\     P                    the does> slot's site, -1 for none, past the last call entry's site; when
\                          P >= 0 its target's reference
\ A reference is a tag, then its fields: 0 a dictionary record (file, its name sum, its count
\ among that part's records with the sum); 1 hb's own code (offset from rbase: the kernel's, a run
\ word's, or in a host copy any of hb's word entries, HB-CODE?); 2 a function of a definition, a quotation,
\ a clause, a callback's stub or one of the emission's own (file, its owning definition's name
\ sum and count as tag 0's, function); 3 a word's data, 6 a
\ string's and 8 a datum's (file, the extent's sum and count, offset in the extent, at most its
\ length), 6 also a text an earlier part laid (sum 0 and its FACTS entry's number for the extent's), 8
\ a datum's sum 0 and its number in the piece; 7 a file's head (file,
\ offset from that file's first data byte, at most the head's length, 0 for this object's part
\ with no extent); 4 the open's header data (offset from BASE); 5 none: a patch target, a cell
\ entry's 0 or scratch cell, or a definition with no dispatch cell. A file field is 0 for this
\ object, else its FILES entry from 1 (REF-FILE). Tags 3, 6 and 8 name data by its owner, so data that
\ only moved keeps its references' bytes.
: CODE+ ( -- )
   ENTRIES
   NSHADOW:EMISSIONS FILE-EM @ - PIECES BYTES@ U64+
   NSHADOW:EMISSIONS FILE-EM @ ?do i EM-CODE+ loop ;

\ The address of an entry's cell, when it lies whole in the file's data.
: ENTRY-AT ( n -- n ) ENTRY-OFF BASE@ + ;
: IN-FILE? ( n -- bool ) ENTRY-AT {: at:n :}  at FILE-DP @ >=  at CELL + FILE-END @ <=  and ;

\ A cell entry's kind: 0 xt, 1 data, 2 scratch.
: ENTRY-KIND ( n -- n )
   {: entry:n :}
   entry SCRATCH-ENTRY? if 2 exit then
   entry DATA-ENTRY? if 1 else 0 then ;

\ A cell entry's reference, from the space's value: PIECES' copy has it cleared.
: CELL-REF+ ( n -- )
   {: entry:n :}
   entry CELL-VALUE {: v:n :}
   entry SCRATCH-ENTRY?  v 0=  or if 5 PIECES BYTES@ U64+ exit then
   entry DATA-ENTRY? {: data:bool :}
   data if v DATA-REF+ else v CODE-REF+ then if exit then
   entry ENTRY-AT v data 0= REJECT-CELL ;

: BODY-U ( n -- n ) CELL - BASE@ - SPACE-AT @ ;

\ ---- extents ---------------------------------------------------------------------
\ Extents cut a piece's data at its anchors: kind 1 a record's (REC-ID), 2 a string's (STRING-COUNTS), 3 the head (0 0),
\ 4 a datum's (0 and its number, in address order, among the piece's datums).

\ An anchor of the given rank at the address, when it lies in [FILE-DP, FILE-END].
: ANCHOR+ ( n n n -- )
   {: at:n rank:n x:n :}
   at FILE-DP @ <  at FILE-END @ >  or if exit then
   ANCHORS-N @ 3 * {: k:n :}
   k 3 + ANCHORS-RESERVE
   at k ANCHORS !  rank k 1 + ANCHORS !  x k 2 + ANCHORS !
   1 ANCHORS-N +! ;

\ A string body's length cell as an anchor, when the cell and the body lie in the piece's data.
: STRING+ ( n -- )
   {: b:n :}
   b CELL - FILE-DP @ <  b FILE-END @ >  or if exit then
   b b BODY-U +  FILE-END @ > if exit then
   b CELL -  2  b ANCHOR+ ;


\ The first data address emission e's code holds, -1 for none.
: EM-DATA ( n -- n )
   {: e:n :}
   e NSHADOW:ADDR-SITES 0 ?do
      e i NSHADOW:ADDR-SITE-KIND@ NEMIT:ADDR-DATA = if
         e i SITE-VALUE unloop exit
      then
   loop
   -1 ;


\ Each datum the piece laid as an anchor: the chain from DATUM-CELL falls through each datum's first cell, which holds
\ the previous datum's address, and leaves the piece's data at the first datum an earlier piece laid.
: DATUMS+ ( -- )
   POINTER-STORAGE:DATUM-CELL HOST@
   begin  dup FILE-DP @ >=  over FILE-END @ <  and  while
      dup 4 0 ANCHOR+
      BASE@ - SPACE-AT @
   repeat drop ;

\ Whether anchor j sorts before anchor k: by address, then rank, then record index.
: ANCHOR< ( n n -- bool )
   {: j:n k:n :}
   j 3 * ANCHORS @  k 3 * ANCHORS @ {: a:n b:n :}
   a b <> if a b < exit then
   j 3 * 1 + ANCHORS @  k 3 * 1 + ANCHORS @ {: p:n q:n :}
   p q <> if p q < exit then
   j 3 * 2 + ANCHORS @  k 3 * 2 + ANCHORS @ < ;

\ Whether string extent j sorts before string extent k: by sum, then address.
: EXT-SUM< ( n n -- bool )
   {: j:n k:n :}
   j 2 EXT @  k 2 EXT @ {: a:n b:n :}
   a b <> if a b < exit then
   j k < ;

\ The address where extent e ends.
: EXT-END ( n -- n )
   {: e:n :}
   e 0 EXT @  e 9 EXT @ + ;


\ FNV-1a over the bytes, as NAME-SUM without its case fold; never 0.
: BYTES-SUM ( str -- n )
   {: s:str :}
   FNV:BASIS32 s FNV:BYTES32 dup 0= if 1 + then ;

\ The extent at the address onto EXTS, started by record rec's anchor (-1 for none), with no span, entries, length or
\ time yet.
: EXT+ ( n n n n n -- )
   {: at:n kind:n sum:n count:n rec:n :}
   EXTS-N @ {: e:n :}
   e 1 + EXT-CELLS * EXTS-RESERVE
   at e 0 EXT !  kind e 1 EXT !  sum e 2 EXT !  count e 3 EXT !
   EXT-CELLS 4 ?do 0 e i EXT ! loop
   rec e 11 EXT !
   1 EXTS-N +! ;

\ Each string extent's count: its number, in address order, among the piece's strings with its sum.
: STRING-COUNTS ( -- )
   EXTS-N @ ORDER-RESERVE
   0  EXTS-N @ 0 ?do  i 1 EXT @ 2 = if  i over ORDER !  1 +  then  loop {: n:n :}
   n 1 > if 0 ORDER n [: EXT-SUM< ;] SORT:SORT! then
   0 0  n 0 ?do
      {: prev:n c:n :}
      i ORDER @ {: e:n :}
      e 2 EXT @ {: s:n :}
      s prev = if c 1 + else 0 then {: k:n :}
      k e 3 EXT !
      s k
   loop 2drop ;


\ The running piece's extents into EXTS: anchors at each DNAME-ALLOC record's body (EM-DATA) and dispatch cell, each
\ string's length cell and each datum (DATUMS+), sorted, after a head when D > 0 and no anchor is at FILE-DP; each runs to the next or FILE-END.
: EXTENTS! ( -- )
   0 ANCHORS-N !  0 EXTS-N !
   ndict@ FILE-REC @ ?do
      i XREF-REC {: rec:^ :}
      rec XREF-FLAGS DNAME-ALLOC and 0<> if
         i OWNER-EM {: e:n :}
         e 0 >= if  e EM-DATA {: a:n :}  a 0 >= if a 1 i ANCHOR+ then  then
      then
      rec NDICT:TRAILER-CELL {: cell:n :}
      cell 0<> if cell 1 i ANCHOR+ then
   loop
   ['] STRING+ INTERN:EACH-STRING
   DATUMS+
   ANCHORS-N @ {: n:n :}
   n ORDER-RESERVE
   n 0 ?do i i ORDER ! loop
   n 1 > if 0 ORDER n [: ANCHOR< ;] SORT:SORT! then
   FILE-END @ FILE-DP @ > if
      n 0= if true else 0 ORDER @ 3 * ANCHORS @ FILE-DP @ > then
      if FILE-DP @ 3 0 0 -1 EXT+ then
   then
   0  n 0 ?do
      {: d:n :}
      i ORDER @ 3 * {: k:n :}
      k ANCHORS @  k 1 + ANCHORS @  k 2 + ANCHORS @ {: at:n rank:n x:n :}
      rank 1 = if
         at 1 x REC-ID x EXT+  d
      else rank 4 = if
         at 4 0 d -1 EXT+  d 1 +
      else
         at 2  x SPACE-ADDR  x BODY-U >str  BYTES-SUM  0 -1 EXT+  d
      then then
   loop drop
   EXTS-N @ 0 ?do
      i 1 +  EXTS-N @ < if  i 1 + 0 EXT @  else  FILE-END @  then  i 0 EXT @ -  i 9 EXT !
   loop
   STRING-COUNTS ;


\ The running piece's cell entries into EXT-ENTRIES, grouped by extent and in the space's order within one: a cell not
\ 8-aligned from FILE-DP, crossing its extent's end or ending past the data is E-COMP-STATE.
: GROUP-ENTRIES ( -- )
   CELL-ENTRIES {: entries:^ count:n :}
   0  count 0 ?do
      entries i cells + @ {: entry:n :}
      entry IN-FILE? if
         entry ENTRY-AT {: at:n :}
         at FILE-DP @ - 7 and 0<> if E-COMP-STATE throw then
         at EXT-OF {: e:n :}
         at CELL +  e EXT-END > if E-COMP-STATE throw then
         dup 2 * 2 + PICKED-RESERVE
         entry over 2 * PICKED !  e over 2 * 1 + PICKED !
         1 e 8 EXT +!
         1 +
      else
         entry ENTRY-AT FILE-DP @ >= if E-COMP-STATE throw then
      then
   loop {: n:n :}
   0  EXTS-N @ 0 ?do  dup i 7 EXT !  i 8 EXT @ +  0 i 8 EXT !  loop drop
   n EXT-ENTRIES-RESERVE
   n 0 ?do
      i 2 * PICKED @  i 2 * 1 + PICKED @ {: entry:n e:n :}
      entry  e 7 EXT @  e 8 EXT @ +  EXT-ENTRIES !
      1 e 8 EXT +!
   loop ;


: CELL-DOWN ( n -- n ) CELL / cells ;

: CELL-UP ( n -- n ) CELL 1 - + CELL-DOWN ;

\ Run k of v: its `from` and `to`.
: RUN@ ( ^VEC:vector<n> n -- n n )
   {: v:^ k:n :}
   v k 2 * VEC:AT @  v k 2 * 1 + VEC:AT @ ;

: RUNS-N ( ^VEC:vector<n> -- n ) VEC:COUNT 2 / ;

\ The first run of v from the cursor on that ends past offset x; the cursor
\ moves there. Offsets asked within a pass ascend, so it only moves forward.
: RUN-PAST ( ^VEC:vector<n> ^n n -- n )
   {: v:^ cur:^n x:n :}
   begin
      cur @ v RUNS-N < if v cur @ RUN@ nip x <= else false then
   while 1 cur +! repeat
   cur @ ;

\ Whether the u bytes at address p hold a non-zero byte.
: NONZERO-BYTE? ( ^u8 n -- bool )
   {: p:^u8 u:n :}
   u 0 ?do p i + c@ 0<> if true unloop exit then loop
   false ;

\ Whether the u bytes at address at hold no non-zero byte, v's runs being offsets from address base; at ascends
\ across the calls that share cur.
: ZEROS? ( n n ^VEC:vector<n> ^n n -- bool )
   {: at:n u:n v:^ cur:^n base:n :}
   at base - {: lo:n :}
   lo u + {: hi:n :}
   v RUNS-N  v cur lo RUN-PAST ?do
      v i RUN@ {: from:n to:n :}
      from hi >= if true unloop exit then
      from lo max {: a:n :}
      base SPACE-ADDR a +  to hi min a -  NONZERO-BYTE?
      if false unloop exit then
   loop
   true ;

\ Zeroes extent e's address cells in the u bytes PIECES ends with, laid from address at.
: CLEAR-CELLS ( n n n -- )
   {: e:n at:n u:n :}
   PIECES BYTES@ BYTES$ {: buf:str :}
   buf STR:DATA buf STR:LEN + u - {: bytes:^ :}
   e 7 EXT @  e 8 EXT @ {: first:n k:n :}
   k 0 ?do  0  bytes  first i + EXT-ENTRIES @ ENTRY-AT at - +  LE:U64!  loop ;

\ The bytes extent e stores (DATA+): none when it is no string and holds no non-zero byte.
: STORED-LEN ( n n n -- n )
   {: e:n at:n u:n :}
   e 1 EXT @ 2 = if u exit then
   at u  TOUCHED RUNS@ TOUCHED-AT FILE-DP @  ZEROS? if 0 else u then ;

\ Extent e onto PIECES (DATA+), its span and the highest FILES entry its entries name into EXTS, and
\ its entries' references as the EXT-EDGES of its build-table entry to be, BUILT-EXTS-N plus e.
: EXTENT+ ( n -- )
   {: e:n :}
   PIECES BYTES@ BYTES$ STR:LEN {: from:n :}
   e 0 EXT @ {: at:n :}
   e EXT-END at - {: u:n :}
   e at u STORED-LEN {: stored:n :}
   e 1 EXT @ PIECES BYTES@ U64+  e 2 EXT @ PIECES BYTES@ U64+  e 3 EXT @ PIECES BYTES@ U64+  u PIECES BYTES@ U64+
   stored PIECES BYTES@ U64+
   at SPACE-ADDR  stored >str  PIECES BYTES@ VEC:APPEND
   stored 0<> if e at u CLEAR-CELLS then
   e 7 EXT @  e 8 EXT @ {: first:n k:n :}
   k PIECES BYTES@ U64+
   0 TOP-FILE !
   EDGES-N @ {: start:n :}
   k 0 ?do
      first i + EXT-ENTRIES @ {: entry:n :}
      entry ENTRY-AT at - PIECES BYTES@ U64+  entry ENTRY-KIND PIECES BYTES@ U64+  entry CELL-REF+
   loop
   BUILT-EXTS-N @ e +  start EXT-EDGES!
   from e 4 EXT !  PIECES BYTES@ BYTES$ STR:LEN from - e 5 EXT !  TOP-FILE @ e 6 EXT ! ;

\ DATA, STORES and FACTS, after CODE:
\   D                      the bytes the file's compile laid, FILE-END - FILE-DP
\   X                      the extents (EXTENTS!)
\   X starts               each extent's offset from FILE-DP, ascending, the first 0
\   per extent             kind, sum, count, length: the distance to the next start, the last's to D
\                          stored: 0 when the extent is no string and holds no non-zero byte, else length
\                          stored raw bytes, each address cell's 8 bytes written as 0
\                          K, then K cell entries: offset from the extent's start, kind (ENTRY-KIND),
\                          reference (CELL-REF+); in the order of the space's address-cell entries
\                          (GROUP-ENTRIES); a kind-2 extent's first 8 bytes are its string's length
\                          and its body follows
\   S, then S store entries   each cell below FILE-DP the compile stored into, other than a scratch
\                          cell, or gave an address-cell entry, ascending by address: its
\                          reference (tag 3, 6, 8 or 7 with a FILES entry, or 4), kind (ENTRY-KIND, 3 for
\                          none), bytes (the cell's value for kind 3, else 0), its value's
\                          reference (CELL-REF+ for kinds 0-2, else 5)
\   F, then F facts entries   each entry the file's compile held, in order (FACTS+): CHECK:HELD-RETIRED
\                          then the retired record's reference (ID-REF+) and how many of the
\                          part's own records the compile had made by then; CHECK:HELD-AMENDED, a
\                          record's reference and its text as a FIELD+; CHECK:HELD-LAID for a
\                          laid text or CHECK:HELD-UNDEFINE for an `undefine`, then the text as a
\                          FIELD+
\ An extent's span runs from its kind through its last cell entry; the starts lie outside every span,
\ so an extent that only moved keeps its span's bytes.
: DATA+ ( -- )
   GROUP-ENTRIES
   TOUCHED RUNS@ 0 VEC:RESIZE  0 TOUCHED-AT !
   FILE-DP @ SPACE-ADDR  FILE-END @ FILE-DP @ -  TOUCHED RUNS@ OS-MEMORY:TOUCHED+
   FILE-END @ FILE-DP @ - PIECES BYTES@ U64+
   EXTS-N @ PIECES BYTES@ U64+
   EXTS-N @ 0 ?do  i 0 EXT @ FILE-DP @ - PIECES BYTES@ U64+  loop
   EXTS-N @ 0 ?do  i EXTENT+  loop ;

\ ---- the stores ----------------------------------------------------------------
\ A header cell below the address-cell entries is found only by the mark xt! and ptr-cell! leave (MARKED+), others BELOW.

\ The compared cells, as [from, to) offsets from BASE: the header above its address-cell entries,
\ the open's data and every earlier file's data.
: BELOW ( -- n n ) RELOC:XTCELL-END  FILE-DP @ BASE@ - ;


: SPACE-BYTES ( n -- ^u8 ) SPACE-BASE swap + ;

\ The band's cell that marks the header cell at offset off: a routed store wrote the cell's
\ address there (MAP).
: MARK-AT ( n -- ^n )
   {: off:n :}
   SPACE-BASE ROUTED-BYTES - off + CELL-VIEW ;

\ The band's last cell: nonzero once a routed store marked a cell.
: ANY-MARK ( -- ^n ) SPACE-BASE CELL - CELL-VIEW ;

: CLEAR-MARKS ( -- )
   ANY-MARK @ 0= if exit then
   DATA-START CELL / 0 ?do 0 i cells MARK-AT ! loop  0 ANY-MARK ! ;


\ Appends the runs of the n bytes at the address touched now, each widened to
\ whole cells counted from the address and cut to the bytes' whole cells.
: CELL-RUNS+ ( ^u8 n ^VEC:vector<n> -- )
   {: at:^ len:n v:^ :}
   v VEC:COUNT {: k:n :}
   at len v OS-MEMORY:TOUCHED+
   len CELL-DOWN {: lim:n :}
   v VEC:COUNT k ?do
      v i VEC:AT @ CELL-DOWN {: a:n :}
      a  v i VEC:AT !
      v i 1 + VEC:AT @ CELL-UP lim min a max  v i 1 + VEC:AT !
   2 +loop ;

\ The offsets from BASE [from, to) widened to whole host pages; BASE is page aligned.
: PAGE-BOUNDS ( n n -- n n )
   OS-MEMORY:PAGE-SIZE {: from:n to:n p:n :}
   from p / p *  to p 1 - + p / p * ;

\ TOUCHED, emptied, then given the runs of the pages holding the space's
\ [from, to) written since the last take, as offsets from BASE; a take (true) forgets them.
: RANGE-RUNS ( n n bool -- ^VEC:vector<n> )
   {: from:n to:n take:bool :}
   from to PAGE-BOUNDS {: lo:n hi:n :}
   TOUCHED RUNS@ {: v:^ :}
   v 0 VEC:RESIZE
   lo SPACE-BYTES  hi lo -  v
   take if OS-MEMORY:TAKE-WRITTEN+ else OS-MEMORY:WRITTEN+ then
   v VEC:COUNT 0 ?do  lo v i VEC:AT +!  loop
   v ;

\ The pages holding [from, to) written since the last take into OLD-SPACE, whole: a take forgets whole pages.
: COPY-RANGE ( n n -- )
   true RANGE-RUNS {: v:^ :}
   v RUNS-N 0 ?do
      v i RUN@ {: a:n b:n :}
      a SPACE-BYTES  a OLD-SPACE  b a -  BYTE-COPY
   loop ;


\ What the file's compile may change below its own data that no mark shows, as it starts, and
\ no routed store's mark.
: COPY-BELOW ( -- )
   CLEAR-MARKS
   BELOW  2dup PAGE-BOUNDS nip OLD-SPACE-RESERVE  COPY-RANGE
   FIRST-REC @ 1 - {: first:n :}
   FILE-REC @ first - DREC * {: len:n :}
   OLD-RECS BYTES@ len VEC:RESIZE-N
   first XREF-REC BYTE-VIEW  OLD-RECS BYTES@ BYTES$ STR:DATA  len BYTE-COPY
   NSHADOW:PATCHES OLD-PATCHES !
   CELL-ENTRIES nip FILE-CELLS ! ;


\ Earlier record k's copy (COPY-BELOW) and its index.
: OLD-REC ( n -- ^u8 n )
   {: k:n :}
   OLD-RECS BYTES@ BYTES$ STR:DATA  k DREC * +  FIRST-REC @ 1 - k + ;

: OLD-RECS-N ( -- n ) OLD-RECS BYTES@ BYTES$ STR:LEN DREC / ;

: DIFF-RECS! ( -- )
   0 DIFF-RECS-N !
   OLD-RECS BYTES@ BYTES$ {: old:str :}
   old  FIRST-REC @ 1 - XREF-REC BYTE-VIEW old STR:LEN >str  STR:= if exit then
   OLD-RECS-N DIFF-RECS-RESERVE
   OLD-RECS-N 0 ?do
      i OLD-REC {: at:^ idx:n :}
      at DREC >str  idx XREF-REC BYTE-VIEW DREC >str  STR:= 0= if
         i DIFF-RECS-N @ DIFF-RECS !  1 DIFF-RECS-N +!
      then
   loop ;


\ True when the file's compile sealed the build's package record, given its copy: the flags
\ differ by DNAME-SEALED alone, which the record now holds.
: SEALED-NOW? ( ^u8 n -- bool )
   {: old:^ idx:n :}
   idx FIRST-REC @ < if false exit then
   idx PKG? 0= if false exit then
   old XREF-FLAGS-SLOT cells + CELL-VIEW @ {: was:n :}
   idx XREF-REC XREF-FLAGS {: now:n :}
   was now xor DNAME-SEALED =  now DNAME-SEALED and 0<>  and ;


\ True when a cell of the record differs from its copy, other than a late private wordlist (LATE?),
\ a seal (SEALED-NOW?) or a retirement (RETIRED).
: REC-CHANGED? ( ^u8 n -- bool )
   {: old:^ idx:n :}
   idx XREF-REC BYTE-VIEW {: rec:^ :}
   idx RETIRED-AT nip {: retired:bool :}
   DREC CELL / 0 ?do
      old i cells + CELL-VIEW @  rec i cells + CELL-VIEW @  <> if
         i XREF-LEN-SLOT =  idx LATE?  and
         i XREF-FLAGS-SLOT =  old idx SEALED-NOW?  and  or
         i XREF-WORDLIST-SLOT =  retired  and  or
         0= if true unloop exit then
      then
   loop
   false ;


\ E-STORE when the compile changed an earlier record or patched an earlier emission's does>
\ slot. The shadow changes no other part of an emission once it is published.
: CHECK-EARLIER ( -- )
   DIFF-RECS!
   DIFF-RECS-N @ 0 ?do i DIFF-RECS @ OLD-REC REC-CHANGED? if E-STORE throw then loop
   NSHADOW:PATCHES OLD-PATCHES @ ?do
      i NSHADOW:PATCHED@ FILE-EM @ < if E-STORE throw then
   loop ;


: STORED+ ( n -- )
   {: v:n :}
   STORED-N @ 1 + STORED-RESERVE
   v STORED-N @ STORED !  1 STORED-N +! ;

\ The running piece's store into the cell at v, recorded when the cell is header data; the
\ piece's BUILT entry is the next.
: HSTORE+ ( n -- )
   {: v:n :}
   v OPEN-DP @ < 0= if exit then
   HSTORES-N @ 1 + {: n:n :}
   n HSTORE-AT-RESERVE  n HSTORE-ENTRY-RESERVE
   v BASE@ - HSTORES-N @ HSTORE-AT !
   BUILT-N HSTORES-N @ HSTORE-ENTRY !
   n HSTORES-N ! ;


\ The pair (holder entry held, the running piece's entry) onto STORERS unless it is the newest pair;
\ the piece's BUILT entry is the next.
: PAIR+ ( n -- )
   {: held:n :}
   STORERS-N @ {: n:n :}
   n 0 > if
      n 1 - 2 * STORERS @ held =  n 1 - 2 * 1 + STORERS @ BUILT-N =  and if exit then
   then
   n 1 + 2 * STORERS-RESERVE
   held n 2 * STORERS !  BUILT-N n 2 * 1 + STORERS !
   n 1 + STORERS-N ! ;

\ The running piece's store into the cell at v, as a STORERS pair. A store into the cell of no
\ BUILT entry's data, above the header data, is E-COMP-STATE.
: STORER+ ( n -- )
   {: v:n :}
   v OPEN-DP @ < if -1 else v DP-ENTRY 0= if E-COMP-STATE throw then then  PAIR+ ;

\ The running piece changed an earlier piece's or hb's record (facts, retirement, seal, late wordlist): a file spelling
\ its name depends on the piece whole (NAMES); STORERS pairs it with an earlier piece's record's entry, hb's having none.
: CHANGER+ ( n -- )
   {: idx:n :}
   idx FILE-REC @ >= if exit then
   true CHANGED-EARLIER !
   idx  -2 BUILT-N -  REC-NAME+
   idx REC-BUILT@ if PAIR+ else drop then ;


\ The space's address-cell entry of the cell at v, and true; false when it has none.
: ENTRY-OF ( n -- n bool )
   {: v:n :}
   CELL-ENTRIES {: entries:^ count:n :}
   count 0 ?do
      entries i cells + @ {: entry:n :}
      entry ENTRY-AT v = if entry true unloop exit then
   loop
   0 false ;


\ Whether the cell at v has a scratch entry: its value is one process's, and a link
\ writes it zero.
: SCRATCH-CELL? ( n -- bool ) ENTRY-OF if SCRATCH-ENTRY? else drop false then ;


\ The cell at offset o from BASE into STORED, other than a scratch cell.
: CELL-CHANGED ( n -- )
   BASE@ + dup SCRATCH-CELL? if drop else STORED+ then ;

\ Each cell of the n bytes at offset o that differs from the copy at the
\ address.
: DIFF-COPY ( n n ^u8 -- )
   {: o:n len:n old:^ :}
   o SPACE-BYTES {: now:^ :}
   len CELL / 0 ?do
      old i cells + CELL-VIEW @  now i cells + CELL-VIEW @  <> if
         o i cells + CELL-CHANGED
      then
   loop ;

\ Each cell of [from, to) on a page written since the file's compile started
\ that differs from its copy in OLD-SPACE, into STORED, other than a scratch cell.
: COMPARE-RANGE ( n n -- )
   {: from:n to:n :}
   from to false RANGE-RUNS {: v:^ :}
   v RUNS-N 0 ?do
      v i RUN@ {: a:n b:n :}
      a from max {: c:n :}
      b to min c -  {: len:n :}
      len 0 > if  c len c OLD-SPACE DIFF-COPY  then
   loop ;


\ A store's cell lies in an earlier file's data or the header data.
: HELD? ( n -- bool )
   {: v:n :}
   v DP-ENTRY nip  v OPEN-DP @ <  or ;


\ Drops repeats from the sorted list: a changed cell with a new entry is one store.
: DEDUPE ( -- )
   STORED-N @ {: n:n :}
   n 0= if exit then
   1  n 1 ?do
      i STORED @  over 1 - STORED @  <> if i STORED @ over STORED !  1 + then
   loop  STORED-N ! ;


\ The header cell at offset o, when a routed store marked it, into STORED; a mark other than the
\ cell's address is a store off a cell boundary: E-COMP-STATE.
: MARKED+ ( n -- )
   {: o:n :}
   o MARK-AT @ {: m:n :}
   m 0= if exit then
   BASE@ o + {: v:n :}
   m v <> if E-COMP-STATE throw then
   v STORED+ ;


\ STORED, ascending: each changed non-scratch cell BELOW, each header cell xt! or ptr-cell! stored (MARKED+) and each
\ new entry's cell below FILE-DP, aligned or E-COMP-STATE; E-STORE for a cell no earlier file or the header holds.
\ A mark at or above the target's DATA-START, a lower one than hb's, is E-HEAP-STORE.
: FIND-STORES ( -- )
   0 STORED-N !
   BELOW COMPARE-RANGE
   LAYOUT-START CELL / {: heap:n :}
   ANY-MARK @ 0<> if
      heap 0 ?do i cells MARKED+ loop
      DATA-START CELL / heap ?do
         i cells MARK-AT @ 0<> if E-HEAP-STORE throw then
      loop
   then
   CELL-ENTRIES {: entries:^ count:n :}
   count FILE-CELLS @ ?do
      entries i cells + @ ENTRY-AT {: at:n :}
      at FILE-DP @ < if
         at BASE@ - 7 and 0<> if E-COMP-STATE throw then
         at STORED+
      then
   loop
   STORED-N @ {: n:n :}
   n 0 > if 0 STORED n [: < ;] SORT:SORT! then
   DEDUPE
   STORED-N @ 0 ?do i STORED @ HELD? 0= if E-STORE throw then loop ;


\ STORES, after DATA's extents (DATA+).
: STORES+ ( -- )
   STORED-N @ PIECES BYTES@ U64+
   STORED-N @ 0 ?do
      i STORED @ {: v:n :}
      HOLDS-HEADER @ {: held:bool :}  EDGES-N @ {: edges:n :}
      v DATA-REF+ drop
      held HOLDS-HEADER !  edges EDGES-N !        \ the store's cell is no address or edge the piece holds
      v ENTRY-OF {: entry:n hit:bool :}
      hit if
         entry ENTRY-KIND PIECES BYTES@ U64+  0 PIECES BYTES@ U64+  entry CELL-REF+
      else
         3 PIECES BYTES@ U64+  v BASE@ - SPACE-AT @ PIECES BYTES@ U64+  5 PIECES BYTES@ U64+
      then
   loop ;


\ ---- the facts texts ------------------------------------------------------------
\ LAST-HELD from the entries the file's compile held; E-STORE for one naming a record no file
\ made.
: LAST-HELD! ( -- )
   ndict@ FILE-REC @ - {: recs:n :}
   recs 0 > if recs LAST-HELD-RESERVE then
   recs 0 ?do -1 i LAST-HELD ! loop
   HELD-FACTS FILE-HELD @ ?do
      i HELD-FACT@ {: ix:n a:str :}
      ix ndict@ >= if E-STORE throw then
      ix FILE-REC @ >= if  i  ix FILE-REC @ - LAST-HELD !  then
   loop ;


EXPORT CHECK:HELD-AMENDED

\ Every laid text is kept, every text for an earlier file's record, and a record's last text: an
\ earlier one is never read. An amended record's entry is not: the text written again for it is.
: KEPT? ( n -- bool )
   {: k:n :}
   k HELD-FACT@ {: ix:n a:str :}
   ix HELD-AMENDED = if false exit then
   ix FILE-REC @ < if true exit then
   ix FILE-REC @ - LAST-HELD @  k = ;


\ A facts entry: a retirement's kind, record (NAMED-BY! marks the running piece's word) and count of
\ the piece's records made before it; a record's text, own or earlier, by reference; a kind's text.
: FACT+ ( n -- )
   {: k:n :}
   k HELD-FACT@ {: ix:n a:str :}
   ix HELD-RETIRED = if
      k HELD-RETIRED@ nip {: r:n made:n :}
      r FILE-REC @ < if true CHANGED-EARLIER ! then
      ix PIECES BYTES@ U64+  r ID-REF+  made FILE-REC @ - PIECES BYTES@ U64+  r NAMED-RETIRED NAMED-BY!  exit
   then
   ix 0 >= if
      ix FILE-REC @ < if true CHANGED-EARLIER ! then
      HELD-AMENDED PIECES BYTES@ U64+  ix ID-REF+  a PIECES BYTES@ FIELD+  exit
   then
   ix PIECES BYTES@ U64+  a PIECES BYTES@ FIELD+ ;


\ FACT+, then for a text of the piece's own record its span into WORD-SPANS.
: WORD-FACT+ ( n -- )
   {: k:n :}
   k HELD-FACT@ {: ix:n a:str :}
   ix FILE-REC @ < if k FACT+ exit then
   ix FILE-REC @ - {: w:n :}
   PIECES BYTES@ BYTES$ STR:LEN {: at:n :}
   k FACT+
   at  w 3 WORD-SPAN !
   PIECES BYTES@ BYTES$ STR:LEN at -  w 4 WORD-SPAN ! ;


\ FACTS, after STORES, in held order. Each text is copied before anything writes facts,
\ which can overwrite it (CHECK:HELD-FACT@).
: FACTS+ ( -- )
   LAST-HELD!
   0  HELD-FACTS FILE-HELD @ ?do i KEPT? if 1 + then loop  PIECES BYTES@ U64+
   HELD-FACTS FILE-HELD @ ?do  i KEPT? if i WORD-FACT+ then  loop ;


: SEALED-N ( -- n ) 0  DIFF-RECS-N @ 0 ?do i DIFF-RECS @ OLD-REC SEALED-NOW? if 1 + then loop ;

\ A KIND-SEALED entry for the earlier record when the file's compile sealed it.
: SEAL+ ( ^u8 n -- )
   {: old:^ idx:n :}
   old idx SEALED-NOW? 0= if exit then
   KIND-SEALED PIECES BYTES@ U64+  idx ID-REF+  idx CHANGER+ ;


\ An event of the loader's log an ACTS entry carries: a require the registry already held, or a
\ provide.
: ACT? ( n -- bool )
   {: ev:n :}
   ev SOURCE-EVENT:REQUIRE?  ev SOURCE-EVENT:STATE@ SOURCE-EVENT:STATE-KNOWN =  and
   ev SOURCE-EVENT:KIND@ SOURCE-EVENT:KIND-PROVIDED =  or ;

\ ACTS from the loader's log (include.f EVENT-RECORD); req >= 0 leaves out the newest event, the ending request's own.
\ Any other event is a load the source caught before the build's runner ran it, which a link cannot repeat: UNLINKABLE.
: ACTS+ ( n -- )
   {: req:n :}
   SOURCE-EVENT:COUNT  req 0 >= if 1 - then {: end:n :}
   0  end FILE-EVENT @ ?do i ACT? if 1 + then loop  PIECES BYTES@ U64+
   end FILE-EVENT @ ?do
      i ACT? if
         i SOURCE-EVENT:KIND@ PIECES BYTES@ U64+  i EVENT-SPELLED@ PIECES BYTES@ FIELD+  i SOURCE-EVENT:CURRENT@ PIECES BYTES@ FIELD+
      else
         true UNLINKABLE !
      then
   loop ;


\ A linked file's top level never runs, so what a piece stores in scratch ends with it: every
\ scratch cell in file data, [OPEN-DP, DP), reads zero after each piece. A cell already zero is
\ not written: the write would mark its page written, and the next COPY-BELOW would copy it.
: RESET-SCRATCH ( -- )
   CELL-ENTRIES {: entries:^ count:n :}
   count 0 ?do
      entries i cells + @ {: entry:n :}
      entry SCRATCH-ENTRY? if
         entry ENTRY-AT OPEN-DP @ >= if
            entry ENTRY-OFF SPACE-AT {: at:^ :}
            at @ 0<> if  0 at !  then
         then
      then
   loop ;


\ Record r's buffer onto BUFFER-RECS when r is a DYNAMIC-BUFFER word's.
: BUFFER-REC+ ( n -- )
   {: r:n :}
   r XREF-REC XREF-FLAGS DNAME-BUFFER and 0= if exit then
   r OWNER-EM {: e:n :}
   e 0< if E-COMP-STATE throw then
   e EM-DATA {: at:n :}
   at 0< if E-COMP-STATE throw then
   r BUFFER-RECS BYTES@ U64+  at BUFFER-RECS BYTES@ U64+ ;

: BUFFER-RECS+ ( -- ) ndict@ FILE-REC @ ?do i BUFFER-REC+ loop ;

\ Record r is the running load's: its running piece made r, or an earlier piece of it, whose BUILT entry has its key.
: OWN-REC? ( n -- bool )
   {: r:n :}
   r FILE-REC @ >= if true exit then
   r REC-BUILT@ 0= if drop false exit then
   BUILT-AT KEY-BYTES >str  FILE-KEY KEY-BYTES >str  STR:= ;

\ Record r's buffer is reserved as the piece ends at request req (PIECE+): at r's declaration when the piece made r,
\ else at the request or the file. Only the file that made r is sure to reach its -RELEASE, which may be private.
: REJECT-RESERVED ( n n -- )
   {: r:n req:n :}
   r XREF-REC XREF-NAME$ {: name:str :}
   req 0 >= {: nest:bool :}
   r DECL$ STR:LEN 0<> {: made:bool :}
   r OWN-REC? {: own:bool :}
   s" LINKER:E-BUFFER-RESERVED" REJECTION:OPEN
   nest if s" the file loads another file with DYNAMIC-BUFFER `" else s" the file ends with DYNAMIC-BUFFER `" then
   REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` reserved; a build keeps it empty while values stored beside it are kept" REJECTION:EMIT-STR
   made 0=  nest and if
      SOURCE-EVENT:COUNT 1 - EVENT-TOK@ {: a:n u:n :}
      NULL-PTR BYTE-VIEW a + u >str REJECTION:AT  s" the file loads another file here with it reserved" REJECTION:EMIT-STR
   else
      r s" this buffer is still reserved" DECL-AT
   then
   REJECTION:HELP
   own if
      s" release it with `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
      nest if s" -RELEASE` before that load, or fill it in MAIN" else s" -RELEASE` before the file ends, or fill it in MAIN" then
   else
      s" run the words that fill `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR  s" ` from MAIN, not while files load"
   then
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Each buffer of BUFFER-RECS in the space left reserved as the piece ends at request req, before RESET-SCRATCH
\ zeroes its head while values stored beside it are kept.
: RESERVED-CK ( n -- )
   {: req:n :}
   BUFFER-RECS BYTES@ BYTES$ {: b:str :}
   b STR:LEN 16 / 0 ?do
      b STR:DATA i 16 * + {: p:^ :}
      p LE:U64@  p 8 + LE:U64@ {: r:n at:n :}
      at OPEN-DP @ >=  at DP-CELL HOST@ <  and if
         at BASE@ - SPACE-AT @ 0<> if r req REJECT-RESERVED then
      then
   loop ;


\ Records by index: each late private wordlist before the first record marked above its id, so ids mint in entry order,
\ and sealed packages last. req 0 ends a request's part, -1 the file. Scratch resets once EXTENTS! has read the datums.
: PIECE+ ( n -- )
   {: req:n :}
   false CHANGED-EARLIER !
   BUFFER-RECS+  req RESERVED-CK  IDENTIFY  EXTENTS!  RESET-SCRATCH
   LATE BYTES@ 0 VEC:RESIZE
   FILE-SHADOW @ SHADOW-AT !
   LATE-COLLECT
   ndict@ FILE-REC @ -  LATE-N +  SEALED-N +  PIECES BYTES@ U64+
   ndict@ FILE-REC @ - WORDS-N !
   WORDS-N @ SPAN-CELLS * WORD-SPANS-RESERVE
   WORDS-N @ 0 ?do  0 i 6 WORD-SPAN !  loop
   \ A copy word's call step names its callee by REC-AT (CODE-REF+), as CODE+'s call sites do.
   ENTRIES
   0  ndict@ FILE-REC @ ?do  i RECORD-MARK LATE-BELOW  i WORD-RECORD+  loop
   LATE-REST
   LATE-N 0 ?do i LATE-P CHANGER+ loop
   DIFF-RECS-N @ 0 ?do i DIFF-RECS @ OLD-REC SEAL+ loop
   CODE+  DATA+  EDGES-N @ {: start:n :}
   PIECES BYTES@ BYTES$ STR:LEN STORES-AT !  STORES+  BUILT-N start ENTRY-EDGES!
   PIECES BYTES@ BYTES$ STR:LEN FACTS-AT !  FACTS+
   PIECES BYTES@ BYTES$ STR:LEN ACTS-AT !  req ACTS+
   req PIECES BYTES@ U64+ ;

\ As the file's compile starts: no FILES, WORDS, EXTENTS, REQUESTS, RAN-RECS, TIMES or piece yet,
\ and a new serial.
: OBJECT-OPEN ( -- )
   REFS BYTES@ 0 VEC:RESIZE  WORD-ENTRIES BYTES@ 0 VEC:RESIZE  WORD-RECS BYTES@ 0 VEC:RESIZE  USED-EXTS BYTES@ 0 VEC:RESIZE  REQUESTS BYTES@ 0 VEC:RESIZE  PIECES BYTES@ 0 VEC:RESIZE
   RAN-RECS BYTES@ 0 VEC:RESIZE  TIMES BYTES@ 0 VEC:RESIZE  CALL-RECS BYTES@ 0 VEC:RESIZE
   1 SERIALS +!  SERIALS @ OBJECT-SERIAL !
   REQUIRES:ASKS PART-ASKS ! ;

\ OBJ-PATHS: FILE-KEY's path, then each REFS entry's, once each.
: PATHS-LAY ( -- )
   OBJ-PATHS BYTES@ 0 VEC:RESIZE
   FILE-KEY CANON$ OBJ-PATHS BYTES@ PATH-IN drop
   REFS BYTES@ BYTES$ {: refs:str :}
   refs STR:LEN FILES-ENTRY-BYTES / 0 ?do  refs STR:DATA i FILES-ENTRY-BYTES * + CANON$ OBJ-PATHS BYTES@ PATH-IN drop  loop ;

\ OBJECT's FILES entries at the offset, each key's first cell made its path's offset in OBJ-PATHS.
: KEYS-OUT ( n -- )
   {: files-at:n :}
   REFS BYTES@ BYTES$ {: refs:str :}
   refs STR:LEN FILES-ENTRY-BYTES / 0 ?do
      refs STR:DATA i FILES-ENTRY-BYTES * + CANON$ OBJ-PATHS BYTES@ PATH-IN
      OBJECT BYTES@ BYTES$ STR:DATA files-at + i FILES-ENTRY-BYTES * +  LE:U64!
   loop ;

\ CALLS from CALL-RECS, after the FILES entries the piece and NAMED+ take, so a call leaves their numbers alone.
: CALLS-LAY ( -- )
   CALLS BYTES@ 0 VEC:RESIZE
   CALL-RECS BYTES@ BYTES$ {: p:str :}
   p STR:LEN 16 / 0 ?do
      p STR:DATA i 16 * + {: at:^ :}
      at LE:U64@ ID-REF {: k:n sum:n count:n :}
      k CALLS BYTES@ U64+  sum CALLS BYTES@ U64+  count CALLS BYTES@ U64+
      at 8 + LE:U64@ CALLS BYTES@ U64+
   loop ;

\ Part FILE-PART's object with time t, built for PIECE-PLACE's facts and written only with a stamp and for hb's target;
\ INPUT laid out as STAMP-BYTES says; an UNLINKABLE part's stamp is 0 0 -1, so it never links and keeps its times.
: WRITE-OBJECT ( n -- )
   {: t:n :}
   \ FILES ends with the pieces the part's source names (NAMED+), then those a run word reaches
   \ (RAN-FILES+); WORDS lists the words the part refers to (ID-REF+), its source spells (NAMED+)
   \ and a run reaches; EXTENTS the earlier extents its data references name (ENTRY-DATA-REF+).
   NAMED+  RAN-FILES+  CALLS-LAY  PATHS-LAY
   REFS BYTES@ BYTES$ {: refs:str :}
   REQUESTS BYTES@ BYTES$ {: reqs:str :}
   SPELLS BYTES@ BYTES$ {: nm:str :}
   REACHED BYTES@ BYTES$ {: rch:str :}
   OBJ-PATHS BYTES@ BYTES$ {: pth:str :}
   CALLS BYTES@ BYTES$ {: cls:str :}
   WORD-ENTRIES BYTES@ BYTES$ {: wds:str :}
   USED-EXTS BYTES@ BYTES$ {: exts:str :}
   TIMES BYTES@ BYTES$ {: tms:str :}
   PIECES BYTES@ BYTES$ {: pieces:str :}
   UNLINKABLE @ if 0 else ENTRY-ROOT BYTES@ BYTES$ STR:LEN  EXIT-ROOT BYTES@ BYTES$ STR:LEN +  PART-READS BYTES@ BYTES$ STR:LEN + then
   STAMP-BYTES + 24 + {: inputu:n :}
   HEADER-BYTES inputu + {: files-at:n :}
   files-at refs STR:LEN + {: reqs-at:n :}
   reqs-at reqs STR:LEN + {: names-at:n :}
   names-at nm STR:LEN + {: reached-at:n :}
   reached-at rch STR:LEN + {: paths-at:n :}
   paths-at pth STR:LEN + {: calls-at:n :}
   calls-at cls STR:LEN + {: words-at:n :}
   words-at wds STR:LEN + {: exts-at:n :}
   exts-at exts STR:LEN + {: times-at:n :}
   times-at tms STR:LEN + {: pieces-at:n :}
   OBJECT BYTES@ 0 VEC:RESIZE
   s" HABUFOBJ" OBJECT BYTES@ VEC:APPEND  4 0 ?do 0 OBJECT BYTES@ U64+ loop
   0 OBJECT BYTES@ U64+  FILE-KEY 8 + LE:U64@ OBJECT BYTES@ U64+
   FILE-PART @ OBJECT BYTES@ U64+  t OBJECT BYTES@ U64+  FILE-OFF @ OBJECT BYTES@ U64+
   HEADER-BYTES OBJECT BYTES@ U64+  inputu OBJECT BYTES@ U64+
   refs STR:LEN 0<> if files-at else 0 then OBJECT BYTES@ U64+  refs STR:LEN OBJECT BYTES@ U64+
   reqs STR:LEN 0<> if reqs-at else 0 then OBJECT BYTES@ U64+  reqs STR:LEN OBJECT BYTES@ U64+
   nm STR:LEN 0<> if names-at else 0 then OBJECT BYTES@ U64+  nm STR:LEN OBJECT BYTES@ U64+
   rch STR:LEN 0<> if reached-at else 0 then OBJECT BYTES@ U64+  rch STR:LEN OBJECT BYTES@ U64+
   paths-at OBJECT BYTES@ U64+  pth STR:LEN OBJECT BYTES@ U64+
   cls STR:LEN 0<> if calls-at else 0 then OBJECT BYTES@ U64+  cls STR:LEN OBJECT BYTES@ U64+
   wds STR:LEN 0<> if words-at else 0 then OBJECT BYTES@ U64+  wds STR:LEN OBJECT BYTES@ U64+
   exts STR:LEN 0<> if exts-at else 0 then OBJECT BYTES@ U64+  exts STR:LEN OBJECT BYTES@ U64+
   times-at OBJECT BYTES@ U64+  tms STR:LEN OBJECT BYTES@ U64+
   pieces-at OBJECT BYTES@ U64+  pieces STR:LEN OBJECT BYTES@ U64+
   UNLINKABLE @ if
      0 OBJECT BYTES@ U64+  0 OBJECT BYTES@ U64+  -1 OBJECT BYTES@ U64+
      0 OBJECT BYTES@ U64+  0 OBJECT BYTES@ U64+  0 OBJECT BYTES@ U64+
   else
      INPUT-STAMP STAMP-BYTES >str OBJECT BYTES@ VEC:APPEND
      ENTRY-ROOT BYTES@ BYTES$ OBJECT BYTES@ FIELD+  EXIT-ROOT BYTES@ BYTES$ OBJECT BYTES@ FIELD+  PART-READS BYTES@ BYTES$ OBJECT BYTES@ FIELD+
   then
   refs OBJECT BYTES@ VEC:APPEND
   reqs OBJECT BYTES@ VEC:APPEND
   nm OBJECT BYTES@ VEC:APPEND
   rch OBJECT BYTES@ VEC:APPEND
   pth OBJECT BYTES@ VEC:APPEND
   cls OBJECT BYTES@ VEC:APPEND
   wds OBJECT BYTES@ VEC:APPEND
   exts OBJECT BYTES@ VEC:APPEND
   tms OBJECT BYTES@ VEC:APPEND
   pieces OBJECT BYTES@ VEC:APPEND
   OBJ-TAKE drop                       \ PIECE-PLACE reads the object with no RD-OPEN first
   files-at KEYS-OUT
   pieces-at STORES-AT +!  pieces-at FACTS-AT +!  pieces-at ACTS-AT +!
   reqs-at REQS-AT !  reqs STR:LEN 0<> if 1 else 0 then REQS-N !
   STAMPED? 0= if exit then
   OBJECT BYTES@ BYTES$ SEAL
   \ The object appears when the build ends; a crash before then leaves the old one or none, as this build found.
   OBJECT$ {: obj:str :}
   obj OBJECT-DIR
   obj OBJECT BYTES@ BYTES$ BUILD-OUT:STAGE$ OBJ-GROUP BYTES@ FS:STAGE-CACHED ;

\ The running part's extents (EXTS) into the build table as BUILT entry BUILT-N's, each also into
\ PLACES under -3; lengths and times come from EXTS, since FILE-END by now may lie past laid texts.
: BUILT-EXTS+ ( -- )
   EXTS-N @ {: n:n :}
   BUILT-N {: entry:n :}
   BUILT-EXTS-N @ {: first:n :}
   n PLACES-ROOM
   first n + BUILT-EXT-CELLS * BUILT-EXTS-RESERVE
   n 0 ?do
      first i + {: b:n :}
      i 1 EXT @  i 2 EXT @  i 3 EXT @ {: kind:n sum:n count:n :}
      entry b 0 BUILT-EXT !  kind b 1 BUILT-EXT !  sum b 2 BUILT-EXT !  count b 3 BUILT-EXT !
      i 0 EXT @ b 4 BUILT-EXT !  i 9 EXT @ b 5 BUILT-EXT !  i 10 EXT @ b 6 BUILT-EXT !
      -3 entry kind sum count b PLACE!
   loop
   n BUILT-EXTS-N +!
   entry 1 + 2 * ENTRY-EXTS-RESERVE
   first entry 2 * ENTRY-EXTS !  n entry 2 * 1 + ENTRY-EXTS ! ;

\ The FACTS entry at the offset in OBJECT (SKIP-FACTS): the next entry's offset, and the offset of its
\ text's length cell, -1 for a retirement, which has no text.
: FACT-ENTRY ( n -- n n )
   {: at:n :}
   at OBJ-PTR LE:U64@ {: ix:n :}
   ix HELD-RETIRED = if  at 40 +  -1 exit  then
   ix HELD-AMENDED = if at 32 + else at 8 + then {: text:n :}
   text 8 +  text OBJ-PTR LE:U64@ +  text ;

\ The BUILT entry's build-table entry for the text laid at start, FACTS entry count's, with no time and
\ no references, put into PLACES under -3; TEXT-EXTS+ sets its length.
: TEXT-EXT+ ( n n n -- )
   {: count:n start:n entry:n :}
   BUILT-EXTS-N @ {: b:n :}
   b 1 + BUILT-EXT-CELLS * BUILT-EXTS-RESERVE
   b 1 + 2 * EXT-EDGES-RESERVE  0 b 2 * EXT-EDGES !  0 b 2 * 1 + EXT-EDGES !
   1 PLACES-ROOM
   entry b 0 BUILT-EXT !  2 b 1 BUILT-EXT !  0 b 2 BUILT-EXT !  count b 3 BUILT-EXT !
   start b 4 BUILT-EXT !  0 b 5 BUILT-EXT !  0 b 6 BUILT-EXT !
   -3 entry 2 0 count b PLACE!
   1 BUILT-EXTS-N +! ;

\ After BUILT-EXTS+, each text the part laid past its D bytes (in FACTS entry order, as LINK-FACTS lays them) for BUILT-N:
\ one whose length cell lies past the last added and below FILE-END; a lower one is an earlier entry's or part's.
: TEXT-EXTS+ ( -- )
   EXTS-N @ 0= if FILE-DP @ else EXTS-N @ 1 - EXT-END then {: dend:n :}
   FILE-END @ {: end:n :}
   dend end = if exit then
   BUILT-N {: entry:n :}
   BUILT-EXTS-N @ {: first:n :}
   0 OBJ-PTR {: obj:^ :}
   FACTS-AT @ 8 +  dend 1 -
   obj FACTS-AT @ + LE:U64@ 0 ?do
      {: at:n last:n :}
      at FACT-ENTRY {: next:n text:n :}
      text 0< if next last else
         obj text 8 + +  obj text + LE:U64@ >str  INTERN:FIND 8 - {: cell:n :}
         cell last >  cell end <  and if
            i cell entry TEXT-EXT+  next cell
         else next last then
      then
   loop 2drop
   BUILT-EXTS-N @ {: stop:n :}
   stop first ?do
      i 1 + stop < if i 1 + 4 BUILT-EXT @ else end then  i 4 BUILT-EXT @ -  i 5 BUILT-EXT !
   loop
   entry 2 * 1 + ENTRY-EXTS @  stop first - +  entry 2 * 1 + ENTRY-EXTS ! ;

\ Part FILE-PART's BUILT entry with time t and stores time st, its extents and laid texts in the build table
\ (BUILT-EXTS+, TEXT-EXTS+); NAMES takes its records and REC-BUILT gives each its entry, entries rising.
: BUILT+ ( n n -- )
   {: t:n st:n :}
   BUILT-EXTS+  TEXT-EXTS+
   ndict@ REC-BUILT-RESERVE
   FILE-REC @ REC-BUILT-N @ ?do  0 i REC-BUILT !  loop
   ndict@ FILE-REC @ ?do  BUILT-N 1 + i REC-BUILT !  loop
   ndict@ REC-BUILT-N !
   IDENTIFY
   ndict@ BUILT-N INDEX-RECS
   BUILT-N 1 + BUILT-PATHS-RESERVE  KEY-PATH BUILT-N BUILT-PATHS !
   FILE-KEY KEY-BYTES >str BUILT BYTES@ VEC:APPEND
   FILE-PART @ BUILT BYTES@ U64+  t BUILT BYTES@ U64+
   FILE-REC @ BUILT BYTES@ U64+  ndict@ BUILT BYTES@ U64+
   FILE-EM @ BUILT BYTES@ U64+  NSHADOW:EMISSIONS BUILT BYTES@ U64+
   FILE-DP @ BUILT BYTES@ U64+  FILE-END @ BUILT BYTES@ U64+
   HOLDS-HEADER @ if 1 else 0 then BUILT BYTES@ U64+  st BUILT BYTES@ U64+ ;

\ ---- reading an object ---------------------------------------------------------
\ PART-FRESH? checks the part's object in OBJECT; these, ENTRY-OFFS, EM-OFFS and FILES-BUILT hold once it answers true.
variable ENTRIES-N                    \ the object's entries
variable RECS-N                       \ its records: entries neither KIND-PRIVATE nor KIND-SEALED
variable DATA-AT                      \ the offset in OBJECT of DATA's D
variable EXTS-AT                      \ of its X
variable PIECE-AT                     \ the offset in OBJECT of the part's piece (HEADER-CK)
variable FILES-N                      \ its FILES entries; only the check reads it

\ The reader over OBJECT at RD-AT, and a stale finding that sticks until RD-OPEN.
ENUM reading good bad ;ENUM
TYPED-VARIABLE READER reading
variable RD-AT

: BAD ( -- ) construct reading bad READER ! ;


: GOOD? ( -- bool )
   READER @
   MATCH reading
      good OF true ENDOF
      bad OF false ENDOF
   ;MATCH ;


: RD-OPEN ( n -- )
   RD-AT !
   construct reading good READER !
   OBJ-TAKE drop ;

: RD-SKIP ( n -- ) RD-AT +! ;


\ The next 8 bytes, low byte first.
: RD-U64 ( -- n )
   RD-AT @ OBJ-PTR LE:U64@
   8 RD-SKIP ;


: RD-EQ ( n -- ) RD-U64 <> if BAD then ;


\ Bad unless the next bytes, as many as the span holds, equal the span's.
: RD-SAME ( str -- )
   {: s:str :}
   RD-AT @ OBJ-PTR s STR:LEN >str  s  STR:= 0= if BAD then
   s STR:LEN RD-SKIP ;


: OBJ@ ( n -- n ) OBJ-PTR LE:U64@ ;
: PRIOR@ ( n -- n ) PRIOR BYTES@ BYTES$ STR:DATA swap + LE:U64@ ;


\ FILES-BUILT' value for a FILES entry no BUILT entry holds.
-2 constant ENTRY-ABSENT

\ FILES entry k's BUILT entry's number at the byte offset (BUILT's layout).
: BUILT@ ( n n -- n )
   {: k:n off:n :}
   k FILES-BUILT @ BUILT-AT off + LE:U64@ ;


\ FILES entry k, from 1, in OBJECT.
: FILES-ENTRY ( n -- ^u8 )
   {: k:n :}
   PAIRS-AT 16 + OBJ@  k 1 - FILES-ENTRY-BYTES * +  OBJ-PTR ;


\ This object's emission e's function j's offset, j below F; the offsets follow F.
: OWN-FUN-AT ( n n -- n )
   {: e:n j:n :}
   e EM-OFFS @ {: at:n :}
   at 16 + at OBJ@ +  j 8 * + OBJ@ ;


\ A reference: its tag and four fields, 0 for absent ones (CODE+ states them).
: RD-REF ( -- n n n n n )
   RD-U64 {: tag:n :}
   tag 0 = if tag RD-U64 RD-U64 RD-U64 0 exit then
   tag 1 = if tag RD-U64 0 0 0 exit then
   tag 2 =  tag TAG>KIND 0<>  or if tag RD-U64 RD-U64 RD-U64 RD-U64 exit then
   tag 7 = if tag RD-U64 RD-U64 0 0 exit then
   tag 4 = if tag RD-U64 0 0 0 exit then
   tag 0 0 0 0 ;


: SKIP-REF ( -- ) RD-REF 2drop 2drop drop ;


\ Whether the FILES entry names the BUILT entry: its key and piece number, and its time 0 (REF-FILE) or
\ the BUILT entry's.
: ENTRY-FITS? ( ^u8 ^u8 -- bool )
   {: f:^ b:^ :}
   f KEY-BYTES 8 + >str  b KEY-BYTES 8 + >str  STR:= 0= if false exit then
   f BUILT-TIME + LE:U64@ {: t:n :}
   t 0=  t  b BUILT-TIME + LE:U64@  =  or ;


\ The BUILT entry the FILES entry names (ENTRY-FITS?), and true; false when none.
: BUILT-MATCH ( ^u8 -- n bool )
   {: at:^ :}
   BUILT-N 0 ?do
      at i BUILT-AT ENTRY-FITS? if i true unloop exit then
   loop
   0 false ;


\ FILES-BUILT from 1 for OBJECT's FILES entries: each its BUILT entry, else ENTRY-ABSENT.
: MAP-FILES ( -- )
   FILES-N @ 0 ?do
      i 1 + FILES-ENTRY {: at:^ :}
      at BUILT-MATCH if
         i 1 + FILES-BUILT !
      else
         drop  ENTRY-ABSENT i 1 + FILES-BUILT !
      then
   loop ;


\ FILES' entries, u bytes, mapped (MAP-FILES); HEADER-CK requires every entry built (BUILT-CK).
: FILES-CK ( n -- )
   {: u:n :}
   0 FILES-N !
   GOOD? 0= if exit then
   u FILES-ENTRY-BYTES / {: n:n :}
   u RD-SKIP
   GOOD? 0= if exit then
   n FILES-N !
   n 1 + FILES-BUILT-RESERVE
   MAP-FILES ;


: BUILT-CK ( -- )
   FILES-N @ 0 ?do i 1 + FILES-BUILT @ ENTRY-ABSENT = if BAD unloop exit then loop ;


\ After FILES-CK: bad when the source or a text its compile spelled names a record of the build's body, or names a piece whole
\ (NAMES-CK) that no whole FILES entry, one with the BUILT entry's time, lists.
: NAMED-CK ( -- )
   GOOD? 0= if exit then
   BODY-HIT @ if BAD exit then
   FILES-N @ 0 ?do
      i 1 + FILES-BUILT @ {: entry:n :}
      i 1 + FILES-ENTRY BUILT-TIME + LE:U64@  entry BUILT-AT BUILT-TIME + LE:U64@  =
      entry HITS @ 0<>  and if 2 entry HITS ! then
   loop
   BUILT-N 0 ?do i HITS @ 1 = if BAD then loop ;


\ REACHED's u bytes, (FILES entry, stores time) pairs then -1 (RAN-FILES+), marked in WALKED as it marks: bad unless entries
\ rise in build order, a stores time is 0 or its BUILT entry's, and each storer into listed or header data has one not 0.
: REACHED-CK ( n -- )
   {: u:n :}
   GOOD? 0= if exit then
   u 0= if exit then
   BUILT-N 1 + WALKED-RESERVE  BUILT-N 0 ?do 0 i WALKED ! loop
   -1  u 16 / 0 ?do
      {: last:n :}
      RD-U64 RD-U64 {: k:n st:n :}
      k FILES-BUILT @ {: entry:n :}
      entry last <= if BAD unloop exit then
      st 0<>  st  entry BUILT-AT BUILT-STORES + LE:U64@  <>  and if BAD unloop exit then
      st 0<> if 3 else 1 then  entry WALKED !  entry
   loop
   drop
   u 16 mod 8 = {: header:bool :}
   header if 8 RD-SKIP then
   STORERS-N @ 0 ?do
      i 2 * STORERS @ {: held:n :}
      held -1 = if header else held WALKED @ 0<> then if
         i 2 * 1 + STORERS @ WALKED @ 2 and 0= if BAD then
      then
   loop ;


\ Skips a name: its length, then its bytes.
: SKIP-NAME ( -- ) RD-U64 RD-SKIP ;

\ A name: its length, then its bytes, which stay in OBJECT.
: RD-NAME ( -- str )
   RD-U64 {: u:n :}
   RD-AT @ OBJ-PTR {: a:^ :}
   u RD-SKIP
   a u >str ;


\ REQUESTS, u bytes from RD-AT (WRITE-OBJECT): no entry, or one, the request that ends the part:
\ its kind, resume offset, spelled and loaded paths. REQS-N counts it.
: REQUESTS-CK ( n -- )
   {: u:n :}
   0 REQS-N !
   GOOD?  u 0 >  and if
      16 RD-SKIP  SKIP-NAME  SKIP-NAME     \ the kind and the resume offset, then the paths
      1 REQS-N !
   then ;


\ NAMES' u bytes (SPELLS) run as PART-NAMES ran them: HIT each sum, OPENED+ the sum after a 0; for a source INPUT-STAMP
\ stamps, HITS, HIT-STAMPS and HIT-N end as a scan's.
: NAMES-CK ( n -- )
   {: u:n :}
   GOOD? 0= if exit then
   0 OPENED-N !
   RD-AT @ u + {: end:n :}
   begin GOOD?  RD-AT @ end <  and while
      RD-U64 {: sum:n :}
      sum 0<> if sum HIT else RD-U64 OPENED+ then
   repeat ;


\ The REQUESTS entry's offset in OBJECT: the kind, the resume offset (NEST), then the two paths.
: REQ-AT ( -- n ) REQS-AT @ ;

\ The REQUESTS entry's kind and the offsets of its spelled and loaded paths.
: REQ-FIELDS ( -- n n n )
   REQ-AT {: at:n :}
   at 16 + {: spelled:n :}
   spelled 8 + spelled OBJ@ + {: loaded:n :}
   at OBJ@  spelled  loaded ;

\ The REQUESTS entry's resume offset: where the requester's source goes on after the request.
: REQ-RESUME ( -- n ) REQ-AT 8 + OBJ@ ;


\ The FIELD+ at the offset in OBJECT.
: FIELD$ ( n -- str )
   {: at:n :}
   at 8 + OBJ-PTR  at OBJ@ >str ;


\ The part's time in OBJECT: the header's.
: PIECE-TIME ( -- n ) KEY-AT KEY-BYTES + 8 + OBJ@ ;

\ The offset in OBJECT of TIMES' word count, once HEADER-CK passed.
: TIMES-AT ( -- n ) TIMES-FIELD OBJ@ ;

\ The offset in OBJECT of TIMES' entry for extent e, after the word entries and the extent count.
: TIMES-EXT ( n -- n )
   {: e:n :}
   TIMES-AT {: at:n :}
   at 8 +  at OBJ@ WORD-BYTES * +  8 +  e EXT-BYTES * + ;


\ The offset in OBJECT of TIMES' stores entry (STORES-TIMES+), after the extent entries.
: TIMES-STORES ( -- n )
   TIMES-AT {: at:n :}
   at 8 +  at OBJ@ WORD-BYTES * +  OBJ@ TIMES-EXT ;

\ The part's stores time in OBJECT: its TIMES stores entry's, or its time (PIECE-TIME) for a changer's 0.
: PIECE-STORES-TIME ( -- n )
   TIMES-STORES OBJ@ {: st:n :}
   st 0= if PIECE-TIME exit then
   st ;


\ Places the part's records (TIMES order, key -2, a new OWN-SERIAL) and extents (EXTS, laid from FILE-DP).
: OWN-IDS! ( -- )
   TIMES-AT {: at:n :}
   1 OWN-SERIAL +!
   at OBJ@ {: n:n :}
   at 8 +  n WORD-BYTES * +  OBJ@ {: x:n :}
   n x + PLACES-ROOM
   n 0 ?do
      at 8 +  i WORD-BYTES * + {: w:n :}
      w 9 8 * + OBJ@  w 10 8 * + OBJ@ {: sum:n count:n :}
      -2 OWN-SERIAL @ 0 sum count i PLACE!
   loop
   x EXT-CELLS * EXTS-RESERVE
   x EXTS-N !
   FILE-DP @  x 0 ?do
      {: start:n :}
      i TIMES-EXT {: r:n :}
      r 24 + OBJ@  r 32 + OBJ@  r 40 + OBJ@ {: kind:n sum:n count:n :}
      PIECE-AT @  r 8 + OBJ@ +  24 + OBJ@ {: u:n :}
      start i 0 EXT !  kind i 1 EXT !  sum i 2 EXT !  count i 3 EXT !  u i 9 EXT !
      r OBJ@ i 10 EXT !
      -2 OWN-SERIAL @ kind sum count i PLACE!
      start u +
   loop drop ;


\ A WORDS entry's built record: found listed when the running scan hit it (HIT-STAMPS).
: FOUND-LISTED ( n -- )
   {: r:n :}
   r 1 + HIT-STAMPS-RESERVE
   r HIT-STAMPS @ HIT-STAMP @ <> if exit then
   HIT-STAMP @ 1 + r HIT-STAMPS !  -1 HIT-N +! ;

\ WORDS' u bytes (WORD-ENTRY+): bad when an entry names no record of its sum and count at its time (PLACE), or a
\ spelled record no entry lists (NAMES-CK).
: WORDS-CK ( n -- )
   {: u:n :}
   GOOD? 0= if exit then
   u WORD-ENTRY-BYTES / 0 ?do
      RD-U64 RD-U64 RD-U64 RD-U64 {: k:n sum:n count:n t:n :}
      k FILES-ENTRY sum count PLACE {: r:n :}
      r 0< if BAD unloop exit then
      r REC-TIME  t <> if BAD unloop exit then
      r FOUND-LISTED
   loop
   HIT-N @ 0<> if BAD then ;


\ EXTENTS' u bytes (USED-EXT+): each an extent of a built part (ENTRY-EXT) with the time the entry records.
: EXTENTS-CK ( n -- )
   {: u:n :}
   GOOD? 0= if exit then
   u USED-EXT-BYTES / 0 ?do
      RD-U64 RD-U64 RD-U64 RD-U64 RD-U64 {: k:n kind:n sum:n count:n t:n :}
      k FILES-BUILT @ kind sum count ENTRY-EXT {: b:n :}
      b 0< if BAD unloop exit then
      b 6 BUILT-EXT @  t <> if BAD unloop exit then
   loop ;


\ The header (FILE-OFF), INPUT (INPUT-STAMP, two roots, the reads skipped) and each section before PIECES as
\ WRITE-OBJECT lays it, by its -CK word; PATHS is skipped as KEYS-IN read it, CALLS for CALLS-HOLD?. Leaves PIECE-AT at PIECES' offset.
: HEADER-CK ( -- )
   0 FILES-N !  0 REQS-N !
   KEY-AT RD-OPEN
   FILE-KEY KEY-BYTES >str RD-SAME
   GOOD? 0= if exit then
   16 RD-SKIP  FILE-OFF @ RD-EQ
   8 RD-SKIP  RD-U64 {: inputu:n :}
   HEADER-BYTES inputu + {: files-at:n :}
   8 RD-SKIP RD-U64 {: refsu:n :}
   files-at refsu + {: reqs-at:n :}
   8 RD-SKIP RD-U64 {: requ:n :}
   reqs-at requ + {: names-at:n :}
   8 RD-SKIP RD-U64 {: nmu:n :}
   names-at nmu + {: reached-at:n :}
   8 RD-SKIP RD-U64 {: rchu:n :}
   reached-at rchu + {: paths-at:n :}
   8 RD-SKIP RD-U64 {: pthu:n :}
   paths-at pthu + {: calls-at:n :}
   8 RD-SKIP RD-U64 {: callsu:n :}
   calls-at callsu + {: words-at:n :}
   8 RD-SKIP RD-U64 {: wordsu:n :}
   words-at wordsu + {: exts-at:n :}
   8 RD-SKIP RD-U64 {: extsu:n :}
   exts-at extsu + {: times-at:n :}
   8 RD-SKIP RD-U64 {: timesu:n :}
   times-at timesu + {: pieces-at:n :}
   16 RD-SKIP
   INPUT-STAMP STAMP-BYTES >str RD-SAME
   SKIP-NAME SKIP-NAME                 \ the entry and exit roots
   RD-U64 RD-SKIP                      \ the reads
   refsu FILES-CK  BUILT-CK
   reqs-at REQS-AT !  requ REQUESTS-CK
   nmu NAMES-CK  NAMED-CK
   rchu REACHED-CK
   pthu RD-SKIP
   calls-at CALLS-AT !  callsu CALLS-U !  callsu RD-SKIP
   wordsu WORDS-CK  extsu EXTENTS-CK
   pieces-at PIECE-AT ! ;


\ The offset in OBJECT of INPUT's field i after the stamp (0 the entry root, 1 the exit root, 2 the reads), once
\ HEADER-CK passed.
: INPUT-AT ( n -- n )
   {: i:n :}
   HEADER-BYTES STAMP-BYTES +
   i 0 ?do dup OBJ@ 8 + + loop ;

\ Whether the spelling resolves to the canonical directory it resolved to; ROOT? resolves `.` against the working
\ directory and answers false for a spelling it cannot take.
: ROOT-HOLDS? ( str str -- bool )
   {: a:str b:str :}
   a SOURCE-ROOT:ROOT? {: c:str ok:bool :}
   ok 0= if false exit then
   c b STR:= ;

\ Whether an object's root is the current one or still resolves to itself, as SOURCE-ROOT:WITH and ROOT! need.
: ROOT-STANDS? ( str -- bool )
   {: s:str :}
   s SOURCE-ROOT:CURRENT$ STR:= if true exit then
   s s ROOT-HOLDS? ;

\ Whether a part's entry root is the current one, as its link needs.
: ENTRY-HOLDS? ( str -- bool ) SOURCE-ROOT:CURRENT$ STR:= ;

: ENV-HOLDS? ( str str -- bool )
   {: a:str b:str :}
   a ENV-INPUT:CURRENT$ {: e:str set:bool :}
   set if e b STR:= else false then ;

: ENV-ABSENT? ( str -- bool )
   ENV-INPUT:CURRENT$ {: e:str set:bool :}
   set 0= ;

\ Whether `--root` now gives the name a the directory b, or, set false, gives a none.
: NAMED-HOLDS? ( str str bool -- bool )
   {: a:str b:str set:bool :}
   a SOURCE-ROOT:NAMED {: d:str has:bool :}
   set if has if d b STR:= else false then else has 0= then ;

: NUL-FREE? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do  s STR:DATA i + c@ 0= if unloop false exit then  loop
   true ;

\ Whether the bytes are a path FS takes without a throw: at most PATH-CAP bytes, none of them NUL.
: PATH-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN PATH-CAP > if false exit then
   s NUL-FREE? ;

\ Whether the file at the path has the COMPILE-READS:LSTAMP, when link is true, else the
\ COMPILE-READS:STAMP, of the three cells; false for a stamp that is not COMPILE-READS:STABLE?.
: STAMP-SAME? ( str n n n bool -- bool )
   {: a:str sec:n ns:n size:n link:bool :}
   sec ns size COMPILE-READS:STABLE? 0= if false exit then
   a FS:>PATHZ  link if COMPILE-READS:LSTAMP else COMPILE-READS:STAMP then {: s:n n:n z:n :}
   s sec =  n ns =  and  z size =  and ;

\ Whether the file has the stamp whose three cells are at the address (STAMP-SAME?).
: FILE-HOLDS? ( str ^u8 bool -- bool )
   {: s:str b:^ link:bool :}
   s  b LE:U64@  b 8 + LE:U64@  b 16 + LE:U64@  link STAMP-SAME? ;

\ Whether the read of the kind (COMPILE-READS) reads the same now; false for a spelling holding a NUL, which ROOT?
\ would reject with a throw (E-PATH-NUL).
: READ-HOLDS? ( n str str -- bool )
   {: kind:n a:str b:str :}
   a NUL-FREE? 0= if false exit then
   kind COMPILE-READS:ROOT-READ = if a b ROOT-HOLDS? exit then
   kind COMPILE-READS:ENGINE-READ = if a SOURCE-ROOT:ENGINE$ STR:= exit then
   kind COMPILE-READS:ENV-READ = if a b ENV-HOLDS? exit then
   kind COMPILE-READS:ENV-ABSENT = if a ENV-ABSENT? exit then
   kind COMPILE-READS:NAMED-READ = if a b true NAMED-HOLDS? exit then
   kind COMPILE-READS:NAMED-ABSENT = if a b false NAMED-HOLDS? exit then
   kind COMPILE-READS:FILE-READ = if a b STR:DATA false FILE-HOLDS? exit then
   a b STR:DATA true FILE-HOLDS? ;

\ Each read in the bytes, an INPUT reads field in COMPILE-READS' layout, to q: its kind and its two byte runs. False
\ once q answers false, true when q answered true for each.
: EACH-READ ( str [ n str str -- bool ] -- bool )
   {: p:str q :}
   0 begin dup p STR:LEN < while
      {: at:n :}
      p STR:DATA at + LE:U64@  p STR:DATA at + 8 + LE:U64@  p STR:DATA at + 16 + LE:U64@ {: kind:n u:n v:n :}
      kind  p STR:DATA at + 24 + u >str  p STR:DATA at + 24 + u + v >str  q execute 0= if false exit then
      at 24 + u + v + 7 + 8 / 8 *
   repeat drop
   true ;

\ Whether every read in an INPUT reads field reads the same now. A link check runs outside any recording, so these
\ lookups record nothing.
: READS-HOLD? ( str -- bool ) ['] READ-HOLDS? EACH-READ ;

\ The path resolved as SOURCE-ROOT:RESOLVE resolves it with root current; the answer lasts until the next resolve.
: RESOLVE-UNDER ( str str -- str bool )
   {: s:str root:str :}
   root SOURCE-ROOT:CURRENT$ STR:= if s SOURCE-ROOT:RESOLVE exit then
   root [:
      s SOURCE-ROOT:RESOLVE UNDER-KNOWN !
      dup STR:LEN PATH-CAP > if E-PATH-RANGE throw then
      dup STR:LEN UNDER-PATH-N !  dup STR:DATA UNDER-PATH rot STR:LEN BYTE-COPY
   ;] SOURCE-ROOT:WITH
   UNDER-PATH UNDER-PATH-N @ >str UNDER-KNOWN @ ;

\ The file id of the require spelled s under root, as the load finds it (SOURCE-ROOT:REQUIRED-ID).
: ACT-ID ( str str -- n ) {: s:str root:str :}
   s root RESOLVE-UNDER drop {: path:str :}
   s path SOURCE-ROOT:REQUIRED-ID ;

\ The act's spelled path resolved under the root it was spelled in, RESOLVE-UNDER's known flag, and whether that root
\ stands (ROOT-STANDS?); an empty path when it does not.
: ACT-RESOLVE ( str str -- str bool bool )
   {: s:str root:str :}
   root ROOT-STANDS? 0= if s STR:DATA 0 >str false false exit then
   s root RESOLVE-UNDER true ;

\ The request's spelled path resolved under the exit root, RESOLVE-UNDER's known flag, and whether it is the loaded
\ path and a regular file.
: REQ-RESOLVE ( str str str -- str bool bool )
   {: s:str x:str l:str :}
   s x RESOLVE-UNDER {: c:str known:bool :}
   c known  c l STR:=  c FS:FILE?  and ;


\ A package reference (file, sum, count): its file and, for an earlier file, its record (PLACE);
\ -1 for this file's.
: PKG-REF ( -- n n )
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   file 0= if 0 -1 exit then
   file  file FILES-ENTRY sum count PLACE ;


\ A built package, by record index, that an earlier entry of the checked part gave a private wordlist.
: GRANT+ ( n -- )
   GRANTS-N @ 1 + GRANTS-RESERVE
   GRANTS-N @ GRANTS !  1 GRANTS-N +! ;

: GRANTED? ( n -- bool )
   {: r:n :}
   GRANTS-N @ 0 ?do i GRANTS @ r = if true unloop exit then loop
   false ;


\ Whether an earlier file's package, by record, has a private wordlist: its record holds one, or
\ an earlier entry gave it one (GRANT+).
: PRIVATE? ( n -- bool )
   {: r:n :}
   r GRANTED?  r XREF-REC XREF-PKG-PRIVATE 0<>  or ;


\ A KIND-SEALED entry's package, an earlier file's: stale once sealed, as the link seals it. A
\ package of this file carries its seal in its own record's flags.
: SEALED-CK ( -- )
   PKG-REF nip XREF-REC XREF:SEALED? if BAD then ;


\ An entry's wordlist role (WORDLIST+), then its package after a role 3 or 4; a role 4 package of
\ an earlier file is stale once it holds no private wordlist, as ROLE-WID requires one.
: ROLE-CK ( -- )
   RD-U64 {: role:n :}
   role 3 = if 24 RD-SKIP exit then
   role 4 <> if exit then
   PKG-REF {: file:n r:n :}
   file 0<> if  r PRIVATE? 0= if BAD then  then ;


\ The references DISPATCH+ wrote after steps trailer t: one per address step.
: ADDR-REFS ( str -- n )
   {: t:str :}
   0  t [: 2drop drop 1 + ;] NDICT:EACH-ADDR-STEP ;

\ Entry i: its offset into ENTRY-OFFS, then its fields (RECORD+, LATE+, SEAL+); a record's index
\ is RECS-N as it starts.
: ENTRY-CK ( n -- )
   {: i:n :}
   RD-AT @ i ENTRY-OFFS !
   RD-U64 {: kind:n :}
   kind KIND-PRIVATE = if
      \ A package holding a private wordlist gains none (INTERPRETER:PACKAGE-PRIVATE rejects it).
      PKG-REF {: file:n r:n :}
      file 0<> if  r PRIVATE? if BAD else r GRANT+ then  then
      exit
   then
   kind KIND-SEALED = if SEALED-CK exit then
   SKIP-NAME  8 RD-SKIP  ROLE-CK
   kind KIND-DEF = if  SKIP-REF  RD-NAME ADDR-REFS 0 ?do SKIP-REF loop  then
   kind KIND-PACKAGE = if 8 RD-SKIP then
   kind KIND-ALIAS = if 24 RD-SKIP then
   kind KIND-DOES = if 8 RD-SKIP then
   1 RECS-N +! ;


\ A piece's entries (PIECE+).
: ENTRIES-CK ( -- )
   RD-U64 {: n:n :}
   n ENTRIES-N !  0 RECS-N !
   n 0 > if n ENTRY-OFFS-RESERVE then
   n 0 ?do i ENTRY-CK loop ;


\ The machine this object's emission e holds: a cross object's odd emission is its host copy
\ (COPIES), every other one the target's.
: EM-ARCH ( n -- CTARGET:arch )
   1 and 1 = if ODD-ARCH @ else EVEN-ARCH @ then ;


\ Past emission e (CODE+), its offset into EM-OFFS.
: SKIP-EMISSION ( n -- )
   {: e:n :}
   RD-AT @ e EM-OFFS !
   RD-U64 {: s:n :}
   s RD-SKIP
   RD-U64 8 * RD-SKIP
   16 RD-SKIP
   RD-U64 0 ?do 16 RD-SKIP SKIP-REF loop
   RD-U64 0 ?do 16 RD-SKIP SKIP-REF loop
   RD-U64 -1 <> if SKIP-REF then ;


\ Past CODE (CODE+).
: SKIP-CODE ( -- )
   RD-U64 {: n:n :}
   n 0 > if n EM-OFFS-RESERVE then
   n 0 ?do i SKIP-EMISSION loop ;


\ A string extent at the offset in OBJECT: an 8-byte body length, then the body. A string the table
\ holds was laid since by an earlier file, so the part compiles.
: STRING-CK ( n -- )
   {: at:n :}
   at 8 + OBJ-PTR  at OBJ@ >str  INTERN:FIND 0<> if BAD then ;


\ Past an extent of DATA (DATA+), checking a string extent's text.
: EXTENT-CK ( -- )
   RD-U64 {: kind:n :}
   24 RD-SKIP
   RD-U64 {: stored:n :}
   kind 2 = if RD-AT @ STRING-CK then
   stored RD-SKIP
   RD-U64 0 ?do 16 RD-SKIP SKIP-REF loop ;


\ Past DATA and STORES (DATA+), their offsets into DATA-AT, EXTS-AT and STORES-AT.
: DATA-CK ( -- )
   RD-AT @ DATA-AT !
   8 RD-SKIP
   RD-AT @ EXTS-AT !
   RD-U64 {: x:n :}
   x 8 * RD-SKIP
   x 0 ?do EXTENT-CK loop
   RD-AT @ STORES-AT !
   RD-U64 0 ?do SKIP-REF 16 RD-SKIP SKIP-REF loop ;


EXPORT CHECK:HELD-UNDEFINE

\ Past FACTS (DATA+), its offset into FACTS-AT.
: SKIP-FACTS ( -- )
   RD-AT @ FACTS-AT !
   RD-U64 0 ?do
      RD-U64 {: ix:n :}
      ix HELD-RETIRED = if
         32 RD-SKIP
      else
         ix HELD-AMENDED = if 24 RD-SKIP then
         RD-U64 RD-SKIP
      then
   loop ;


\ ACTS (ACTS+): each entry a kind, a path and the root current as it was spelled.
: SKIP-ACTS ( -- )
   RD-AT @ ACTS-AT !
   RD-U64 0 ?do 8 RD-SKIP SKIP-NAME SKIP-NAME loop ;


\ The piece at PIECE-AT after MAP-FILES: the offsets the link reads, and the stale tests.
: PIECE-CK ( -- )
   GOOD? 0= if exit then
   PIECE-AT @  RD-OPEN
   OWN-IDS!
   ENTRIES-CK  SKIP-CODE  DATA-CK  SKIP-FACTS  SKIP-ACTS ;


\ The file at the path, whole, into the vector through one descriptor, so a build renaming
\ a new file over the path cannot tear the read; false when it is missing.
: READ-INTO ( str ^VEC:vector<u8> -- bool )
   {: path:str buf:^ :}
   buf 0 VEC:RESIZE  path buf FS:READ-FILE+ ;

\ READ-INTO with its inputs kept beneath its answer, so a catch around it keeps the stack's shape.
: READ-KEEPING ( str ^VEC:vector<u8> bool -- str ^VEC:vector<u8> bool )
   drop {: path:str buf:^ :}
   path buf  path buf READ-INTO ;

\ Whether the bytes are an object as WRITE-OBJECT sealed it: its magic, then its sum.
: SOUND? ( str -- bool ) {: s:str :}
   s STR:LEN KEY-AT < if false exit then
   s STR:DATA 8 >str  s" HABUFOBJ" STR:= 0= if false exit then
   s SEALED? ;

\ The object at the path into the vector; false when it is missing or no file can have the path.
\ An object that cannot be read (UNREADABLE) or is not SOUND? (DAMAGED) stops the build.
: READ-SEALED ( str ^VEC:vector<u8> -- bool )
   false ['] READ-KEEPING catch {: path:str buf ok code:n :}
   code E-FS-PATH =  code E-FFI-NUL = or  if false exit then
   path code READ-FAILED
   code 0<> if code throw then
   ok 0= if false exit then
   buf BYTES$ SOUND? 0= if path s" checksum" DAMAGED then
   true ;

\ The disk key at the first address made a memory key: its first cell, an offset in PATHS at the second,
\ becomes that path's offset in KEY-PATHS (PATH-IN).
: KEY-IN ( ^u8 ^u8 -- )
   {: key:^ paths:^ :}
   key LE:U64@ {: at:n :}
   paths at + LE:U64@ {: len:n :}
   paths at + 8 + len >str KEY-PATHS BYTES@ PATH-IN  key LE:U64! ;

\ The sealed object read into the vector, its header key and FILES entries made memory keys (KEY-IN).
: KEYS-IN ( ^VEC:vector<u8> -- )
   {: buf:^ :}
   buf BYTES$ STR:DATA {: a:^ :}
   PAIRS-AT {: pairs:n :}
   a pairs + 16 + LE:U64@  a pairs + 24 + LE:U64@ {: foff:n fu:n :}
   a pairs + 80 + LE:U64@ {: poff:n :}
   a KEY-AT +  a poff +  KEY-IN
   fu FILES-ENTRY-BYTES / 0 ?do
      a foff + i FILES-ENTRY-BYTES * +  a poff +  KEY-IN
   loop ;

\ FILE-KEY's object, whole, into OBJECT (READ-SEALED), its keys memory keys (KEYS-IN); false when
\ READ-SEALED found none, so the file compiles and its write replaces the object. LAST-READ is found or missing.
: READ-OBJECT ( -- bool )
   construct last-read unread LAST-READ !
   READ-PATH BYTES@ 0 VEC:RESIZE  OBJECT$ READ-PATH BYTES@ VEC:APPEND
   READ-PATH BYTES@ BYTES$ OBJECT BYTES@ READ-SEALED  OBJ-TAKE drop  0= if
      construct last-read missing LAST-READ !  false exit
   then
   OBJECT BYTES@ KEYS-IN  construct last-read found LAST-READ !  true ;


\ ---- the last build's object ----------------------------------------------------
\ PRIOR holds the part's object as the last build left it: a piece equal to its old one keeps its time (COMPILED-TIME).

\ LAST-READ at the path: its own state when READ-OBJECT read the path last, else unread.
: READ-STATE ( str -- last-read )
   READ-PATH BYTES@ BYTES$ STR:= if LAST-READ @ else construct last-read unread then ;

\ PRIOR as the path's object with memory keys: found moves OBJECT's (WRITE-OBJECT lays OBJECT afresh), unread
\ reads it (READ-SEALED, KEYS-IN), missing has none; false for none.
: PRIOR-TAKE ( str -- bool )
   {: path:str :}
   path READ-STATE  construct last-read unread LAST-READ !
   MATCH last-read
      found OF  OBJECT @ PRIOR @ OBJECT ! PRIOR !  OBJ-TAKE drop  true ENDOF
      missing OF false ENDOF
      unread OF
         path PRIOR BYTES@ READ-SEALED dup if PRIOR BYTES@ KEYS-IN then
      ENDOF
   ;MATCH ;

\ FILE-KEY's object into PRIOR (PRIOR-TAKE); true when there is one and its key is FILE-KEY. LAST-READ is unread.
\ A part PART-FRESH? did not read is unread: one LOAD compiles off TOP-SCOPE? or unstamped, one NEST compiles on.
: PRIOR-READ ( -- bool )
   OBJECT$ PRIOR-TAKE 0= if false exit then
   PRIOR BYTES@ BYTES$ STR:DATA KEY-AT + KEY-BYTES >str  FILE-KEY KEY-BYTES >str  STR:= ;


\ PRIOR's piece (PRIOR-READ): its offset and length from the PIECES pair, and the header's time.
: PRIOR-PIECE ( -- n n n )
   PIECES-FIELD PRIOR@  PIECES-FIELD 8 + PRIOR@  KEY-AT KEY-BYTES + 8 + PRIOR@ ;


\ The count of PRIOR's leading FILES entries from 1 that equal REFS' entries by key and piece number.
: KEPT-FILES ( -- n )
   REFS BYTES@ BYTES$ {: refs:str :}
   PAIRS-AT 16 + {: files:n :}
   PRIOR BYTES@ BYTES$ STR:DATA  files PRIOR@ + {: old:^ :}
   files 8 + PRIOR@ FILES-ENTRY-BYTES /  refs STR:LEN FILES-ENTRY-BYTES /  min {: n:n :}
   n 0 ?do
      refs STR:DATA i FILES-ENTRY-BYTES * +  KEY-BYTES 8 + >str
      old i FILES-ENTRY-BYTES * +  KEY-BYTES 8 + >str  STR:= 0= if i unloop exit then
   loop
   n ;

\ PRIOR's FILES entries from 1 equal REFS' entries by key and piece number, every entry REFS holds.
: REFS-KEPT? ( -- bool ) KEPT-FILES  REFS BYTES@ BYTES$ STR:LEN FILES-ENTRY-BYTES /  = ;


\ PRIOR's TIMES block (PRIOR-READ): the offset of its first word and its word count.
: PRIOR-WORDS ( -- n n )
   TIMES-FIELD PRIOR@ {: first:n :}
   first 8 +  first PRIOR@ ;

\ PRIOR's extents, after its n words at the offset: the offset of the first and their count.
: PRIOR-EXTS ( n n -- n n )
   {: words:n n:n :}
   words  n WORD-BYTES * + {: at:n :}
   at 8 +  at PRIOR@ ;

\ PRIOR's stores entry, after its x extents at the offset (PRIOR-EXTS): the stores time, STORES' offset in the old
\ piece and its length.
: PRIOR-STORES ( n n -- n n n )
   {: exts:n x:n :}
   exts  x EXT-BYTES * + {: at:n :}
   at PRIOR@  at 8 + PRIOR@  at 16 + PRIOR@ ;


\ The old piece (PRIOR-PIECE!): offset in PRIOR, length, TIMES offset of its first word, word count (0 for none),
\ OLD-WORD's next try, KEPT-FILES, the same three for extents (OLD-EXT), then the stores entry's time, STORES' offset
\ in the old piece and length (PRIOR-STORES), time 0 for none.
variable PRIOR-AT
variable PRIOR-SIZE
variable PRIOR-FIRST-WORD
variable PRIOR-WORDS-N
variable PRIOR-NEXT
variable KEPT-FILES-N
variable PRIOR-FIRST-EXT
variable PRIOR-EXTS-N
variable PRIOR-EXT-NEXT
variable PRIOR-STORES-TIME
variable PRIOR-STORES-AT
variable PRIOR-STORES-SIZE

\ PRIOR's piece and its TIMES block as the old piece (PRIOR-PIECE, PRIOR-WORDS, PRIOR-EXTS, PRIOR-STORES); none
\ when old is false.
: PRIOR-PIECE! ( bool -- )
   {: old:bool :}
   0 PRIOR-WORDS-N !  0 PRIOR-NEXT !  0 PRIOR-EXTS-N !  0 PRIOR-EXT-NEXT !
   0 PRIOR-STORES-TIME !  0 PRIOR-STORES-AT !  0 PRIOR-STORES-SIZE !
   old 0= if exit then
   PRIOR-PIECE drop {: at:n u:n :}
   PRIOR-WORDS {: words:n n:n :}
   at PRIOR-AT !  u PRIOR-SIZE !  words PRIOR-FIRST-WORD !  n PRIOR-WORDS-N !  KEPT-FILES KEPT-FILES-N !
   words n PRIOR-EXTS {: exts:n x:n :}
   x PRIOR-EXTS-N !  exts PRIOR-FIRST-EXT !
   exts x PRIOR-STORES  PRIOR-STORES-SIZE !  PRIOR-STORES-AT !  PRIOR-STORES-TIME ! ;


\ Word w's text range in the running piece, which starts at the offset in PIECES: its offset from
\ the piece's first byte and its length, 0 0 for none.
: TEXT-SPAN ( n n -- n n )
   {: start:n w:n :}
   w 4 WORD-SPAN @ {: u:n :}
   u 0= if 0 0 exit then
   w 3 WORD-SPAN @ start -  u ;


\ Word w's emission range, as TEXT-SPAN: its COPIES, which CODE+ writes one after another.
: EM-SPAN ( n n -- n n )
   {: start:n w:n :}
   w 2 WORD-SPAN @ {: em:n :}
   em 0< if 0 0 exit then
   em COPIES + 1 - {: last:n :}
   em 3 * EM-SPANS @ {: at:n :}
   at start -  last 3 * EM-SPANS @  last 3 * 1 + EM-SPANS @ +  at - ;


\ Word w's range s, its entry (0), emission (1) or text (2), as TEXT-SPAN.
: NEW-SPAN ( n n n -- n n )
   {: start:n w:n s:n :}
   s 0= if  w 0 WORD-SPAN @ start -  w 1 WORD-SPAN @  exit then
   s 1 = if start w EM-SPAN exit then
   start w TEXT-SPAN ;


\ The highest FILES entry word w's ranges name (TOP-FILE), 0 for none.
: WORD-TOP ( n -- n )
   {: w:n :}
   w 5 WORD-SPAN @ {: top:n :}
   w 2 WORD-SPAN @ {: em:n :}
   em 0< if top exit then
   top  COPIES 0 ?do  em i + 3 * 2 + EM-SPANS @ max  loop ;


\ The offset in PRIOR of the old word with word w's sum and count, -1 for none. The search wraps from after the last
\ word found, so an unchanged file finds each word at once.
: OLD-WORD ( n -- n )
   {: w:n :}
   FILE-REC @ w + REC-ID {: sum:n count:n :}
   PRIOR-WORDS-N @ {: n:n :}
   n 0 ?do
      PRIOR-NEXT @ i + n mod {: o:n :}
      PRIOR-FIRST-WORD @  o WORD-BYTES * + {: at:n :}
      at 9 8 * + PRIOR@ sum =  at 10 8 * + PRIOR@ count =  and if
         o 1 + PRIOR-NEXT !  at unloop exit
      then
   loop
   -1 ;


\ Whether the running piece's range noff, nu (the piece at start in PIECES) holds the old piece's range ooff, ou, which
\ must lie inside the old piece.
: SPAN= ( n n n n n -- bool )
   {: start:n noff:n nu:n ooff:n ou:n :}
   ooff 0<  ou 0<  or  ooff PRIOR-SIZE @ >  or  ou PRIOR-SIZE @ ooff - >  or if false exit then
   nu ou <> if false exit then
   PIECES BYTES@ BYTES$ STR:DATA start + noff +  nu >str  PRIOR BYTES@ BYTES$ STR:DATA PRIOR-AT @ + ooff +  ou >str  STR:= ;

\ Whether word w's range s holds the bytes of the old word's at offset old in PRIOR (SPAN=).
: SAME-SPAN? ( n n n n -- bool )
   {: start:n w:n old:n s:n :}
   start w s NEW-SPAN {: noff:n nu:n :}
   old 8 +  s 16 * + {: at:n :}
   start noff nu  at PRIOR@  at 8 + PRIOR@  SPAN= ;


\ The time of the record word w binds (WORD-SPANS' cell 7), 0 for none; the record is an earlier
\ one, so it has its time (REC-TIME).
: BOUND-TIME ( n -- n )
   {: w:n :}
   w 7 WORD-SPAN @ {: b:n :}
   b 0< if 0 exit then
   b REC-TIME ;


\ Word w's time: its old word's (OLD-WORD) when that has one, names no entry past KEPT-FILES-N, holds the same bytes and
\ has w's bound record time and outside bits; else now, as for a word binding a record with no time.
: WORD-TIME ( n n n -- n )
   {: start:n w:n now:n :}
   w BOUND-TIME {: bt:n :}
   w 7 WORD-SPAN @ 0 >=  bt 0=  and if now exit then
   w OLD-WORD {: old:n :}
   old 0< if now exit then
   old PRIOR@ {: t:n :}
   t 0=  w WORD-TOP KEPT-FILES-N @ >  or if now exit then
   start w old 0 SAME-SPAN? 0= if now exit then
   start w old 1 SAME-SPAN? 0= if now exit then
   start w old 2 SAME-SPAN? 0= if now exit then
   old 7 8 * + PRIOR@  bt <> if now exit then
   old 8 8 * + PRIOR@  w 6 WORD-SPAN @ <> if now exit then
   t ;

\ Word w's range s onto TIMES, its offset then its length (NEW-SPAN).
: SPAN-TIMES+ ( n n n -- )
   NEW-SPAN {: off:n u:n :}
   off TIMES BYTES@ U64+  u TIMES BYTES@ U64+ ;


\ The offset in PRIOR of the old piece's extent with extent e's kind, sum and count, -1 for none;
\ searched as OLD-WORD searches, from PRIOR-EXT-NEXT.
: OLD-EXT ( n -- n )
   {: e:n :}
   e 1 EXT @  e 2 EXT @  e 3 EXT @ {: kind:n sum:n count:n :}
   PRIOR-EXTS-N @ {: n:n :}
   n 0 ?do
      PRIOR-EXT-NEXT @ i + n mod {: o:n :}
      PRIOR-FIRST-EXT @  o EXT-BYTES * + {: at:n :}
      at 24 + PRIOR@ kind =  at 32 + PRIOR@ sum =  and  at 40 + PRIOR@ count =  and if
         o 1 + PRIOR-EXT-NEXT !  at unloop exit
      then
   loop
   -1 ;


\ Extent e's time: its old extent's (OLD-EXT) when that has one, every FILES entry its cell entries name
\ is within KEPT-FILES-N and its span holds the old span's bytes (SPAN=); else now.
: EXT-TIME ( n n n -- n )
   {: start:n e:n now:n :}
   e OLD-EXT {: old:n :}
   old 0< if now exit then
   old PRIOR@ {: t:n :}
   t 0=  e 6 EXT @ KEPT-FILES-N @ >  or if now exit then
   start  e 4 EXT @ start -  e 5 EXT @  old 8 + PRIOR@  old 16 + PRIOR@  SPAN= 0= if now exit then
   t ;


\ The TIMES block of the piece at start in PIECES up to its stores entry (STORES-TIMES+): word count, per word time
\ (WORD-TIME, also WORD-TIMES), spans, bound time, outside bits, sum, count; extent count, per extent time (EXT-TIME,
\ also EXTS), span, kind, sum, count.
: TIMES+ ( n n -- )
   {: start:n now:n :}
   WORDS-N @ TIMES BYTES@ U64+
   FILE-REC @ WORDS-N @ + WORD-TIMES-RESERVE
   WORDS-N @ 0 ?do
      start i now WORD-TIME {: t:n :}
      t TIMES BYTES@ U64+
      start i 0 SPAN-TIMES+  start i 1 SPAN-TIMES+  start i 2 SPAN-TIMES+
      i BOUND-TIME TIMES BYTES@ U64+  i 6 WORD-SPAN @ TIMES BYTES@ U64+
      FILE-REC @ i + REC-ID {: sum:n count:n :}
      sum TIMES BYTES@ U64+  count TIMES BYTES@ U64+
      t  FILE-REC @ i +  WORD-TIMES !
   loop
   EXTS-N @ TIMES BYTES@ U64+
   EXTS-N @ 0 ?do
      start i now EXT-TIME {: t:n :}
      t TIMES BYTES@ U64+  t i 10 EXT !
      i 4 EXT @ start - TIMES BYTES@ U64+  i 5 EXT @ TIMES BYTES@ U64+
      i 1 EXT @ TIMES BYTES@ U64+  i 2 EXT @ TIMES BYTES@ U64+  i 3 EXT @ TIMES BYTES@ U64+
   loop ;


\ The time of the piece at the offset in PIECES, old when PRIOR-READ found its object: its old piece's when that has
\ a time, the same bytes and REFS-KEPT?, else now, the time TIMES+ gives each word that changed.
: KEPT-TIME ( n n bool -- n )
   {: start:n now:n old:bool :}
   old 0= if now exit then
   PRIOR-PIECE {: at:n u:n t:n :}
   t 0= if now exit then
   PIECES BYTES@ BYTES$ {: a:str :}
   a STR:LEN start - u <> if now exit then
   a STR:DATA start + u >str  PRIOR BYTES@ BYTES$ STR:DATA at + u >str  STR:= 0= if now exit then
   REFS-KEPT? 0= if now exit then
   t ;


\ The stores time of the piece at the offset in PIECES: 0 when CHANGED-EARLIER, an entry no later compile keeps; else
\ the old entry's when nonzero, REFS-KEPT? and STORES holds the old bytes
\ (SPAN=); else now.
: STORES-TIME ( n n n n -- n )
   {: start:n off:n u:n now:n :}
   CHANGED-EARLIER @ if 0 exit then
   PRIOR-STORES-TIME @ {: old:n :}
   old 0= if now exit then
   REFS-KEPT? 0= if now exit then
   start off u  PRIOR-STORES-AT @ PRIOR-STORES-SIZE @  SPAN= 0= if now exit then
   old ;


\ The TIMES block's stores entry for the piece at the offset in PIECES: its stores time (STORES-TIME), its STORES'
\ offset from the piece and length; STORES-AT and FACTS-AT are PIECES offsets until WRITE-OBJECT.
: STORES-TIMES+ ( n n -- )
   {: start:n now:n :}
   STORES-AT @ start -  FACTS-AT @ STORES-AT @ - {: off:n u:n :}
   start off u now STORES-TIME TIMES BYTES@ U64+
   off TIMES BYTES@ U64+  u TIMES BYTES@ U64+ ;


\ The part's time, its piece starting at the offset in PIECES (KEPT-TIME); its TIMES block (TIMES+, STORES-TIMES+).
\ The part's object is found or missing when PART-FRESH? read it, else unread.
: COMPILED-TIME ( n -- n )
   {: start:n :}
   epoch-ns {: now:n :}
   PRIOR-READ {: old:bool :}
   old PRIOR-PIECE!
   start now TIMES+
   start now old KEPT-TIME {: t:n :}
   start now STORES-TIMES+
   t ;


\ ---- checking a part ------------------------------------------------------------
\ Each path a part's acts and request name resolves as its compile resolved it; PENDING-PATHS holds earlier acts' paths.

\ Whether an earlier act of the checked part provided the path (PENDING-PATHS).
: PENDING-PATH? ( str -- bool )
   {: s:str :}
   PENDING-PATHS BYTES@ BYTES$ {: p:str :}
   0 begin dup p STR:LEN < while
      {: at:n :}
      p STR:DATA at + LE:U64@ {: len:n :}
      p STR:DATA at + 8 + len >str  s  STR:= if true exit then
      at 8 + len +
   repeat drop
   false ;

\ Whether the registry holds the path, or an earlier act of the checked part provided it, as a
\ compile of the part would find it.
: REGISTERED? ( str bool -- bool )
   {: s:str known:bool :}
   known if true exit then
   s PENDING-PATH? ;


\ The piece's ACTS entries (SKIP-ACTS), each path resolved under the root it was spelled in, BAD when that root no longer
\ stands (ROOT-STANDS?): a require's must be REGISTERED?, as its compile found it; a provide's is registered.
: ACTS-WALK ( -- )
   ACTS-AT @  RD-OPEN
   RD-U64 0 ?do
      RD-U64 {: kind:n :}
      RD-NAME RD-NAME ACT-RESOLVE {: canon:str known:bool stands:bool :}
      stands 0= if BAD unloop exit then
      kind SOURCE-EVENT:KIND-PROVIDED = if
         canon PENDING-PATHS BYTES@ FIELD+
      else
         canon known REGISTERED? 0= if BAD unloop exit then
      then
   loop ;


\ ACT-IDS: the file id of each require a file's text made among the piece's ACTS entries, in order.
: ACT-IDS! ( -- )
   0 ACT-IDS-N !
   ACTS-AT @  RD-OPEN
   RD-U64 0 ?do
      RD-U64 {: kind:n :}
      RD-NAME RD-NAME {: a:str root:str :}
      kind SOURCE-EVENT:KIND-REQUIRED = if
         ACT-IDS-N @ {: j:n :}
         j 1 + ACT-IDS-RESERVE
         a root ACT-ID  j ACT-IDS !  j 1 + ACT-IDS-N !
      then
   loop ;

\ Whether file id is one of the piece's first n own-text held requires' (ACT-IDS!).
: ACT-ID? ( n n -- bool )
   {: id:n n:n :}
   n ACT-IDS-N @ min 0 ?do  i ACT-IDS @ id = if true unloop exit then  loop
   false ;

\ Each CALLS entry names a record (PLACE) the part's file may call now, or one of a file among its first n own-text held
\ requires', whose edges LINK-ACTS has yet to record: so a compile judged each call.
: CALLS-HOLD? ( -- bool )
   ACT-IDS!
   CALLS-U @ CALL-ENTRY-BYTES / 0 ?do
      CALLS-AT @ i CALL-ENTRY-BYTES * + {: at:n :}
      at OBJ@  at 8 + OBJ@  at 16 + OBJ@  at 24 + OBJ@ {: k:n sum:n count:n n:n :}
      k HB-FILE = if sum else k FILES-ENTRY sum count PLACE then {: r:n :}
      r 0< if false unloop exit then
      r REQUIRES:ALLOWED? 0= if
         r REQUIRES:RECORD-FILE n ACT-ID? 0= if false unloop exit then
      then
   loop
   true ;

\ After INPUT!: true when part FILE-PART's object can stand for its compile: stamped (an UNLINKABLE part's INPUT-STAMP
\ is 0 0 -1), whole and checked, its data laid from FILE-DP ending below FIXED-LAYOUT:DATA-LOW, its records fitting
\ the dictionary, in the current root, its reads, roots and request answering as they did. A part whose records do not
\ fit compiles, so a full dictionary is rejected at its source token.
: PART-FRESH? ( -- bool )
   STAMPED? 0= if false exit then
   HITS-CLEAR                          \ the check replays NAMES into HITS
   PENDING-PATHS BYTES@ 0 VEC:RESIZE  0 GRANTS-N !
   READ-OBJECT 0= if false exit then
   HEADER-CK
   PIECE-CK
   GOOD? 0= if false exit then
   FILE-DP @ DATA-AT @ OBJ@ + DATA-N - FIXED-LAYOUT:DATA-LOW >= if false exit then
   ndict@ RECS-N @ + DICT-CAP > if false exit then
   0 INPUT-AT FIELD$ ENTRY-HOLDS? 0= if false exit then
   2 INPUT-AT FIELD$ READS-HOLD? 0= if false exit then
   ACTS-WALK
   GOOD? 0= if false exit then
   CALLS-HOLD? 0= if false exit then
   1 INPUT-AT FIELD$ ROOT-STANDS? 0= if false exit then
   REQS-N @ 0= if true exit then
   REQ-FIELDS {: kind:n spelled:n loaded:n :}
   spelled FIELD$  1 INPUT-AT FIELD$  loaded FIELD$  REQ-RESOLVE {: canon:str known:bool ok:bool :}
   ok 0= if false exit then
   kind SOURCE-UNIT:LOAD-REQUIRE <> if true exit then
   canon known REGISTERED? 0= ;


\ ---- the inputs log ---------------------------------------------------------------

\ The running part's request in INPUTS, from OBJECT's REQUESTS entry.
: REQ-LOG ( -- )
   REQS-N @ 0= if -1 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+ exit then
   REQ-FIELDS {: kind:n spelled:n loaded:n :}
   kind INPUTS BYTES@ U64+  spelled FIELD$ INPUTS BYTES@ FIELD+  loaded FIELD$ INPUTS BYTES@ FIELD+ ;

\ The running part's acts in INPUTS, from OBJECT's ACTS entries, each with the path it resolves to (ACT-RESOLVE).
: ACTS-LOG ( -- )
   ACTS-AT @ {: at:n :}
   at OBJ@ {: n:n :}
   n INPUTS BYTES@ U64+
   at 8 +  n 0 ?do
      {: entry:n :}
      entry 8 + {: spelled:n :}
      spelled 8 + spelled OBJ@ + {: root:n :}
      entry OBJ@ INPUTS BYTES@ U64+  spelled FIELD$ INPUTS BYTES@ FIELD+  root FIELD$ INPUTS BYTES@ FIELD+
      spelled FIELD$ root FIELD$ ACT-RESOLVE 2drop INPUTS BYTES@ FIELD+
      root 8 + root OBJ@ +
   loop drop ;

\ The request no part made that loaded the running part in INPUTS, from the loader's log event TOP-EV.
: TOP-LOG ( -- )
   TOP-EV @ {: ev:n :}
   ev 0< if ev INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+ exit then
   ev SOURCE-EVENT:KIND@ SOURCE-EVENT:KIND-INCLUDED = if SOURCE-UNIT:LOAD-INCLUDE else SOURCE-UNIT:LOAD-REQUIRE then INPUTS BYTES@ U64+
   ev SOURCE-EVENT:CURRENT@ INPUTS BYTES@ FIELD+  ev EVENT-SPELLED@ INPUTS BYTES@ FIELD+ ;

\ The running part's INPUTS record, from OBJECT once HEADER-CK and SKIP-ACTS read it or WRITE-OBJECT laid it, and from
\ the loader's log for a part a request no part made loaded (TOP-LOG).
: PART-LOG ( -- )
   INPUT-PART INPUTS BYTES@ U64+
   FILE-KEY CANON$ INPUTS BYTES@ FIELD+
   HEADER-BYTES OBJ-PTR STAMP-BYTES >str INPUTS BYTES@ VEC:APPEND
   HEADER-BYTES 16 + OBJ@ -1 = if
      0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+
      -1 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+
      0 INPUTS BYTES@ U64+
      -1 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+  0 INPUTS BYTES@ U64+
      exit
   then
   0 INPUT-AT FIELD$ INPUTS BYTES@ FIELD+  1 INPUT-AT FIELD$ INPUTS BYTES@ FIELD+  2 INPUT-AT FIELD$ INPUTS BYTES@ FIELD+
   TOP-LOG  ACTS-LOG  REQ-LOG ;

\ PART-LOG with no recording active, so its resolves add no read to a compiling part.
: INPUTS+ ( -- ) ['] PART-LOG COMPILE-READS:UNRECORDED ;

\ The loader event's INPUTS kind: INPUT-SKIP for a require the registry held, INPUT-PROVIDE for a provide; -1 for any
\ other, a load no LOAD started, which never holds.
: EV-INPUT ( n -- n )
   {: ev:n :}
   ev SOURCE-EVENT:KIND@ SOURCE-EVENT:KIND-PROVIDED = if INPUT-PROVIDE exit then
   ev SOURCE-EVENT:REQUIRE?  ev SOURCE-EVENT:STATE@ SOURCE-EVENT:STATE-KNOWN =  and if INPUT-SKIP exit then
   -1 ;

\ The loader's events from LOGGED-EV to the one before end in INPUTS, each one made while no load was open.
: EVENTS-LOG ( n -- )
   {: end:n :}
   end LOGGED-EV @ ?do
      i EV-INPUT INPUTS BYTES@ U64+
      i SOURCE-EVENT:CURRENT@ INPUTS BYTES@ FIELD+  i EVENT-SPELLED@ INPUTS BYTES@ FIELD+  i SOURCE-EVENT:PATH@ INPUTS BYTES@ FIELD+
   loop
   end LOGGED-EV ! ;


\ ---- replaying the inputs log -------------------------------------------------------
\ INPUTS-HOLD? runs the log through a machine of include.f's loader. State: NEXT-REC, what the next record is; the
\ current root (LOG-ROOT); the path of the innermost open load's file (LOG-PART); the roots the open loads restore,
\ innermost last, each with LOG-PART as the load began, the requesting file's for a nested load (LOG-ROOTS: LOAD-RAW's ROOT-ENTER saves CURRENT@ and its
\ ROOT-LEAVE restores it, as WITH's pair does); the build's registry, which every resolve consults:
\ the process's own made empty as a build's open makes it (REQUIRE-REG:SNAPSHOT), restored at the end (REQUIRE-REG:RESTORE).
\ Inputs: the records in order. Transitions:
\ - outside, an event: made from the current root, its spelling resolves (RESOLVE: SELECT, SEARCH-ROOTS, ABS-OWNER) to
\   its path, which a skipped require finds registered (REQUIRE-BODY) and a provide registers (provided); outside.
\ - outside, a part: its request no part made, made from the current root, loads it (LOADS?).
\ - requested, a part: the request the last part ended with, for the part's path, loads it (LOADS?).
\ - resumed, a part: its path is the popped one, as the next part after a nested load is always the requesting file's,
\   an empty last part included; its entry root is the current root.
\ - LOADS?: the spelling resolves from the current root to the part's path, a require's unregistered, then the path
\   registered; the owner root (RESOLVED-ROOT$) made canonical (ROOT-ENTER) is the part's entry root; the current root
\   and LOG-PART are pushed and the entry root made current.
\ - then the part runs: its stamp and reads hold, each act resolves as it did, a require's registered and a provide's
\   registered after (ACTS-WALK), its exit root stands and is made current (ROOT!) and its path LOG-PART; a request
\   ends it: requested; none ends its load: the root popped is made current (ROOT-LEAVE) and the path popped LOG-PART,
\   resumed, or outside once no load stays open.
\ The log holds when every record holds and the machine ends outside.

\ The log's number at the offset and the offset past it; -1 for the offset when the bytes end first.
: LOG-CELL ( str n -- n n )
   {: p:str at:n :}
   at 0<  at p STR:LEN 8 - >  or if 0 -1 exit then
   p STR:DATA at + LE:U64@  at 8 + ;

\ The log's FIELD+ at the offset and the offset past it; -1 for the offset when the bytes end first.
: LOG-FIELD ( str n -- str n )
   {: p:str at:n :}
   p at LOG-CELL {: u:n next:n :}
   next 0<  u 0<  or  u p STR:LEN next - >  or if p STR:DATA 0 >str -1 exit then
   p STR:DATA next +  u >str  next u + ;

\ LOG-FIELD for a path, -1 for the offset when it is not PATH-OK?, so no FS or resolver call ever takes it.
: LOG-PATH ( str n -- str n )
   LOG-FIELD {: a:str next:n :}
   a PATH-OK? if a next else a STR:DATA 0 >str -1 then ;

\ A request's kind and its two paths (TOP-LOG's and REQ-LOG's layout), then the offset past it; -1 for the offset when
\ the bytes end first or a path is not PATH-OK?.
: LOG-REQUEST ( str n -- n str str n )
   {: p:str at:n :}
   p at LOG-CELL {: kind:n at1:n :}
   p at1 LOG-PATH {: a:str at2:n :}
   p at2 LOG-PATH {: b:str at3:n :}
   kind a b at3 ;

\ An act's kind, spelled path, root and the canonical path it resolved to (ACTS-LOG), then the offset past it; -1 for
\ the offset as LOG-REQUEST answers it.
: LOG-ACT ( str n -- n str str str n )
   {: p:str at:n :}
   p at LOG-CELL {: kind:n at1:n :}
   p at1 LOG-PATH {: s:str at2:n :}
   p at2 LOG-PATH {: r:str at3:n :}
   p at3 LOG-PATH {: c:str at4:n :}
   kind s r c at4 ;

\ An event's root, spelled path and the canonical path it found (EVENTS-LOG), then the offset past them; -1 for the
\ offset as LOG-REQUEST answers it.
: LOG-EVENT ( str n -- str str str n )
   {: p:str at:n :}
   p at LOG-PATH {: r:str at1:n :}
   p at1 LOG-PATH {: s:str at2:n :}
   p at2 LOG-PATH {: c:str at3:n :}
   r s c at3 ;

\ A part record's tail: its request no part made to top, each act to act, the request it ended with and its offset to
\ req; the offset past it, -1 once one answers false, the bytes end first or cannot hold 32 bytes per act counted.
: PART-TAIL ( str n [ n str str -- bool ] [ n str str str -- bool ] [ n str str n -- bool ] -- n )
   {: p:str at:n top act req :}
   p at LOG-REQUEST {: tk:n tr:str ts:str acts:n :}
   acts 0< if -1 exit then
   tk tr ts top execute 0= if -1 exit then
   p acts LOG-CELL {: n:n at1:n :}
   at1 0<  n 0<  or  n  p STR:LEN at1 - 32 /  >  or if -1 exit then
   at1  n 0 ?do
      p swap LOG-ACT {: k:n s:str r:str c:str next:n :}
      next 0< if unloop -1 exit then
      k s r c act execute 0= if unloop -1 exit then
      next
   loop {: rq:n :}
   p rq LOG-REQUEST {: rk:n rs:str rl:str past:n :}
   past 0< if -1 exit then
   rk rs rl rq req execute if past else -1 then ;

\ HOLD-PART, HOLD-EVENT and HOLD-RECORD take the log's bytes and an offset in a record and answer the offset past what
\ they checked, or -1 when that does not hold now or runs past the bytes.

\ Whether the file at the canonical path has the stamp its load took (STAMP-SAME?); false for
\ bytes no file stamp covers (size -1).
: STAMP-HOLDS? ( str n n n -- bool )
   {: s:str sec:n ns:n size:n :}
   size -1 = if false exit then
   s sec ns size false STAMP-SAME? ;

\ A part's record from past its kind, in PART-LOG's order after its source path: the offsets of its stamp, its entry
\ root, its exit root, its reads and the request no part made that loaded it; the last is -1 when the bytes end first.
: PART-FIELDS ( str n -- n n n n n )
   {: p:str at:n :}
   p at LOG-FIELD nip {: st:n :}
   st 0< if -1 else st STAMP-BYTES + then {: en:n :}
   p en LOG-FIELD nip {: ex:n :}
   p ex LOG-FIELD nip {: rd:n :}
   p rd LOG-FIELD nip {: tp:n :}
   st en ex rd tp ;

\ What the next record is: outside any load, the first part of the file the last part requested, or the next part of
\ the file whose request's load just ended.
ENUM expect outside requested resumed ;ENUM
TYPED-VARIABLE NEXT-REC expect
variable LOG-ROOT                    \ the current root's offset in the log, -1 for SOURCE-ROOT:CURRENT$
variable LOG-ROOT-U                  \ its length
variable LOG-PART                    \ the offset in the log of the path of the innermost open load's file
variable LOG-PART-U                  \ its length
variable LOG-REQ                     \ the offset in the log of the request the last part ended with
\ The roots the open loads restore, each with LOG-PART as the load began (the requesting file's path for a nested
\ load): each one's LOG-ROOT, LOG-ROOT-U, LOG-PART and LOG-PART-U.
TYPED-VARIABLE LOG-ROOTS nullable<VEC:vector<u8>>

: CUR-ROOT$ ( ^u8 -- str )
   {: p:^ :}
   LOG-ROOT @ 0< if SOURCE-ROOT:CURRENT$ exit then
   p LOG-ROOT @ +  LOG-ROOT-U @ >str ;

: ROOT-PUSH ( -- )
   LOG-ROOT @ LOG-ROOTS BYTES@ U64+  LOG-ROOT-U @ LOG-ROOTS BYTES@ U64+
   LOG-PART @ LOG-ROOTS BYTES@ U64+  LOG-PART-U @ LOG-ROOTS BYTES@ U64+ ;

\ The innermost open load's restored root made current and LOG-PART as that load began; false when no load is open.
: ROOT-POP ( -- bool )
   LOG-ROOTS BYTES@ BYTES$ {: a:str :}
   a STR:LEN 32 < if false exit then
   a STR:DATA a STR:LEN + 32 - {: e:^ :}
   e LE:U64@ LOG-ROOT !  e 8 + LE:U64@ LOG-ROOT-U !
   e 16 + LE:U64@ LOG-PART !  e 24 + LE:U64@ LOG-PART-U !
   LOG-ROOTS BYTES@ a STR:LEN 32 - VEC:RESIZE-N
   true ;

\ The resolved path into the build's registry once, as `provided` stores it.
: REG+ ( str -- )
   dup REQUIRE-KNOWN? if drop exit then
   REQUIRE-REG:APPEND ;

: LOAD-KIND? ( n -- bool )
   {: kind:n :}
   kind SOURCE-UNIT:LOAD-INCLUDE =  kind SOURCE-UNIT:LOAD-REQUIRE =  or ;

\ Whether the request (kind, spelling) loads the part whose path and entry root sit at the offsets in the log, of the
\ lengths, as the load would from the current root now; true registers the path, pushes the current root and LOG-PART
\ and makes the entry root current.
: LOADS? ( ^u8 n str n n n n -- bool )
   {: p:^ kind:n s:str c:n cu:n e:n eu:n :}
   kind LOAD-KIND? 0=  s STR:LEN 0=  or if false exit then
   s  p CUR-ROOT$  RESOLVE-UNDER {: a:str known:bool :}
   a  p c + cu >str  STR:= 0= if false exit then
   SOURCE-ROOT:RESOLVED-ROOT$ SOURCE-ROOT:ROOT? {: o:str ok:bool :}
   ok 0= if false exit then
   o  p e + eu >str  STR:= 0= if false exit then
   kind SOURCE-UNIT:LOAD-REQUIRE = if
      p c + cu >str  REQUIRE-KNOWN? if false exit then
   then
   p c + cu >str REG+
   ROOT-PUSH  e LOG-ROOT !  eu LOG-ROOT-U !
   true ;

\ Whether the request at LOG-REQ is for the part's path and loads it (LOADS?).
: REQUESTED? ( str n n n n -- bool )
   {: p:str c:n cu:n e:n eu:n :}
   p LOG-REQ @ LOG-REQUEST {: kind:n s:str l:str at3:n :}
   at3 0< if false exit then
   l  p STR:DATA c + cu >str  STR:= 0= if false exit then
   p STR:DATA kind s c cu e eu LOADS? ;

\ Whether the request no part made that loaded the part, of the kind and paths, and the part's entry hold by NEXT-REC;
\ the part's path and entry root sit at the offsets in the log, of the lengths.
: HOLD-ENTRY ( n str str str n n n n -- bool )
   {: kind:n r:str s:str p:str c:n cu:n e:n eu:n :}
   NEXT-REC @ MATCH expect
      outside OF  r p STR:DATA CUR-ROOT$ STR:=  dup if drop p STR:DATA kind s c cu e eu LOADS? then  ENDOF
      requested OF  kind -1 =  dup if drop p c cu e eu REQUESTED? then  ENDOF
      resumed OF
         kind -1 =  p STR:DATA e + eu >str p STR:DATA CUR-ROOT$ STR:=  and
         p STR:DATA c + cu >str  p STR:DATA LOG-PART @ + LOG-PART-U @ >str  STR:=  and
      ENDOF
   ;MATCH ;

: HOLD-ACT ( n str str str -- bool )
   {: kind:n s:str r:str c:str :}
   s STR:LEN 0= if false exit then
   kind SOURCE-EVENT:KIND-REQUIRED <  kind SOURCE-EVENT:KIND-TEXT-REQUIRED >  or if false exit then
   s r ACT-RESOLVE {: a:str known:bool stands:bool :}
   stands  a c STR:=  and 0= if false exit then
   kind SOURCE-EVENT:KIND-PROVIDED = if c REG+ true exit then
   c REQUIRE-KNOWN? ;

\ Whether the part's exit root, at the offset in the log, stands; it is then made current and the part's path LOG-PART.
: EXIT-STANDS? ( str n str n -- bool )
   {: x:str ex:n c:str at:n :}
   x ROOT-STANDS? 0= if false exit then
   ex 8 + LOG-ROOT !  x STR:LEN LOG-ROOT-U !
   at 8 + LOG-PART !  c STR:LEN LOG-PART-U !
   true ;

\ The request the part ended with, at the offset, once its exit root stands: NEXT-REC by it.
: HOLD-REQUEST ( n str str n bool -- bool )
   {: kind:n _s:str _l:str at:n stands:bool :}
   stands 0= if false exit then
   kind -1 = if
      ROOT-POP 0= if false exit then
      LOG-ROOTS BYTES@ BYTES$ STR:LEN 0= if construct expect outside else construct expect resumed then NEXT-REC !
      true exit
   then
   kind LOAD-KIND? 0= if false exit then
   at LOG-REQ !  construct expect requested NEXT-REC !
   true ;

: HOLD-PART ( str n -- n )
   {: p:str at:n :}
   p at PART-FIELDS {: st:n en:n ex:n rd:n tp:n :}
   p at LOG-PATH {: c:str at0:n :}
   p en LOG-PATH {: e:str at1:n :}
   p ex LOG-PATH {: x:str at2:n :}
   tp 0<  at0 0< or  at1 0< or  at2 0< or if -1 exit then
   p STR:DATA st + {: sp:^ :}
   c  sp LE:U64@  sp 8 + LE:U64@  sp 16 + LE:U64@  STAMP-HOLDS? 0= if -1 exit then
   p tp
   [: p  at 8 +  c STR:LEN  en 8 +  e STR:LEN  HOLD-ENTRY  dup if drop  p rd LOG-FIELD drop READS-HOLD?  then ;]
   ['] HOLD-ACT
   [: x ex c at EXIT-STANDS? HOLD-REQUEST ;]
   PART-TAIL ;

: HOLD-EVENT ( str n n -- n )
   {: p:str at:n kind:n :}
   p at LOG-EVENT {: r:str s:str c:str at3:n :}
   at3 0<  s STR:LEN 0=  or if -1 exit then
   r  p STR:DATA CUR-ROOT$  STR:= 0= if -1 exit then
   s  p STR:DATA CUR-ROOT$  RESOLVE-UNDER {: a:str known:bool :}
   a c STR:= 0= if -1 exit then
   kind INPUT-PROVIDE = if c REG+ at3 exit then
   c REQUIRE-KNOWN? if at3 else -1 then ;

: OUTSIDE? ( -- bool )
   NEXT-REC @ MATCH expect
      outside OF true ENDOF
      requested OF false ENDOF
      resumed OF false ENDOF
   ;MATCH ;

: HOLD-RECORD ( str n -- n )
   {: p:str at:n :}
   p at LOG-CELL {: kind:n at1:n :}
   at1 0< if -1 exit then
   kind INPUT-PART = if p at1 HOLD-PART exit then
   OUTSIDE? 0= if -1 exit then
   kind INPUT-SKIP <>  kind INPUT-PROVIDE <>  and if -1 exit then
   p at1 kind HOLD-EVENT ;

: HOLD-OPEN ( -- )
   LOG-ROOTS BYTES-NEW
   -1 LOG-ROOT !  0 LOG-ROOT-U !  0 LOG-PART !  0 LOG-PART-U !  -1 LOG-REQ !
   construct expect outside NEXT-REC !
   REQUIRE-REG:SNAPSHOT ;

: HOLD-CLOSE ( -- ) REQUIRE-REG:RESTORE  LOG-ROOTS BYTES-DELETE ;

\ Each record from the log's start to q, which answers the offset past it, or -1 to end the walk; the offset the walk
\ ended at.
: EACH-RECORD ( str [ str n -- n ] -- n )
   {: p:str q :}
   0 begin dup 0 >=  over p STR:LEN <  and while
      p swap q execute
   repeat ;

\ Whether every record from the log's start holds and the machine ends outside at its end.
: HOLD-ALL ( str -- bool )
   {: p:str :}
   p ['] HOLD-RECORD EACH-RECORD
   p STR:LEN =  OUTSIDE?  and ;

\ A FILE-READ read's path with its stamp's cells to q; true for every read.
: FILE-SOURCE ( n str str [ str ^u8 -- ] -- bool )
   {: kind:n a:str b:str q :}
   kind COMPILE-READS:FILE-READ = if a b STR:DATA q execute then
   true ;

\ A part's record from past its kind: its source path with its stamp, then, when reads, each file its compile
\ read (COMPILE-READS:FILE-READ) with that file's stamp, to q; the offset past the record, -1 when the bytes end first.
: PART-SOURCES ( str n [ str ^u8 -- ] bool -- n )
   {: p:str at:n q reads:bool :}
   p at PART-FIELDS {: st:n en:n ex:n rd:n tp:n :}
   tp 0< if -1 exit then
   p at LOG-FIELD drop  p STR:DATA st +  q execute
   reads if p rd LOG-FIELD drop  [: q FILE-SOURCE ;] EACH-READ drop then
   p tp  [: drop 2drop true ;]  [: 2drop 2drop true ;]  [: 2drop 2drop true ;]  PART-TAIL ;

: RECORD-SOURCES ( str n [ str ^u8 -- ] bool -- n )
   {: p:str at:n q reads:bool :}
   p at LOG-CELL {: kind:n at1:n :}
   at1 0< if -1 exit then
   kind INPUT-PART = if p at1 q reads PART-SOURCES exit then
   p at1 LOG-EVENT {: _r:str _s:str _c:str past:n :}
   past ;

\ ---- linking an object ---------------------------------------------------------
\ What a link of an object PART-FRESH? passed applies it with: each reference's value (RESOLVE), the non-code entries.
variable LINK-FN                     \ the emission being linked's address: SOURCE-FUNS' at
variable LINK-EM                     \ that emission's number in this object, -1 for none
variable LINK-OWNER                  \ the record that emission makes, -1 for none

: LINK-CLEAR ( -- ) -1 LINK-EM !  -1 LINK-OWNER !  0 LINK-FN ! ;


\ The dictionary index a linked record reference (file, sum, count; ID-REF+) names: this part's
\ record by OWN-REC, an earlier part's by PLACE.
: ID-REC ( n n n -- n )
   {: file:n sum:n count:n :}
   file 0= if
      sum count OWN-REC {: o:n :}
      FILE-REC @ o + exit
   then
   file FILES-ENTRY sum count PLACE ;


\ A quotation reference's address (file, owner's sum and count, f), adding the edge to the owner's emission: f of the
\ copy being made, which has no shadow entry yet, or the host entry the shadow filed for it (OWNER-EM). A Wasm copy's
\ own function is its offset in the copy (OWN-FUNCTION), a host copy's its address.
: FN-ADDR ( n n n n -- n )
   {: file:n sum:n count:n f:n :}
   file sum count ID-REC {: r:n :}
   r LINK-OWNER @ = if
      FILE-EM @ LINK-EM @ + EM-EDGE+
      LINK-EM @ f OWN-FUN-AT {: off:n :}
      LINK-EM @ EM-ARCH CTARGET-ARCH:WASM CTARGET-ARCH:EQ if off exit then
      LINK-FN @ off +  exit
   then
   r OWNER-EM {: em:n :}
   em EM-EDGE+
   em f NSHADOW:FUNCTION-SOURCE@ ;


\ A reference's value, from RD-REF's tag and fields (CODE+ states them); 0 for none.
: RESOLVE ( n n n n n -- n )
   {: tag:n x:n y:n z:n w:n :}
   tag 0 = if
      x y z ID-REC {: r:n :}
      r REC-EDGE+  r XREF-REC XREF-START exit
   then
   tag 1 = if rbase x + exit then
   tag 2 = if x y z w FN-ADDR exit then
   tag TAG>KIND {: kind:n :}
   kind 0<> if
      x 0= if
         kind y z OWN-EXT {: e:n :}
         BUILT-EXTS-N @ e + DATA-EDGE+  e 0 EXT @ w + exit
      then
      x FILES-BUILT @ {: entry:n :}
      entry kind y z ENTRY-EXT {: b:n :}
      b DATA-EDGE+  b 4 BUILT-EXT @ w + exit
   then
   \ A tag-7 edge names the extent holding the address as the compile found it (OWN-DATA-REF+,
   \ ENTRY-DATA-REF+), none for an address in no extent.
   tag 7 = if
      x 0= if
         FILE-DP @ y + {: at:n :}
         at EXT-OF {: e:n :}
         e 0 >= if BUILT-EXTS-N @ e + DATA-EDGE+ then
         at exit
      then
      x BUILT-DP BUILT@ y + {: at:n :}
      at  x FILES-BUILT @  ENTRY-EXT-OF {: b:n :}
      b 0 >= if b DATA-EDGE+ then
      at exit
   then
   tag 4 = if true HOLDS-HEADER !  HEADER-EDGE+  BASE@ x + exit then
   0 ;


\ Record idx's flags cell, through the alias as habu2.f C-IMMEDIATE writes it.
: REC-FLAGS ( n -- ^n )
   XREF-REC BYTE-VIEW XREF-FLAGS-SLOT cells +
   REGION-ALIAS:DELTA-CELL HOST@ + CELL-VIEW ;


\ The saved flags into record idx's cell, which keeps its own name length and EXT:
\ RECORD+ saves the flags without them. It keeps its own DNAME-UNITS too, which
\ the import set with the units trailer it laid.
: SET-FLAGS ( n n -- )
   {: saved:n idx:n :}
   idx REC-FLAGS {: at:^ :}
   at @  DNAME-LEN-MASK DNAME-EXT or DNAME-UNITS or  and
   saved DNAME-UNITS invert and  or  at ! ;


\ The wordlist a role names (WORDLIST+); roles 3 and 4 are then the package's reference (file,
\ sum, count; ID-REC).
: ROLE-WID ( -- n )
   RD-U64 {: role:n :}
   role 0 = if BOOT:GLOBAL-WL exit then
   role 1 = if WL:PRIMITIVES exit then
   role 2 = if BOOT:NAMESPACE-WL exit then
   role 5 = if TYPES-WL exit then
   RD-U64 RD-U64 RD-U64 ID-REC XREF-REC {: rec:^ :}
   role 3 = if rec XREF-PKG-PUBLIC else rec XREF-PKG-PRIVATE then ;


\ Entry i, a package (RECORD+), as the next record.
: LINK-PACKAGE ( n -- )
   {: i:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-NAME {: a:str :}
   RD-U64 {: flags:n :}
   ROLE-WID drop
   RD-U64 {: own:n :}
   a  own 1 =  INTERPRETER:PACKAGE-RECORD {: want:n :}
   flags want SET-FLAGS ;


\ Entry i, a late private wordlist (LATE+), given to its package.
: LINK-PRIVATE ( n -- )
   {: i:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   file sum count ID-REC dup CHANGER+ INTERPRETER:PACKAGE-PRIVATE ;


\ Entry i, an earlier file's package this file sealed (SEAL+), sealed again.
: LINK-SEALED ( n -- )
   {: i:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   file sum count ID-REC dup CHANGER+ XREF-REC XREF:SEAL ;


\ Entry i, an alias (RECORD+), as the next record.
: LINK-ALIAS ( n -- )
   {: i:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-NAME {: a:str :}
   RD-U64 {: flags:n :}
   ROLE-WID {: wid:n :}
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   file sum count ID-REC {: src:n :}
   ndict@ {: want:n :}
   a src wid PUBLISH-ALIAS
   flags want SET-FLAGS
   EDGES-N @ {: start:n :}  src REC-EDGE+  want start REC-EDGES!
   \ An exported definer's alias of its does> clause carries no checker facts
   \ in a compile, so READ-ALIASES skips it.
   src 1 - XREF-DOES-COMPANION? if exit then
   ALIASES-N @ 2 + ALIASES-RESERVE
   want ALIASES-N @ ALIASES !  src ALIASES-N @ 1 + ALIASES !  2 ALIASES-N +! ;


EXPORT TFAM:ENTRY!
EXPORT TFAM:ENTRY-LINKED
EXPORT TFAM:ENTRY-NAME$
EXPORT TFAM:ENTRY-TEXT$
EXPORT TFAM:ENTRY?
EXPORT TFAM:TFAM-N@

\ Entry i, a type entry (RECORD+), as the next record; LINK-FACTS gives it its text.
: LINK-TYPE ( n -- )
   {: i:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-NAME {: a:str :}
   RD-U64 {: flags:n :}
   ROLE-WID {: wid:n :}
   ndict@ {: want:n :}
   TYPE-SOURCE {: src:n :}
   a src wid PUBLISH-ALIAS
   flags want SET-FLAGS
   EDGES-N @ {: start:n :}
   src 0 >= if src REC-EDGE+ then  want start REC-EDGES!
   ENTRY-LINKED ;

\ ---- linking code --------------------------------------------------------------
\ A definition's code entries: its record, its shadow emission as the compile filed it, and its
\ host copy placed and imported as a prepared body (NPUB:IMPORT-PENDING and its twins).

\ This object's emission e (CODE+) sealed in NEMIT over CODE-COPY: the object's bytes, as the
\ compile sealed them, with each address value written in. The answer is the entry of
\ the clause that patched the slot, 0 for none.
: NEMIT-FILL ( n -- n )
   {: e:n :}
   e EM-OFFS @  RD-OPEN
   RD-U64 {: s:n :}
   CODE-COPY BYTES@ 0 VEC:RESIZE
   RD-AT @ OBJ-PTR s >str CODE-COPY BYTES@ VEC:APPEND
   s RD-SKIP
   CODE-COPY BYTES@ BYTES$ STR:DATA {: copy:^ :}
   copy s >str  e EM-ARCH  NEMIT:OPEN
   RD-U64 0 ?do RD-U64 NEMIT:FUNCTION+ loop
   RD-U64 RD-U64 NEMIT:SHAPE!
   RD-U64 0 ?do
      RD-U64 RD-U64 {: site:n k:n :}
      RD-REF RESOLVE {: target:n :}
      k 0= if NEMIT:CALL else NEMIT:TAIL then {: nk:n :}
      site nk target 0 0 NEMIT:CALL-SITE+
   loop
   RD-U64 0 ?do
      RD-U64 RD-U64 {: site:n k:n :}
      RD-REF RESOLVE {: v:n :}
      k 0= if NEMIT:ADDR-CODE else NEMIT:ADDR-DATA then {: nk:n :}
      v  e EM-ARCH  copy  s  site  nk  ADDRESS!
      site nk v NEMIT:ADDR-SITE+
   loop
   RD-U64 {: p:n :}
   p 0 >= if
      RD-REF {: tag:n x:n y:n z:n w:n :}
      p NEMIT:PATCH-SLOT!
      tag 5 = if 0 else tag x y z w RESOLVE then
   else
      0
   then {: patch:n :}
   NEMIT:SEAL  patch ;


\ The function of this object's emission e, from 1, that starts off bytes in.
: DOES-FUN ( n n -- n )
   {: e:n off:n :}
   1 begin e over OWN-FUN-AT off <> while 1 + repeat ;


\ Steps trailer t as DISPATCH+ wrote it, each address step's bytes the address its
\ reference, read from offset at on, resolves to.
: RESOLVED-STEPS ( n str -- str )
   {: at:n t:str :}
   at RD-OPEN
   t [: 2drop  RD-REF RESOLVE ;] MAPPED-STEPS ;


\ Entry i, a definition (RECORD+), as the next record, placed and published, a KIND-DOES entry after it its companion;
\ its emission is the file's next, since each earlier MAKE-DEF of the piece published its COPIES. A cross build's
\ target copy e is filled and taken first, then the host copy h, which the build's process runs.
: MAKE-DEF ( n -- )
   {: i:n :}
   NSHADOW:EMISSIONS FILE-EM @ - {: e:n :}
   e COPIES + 1 - {: h:n :}
   i ENTRY-OFFS @  RD-OPEN
   RD-U64 drop
   RD-NAME {: a:str :}
   RD-U64 {: flags:n :}
   ROLE-WID {: wid:n :}
   RD-REF {: tag:n x:n y:n z:n w:n :}
   RD-NAME {: steps:str :}
   RD-AT @ {: refs:n :}
   i 1 + ENTRIES-N @ < if i 1 + ENTRY-OFFS @ OBJ@ KIND-DOES = else false then {: does:bool :}
   does if
      i 1 + ENTRY-OFFS @  RD-OPEN
      RD-U64 drop  SKIP-NAME  RD-U64  ROLE-WID drop  RD-U64
   else
      0 0
   then {: dflags:n off:n :}
   does if e off DOES-FUN else 0 then {: j:n :}
   does if h j OWN-FUN-AT else 0 then {: hoff:n :}
   ndict@ {: want:n :}
   a a wid  flags  DKIND:MASK DNAME-CELL or DNAME-ALLOC or DNAME-BUFFER or  and  INTERPRETER:DEF-RECORD
   NPUB:NEXT-SLOT {: fn:n :}
   fn LINK-FN !  want LINK-OWNER !
   h e <> if
      e LINK-EM !
      EDGES-N @ {: t-start:n :}
      e NEMIT-FILL drop
      FILE-EM @ e +  t-start EM-EDGES!
      does if j NSHADOW:TAKE-DOES else NSHADOW:TAKE then
      NEMIT:CLEAR
   then
   h LINK-EM !
   EDGES-N @ {: em-start:n :}
   h NEMIT-FILL {: patch:n :}
   NPUB:NEMIT-UNITS {: offs:str :}
   NEMIT:SHAPE {: in:n out:n :}
   FILE-EM @ h +  em-start EM-EDGES!
   EDGES-N @ {: start:n :}
   does if j NSHADOW:TAKE-HOST-DOES else NSHADOW:TAKE-HOST then
   fn NSHADOW:SOURCE-FUNS
   NEMIT:CLEAR
   want NSHADOW:PUBLISH
   \ As the does> primitive's patch: PATCH then writes the slot as a branch to the clause.
   patch 0<> if want patch NSHADOW:PATCH-DOES then
   CODE-COPY BYTES@ BYTES$ STR:DATA {: copy:^ :}
   \ The call targets and chains already hold host values, so both resolvers answer what they get;
   \ the host runs every unit, so each site is written.
   NSHADOW:EMISSIONS 1 -  copy  fn  [: ;] [: ;] [: 2drop true ;]  NATIVE:PATCH
   h EM-OFFS @ {: at:n :}
   at OBJ@ {: s:n :}
   does if
      copy s >str false hoff offs in out NPUB:IMPORT-PENDING-DOES
   else
      tag 5 <> if
         copy s >str false  tag x y z w RESOLVE  offs in out NPUB:IMPORT-PENDING-DEFER
      else steps STR:LEN 0<> if
         copy s >str false  refs steps RESOLVED-STEPS  offs in out NPUB:IMPORT-PENDING-COPY
      else
         copy s >str false offs in out NPUB:IMPORT-PENDING
      then then
   then drop
   INTERPRETER:DEF-RESET
   \ After publication, as PENDING-CK rejects IMM and INT on a pending entry; it also restores the
   \ wide bit the imports were given false for.
   flags want SET-FLAGS
   FILE-EM @ e + COPY-EDGES+  want start REC-EDGES!
   does if
      dflags want 1 + SET-FLAGS
      EDGES-N @ {: does-start:n :}
      FILE-EM @ e + COPY-EDGES+  want 1 + does-start REC-EDGES!
   then
   LINK-CLEAR ;


\ MAKE-DEF; a throw drops an emission not yet filed and passes on: the build then fails, and its close drops the
\ filed shadow emissions (NSHADOW:CLOSE), the records and the code (FORGET-SPACE).
: LINK-DEF ( n -- )
   [: dup MAKE-DEF ;] catch {: i:n rc:n :}
   rc 0<> if NEMIT:CLEAR  NSHADOW:ABANDON  LINK-CLEAR  rc throw then ;

\ ---- linking data --------------------------------------------------------------
\ An xt cell's value is a code address the link writes with xt!.
CAST: >XT ( n -- [ -- ] )
CAST: >XT-CELL ( ^n -- ^[ -- ] )

\ v into the cell at address at, stored and marked as the compile's word for the kind did.
: PUT-CELL ( n n n -- )
   {: v:n kind:n at:n :}
   at SPACE-ADDR CELL-VIEW {: p:^ :}
   kind 0 = if v >XT  p >XT-CELL  xt! exit then
   kind 1 = if v p ptr-cell! exit then
   kind 2 = if p scratch-cell-mark exit then
   v p ! ;


\ A pass over the object's extents at FILE-DP plus their starts: 0 copies bytes, 1 puts cells (PUT-CELL) and keeps
\ extent i's references as EXT-EDGES of build-table entry BUILT-EXTS-N plus i to be, 2 adopts strings (INTERN:ADOPT).
: LINK-EXTENTS ( n -- )
   {: pass:n :}
   EXTS-AT @  RD-OPEN
   RD-U64 {: x:n :}
   x 8 * RD-SKIP
   x 0 ?do
      EXTS-AT @ 8 + i 8 * + OBJ@  FILE-DP @ + {: at:n :}
      RD-U64 24 RD-SKIP RD-U64 {: kind:n stored:n :}
      RD-AT @ {: bytes:n :}
      stored RD-SKIP
      \ An extent that stores none stays zero, as the space past DP is: DP only grows within a build.
      pass 0 = if  bytes OBJ-PTR  at SPACE-ADDR  stored BYTE-COPY  then
      pass 2 =  kind 2 =  and if  at 8 + SPACE-ADDR INTERN:ADOPT  then
      EDGES-N @ {: start:n :}
      RD-U64 0 ?do
         RD-U64 RD-U64 {: off:n ck:n :}
         RD-REF {: tag:n rx:n ry:n rz:n rw:n :}
         pass 1 = if  tag rx ry rz rw RESOLVE  ck  at off +  PUT-CELL  then
      loop
      pass 1 = if  BUILT-EXTS-N @ i +  start EXT-EDGES!  then
   loop ;


\ The object's DATA at here (LINK-EXTENTS' three passes), then its stores, after the file's entries. The caller first
\ sets FILE-DP to here's address, as MARKS does.
: LINK-DATA ( -- )
   LINK-CLEAR
   DATA-AT @ OBJ@ {: d:n :}
   d allot
   0 LINK-EXTENTS  1 LINK-EXTENTS  2 LINK-EXTENTS
   EDGES-N @ {: start:n :}
   STORES-AT @  RD-OPEN
   RD-U64 0 ?do
      RD-REF {: ctag:n cx:n cy:n cz:n cw:n :}
      RD-U64 RD-U64 {: kind:n v:n :}
      RD-REF {: tag:n x:n y:n z:n w:n :}
      HOLDS-HEADER @ {: held:bool :}  EDGES-N @ {: edges:n :}
      ctag cx cy cz cw RESOLVE {: at:n :}
      held HOLDS-HEADER !  edges EDGES-N !        \ the store's cell, as STORES+ keeps it
      kind 3 = if v else tag x y z w RESOLVE then  kind  at  PUT-CELL
      at HSTORE+  at STORER+
   loop
   BUILT-N start ENTRY-EDGES! ;


\ Entry i of the read object linked by its kind; a KIND-DOES entry went with the KIND-DEF before it.
: LINK-ENTRY ( n -- )
   {: i:n :}
   i ENTRY-OFFS @ OBJ@ {: kind:n :}
   kind KIND-DEF = if i LINK-DEF exit then
   kind KIND-PACKAGE = if i LINK-PACKAGE exit then
   kind KIND-ALIAS = if i LINK-ALIAS exit then
   kind KIND-PRIVATE = if i LINK-PRIVATE exit then
   kind KIND-SEALED = if i LINK-SEALED exit then
   kind KIND-TYPE = if i LINK-TYPE then ;


\ A facts entry's record (file, sum, count; ID-REF+) as a dictionary index: hb's, the index, for HB-FILE; else a link's by
\ ID-REC, a compile's by PART-REC for file 0, else by PLACE at REFS' entry, which starts with the part's key.
: FACT-REC ( bool n n n -- n )
   {: read:bool file:n sum:n count:n :}
   file HB-FILE = if sum exit then
   read if file sum count ID-REC exit then
   file 0= if  sum count PART-REC  else
      REFS BYTES@ BYTES$ STR:DATA  file 1 - FILES-ENTRY-BYTES * +  sum count PLACE
   then ;

\ A retirement entry: a link retires its record again (XREF:RETIRE) in the compile's order (DUE!), so both see one
\ wordlist; either way an earlier piece's or hb's record counts as changed by this piece (CHANGER+).
: LINK-RETIRED ( bool -- )
   {: read:bool :}
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   RD-U64 drop
   read file sum count FACT-REC {: r:n :}
   read if r XREF-REC XREF:RETIRE then
   file 0<> if r CHANGER+ then ;

EXPORT CHECK:FACTS!

\ A record's text held again for it. An earlier file's record's text, which an
\ amender wrote again, also changes that record and is read back.
: LINK-TEXT ( bool -- )
   {: read:bool :}
   RD-U64 RD-U64 RD-U64 {: file:n sum:n count:n :}
   RD-NAME {: a:str :}
   read file sum count FACT-REC {: r:n :}
   file 0= if a r FACTS! exit then
   r CHANGER+
   a r FACTS!
   read if a r READ-FACTS then ;


\ The FACTS replay: the offset in OBJECT of the next entry and the entries left; for a link, the entries through the next
\ retirement entry (0 when none) and that entry's count of the part's records made before it.
variable REPLAY-AT
variable REPLAY-LEFT
variable DUE-FACTS
variable DUE-MADE

: REPLAY-FROM ( -- ) FACTS-AT @ 8 + REPLAY-AT !  FACTS-AT @ OBJ@ REPLAY-LEFT ! ;


\ DUE-FACTS and DUE-MADE for the first retirement entry from REPLAY-AT on.
: DUE! ( -- )
   0 DUE-FACTS !
   REPLAY-AT @  REPLAY-LEFT @ 0 ?do
      {: at:n :}
      at OBJ@ HELD-RETIRED = if
         i 1 + DUE-FACTS !  at 32 + OBJ@ DUE-MADE !  unloop exit
      then
      at FACT-ENTRY drop
   loop drop ;


EXPORT CHECK:HELD-LAID
EXPORT CHECK:LAY-FACTS

\ The FACTS entry at the reader held again.
: REPLAY-FACT ( bool -- )
   {: read:bool :}
   RD-U64 {: ix:n :}
   ix HELD-RETIRED = if read LINK-RETIRED exit then
   ix HELD-AMENDED = if read LINK-TEXT exit then
   RD-NAME {: a:str :}
   ix HELD-LAID = if a LAY-FACTS then
   ix HELD-UNDEFINE =  read  and if a READ-UNDEFINE then ;


\ The next n FACTS entries held again. The reader opens at REPLAY-AT: MAKE-DEF reopens it per entry.
: REPLAY-FACTS ( bool n -- )
   {: read:bool n:n :}
   REPLAY-AT @  RD-OPEN
   n 0 ?do read REPLAY-FACT loop
   RD-AT @ REPLAY-AT !  n negate REPLAY-LEFT +! ;


\ Every FACTS entry through the last retirement the compile held with no more of the part's records
\ made than the link has made, in entry order; the entries after it may name records not made yet.
: REPLAY-DUE ( -- )
   begin
      DUE-FACTS @ 0 > if  DUE-MADE @  ndict@ FILE-REC @ -  <=  else false then
   while
      true DUE-FACTS @ REPLAY-FACTS  DUE!
   repeat ;


\ An entry that makes no record: a late private wordlist, a seal, a does> companion.
: RECORDLESS? ( n -- bool )
   ENTRY-OFFS @ OBJ@ {: kind:n :}
   kind KIND-PRIVATE =  kind KIND-SEALED =  or  kind KIND-DOES =  or ;

\ The entries in order, each record's after the FACTS entries due before it (REPLAY-DUE), so a retirement precedes records
\ made after it and follows a RECORDLESS? entry made before it; then the data. LINK-FACTS replays the rest.
: LINK-OBJECT ( -- )
   LINK-CLEAR
   0 ALIASES-N !
   REPLAY-FROM  DUE!
   ENTRIES-N @ 0 ?do  i RECORDLESS? 0= if REPLAY-DUE then  i LINK-ENTRY  loop
   LINK-DATA ;


EXPORT CHECK:PLACE-FACTS

\ FACTS replayed, then placed at here with the rest the file held: a link replays the entries LINK-OBJECT left; a cold
\ build, which applied them as it held them, replays every entry. Cold and warm builds lay one text.
: LINK-FACTS ( bool -- )
   {: read:bool :}
   read 0= if REPLAY-FROM then
   read REPLAY-LEFT @ REPLAY-FACTS
   FILE-HELD @ PLACE-FACTS ;

\ ---- the open ------------------------------------------------------------------
\ Installed while IMAGE-BASE-CELL is 0, so its xt! stores reach hb's own cells and declare none.
: INSTALL-LOOP ( -- )
   INTERPRETER:INSTALL-EVALUATE
   INTERPRETER:INSTALL-CREATE ;

\ Lays the boot's address-cell header, so EMIT-MARK records address cells in the
\ space; it and its cap's entries lie at hb's offsets, below the target's DATA-START.
: LAY-ADDRESS-HEADER ( -- )
   RELOC:XTCELL-END LAYOUT-START > if E-HEAP-STORE throw then
   RELOC:XTCELL-N-CELL {: h:n :}
   0 h SPACE-AT !
   ADDRESS-CELLS:MAGIC h ADDRESS-CELLS:MAGIC-FIELD + SPACE-AT !
   ADDRESS-CELLS:BOOT-OFF h ADDRESS-CELLS:BASE-FIELD + SPACE-AT !
   ADDRESS-CELLS:BOOT-CAP h ADDRESS-CELLS:CAP-FIELD + SPACE-AT !
   0 h ADDRESS-CELLS:MODE-FIELD + SPACE-AT ! ;

\ The space, with ROUTED-BYTES below BASE: the band where hb's routed header stores mark their
\ cells (habu2.f ROUTE-HEADER), the linker's own; no object, image or program holds it. The span
\ replaces hb's own reservation from there up to hb's DP ceiling, cut to the mapping alignment so
\ the page holding main's lowest task variable stays hb's.
: MAP ( -- )
   DATA-N BUILD-OFF + {: base:n :}
   base ROUTED-BYTES - {: lo:n :}
   BOOT:DP-CEILING-CELL HOST@ PROT-PAGE-MAX negate and {: hi:n :}
   DP-CELL HOST@ lo > if
      s" E-DATA-SPACE" REJECTION:OPEN
      s" hb's own data ends at hb's data +" REJECTION:EMIT-STR
      DP-CELL HOST@ DATA-N - REJECTION:EMIT-U
      s" , past +" REJECTION:EMIT-STR  lo DATA-N - REJECTION:EMIT-U
      s" , where the linker's space starts" REJECTION:EMIT-STR
      REJECTION:HELP
      s" load less into hb before the build, or raise BUILD-OFF in src/habu/layout.f"
      REJECTION:EMIT-STR
      REJECTION:SAVE  E-DATA-SPACE REJECTION:PASS
   then
   lo  hi lo -  RENEW 0= if hi lo - s" the linker's space" REJECTION:MAP-PASS then
   data-base BYTE-VIEW BUILD-OFF + NULLABLE:SOME BASE !  hi base - SPACE-SIZE !
   SPACE-BASE ROUTED-BYTES -  hi lo -  OS-MEMORY:WATCH drop
   construct step mapped PROGRESS !
   LAY-ADDRESS-HEADER ;

\ hb's native shadow, or a cross build's for the target's code.
: SHADOW ( -- )
   TARGET @ RTARGET:NATIVE-BINDING {: b:CBIND:binding :}
   b CBIND:TARGET@ CTARGET:ARCH@ dup EVEN-ARCH !  ODD-ARCH !
   CROSS? if  RTARGET:HOST-TARGET RTARGET:NATIVE-BINDING CBIND:TARGET@ CTARGET:ARCH@ ODD-ARCH !  then
   b  CROSS? if NSHADOW:OPEN else NSHADOW:OPEN-NATIVE then
   construct step shadowed PROGRESS ! ;

\ The flags cell of hb's newest record: an `immediate` before the space's first
\ definition sets it.
: NEWEST-FLAGS ( -- ^n ) FIRST-REC @ 1- REC-FLAGS ;

\ EXITED, set after its definition: SAVE adds it, and it adds itself again.
TYPED-VARIABLE EXITER [ -- ]

: SAVE ( -- )
   EXITER @ AT-EXIT:ADD
   NEWEST-FLAGS @ SAVED-FLAGS !
   DP-CELL HOST@ SAVED-DP !
   BOOT:DP-FLOOR-CELL HOST@ SAVED-FLOOR !
   BOOT:DP-CEILING-CELL HOST@ SAVED-CEILING !
   DPHW-CELL HOST@ SAVED-DPHW !
   DATA-FLOOR-CELL HOST@ SAVED-DATA-FLOOR !
   BOOT:GLOBAL-WL-CELL HOST@ SAVED-GLOBAL-WL !
   BOOT:NAMESPACE-WL-CELL HOST@ SAVED-NAMESPACE-WL !
   BOOT:TYPES-WL-CELL HOST@ SAVED-TYPES-WL !
   COMMA-RUN-CELL HOST@ SAVED-COMMA-RUN !
   COMMA-END-CELL HOST@ SAVED-COMMA-END !
   COMMA-BASE-CELL HOST@ SAVED-COMMA-BASE !
   POINTER-STORAGE:DATUM-CELL HOST@ SAVED-DATUM !
   LASTC-CELL HOST@ SAVED-LASTC !
   data-base BYTE-VIEW GENIO-ABI:OUT-CELL +  SAVED-ROUTING
   GENIO-ABI:END GENIO-ABI:OUT-CELL - BYTE-COPY
   data-base BYTE-VIEW POLICY-NDICT-CELL +  SAVED-POLICY  POLICY-BAND-BYTES BYTE-COPY
   SOURCE-ROOT:POLICY-ROOT@ {: root:str :}
   root STR:LEN SAVED-ROOT-RESERVE
   root STR:DATA  0 SAVED-ROOT  root STR:LEN BYTE-COPY
   root STR:LEN SAVED-ROOT-U !
   get-current SAVED-CURRENT ! ;

\ DATA-FLOOR-CELL is an offset from hb's data-base (layout.f). The wordlists
\ come before any host cell moves: `wordlist` throws E-OVERLAY-OPEN in a replay.
: MOVE-IN ( -- )
   WIDN-CELL HOST@ SAVED-WIDN !
   wordlist wordlist negate wordlist {: global:n ns:n types:n :}
   ndict@ FIRST-REC !
   SAVE
   BASE@ LAYOUT-START + {: start:n :}
   start DP-CELL HOST!
   start BOOT:DP-FLOOR-CELL HOST!
   BASE@ ALLOT-BOUND + BOOT:DP-CEILING-CELL HOST!
   0 DPHW-CELL HOST!
   0 LASTC-CELL HOST!
   0 POINTER-STORAGE:DATUM-CELL HOST!
   start DATA-N - DATA-FLOOR-CELL HOST!
   global BOOT:GLOBAL-WL-CELL HOST!
   ns BOOT:NAMESPACE-WL-CELL HOST!
   types BOOT:TYPES-WL-CELL HOST!
   global CUR-CELL HOST!
   construct step moved PROGRESS ! ;

EXPORT CHECK:STORES-OPEN

: CHECK-IN ( -- )
   SAVED-CEILING @ STORES-OPEN
   construct step checked PROGRESS ! ;

\ The build's registry starts empty, the loader logs each act, which a compiling file's object carries (ACTS+), and
\ INTERPRETER logs each word run (RAN+) and each declaration's place (DECL$).
: REQUIRE-FRESH ( -- )
   REQUIRE-REG:SNAPSHOT  SOURCE-EVENT:RESET SOURCE-EVENT:ON  0 LOGGED-EV !  INTERPRETER:LOG-BUILD
   construct step required PROGRESS ! ;

\ `[: execute ;]` here is E-EXEC-OPAQUE-XT; a quotation parameter is typed.
: RUN-UNIT ( n n [ n n -- ] -- ) execute ;

\ Fails the build once a rejection was sent since the open, caught or kept without a throw; its record is out.
: SENT-CK ( -- )
   REJECTION:SENT OPEN-SENT @ <> if E-FAILED throw then ;

\ Fails the build, caught from then on, with the rejection of a caught text that failed and left words or
\ data, carried by its throw; a caught text that left nothing and sent no rejection links, its rejection dropped.
: CAUGHT-CK ( -- )
   SENT-CK
   REJECTION:PENDING-FAILS? if
      construct step caught PROGRESS !
      E-FAILED REJECTION:PASS-PENDING
   then
   REJECTION:DROP-PENDING ;

\ nested: a load another file's load requested, or a compiling file's tail. DP given back while open
\ was given back outside the build's files (END-CK rejects it in one); DPHW-CELL stays nonzero to the close.
: GOING ( bool -- )
   {: nested:bool :}
   PROGRESS @
   MATCH step
      none OF E-COMP-STATE throw ENDOF
      mapped OF E-COMP-STATE throw ENDOF
      shadowed OF E-COMP-STATE throw ENDOF
      moved OF E-COMP-STATE throw ENDOF
      checked OF E-COMP-STATE throw ENDOF
      required OF E-COMP-STATE throw ENDOF
      objects OF E-COMP-STATE throw ENDOF
      routed OF E-COMP-STATE throw ENDOF
      open OF
         CAUGHT-CK
         DPHW-CELL HOST@ 0<> if
            s" E-FAILED" REJECTION:OPEN
            s" data space was given back outside the build's files" REJECTION:EMIT-STR
            REJECTION:HELP
            s" keep allot non-negative, and let no failure a text catches leave data behind" REJECTION:EMIT-STR
            EXIT-STATUS:REJECTED REJECTION:STOP
         then
      ENDOF
      loading OF nested 0= if E-COMP-STATE throw then ENDOF
      returned OF E-COMP-STATE throw ENDOF
      failed OF
         SENT-CK
         E-FAILED REJECTION:PASS-PENDING
      ENDOF
      caught OF SENT-CK E-FAILED REJECTION:PASS-PENDING ENDOF
   ;MATCH ;


\ The checker reads the file's aliases after its records' texts, which their sources may be.
: READ-ALIASES ( -- )
   ALIASES-N @ 0 ?do  i ALIASES @  i 1 + ALIASES @  READ-ALIAS  2 +loop ;


EXPORT CHECK:TYPE-END
EXPORT CHECK:VREC-N

\ As a file's load or its piece after a request starts; no request no part made started it until LOAD sets TOP-EV.
\ After an unclean cut (NEST) ENTRY-ROOT is the requested file's root, but that part is UNLINKABLE, so its INPUT never
\ holds it.
: MARKS ( -- )
   -1 TOP-EV !
   ndict@ FILE-REC !  HELD-FACTS FILE-HELD !  0 RETIRED-N !  false HOLDS-HEADER !
   TFAM-N@ FILE-TFAM !  TYPE-END FILE-TYPES !  VREC-N @ FILE-VRECS !
   NSHADOW:TRIM  NSHADOW:RECORDS FILE-SHADOW !  NSHADOW:EMISSIONS FILE-EM !
   POINTER-STORAGE:ALIGN-APART here PTR>N FILE-DP !
   WIDN-CELL HOST@ FILE-WID !     \ hb's DATA, where namespace-record and namespace-private mint ids
   SOURCE-EVENT:COUNT FILE-EVENT !  INTERPRETER:RUN-COUNT FILE-RUN !  INTERPRETER:DECL-COUNT FILE-DECL !
   ENTRY-ROOT BYTES@ 0 VEC:RESIZE  SOURCE-ROOT:CURRENT$ ENTRY-ROOT BYTES@ VEC:APPEND ;

\ The loader's log event of the request no part made that loads the path, as LOAD starts: the newest event, an
\ include or a require the registry did not hold for the path; -2 when it is not one.
: TOP-REQUEST ( str -- n )
   {: path:str :}
   SOURCE-EVENT:COUNT 1 - {: ev:n :}
   ev 0< if -2 exit then
   ev SOURCE-EVENT:KIND@ SOURCE-EVENT:KIND-INCLUDED =
   ev SOURCE-EVENT:REQUIRE?  ev SOURCE-EVENT:STATE@ SOURCE-EVENT:STATE-FRESH =  and  or
   ev SOURCE-EVENT:PATH@ path STR:=  and  if ev else -2 then ;


\ The scope a build's top-level file starts in: no package or part open, the build's global
\ wordlist current (MOVE-IN) and no `using` open. A compile's records, sections and lookups
\ follow the scope, which an object does not record, and a link opens no package: so a file
\ links only when its load starts in this scope, and a file with a piece that starts or ends
\ in another (a package it leaves open, a request inside a package) is UNLINKABLE.
: TOP-SCOPE? ( -- bool )
   PKG-REC-CELL HOST@ 0=  get-current BOOT:GLOBAL-WL =  and  USE-DEPTH-CELL HOST@ 0=  and ;

: SCOPE-CK ( -- ) TOP-SCOPE? 0= if true UNLINKABLE ! then ;


\ The current file requires the file of the path spelled s under root, which the registry holds.
: LINK-REQUIRE ( str str -- ) {: s:str root:str :}
   s  s root ACT-ID  REQUIRES:EDGE ;

\ The piece's acts (SKIP-ACTS), each under the root it was spelled in: a provide applied through `provided`; a
\ require, whose path PART-FRESH? found the registry holding, records the edge its compile recorded, none for text a
\ word evaluated.
: LINK-ACTS ( -- )
   ACTS-AT @  RD-OPEN
   RD-U64 0 ?do
      RD-U64 {: kind:n :}
      RD-NAME RD-NAME {: a:str root:str :}
      kind SOURCE-EVENT:KIND-PROVIDED = if
         root SOURCE-ROOT:CURRENT$ STR:= if
            a provided
         else
            root [: a provided ;] SOURCE-ROOT:WITH
         then
      else kind SOURCE-EVENT:KIND-REQUIRED = if
         a root LINK-REQUIRE
      then then
   loop ;


\ The linked part's word times, from OBJECT's TIMES (PIECE-CK), into WORD-TIMES by its records.
: LINKED-TIMES ( -- )
   TIMES-AT {: at:n :}
   at OBJ@ {: n:n :}
   FILE-REC @ n + WORD-TIMES-RESERVE
   n 0 ?do  at 8 +  i WORD-BYTES * +  OBJ@  FILE-REC @ i +  WORD-TIMES !  loop ;


\ After INPUT!: true once part FILE-PART checked (PART-FRESH?), linked and joined BUILT; false, applying nothing, when
\ it does not.
: LINK-PART ( -- bool )
   PART-FRESH? dup if
      LINK-OBJECT  BUFFER-RECS+  LINKED-TIMES  true LINK-FACTS  READ-ALIASES  LINK-ACTS
      here PTR>N FILE-END !
      PIECE-TIME PIECE-STORES-TIME BUILT+
      INPUTS+
   then ;

\ The root the linked object's compile left (INPUT's exit root) made current, as its ROOT! made it then, so the
\ request REPLAY loads and the next part resolve from it.
: LINK-ROOT ( -- )
   1 INPUT-AT FIELD$ {: x:str :}
   x SOURCE-ROOT:CURRENT$ STR:= 0= if x SOURCE-ROOT:ROOT! then ;


EXPORT CHECK:LINEAR?
EXPORT CHECK:LINEAR-ENTRY
EXPORT CHECK:TYPE-NAME$
EXPORT CHECK:LINEAR-TEXT$
EXPORT CHECK:CT-ENTRY!
EXPORT CHECK:VREC-ENTRY@
EXPORT CHECK:VREC-ENTRY!
EXPORT CHECK:VREC-NAME$
EXPORT CHECK:RECORD-TEXT$

\ A type entry for each family, linear type and value record the piece
\ declared and read from none; its name sits at CP, so `here` stays.
: TYPE-ENTRIES ( -- )
   TFAM-N@ FILE-TFAM @ ?do
      i ENTRY? 0= if
         ndict@ {: ix:n :}
         i ENTRY-NAME$ TYPE-SOURCE TYPES-WL PUBLISH-ALIAS
         i ENTRY-TEXT$ ix FACTS!
         i ix ENTRY!
      then
   loop
   TYPE-END FILE-TYPES @ ?do
      i LINEAR? if
         i TYPE-NAME$ LINEAR-ENTRY 0 < if
            ndict@ {: ix:n :}
            i TYPE-NAME$ TYPE-SOURCE TYPES-WL PUBLISH-ALIAS
            i LINEAR-TEXT$ ix FACTS!
            ix i CT-ENTRY!
         then
      then
   loop
   VREC-N @ FILE-VRECS @ ?do
      i VREC-ENTRY@ 0= if
         ndict@ {: ix:n :}
         i VREC-NAME$ TYPE-SOURCE TYPES-WL PUBLISH-ALIAS
         i RECORD-TEXT$ ix FACTS!
         ix i VREC-ENTRY!
      then
   loop ;


EXPORT REJECTION:EXIT-FILE!

\ Calls the space's exit runner until a call returns: the first code an action ended with, or 0. A record an action
\ opens is placed at the file whose part ends or is undone, which registered it: NEST runs them before a require.
: SPACE-EXIT ( -- n )
   EXIT-HOOK-CELL SPACE-AT @ {: hook:n :}
   hook 0= if 0 exit then
   FILE-PATH FILE-PATH-N @ >str EXIT-FILE!
   0 begin  hook >XT catch dup 0<> while
      over 0= if swap then drop
   repeat
   drop
   s" " EXIT-FILE! ;

\ The part's exit actions, then E-FAILED (a rejection sent, a caught text that left words or data), then the
\ rejection of DP moved back, then of a live task; all before READS-KEEP, so no task reads after the part's reads are kept.
: END-CK ( -- )
   SPACE-EXIT {: rc:n :}
   rc 0<> if rc throw then
   CAUGHT-CK
   DPHW-CELL HOST@ 0<> if
      s" E-FAILED"  s" the file gave back data space"
      s" keep allot non-negative, and let no failure a text catches leave data behind" REJECT-FILE
   then
   TASKS-LIVE-CELL HOST@ OPEN-TASKS @ > if
      s" E-LIVE-TASK"
      s" a task is still running at the file's end, so the file's object would hold data the task can still change"
      s" end or join every task the file starts before the file ends" REJECT-FILE
   then ;


\ The piece's checks, then PIECES (PIECE+, which resets scratch): E-STORE (CHECK-EARLIER, FIND-STORES),
\ E-WORDLIST for an id no record holds.
: PIECE-END ( n -- )
   {: req:n :}
   NSHADOW:TRIM
   FILE-HELD @ AMENDED   \ the facts its amenders changed
   TYPE-ENTRIES
   req 0< if SOURCE-ROOT:END-TYPES then   \ a request's part keeps its nodes through the request
   POINTER-STORAGE:ALIGN-APART here PTR>N FILE-END !
   FILE-END @ DATA-N - FIXED-LAYOUT:DATA-LOW >= if true UNLINKABLE ! then
   RETIRED!  CHECK-EARLIER  FIND-STORES
   STORED-N @ 0 ?do i STORED @ dup HSTORE+ STORER+ loop
   WIDN-CELL HOST@ FILE-WID @ -  MINTED {: ids:n held:n :}
   ids held > if E-WORDLIST throw then
   req PIECE+  RAN+ ;


EXPORT CHECK:DROP-FACTS

\ Part FILE-PART's texts placed from OBJECT, as a link places them, then its BUILT entry with time t.
: PIECE-PLACE ( n -- )
   {: t:n :}
   FILE-HELD @ DROP-FACTS  false LINK-FACTS
   here PTR>N FILE-END !          \ the piece's span ends after its texts
   t PIECE-STORES-TIME BUILT+ ;


\ SPELL-HIT of the record's name, and of a type entry's tail as REC-NAME+ files it.
: REC-HIT ( n -- )
   {: idx:n :}
   idx XREF-REC XREF-NAME$ {: a:str :}
   a STR:LEN 0= if exit then
   a NAME-SUM SPELL-HIT
   idx XREF-REC XREF-WORDLIST TYPES-WL <> if exit then
   a TAIL-NAME {: t:str :}
   t STR:LEN 0<> if t NAME-SUM SPELL-HIT then ;

\ REC-HIT of every record the piece made: a definer may derive a record's name, which no
\ source spells, so a live word of that name makes the object not hold.
: SPELL-MADE ( -- )
   ndict@ FILE-REC @ ?do i REC-HIT loop ;

\ A name the part looked up in wordlist wid: a retired wordlist's lookup makes the part never link,
\ and a package's private wordlist's lookup opens the package for the name's hit.
: SPELL-LOOKUP ( str n -- )
   {: s:str wid:n :}
   wid WL:RETIRED =  wid WL:RETIRED-NAMESPACE =  or if true UNLINKABLE ! then
   wid WORDLIST-PACKAGE {: pkg:n hit:bool :}
   hit if
      pkg XREF-REC XREF-PKG-PRIVATE wid = if
         pkg XREF-REC XREF-NAME$ TOP-NAME NAME-SUM SPELL-OPEN
      then
   then
   s NAME-SUM SPELL-HIT ;

\ The compiling part's NAMES as it ends, before PIECE-END: its source from FILE-OFF and its texts and
\ looked-up names, all twice when it has texts so each sees every package one opens, then the records it made.
: PART-NAMES ( n -- )
   {: end:n :}
   HITS-CLEAR
   FILE-SRC @ STR:DATA FILE-OFF @ +  end FILE-OFF @ - >str {: src:str :}
   src SPELLED
   PART-TEXTS BYTES@ BYTES$ {: p:str :}
   2 0 do
      i 1 =  p STR:LEN 0 >  and if src SPELL-TEXT then
      0 begin dup p STR:LEN < while
         {: at:n :}
         p STR:DATA at + LE:U64@  p STR:DATA at + 8 + LE:U64@  p STR:DATA at + 16 + LE:U64@ {: kind:n u:n v:n :}
         kind COMPILE-READS:NAME-READ = if
            p STR:DATA at + 24 + u >str  p STR:DATA at + 24 + u + LE:U64@ SPELL-LOOKUP
         else
            p STR:DATA at + 24 + u >str SPELL-TEXT
         then
         at 24 + u + v + 7 + 8 / 8 *
      repeat drop
   loop
   SPELL-MADE
   NAMED! ;


\ INPUT-STAMP's three cells, which a requested file's load overwrites.
: STAMP@ ( -- n n n )
   INPUT-STAMP LE:U64@  INPUT-STAMP 8 + LE:U64@  INPUT-STAMP 16 + LE:U64@ ;

: STAMP! ( n n n -- )
   INPUT-STAMP 16 + LE:U64!  INPUT-STAMP 8 + LE:U64!  INPUT-STAMP LE:U64! ;


\ Loads the request linked part FILE-PART ends with by a nested LOAD, as a link does; answers the next part's offset.
\ The entry is read first: the requested file's load reuses OBJECT and REQ-PATH.
: REPLAY ( -- n )
   REQ-FIELDS {: kind:n spelled:n loaded:n :}
   REQ-RESUME {: resume:n :}
   REQ-PATH BYTES@ 0 VEC:RESIZE  spelled FIELD$ REQ-PATH BYTES@ VEC:APPEND
   STAMP@ {: s:n ns:n size:n :}
   FILE-PART @ {: part:n :}
   true PUSH-KEY
   kind REQ-PATH BYTES@ BYTES$ ['] SOURCE-UNIT:LOAD-PATH ['] POP-KEY finally
   s ns size STAMP!
   part 1 + FILE-PART !
   resume ;


\ Record idx's CALL-RECS entry after asks requires: its index, then the part's own held requires before it.
: CALL-REC+ ( n n -- )
   {: idx:n asks:n :}
   idx CALL-RECS BYTES@ U64+  asks PART-ASKS @ - CALL-RECS BYTES@ U64+ ;

\ A call read of record idx after asks requires: the record's first, unless the record is this file's, into CALL-RECS.
\ A record below FILE-REC no BUILT entry holds makes the part UNLINKABLE.
: CALL-KEEP ( n n -- )
   {: idx:n asks:n :}
   idx 0<  idx FILE-REC @ >=  or if exit then
   idx 1 + CALLED-BY-RESERVE
   idx CALLED-BY @ CALL-STAMP @ = if exit then
   CALL-STAMP @ idx CALLED-BY !
   idx FIRST-REC @ < if  idx asks CALL-REC+  exit  then
   idx REC-BUILT@ {: entry:n held:bool :}
   held 0= if  true UNLINKABLE !  exit  then
   entry BUILT-AT KEY-BYTES >str  FILE-KEY KEY-BYTES >str  STR:= if exit then
   idx asks CALL-REC+ ;

\ The running recording's reads (COMPILE-READS:READS$), each whole: its texts and looked-up names into PART-TEXTS, its
\ calls into CALL-RECS (CALL-KEEP), the others into PART-READS; none when no recording is active.
: READS-KEEP ( -- )
   COMPILE-READS:MISSED? if true UNLINKABLE ! then
   PART-READS BYTES@ 0 VEC:RESIZE  PART-TEXTS BYTES@ 0 VEC:RESIZE  CALL-RECS BYTES@ 0 VEC:RESIZE
   1 CALL-STAMP +!
   COMPILE-READS:READS$ {: p:str :}
   0 begin dup p STR:LEN < while
      {: at:n :}
      p STR:DATA at + 8 + LE:U64@  p STR:DATA at + 16 + LE:U64@ {: u:n v:n :}
      at 24 + u + v + 7 + 8 / 8 * {: next:n :}
      p STR:DATA at + LE:U64@ {: kind:n :}
      kind COMPILE-READS:TEXT-READ =  kind COMPILE-READS:NAME-READ =  or if
         p STR:DATA at + next at - >str PART-TEXTS BYTES@ VEC:APPEND
      else kind COMPILE-READS:CALL-READ = if
         p STR:DATA at + 24 + LE:U64@  p STR:DATA at + 32 + LE:U64@ CALL-KEEP
      else
         p STR:DATA at + next at - >str PART-READS BYTES@ VEC:APPEND
      then then
      next
   repeat drop ;

\ The file's parts in turn (TURN): one links (LINK-PART) and replays its request, or compiles to its request's clean cut
\ (NEST) or the end. A load no load holds first logs the events made since the last such load ended (EVENTS-LOG).
: LOAD ( str str str [ n n -- ] -- )
   {: path:str root:str source:str q :}
   LOADER$ STR:LEN 0= {: outer:bool :}
   outer if path TOP-REQUEST else -1 then {: top:n :}
   outer if  top 0 >= if top else SOURCE-EVENT:COUNT then EVENTS-LOG  then
   path KEY!
   path PATH!
   path root PATH+
   MARKS  top TOP-EV !
   INPUT!
   0 FILE-PART !  0 FILE-OFF !
   source FILE-SRC !
   construct turn link TURN !
   false begin
      {: compiled:bool :}
      TURN @ MATCH turn
         link OF
            TOP-SCOPE? if LINK-PART else false then if
               LINK-ROOT                  \ outside COMPILE-READS:RECORD, so its ROOT! records nothing
               REQS-N @ 0= if
                  compiled true
               else
                  REPLAY FILE-OFF !
                  path PATH!  MARKS
                  source FILE-SRC !
                  construct turn link TURN !
                  compiled false
               then
            else
               construct turn compile TURN !
               compiled false
            then
         ENDOF
         compile OF
            OBJECT-OPEN  COPY-BELOW
            STAMPED? 0=  REQUIRES:CURRENT@ 0 <  or UNLINKABLE !     \ evaluated text's include judges no call
            SCOPE-CK
            false PUSH-KEY
            [:
               FILE-OFF @ source STR:LEN q ['] RUN-UNIT ['] POP-KEY finally
               true GOING                 \ E-FAILED: a request failed and the source caught it
               TURN @ MATCH turn          \ the source ended: END-CK before READS-KEEP
                  link OF ENDOF
                  compile OF END-CK ENDOF
                  cut OF ENDOF
               ;MATCH
               READS-KEEP
            ;] COMPILE-READS:RECORD
            TURN @ MATCH turn
               link OF E-COMP-STATE throw ENDOF
               compile OF                 \ the source ended
                  SCOPE-CK
                  source STR:LEN PART-NAMES
                  -1 PIECE-END
                  EXIT-ROOT BYTES@ 0 VEC:RESIZE  SOURCE-ROOT:CURRENT$ EXIT-ROOT BYTES@ VEC:APPEND   \ the file's load scope is still open
                  0 COMPILED-TIME dup WRITE-OBJECT
                  INPUTS+
                  PIECE-PLACE
                  true true
               ENDOF
               cut OF
                  path PATH!  MARKS
                  construct turn link TURN !
                  true false
               ENDOF
            ;MATCH
         ENDOF
         cut OF E-COMP-STATE throw ENDOF
      ;MATCH
   until
   outer if SOURCE-EVENT:COUNT LOGGED-EV ! then
   if 1 COMPILED-N +! else 1 LINKED-N +! then ;


\ The next part's offset past request ev's token, -1 unless a clean cut: top scope, host section, empty stack, no open
\ definition, the token in the source, a loader word run last, this file's reader at the token's end (NEST ends it).
: RESUME ( n -- n )
   {: ev:n :}
   ev EVENT-TOK@ {: a:n u:n :}
   FILE-SRC @ STR:DATA PTR>N {: src:n :}
   TOP-SCOPE? 0= if -1 exit then
   SECTION-CELL HOST@ 0<> if -1 exit then
   ev EVENT-DEPTH@ 0<> if -1 exit then
   PEND-CELL HOST@ 0<> if -1 exit then
   a src <  a u +  src FILE-SRC @ STR:LEN +  >  or if -1 exit then
   INTERPRETER:RUN-COUNT FILE-RUN @ <= if -1 exit then
   INTERPRETER:RUN-COUNT 1 - INTERPRETER:RUN-RECORD@ {: idx:n :}
   idx XREF-REC XREF-START  SOURCE-UNIT:LOADER-KIND  SOURCE-UNIT:NONE = if -1 exit then
   SRCLOC:INB-CELL HOST@ src <>  INE-CELL HOST@  src FILE-SRC @ STR:LEN +  <>  or
   INP-CELL HOST@  a u +  <>  or if -1 exit then
   a u + src - ;


\ The newest request ends the part (names, REQUESTS entry, object, BUILT entry) under the part's own file, though the
\ requested file's frame is open, then loads its file unrecorded.
\ At a clean cut (RESUME) the next part is LOAD's turn; else it compiles on in this reader, both parts UNLINKABLE.
: NEST ( str str str [ n n -- ] -- )
   {: path:str root:str source:str q :}
   SOURCE-EVENT:COUNT 1 - {: ev:n :}
   ev SOURCE-EVENT:KIND@ SOURCE-EVENT:KIND-INCLUDED = if SOURCE-UNIT:LOAD-INCLUDE else SOURCE-UNIT:LOAD-REQUIRE then {: mode:n :}
   ev RESUME {: resume:n :}
   resume 0< if true UNLINKABLE ! then
   SOURCE-ROOT:OUTER-FILE [:
      END-CK READS-KEEP              \ NEST runs inside the requesting part's RUN-UNIT, so the recording is its
      resume 0< if FILE-SRC @ STR:LEN else resume then PART-NAMES
      mode REQUESTS BYTES@ U64+  resume REQUESTS BYTES@ U64+
      ev EVENT-SPELLED@ REQUESTS BYTES@ FIELD+  path REQUESTS BYTES@ FIELD+
      0 PIECE-END
      0 COMPILED-TIME
      EXIT-ROOT BYTES@ 0 VEC:RESIZE  ev SOURCE-EVENT:CURRENT@ EXIT-ROOT BYTES@ VEC:APPEND   \ CURRENT$ is already the requested file's root
      dup WRITE-OBJECT
      INPUTS+
      PIECE-PLACE
      align   \ the next part starts at a cell boundary, as include.f LOAD-UNIT leaves here
   ;] REQUIRES:WITH-FILE
   STAMP@ {: s:n ns:n size:n :}
   FILE-PART @  FILE-OFF @  FILE-SRC @ {: part:n off:n src:str :}
   UNLINKABLE @ {: unlinkable:bool :}
   TURN @ {: was:turn :}
   [: path root source q LOAD ;] COMPILE-READS:UNRECORDED
   s ns size STAMP!
   part 1 + FILE-PART !  off FILE-OFF !  src FILE-SRC !
   resume 0< if unlinkable UNLINKABLE ! then
   resume 0 >= if resume FILE-OFF ! then
   LOADER$ {: k:str :}
   k STR:DATA FILE-KEY k STR:LEN BYTE-COPY
   FILE-KEY CANON$ PATH!
   align
   resume 0< if
      was TURN !
      OBJECT-OPEN  MARKS  COPY-BELOW  SCOPE-CK
   else
      INE-CELL HOST@ INP-CELL HOST!
      construct turn cut TURN !
   then ;


\ A load's body returned.
: RETURNED ( -- )
   PROGRESS @
   MATCH step
      none OF construct step returned PROGRESS ! ENDOF
      mapped OF construct step returned PROGRESS ! ENDOF
      shadowed OF construct step returned PROGRESS ! ENDOF
      moved OF construct step returned PROGRESS ! ENDOF
      checked OF construct step returned PROGRESS ! ENDOF
      required OF construct step returned PROGRESS ! ENDOF
      objects OF construct step returned PROGRESS ! ENDOF
      routed OF construct step returned PROGRESS ! ENDOF
      open OF construct step returned PROGRESS ! ENDOF
      loading OF construct step returned PROGRESS ! ENDOF
      returned OF ENDOF
      failed OF construct step returned PROGRESS ! ENDOF
      caught OF ENDOF
   ;MATCH ;

\ The load, nested when a compiling file requested it.
: ENTER ( str str str [ n n -- ] -- )
   LOADER$ STR:LEN 0<>  LINKING? 0=  and if NEST else LOAD then
   RETURNED ;

\ After a load, whether it returned or threw: one that returned leaves the build open, or its
\ loader's load running; one that threw fails the build, so every later load throws E-FAILED.
: LEFT ( -- )
   PROGRESS @
   MATCH step
      none OF E-COMP-STATE throw ENDOF
      mapped OF E-COMP-STATE throw ENDOF
      shadowed OF E-COMP-STATE throw ENDOF
      moved OF E-COMP-STATE throw ENDOF
      checked OF E-COMP-STATE throw ENDOF
      required OF E-COMP-STATE throw ENDOF
      objects OF E-COMP-STATE throw ENDOF
      routed OF E-COMP-STATE throw ENDOF
      open OF E-COMP-STATE throw ENDOF
      loading OF construct step failed PROGRESS ! ENDOF
      returned OF
         LOADER$ STR:LEN 0<> if construct step loading else construct step open then PROGRESS !
      ENDOF
      failed OF ENDOF
      caught OF ENDOF
   ;MATCH ;


\ A file's load once GOING admits it: ENTER (LOAD, or NEST for a compiling file's request), then
\ LEFT on either exit.
: RUN-FILE ( str str str [ n n -- ] -- )
   LOADER$ STR:LEN 0<> GOING
   construct step loading PROGRESS !
   ['] ENTER ['] LEFT finally ;

: OBJECTS-IN ( -- )
   INIT-OBJECTS
   construct step objects PROGRESS ! ;

: ROUTE ( -- )
   SOURCE-UNIT:CURRENT PRIOR-RUNNER !
   ['] RUN-FILE SOURCE-UNIT:USE
   construct step routed PROGRESS ! ;

\ From here header stores go to the space; a rejection pending is a build's alone, which this and IMAGE-OUT drop.
: IMAGE-IN ( -- )
   REJECTION:DROP-PENDING
   BASE@ BOOT:IMAGE-BASE-CELL HOST!
   construct step open PROGRESS ! ;

\ ---- owned primitives -----------------------------------------------------------
\ A primitive a prims.f package line types (EPPRIM:) is its package's to call: the open lays a
\ record of it in that package's private wordlist, whose code is the kernel's and which carries
\ the primitive's facts text as every word's record does. The package's first file reopens the
\ package the open made (interpreter.f PKG-ENSURE). A run word's record is laid the same way, in
\ PROVIDED-XT, with hb's word's code and facts text.

: OWNED-COPY ( str -- n n )
   {: s:str :}
   OWNED-TEXT-N @ {: off:n :}
   off s STR:LEN + OWNED-TEXT-RESERVE
   s STR:DATA  off OWNED-TEXT  s STR:LEN BYTE-COPY
   off s STR:LEN + OWNED-TEXT-N !
   off s STR:LEN ;

\ An entry of the records the open lays: hb's record src, the package and name to lay it under, its facts text.
: OWNED-ENTRY+ ( ^n str str str -- )
   {: src:^ ps:str ns:str a:str :}
   OWNED-N @ OWNED-CELLS * {: at:n :}
   at OWNED-CELLS + OWNED-RESERVE
   src REC>INDEX  at OWNED !
   ps OWNED-COPY  at 2 + OWNED !  at 1 + OWNED !
   ns OWNED-COPY  at 4 + OWNED !  at 3 + OWNED !
   a OWNED-COPY  at 6 + OWNED !  at 5 + OWNED !
   1 OWNED-N +! ;

\ A build that links the object NATIVE:READ read types the kernel's primitives by its specs; a kernel build, the prims
\ build and a Wasm target's link link no kernel object.
: OBJECT-PRIMS? ( -- bool ) KERNEL? @ 0=  NATIVE:READ? and  WASM? 0= and ;

\ Gathers package ps's primitive ns: hb's kernel record, both names and the facts text its specs give; with no
\ text the open rejects it. An hb, or a linked kernel object, without the primitive gets no record: the owner's first
\ use of the name is undefined.
: OWNED+ ( str str -- )
   {: ps:str ns:str :}
   ns OWNER-API-PRI-WID CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: src:^ :}
   OBJECT-PRIMS? if  ns NATIVE:PRIM-OF 0 < if exit then  then
   ps ns OWNED-FACTS {: a:str :}
   a STR:LEN 0= if
      s" E-COMP-STATE" REJECTION:OPEN
      s" no facts text says owned primitive " REJECTION:EMIT-STR
      ps REJECTION:EMIT-STR  s" :" REJECTION:EMIT-STR  ns REJECTION:EMIT-STR
      REJECTION:HELP
      s" give its EPPRIM: line in src/habu/prims.f an effect a facts text can say" REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   src ps ns a OWNED-ENTRY+ ;

\ Gathers run word k as an entry whose record in PROVIDED-XT's private section
\ is hb's word with its facts text, and files hb's entry and record for the link. An hb without it gets none.
: PROVIDED+ ( n -- )
   {: k:n :}
   0 k PROVIDED-ENTRY !  -1 k PROVIDED-REC !
   k PROVIDED-PKG$ SAVED-NAMESPACE-WL @ CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: pkg:^ :}
   k PROVIDED-NAME$ pkg XREF-PKG-PRIVATE CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: src:^ :}
   src REC>INDEX {: ix:n :}
   src XREF-START k PROVIDED-ENTRY !  ix k PROVIDED-REC !
   src s" PROVIDED-XT" k PROVIDED-NAME$ ix FACTS@ OWNED-ENTRY+ ;

\ hb's own primitive k, stated as NATIVE:STATE-PRIMS states the primitive the object carries of it.
: STATE-HB-PRIM ( n -- )
   {: k:n :}
   k PRIM-SPEC:KIND@ {: kind:n :}
   kind PRIM-SPEC:K-PRIM =  kind PRIM-SPEC:K-PKG-PRIVATE = or if
      k PRIM-SPEC:NAME$ STATE-OPEN
      k PRIM-SPEC:CODE-LEN@ 0 ?do  k i PRIM-SPEC:CODE@ STATE-ATOM  loop
      k PRIM-SPEC:PKG$  k PRIM-SPEC:TRUSTED-ONLY?  k PRIM-SPEC:FIXED-ABI?  STATE-CLOSE
      exit
   then
   kind PRIM-SPEC:K-ELAB = if k PRIM-SPEC:NAME$ STATE-NAME then ;

: OWNED@ ( n n -- n ) {: r:n f:n :} r OWNED-CELLS * f + OWNED @ ;

\ Owned entry r's text at field f: its offset, then its length.
: OWNED$ ( n n -- str ) {: r:n f:n :} r f OWNED@ OWNED-TEXT  r f 1 + OWNED@ >str ;

\ Package s's build record, made with its private wordlist when no earlier entry made it.
: OWNER ( str -- ^n )
   {: s:str :}
   s BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF s true INTERPRETER:PACKAGE-RECORD XREF-REC ENDOF
      some OF ENDOF
   ;MATCH ;

\ Owned entry r's record, published as MAKE-DEF publishes a definition's, with the code, immediate and
\ wide bits of hb's record, the bits alias-record keeps.
: MAKE-OWNED ( n -- )
   {: r:n :}
   r 0 OWNED@ XREF-REC {: src:^ :}
   r 1 OWNED$ OWNER XREF-PKG-PRIVATE {: wid:n :}
   r 3 OWNED$ dup wid 0 INTERPRETER:DEF-RECORD
   src XREF-START  src XREF-LEN  NPUB:IMPORT-ENTRY {: want:n :}
   INTERPRETER:DEF-RESET
   src XREF-FLAGS  DNAME-IMM DNAME-WIDE or  and  want SET-FLAGS
   r 5 OWNED$  want FACTS! ;

\ Piece 0's word time: hb's records and the primitive specs PRIMS-IN states decide its records, and hb's stamp and the basis
\ (BASIS!) name the objects' directory, so within one directory they never change and one nonzero time is exact.
1 constant OWNED-TIME

\ After IMAGE-IN, the records OWNED+ and PROVIDED+ gathered as BUILT entry 0, laid before any file as header data, keyed by the empty
\ path, which no load has: piece 0 at time 0, its records at OWNED-TIME before BUILT+ indexes them by name.
: OWNED-RECORDS ( -- )
   FIRST-REC @ FILE-REC !  NSHADOW:EMISSIONS FILE-EM !  false HOLDS-HEADER !
   OWNED-N @ 0 ?do i MAKE-OWNED loop
   0 PLACE-FACTS
   s" " KEY-PATHS BYTES@ PATH-IN FILE-KEY LE:U64!  0 FILE-KEY 8 + LE:U64!  0 FILE-PART !
   FILE-KEY KEY-BYTES >str LOAD-PATHS BYTES@ VEC:APPEND  s" " LOAD-PATHS BYTES@ FIELD+
   here PTR>N dup FILE-DP !  FILE-END !
   ndict@ WORD-TIMES-RESERVE
   ndict@ FILE-REC @ ?do  OWNED-TIME i WORD-TIMES !  loop
   0 EXTS-N !  0 0 BUILT+ ;

\ The primitive specs in the bytes, then the owned primitives' records' texts, which those specs render.
: STATE-PRIM-BYTES ( str -- )
   NATIVE:STATE-PRIMS
   NATIVE:OWNED-N 0 ?do  i NATIVE:OWNED-PKG$  i NATIVE:OWNED-NAME$  OWNED+  loop ;

\ The primitive specs LINKER:PRIM-SPECS holds, once.
: STATE-HELD ( -- )
   HELD-U @ 0= if
      s" link: a kernel build needs the primitive specs of a prims build before it" EXIT-STATUS:INTERNAL die
   then
   0 HELD HELD-U @ >str  0 HELD-U !  STATE-PRIM-BYTES  HELD-RELEASE ;

: STATE-HB-PRIMS ( -- )
   PRIM-SPEC:COUNT 0 ?do i STATE-HB-PRIM loop
   PRIMS-END
   PRIM-SPEC:COUNT 0 ?do
      i PRIM-SPEC:KIND@ PRIM-SPEC:K-PKG-PRIVATE = if  i PRIM-SPEC:PKG$  i PRIM-SPEC:NAME$  OWNED+  then
   loop ;

\ The primitive specs: the object's, a kernel build's held ones, or else hb's own.
: PRIMS-IN ( -- )
   0 OWNED-N !  0 OWNED-TEXT-N !
   BASIS-BEGIN
   OBJECT-PRIMS? if  NATIVE:SPECS$ STATE-PRIM-BYTES
   else KERNEL? @ PRIMS? @ 0= and if  STATE-HELD
   else  STATE-HB-PRIMS  then then
   PROVIDED-N 0 ?do i PROVIDED+ loop
   BASIS! ;

: OPEN ( -- )
   0 COMPILED-N !  0 LINKED-N !
   INSTALL-LOOP
   \ The records the open lays are the kernel's, of no file.
   REQUIRES:CURRENT@ {: id:n :}  0 REQUIRES:CURRENT!
   MAP SHADOW MOVE-IN CHECK-IN PRIMS-IN REQUIRE-FRESH OBJECTS-IN ROUTE IMAGE-IN
   OWNED-RECORDS
   id REQUIRES:CURRENT!
   POINTER-STORAGE:ALIGN-APART here PTR>N OPEN-DP !
   TASKS-LIVE-CELL HOST@ OPEN-TASKS !
   REJECTION:SENT OPEN-SENT ! ;

\ ---- the close -----------------------------------------------------------------
: RESTORE ( -- )
   SAVED-CURRENT @ CUR-CELL HOST!
   SAVED-DP @ DP-CELL HOST!
   SAVED-FLOOR @ BOOT:DP-FLOOR-CELL HOST!
   SAVED-CEILING @ BOOT:DP-CEILING-CELL HOST!
   SAVED-DPHW @ DPHW-CELL HOST!
   SAVED-DATA-FLOOR @ DATA-FLOOR-CELL HOST!
   SAVED-GLOBAL-WL @ BOOT:GLOBAL-WL-CELL HOST!
   SAVED-NAMESPACE-WL @ BOOT:NAMESPACE-WL-CELL HOST!
   SAVED-TYPES-WL @ BOOT:TYPES-WL-CELL HOST!
   SAVED-COMMA-RUN @ COMMA-RUN-CELL HOST!
   SAVED-COMMA-END @ COMMA-END-CELL HOST!
   SAVED-COMMA-BASE @ COMMA-BASE-CELL HOST!
   SAVED-DATUM @ POINTER-STORAGE:DATUM-CELL HOST!
   SAVED-LASTC @ LASTC-CELL HOST!
   SAVED-WIDN @ WIDN-CELL HOST!
   SAVED-ROUTING  data-base BYTE-VIEW GENIO-ABI:OUT-CELL +
   GENIO-ABI:END GENIO-ABI:OUT-CELL - BYTE-COPY
   SAVED-POLICY  data-base BYTE-VIEW POLICY-NDICT-CELL +  POLICY-BAND-BYTES BYTE-COPY
   0 SAVED-ROOT SAVED-ROOT-U @ >str SOURCE-ROOT:POLICY-ROOT!
   SAVED-FLAGS @ NEWEST-FLAGS ! ;

\ Records still below the count would name bodies in the unmapped space, so the
\ count drops to FIRST-REC and their code goes back.
: FORGET-SPACE ( -- )
   FIRST-REC @ RETIRE-IF-TASKS IF EXIT THEN
   FIRST-REC @ CODE-RECLAIM:FLOOR-FROM {: floor:n :}
   \ UNDO's next step closes the shadow, before any record reuses a cut slot.
   FIRST-REC @ ndict!
   floor TRUNCATE ;

\ Undo IMAGE-IN after open or a file's step: run the space's exit actions for a part that
\ threw before END-CK, whatever they answer, then zero the space's cell for EXITED.
: IMAGE-OUT ( -- bool )
   SPACE-EXIT drop  0 EXIT-HOOK-CELL SPACE-AT !
   0 BOOT:IMAGE-BASE-CELL HOST!  INTERN:CLEANUP  REJECTION:DROP-PENDING
   construct step routed PROGRESS ! true ;

EXPORT CHECK:STORES-CLOSE

\ Undo the last step that ran; false once none is left.
: UNDO ( -- bool )
   PROGRESS @
   MATCH step
      none OF false ENDOF
      mapped OF
         UNMAP construct step none PROGRESS ! true
      ENDOF
      shadowed OF
         NSHADOW:CLOSE construct step mapped PROGRESS ! true
      ENDOF
      moved OF
         FIRST-REC @ REVIVE-BELOW  RESTORE FORGET-SPACE construct step shadowed PROGRESS ! true
      ENDOF
      checked OF
         STORES-CLOSE construct step moved PROGRESS ! true
      ENDOF
      required OF
         INTERPRETER:;LOG-BUILD  SOURCE-EVENT:OFF SOURCE-EVENT:RESET REQUIRE-REG:RESTORE construct step checked PROGRESS ! true
      ENDOF
      objects OF
         DISPOSE-OBJECTS construct step required PROGRESS ! true
      ENDOF
      routed OF
         PRIOR-RUNNER @ SOURCE-UNIT:USE construct step objects PROGRESS ! true
      ENDOF
      open OF IMAGE-OUT ENDOF
      loading OF IMAGE-OUT ENDOF
      returned OF IMAGE-OUT ENDOF
      failed OF IMAGE-OUT ENDOF
      caught OF IMAGE-OUT ENDOF
   ;MATCH ;

: CLOSE ( -- )
   begin UNDO 0= until ;

: RUN ( -- ) OPEN  BODY @ execute ;

: PUBLISH ( -- )
   [: OBJ-GROUP BYTES@ FS:PUBLISH-CACHED ;] [: OBJ-GROUP BYTES-DELETE ;] finally ;

\ A build that throws still publishes the objects of the parts it finished.
: RUN-STAGED ( -- )
   OBJ-GROUP BYTES-NEW  DATA-N OBJ-OWNER !
   ['] RUN ['] PUBLISH finally ;

: IDLE? ( -- bool )
   PROGRESS @
   MATCH step
      none OF true ENDOF
      mapped OF false ENDOF
      shadowed OF false ENDOF
      moved OF false ENDOF
      checked OF false ENDOF
      required OF false ENDOF
      objects OF false ENDOF
      routed OF false ENDOF
      open OF false ENDOF
      loading OF false ENDOF
      returned OF false ENDOF
      failed OF false ENDOF
      caught OF false ENDOF
   ;MATCH ;

public

\ Run the body in a build's space with no package of hb's open, close on every
\ exit, reopen the caller's package, rethrow; E-COMP-STATE while a build is open.
\ The mode is "engine", "kernel" for a kernel build, "prims" for the link before a kernel build, or a stripped program's; the
\ target is the one the program runs on, and another than hb's own makes a cross build.
: WITH ( str RTARGET:resolved-target [ -- renders nominal roots ] -- )
   {: mode:str target:RTARGET:resolved-target body :}
   IDLE? 0= if E-COMP-STATE throw then
   target TARGET !
   mode s" engine" STR:= ENGINE? !
   mode s" prims" STR:= PRIMS? !
   mode s" kernel" STR:= PRIMS? @ or KERNEL? !
   false STARTED? !
   body BODY !
   [: ['] RUN-STAGED ['] CLOSE finally ;] INTERPRETER:WITHOUT-PACKAGE ;

\ Ends the build's shared start: up to here every mode's build has loaded the same files in the same order.
: STARTED ( -- ) true STARTED? ! ;

\ The kernel object at the path, written by a kernel build: the engine and
\ program builds that follow lay their space as its kernel reads it and link it.
: KERNEL ( str -- ) NATIVE:READ ;

\ Appends the bytes to the primitive specs the next kernel build states: the
\ count, then the specs, as the tree's PRIM-SPEC:ENTRIES-WRITE writes them.
: PRIM-SPECS ( str -- )
   {: s:str :}
   HELD-U @ s STR:LEN + HELD-RESERVE
   s STR:DATA  0 HELD HELD-U @ +  s STR:LEN BYTE-COPY
   s STR:LEN HELD-U +! ;

\ True while a build's space is open, from WITH's open to the end of its close.
: OPEN? ( -- bool ) IDLE? 0= ;

\ The files the last build compiled and linked, from its open until the next open.
: COMPILED ( -- n ) COMPILED-N @ ;
: LINKED ( -- n ) LINKED-N @ ;

\ The open build's INPUTS log, with the events made since its last load no load held ended (EVENTS-LOG) when no load
\ is open; valid until the next part or event is logged or the build closes.
: INPUTS$ ( -- str )
   LOADER$ STR:LEN 0= if SOURCE-EVENT:COUNT EVENTS-LOG then
   INPUTS BYTES@ BYTES$ ;

: HOLD-CAUGHT ( str -- bool )
   {: p:str :}
   [: p HOLD-ALL ;] catch {: ok rc:n :}
   rc 0= if ok exit then
   rc E-PATH-RANGE <> if rc throw then
   false ;

\ Whether a build run now from the current root would load every record the INPUTS bytes log as it did, with no build
\ open: the replay machine above, over the build's registry; false for empty bytes, bytes that run past their end or
\ end inside a load, a path no FS call takes (PATH-OK?) and a spelling the resolver rejects (E-PATH-RANGE).
: INPUTS-HOLD? ( str -- bool )
   {: p:str :}
   p STR:LEN 0= if false exit then
   HOLD-OPEN
   [: p HOLD-CAUGHT ;] [: HOLD-CLOSE ;] finally ;

\ Each source file an INPUTS log records, in its order, to q with its stamp's cells: each part's source path, once per
\ part, and each file its compile read (COMPILE-READS:FILE-READ). Bytes that do not parse to their end are E-COMP-STATE.
: EACH-SOURCE ( str [ str ^u8 -- ] -- )
   {: p:str q :}
   p [: q true RECORD-SOURCES ;] EACH-RECORD
   p STR:LEN <> if E-COMP-STATE throw then ;

\ EACH-SOURCE's part source paths alone, without the files a compile read.
: EACH-PART-SOURCE ( str [ str ^u8 -- ] -- )
   {: p:str q :}
   p [: q false RECORD-SOURCES ;] EACH-RECORD
   p STR:LEN <> if E-COMP-STATE throw then ;

private

\ Only the build's thread touches OBJ-GROUP, so another thread's die leaves it; a failed publish
\ is reported on fd 2 as one line, never thrown, so the exit status stands.
: EXIT-PUBLISH ( -- )
   OBJ-GROUP @ NULLABLE:SOME? 0= if exit then
   DATA-N OBJ-OWNER @ <> if exit then
   ['] PUBLISH catch {: code:n :}
   code 0= if exit then
   FS:ERRNO {: e:n :}
   code REASON:TEXT$ {: why:str :}
   2 s" hb: object publish at exit threw " write drop
   2 code FMT:INT$ write drop
   why STR:LEN 0<> if 2 s" : " write drop  2 why write drop then
   e 0<> if 2 s" , errno " write drop  2 e FMT:INT$ write drop then
   2 S\" \n" write drop ;

\ hb's exit action while a build is open: the space's actions run before hb's; adding itself
\ again first leaves the space's older actions to run after one that ends the process.
: EXITED ( -- )
   OPEN? 0= if exit then
   EXIT-PUBLISH
   EXIT-HOOK-CELL SPACE-AT @ {: hook:n :}
   hook 0= if exit then
   EXITER @ AT-EXIT:ADD
   hook >XT execute
   0 EXIT-HOOK-CELL SPACE-AT ! ;

: EXITER-INIT ( -- ) [: EXITED ;] EXITER ! ;
EXITER-INIT

;package
