\ hb --memory-profile FILE: a program that takes and frees known sizes through
\ named words (test/fixtures/memory-profile/takes.f) leaves FILE's caller tree
\ holding exactly the asked bytes each word keeps live, after a normal end and
\ after a SIGKILL, its forked children record nothing there
\ (test/fixtures/memory-profile/fork.f), and code rewound under a word is
\ named again for the word laid over it (test/fixtures/memory-profile/rewind.f).
\ A snapshot gives a word the pages it wrote, even those of a mapping whose
\ start a cell holds, and a forked child's shared pages their own container
\ (test/fixtures/memory-profile/shared.f), and the peak snapshot the pages a
\ word wrote between two events (test/fixtures/memory-profile/peak.f). A
\ mapping written page by page keeps its pages at the last snapshot when the
\ kernel merges it with one written every other page before it, whose runs fill
\ PAGEMAP_SCAN's kernel buffer
\ (test/fixtures/memory-profile/sparse.f). A live heap block's bytes on
\ written pages are its word's, not anonymous memory no call holds, and so are
\ those of blocks that share pages
\ (test/fixtures/memory-profile/block.f). The pool blocks a word takes through
\ ARENA-ALLOC-BYTES and keeps are its own, in asked and resident bytes
\ exactly, a take from an existing chunk moves no live asked bytes, and the
\ containers sum to Rss (test/fixtures/memory-profile/pool.f).
\ A program of one empty word ends with the checker's tables holding no more than a
\ file id cell for each record, the pool chunk's pages its tables' first blocks fill
\ and a page of the record table it binds records in, and unmaps no memory it
\ never mapped (test/fixtures/memory-profile/empty.f). Sixteen loads of one
\ file, each making words and rows of its own, end with the effect store, its node and
\ content entries, the control entries and the symbol tables holding one load's
\ (test/fixtures/memory-profile/files.f), as they do after a does> definer the
\ checker withholds, which leaves no checker frame open
\ (test/fixtures/memory-profile/withheld-files.f), and sixteen of a file that names a
\ package after its words leave the symbol names in their boot pool
\ (test/fixtures/memory-profile/derived-files.f). tools/memory-report.f prints the
\ ended and the killed run's files, a take's owners past two generic words as
\ its callers, a buffer's grower past the words that run DYNAMIC-STORAGE's
\ quotation as its caller, a heap block's asker past the library's words that
\ grew it, which follow it after `via`, HEAP:FILL among them where its
\ quotation keeps a frame, and rejects one whose container no longer sums to
\ Rss, corrupted on disk, or whose header holds another engine's stamp. A
\ task's first sight of a word between main's requires leaves the require
\ check as it is (test/fixtures/memory-profile/require.f). Eight tasks that
\ take and free, pinned to one CPU, end with status 0
\ (test/fixtures/memory-profile/contend.f).
\ Under `--check` the profile ends with the process, whether the check rejects
\ the program or not, though a rejection drops the program's own exit actions.
\ Each case starts a fresh hb: the flag is read at its start.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/engine-candidate.f
require src/lib/engine-id.f
require src/lib/process-argv.f
require src/lib/string.f
require src/lib/time.f
require src/lib/os-memory.f
require src/lib/fmt.f
require src/lib/os-cpu.f
require src/lib/arena.f
require src/lib/vector.f
require test/pcap-result.f

package MEMORY-PROFILE-TEST
private

CAST: >CELL ( n -- ^n )
CAST: >BYTES ( n -- ^u8 )
: >N ( ^u8 -- n ) NULL-PTR - ;

$1000000 constant CAP
152 constant STRAYS      \ the header's munmaps of no recorded span
160 constant RECORDS     \ the header's bytes
1024 constant PATH-CAP
create PATH-BUF PATH-CAP allot
create PROGRAM-BUF PATH-CAP allot
variable BUF
\ The host's page, the unit the profile counts written memory in.
: PAGE ( -- n ) OS-MEMORY:PAGE-SIZE ;

\ The profile's cell at offset off.
: AT ( n -- n ) BUF @ + >CELL @ ;

\ Word record w's name, empty for 0, no Habu word.
: NAME ( n -- str ) {: w:n :}
   w 0= if s" " exit then
   BUF @ w + 32 + >BYTES  w 8 + AT >str ;

\ Whether node's chain, out to the root, holds the word named name.
: HOLDS? ( n str -- bool ) {: node:n name:str :}
   node begin dup 0<> while
      dup 16 + AT NAME name STR:= if drop true exit then
      8 + AT
   repeat drop false ;

\ Whether node's leaf, the root's child its chain starts from, is the word
\ named name.
: LEAF? ( n str -- bool ) {: node:n name:str :}
   node begin dup 8 + AT 0<> while 8 + AT repeat
   16 + AT NAME name STR:= ;

\ The record after the one at off. A node is 1, parent, word, bytes; a word
\ 2, name's length, start, file's length, name, file; a snapshot 3, its
\ payload's room, the payload.
: NEXT ( n -- n )
   dup AT 1 = if 32 + exit then
   dup AT 3 = if dup 8 + AT 16 + + exit then
   dup 8 + AT  over 24 + AT +  32 + 7 + -8 and + ;

\ The asked bytes live under the word named name: the sum over the nodes whose
\ chain holds it.
: LIVE ( str -- n ) {: name:str :}
   0 RECORDS begin dup 8 AT < while
      dup AT 1 = if
         dup 24 + AT 0<> if
            dup name HOLDS? if dup 24 + AT rot + swap then
         then
      then
      NEXT
   repeat drop ;

\ The word record named name, 0 for none.
: WORD-NAMED ( str -- n ) {: name:str :}
   RECORDS begin dup 8 AT < while
      dup AT 2 = if dup NAME name STR:= if exit then then
      NEXT
   repeat drop 0 ;

: NAMED? ( str -- bool ) WORD-NAMED 0<> ;

\ Word record w's file, empty for none.
: FILE ( n -- str ) {: w:n :}
   BUF @ w + 32 + w 8 + AT + >BYTES  w 24 + AT >str ;

: SEES ( str n -- ) {: name:str want:n :}
   name T-LABEL  name LIVE want T= ;

\ The asked bytes live under the nodes whose leaf is the word named leaf and
\ whose chain holds the word named name are want.
: LEAF-HOLDS ( str str n -- ) {: leaf:str name:str want:n :}
   name T-LABEL
   0 RECORDS begin dup 8 AT < while
      dup AT 1 = if
         dup leaf LEAF?  over name HOLDS?  and if dup 24 + AT rot + swap then
      then
      NEXT
   repeat drop
   want T= ;

\ Whether a node whose leaf is the word named leaf holds the word named name.
: TAKEN? ( str str -- bool ) {: leaf:str name:str :}
   RECORDS begin dup 8 AT < while
      dup AT 1 = if
         dup leaf LEAF? if dup name HOLDS? if drop true exit then then
      then
      NEXT
   repeat drop false ;

: UNSEEN ( str -- ) {: name:str :}
   name T-LABEL  name NAMED? TFALSE ;

\ The header's engine stamp is the stamp of the engine that ran.
: STAMPED ( -- )
   s" the engine's stamp" T-LABEL
   BUF @ 40 + >BYTES  32 AT >str  ENGINE-CANDIDATE:PATH$ ENGINE-ID:PATH-KEY$ T$= ;

\ Reads dir's file name into BUF.
: READ-PROFILE ( str str -- ) {: dir:str name:str :}
   dir name PATH-BUF FS:JOIN-PATH PATH-BUF swap >str
   BUF @ >BYTES CAP FS:READ-ALL drop ;

\ Runs fixture under --memory-profile into dir's file name, left in BUF: the
\ status hb ended with.
: PROFILED ( str str str -- n ) {: dir:str name:str fixture:str :}
   dir name PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --memory-profile" PROCESS:ARG  prof PROCESS:ARG
   s" --load" PROCESS:ARG  fixture PROCESS:ARG
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N
   dir name READ-PROFILE ;

\ A normal end: the frees leave their words 0, what stays live is exact.
: ENDS ( str -- ) {: dir:str :}
   dir s" run.prof" s" test/fixtures/memory-profile/run.f" PROFILED
   s" run's status" T-LABEL  0 T=
   s" ended" T-LABEL  16 AT 1 T=
   STAMPED
   s" MEMORY-PROFILE-TAKES:TAKE-PAGES" 0 SEES
   s" MEMORY-PROFILE-TAKES:TAKE-HEAP" 0 SEES
   s" MEMORY-PROFILE-TAKES:RESIZE-HEAP" 0 SEES
   s" MEMORY-PROFILE-TAKES:KEEP-PAGES" 0 SEES
   s" MEMORY-PROFILE-TAKES:GROW-PAGES" 8192 SEES
   s" MEMORY-PROFILE-TAKES:KEEP-HEAP" 500 SEES
   s" BLOCK-HEAP:TAKE" s" MEMORY-PROFILE-TAKES:KEEP-HEAP" 500 LEAF-HOLDS
   s" a loaded word's record holds its file" T-LABEL
   s" MEMORY-PROFILE-TAKES:GROW-HEAP" WORD-NAMED {: grow:n :}
   grow 0<> if
      grow FILE s" test/fixtures/memory-profile/takes.f" STR:ENDS-WITH?
   else false then TTRUE
   s" a word of the image's record holds none" T-LABEL
   s" ALLOC:RESIZE" WORD-NAMED {: resize:n :}
   resize 0<> if resize FILE STR:LEN else -1 then 0 T=
   s" MEMORY-PROFILE-TAKES:MAP-A" 0 SEES
   s" MEMORY-PROFILE-TAKES:MAP-B" 0 SEES
   s" MEMORY-PROFILE-TAKES:MAP-C" 0 SEES ;

\ Runs text, dir's file name, under --memory-profile and --check into
\ dir's check.prof, left in BUF: the status hb ended with.
: CHECKED ( str str str -- n ) {: dir:str name:str text:str :}
   dir s" check.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   dir name PROGRAM-BUF FS:JOIN-PATH PROGRAM-BUF swap >str {: program:str :}
   program text FS:WRITE-ALL
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --memory-profile" PROCESS:ARG  prof PROCESS:ARG
   s" --check" PROCESS:ARG  program PROCESS:ARG
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N
   dir s" check.prof" READ-PROFILE ;

\ A check's profile ends with the process whether or not the check rejects.
: CHECKS ( str -- ) {: dir:str :}
   dir s" good.f" s\" : GOOD ( -- n ) 1 ;\n" CHECKED
   s" a check's status" T-LABEL  0 T=
   s" a check's profile ended" T-LABEL  16 AT 1 T=
   STAMPED
   dir s" bad.f" s\" : BAD ( -- n ) ;\n" CHECKED
   s" a rejecting check's status" T-LABEL  EXIT-STATUS:REJECTED T=
   s" a rejecting check's profile ended" T-LABEL  16 AT 1 T= ;

\ A SIGKILL mid-run: the file holds what was live when it came.
: KILLED ( str -- ) {: dir:str :}
   dir s" kill.prof" s" test/fixtures/memory-profile/kill.f" PROFILED
   s" kill's status" T-LABEL  0 T<>
   s" not ended" T-LABEL  16 AT 0 T=
   s" MEMORY-PROFILE-TAKES:KEEP-PAGES" 4096 SEES
   s" MEMORY-PROFILE-TAKES:KEEP-HEAP" 500 SEES ;

\ Code rewound and a new word laid at the old one's address: the new word's
\ take is recorded under its own name, not the old one's.
: REWOUND ( str -- ) {: dir:str :}
   dir s" rewind.prof" s" test/fixtures/memory-profile/rewind.f" PROFILED
   s" rewind's status" T-LABEL  0 T=
   s" the new word's take is its own" T-LABEL
   s" MEMORY-PROFILE-NEW" s" MEMORY-PROFILE-REWIND:BUILD-NEW" TAKEN? TTRUE
   s" the old word's name takes nothing after the rewind" T-LABEL
   s" MEMORY-PROFILE-OLD" s" MEMORY-PROFILE-REWIND:BUILD-NEW" TAKEN? TFALSE ;

\ Forked children, of `fork` and from a task, take and exit: none of it reaches
\ the file, nor does their exit set its ended cell.
: FORKED ( str -- ) {: dir:str :}
   dir s" fork.prof" s" test/fixtures/memory-profile/fork.f" PROFILED
   s" fork's status" T-LABEL  0 T<>
   s" not ended" T-LABEL  16 AT 0 T=
   s" MEMORY-PROFILE-FORKS:PARENT-PAGES" 4096 SEES
   s" MEMORY-PROFILE-FORKS:CHILD-PAGES" UNSEEN
   s" MEMORY-PROFILE-FORKS:CHILD-HEAP" UNSEEN
   s" MEMORY-PROFILE-FORKS:TASK-CHILD-PAGES" UNSEEN ;

\ The container after the one at at. A container is kind, bytes, word, name's
\ length, name.
: CON-NEXT ( n -- n ) {: at:n :} at 3 cells + AT 7 + -8 and 4 cells + at + ;

\ The container at at added to sum: the next container's offset.
: TILE ( n n -- n n ) {: sum:n at:n :} sum at CELL + AT +  at CON-NEXT ;

\ Snapshot rec's first container. Its payload follows two cells: bytes, Rss,
\ VmHWM, live, events, containers, nodes.
: FIRST ( n -- n ) 16 + 7 cells + ;
: CONS ( n -- n ) 16 + 5 cells + AT ;

\ The bytes snapshot rec gives the nodes whose leaf is the word named leaf
\ and whose chain holds the word named name. Its nodes follow its containers,
\ each node and bytes.
: TAKEN-IN ( n str str -- n ) {: rec:n leaf:str name:str :}
   rec FIRST  rec CONS 0 ?do CON-NEXT loop {: at:n :}
   0  rec 16 + 6 cells + AT 0 ?do
      at i 2 * cells + AT  dup leaf LEAF?  swap name HOLDS?  and if
         at i 2 * 1+ cells + AT +
      then
   loop ;

\ A snapshot's containers sum to its Rss exactly.
: SUMS ( n str -- ) {: rec:n label:str :}
   label T-LABEL
   0  rec FIRST  rec CONS 0 ?do TILE loop drop
   rec 16 + CELL + AT T= ;

\ The container at at's name: its word's, else its own.
: CON-NAME ( n -- str ) {: at:n :}
   at 2 cells + AT {: w:n :}
   w 0<> if w NAME exit then
   BUF @ at + 4 cells + >BYTES  at 3 cells + AT >str ;

: MATCH? ( n n str -- bool ) {: at:n kind:n name:str :}
   at AT kind <> if false exit then
   name STR:LEN 0= if true exit then
   at CON-NAME name STR:= ;

\ The bytes of snapshot rec's containers of kind named name, any for "".
: HELD-BY ( n n str -- n ) {: rec:n kind:n name:str :}
   0  rec FIRST
   rec CONS 0 ?do
      dup kind name MATCH? if dup CELL + AT rot + swap then
      CON-NEXT
   loop drop ;

\ In the run.prof ENDS wrote, the last and the peak snapshots tile Rss; the
\ last gives TOUCH-PAGES' three written pages, HELD-PAGES' two and LAY-PAGES'
\ four to their words, never to HELD or CURSOR, cells holding their mappings'
\ starts.
: TILED ( str -- ) {: dir:str :}
   dir s" run.prof" READ-PROFILE
   s" a last snapshot" T-LABEL  112 AT 0<> TTRUE
   s" a peak snapshot" T-LABEL  120 AT 0<> TTRUE
   112 AT s" the last snapshot's containers sum to its Rss" SUMS
   120 AT s" the peak snapshot's containers sum to its Rss" SUMS
   s" the written pages are their word's" T-LABEL
   112 AT 10 s" MEMORY-PROFILE-TAKES:TOUCH-PAGES" HELD-BY 3 PAGE * T=
   s" the pages HELD's mapping holds are their word's" T-LABEL
   112 AT 10 s" MEMORY-PROFILE-TAKES:HELD-PAGES" HELD-BY 2 PAGE * T=
   s" a cell holding a span's start another word mapped does not name it" T-LABEL
   112 AT 10 s" MEMORY-PROFILE-TAKES:LAY-PAGES" HELD-BY 4 PAGE * T= ;

\ Pages a forked child shares at the exit snapshot are the shared container's.
: SHARED ( str -- ) {: dir:str :}
   dir s" shared.prof" s" test/fixtures/memory-profile/shared.f" PROFILED
   s" shared's status" T-LABEL  0 T=
   112 AT s" the shared run's last snapshot sums to its Rss" SUMS
   s" the pages a forked child shares are named so" T-LABEL
   112 AT 13 s" " HELD-BY 8192 >= TTRUE ;

\ Pages written with no event until the next call are in the peak snapshot.
: PEAKED ( str -- ) {: dir:str :}
   dir s" peak.prof" s" test/fixtures/memory-profile/peak.f" PROFILED
   s" peak's status" T-LABEL  0 T=
   s" the peak snapshot gives the written 64 MB to their word" T-LABEL
   120 AT 10 s" MEMORY-PROFILE-PEAK:WRITE-PAGES" HELD-BY $4000000 T= ;

$40000 constant OUT-CAP
$4000 constant ERR-CAP
create OUT OUT-CAP allot
create ERR ERR-CAP allot
variable OUT-U
variable ERR-U

\ tools/memory-report.f run on dir's file name: the status it ended with.
: REPORTS ( str str -- n ) {: dir:str name:str :}
   dir name PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/memory-report.f" PROC-ARGV+
   s" --" PROC-ARGV+  prof PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ OUT OUT-CAP >LEN ERR ERR-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   outu OUT-U !  erru ERR-U !  rc ;

: SAYS ( str -- ) {: text:str :}
   text T-LABEL  OUT OUT-U @ >str text STR:CONTAINS? TTRUE ;

: SAYS-NOT ( str -- ) {: text:str :}
   text T-LABEL  OUT OUT-U @ >str text STR:CONTAINS? TFALSE ;

\ The report gives what pages pages, in kB, the amount whole.
: SAYS-PAGES ( n str -- ) {: pages:n what:str :}
   SB-RESET  s"  " SB-APPEND  pages PAGE * 1024 / FMT:SB-INT  s"  kB  " SB-APPEND  what SB-APPEND
   SB$ SAYS ;

\ BIG-RESERVE is named past GROW, whose call to ENLARGE in a MATCH arm is a
\ jump.
: SAYS-GROWER ( -- )
   s\"   DYNAMIC-STORAGE:ENLARGE\n          4194304  MEMORY-PROFILE-TAKES:BIG-RESERVE\n" SAYS ;

\ GROW-HEAP's via ends at HEAP:FILL, whose quotation calls RESIZE-BYTES to pass
\ its cells in registers. On x86-64 FILL's quotation is a jump until dot
\ habu-pass-stack-cells-d2f481eb.
HB-TARGET-X86-64? 0= [if]
: SAYS-FILL ( -- )
   s" 700  MEMORY-PROFILE-TAKES:GROW-HEAP via ALLOC:RESIZE HEAP:FILL" SAYS ;
[then]
HB-TARGET-X86-64? [if]
: SAYS-FILL ( -- ) ;
[then]

\ dir's run.prof copied to bad.prof with its last snapshot's first container
\ a page larger.
: CORRUPT ( str -- ) {: dir:str :}
   dir s" run.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str
   BUF @ >BYTES CAP FS:READ-ALL {: len:n :}
   112 AT 16 + 7 cells + CELL + BUF @ + >CELL {: bytes:^ :}
   bytes @ 4096 + bytes !
   dir s" bad.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str
   BUF @ >BYTES len >str FS:WRITE-ALL ;

\ dir's run.prof copied to other.prof with the first digit of its header's
\ engine stamp changed.
: RESTAMP ( str -- ) {: dir:str :}
   dir s" run.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str
   BUF @ >BYTES CAP FS:READ-ALL {: len:n :}
   BUF @ 40 + >BYTES {: first:^u8 :}
   first c@ 1 xor >U8 first c!
   dir s" other.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str
   BUF @ >BYTES len >str FS:WRITE-ALL ;

\ The report of the ended run, of the killed one, of a corrupted file and of
\ another engine's.
: REPORTED ( str -- ) {: dir:str :}
   dir s" run.prof" REPORTS
   s" the ended run's report" T-LABEL  0 T=
   s" the program ended" SAYS
   s" live asked bytes at the last event" SAYS
   s" peak snapshot: " SAYS
   s" containers, summing to the resident total:" SAYS
   s"  kB  table  " SAYS
   s" 8192  MEMORY-PROFILE-TAKES:GROW-PAGES" SAYS
   s" resident by allocating word, with its callers:" SAYS
   3 s" MEMORY-PROFILE-TAKES:TOUCH-PAGES" SAYS-PAGES
   2 s" MEMORY-PROFILE-TAKES:HELD-PAGES" SAYS-PAGES
   s" 12288  MEMORY-PROFILE-TAKES:TAKE-FOR" SAYS
   s" 8192  MEMORY-PROFILE-TAKES:OWN-A" SAYS
   s" 4096  MEMORY-PROFILE-TAKES:OWN-B" SAYS
   s" MEMORY-PROFILE-TAKES:TAKE-VIA" SAYS-NOT
   SAYS-GROWER
   s\"   finally\n" SAYS-NOT
   s"   finally via" SAYS-NOT
   SAYS-FILL
   s"   HEAP:FILL" SAYS-NOT
   s\"   DYNAMIC-STORAGE:ACROSS-FORK\n" SAYS-NOT
   dir s" shared.prof" REPORTS
   s" the shared run's report" T-LABEL  0 T=
   s" shared with a forked child" SAYS
   dir s" kill.prof" REPORTS
   s" the killed run's report" T-LABEL  0 T=
   s" the program was killed" SAYS
   s" 4096  MEMORY-PROFILE-TAKES:KEEP-PAGES" SAYS
   dir CORRUPT
   dir s" bad.prof" REPORTS
   s" a corrupted container is rejected" T-LABEL  EXIT-STATUS:DATAERR T=
   s" the rejection says why" T-LABEL
   ERR ERR-U @ >str s" containers do not sum to its Rss" STR:CONTAINS? TTRUE
   dir RESTAMP
   dir s" other.prof" REPORTS {: rc:n :}
   s" another engine's stamp is rejected" T-LABEL
   ERR ERR-U @ >str s" another engine wrote the memory profile" STR:CONTAINS? TTRUE
   s" another engine's status" T-LABEL  rc EXIT-STATUS:DATAERR T= ;

\ Runs fixture under --memory-profile into dir's file name, also its argument,
\ then reads that file into BUF: the number the fixture prints last.
: PRINTED ( str str str -- n ) {: dir:str name:str fixture:str :}
   dir name PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   PROC-ARGV-RESET
   s" --memory-profile" PROC-ARGV+  prof PROC-ARGV+
   s" --load" PROC-ARGV+  fixture PROC-ARGV+  s" --" PROC-ARGV+  prof PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ OUT OUT-CAP >LEN ERR ERR-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   outu OUT-U !  erru ERR-U !
   fixture T-LABEL  rc 0 T=
   prof BUF @ >BYTES CAP FS:READ-ALL drop
   0 0  outu 0 ?do                         \ ( n last ): the number read, the last whole one
      OUT i + c@ dup STR:DIGIT? if
         STR:DIGIT-VALUE rot 10 * + nip dup
      else drop nip 0 swap then
   loop nip ;

: REQUIRED ( str -- ) {: dir:str :}
   dir s" require.prof" s" test/fixtures/memory-profile/require.f" PROFILED
   s" require's status" T-LABEL  0 T= ;

\ The dense mapping's pages are all its word's at the last snapshot, though
\ the sparse mapping it merges with is scanned in more runs than the kernel's
\ buffer holds.
: SPARSE ( str -- ) {: dir:str :}
   dir s" sparse.prof" s" test/fixtures/memory-profile/sparse.f" PRINTED
   {: dense:n :}
   s" the dense mapping's pages are its word's" T-LABEL
   112 AT 10 s" MEMORY-PROFILE-SPARSE:DENSE-PAGES" HELD-BY dense T= ;

\ The exit snapshot gives a live heap block's bytes, every page of it written,
\ to the word that took it, and none of them to anonymous memory no call
\ holds; and 256 written blocks of 1000 bytes their 256000 bytes.
: BLOCKED ( str -- ) {: dir:str :}
   dir s" block.prof" s" test/fixtures/memory-profile/block.f" PRINTED
   {: bytes:n :}
   s" the heap block's bytes are its word's" T-LABEL
   112 AT s" BLOCK-HEAP:TAKE" s" MEMORY-PROFILE-BLOCK:KEEP-BLOCK" TAKEN-IN bytes T=
   s" anonymous memory no call holds is less than the block" T-LABEL
   112 AT 11 s" " HELD-BY bytes < TTRUE
   s" the small heap blocks' bytes are their word's" T-LABEL
   112 AT s" BLOCK-HEAP:TAKE" s" MEMORY-PROFILE-BLOCK:KEEP-SMALL" TAKEN-IN 256000 T= ;

\ pool.f's KEEP keeps seven blocks of 1 kB, each written at both ends.
: POOLED ( str -- ) {: dir:str :}
   dir s" pool.prof" s" test/fixtures/memory-profile/pool.f" PRINTED {: moved:n :}
   s" a take from an existing chunk moves no live asked bytes" T-LABEL  moved 0 T=
   s" ARENA-PAGES:POOL-TAKE" s" MEMORY-PROFILE-POOL:KEEP" 7168 LEAF-HOLDS
   s" the kept blocks' resident bytes are their taker's" T-LABEL
   112 AT s" ARENA-PAGES:POOL-TAKE" s" MEMORY-PROFILE-POOL:KEEP" TAKEN-IN 7168 T=
   112 AT s" the pool run's last snapshot sums to its Rss" SUMS ;

\ The bytes of snapshot rec's recorded memory whose allocating word's name
\ starts with prefix.
: HELD-UNDER ( n str -- n ) {: rec:n prefix:str :}
   0  rec FIRST
   rec CONS 0 ?do
      dup 10 s" " MATCH? if
         dup CON-NAME prefix STR:STARTS-WITH? if dup CELL + AT rot + swap then
      then
      CON-NEXT
   loop drop ;

\ The bytes snapshot rec gives the nodes whose chain holds the word named name:
\ its pairs of a node and its bytes follow its containers.
: HELD-IN ( n str -- n ) {: rec:n name:str :}
   rec FIRST  rec CONS 0 ?do CON-NEXT loop {: at:n :}
   0  rec 16 + 6 cells + AT 0 ?do
      at i 2 * cells + AT name HOLDS? if at i 2 * 1+ cells + AT + then
   loop ;

\ Whether the profile names a word whose name starts with prefix.
: NAMED-UNDER? ( str -- bool ) {: prefix:str :}
   RECORDS begin dup 8 AT < while
      dup AT 2 = if dup NAME prefix STR:STARTS-WITH? if drop true exit then then
      NEXT
   repeat drop false ;

\ The profile names the word named name: HELD-IN answers 0 for a name it
\ lacks, so a bound on a renamed word would hold.
: KNOWN ( str -- ) {: name:str :}  name T-LABEL  name NAMED? TTRUE ;

\ The checker's tables are the memory ARENA-PAGES' words map, bounded in the
\ 16 kB pages the counts below were taken in: a finer page holds no more.
$4000 constant COARSE
6 constant POOL-PAGES     \ the pool chunk's, which the tables' first blocks fill to 87 kB
1 constant RECORD-PAGES   \ the record table's

\ REQUIRES:STAMP maps the file runs and nothing else; this test's records bound them.
: SMALL ( str -- ) {: dir:str :}
   dir s" empty.prof" s" test/fixtures/memory-profile/empty.f" PROFILED
   s" empty's status" T-LABEL  0 T=
   s" REQUIRES:STAMP" KNOWN
   s" ARENA-PAGES:" T-LABEL  s" ARENA-PAGES:" NAMED-UNDER? TTRUE
   112 AT s" REQUIRES:STAMP" HELD-IN {: ids:n :}
   ndict@ cells COARSE + 1- COARSE / COARSE * {: room:n :}
   s" an empty program's file runs hold at most a cell for each record" T-LABEL
   ids room max room T=
   POOL-PAGES RECORD-PAGES + COARSE * {: most:n :}
   s" its other checker tables hold their first blocks and the record table" T-LABEL
   112 AT s" ARENA-PAGES:" HELD-UNDER ids - most max most T= ;

\ The empty program's run in the empty.prof SMALL wrote. Fails on an unmap of
\ memory never mapped, such as a table of no bytes unmapped at address 0.
: UNMAPPED ( str -- ) {: dir:str :}
   dir s" empty.prof" READ-PROFILE
   s" an empty program unmaps no memory it never mapped" T-LABEL
   STRAYS AT 0 T= ;

\ A load of file.f makes 128 effect records of 48 B, their contents of 72 B and its rows'
\ 254 nodes of 80 B: 35,680 B, within one 64 kB grain of the effect store with the
\ engine words it calls read back. The index entries of its nodes and contents, 24 B
\ each in tables that double from 64, reach 512 and 256: 18,432 B, a second grain.
\ Sixteen loads kept are 570 kB.
$10000 constant GRAIN                 \ USIGS-GRAIN
\ A load interns about 135 symbols, its words, its type and the engine words it calls, at 32 B
\ in SYMS, 48 B in HIDX and a name under 16 B in SYM-STR: 13 kB, and sixteen kept 170 kB. Its
\ file's end cuts them, so SYMS and HIDX keep one load's and the image's, a page each, and the
\ names stay in SYM-STR's 16 kB boot pool, which the profile sees only once it grows.
2 constant SYMBOL-PAGES
\ A load of derived.f names 48 words of 32 B, then the package of a public STRUCTURE and ENUM:
\ sixteen loads' names, 25 kB, outgrow the boot pool unless each file's end cuts its own.
\ A load's 129 records and the two engine words it calls take an entry each in the record
\ table; its end cuts the load's, and a cut that empties a quarter of the entries repacks, so
\ the table keeps one load's, under 3/4 of 256 slots of 32 B: 8 kB, a page.
1 constant RECORD-TABLE-PAGES

\ The profile in BUF, of files.f's sixteen loads, holds one load's working set in the
\ effect stores (the check labelled label), in the symbol tables and in the record table,
\ and the symbol names in their boot pool.
: ONE-LOAD ( str -- ) {: label:str :}
   s" CHECK:USIGS-GROW" KNOWN  s" CHECK:UIX-ENT-GROW" KNOWN
   s" CHECK:CHX-ENT-GROW" KNOWN
   112 AT s" CHECK:USIGS-GROW" HELD-IN  112 AT s" CHECK:UIX-ENT-GROW" HELD-IN +
   112 AT s" CHECK:CHX-ENT-GROW" HELD-IN +  112 AT s" CHECK:NORET-ENSURE" HELD-IN +
   {: held:n :}
   2 GRAIN * {: most:n :}
   label T-LABEL  held most max most T=
   s" CHECK:SYM-GROW" KNOWN  s" CHECK:HIDX-BUILD" KNOWN
   112 AT s" CHECK:SYM-GROW" HELD-IN  112 AT s" CHECK:HIDX-BUILD" HELD-IN +  {: syms:n :}
   SYMBOL-PAGES COARSE * {: room:n :}
   s" and the symbol tables one load's symbols" T-LABEL
   syms room max room T=
   s" and the symbol names their boot pool" T-LABEL
   112 AT s" CHECK:SYM-STR-ENSURE" HELD-IN 0 T=
   s" CHECK:RT-ROOM" KNOWN
   112 AT s" CHECK:RT-ROOM" HELD-IN {: recs:n :}
   RECORD-TABLE-PAGES COARSE * {: pages:n :}
   s" and the record table one load's records" T-LABEL
   recs pages max pages T= ;

: FILED ( str -- ) {: dir:str :}
   dir s" files.prof" s" test/fixtures/memory-profile/files.f" PROFILED
   s" files' status" T-LABEL  0 T=
   s" sixteen loads leave the effect stores one load's working set" ONE-LOAD
   dir s" derived.prof" s" test/fixtures/memory-profile/derived-files.f" PROFILED
   s" derived files' status" T-LABEL  0 T=
   s" sixteen loads naming a package after their words leave the names their boot pool" T-LABEL
   112 AT s" CHECK:SYM-STR-ENSURE" HELD-IN 0 T= ;

\ A does> definer the checker withholds closes the rollback frame its check opened:
\ one left open makes every later file load run as inside a checker scope, which
\ its end never cuts.
: WITHHELD ( str -- ) {: dir:str :}
   dir s" withheld.prof" s" test/fixtures/memory-profile/withheld-files.f" PROFILED
   s" withheld files' status" T-LABEL  0 T=
   s" a withheld definer leaves no checker frame open: sixteen loads keep one load's working set"
   ONE-LOAD ;

\ The first CPU this process may run on, -1 for none.
: FIRST-CPU ( ^ARENA:arena -- n )
   OS-CPU:ALLOWED-MASK {: mask:^ :}
   mask VEC:COUNT 8 * 0 ?do
      mask i 3 rshift VEC:AT c@  i 7 and rshift  1 and 0<> if i unloop exit then
   loop -1 ;

\ Pinned to one CPU, a waiter that spins keeps the CPU from the lock's holder
\ past a minute; with waiters that sleep the run ends in under a second.
: CONTENDED ( str -- ) {: dir:str :}
   dir s" contend.prof" PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   [: FIRST-CPU ;] ARENA:WITH {: cpu:n :}
   s" a CPU to pin to" T-LABEL  cpu 0< TFALSE
   s" /usr/bin/taskset" PROCESS:NEW
   s" -c" PROCESS:ARG  cpu FMT:INT$ PROCESS:ARG  ENGINE-CANDIDATE:PATH$ PROCESS:ARG
   s" --memory-profile" PROCESS:ARG  prof PROCESS:ARG
   s" --load" PROCESS:ARG  s" test/fixtures/memory-profile/contend.f" PROCESS:ARG
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N {: rc:n :}
   s" eight tasks pinned to one CPU end 0" T-LABEL  rc 0 T= ;

: RUN ( -- )
   T-RESET
   CAP MEM-ALLOC-PTR >N BUF !
   s" memory-profile" FS:MKTEMP-DIR {: dir:str :}
   dir ENDS  dir CHECKS  dir KILLED  dir FORKED  dir REWOUND  dir TILED  dir SHARED  dir PEAKED
   dir REPORTED  dir SPARSE  dir BLOCKED  dir POOLED  dir REQUIRED  dir SMALL
   dir UNMAPPED  dir FILED  dir WITHHELD  dir CONTENDED
   dir FS:REMOVE-TREE
   T-REPORT ;

RUN
;package
