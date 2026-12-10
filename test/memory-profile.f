\ hb --memory-profile FILE: a program that takes and frees known sizes through
\ named words (test/fixtures/memory-profile/takes.f) leaves FILE's caller tree
\ holding exactly the asked bytes each word keeps live, after a normal end and
\ after a SIGKILL, its forked children record nothing there
\ (test/fixtures/memory-profile/fork.f), and code rewound under a word is
\ named again for the word laid over it (test/fixtures/memory-profile/rewind.f).
\ Each case starts a fresh hb: the flag is read at its start.
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/engine-candidate.f
require src/lib/engine-id.f

package MEMORY-PROFILE-TEST
private

CAST: >CELL ( n -- ^n )
CAST: >BYTES ( n -- ^u8 )
: >N ( ^u8 -- n ) NULL-PTR - ;

$1000000 constant CAP
104 constant RECORDS     \ the header's bytes
1024 constant PATH-CAP
create PATH-BUF PATH-CAP allot
variable BUF

\ The profile's cell at offset off.
: AT ( n -- n ) BUF @ + >CELL @ ;

\ Word record w's name, empty for 0, no Habu word.
: NAME ( n -- str ) {: w:n :}
   w 0= if s" " exit then
   BUF @ w + 16 + >BYTES  w 8 + AT >str ;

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
\ 2, length, name.
: NEXT ( n -- n ) dup AT 1 = if 32 + else dup 8 + AT 16 + 7 + -8 and + then ;

\ The asked bytes live under the word named name: the sum over the nodes whose
\ chain holds it, or, for leaf, whose leaf it is.
: LIVE ( str bool -- n ) {: name:str leaf:bool :}
   0 RECORDS begin dup 8 AT < while
      dup AT 1 = if
         dup 24 + AT 0<> if
            dup name leaf if LEAF? else HOLDS? then
            if dup 24 + AT rot + swap then
         then
      then
      NEXT
   repeat drop ;

\ Whether a word record names name.
: NAMED? ( str -- bool ) {: name:str :}
   RECORDS begin dup 8 AT < while
      dup AT 2 = if dup NAME name STR:= if drop true exit then then
      NEXT
   repeat drop false ;

: SEES ( str n -- ) {: name:str want:n :}
   name T-LABEL  name false LIVE want T= ;

\ x86-64's callers may include stale return addresses; a mapping's leaf is exact.
: LEAF-SEES ( str n -- ) {: name:str want:n :}
   name T-LABEL  name true LIVE want T= ;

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

\ Runs fixture under --memory-profile into dir's file name, then reads that
\ file into BUF: the status rc hb ended with.
: PROFILED ( str str str -- n ) {: dir:str name:str fixture:str :}
   dir name PATH-BUF FS:JOIN-PATH PATH-BUF swap >str {: prof:str :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --memory-profile" PROCESS:ARG  prof PROCESS:ARG
   s" --load" PROCESS:ARG  fixture PROCESS:ARG
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N
   prof BUF @ >BYTES CAP FS:READ-ALL drop ;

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
   s" MEMORY-PROFILE-TAKES:MAP-A" 0 LEAF-SEES
   s" MEMORY-PROFILE-TAKES:MAP-B" 0 LEAF-SEES
   s" MEMORY-PROFILE-TAKES:MAP-C" 0 LEAF-SEES ;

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

: RUN ( -- )
   T-RESET
   CAP MEM-ALLOC-PTR >N BUF !
   s" memory-profile" FS:MKTEMP-DIR {: dir:str :}
   dir ENDS  dir KILLED  dir FORKED  dir REWOUND
   dir FS:REMOVE-TREE
   T-REPORT ;

RUN
;package
