\ install-e2e.f - installs into a scratch HOME while an hb started through the
\ installed engine is loading. Trees A and B copy this checkout and differ only
\ in src/install-race-x.f and src/install-race-y.f, whose RACE-X and RACE-Y
\ answer 1 in A and 2 in B. With A installed, a reader loads x.f, blocks on a
\ pipe the test holds while B is installed, then loads y.f: it says done only if
\ the two answers match, so it read one release's pair whole. A's tree outlives
\ two installs of B while the reader runs and goes at the next. FRESH reads a
\ release installed before it starts, DEAD installs over every leftover a killed
\ install can leave, and BOTH runs two installs at once. A is no jj workspace
\ and holds a REVISION, which its installed tree keeps; that tree also holds
\ this checkout's language card and forth.md byte for byte, and not the test/
\ that A holds. An installed tree takes no write, and a later install still
\ sweeps it. The scratch HOME's bundle directory holds a library and a
\ LICENSES/ text, and the trees' bin/ copies of them, the library a link; the
\ installed tree holds both as files with their bytes, and on macOS, whose
\ install carries no bundle file, neither. Before any install, one from a tree
\ whose bin/ lacks the library is refused. Each install leaves the scratch
\ HOME's .local/bin/hb a link reading ../lib/habu/bin/hb that resolves to the
\ installed engine, whether it found none, a regular file (DEAD, beside a
\ bin/hb.next a dead install left) or a link elsewhere (BOTH).
require src/core/exit-status.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fs-identity.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/engine-candidate.f
require src/lib/vector.f
require src/lib/heap.f
require src/core/include.f
require src/compiler/target/model.f

package INSTALL-E2E
private

$1000 constant IO-CAP
create ROOT PATH-CAP allot variable ROOT-U
create HOME PATH-CAP allot variable HOME-U
create TREE-A PATH-CAP allot variable TREE-A-U
create TREE-B PATH-CAP allot variable TREE-B-U
create READER PATH-CAP allot variable READER-U
create ENGINE PATH-CAP allot variable ENGINE-U
create TREES PATH-CAP allot variable TREES-U
create LINK PATH-CAP allot variable LINK-U
create NEXT PATH-CAP allot variable NEXT-U
create HB PATH-CAP allot variable HB-U
create HB-NEXT PATH-CAP allot variable HB-NEXT-U
create KEPT PATH-CAP allot variable KEPT-U
create INTO PATH-CAP allot variable INTO-U
create TO PATH-CAP allot variable TO-U
create PATH PATH-CAP allot
IO-CAP BUFFER: OUT variable OUT-U
variable TREES-N

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: HOME$ ( -- str ) HOME HOME-U @ >str ;
: TREE-A$ ( -- str ) TREE-A TREE-A-U @ >str ;
: TREE-B$ ( -- str ) TREE-B TREE-B-U @ >str ;
: READER$ ( -- str ) READER READER-U @ >str ;
: ENGINE$ ( -- str ) ENGINE ENGINE-U @ >str ;
: TREES$ ( -- str ) TREES TREES-U @ >str ;
: LINK$ ( -- str ) LINK LINK-U @ >str ;
: NEXT$ ( -- str ) NEXT NEXT-U @ >str ;
: HB$ ( -- str ) HB HB-U @ >str ;
: HB-NEXT$ ( -- str ) HB-NEXT HB-NEXT-U @ >str ;
: KEPT$ ( -- str ) KEPT KEPT-U @ >str ;
: INTO$ ( -- str ) INTO INTO-U @ >str ;
: TO$ ( -- str ) TO TO-U @ >str ;

: INTO! ( str -- ) {: s:str :}
   s STR:DATA INTO s STR:LEN BYTE-COPY s STR:LEN INTO-U ! ;

\ Checkout path p as the same path in the tree being made.
: TO! ( str -- ) {: s:str :}
   SOURCE-ROOT:CWD$ STR:LEN 1 + {: ru:n :}
   INTO$ s STR:DATA ru + s STR:LEN ru - >str TO FS:JOIN-PATH TO-U ! ;

\ Symlinks are not carried, as the installer carries none.
: CARRY? ( str -- bool ) {: s:str :}
   s FS:SYMLINK? if false exit then
   s FS:DIR? if s TO! TO$ FS:MAKE-DIRS then
   true ;

: CARRY ( str -- ) {: p:str :}
   p TO!  p TO$ FS:COPY-FILE-STREAM ;

: CARRY-DIR ( str -- )
   SOURCE-ROOT:CWD$ swap PATH FS:JOIN-PATH {: u:n :}
   PATH u >str [: CARRY? ;] [: CARRY ;] FS:WALK-FILES-IF ;

: CARRY-BIN ( -- )
   INTO$ s" bin" TO FS:JOIN-PATH TO-U ! TO$ FS:MAKE-DIRS
   INTO$ s" bin/hb" TO FS:JOIN-PATH TO-U !
   ENGINE-CANDIDATE:PATH$ TO$ FS:COPY-FILE-STREAM
   TO$ FS:CHMOD-X
   SOURCE-ROOT:CWD$ s" bin/hb.map" PATH FS:JOIN-PATH {: u:n :}
   INTO$ s" bin/hb.map" TO FS:JOIN-PATH TO-U !
   PATH u >str TO$ FS:COPY-FILE-STREAM ;

: CARD$ ( -- str ) s" docs/forth-card.md" ;
: REF$ ( -- str ) s" docs/forth.md" ;

: CARRY-DOC ( str -- )
   SOURCE-ROOT:CWD$ swap PATH FS:JOIN-PATH {: u:n :}
   PATH u >str CARRY ;

: CARRY-DOCS ( -- )
   INTO$ s" docs" TO FS:JOIN-PATH TO-U ! TO$ FS:MAKE-DIRS
   CARD$ CARRY-DOC  REF$ CARRY-DOC ;

: RACE! ( str str -- ) {: rel:str data:str :}
   INTO$ rel TO FS:JOIN-PATH TO-U !
   TO$ data FS:WRITE-ALL ;

: LIB-NAME$ ( -- str ) s" libinstall-e2e.so" ;
: LIB-BYTES$ ( -- str ) s" a bundled library" ;
: TEXT-NAME$ ( -- str ) s" LICENSES/install-e2e-COPYING" ;
: TEXT-BYTES$ ( -- str ) s" its licence text" ;
: LIB-REL$ ( -- str ) s" bin/libinstall-e2e.so" ;
: TEXT-REL$ ( -- str ) s" bin/LICENSES/install-e2e-COPYING" ;

\ dir/rel holding data, its directories made.
: PUT ( str str str -- ) {: dir:str rel:str data:str :}
   dir rel TO FS:JOIN-PATH TO-U !
   TO$ STR:DATA  TO$ STR:LEN TO$ FS:BASENAME STR:LEN - 1 -  >str FS:MAKE-DIRS
   TO$ data FS:WRITE-ALL ;

\ The scratch HOME's bundle directory for this host, the library's bytes beside
\ it under ROOT for the trees' links to name.
: WRITE-BUNDLE ( -- )
   HOME$ s" .local/opt/habu-bundle" PATH FS:JOIN-PATH {: u:n :}
   PATH u >str RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME
   KEPT FS:JOIN-PATH {: k:n :}
   KEPT k >str LIB-NAME$ LIB-BYTES$ PUT
   KEPT k >str TEXT-NAME$ TEXT-BYTES$ PUT
   ROOT$ LIB-NAME$ LIB-BYTES$ PUT ;

\ The tree's bin/ copies, as hb-build places them beside an engine, the
\ library a link.
: BUNDLE-BIN ( -- )
   INTO$ TEXT-REL$ TEXT-BYTES$ PUT
   ROOT$ LIB-NAME$ PATH FS:JOIN-PATH {: u:n :}
   INTO$ LIB-REL$ TO FS:JOIN-PATH TO-U !
   PATH u >str TO$ FS:MAKE-SYMLINK ;

: COPY-TREE ( str -- )
   INTO!
   s" src" CARRY-DIR
   s" tools" CARRY-DIR
   CARRY-DOCS
   CARRY-BIN
   BUNDLE-BIN ;

: REV-A ( -- str ) s" 0123456789abcdef0123456789abcdef01234567" ;

: WRITE-A ( -- )
   TREE-A$ COPY-TREE
   INTO$ s" test/install-e2e.f" S\" \\ a test the install leaves out\n" PUT
   s" src/install-race-x.f" S\" : RACE-X ( -- n ) 1 ;\n" RACE!
   s" src/install-race-y.f" S\" : RACE-Y ( -- n ) 1 ;\n" RACE!
   s" REVISION" REV-A RACE! ;

: WRITE-B ( -- )
   TREE-B$ COPY-TREE
   s" src/install-race-x.f" S\" : RACE-X ( -- n ) 2 ;\n" RACE!
   s" src/install-race-y.f" S\" : RACE-Y ( -- n ) 2 ;\n" RACE! ;

: READER+ ( str -- ) {: s:str :}
   READER$ s FS:APPEND-FILE ;

\ The reader writes with `write`, so each line reaches the pipe at once.
: WRITE-READER ( -- )
   ROOT$ s" reader.f" READER FS:JOIN-PATH READER-U !
   S\" require src/install-race-x.f\npackage INSTALL-E2E-READER\n" READER+
   S\" private\n1 BUFFER: CH\npublic\n" READER+
   S\" : SAY ( str -- )\n   {: s:str :}\n" READER+
   S\"    1 s write drop  10 CH c!  1 CH 1 >str write drop ;\n" READER+
   S\" : AWAIT ( -- )\n" READER+
   S\"    begin 0 CH 1 SPAN:MAKE read 1 = while CH c@ 10 = if exit then repeat ;\n" READER+
   S\" : VERDICT ( bool -- ) if s\q done\q else s\q mixed\q then SAY ;\n" READER+
   S\" ;package\ns\q loaded\q INSTALL-E2E-READER:SAY\n" READER+
   S\" INSTALL-E2E-READER:AWAIT\nrequire src/install-race-y.f\n" READER+
   S\" RACE-X RACE-Y = INSTALL-E2E-READER:VERDICT\n" READER+ ;

: HOME-PATHS! ( -- )
   ROOT$ s" home" HOME FS:JOIN-PATH HOME-U !
   HOME$ s" .local/lib/habu/bin/hb" ENGINE FS:JOIN-PATH ENGINE-U !
   HOME$ s" .local/lib/habu-trees" TREES FS:JOIN-PATH TREES-U !
   HOME$ s" .local/lib/habu" LINK FS:JOIN-PATH LINK-U !
   HOME$ s" .local/lib/habu.next" NEXT FS:JOIN-PATH NEXT-U !
   HOME$ s" .local/bin/hb" HB FS:JOIN-PATH HB-U !
   HOME$ s" .local/bin/hb.next" HB-NEXT FS:JOIN-PATH HB-NEXT-U ! ;

: SETUP ( -- )
   s" habu-install-e2e" FS:MKTEMP-DIR {: d:str :}
   d FS:CLEANUP-TREE+
   d STR:DATA ROOT d STR:LEN BYTE-COPY d STR:LEN ROOT-U !
   HOME-PATHS!
   ROOT$ s" a" TREE-A FS:JOIN-PATH TREE-A-U !
   ROOT$ s" b" TREE-B FS:JOIN-PATH TREE-B-U !
   WRITE-BUNDLE WRITE-A WRITE-B WRITE-READER ;

: SPAWN-INSTALL ( str -- pid ) {: tree:str :}
   tree s" bin/hb" PATH FS:JOIN-PATH {: hbu:n :}
   PATH hbu >str PROCESS:NEW
   s" --load" PROCESS:ARG
   s" tools/install.f" PROCESS:ARG
   s" HOME" HOME$ PROCESS:ENV
   tree PROCESS:CWD
   PROCESS:SPAWN ;

: INSTALLED ( pid -- )
   PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T= ;

: INSTALL ( str -- ) SPAWN-INSTALL INSTALLED ;

\ B's tree without its library: the install is refused before it writes, as the
\ next install's one tree shows; macOS carries no bundle file.
: UNBUNDLED ( -- )
   HB-TARGET-MACOS? if exit then
   s" an install from a tree whose bin/ lacks a bundle file is refused" T-LABEL
   TREE-B$ INTO!
   INTO$ LIB-REL$ TO FS:JOIN-PATH TO-U !
   TO$ FS:REMOVE-FILE
   TREE-B$ SPAWN-INSTALL PROCESS:WAIT PROCESS:STATUS>RC RC>N
   EXIT-STATUS:NOINPUT T=
   BUNDLE-BIN ;

: TREE+ ( str -- )
   drop 1 TREES-N +! ;

: COUNT-TREES ( -- n )
   0 TREES-N !
   TREES$ [: TREE+ ;] FS-LIST:EACH
   TREES-N @ ;

: KEEP-NAME ( str -- ) {: s:str :}
   TREES$ s KEPT FS:JOIN-PATH KEPT-U ! ;

\ Run with one tree in habu-trees, so KEPT names it.
: RECORD-TREE ( -- ) TREES$ [: KEEP-NAME ;] FS-LIST:EACH ;

: LAID-OUT ( -- )
   COUNT-TREES 1 T=
   LINK$ FS:SYMLINK? TTRUE
   NEXT$ FS:TRY-LSTAT TFALSE ;

\ The hb on PATH is a link reading ../lib/habu/bin/hb, to the installed engine.
: HB-LINKED ( -- )
   HB$ FS:SYMLINK? dup TTRUE 0= if exit then
   HB$ OUT IO-CAP SPAN:MAKE FS:READ-LINK {: n:n :}
   OUT n >str s" ../lib/habu/bin/hb" T$=
   HB$ ENGINE$ FS:SAMEFILE TTRUE ;

\ A regular file, then a link to A's engine, where the hb link goes.
: HB-FILE! ( -- )
   HB$ FS:REMOVE-FILE  HB$ s" an older hb" FS:WRITE-ALL ;

: HB-ELSEWHERE! ( -- )
   HB$ FS:REMOVE-FILE
   TREE-A$ s" bin/hb" PATH FS:JOIN-PATH {: u:n :}
   PATH u >str HB$ FS:MAKE-SYMLINK ;

: PUBLISHED ( -- )
   NEXT$ FS:TRY-LSTAT TFALSE
   ENGINE$ FS:FILE? TTRUE ;

\ An install sweeps before it publishes, so A's tree is the link's target
\ through B's first install and only the reader keeps it through the second.
: HELD ( n -- )
   COUNT-TREES swap T=
   KEPT$ FS:DIR? TTRUE ;

: SWEPT ( -- )
   s" a later install sweeps a read-only tree" T-LABEL
   TREE-B$ INSTALL
   KEPT$ FS:TRY-LSTAT TFALSE ;

\ Run from the scratch root, which is no tree, so its requires resolve in the
\ installed engine's tree.
: SPAWN-READER ( fd fd -- pid ) {: in:fd out:fd :}
   ENGINE$ PROCESS:NEW
   s" --load" PROCESS:ARG
   READER$ PROCESS:ARG
   s" HOME" HOME$ PROCESS:ENV
   ROOT$ PROCESS:CWD
   0 >FD in PROCESS:FD
   1 >FD out PROCESS:FD
   PROCESS:SPAWN ;

: REAP ( pid -- )
   PROCESS:WAIT MATCH PROCESS:status
      exited OF 0 T= ENDOF
      signaled OF 128 + 0 T= ENDOF
   ;MATCH ;

: READ-SOME ( fd -- n ) {: r:fd :}
   r FD>N OUT OUT-U @ + IO-CAP OUT-U @ - SPAN:MAKE read ;

: MORE ( fd -- bool )
   READ-SOME dup 0 > if OUT-U +! true exit then
   drop false ;

: LINE? ( -- bool ) OUT OUT-U @ >str S\" \n" STR:CONTAINS? ;

: AWAIT-LINE ( fd -- )
   begin LINE? 0= if dup MORE else false then while repeat drop ;

: DRAIN ( fd -- ) begin dup MORE while repeat FD>N close ;

: GO ( fd -- ) {: w:fd :}
   w [: w FD>N S\" go\n" write drop ;] FD:WITH-NOSIGPIPE ;

\ Each case starts its own reader: the load under test is that process's.
: IN-FLIGHT ( -- )
   s" a load in flight reads its own release whole" T-LABEL
   RECORD-TREE
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   in-r out-w SPAWN-READER {: child:pid :}
   in-r FD>N close  out-w FD>N close
   0 OUT-U !
   out-r AWAIT-LINE
   OUT OUT-U @ >str S\" loaded\n" STR:= if
      TREE-B$ INSTALL 2 HELD  TREE-B$ INSTALL 3 HELD  in-w GO
   then
   in-w FD>N close
   child REAP
   out-r DRAIN
   OUT OUT-U @ >str S\" loaded\ndone\n" T$=
   SWEPT ;

: READ-WHOLE ( -- )
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   in-w FD>N close
   in-r out-w SPAWN-READER {: child:pid :}
   in-r FD>N close  out-w FD>N close
   0 OUT-U !
   child REAP
   out-r DRAIN
   OUT OUT-U @ >str S\" loaded\ndone\n" T$= ;

: FRESH ( -- )
   s" a load started after an install reads that release whole" T-LABEL
   READ-WHOLE ;

: TREE-PATH ( str -- str ) {: s:str :}
   TREES$ s PATH FS:JOIN-PATH PATH swap >str ;

\ A partial tree, a complete one nobody runs and the staged link naming it.
: DEAD! ( -- )
   s" tree-dead-0/src" TREE-PATH FS:MAKE-DIRS
   s" tree-dead-1/bin" TREE-PATH FS:MAKE-DIRS
   ENGINE-CANDIDATE:PATH$ s" tree-dead-1/bin/hb" TREE-PATH
   FS:COPY-FILE-STREAM
   s" habu-trees/tree-dead-1" NEXT$ FS:MAKE-SYMLINK
   s" elsewhere" HB-NEXT$ FS:MAKE-SYMLINK ;

: GONE ( str -- ) TREE-PATH FS:TRY-LSTAT TFALSE ;

: DEAD ( -- )
   s" an install removes what a dead install left" T-LABEL
   DEAD! HB-FILE!
   TREE-A$ INSTALL
   s" tree-dead-0" GONE  s" tree-dead-1" GONE
   PUBLISHED
   READ-WHOLE
   s" an install replaces a regular file at bin/hb with the link" T-LABEL
   HB-LINKED ;

: BOTH ( -- )
   s" two installs at once publish one tree whole" T-LABEL
   HB-ELSEWHERE!
   TREE-A$ SPAWN-INSTALL  TREE-B$ SPAWN-INSTALL {: a:pid b:pid :}
   a INSTALLED  b INSTALLED
   PUBLISHED
   READ-WHOLE
   s" an install repoints a bin/hb that links elsewhere" T-LABEL
   HB-LINKED ;

: REVISION-KEPT ( -- )
   s" an install from a copy keeps its REVISION" T-LABEL
   LINK$ s" REVISION" PATH FS:JOIN-PATH {: u:n :}
   PATH u >str OUT IO-CAP FS:READ-ALL {: got:n :}
   OUT got >str REV-A T$= ;

\ The installed tree's rel is a file holding want.
: BIN-HOLDS ( str str -- ) {: rel:str want:str :}
   LINK$ rel TO FS:JOIN-PATH TO-U !
   TO$ FS:SYMLINK? TFALSE
   TO$ OUT IO-CAP FS:READ-ALL {: got:n :}
   OUT got >str want T$= ;

: BIN-ABSENT ( str -- ) {: rel:str :}
   LINK$ rel TO FS:JOIN-PATH TO-U !
   TO$ FS:TRY-LSTAT TFALSE ;

: BUNDLE-KEPT ( -- )
   HB-TARGET-MACOS? if
      s" a macOS install carries no bundled library" T-LABEL
      LIB-REL$ BIN-ABSENT
      s" a macOS install carries no bundled licence text" T-LABEL
      TEXT-REL$ BIN-ABSENT
      exit
   then
   s" an installed tree holds the bundled library beside hb as a file" T-LABEL
   LIB-REL$ LIB-BYTES$ BIN-HOLDS
   s" an installed tree holds the bundled licence text" T-LABEL
   TEXT-REL$ TEXT-BYTES$ BIN-HOLDS ;

\ The doc at path d under root r appended to v.
: DOC+ ( str str ^VEC:vector<u8> -- ) {: r:str d:str v:^ :}
   r d PATH FS:JOIN-PATH {: u:n :}
   PATH u >str v FS:READ-FILE+ TTRUE ;

: DOCS ( str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: d:str want:^ got:^ :}
   SOURCE-ROOT:CWD$ d want DOC+
   LINK$ d got DOC+
   got VEC:BYTES want VEC:BYTES T$= ;

: DOC-GOT ( str ^VEC:vector<u8> -- ) {: d:str want:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: got:^ :}
   [: d want got DOCS ;] [: got VEC:DELETE ;] finally ;

\ The installed tree holds the checkout's doc at path d byte for byte.
: DOC-KEPT ( str -- ) {: d:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   [: d want DOC-GOT ;] [: want VEC:DELETE ;] finally ;

: DOCS-KEPT ( -- )
   s" an installed tree holds the language card byte for byte" T-LABEL
   CARD$ DOC-KEPT
   s" an installed tree holds forth.md byte for byte" T-LABEL
   REF$ DOC-KEPT ;

: NO-TEST ( -- )
   s" an installed tree holds no test/" T-LABEL
   LINK$ s" test" PATH FS:JOIN-PATH {: u:n :}
   PATH u >str FS:TRY-LSTAT TFALSE ;

: DENIED ( [ -- ] -- )
   catch FS:ERRNO {: code:n cause:n :}
   code E-FS-OPEN T=  cause FS:EACCES T= ;

\ The appends write nothing, so a file that took one is unchanged.
: READ-ONLY ( -- )
   s" an installed tree takes no new file" T-LABEL
   LINK$ s" bin/new" TO FS:JOIN-PATH TO-U !
   [: TO$ s" x" FS:WRITE-ALL ;] DENIED
   s" an installed engine does not open for writing" T-LABEL
   LINK$ s" bin/hb" TO FS:JOIN-PATH TO-U !
   [: TO$ s" " FS:APPEND-FILE ;] DENIED
   s" an installed source does not open for writing" T-LABEL
   LINK$ s" src/install-race-x.f" TO FS:JOIN-PATH TO-U !
   [: TO$ s" " FS:APPEND-FILE ;] DENIED ;

\ Gives the installed trees' directories the owner's write back, so the exit
\ cleanup removes the scratch root.
: THAW ( -- )
   TREES$ FS:DIR? if TREES$ 493 FS:CHMOD-DIRS then ;

: CASES ( -- )
   UNBUNDLED
   s" a release installs into an empty HOME" T-LABEL
   TREE-A$ INSTALL
   LAID-OUT
   s" an install into an empty HOME links bin/hb" T-LABEL
   HB-LINKED
   REVISION-KEPT
   BUNDLE-KEPT
   DOCS-KEPT
   NO-TEST
   READ-ONLY
   IN-FLIGHT FRESH DEAD BOTH ;

public

: RUN ( -- )
   T-RESET SETUP
   [: CASES ;] [: THAW ;] finally
   T-REPORT ;

;package

INSTALL-E2E:RUN
