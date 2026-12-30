\ Warm-engine public contracts: the real cold engine records all facts, and
\ a warm comment-only change updates precisely its source stamp. A subsequent
\ checker data edit moves actual records; a single fresh cold build of both
\ edits must be byte-identical to that warm engine. Each edit uses the same
\ normal compiler and persistent cache. The source-only stage also runs a
\ checked program through the resulting engine.
\ The already-built engine variants cover all bundle lifecycle transitions;
\ separate rejection invocations reuse the same warm cache. No additional
\ successful engine is built solely to restore a licence file.
\ The changed primitive ABI still fails a real warm-engine build.

require src/lib/error.f
require src/core/exit-status.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/tree-copy.f
require tools/chain-run.f
require src/lib/time.f
require src/compiler/target/model.f
require src/lib/arena.f
require src/lib/memory.f
require src/core/sha256.f

package WARM-ENGINE-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: JOINED
PATH-CAP BUFFER: JOINED-2
PATH-CAP BUFFER: OBJ-ROOT   variable OBJ-ROOT-U   \ out-warm's obj directory
PATH-CAP BUFFER: KEPT-ROOT  variable KEPT-ROOT-U  \ the first build's icode.f objects
variable SEEN-N                                   \ the walk's paths its word counts
variable ALL-SAME                                 \ SAME-ICODE's copies all match
PATH-CAP BUFFER: TDIR       variable TDIR-U       \ the bundle's directory for the host
PATH-CAP BUFFER: BLIC                             \ its LICENSES/
PATH-CAP BUFFER: PUT-PATH
256 BUFFER: HELD                                  \ a placed file's bytes
256 BUFFER: WANT            variable WANT-U       \ a record's expected lines
1 17 lshift constant PRIMS-CAP
create PRIMS PRIMS-CAP allot                      \ the copy's src/habu/prims.f

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

\ The path of name under the test's directory, in JOINED.
: AT$ ( str -- str ) {: s:str :}
   ROOT$ s JOINED FS:JOIN-PATH {: ju:n :}
   JOINED ju >str ;

\ The host's bundle and its licence texts, and LICENSES/ beside the engines.
: TDIR$ ( -- str ) TDIR TDIR-U @ >str ;
: BLIC$ ( -- str ) TDIR$ s" LICENSES" BLIC FS:JOIN-PATH {: u:n :} BLIC u >str ;
: OUT-LIC$ ( -- str ) s" LICENSES" AT$ ;

: HOST$ ( -- str ) RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME ;

\ A target other than the host: its record lines and text stand for its engine
\ build into the test's directory, which as a cross-build would show nothing more.
: OTHER$ ( -- str )
   HOST$ s" windows-x86-64" STR:= if s" linux-x86-64" exit then
   s" windows-x86-64" ;

: LIB$ ( -- str ) s" warm-engine-lib" ;
: TEXT$ ( -- str ) s" warm-engine-COPYING" ;
: FOREIGN$ ( -- str ) s" warm-engine-foreign" ;
: OTHER-TEXT$ ( -- str ) s" warm-engine-other" ;
: RECORD$ ( -- str ) s" .habu-bundle" ;

\ dir/name, in PUT-PATH.
: IN$ ( str str -- str ) PUT-PATH FS:JOIN-PATH {: u:n :} PUT-PATH u >str ;

\ dir/name holding data, dir made.
: PUT ( str str str -- ) {: dir:str name:str data:str :}
   dir FS:MAKE-DIRS
   dir name IN$ data FS:WRITE-ALL ;

\ dir/name is a file holding want.
: HOLDS ( str str str -- ) {: dir:str name:str want:str :}
   dir name IN$ {: p:str :}
   p FS:FILE? TTRUE
   p FS:FILE? 0= if exit then
   p HELD 256 FS:READ-ALL {: got:n :}
   HELD got >str want T$= ;

: ABSENT ( str str -- ) IN$ FS:TRY-LSTAT TFALSE ;

: WANT+ ( str -- ) {: s:str :}
   s STR:DATA WANT WANT-U @ + s STR:LEN BYTE-COPY  s STR:LEN WANT-U +! ;

\ A record line `<target> <name>`.
: LINE+ ( str str -- ) {: t:str n:str :}
   t WANT+ s"  " WANT+ n WANT+ S\" \n" WANT+ ;

: WANT$ ( -- str ) WANT WANT-U @ >str ;

\ The record holds the lines LINE+ gave since WANT-U was cleared.
: RECORDED ( -- ) OUT-LIC$ RECORD$ WANT$ HOLDS ;

: BUNDLE ( -- )
   s" bundle" AT$ HOST$ TDIR FS:JOIN-PATH TDIR-U !
   TDIR$ LIB$ s" its library" PUT
   BLIC$ TEXT$ s" its licence text" PUT
   OUT-LIC$ FOREIGN$ s" no bundle's text" PUT ;

: PLACED ( -- )
   HB-TARGET-MACOS? if
      s" a macOS engine build places no bundle file" T-LABEL
      ROOT$ LIB$ ABSENT  exit
   then
   s" an engine build places the bundle's library beside it" T-LABEL
   ROOT$ LIB$ s" its library" HOLDS
   s" an engine build places the bundle's licence text in LICENSES/" T-LABEL
   OUT-LIC$ TEXT$ s" its licence text" HOLDS
   s" an engine build records the text it placed" T-LABEL
   0 WANT-U !  HOST$ TEXT$ LINE+  RECORDED
   s" a text in LICENSES/ before any record is kept" T-LABEL
   OUT-LIC$ FOREIGN$ s" no bundle's text" HOLDS ;

\ The bundle drops its text, and another target's engine build has placed and
\ recorded a text of its own.
: DROP-TEXT ( -- )
   HB-TARGET-MACOS? if exit then
   BLIC$ TEXT$ IN$ FS:REMOVE-FILE
   OUT-LIC$ OTHER-TEXT$ s" another target's text" PUT
   0 WANT-U !  OTHER$ OTHER-TEXT$ LINE+
   OUT-LIC$ RECORD$ IN$ WANT$ FS:APPEND-FILE ;

: DROPPED ( -- )
   HB-TARGET-MACOS? if exit then
   s" a text the bundle dropped is removed" T-LABEL
   OUT-LIC$ TEXT$ ABSENT
   s" a text no record line names is kept" T-LABEL
   OUT-LIC$ FOREIGN$ s" no bundle's text" HOLDS
   s" another target's recorded text is kept" T-LABEL
   OUT-LIC$ OTHER-TEXT$ s" another target's text" HOLDS
   s" the record keeps another target's line and drops the dropped text's" T-LABEL
   0 WANT-U !  OTHER$ OTHER-TEXT$ LINE+  RECORDED ;

: RESTORE-TEXT ( -- )
   HB-TARGET-MACOS? if exit then
   BLIC$ TEXT$ s" its licence text" PUT ;

\ The bundle drops its text again, which another target's line now names.
: SHARE-TEXT ( -- )
   HB-TARGET-MACOS? if exit then
   BLIC$ TEXT$ IN$ FS:REMOVE-FILE
   0 WANT-U !  OTHER$ TEXT$ LINE+
   OUT-LIC$ RECORD$ IN$ WANT$ FS:APPEND-FILE ;

\ A stage directory with its file, as a killed write of a text leaves it.
: STAGE$ ( -- str ) s" .habu-stage-0000000a" ;

: STAGE ( -- )
   OUT-LIC$ STAGE$ JOINED-2 FS:JOIN-PATH {: u:n :}
   JOINED-2 u >str s" f" s" a killed write's text" PUT ;

: RECLAIMED ( -- )
   s" a stage directory a killed build left in LICENSES/ is removed" T-LABEL
   OUT-LIC$ STAGE$ ABSENT ;

: SHARED ( -- )
   HB-TARGET-MACOS? if exit then
   s" a text the bundle dropped stays while another target's line names it" T-LABEL
   OUT-LIC$ TEXT$ s" its licence text" HOLDS
   s" the record drops the host's line for it and keeps the other target's" T-LABEL
   0 WANT-U !  OTHER$ OTHER-TEXT$ LINE+  OTHER$ TEXT$ LINE+  RECORDED ;

\ A failed build shows its status and what it printed on both streams.
: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" warm-engine: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

\ The candidate builds the copy's engine to dst, with out as its out root,
\ reading back its facts texts when asked, and answers its status.
: RUN-BUILD ( CMD:command str str bool -- CMD:command n )
   {: out:str dst:str facts:bool :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --engine" CMD:ARG+
   s" --bundle" CMD:ARG+  s" bundle" AT$ CMD:ARG+
   facts if s" --read-back-facts" CMD:ARG+ then
   s" -o" CMD:ARG+  dst AT$ CMD:ARG+
   s" HABU_OUT" out AT$ CMD:ENV+
   s" TMPDIR" s" tmp" AT$ CMD:ENV+
   s" tree" AT$ CMD:CWD!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: BUILD ( CMD:command str str bool -- CMD:command )
   RUN-BUILD {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T= ;

\ The build is refused for a LICENSES/ beside -o that is a link, before it
\ writes its engine.
: LINKED ( CMD:command -- CMD:command )
   HB-TARGET-MACOS? if exit then
   ROOT$ s" linked" IN$ FS:MAKE-DIRS
   ROOT$ s" linked/LICENSES" JOINED-2 FS:JOIN-PATH {: u:n :}
   OUT-LIC$ JOINED-2 u >str FS:MAKE-SYMLINK
   s" a LICENSES/ beside -o that is a link is refused" T-LABEL
   s" out-warm" s" linked/hb" false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   rc EXIT-STATUS:DATAERR T=
   CMD:ERR$ s" LICENSES is not a directory" STR:CONTAINS? TTRUE
   s" a build refused for its LICENSES/ link writes no engine" T-LABEL
   ROOT$ s" linked/hb" ABSENT ;

\ The build is refused for a record line naming a path outside LICENSES/,
\ before it writes its engine or removes the path.
: MISRECORDED ( CMD:command -- CMD:command )
   HB-TARGET-MACOS? if exit then
   s" misrecorded" AT$ s" x" s" kept" PUT
   0 WANT-U !  HOST$ s" ../x" LINE+
   s" misrecorded/LICENSES" AT$ RECORD$ WANT$ PUT
   s" a record line naming a path outside LICENSES/ is refused" T-LABEL
   s" out-warm" s" misrecorded/hb" false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   rc EXIT-STATUS:DATAERR T=
   s" a refused build writes no engine and removes nothing" T-LABEL
   ROOT$ s" misrecorded/hb" ABSENT
   s" misrecorded" AT$ s" x" s" kept" HOLDS ;

\ The build is refused, naming the path, for a directory where it places the
\ bundle's text in LICENSES/ beside -o, before it writes its engine.
: BLOCKED ( CMD:command -- CMD:command )
   HB-TARGET-MACOS? if exit then
   RESTORE-TEXT
   s" blocked/LICENSES" AT$ TEXT$ IN$ FS:MAKE-DIRS
   s" a directory where the build places a text is refused" T-LABEL
   s" out-warm" s" blocked/hb" false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   rc EXIT-STATUS:DATAERR T=
   CMD:ERR$ s" blocked/LICENSES" AT$ TEXT$ IN$ STR:CONTAINS? TTRUE
   s" a build refused for a text's directory writes no engine" T-LABEL
   ROOT$ s" blocked/hb" ABSENT ;

\ The build is refused, naming the path, for a directory where it places the
\ bundle's library beside -o, before it writes its engine.
: LIB-BLOCKED ( CMD:command -- CMD:command )
   HB-TARGET-MACOS? if exit then
   s" lib-blocked" AT$ LIB$ IN$ FS:MAKE-DIRS
   s" a directory where the build places a library is refused" T-LABEL
   s" out-warm" s" lib-blocked/hb" false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   CMD:ERR$ s" lib-blocked" AT$ LIB$ IN$ STR:CONTAINS? TTRUE
   rc EXIT-STATUS:DATAERR T=
   s" a build refused for a library's directory writes no engine" T-LABEL
   ROOT$ s" lib-blocked/hb" ABSENT ;

\ The build is refused for its bundle's LICENSES/ directory before it writes
\ its engine.
: REFUSED ( CMD:command -- CMD:command )
   HB-TARGET-MACOS? if exit then
   BLIC$ s" warm-engine-dir" IN$ FS:MAKE-DIRS
   s" a bundle whose LICENSES/ holds a directory is refused" T-LABEL
   s" out-warm" s" bad-hb" false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   rc EXIT-STATUS:DATAERR T=
   CMD:ERR$ s" is not a library file or LICENSES/ of files" STR:CONTAINS? TTRUE
   s" a refused build writes no engine" T-LABEL
   ROOT$ s" bad-hb" ABSENT ;

\ The build is rejected for realpath's entry.
: REJECTED ( CMD:command str str -- CMD:command )
   false RUN-BUILD {: rc:n :}
   rc EXIT-STATUS:DATAERR <> if rc SHOW then
   rc EXIT-STATUS:DATAERR T=
   CMD:ERR$ s" E-PRIM-CELLS" STR:CONTAINS? TTRUE
   CMD:ERR$ s" realpath" STR:CONTAINS? TTRUE ;

: PAD ( -- )
   s" tree/src/core/checker.f" AT$
   s\" \ncreate WARM-PAD 64 cells allot\n" FS:APPEND-FILE ;

: NOTE ( -- )
   s" tree/src/habu/linker.f" AT$
   s\" \n\\ warm-engine\n" FS:APPEND-FILE ;

\ The copy's realpath entry takes one more data cell.
: WIDEN ( -- )
   s" tree/src/habu/prims.f" AT$ {: p:str :}
   p PRIMS PRIMS-CAP FS:READ-ALL {: u:n :}
   PRIMS u >str {: text:str :}
   s" EPRIM: realpath PE-PTR-U8 PE-IN PE-SPAN-U8 PE-IN " {: entry:str :}
   text entry STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: at:n :}
   s" the copy's prims.f has the realpath entry" T-LABEL
   at 0 >= TTRUE
   at 0 < if exit then
   p PRIMS at entry STR:LEN + >str FS:WRITE-ALL
   p s" PE-N PE-IN " FS:APPEND-FILE
   p text STR:DATA at + entry STR:LEN +  u at - entry STR:LEN -  >str FS:APPEND-FILE ;

\ The path below root.
: BELOW$ ( str str -- str ) {: p:str root:str :}
   p STR:DATA root STR:LEN 1 + +  p STR:LEN root STR:LEN - 1 -  >str ;

: OBJ-ROOT$ ( -- str ) OBJ-ROOT OBJ-ROOT-U @ >str ;
: KEPT-ROOT$ ( -- str ) KEPT-ROOT KEPT-ROOT-U @ >str ;

: UTIL-SEEN ( str -- )
   s" /tree/src/core/util..f.hfo" STR:ENDS-WITH? if 1 SEEN-N +! then ;

\ An object of icode.f, copied to its path below KEPT-ROOT.
: KEEP-ICODE ( str -- )
   {: p:str :}
   p s" /tree/src/arch/arm64/icode..f.hfo" STR:ENDS-WITH? 0= if exit then
   1 SEEN-N +!
   KEPT-ROOT$ p OBJ-ROOT$ BELOW$ JOINED FS:JOIN-PATH {: ju:n :}
   JOINED ju >str {: dst:str :}
   JOINED  ju dst FS:BASENAME STR:LEN - 1 -  >str FS:MAKE-DIRS
   p dst FS:COPY-FILE-STREAM ;

\ A copy the object at its path below OBJ-ROOT still matches.
: SAME-ICODE ( str -- )
   {: c:str :}
   1 SEEN-N +!
   OBJ-ROOT$ c KEPT-ROOT$ BELOW$ JOINED FS:JOIN-PATH {: ju:n :}
   c JOINED ju >str CHAIN-RUN:SAME-FILES? 0= if false ALL-SAME ! then ;

\ The files below dir the word counts.
: WALKED ( str [ str -- ] -- n )
   {: d:str q :}
   0 SEEN-N !
   d q FS:WALK-FILES
   SEEN-N @ ;

: SHARED-UTIL ( -- )
   s" the kernel and engine builds share util.f's object" T-LABEL
   OBJ-ROOT$ ['] UTIL-SEEN WALKED 1 T= ;

: KEEP-ICODES ( -- )
   s" the first build writes an object of icode.f" T-LABEL
   OBJ-ROOT$ ['] KEEP-ICODE WALKED 0 > TTRUE ;

\ Run before the noted copy's warm build, which writes into out-warm again.
: SAME-ICODES ( -- )
   s" the padded warm build rewrites no object of icode.f" T-LABEL
   KEPT-ROOT$ FS:EXISTS? 0= if false TTRUE exit then
   true ALL-SAME !
   KEPT-ROOT$ ['] SAME-ICODE WALKED drop
   ALL-SAME @ TTRUE ;

: SAME? ( str str -- bool )
   {: a:str b:str :}
   ROOT$ a JOINED FS:JOIN-PATH {: ju:n :}
   ROOT$ b JOINED-2 FS:JOIN-PATH {: ku:n :}
   JOINED ju >str JOINED-2 ku >str CHAIN-RUN:SAME-FILES? ;

create HASH-CONTEXT SHA256-FILE-CTX-BYTES allot
create NOTE-HEX 64 allot
: SOURCE-LINES ( str -- str ) {: text:str :}
   text 10 0 STR:SPLIT-NEXT drop {: digest:str first:n :}
   digest STR:LEN 64 T=
   text first text STR:LEN first - STR:SLICE ;
: SOURCES$ ( CMD:command str -- CMD:command str ) {: exe:str :}
   CMD:RESET s" --sources" CMD:ARG+ exe AT$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ ;
: SAVE-FIRST-SOURCES ( CMD:command -- CMD:command )
   s" first-hb" SOURCES$ s" first-sources" AT$ swap FS:WRITE-ALL ;
: WHOLE ( ^ARENA:arena str -- str ) {: arena:^ path:str :}
   arena path FS:FILE-SIZE ARENA:ALLOC {: buf:^ cap:n :}
   buf path buf cap FS:READ-ALL >str ;
: LOCATE-LINKER ( str -- n ) {: text:str :}
   text s\"  src/habu/linker.f\n" STR:COUNT-SUB 1 T=
   text s\"  src/habu/linker.f\n" STR:FIND-SUB MATCH option
      none OF -1 ENDOF some OF IDX>N ENDOF
   ;MATCH ;
: SOURCES-COMPARE ( str str -- ) {: new:str old:str :}
   s" a comment changes exactly its recorded source hash" T-LABEL
   old 0 64 STR:SLICE new 0 64 STR:SLICE STR:= TFALSE
   old SOURCE-LINES {: a:str :} new SOURCE-LINES {: b:str :}
   a LOCATE-LINKER {: ai:n :} b LOCATE-LINKER {: bi:n :}
   ai 64 >= bi 64 >= and TTRUE ai 64 < bi 64 < or if exit then
   ai bi T= a STR:LEN b STR:LEN T=
   a 0 ai 64 - STR:SLICE b 0 bi 64 - STR:SLICE T$=
   a ai a STR:LEN ai - STR:SLICE b bi b STR:LEN bi - STR:SLICE T$=
   a ai 64 - 64 STR:SLICE b bi 64 - 64 STR:SLICE STR:= TFALSE
   HASH-CONTEXT s" tree/src/habu/linker.f" AT$ NOTE-HEX SHA256-FILE-HEX-IN 0 T=
   b bi 64 - 64 STR:SLICE NOTE-HEX 64 >str T$= ;
: NOTE-CHECK ( CMD:command -- CMD:command )
   s" noted-warm" SOURCES$
   [: s" first-sources" AT$ WHOLE SOURCES-COMPARE ;] ARENA:WITH
   s" the source-only warm engine executes checked code" T-LABEL
   CMD:RESET s\" : WARM-NOTE-TEST ( n -- n ) 1 + ; 41 WARM-NOTE-TEST .\n" CMD:IN!
   s" noted-warm" AT$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ s\" 42\n" T$= ;

: BUILDS ( CMD:command -- CMD:command )
   s" the copy builds cold" T-LABEL
   s" out-warm" s" first-hb" true BUILD
   PLACED SHARED-UTIL KEEP-ICODES SAVE-FIRST-SOURCES
   NOTE DROP-TEXT
   s" the noted copy builds warm" T-LABEL
   s" out-warm" s" noted-warm" false BUILD
   DROPPED NOTE-CHECK
   PAD RESTORE-TEXT
   s" the padded noted copy builds warm" T-LABEL
   s" out-warm" s" warm-hb" false BUILD
   SAME-ICODES
   HB-TARGET-MACOS? 0= if
      s" the next real build restores the bundle's licence text" T-LABEL
      OUT-LIC$ TEXT$ s" its licence text" HOLDS
   then
   SHARE-TEXT STAGE
   s" the padded noted copy builds cold" T-LABEL
   s" out-cold" s" cold-hb" false BUILD
   SHARED RECLAIMED
   LINKED MISRECORDED BLOCKED LIB-BLOCKED REFUSED
   WIDEN
   s" an entry whose cells differ from hb's is rejected" T-LABEL
   s" out-warm" s" wide-hb" REJECTED ;

: CHECKS ( -- )
   ROOT$ s" out-warm/obj" OBJ-ROOT FS:JOIN-PATH OBJ-ROOT-U !
   ROOT$ s" icode" KEPT-ROOT FS:JOIN-PATH KEPT-ROOT-U !
   s" tree" AT$ TREE-COPY:BUILD-SOURCES
   s" tmp" AT$ FS:MAKE-DIRS
   BUNDLE
   [: BUILDS ;] CMD:WITH-COMMAND
   s" the warm build writes the cold build's engine" T-LABEL
   s" warm-hb" s" cold-hb" SAME? TTRUE
   s" the data edit changes the source-only engine" T-LABEL
   s" noted-warm" s" cold-hb" SAME? 0= TTRUE ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN ( -- )
   T-RESET
   s" habu-warm-engine" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

WARM-ENGINE-TEST:RUN
