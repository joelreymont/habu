\ install.f - installs the tree in the working directory as the current Habu.
\ Run from the root of a tree with its own bin/hb and bin/hb.map:
\ bin/hb --load tools/install.f
\ It copies the tree's bin/hb, bin/hb.map, src/ and tools/, without their
\ symlinks, docs/forth-card.md, the card of the language this engine accepts,
\ and docs/forth.md, the reference the card names, with no other file of docs/
\ and no test/ (only Habu's own tests load it, in a checkout: a module other
\ repositories import, such as src/lib/browser/chrome.mjs, lives in src/),
\ and, through any link, the tree's bin/<file> and bin/LICENSES/<file> for
\ each file and LICENSES/ text of the host's bundle directory,
\ $HOME/.local/opt/habu-bundle/<target> (docs/bootstrap.md "Bundle
\ directory"), which hb-build places beside the engine, so the installed hb
\ opens the libraries its candidate opened (none on macOS), into a new tree in
\ $HOME/.local/lib/habu-trees, then renames a fresh link, habu.next, over
\ $HOME/.local/lib/habu to name it, and then a fresh link, hb.next in
\ $HOME/.local/bin, which it makes when missing, reading ../lib/habu/bin/hb,
\ over $HOME/.local/bin/hb, whatever that was, so the hb on PATH runs the
\ installed engine.
\ The new tree is left read-only, its directories and bin/hb 0555 and its other
\ files 0444, because nothing changes it after its install and a stray write by
\ its own user would break every hb that runs from it.
\ On POSIX the staged engine produces both native kernel products after the
\ source stamp-changing freeze, then their directory also becomes read-only.
\ The new tree is synced to disk before the link moves and each link's directory
\ after, so a crash leaves the link naming the old tree or the new one, whole.
\ An hb whose working directory is no Habu tree reads the tree its executable's
\ real path is in, so one started before the rename reads its old tree whole
\ and one started after reads the new one. macOS resolves that path when the
\ root is first needed, not at exec, so there an hb started as the link moves
\ can pair the old engine with the new tree. Before it builds, an install
\ removes every entry of habu-trees that is neither the link's target nor run
\ by a process, and a habu.next or hb.next a dead install left. An hb whose
\ tree is removed under it (one that holds it only as working directory, one
\ the scan cannot see, or one still inside exec while two installs pass) fails
\ `include: cannot open`. Installs hold a lock on habu-trees; a failed one is
\ finished by running it again. The tool signs nothing (the build signs).
\ When the root holds a .jj directory, jj snapshots its working-copy commit
\ before the install writes anything, and the install stops and installs
\ nothing when that commit changes files (it names them as jj summarizes
\ them), when it has several parents (it names their ids), when the copy would
\ carry a file under src/, tools/ or docs/ that the parent does not hold, one
\ jj ignores or leaves untracked (it names them all), or when jj gives no id or
\ no file list (it says why): the tree must be one commit. bin/, the engine, is
\ outside that rule. Otherwise the tree's REVISION holds the id of that
\ commit's one parent. A root with no .jj, such as a copy of an installed tree,
\ has its REVISION copied, so the copy installs as the tree it copies; with
\ none, the tree has no REVISION, a line says why, and the install goes on.

require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-lock.f
require src/lib/fs-list.f
require src/lib/fs-identity.f
require src/lib/process-tree.f
require src/core/include.f
require src/core/exit-status.f
require src/lib/error.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-env.f
require src/lib/process-command.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/map-core.f
require src/lib/map.f
require src/compiler/target/model.f

package INSTALL

private

create LIB PATH-CAP allot           variable LIB-U
create LIB-TREES PATH-CAP allot     variable LIB-TREES-U
create LINK PATH-CAP allot          variable LINK-U
create NEXT PATH-CAP allot          variable NEXT-U
create TREE PATH-CAP allot          variable TREE-U
create ENTRY PATH-CAP allot         variable ENTRY-U
create ENTRY-HB PATH-CAP allot      variable ENTRY-HB-U
create TO PATH-CAP allot            variable TO-U
create FROM PATH-CAP allot          variable FROM-U
create JJ PATH-CAP allot            variable JJ-U
create BUNDLE PATH-CAP allot        variable BUNDLE-U
create BUNDLED PATH-CAP allot       variable BUNDLED-U
create LDIR PATH-CAP allot          variable LDIR-U
create REL PATH-CAP allot           variable REL-U
create BIN PATH-CAP allot           variable BIN-U
create HB PATH-CAP allot            variable HB-U
create HB-NEXT PATH-CAP allot       variable HB-NEXT-U
create MSG PATH-CAP 64 + allot

365 constant MODE-0555
292 constant MODE-0444
10 constant LF

: LIB$ ( -- str ) LIB LIB-U @ >str ;
: LIB-TREES$ ( -- str ) LIB-TREES LIB-TREES-U @ >str ;
: LINK$ ( -- str ) LINK LINK-U @ >str ;
: NEXT$ ( -- str ) NEXT NEXT-U @ >str ;
: TREE$ ( -- str ) TREE TREE-U @ >str ;
: ENTRY$ ( -- str ) ENTRY ENTRY-U @ >str ;
: ENTRY-HB$ ( -- str ) ENTRY-HB ENTRY-HB-U @ >str ;
: TO$ ( -- str ) TO TO-U @ >str ;
: FROM$ ( -- str ) FROM FROM-U @ >str ;
: JJ$ ( -- str ) JJ JJ-U @ >str ;
: BUNDLE$ ( -- str ) BUNDLE BUNDLE-U @ >str ;
: BUNDLED$ ( -- str ) BUNDLED BUNDLED-U @ >str ;
: LDIR$ ( -- str ) LDIR LDIR-U @ >str ;
: REL$ ( -- str ) REL REL-U @ >str ;
: BIN$ ( -- str ) BIN BIN-U @ >str ;
: HB$ ( -- str ) HB HB-U @ >str ;
: HB-NEXT$ ( -- str ) HB-NEXT HB-NEXT-U @ >str ;
: LICENSES$ ( -- str ) s" LICENSES" ;


\ A tree-relative name as a path in the new tree and as a working-directory
\ path.
: TO! ( str -- ) {: r:str :}
   TREE$ r TO FS:JOIN-PATH TO-U ! ;

: FROM! ( str -- ) {: r:str :}
   SOURCE-ROOT:CWD$ r FROM FS:JOIN-PATH FROM-U ! ;


\ The part of path p below a root of ru bytes.
: BELOW ( str n -- str ) {: s:str ru:n :}
   s STR:DATA ru 1 + +  s STR:LEN ru 1 + - >str ;


: PATHS! ( -- )
   s" HOME" GETENV drop {: h:str :}
   h STR:LEN 0= if s" install: HOME is not set" EXIT-STATUS:SYSTEM die then
   h s" .local/lib" LIB FS:JOIN-PATH LIB-U !
   LIB$ s" habu-trees" LIB-TREES FS:JOIN-PATH LIB-TREES-U !
   LIB$ s" habu" LINK FS:JOIN-PATH LINK-U !
   LIB$ s" habu.next" NEXT FS:JOIN-PATH NEXT-U !
   h s" .local/bin" BIN FS:JOIN-PATH BIN-U !
   BIN$ s" hb" HB FS:JOIN-PATH HB-U !
   BIN$ s" hb.next" HB-NEXT FS:JOIN-PATH HB-NEXT-U !
   h s" .local/opt/habu-bundle" BUNDLE FS:JOIN-PATH BUNDLE-U !
   BUNDLE$ RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME
   BUNDLED FS:JOIN-PATH BUNDLED-U !
   BUNDLED$ LICENSES$ LDIR FS:JOIN-PATH LDIR-U ! ;


: MISSING ( str -- ) {: s:str :}
   s" install: the working directory has no " {: p:str :}
   p STR:DATA MSG p STR:LEN BYTE-COPY
   s STR:DATA MSG p STR:LEN + s STR:LEN BYTE-COPY
   MSG p STR:LEN s STR:LEN + >str EXIT-STATUS:NOINPUT die ;

: PLAIN-DIR? ( str -- bool )
   dup FS:SYMLINK? if drop false exit then
   FS:DIR? ;

: NEED-FILE ( str -- )
   dup FROM! FROM$ FS:FILE? if drop exit then
   MISSING ;

: NEED-DIR ( str -- )
   dup FROM! FROM$ PLAIN-DIR? if drop exit then
   MISSING ;


\ bin/<name>, or bin/LICENSES/<name> when lic, in REL.
: REL! ( str bool -- ) {: name:str lic:bool :}
   lic if s" bin/LICENSES" else s" bin" then name REL FS:JOIN-PATH REL-U ! ;

: NEED-LICENSE ( str -- ) true REL! REL$ NEED-FILE ;

\ The tree's copy of the bundle's entry name: bin/LICENSES/ holds each text of
\ the bundle's LICENSES/.
: NEED-BUNDLED ( str -- ) {: name:str :}
   name LICENSES$ STR:= if LDIR$ [: NEED-LICENSE ;] FS-LIST:EACH exit then
   name false REL! REL$ NEED-FILE ;

\ Each entry of the host's bundle directory, none when it has no directory or
\ the host is macOS, beside whose engine hb-build places no bundle file.
: EACH-BUNDLED ( [ str -- ] -- ) {: q :}
   RTARGET:HOST-TARGET RTARGET:OS@ RTARGET-OS:MACOS RTARGET-OS:EQ if exit then
   BUNDLED$ FS:DIR? 0= if exit then
   BUNDLED$ q FS-LIST:EACH ;

\ Writes nothing, so a tree that fails it leaves the installation as it was.
: CHECK ( -- )
   s" bin/hb" NEED-FILE
   s" bin/hb.map" NEED-FILE
   [: NEED-BUNDLED ;] EACH-BUNDLED
   s" src" NEED-DIR
   s" tools" NEED-DIR
   s" docs/forth-card.md" NEED-FILE
   s" docs/forth.md" NEED-FILE
   LINK$ FS:TRY-LSTAT if LINK$ FS:SYMLINK? 0= if
      s" install: ~/.local/lib/habu is not a link; make ~/.local/lib/habu-trees, move habu to habu-trees/tree-0 and link habu to habu-trees/tree-0"
      EXIT-STATUS:SYSTEM die
   then then ;


\ Whether a process runs the hb of the tree at path p.
: RUN? ( str -- bool )
   s" bin/hb" ENTRY-HB FS:JOIN-PATH ENTRY-HB-U !
   ENTRY-HB$ FS:FILE? if ENTRY-HB$ PROC-TREE:RUNS? else false then ;

: SWEEP-ONE ( str -- ) {: s:str :}
   LIB-TREES$ s ENTRY FS:JOIN-PATH ENTRY-U !
   ENTRY$ LINK$ FS:SAMEFILE if exit then
   ENTRY$ RUN? if exit then
   \ A read-only directory's entries cannot be removed: each directory of a swept
   \ tree takes the owner's write first, never through a symlink.
   ENTRY$ PLAIN-DIR? if ENTRY$ 493 FS:CHMOD-DIRS then
   ENTRY$ FS:REMOVE-TREE ;

: SWEEP ( -- )
   NEXT$ FS:TRY-LSTAT if NEXT$ FS:REMOVE-FILE then
   HB-NEXT$ FS:TRY-LSTAT if HB-NEXT$ FS:REMOVE-FILE then
   LIB-TREES$ [: SWEEP-ONE ;] FS-LIST:EACH ;


\ The copy walk's filter: symlinks are not carried, and a directory exists in
\ the new tree before its files are written.
: CARRY? ( str -- bool ) {: s:str :}
   s FS:SYMLINK? if false exit then
   s FS:DIR? if s SOURCE-ROOT:CWD$ STR:LEN BELOW TO! TO$ FS:MAKE-DIRS then
   true ;

: CARRY ( str -- ) {: s:str :}
   s SOURCE-ROOT:CWD$ STR:LEN BELOW TO!
   s TO$ FS:COPY-FILE-STREAM ;

: CARRY-TREE ( str -- )
   FROM! FROM$ [: CARRY? ;] [: CARRY ;] FS:WALK-FILES-IF ;


30000 constant JJ-WAIT-MS

: WHY-N ( str n ^VEC:vector<u8> -- ) {: s:str n:n why:^ :}
   s why VEC:APPEND  n FMT:INT$ why VEC:APPEND ;

: EXITED ( CMD:command n ^VEC:vector<u8> -- CMD:command bool )
   {: rc:n why:^ :}
   rc 0= if true exit then
   s" jj exited with status " rc why WHY-N
   CMD:ERR$ STR:TRIM {: err:str :}
   err STR:LEN 0<> if s" : " why VEC:APPEND  err why VEC:APPEND then
   false ;

: SIGNALED ( n ^VEC:vector<u8> -- ) {: sig:n why:^ :}
   s" jj was killed by signal " sig why WHY-N ;

: TIMED-OUT ( ^VEC:vector<u8> -- ) {: why:^ :}
   s" jj gave no answer in " JJ-WAIT-MS 1000 / why WHY-N
   s"  s" why VEC:APPEND ;

\ Runs the command's jj: true when it exits 0, else why says how it ended.
: RAN ( CMD:command ^VEC:vector<u8> -- CMD:command bool ) {: why:^ :}
   JJ$ JJ-WAIT-MS >MS CMD:RUN-OUTCOME
   MATCH PROCESS:ending
     exited OF why EXITED ENDOF
     signaled OF why SIGNALED false ENDOF
     timeout OF why TIMED-OUT false ENDOF
   ;MATCH ;

\ jj prints the ids of the working-copy commit's parents, a space between two,
\ a line feed and what `jj diff --summary -r @` prints for the files that
\ commit changes.
: JJ-ARGS ( CMD:command -- CMD:command )
   s" log" CMD:ARG+  s" -r" CMD:ARG+  s" @" CMD:ARG+
   s" -R" CMD:ARG+  SOURCE-ROOT:CWD$ CMD:ARG+
   s" --color" CMD:ARG+  s" never" CMD:ARG+
   s" --no-graph" CMD:ARG+
   s" -T" CMD:ARG+
   s\" parents.map(|p| p.commit_id()).join(\q \q) ++ \q\\n\q ++ self.diff().summary()"
   CMD:ARG+ ;

: ASK ( CMD:command ^VEC:vector<u8> ^VEC:vector<u8> -- CMD:command )
   {: id:^ why:^ :}
   JJ-ARGS  why RAN 0= if exit then
   CMD:OUT$ {: out:str :}
   out LF STR:CUT {: ids:str rest:str cut:bool :}
   ids STR:LEN 0= if s" jj printed no id" why VEC:APPEND exit then
   out id VEC:APPEND ;

: ASK-JJ ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ :}
   [: id why ASK ;] CMD:WITH-COMMAND ;

: FOUND? ( -- bool )
   s" jj" JJ FIND-EXECUTABLE MATCH option
     none OF false ENDOF
     some OF JJ-U ! true ENDOF
   ;MATCH ;

: FAILED ( n ^VEC:vector<u8> -- ) {: rc:n why:^ :}
   rc ERROR:TEXT$ why VEC:APPEND
   s"  (error " rc why WHY-N  s" )" why VEC:APPEND ;

\ Fills id with jj's id or why with the reason it gave none; why stays empty
\ only when jj gave an id.
: ANSWER ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ :}
   FOUND? 0= if s" jj could not start: not on PATH" why VEC:APPEND exit then
   [: id why ASK-JJ ;] catch {: rc:n :}
   rc 0<> if rc why FAILED then ;

\ The install stops with head and then body, the body's last line feed left
\ to die.
: REFUSE ( str str n -- ) {: head:str body:str rc:n :}
   body STR:LEN  body S\" \n" STR:ENDS-WITH? if 1 - then {: len:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: msg:^ :}
   head msg VEC:APPEND
   body STR:DATA len >str msg VEC:APPEND
   msg VEC:BYTES rc die ;


\ jj prints the repository path of each file the commit holds, each ended by a
\ NUL; the commit's id fixes its files, so jj takes no second snapshot.
: LIST-ARGS ( CMD:command str -- CMD:command ) {: rev:str :}
   s" file" CMD:ARG+  s" list" CMD:ARG+  s" -r" CMD:ARG+  rev CMD:ARG+
   s" -R" CMD:ARG+  SOURCE-ROOT:CWD$ CMD:ARG+
   s" --ignore-working-copy" CMD:ARG+
   s" --color" CMD:ARG+  s" never" CMD:ARG+
   s" -T" CMD:ARG+  s\" path ++ \q\\0\q" CMD:ARG+ ;

: NULS ( str -- n ) {: s:str :}
   0  s STR:LEN 0 ?do s STR:DATA i + c@ 0= if 1+ then loop ;

: HELD+ ( str ^n -- ) {: p:str m:^ :}
   p STR:LEN 0= if exit then
   0 m p MAP:SET ;

\ Names path p, ended by a line feed, when the parent's files m do not hold it.
: UNHELD ( str ^n ^VEC:vector<u8> -- ) {: p:str m:^ names:^ :}
   p SOURCE-ROOT:CWD$ STR:LEN BELOW {: rel:str :}
   m rel MAP:HAS? if exit then
   rel names VEC:APPEND  S\" \n" names VEC:APPEND ;

\ The copy walk's files, without CARRY?'s directories.
: UNHELD-TREE ( str ^n ^VEC:vector<u8> -- ) {: dir:str m:^ names:^ :}
   dir FROM! FROM$ [: FS:SYMLINK? 0= ;] [: m names UNHELD ;] FS:WALK-FILES-IF ;

: UNHELD-IN ( str ^n ^VEC:vector<u8> -- ) {: paths:str m:^ names:^ :}
   paths 0 [: m HELD+ ;] STR:EACH-SPLIT
   s" src" m names UNHELD-TREE
   s" tools" m names UNHELD-TREE
   s" docs/forth-card.md" FROM! FROM$ m names UNHELD
   s" docs/forth.md" FROM! FROM$ m names UNHELD ;

\ The map's keys are paths' bytes, borrowed from jj's output.
: UNHELD-ALL ( str ^VEC:vector<u8> -- ) {: paths:str names:^ :}
   HEAP:ALLOCATOR  paths NULS 2 * 1 max >COUNT  MAP:IN {: m:^ :}
   [: paths m names UNHELD-IN ;]
   [: HEAP:ALLOCATOR m BYTE-VIEW ALLOC:FREE ;] finally ;

: LISTED ( CMD:command ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8>
           -- CMD:command )
   {: id:^ why:^ names:^ :}
   id VEC:BYTES LIST-ARGS  why RAN 0= if exit then
   CMD:OUT$ names UNHELD-ALL ;

: LIST-JJ ( ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ names:^ :}
   [: id why names LISTED ;] CMD:WITH-COMMAND ;

\ The install stops when the copy would carry a file the parent id does not
\ hold.
: CARRIED-IN ( ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ names:^ :}
   id why names LIST-JJ
   why VEC:COUNT 0<> if
      s" install: the root holds .jj, but jj listed no files: " why VEC:BYTES
      EXIT-STATUS:UNAVAILABLE REFUSE
   then
   names VEC:COUNT 0= if exit then
   S\" install: the tree must be one commit, but it would carry files its parent does not hold:\n"
   names VEC:BYTES EXIT-STATUS:DATAERR REFUSE ;

: CARRIED ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: names:^ :}
   [: id why names CARRIED-IN ;] [: names VEC:DELETE ;] finally ;

: ASK-COMMIT ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: id:^ why:^ :}
   id why ANSWER
   why VEC:COUNT 0<> if
      s" install: the root holds .jj, but jj gave no id: " why VEC:BYTES
      EXIT-STATUS:UNAVAILABLE REFUSE
   then
   id VEC:BYTES LF STR:CUT drop {: ids:str changes:str :}
   changes STR:LEN 0<> if
      S\" install: the tree must be a commit, but its jj working copy changes:\n"
      changes EXIT-STATUS:DATAERR REFUSE
   then
   ids STR:SPACE STR:CUT {: first:str rest:str several:bool :}
   several if
      s" install: the tree must be one commit, but its jj working copy merges "
      ids EXIT-STATUS:DATAERR REFUSE
   then
   id ids STR:LEN VEC:RESIZE-N
   id why CARRIED ;

\ Asked before anything is written, so a refused tree leaves the installation
\ as it was. A root with no .jj leaves id empty; a root with one leaves id
\ holding only the parent's id, or the install stops.
: ASK-TREE ( ^VEC:vector<u8> -- ) {: id:^ :}
   s" .jj" FROM! FROM$ FS:DIR? 0= if exit then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: why:^ :}
   [: id why ASK-COMMIT ;] [: why VEC:DELETE ;] finally ;

\ A failed write or copy of REVISION fails the install.
: RECORD ( ^VEC:vector<u8> -- ) {: id:^ :}
   id VEC:COUNT 0= if
      s" REVISION" FROM! FROM$ FS:FILE? if FROM$ CARRY exit then
      s" install: no revision recorded: the root holds no .jj" type cr exit
   then
   s" REVISION" TO!  TO$ id VEC:BYTES FS:WRITE-ALL ;


\ The tree's copy of each bundle entry, read through any link.
: CARRY-LICENSE ( str -- ) true REL! REL$ FROM! FROM$ CARRY ;

: CARRY-BUNDLED ( str -- ) {: name:str :}
   name LICENSES$ STR:= if
      s" bin/LICENSES" TO! TO$ FS:MAKE-DIRS
      LDIR$ [: CARRY-LICENSE ;] FS-LIST:EACH exit
   then
   name false REL! REL$ FROM! FROM$ CARRY ;


\ 0555 keeps read and search, so the walk still lists a directory it has made
\ read-only.
: FREEZE? ( str -- bool ) {: s:str :}
   s" bin/kernel-products" TO! s TO$ STR:= if false exit then
   s FS:DIR? if s MODE-0555 FS:CHMOD-MODE then
   true ;

: FREEZE-FILE ( str -- ) MODE-0444 FS:CHMOD-MODE ;

: FREEZE ( -- )
   TREE$ [: FREEZE? ;] [: FREEZE-FILE ;] FS:WALK-FILES-IF
   s" bin/hb" TO! TO$ MODE-0555 FS:CHMOD-MODE ;

\ A kernel input stamp includes ctime, so generation must follow FREEZE.
\ It runs the staged executable with a private out root, not the installer
\ engine's build tree. A killed install leaves the scratch in the incomplete
\ generation that SWEEP already reclaims. No intermediate objects are installed.
: KERNEL-OUT$ ( -- str ) s" bin/kernel-products/.build" TO! TO$ ;
: GENERATE-KERNELS ( CMD:command -- CMD:command )
   TREE$ CMD:CWD!
   s" HABU_OUT" KERNEL-OUT$ CMD:ENV+
   s" --load" CMD:ARG+ s" tools/kernel-products.f" CMD:ARG+
   s" bin/hb" TO!
   TO$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if CMD:OUT$ type CMD:ERR$ type s" install: kernel product generation failed" rc die then ;
: REMOVE-KERNEL-OUT ( -- ) KERNEL-OUT$ FS:DIR? if KERNEL-OUT$ FS:REMOVE-TREE then ;
: KERNEL-PRODUCTS ( -- )
   [: ['] GENERATE-KERNELS CMD:WITH-COMMAND ;] ['] REMOVE-KERNEL-OUT finally
   s" bin/kernel-products" TO!
   TO$ ['] FREEZE-FILE FS:WALK-FILES
   TO$ MODE-0555 FS:CHMOD-MODE ;

\ The answer FS:MKTEMP-DIR-IN gives is transient, so TREE copies it.
: BUILD ( ^VEC:vector<u8> -- ) {: id:^ :}
   LIB-TREES$ s" tree" FS:MKTEMP-DIR-IN {: dir:str :}
   dir STR:DATA TREE dir STR:LEN BYTE-COPY dir STR:LEN TREE-U !

   s" src" CARRY-TREE  s" tools" CARRY-TREE
   s" docs" TO! TO$ FS:MAKE-DIRS
   s" docs/forth-card.md" FROM! FROM$ CARRY
   s" docs/forth.md" FROM! FROM$ CARRY
   s" bin" TO! TO$ FS:MAKE-DIRS
   s" bin/hb.map" FROM! FROM$ CARRY
   s" bin/hb" FROM! FROM$ CARRY
   [: CARRY-BUNDLED ;] EACH-BUNDLED
   id RECORD
   HB-TARGET-WINDOWS? 0= if s" bin/kernel-products" TO! TO$ FS:MAKE-DIR then
   FREEZE
   HB-TARGET-WINDOWS? 0= if KERNEL-PRODUCTS then ;

\ Renames link next over link and syncs link's directory; when only the sync
\ fails, the install stops with why, the tree in place.
: PLACE ( str str str -- ) {: next:str link:str why:str :}
   [: next link FS:RENAME-SYNCED ;] catch {: rc:n :}
   rc 0= if exit then
   rc E-FS-SYNC <> if rc throw then
   s" install: installed into " type TREE$ type cr
   why EXIT-STATUS:IOERR die ;

: PUBLISH ( -- )
   TREE$ LIB-U @ BELOW NEXT$ FS:MAKE-SYMLINK
   TREE$ FS:SYNC-TREE
   NEXT$ LINK$ s" install: its link's directory not synced" PLACE ;

\ A missing hb, a file and a link elsewhere all end as the link.
: LINK-HB ( -- )
   BIN$ FS:MAKE-DIRS
   s" ../lib/habu/bin/hb" HB-NEXT$ FS:MAKE-SYMLINK
   HB-NEXT$ HB$ s" install: ~/.local/bin not synced" PLACE ;


: INSTALL-TREE ( ^VEC:vector<u8> -- ) {: id:^ :}
   CHECK
   id ASK-TREE
   LIB-TREES$ FS:MAKE-DIRS
   LIB-TREES$ FS-LOCK:OPEN-DIR {: held:fd :}
   held FS-LOCK:WAIT
   SWEEP
   id BUILD
   PUBLISH
   LINK-HB
   held FD>N close
   s" install: installed into " type TREE$ type cr ;

: MAIN ( -- )
   PATHS!
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: id:^ :}
   [: id INSTALL-TREE ;] [: id VEC:DELETE ;] finally ;

MAIN
;package
