\ build-out-test.f - what entering an out root reclaims and what it keeps.
\ Failure modes: a stage directory whose process ended stays; one a live
\ process holds, or its tree, is removed; a tree with no `engine` file stays;
\ a tree whose `engine` file names a file with the tree's stamp is removed, or
\ stays once that file changed; the own tree lacks its `engine` file; a stage
\ directory an ended child left stays; a file a child staged lands beside its
\ target, not in its stage directory; a tree whose stage directory cannot be
\ opened is removed; a file in stage/ stays; PATH-KEY$ answers a stamp for no
\ regular file, or differs from KEY$ for the running hb; a hard link or a chmod
\ of a file changes its PATH-KEY$, or another file renamed over its path keeps
\ it; a build leaves a dead writer's stage directory beside its -o, or fails
\ for one it cannot remove.
\ Each case runs a child hb, since a process enters once, and hb-build reads
\ its argv. The child is the same file as this hb, so both share KEY$ and
\ OWN-PATH.
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fs-lock.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require test/pcap-result.f
require src/lib/engine-candidate.f
require src/lib/engine-id.f
require src/lib/build-out.f
require src/lib/time.f

package BUILD-OUT-TEST

$10000 constant CAP
create OUT CAP allot
create ERR CAP allot
create ROOT-BUF PATH-CAP allot
create SCRIPT-BUF PATH-CAP allot
create OUT-BUF PATH-CAP allot
create OWN-BUF PATH-CAP allot
create A-BUF PATH-CAP allot
create B-BUF PATH-CAP allot
create FILE-BUF PATH-CAP allot
create LEFT-BUF PATH-CAP allot
create OBJ-BUF PATH-CAP allot
create DIR-BUF PATH-CAP allot
create PREV-BUF PATH-CAP allot
create DRIVER-BUF PATH-CAP allot
create DEAD-BUF PATH-CAP allot
create LINK-BUF PATH-CAP allot
create COPY-BUF PATH-CAP allot
create KEY-BUF PATH-CAP allot
variable ROOT-U
variable SCRIPT-U
variable TMP-SEEN
variable OUT-U
variable OWN-U
variable FILE-U
variable LEFT-U

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;
: SCRIPT$ ( -- str ) SCRIPT-BUF SCRIPT-U @ >str ;
: OUT$ ( -- str ) OUT-BUF OUT-U @ >str ;
: OWN$ ( -- str ) OWN-BUF OWN-U @ >str ;
: FILE$ ( -- str ) FILE-BUF FILE-U @ >str ;
: LEFT$ ( -- str ) LEFT-BUF LEFT-U @ >str ;

\ The two paths joined into the buffer.
: JOIN ( str str ^u8 -- str ) {: a:str b:str buf:^u8 :}
   a b buf FS:JOIN-PATH {: n:n :}
   buf n >str ;

\ child.f stages `o` into its stage directory, never publishes it, and prints
\ the directory.
: WRITE-CHILD ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   S\" require src/lib/heap.f\nrequire src/lib/vector.f\n" v VEC:APPEND
   S\" require src/lib/fs-mutate.f\nrequire src/lib/build-out.f\n" v VEC:APPEND
   S\" : MAIN ( -- )\n" v VEC:APPEND
   S\"    HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: g:^ :}\n" v VEC:APPEND
   S\"    s\q o\q BUILD-OUT:OBJ$ s\q x\q BUILD-OUT:STAGE$\n" v VEC:APPEND
   S\"    g FS:STAGE-CACHED g VEC:DELETE ;\n" v VEC:APPEND
   S\" MAIN BUILD-OUT:STAGE$ type\n" v VEC:APPEND
   SCRIPT$ v VEC:BYTES FS:ATOMIC-WRITE-FILE
   v VEC:DELETE ;

: PREPARE ( -- )
   FS:CLEANUP-RESET
   s" build-out" FS:MKTEMP-DIR {: path:str :}
   path STR:DATA ROOT-BUF path STR:LEN BYTE-COPY path STR:LEN ROOT-U !
   ROOT$ FS:CLEANUP-TREE+
   ROOT$ s" child.f" SCRIPT-BUF FS:JOIN-PATH SCRIPT-U !
   WRITE-CHILD
   ROOT$ s" eng" FILE-BUF FS:JOIN-PATH FILE-U ! ;

\ ROOT/<out> as OUT$, and its own tree, obj/<KEY$>, as OWN$.
: OUT-ROOT ( str -- ) {: out:str :}
   ROOT$ out OUT-BUF FS:JOIN-PATH OUT-U !
   OUT$ s" obj" A-BUF JOIN ENGINE-ID:KEY$ OWN-BUF FS:JOIN-PATH OWN-U ! ;

\ <out>/obj/<name> in the buffer.
: TREE ( str ^u8 -- str ) {: name:str buf:^u8 :}
   OUT$ s" obj" OBJ-BUF JOIN name buf JOIN ;

\ A child under OUT$; its STAGE$ kept as LEFT$.
: RUN-CHILD ( -- )
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   SCRIPT$ PROC-ARGV+
   s" HABU_OUT" OUT$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outl:len errl:len rc:n :}
   outl LEN>N {: outu:n :}
   rc 0<> if
      s" build-out child rc " type rc . cr
      OUT outu >str type ERR errl LEN>N >str type cr
   then
   s" the child enters the out root" T-LABEL
   rc 0 T=
   outu PATH-CAP > if E-FS-CAPACITY throw then
   OUT LEFT-BUF outu BYTE-COPY  outu LEFT-U ! ;

\ A stage directory no process holds goes, with the sibling in it.
: CASE-LEFT ( -- )
   s" a" OUT-ROOT
   OWN$ s" stage/x" DIR-BUF JOIN {: dir:str :}
   dir FS:MAKE-DIRS
   dir s" .tmp-1-0" A-BUF JOIN s" sibling" FS:ATOMIC-WRITE-FILE
   RUN-CHILD
   s" a stage directory no process holds is removed" T-LABEL
   dir FS:EXISTS? TFALSE ;

\ One this process holds stays, and so does its tree, which has no record.
: CASE-HELD ( -- )
   s" b" OUT-ROOT
   s" 1.2-3" B-BUF TREE s" stage/y" DIR-BUF JOIN {: dir:str :}
   dir FS:MAKE-DIRS
   dir FS-LOCK:OPEN-DIR {: f:fd :}
   f FS-LOCK:TRY TTRUE
   RUN-CHILD
   s" a stage directory a live process holds stays, and its tree" T-LABEL
   dir FS:DIR? TTRUE
   f FD>N close ;

: TMP-IN? ( str -- bool )
   0 TMP-SEEN !
   [: s" .tmp-" STR:STARTS-WITH? if -1 TMP-SEEN ! then ;] FS-LIST:EACH
   TMP-SEEN @ 0<> ;

\ The child's own tree records its hb, and the stage directory it left
\ starts with its tree's stage/ and holds the file it staged.
: OWN-RECORDED ( -- )
   s" the own tree's engine file holds the child's hb path" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   OWN$ s" engine" A-BUF JOIN v FS:READ-FILE+ TTRUE
   v VEC:BYTES ENGINE-ID:OWN-PATH STR:= TTRUE
   v VEC:DELETE
   s" the child's stage directory is in its own tree" T-LABEL
   LEFT$ OWN$ s" stage" A-BUF JOIN STR:STARTS-WITH? TTRUE
   LEFT$ FS:DIR? TTRUE
   s" a staged file is in the stage directory, not beside its target" T-LABEL
   LEFT$ TMP-IN? TTRUE
   OWN$ TMP-IN? TFALSE ;

\ A tree with no record goes; one whose record names a file with its stamp
\ stays until the file changes. The stage directory a child left goes at the
\ next child.
: CASE-RECORD ( -- )
   s" c" OUT-ROOT
   s" 4.5-6" B-BUF TREE FS:MAKE-DIRS
   FILE$ s" a" FS:ATOMIC-WRITE-FILE
   FILE$ ENGINE-ID:PATH-KEY$ B-BUF TREE {: kept:str :}
   kept FS:MAKE-DIRS
   kept s" engine" A-BUF JOIN FILE$ FS:ATOMIC-WRITE-FILE
   RUN-CHILD
   s" a tree with no engine file is removed" T-LABEL
   s" 4.5-6" A-BUF TREE FS:EXISTS? TFALSE
   s" a tree whose engine file names a file with its stamp stays" T-LABEL
   kept FS:DIR? TTRUE
   OWN-RECORDED
   LEFT$ STR:DATA PREV-BUF LEFT-U @ BYTE-COPY
   PREV-BUF LEFT-U @ >str {: prev:str :}
   FILE$ s" bb" FS:ATOMIC-WRITE-FILE
   RUN-CHILD
   s" a tree whose engine file names a changed file is removed" T-LABEL
   kept FS:EXISTS? TFALSE
   s" a stage directory an ended child left is removed" T-LABEL
   prev FS:EXISTS? TFALSE ;

\ A stage directory that cannot be opened keeps its tree, which has no record.
\ It links to a mode-0 directory: one in its place would stop the removal too.
: CASE-SHUT ( -- )
   s" e" OUT-ROOT
   ROOT$ s" shut" DIR-BUF JOIN {: dir:str :}
   dir FS:MAKE-DIRS
   s" 7.8-9" B-BUF TREE s" stage" A-BUF JOIN FS:MAKE-DIRS
   dir s" 7.8-9" B-BUF TREE s" stage/z" A-BUF JOIN FS:MAKE-SYMLINK
   dir 0 FS:CHMOD-MODE
   [: RUN-CHILD ;] [: dir $1C0 FS:CHMOD-MODE ;] finally
   s" a tree whose stage directory cannot be opened stays" T-LABEL
   s" 7.8-9" A-BUF TREE FS:DIR? TTRUE ;

\ A file in stage/ is no stage directory: it goes.
: CASE-STRAY ( -- )
   s" f" OUT-ROOT
   OWN$ s" stage" DIR-BUF JOIN FS:MAKE-DIRS
   OWN$ s" stage/.DS_Store" DIR-BUF JOIN {: stray:str :}
   stray s" x" FS:ATOMIC-WRITE-FILE
   RUN-CHILD
   s" a file in stage/ is removed" T-LABEL
   stray FS:EXISTS? TFALSE ;

: CASE-PATH-KEY ( -- )
   s" PATH-KEY$ of the running hb is KEY$" T-LABEL
   ENGINE-ID:OWN-PATH ENGINE-ID:PATH-KEY$ ENGINE-ID:KEY$ STR:= TTRUE
   s" PATH-KEY$ of a missing path or a directory is empty" T-LABEL
   ROOT$ s" none" A-BUF JOIN ENGINE-ID:PATH-KEY$ STR:LEN 0 T=
   ROOT$ ENGINE-ID:PATH-KEY$ STR:LEN 0 T= ;

\ A hard link and a chmod leave a file's PATH-KEY$; a copy renamed over its
\ path changes it.
: CASE-KEY-KEPT ( -- )
   ROOT$ s" key-eng" A-BUF JOIN {: eng:str :}
   ROOT$ s" key-link" LINK-BUF JOIN {: link:str :}
   ROOT$ s" key-copy" COPY-BUF JOIN {: copy:str :}
   eng s" engine" FS:ATOMIC-WRITE-FILE
   eng ENGINE-ID:PATH-KEY$ {: was:str :}
   was STR:DATA KEY-BUF was STR:LEN BYTE-COPY
   KEY-BUF was STR:LEN >str {: kept:str :}
   s" a hard link leaves a file's PATH-KEY$" T-LABEL
   eng link FS:MAKE-LINK
   eng ENGINE-ID:PATH-KEY$ kept T$=
   s" a chmod leaves it" T-LABEL
   eng $1C0 FS:CHMOD-MODE
   eng ENGINE-ID:PATH-KEY$ kept T$=
   s" a copy renamed over the path changes it" T-LABEL
   eng copy FS:COPY-FILE-STREAM
   copy eng FS:RENAME-FILE
   eng ENGINE-ID:PATH-KEY$ kept STR:= TFALSE ;

\ ROOT/build holds a build's source, its -o and a dead writer's stage directory.
: BUILD-DIR$ ( -- str ) ROOT$ s" build" DIR-BUF JOIN ;
: DEAD$ ( -- str ) BUILD-DIR$ s" .habu-stage-0000000a" DEAD-BUF JOIN ;

: DEAD-MAKE ( -- )
   DEAD$ FS:MAKE-DIR
   DEAD$ s" f" A-BUF JOIN s" dead" FS:ATOMIC-WRITE-FILE ;

\ Builds p.f in BUILD-DIR$ to the -o, under the out root a build run here
\ takes, so both share hb's objects: ERR's length.
: RUN-BUILD ( str -- n ) {: out:str :}
   SOURCE-ROOT:CWD$ s" tools/hb-build.f" DRIVER-BUF JOIN {: driver:str :}
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+  driver PROC-ARGV+  s" --" PROC-ARGV+
   s" p.f" PROC-ARGV+  s" -o" PROC-ARGV+  out PROC-ARGV+
   s" HABU_OUT" BUILD-OUT:BASE$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ BUILD-DIR$
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   rc 0<> if OUT outu >str type ERR erru >str type cr then
   rc 0 T=
   erru ;

\ `hb-build: cannot remove `STAGE`: why`, alone on fd 2.
: ONE-LINE ( n -- ) {: erru:n :}
   ERR erru >str {: got:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" hb-build: cannot remove `" v VEC:APPEND
   DEAD$ v VEC:APPEND  s" `: " v VEC:APPEND
   got v VEC:BYTES STR:STARTS-WITH? TTRUE
   v VEC:DELETE
   got 10 STR:COUNT-CHAR 1 T=
   ERR erru + 1- c@ 10 T= ;

\ The second build finds -o as it would write it.
: CASE-BUILD-STAGE ( -- )
   BUILD-DIR$ FS:MAKE-DIR
   BUILD-DIR$ s" p.f" A-BUF JOIN S\" : MAIN ( -- ) ;\n" FS:ATOMIC-WRITE-FILE
   DEAD-MAKE
   s" a build removes a dead stage directory beside -o" T-LABEL
   BUILD-DIR$ s" p" B-BUF JOIN RUN-BUILD 0 T=
   DEAD$ FS:EXISTS? TFALSE
   DEAD-MAKE
   s" so does an unchanged build" T-LABEL
   BUILD-DIR$ s" p" B-BUF JOIN RUN-BUILD 0 T=
   DEAD$ FS:EXISTS? TFALSE
   DEAD-MAKE
   s" so does a build whose -o has no directory part" T-LABEL
   s" p" RUN-BUILD 0 T=
   DEAD$ FS:EXISTS? TFALSE
   DEAD-MAKE
   DEAD$ s" sub" A-BUF JOIN {: sub:str :}
   sub FS:MAKE-DIR
   sub s" kept" B-BUF JOIN s" kept" FS:ATOMIC-WRITE-FILE
   sub $140 FS:CHMOD-MODE
   s" a stage directory a build cannot remove is one line naming it" T-LABEL
   [: BUILD-DIR$ s" p" B-BUF JOIN RUN-BUILD ONE-LINE ;]
   [: DEAD$ s" sub" A-BUF JOIN FS:MODE-PRIVATE-DIR FS:CHMOD-MODE ;] finally ;

: BODY ( -- )
   PREPARE
   CASE-LEFT
   CASE-HELD
   CASE-RECORD
   CASE-SHUT
   CASE-STRAY
   CASE-PATH-KEY
   CASE-KEY-KEPT
   CASE-BUILD-STAGE ;

: RUN ( -- )
   T-RESET
   [: BODY ;] [: FS:CLEANUP-RUN ;] finally
   T-REPORT
   s" build-out-test: ok" type cr ;

RUN
;package
