\ hb-build-lib.f - hb-build's command line, package HB-BUILD-CLI:
\ private but for the export block at the end. The name HB-BUILD belongs to the
\ report module, tools/hb-build-report.f.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/reason.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/at-exit.f
require src/lib/codesign.f
require src/lib/engine-id.f
require src/lib/source.f
require src/lib/adt/option.f
require src/lib/build-out.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/arch/wasm/link-module.f
require tools/hb-build-core.f
require tools/hb-build-report.f
require tools/image-size-lib.f
require tools/image-names.f
require src/core/exit-status.f
require src/compiler/target.f

package HB-BUILD-CLI

34 constant HBB-DQ
10 constant HBB-LF

create HBB-SRC-PATH PATH-CAP allot
create HBB-OUT-PATH PATH-CAP allot
create HBB-MAP-SRC PATH-CAP allot
create HBB-MAP-DST PATH-CAP allot
create HBB-GOT-PATH PATH-CAP allot
create HBB-BUNDLE-PATH PATH-CAP allot
create HBB-LIB-DIR PATH-CAP allot
create HBB-LIB-SRC PATH-CAP allot
create HBB-LIB-DST PATH-CAP allot
create HBB-TDIR PATH-CAP allot
create HBB-LDIR PATH-CAP allot
create HBB-ENTRY PATH-CAP allot
create HBB-LIC PATH-CAP allot
create HBB-LF-BUF 1 allot
HBB-LF HBB-LF-BUF c!

variable HBB-SRC-U
variable HBB-OUT-U
variable HBB-MAP-SRC-U
variable HBB-MAP-DST-U
variable HBB-GOT-U
variable HBB-BUNDLE-U                   \ 0 until --bundle or HBB-BUNDLE$ fills it
variable HBB-TDIR-U                     \ 0 until HBB-TDIR$ chooses the directory
TYPED-VARIABLE HBB-BESIDE bool          \ whether HBB-TDIR$ chose the engine's directory
variable HBB-LIB-SRC-U
variable HBB-LIB-DST-U
variable HBB-ORIGINS                    \ how many $ORIGIN/ bundle files HBB-BUNDLED? found
variable HBB-I
variable HBB-REPL
variable HBB-ENGINE
TYPED-VARIABLE HBB-JSON bool
variable HBB-REPORT-JSON
variable HBB-SIZE-REPORT
variable HBB-NAMES
TYPED-VARIABLE HBB-READ-BACK bool
TYPED-VARIABLE HBB-VERSION str          \ --program-version's text, empty until given
TYPED-VARIABLE HBB-VERSION? bool        \ whether --program-version was given
TYPED-VARIABLE HBB-TARGET RTARGET:resolved-target
variable HBB-START-NS
variable HBB-ELAPSED-NS

: HBB-WASM? ( -- bool ) HBB-TARGET @ RTARGET:ARCH@ CTARGET-ARCH:WASM CTARGET-ARCH:EQ ;

: HBB-EXIT ( n -- )
   s" " swap die ;

: HBB-USAGE ( -- )
   s" usage: tools/hb-build.f [--engine | --repl | --json-errors] [--target name] [options] [source.f] -o out"
   EXIT-STATUS:USAGE die ;

: HBB-COPY-PATH! ( str ^u8 ^n -- ) {: s:str dst:^ up:^ :}
   s STR:LEN PATH-CAP > if E-BUILD-PATH throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN up ! ;

: HBB-SRC! ( str -- )
   HBB-SRC-PATH HBB-SRC-U HBB-COPY-PATH! ;

: HBB-OUT! ( str -- )
   HBB-OUT-PATH HBB-OUT-U HBB-COPY-PATH! ;

\ The source path is held in PATH-CAP bytes, so the CLI rejects a longer
\ one by name, before it builds anything.
: HBB-SRC-ARG! ( str -- )
   {: s:str :}
   s STR:LEN PATH-CAP > if s" hb-build: source path too long" EXIT-STATUS:USAGE die then
   s HBB-SRC! ;

\ -o is replaced by renaming over it a file made in a stage directory beside
\ it (src/lib/fs-mutate.f FS:REPLACE-STAGED). Before it builds anything the
\ CLI rejects by name an -o longer than PATH-CAP bytes, one with no last name,
\ one in a directory that is not there, and one that is a directory, which a
\ rename cannot replace. The host alone judges the last name's length. An -o
\ with no directory part goes in the working directory.
: HBB-OUT-ARG! ( str -- )
   {: s:str :}
   s STR:LEN PATH-CAP > if s" hb-build: output path too long" EXIT-STATUS:USAGE die then
   s FS:BASENAME STR:LEN {: nameu:n :}
   nameu 0= if s" hb-build: output path has no file name" EXIT-STATUS:USAGE die then
   s STR:LEN nameu - {: diru:n :}
   diru 0 > if
      s STR:DATA diru >str FS:DIR? 0= if
         s" hb-build: no such output directory" EXIT-STATUS:USAGE die
      then
   then
   s FS:DIR? if s" hb-build: output path is a directory" EXIT-STATUS:USAGE die then
   s HBB-OUT! ;

: HBB-SRC$ ( -- str )
   HBB-SRC-PATH HBB-SRC-U @ >str ;

: HBB-OUT$ ( -- str )
   HBB-OUT-PATH HBB-OUT-U @ >str ;

: HBB-MAP-SRC! ( str -- )
   HBB-MAP-SRC IMAGE-NAMES:MAP-PATH! 0= if E-BUILD-PATH throw then
   HBB-MAP-SRC-U ! ;

: HBB-MAP-DST! ( str -- )
   HBB-MAP-DST IMAGE-NAMES:MAP-PATH! 0= if E-BUILD-PATH throw then
   HBB-MAP-DST-U ! ;

: HBB-MAP-SRC$ ( -- str ) HBB-MAP-SRC HBB-MAP-SRC-U @ >str ;
: HBB-MAP-DST$ ( -- str ) HBB-MAP-DST HBB-MAP-DST-U @ >str ;

: HBB-MAP-FILL ( str -- ) HBB-MAP-SRC$ swap FS:COPY-FILE-STREAM ;

: HBB-WERR ( str -- ) {: s:str :}
   s STR:LEN 0= if exit then
   2 s write s STR:LEN <> if s" hb-build: stderr write failed" EXIT-STATUS:IOERR die then ;

: HBB-WERR-LF ( -- )
   HBB-LF-BUF 1 >str HBB-WERR ;

: HBB-PATH-HAS-DQ? ( str -- bool )
   HBB-DQ STR:INDEX-OF MATCH option
     none OF false ENDOF
     some OF drop true ENDOF
   ;MATCH ;

: HBB-RESET-OPTIONS ( -- )
   0 HBB-REPL !
   0 HBB-ENGINE !
   false HBB-JSON !
   0 HBB-REPORT-JSON !
   0 HBB-SIZE-REPORT !
   0 HBB-NAMES !
   false HBB-READ-BACK !
   s" " HBB-VERSION !  false HBB-VERSION? !
   0 HBB-BUNDLE-U !  0 HBB-TDIR-U !
   RTARGET:HOST-TARGET HBB-TARGET ! ;

: HBB-INC-I ( -- )
   HBB-I @ 1+ HBB-I ! ;

: HBB-ARG$ ( n -- str )
   SCRIPT-ARGV$ ;

: HBB-ARG= ( n str -- bool ) {: idx pat:str :}
   idx HBB-ARG$ pat STR:= ;

: HBB-TARGET-OPTION ( -- )
   HBB-INC-I
   HBB-I @ SCRIPT-ARGC >= if HBB-USAGE then
   HBB-I @ HBB-ARG$ {: arg:str :}
   arg RTARGET:PLATFORM? 0= if
      s" hb-build: unknown target " HBB-WERR  arg HBB-WERR  HBB-WERR-LF
      EXIT-STATUS:USAGE HBB-EXIT
   then
   arg RTARGET:RESOLVE HBB-TARGET !
   HBB-INC-I ;

: HBB-BUNDLE-OPTION ( -- )
   HBB-INC-I
   HBB-I @ SCRIPT-ARGC >= if HBB-USAGE then
   HBB-I @ HBB-ARG$ {: arg:str :}
   arg STR:LEN 0= if s" hb-build: empty bundle path" EXIT-STATUS:USAGE die then
   arg STR:LEN PATH-CAP > if s" hb-build: bundle path too long" EXIT-STATUS:USAGE die then
   arg HBB-BUNDLE-PATH HBB-BUNDLE-U HBB-COPY-PATH!
   HBB-INC-I ;

: HBB-VERSION-OPTION ( -- )
   HBB-INC-I
   HBB-I @ SCRIPT-ARGC >= if HBB-USAGE then
   HBB-I @ HBB-ARG$ HBB-VERSION !  true HBB-VERSION? !
   HBB-INC-I ;

: HBB-PARSE-OPTION? ( -- bool )
   HBB-I @ SCRIPT-ARGC >= if false exit then
   HBB-I @ s" --repl" HBB-ARG= if -1 HBB-REPL ! HBB-INC-I true exit then
   HBB-I @ s" --engine" HBB-ARG= if -1 HBB-ENGINE ! HBB-INC-I true exit then
   HBB-I @ s" --json-errors" HBB-ARG= if true HBB-JSON ! HBB-INC-I true exit then
   HBB-I @ s" --report-json" HBB-ARG= if -1 HBB-REPORT-JSON ! HBB-INC-I true exit then
   HBB-I @ s" --size-report" HBB-ARG= if -1 HBB-SIZE-REPORT ! HBB-INC-I true exit then
   HBB-I @ s" --names" HBB-ARG= if -1 HBB-NAMES ! HBB-INC-I true exit then
   HBB-I @ s" --read-back-facts" HBB-ARG= if true HBB-READ-BACK ! HBB-INC-I true exit then
   HBB-I @ s" --target" HBB-ARG= if HBB-TARGET-OPTION true exit then
   HBB-I @ s" --bundle" HBB-ARG= if HBB-BUNDLE-OPTION true exit then
   HBB-I @ s" --program-version" HBB-ARG= if HBB-VERSION-OPTION true exit then
   HBB-I @ HBB-ARG$ s" --" STR:= if HBB-INC-I false exit then
   HBB-ENGINE @ if HBB-I @ s" -o" HBB-ARG= if false exit then then
   HBB-I @ HBB-ARG$ s" -" STR:STARTS-WITH? if HBB-USAGE then
   false ;

: HBB-PARSE-OPTIONS ( -- )
   begin HBB-PARSE-OPTION? while repeat ;

\ The option, which builds a program, given with --engine.
: HBB-ENGINE-CONFLICT ( str -- ) {: opt:str :}
   s" E-BUILD-USAGE" REJECTION:OPEN
   s" `--engine` builds hb, so it takes no `" REJECTION:EMIT-STR
   opt REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   REJECTION:HELP
   s" drop `" REJECTION:EMIT-STR  opt REJECTION:EMIT-STR
   s" ` to build hb, or `--engine` to build a program" REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

: HBB-PARSE ( -- )
   HBB-RESET-OPTIONS
   0 HBB-I !
   HBB-PARSE-OPTIONS
   HBB-ENGINE @ if
      HBB-REPL @ 0<> if s" --repl" HBB-ENGINE-CONFLICT then
      HBB-VERSION? @ if s" --program-version" HBB-ENGINE-CONFLICT then
      HBB-JSON @ if HBB-USAGE then
      SCRIPT-ARGC HBB-I @ - 2 <> if HBB-USAGE then
      HBB-I @ s" -o" HBB-ARG= 0= if HBB-USAGE then
      HBB-I @ 1+ HBB-ARG$ HBB-OUT-ARG!
      exit
   then
   SCRIPT-ARGC HBB-I @ - 3 <> if HBB-USAGE then
   HBB-I @ HBB-ARG$ HBB-SRC-ARG!
   HBB-I @ 1+ s" -o" HBB-ARG= 0= if HBB-USAGE then
   HBB-I @ 2 + HBB-ARG$ HBB-OUT-ARG!
   HBB-SRC$ FS:FILE? 0= if s" hb-build: no such source" EXIT-STATUS:NOINPUT die then
   HBB-SRC$ HBB-PATH-HAS-DQ? if
      s" hb-build: source path contains a double quote" EXIT-STATUS:USAGE die
   then ;

: HBB-GOT-NAME$ ( -- str )
   HBB-ENGINE @ if s" hb-engine-got" exit then
   HBB-REPL @ if s" hb-build-got" else s" hb-aot-got" then ;

\ The program a build writes, with its .map beside it.
: HBB-GOT$ ( -- str )
   HBB-GOT-PATH HBB-GOT-U @ >str ;

\ The program's name is fixed (HBB-GOT-NAME$), so it is written in this
\ process's stage directory, which no other build shares.
: HBB-PREPARE-GOT ( -- )
   BUILD-OUT:STAGE$ {: dir:str :}
   HBB-GOT-NAME$ {: name:str :}
   dir STR:LEN 1 + name STR:LEN + PATH-CAP > if E-BUILD-PATH throw then
   dir name HBB-GOT-PATH FS:JOIN-PATH HBB-GOT-U !
   HBB-GOT$ FS:CLEANUP+
   HBB-GOT$ HBB-MAP-SRC!  HBB-MAP-SRC$ FS:CLEANUP+ ;

\ The out root is made before the build starts, so one that cannot be made
\ fails the build before any part compiles.
: HBB-PREPARE-OUT ( -- )
   BUILD-OUT:BASE$ drop ;

: HBB-CLEANUP ( -- )
   FS:CLEANUP-RUN ;

\ A replace's E-FS-OPEN or E-FS-IO, before the rename, is E-BUILD-INSTALL, the
\ file kept.
: HBB-REPLACE-ERROR ( n -- )
   {: rc:n :}
   rc 0= if exit then
   rc E-FS-OPEN = rc E-FS-IO = or if E-BUILD-INSTALL throw then
   rc throw ;

: HBB-REPLACE ( str [ str -- ] -- )
   {: s:str fill :}
   [: s fill FS:REPLACE-STAGED ;] catch HBB-REPLACE-ERROR ;

\ -o may be on another file system than the out root, so the program is copied;
\ the copy keeps the team signature the program already carries.
: HBB-INSTALL-FILL ( str -- )
   {: tmp:str :}
   HBB-GOT$ tmp FS:COPY-FILE-STREAM
   tmp FS:CHMOD-X ;

TYPED-VARIABLE HBB-BUILT nullable<VEC:vector<u8>>  \ a built file's bytes while HBB-SAME-PAIR compares them
TYPED-VARIABLE HBB-HELD nullable<VEC:vector<u8>>   \ the installed file's bytes beside them
TYPED-VARIABLE HBB-SAME-OUT bool

\ The vector c holds, made when it holds none.
: HBB-BUF ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

: HBB-BUF-DELETE ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: HBB-BUFS-DELETE ( -- )
   HBB-BUILT HBB-BUF-DELETE  HBB-HELD HBB-BUF-DELETE ;

\ The vector holds the file whole, empty when it is missing.
: HBB-READ ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   v 0 VEC:RESIZE
   s v FS:READ-FILE+ drop ;

\ True when the built file and the installed one, a regular file and no
\ symlink, compare equal by the quotation.
: HBB-SAME-FILE? ( str str [ str str -- bool ] -- bool )
   {: s:str b:str same :}
   b FS:FILE? 0= b FS:SYMLINK? or if false exit then
   HBB-BUILT HBB-BUF {: built:^ :}  HBB-HELD HBB-BUF {: held:^ :}
   s built HBB-READ  b held HBB-READ
   built VEC:BYTES held VEC:BYTES same execute ;

\ The ad hoc build and a team-signed -o hold the same code whatever signed
\ them; the team check runs codesign, so it goes last.
: HBB-SAME-PAIR ( -- )
   HBB-GOT$ HBB-OUT$ [: CODESIGN:SAME-CODE? ;] HBB-SAME-FILE? 0= if exit then
   HBB-MAP-SRC$ HBB-MAP-DST$ [: STR:= ;] HBB-SAME-FILE? 0= if exit then
   HBB-OUT$ CODESIGN:TEAM-SIGNED? HBB-SAME-OUT ! ;

\ True when -o is team-signed and it and its map hold what the build made, so the
\ install leaves both untouched; an unreadable -o counts as differing.
: HBB-SAME-OUT? ( -- bool )
   false HBB-SAME-OUT !
   ['] HBB-SAME-PAIR catch {: rc:n :}
   HBB-BUFS-DELETE
   rc 0= HBB-SAME-OUT @ and ;

\ A Wasm module is copied with no execute bit, and no map is written beside it.
: HBB-MODULE-FILL ( str -- )
   {: tmp:str :}
   HBB-GOT$ tmp FS:COPY-FILE-STREAM ;

: HBB-SAME-MODULE ( -- )
   HBB-GOT$ HBB-OUT$ [: STR:= ;] HBB-SAME-FILE? HBB-SAME-OUT ! ;

\ True when -o already holds the module's bytes, as HBB-SAME-OUT? tells a program's.
: HBB-SAME-MODULE? ( -- bool )
   false HBB-SAME-OUT !
   ['] HBB-SAME-MODULE catch {: rc:n :}
   HBB-BUFS-DELETE
   rc 0= HBB-SAME-OUT @ and ;

: HBB-INSTALL-MODULE ( -- )
   HBB-SAME-MODULE? if exit then
   HBB-OUT$ [: HBB-MODULE-FILL ;] HBB-REPLACE ;

\ -o's directory, `.` for a path with no directory part.
: HBB-OUT-DIR$ ( -- str )
   HBB-OUT$ {: s:str :}
   s STR:LEN s FS:BASENAME STR:LEN - {: u:n :}
   u 0= if s" ." else s STR:DATA u >str then ;

\ dir/name in buf; a path past PATH-CAP ends the build.
: HBB-JOIN ( str str ^u8 -- str ) {: dir:str name:str buf:^ :}
   dir STR:LEN 1 + name STR:LEN + PATH-CAP > if
      s" hb-build: bundle path too long" EXIT-STATUS:USAGE die
   then
   buf dir name buf FS:JOIN-PATH >str ;

: HBB-HOME$ ( -- str ) s" HOME" ENV-INPUT:CURRENT$ drop ;

\ --bundle's directory, else $HOME/.local/opt/habu-bundle (docs/bootstrap.md
\ "Bundle directory").
: HBB-BUNDLE$ ( -- str )
   HBB-BUNDLE-U @ 0= if
      HBB-HOME$ {: home:str :}
      home STR:LEN 0= if
         s" hb-build: HOME is not set; name the bundle directory with --bundle"
         EXIT-STATUS:USAGE die
      then
      home s" .local/opt/habu-bundle" HBB-LIB-DIR HBB-JOIN
      HBB-BUNDLE-PATH HBB-BUNDLE-U HBB-COPY-PATH!
   then
   HBB-BUNDLE-PATH HBB-BUNDLE-U @ >str ;

: HBB-LIB-SRC$ ( -- str ) HBB-LIB-SRC HBB-LIB-SRC-U @ >str ;
: HBB-LIB-DST$ ( -- str ) HBB-LIB-DST HBB-LIB-DST-U @ >str ;

: HBB-TARGET-NAME$ ( -- str )
   HBB-TARGET @ RTARGET:PROFILE@ RTARGET:PLATFORM-NAME ;

\ <bundle>/<target>, in HBB-TDIR.
: HBB-BUNDLE-TDIR$ ( -- str ) HBB-BUNDLE$ HBB-TARGET-NAME$ HBB-TDIR HBB-JOIN ;

\ The running engine's directory.
: HBB-ENGINE-DIR$ ( -- str )
   ENGINE-ID:OWN-PATH SOURCE-ROOT:CANONICAL drop SOURCE-ROOT:DIRNAME ;

\ True for a program of the engine's own target, built with no --bundle on an
\ account whose bundle has no directory for it.
: HBB-BESIDE? ( -- bool )
   HBB-BUNDLE-U @ 0<> HBB-ENGINE @ 0<> or if false exit then
   HBB-TARGET @ RTARGET:HOST-TARGET RTARGET:SAME? 0= if false exit then
   HBB-HOME$ STR:LEN 0= if true exit then
   HBB-BUNDLE-TDIR$ FS:DIR? 0= ;

\ The directory that holds the target's files, chosen once per build, in
\ HBB-TDIR: the bundle's, or under HBB-BESIDE? the running engine's.
: HBB-TDIR$ ( -- str )
   HBB-TDIR-U @ 0= if
      HBB-BESIDE? dup HBB-BESIDE ! if
         HBB-ENGINE-DIR$ HBB-TDIR HBB-TDIR-U HBB-COPY-PATH!
      else
         HBB-BUNDLE-TDIR$ STR:LEN HBB-TDIR-U !
      then
   then
   HBB-TDIR HBB-TDIR-U @ >str ;

\ The target's file, in HBB-LIB-SRC.
: HBB-BUNDLED$ ( str -- str ) {: file:str :}
   HBB-TDIR$ file HBB-LIB-SRC HBB-JOIN dup STR:LEN HBB-LIB-SRC-U ! ;

\ The path's file type by lstat, 0 when it names nothing.
: HBB-LTYPE ( str -- n )
   FS:TRY-LSTAT 0= if 0 exit then
   FS:STAT-MODE@ FS:S-IFMT and ;

\ A path the build places beside -o that exists and is neither a regular file
\ nor a link: DATAERR before -o changes.
: HBB-DEST? ( str -- ) {: path:str :}
   path HBB-LTYPE {: kind:n :}
   kind 0=  kind FS:S-IFREG = or  kind FS-ABI:S-IFLNK = or if exit then
   s" hb-build: " HBB-WERR  path HBB-WERR
   s\"  is neither a regular file nor a link; docs/bootstrap.md \"Bundle directory\" says what a build places beside its program" HBB-WERR
   HBB-WERR-LF
   HBB-CLEANUP
   EXIT-STATUS:DATAERR HBB-EXIT ;

\ A file the bundle lacks, or a destination beside -o HBB-DEST? refuses, fails
\ the build before -o changes.
: HBB-BUNDLED? ( str -- ) {: file:str :}
   file HBB-BUNDLED$ {: path:str :}
   path FS:FILE? 0= if
      s" hb-build: no bundle file " HBB-WERR  path HBB-WERR
      s\" ; docs/bootstrap.md \"Bundle directory\" says what fills it" HBB-WERR
      HBB-WERR-LF
      HBB-CLEANUP
      EXIT-STATUS:NOINPUT HBB-EXIT
   then
   1 HBB-ORIGINS +!
   HBB-OUT-DIR$ file HBB-LIB-DST HBB-JOIN HBB-DEST? ;

: HBB-LIB-FILL ( str -- ) HBB-LIB-SRC$ swap FS:COPY-FILE-STREAM ;

: HBB-SAME-LIB ( -- )
   HBB-LIB-SRC$ HBB-LIB-DST$ [: STR:= ;] HBB-SAME-FILE? HBB-SAME-OUT ! ;

\ True when the file beside -o already holds the bundle's bytes.
: HBB-SAME-LIB? ( -- bool )
   false HBB-SAME-OUT !
   ['] HBB-SAME-LIB catch {: rc:n :}
   HBB-BUFS-DELETE
   rc 0= HBB-SAME-OUT @ and ;

\ The bundle's file, read through any link, so -o's directory holds its own
\ copy; replaced only when its bytes differ.
: HBB-PLACE ( str -- ) {: file:str :}
   file HBB-BUNDLED$ drop
   HBB-OUT-DIR$ file HBB-LIB-DST HBB-JOIN STR:LEN HBB-LIB-DST-U !
   HBB-SAME-LIB? if exit then
   HBB-LIB-DST$ [: HBB-LIB-FILL ;] HBB-REPLACE ;

\ The bundle's LICENSES/ texts go in LICENSES/ beside -o, by the record.
: HBB-LICENSES$ ( -- str ) s" LICENSES" ;
: HBB-RECORD-NAME$ ( -- str ) s" .habu-bundle" ;

create HBB-OUT-LDIR PATH-CAP allot
create HBB-REC PATH-CAP allot
create HBB-DROP PATH-CAP allot
TYPED-VARIABLE HBB-RECORD nullable<VEC:vector<u8>>   \ the record as read
TYPED-VARIABLE HBB-NEXT nullable<VEC:vector<u8>>     \ the record to write
TYPED-VARIABLE HBB-CLAIMED bool                       \ HBB-CLAIMED?'s answer

TYPED-VARIABLE HBB-ENGINE-RECORD nullable<VEC:vector<u8>>   \ the record beside the engine
TYPED-VARIABLE HBB-TEXTS nullable<VEC:vector<u8>>   \ the bundle's text names, as FS-LIST:NAMES writes them
variable HBB-TEXTS-U                                 \ their bytes, each name's LF included

\ Its LICENSES, in HBB-LDIR.
: HBB-LDIR$ ( -- str ) HBB-TDIR$ HBB-LICENSES$ HBB-LDIR HBB-JOIN ;

\ LICENSES beside -o, in HBB-OUT-LDIR.
: HBB-OUT-LDIR$ ( -- str ) HBB-OUT-DIR$ HBB-LICENSES$ HBB-OUT-LDIR HBB-JOIN ;

\ The record, in HBB-REC.
: HBB-REC$ ( -- str ) HBB-OUT-LDIR$ HBB-RECORD-NAME$ HBB-REC HBB-JOIN ;

: HBB-RECORD$ ( -- str ) HBB-RECORD HBB-BUF VEC:BYTES ;

: HBB-MACOS? ( -- bool )
   HBB-TARGET @ RTARGET:OS@ RTARGET-OS:MACOS RTARGET-OS:EQ ;

: HBB-ENGINE-BUNDLE? ( -- bool )
   HBB-ENGINE @ 0= HBB-WASM? or HBB-MACOS? or if false exit then
   HBB-TDIR$ FS:DIR? ;

: HBB-BUNDLE-BAD ( str -- ) {: path:str :}
   s" hb-build: bundle entry " HBB-WERR  path HBB-WERR
   s\"  is not a library file or LICENSES/ of files; docs/bootstrap.md \"Bundle directory\" says what it holds" HBB-WERR
   HBB-WERR-LF
   HBB-CLEANUP
   EXIT-STATUS:DATAERR HBB-EXIT ;

\ The record in LICENSES/ beside the engine, in HBB-ENTRY.
: HBB-ENGINE-REC$ ( -- str ) HBB-LDIR$ HBB-RECORD-NAME$ HBB-ENTRY HBB-JOIN ;

\ A bundle's LICENSES/ holds no record: HBB-LICENSE? refuses one there.
: HBB-RECORDED? ( -- bool ) HBB-ENGINE-REC$ FS:FILE? HBB-BESIDE @ and ;

\ Q takes the text a record line names for the build's target.
: HBB-TARGET-LINE ( str [ str -- ] -- ) {: line:str q :}
   line STR:SPACE STR:CUT {: t:str n:str cut:bool :}
   cut t HBB-TARGET-NAME$ STR:= and if n q execute then ;

\ Q takes each text to place: those the record beside the engine names for the
\ target, else every entry of LICENSES/.
: HBB-EACH-TEXT ( [ str -- ] -- ) {: q :}
   HBB-RECORDED? 0= if HBB-LDIR$ q FS-LIST:EACH exit then
   HBB-ENGINE-RECORD HBB-BUF {: v:^ :}
   HBB-ENGINE-REC$ v HBB-READ
   v VEC:BYTES STR:LF [: q HBB-TARGET-LINE ;] STR:EACH-SPLIT ;

\ A name the record may hold: a bare file name, not the record's, with no LF
\ or 0 byte.
: HBB-TEXT-NAME? ( str -- bool ) {: name:str :}
   name HBB-RECORD-NAME$ STR:= if false exit then
   name [char] / STR:COUNT-CHAR  name [char] \ STR:COUNT-CHAR +
   name HBB-LF STR:COUNT-CHAR +  name 0 STR:COUNT-CHAR +
   0=  name STR:LEN 0<> and ;

: HBB-LICENSE? ( str -- ) {: name:str :}
   HBB-LDIR$ name HBB-ENTRY HBB-JOIN {: path:str :}
   name HBB-TEXT-NAME? 0= if path HBB-BUNDLE-BAD then
   path FS:FILE? 0= if path HBB-BUNDLE-BAD then
   \ HBB-RECORD-READ refuses a LICENSES/ beside -o that is no directory.
   HBB-OUT-LDIR$ HBB-LTYPE FS:S-IFDIR <> if exit then
   HBB-OUT-LDIR$ name HBB-DROP HBB-JOIN HBB-DEST? ;

: HBB-ENTRY? ( str -- ) {: name:str :}
   HBB-TDIR$ name HBB-ENTRY HBB-JOIN {: path:str :}
   name HBB-LICENSES$ STR:= if
      path FS:DIR? 0= if path HBB-BUNDLE-BAD then
      [: HBB-LICENSE? ;] HBB-EACH-TEXT exit
   then
   path FS:FILE? 0= if path HBB-BUNDLE-BAD then
   HBB-OUT-DIR$ name HBB-LIB-DST HBB-JOIN HBB-DEST? ;

\ A program's bundle LICENSES/ entry, found by lstat as an engine build's
\ listing finds it, passes the check an engine's does.
: HBB-LICENSES? ( -- )
   HBB-LDIR$ FS:TRY-LSTAT if HBB-LICENSES$ HBB-ENTRY? then ;

\ The path beside -o is not what the record's rule needs: DATAERR before -o
\ changes.
: HBB-RECORD-BAD ( str str -- ) {: path:str why:str :}
   s" hb-build: " HBB-WERR  path HBB-WERR  why HBB-WERR
   s\" ; docs/bootstrap.md \"Bundle directory\" says what LICENSES/ beside a program holds" HBB-WERR
   HBB-WERR-LF
   HBB-CLEANUP
   EXIT-STATUS:DATAERR HBB-EXIT ;

\ Q takes a record line's target and name, once the paths the build joins
\ for the name fit; an empty text, as after the last LF, is no line.
: HBB-RECORD-LINE ( str [ str str -- ] -- ) {: line:str q :}
   line STR:LEN 0= if exit then
   line STR:SPACE STR:CUT {: t:str n:str cut:bool :}
   cut t RTARGET:PLATFORM? and n HBB-TEXT-NAME? and 0= if
      HBB-REC$ s"  holds a line that is not `<target> <name>`" HBB-RECORD-BAD
   then
   HBB-LDIR$ n HBB-LIC HBB-JOIN drop  HBB-OUT-LDIR$ n HBB-DROP HBB-JOIN drop
   t n q execute ;

: HBB-EACH-LINE ( [ str str -- ] -- ) {: q :}
   HBB-RECORD$ STR:LF [: q HBB-RECORD-LINE ;] STR:EACH-SPLIT ;

\ Reads the record and checks it before -o changes: LICENSES/ beside -o is
\ absent or a directory, the record absent or a regular file.
: HBB-RECORD-READ ( -- )
   HBB-OUT-LDIR$ HBB-LTYPE {: dir:n :}
   dir 0= if exit then
   dir FS:S-IFDIR <> if HBB-OUT-LDIR$ s"  is not a directory" HBB-RECORD-BAD then
   HBB-REC$ HBB-LTYPE {: rec:n :}
   rec 0= if exit then
   rec FS:S-IFREG <> if HBB-REC$ s"  is not a regular file" HBB-RECORD-BAD then
   HBB-REC$ HBB-RECORD HBB-BUF HBB-READ
   [: drop drop ;] HBB-EACH-LINE ;

\ Removes what a killed build left in dir: one line on fd 2 for a removal that
\ failed, and the build goes on.
: HBB-RECLAIM ( str -- ) {: dir:str :}
   [: dir FS:RECLAIM-STAGED ;] catch {: rc:n :}
   rc 0= if exit then
   rc REASON:CAUGHT$ {: why:str :}
   2 s" hb-build: " write drop  2 why write drop  2 S\" \n" write drop ;

\ Reclaims beside -o and in LICENSES/ only when a directory by lstat: no build
\ stages a text through a link there.
: HBB-RECLAIM-OUT ( -- )
   HBB-OUT-DIR$ HBB-RECLAIM
   HBB-OUT-LDIR$ HBB-LTYPE FS:S-IFDIR = if HBB-OUT-LDIR$ HBB-RECLAIM then ;

\ Only a program that replaces -o is team-signed, in place before it is copied
\ beside -o: an unchanged build signs nothing.
: HBB-INSTALL-OUT ( -- )
   HBB-RECLAIM-OUT
   HBB-GOT$ FS:FILE? 0= if E-BUILD-PATH throw then
   HBB-WASM? if HBB-INSTALL-MODULE exit then
   HBB-OUT$ HBB-MAP-DST!
   HBB-SAME-OUT? if exit then
   HBB-MAP-SRC$ FS:FILE? 0= if E-BUILD-PATH throw then
   HBB-GOT$ CODESIGN:ENSURE
   \ The map is in -o's directory, whose sync after -o's rename covers it.
   [: HBB-MAP-DST$ [: HBB-MAP-FILL ;] FS:REPLACE-CACHED ;] catch
   HBB-REPLACE-ERROR
   HBB-OUT$ [: HBB-INSTALL-FILL ;] HBB-REPLACE ;

: HBB-CLAIM ( str str str -- ) {: t:str n:str name:str :}
   n name STR:=  t HBB-TARGET-NAME$ STR:= 0= and if true HBB-CLAIMED ! then ;

\ True when a line of another target names the text.
: HBB-CLAIMED? ( str -- bool ) {: name:str :}
   false HBB-CLAIMED !
   [: name HBB-CLAIM ;] HBB-EACH-LINE
   HBB-CLAIMED @ ;

\ The record to write gains the line `t n`.
: HBB-LINE+ ( str str -- ) {: t:str n:str :}
   HBB-NEXT HBB-BUF {: v:^ :}
   t v VEC:APPEND  s"  " v VEC:APPEND  n v VEC:APPEND  HBB-LF-BUF 1 >str v VEC:APPEND ;

: HBB-RECORD-TEXT ( str -- ) {: name:str :} HBB-TARGET-NAME$ name HBB-LINE+ ;

\ Keeps another target's line; drops this target's, removing its text, a
\ regular file by lstat, when the bundle lacks it and no other target's names it.
: HBB-RECORD-KEEP ( str str -- ) {: t:str n:str :}
   t HBB-TARGET-NAME$ STR:= 0= if t n HBB-LINE+ exit then
   HBB-LDIR$ n HBB-LIC HBB-JOIN FS:FILE? if exit then
   n HBB-CLAIMED? if exit then
   HBB-OUT-LDIR$ n HBB-DROP HBB-JOIN {: path:str :}
   path HBB-LTYPE FS:S-IFREG <> if exit then
   [: path FS:REMOVE-FILE ;] catch HBB-REPLACE-ERROR ;

: HBB-NAME+ ( str -- ) {: name:str :}
   HBB-TEXTS HBB-BUF {: v:^ :}
   v VEC:COUNT 0<> if HBB-LF-BUF 1 >str v VEC:APPEND then
   name v VEC:APPEND ;

\ The names of the texts to place, in HBB-TEXTS: a record's in its own order, a
\ listing's sized by a listing before.
: HBB-TEXT-NAMES ( -- str )
   HBB-RECORDED? if
      [: HBB-NAME+ ;] HBB-EACH-TEXT  HBB-TEXTS HBB-BUF VEC:BYTES exit
   then
   0 HBB-TEXTS-U !
   HBB-LDIR$ [: STR:LEN 1+ HBB-TEXTS-U +! ;] FS-LIST:EACH
   HBB-TEXTS HBB-BUF {: v:^ :}
   v HBB-TEXTS-U @ VEC:RESIZE-N
   HBB-LDIR$ v VEC:BYTES STR:DATA HBB-TEXTS-U @ FS-LIST:NAMES {: len:n :}
   v VEC:BYTES STR:DATA len >str ;

: HBB-PLACE-LICENSE ( str -- ) {: name:str :}
   HBB-LICENSES$ name HBB-LIC HBB-JOIN HBB-PLACE ;

\ Removes, rewrites the record, then copies, so a build cut short leaves
\ recorded every text a build placed and has not removed. The record keeps
\ other targets' lines in its own order, then names this target's texts in
\ byte order of name, the order they are copied in, so a build's record and
\ copies never follow the directory's listing order, which differs between
\ filesystems.
: HBB-LICENSES-PLACE ( -- )
   HBB-LDIR$ FS:DIR? {: texts:bool :}
   texts HBB-RECORD$ STR:LEN 0<> or 0= if exit then
   texts if HBB-TEXT-NAMES else s" " then {: names:str :}
   names STR:LEN {: len:n :}
   HBB-NEXT HBB-BUF 0 VEC:RESIZE
   [: HBB-RECORD-KEEP ;] HBB-EACH-LINE
   len 0<> if names HBB-LF [: HBB-RECORD-TEXT ;] STR:EACH-SPLIT then
   HBB-OUT-LDIR$ FS:MAKE-DIRS
   HBB-REC$ [: HBB-NEXT HBB-BUF VEC:BYTES FS:WRITE-ALL ;] HBB-REPLACE
   len 0<> if names HBB-LF [: HBB-PLACE-LICENSE ;] STR:EACH-SPLIT then
   HBB-RECORD HBB-BUF-DELETE  HBB-NEXT HBB-BUF-DELETE  HBB-TEXTS HBB-BUF-DELETE
   HBB-ENGINE-RECORD HBB-BUF-DELETE ;

: HBB-PLACE-ENTRY ( str -- ) {: name:str :}
   name HBB-LICENSES$ STR:= 0= if name HBB-PLACE then ;

: HBB-SUCCESS ( -- )
   s" hb-build OK: " type
   HBB-OUT$ type
   HBB-WASM? if
      s"  (Wasm module)"
   else HBB-ENGINE @ if
      s"  (engine)"
   else HBB-REPL @ if
      s"  (native application + REPL)"
   else
      s"  (stripped program)"
   then then then type
   cr ;

: HBB-MEASURE-OUT ( -- )
   HBB-OUT$ IMAGE-SIZE:MEASURE ;

: HBB-SIZE-LINE ( -- )
   s" hb-build " type
   HBB-OUT$ IMAGE-SIZE:.SUMMARY ;

: HBB-CAPTURE-REPORT ( -- )
   HBB-ELAPSED-NS @
   HB-BUILD:CAPTURE
   IMAGE-SIZE:TOTAL-BYTES IMAGE-SIZE:CODE-BYTES IMAGE-SIZE:NAME-BYTES
   IMAGE-SIZE:DATA-WRITTEN IMAGE-SIZE:DATA-ZERO IMAGE-SIZE:PAD-BYTES
   IMAGE-SIZE:OTHER-BYTES
   HB-BUILD:CAPTURE-SIZE ;

\ --report-json prints the report object alone, size numbers included, so its
\ stdout parses as JSON.
: HBB-REPORT ( -- )
   HBB-MEASURE-OUT
   HBB-CAPTURE-REPORT
   HBB-REPORT-JSON @ if HB-BUILD:REPORT$ type cr exit then
   HBB-SUCCESS
   HBB-SIZE-REPORT @ if IMAGE-SIZE:REPORT HBB-SIZE-LINE then ;

: HBB-FINISH ( -- )
   mono-ns HBB-START-NS @ - HBB-ELAPSED-NS !
   HBB-REPORT-JSON @ HBB-SIZE-REPORT @ or 0<> if HBB-REPORT else HBB-SUCCESS then ;

\ Run first after the catch: text mode follows the line with the record the
\ throw carries.
: HBB-PATH-ERROR ( -- )
   HBB-JSON @ if HB-BUILD:PATH-ERROR$ HBB-WERR HBB-WERR-LF exit then
   HB-BUILD:PATH-ERROR-TEXT$ HBB-WERR HBB-WERR-LF
   E-BUILD-PATH ERROR:UNCAUGHT ;

: HBB-BUILD-BEGIN ( -- )
   mono-ns HBB-START-NS !
   HB-BUILD:RESET ;

: HBB-NAMES-WASM-ONLY ( -- )
   s" E-BUILD-USAGE" REJECTION:OPEN
   s" `--names` applies to Wasm builds only, and this build's target is "
   REJECTION:EMIT-STR
   HBB-TARGET-NAME$ REJECTION:EMIT-STR
   REJECTION:HELP
   s" drop `--names`, or build with `--target wasm`; a native program's map names its words"
   REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

\ hb, a stripped program, or under --repl hb with the source's files, is linked
\ in this process (tools/hb-build-core.f) into HBB-GOT$; under --json-errors
\ the checker prints its rejections as JSON.
: HBB-LINK ( -- )
   HBB-JSON @ REJECTION:JSON!
   HBB-NAMES @ 0<> HBB-WASM? 0= and if HBB-NAMES-WASM-ONLY then
   HBB-NAMES @ 0<> LINKER:WASM-NAMES!
   HBB-READ-BACK @ HB-BUILD-CORE:READ-BACK-FACTS!
   HBB-ENGINE @ if
      [: HBB-PREPARE-GOT HBB-GOT$ ;] HBB-TARGET @ HB-BUILD-CORE:ENGINE
   else
      HBB-VERSION @ HB-BUILD-CORE:PROGRAM-VERSION!
      HBB-SRC$ [: HBB-PREPARE-GOT HBB-GOT$ ;] HBB-TARGET @
      HBB-REPL @ if HB-BUILD-CORE:REPL else HB-BUILD-CORE:APP then
   then
   LINKER:LINKED LINKER:COMPILED HB-BUILD:CAPTURE-FILES ;

\ A status in 1..255 exits as itself. Any other throw prints the record it carries, else nothing once the link
\ sent a rejection, whose record is out, else a line naming where the build was and the throw's text.
: HBB-LINK-FAILED ( n bool -- )
   {: rc:n sent:bool :}
   rc 1 >= rc 255 <= and if HBB-CLEANUP rc HBB-EXIT then
   REJECTION:CARRIED? if
      rc ERROR:UNCAUGHT  HBB-CLEANUP  rc ERROR:STATUS HBB-EXIT
   then
   sent if HBB-CLEANUP rc ERROR:STATUS HBB-EXIT then
   HBB-JSON @ 0= if
      s" hb-build: " HBB-WERR  HB-BUILD-CORE:WHERE$ HBB-WERR
      s"  threw " HBB-WERR
      SB-RESET  rc FMT:SB-INT  SB$ HBB-WERR
      rc ERROR:NAME$ {: name:str :}
      name STR:LEN 0<> if s"  " HBB-WERR  name HBB-WERR then
      rc REASON:TEXT$ {: why:str :}
      why STR:LEN 0<> if s" : " HBB-WERR  why HBB-WERR then
      HBB-WERR-LF
   then
   HBB-CLEANUP
   rc ERROR:STATUS HBB-EXIT ;

\ Exit action in a build: names where, keeps -o as it was (not --json-errors).
\ A rejection that ended the process has said why and chosen its status: no line.
\ Any other end keeps the status it was ending with, so a die of the build's own
\ checker (INTERNAL) never reads as a rejection; one ending with 0 wrote no
\ program and exits REJECTED.
: HBB-EXITED ( -- )
   LINKER:OPEN? 0= if exit then
   REJECTION:ENDED? if exit then
   HBB-JSON @ 0= if
      s" hb-build: " HBB-WERR  HB-BUILD-CORE:WHERE$ HBB-WERR
      s"  ended the process during the build" HBB-WERR
      HBB-WERR-LF
   then
   AT-EXIT:EXIT-CODE {: rc:n :}
   rc 0= if EXIT-STATUS:REJECTED HBB-EXIT then
   rc HBB-EXIT ;

: HBB-BUILD-REST ( -- )
   REJECTION:SENT {: sent:n :}
   ['] HBB-LINK catch {: rc:n :}
   rc 0<> if rc  REJECTION:SENT sent <>  HBB-LINK-FAILED then
   0 HBB-ORIGINS !
   ['] HBB-BUNDLED? HB-BUILD-CORE:EACH-ORIGIN
   HBB-ENGINE-BUNDLE? {: bundled:bool :}
   \ The texts go wherever a bundle file goes (docs/bootstrap.md "Bundle directory").
   bundled HBB-ORIGINS @ 0<> or {: texts:bool :}
   bundled if
      HBB-TDIR$ [: HBB-ENTRY? ;] FS-LIST:EACH
   else texts if
      HBB-LICENSES?
   then then
   texts if HBB-RECORD-READ then
   HBB-INSTALL-OUT
   ['] HBB-PLACE HB-BUILD-CORE:EACH-ORIGIN
   bundled if HBB-TDIR$ [: HBB-PLACE-ENTRY ;] FS-LIST:EACH then
   texts if HBB-LICENSES-PLACE then
   HBB-FINISH ;

: HBB-PREPARE-OUT-CLI ( -- )
   ['] HBB-PREPARE-OUT catch {: rc:n :}
   rc 0= if exit then
   rc E-BUILD-PATH = if
      HBB-PATH-ERROR
      HBB-CLEANUP
      EXIT-STATUS:IOERR HBB-EXIT
   then
   rc throw ;

: HBB-CLI-CODE ( n -- ) {: rc:n :}
   rc 0= if exit then
   rc E-BUILD-INSTALL = if
      HBB-CLEANUP
      s" hb-build: cannot replace output" EXIT-STATUS:IOERR die
   then
   rc E-FS-SYNC = if
      HBB-CLEANUP
      s" hb-build: output replaced, its directory not synced" EXIT-STATUS:IOERR die
   then
   rc CODESIGN:E-IDENTITY = if
      HBB-CLEANUP
      s" hb-build: cannot sign output" EXIT-STATUS:UNAVAILABLE die
   then
   rc throw ;

: HBB-BUILD-CLI ( -- )
   HBB-BUILD-BEGIN
   HBB-PREPARE-OUT-CLI
   [: HBB-BUILD-REST ;] catch HBB-CLI-CODE ;

: HBB-MAIN ( -- )
   HBB-PARSE
   [: HBB-EXITED ;] AT-EXIT:ADD
   FS:CLEANUP-RESET
   HBB-BUILD-CLI
   HBB-CLEANUP ;

\ ---------------------------------------------------------------------------
\ tools/hb-build.f runs the entry with the package closed.

public

EXPORT HBB-MAIN

;package
