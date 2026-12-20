\ hb-build-core.f - builds this tree's native hb, hb with a program's files
\ (--repl), or a stripped program, as a cross-build in the running hb and writes
\ it with its map beside it. A native build first compiles the target's
\ kernel writer and writes the kernel object the build then links
\ (KERNEL-BUILD) after a prims link that hands the linker the tree's primitive
\ entries (PRIMS-BODY); a Wasm program builds none. Each loads hb's startup files in
\ hb's own order (STARTUP); hb and --repl then load the runtime's files. Every
\ build loads the engine-library list (ENGINE-LIB-FILES) and seals every package
\ it holds (SEAL-ENGINE); then --repl loads the program's source, hb and --repl
\ their registry and installs, and a stripped program its source and its
\ entry. The build loads src/core/source-reset.f and src/habu/app-end.f from
\ the tree. It writes an end file (END-WRITE, PROGRAM-END-WRITE), hb's under
\ <out>/hb-build/<target>/ and a program's in the building hb's object tree
\ (SOURCE-END!), and loads it like a source, so a warm build links the end
\ file's object. A program's superseded end files stay while that hb's object
\ tree does and go with it.
\ Kernel objects and their inputs files sit in hb's object directory, one
\ directory per target and tree (KERNEL-PATHS), each file's name starting with
\ its kind. An object's name holds its checksum, so an object file is never
\ rewritten with other bytes; each kind's inputs file names the last object of
\ its kind written. A build whose inputs file still holds links that object with
\ no kernel build (ADOPT?). Superseded objects stay until the out root is
\ cleared. Builds sharing an out root write an end file whole, and only when it
\ changes (WRITE-CHANGED), and each kernel file whole.
\ An engine's end file lists the files its kernel and engine builds read below
\ the tree and outside the end file's directory, each once, by its path under
\ the tree, in the builds' log order, then the hot-word list when the tree has one,
\ so a built and an adopted kernel give one list. A program's end file stamps
\ PROGRAM-ID from its build's part source files, those outside the tree included.
\ Before it writes, a build reads the files its image's LIBRARY $ORIGIN/<file>
\ declarations name from the image's library table (EACH-ORIGIN), which
\ hb-build places beside the program.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/build-out.f
require src/lib/le.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-env.f
require src/lib/process-argv.f
require src/lib/content-key.f
require src/lib/program-id.f
require src/core/include.f
require src/habu/main.f
require src/habu/boot-files.f
require src/compiler/target/model.f
require src/compiler/target/native-binding.f
require src/habu/linker.f
require src/habu/link-band.f
require src/habu/link-data.f
require src/compiler/target.f

package HB-BUILD-CORE
private

\ Where the build is (WHERE$): idle outside a build; opening in LINKER:WITH's
\ open; between in its body outside a top-level file; loading such a file.
ENUM stage idle opening between loading ;ENUM
1 LAYOUT-BUFFER STAGE-BUF stage
TYPED-VARIABLE MODE-PATH str            \ the open build's LINKER:WITH mode
TYPED-VARIABLE FILE-PATH str            \ the file a loading build loads
\ WHERE$'s text; the longest, the kernel build outside its files, is 34 bytes.
create WHERE-BUF 64 allot  variable WHERE-U
TYPED-VARIABLE SRC-PATH str
TYPED-VARIABLE OUT-Q [ -- str ]
create DIR PATH-CAP allot  variable DIR-U
create END-PATH PATH-CAP allot  variable END-U
create END-DIR PATH-CAP allot  variable END-DIR-U   \ a program's end file's directory (SOURCE-END!)
create KNAME PATH-CAP allot  variable KNAME-U    \ a name KERNEL-PATHS joins
create KERNEL-DIR PATH-CAP allot  variable KERNEL-DIR-U
create KERNEL-PATH PATH-CAP allot  variable KERNEL-U
create INPUTS-PATH PATH-CAP allot  variable INPUTS-U
TYPED-VARIABLE KERNEL-ENGINE? bool
TYPED-VARIABLE READ-BACK? bool
\ the build's target, which every build stores before PATHS
TYPED-VARIABLE TARGET RTARGET:resolved-target
DYNAMIC-BUFFER TEXT u8                  \ the end file's text until it is written
variable TEXT-U
TYPED-VARIABLE RECORD-CELL nullable<VEC:vector<u8>>   \ an inputs file's bytes while KERNEL-WRITE or ADOPT? holds them
TYPED-VARIABLE ORIGIN-CELL nullable<VEC:vector<u8>>   \ the files the last image's $ORIGIN libraries name, each before a 0 byte

\ The vector c holds, made when it holds none.
: CELL-VEC ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ The cell holds none after, so a second delete does nothing.
: CELL-DELETE ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: RECORD-VEC ( -- ^VEC:vector<u8> ) RECORD-CELL CELL-VEC ;
: RECORD ( n -- ^u8 ) RECORD-VEC swap VEC:AT ;

: END$ ( -- str ) END-PATH END-U @ >str ;
: SRC$ ( -- str ) SRC-PATH @ ;
: OUT$ ( -- str ) OUT-Q @ execute ;

: STAGE! ( stage -- ) 0 STAGE-BUF ! ;
: STAGE@ ( -- stage ) 0 STAGE-BUF @ ;
: MODE$ ( -- str ) MODE-PATH @ ;
: FILE$ ( -- str ) FILE-PATH @ ;

: OPENING ( str -- )
   MODE-PATH !
   construct stage opening STAGE! ;

: LOADING ( str -- )
   FILE-PATH !
   construct stage loading STAGE! ;

: BETWEEN ( -- ) construct stage between STAGE! ;

: WHERE+ ( str -- )
   {: s:str :}
   s STR:DATA  WHERE-BUF WHERE-U @ +  s STR:LEN BYTE-COPY
   s STR:LEN WHERE-U +! ;

\ "the <mode> build" and the tail.
: BUILD$ ( str -- str )
   {: s:str :}
   0 WHERE-U !
   s" the " WHERE+  MODE$ WHERE+  s"  build" WHERE+  s WHERE+
   WHERE-BUF WHERE-U @ >str ;


: SAME-BYTES? ( str str ^VEC:vector<u8> -- bool )
   {: ps:str s:str v:^ :}
   ps FS:OPEN-SIZED {: file:fd size:n found:bool :}
   found 0= if false exit then
   size s STR:LEN <> if file FD>N OS-FILE:CLOSE false exit then
   file v size FS:READ-SIZED
   v VEC:BYTES s STR:= ;

\ True when the file at the path holds exactly the bytes; false when it is missing.
: SAME-FILE? ( str str -- bool )
   {: ps:str s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: ps s v SAME-BYTES? ;] [: v VEC:DELETE ;] finally ;


\ The path is under the out root, on the stage directory's file system, so a
\ killed build leaves its copy where the next build reclaims it.
: STAGED-WRITE ( str str -- )
   {: ps:str s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: g:^ :}
   [: ps s BUILD-OUT:STAGE$ g FS:STAGE-CACHED  g FS:PUBLISH-CACHED ;]
   [: g VEC:DELETE ;] finally ;

\ A file the build loads keeps its inode and change time while its bytes stay
\ the same, so a later build that stamps it sees it unchanged.
: WRITE-CHANGED ( str str -- )
   {: ps:str s:str :}
   ps s SAME-FILE? if exit then
   ps s STAGED-WRITE ;


\ The tool's files sit under the target's name, since their text follows from the target.
\ END-PATH holds <out>/hb-build until ENGINE-END! or TEXT-END! fills it.
: PATHS ( -- )
   BUILD-OUT:BASE$ s" hb-build" END-PATH FS:JOIN-PATH {: u:n :}
   END-PATH u >str  TARGET @ RTARGET:PROFILE$  DIR FS:JOIN-PATH DIR-U !
   DIR DIR-U @ >str FS:MAKE-DIRS ;


: TARGET-WASM? ( RTARGET:resolved-target -- bool )
   RTARGET:ARCH@ CTARGET-ARCH:WASM CTARGET-ARCH:EQ ;

: TARGET-WINDOWS? ( RTARGET:resolved-target -- bool )
   RTARGET:OS@ RTARGET-OS:WINDOWS RTARGET-OS:EQ ;

: WASM? ( -- bool ) TARGET @ TARGET-WASM? ;

: OS? ( RTARGET:os -- bool )
   TARGET @ RTARGET:OS@ RTARGET-OS:EQ ;

\ The targets whose programs load the libc, fork and signal libraries.
: POSIX? ( -- bool ) RTARGET-OS:LINUX OS? RTARGET-OS:MACOS OS? or ;

: ARCH? ( CTARGET:arch -- bool )
   TARGET @ RTARGET:ARCH@ CTARGET-ARCH:EQ ;

: LOAD? ( n -- bool )
   case
      BOOT-FILES:COMMON of true endof
      BOOT-FILES:LINUX of RTARGET-OS:LINUX OS? endof
      BOOT-FILES:MACOS of RTARGET-OS:MACOS OS? endof
      BOOT-FILES:WINDOWS of RTARGET-OS:WINDOWS OS? endof
      BOOT-FILES:ARM64 of CTARGET-ARCH:AARCH64 ARCH? endof
      BOOT-FILES:X64 of CTARGET-ARCH:X86-64 ARCH? endof
      BOOT-FILES:WASM of WASM? endof
      false swap
   endcase ;


\ A file the build includes is a provided file or the build's own glue: read as
\ no file's, its calls are not checked.
: INCLUDE-FILE ( str -- )
   {: s:str :}
   s LOADING
   0 [: s included ;] REQUIRES:WITH-FILE
   BETWEEN ;


: LOAD-BOOT ( n n str -- )
   {: idx:n kind:n s:str :}
   kind LOAD? 0= if exit then
   s INCLUDE-FILE
   s s" src/core/include.f" STR:= if s" src/core/source-reset.f" INCLUDE-FILE then ;

: PROVIDE ( n n str -- )
   {: idx:n kind:n s:str :}
   kind LOAD? if s provided then ;

: REQUIRE-FILE ( str -- )
   {: s:str :}
   s LOADING
   s required
   BETWEEN ;

\ A program's source is an entry, as `hb --load` reads it: its own file, named
\ from the directory hb runs in.
: ENTRY-FILE ( str -- )
   {: s:str :}
   s LOADING
   s script-required
   BETWEEN ;


\ The provided files go to the build's registry, which `provided` writes inside a
\ build. They come before the loads, so the first boot file is the registry's
\ first entry, by which hb finds its tree, not a file a startup file requires.
: STARTUP ( -- )
   BOOT-FILES:CHECKER ['] PROVIDE BOOT-FILES:EACH
   BOOT-FILES:DECL ['] PROVIDE BOOT-FILES:EACH
   BOOT-FILES:CORE BOOT-FILES:DYNAMIC or BOOT-FILES:ARGV or
      BOOT-FILES:INTERNAL or BOOT-FILES:TOPROW or ['] PROVIDE BOOT-FILES:EACH
   BOOT-FILES:CHECKER ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:DECL ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:CORE BOOT-FILES:DYNAMIC or ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:OWNER ['] PROVIDE BOOT-FILES:EACH
   BOOT-FILES:OWNER ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:BASELIB BOOT-FILES:RESTLIB or ['] PROVIDE BOOT-FILES:EACH
   BOOT-FILES:BASELIB BOOT-FILES:RESTLIB or ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:ARGV ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:INTERNAL ['] LOAD-BOOT BOOT-FILES:EACH
   BOOT-FILES:TOPROW ['] LOAD-BOOT BOOT-FILES:EACH
   LINKER:STARTED ;


: RUNTIME-FILES ( -- )
   s" src/habu/engine-origin.f" REQUIRE-FILE
   s" src/habu/code-bytes.f" REQUIRE-FILE
   s" src/habu/debug-watch.f" REQUIRE-FILE
   s" src/habu/stepper.f" REQUIRE-FILE
   s" src/habu/debug.f" REQUIRE-FILE
   s" src/habu/link-data.f" REQUIRE-FILE
   s" src/habu/verify-source.f" REQUIRE-FILE
   s" src/habu/source-search.f" REQUIRE-FILE
   s" src/habu/runtime.f" REQUIRE-FILE ;


: TEXT+ ( str -- )
   {: s:str :}
   TEXT-U @ s STR:LEN + TEXT-RESERVE
   s STR:DATA TEXT-U @ TEXT s STR:LEN BYTE-COPY
   s STR:LEN TEXT-U +! ;

\ A path's bytes inside the end file's s\" literal: `"` and `\` take a backslash.
: PATH+ ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ dup 34 = swap 92 = or if s" \" TEXT+ then
      s STR:DATA i + 1 >str TEXT+
   loop ;

\ A registry entry below the engine's source root, which the build reads hb's
\ files from, by its name under it: the built program matches a require
\ against its entries under its own engine root, a Habu tree. A program's entry
\ outside the root keeps its canonical path; an hb's is rejected. A file's entry
\ mints its id.
: REG-ENTRY ( str bool bool -- )
   {: s:str engine:bool file:bool :}
   SOURCE-ROOT:ENGINE$ {: c:str :}
   c STR:LEN {: cu:n :}
   s STR:LEN cu 1 + > if
      s STR:DATA cu >str c STR:= s STR:DATA cu + c@ FS:SLASH = and
   else false then
   {: below:bool :}
   below 0= engine and if s LOADING  E-BUILD-PATH throw then
   s\" s\\\" " TEXT+
   below if
      s STR:DATA cu + 1 + s STR:LEN cu - 1 - >str PATH+
   else s PATH+ then
   file if s\" \" REQUIRE-REG:APPEND-FILE\n" else s\" \" REQUIRE-REG:APPEND\n" then
   TEXT+ ;

: REG-FILE? ( n -- bool ) REQUIRE-REG:ID 0<> ;

\ The id the end file gives the file of id h: the rank of its entry among the
\ entries that mint one; 0 for a file of no entry.
: TARGET-ID ( n -- n ) {: h:n :}
   h 0= if 0 exit then
   0 REQUIRE-REG:COUNT REQUIRE-REG:BASE ?do
      i REQUIRE-REG:ID  dup 0<> if swap 1 + swap then
      h = if unloop exit then
   loop drop 0 ;

: NUM+ ( n -- ) ERROR-TEXT:DIGITS$ TEXT+  s"  " TEXT+ ;

\ The build's records [first, end), all of file h, as the target numbers both.
: SPAN+ ( n n n -- ) {: first:n end:n h:n :}
   h TARGET-ID {: id:n :}
   id 0= if exit then
   first LINKER:TARGET-INDEX NUM+  end LINKER:TARGET-INDEX NUM+  id NUM+
   s\" REQUIRES:SPAN\n" TEXT+ ;

\ The run from, of file h, takes record r, else ends before it.
: RUN-STEP ( n n n -- n n ) {: from:n h:n r:n :}
   r REQUIRES:RECORD-FILE {: now:n :}
   now h = if from h exit then
   from r h SPAN+
   r now ;

\ Each run of one file's records in the build.
: SPANS+ ( -- )
   LINKER:FIRST-RECORD ndict@ {: first:n end:n :}
   first  first REQUIRES:RECORD-FILE
   end first 1 + ?do i RUN-STEP loop
   {: from:n h:n :}
   from end h SPAN+ ;


\ hb's end file is <out>/hb-build/<target>/end.f: its text follows from the tree
\ and the target.
: ENGINE-END! ( -- )
   DIR DIR-U @ >str s" end.f" END-PATH FS:JOIN-PATH END-U ! ;

\ s appended to the first u bytes of END-DIR: the new length.
: END-DIR+ ( n str -- n ) {: u:n s:str :}
   u s STR:LEN + PATH-CAP > if E-FS-CAPACITY throw then
   s STR:DATA  END-DIR u +  s STR:LEN BYTE-COPY
   u s STR:LEN + ;

\ A program's end files sit in BUILD-OUT:OBJ$ of <profile>/end/<its source's
\ canonical path>: their text folds the building hb's fingerprint, so no other
\ hb reads them, and they go with that hb's object tree.
: SOURCE-END! ( -- )
   SRC$ SOURCE-ROOT:CANONICAL drop PATH-ROOT-NAME {: root:str rest:str :}
   0 TARGET @ RTARGET:PROFILE$ END-DIR+  s" /end" END-DIR+
   root STR:LEN 0 > if  s" /" END-DIR+  root END-DIR+  then
   rest END-DIR+ {: u:n :}
   END-DIR u >str BUILD-OUT:OBJ$ {: d:str :}
   d STR:DATA END-DIR d STR:LEN BYTE-COPY  d STR:LEN END-DIR-U !
   END-DIR END-DIR-U @ >str FS:MAKE-DIRS ;


create GIT-PATH PATH-CAP allot
create REVISION-PATH PATH-CAP allot
create REVISION 64 allot
variable REVISION-U

: HEX-BYTE? ( n -- bool ) {: c:n :}
   c 48 >= c 57 <= and  c 97 >= c 102 <= and or ;

: REVISION! ( str -- ) {: s:str :}
   s STR:TRIM {: id:str :}
   id STR:LEN {: n:n :}
   n 40 <> n 64 <> and if exit then
   n 0 ?do id STR:DATA i + c@ HEX-BYTE? 0= if unloop exit then loop
   id STR:DATA REVISION n BYTE-COPY
   n REVISION-U ! ;

create GIT-OUT 128 allot
create GIT-ERR 1024 allot

: ASK-GIT ( n -- ) {: u:n :}
   PROC-ARGV-RESET
   s" -C" PROC-ARGV+ SOURCE-ROOT:ENGINE$ PROC-ARGV+
   s" rev-parse" PROC-ARGV+ s" --verify" PROC-ARGV+ s" HEAD" PROC-ARGV+
   GIT-PATH u >str GIT-OUT 128 >LEN GIT-ERR 1024 >LEN 5000 >MS
   RUN-ARGV-CAPTURE-OUTCOME
   {: got:len _err:len ending :}
   ending MATCH PROCESS:ending
      exited OF 0= if GIT-OUT got LEN>N >str REVISION! then ENDOF
      signaled OF drop ENDOF
      timeout OF ENDOF
   ;MATCH ;

: TAKE-REVISION ( -- )
   0 REVISION-U !
   SOURCE-ROOT:ENGINE$ s" .git" REVISION-PATH FS:JOIN-PATH
   REVISION-PATH swap >str FS:TRY-LSTAT if
      s" git" GIT-PATH FIND-EXECUTABLE MATCH option
         none OF ENDOF
         some OF ASK-GIT ENDOF
      ;MATCH
      exit
   then
   SOURCE-ROOT:ENGINE$ s" REVISION" REVISION-PATH FS:JOIN-PATH
   REVISION-PATH swap >str {: file:str :}
   file FS:FILE? if
      file GIT-PATH 128 FS:READ-ALL GIT-PATH swap >str REVISION!
   then ;

\ An inputs file: the object's checksum (its bytes 8-40), its stamp after its
\ write, the log's length, then the kernel build's log; numbers u64 low byte first.
32 constant SUM-U

public

\ The length of an inputs file's head, the bytes before its log.
SUM-U 32 + constant INPUTS-HEAD-LEN

private

\ A real kernel build's inputs file is far below INPUTS-CAP; one over it is
\ damaged, and ADOPT? allocates no buffer of its size.
16 1024 * 1024 * constant INPUTS-CAP

create KERNEL-SUM SUM-U allot           \ the checksum of the kernel object this build linked

\ The inputs file whole into RECORD-VEC through one descriptor; false when it
\ is missing, shorter than its head or over INPUTS-CAP.
: INPUTS-READ ( -- bool )
   RECORD-VEC 0 VEC:RESIZE
   INPUTS-PATH INPUTS-U @ >str FS:OPEN-SIZED {: file:fd n:n found:bool :}
   found 0= if false exit then
   n INPUTS-HEAD-LEN <  n INPUTS-CAP > or if file FD>N OS-FILE:CLOSE false exit then
   file RECORD-VEC n FS:READ-SIZED
   true ;

: INPUTS-KEEPING ( bool -- bool ) drop INPUTS-READ ;

\ INPUTS-READ, false also when the file cannot be opened or read, or a buffer
\ of its size allocated; any other throw passes.
: INPUTS-READ? ( -- bool )
   false ['] INPUTS-KEEPING catch {: ok code:n :}
   code 0= if ok exit then
   code E-FS-OPEN =  code E-FS-STAT = or  code E-FS-IO = or
   code E-MEM-MAP = or  if false exit then
   code throw ;

\ The canonical paths SRC+ kept, each its length as a u64 low byte first, then its bytes.
DYNAMIC-BUFFER SRCS u8
variable SRCS-U
variable SRCS-N                         \ how many paths SRC+ kept
DYNAMIC-BUFFER STAMPS u8                \ each kept path's stamp, its three u64s, in SRCS' order
create SKIP-DIR PATH-CAP allot  variable SKIP-DIR-U   \ the end files' directory, canonical
\ A program build's source directory, canonical; 0 bytes in an engine build.
create PROG-DIR PATH-CAP allot  variable PROG-DIR-U
create PROG-PATH PATH-CAP allot  variable PROG-PATH-U   \ PROGRAM-PATH's answer
create SRC-CTX SHA256-FILE-CTX-BYTES allot
create SRC-DG 32 allot
create SRC-HEX 64 allot
create SOURCES-HEX 64 allot

: SKIP-DIR$ ( -- str ) SKIP-DIR SKIP-DIR-U @ >str ;

: PROG-DIR$ ( -- str ) PROG-DIR PROG-DIR-U @ >str ;

\ The list empties, the program's directory, empty in an engine build, is kept
\ and the end files' directory, skip, is taken for SRC+ to leave out.
: SRCS-OPEN ( str str -- ) {: prog:str skip:str :}
   0 SRCS-U !  0 SRCS-N !
   prog STR:DATA PROG-DIR prog STR:LEN BYTE-COPY  prog STR:LEN PROG-DIR-U !
   skip SOURCE-ROOT:CANONICAL drop {: c:str :}
   c STR:DATA SKIP-DIR c STR:LEN BYTE-COPY  c STR:LEN SKIP-DIR-U ! ;

\ The entry at the offset and the offset past it.
: SRC-AT ( n -- str n ) {: at:n :}
   at SRCS LE:U64@ {: u:n :}
   at 8 + SRCS u >str  at 8 + u + ;

: SRC-KNOWN? ( str -- bool ) {: s:str :}
   0 begin dup SRCS-U @ < while
      SRC-AT {: e:str next:n :}
      e s STR:= if true exit then
      next
   repeat drop false ;

\ An engine build keeps only the files below its tree.
: SRC+ ( str ^u8 -- ) {: c:str st:^ :}
   c SOURCE-ROOT:ENGINE$ SOURCE-ROOT:BELOW?
   PROG-DIR-U @ 0<> or 0= if exit then
   c SKIP-DIR$ SOURCE-ROOT:BELOW? if exit then
   c SRC-KNOWN? if exit then
   SRCS-U @ 8 + c STR:LEN + SRCS-RESERVE
   c STR:LEN  SRCS-U @ SRCS  LE:U64!
   c STR:DATA  SRCS-U @ 8 + SRCS  c STR:LEN BYTE-COPY
   c STR:LEN 8 + SRCS-U +!
   SRCS-N @ 1+ 24 * STAMPS-RESERVE
   st  SRCS-N @ 24 * STAMPS  24 BYTE-COPY
   1 SRCS-N +! ;

\ An engine's list takes the files a compile read too; a program's fingerprint
\ takes only its parts' source files.
: LOG-SRCS ( str -- )
   PROG-DIR-U @ 0= if ['] SRC+ LINKER:EACH-SOURCE exit then
   ['] SRC+ LINKER:EACH-PART-SOURCE ;

\ Rejects the file at c, named rel, when its stamp now is not the cells at the
\ address; a size of -1 there, an UNLINKABLE part's, is not checked.
: STAMP-CHECK ( str str ^u8 -- ) {: c:str rel:str st:^ :}
   st 16 + LE:U64@ {: size:n :}
   size -1 = if exit then
   c FS:>PATHZ COMPILE-READS:STAMP {: sec:n ns:n z:n :}
   sec st LE:U64@ =  ns st 8 + LE:U64@ = and  z size = and if exit then
   s" E-BUILD-SOURCE" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  rel REJECTION:EMIT-STR
   s" ` changed after the build read it" REJECTION:EMIT-STR
   REJECTION:HELP
   s" build again once nothing writes to the tree's files" REJECTION:EMIT-STR
   EXIT-STATUS:DATAERR REJECTION:STOP ;

: PROG+ ( str -- ) {: s:str :}
   PROG-PATH-U @ s STR:LEN + PATH-CAP > if E-FS-CAPACITY throw then
   s STR:DATA  PROG-PATH PROG-PATH-U @ +  s STR:LEN BYTE-COPY
   s STR:LEN PROG-PATH-U +! ;

\ The offset of the last separator c and d hold before they first differ, -1
\ for none.
: SHARED ( str str -- n ) {: c:str d:str :}
   c STR:LEN d STR:LEN min {: u:n :}
   -1 0 begin
      dup u < if dup c STR:DATA + c@  over d STR:DATA + c@ = else false then
   while
      dup c STR:DATA + c@ FS:SLASH = if nip dup then
      1+
   repeat drop ;

\ The bytes of s past its separator at the offset.
: PAST ( str n -- str ) {: s:str at:n :}
   s STR:DATA at + 1+  s STR:LEN at - 1-  >str ;

\ A `../` per name of the program's directory past the separator at the offset,
\ then c past it.
: UP+ ( str n -- ) {: c:str at:n :}
   PROG-DIR$ at PAST FS:SLASH STR:COUNT-CHAR 1+ 0 ?do s" ../" PROG+ loop
   c at PAST PROG+ ;

\ c from the program's directory, `./` then its path below it, else through the
\ separator they last share; c whole when they share none.
: PROGRAM-PATH ( str -- str ) {: c:str :}
   0 PROG-PATH-U !
   c PROG-DIR$ SOURCE-ROOT:BELOW? if
      s" ./" PROG+  c PROG-DIR$ SOURCE-ROOT:RELATIVE PROG+
   else
      c PROG-DIR$ SHARED dup 0< if drop c exit then
      c swap UP+
   then
   PROG-PATH PROG-PATH-U @ >str ;

\ The name the fold and the line give c: its path under the engine's tree,
\ else PROGRAM-PATH's.
: SRC-NAME ( str -- str ) {: c:str :}
   SOURCE-ROOT:ENGINE$ {: root:str :}
   c root SOURCE-ROOT:BELOW? if c root SOURCE-ROOT:RELATIVE exit then
   c PROGRAM-PATH ;

\ The file's SHA-256 into SRC-DG and SRC-HEX from one read; a file changed
\ since the build read it is rejected.
: SOURCE-READ ( str str ^u8 -- ) {: c:str rel:str st:^ :}
   rel LOADING
   SRC-CTX c SRC-DG SHA256-FILE-IN
   dup 0 <> if throw then drop
   c rel st STAMP-CHECK
   SRC-DG SRC-HEX SHA256>HEX
   BETWEEN ;

\ The file's line, its SHA-256 and its path; a path a line cannot hold is
\ rejected.
: SOURCE-LINE ( str -- ) {: rel:str :}
   rel STR:LEN 0 ?do
      rel STR:DATA i + c@ 10 = if rel LOADING E-BUILD-PATH throw then
   loop
   s\" s\\\" " TEXT+  SRC-HEX 64 >str TEXT+  s"  " TEXT+  rel PATH+
   s\" \" COMMAND-LINE:SOURCE+\n" TEXT+ ;

\ The fingerprint folds each file's name with its bytes' digest; an engine's
\ end file takes each file's line.
: FOLD-SOURCES ( CONTENT-KEY:fold -- CONTENT-KEY:fold )
   0 0 begin over SRCS-U @ < while
      {: at:n k:n :}
      at SRC-AT {: c:str next:n :}
      c SRC-NAME {: rel:str :}
      c rel  k 24 * STAMPS  SOURCE-READ
      PROG-DIR-U @ 0= if rel SOURCE-LINE then
      rel CONTENT-KEY:TEXT+  SRC-DG CONTENT-KEY:DIGEST+
      next  k 1+
   repeat 2drop ;

\ The kernel build's log, from its inputs file once that names the kernel object
\ this build linked, joins the list.
: KERNEL-SRCS ( -- )
   INPUTS-READ? 0= if
      s" E-BUILD-PATH" REJECTION:OPEN
      s" cannot read the kernel build's inputs file `" REJECTION:EMIT-STR
      INPUTS-PATH INPUTS-U @ >str REJECTION:EMIT-STR
      s" `, which lists the files the kernel build read" REJECTION:EMIT-STR
      REJECTION:HELP
      s" build again, so the kernel build writes it" REJECTION:EMIT-STR
      EXIT-STATUS:IOERR REJECTION:STOP
   then
   0 RECORD SUM-U >str  KERNEL-SUM SUM-U >str  STR:= 0= if
      s" E-BUILD-SOURCE" REJECTION:OPEN
      s" the kernel inputs file names another object" REJECTION:EMIT-STR
      REJECTION:HELP
      s" build again" REJECTION:EMIT-STR
      EXIT-STATUS:DATAERR REJECTION:STOP
   then
   INPUTS-HEAD-LEN RECORD  RECORD-VEC VEC:COUNT INPUTS-HEAD-LEN - >str LOG-SRCS ;

: NO-SRCS ( -- )
   s" E-BUILD-SOURCE" REJECTION:OPEN
   s" the engine build read no file below its tree `" REJECTION:EMIT-STR
   SOURCE-ROOT:ENGINE$ REJECTION:EMIT-STR
   s" ` outside `" REJECTION:EMIT-STR  SKIP-DIR$ REJECTION:EMIT-STR
   s" `" REJECTION:EMIT-STR
   REJECTION:HELP
   s" build with an out root (HABU_OUT) that does not hold the tree" REJECTION:EMIT-STR
   EXIT-STATUS:DATAERR REJECTION:STOP ;

create HOT-PATH PATH-CAP allot  variable HOT-U  \ 0 once TAKE-HOT-WORDS found no list
create HOT-STAMP 24 allot               \ the list's stamp before TAKE-HOT-WORDS read it, three u64s

: HOT-PATH$ ( -- str ) HOT-PATH HOT-U @ >str ;

: HOT-FAIL ( str -- ) {: why:str :}
   s" E-BUILD-PATH" REJECTION:OPEN
   s" cannot read the hot-word list `" REJECTION:EMIT-STR
   HOT-PATH$ REJECTION:EMIT-STR
   s" `: " REJECTION:EMIT-STR  why REJECTION:EMIT-STR
   REJECTION:HELP
   s" put tools/hot-words.f's list there or remove what is there" REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECTION:STOP ;

\ The list's bytes into the vector through one descriptor; false when no file
\ is at the path.
: HOT-READ ( ^VEC:vector<u8> -- bool ) {: v:^ :}
   HOT-PATH$ FS:OPEN-SIZED {: file:fd n:n found:bool :}
   found 0= if false exit then
   file v n FS:READ-SIZED
   true ;

\ HOT-READ, a file that cannot be opened or read rejected.
: HOT-READ! ( ^VEC:vector<u8> -- bool ) {: v:^ :}
   false [: drop v HOT-READ ;] catch {: found code:n :}
   code 0<> if
      code E-FS-OPEN =  code E-FS-STAT = or  code E-FS-IO = or if
         code REASON:CAUGHT$ HOT-FAIL
      then
      code throw
   then
   found ;

\ The list's bytes to the engine link; with no file at the path, HOT-U 0.
\ A tree from before the list has none, and its engine lays no hot band.
: HOT-TAKE ( ^VEC:vector<u8> -- ) {: v:^ :}
   v HOT-READ! if v VEC:BYTES LINKER:HOT-WORDS exit then
   0 HOT-U ! ;

\ The tree's src/habu/hot-words.txt to the engine link.
: TAKE-HOT-WORDS ( -- )
   SOURCE-ROOT:ENGINE$ s" src/habu/hot-words.txt" HOT-PATH FS:JOIN-PATH HOT-U !
   HOT-PATH$ FS:>PATHZ COMPILE-READS:STAMP {: sec:n ns:n z:n :}
   sec HOT-STAMP LE:U64!  ns HOT-STAMP 8 + LE:U64!  z HOT-STAMP 16 + LE:U64!
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v HOT-TAKE ;] [: v VEC:DELETE ;] finally ;

\ The files the fold reads: the kernel build's, this build's and, in an engine
\ build, the hot list TAKE-HOT-WORDS read; a Wasm program has no kernel build.
: SRCS-TAKE ( str str -- )
   SRCS-OPEN
   WASM? 0= if ['] KERNEL-SRCS [: RECORD-CELL CELL-DELETE ;] finally then
   LINKER:INPUTS$ LOG-SRCS
   HOT-U @ 0<>  PROG-DIR-U @ 0= and if HOT-PATH$ HOT-STAMP SRC+ then ;

\ Each source's line and the fingerprint into the end file.
: SOURCES-WRITE ( -- )
   s" " DIR DIR-U @ >str SRCS-TAKE
   SRCS-U @ 0= if NO-SRCS then
   [: FOLD-SOURCES SOURCES-HEX CONTENT-KEY:FINAL-HEX ;] CONTENT-KEY:WITH-FOLD
   s\" s\" " TEXT+  SOURCES-HEX 64 >str TEXT+  s\" \" COMMAND-LINE:SOURCES!\n" TEXT+ ;

create PROG-VERSION PROGRAM-ID:VERSION-CAP allot  variable PROG-VERSION-U

\ The program's source directory, canonical: its path before its last name.
: SRC-DIR$ ( -- str )
   SRC$ SOURCE-ROOT:CANONICAL drop {: c:str :}
   c STR:LEN c FS:BASENAME STR:LEN - 1- 1 max {: u:n :}
   c STR:DATA u >str ;

\ A version byte inside the end file's s\" literal: any but printable ASCII
\ other than `"` and `\` as `\xHH`.
: ESCAPE+ ( ^u8 -- ) {: at:^u8 :}
   at c@ {: b:n :}
   b 32 >= b 126 <= and b 34 <> and b 92 <> and if at 1 >str TEXT+ exit then
   s\" \\x" TEXT+
   s" 0123456789abcdef" STR:DATA {: d:^ :}
   d b 4 rshift + 1 >str TEXT+
   d b 15 and + 1 >str TEXT+ ;

\ The program's fingerprint, the running hb's own folded before the files, and
\ the version, when one was given, into the end file.
: PROGRAM-WRITE ( -- )
   SRC-DIR$ END-DIR END-DIR-U @ >str SRCS-TAKE
   [: COMMAND-LINE:SOURCES$ CONTENT-KEY:TEXT+  FOLD-SOURCES
      SOURCES-HEX CONTENT-KEY:FINAL-HEX ;] CONTENT-KEY:WITH-FOLD
   s\" s\" " TEXT+  SOURCES-HEX 64 >str TEXT+
   s\" \" PROGRAM-ID:FINGERPRINT!\n" TEXT+
   PROG-VERSION-U @ 0= if exit then
   s\" s\\\" " TEXT+
   PROG-VERSION-U @ 0 ?do PROG-VERSION i + ESCAPE+ loop
   s\" \" PROGRAM-ID:VERSION!\n" TEXT+ ;

create END-CTX SHA256-CTX-BYTES allot
create END-DG 32 allot
create END-NAME 80 allot  variable END-NAME-U

: END-NAME+ ( str -- ) {: s:str :}
   s STR:DATA  END-NAME END-NAME-U @ +  s STR:LEN BYTE-COPY
   s STR:LEN END-NAME-U +! ;

\ A program's end file is <kind>-<its text's SHA-256 in hex>.f in SOURCE-END!'s
\ directory: builds whose texts differ never share it; an unchanged text links warm.
: TEXT-END! ( str -- ) {: kind:str :}
   END-CTX  0 TEXT TEXT-U @ >str  END-DG SHA256-IN
   0 END-NAME-U !  kind END-NAME+  s" -" END-NAME+
   END-DG  END-NAME END-NAME-U @ +  SHA256>HEX  64 END-NAME-U +!
   s" .f" END-NAME+
   END-DIR END-DIR-U @ >str  END-NAME END-NAME-U @ >str
   END-PATH FS:JOIN-PATH END-U ! ;

\ The end file states the build's registry entries and each file's run of records,
\ then the installs, hb's revision and sources, or under --repl the program's
\ PROGRAM-ID and MAIN as hb's entry.
: END-WRITE ( n bool -- )
   {: app:n entry:bool :}
   0 TEXT-U !
   REQUIRE-REG:COUNT REQUIRE-REG:BASE ?do
      i REQUIRE-REG:SLOT i REQUIRE-REG:LEN >str i app < i REG-FILE? REG-ENTRY
   loop
   s\" REQUIRE-REG:PERSIST\n" TEXT+
   SPANS+
   s\" REQUIRES:PERSIST\nRUNTIME:INSTALL\n" TEXT+
   entry 0= REVISION-U @ 0<> and if
      s\" s\\\" " TEXT+
      REVISION REVISION-U @ >str TEXT+
      s\" \" COMMAND-LINE:BUILD-REVISION!\n" TEXT+
   then
   entry 0= if SOURCES-WRITE then
   entry if PROGRAM-WRITE then
   POSIX? if s\" PROFILER:INSTALL\n" TEXT+ then
   entry if s\" ' MAIN APP-ENTRY:XT-CELL!\n" TEXT+ then
   entry if s" end" TEXT-END! then
   END$ 0 TEXT TEXT-U @ >str WRITE-CHANGED
   TEXT-RELEASE ;

\ A stripped program's end file states its PROGRAM-ID.
: PROGRAM-END-WRITE ( -- )
   0 TEXT-U !
   PROGRAM-WRITE
   s" program" TEXT-END!
   END$ 0 TEXT TEXT-U @ >str WRITE-CHANGED
   TEXT-RELEASE ;


\ Runs before the close, while the checker holds the build's effects: in a cold
\ build those its sources and primitive specs gave, not ones read from texts.
: READ-BACK ( -- )
   READ-BACK? @ 0= if exit then
   CHECK:FACTS-MISREADS {: n:n :}
   n 0= if exit then
   s" E-COMP-STATE" REJECTION:OPEN
   n REJECTION:EMIT-U
   s"  facts texts missing or read back as another effect, each listed above" REJECTION:EMIT-STR
   REJECTION:HELP
   s" fix the renderer or the facts parser so each listed word has a text that reads back as its effect" REJECTION:EMIT-STR
   EXIT-STATUS:INTERNAL REJECTION:STOP ;

\ The start of the tree's public word PKG:NAME, which the open build compiled.
: TREE-WORD ( str str -- n )
   {: p:str w:str :}
   p BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF ENDOF
      some OF
         w swap XREF-PKG-PUBLIC CHECKER-RESOLVE:WL-PROBE MATCH nullable
            none OF ENDOF
            some OF XREF-START exit ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   s" E-TREE-WORD" REJECTION:OPEN
   s" the tree defines no public `" REJECTION:EMIT-STR  p REJECTION:EMIT-STR  s" :" REJECTION:EMIT-STR
   w REJECTION:EMIT-STR  s" `, which this hb's build runs" REJECTION:EMIT-STR
   REJECTION:HELP
   s" build this tree with an hb built from its own revision" REJECTION:EMIT-STR
   EXIT-STATUS:DATAERR REJECTION:STOP ;

\ A file name holds no 0 byte: FFI keeps each library path as a C string.
: ORIGIN+ ( str -- )
   ORIGIN-CELL CELL-VEC {: v:^ :}
   v VEC:APPEND  s\" \z" v VEC:APPEND ;

\ The tree's FFI:EACH-ORIGIN, which the open build compiled.
CAST: >EACH-ORIGIN ( n -- [ [ str -- ] -- ] )

\ The files the image's LIBRARY $ORIGIN/<file> declarations name, read from
\ the image's own library table; a Wasm image loads no FFI.
: ORIGINS ( -- )
   ORIGIN-CELL CELL-DELETE  ORIGIN-CELL CELL-VEC drop
   WASM? if exit then
   ['] ORIGIN+ s" FFI" s" EACH-ORIGIN" TREE-WORD >EACH-ORIGIN execute ;

\ The file at offset at given to xt, and the offset past its 0 byte.
: ORIGIN-STEP ( n [ str -- ] -- n ) {: at:n xt :}
   ORIGIN-CELL CELL-VEC VEC:BYTES STR:DATA at + dup ZLEN >str {: f:str :}
   f xt execute
   at f STR:LEN + 1+ ;

\ The link writes the primitives' facts texts last, so READ-BACK follows it.
: WRITE-OUT ( -- )
   ORIGINS
   OUT$ LINKER:WRITE
   READ-BACK ;


\ Seals every package the build holds, so no program source reopens one, and
\ makes the C2-MEM entries it holds scoped entries to that source.
: SEAL-ENGINE ( -- )
   ndict@ 0 ?do
      i XREF-REC XREF-WORDLIST BOOT:NAMESPACE-WL = if i XREF-REC XREF:SEAL then
   loop
   CHECK:SCOPE-ENTRIES! ;

\ Loaded before the seal in every build: past it no code reaches a private word
\ of these files' packages.
: ENGINE-LIB-FILES ( -- )
   s" src/lib/fmt.f" REQUIRE-FILE
   s" src/lib/byte-buffer.f" REQUIRE-FILE
   s" src/lib/reason.f" REQUIRE-FILE
   s" src/habu/data-floor.f" REQUIRE-FILE
   \ The seal rejects at-exit.f's EXPORT BOOT:EXIT-VECTOR.
   s" src/lib/at-exit.f" REQUIRE-FILE
   POSIX? 0= TARGET @ TARGET-WINDOWS? 0= and if exit then
   s" src/lib/ffi-abi.f" REQUIRE-FILE
   s" src/lib/task.f" REQUIRE-FILE
   s" src/lib/c2-memory.f" REQUIRE-FILE
   POSIX? 0= if
      s" src/lib/os-file.f" REQUIRE-FILE
      \ The seal rejects fs.f's EXPORT BOOT:data-base; fs-mutate.f, the
      \ fs-identity.f it requires and fs-anchored.f reopen fs.f's FS.
      s" src/lib/fs.f" REQUIRE-FILE
      s" src/lib/fs-mutate.f" REQUIRE-FILE
   then
   s" src/lib/fs-anchored.f" REQUIRE-FILE
   POSIX? if s" src/habu/profiler.f" REQUIRE-FILE then
   s" src/lib/fork-child.f" REQUIRE-FILE
   s" src/lib/codegen.f" REQUIRE-FILE
   s" src/lib/ffi-callback.f" REQUIRE-FILE
   \ genio-core.f EXPORTs BOOT:data-base; process-env.f and the
   \ process-argv.f it requires reopen process.f's PROC-RAW.
   s" src/lib/genio-core.f" REQUIRE-FILE
   s" src/lib/process-reaper.f" REQUIRE-FILE
   s" src/lib/process-env.f" REQUIRE-FILE
   \ time-cpu.f reopens time.f's TIME, which fd.f and process.f require.
   s" src/lib/time-cpu.f" REQUIRE-FILE ;


\ hb carries the build command's files, so `hb --load tools/hb-build.f`
\ compiles only that driver.
: ENGINE-BODY ( -- )
   BETWEEN
   STARTUP
   RUNTIME-FILES
   s" tools/hb-build-lib.f" REQUIRE-FILE
   ENGINE-LIB-FILES
   SEAL-ENGINE
   TAKE-HOT-WORDS
   REQUIRE-REG:COUNT false END-WRITE
   END$ INCLUDE-FILE
   WRITE-OUT ;


\ A program's entry is its global MAIN; a program that defines none is
\ rejected once it has loaded, before its entry is named.
: ENTRY-OPEN ( -- ) s" MAIN" CHECK:ENTRY! ;

: ENTRY-CLOSE ( -- )
   s" " CHECK:ENTRY!
   s" MAIN" BOOT:GLOBAL-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF ENDOF
      some OF drop exit ENDOF
   ;MATCH
   SRC$ REJECTION:FILE!
   s" E-NO-ENTRY" REJECTION:OPEN
   s" the program defines no `MAIN`" REJECTION:EMIT-STR
   s" MAIN" REJECTION:AT  s" not defined" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define `: MAIN ( -- ) ... ;` in " REJECTION:EMIT-STR  SRC$ REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


: REPL-BODY ( -- )
   BETWEEN
   STARTUP
   RUNTIME-FILES
   ENGINE-LIB-FILES
   SEAL-ENGINE
   REQUIRE-REG:COUNT {: app:n :}
   ENTRY-OPEN
   SRC$ REQUIRE-FILE
   ENTRY-CLOSE
   s" src/lib/program-id.f" REQUIRE-FILE
   TAKE-HOT-WORDS
   app true END-WRITE
   END$ INCLUDE-FILE
   WRITE-OUT ;


\ A Wasm module's kernel words load ahead of the program, so its words and the
\ link reach them.
: APP-BODY ( -- )
   BETWEEN
   STARTUP
   WASM? if s" src/arch/wasm/kernel-words.f" REQUIRE-FILE then
   ENGINE-LIB-FILES
   SEAL-ENGINE
   ENTRY-OPEN
   SRC$ ENTRY-FILE
   ENTRY-CLOSE
   s" src/lib/program-id.f" REQUIRE-FILE
   s" src/habu/app-end.f" INCLUDE-FILE
   PROGRAM-END-WRITE
   END$ INCLUDE-FILE
   WRITE-OUT ;

\ The tree's KERNEL-OBJECT:WRITE, which the kernel build compiled.
CAST: >WRITER ( n -- [ bool [ str -- ] -- ] )

: WRITER ( -- [ bool [ str -- ] -- ] )
   s" KERNEL-OBJECT" s" WRITE" TREE-WORD >WRITER ;

\ The tree's PRIM-SPEC:ENTRIES-WRITE, which the `prims` link compiled.
CAST: >ENTRIES-WRITER ( n -- [ [ str -- ] -- ] )

TYPED-VARIABLE PRIMS-LOADED? bool       \ PRIMS-BODY's walk has loaded src/habu/prims.f

: LOAD-TO-PRIMS ( n n str -- )
   {: idx:n kind:n s:str :}
   PRIMS-LOADED? @ if exit then
   idx kind s LOAD-BOOT
   s s" src/habu/prims.f" STR:= PRIMS-LOADED? ! ;

\ Loads the start-up files through the tree's prims.f and hands its entries to
\ the linker, which the kernel build after it states.
: PRIMS-BODY ( -- )
   BETWEEN
   false PRIMS-LOADED? !
   BOOT-FILES:CHECKER ['] LOAD-TO-PRIMS BOOT-FILES:EACH
   [: LINKER:PRIM-SPECS ;]
   s" PRIM-SPEC" s" ENTRIES-WRITE" TREE-WORD >ENTRIES-WRITER execute ;

: KNAME+ ( str -- )
   {: s:str :}
   KNAME-U @ s STR:LEN + PATH-CAP > if E-FS-CAPACITY throw then
   s STR:DATA  KNAME KNAME-U @ +  s STR:LEN BYTE-COPY
   s STR:LEN KNAME-U +! ;

: KIND$ ( -- str )
   KERNEL-ENGINE? @ if s" kernel-engine" else s" kernel-app" then ;

\ The kernel directory is BUILD-OUT:OBJ$ of <profile>/kernel/<the tree root's canonical path>; its
\ inputs file is kernel-engine.inputs, or kernel-app.inputs for a stripped program's kernel.
: KERNEL-PATHS ( -- )
   0 KNAME-U !  0 KERNEL-U !
   TARGET @ RTARGET:PROFILE$ KNAME+  s" /kernel" KNAME+
   SOURCE-ROOT:ENGINE$ PATH-ROOT-NAME {: root:str rest:str :}
   root STR:LEN 0 > if  s" /" KNAME+  root KNAME+  then
   rest KNAME+
   KNAME KNAME-U @ >str BUILD-OUT:OBJ$ {: d:str :}
   d STR:DATA KERNEL-DIR d STR:LEN BYTE-COPY  d STR:LEN KERNEL-DIR-U !
   0 KNAME-U !  KIND$ KNAME+  s" .inputs" KNAME+
   KERNEL-DIR d STR:LEN >str KNAME KNAME-U @ >str
   INPUTS-PATH FS:JOIN-PATH INPUTS-U ! ;

: HEX+ ( n -- )
   {: b:n :}
   s" 0123456789abcdef" STR:DATA {: d:^ :}
   d b 4 rshift + 1 >str KNAME+
   d b 15 and + 1 >str KNAME+ ;

\ KERNEL-PATH becomes the object whose checksum is the SUM-U bytes:
\ kernel-engine-<them as lower-case hex>.hko in the kernel directory, or
\ kernel-app-<…>.hko.
: OBJECT-PATH! ( ^u8 -- )
   {: sum:^ :}
   0 KNAME-U !  KIND$ KNAME+  s" -" KNAME+
   SUM-U 0 ?do sum i + c@ HEX+ loop
   s" .hko" KNAME+
   KERNEL-DIR KERNEL-DIR-U @ >str KNAME KNAME-U @ >str
   KERNEL-PATH FS:JOIN-PATH KERNEL-U ! ;

\ Writes the object whole at the path its checksum names, then the inputs file
\ whole, unless the object's stamp cannot be read. The stamp fails an object
\ changed in place since. Nothing older is deleted.
: KERNEL-WRITE ( str -- )
   {: s:str :}
   KERNEL-DIR KERNEL-DIR-U @ >str FS:MAKE-DIRS
   s STR:DATA 8 +  KERNEL-SUM  SUM-U BYTE-COPY
   s STR:DATA 8 + OBJECT-PATH!
   KERNEL-PATH KERNEL-U @ >str s STAGED-WRITE
   KERNEL-PATH KERNEL-U @ >str FS:TRY-FILE-META
   0= if 2drop 2drop drop exit then
   {: size:n ms:n mns:n cs:n cns:n :}
   LINKER:INPUTS$ {: l:str :}
   l STR:LEN {: lu:n :}
   RECORD-VEC INPUTS-HEAD-LEN lu + VEC:RESIZE-N
   s STR:DATA 8 +  0 RECORD  SUM-U BYTE-COPY
   cs  SUM-U RECORD LE:U64!
   cns  SUM-U 8 + RECORD LE:U64!
   size  SUM-U 16 + RECORD LE:U64!
   lu  SUM-U 24 + RECORD LE:U64!
   l STR:DATA  INPUTS-HEAD-LEN RECORD  lu BYTE-COPY
   INPUTS-PATH INPUTS-U @ >str  RECORD-VEC VEC:BYTES STAGED-WRITE
   RECORD-CELL CELL-DELETE ;

\ Whether the log runs exactly to the file's end, and the object the checksum
\ names has the recorded stamp.
: HEAD-HOLDS? ( -- bool )
   RECORD-VEC VEC:COUNT INPUTS-HEAD-LEN -  SUM-U 24 + RECORD LE:U64@  <> if false exit then
   0 RECORD OBJECT-PATH!
   KERNEL-PATH KERNEL-U @ >str FS:TRY-FILE-META
   0= if 2drop 2drop drop false exit then
   {: size:n ms:n mns:n cs:n cns:n :}
   SUM-U RECORD LE:U64@ cs =  SUM-U 8 + RECORD LE:U64@ cns = and
   SUM-U 16 + RECORD LE:U64@ size = and ;

: RECORD-HOLDS? ( -- bool )
   INPUTS-READ? 0= if false exit then
   HEAD-HOLDS? 0= if false exit then
   INPUTS-HEAD-LEN RECORD  RECORD-VEC VEC:COUNT INPUTS-HEAD-LEN - >str  LINKER:INPUTS-HOLD?
   dup if  0 RECORD KERNEL-SUM SUM-U BYTE-COPY  then ;

\ Whether the inputs file reads whole, its object stands as it records, and the
\ inputs it logs hold now; KERNEL-PATH then names that object and KERNEL-SUM
\ holds its checksum. RECORD-VEC is deleted on every exit, a throw included.
: ADOPT? ( -- bool )
   ['] RECORD-HOLDS? [: RECORD-CELL CELL-DELETE ;] finally ;

: KERNEL-BODY ( -- )
   BETWEEN
   STARTUP
   CTARGET-ARCH:X86-64 ARCH? if
      TARGET @ RTARGET:OS@ MATCH RTARGET:os
         linux OF s" src/os/linux-x86-64/kernel.f" REQUIRE-FILE ENDOF
         macos OF TARGET @ RTARGET:UNSUPPORTED ENDOF
         windows OF s" src/os/windows-x86-64/kernel.f" REQUIRE-FILE ENDOF
         none OF TARGET @ RTARGET:UNSUPPORTED ENDOF
      ;MATCH
      s" src/arch/x86-64/kernel-object.f"
   else s" src/arch/arm64/kernel-object.f" then REQUIRE-FILE
   KERNEL-ENGINE? @ ['] KERNEL-WRITE WRITER execute ;

\ LINKER:WITH's build of the mode, which is idle once it returns.
: LINK ( str RTARGET:resolved-target [ -- renders nominal roots ] -- )
   {: mode:str target:RTARGET:resolved-target body :}
   mode OPENING
   mode target body LINKER:WITH
   construct stage idle STAGE! ;

\ Rejects an engine or a REPL for the Wasm target named, which builds programs.
: PROGRAM-ONLY ( str -- )
   {: name:str :}
   s" E-BUILD-USAGE" REJECTION:OPEN
   s" a " REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s"  target builds a program, not an engine or a REPL" REJECTION:EMIT-STR
   REJECTION:HELP
   s" drop `--engine` / `--repl` to build a " REJECTION:EMIT-STR
   name REJECTION:EMIT-STR  s"  program" REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

: VERSION-LONG ( str -- ) {: s:str :}
   s" E-BUILD-USAGE" REJECTION:OPEN
   s" `--program-version` is " REJECTION:EMIT-STR  s STR:LEN REJECTION:EMIT-U
   s"  bytes, more than the " REJECTION:EMIT-STR
   PROGRAM-ID:VERSION-CAP REJECTION:EMIT-U
   s"  PROGRAM-ID:VERSION holds" REJECTION:EMIT-STR
   REJECTION:HELP
   s" give a version of at most " REJECTION:EMIT-STR
   PROGRAM-ID:VERSION-CAP REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

\ hb and a REPL program run where hb runs, so a Wasm target builds only a
\ program: ENGINE and REPL call this before they make anything.
: REJECT-PROGRAM-ONLY ( RTARGET:resolved-target -- )
   {: target:RTARGET:resolved-target :}
   target TARGET-WASM? if
      target RTARGET:PROFILE@ RTARGET:PLATFORM-NAME PROGRAM-ONLY
   then ;

public

\ Whether the builds that follow count their misread facts texts and fail on one.
: READ-BACK-FACTS! ( bool -- ) READ-BACK? ! ;

\ The text the program builds that follow stamp as PROGRAM-ID:VERSION, empty
\ for none; one longer than PROGRAM-ID:VERSION-CAP is rejected.
: PROGRAM-VERSION! ( str -- ) {: s:str :}
   s STR:LEN PROGRAM-ID:VERSION-CAP > if s VERSION-LONG then
   s STR:DATA PROG-VERSION s STR:LEN BYTE-COPY
   s STR:LEN PROG-VERSION-U ! ;

\ Writes this tree's kernel object unless the last one written still holds (ADOPT?), then reads it for the builds
\ that follow; run from the tree's root with an empty registry, its files load from the tree whatever the caller's root.
: KERNEL-BUILD ( bool RTARGET:resolved-target -- )
   {: engine:bool target:RTARGET:resolved-target :}
   engine KERNEL-ENGINE? !  target TARGET !
   PATHS  KERNEL-PATHS
   SOURCE-ROOT:ENGINE$ [:
      ADOPT? 0= if
         s" prims" target ['] PRIMS-BODY LINK
         s" kernel" target ['] KERNEL-BODY LINK
      then
   ;] SOURCE-ROOT:WITH
   KERNEL-PATH KERNEL-U @ >str LINKER:KERNEL ;

\ The path of the kernel object the last KERNEL-BUILD wrote or adopted, which
\ names its checksum, so a later read of it reads the bytes the build linked.
: KERNEL$ ( -- str ) KERNEL-PATH KERNEL-U @ >str ;

\ The tree's inputs file for the last KERNEL-BUILD's profile and kind; any
\ kernel build of this tree may replace it with a log that holds as well, read
\ from the tree's root.
: KERNEL-INPUTS$ ( -- str ) INPUTS-PATH INPUTS-U @ >str ;

\ Each file a LIBRARY $ORIGIN/<file> of the last build's image names, given to
\ xt in the order declared; none for a build that wrote no image.
: EACH-ORIGIN ( [ str -- ] -- ) {: xt :}
   0 begin dup ORIGIN-CELL CELL-VEC VEC:COUNT < while xt ORIGIN-STEP repeat drop ;

\ Where a build that ended was: loading answers its file; opening "the <mode>
\ build's open"; between "the <mode> build outside its files"; idle empty.
: WHERE$ ( -- str )
   STAGE@ MATCH stage
      idle OF WHERE-BUF 0 >str ENDOF
      opening OF s" 's open" BUILD$ ENDOF
      between OF s"  outside its files" BUILD$ ENDOF
      loading OF FILE$ ENDOF
   ;MATCH ;

\ Build this tree's hb for the target and write it to the path the quotation
\ answers when the build writes.
: ENGINE ( [ -- str ] RTARGET:resolved-target -- )
   {: out target:RTARGET:resolved-target :}
   target REJECT-PROGRAM-ONLY
   out OUT-Q !
   TAKE-REVISION
   true target KERNEL-BUILD  ENGINE-END!
   s" engine" target ['] ENGINE-BODY LINK ;

\ Build hb with the source's files, the source's MAIN its entry, for the target
\ and write it to the path the quotation answers when the build writes.
: REPL ( str [ -- str ] RTARGET:resolved-target -- )
   {: src:str out target:RTARGET:resolved-target :}
   target REJECT-PROGRAM-ONLY
   src SRC-PATH !  out OUT-Q !
   true target KERNEL-BUILD  SOURCE-END!
   s" engine" target ['] REPL-BODY LINK ;

\ Build the source as a stripped program for the target and write it to
\ the path the quotation answers when the build writes.
: APP ( str [ -- str ] RTARGET:resolved-target -- )
   {: src:str out target:RTARGET:resolved-target :}
   src SRC-PATH !  out OUT-Q !
   target TARGET !
   SOURCE-END!
   WASM? 0= if false target KERNEL-BUILD then
   s" app" target ['] APP-BODY LINK ;

;package
