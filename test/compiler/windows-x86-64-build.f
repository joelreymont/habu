\ Build windows-x86-64 programs through hb-build's command line; a cross-build,
\ so it runs on every host and never runs the .exe. One program holding the
\ file words, FFI calls of 8, 10 and 23 arguments and of floats, a CALLBACK: of 5
\ arguments, an AIO wait, a zone conversion, a ZIP edit, a stop catch, the
\ registry reader, the COM bindings tools/com-bind.f wrote for its test and
\ that tool's code builds cold, then warm into the same output directory with a
\ size report, writing byte-identical files whose header is a console x64 PE at
\ its fixed base; the ZIP edit reaches src/lib/zlib.f's $ORIGIN/zlib1.dll, so
\ the bundle's zlib1.dll and its licence text sit beside them. A program under
\ VERSIONED-LIBRARY png16 16 that requires src/lib/net/curl.f holds the names
\ libpng16-16.dll and $ORIGIN/libcurl-x64.dll, the DLL docs/bootstrap.md pins,
\ opened beside the program, and gets the bundle's licence texts in LICENSES/
\ there, whose record keeps another target's line; its build with a directory where that DLL goes
\ is refused, naming the path, before it writes the program. A program that
\ calls setpgid, a primitive the Windows kernel lacks, is rejected at the link by
\ name; one that calls thread-self, another, finds no such word, as on Linux; a
\ FUNCTION: under PROCESS-SYMBOLS is no Windows call and FFI:PROCESS-HANDLE is
\ not defined there: each is rejected. A top level that catches a missing
\ file's failure states the build machine's errno text.
\ A top level registering a file and a directory to remove at exit has each
\ removal rejected once, at the file as an exit action's, never restated, and
\ each path left is named on a line of its own.
\ Each rejection is its own build, because a build stops at its first. The
\ program cut at its headers' page is rejected by the size report as an extent
\ past the file's end. src/lib/ffi-callback-win-test.f, which declares no
\ $ORIGIN/ library, builds with no LICENSES/ beside it. The Windows
\ engine cross-builds and links, and each kernel row the program keeps is as
\ long in its map as in the engine's. The program's top level, run on the build
\ host, takes 32 chunks from MEM:ALLOC-ALIGNED and fails the build unless each
\ is at a 64 KiB multiple.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/le.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/core/sha256.f
require src/lib/process.f
require src/lib/time.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/map-core.f
require src/lib/map.f

package WINDOWS-BUILD
private

\ The DOS header's e_lfanew, a file offset; the PE signature is at the offset
\ it holds, and the other fields are offsets from that signature.
$3C constant LFANEW-OFF
LFANEW-OFF 4 + constant DOS-SZ
4 constant MACHINE-OFF                    \ COFF Machine
24 constant OPTIONAL-OFF                  \ the optional header
OPTIONAL-OFF 16 + constant ENTRY-OFF      \ AddressOfEntryPoint
OPTIONAL-OFF 24 + constant BASE-OFF       \ PE32+ ImageBase
OPTIONAL-OFF 68 + constant SUBSYSTEM-OFF  \ Subsystem
SUBSYSTEM-OFF 2 + constant HEAD-SZ
$1000 constant HEADERS-PAGE               \ .text's raw data starts here

PATH-CAP BUFFER: ROOT  variable ROOT-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: EXE  variable EXE-U
PATH-CAP BUFFER: MAP  variable MAP-U
PATH-CAP BUFFER: BUNDLE  variable BUNDLE-U
PATH-CAP BUFFER: DLL  variable DLL-U
PATH-CAP BUFFER: PLACED  variable PLACED-U
DOS-SZ BUFFER: DOS
HEAD-SZ BUFFER: HEAD
SHA256-FILE-CTX-BYTES BUFFER: HASH
HEADERS-PAGE BUFFER: IMAGE
\ The program's and its map's digests.
64 BUFFER: COLD
64 BUFFER: WARM

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: EXE$ ( -- str ) EXE EXE-U @ >str ;
: MAP$ ( -- str ) MAP MAP-U @ >str ;
: BUNDLE$ ( -- str ) BUNDLE BUNDLE-U @ >str ;
: DLL$ ( -- str ) DLL DLL-U @ >str ;

\ Aims the build at the exe name.
: EXE! ( str -- )
   {: exe:str :}
   ROOT$ exe EXE FS:JOIN-PATH EXE-U ! ;

\ Writes the source text under its name and aims the build at the exe name.
: CASE! ( str str str -- )
   {: text:str src:str exe:str :}
   ROOT$ src SOURCE FS:JOIN-PATH SOURCE-U !
   exe EXE!
   SOURCE$ text FS:WRITE-ALL ;

\ The stand-in licence texts' and zlib1.dll's bytes.
: COPYING$ ( -- str ) s" stand-in licence" ;
: ZLIB-LICENSE$ ( -- str ) s" stand-in zlib licence" ;
: ZLIB-DLL$ ( -- str ) s" stand-in zlib1.dll" ;

\ Writes the bytes to the file under the stand-in bundle.
: BUNDLE-FILE! ( str str -- )
   {: name:str bytes:str :}
   BUNDLE$ name DLL FS:JOIN-PATH DLL-U !
   DLL$ bytes FS:WRITE-ALL ;

\ A bundle under the case's root whose libcurl-x64.dll, zlib1.dll and licence
\ texts stand in for the pinned ones: the build copies them beside the program
\ and never loads a DLL.
: STAND-IN ( -- )
   ROOT$ s" bundle" BUNDLE FS:JOIN-PATH BUNDLE-U !
   BUNDLE$ s" windows-x86-64/LICENSES" DLL FS:JOIN-PATH DLL-U !
   DLL$ FS:MAKE-DIRS
   s" windows-x86-64/LICENSES/stand-in-COPYING" COPYING$ BUNDLE-FILE!
   s" windows-x86-64/LICENSES/zlib-LICENSE" ZLIB-LICENSE$ BUNDLE-FILE!
   s" windows-x86-64/libcurl-x64.dll" s" stand-in" BUNDLE-FILE!
   s" windows-x86-64/zlib1.dll" ZLIB-DLL$ BUNDLE-FILE! ;

\ The path under the case's root.
: PLACED$ ( str -- str )
   {: name:str :}
   ROOT$ name PLACED FS:JOIN-PATH PLACED-U !
   PLACED PLACED-U @ >str ;

\ The bytes of the file at the path, in storage its size makes.
: FILE-BYTES ( str -- str )
   {: p:str :}
   p FS:FILE-SIZE MEM-ALLOC-BYTES {: b:^ bu:n :}
   b  p b bu FS:READ-ALL >str ;

\ The bytes of the file under the case's root, empty when it is no file.
: PLACED-BYTES ( str -- str )
   PLACED$ {: p:str :}
   p FS:FILE? 0= if s" " exit then
   p FILE-BYTES ;

\ hb-build's command line for windows-x86-64, with the stand-in bundle, up to
\ its source.
: HB-BUILD ( CMD:command -- CMD:command )
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+ s" --target" CMD:ARG+ s" windows-x86-64" CMD:ARG+
   s" --bundle" CMD:ARG+ BUNDLE$ CMD:ARG+ ;

\ Ends the command line at the exe name and runs it with its outputs under the
\ case's root.
: OUTCOME ( CMD:command -- CMD:command n )
   s" -o" CMD:ARG+ EXE$ CMD:ARG+
   s" HABU_OUT" ROOT$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: BUILD ( CMD:command -- CMD:command n )
   HB-BUILD SOURCE$ CMD:ARG+ OUTCOME ;

: SIZED-BUILD ( CMD:command -- CMD:command n )
   HB-BUILD s" --size-report" CMD:ARG+ SOURCE$ CMD:ARG+ OUTCOME ;

: BUILT ( CMD:command n -- CMD:command )
   {: rc:n :}
   s" the build reports the program it wrote" T-LABEL
   CMD:OUT$ s" hb-build OK: " STR:STARTS-WITH? TTRUE
   s" the build writes nothing on stderr" T-LABEL
   CMD:ERR$ s" " T$=
   s" the build succeeds" T-LABEL rc 0 T= ;

: DIGEST ( str ^u8 -- )
   {: path:str dst:^ :}
   HASH path dst SHA256-FILE-IN
   s" a built file is readable" T-LABEL 0 T= ;

: DIGESTS ( ^u8 -- )
   {: dst:^ :}
   EXE$ dst DIGEST  MAP$ dst 32 + DIGEST ;

\ The link judges only what MAIN reaches. W2M takes 8 arguments, the most
\ CALL-k passes; SPAWN's 10 and POW's floats are staged for ffi-call-abi and
\ ffi-call-abi-r, and so are PRINT's 23, ints and doubles past the four
\ registers. FIVE's fifth argument is past Win64's four argument registers;
\ DATE:ZONE and LOCAL>EPOCH reach icu.dll's rows, one taking a float; EDITS
\ reaches zlib1.dll's rows and the file calls a ZIP edit makes; the FS-LOCK calls
\ reach the lock rows; STOPS, the console handler, pipe-state and ExitProcess
\ rows signal.f calls. ALIGNS runs on the build host as it loads.
: PROGRAM-SRC ( -- str )
   s\" require src/lib/memory.f\nrequire src/lib/fs.f\nrequire src/lib/fs-mutate.f\nrequire src/lib/fs-list.f\nrequire src/lib/fd.f\nrequire src/lib/ffi-abi.f\nrequire src/lib/ffi-callback.f\nrequire src/lib/aio.f\nrequire src/lib/date-zone.f\nrequire src/lib/arena.f\nrequire src/lib/zip.f\nrequire src/lib/fs-lock.f\nrequire src/lib/signal.f\nrequire src/lib/com.f\nrequire src/lib/com-object.f\nrequire src/lib/com-typelib.f\nrequire src/lib/com-variant.f\nrequire src/lib/com-dispatch.f\nrequire src/lib/registry.f\nrequire test/fixtures/com-bind-scripting.f\nrequire tools/com-bind-lib.f\nLIBRARY KERNEL32.dll\nFUNCTION: W2M WideCharToMultiByte ( n n n n n n n n -- i32 ) ;FUNCTION\nFUNCTION: SPAWN CreateProcessW ( n n n n n n n n n n -- i32 ) ;FUNCTION\nLIBRARY ucrtbase.dll\nFUNCTION: POW pow ( r r -- r ) ;FUNCTION\nLIBRARY msvcrt.dll\nFUNCTION: PRINT _snprintf ( ^u8 n ^u8 n r n r n r n r n r n r n r n r n r n r -- i32 ) 3 VARIADIC ;FUNCTION\nCALLBACK: FIVE ( n n r n n -- n ) 0 FALLBACK ;CALLBACK\n16 BUFFER: B\n128 BUFFER: P\n: SHOW ( str -- ) type ;\n: EDITS ( -- ) s\" a.zip\" ZIP:EDIT dup ZIP:SOURCE$ type dup dup 0 ZIP:ENTRY ZIP:READ type dup dup 0 ZIP:ENTRY s\" x\" ZIP:REPLACE ZIP:COMMIT s\" a.zip\" ZIP:EDIT ZIP:CLOSE ;\n: ALIGNED? ( -- bool ) MEM-64K MEM:BYTES-ALLOC-LEN MEM:ALLOC-ALIGNED {: p:^ len :} p NULL-PTR - MEM-64K 1- and 0= p len MEM:RELEASE-BYTES ;\n: ALIGNS ( -- ) 32 0 ?do ALIGNED? 0= if s\" a chunk is off 64 KiB\" EXIT-STATUS:FAILURE die then loop ;\nALIGNS\n: STOPS ( -- ) SIGNAL:CATCH-STOPS SIGNAL:TAKE drop 0 >MS SIGNAL:WAIT drop SIGNAL:PENDING? drop s\" stop\" 15 SIGNAL:DIE-OF ;\n: MAIN ( -- ) EDITS FD:STDOUT s\" ok\" FD:TRY-WRITE . s\" d/e\" FS:MAKE-DIRS s\" d/f\" s\" x\" FS:WRITE-ALL s\" d/f\" B 16 FS:READ-ALL . s\" d/f\" FS:FILE-SIZE . s\" d/g\" s\" y\" FS:ATOMIC-WRITE-FILE s\" d\" [: SHOW ;] FS-LIST:EACH s\" d\" FS-LOCK:OPEN-DIR dup FS-LOCK:TRY drop dup FS-LOCK:WAIT FS-LOCK:RELEASE s\" d\" FS:REMOVE-TREE 0 0 0 0 0 0 0 0 W2M . 0 0 0 0 0 0 0 0 0 0 SPAWN . 2.0 10.0 POW f>s . P 128 s\\\" %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f %d %.2f\\z\" STR:DATA 1 1.25 2 2.25 3 3.25 4 4.25 5 5.25 6 6.25 7 7.25 8 8.25 9 9.25 10 10.25 PRINT P swap >str type 0 >FD AIO:READABLE 0 >MS AIO:POLL drop ARENA:NEW {: a:^ :} 0 a s\" Europe/Zurich\" DATE:ZONE DATE:LOCAL>EPOCH drop . . a ARENA:RELEASE STOPS ;" ;

\ Two builds: the warm one reuses what the cold one left under HABU_OUT and
\ reports the program's size.
: SAME-BUILDS ( CMD:command -- CMD:command )
   PROGRAM-SRC s" program.f" s" program.exe" CASE!
   ROOT$ s" program.exe.map" MAP FS:JOIN-PATH MAP-U !
   BUILD BUILT COLD DIGESTS
   SIZED-BUILD BUILT WARM DIGESTS
   s" the build places the bundle's zlib1.dll beside the ZIP program" T-LABEL
   s" zlib1.dll" PLACED-BYTES ZLIB-DLL$ T$=
   s" and zlib's licence text in LICENSES/ there" T-LABEL
   s" LICENSES/zlib-LICENSE" PLACED-BYTES ZLIB-LICENSE$ T$=
   s" the size report prints its total" T-LABEL
   CMD:OUT$ s\" \ntotal\t" STR:CONTAINS? TTRUE
   s" cold and warm builds write byte-identical files" T-LABEL
   COLD 64 >str WARM 64 >str T$= ;

: AT ( n -- ^u8 ) HEAD + ;

: HEADER ( -- )
   EXE$ 0 DOS DOS-SZ FS:READ-AT
   s" the file starts with the DOS signature MZ" T-LABEL
   DOS 2 >str s" MZ" T$=
   EXE$ DOS LFANEW-OFF + LE:u32@ HEAD HEAD-SZ FS:READ-AT
   s" the PE signature is at the offset e_lfanew holds" T-LABEL
   HEAD 4 >str s\" PE\x00\x00" T$=
   s" Machine is AMD64" T-LABEL
   MACHINE-OFF AT LE:u16@ $8664 T=
   s" ImageBase is $400000" T-LABEL
   BASE-OFF AT LE:U64@ $400000 T=
   s" AddressOfEntryPoint is $1000" T-LABEL
   ENTRY-OFF AT LE:u32@ $1000 T=
   s" Subsystem is the console" T-LABEL
   SUBSYSTEM-OFF AT LE:u16@ 3 T= ;

: CUT ( CMD:command -- CMD:command )
   EXE$ 0 IMAGE HEADERS-PAGE FS:READ-AT
   s" cut.exe" EXE!
   EXE$ IMAGE HEADERS-PAGE >str FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/engine-size.f" CMD:ARG+
   s" --" CMD:ARG+ EXE$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N {: rc:n :}
   s" a cut program's size report names the extent past its end" T-LABEL
   CMD:ERR$ s\" pe: an extent passes the file's end\n" T$=
   s" a cut program's size report exits DATAERR" T-LABEL
   rc EXIT-STATUS:DATAERR T= ;

: VERSIONED-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nrequire src/lib/net/curl.f\nVERSIONED-LIBRARY png16 16\nFUNCTION: PNG-VERSION png_access_version_number ( -- u32 ) ;FUNCTION\n: MAIN ( -- ) PNG-VERSION . CURL:INIT MATCH CURL:init-result ready OF CURL:CLEANUP ENDOF failed OF drop ENDOF ;MATCH ;" ;

: VERSIONED ( CMD:command -- CMD:command )
   VERSIONED-SRC s" versioned.f" s" versioned.exe" CASE!
   s" LICENSES" PLACED$ FS:MAKE-DIRS
   s" LICENSES/.habu-bundle" PLACED$ s\" linux-x86-64 other-COPYING\n" FS:WRITE-ALL
   BUILD BUILT
   EXE$ FILE-BYTES {: exe:str :}
   s" VERSIONED-LIBRARY png16 16 names libpng16-16.dll" T-LABEL
   exe s" libpng16-16.dll" STR:CONTAINS? TTRUE
   s" a program that requires curl.f names $ORIGIN/libcurl-x64.dll" T-LABEL
   exe s" $ORIGIN/libcurl-x64.dll" STR:CONTAINS? TTRUE
   s" the build places the bundle's licence text beside the program" T-LABEL
   s" LICENSES/stand-in-COPYING" PLACED-BYTES COPYING$ T$=
   s" the record beside the program keeps another target's line and names the text it placed" T-LABEL
   s" LICENSES/.habu-bundle" PLACED-BYTES
   S\" linux-x86-64 other-COPYING\nwindows-x86-64 stand-in-COPYING\nwindows-x86-64 zlib-LICENSE\n" T$= ;

\ The build is refused, naming the path, for a directory where it places the
\ bundle's libcurl-x64.dll beside -o, before it writes the program.
: DLL-BLOCKED ( CMD:command -- CMD:command )
   VERSIONED-SRC s" versioned.f" s" blocked/versioned.exe" CASE!
   ROOT$ s" blocked/libcurl-x64.dll" DLL FS:JOIN-PATH DLL-U !
   DLL$ FS:MAKE-DIRS
   BUILD {: rc:n :}
   s" a directory where the build places a bundle file is refused" T-LABEL
   CMD:ERR$ DLL$ STR:CONTAINS? TTRUE
   rc EXIT-STATUS:DATAERR T=
   s" a build refused for a bundle file's directory writes no program" T-LABEL
   EXE$ FS:TRY-LSTAT TFALSE ;

: REJECTED ( CMD:command str -- CMD:command )
   {: want:str :}
   BUILD {: rc:n :}
   CMD:ERR$ want STR:CONTAINS? TTRUE
   rc 70 T= ;

: FOREIGN-SRC ( -- str )
   s" : MAIN ( -- ) 0 0 setpgid drop ;" ;

\ Windows has no process-wide symbol table.
: PROCESS-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: PID GetCurrentProcessId ( -- u32 ) ;FUNCTION\n: MAIN ( -- ) PID . ;" ;

: REJECTIONS ( CMD:command -- CMD:command )
   FOREIGN-SRC s" setpgid.f" s" setpgid.exe" CASE!
   s" a program calling setpgid is rejected at the link by name" T-LABEL
   s" error[E-LINK-FOREIGN-WORD]: `MAIN` calls `setpgid`" REJECTED
   PROCESS-SRC s" process.f" s" process.exe" CASE!
   s" a FUNCTION: under PROCESS-SYMBOLS is rejected" T-LABEL
   s" error[E-FFI-LIBRARY]: Windows has no process-wide symbols" REJECTED
   s" the rejection names the fix" T-LABEL
   CMD:ERR$ s" name the DLL with LIBRARY, e.g. LIBRARY KERNEL32.dll"
   STR:CONTAINS? TTRUE ;

: HANDLE-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\n: MAIN ( -- ) FFI:PROCESS-HANDLE . ;" ;

: NO-PROCESS-HANDLE ( CMD:command -- CMD:command )
   HANDLE-SRC s" handle.f" s" handle.exe" CASE!
   s" a program calling FFI:PROCESS-HANDLE is rejected as it compiles" T-LABEL
   s" error[E-UNDEFINED]: cannot find word `FFI:PROCESS-HANDLE`" REJECTED ;

: UNPROVIDED-SRC ( -- str )
   s" : MAIN ( -- ) thread-self drop ;" ;

: UNPROVIDED ( CMD:command -- CMD:command )
   UNPROVIDED-SRC s" thread.f" s" thread.exe" CASE!
   s" a program calling a primitive the Windows kernel lacks finds no such word" T-LABEL
   s" error[E-UNDEFINED]: cannot find word `thread-self`" REJECTED ;

\ A top level that catches FS:FILE-SIZE's failure on a missing file under the
\ case's root and types the text it stated.
: ERRNO-TEXT-SRC! ( -- )
   SOURCE$ S\" require src/lib/fs.f\nrequire src/lib/reason.f\n: STATED ( -- ) [: s\" " FS:WRITE-ALL
   SOURCE$ s" missing" PLACED$ FS:APPEND-FILE
   SOURCE$ S\" \" FS:FILE-SIZE drop ;] catch dup 0<> if REASON:TEXT$ type else drop then ;\nSTATED\n: MAIN ( -- ) ;\n" FS:APPEND-FILE ;

: ERRNO-TEXT-CASE ( CMD:command -- CMD:command )
   s" " s" errno-text.f" s" errno-text.exe" CASE!
   ERRNO-TEXT-SRC!
   BUILD {: rc:n :}
   s" it states the build machine's errno text" T-LABEL
   CMD:OUT$ s" : No such file or directory" STR:CONTAINS? TTRUE
   s" a top level that catches a missing file's failure builds" T-LABEL  rc 0 T= ;

\ A top level registering left-file, then left-dir, under the case's root.
: LEFT-SRC! ( -- )
   SOURCE$ S\" require src/lib/fs-mutate.f\ns\" " FS:WRITE-ALL
   SOURCE$ s" left-file" PLACED$ FS:APPEND-FILE
   SOURCE$ S\" \" FS:CLEANUP+\ns\" " FS:APPEND-FILE
   SOURCE$ s" left-dir" PLACED$ FS:APPEND-FILE
   SOURCE$ S\" \" FS:CLEANUP-DIR+\n: MAIN ( -- ) ;\n" FS:APPEND-FILE ;

\ Both paths exist, so each removal runs on the build host and is rejected.
: LEFT-CASE ( CMD:command -- CMD:command )
   s" " s" left.f" s" left.exe" CASE!
   LEFT-SRC!
   s" left-file" PLACED$ s" kept" FS:WRITE-ALL
   s" left-dir" PLACED$ FS:MAKE-DIRS
   BUILD {: rc:n :}
   CMD:ERR$ s" error[" STR:COUNT-SUB {: records:n :}
   CMD:ERR$ s\" left.f\n  | raised by an exit action this file's top level registered"
      STR:COUNT-SUB {: placed:n :}
   CMD:ERR$ s" cleanup at exit threw" STR:CONTAINS? {: restated:bool :}
   CMD:ERR$ s" hb: cleanup at exit left `" STR:COUNT-SUB {: lines:n :}
   CMD:ERR$ s" left-file" PLACED$ STR:COUNT-SUB {: file:n :}
   CMD:ERR$ s" left-dir" PLACED$ STR:COUNT-SUB {: dir:n :}
   s" a top level's cleanup at exit fails the build" T-LABEL  rc 0<> TTRUE
   s" each removal's rejection is stated once" T-LABEL  records 2 T=
   s" each is placed at the file, raised by an exit action" T-LABEL  placed 2 T=
   s" no cleanup restates a rejection" T-LABEL  restated TFALSE
   s" a line names each path left" T-LABEL  lines 2 T=
   s" the file left is named once" T-LABEL  file 1 T=
   s" the directory left is named once" T-LABEL  dir 1 T= ;

\ A Windows test program, built here and run on Windows by hand, in a directory
\ of its own so no other case's LICENSES/ stands beside it.
: CALLBACK-TEST ( CMD:command -- CMD:command )
   s" bare" PLACED$ FS:MAKE-DIRS
   s" bare/callback.exe" EXE!
   HB-BUILD s" src/lib/ffi-callback-win-test.f" CMD:ARG+ OUTCOME BUILT
   s" a program with no $ORIGIN/ library has no LICENSES/ beside it" T-LABEL
   s" bare/LICENSES" PLACED$ FS:EXISTS? TFALSE ;

: ENGINE ( CMD:command -- CMD:command )
   s" hb.exe" EXE!
   HB-BUILD s" --engine" CMD:ARG+ OUTCOME BUILT ;

\ The start of the field after the one at start; fields stand between
\ single spaces.
: FIELD-AFTER ( n str -- n )
   {: start:n row:str :}
   row STR:SPACE start STR:SPLIT-NEXT {: f:str next:n ok:bool :} next ;

: FIELD ( str n -- str )
   {: row:str k:n :}
   0  k 0 ?do  row FIELD-AFTER  loop {: at:n :}
   row STR:SPACE at STR:SPLIT-NEXT drop drop ;

\ A program's map marks only its kernel rows and gaps baked; a gap's name
\ is -. A row has nine fields: its source escapes spaces.
: KERNEL-ROW? ( str -- bool )
   {: row:str :}
   row STR:SPACE STR:COUNT-CHAR 8 <> if false exit then
   row 7 FIELD s" baked" STR:=
   row 5 FIELD s" -" STR:= 0= and ;

\ The four canonical fields name, kind, origin and source.
: KEY$ ( str -- str )
   {: row:str :}
   0 5 0 ?do row FIELD-AFTER loop {: at:n :}
   row at row STR:LEN at - STR:SLICE ;

variable KERNEL-ROWS

\ Only the keys the program needs, initially without an engine row.
: WANT-ROW ( str ^n -- )
   {: row:str index:^ :}
   row KERNEL-ROW? if -1 index row KEY$ MAP:SET then ;

\ The first engine row for each wanted key, at its offset in the engine's
\ map. A later duplicate keeps the first, just as the row search did.
: FIND-ROW ( str ^n str -- )
   {: row:str index:^ eng:str :}
   row STR:SPACE STR:COUNT-CHAR 8 <> if exit then
   row KEY$ {: key:str :}
   index key MAP:GET MATCH option
      none OF ENDOF
      some OF 0< if row STR:DATA eng STR:DATA - index key MAP:SET then ENDOF
   ;MATCH ;

: SAME-LEN ( str ^n str -- )
   {: row:str index:^ eng:str :}
   row KERNEL-ROW? 0= if exit then
   1 KERNEL-ROWS +!
   row T-LABEL
   index row KEY$ MAP:GET MATCH option
      none OF T-FAIL ENDOF
      some OF dup 0< if drop T-FAIL else
         eng STR:LF rot STR:SPLIT-NEXT drop drop 3 FIELD row 3 FIELD T$=
      then ENDOF
   ;MATCH ;

: KERNEL-LENS ( -- )
   MAP$ FILE-BYTES {: prog:str :}
   ROOT$ s" hb.exe.map" MAP FS:JOIN-PATH MAP-U !
   MAP$ FILE-BYTES {: eng:str :}
   HEAP:ALLOCATOR prog STR:LF STR:COUNT-CHAR 1+ 2 * >COUNT MAP:IN {: index:^ :}
   0 KERNEL-ROWS !
   [:
      prog STR:LF [: index WANT-ROW ;] STR:EACH-SPLIT
      eng STR:LF [: index eng FIND-ROW ;] STR:EACH-SPLIT
      prog STR:LF [: index eng SAME-LEN ;] STR:EACH-SPLIT
   ;] [: HEAP:ALLOCATOR index BYTE-VIEW ALLOC:FREE ;] finally
   s" the program's map has kernel rows" T-LABEL
   KERNEL-ROWS @ 0 > TTRUE ;

: CHECK ( -- )
   [: STAND-IN SAME-BUILDS HEADER CUT VERSIONED DLL-BLOCKED REJECTIONS
      NO-PROCESS-HANDLE UNPROVIDED ERRNO-TEXT-CASE LEFT-CASE CALLBACK-TEST ENGINE
      KERNEL-LENS ;]
   CMD:WITH-COMMAND ;

public
: RUN ( -- )
   T-RESET
   s" habu-windows-build" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA ROOT dir STR:LEN BYTE-COPY
   dir STR:LEN ROOT-U !
   ['] CHECK [: ROOT$ FS:REMOVE-TREE ;] finally
   T-REPORT ;

;package

WINDOWS-BUILD:RUN
