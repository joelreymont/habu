\ Build windows-x86-64 programs through hb-build's command line; a cross-build,
\ so it runs on every host and never runs the .exe. One program calling the
\ file library, built cold, then warm into the same output directory, writes
\ byte-identical files whose header is a console x64 PE at its fixed base. A
\ program that opens a file with open-rd calls a row the Windows kernel lacks,
\ a FUNCTION: under PROCESS-SYMBOLS is no Windows call, FFI:PROCESS-HANDLE is
\ not defined there, and the target builds no engine: each is rejected; a
\ FUNCTION: with 8 C arguments, with 10, or with float inputs and result,
\ builds, and so do a CALLBACK: of 5 arguments and a program that waits
\ through AIO. A program that converts a local time at a zone builds, with
\ DATE's Windows form.
\ Each case is its own build.
require src/lib/test/assert.f
require src/core/exit-status.f
require src/lib/string.f
require src/lib/le.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/core/sha256.f
require src/lib/process.f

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

PATH-CAP BUFFER: ROOT  variable ROOT-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: EXE  variable EXE-U
PATH-CAP BUFFER: MAP  variable MAP-U
DOS-SZ BUFFER: DOS
HEAD-SZ BUFFER: HEAD
SHA256-FILE-CTX-BYTES BUFFER: HASH
\ The program's and its map's digests.
64 BUFFER: COLD
64 BUFFER: WARM

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: EXE$ ( -- str ) EXE EXE-U @ >str ;
: MAP$ ( -- str ) MAP MAP-U @ >str ;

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

\ hb-build's command line up to its own arguments.
: HB-BUILD ( CMD:command -- CMD:command )
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+ ;

\ Runs the command line with its outputs under the case's root.
: OUTCOME ( CMD:command -- CMD:command n )
   s" HABU_OUT" ROOT$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: BUILD ( CMD:command -- CMD:command n )
   HB-BUILD s" --target" CMD:ARG+
   s" windows-x86-64" CMD:ARG+ SOURCE$ CMD:ARG+
   s" -o" CMD:ARG+ EXE$ CMD:ARG+
   OUTCOME ;

: ENGINE-BUILD ( CMD:command -- CMD:command n )
   HB-BUILD s" --engine" CMD:ARG+ s" --target" CMD:ARG+
   s" windows-x86-64" CMD:ARG+
   s" -o" CMD:ARG+ EXE$ CMD:ARG+
   OUTCOME ;

: BUILT ( CMD:command -- CMD:command )
   BUILD {: rc:n :}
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

\ A program calling the file words: the link judges only what MAIN reaches.
: FILES-SRC ( -- str )
   s\" require src/lib/fs.f\nrequire src/lib/fs-mutate.f\nrequire src/lib/fs-list.f\nrequire src/lib/fd.f\n16 BUFFER: B\n: SHOW ( str -- ) type ;\n: MAIN ( -- ) FD:STDOUT s\" ok\" FD:TRY-WRITE . s\" d/e\" FS:MAKE-DIRS s\" d/f\" s\" x\" FS:WRITE-ALL s\" d/f\" B 16 FS:READ-ALL . s\" d/f\" FS:FILE-SIZE . s\" d/g\" s\" y\" FS:ATOMIC-WRITE-FILE s\" d\" [: SHOW ;] FS-LIST:EACH s\" d\" FS:REMOVE-TREE ;" ;

\ Two builds: the warm one reuses what the cold one left under HABU_OUT.
: SAME-BUILDS ( CMD:command -- CMD:command )
   FILES-SRC s" program.f" s" program.exe" CASE!
   ROOT$ s" program.exe.map" MAP FS:JOIN-PATH MAP-U !
   BUILT COLD DIGESTS
   BUILT WARM DIGESTS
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

: REJECTED ( CMD:command str -- CMD:command )
   {: want:str :}
   BUILD {: rc:n :}
   CMD:ERR$ want STR:CONTAINS? TTRUE
   rc 70 T= ;

: OPEN-SRC ( -- str )
   s\" require src/lib/string.f\n: MAIN ( -- ) s\\\" /x\\x00\" STR:DATA open-rd drop ;" ;

\ Windows has no process-wide symbol table.
: PROCESS-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: PID GetCurrentProcessId ( -- u32 ) ;FUNCTION\n: MAIN ( -- ) PID . ;" ;

: REJECTIONS ( CMD:command -- CMD:command )
   OPEN-SRC s" open.f" s" open.exe" CASE!
   s" a program that opens a file with open-rd is rejected at the link" T-LABEL
   s" error[E-LINK-FOREIGN-WORD]" REJECTED
   PROCESS-SRC s" process.f" s" process.exe" CASE!
   s" a FUNCTION: under PROCESS-SYMBOLS is rejected" T-LABEL
   s" error[E-FFI-LIBRARY]: Windows has no process-wide symbols" REJECTED
   s" the rejection names the fix" T-LABEL
   CMD:ERR$ s" name the DLL with LIBRARY, e.g. LIBRARY KERNEL32.dll"
   STR:CONTAINS? TTRUE ;

\ WideCharToMultiByte takes 8 arguments, the most CALL-k passes; CreateProcessW
\ takes 10, staged for ffi-call-abi.
: EIGHT-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nLIBRARY KERNEL32.dll\nFUNCTION: W2M WideCharToMultiByte ( n n n n n n n n -- i32 ) ;FUNCTION\n: MAIN ( -- ) 0 0 0 0 0 0 0 0 W2M . ;" ;

: TEN-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nLIBRARY KERNEL32.dll\nFUNCTION: SPAWN CreateProcessW ( n n n n n n n n n n -- i32 ) ;FUNCTION\n: MAIN ( -- ) 0 0 0 0 0 0 0 0 0 0 SPAWN . ;" ;

\ pow takes and returns floats, staged for ffi-call-abi-r.
: FLOAT-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\nLIBRARY ucrtbase.dll\nFUNCTION: POW pow ( r r -- r ) ;FUNCTION\n: MAIN ( -- ) 2.0 10.0 POW f>s . ;" ;

\ The fifth argument is past Win64's four argument registers.
: CALLBACK-SRC ( -- str )
   s\" require src/lib/ffi-callback.f\nCALLBACK: FIVE ( n n r n n -- n ) 0 FALLBACK ;CALLBACK\n: MAIN ( -- ) ;" ;

\ ZONE and LOCAL>EPOCH reach icu.dll's rows, one taking a float.
: ZONE-SRC ( -- str )
   s\" require src/lib/date-zone.f\nrequire src/lib/arena.f\n: MAIN ( -- ) ARENA:NEW {: a:^ :} 0 a s\" Europe/Zurich\" DATE:ZONE DATE:LOCAL>EPOCH drop . . a ARENA:RELEASE ;" ;

: WAIT-SRC ( -- str )
   s\" require src/lib/aio.f\nrequire src/lib/fd.f\n: MAIN ( -- ) 0 >FD AIO:READABLE 0 >MS AIO:POLL drop ;" ;

: ARITY ( CMD:command -- CMD:command )
   EIGHT-SRC s" eight.f" s" eight.exe" CASE!
   s" a FUNCTION: with 8 C arguments builds" T-LABEL
   BUILT
   TEN-SRC s" ten.f" s" ten.exe" CASE!
   s" a FUNCTION: with 10 C arguments builds" T-LABEL
   BUILT
   FLOAT-SRC s" float.f" s" float.exe" CASE!
   s" a FUNCTION: with float inputs and result builds" T-LABEL
   BUILT
   CALLBACK-SRC s" callback.f" s" callback.exe" CASE!
   s" a CALLBACK: with 5 arguments, one a float, builds" T-LABEL
   BUILT
   WAIT-SRC s" wait.f" s" wait.exe" CASE!
   s" a program that waits through AIO builds" T-LABEL
   BUILT
   ZONE-SRC s" zone.f" s" zone.exe" CASE!
   s" a program that converts a local time builds" T-LABEL
   BUILT ;

: HANDLE-SRC ( -- str )
   s\" require src/lib/ffi-abi.f\n: MAIN ( -- ) FFI:PROCESS-HANDLE . ;" ;

: NO-PROCESS-HANDLE ( CMD:command -- CMD:command )
   HANDLE-SRC s" handle.f" s" handle.exe" CASE!
   s" a program calling FFI:PROCESS-HANDLE is rejected as it compiles" T-LABEL
   s" error[E-UNDEFINED]: cannot find word `FFI:PROCESS-HANDLE`" REJECTED ;

: NO-ENGINE ( CMD:command -- CMD:command )
   s" engine.exe" EXE!
   s" an engine for windows-x86-64 is rejected before it is made" T-LABEL
   ENGINE-BUILD {: rc:n :}
   CMD:ERR$
   s" error[E-BUILD-USAGE]: a windows-x86-64 target builds a program, not an engine or a REPL"
   STR:CONTAINS? TTRUE
   rc EXIT-STATUS:USAGE T= ;

: CHECK ( -- )
   [: SAME-BUILDS HEADER REJECTIONS ARITY NO-PROCESS-HANDLE
      NO-ENGINE ;] CMD:WITH-COMMAND ;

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
