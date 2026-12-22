\ cross-engine-build.f - `hb-build --target` for the aarch64 OS this host is not,
\ of the engine, of a program with a callback and of one whose top level takes,
\ resizes and frees a heap block, spawned from the tree's root because
\ hb-build.f reads its argv. Neither file it writes is run. A program whose top
\ level binds its callback is rejected: binding runs MAIN-BASE, a target
\ word; so is one whose top level calls a FUNCTION: word or the loader, and one
\ whose exit action does, placed at the file once; when the top level then
\ throws, the action's word has no record left and its code is named by its
\ address, before the throw's own record. One whose top level reads
\ FFI:ERRNO reads the build machine's errno, and one whose top level fails to
\ remove a directory states the build machine's text for it. A top level that
\ reads one system's file numbers, lists a directory, makes a temporary
\ directory or registers a tree to remove at exit is rejected by name; one
\ that writes a file and reads its size builds.

require src/lib/string.f
require src/lib/span.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fd.f
require src/lib/le.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

package CROSS-ENGINE-BUILD-TEST
private

183 constant EM-AARCH64                  \ ELF e_machine, a u16 at byte 18
$0100000C constant CPU-ARM64             \ Mach-O cputype, a u32 at byte 4

PATH-CAP BUFFER: DIR      variable DIR-U
PATH-CAP BUFFER: OUT-DIR  variable OUT-DIR-U
PATH-CAP BUFFER: EXE      variable EXE-U
PATH-CAP BUFFER: SRC      variable SRC-U
PATH-CAP BUFFER: PROG     variable PROG-U
PATH-CAP BUFFER: WRITTEN  variable WRITTEN-U
16384 constant LISTED-CAP
LISTED-CAP BUFFER: LISTED
20 SPAN-BUFFER: HEAD

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: OUT-DIR$ ( -- str ) OUT-DIR OUT-DIR-U @ >str ;
: EXE$ ( -- str ) EXE EXE-U @ >str ;
: SRC$ ( -- str ) SRC SRC-U @ >str ;
: PROG$ ( -- str ) PROG PROG-U @ >str ;
: WRITTEN$ ( -- str ) WRITTEN WRITTEN-U @ >str ;

: TARGET$ ( -- str )
   HB-TARGET-LINUX? HB-TARGET-ARM64? and
      if s" macos-aarch64" exit then s" linux-aarch64" ;
: MAGIC$ ( -- str )
   HB-TARGET-LINUX? HB-TARGET-ARM64? and
      if s\" \xCF\xFA\xED\xFE" exit then s\" \x7FELF" ;
: AARCH64? ( ^u8 -- bool ) {: h:^ :}
   HB-TARGET-LINUX? HB-TARGET-ARM64? and if h 4 + LE:U32@ CPU-ARM64 = exit then
   h 18 + LE:U16@ EM-AARCH64 = ;

: SHOW ( CMD:command n -- CMD:command )
   {: rc:n :}
   s" cross-engine-build: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

\ What to build, `--engine` or a source path, and the path it writes.
: BUILD ( CMD:command str str -- CMD:command n )
   {: w:str o:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --target" CMD:ARG+  TARGET$ CMD:ARG+  w CMD:ARG+
   s" -o" CMD:ARG+  o CMD:ARG+
   s" HABU_OUT" OUT-DIR$ CMD:ENV+  s" TMPDIR" DIR$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: HEAD-READ ( fd -- bool )
   HEAD FD:READ-EXACT MATCH FD:fill
      full OF true ENDOF
      eof OF drop false ENDOF
   ;MATCH ;

: READ-HEAD ( str -- bool )
   FS:OPEN-SIZED {: f:fd size:n found:bool :}
   found 0= if false exit then
   [: f HEAD-READ ;] [: f FD>N close ;] finally ;

: ENGINE-CASE ( CMD:command -- CMD:command )
   s" --engine" EXE$ BUILD {: rc:n :}
   rc 0<> if rc SHOW then
   s" the cross-build exits 0" T-LABEL  rc 0 T=
   rc 0<> if exit then
   s" the engine holds a header's first 20 bytes" T-LABEL
   EXE$ READ-HEAD dup TTRUE 0= if exit then
   HEAD SPAN:$ STR:DATA {: h:^ :}
   s" the engine starts with the target's magic" T-LABEL  h 4 >str MAGIC$ T$=
   s" the engine is for AArch64" T-LABEL  h AARCH64? TTRUE ;

\ A callback's accessor compiles under the target's shadow only in a program:
\ the engine declares no CALLBACK:.
: PROGRAM-SOURCE$ ( -- str )
   S\" require src/lib/ffi-callback.f\nCALLBACK: CMP ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK\n: MAIN ( -- ) ;\n" ;

: PROGRAM-CASE ( CMD:command -- CMD:command )
   SRC$ PROGRAM-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   rc 0<> if rc SHOW then
   s" the callback program's cross-build exits 0" T-LABEL  rc 0 T=
   rc 0<> if exit then
   s" the program holds a header's first 20 bytes" T-LABEL
   PROG$ READ-HEAD dup TTRUE 0= if exit then
   s" the program starts with the target's magic" T-LABEL
   HEAD SPAN:$ STR:DATA 4 >str MAGIC$ T$= ;

\ The same program, binding its callback on line 4.
: BIND-SOURCE$ ( -- str )
   S\" require src/lib/ffi-callback.f\nrequire src/lib/task.f\nCALLBACK: CMP ( ^u8 ^u8 -- i32 ) 0 FALLBACK ;CALLBACK\nCMP TASK:SELF-CONTEXT FFI-CB:ENTRY drop\n: MAIN ( -- ) ;\n" ;

: BIND-CASE ( CMD:command -- CMD:command )
   SRC$ BIND-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" error[E-TARGET-WORD]: a build cannot run target word `MAIN-BASE`"
      STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" callback.f:4:23" STR:CONTAINS? {: placed:bool :}
   classed placed and  rc 0<> and 0= if rc SHOW then
   s" the binding program's cross-build fails" T-LABEL  rc 0<> TTRUE
   s" the rejection is E-TARGET-WORD" T-LABEL  classed TTRUE
   s" the rejection names MAIN-BASE on the binding's line" T-LABEL  placed TTRUE ;

: HEAP-SOURCE$ ( -- str )
   S\" require src/lib/allocator.f\nrequire src/lib/heap.f\nHEAP:ALLOCATOR 16 ALLOC:BYTES drop\ndup 7 swap c!\nHEAP:ALLOCATOR swap 16 4096 ALLOC:RESIZE drop\nHEAP:ALLOCATOR swap ALLOC:FREE\n: MAIN ( -- ) ;\n" ;

: HEAP-CASE ( CMD:command -- CMD:command )
   SRC$ HEAP-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   rc 0<> if rc SHOW then
   s" the heap program's cross-build exits 0" T-LABEL  rc 0 T= ;

\ A program whose top level calls a FUNCTION: word on line 4.
: FFI-SOURCE$ ( -- str )
   S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: GETPID-CALL getpid ( -- i32 ) ;FUNCTION\n0 drop GETPID-CALL drop\n: MAIN ( -- ) ;\n" ;

: FFI-CASE ( CMD:command -- CMD:command )
   SRC$ FFI-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" error[E-TARGET-WORD]: a build cannot run target word `GETPID-CALL`"
      STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" callback.f:4:8" STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ s" = help: call `GETPID-CALL` only inside a definition the target runs"
      STR:CONTAINS? {: helped:bool :}
   classed placed and helped and  rc 0<> and 0= if rc SHOW then
   s" the rejection is E-TARGET-WORD" T-LABEL  classed TTRUE
   s" the rejection names GETPID-CALL on the call's line" T-LABEL  placed TTRUE
   s" the help says to call GETPID-CALL inside a definition" T-LABEL  helped TTRUE
   s" the FFI program's cross-build fails" T-LABEL  rc 0<> TTRUE ;

\ A program whose top level reads FFI:ERRNO after realpath fails on a missing
\ path, and prints it: a read through the build machine's loader with the
\ target's symbol and handle faults for a macOS target.
: ERRNO-SOURCE$ ( -- str )
   S\" require src/lib/ffi-abi.f\n64 SPAN-BUFFER: OUT\n: MISSING ( -- n ) s\\\" /habu-cross-engine-build-missing\\z\" STR:DATA OUT realpath drop FFI:ERRNO ;\ns\" errno \" type MISSING . cr\n: MAIN ( -- ) ;\n" ;

: ERRNO-CASE ( CMD:command -- CMD:command )
   SRC$ ERRNO-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:OUT$ s\" errno 2\n" STR:CONTAINS? {: enoent:bool :}
   rc 0= enoent and 0= if rc SHOW then
   s" the errno program's cross-build exits 0" T-LABEL  rc 0 T=
   s" its top level reads ENOENT" T-LABEL  enoent TTRUE ;

\ A program whose top level removes the test's directory, which holds the
\ program's source: the failure states the cause, not a target word.
: RMDIR-SOURCE$ ( -- str )
   SB-RESET  S\" require src/lib/fs-mutate.f\ns\" " SB-APPEND  DIR$ SB-APPEND
   S\" \" FS:REMOVE-DIR\n: MAIN ( -- ) ;\n" SB-APPEND  SB$ ;

: RMDIR-CASE ( CMD:command -- CMD:command )
   SRC$ RMDIR-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" Directory not empty" STR:CONTAINS? {: stated:bool :}
   rc 0<> stated and 0= if rc SHOW then
   s" the directory program's cross-build fails" T-LABEL  rc 0<> TTRUE
   s" its failure states the directory is not empty" T-LABEL  stated TTRUE ;

\ A program whose top level opens a library on line 2.
: DLOPEN-SOURCE$ ( -- str )
   S\" require src/lib/ffi-abi.f\ns\\\" libc.so.6\\z\" STR:DATA FFI:NOW FFI:DLOPEN drop\n: MAIN ( -- ) ;\n" ;

: DLOPEN-CASE ( CMD:command -- CMD:command )
   SRC$ DLOPEN-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" error[E-TARGET-WORD]: a build cannot run target word `DLOPEN`"
      STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" callback.f:2:35" STR:CONTAINS? {: placed:bool :}
   classed placed and  rc 0<> and 0= if rc SHOW then
   s" the loader program's cross-build fails" T-LABEL  rc 0<> TTRUE
   s" the rejection is E-TARGET-WORD" T-LABEL  classed TTRUE
   s" the rejection names DLOPEN on the call's line" T-LABEL  placed TTRUE ;

\ Builds the source, whose top level runs a target word: rejected as
\ E-TARGET-WORD with the line given, placed at the call's line and column.
: TARGET-WORD-CASE ( CMD:command str str str str -- CMD:command )
   {: label:str src:str line:str place:str :}
   SRC$ src FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ line STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ place STR:CONTAINS? {: placed:bool :}
   classed placed and  rc 0<> and 0= if rc SHOW then
   label T-LABEL
   rc 0<> TTRUE  classed TTRUE  placed TTRUE ;

\ AT_SYMLINK_NOFOLLOW is one system's number: $20 on macOS, $100 on Linux.
: NOFOLLOW-CASE ( CMD:command -- CMD:command )
   s" a top level reading OS-FILE:AT-NOFOLLOW is rejected on its line"
   S\" require src/lib/os-file.f\n0 drop OS-FILE:AT-NOFOLLOW drop\n: MAIN ( -- ) ;\n"
   s" error[E-TARGET-WORD]: a build cannot run target word `AT-NOFOLLOW`"
   s" callback.f:2:8" TARGET-WORD-CASE ;

\ A listing's records are one system's layout.
: LIST-CASE ( CMD:command -- CMD:command )
   s" a top level listing a directory is rejected on its line"
   S\" require src/lib/fs-list.f\n: SEEN ( str -- ) drop ;\n0 drop s\" .\" ' SEEN FS-LIST:EACH\n: MAIN ( -- ) ;\n"
   s" error[E-TARGET-WORD]: a build cannot run target word `GETDIRENTRIES64`"
   s" callback.f:3:21" TARGET-WORD-CASE ;

\ The prefix of the temporary directory the program asks for.
: PROBE$ ( -- str ) s" habu-cross-engine-build-probe" ;

\ Whether the build's temp root holds an entry named with PROBE$.
: PROBE-MADE? ( -- bool )
   DIR$ LISTED LISTED-CAP FS-LIST:NAMES {: len:n :}
   LISTED len >str PROBE$ STR:CONTAINS? ;

: MKTEMP-CASE ( CMD:command -- CMD:command )
   s" a top level making a temporary directory is rejected on its line"
   S\" require src/lib/fs-mutate.f\n0 drop s\" habu-cross-engine-build-probe\" FS:MKTEMP-DIR drop\n: MAIN ( -- ) ;\n"
   s" error[E-TARGET-WORD]: a build cannot run target word `MKTEMP-DIR`"
   s" callback.f:2:42" TARGET-WORD-CASE
   s" the rejected top level made no temporary directory" T-LABEL
   PROBE-MADE? 0= TTRUE ;

\ The tree would be removed at exit, by exit actions that list directories.
: CLEANUP-TREE-CASE ( CMD:command -- CMD:command )
   s" a top level registering a tree to remove at exit is rejected on its line"
   S\" require src/lib/fs-mutate.f\n0 drop s\" /habu-cross-engine-build-missing\" FS:CLEANUP-TREE+\n: MAIN ( -- ) ;\n"
   s" error[E-TARGET-WORD]: a build cannot run target word `CLEANUP-TREE+`"
   s" callback.f:2:45" TARGET-WORD-CASE ;

\ A program that writes a file and prints its size, its top level running only
\ host words.
: WRITE-CASE ( CMD:command -- CMD:command )
   SRC$ S\" require src/lib/fs.f\ns\" " FS:WRITE-ALL
   SRC$ WRITTEN$ FS:APPEND-FILE
   SRC$ S\" \" s\" hello\" FS:WRITE-ALL\ns\" size \" type s\" " FS:APPEND-FILE
   SRC$ WRITTEN$ FS:APPEND-FILE
   SRC$ S\" \" FS:FILE-SIZE . cr\n: MAIN ( -- ) ;\n" FS:APPEND-FILE
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:OUT$ s\" size 5\n" STR:CONTAINS? {: sized:bool :}
   rc 0= sized and 0= if rc SHOW then
   s" the writing program's cross-build exits 0" T-LABEL  rc 0 T=
   s" its top level reads the size it wrote" T-LABEL  sized TTRUE ;

\ A program whose top level adds an exit action that calls a FUNCTION: word:
\ the action runs as the file's part ends, when no token of the file names it.
: EXIT-SOURCE$ ( -- str )
   S\" require src/lib/ffi-abi.f\nrequire src/lib/at-exit.f\nPROCESS-SYMBOLS\nFUNCTION: GETPID-CALL getpid ( -- i32 ) ;FUNCTION\n: BYE ( -- ) GETPID-CALL drop ;\n' BYE AT-EXIT:ADD\n: MAIN ( -- ) ;\n" ;

: EXIT-CASE ( CMD:command -- CMD:command )
   SRC$ EXIT-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" error[" STR:COUNT-SUB {: records:n :}
   CMD:ERR$ s\" callback.f\n  | raised by an exit action this file's top level registered"
      STR:CONTAINS? {: placed:bool :}
   records 1 =  placed and  rc 0<> and 0= if rc SHOW then
   s" the exit action's cross-build fails" T-LABEL  rc 0<> TTRUE
   s" the exit action's rejection is stated once" T-LABEL  records 1 T=
   s" it is placed at the program's file, raised by an exit action" T-LABEL  placed TTRUE ;

\ The same exit action, its top level then throwing -99: the file's own words
\ have no record when the action runs.
: UNDONE-SOURCE$ ( -- str )
   S\" require src/lib/ffi-abi.f\nrequire src/lib/at-exit.f\nPROCESS-SYMBOLS\nFUNCTION: GETPID-CALL getpid ( -- i32 ) ;FUNCTION\n: BYE ( -- ) GETPID-CALL drop ;\n' BYE AT-EXIT:ADD\n: FAIL ( -- ) -99 throw ; FAIL\n: MAIN ( -- ) ;\n" ;

: UNDONE-CASE ( CMD:command -- CMD:command )
   SRC$ UNDONE-SOURCE$ FS:WRITE-ALL
   SRC$ PROG$ BUILD {: rc:n :}
   CMD:ERR$ s" error[" STR:COUNT-SUB {: records:n :}
   CMD:ERR$ s" error[E-TARGET-WORD]: a build cannot run the code at " STR:CONTAINS? {: named:bool :}
   CMD:ERR$ s\" callback.f\n  | raised by an exit action this file's top level registered"
      STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ s\" registered\n\nerror[E-THROW]: nothing caught a throw of code -99"
      STR:CONTAINS? {: thrown:bool :}
   records 2 =  named and  placed and  thrown and  rc 0<> and 0= if rc SHOW then
   s" the undone exit action's cross-build fails" T-LABEL  rc 0<> TTRUE
   s" it states two records, the action's and the throw's" T-LABEL  records 2 T=
   s" the action's rejection names its code by address" T-LABEL  named TTRUE
   s" it is placed at the program's file, raised by an exit action" T-LABEL  placed TTRUE
   s" the top level's throw is stated after it" T-LABEL  thrown TTRUE ;

: CHECKS ( -- )
   [: ENGINE-CASE PROGRAM-CASE BIND-CASE HEAP-CASE FFI-CASE ERRNO-CASE RMDIR-CASE
      DLOPEN-CASE NOFOLLOW-CASE LIST-CASE MKTEMP-CASE CLEANUP-TREE-CASE WRITE-CASE
      EXIT-CASE UNDONE-CASE ;]
   CMD:WITH-COMMAND ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

public

: RUN ( -- )
   T-RESET
   s" habu-cross-engine-build" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" out" OUT-DIR FS:JOIN-PATH OUT-DIR-U !
   DIR$ s" hb" EXE FS:JOIN-PATH EXE-U !
   DIR$ s" callback.f" SRC FS:JOIN-PATH SRC-U !
   DIR$ s" callback" PROG FS:JOIN-PATH PROG-U !
   DIR$ s" written" WRITTEN FS:JOIN-PATH WRITTEN-U !
   ['] CHECKS ['] REMOVE finally
   T-REPORT ;

;package

CROSS-ENGINE-BUILD-TEST:RUN
