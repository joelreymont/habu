\ ffi-abi-test.f - target-independent FFI ABI and marshalling tests.
\ Run: bin/hb --load src/lib/ffi-abi-test.f

require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/ffi-abi.f
require test/decl-diag-capture.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/test/ending.f
require src/lib/time.f

package FFI-ABI-TEST
private

create FFI-T-OUT 1 cells allot

\ A part whose own `and` and `drop` spell the engine words a declared word
\ runs after a u32 result and after none: the declared words never call them.
package SHADOW
variable SEEN
: and ( n n -- n ) + ;
: drop ( n -- ) SEEN ! ;
\ A C long is 32 bits on Windows.
HB-TARGET-WINDOWS? [if]
LIBRARY ucrtbase.dll
FUNCTION: LOW labs ( i32 -- u32 ) ;FUNCTION
FUNCTION: GONE labs ( i32 -- ) ;FUNCTION
[then]
HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: LOW labs ( n -- u32 ) ;FUNCTION
FUNCTION: GONE labs ( n -- ) ;FUNCTION
[then]
public
: GO ( -- n ) -6 GONE SEEN @ -5 LOW + ;
;package

: FFI-T-SHADOW ( -- )
   s" a declared word calls no word of its package" T-LABEL
   SHADOW:GO 5 T= ;

\ C writes through a staged cell: strtol stores its end pointer in argument 1,
\ an eight-byte output.
HB-TARGET-WINDOWS? [if]
LIBRARY ucrtbase.dll
FUNCTION: FFI-T-STRTOL strtol ( ^u8 ^u8 i32 -- i32 ) ;FUNCTION
FUNCTION: FFI-T-LABS labs ( i32 -- i32 ) ;FUNCTION
[then]
HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: FFI-T-STRTOL strtol ( ^u8 ^u8 n -- n ) ;FUNCTION
FUNCTION: FFI-T-LABS labs ( n -- n ) ;FUNCTION
[then]

: FFI-T-OUT-PARAM ( -- )
   s\" 42x\z" STR:DATA {: num:^ :}
   0 FFI-T-OUT !
   num FFI-T-OUT BYTE-VIEW 10 FFI-T-STRTOL 42 T=
   FFI-T-OUT @ num FFI:>CELL 2 + T= ;

\ The table these declarations grow lies in the storage the thrown text keeps.
: FFI-T-THROWN-TEXT$ ( -- str )
   s" include test/fixtures/ffi-grow.f  1 throw" ;

: FFI-T-AFTER-TEXT$ ( -- str )
   HB-TARGET-WINDOWS? if
      s\" LIBRARY ucrtbase.dll FUNCTION: FFI-T-LLABS llabs ( n -- n ) ;FUNCTION  -7 FFI-T-LLABS"
      exit
   then
   s\" FUNCTION: FFI-T-LLABS llabs ( n -- n ) ;FUNCTION  -7 FFI-T-LLABS" ;

: FFI-T-FILL ( n -- ) 0 ?do 777 , loop ;

\ Calls through functions declared before and after a declaration in a text that
\ throws.
: FFI-T-THROWN ( -- )
   -5 FFI-T-LABS 5 T=
   FFI-T-THROWN-TEXT$ TEST-EVAL:RC 1 T=
   4000 FFI-T-FILL
   -6 FFI-T-LABS 6 T=
   FFI-T-AFTER-TEXT$ TEST-EVAL:N 7 T=
   -8 FFI-T-LABS 8 T= ;

\ A declaration's syntax error prints a record naming the token it read last.
: FFI-T-NO-DASHES$ ( -- str )
   s" FUNCTION: FFI-T-NO-DASHES labs ( n n ) ;FUNCTION" ;

: FFI-T-NO-DASHES ( -- )
   s" an effect without '--' prints its record" T-LABEL
   DECL-DIAG:PROSE
   FFI-T-NO-DASHES$ TEST-EVAL:RC 70 T=
   s" error[E-FFI-SYNTAX]: expected '--' before ')'"
   DECL-DIAG:HAS? TTRUE
   s" = help: write the effect as ( inputs -- output )"
   DECL-DIAG:HAS? TTRUE
   DECL-DIAG:OFF ;

: FFI-T-NO-PATH ( -- )
   s" LIBRARY with no path prints its record" T-LABEL
   DECL-DIAG:PROSE
   s" LIBRARY" TEST-EVAL:RC 70 T=
   s" error[E-FFI-SYNTAX]: the library path is empty"
   DECL-DIAG:HAS? TTRUE
   s" = help: write the library's path or file name after LIBRARY"
   DECL-DIAG:HAS? TTRUE
   DECL-DIAG:OFF ;

\ A $ORIGIN/ path whose file is not a bare name prints its record.
: FFI-T-NOT-BARE ( str str -- ) {: src:str head:str :}
   DECL-DIAG:PROSE
   src TEST-EVAL:RC 70 T=
   head DECL-DIAG:HAS? TTRUE
   s" = help: write $ORIGIN/ then the file's name alone, with no directory"
   DECL-DIAG:HAS? TTRUE
   DECL-DIAG:OFF ;

: FFI-T-ORIGIN-BARE ( -- )
   s" LIBRARY $ORIGIN/ with no file prints its record" T-LABEL
   s" LIBRARY $ORIGIN/"
   s" error[E-FFI-SYNTAX]: library '$ORIGIN/': the file after $ORIGIN/ must be a bare name in the program's directory"
   FFI-T-NOT-BARE
   s" LIBRARY $ORIGIN/ with a directory prints its record" T-LABEL
   s" LIBRARY $ORIGIN/a/b"
   s" error[E-FFI-SYNTAX]: library '$ORIGIN/a/b': the file after $ORIGIN/ must be a bare name in the program's directory"
   FFI-T-NOT-BARE
   s" LIBRARY $ORIGIN/ with a backslash prints its record" T-LABEL
   s" LIBRARY $ORIGIN/a\b"
   s" error[E-FFI-SYNTAX]: library '$ORIGIN/a\b': the file after $ORIGIN/ must be a bare name in the program's directory"
   FFI-T-NOT-BARE ;

\ A library name spelled in another target's convention.
: FFI-T-FOREIGN$ ( -- str )
   HB-TARGET-MACOS? if s" LIBRARY libx.so.5" exit then
   s" LIBRARY libx.5.dylib" ;

: FFI-T-FOREIGN-HEAD$ ( -- str )
   HB-TARGET-MACOS? if
      s" error[E-FFI-LIBRARY]: library 'libx.so.5' is spelled for Linux"
      exit
   then
   s" error[E-FFI-LIBRARY]: library 'libx.5.dylib' is spelled for macOS" ;

: FFI-T-FOREIGN-HELP$ ( -- str )
   HB-TARGET-MACOS? if
      s" = help: name it with VERSIONED-LIBRARY, which spells it for macos" exit
   then
   HB-TARGET-WINDOWS? if
      s" = help: name it with VERSIONED-LIBRARY, which spells it for windows, or by the DLL's file name"
      exit
   then
   s" = help: name it with VERSIONED-LIBRARY, which spells it for linux" ;

: FFI-T-FOREIGN ( -- )
   s" LIBRARY with a name spelled for another target prints its record" T-LABEL
   DECL-DIAG:PROSE
   FFI-T-FOREIGN$ TEST-EVAL:RC 70 T=
   FFI-T-FOREIGN-HEAD$ DECL-DIAG:HAS? TTRUE
   FFI-T-FOREIGN-HELP$ DECL-DIAG:HAS? TTRUE
   DECL-DIAG:OFF ;

\ A build for the other OS reads hb's loader frames with that target's PATH-CAP;
\ a declaration's rejection still names the program's line.
4096 constant FFI-T-CAP
create FFI-T-DIR PATH-CAP allot
variable FFI-T-DIR-U
create FFI-T-SRC PATH-CAP allot
create FFI-T-BIN PATH-CAP allot
create FFI-T-COUT FFI-T-CAP allot
create FFI-T-CERR FFI-T-CAP allot
create FFI-T-NONE 1 allot

: FFI-T-CROSS-SRC$ ( -- str )
   S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: BAD-CALL getpid ( fd -- n )\n;FUNCTION\n" ;

: FFI-T-OTHER-TARGET$ ( -- str )
   HB-TARGET-MACOS? if s" linux-aarch64" exit then
   s" macos-aarch64" ;

: FFI-T-CROSS ( -- )
   s" a build for the other OS places a declaration's rejection at the program's line" T-LABEL
   FS:CLEANUP-RESET
   s" habu-ffi-cross" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA FFI-T-DIR made STR:LEN BYTE-COPY  made STR:LEN FFI-T-DIR-U !
   FFI-T-DIR FFI-T-DIR-U @ >str {: dir:str :}
   dir FS:CLEANUP-TREE+
   FFI-T-SRC dir s" bad.f" FFI-T-SRC FS:JOIN-PATH >str {: src:str :}
   FFI-T-BIN dir s" bad" FFI-T-BIN FS:JOIN-PATH >str {: bin:str :}
   src FFI-T-CROSS-SRC$ FS:WRITE-ALL
   \ The build makes its directory under TMPDIR, which a Windows child with
   \ no environment lacks.
   PROC-ARGV-ENV-RESET  PROC-ENV-INHERIT-MISSING
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+  s" --" PROC-ARGV+
   s" --target" PROC-ARGV+  FFI-T-OTHER-TARGET$ PROC-ARGV+
   src PROC-ARGV+  s" -o" PROC-ARGV+  bin PROC-ARGV+
   ENGINE-CANDIDATE:PATH$  FFI-T-NONE 0 >str
   FFI-T-COUT FFI-T-CAP >LEN  FFI-T-CERR FFI-T-CAP >LEN  TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   FFI-T-CERR erru LEN>N >str {: err:str :}
   src FFI-T-COUT outu LEN>N >str err oc 70 T-ENDING-EXITED=
   SB-RESET  s"  --> " SB-APPEND  src SB-APPEND  s" :3:29" SB-APPEND
   err SB$ STR:CONTAINS? TTRUE
   err s" 3 | FUNCTION: BAD-CALL getpid ( fd -- n )" STR:CONTAINS? TTRUE
   FS:CLEANUP-RUN ;

\ A LIBRARY $ORIGIN/ library: hb-build places the bundle's file, read through
\ its links, beside the program, which opens it from there and calls it; a
\ bundle without the file fails the build naming the file's path, and the
\ placed file deleted, the call is E-FFI-DLOPEN naming the expanded path. With
\ no bundle the build takes the files beside its engine. The bundle's file
\ links to the libz.so.1 the dynamic loader opens on this host.
HB-TARGET-LINUX? [if]
VERSIONED-LIBRARY z 1
FUNCTION: FFI-T-ZVER zlibVersion ( -- ^u8 ) ;FUNCTION

\ dladdr's Dl_info: four pointers, the first the file that holds the address.
4 TYPED-BUFFER FFI-T-INFO nullable<u8>
PROCESS-SYMBOLS
FUNCTION: FFI-T-DLADDR dladdr ( n ^u8 -- i32 ) ;FUNCTION

create FFI-T-PLACED PATH-CAP allot
create FFI-T-BUNDLE PATH-CAP allot
create FFI-T-TDIR PATH-CAP allot
create FFI-T-LINK PATH-CAP allot
create FFI-T-OWN PATH-CAP allot
create FFI-T-TEXTS PATH-CAP allot
create FFI-T-TEXT PATH-CAP allot

: FFI-T-PLATFORM$ ( -- str )
   HB-TARGET-ARM64? if s" linux-aarch64" exit then
   s" linux-x86-64" ;

\ The file the dynamic loader opens for libz.so.1, as dladdr names the one
\ holding its zlibVersion; empty when the loader finds none.
: FFI-T-ZLIB$ ( -- str )
   s\" libz.so.1\z" STR:DATA FFI:NOW FFI:DLOPEN {: lib:n :}
   lib 0= if s" " exit then
   lib s\" zlibVersion\z" STR:DATA FFI:DLSYM
   0 FFI-T-INFO BYTE-VIEW FFI-T-DLADDR 0= if s" " exit then
   0 FFI-T-INFO @ MATCH nullable
      none OF s" " ENDOF
      some OF dup ZLEN >str ENDOF
   ;MATCH ;

: FFI-T-D$ ( -- str ) FFI-T-DIR FFI-T-DIR-U @ >str ;

: FFI-T-JOIN$ ( str str ^u8 -- str ) {: dir:str name:str buf:^ :}
   buf dir name buf FS:JOIN-PATH >str ;

: FFI-T-OSRC$ ( -- str ) FFI-T-D$ s" z.f" FFI-T-SRC FFI-T-JOIN$ ;
: FFI-T-OBIN$ ( -- str ) FFI-T-D$ s" out/z" FFI-T-BIN FFI-T-JOIN$ ;
: FFI-T-PLACED$ ( -- str ) FFI-T-D$ s" out/libz.so.1" FFI-T-PLACED FFI-T-JOIN$ ;
: FFI-T-BUNDLE$ ( -- str ) FFI-T-D$ s" bundle" FFI-T-BUNDLE FFI-T-JOIN$ ;
: FFI-T-TDIR$ ( -- str ) FFI-T-BUNDLE$ FFI-T-PLATFORM$ FFI-T-TDIR FFI-T-JOIN$ ;
: FFI-T-LINK$ ( -- str ) FFI-T-TDIR$ s" libz.so.1" FFI-T-LINK FFI-T-JOIN$ ;

: FFI-T-ORIGIN-SRC$ ( -- str )
   S\" require src/lib/ffi-abi.f\nLIBRARY $ORIGIN/libz.so.1\nFUNCTION: Z-VERSION zlibVersion ( -- ^u8 ) ;FUNCTION\n: MAIN ( -- ) Z-VERSION dup ZLEN >str type ;\n" ;

: FFI-T-SPAWN ( str -- len len PROCESS:ending ) {: exe:str :}
   exe FFI-T-NONE 0 >str
   FFI-T-COUT FFI-T-CAP >LEN  FFI-T-CERR FFI-T-CAP >LEN  TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME ;

\ hb-build's command line, for the options and the program to follow.
: FFI-T-BUILD-ARGS ( -- )
   PROC-ARGV-ENV-RESET  PROC-ENV-INHERIT-MISSING
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+  s" --" PROC-ARGV+ ;

: FFI-T-PROGRAM+ ( -- )
   FFI-T-OSRC$ PROC-ARGV+  s" -o" PROC-ARGV+  FFI-T-OBIN$ PROC-ARGV+ ;

\ hb-build of the program with the bundle.
: FFI-T-ORIGIN-BUILD ( str -- len len PROCESS:ending ) {: bundle:str :}
   FFI-T-BUILD-ARGS
   s" --bundle" PROC-ARGV+  bundle PROC-ARGV+
   FFI-T-PROGRAM+
   ENGINE-CANDIDATE:PATH$ FFI-T-SPAWN ;

: FFI-T-ORIGIN-RUN ( -- len len PROCESS:ending )
   PROC-ARGV-ENV-RESET  PROC-ENV-INHERIT-MISSING
   FFI-T-OBIN$ FFI-T-SPAWN ;

\ The run's stdout and stderr, checked to end with rc.
: FFI-T-ENDED ( len len PROCESS:ending n -- str str ) {: outu:len erru:len oc want:n :}
   FFI-T-COUT outu LEN>N >str {: out:str :}
   FFI-T-CERR erru LEN>N >str {: err:str :}
   FFI-T-OSRC$ out err oc want T-ENDING-EXITED=
   out err ;

\ Its own build: the bundle's check runs before -o is written.
: FFI-T-ORIGIN-MISSING ( -- )
   s" a bundle without the file fails the build, naming the file's path" T-LABEL
   FFI-T-D$ FFI-T-ORIGIN-BUILD 66 FFI-T-ENDED nip {: err:str :}
   SB-RESET  s" hb-build: no bundle file " SB-APPEND  FFI-T-D$ SB-APPEND
   s" /" SB-APPEND  FFI-T-PLATFORM$ SB-APPEND  s" /libz.so.1" SB-APPEND
   err SB$ STR:CONTAINS? TTRUE
   FFI-T-OBIN$ FS:FILE? TFALSE ;

: FFI-T-ORIGIN-PLACED ( -- )
   s" hb-build places the bundle's file beside the program, links read through" T-LABEL
   FFI-T-BUNDLE$ FFI-T-ORIGIN-BUILD 0 FFI-T-ENDED 2drop
   FFI-T-PLACED$ FS:FILE? TTRUE
   FFI-T-PLACED$ FS:SYMLINK? TFALSE
   s" the program opens the placed file and calls it" T-LABEL
   FFI-T-ORIGIN-RUN 0 FFI-T-ENDED drop {: out:str :}
   out FFI-T-ZVER dup ZLEN >str STR:= TTRUE ;

\ E-FFI-DLOPEN's status.
: FFI-T-ORIGIN-GONE ( -- )
   s" the placed file deleted, the call names its expanded path" T-LABEL
   FFI-T-PLACED$ FS:REMOVE-FILE
   FFI-T-ORIGIN-RUN 85 FFI-T-ENDED nip {: err:str :}
   SB-RESET  s" error[E-FFI-DLOPEN]: cannot open library '" SB-APPEND
   FFI-T-PLACED$ SB-APPEND  s" '" SB-APPEND
   err SB$ STR:CONTAINS? TTRUE ;

\ A tree's bin/ carried to an account with no bundle: the engine, the library,
\ and LICENSES/ with a text of this target's and one of another's, recorded.
: FFI-T-OWN$ ( str -- str ) {: name:str :}
   FFI-T-D$ s" own" FFI-T-OWN FFI-T-JOIN$ name FFI-T-OWN FFI-T-JOIN$ ;

: FFI-T-TEXT+ ( str str -- ) {: name:str text:str :}
   s" LICENSES" FFI-T-OWN$ name FFI-T-TEXT FFI-T-JOIN$ text FS:WRITE-ALL ;

: FFI-T-OWN-TREE ( str -- ) {: zlib:str :}
   s" LICENSES" FFI-T-OWN$ FS:MAKE-DIRS
   s" hb" FFI-T-OWN$ {: hb:str :}
   ENGINE-CANDIDATE:PATH$ hb FS:COPY-FILE-STREAM  hb FS:CHMOD-X
   zlib s" libz.so.1" FFI-T-OWN$ FS:MAKE-SYMLINK
   s" z-LICENSE" s" zlib's licence" FFI-T-TEXT+
   s" win-LICENSE" s" another target's licence" FFI-T-TEXT+
   SB-RESET  FFI-T-PLATFORM$ SB-APPEND
   S\"  z-LICENSE\nwindows-x86-64 win-LICENSE\n" SB-APPEND
   s" .habu-bundle" SB$ FFI-T-TEXT+ ;

\ hb-build of the program by that engine, HOME naming no bundle.
: FFI-T-OWN-BUILD ( -- len len PROCESS:ending )
   FFI-T-BUILD-ARGS  FFI-T-PROGRAM+
   s" HOME" FFI-T-TDIR$ PROC-ENV-SET
   s" hb" FFI-T-OWN$ FFI-T-SPAWN ;

: FFI-T-PLACED-TEXT? ( str -- bool ) {: name:str :}
   FFI-T-D$ s" out/LICENSES" FFI-T-TEXTS FFI-T-JOIN$
   name FFI-T-TEXT FFI-T-JOIN$ FS:FILE? ;

: FFI-T-ORIGIN-OWN ( str -- )
   s" with no bundle, hb-build places the library beside its engine" T-LABEL
   FFI-T-OWN-TREE
   FFI-T-OWN-BUILD 0 FFI-T-ENDED 2drop
   FFI-T-PLACED$ FS:FILE? TTRUE
   s" it places the texts the engine's record names for the target" T-LABEL
   s" z-LICENSE" FFI-T-PLACED-TEXT? TTRUE
   s" win-LICENSE" FFI-T-PLACED-TEXT? TFALSE ;

: FFI-T-ORIGIN-IN ( str -- ) {: zlib:str :}
   FS:CLEANUP-RESET
   s" habu-ffi-origin" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA FFI-T-DIR made STR:LEN BYTE-COPY  made STR:LEN FFI-T-DIR-U !
   FFI-T-D$ FS:CLEANUP-TREE+
   FFI-T-OSRC$ FFI-T-ORIGIN-SRC$ FS:WRITE-ALL
   FFI-T-D$ s" out" FFI-T-BIN FFI-T-JOIN$ FS:MAKE-DIR
   FFI-T-TDIR$ FS:MAKE-DIRS
   zlib FFI-T-LINK$ FS:MAKE-SYMLINK
   FFI-T-ORIGIN-MISSING
   FFI-T-ORIGIN-PLACED
   FFI-T-ORIGIN-GONE
   zlib FFI-T-ORIGIN-OWN
   FS:CLEANUP-RUN ;

: FFI-T-ORIGIN ( -- )
   s" the dynamic loader opens libz.so.1 and finds its zlibVersion" T-LABEL
   FFI-T-ZLIB$ {: zlib:str :}
   zlib STR:LEN 0 > dup TTRUE
   if zlib FFI-T-ORIGIN-IN then ;
[then]

HB-TARGET-LINUX? 0= [if]
\ macOS keeps libz in the dyld cache, no file a bundle can hold; Windows'
\ case is src/lib/ffi-origin-win-test.f, a program run by hand.
: FFI-T-ORIGIN ( -- ) ;
[then]

\ src/lib/ffi-test.f calls C functions that write the sret x8 and stack-slot
\ outputs, and names the shapes no C function witnesses.

: FFI-ABI-RUN ( -- )
   T-RESET
   FFI-T-OUT-PARAM
   FFI-T-THROWN
   FFI-T-SHADOW
   FFI-T-NO-DASHES
   FFI-T-NO-PATH
   FFI-T-ORIGIN-BARE
   FFI-T-FOREIGN
   FFI-T-CROSS
   FFI-T-ORIGIN
   T-REPORT ;

FFI-ABI-RUN

;package
