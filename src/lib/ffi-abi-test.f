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

\ src/lib/ffi-test.f calls C functions that write the sret x8 and stack-slot
\ outputs, and names the shapes no C function witnesses.

: FFI-ABI-RUN ( -- )
   T-RESET
   FFI-T-OUT-PARAM
   FFI-T-THROWN
   FFI-T-SHADOW
   FFI-T-NO-DASHES
   FFI-T-NO-PATH
   FFI-T-FOREIGN
   FFI-T-CROSS
   T-REPORT ;

FFI-ABI-RUN

;package
