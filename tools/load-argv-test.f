\ load-argv-test.f - the `bin/hb --load` argv loader contract: each path becomes
\ `s" <path>" required`, so src/core/include.f decides and a path the engine
\ already carries loads once. Every case starts the real bin/hb: the contract
\ exists only at the process entry point.
\ Run: bin/hb --load src/lib/fs.f src/lib/fs-mutate.f src/lib/process.f \
\   src/lib/process-argv.f tools/load-argv-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/adt/result.f
require src/lib/time.f

package LOAD-ARGV-TEST

$4000 constant LA-CAP

\ A path the boot prefix already carries, and one it does not. Both are read
\ from the engine's own behaviour by the first two cases below rather than
\ asserted here, so this file does not have to track the prefix table.
: LA-SEEDED$ ( -- str )   s" src/lib/error.f" ;

create LA-ROOT   PATH-CAP allot
create LA-PROBE  PATH-CAP allot
create LA-THROW  PATH-CAP allot
create LA-DECOY  PATH-CAP allot
create LA-MISS   PATH-CAP allot
create LA-DANGLING PATH-CAP allot
create LA-DANGLING-LINK PATH-CAP allot
create LA-OUT    LA-CAP allot
create LA-ERR    LA-CAP allot

variable LA-ROOT-U
variable LA-PROBE-U
variable LA-THROW-U
variable LA-DECOY-U
variable LA-MISS-U
variable LA-DANGLING-U
variable LA-DANGLING-LINK-U

: LA-ROOT$ ( -- str )    LA-ROOT LA-ROOT-U @ >str ;
: LA-PROBE$ ( -- str )   LA-PROBE LA-PROBE-U @ >str ;
: LA-THROW$ ( -- str )   LA-THROW LA-THROW-U @ >str ;
: LA-DECOY$ ( -- str )   LA-DECOY LA-DECOY-U @ >str ;
: LA-MISS$ ( -- str )    LA-MISS LA-MISS-U @ >str ;
: LA-DANGLING$ ( -- str ) LA-DANGLING LA-DANGLING-U @ >str ;
: LA-DANGLING-LINK$ ( -- str ) LA-DANGLING-LINK LA-DANGLING-LINK-U @ >str ;

\ The probe both proves the run reached user source AND proves the seeded
\ module is usable, so a case cannot pass by loading nothing at all.
: LA-PROBE-SRC$ ( -- str )
   s\" E-A-FIRST . cr\ns\" load-argv: reached\" type cr\n" ;

: LA-THROW-SRC$ ( -- str )
   s\" : LA-T ( -- ) 7141 throw ;\nLA-T\n" ;

\ Adversarial fixture: a file that merely MENTIONS a seeded path, in a comment
\ and in a string, and defines a word of its own. A loader that matched on text
\ rather than on the registry key would skip it; it must load.
: LA-DECOY-SRC$ ( -- str )
   s\" \\ mentions src/lib/error.f in a comment\n: LA-D ( -- str ) s\" src/lib/error.f\" ;\ns\" load-argv: decoy loaded\" type cr\n" ;

: LA-SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-load-argv" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA LA-ROOT dir STR:LEN BYTE-COPY
   dir STR:LEN LA-ROOT-U !

   LA-ROOT$ FS:CLEANUP-TREE+
   LA-ROOT$ s" probe.f"   LA-PROBE FS:JOIN-PATH LA-PROBE-U !
   LA-ROOT$ s" thrower.f" LA-THROW FS:JOIN-PATH LA-THROW-U !
   LA-ROOT$ s" decoy.f"   LA-DECOY FS:JOIN-PATH LA-DECOY-U !
   LA-ROOT$ s" missing.f" LA-MISS  FS:JOIN-PATH LA-MISS-U !
   LA-ROOT$ s" src/lib/string.f" LA-DANGLING FS:JOIN-PATH LA-DANGLING-U !
   LA-ROOT$ s" src" LA-DANGLING-LINK FS:JOIN-PATH LA-DANGLING-LINK-U !
   LA-DANGLING-LINK$ FS:MAKE-DIR
   LA-ROOT$ s" src/lib" LA-DANGLING-LINK FS:JOIN-PATH LA-DANGLING-LINK-U !
   s" missing-lib" LA-DANGLING-LINK$ FS:MAKE-SYMLINK
   LA-PROBE$ LA-PROBE-SRC$ FS:WRITE-ALL
   LA-THROW$ LA-THROW-SRC$ FS:WRITE-ALL
   LA-DECOY$ LA-DECOY-SRC$ FS:WRITE-ALL ;

: LA-ARGV0 ( -- )
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+ ;

: LA-ARG ( str -- )   PROC-ARGV+ ;

: LA-RUN ( -- n n n )                              \ -> outu erru rc
   s" bin/hb" LA-OUT LA-CAP >LEN LA-ERR LA-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

: LA-OUT$ ( n -- str ) {: u:n :}   LA-OUT u >str ;
: LA-ERR$ ( n -- str ) {: u:n :}   LA-ERR u >str ;

\ ---- cases -----------------------------------------------------------------

\ A path the boot prefix already loaded may still be named on the command line.
: LA-SEEDED-PATH-OK ( -- )
   LA-ARGV0  LA-SEEDED$ LA-ARG  LA-PROBE$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" --load of a boot-prefix path exits 0" T-LABEL
   rc 0 T=
   s" --load of a boot-prefix path reaches user source" T-LABEL
   outu LA-OUT$ s" load-argv: reached" STR:CONTAINS? TTRUE
   s" --load of a boot-prefix path says nothing on stderr" T-LABEL
   erru 0 T= ;

\ The registry is keyed on the path, so a repeat on one command line collapses too.
: LA-REPEATED-PATH-OK ( -- )
   LA-ARGV0  LA-SEEDED$ LA-ARG  LA-SEEDED$ LA-ARG  LA-PROBE$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" a path repeated on one --load line is loaded once" T-LABEL
   rc 0 T=
   outu LA-OUT$ s" load-argv: reached" STR:CONTAINS? TTRUE ;

\ ...and the loader did not simply become a no-op: a path the prefix does NOT
\ carry still loads, even though its text names a seeded path in a comment and
\ in a string. Text matching would skip it; the registry key does not.
: LA-UNSEEDED-PATH-LOADS ( -- )
   LA-ARGV0  LA-DECOY$ LA-ARG  LA-PROBE$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" an unseeded --load file still loads" T-LABEL
   rc 0 T=
   outu LA-OUT$ s" load-argv: decoy loaded" STR:CONTAINS? TTRUE
   outu LA-OUT$ s" load-argv: reached" STR:CONTAINS? TTRUE ;

\ A mistyped command line names the path it could not open.
: LA-MISSING-PATH-NAMED ( -- )
   LA-ARGV0  LA-MISS$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" a missing --load file exits 70" T-LABEL
   rc 70 T=
   s" a missing --load file is named on stderr" T-LABEL
   erru LA-ERR$ LA-MISS$ STR:CONTAINS? TTRUE
   erru LA-ERR$ s" cannot open" STR:CONTAINS? TTRUE ;

\ Every listed path resolves before any file runs: the probe listed first
\ prints nothing when a later one is missing.
: LA-MISSING-RUNS-NOTHING ( -- )
   LA-ARGV0  LA-PROBE$ LA-ARG  LA-MISS$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" a missing later --load file exits 70" T-LABEL
   rc 70 T=
   s" a missing later --load file runs no listed file" T-LABEL
   outu LA-OUT$ s" load-argv: reached" STR:CONTAINS? TFALSE
   s" a missing later --load file is named on stderr" T-LABEL
   erru LA-ERR$ LA-MISS$ STR:CONTAINS? TTRUE
   s" a missing --load file not spelled as a flag gets no `--` hint" T-LABEL
   erru LA-ERR$ s" after `--`" STR:CONTAINS? TFALSE ;

\ A flag meant for the program, given before `--`, is a missing file whose
\ help says where the program's arguments go.
: LA-FLAG-NAMED-SOURCE ( -- )
   LA-ARGV0  LA-PROBE$ LA-ARG  s" --print-prefix" LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" a flag before `--` exits 70" T-LABEL
   rc 70 T=
   s" a flag before `--` runs no listed file" T-LABEL
   outu LA-OUT$ s" load-argv: reached" STR:CONTAINS? TFALSE
   s" a flag before `--` is helped to go after it" T-LABEL
   erru LA-ERR$
   s" to pass `--print-prefix` to the program, give it after `--`"
   STR:CONTAINS? TTRUE ;

\ A path below a dangling directory symlink is rejected naming the exact requested
\ path, not while canonicalizing the invocation root.
: LA-DANGLING-PATH-NAMED ( -- )
   LA-ARGV0  LA-DANGLING$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" a --load path below a dangling symlink exits 70" T-LABEL
   rc 70 T=
   s" a dangling-symlink --load path is named on stderr" T-LABEL
   erru LA-ERR$ LA-DANGLING$ STR:CONTAINS? TTRUE
   s" a dangling-symlink --load path keeps the open diagnostic" T-LABEL
   erru LA-ERR$ s" cannot open" STR:CONTAINS? TTRUE ;

\ Nesting each argv file in its own evaluate keeps an uncaught throw's record
\ and status.
: LA-THROW-SHAPE ( -- )
   LA-ARGV0  LA-THROW$ LA-ARG
   LA-RUN {: outu:n erru:n rc:n :}
   s" an uncaught throw in a --load file exits 85" T-LABEL
   rc EXIT-STATUS:UNCAUGHT T=
   s" an uncaught throw in a --load file names its code" T-LABEL
   erru LA-ERR$ 7141 TEST-EVAL:THROWN-HEAD$ STR:CONTAINS? TTRUE ;

public

: LOAD-ARGV-TEST-MAIN ( -- )
   T-RESET
   LA-SETUP
   LA-SEEDED-PATH-OK
   LA-REPEATED-PATH-OK
   LA-UNSEEDED-PATH-LOADS
   LA-MISSING-PATH-NAMED
   LA-MISSING-RUNS-NOTHING
   LA-FLAG-NAMED-SOURCE
   LA-DANGLING-PATH-NAMED
   LA-THROW-SHAPE
   FS:CLEANUP-RUN
   T-REPORT
   s" load-argv-test: ok" type cr ;

;package

LOAD-ARGV-TEST:LOAD-ARGV-TEST-MAIN
