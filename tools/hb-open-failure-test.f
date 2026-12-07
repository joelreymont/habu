\ hb-open-failure-test.f - from a directory that is not a checkout, the seeded
\ product boots silently and opens no prefix source. tools/load-argv-test.f owns
\ --load.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/memory.f \
\   src/lib/fs.f src/lib/fs-mutate.f src/lib/process.f src/lib/process-argv.f \
\   src/lib/process-env.f src/lib/process-cwd.f tools/hb-open-failure-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require src/lib/adt/result.f
require src/lib/time.f

package HOF

$2000 constant HOF-CAP

create HOF-ROOT PATH-CAP allot
create HOF-EXE  PATH-CAP allot
create HOF-IN   1 allot                       \ zero-length stdin: EOF, never a REPL
create HOF-OUT  HOF-CAP allot
create HOF-ERR  HOF-CAP allot

variable HOF-ROOT-U
variable HOF-EXE-U

: HOF-ROOT$ ( -- str )
   HOF-ROOT HOF-ROOT-U @ >str ;

: HOF-EXE$ ( -- str )
   HOF-EXE HOF-EXE-U @ >str ;

: HOF-SETUP ( -- )
   FS:CLEANUP-RESET
   s" hb-open-failure" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA HOF-ROOT dir STR:LEN BYTE-COPY
   dir STR:LEN HOF-ROOT-U !
   HOF-ROOT$ FS:CLEANUP-TREE+
   HOF-ROOT$ s" hb" HOF-EXE FS:JOIN-PATH HOF-EXE-U !
   s" bin/hb" HOF-EXE$ FS:COPY-FILE-STREAM
   HOF-EXE$ FS:CHMOD-X ;

: HOF-CAPTURE>N ( result<pcap:captured,pcap:failed> -- n n n )   \ outn errn code (0 on clean exit)
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE  {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

\ Run the copied engine with the empty temp dir as cwd; capture stdout/stderr/rc.
: HOF-RUN ( -- n n n )
   HOF-EXE$ HOF-ROOT$ HOF-IN 0 >str

   HOF-OUT HOF-CAP >LEN HOF-ERR HOF-CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-STDIN-CAPTURE
   HOF-CAPTURE>N ;

: HOF-RESET ( -- )
   PROC-ARGV-RESET
   PROC-ENV-RESET ;

: HOF-BOOTS-OUTSIDE-REPO ( -- )
   HOF-RESET
   HOF-RUN {: outu:n erru:n rc:n :}
   s" engine boots outside any checkout" T-LABEL
   rc 0 T=
   s" boot writes nothing to stdout" T-LABEL
   outu 0 T=
   s" boot writes nothing to stderr" T-LABEL
   erru 0 T= ;

: HB-OPEN-FAILURE-TEST-MAIN ( -- )
   T-RESET
   HOF-SETUP
   HOF-BOOTS-OUTSIDE-REPO
   FS:CLEANUP-RUN
   T-REPORT
   s" hb-open-failure-test: ok" type cr ;

HB-OPEN-FAILURE-TEST-MAIN

;package
