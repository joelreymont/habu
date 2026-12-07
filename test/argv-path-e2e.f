\ argv-path-e2e.f - a `--load` file name holding a quote, a blank, a word and
\ a backslash loads as that name, never as code, and the file after it in the
\ same list still loads. The child is the engine under test
\ (src/lib/engine-candidate.f), run from this working directory on files in a
\ temporary tree the process removes at exit.
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require src/lib/engine-candidate.f
require test/pcap-result.f
require src/lib/adt/result.f
require src/lib/time.f

using SOURCE-ROOT
package ARGV-PATH-E2E
private

$4000 constant IO-CAP
create ROOT PATH-CAP allot variable ROOT-U
create PATH PATH-CAP allot
create OUT IO-CAP allot variable OUT-U
create ERR IO-CAP allot variable ERR-U
variable RC

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

\ <root>/<rel>, until the next call.
: AT ( str -- str )
   {: rel:str :}
   ROOT$ rel PATH FS:JOIN-PATH {: u:n :}
   PATH u >str ;

: SETUP ( -- )
   s" habu-argv-path" FS:MKTEMP-DIR CANONICAL TTRUE {: d:str :}
   d FS:CLEANUP-TREE+
   d STR:DATA ROOT d STR:LEN BYTE-COPY d STR:LEN ROOT-U ! ;

: RESULT! ( result<pcap:captured,pcap:failed> -- )
   PCAP-RESULT:>N RC ! ERR-U ! OUT-U ! ;

\ The engine under test runs `--load <root>/<a> <root>/<b>`.
: LOAD-PAIR ( str str -- )
   {: a:str b:str :}
   PROC-CWD:ARGV-ENV-CWD-RESET
   s" --load" PROC-ARGV+
   a AT PROC-ARGV+
   b AT PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ CWD$
   OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE RESULT! ;

\ Unescaped, the first file name's literal would end at the quote and run `1 die`.
: QUOTED-NAME ( -- )
   s" a --load file name with a quote and a backslash loads as a name" T-LABEL
   S\" q\q 1 die \\x.f" AT S\" s\q loaded\q type" FS:WRITE-ALL
   s" plain.f" AT S\" s\q -two\q type" FS:WRITE-ALL
   S\" q\q 1 die \\x.f" s" plain.f" LOAD-PAIR
   RC @ 0 T=
   OUT OUT-U @ >str s" loaded-two" T$=
   ERR-U @ 0 T= ;

public

: RUN ( -- )
   T-RESET SETUP
   QUOTED-NAME
   T-REPORT ;

;package
;using

ARGV-PATH-E2E:RUN
