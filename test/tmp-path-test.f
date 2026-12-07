\ tmp-path-test.f - TMP-PATH holds a PATH-CAP path and no length wraps past it.
\ TMP-PATH (src/os/env-base.f) answers TMPDIR, a slash and the caller's name in
\ one buffer of PATH-CAP bytes, and ends the process with exit 90 when they do
\ not fit. It can fail four ways: an exact fill rejected, one byte too many
\ admitted, a negative length taken as room, and a length whose sum with the
\ root wraps back into range.

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/time.f

package TMP-PATH-TEST
private

PATH-CAP 1+ 4 * constant IO-CAP
$2F constant SLASH
$0A constant LF

create ROOT PATH-CAP allot   variable ROOT-U
create OUT IO-CAP allot
create ERR IO-CAP allot

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

: SETUP ( -- )
   FS:CLEANUP-RESET
   s" habu-tmp-path" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ROOT$ FS:CLEANUP-TREE+ ;

\ The rejection is a die, so each case is a child engine (test/tmp-path-child.f)
\ whose TMPDIR is this test's own directory.
: RUN ( str -- n n n ) {: case:str :}   \ outu erru rc
   ENGINE-CANDIDATE:PATH$ {: engine:str :}
   PROC-ARGV-ENV-RESET
   s" TMPDIR" ROOT$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   s" --load" PROC-ARGV+
   s" test/tmp-path-child.f" PROC-ARGV+
   s" --" PROC-ARGV+
   case PROC-ARGV+
   engine s" " OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   outu LEN>N erru LEN>N rc ;

: EXACT-CASE ( -- )
   s" exact" RUN {: outu:n erru:n rc:n :}
   s" a name that fills PATH-CAP with the root and its slash is answered" T-LABEL
   rc 0 T=
   s" ... as a path of PATH-CAP bytes" T-LABEL
   outu PATH-CAP 1 + T=
   s" ... that starts with the root" T-LABEL
   OUT ROOT-U @ >str ROOT$ STR:= TTRUE
   s" ... then the slash" T-LABEL
   OUT ROOT-U @ + c@ SLASH T=
   s" ... and ends with the name's last byte" T-LABEL
   OUT PATH-CAP 1 - + c@ [char] a T=          \ test/tmp-path-child.f LOWER-A
   s" ... and nothing after it but the line end" T-LABEL
   OUT PATH-CAP + c@ LF T= ;

: REJECTED ( str str -- ) {: case:str label:str :}
   case RUN {: outu:n erru:n rc:n :}
   label T-LABEL
   rc 90 T=
   s" ... by TMP-PATH's own message" T-LABEL
   ERR erru >str s" env: TMP-PATH exceeds buffer" STR:CONTAINS? TTRUE
   s" ... before anything is typed" T-LABEL
   outu 0 T= ;

public

: TMP-PATH-TEST-MAIN ( -- )
   T-RESET
   SETUP
   EXACT-CASE
   s" over" s" one byte past PATH-CAP is rejected with exit 90" REJECTED
   s" negative" s" a negative length is rejected, not taken as room" REJECTED
   s" huge" s" the maximum cell is rejected, not wrapped into range" REJECTED
   FS:CLEANUP-RUN
   T-REPORT
   s" tmp-path-test: ok" type cr ;

;package

TMP-PATH-TEST:TMP-PATH-TEST-MAIN
