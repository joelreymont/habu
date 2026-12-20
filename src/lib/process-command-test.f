\ process-command-test.f - focused tests for src/lib/process-command.f.
\ Run: bin/hb --load src/lib/process-command-test.f

require src/lib/error.f
require src/lib/fd.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/suite.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/spawn.f
require src/lib/process-command.f
require src/lib/reason.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/fd-lock.f
require src/lib/ffi-abi.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/test/runner.f
require src/lib/process-tree.f

package CMD-TEST
private

create ENV-OUT 97 c, 108 c, 112 c, 104 c, 97 c, 10 c, 10 c, 10 c,
create ENTRY-OUT 101 c, 110 c, 116 c, 114 c, 121 c, 10 c, 10 c, 10 c,
create NUL-NAME 74 c, 74 c, 0 c, 88 c,      \ J J NUL X
4 constant NUL-NAME-U

1000 constant CMD-TIMEOUT-MS
50 constant SHORT-TIMEOUT-MS
9 constant EBADF                         \ a closed fd's errno, Darwin and Linux alike
24 constant SIGXCPU                      \ Darwin and Linux alike
\ Four `times` fields that each print up to a 10 ms tick less than the
\ kernel counted (dash prints times(2)'s ticks, which round down), and the
\ shell's exit after it printed them.
50 constant TIMES-SLACK-MS
\ Four `times` fields that each print up to half a ms more than the kernel
\ counted: bash rounds getrusage's microseconds to the nearest ms, half up
\ (lib/sh/timeval.c timeval_to_secs). The reap's usage never falls below
\ the shell's own: Linux's wait4 answers the self and children sums getrusage
\ does (kernel/exit.c wait_task_zombie, kernel/sys.c getrusage), and
\ cputime_adjust (kernel/sched/cputime.c) never lets either decrease.
2 constant TIMES-ROUND-MS
65536 constant TOUCHED-KIB               \ dd's 64 MiB buffer

: RESULT-CODE ( result<n,n> -- n )   \ 0 on clean exit, else the completion code
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;

: RUN# ( CMD:command str n -- CMD:command n )
   >MS CMD:RUN-RC RESULT-CODE ;

: CHECK-LINE ( str str -- str )
   {: out:str expected:str :}
   out STR:LEN expected STR:LEN 1+ < if
      out STR:LEN expected STR:LEN 1+ T=
      out exit
   then
   out STR:DATA expected STR:LEN >str expected T$=
   out STR:DATA expected STR:LEN + c@ 10 T=
   out STR:DATA expected STR:LEN 1+ + out STR:LEN expected STR:LEN 1+ - >str ;

: LF-COUNT ( str -- n ) {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ 10 = if 1 + then loop ;

: PRINTF ( CMD:command -- CMD:command )
   s" %s:%s" CMD:ARG+
   s" left" CMD:ARG+
   s" right" CMD:ARG+
   s" /usr/bin/printf" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ s" left:right" T$=
   CMD:ERR$ STR:LEN 0 T=
   PROC-ARGV-N @ COUNT>N 0 T=            \ the scope writes no process-wide staging
   PROC-ENV-N @ COUNT>N 0 T= ;

: STDIN ( CMD:command -- CMD:command )
   s" cmd-stdin" CMD:IN!
   s" /bin/cat" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ s" cmd-stdin" T$=
   CMD:ERR$ STR:LEN 0 T= ;

: HERMETIC-ENV ( CMD:command -- CMD:command )
   CMD:ENV-HERMETIC
   s" test/process-env-child.f" CMD:ARG+
   s" HABU_PROC_ENV_TEST" s" alpha" CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ ENV-OUT 8 >str T$=
   CMD:ERR$ STR:LEN 0 T= ;

: ENTRY-ENV ( CMD:command -- CMD:command )
   CMD:ENV-HERMETIC
   s" test/process-env-child.f" CMD:ARG+
   s" HABU_PROC_ENV_TEST=entry" CMD:ENV-ENTRY+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ ENTRY-OUT 8 >str T$=
   CMD:ERR$ STR:LEN 0 T= ;

\ Hermetic, so env prints only the caller's entries: one entry for the name.
: REPEATED-ENTRIES ( CMD:command -- CMD:command )
   CMD:ENV-HERMETIC
   s" HABU_PROC_ENV_TEST" s" alpha" CMD:ENV+
   s" HABU_PROC_ENV_TEST=entry" CMD:ENV-ENTRY+
   s" /usr/bin/env" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$
   s" HABU_PROC_ENV_TEST=entry" CHECK-LINE
   STR:LEN 0 T= ;

: INHERITED-ENV ( CMD:command -- CMD:command )
   s" test/process-env-child.f" CMD:ARG+
   s" HABU_PROC_ENV_TEST" s" alpha" CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$
   s" alpha" CHECK-LINE
   s" HOME" GETENV drop CHECK-LINE
   s" PATH" GETENV drop CHECK-LINE
   STR:LEN 0 T= ;


\ UNSETENV keeps a PROC-ENV default and an inherited variable from the child,
\ absent rather than empty (${NAME+1} tells them apart); a name never set is
\ harmless; names match whole, so HABU_PROC_ENV_TEST_X still arrives; RESET
\ forgets the unset names.
: UNSET-RUN ( CMD:command -- CMD:command )
   s" HABU_PROC_ENV_TEST" CMD:UNSETENV
   s" HOME" CMD:UNSETENV
   s" HABU_CMD_NEVER_SET" CMD:UNSETENV
   s" -c" CMD:ARG+
   s" test x${HOME+1}${HABU_PROC_ENV_TEST+2} = x && test x${HABU_PROC_ENV_TEST_X+1} = x1" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# 0 T=
   CMD:RESET
   s" test/process-env-child.f" CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$
   s" default" CHECK-LINE
   s" HOME" GETENV drop CHECK-LINE
   s" PATH" GETENV drop CHECK-LINE
   STR:LEN 0 T= ;


\ A caller entry of an unset name still reaches the child.
: UNSET-EXPLICIT ( CMD:command -- CMD:command )
   s" test/process-env-child.f" CMD:ARG+
   s" HABU_PROC_ENV_TEST" CMD:UNSETENV
   s" HABU_PROC_ENV_TEST" s" alpha" CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$
   s" alpha" CHECK-LINE
   s" HOME" GETENV drop CHECK-LINE
   s" PATH" GETENV drop CHECK-LINE
   STR:LEN 0 T= ;


\ A caller entry hides an inherited entry of its name, a default's or this process's.
: CALLER-OVER-INHERITED ( CMD:command -- CMD:command )
   s" HABU_PROC_ENV_TEST" s" alpha" CMD:ENV+
   s" HOME" s" /caller" CMD:ENV+
   s" -c" CMD:ARG+
   s" test x$HABU_PROC_ENV_TEST:$HOME = xalpha:/caller" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# 0 T= ;


: UNSET-ENV ( -- )
   s" HABU_PROC_ENV_TEST" s" default" PROC-ENV-DEFAULT+
   s" HABU_PROC_ENV_TEST_X" s" kept" PROC-ENV-DEFAULT+
   [: UNSET-RUN ;] CMD:WITH-COMMAND
   [: UNSET-EXPLICIT ;] CMD:WITH-COMMAND
   [: CALLER-OVER-INHERITED ;] CMD:WITH-COMMAND
   PROC-ENV-DEFAULT-RESET ;


\ Both arms of the result<n,n>: a clean exit MATCHes ok carrying 0, a nonzero
\ exit MATCHes err carrying the code, and RC@ answers the stored outcome again.
: RC-ARMS ( CMD:command -- CMD:command )
   s" /usr/bin/true" TIME:FOREVER CMD:RUN-RC
   MATCH result ok OF 0 T= ENDOF err OF drop 1 0 T= ENDOF ;MATCH
   CMD:RESET
   s" /usr/bin/false" TIME:FOREVER CMD:RUN-RC
   MATCH result ok OF drop 1 0 T= ENDOF err OF 1 T= ENDOF ;MATCH
   CMD:RC@ MATCH result ok OF drop 1 0 T= ENDOF err OF 1 T= ENDOF ;MATCH ;

\ A deadline is no completion code: RC@ and RUN-RC throw E-PROC-TIMEOUT for
\ it, where RUN-OUTCOME and OUTCOME@ keep it as data.
: SLEEP ( CMD:command -- CMD:command PROCESS:ending )
   s" 5" CMD:ARG+
   s" /bin/sleep" SHORT-TIMEOUT-MS >MS CMD:RUN-OUTCOME ;

: TIMEOUT ( CMD:command -- CMD:command )
   SLEEP T-ENDING-TIMEOUT
   CMD:OUTCOME@ T-ENDING-TIMEOUT
   CMD:OUT$ STR:LEN 0 T=
   CMD:ERR$ STR:LEN 0 T= ;

\ A negative window has passed: the run starts and answers the timeout.
: PASSED ( CMD:command -- CMD:command )
   s" 5" CMD:ARG+
   s" /bin/sleep" -1 >MS CMD:RUN-OUTCOME T-ENDING-TIMEOUT ;

: DIGITS>N ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do
      10 * s STR:DATA i + c@ STR:DIGIT-VALUE +
   loop ;

\ One `times` field, XmY.Z without its s, in ms: dash prints six
\ decimals, bash three.
: FIELD-MS ( str -- n )
   [char] m STR:CUT drop {: mins:str rest:str :}
   rest [char] . STR:CUT drop {: secs:str frac:str :}
   frac 0 3 STR:SLICE DIGITS>N secs DIGITS>N 1000 * +
   mins DIGITS>N 60000 * + ;

\ The sum of the XmY.Zs fields `times` printed, in ms.
: TIMES-MS ( str -- n )
   STR:LTRIM {: s:str :}
   s STR:LEN 0= if 0 exit then
   s [char] s STR:CUT drop {: field:str rest:str :}
   field FIELD-MS rest RECURSE + ;

\ At a second of CPU, SIGXCPU's trap prints what the shell and its waited
\ children (dd, which read 64 MiB into one buffer) spent, then dies by it.
\ The core limit keeps SIGXCPU from writing a core.
: USAGE ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   s" dd if=/dev/zero of=/dev/null bs=67108864 count=1 2>/dev/null; ulimit -c 0; ulimit -S -t 1; trap 'times; trap - XCPU; kill -XCPU $$' XCPU; while :; do :; done"
   CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME {: o :}
   CMD:OUT$ {: out:str :}  CMD:ERR$ {: err:str :}
   s" sh" out err o SIGXCPU T-ENDING-SIGNALED=
   CMD:CPU-NS@ NS>N TIME:NS-PER-MS / {: cpu:n :}
   out TIMES-MS {: counted:n :}
   s" the reap answers no less CPU than the shell counted, but its rounding" T-LABEL
   counted cpu TIMES-ROUND-MS + <= TTRUE
   s" the reap answers the shell's count within its rounding" T-LABEL
   cpu counted - TIMES-SLACK-MS < TTRUE
   s" the reap answers a peak no smaller than dd's buffer" T-LABEL
   CMD:PEAK-KIB@ TOUCHED-KIB >= TTRUE
   T-LABEL-CLEAR ;

: TIMEOUT-RC@ ( CMD:command -- CMD:command )
   SLEEP drop CMD:RC@ drop ;

: TIMEOUT-RUN-RC ( CMD:command -- CMD:command )
   s" 5" CMD:ARG+
   s" /bin/sleep" SHORT-TIMEOUT-MS RUN# drop ;

\ CMD:RUN: a clean exit returns with the command still usable; an exit of 3
\ throws the caller's code with the child's stderr on this process's stderr, so
\ that case runs in a child hb (test/process-command-run-child.f); a deadline
\ throws E-PROC-TIMEOUT.
: RUN-OK ( CMD:command -- CMD:command )
   s" run-ok" CMD:ARG+
   s" /usr/bin/printf" TIME:FOREVER 7 CMD:RUN
   CMD:OUT$ s" run-ok" T$= ;

: RUN-FAILS ( CMD:command -- CMD:command )
   s" test/process-command-run-child.f" CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER MS>N RUN# {: rc:n :}
   CMD:ERR$ s" child-err" T$=
   CMD:OUT$ T-OK$ CHECK-LINE STR:LEN 0 T=
   rc 0 T= ;

: RUN-TIMEOUT ( CMD:command -- CMD:command )
   s" 5" CMD:ARG+
   s" /bin/sleep" 1 >MS 7 CMD:RUN ;

\ RUN-RC's throw carries the text the spawn stated: the path and the host's
\ reason.
: SPAWN-STATES ( CMD:command -- CMD:command )
   [: s" /nonexistent-pcmdt-path" CMD-TIMEOUT-MS >MS CMD:RUN-RC drop ;]
   catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code E-PROC-SPAWN T=
   t s" cannot start `/nonexistent-pcmdt-path`" STR:STARTS-WITH? TTRUE
   t PROCESS:ERRNO FS:ERRNO$ STR:CONTAINS? TTRUE ;

\ A run that fails leaves its code, not the clean exit of an earlier run:
\ OUTCOME@ and RC@ throw it again. The catch sits inside the scope.
: SPAWN-FAILS ( CMD:command -- CMD:command )
   SPAWN-STATES
   s" /usr/bin/true" TIME:FOREVER MS>N RUN# 0 T=
   [: s" /nonexistent-pcmdt-path" CMD-TIMEOUT-MS >MS CMD:RUN-OUTCOME drop ;]
   catch E-PROC-SPAWN T=
   [: CMD:OUTCOME@ drop ;] catch E-PROC-SPAWN T=
   [: CMD:RC@ drop ;] catch E-PROC-SPAWN T= ;

\ A path or closed placed fd rejected before the run starts throws its own
\ code and keeps the previous run's outcome and capture.
: EXIT3$ ( -- str )  s" printf x; exit 3" ;

: EXIT3-KEPT ( CMD:command -- CMD:command )
   CMD:OUTCOME@ {: oc :}
   CMD:OUT$ {: out:str :}
   CMD:ERR$ {: err:str :}
   EXIT3$ out err oc 3 T-ENDING-EXITED=
   out s" x" T$= ;

: REJECTED-KEEPS ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   EXIT3$ CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME drop
   [: s" " CMD-TIMEOUT-MS >MS CMD:RUN-OUTCOME drop ;] catch E-PROC-OUTPUT T=
   EXIT3-KEPT
   FD:PIPE FD>N {: w :} FD>N {: r :}
   r close  w close
   3 >FD w >FD CMD:FD+
   [: s" /bin/sh" CMD-TIMEOUT-MS >MS CMD:RUN-OUTCOME drop ;] catch E-PROC-SPAWN T=
   EXIT3-KEPT ;

\ CWD!: the child runs from the given directory, proved by a relative-path
\ effect (cat of a file that exists only there), so a symlinked or slash-ended
\ temp base cannot fake a mismatch; the directory is registered for cleanup
\ before the run so a throw does not leak it. A missing directory is rejected
\ before any spawn.
create DIR PATH-CAP allot   variable DIR-U
create REL PATH-CAP allot   variable REL-U
: CWD-BODY$ ( -- str )  s" from the private directory" ;

: CWD-RUN ( CMD:command -- CMD:command )
   DIR DIR-U @ >str CMD:CWD!
   s" here.txt" CMD:ARG+
   s" /bin/cat" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ CWD-BODY$ T$= ;

: CWD ( -- )
   FS:CLEANUP-RESET
   s" hb-cmd-cwd" FS:MKTEMP-DIR {: d:str :}
   d FS:CLEANUP-TREE+
   d STR:LEN PATH-CAP <= TTRUE
   d STR:LEN PATH-CAP > if FS:CLEANUP-RUN exit then
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR DIR-U @ >str s" here.txt" REL FS:JOIN-PATH REL-U !
   REL REL-U @ >str CWD-BODY$ FS:WRITE-ALL
   [: CWD-RUN ;] CMD:WITH-COMMAND
   s" here.txt" FS:FILE? TFALSE
   FS:CLEANUP-RUN ;

: CWD-MISSING ( CMD:command -- CMD:command )
   s" /nonexistent-hb-cmd-dir" CMD:CWD! ;

: CWD-EMPTY ( CMD:command -- CMD:command )
   s" " CMD:CWD! ;

: CWD-EMPTY-TEXT ( -- )
   [: [: CWD-EMPTY ;] CMD:WITH-COMMAND ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   t s" the working directory path is empty" T$=
   code E-PROC-PATH T= ;

: CWD-FILE ( CMD:command -- CMD:command )
   s" /bin/sh" CMD:CWD! ;

: CWD-FILE-TEXT ( -- )
   [: [: CWD-FILE ;] CMD:WITH-COMMAND ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   t s" the working directory `/bin/sh` is not a directory" T$=
   code E-PROC-PATH T= ;

: BAD-ENV-NAME ( CMD:command -- CMD:command )
   s" BAD=NAME" s" x" CMD:ENV+ ;


\ A string holding a NUL is rejected and leaves the command as it was.
: NUL-REJECTED ( CMD:command -- CMD:command )
   s" kept" CMD:ARG+
   [: s\" a\zb" CMD:ARG+ ;] catch E-FFI-NUL T=
   s" /bin/echo" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ s\" kept\n" T$= ;

: NUL-ENV-REJECTED ( CMD:command -- CMD:command )
   CMD:ENV-HERMETIC
   s" K" s" v" CMD:ENV+
   [: s\" K=a\zb" CMD:ENV-ENTRY+ ;] catch E-FFI-NUL T=
   [: s" K" s\" a\zb" CMD:ENV+ ;] catch E-FFI-NUL T=
   s" /usr/bin/env" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ s\" K=v\n" T$= ;

: NUL-ENV-NAME ( CMD:command -- CMD:command )
   NUL-NAME NUL-NAME-U >str s" x" CMD:ENV+ ;


: BAD-ENV-ENTRY ( CMD:command -- CMD:command )
   s" MISSING_EQUALS" CMD:ENV-ENTRY+ ;


: BAD-UNSET-NAME ( CMD:command -- CMD:command )
   s" BAD=NAME" CMD:UNSETENV ;


\ Read back to its NUL, this name would unset JJ.
: NUL-UNSET-NAME ( CMD:command -- CMD:command )
   NUL-NAME NUL-NAME-U >str CMD:UNSETENV ;


: NEGATIVE-UNSET ( CMD:command -- CMD:command )
   s" NAME" STR:DATA -1 >str CMD:UNSETENV ;


\ No member has a ceiling: both streams are captured whole.
100000 constant OUT-BYTES
70000 constant ERR-BYTES

: BOTH-STREAMS ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   s" head -c 100000 /dev/zero; head -c 70000 /dev/zero >&2" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ STR:LEN OUT-BYTES T=
   CMD:ERR$ STR:LEN ERR-BYTES T= ;

\ One byte past 128 KiB of patterned stdin round-trips through cat.
131073 constant IN-BYTES
create IN IN-BYTES allot

: IN-FILL ( -- )
   IN-BYTES 0 do i 251 mod >U8 IN i + c! loop ;

: BIG-STDIN ( CMD:command -- CMD:command )
   IN IN-BYTES >str CMD:IN!
   s" /bin/cat" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ IN IN-BYTES >str T$= ;

\ 300 arguments, each printed on its own line.
300 constant ARGS

: MANY-ARGS ( CMD:command -- CMD:command )
   s\" %s\n" CMD:ARG+
   ARGS 0 do s" a" CMD:ARG+ loop
   s" /usr/bin/printf" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ {: out:str :}
   out STR:LEN ARGS 2 * T=
   out LF-COUNT ARGS T= ;

\ 3000 distinct entries reach a hermetic child, which prints exactly them.
3000 constant ENTRIES
create NAME 5 allot                      \ V and four digits

: NAME! ( n -- ) {: k:n :}
   86 NAME c!
   k 1000 / 10 mod 48 + >U8 NAME 1 + c!
   k 100 / 10 mod 48 + >U8 NAME 2 + c!
   k 10 / 10 mod 48 + >U8 NAME 3 + c!
   k 10 mod 48 + >U8 NAME 4 + c! ;

: MANY-ENTRIES ( CMD:command -- CMD:command )
   CMD:ENV-HERMETIC
   ENTRIES 0 do
      i NAME!
      NAME 5 >str s" x" CMD:ENV+
   loop
   s" /usr/bin/env" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ {: out:str :}
   out STR:LEN ENTRIES 8 * T=            \ "Vdddd=x\n" per entry
   out LF-COUNT ENTRIES T= ;

\ An inner scope is its own command.
: SAY ( CMD:command str -- CMD:command ) {: s:str :}
   s CMD:ARG+
   s" /usr/bin/printf" TIME:FOREVER MS>N RUN# 0 T= ;

: INNER ( CMD:command CMD:command -- CMD:command CMD:command )
   s" inner" SAY
   CMD:OUT$ s" inner" T$=
   swap
   CMD:OUT$ s" outer" T$=
   CMD:RESET
   s" again" SAY
   CMD:OUT$ s" again" T$=
   swap ;

: NESTED ( CMD:command -- CMD:command )
   s" outer" SAY
   [: INNER ;] CMD:WITH-COMMAND
   CMD:OUT$ s" again" T$= ;

\ The parent places pipes' write ends in the child and reads the pipes.
variable PIPE-R   variable PIPE-W
variable PIPE4-R  variable PIPE4-W
64 constant PIPE-CAP
create PIPE-BUF PIPE-CAP allot

: W ( -- fd ) PIPE-W @ >FD ;
: W4 ( -- fd ) PIPE4-W @ >FD ;

\ The parent writes `|parent` through its own fd, which throws if a run closed it,
\ then one read takes all the pipe holds; the pipe is never empty, so it never
\ blocks. A rejected read throws E-FS-IO, as FD's reads do.
: DRAIN$ ( ^n ^n -- str )
   {: r:^ w:^ :}
   w @ >FD s" |parent" FD:WRITE-FULL
   r @ PIPE-BUF PIPE-CAP SPAN:MAKE read
   dup 0 < if E-FS-IO throw then
   PIPE-BUF swap >str ;

: PIPE$ ( -- str ) PIPE-R PIPE-W DRAIN$ ;
: PIPE4$ ( -- str ) PIPE4-R PIPE4-W DRAIN$ ;

\ rc 0 when the child's fd 3 takes the write, 7 when fd 3 is closed.
: FD3-RUN ( CMD:command -- CMD:command n )
   s" -c" CMD:ARG+
   s" printf placed 2>/dev/null >&3 || exit 7" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# ;

\ The run's child wrote `three` to its fd 3 and `four` to its fd 4, and the
\ parent's fds stay open after.
: BOTH-PLACED ( CMD:command n -- CMD:command )
   0 T=
   PIPE$ s" three|parent" T$=
   PIPE4$ s" four|parent" T$= ;

\ Two placements at fds 3 and 4, past the stdio slots: one run without a
\ directory, then a second, with no new FD+, from one, so the directory's spawn
\ takes the placements too and they last until RESET.
: PLACED ( CMD:command -- CMD:command )
   3 >FD W CMD:FD+
   4 >FD W4 CMD:FD+
   s" -c" CMD:ARG+
   s" { printf three >&3 && printf four >&4; } 2>/dev/null || exit 7" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# BOTH-PLACED
   s" /" CMD:CWD!
   s" /bin/sh" TIME:FOREVER MS>N RUN# BOTH-PLACED ;

: PLACED-RESET ( CMD:command -- CMD:command )
   3 >FD W CMD:FD+
   CMD:RESET
   FD3-RUN 7 T= ;

\ The outer scope runs while the inner one's placement is live.
: PLACED-INNER ( CMD:command CMD:command -- CMD:command CMD:command )
   3 >FD W CMD:FD+
   FD3-RUN 0 T=
   PIPE$ s" placed|parent" T$=
   swap FD3-RUN 7 T= swap ;

: PLACED-NESTED ( CMD:command -- CMD:command )
   [: PLACED-INNER ;] CMD:WITH-COMMAND ;

\ A placement at a stdio slot replaces the capture pipe there: the child's stdout
\ reaches the placed pipe and the capture stays empty.
: PLACED-STDOUT ( CMD:command -- CMD:command )
   1 >FD W CMD:FD+
   s" -c" CMD:ARG+
   s" printf slot" CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ s" " T$=
   PIPE$ s" slot|parent" T$= ;

\ Two placements at one child slot: the later FD+ wins.
: PLACED-TWICE ( CMD:command -- CMD:command )
   3 >FD W4 CMD:FD+
   3 >FD W CMD:FD+
   FD3-RUN 0 T=
   PIPE$ s" placed|parent" T$=
   PIPE4$ s" |parent" T$= ;

: NEGATIVE-CHILD ( CMD:command -- CMD:command ) -1 >FD W CMD:FD+ ;
: NEGATIVE-PARENT ( CMD:command -- CMD:command ) 3 >FD -1 >FD CMD:FD+ ;

\ A closed parent fd at child fd 3, beside the open pipe at fd 4: the run is
\ rejected before a capture pipe can take the closed number, so the child, which
\ would write `ran` to fd 4, never runs.
: PLACED-CLOSED ( CMD:command -- CMD:command )
   FD:PIPE FD>N {: w :} FD>N {: r :}
   r close  w close
   3 >FD w >FD CMD:FD+
   4 >FD W4 CMD:FD+
   s" -c" CMD:ARG+
   s" printf ran >&4; printf placed >&3" CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME drop ;

: FD-PLACEMENT ( -- )
   FD:PIPE FD>N PIPE-W ! FD>N PIPE-R !
   FD:PIPE FD>N PIPE4-W ! FD>N PIPE4-R !
   [: PLACED ;] CMD:WITH-COMMAND
   [: PLACED-RESET ;] CMD:WITH-COMMAND
   [: PLACED-NESTED ;] CMD:WITH-COMMAND
   [: PLACED-STDOUT ;] CMD:WITH-COMMAND
   [: PLACED-TWICE ;] CMD:WITH-COMMAND
   [: [: NEGATIVE-CHILD ;] CMD:WITH-COMMAND ;] E-PROC-OUTPUT TTHROWSQ
   [: [: NEGATIVE-PARENT ;] CMD:WITH-COMMAND ;] E-PROC-OUTPUT TTHROWSQ
   [: [: PLACED-CLOSED ;] CMD:WITH-COMMAND ;] E-PROC-SPAWN TTHROWSQ
   PROCESS:ERRNO EBADF T=
   PIPE4$ s" |parent" T$=
   PIPE-W @ close
   PIPE-R @ close
   PIPE4-W @ close
   PIPE4-R @ close ;

\ Each cycle captures 4 MiB and throws out of the scope. Kept, 64 cycles would add
\ 256 MiB to the peak resident set; released, the peak stays near one cycle's.
0 constant RUSAGE-SELF
$20 constant MAXRSS-OFF                  \ ru_maxrss, past ru_utime and ru_stime
$90 constant RUSAGE-BYTES                \ struct rusage: two timevals and fourteen longs
4194304 constant FAT-BYTES
64 constant FAT-CYCLES
create RUSAGE-BUF RUSAGE-BYTES allot
1 constant MS-ASYNC                     \ the same flag on macOS and Linux

PROCESS-SYMBOLS

FUNCTION: RESOURCE-USAGE getrusage ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SYNC-RANGE msync ( n n n -- i32 ) ;FUNCTION

: LE64@ ( ^u8 -- n ) {: source :}
   0 8 0 do source 7 i - + c@ swap 8 lshift or loop ;

: PEAK-RSS ( -- n )
   RUSAGE-SELF RUSAGE-BUF RESOURCE-USAGE 0 <> if E-PROC-OUTPUT throw then
   RUSAGE-BUF MAXRSS-OFF + LE64@ ;

\ 64 MiB of ru_maxrss: bytes on macOS, kilobytes on Linux.
: RSS-BOUND ( -- n )
   HB-TARGET-MACOS? if 67108864 else 65536 then ;

: FAT-RUN ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   s" 4194304" CMD:ARG+
   s" /dev/zero" CMD:ARG+
   s" /usr/bin/head" TIME:FOREVER MS>N RUN# 0 T=
   CMD:OUT$ STR:LEN FAT-BYTES T= ;

: FAT ( CMD:command -- CMD:command )
   FAT-RUN
   E-PROC-CANCELLED throw ;

: FAT-ONCE ( -- )
   [: [: FAT ;] CMD:WITH-COMMAND ;] E-PROC-CANCELLED TTHROWSQ ;

: FREED-ON-THROW ( -- )
   FAT-ONCE
   PEAK-RSS {: before:n :}
   FAT-CYCLES 0 do FAT-ONCE loop
   PEAK-RSS before - RSS-BOUND < TTRUE ;

\ Both children sleep before writing, so the two captures overlap. A task asserts
\ nothing: it records, and this thread checks after the join.
100000 constant TASK-BYTES
variable A-RC   variable A-LEN   variable A-BAD
variable B-RC   variable B-LEN   variable B-BAD
TASK:MIN-STACK TASK:TASK TASK-A
TASK:MIN-STACK TASK:TASK TASK-B

\ Bytes that break `yes ch`'s pattern: ch at even offsets, LF at odd ones.
: BAD-YES ( str n -- n ) {: s:str ch:n :}
   0 s STR:LEN 0 ?do i 1 and 0<> if 10 else ch then s STR:DATA i + c@ <> if 1 + then loop ;

: YES ( CMD:command str -- CMD:command n ) {: s:str :}
   s" -c" CMD:ARG+
   s CMD:ARG+
   s" /bin/sh" TIME:FOREVER MS>N RUN# ;

: A-RUN ( CMD:command -- CMD:command )
   s" sleep 0.3; yes A | head -c 100000" YES A-RC !
   CMD:OUT$ {: out:str :}
   out STR:LEN A-LEN !
   out 65 BAD-YES A-BAD ! ;

: B-RUN ( CMD:command -- CMD:command )
   s" sleep 0.3; yes B | head -c 100000" YES B-RC !
   CMD:OUT$ {: out:str :}
   out STR:LEN B-LEN !
   out 66 BAD-YES B-BAD ! ;

: A-BODY ( -- ) [: A-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;
: B-BODY ( -- ) [: B-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

: BOTH-DONE? ( -- bool )
   TASK-A TASK:DONE? TASK-B TASK:DONE? and ;

: JOIN-0 ( ^n -- )
   TASK:JOIN MATCH result ok OF 0 T= ENDOF err OF 0 T= ENDOF ;MATCH ;

: TWO-TASKS ( -- )
   ['] A-BODY TASK-A TASK:ACTIVATE
   ['] B-BODY TASK-B TASK:ACTIVATE
   [: BOTH-DONE? ;] TEST-WAIT:POLL
   TASK-A JOIN-0
   TASK-B JOIN-0
   A-RC @ 0 T=   A-LEN @ TASK-BYTES T=   A-BAD @ 0 T=
   B-RC @ 0 T=   B-LEN @ TASK-BYTES T=   B-BAD @ 0 T= ;

\ An inheriting run keeps the default entries' addresses from its prepare to its
\ spawn. This thread holds FD-LOCK, so the worker stops between the two:
\ its capture reset, right after the prepare, sets its RC cell to -1 before the
\ capture's descriptors wait for the lock. A default added then, larger than an
\ entry chunk, must leave the prepared entries where they were, and the child sees
\ the environment as prepared.
$21000 constant LATE-U
create LATE LATE-U allot
variable LATE-RC
variable LATE-FIRST                      \ 1 when the prepared default is the first line
variable LATE-SEEN                       \ 1 when the late default reached the child
TASK:MIN-STACK TASK:TASK LATE-TASK

: LATE-RUN ( CMD:command -- CMD:command )
   s" /usr/bin/env" TIME:FOREVER MS>N RUN# LATE-RC !
   CMD:OUT$ {: out:str :}
   S\" HABU_CMD_DEFAULT=orig\n" {: first:str :}
   0 LATE-FIRST !
   out STR:LEN first STR:LEN >= if
      out STR:DATA first STR:LEN >str first STR:= if 1 LATE-FIRST ! then
   then
   0 LATE-SEEN !
   out s" HABU_CMD_LATE=" STR:CONTAINS? if 1 LATE-SEEN ! then ;

: LATE-BODY ( -- ) [: LATE-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

: LATE-PREPARED? ( -- bool )
   LATE-TASK PROCESS:RC TASK:HIS @ -1 = ;

: LATE-WINDOW ( -- )
   ['] LATE-BODY LATE-TASK TASK:ACTIVATE
   [: LATE-PREPARED? LATE-TASK TASK:DONE? or ;] TEST-WAIT:POLL
   LATE-PREPARED? TTRUE
   s" HABU_CMD_LATE" LATE LATE-U >str PROC-ENV-DEFAULT+ ;

: LATE-DONE? ( -- bool ) LATE-TASK TASK:DONE? ;

: LATE-DEFAULT ( -- )
   LATE-U 0 ?do [char] x LATE i + c! loop
   s" HABU_CMD_DEFAULT" s" orig" PROC-ENV-DEFAULT+
   [: LATE-WINDOW ;] FD-LOCK:WITH
   [: LATE-DONE? ;] TEST-WAIT:POLL
   LATE-TASK JOIN-0
   PROC-ENV-DEFAULT-RESET
   LATE-RC @ 0 T=
   LATE-FIRST @ 1 T=
   LATE-SEEN @ 0 T= ;

\ Two workers' capture pipes wait for FD-LOCK, which this thread holds past
\ their 1 s deadlines. Each deadline starts once its spawn answers, so the
\ 0.2 s child runs to its exit, and the 5 s one is killed at its deadline, no
\ sooner than a deadline after the lock is freed.
1000 constant HELD-DEADLINE-MS
2000 constant HELD-MS
variable SHORT-END   variable SHORT-AT
variable LONG-END    variable LONG-AT
variable FREED-AT
TASK:MIN-STACK TASK:TASK SHORT-TASK
TASK:MIN-STACK TASK:TASK LONG-TASK

\ An ending in one cell: the exit code, -1 for the deadline, -2 for a signal.
: ENDING>N ( PROCESS:ending -- n )
   MATCH PROCESS:ending
     exited OF ENDOF
     signaled OF drop -2 ENDOF
     timeout OF -1 ENDOF
   ;MATCH ;

: HELD-RUN ( CMD:command str -- CMD:command n ) {: secs:str :}
   secs CMD:ARG+
   s" /bin/sleep" HELD-DEADLINE-MS >MS CMD:RUN-OUTCOME ENDING>N ;

: SHORT-RUN ( CMD:command -- CMD:command )
   s" 0.2" HELD-RUN SHORT-END !  mono-ns SHORT-AT ! ;

: LONG-RUN ( CMD:command -- CMD:command )
   s" 5" HELD-RUN LONG-END !  mono-ns LONG-AT ! ;

: SHORT-BODY ( -- ) [: SHORT-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;
: LONG-BODY ( -- ) [: LONG-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

\ Past its capture reset, so waiting for the lock, or ended.
: BLOCKED? ( ^n -- bool ) {: t:^ :}
   t PROCESS:RC TASK:HIS @ -1 =  t TASK:DONE? or ;

: HOLD ( -- )
   ['] SHORT-BODY SHORT-TASK TASK:ACTIVATE
   ['] LONG-BODY LONG-TASK TASK:ACTIVATE
   [: SHORT-TASK BLOCKED? LONG-TASK BLOCKED? and ;] TEST-WAIT:POLL
   HELD-MS >MS TASK:SLEEP
   mono-ns FREED-AT ! ;

: HELD-DONE? ( -- bool )
   SHORT-TASK TASK:DONE? LONG-TASK TASK:DONE? and ;

: SINCE-FREED-MS ( n -- n ) FREED-AT @ - TIME:NS-PER-MS / ;

: LOCK-HELD ( -- )
   [: HOLD ;] FD-LOCK:WITH
   [: HELD-DONE? ;] TEST-WAIT:POLL
   SHORT-TASK JOIN-0
   LONG-TASK JOIN-0
   s" a child that waited for FD-LOCK runs to its exit" T-LABEL
   SHORT-END @ 0 T=
   s" a child past its deadline is killed at it" T-LABEL
   LONG-END @ -1 T=
   s" the deadline starts once the spawn answers" T-LABEL
   LONG-AT @ SINCE-FREED-MS HELD-DEADLINE-MS >= TTRUE
   T-LABEL-CLEAR ;

\ The worker parks inside its scope with 1 MiB captured. The halt unwinds the task
\ at TASK:PAUSE through the scope's `finally`; the capture's mapping must be gone
\ once the task has ended, which msync reports as -1 for an unmapped address
\ (macOS mincore answers 0 there, so it cannot tell).
1048576 constant PARK-BYTES
4096 constant PAGE-PROBE
variable PARK-RC
variable PARK-LEN
variable PARK-ADDR
variable PARK-READY
TASK:MIN-STACK TASK:TASK PARKER

: MAPPED ( n -- n )
   PAGE-PROBE MS-ASYNC SYNC-RANGE ;

: PARK ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   s" 1048576" CMD:ARG+
   s" /dev/zero" CMD:ARG+
   s" /usr/bin/head" TIME:FOREVER MS>N RUN# PARK-RC !
   CMD:OUT$ {: out:str :}
   out STR:LEN PARK-LEN !
   out STR:DATA PTR>N PARK-ADDR !
   1 PARK-READY atomic!
   begin TASK:PAUSE again ;

: PARK-BODY ( -- ) [: PARK ;] CMD:WITH-COMMAND ;

: PARKER-DONE? ( -- bool ) PARKER TASK:DONE? ;

: HALTED-TASK ( -- )
   0 PARK-READY !
   ['] PARK-BODY PARKER TASK:ACTIVATE
   PARK-READY 1 PARKER TEST-WAIT:FOR-CELL
   PARK-RC @ 0 T=
   PARK-LEN @ PARK-BYTES T=
   PARK-ADDR @ MAPPED 0 T=
   PARKER TASK:HALT
   [: PARKER-DONE? ;] TEST-WAIT:POLL
   PARKER TASK:JOIN MATCH result ok OF drop 1 0 T= ENDOF err OF E-TASK-NO-RESULT T= ENDOF ;MATCH
   PARK-ADDR @ MAPPED -1 T= ;

\ A halt observed at a tick's TASK:PAUSE during an unreaped run passes the
\ capture's catch; the capture still ends the child's tree, so once the task
\ is joined no member of the child's group is live. The tick pauses only once
\ the child has echoed, after its background sleeper was forked.
10 constant HALT-TICK-MS
variable HALT-GROUP
variable HALT-READY
TASK:MIN-STACK TASK:TASK HALTEE

: HALT-TICK ( -- )
   PROCESS:OUT-LEN @ 0= if exit then
   PROCESS:PID @ HALT-GROUP !
   1 HALT-READY atomic!
   begin TASK:PAUSE again ;

: TICKED-RUN ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   s" sleep 30 & echo up; exec sleep 30" CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME drop ;

: TICKED-BODY ( -- )
   [: HALT-TICK ;] HALT-TICK-MS >MS
   [: [: TICKED-RUN ;] CMD:WITH-COMMAND ;] PROCESS:WITH-TICK ;

: HALTEE-DONE? ( -- bool ) HALTEE TASK:DONE? ;

: HALTED-CAPTURE ( -- )
   0 HALT-READY !
   ['] TICKED-BODY HALTEE TASK:ACTIVATE
   HALT-READY 1 HALTEE TEST-WAIT:FOR-CELL
   HALTEE TASK:HALT
   [: HALTEE-DONE? ;] TEST-WAIT:POLL
   HALTEE TASK:JOIN MATCH result ok OF drop 1 0 T= ENDOF err OF E-TASK-NO-RESULT T= ENDOF ;MATCH
   s" a halted capture leaves no live member of its child's group" T-LABEL
   HALT-GROUP @ PROC-TREE:GROUP-LIVE? TFALSE
   T-LABEL-CLEAR ;

\ `yes` writes until the deadline kills it, and is run again for twice as long
\ when the deadline came before it had written a page. The run answers the timeout
\ outcome with the capture grown past a page and the killed child's peak, and the
\ capture's mapping is gone once the scope ends.
variable YES-ADDR

: RUNAWAY ( CMD:command -- CMD:command )
   SHORT-TIMEOUT-MS
   begin {: ms:n :}
      s" /usr/bin/yes" ms >MS CMD:RUN-OUTCOME T-ENDING-TIMEOUT
      CMD:OUT$ STR:LEN PAGE-PROBE > 0=
   while ms 2 * repeat
   CMD:OUT$ {: out:str :}
   s" the deadline-killed child's reap answers its peak" T-LABEL
   CMD:PEAK-KIB@ 0 > TTRUE
   T-LABEL-CLEAR
   out STR:DATA PTR>N YES-ADDR !
   YES-ADDR @ MAPPED 0 T= ;

: RUNAWAY-FREED ( -- )
   [: RUNAWAY ;] CMD:WITH-COMMAND
   YES-ADDR @ MAPPED -1 T= ;

\ The inner body swaps and hands back the outer token. The inner scope rejects it
\ with CMD:E-HANDLE and closes its own context; the throw leaves the outer scope,
\ which closes its own, before the outer body can run on a closed context. Both
\ scopes' capture mappings are gone after the rejection, and a fresh scope then runs
\ as usual.
variable OUTER-ADDR
variable INNER-ADDR

: FAT-ADDR ( CMD:command -- CMD:command n )
   FAT-RUN
   CMD:OUT$ STR:DATA PTR>N
   dup MAPPED 0 T= ;

: SWAP-INNER ( CMD:command CMD:command -- CMD:command CMD:command )
   FAT-ADDR INNER-ADDR ! swap ;

: SWAP-OUTER ( CMD:command -- CMD:command )
   FAT-ADDR OUTER-ADDR !
   [: SWAP-INNER ;] CMD:WITH-COMMAND
   s" unreached" SAY ;

: FRESH-RUN ( CMD:command -- CMD:command )
   s" fresh" SAY
   CMD:OUT$ s" fresh" T$= ;

: SWAPPED ( -- )
   [: [: SWAP-OUTER ;] CMD:WITH-COMMAND ;] CMD:E-HANDLE TTHROWSQ
   OUTER-ADDR @ MAPPED -1 T=
   INNER-ADDR @ MAPPED -1 T=
   [: FRESH-RUN ;] CMD:WITH-COMMAND ;

\ A reaped run's command and its grandchildren, one in its group and one that
\ left it by setsid, end within GONE-MS of the SIGKILL of the program that ran
\ it. The program is the fixture built stripped, so its reaper is that program.
3 constant REAPED-REPORTS                \ the command and its two grandchildren
\ Room for the reaper's walk and kill on a loaded host.
5000 constant GONE-MS
$100 constant REAPED-CAP
REAPED-CAP BUFFER: REAPED-OUT
variable REAPED-U
PATH-CAP BUFFER: REAPED-IMAGE
variable REAPED-IMAGE-U

: REAPED$ ( -- str ) REAPED-OUT REAPED-U @ >str ;

\ Reads until n lines have come or the writers are gone.
: REAPED-READ ( fd n -- )
   {: r:fd want:n :}
   0 REAPED-U !
   begin
      REAPED$ LF-COUNT want < REAPED-U @ REAPED-CAP < and
   while
      r FD>N REAPED-OUT REAPED-U @ + REAPED-CAP REAPED-U @ - SPAN:MAKE read
      dup 0 <= if drop exit then
      REAPED-U +!
   repeat ;

\ The number on line k, blanks before it skipped.
: LINE-N ( str n -- n )
   {: s:str k:n :}
   s k 0 ?do $0A STR:CUT drop nip loop
   $0A STR:CUT drop drop STR:LTRIM DIGITS>N ;

: REAPED-ALIVE ( -- n )
   0 REAPED-REPORTS 0 ?do
      REAPED$ i LINE-N >PID PROCESS:ALIVE? if 1+ then
   loop ;

: REAPED-GONE ( -- )
   mono-ns GONE-MS TIME:NS-PER-MS * + {: until:n :}
   [: REAPED-ALIVE 0= mono-ns until >= or ;] TEST-WAIT:POLL ;

: REAPED-IMAGE$ ( -- str ) REAPED-IMAGE REAPED-IMAGE-U @ >str ;

\ hb-build's rc, linking the fixture stripped.
: REAPED-LINK ( -- n )
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG
   s" tools/hb-build.f" PROCESS:ARG
   s" --" PROCESS:ARG
   s" src/lib/process-command-reaped-fixture.f" PROCESS:ARG
   s" -o" PROCESS:ARG
   REAPED-IMAGE$ PROCESS:ARG
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N ;

: REAPED-DEATH ( -- )
   s" process-command-reaped" GT-START
   s" program" REAPED-IMAGE GT-PATH REAPED-IMAGE-U !
   s" hb-build links the reaped fixture stripped" T-LABEL
   REAPED-LINK 0 T=
   FD:PIPE-PAIR {: r:fd w:fd :}
   REAPED-IMAGE$ PROCESS:NEW
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: p:pid :}
   w FD>N close
   r REAPED-REPORTS REAPED-READ
   r FD>N close
   s" the command reported itself and its two grandchildren" T-LABEL
   REAPED$ LF-COUNT REAPED-REPORTS T=
   p PROCESS:SIGKILL PROCESS:KILL-RAW drop
   s" the program died of SIGKILL" T-LABEL
   p PROCESS:WAIT PROCESS:STATUS>RC RC>N 137 T=
   REAPED-GONE
   s" a reaped command and its grandchildren end with its program" T-LABEL
   REAPED-ALIVE 0 T=
   T-LABEL-CLEAR ;

\ A reaped command leaves a sleeper in its group and exits; nothing holds its
\ pipes, so the capture ends at its exit, and the group is empty on return.
: LEFTOVER ( CMD:command -- CMD:command )
   CMD:REAPED
   s" -c" CMD:ARG+
   s" /bin/sleep 30 </dev/null >/dev/null 2>&1 & ps -o pgid= -p $$" CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME drop
   CMD:OUT$ 0 LINE-N {: g:n :}
   s" a reaped run's group has no live member when the run returns" T-LABEL
   g PROC-TREE:GROUP-LIVE? TFALSE
   T-LABEL-CLEAR ;

\ A task halted in a reaped run, by a tick that pauses, still stops the run's
\ reaper: the orphan its command left in the group is gone after JOIN.
variable HALT-W
TASK:MIN-STACK TASK:TASK HALTER

: HALT-RUN ( CMD:command -- CMD:command )
   CMD:REAPED
   3 >FD HALT-W @ >FD CMD:FD+
   s" -c" CMD:ARG+
   s" (/bin/sleep 30 </dev/null >/dev/null 2>&1 &); ps -o pgid= -p $$ >&3; exec /bin/sleep 30 3>&-"
   CMD:ARG+
   s" /bin/sh" TIME:FOREVER CMD:RUN-OUTCOME drop ;

: HALT-BODY ( -- )
   [: TASK:PAUSE ;] 1 >MS [: [: HALT-RUN ;] CMD:WITH-COMMAND ;] PROCESS:WITH-TICK
   0 TASK:RETURN ;

: HALTER-DONE? ( -- bool ) HALTER TASK:DONE? ;

: HALTED-REAPED ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N HALT-W !
   ['] HALT-BODY HALTER TASK:ACTIVATE
   r 1 REAPED-READ
   HALTER TASK:HALT
   [: HALTER-DONE? ;] TEST-WAIT:POLL
   HALTER TASK:JOIN MATCH result
      ok OF drop 1 0 T= ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   r FD>N close
   w FD>N close
   s" a halted reaped run's group has no live member after JOIN" T-LABEL
   REAPED$ 0 LINE-N PROC-TREE:GROUP-LIVE? TFALSE
   T-LABEL-CLEAR ;

public

: MAIN ( -- )
   T-RESET
   FREED-ON-THROW
   SWAPPED
   [: PRINTF ;] CMD:WITH-COMMAND
   [: STDIN ;] CMD:WITH-COMMAND
   [: HERMETIC-ENV ;] CMD:WITH-COMMAND
   [: ENTRY-ENV ;] CMD:WITH-COMMAND
   [: REPEATED-ENTRIES ;] CMD:WITH-COMMAND
   [: INHERITED-ENV ;] CMD:WITH-COMMAND
   UNSET-ENV
   [: RC-ARMS ;] CMD:WITH-COMMAND
   [: USAGE ;] CMD:WITH-COMMAND
   [: TIMEOUT ;] CMD:WITH-COMMAND
   [: PASSED ;] CMD:WITH-COMMAND
   [: [: TIMEOUT-RC@ ;] CMD:WITH-COMMAND ;] E-PROC-TIMEOUT TTHROWSQ
   [: [: TIMEOUT-RUN-RC ;] CMD:WITH-COMMAND ;] E-PROC-TIMEOUT TTHROWSQ
   [: RUN-OK ;] CMD:WITH-COMMAND
   [: RUN-FAILS ;] CMD:WITH-COMMAND
   [: [: RUN-TIMEOUT ;] CMD:WITH-COMMAND ;] E-PROC-TIMEOUT TTHROWSQ
   [: SPAWN-FAILS ;] CMD:WITH-COMMAND
   [: REJECTED-KEEPS ;] CMD:WITH-COMMAND
   CWD
   [: [: CWD-MISSING ;] CMD:WITH-COMMAND ;] E-PROC-PATH TTHROWSQ
   CWD-EMPTY-TEXT
   CWD-FILE-TEXT
   [: [: BAD-ENV-NAME ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: [: NUL-ENV-NAME ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: [: BAD-ENV-ENTRY ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: [: BAD-UNSET-NAME ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: [: NUL-UNSET-NAME ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: [: NEGATIVE-UNSET ;] CMD:WITH-COMMAND ;] E-PROC-ENV TTHROWSQ
   [: NUL-REJECTED ;] CMD:WITH-COMMAND
   [: NUL-ENV-REJECTED ;] CMD:WITH-COMMAND
   [: BOTH-STREAMS ;] CMD:WITH-COMMAND
   IN-FILL
   [: BIG-STDIN ;] CMD:WITH-COMMAND
   [: MANY-ARGS ;] CMD:WITH-COMMAND
   [: MANY-ENTRIES ;] CMD:WITH-COMMAND
   [: NESTED ;] CMD:WITH-COMMAND
   FD-PLACEMENT
   TWO-TASKS
   LATE-DEFAULT
   LOCK-HELD
   HALTED-TASK
   HALTED-CAPTURE
   RUNAWAY-FREED
   [: REAPED-DEATH ;] [: GT-CLEANUP ;] finally
   [: LEFTOVER ;] CMD:WITH-COMMAND
   HALTED-REAPED
   T-REPORT
   s" process-command-test: ok" type cr ;

;package

CMD-TEST:MAIN
