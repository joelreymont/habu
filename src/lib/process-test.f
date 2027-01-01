\ process-test.f -- focused tests for src/lib/process.f.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/memory.f src/lib/fs.f src/lib/fs-mutate.f src/lib/process.f src/lib/process-argv.f src/lib/process-test.f
\ Off on Windows: every case uses POSIX signals, fork, fcntl or /bin programs.
HB-TARGET-WINDOWS? 0= [if]

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/process.f
require src/lib/process-tree.f
require src/lib/os-process.f
require src/lib/process-fork.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-command.f           \ CMD runs `id -u` for PROCESS:EUID
require src/lib/signal.f
require src/lib/task.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/test/subject.f
require src/lib/test/subject-report.f
require src/lib/spawn.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/fd.f
require src/lib/test/fd-limit.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f
require src/lib/time.f

variable PT-R
variable PT-W
variable PT-IN-R
variable PT-IN-W
variable PT-OUT-R
variable PT-OUT-W
variable PT-ROOT-U
variable PT-CAPTURE-OK-U
variable PT-CAPTURE-LONG-U
variable PT-CAPTURE-HANG-U
variable PT-CAPTURE-ERR-LONG-U
variable PT-CAPTURE-FALSE-U
variable PT-CAPTURE-EOF-U
variable PT-TERM-MARKER-U
variable PT-RUN-IN-U
variable PT-RUN-OUT-U
variable PT-FORK-CELL
create PT-BUF 32 allot
create PT-OUT 32 allot
create PT-ERR 32 allot
PATH-CAP 1 + constant PT-PWD-CAP     \ a working directory and its line end
create PT-PWD-OUT PT-PWD-CAP allot
create PT-ROOT-BUF PATH-CAP allot
create PT-CAPTURE-OK-BUF PATH-CAP allot
create PT-CAPTURE-LONG-BUF PATH-CAP allot
create PT-CAPTURE-HANG-BUF PATH-CAP allot
create PT-CAPTURE-ERR-LONG-BUF PATH-CAP allot
create PT-CAPTURE-FALSE-BUF PATH-CAP allot
create PT-CAPTURE-EOF-BUF PATH-CAP allot
create PT-TERM-MARKER-BUF PATH-CAP allot
create PT-RUN-IN-BUF PATH-CAP allot
create PT-RUN-OUT-BUF PATH-CAP allot

2 constant PT-ENOENT
300 constant PT-SHORT-TIMEOUT-MS
-9966 constant E-PT-TICK      \ thrown by this file's ticks
-9967 constant E-PT-LOOK      \ thrown by this file's look
-9969 constant E-PT-SINK      \ thrown by this file's sink

: PT-COPY! ( str ^u8 ^n -- ) {: s:str dst:^ lenp:^ :}
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN lenp ! ;

: PT-PATH! ( str str ^u8 ^n -- ) {: ps:str ns:str dst:^ lenp:^ :}
   ps ns dst FS:JOIN-PATH lenp ! ;

: PT-ROOT ( -- str )
   PT-ROOT-BUF PT-ROOT-U @ >str ;

: PT-CAPTURE-OK ( -- str )
   PT-CAPTURE-OK-BUF PT-CAPTURE-OK-U @ >str ;

: PT-CAPTURE-LONG ( -- str )
   PT-CAPTURE-LONG-BUF PT-CAPTURE-LONG-U @ >str ;

: PT-CAPTURE-HANG ( -- str )
   PT-CAPTURE-HANG-BUF PT-CAPTURE-HANG-U @ >str ;

: PT-CAPTURE-ERR-LONG ( -- str )
   PT-CAPTURE-ERR-LONG-BUF PT-CAPTURE-ERR-LONG-U @ >str ;

: PT-CAPTURE-FALSE ( -- str )
   PT-CAPTURE-FALSE-BUF PT-CAPTURE-FALSE-U @ >str ;

: PT-CAPTURE-EOF ( -- str )
   PT-CAPTURE-EOF-BUF PT-CAPTURE-EOF-U @ >str ;

: PT-TERM-MARKER ( -- str )
   PT-TERM-MARKER-BUF PT-TERM-MARKER-U @ >str ;

: PT-RUN-IN ( -- str )
   PT-RUN-IN-BUF PT-RUN-IN-U @ >str ;

: PT-RUN-OUT ( -- str )
   PT-RUN-OUT-BUF PT-RUN-OUT-U @ >str ;

: PT-CAPTURE>N ( result<pcap:captured,pcap:failed> -- n n n )   \ outn errn code (0 on clean exit)
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE  {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

: PT-ROOT! ( -- )
   s" habu-process" FS:MKTEMP-DIR PT-ROOT-BUF PT-ROOT-U PT-COPY! ;

: PT-PATHS! ( -- )
   PT-ROOT s" capture-ok.f" PT-CAPTURE-OK-BUF PT-CAPTURE-OK-U PT-PATH!
   PT-ROOT s" capture-long.f" PT-CAPTURE-LONG-BUF PT-CAPTURE-LONG-U PT-PATH!
   PT-ROOT s" capture-hang.f" PT-CAPTURE-HANG-BUF PT-CAPTURE-HANG-U PT-PATH!
   PT-ROOT s" capture-err-long.f" PT-CAPTURE-ERR-LONG-BUF PT-CAPTURE-ERR-LONG-U PT-PATH!
   PT-ROOT s" capture-false.f" PT-CAPTURE-FALSE-BUF PT-CAPTURE-FALSE-U PT-PATH!
   PT-ROOT s" capture-eof.f" PT-CAPTURE-EOF-BUF PT-CAPTURE-EOF-U PT-PATH!
   PT-ROOT s" term-marker" PT-TERM-MARKER-BUF PT-TERM-MARKER-U PT-PATH!
   PT-ROOT s" run-in" PT-RUN-IN-BUF PT-RUN-IN-U PT-PATH!
   PT-ROOT s" run-out" PT-RUN-OUT-BUF PT-RUN-OUT-U PT-PATH! ;

: PT-WRITE-SCRIPT ( str str -- ) {: path:str src:str :}
   path src FS:WRITE-ALL
   path FS:CLEANUP+ ;

: PT-WRITE-SCRIPTS ( -- )
   PT-CAPTURE-OK s\" 111 emit 117 emit 116 emit create E 101 c, 114 c, 114 c, 2 E 3 >str write drop s\q \q 7 die" PT-WRITE-SCRIPT
   PT-CAPTURE-LONG s" 97 emit 98 emit 99 emit 100 emit 101 emit 102 emit" PT-WRITE-SCRIPT
   PT-CAPTURE-HANG s" : HANG ( -- ) begin again ; HANG" PT-WRITE-SCRIPT
   PT-CAPTURE-ERR-LONG s" create E 97 c, 98 c, 99 c, 100 c, 101 c, 102 c, 2 E 6 >str write drop" PT-WRITE-SCRIPT
   PT-CAPTURE-FALSE s\" s\q \q 1 die" PT-WRITE-SCRIPT
   PT-CAPTURE-EOF s" create O 111 c, 107 c, 1 O 2 >str write drop 1 close 2 close : HANG ( -- ) begin again ; HANG" PT-WRITE-SCRIPT ;

: PT-PREPARE ( -- )
   FS:CLEANUP-RESET
   PT-ROOT!
   PT-ROOT FS:CLEANUP-DIR+
   PT-PATHS!
   PT-WRITE-SCRIPTS
   PT-TERM-MARKER FS:CLEANUP+             \ the stay and plain cases leave it
   PT-RUN-IN FS:CLEANUP+
   PT-RUN-OUT FS:CLEANUP+ ;

: PT-CLEANUP ( -- )
   FS:CLEANUP-RUN
   PT-ROOT FS:EXISTS? TFALSE ;

: PT-RUN-HB-SCRIPT ( str ^u8 n ^u8 n n -- n n n )
   {: script:str out:^ outcap err:^ errcap timeout :}
   PROC-ARGV-RESET
   script  PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ out outcap >LEN err errcap >LEN timeout >MS RUN-ARGV-CAPTURE
   PT-CAPTURE>N ;

: PT-RUN-HB-SCRIPT-OUTCOME ( str ^u8 n ^u8 n n -- len len PROCESS:ending )
   {: script:str out:^ outcap err:^ errcap timeout :}
   PROC-ARGV-RESET
   script  PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ out outcap >LEN err errcap >LEN timeout >MS RUN-ARGV-CAPTURE-OUTCOME ;

: PT-RUN-CAPTURE ( str ^u8 n ^u8 n n -- n n n )
   {: path:str out:^ outcap err:^ errcap timeout :}
   path out outcap >LEN err errcap >LEN timeout >MS PROCESS:RUN-CAPTURE
   PT-CAPTURE>N ;

: PT-READ ( n -- n )
   PT-BUF 32 SPAN:MAKE read ;

: TEST-SPAWN-FAIL ( -- )
   s" /no/such/habu-process-test" -1 >FD -1 >FD -1 >FD PROCESS:SPAWN-IO drop ;

: TEST-SPAWN-MISSING ( -- )
   [: TEST-SPAWN-FAIL ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code E-PROC-SPAWN T=
   PROCESS:ERRNO PT-ENOENT T=
   t s" cannot start `/no/such/habu-process-test`" STR:STARTS-WITH? TTRUE ;

\ A process is never its own child, so the wait fails whatever launched it;
\ a wait on any child blocks under a launcher that leaves one, as caffeinate.
: TEST-WAIT-BAD ( -- )
   getpid >PID PROCESS:WAIT drop ;

: TEST-POLL-WAIT ( -- )
   PT-R @ 1 >MS PROCESS:POLL-IN-OR-TIMEOUT drop ;

: TEST-PATHZ ( -- )
   s" /usr/bin/true" PROCESS:PATHZ dup ZLEN 13 T=
   13 + c@ 0 T=
   s" /usr/bin/true" PROCESS:RUN-RC MATCH result
     ok  OF 0 T= ENDOF                          \ true exits clean -> ok(0)
     err OF drop 1 0 T= ENDOF                    \ unexpected failure
   ;MATCH
   s" /usr/bin/false" PROCESS:RUN-RC MATCH result
     ok  OF drop 1 0 T= ENDOF                     \ unexpected clean exit
     err OF 1 T= ENDOF                             \ false exits 1 -> err(1)
   ;MATCH ;

\ A child is alive until it is reaped, and pid 1 is alive though only root may
\ signal it; pid 0, which kill reads as the caller's group, names no process.
: TEST-SPAWN-WAIT ( -- )
   s" /usr/bin/true" -1 >FD -1 >FD -1 >FD PROCESS:SPAWN-IO {: p:pid :}
   p PROCESS:ALIVE? TTRUE
   p PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   p PROCESS:ALIVE? TFALSE
   1 >PID PROCESS:ALIVE? TTRUE
   0 >PID PROCESS:ALIVE? TFALSE
   TEST-SPAWN-MISSING ;

: TEST-PROC-WAIT-RC ( -- )
   s" /usr/bin/false" -1 >FD -1 >FD -1 >FD PROCESS:SPAWN-IO
   PROCESS:WAIT PROCESS:STATUS>RC RC>N 1 T= ;

: PT-FORK-EXIT ( n -- )
   s" " swap die ;

: TEST-PROC-FORK-WAIT ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if
      PT-R @ close
      PT-W @ s" f" write 1 <> if 2 PT-FORK-EXIT then
      PT-W @ close
      0 PT-FORK-EXIT
   then
   PT-W @ close
   PT-R @ TIME:FOREVER PROCESS:POLL-IN COUNT>N 1 T=
   PT-R @ PT-READ 1 T=
   PT-BUF c@ 102 T=
   pid >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   PT-R @ close ;

: TEST-PROC-FORK-COW ( -- )
   7 PT-FORK-CELL !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if
      9 PT-FORK-CELL !
      0 PT-FORK-EXIT
   then
   pid >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   PT-FORK-CELL @ 7 T= ;

\ open-rd opens close-on-exec: a forked child that execs a shell leaves the
\ descriptor behind, so the shell's `test ! -e /dev/fd/N` exits 0.
: TEST-PROC-FORK-EXEC-OPEN-RD ( -- )
   s" /dev/null" FS:>PATHZ open-rd {: fd:n :}
   fd 0 < if E-FS-OPEN throw then
   SB-RESET  s" test ! -e /dev/fd/" SB-APPEND  fd FMT:SB-INT
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   SB$ PROC-ARGV+
   s" /bin/sh" PROC-ARGV-PREPARE {: path:^ argv:^ :}
   PROC-ARGV-N @ COUNT>N 1+ >IDX PROC-ARGV-SLOT {: envp:^ :}
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if
      path argv envp execve drop
      127 PT-FORK-EXIT
   then
   PROC-ARGV-RESET
   fd close
   s" open-rd: a forked child's exec does not keep the descriptor" T-LABEL
   pid >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T= ;

: TEST-PROC-WAIT-OUTCOME-EXIT ( -- )
   s" /usr/bin/false" -1 >FD -1 >FD -1 >FD PROCESS:SPAWN-IO PROCESS:WAIT
   MATCH PROCESS:status
     exited OF 1 T= ENDOF                           \ /usr/bin/false -> exited 1
     signaled OF drop 1 0 T= ENDOF
   ;MATCH ;

: TEST-PROC-WAIT-OUTCOME-SIGNAL ( -- )
   PROC-ARGV-RESET
   s" -c"  PROC-ARGV+
   s" kill -TERM $$"  PROC-ARGV+
   s" /bin/sh" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO PROCESS:WAIT
   MATCH PROCESS:status
     exited OF drop 1 0 T= ENDOF
     signaled OF 15 T= ENDOF                        \ SIGTERM death -> signaled 15
   ;MATCH ;

: TEST-PROC-OUTCOME>RC ( -- )
   7 PROCESS-ENDING:EXITED PROCESS:ENDING>RC RC>N 7 T=
   PROCESS:SIGKILL PROCESS-ENDING:SIGNALED PROCESS:ENDING>RC RC>N 137 T=      \ a deliberate kill
   [: PROCESS-ENDING:TIMEOUT PROCESS:ENDING>RC drop ;] E-PROC-TIMEOUT TTHROWSQ ;   \ a deadline

\ Negative checked regression: an ending does not compare with `=`.
: TEST-PROC-OUTCOME-TYPES ( -- )
   s" PTN3 ( PROCESS:ending PROCESS:ending -- bool ) =" CHECK-QUIET-CANDIDATE! 0 T= ;

\ A signal-killed child's rc is 128+sig, never a masked rc 0.
: TEST-PROC-WAIT-SIGNAL-RC ( -- )
   PROC-ARGV-RESET
   s" -c"  PROC-ARGV+
   s" kill -KILL $$"  PROC-ARGV+
   s" /bin/sh" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO
   PROCESS:WAIT PROCESS:STATUS>RC RC>N 137 T= ;   \ SIGKILL -> 128+9

: TEST-WAIT-FAIL ( -- )
   [: TEST-WAIT-BAD ;] E-PROC-WAIT TTHROWSQ ;

: TEST-PIPE ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-R @ FD:FD-CLOEXEC!
   PT-W @ FD:FD-CLOEXEC!
   PT-R @ 0 >MS PROCESS:POLL-IN COUNT>N 0 T=
   PT-W @ s" x" write 1 T=
   PT-R @ 100 >MS PROCESS:POLL-IN COUNT>N 1 T=
   PT-R @ PT-READ 1 T=
   PT-R @ close
   PT-W @ close ;

: TEST-WRITE-CLOSED-PIPE-NOSIGPIPE ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-W @ FD:FD-NOSIGPIPE!
   PT-R @ close
   PT-W @ s" 12345678901234567890123456789012" write -1 T=
   PT-W @ close ;

\ O_NONBLOCK is $800 on Linux and 4 on macOS, and F_SETFL drops a bit the host
\ does not know without saying so, so the only honest proof that PROCESS:NONBLOCK!
\ armed anything is the flag read back.
: PT-NONBLOCK-ARMED? ( fd -- bool ) {: fd :}
   fd FD>N FD:F-GETFL 0 fcntl {: flags :}
   flags 0 < if 0 0= 0= exit then
   flags FD:O-NONBLOCK and FD:O-NONBLOCK = ;


\ PROCESS:NONBLOCK! arms the descriptor, read back from its flags.
: TEST-PROC-NONBLOCK-ARMED ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-W @ PROCESS:NONBLOCK!
   PT-W @ PT-NONBLOCK-ARMED? TTRUE
   PT-R @ close
   PT-W @ close ;


: TEST-POLL-TIMEOUT ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   [: TEST-POLL-WAIT ;] E-PROC-TIMEOUT TTHROWSQ
   PT-R @ close
   PT-W @ close ;

: TEST-POLL-TWO ( -- )
   FD:PIPE-PAIR {: a-r:fd a-w:fd :}
   FD:PIPE-PAIR {: b-r:fd b-w:fd :}
   a-r FD:POLLIN 0 >IDX PROCESS:PFD-AT!
   b-r FD:POLLIN 1 >IDX PROCESS:PFD-AT!
   [: 2 20 >MS PROCESS:POLL drop ;] E-PROC-TIMEOUT TTHROWSQ
   b-w FD>N s" b" write 1 T=
   2 1000 >MS PROCESS:POLL COUNT>N 1 T=
   1 >IDX PROCESS:PFD-REVENTS FD:POLLIN and FD:POLLIN T=
   0 >IDX PROCESS:PFD-REVENTS 0 T=
   a-w FD>N s" a" write 1 T=
   2 TIME:FOREVER PROCESS:POLL COUNT>N 2 T=
   5 2 ?do PROCESS:NO-FD >FD 0 i >IDX PROCESS:PFD-AT! loop
   5 0 >MS PROCESS:POLL COUNT>N 2 T=
   a-r FD>N close  a-w FD>N close  b-r FD>N close  b-w FD>N close ;

: TEST-RUN-ARGV-CAPTURE-EXACT-CAP ( -- )
   PT-CAPTURE-OK PT-OUT 3 PT-ERR 3 TIME:FOREVER MS>N PT-RUN-HB-SCRIPT 7 T= 3 T= 3 T=
   PT-OUT 3 >str s" out" T$=
   PT-ERR 3 >str s" err" T$= ;

: TEST-RUN-CAPTURE-TRUNCATED ( -- )
   s" /usr/bin/yes" PT-OUT 3 PT-ERR 32 TIME:FOREVER MS>N PT-RUN-CAPTURE 2drop drop ;

: TEST-RUN-ARGV-CAPTURE-TRUNCATED ( -- )
   PT-CAPTURE-LONG PT-OUT 3 PT-ERR 32 TIME:FOREVER MS>N PT-RUN-HB-SCRIPT 2drop drop ;

: TEST-RUN-ARGV-CAPTURE-TIMEOUT ( -- )
   PT-CAPTURE-HANG PT-OUT 32 PT-ERR 32 PT-SHORT-TIMEOUT-MS PT-RUN-HB-SCRIPT 2drop drop ;

: TEST-RUN-ARGV-CAPTURE-ERR-TRUNCATED ( -- )
   PT-CAPTURE-ERR-LONG PT-OUT 32 PT-ERR 3 TIME:FOREVER MS>N PT-RUN-HB-SCRIPT 2drop drop ;

: TEST-RUN-CAPTURE-FALSE ( -- )
   s" /usr/bin/false" PT-OUT 32 PT-ERR 32 TIME:FOREVER MS>N PT-RUN-CAPTURE 1 T= 0 T= 0 T= ;

: TEST-RUN-ARGV-CAPTURE-FALSE ( -- )
   PT-CAPTURE-FALSE PT-OUT 32 PT-ERR 32 TIME:FOREVER MS>N PT-RUN-HB-SCRIPT 1 T= 0 T= 0 T= ;

: TEST-RUN-ARGV-CAPTURE-OUTCOME-EXIT ( -- )
   PT-CAPTURE-FALSE PT-OUT 32 PT-ERR 32 TIME:FOREVER MS>N PT-RUN-HB-SCRIPT-OUTCOME
   {: outu:len erru:len oc :}
   PT-CAPTURE-FALSE PT-OUT outu LEN>N >str PT-ERR erru LEN>N >str oc 1 T-ENDING-EXITED=
   erru LEN>N 0 T= outu LEN>N 0 T= ;

: TEST-RUN-ARGV-CAPTURE-OUTCOME-TIMEOUT ( -- )
   PT-CAPTURE-HANG PT-OUT 32 PT-ERR 32 PT-SHORT-TIMEOUT-MS PT-RUN-HB-SCRIPT-OUTCOME
   T-ENDING-TIMEOUT LEN>N 0 T= LEN>N 0 T=
   PROCESS:CAPTURE-ENDING T-ENDING-TIMEOUT ;             \ derived getter agrees

\ The child writes all its output, "ok", in one write, so stdout holds all of it
\ once it holds a byte. The deadline starts only then, without a bound on the
\ wait: a host may start or run the child late, and a missing write hangs here.
: PT-EOF-START ( -- )
   PROC-ARGV-RESET
   PT-CAPTURE-EOF PROC-ARGV+
   [: ENGINE-CANDIDATE:PATH$ PROC-ARGV-PREPARE
      TIME:FOREVER PROCESS:CAPTURE-BEGIN
      PROC-SPAWN-ARGV-CAPTURE ;]
   [: PROC-ARGV-RESET ;] finally
   PROCESS:OUT-R @ >FD TIME:FOREVER PROCESS:POLL-IN COUNT>N 1 T=
   PT-SHORT-TIMEOUT-MS >MS PROCESS:CAPTURE-DEADLINE! ;

\ The child closes its output pipes and never ends: only the deadline ends the
\ capture.
: PT-RUN-EARLY-EOF ( -- )
   PT-EOF-START
   PT-OUT 32 >LEN PT-ERR 32 >LEN PROCESS:RUN-CAPTURE-LOOP
   PROCESS:CAPTURE-FINISH-RC PT-CAPTURE>N drop 2drop ;

: TEST-CAPTURE-EARLY-EOF ( -- )
   s" capture: a child that closes its output early ends at the deadline" T-LABEL
   [: PT-RUN-EARLY-EOF ;] E-PROC-TIMEOUT TTHROWSQ
   PROCESS:OUT-LEN @ 2 T= PT-OUT 2 >str s" ok" T$=
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:OUT-R @ PROCESS:NO-FD T= PROCESS:ERR-R @ PROCESS:NO-FD T=
   PT-EOF-START
   PT-OUT 32 >LEN PT-ERR 32 >LEN PROCESS:RUN-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING
   T-ENDING-TIMEOUT LEN>N 0 T= LEN>N 2 T=
   PT-OUT 2 >str s" ok" T$=
   PROCESS:PID @ PROCESS:NO-PID T= ;

\ Signal-death capture: the reap path derives signaled(sig) from the raw wait
\ status alone -- no stored pair. The API return and the derived getter agree.
: TEST-RUN-ARGV-CAPTURE-OUTCOME-SIGNAL ( -- )
   s" /bin/sh -c kill -KILL $$" {: cmd:str :}
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s" kill -KILL $$" PROC-ARGV+
   s" /bin/sh" PT-OUT 32 >LEN PT-ERR 32 >LEN TIME:FOREVER RUN-ARGV-CAPTURE-OUTCOME
   {: outu:len erru:len oc :}
   cmd PT-OUT outu LEN>N >str PT-ERR erru LEN>N >str oc PROCESS:SIGKILL T-ENDING-SIGNALED=
   erru LEN>N 0 T= outu LEN>N 0 T=
   cmd PT-OUT outu LEN>N >str PT-ERR erru LEN>N >str PROCESS:CAPTURE-ENDING PROCESS:SIGKILL T-ENDING-SIGNALED= ;

\ A deliberately tiny deadline proves that capture reports a timeout. The child
\ never ends: the ok fixture finishes in about 9 ms on this host, so a race
\ against a 10 ms deadline measures the engine's boot time and goes red whenever
\ the child wins.
: PT-STARVED-CAPTURE ( -- )
   PROC-ARGV-RESET
   PT-CAPTURE-HANG PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ PT-OUT 32 >LEN PT-ERR 32 >LEN 10 >MS RUN-ARGV-CAPTURE
   PT-CAPTURE>N drop drop drop ;

: TEST-STARVED-TIMEOUT ( -- )
   [: PT-STARVED-CAPTURE ;] E-PROC-TIMEOUT TTHROWSQ ;

\ This process's open descriptors, one name each in byte order: /dev/fd lists
\ them on Linux and macOS, and its own listing's descriptor shows in every list.
1024 constant PT-FDS-CAP
create PT-FDS-BEFORE PT-FDS-CAP allot
create PT-FDS-AFTER PT-FDS-CAP allot

: PT-FDS ( ^u8 -- str ) {: buf:^ :}
   buf s" /dev/fd" buf PT-FDS-CAP FS-LIST:NAMES >str ;

\ More input than a pipe holds (64 KiB): /bin/sleep never reads it, so the
\ capture's stdin stays open with its stdout, stderr and exit watch until the
\ deadline kills the child. The deadline races nothing: sleep never ends first.
262144 constant PT-FD-IN-CAP
create PT-FD-IN PT-FD-IN-CAP allot

: PT-FD-KILLED ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+
   s" /bin/sleep" PT-FD-IN PT-FD-IN-CAP >str PT-OUT 32 >LEN PT-ERR 32 >LEN 10 >MS
   RUN-ARGV-STDIN-CAPTURE-OUTCOME T-ENDING-TIMEOUT 2drop ;

: TEST-RUN-CAPTURE-FD-CLEANUP ( -- )
   s" capture: a capture that ends closes every descriptor it opened" T-LABEL
   PT-FDS-BEFORE PT-FDS {: before:str :}
   PROC-ARGV-RESET
   s" /usr/bin/true" PT-OUT 32 >LEN PT-ERR 32 >LEN TIME:FOREVER RUN-ARGV-CAPTURE
   PT-CAPTURE>N 0 T= 0 T= 0 T=
   PT-FDS-AFTER PT-FDS before T$=
   s" capture: a killed capture closes every descriptor it opened" T-LABEL
   PT-FD-KILLED
   PT-FDS-AFTER PT-FDS before T$=
   T-LABEL-CLEAR ;

: TEST-RUN-IO-CAT ( -- )
   FD:PIPE-PAIR PT-IN-W ! PT-IN-R !
   FD:PIPE-PAIR PT-OUT-W ! PT-OUT-R !
   PT-IN-W @ s" cat-in" write 6 T=
   PT-IN-W @ close
   s" /bin/cat" PT-IN-R @ PT-OUT-W @ -1 >FD PROCESS:RUN-IO-RC MATCH result
     ok  OF 0 T= ENDOF                          \ cat exits clean -> ok(0)
     err OF drop 1 0 T= ENDOF                    \ signaled/nonzero -> unexpected failure
   ;MATCH
   PT-IN-R @ close
   PT-OUT-W @ close
   PT-OUT-R @ PT-READ 6 T=
   PT-BUF 6 >str s" cat-in" T$=
   PT-OUT-R @ close ;

: TEST-RUN-IO-FALSE ( -- )                          \ /usr/bin/false exits 1 -> err(1)
   s" /usr/bin/false" -1 >FD -1 >FD -1 >FD PROCESS:RUN-IO-RC MATCH result
     ok  OF drop 1 0 T= ENDOF                     \ unexpected clean exit
     err OF 1 T= ENDOF                             \ false exits 1 -> err(1)
   ;MATCH ;

\ Both arms of the capture result, a real child per arm: a clean exit matches
\ ok(captured) with the two lengths; a nonzero exit matches err(failed) with the
\ same lengths and the code.
: TEST-RUN-CAPTURE-RESULT-OK ( -- )                 \ /bin/pwd exits clean -> ok(captured)
   s" /bin/pwd" PT-PWD-OUT PT-PWD-CAP >LEN PT-ERR 32 >LEN TIME:FOREVER PROCESS:RUN-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N 0 > TTRUE  e LEN>N 0 T= ENDOF
     err OF PCAP-FAILED:UNMAKE 2drop drop 1 0 T= ENDOF                \ pwd must exit clean
   ;MATCH ;

: TEST-RUN-CAPTURE-RESULT-ERR ( -- )                \ /usr/bin/false exits 1 -> err(failed,code=1)
   s" /usr/bin/false" PT-OUT 32 >LEN PT-ERR 32 >LEN TIME:FOREVER PROCESS:RUN-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE 2drop 1 0 T= ENDOF                  \ false must not exit clean
     err OF PCAP-FAILED:UNMAKE {: o:len e:len c:rc :} o LEN>N 0 T=  e LEN>N 0 T=  c RC>N 1 T= ENDOF
   ;MATCH ;

\ Negative checked regression: the ok arm cannot leak the failed payload.
: TEST-RUN-CAPTURE-RESULT-TYPES ( -- )
   s" PTC3 ( result<pcap:captured,pcap:failed> -- pcap:captured ) MATCH result ok OF ENDOF err OF ENDOF ;MATCH" CHECK-QUIET-CANDIDATE! 0 T= ;

: TEST-PROC-READ-HIGH-LEN ( -- )
   33 PT-CAPTURE-OK-U !
   PT-R PT-OUT 32 >LEN PT-CAPTURE-OK-U PROCESS:READ-STREAM ;

8 constant PT-Z-CAP
create PT-Z PT-Z-CAP allot

: TEST-ZCOPY-EXACT ( -- )
   s" a copy fits when its bytes and NUL fit the destination" T-LABEL
   s" 1234567" PT-Z PT-Z-CAP >LEN PROCESS:ZCOPY ZLEN 7 T= ;

: TEST-ZCOPY-FULL ( -- )
   s" 12345678" PT-Z PT-Z-CAP >LEN PROCESS:ZCOPY drop ;

100 constant PT-HOLD-MS                  \ a window the held child outlasts
$100000000 constant PT-PID-WRAP          \ 2^32: what a C int pid_t drops
1000 constant PT-LONGEST-SLACK-MS        \ room for the later mono-ns read the wait makes
1 constant PT-NOT-A-CHILD                \ init or launchd: waitpid answers ECHILD

variable PT-WAIT-PID
variable PT-HOLD-PID                     \ the held child
variable PT-HOLD-IN                      \ its stdin's write end: closing it releases the child
variable PT-HOLD-OUT                     \ the read end its stdout and stderr share
variable PT-WAIT-OVER                    \ true once the main thread's wait has returned

\ A child of /bin/sh running the script, on the test's own stdio.
: PT-SH ( str -- pid )
   {: s:str :}
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s PROC-ARGV+
   s" /bin/sh" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO ;

: PT-HOLD-SCRIPT ( -- str )
   s" exec >&- 2>&-; read x; exit 5" ;

\ A child that closes stdout and stderr at once, then lives until its stdin
\ closes, and exits 5. Every pipe end is close-on-exec, so the child holds only
\ the copies on its fds 0, 1 and 2: EOF at the read end means it closed both.
: PT-HOLD ( -- )
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   in-r FD:FD-CLOEXEC!  in-w FD:FD-CLOEXEC!  out-r FD:FD-CLOEXEC!  out-w FD:FD-CLOEXEC!
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   PT-HOLD-SCRIPT PROC-ARGV+
   s" /bin/sh" in-r out-w out-w PROC-SPAWN-ARGV-IO PID>N PT-HOLD-PID !
   in-r FD>N close
   out-w FD>N close
   in-w FD>N PT-HOLD-IN !
   out-r FD>N PT-HOLD-OUT ! ;

: PT-HOLD-RELEASE ( -- )
   PT-HOLD-IN @ close ;

\ What one read at the shared end takes once it is readable: 0 is EOF.
: PT-HOLD-EOF ( -- n )
   PT-HOLD-OUT @ >FD TIME:FOREVER PROCESS:POLL-IN COUNT>N 1 T=
   PT-HOLD-OUT @ PT-READ ;

\ The pid and the window as plain cells, so a case can name any value.
: PT-WAIT-AT ( n n -- PROCESS:ending )
   {: pid:n ms:n :}
   pid >PID ms >MS PROCESS:WAIT-BOUNDED ;

: PT-WAIT-HOLD ( n -- PROCESS:ending )
   PT-HOLD-PID @ swap PT-WAIT-AT ;

\ The held child's exit, read once it is released.
: PT-HOLD-EXITED= ( PROCESS:ending -- )
   {: oc :}
   PT-HOLD-SCRIPT s" " s" " oc 5 T-ENDING-EXITED= ;

: PT-TIMEOUT? ( PROCESS:ending -- bool )
   MATCH PROCESS:ending
     exited OF drop 0 0= 0= ENDOF
     signaled OF drop 0 0= 0= ENDOF
     timeout OF 0 0= ENDOF
   ;MATCH ;

\ ms 0, one probe a turn, after the release: the first probe that finds the exit
\ answers it. A wait that read its deadline before it probed would answer timeout
\ every turn, and this would never return.
: PT-HOLD-REAP-AT-ZERO ( -- PROCESS:ending )
   begin
      0 PT-WAIT-HOLD {: oc :}
      oc PT-TIMEOUT? 0= if oc exit then
      1 >MS TASK:SLEEP
   again ;

: PT-WAIT-AGAIN ( -- )
   PT-WAIT-PID @ PT-HOLD-MS PT-WAIT-AT drop ;

\ The first window whose nanoseconds carry mono-ns past the largest cell. The
\ wait reads mono-ns after this does, so its own bound is no larger.
: PT-PAST-CELL-MS ( -- n )
   MEM-MAX-N mono-ns - TIME:NS-PER-MS / 1 + ;

\ About the longest window with an end: a case waiting for an exit passes it.
: PT-LONGEST-MS ( -- n )
   PT-PAST-CELL-MS PT-LONGEST-SLACK-MS - ;

\ Exit 0, exit 7 and SIGTERM, each read exactly; a reaped pid is no child of
\ ours any more.
: TEST-WAIT-BOUNDED-STATUS ( -- )
   s" exit 0" PT-SH {: child:pid :}
   child PID>N PT-WAIT-PID !
   child PT-LONGEST-MS >MS PROCESS:WAIT-BOUNDED {: oc0 :}
   s" exit 0" s" " s" " oc0 0 T-ENDING-EXITED=
   [: PT-WAIT-AGAIN ;] E-PROC-WAIT TTHROWSQ
   s" exit 7" PT-SH PT-LONGEST-MS >MS PROCESS:WAIT-BOUNDED {: oc7 :}
   s" exit 7" s" " s" " oc7 7 T-ENDING-EXITED=
   s" kill -TERM $$" PT-SH PT-LONGEST-MS >MS PROCESS:WAIT-BOUNDED {: ocs :}
   s" kill -TERM $$" s" " s" " ocs 15 T-ENDING-SIGNALED= ;

\ The run's evidence line for the EOF case.
: PT-HOLD-EVIDENCE ( n n PROCESS:ending -- )
   {: eof:n waited:n oc :}
   s" wait-bounded: read " type eof FMT:.INT
   s"  at EOF; ms 0 -> timeout; ms " type PT-HOLD-MS FMT:.INT
   s"  -> timeout after " type waited TIME:NS-PER-MS / FMT:.INT
   s"  ms; released, ms 0 -> rc " type oc PROCESS:ENDING>RC RC>N FMT:.INT cr ;

\ EOF is not exit. The held child has closed stdout and stderr, yet ms 0 probes
\ once and a 100 ms window waits it out, each answering timeout and taking
\ nothing; released, it exits 5 to us, so the pid stayed ours throughout.
: TEST-WAIT-BOUNDED-EOF ( -- )
   PT-HOLD
   PT-HOLD-EOF {: eof:n :}
   0 PT-WAIT-HOLD {: probed :}
   mono-ns {: started:n :}
   PT-HOLD-MS PT-WAIT-HOLD {: held :}
   mono-ns started - {: waited:n :}
   PT-HOLD-RELEASE
   PT-HOLD-REAP-AT-ZERO {: done :}
   PT-HOLD-OUT @ close
   eof 0 T=
   probed T-ENDING-TIMEOUT
   held T-ENDING-TIMEOUT
   waited PT-HOLD-MS TIME:NS-PER-MS * >= TTRUE
   done PT-HOLD-EXITED=
   eof waited done PT-HOLD-EVIDENCE ;

\ Rejected before any waitpid, while the held child lives: pids 0 and -1, a pid
\ whose low 32 bits are the child's and one whose C int is minus the child's,
\ its process group. A window of 0 has passed: it answers a timeout.
\ Released, the child still exits 5 to us.
: TEST-WAIT-BOUNDED-REJECTIONS ( -- )
   PT-HOLD
   [: 0 PT-HOLD-MS PT-WAIT-AT drop ;] E-PROC-WAIT TTHROWSQ
   [: -1 PT-HOLD-MS PT-WAIT-AT drop ;] E-PROC-WAIT TTHROWSQ
   [: PT-HOLD-PID @ PT-PID-WRAP + PT-HOLD-MS PT-WAIT-AT drop ;] E-PROC-WAIT TTHROWSQ
   [: PT-PID-WRAP PT-HOLD-PID @ - PT-HOLD-MS PT-WAIT-AT drop ;] E-PROC-WAIT TTHROWSQ
   0 PT-WAIT-HOLD T-ENDING-TIMEOUT
   PT-HOLD-RELEASE
   PT-LONGEST-MS PT-WAIT-HOLD {: done :}
   PT-HOLD-OUT @ close
   done PT-HOLD-EXITED= ;

TASK:MIN-STACK TASK:TASK PT-RELEASER

HB-TARGET-LINUX? [if]
: PT-WAITING? ( -- bool ) TEST-WAIT:MAIN-ASLEEP? ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is in: the release may come before the wait.
: PT-WAITING? ( -- bool ) true ;
[then]

\ Asleep, the main thread has probed the held child and found time left; a
\ wait that returned early is released too, so its test fails and does not hang.
: PT-RELEASE-WORK ( -- )
   [: PT-WAITING? PT-WAIT-OVER @ or ;] TEST-WAIT:POLL
   PT-HOLD-RELEASE
   0 TASK:RETURN ;

\ A window with no end waits for the held child, released once the wait has
\ begun.
: TEST-WAIT-BOUNDED-FOREVER ( n -- )
   {: window:n :}
   PT-HOLD
   false PT-WAIT-OVER !
   ['] PT-RELEASE-WORK PT-RELEASER TASK:ACTIVATE
   window PT-WAIT-HOLD {: done :}
   true PT-WAIT-OVER !
   PT-RELEASER TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF throw ENDOF
   ;MATCH
   PT-HOLD-OUT @ close
   done PT-HOLD-EXITED= ;

\ The bound is where the cell ends: the longest window with an end reaches
\ waitpid, which answers ECHILD for a pid that is no child of ours.
: TEST-WAIT-BOUNDED-EDGE ( -- )
   [: PT-NOT-A-CHILD PT-LONGEST-MS PT-WAIT-AT drop ;] E-PROC-WAIT TTHROWSQ ;

\ The deadline every capture, poll and signal wait derives has no end for a
\ negative window and for the first window past the cell, rather than wrapping
\ to a deadline already gone.
: TEST-DEADLINE-PAST-CELL ( -- )
   -1 >MS TIME:DEADLINE MEM-MAX-N T=
   PT-PAST-CELL-MS >MS TIME:DEADLINE MEM-MAX-N T= ;

: PT-LEFT-NONE ( n -- ) TIME:LEFT MS>N 0 T= ;

\ The least cell less the clock would wrap to a deadline far ahead.
: TEST-LEFT-PASSED ( -- )
   mono-ns 1- PT-LEFT-NONE
   mono-ns PT-LEFT-NONE
   0 PT-LEFT-NONE
   MEM-MAX-N negate 1- PT-LEFT-NONE ;

: TEST-LEFT-FOREVER ( -- )
   MEM-MAX-N TIME:LEFT MS>N -1 T=
   MEM-MAX-N 1- TIME:LEFT MS>N {: left:n :}
   left 0 > left MEM-MAX-N < and TTRUE ;

\ Read after LEFT, the clock is past any deadline LEFT answered 0 for.
: PT-LEFT-AHEAD ( n -- )
   mono-ns + {: deadline:n :}
   deadline TIME:LEFT MS>N 0= mono-ns deadline < and TFALSE ;

: TEST-LEFT-PART-MS ( -- )
   1 PT-LEFT-AHEAD
   TIME:NS-PER-MS 2 / PT-LEFT-AHEAD
   TIME:NS-PER-MS 1- PT-LEFT-AHEAD
   TIME:NS-PER-MS PT-LEFT-AHEAD ;

\ Cut down to whole milliseconds, a wait for what is left of a 3 ms window
\ wakes before its deadline in most rounds.
: PT-LEFT-REACHED? ( -- bool )
   3 >MS TIME:DEADLINE {: deadline:n :}
   1 deadline PROCESS:POLL-RESTART drop
   mono-ns deadline >= ;

: TEST-WAIT-REACHES-DEADLINE ( -- )
   PROCESS:NO-FD >FD 0 PROCESS:PFD!
   0 10 0 ?do PT-LEFT-REACHED? 0= if 1+ then loop 0 T= ;

\ A window of 0 has passed: POLL-IN polls once, ready only for a byte already
\ in the pipe.
: TEST-POLL-IN-PASSED ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-R @ 0 >MS PROCESS:POLL-IN COUNT>N 0 T=
   PT-W @ s" x" write 1 T=
   PT-R @ 0 >MS PROCESS:POLL-IN COUNT>N 1 T=
   PT-R @ close
   PT-W @ close ;

\ TIME:FOREVER waits for the byte a child writes after about 100 ms.
: TEST-POLL-IN-FOREVER ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:FD-CLOEXEC!  w FD:FD-CLOEXEC!
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s" sleep 0.1; printf x" PROC-ARGV+
   s" /bin/sh" -1 >FD w -1 >FD PROC-SPAWN-ARGV-IO {: pid:pid :}
   w FD>N close
   r TIME:FOREVER PROCESS:POLL-IN COUNT>N 1 T=
   pid PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   r FD>N close ;

\ A child's stdio end may be close-on-exec, and one above 2 may be unmarked: the
\ spawn keeps each on its stdio number and closes the source in the child.
256 constant PT-SPAWN-ERR-CAP            \ room for cat's complaint on a red run
create PT-SPAWN-ERR PT-SPAWN-ERR-CAP allot

\ Same number: the child program closes its fd 0, opens the capture's stdin pipe
\ there and runs /bin/cat on it (test/process-stdin-zero-child.f). A spawn that
\ left the close-on-exec flag on fd 0 hands cat a closed stdin.
: TEST-SPAWN-SAME-NUMBER ( -- )
   s" test/process-stdin-zero-child.f" PT-OUT 32 PT-SPAWN-ERR PT-SPAWN-ERR-CAP
   TIME:FOREVER MS>N PT-RUN-HB-SCRIPT {: outn errn code :}
   s" spawn-stdio: same-number stdin: rc " type code FMT:.INT
   s"  out " type PT-OUT outn >str type
   s"  err " type PT-SPAWN-ERR errn >str type cr
   code 0 T=
   errn 0 T=
   PT-OUT outn >str s" stdin-zero" T$= ;

: PT-UNMARKED-SCRIPT ( -- str )
   s" exec >&-; read x" ;

\ Unmarked source: the stdout pipe's write end sits above 2 without
\ close-on-exec. The child closes its stdout and lives on reading stdin, so the
\ read end sees EOF only if the spawn closed the source in the child. The kill
\ and the signal it answers prove the child was alive at EOF.
: TEST-SPAWN-UNMARKED-SOURCE ( -- )
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   FD:PIPE-PAIR {: out-r:fd out-w:fd :}
   in-r FD:FD-CLOEXEC!  in-w FD:FD-CLOEXEC!  out-r FD:FD-CLOEXEC!
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   PT-UNMARKED-SCRIPT PROC-ARGV+
   s" /bin/sh" in-r out-w -1 >FD PROC-SPAWN-ARGV-IO {: child:pid :}
   in-r FD>N close
   out-w FD>N close
   out-r TIME:FOREVER PROCESS:POLL-IN COUNT>N {: ready:n :}
   ready 1 = if out-r FD>N PT-READ else -1 then {: got:n :}
   child PROCESS:SIGKILL PROCESS:KILL-RAW RC>N {: killed:n :}
   child PROCESS:WAIT PROCESS:STATUS>ENDING {: oc :}
   in-w FD>N close
   out-r FD>N close
   s" spawn-stdio: unmarked source: fd " type out-w FD>N FMT:.INT
   s"  ready " type ready FMT:.INT
   s"  read " type got FMT:.INT cr
   out-w FD>N 2 > TTRUE
   ready 1 T=
   got 0 T=
   killed 0 T=
   PT-UNMARKED-SCRIPT s" " s" " oc PROCESS:SIGKILL T-ENDING-SIGNALED= ;

\ Stands in for a spawn whose request is rejected.
: PT-REJECTED-SPAWN ( -- pid )
   E-PROC-PATH throw ;

\ Rejected once CAPTURE-NULL-INPUT has opened the child's stdin, as the
\ RUN-CAPTURE spawns' requests are.
: PT-NULL-THROWING-CAPTURE ( -- )
   TIME:FOREVER PROCESS:CAPTURE-BEGIN
   [: PROCESS:CAPTURE-NULL-INPUT drop PT-REJECTED-SPAWN ;]
   PROCESS:CAPTURE-ADOPT-SPAWN ;

\ Rejected with STDIN-CAPTURE-BEGIN's stdin pipe open at both ends.
: PT-STDIN-THROWING-CAPTURE ( -- )
   TIME:FOREVER PROCESS:STDIN-CAPTURE-BEGIN
   [: PT-REJECTED-SPAWN ;] PROCESS:CAPTURE-ADOPT-SPAWN ;

: TEST-CAPTURE-SPAWN-THROWS ( -- )
   PT-FDS-BEFORE PT-FDS {: before:str :}
   s" capture: a rejected spawn closes its null stdin and output pipes" T-LABEL
   [: PT-NULL-THROWING-CAPTURE ;] E-PROC-PATH TTHROWSQ
   PT-FDS-AFTER PT-FDS before T$=
   s" capture: a rejected spawn closes its stdin and output pipes" T-LABEL
   [: PT-STDIN-THROWING-CAPTURE ;] E-PROC-PATH TTHROWSQ
   PT-FDS-AFTER PT-FDS before T$=
   T-LABEL-CLEAR ;

\ Stands in for PROC-FORK:RAW when the host has no process to give.
: PT-FORKLESS-CAPTURE ( -- )
   TIME:FOREVER PROCESS:CAPTURE-BEGIN
   [: PROCESS:NO-PID >PID ;] PROCESS:CAPTURE-ADOPT-SPAWN ;

: PT-NO-FD-CAPTURE ( -- )
   s" /usr/bin/true" PT-OUT 32 PT-ERR 32 TIME:FOREVER MS>N
   PT-RUN-CAPTURE drop 2drop ;

\ The text E-PROC-SPAWN states from the quotation.
: PT-SPAWN-TEXT ( [ -- ] -- str )
   catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code E-PROC-SPAWN T=
   t ;

\ The quotation can open no descriptor: its E-PROC-SPAWN states the step, then
\ the host's reason for the errno ERRNO keeps.
: PT-STARVED ( [ -- ] str -- ) {: body step:str :}
   FD-LIMIT:SOFT {: saved:n :}
   0 FD-LIMIT:SOFT!
   body PT-SPAWN-TEXT {: t:str :}
   saved FD-LIMIT:SOFT!
   PROCESS:ERRNO FS:EMFILE T=
   t step STR:STARTS-WITH? TTRUE
   t FS:EMFILE FS:ERRNO$ STR:ENDS-WITH? TTRUE ;

\ With a descriptor limit of 0 the capture's first pipe cannot open: the child
\ never starts, and nothing the capture opened stays open.
: TEST-CAPTURE-SETUP-REJECTED ( -- )
   s" capture: a pipe that cannot open states its cause" T-LABEL
   [: PT-NO-FD-CAPTURE ;] s" cannot open a pipe to a child: " PT-STARVED
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:OUT-R @ PROCESS:NO-FD T=  PROCESS:OUT-W @ PROCESS:NO-FD T= ;

: TEST-CAPTURE-FORK-FAILED ( -- )
   s" capture: a failed fork states it" T-LABEL
   [: PT-FORKLESS-CAPTURE ;] PT-SPAWN-TEXT
   s" cannot start a child: the fork failed" T$=
   PROCESS:OUT-R @ PROCESS:NO-FD T=  PROCESS:OUT-W @ PROCESS:NO-FD T= ;

\ test/process-term-child.f removes the marker only in its SIGTERM answer.
10000 constant PT-TERM-GRACE-MS          \ src/lib/process.f END-GRACE-MS
5 constant PT-READY-U                    \ the child's `ready`

\ A capture of the child in mode, with no deadline. A child that ends before
\ `ready` fails the case without a throw, so the case still kills it.
: PT-TERM-START ( str -- ) {: mode:str :}
   PT-TERM-MARKER s" marker" FS:WRITE-ALL
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   s" test/process-term-child.f" PROC-ARGV+
   s" --" PROC-ARGV+
   PT-TERM-MARKER PROC-ARGV+
   mode PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ PROC-ARGV-PREPARE {: pathz:^ argv:^ :}
   TIME:FOREVER PROCESS:CAPTURE-BEGIN
   pathz argv PROC-SPAWN-ARGV-CAPTURE
   PROCESS:OUT-R @ >FD TIME:FOREVER PROCESS:POLL-IN COUNT>N
   {: ready:n :}
   ready 1 = if PROCESS:OUT-R @ PT-BUF PT-READY-U SPAN:MAKE read else -1 then
   PT-READY-U T= ;

: PT-TERM-KILL ( -- )
   PROCESS:KILL-CAPTURE
   PROCESS:CLOSE-ALL-CAPTURE-FDS ;

: PT-SINCE-MS ( n -- n )
   mono-ns swap - TIME:NS-PER-MS / ;

: PT-TERM-ENDED= ( str n -- ) {: what:str sig:n :}
   what s" " s" " PROCESS:CAPTURE-ENDING sig T-ENDING-SIGNALED= ;

: TEST-KILL-CAPTURE-ASKS ( -- )
   s" exit" PT-TERM-START
   PT-TERM-KILL
   s" kill-capture: a child that catches SIGTERM" SIGNAL:SIGTERM PT-TERM-ENDED=
   s" kill-capture: the child's answer removed the marker" T-LABEL
   PT-TERM-MARKER FS:EXISTS? TFALSE ;

: PT-TERM-RUN-LATE ( -- )
   PT-SHORT-TIMEOUT-MS >MS PROCESS:CAPTURE-DEADLINE!
   PT-OUT 32 >LEN PT-ERR 32 >LEN PROCESS:RUN-CAPTURE-LOOP ;

\ RUN-CAPTURE's loop, past its deadline.
: TEST-CAPTURE-DEADLINE-ASKS ( -- )
   s" exit" PT-TERM-START
   [: PT-TERM-RUN-LATE ;] E-PROC-TIMEOUT TTHROWSQ
   s" capture deadline: a child that catches SIGTERM"
   SIGNAL:SIGTERM PT-TERM-ENDED=
   s" capture deadline: the child's answer removed the marker" T-LABEL
   PT-TERM-MARKER FS:EXISTS? TFALSE ;

: TEST-KILL-CAPTURE-GRACE ( -- )
   s" stay" PT-TERM-START
   mono-ns {: t0:n :}
   PT-TERM-KILL
   t0 PT-SINCE-MS {: ms:n :}
   s" kill-capture: a child that catches SIGTERM and stays"
   PROCESS:SIGKILL PT-TERM-ENDED=
   s" kill-capture: a staying child is held for the grace bound" T-LABEL
   ms PT-TERM-GRACE-MS >= TTRUE ;

\ The grace follows only a SIGTERM, which would end this child as SIGTERM: a
\ SIGKILL ending shows it was not held.
: TEST-KILL-CAPTURE-PLAIN ( -- )
   s" plain" PT-TERM-START
   PT-TERM-KILL
   s" kill-capture: a child that does not catch SIGTERM is not held"
   PROCESS:SIGKILL PT-TERM-ENDED= ;

\ PROCESS:RUN: each of a child's fds 0, 1 and 2 chosen.
: PT-PIPE ( ^u8 n -- PROCESS:stdio ) SPAN:MAKE PROCESS-STDIO:PIPE ;

: PT-SH-REQUEST ( str -- PROCESS:request ) {: script:str :}
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   script PROCESS:ARG ;

\ The exit code, or -1 for a child a signal ended.
: PT-EXITED ( PROCESS:status -- n )
   MATCH PROCESS:status
     exited OF ENDOF
     signaled OF drop -1 ENDOF
   ;MATCH ;

: TEST-RUN-PIPES ( -- )
   s" /bin/cat" PROCESS:NEW
   s" chosen" dup STR:DATA swap STR:LEN PT-PIPE PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   s" run: pipes on all three streams" T-LABEL
   e LEN>N 0 T=
   PT-OUT o LEN>N >str s" chosen" T$=
   code 0 T= ;

HB-TARGET-LINUX? [if]
\ Whether the SigIgn line a script prints holds SIGPIPE: signal 13 is the mask's
\ bit 12, the low bit of the hex digit 20 bytes into the line.
: PT-SIGPIPE-IGNORED? ( str -- bool )
   PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   code 0 T=
   e LEN>N 0 T=
   o LEN>N 25 T=
   PT-OUT 7 >str s" SigIgn:" T$=
   PT-OUT 20 + c@ dup 97 >= if 87 else 48 then -
   1 and 0<> ;

: TEST-SPAWN-SIGPIPE-DEFAULT ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD:FD-NOSIGPIPE!
   r FD>N close  w FD>N close
   s" spawn: this process ignores SIGPIPE" T-LABEL
   s" grep SigIgn /proc/$PPID/status" PT-SIGPIPE-IGNORED? TTRUE
   s" spawn: its child starts with SIGPIPE at its default" T-LABEL
   s" grep SigIgn /proc/$$/status" PT-SIGPIPE-IGNORED? TFALSE ;

\ SIGPIPE set back to its default after a hold: the next hold ignores it
\ again, so the write fails and the process lives.
: TEST-WRITE-CLOSED-PIPE-AFTER-DEFAULT ( -- )
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-W @ FD:FD-NOSIGPIPE!
   13 OS-PROCESS:DEFAULT-SIGNAL 0 T=
   PT-W @ FD:FD-NOSIGPIPE!
   PT-R @ close
   PT-W @ s" x" write -1 T=
   PT-W @ close ;

\ SIGPIPE caught by the program: a hold leaves its handler in place, and
\ RELEASE then restores its default.
: TEST-HOLD-KEEPS-SIGPIPE-CATCH ( -- )
   SIGNAL:INIT
   13 SIGNAL:CATCH
   FD:PIPE-PAIR PT-W ! PT-R !
   PT-W @ FD:FD-NOSIGPIPE!
   s" hold: a caught SIGPIPE is not ignored" T-LABEL
   13 SIGNAL:IGNORED? TFALSE
   PT-R @ close
   PT-W @ close
   SIGNAL:RELEASE drop ;

TASK:MIN-STACK TASK:TASK PT-PIPE-HOLDER
variable PT-ROUND-GO
variable PT-ROUND-DONE
variable PT-LOST
variable PT-SPIN
1000 constant PT-ROUNDS

: PT-SPIN-FOR ( n -- ) 0 ?do 1 PT-SPIN +! loop ;

\ Round k's hold, once the main task has set SIGPIPE back to its default.
: PT-HOLD-ROUND ( n -- ) {: k:n :}
   begin PT-ROUND-GO atomic@ k = until
   PT-W @ FD:FD-NOSIGPIPE!
   k PT-ROUND-DONE atomic! ;

: PT-HOLD-ROUNDS ( -- )
   PT-ROUNDS 0 ?do i 1+ PT-HOLD-ROUND loop
   0 TASK:RETURN ;

\ SIGPIPE back at its default, the holder's hold races SIGNAL:CATCH 13; once
\ both are done the handler must still be SIGPIPE's action.
: PT-CATCH-ROUND ( n -- ) {: k:n :}
   13 OS-PROCESS:DEFAULT-SIGNAL drop
   k PT-ROUND-GO atomic!
   k 63 and PT-SPIN-FOR
   13 SIGNAL:CATCH
   begin PT-ROUND-DONE atomic@ k = until
   13 OS-PROCESS:SIGNAL-IGNORED? 0<> if 1 PT-LOST +! then ;

\ A hold on another task never replaces a handler set while it ran.
: TEST-HOLD-RACE-KEEPS-SIGPIPE-CATCH ( -- )
   SIGNAL:INIT
   FD:PIPE-PAIR PT-W ! PT-R !
   0 PT-ROUND-GO ! 0 PT-ROUND-DONE ! 0 PT-LOST !
   ['] PT-HOLD-ROUNDS PT-PIPE-HOLDER TASK:ACTIVATE
   PT-ROUNDS 0 ?do i 1+ PT-CATCH-ROUND loop
   PT-PIPE-HOLDER TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF throw ENDOF
   ;MATCH
   s" hold: no racing hold ignores a caught SIGPIPE" T-LABEL
   PT-LOST @ 0 T=
   PT-R @ close
   PT-W @ close
   SIGNAL:RELEASE drop ;
[then]
HB-TARGET-LINUX? 0= [if]
\ On macOS FD:FD-NOSIGPIPE! flags the descriptor, leaving SIGPIPE's action alone.
: TEST-SPAWN-SIGPIPE-DEFAULT ( -- ) ;
: TEST-WRITE-CLOSED-PIPE-AFTER-DEFAULT ( -- ) ;
: TEST-HOLD-KEEPS-SIGPIPE-CATCH ( -- ) ;
: TEST-HOLD-RACE-KEEPS-SIGPIPE-CATCH ( -- ) ;
[then]

: TEST-RUN-STDOUT-CAPACITY ( -- )
   s" printf abcdef" PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 3 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-STDERR-CAPACITY ( -- )
   s" printf abcdef >&2" PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 32 PT-PIPE PT-ERR 3 PT-PIPE PROCESS:RUN
   PT-EXITED drop 2drop ;

\ 70000 bytes outgrow a pipe's 64 KiB buffer: a child left unread never
\ exits, and one killed answers a signal, not its own status.
: PT-HEAD ( ^u8 n -- PROCESS:stdio ) SPAN:MAKE PROCESS-STDIO:HEAD ;
70006 constant PT-HEAD-WROTE
122 constant PT-UNTOUCHED                \ z, past the span

: TEST-RUN-STDOUT-HEAD ( -- )
   PT-UNTOUCHED PT-OUT 3 + c!
   s" printf abcdef; head -c 70000 /dev/zero; exit 7" PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 3 PT-HEAD PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   s" run: head keeps stdout's first bytes and the child's status" T-LABEL
   o LEN>N 3 T=
   PT-OUT 3 >str s" abc" T$=
   PT-OUT 3 + c@ PT-UNTOUCHED T=
   PROCESS:OUT-LEN @ PT-HEAD-WROTE T=
   e LEN>N 0 T=
   code 7 T= ;

: TEST-RUN-STDERR-HEAD ( -- )
   PT-UNTOUCHED PT-ERR 3 + c!
   s" printf abcdef >&2; head -c 70000 /dev/zero >&2; exit 7" PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 32 PT-PIPE PT-ERR 3 PT-HEAD PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   s" run: head keeps stderr's first bytes and the child's status" T-LABEL
   e LEN>N 3 T=
   PT-ERR 3 >str s" abc" T$=
   PT-ERR 3 + c@ PT-UNTOUCHED T=
   PROCESS:ERR-LEN @ PT-HEAD-WROTE T=
   o LEN>N 0 T=
   code 7 T= ;

\ The fds of run-in, holding "kept", and of run-out, made empty.
: PT-RUN-FILES ( -- n n )
   PT-RUN-IN s" kept" FS:WRITE-ALL
   PT-RUN-OUT s" " FS:WRITE-ALL
   PT-RUN-IN FS:>PATHZ open-rd {: in:n :}
   in 0 < if E-FS-OPEN throw then
   PT-RUN-OUT FS:OPEN-APPEND-FD {: out:n :}
   in out ;

\ The request's FD 0 and 1 name the parent's in and out.
: PT-FILE-SLOTS ( PROCESS:request n n -- PROCESS:request ) {: in out :}
   0 >FD in >FD PROCESS:FD
   1 >FD out >FD PROCESS:FD ;

: PT-RUN-OUT$ ( -- str )
   PT-RUN-OUT PT-PWD-OUT PT-PWD-CAP FS:READ-ALL {: n:n :}
   PT-PWD-OUT n >str ;

: TEST-RUN-INHERIT-SLOT ( -- )
   PT-RUN-FILES {: in out :}
   s" /bin/cat" PROCESS:NEW in out PT-FILE-SLOTS
   PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   in close  out close
   s" run: inherit keeps the request's FD" T-LABEL
   o LEN>N 0 T=
   e LEN>N 0 T=
   PT-RUN-OUT$ s" kept" T$=
   code 0 T= ;

: TEST-RUN-NULL-SLOT ( -- )
   PT-RUN-FILES {: in out :}
   s" cat >&2; echo out; echo err >&2" PT-SH-REQUEST
   in out PT-FILE-SLOTS
   PROCESS-STDIO:NULL PROCESS-STDIO:NULL PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   in close  out close
   s" run: null overrides the request's FD" T-LABEL
   o LEN>N 0 T=
   PT-ERR e LEN>N >str s\" err\n" T$=
   PT-RUN-OUT$ STR:LEN 0 T=
   code 0 T= ;

\ FD 0 names in, closed, and FD 3 out. RUN rejects the request before a
\ capture pipe can take in's number, so the child never writes ran to out.
: PT-RUN-CLOSED-FD ( n n -- )
   {: in out :}
   s" printf ran >&3" PT-SH-REQUEST
   0 >FD in >FD PROCESS:FD
   3 >FD out >FD PROCESS:FD
   PROCESS-STDIO:INHERIT PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-CLOSED-FD ( -- )
   PT-RUN-FILES {: in out :}
   in close
   s" run: an FD naming a closed parent fd is rejected" T-LABEL
   [: in out PT-RUN-CLOSED-FD ;] E-PROC-SPAWN TTHROWSQ
   PROCESS:ERRNO FS:EBADF T=
   out close
   PT-RUN-OUT$ STR:LEN 0 T= ;

\ FD 1 names out: a child that ran would write ran there.
: PT-RUN-HEAD-STDIN ( n n -- ) {: in out :}
   s" printf ran" PT-SH-REQUEST in out PT-FILE-SLOTS
   PT-OUT 3 PT-HEAD PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-HEAD-STDIN ( -- )
   PT-RUN-FILES {: in out :}
   s" run: head as stdin is rejected before the child runs" T-LABEL
   [: in out PT-RUN-HEAD-STDIN ;] E-PROC-SPAWN TTHROWSQ
   PROCESS:ERRNO FS:EINVAL T=
   in close  out close
   PT-RUN-OUT$ STR:LEN 0 T= ;

: PT-SINK ( [ &str -- ] -- PROCESS:stdio ) PROCESS-STDIO:SINK ;

: PT-RUN-SINK-STDIN ( n n -- ) {: in out :}
   s" printf ran" PT-SH-REQUEST in out PT-FILE-SLOTS
   [: drop ;] PT-SINK PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-SINK-STDIN ( -- )
   PT-RUN-FILES {: in out :}
   [: in out PT-RUN-SINK-STDIN ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   s" run: sink as stdin is rejected before the child runs" T-LABEL
   code E-PROC-SPAWN T=
   PROCESS:ERRNO FS:EINVAL T=
   t s" cannot give a child's stdin a sink" STR:STARTS-WITH? TTRUE
   t s" head and sink" STR:CONTAINS? TTRUE
   in close  out close
   PT-RUN-OUT$ STR:LEN 0 T= ;

\ A stream whose every byte says its place: line k is k in seven digits and a
\ line end. Stdout's lines run from 0, stderr's from PT-SEQ-LINES.
131072 constant PT-SEQ-LINES             \ 1 MiB at 8 bytes a line
PT-SEQ-LINES 8 * constant PT-SEQ-LEN

: PT-SEQ-BYTE ( n -- u8 ) {: at:n :}
   at 7 and 7 = if 10 >U8 exit then
   at 8 /  6 at 7 and - 0 ?do 10 / loop  10 mod 48 + >U8 ;

variable PT-OUT-AT                       \ the place of stdout's next byte
variable PT-ERR-AT
variable PT-MISPLACED                    \ the bytes that differ from their place's
variable PT-EMPTIES                      \ the empty pieces

: PT-PLACE ( str ^n -- ) {: piece:str at:^ :}
   piece STR:LEN 0= if 1 PT-EMPTIES +! then
   piece STR:LEN 0 ?do
      piece STR:DATA i + c@  at @ i + PT-SEQ-BYTE  <> if
         1 PT-MISPLACED +!
      then
   loop
   piece STR:LEN at +! ;

: PT-PLACES-RESET ( -- )
   0 PT-OUT-AT !  PT-SEQ-LEN PT-ERR-AT !
   0 PT-MISPLACED !  0 PT-EMPTIES ! ;

: PT-PLACES= ( n n -- ) {: out:n err:n :}
   PT-OUT-AT @ out T=
   PT-ERR-AT @ PT-SEQ-LEN - err T=
   PT-MISPLACED @ 0 T=
   PT-EMPTIES @ 0 T= ;

: PT-OUT-SINK ( -- PROCESS:stdio ) [: PT-OUT-AT PT-PLACE ;] PT-SINK ;
: PT-ERR-SINK ( -- PROCESS:stdio ) [: PT-ERR-AT PT-PLACE ;] PT-SINK ;

\ Each stream outgrows its pipe's buffer, so neither seq ends unless both
\ are read.
: TEST-RUN-SINKS ( -- )
   PT-PLACES-RESET
   s" seq -f %07g 0 131071 & seq -f %07g 131072 262143 >&2; wait; exit 7"
   PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT-SINK PT-ERR-SINK PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   s" run: sinks are handed both streams whole and in order" T-LABEL
   PT-SEQ-LEN PT-SEQ-LEN PT-PLACES=
   PROCESS:OUT-LEN @ PT-SEQ-LEN T=
   PROCESS:ERR-LEN @ PT-SEQ-LEN T=
   o LEN>N 0 T=
   e LEN>N 0 T=
   code 7 T= ;

create PT-SEQ-IN PT-SEQ-LEN allot

\ The input outgrows both of cat's pipes, so cat takes the rest of it only as
\ the sink is handed what it wrote.
: TEST-RUN-SINK-CAT ( -- )
   PT-PLACES-RESET
   PT-SEQ-LEN 0 ?do i PT-SEQ-BYTE PT-SEQ-IN i + c! loop
   s" /bin/cat" PROCESS:NEW
   PT-SEQ-IN PT-SEQ-LEN PT-PIPE PT-OUT-SINK PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED {: o:len e:len code:n :}
   s" run: a sink is handed the answer to a piped stdin" T-LABEL
   PT-SEQ-LEN 0 PT-PLACES=
   o LEN>N 0 T=
   e LEN>N 0 T=
   code 0 T= ;

variable PT-PIECES                       \ the pieces handed so far
variable PT-SINK-PID                     \ the child that wrote the last one

: PT-SECOND-THROWS ( str -- )
   drop
   1 PT-PIECES +!
   PROCESS:PID @ PT-SINK-PID !
   PT-PIECES @ 2 = if s" the second piece" E-PT-SINK REASON:THROW then ;

\ The sleep holds the child past its output: only the throw ends it.
: PT-SINK-THROWN-RUN ( -- )
   s" seq -f %07g 0 131071; exec sleep 30" PT-SH-REQUEST
   PROCESS-STDIO:NULL [: PT-SECOND-THROWS ;] PT-SINK PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-SINK-THROW ( -- )
   0 PT-PIECES !  0 PT-SINK-PID !
   PT-FDS-BEFORE PT-FDS {: before:str :}
   [: PT-SINK-THROWN-RUN ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   s" run: a throw from a sink leaves with its code and text" T-LABEL
   code E-PT-SINK T=
   t s" the second piece" T$=
   PT-PIECES @ 2 T=
   s" run: a throw from a sink ends and reaps the child" T-LABEL
   PROCESS:PID @ PROCESS:NO-PID T=
   PT-SINK-PID @ 0 > TTRUE
   PT-SINK-PID @ >PID PROCESS:ALIVE? TFALSE
   s" run: a throw from a sink leaves no descriptor open" T-LABEL
   PT-FDS-AFTER PT-FDS before T$=
   T-LABEL-CLEAR ;

: TEST-RUN-CLOSED-STDIN ( -- )
   s\" require src/lib/process-closed-stdin.f\nPROCESS-CLOSED-STDIN:RUN"
   {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str ending :}
   s" run: a closed parent stdin stays closed in the child" T-LABEL
   out s" stdin-closed" T$=
   ending MATCH PROCESS:ending
     exited OF 0 T= ENDOF
     signaled OF drop 1 0 T= ENDOF
     timeout OF
        src out err SUBJECT:TIMED-OUT
     ENDOF
   ;MATCH ;

: PT-RUN-MISSING ( -- )
   s" /nonexistent/habu-run" PROCESS:NEW
   PROCESS-STDIO:NULL PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED drop 2drop ;

\ stdin's null device is the first descriptor the run opens.
: PT-RUN-NULL ( -- )
   s" /usr/bin/true" PROCESS:NEW
   PROCESS-STDIO:NULL PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   PT-EXITED drop 2drop ;

: TEST-RUN-NULL-STARVED ( -- )
   s" run: a null device that cannot open states its cause" T-LABEL
   [: PT-RUN-NULL ;] s" cannot open the null device for a child: " PT-STARVED ;

\ The capture's throw carries the text the spawn stated: the path and the
\ host's reason.
: TEST-RUN-MISSING ( -- )
   [: PT-RUN-MISSING ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   s" run: a missing program's throw states its cause" T-LABEL
   code E-PROC-SPAWN T=
   t s" cannot start `/nonexistent/habu-run`" STR:STARTS-WITH? TTRUE
   t PROCESS:ERRNO FS:ERRNO$ STR:CONTAINS? TTRUE ;

: TEST-RUN-EXIT-CODE ( -- )
   s" exit 3" PT-SH-REQUEST
   PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS:RUN
   PT-EXITED nip nip
   s" run: the child's exit code" T-LABEL
   3 T= ;

\ RUN-BOUNDED: the deadline ends a child that outlives it, its tree with it;
\ a child that exits before it answers its own ending.
200 constant PT-BOUND-MS
10000 constant PT-BOUND-WITHIN-MS      \ well short of the stand-in's 30 s

\ Whether pid has ended: no process has it, or its exit watch reads ready.
: PT-ENDED? ( n -- bool ) {: pid:n :}
   pid OS-PROCESS:WATCH {: w:n :}
   w PROCESS:ESRCH# negate = if true exit then
   w 0 < if E-PROC-OUTPUT throw then
   w >FD 0 >MS PROCESS:POLL-IN COUNT>N {: ready:n :}
   w close
   ready 1 = ;

\ The deadline's look waits for the grandchild's pid line, so the tree the
\ deadline ends holds the grandchild.
: PT-PID-WRITTEN ( -- )
   [: PT-RUN-OUT$ s\" \n" STR:ENDS-WITH? ;] TEST-WAIT:POLL ;

: PT-OUT-PID ( -- n )
   PT-RUN-OUT$ STR:TRIM STR:>NUMBER?
   MATCH option some OF ENDOF none OF -1 ENDOF ;MATCH ;

: PT-TIMED-OUT? ( PROCESS:ending -- bool )
   MATCH PROCESS:ending
     exited OF drop false ENDOF
     signaled OF drop false ENDOF
     timeout OF true ENDOF
   ;MATCH ;

\ The stand-in sleeps 30 s, its stdout the run-out file, where the shell
\ writes its background sleep's pid; that sleep outlasts the stand-in, so
\ only the tree's end ends it.
: PT-BOUNDED-SLEEP ( n n -- PROCESS:ending ) {: in out :}
   s" sleep 60 & echo $!; exec sleep 30" PT-SH-REQUEST
   in out PT-FILE-SLOTS
   PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT
   PT-BOUND-MS >MS PROCESS:RUN-BOUNDED {: o:len e:len ending :}
   ending ;

: PT-RUN-BOUNDED-TIMEOUT ( -- )
   PT-RUN-FILES {: in out :}
   TIME:MONO-NS {: start:n :}
   [: PT-PID-WRITTEN ;]
   [: in out PT-BOUNDED-SLEEP PT-TIMED-OUT?
      s" run-bounded: a child past the deadline answers timeout" T-LABEL
      TTRUE ;] PROCESS:WITH-DEADLINE-LOOK
   TIME:MONO-NS start - TIME:NS-PER-MS / {: spent:n :}
   in close  out close
   s" run-bounded: the deadline ends the child at once" T-LABEL
   spent PT-BOUND-WITHIN-MS < TTRUE
   PT-OUT-PID {: pid:n :}
   s" run-bounded: the deadline ends the child's grandchild" T-LABEL
   pid 0 > TTRUE
   pid PT-ENDED? TTRUE ;

: PT-RUN-BOUNDED-EXIT ( -- )
   s" exit 3" PT-SH-REQUEST
   PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT PROCESS-STDIO:INHERIT
   PT-BOUND-WITHIN-MS >MS PROCESS:RUN-BOUNDED {: o:len e:len ending :}
   s" run-bounded: an exit before the deadline answers its code" T-LABEL
   ending MATCH PROCESS:ending
     exited OF 3 T= ENDOF
     signaled OF drop 0 1 T= ENDOF
     timeout OF 0 1 T= ENDOF
   ;MATCH ;

: TEST-RUN-BOUNDED ( -- )
   PT-RUN-BOUNDED-TIMEOUT
   PT-RUN-BOUNDED-EXIT ;

\ The first piece ends the child, which is waiting on PT-LATE-W's pipe, and
\ passes the deadline once the child has exited: its second write is still
\ unread and its exit unheard as the sink returns.
variable PT-LATE-W
variable PT-LATE-BYTES                   \ the bytes handed so far

: PT-LATE-SINK ( str -- ) {: piece:str :}
   piece STR:LEN PT-LATE-BYTES +!
   PT-LATE-W @ 0 < if exit then
   PT-LATE-W @ close  -1 PT-LATE-W !
   [: PROCESS:PID @ PT-ENDED? ;] TEST-WAIT:POLL
   0 >MS PROCESS:CAPTURE-DEADLINE! ;

: TEST-RUN-SINK-LATE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N PT-LATE-W !  0 PT-LATE-BYTES !
   s" printf one; read x; printf two; exit 7" PT-SH-REQUEST 0 >FD r PROCESS:FD
   PROCESS-STDIO:INHERIT [: PT-LATE-SINK ;] PT-SINK PROCESS-STDIO:NULL
   TIME:FOREVER PROCESS:RUN-BOUNDED {: o:len e:len ending :}
   r FD>N close
   s" run-bounded: a child that ended while a sink ran past the deadline answers its exit"
   T-LABEL
   ending MATCH PROCESS:ending
      exited OF 7 T= ENDOF
      signaled OF drop 0 1 T= ENDOF
      timeout OF 0 1 T= ENDOF
   ;MATCH
   s" run-bounded: the sink is handed what that child wrote last" T-LABEL
   PT-LATE-BYTES @ 6 T=
   T-LABEL-CLEAR ;

\ A halt observed in the caller's code that takes a child's output, a sink or
\ a growing capture's room, ends the capture. The child sleeps on past the
\ output that called that code, so only the capture's end ends it.
: PT-HALT-SCRIPT$ ( -- str ) s" echo up; exec sleep 30" ;

variable PT-HALT-PID                     \ the child whose output was taken
variable PT-HALT-READY
TASK:MIN-STACK TASK:TASK PT-HALTEE

: PT-HALT-PARK ( -- )
   PROCESS:PID @ PT-HALT-PID !
   1 PT-HALT-READY atomic!
   begin TASK:PAUSE again ;

: PT-HALT-SINK ( -- )
   PT-HALT-SCRIPT$ PT-SH-REQUEST
   PROCESS-STDIO:NULL [: drop PT-HALT-PARK ;] PT-SINK PROCESS-STDIO:NULL
   PROCESS:RUN PT-EXITED drop 2drop ;

: PT-HALT-ROOM ( n -- ^u8 ) drop PT-HALT-PARK ;

: PT-HALT-GROWING ( -- )
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   PT-HALT-SCRIPT$ PROC-ARGV+
   s" /bin/sh" s" " [: PT-HALT-ROOM ;] PT-ERR 32 >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-GROWING-CAPTURE-OUTCOME PROCESS:ENDING>RC drop 2drop ;

: PT-HALTEE-DONE? ( -- bool ) PT-HALTEE TASK:DONE? ;

\ Halts a task running body once PT-HALT-PARK holds it.
: PT-HALTED ( [ -- ] -- ) {: body :}
   0 PT-HALT-READY !  0 PT-HALT-PID !
   PT-FDS-BEFORE PT-FDS {: before:str :}
   body PT-HALTEE TASK:ACTIVATE
   PT-HALT-READY 1 PT-HALTEE TEST-WAIT:FOR-CELL
   PT-HALTEE TASK:HALT
   [: PT-HALTEE-DONE? ;] TEST-WAIT:POLL
   PT-HALTEE TASK:JOIN MATCH result
      ok OF drop 1 0 T= ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   PT-HALT-PID @ 0 > TTRUE
   PT-HALT-PID @ >PID PROCESS:ALIVE? TFALSE
   PT-FDS-AFTER PT-FDS before T$=
   T-LABEL-CLEAR ;

: TEST-HALTED-TAKERS ( -- )
   s" halt: one seen in a sink ends the child and closes its pipes" T-LABEL
   ['] PT-HALT-SINK PT-HALTED
   s" halt: one seen in a growing capture's room ends the child and closes its pipes"
   T-LABEL
   ['] PT-HALT-GROWING PT-HALTED ;

\ WITH-TICK: the tick runs only while a capture's child runs, a period apart
\ at most often, and a throw from it ends the capture as a stop does.
50 constant PT-TICK-MS
variable PT-TICKS                        \ the ticks so far
variable PT-TICK-ORPHAN                  \ the ticks that found no live child
variable PT-TICK-PID                     \ the child the last tick saw
variable PT-TICK-W                       \ the ticked child's stdin write end, or -1
-1 PT-TICK-W !

\ The second tick closes PT-TICK-W, if open, so the ticked child sees EOF.
: PT-TICK ( -- )
   1 PT-TICKS +!
   PROCESS:PID @ PT-TICK-PID !
   PT-TICK-PID @ >PID PROCESS:ALIVE? 0= if 1 PT-TICK-ORPHAN +! then
   PT-TICKS @ 2 = PT-TICK-W @ 0 >= and if
      PT-TICK-W @ close
      -1 PT-TICK-W !
   then ;

\ The script's exit code, from a capture with no deadline.
: PT-SH-RUN ( str -- n )
   PT-SH-REQUEST
   PROCESS-STDIO:NULL PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED nip nip ;

\ A tick is due a period after the child starts and after each tick, so the
\ ticks times the period fit in the capture's time. The child is cat reading
\ a pipe the second tick closes: it exits once two ticks ran, however long
\ this process waits to be scheduled, and a missing tick leaves it running.
: PT-TICKED-RUN ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N PT-TICK-W !
   TIME:MONO-NS {: start:n :}
   s" exec cat" PT-SH-REQUEST 0 >FD r PROCESS:FD
   PROCESS-STDIO:INHERIT PT-OUT 32 PT-PIPE PT-ERR 32 PT-PIPE PROCESS:RUN
   PT-EXITED nip nip 0 T=
   TIME:MONO-NS start - TIME:NS-PER-MS / {: spent:n :}
   r FD>N close
   PT-TICKS @ {: ticks:n :}
   s" with-tick: a capture calls the tick, a period apart" T-LABEL
   ticks 2 >= TTRUE
   ticks PT-TICK-MS * spent <= TTRUE
   PT-TICK-ORPHAN @ 0 T= ;

: TEST-TICK-CALLED ( -- )
   0 PT-TICKS !
   0 PT-TICK-ORPHAN !
   [: PT-TICK ;] PT-TICK-MS >MS [: PT-TICKED-RUN ;] PROCESS:WITH-TICK ;

\ Throws once the child's two bytes are read.
: PT-TICK-THROW ( -- )
   PT-TICK
   PROCESS:OUT-LEN @ 2 = if E-PT-TICK throw then ;

: PT-THROWN-RUN ( -- )
   [: PT-TICK-THROW ;] PT-TICK-MS >MS
   [: s" printf ab; exec sleep 5" PT-SH-RUN drop ;] PROCESS:WITH-TICK ;

: TEST-TICK-THROW ( -- )
   0 PT-TICK-PID !
   [: PT-THROWN-RUN ;] catch {: code:n :}
   s" with-tick: a throw from the tick ends the capture" T-LABEL
   code E-PT-TICK T=
   PROCESS:OUT-LEN @ 2 T=
   PT-OUT 2 >str s" ab" T$=
   PROCESS:PID @ PROCESS:NO-PID T=
   PT-TICK-PID @ >PID PROCESS:ALIVE? TFALSE ;

: TEST-TICK-GONE ( -- )
   PT-TICKS @ {: ticks:n :}
   s" exec sleep 0.2" PT-SH-RUN 0 T=
   s" with-tick: a later capture calls no tick" T-LABEL
   PT-TICKS @ ticks T= ;

variable PT-NULL-FD                      \ /dev/null: every poll finds it readable
2500 constant PT-POLLED-MS               \ half the child's sleep

\ A poll through PROCESS on the capture's task, at every turn.
: PT-TICK-POLL ( -- )
   PT-NULL-FD @ 0 >MS PROCESS:POLL-IN drop ;

\ Stderr is ready at once and stdout never: a turn that read the tick's poll
\ as its own would block reading stdout past the deadline.
: PT-POLLED-RUN ( -- )
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s" printf e >&2; exec /bin/sleep 5" PROC-ARGV+
   s" /bin/sh" PT-OUT 32 >LEN PT-ERR 32 >LEN PT-SHORT-TIMEOUT-MS >MS
   RUN-ARGV-CAPTURE PT-CAPTURE>N drop drop drop ;

: PT-POLLED-TICK ( -- )
   [: PT-TICK-POLL ;] 0 >MS [: PT-POLLED-RUN ;] PROCESS:WITH-TICK ;

: TEST-TICK-POLLS ( -- )
   s" /dev/null" FS:>PATHZ open-rd PT-NULL-FD !
   PT-NULL-FD @ 0 < if E-FS-OPEN throw then
   TIME:MONO-NS {: start:n :}
   s" with-tick: a tick's own poll is not read as the capture's" T-LABEL
   [: PT-POLLED-TICK ;] E-PROC-TIMEOUT TTHROWSQ
   TIME:MONO-NS start - TIME:NS-PER-MS / PT-POLLED-MS < TTRUE
   PT-NULL-FD @ close ;

\ WITH-DEADLINE-LOOK: the look runs as the deadline passes, before the
\ capture ends the child, so DESCRIBE finds the child alive: R, S or D as the
\ host's load has it, never stopped or a zombie.
variable PT-LOOK-FD
variable PT-LOOK-PID                     \ the child the look saw

: PT-LOOK ( -- )
   PROCESS:PID @ PT-LOOK-PID !
   PT-LOOK-PID @ >PID PT-LOOK-FD @ >FD PROC-TREE:DESCRIBE ;

: PT-LOOKED-RUN ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+
   s" /bin/sleep" PT-OUT 32 >LEN PT-ERR 32 >LEN PT-SHORT-TIMEOUT-MS >MS
   RUN-ARGV-CAPTURE-OUTCOME T-ENDING-TIMEOUT 2drop ;

\ The look's line for the child up to its state: its pid, then this process
\ as its parent.
: PT-LOOK-LINE$ ( -- str )
   SB-RESET
   PT-LOOK-PID @ FMT:SB-INT  s"  " SB-APPEND
   getpid FMT:SB-INT  s"  " SB-APPEND
   SB$ ;

\ The state letter after PT-LOOK-LINE$ in text, 0 past its end.
: PT-LOOK-STATE ( str -- n ) {: text:str :}
   PT-LOOK-LINE$ STR:LEN {: at:n :}
   text STR:LEN at <= if 0 exit then
   text STR:DATA at + c@ ;

: TEST-DEADLINE-LOOK ( -- )
   PT-RUN-OUT s" " FS:WRITE-ALL
   PT-RUN-OUT FS:OPEN-APPEND-FD PT-LOOK-FD !
   0 PT-LOOK-PID !
   [: PT-LOOK ;] [: PT-LOOKED-RUN ;] PROCESS:WITH-DEADLINE-LOOK
   PT-LOOK-FD @ close
   PT-RUN-OUT$ {: text:str :}
   s" deadline-look: the look saw the capture's child" T-LABEL
   PT-LOOK-PID @ 0 > TTRUE
   s" deadline-look: the child's line names it alive" T-LABEL
   text PT-LOOK-LINE$ STR:STARTS-WITH? TTRUE
   s" RSD" text PT-LOOK-STATE STR:COUNT-CHAR 1 T=
   text s" /bin/sleep" STR:CONTAINS? TTRUE
   s" deadline-look: one line, the child's" T-LABEL
   text 10 STR:COUNT-CHAR 1 T=
   s" deadline-look: the capture then ended the child" T-LABEL
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:RC @ 128 PROCESS:SIGKILL + T= ;

variable PT-LOOKS                        \ the looks that ran

: PT-LOOK-THROW ( -- )
   1 PT-LOOKS +!
   E-PT-LOOK throw ;

: PT-LOOK-THROWN-RUN ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+
   s" /bin/sleep" PT-OUT 32 >LEN PT-ERR 32 >LEN PT-SHORT-TIMEOUT-MS >MS
   RUN-ARGV-CAPTURE PT-CAPTURE>N drop drop drop ;

: PT-LOOK-THROWN ( -- )
   [: PT-LOOK-THROW ;] [: PT-LOOK-THROWN-RUN ;] PROCESS:WITH-DEADLINE-LOOK ;

\ A look that throws, on a capture that throws at its deadline: the look runs
\ once, its throw is caught, and the capture throws its own E-PROC-TIMEOUT with
\ the child killed and reaped.
: TEST-DEADLINE-LOOK-THROW ( -- )
   0 PT-LOOKS !
   s" deadline-look: a look's throw leaves the capture's timeout and kill" T-LABEL
   [: PT-LOOK-THROWN ;] E-PROC-TIMEOUT TTHROWSQ
   PT-LOOKS @ 1 T=
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:RC @ 128 PROCESS:SIGKILL + T= ;

\ PROCESS:EUID is the id `id -u` prints; one that prints no number fails once.
: PT-ID-U ( CMD:command -- CMD:command )
   s" -u" CMD:ARG+
   s" /usr/bin/id" TIME:FOREVER 1 CMD:RUN
   CMD:OUT$ STR:TRIM STR:>NUMBER? MATCH option
      some OF PROCESS:EUID T= ENDOF
      none OF 1 0 T= ENDOF
   ;MATCH ;

: TEST-EUID ( -- )
   s" euid: PROCESS:EUID is the id `id -u` prints" T-LABEL
   [: PT-ID-U ;] CMD:WITH-COMMAND ;

: PROCESS-TEST-MAIN ( -- )
   T-RESET
   PT-PREPARE
   TEST-PATHZ
   TEST-SPAWN-WAIT
   TEST-PROC-WAIT-RC
   TEST-PROC-FORK-WAIT
   TEST-PROC-FORK-COW
   TEST-PROC-FORK-EXEC-OPEN-RD
   TEST-PROC-WAIT-OUTCOME-EXIT
   TEST-PROC-WAIT-OUTCOME-SIGNAL
   TEST-PROC-OUTCOME>RC
   TEST-PROC-OUTCOME-TYPES
   TEST-PROC-WAIT-SIGNAL-RC
   TEST-WAIT-FAIL
   TEST-WAIT-BOUNDED-STATUS
   TEST-WAIT-BOUNDED-EOF
   TEST-WAIT-BOUNDED-REJECTIONS
   TIME:FOREVER MS>N TEST-WAIT-BOUNDED-FOREVER
   PT-PAST-CELL-MS TEST-WAIT-BOUNDED-FOREVER
   TEST-WAIT-BOUNDED-EDGE
   TEST-DEADLINE-PAST-CELL
   TEST-LEFT-PASSED
   TEST-LEFT-FOREVER
   TEST-LEFT-PART-MS
   TEST-WAIT-REACHES-DEADLINE
   TEST-POLL-IN-PASSED
   TEST-POLL-IN-FOREVER
   TEST-SPAWN-SAME-NUMBER
   TEST-SPAWN-UNMARKED-SOURCE
   TEST-PIPE
   TEST-WRITE-CLOSED-PIPE-NOSIGPIPE
   TEST-WRITE-CLOSED-PIPE-AFTER-DEFAULT
   TEST-HOLD-KEEPS-SIGPIPE-CATCH
   TEST-HOLD-RACE-KEEPS-SIGPIPE-CATCH
   TEST-PROC-NONBLOCK-ARMED
   TEST-POLL-TIMEOUT
   TEST-POLL-TWO
   TEST-RUN-ARGV-CAPTURE-EXACT-CAP
   [: TEST-RUN-CAPTURE-TRUNCATED ;] E-PROC-STDOUT-CAPACITY TTHROWSQ
   [: TEST-RUN-ARGV-CAPTURE-TRUNCATED ;] E-PROC-STDOUT-CAPACITY TTHROWSQ
   [: TEST-RUN-ARGV-CAPTURE-TIMEOUT ;] E-PROC-TIMEOUT TTHROWSQ
   [: TEST-RUN-ARGV-CAPTURE-ERR-TRUNCATED ;] E-PROC-STDERR-CAPACITY TTHROWSQ
   TEST-RUN-CAPTURE-FALSE
   TEST-RUN-ARGV-CAPTURE-FALSE
   TEST-RUN-ARGV-CAPTURE-OUTCOME-EXIT
   TEST-RUN-ARGV-CAPTURE-OUTCOME-TIMEOUT
   TEST-CAPTURE-EARLY-EOF
   TEST-RUN-ARGV-CAPTURE-OUTCOME-SIGNAL
   TEST-STARVED-TIMEOUT
   TEST-RUN-CAPTURE-FD-CLEANUP
   TEST-CAPTURE-SPAWN-THROWS
   TEST-CAPTURE-SETUP-REJECTED
   TEST-CAPTURE-FORK-FAILED
   TEST-RUN-IO-CAT
   TEST-RUN-IO-FALSE
   TEST-RUN-CAPTURE-RESULT-OK
   TEST-RUN-CAPTURE-RESULT-ERR
   TEST-RUN-CAPTURE-RESULT-TYPES
   TEST-KILL-CAPTURE-ASKS
   TEST-CAPTURE-DEADLINE-ASKS
   TEST-KILL-CAPTURE-GRACE
   TEST-KILL-CAPTURE-PLAIN
   TEST-RUN-PIPES
   TEST-SPAWN-SIGPIPE-DEFAULT
   [: TEST-RUN-STDOUT-CAPACITY ;] E-PROC-STDOUT-CAPACITY TTHROWSQ
   [: TEST-RUN-STDERR-CAPACITY ;] E-PROC-STDERR-CAPACITY TTHROWSQ
   TEST-RUN-STDOUT-HEAD
   TEST-RUN-STDERR-HEAD
   TEST-RUN-INHERIT-SLOT
   TEST-RUN-NULL-SLOT
   TEST-RUN-CLOSED-FD
   TEST-RUN-HEAD-STDIN
   TEST-RUN-SINK-STDIN
   TEST-RUN-SINKS
   TEST-RUN-SINK-CAT
   TEST-RUN-SINK-THROW
   TEST-RUN-CLOSED-STDIN
   TEST-RUN-NULL-STARVED
   TEST-RUN-MISSING
   TEST-RUN-EXIT-CODE
   TEST-RUN-BOUNDED
   TEST-RUN-SINK-LATE
   TEST-HALTED-TAKERS
   TEST-TICK-CALLED
   TEST-TICK-GONE
   TEST-TICK-THROW
   TEST-TICK-GONE
   TEST-TICK-POLLS
   TEST-DEADLINE-LOOK
   TEST-DEADLINE-LOOK-THROW
   [: TEST-PROC-READ-HIGH-LEN ;] E-PROC-OUTPUT TTHROWSQ
   TEST-EUID
   TEST-ZCOPY-EXACT
   [: TEST-ZCOPY-FULL ;] E-PROC-OUTPUT TTHROWSQ
   PT-CLEANUP
   T-REPORT
   s" process-test: ok" type cr ;

\ process.f declares nothing outside its packages, so a program that loads it may name its own packages OUTCOME and ENDING.
package OUTCOME ;package
package ENDING ;package
PROCESS-TEST-MAIN
[then]
