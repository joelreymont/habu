\ process-tree-test.f - a walk the kernel rejects says so; a big tree dies whole,
\ and so does one that forks or sleeps uninterruptibly while it is stopped.
\ KILL-TREE decides who is in a tree from what the kernel answers, so a rejection
\ must never read as "nobody there". On macOS libproc answers a rejected listing
\ as empty and a rejected record as none; only errno tells them apart (measured:
\ a zombie or missing pid leaves ESRCH, a sandbox denial EPERM). The rejection
\ cases are macOS only: sandbox-exec makes the kernel reject.

\ Off on Windows: PROC-TREE walks libproc or /proc, and the cases spawn /bin/sh
\ and /bin/sleep.
HB-TARGET-WINDOWS? 0= [if]
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-pty-io.f
require src/lib/process-env.f
require src/lib/process-fork.f
require src/lib/engine-candidate.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-tree.f
require src/lib/fmt.f
require src/lib/ffi-abi.f
require src/lib/fd.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/arena.f
require src/lib/test/stderr.f
require src/lib/time.f
require src/lib/os-limit.f

package PROC-TREE-TEST

15 constant SIGTERM
19 constant SIGCONT-MACOS
1 constant CAPTURE-MS                \ passes long before the sleeper's 30 s
2 constant CAPTURES                  \ the capture walker's, each walking once
1 constant SUPERVISED                \ the pty walker's target
$4000 constant CAP

create OUT CAP allot
create ERR CAP allot
create SANDBOX PATH-CAP allot
variable VICTIM
variable TARGET

: KILLED-BY? ( PROCESS:status n -- bool ) {: sig:n :}
   MATCH PROCESS:status
      exited OF drop false ENDOF
      signaled OF sig = ENDOF
   ;MATCH ;

\ The walker is this file again with `walker` as its one argument, run under
\ sandbox-exec once denying process-info-listpids and once process-info-pidinfo.
\ It spawns a victim and asks KILL-TREE to end it, against a rejected listing
\ read as no children, a rejected record read as an ended process, and a throw
\ that leaves the named process stopped: KILL-TREE throws E-PROC-OUTPUT and the
\ victim dies of SIGKILL.
\ The victim is the walker's own child, so its pid is not handed on before the
\ walker reaps it. Whatever the walk did, the walker sends it SIGTERM and then
\ SIGCONT, which end it even if it was left stopped, and reaps it; a victim that
\ was not killed is then reaped as dead of SIGTERM.

: VICTIM-START ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+
   s" /bin/sleep" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO PID>N VICTIM ! ;

: VICTIM-KILL-TREE ( -- )
   VICTIM @ >PID PROC-TREE:KILL-TREE ;

: WALK ( -- )
   T-RESET
   VICTIM-START
   s" rejected: KILL-TREE throws E-PROC-OUTPUT" T-LABEL
   ['] VICTIM-KILL-TREE E-PROC-OUTPUT TTHROWS
   VICTIM @ >PID SIGTERM PROCESS:KILL-RAW drop
   VICTIM @ >PID SIGCONT-MACOS PROCESS:KILL-RAW drop
   s" rejected: the named process died of SIGKILL" T-LABEL
   VICTIM @ >PID PROCESS:WAIT PROCESS:SIGKILL KILLED-BY? TTRUE
   T-REPORT ;

\ The capture walker runs, under the listing denial, two captures of a sleeper
\ whose deadline passes, so each capture's early end walks a tree the kernel
\ will not list (src/lib/process.f PROCESS:KILL-CAPTURE). A walk that throws there
\ must not replace the capture's code: a capture past its deadline throws
\ E-PROC-TIMEOUT, one read as data answers the timeout outcome, each sleeper
\ dies of SIGKILL and is reaped, and stderr is one line per capture naming the
\ rejected walk's E-PROC-OUTPUT. A captured sleeper is the capture's to reap.
\ The walker's own capture buffers are free here: it captures nothing else.

: SLEEPER-ARGS ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+ ;

\ A sleeper captured past its deadline, which reaches no result.
: SLEEPER-CAPTURE ( -- )
   SLEEPER-ARGS
   s" /bin/sleep" OUT CAP >LEN ERR CAP >LEN CAPTURE-MS >MS
   RUN-ARGV-CAPTURE MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE 2drop ENDOF
     err OF PCAP-FAILED:UNMAKE drop 2drop ENDOF
   ;MATCH ;

\ The same deadline read as data.
: SLEEPER-OUTCOME ( -- )
   SLEEPER-ARGS
   s" /bin/sleep" OUT CAP >LEN ERR CAP >LEN CAPTURE-MS >MS
   RUN-ARGV-CAPTURE-OUTCOME T-ENDING-TIMEOUT 2drop ;

: SLEEPER-REAPED ( str -- )
   {: label:str :}
   label T-LABEL
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:RC @ 128 PROCESS:SIGKILL + T= ;

: CAPTURE-WALK ( -- )
   T-RESET
   s" rejected: a capture past its deadline throws E-PROC-TIMEOUT" T-LABEL
   [: SLEEPER-CAPTURE ;] E-PROC-TIMEOUT TTHROWSQ
   s" rejected: that sleeper died of SIGKILL and was reaped" SLEEPER-REAPED
   s" rejected: a deadline read as data answers the timeout outcome" T-LABEL
   [: SLEEPER-OUTCOME ;] 0 TTHROWSQ
   s" rejected: that sleeper died of SIGKILL and was reaped" SLEEPER-REAPED
   T-REPORT ;

\ Under the listing denial a PROCESS-PTY:WITH-TARGET scope still returns: its
\ target is reaped and stderr names the one rejected walk.

: PTY-WALK ( -- )
   T-RESET
   s" /usr/bin/true" [:
      PROCESS-PTY:LAUNCH
      PROCESS-PTY:TARGET PID>N TARGET !
   ;] PROCESS-PTY:WITH-TARGET
   s" rejected: a torn-down session's target was reaped" T-LABEL
   TARGET @ 0 kill-errno PROCESS:ESRCH# negate T=
   T-REPORT ;

\ CROWD: a root, /bin/sh, starts DESCENDANTS sleepers, more than a fixed table
\ of 1,024 holds, and KILL-TREE must end every one, on any host.

1100 constant DESCENDANTS
4096 constant READ-CHUNK

DYNAMIC-BUFFER LISTING u8            \ the root's report: a child's pid a line
variable LISTING-U
variable ROOT                        \ the root's pid until ROOT-END reaps it
variable ROOT-RD
variable ROOT-WR
variable PID-ACC                     \ the pid TALLY is reading
variable SEEN                        \ pids TALLY read
variable ALIVE                       \ of those, still there
PROCESS:NO-PID ROOT !
PROCESS:NO-FD ROOT-RD !
PROCESS:NO-FD ROOT-WR !

\ The sleepers hold no end of the pipe: its end of file says all have started.
: CROWD-SCRIPT$ ( -- str )
   SB-RESET
   s" i=0; while [ $i -lt " SB-APPEND
   DESCENDANTS FMT:SB-INT
   s"  ]; do sleep 30 </dev/null >/dev/null 2>&1 & echo $!; i=$((i+1)); done; exec >&-; wait" SB-APPEND
   SB$ ;

: ROOT-START ( str -- ) {: script:str :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:FD-CLOEXEC!
   w FD:FD-CLOEXEC!
   r FD>N ROOT-RD !
   w FD>N ROOT-WR !
   0 LISTING-U !
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   script PROC-ARGV+
   s" /bin/sh" -1 >FD w -1 >FD PROC-SPAWN-ARGV-IO PID>N ROOT !
   ROOT-WR PROCESS:CLOSE-CELL ;

\ Everything the root writes, until it closes the pipe.
: ROOT-READ ( -- )
   begin
      LISTING-U @ READ-CHUNK + LISTING-RESERVE
      ROOT-RD @ LISTING-U @ LISTING READ-CHUNK SPAN:MAKE read {: got:n :}
      got 0 < if E-PROC-OUTPUT throw then
      got 0 >
   while
      LISTING-U @ got + LISTING-U !
   repeat
   ROOT-RD PROCESS:CLOSE-CELL ;

\ The listing read again: SEEN pids, ALIVE of them still answering a signal.
: TALLY ( -- )
   0 SEEN !
   0 ALIVE !
   0 PID-ACC !
   LISTING-U @ 0 ?do
      i LISTING c@ {: c:n :}
      c 10 = if
         1 SEEN +!
         PID-ACC @ 0 kill-errno 0= if 1 ALIVE +! then
         0 PID-ACC !
      else
         PID-ACC @ 10 * c [char] 0 - + PID-ACC !
      then
   loop ;

: ALIVE-AFTER ( -- n )
   begin
      TALLY
      ALIVE @ 0<>
   while
      10 >MS TASK:SLEEP
   repeat
   ALIVE @ ;

: CROWD-KILL ( -- )
   ROOT @ >PID PROC-TREE:KILL-TREE ;

: CROWD-BODY ( -- )
   CROWD-SCRIPT$ ROOT-START
   ROOT-READ
   s" crowd: the root reported every child it started" T-LABEL
   TALLY SEEN @ DESCENDANTS T=
   s" crowd: KILL-TREE ends a tree past 1,024 members" T-LABEL
   [: CROWD-KILL ;] 0 TTHROWSQ
   s" crowd: a second listing finds none of the root's children alive" T-LABEL
   ALIVE-AFTER 0 T= ;

\ Only here is the root reaped, so its pid, the group's id, names no other
\ process until then; whatever the body did, the group dies, the root with it.
: ROOT-END ( -- )
   ROOT-WR PROCESS:CLOSE-CELL
   ROOT-RD PROCESS:CLOSE-CELL
   ROOT @ PROCESS:NO-PID <> if
      ROOT @ negate PROCESS:SIGKILL kill drop
      ROOT @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID ROOT !
   then
   LISTING-RELEASE ;

: CROWD ( -- )
   [: CROWD-BODY ;] [: ROOT-END ;] finally ;

\ RESUME: a pinger outside the tree sends a member SIGCONT without pause from
\ before the walk to half a second on: the walk finds it resumed after it joins.
\ It must still settle; a walk that is cut off says so on fd 2, which the case
\ captures in WALK-LOG.

create PING-BYTE 1 allot
create WALK-LOG PATH-CAP allot
variable WALK-LOG-U
variable RESUMED                     \ the tree, one /bin/sleep, until reaped
variable PINGER
variable PING-RD
variable PING-WR
PROCESS:NO-PID RESUMED !
PROCESS:NO-PID PINGER !
PROCESS:NO-FD PING-RD !
PROCESS:NO-FD PING-WR !

\ The pinger writes its line after its first SIGCONT lands and stops when its
\ own half-second sleep ends; it leads its own group, as any spawned child does.
: PINGER-SCRIPT$ ( -- str )
   SB-RESET
   s" sleep 0.5 >/dev/null & t=$!; kill -CONT " SB-APPEND
   RESUMED @ FMT:SB-INT
   s"  || exit 1; echo; while kill -0 $t 2>/dev/null; do kill -CONT " SB-APPEND
   RESUMED @ FMT:SB-INT
   s"  2>/dev/null; done" SB-APPEND
   SB$ ;

: RESUME-START ( -- )
   PROC-ARGV-RESET
   s" 30" PROC-ARGV+
   s" /bin/sleep" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO PID>N RESUMED !
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:FD-CLOEXEC!
   w FD:FD-CLOEXEC!
   r FD>N PING-RD !
   w FD>N PING-WR !
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   PINGER-SCRIPT$ PROC-ARGV+
   s" /bin/sh" -1 >FD w -1 >FD PROC-SPAWN-ARGV-IO PID>N PINGER !
   PING-WR PROCESS:CLOSE-CELL ;

\ TRUE once the pinger's line arrives; end of file is a pinger that could not
\ signal the member.
: PINGING? ( -- bool )
   PING-RD @ PING-BYTE 1 SPAN:MAKE read {: got:n :}
   PING-RD PROCESS:CLOSE-CELL
   got 1 = ;

: WALK-LOG$ ( -- str ) WALK-LOG WALK-LOG-U @ >str ;

: WALK-LOG-MAKE ( -- )
   s" proc-tree-walk" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" WALK-LOG FS:JOIN-PATH WALK-LOG-U ! ;

\ The cut-off lines in a capture of fd 2, shown when there are any.
: CUT-OFFS ( str -- n )
   {: text:str :}
   text s" cut off" STR:COUNT-SUB {: n:n :}
   n 0<> if text type then
   n ;

: KILL-WHOLE-IN ( n str str ^ARENA:arena -- )
   {: pid:n ends:str settles:str a:^ :}
   ends T-LABEL
   [: [: pid >PID PROC-TREE:KILL-TREE ;] 0 TTHROWSQ ;] WALK-LOG$ a STDERR:CAPTURING
   {: code:n text:str :}
   code 0 T=
   settles T-LABEL
   text CUT-OFFS 0 T= ;

\ Kills the pid's tree under the first label; under the second, no cut-off.
: KILL-WHOLE ( n str str -- )
   WALK-LOG-MAKE
   [: KILL-WHOLE-IN ;] ARENA:WITH ;

: RESUME-WALK ( -- )
   RESUMED @
   s" resume: KILL-TREE ends a tree a SIGCONT keeps resuming"
   s" resume: the walk stops the resumed member again and settles"
   KILL-WHOLE ;

: RESUME-BODY ( -- )
   RESUME-START
   s" resume: the pinger resumes the member before the walk starts" T-LABEL
   PINGING? TTRUE
   RESUME-WALK
   PINGER @ >PID PROCESS:WAIT drop
   PROCESS:NO-PID PINGER !
   s" resume: the member died of SIGKILL" T-LABEL
   RESUMED @ >PID PROCESS:WAIT PROCESS:SIGKILL KILLED-BY? TTRUE
   PROCESS:NO-PID RESUMED ! ;

\ The pinger, which signals the member's pid, is reaped before the member is,
\ so that pid is not handed on while it runs.
: RESUME-END ( -- )
   PING-WR PROCESS:CLOSE-CELL
   PING-RD PROCESS:CLOSE-CELL
   PINGER @ PROCESS:NO-PID <> if
      PINGER @ negate PROCESS:SIGKILL kill drop
      PINGER @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID PINGER !
   then
   RESUMED @ PROCESS:NO-PID <> if
      RESUMED @ PROCESS:SIGKILL kill drop
      RESUMED @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID RESUMED !
   then ;

: RESUME ( -- )
   [: RESUME-BODY ;] [: RESUME-END ;] finally ;

\ HALF-SPAWN, Linux only: the spawner waits, in state D, for the exec of its
\ CLONE_VFORK child, which stops before any exec, beside a spinning sibling
\ thread. The walk must still settle.

19 constant SIGSTOP-LINUX
$4000 constant CLONE-VFORK
17 constant SIGCHLD-LINUX
512 constant HALF-STAT-CAP

TASK:MIN-STACK TASK:TASK SIBLING
create HALF-STAT HALF-STAT-CAP allot
variable SPAWNER
variable HALF-CHILD                  \ the child's pid, as it wrote it
variable HALF-RD
variable HALF-WR
PROCESS:NO-PID SPAWNER !
PROCESS:NO-PID HALF-CHILD !
PROCESS:NO-FD HALF-RD !
PROCESS:NO-FD HALF-WR !

PROCESS-SYMBOLS
FUNCTION: RAW-CLONE syscall ( n n n n n n -- n ) 1 VARIADIC ;FUNCTION

: CLONE-NR ( -- n )
   HB-TARGET-ARM64? if 220 else 56 then ;

: HALF-CHILD-RUN ( -- )
   getpid HALF-CHILD !
   HALF-WR @ HALF-CHILD BYTE-VIEW CELL >str write drop
   begin getpid SIGSTOP-LINUX kill drop again ;

: SPIN ( -- )
   begin again ;

\ The process's stop goes to the main thread, which cannot take it before the
\ exec: the sibling shows it pending and spins on until sent a stop of its own.
: SPAWNER-RUN ( -- )
   ['] SPIN SIBLING TASK:ACTIVATE
   CLONE-NR CLONE-VFORK SIGCHLD-LINUX or 0 0 0 0 RAW-CLONE
   0= if HALF-CHILD-RUN then
   s" " 1 die ;

: SPAWNER-START ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N HALF-RD !
   w FD>N HALF-WR !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if SPAWNER-RUN then
   pid SPAWNER !
   HALF-WR PROCESS:CLOSE-CELL ;

\ TRUE once the child's pid arrives; end of file is a clone that failed.
: HALF-CHILD-MADE? ( -- bool )
   HALF-RD @ HALF-CHILD BYTE-VIEW CELL SPAN:MAKE read CELL = ;

: HALF-STATZ ( n -- ^u8 ) {: pid:n :}
   SB-RESET
   s" /proc/" SB-APPEND  pid FMT:SB-INT  s" /stat" SB-APPEND
   SB$ FS:>PATHZ ;

\ Empty for a process already reaped.
: HALF-STAT$ ( n -- str )
   HALF-STATZ open-rd {: fd:n :}
   fd 0 < if s" " exit then
   fd HALF-STAT HALF-STAT-CAP SPAN:MAKE read {: got:n :}
   fd close
   HALF-STAT got 0 max >str ;

\ The string is a state as a stat line holds it, `) D `.
: IN-STATE? ( n str -- bool ) {: pid:n state:str :}
   pid HALF-STAT$ state STR:COUNT-SUB 0<> ;

\ Until the pid sleeps in state D; FALSE for one that ended.
: ASLEEP? ( n -- bool ) {: pid:n :}
   begin
      pid s" ) D " IN-STATE? if true exit then
      pid s" ) Z " IN-STATE? if false exit then
      10 >MS TASK:SLEEP
   again ;

: HALF-WALK ( -- )
   SPAWNER @
   s" half-spawn: KILL-TREE ends a tree whose child never execs"
   s" half-spawn: a thread waiting for its child's exec is settled"
   KILL-WHOLE ;

\ The spawner and its child hold the pipe's write ends: its end of file says
\ both are dead. A child the walk missed, still stopped, would hold it open.
: HALF-BODY ( -- )
   SPAWNER-START
   s" half-spawn: the spawner's clone made its child" T-LABEL
   HALF-CHILD-MADE? dup TTRUE
   0= if exit then
   \ With its child made, that is the one wait in state D left to the spawner.
   s" half-spawn: the spawner waits for its child's exec" T-LABEL
   SPAWNER @ ASLEEP? dup TTRUE
   0= if exit then
   HALF-WALK
   s" half-spawn: the walk left no stopped child" T-LABEL
   HALF-CHILD @ s" ) T " IN-STATE? dup TFALSE
   if exit then
   s" half-spawn: the spawner and its child are dead" T-LABEL
   HALF-RD @ PING-BYTE 1 SPAN:MAKE read 0 T=
   PROCESS:NO-PID HALF-CHILD !
   s" half-spawn: the spawner died of SIGKILL" T-LABEL
   SPAWNER @ >PID PROCESS:WAIT PROCESS:SIGKILL KILLED-BY? TTRUE
   PROCESS:NO-PID SPAWNER ! ;

: HALF-END ( -- )
   HALF-WR PROCESS:CLOSE-CELL
   HALF-RD PROCESS:CLOSE-CELL
   HALF-CHILD @ PROCESS:NO-PID <> if
      HALF-CHILD @ PROCESS:SIGKILL kill drop
      PROCESS:NO-PID HALF-CHILD !
   then
   SPAWNER @ PROCESS:NO-PID <> if
      SPAWNER @ PROCESS:SIGKILL kill drop
      SPAWNER @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID SPAWNER !
   then ;

: HALF-SPAWN ( -- ) [: HALF-BODY ;] [: HALF-END ;] finally ;

\ HELD, Linux only: a process sleeps uninterruptibly in a call that makes no
\ process, for longer than the walk may take: its main thread's exec waits for a
\ sibling that this process, its tracer, holds at its exit. Its stop stays
\ pending, and the walk must settle without it.
$4206 constant PTRACE-SEIZE
$40 constant TRACE-EXIT              \ PTRACE_O_TRACEEXIT
$40000000 constant WALL              \ wait4's __WALL: a thread too

TASK:MIN-STACK TASK:TASK HELD-SIBLING
variable HOLDER                      \ the process until it is reaped
variable HOLDER-TID                  \ its sibling thread, as it wrote it
variable HOLD-RD
variable HOLD-WR
variable GO-RD
variable GO-WR
PROCESS:NO-PID HOLDER !
PROCESS:NO-FD HOLD-RD !
PROCESS:NO-FD HOLD-WR !
PROCESS:NO-FD GO-RD !
PROCESS:NO-FD GO-WR !

PROCESS-SYMBOLS
FUNCTION: RAW-GETTID syscall ( n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-PTRACE syscall ( n n n n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-EXECVE syscall ( n ^u8 n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-WAIT4 syscall ( n n n n n -- n ) 1 VARIADIC ;FUNCTION

: GETTID-NR ( -- n ) HB-TARGET-ARM64? if 178 else 186 then ;
: PTRACE-NR ( -- n ) HB-TARGET-ARM64? if 117 else 101 then ;
: EXECVE-NR ( -- n ) HB-TARGET-ARM64? if 221 else 59 then ;
: WAIT4-NR ( -- n ) HB-TARGET-ARM64? if 260 else 61 then ;

: HELD-SIBLING-RUN ( -- )
   GETTID-NR RAW-GETTID HOLDER-TID !
   HOLD-WR @ HOLDER-TID BYTE-VIEW CELL >str write drop
   begin 1000 >MS TASK:SLEEP again ;

: HOLDER-RUN ( -- )
   ['] HELD-SIBLING-RUN HELD-SIBLING TASK:ACTIVATE
   GO-RD @ PING-BYTE 1 SPAN:MAKE read drop
   EXECVE-NR s" /bin/sleep" FS:>PATHZ 0 0 RAW-EXECVE drop
   s" " 1 die ;

: HOLDER-START ( -- )
   FD:PIPE-PAIR FD>N HOLD-WR ! FD>N HOLD-RD !
   FD:PIPE-PAIR FD>N GO-WR ! FD>N GO-RD !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if HOLDER-RUN then
   pid HOLDER !
   HOLD-WR PROCESS:CLOSE-CELL ;

\ The sibling, waited on as a thread: its stop at its exit, then its end.
: SIBLING-WAIT ( -- n )
   WAIT4-NR HOLDER-TID @ 0 WALL 0 RAW-WAIT4 ;

\ TRUE once the sibling is held at its exit and the exec waits for it.
: HOLDER-HELD? ( -- bool )
   HOLD-RD @ HOLDER-TID BYTE-VIEW CELL SPAN:MAKE read CELL <> if false exit then
   PTRACE-NR PTRACE-SEIZE HOLDER-TID @ 0 TRACE-EXIT RAW-PTRACE 0<> if false exit then
   GO-WR @ s" x" write drop
   SIBLING-WAIT HOLDER-TID @ <> if false exit then
   HOLDER @ ASLEEP? ;

\ The kernel keeps the process's end from its parent until the tracer has
\ reaped the sibling. A tid of 0 is a sibling that never ran.
: HOLDER-REAP ( -- PROCESS:status )
   HOLDER-TID @ 0<> if begin SIBLING-WAIT 0 < until then
   HOLDER @ >PID PROCESS:WAIT
   PROCESS:NO-PID HOLDER ! ;

: HELD-BODY ( -- )
   HOLDER-START
   s" held: the process sleeps uninterruptibly in its exec" T-LABEL
   HOLDER-HELD? dup TTRUE
   0= if exit then
   HOLDER @
   s" held: KILL-TREE ends a process asleep in state D"
   s" held: a sleep in a call that makes no process is settled"
   KILL-WHOLE
   s" held: the process died of SIGKILL" T-LABEL
   HOLDER-REAP PROCESS:SIGKILL KILLED-BY? TTRUE ;

: HELD-END ( -- )
   HOLD-WR PROCESS:CLOSE-CELL
   HOLD-RD PROCESS:CLOSE-CELL
   GO-WR PROCESS:CLOSE-CELL
   GO-RD PROCESS:CLOSE-CELL
   HOLDER @ PROCESS:NO-PID <> if
      HOLDER @ PROCESS:SIGKILL kill drop
      HOLDER-REAP drop
   then ;

: HELD ( -- ) [: HELD-BODY ;] [: HELD-END ;] finally ;

\ STORM, Linux only: chains of processes that fork while the walk stops them,
\ each link once and then asleep, so the walk meets the newest in its fork. Each
\ leads a group of its own, so only its parent names it. One the walk missed
\ marks the pipe at the end of its nap; dead ones leave it unmarked.
32 constant CHAINS
60 constant CHAIN-FORKS
3 constant STORMS                    \ a walk that lists once misses a link in most
10000 constant STORM-NAP-MS          \ passes long after the walk ends

variable STORM-ROOT
variable STORM-RD
variable STORM-WR
variable MARKS
PROCESS:NO-PID STORM-ROOT !
PROCESS:NO-FD STORM-RD !
PROCESS:NO-FD STORM-WR !

: STORM-NAP ( -- )
   STORM-NAP-MS >MS TASK:SLEEP
   STORM-WR @ s" x" write drop
   s" " 0 die ;

: CHAIN-RUN ( -- )
   CHAIN-FORKS 0 ?do
      0 0 setpgid drop
      PROC-FORK:CHECKED PID>N 0<> if STORM-NAP then
   loop
   STORM-NAP ;

: STORM-RUN ( -- )
   0 0 setpgid drop
   CHAINS 0 ?do
      PROC-FORK:CHECKED PID>N 0= if CHAIN-RUN then
   loop
   STORM-WR @ s" s" write drop
   STORM-NAP ;

: STORM-START ( -- )
   FD:PIPE-PAIR FD>N STORM-WR ! FD>N STORM-RD !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if STORM-RUN then
   pid STORM-ROOT !
   STORM-WR PROCESS:CLOSE-CELL ;

\ One byte of the pipe; FALSE once no process holds its write end.
: STORM-BYTE? ( -- bool )
   STORM-RD @ PING-BYTE 1 SPAN:MAKE read 1 = ;

: STORM-BODY ( -- )
   STORM-START
   s" storm: the root has started its chains" T-LABEL
   STORM-BYTE? dup TTRUE
   0= if exit then
   STORM-ROOT @
   s" storm: KILL-TREE ends a tree that forks while it is stopped"
   s" storm: the walk settles"
   KILL-WHOLE
   0 MARKS !
   begin STORM-BYTE? while 1 MARKS +! repeat
   s" storm: no link of a chain outlived the walk" T-LABEL
   MARKS @ 0 T= ;

: STORM-END ( -- )
   STORM-WR PROCESS:CLOSE-CELL
   STORM-RD PROCESS:CLOSE-CELL
   STORM-ROOT @ PROCESS:NO-PID <> if
      STORM-ROOT @ PROCESS:SIGKILL kill drop
      STORM-ROOT @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID STORM-ROOT !
   then ;

: STORM ( -- )
   [: STORM-BODY ;] [: STORM-END ;] finally ;

\ LATE, Linux only: an orphan joins the group of a process forked after it, so
\ a listing reads the orphan before the leader that names it, and the leader,
\ stopped before the walk, settles as soon as it joins. Only a listing after
\ the one that added the leader finds the orphan. A survivor marks the pipe at
\ the end of its nap.
variable LATE-ROOT
variable LATE-ORPHAN
variable LATE-LEADER
variable LATE-RD
variable LATE-WR
variable MID-RD                      \ the middle process to the root: the orphan's pid
variable MID-WR
variable LEAD-RD                     \ the root to the orphan: the leader's pid
variable LEAD-WR
variable JOINED-RD                   \ the orphan to the root: it joined
variable JOINED-WR
variable PIDS-RD                     \ the root to the case: both pids
variable PIDS-WR
PROCESS:NO-PID LATE-ROOT !
PROCESS:NO-FD LATE-RD !  PROCESS:NO-FD LATE-WR !  PROCESS:NO-FD MID-RD !
PROCESS:NO-FD MID-WR !  PROCESS:NO-FD LEAD-RD !  PROCESS:NO-FD LEAD-WR !
PROCESS:NO-FD JOINED-RD !  PROCESS:NO-FD JOINED-WR !  PROCESS:NO-FD PIDS-RD !
PROCESS:NO-FD PIDS-WR !

: LATE-NAP ( -- )
   STORM-NAP-MS >MS TASK:SLEEP
   LATE-WR @ s" x" write drop
   s" " 0 die ;

: ORPHAN-RUN ( -- )
   LEAD-RD @ LATE-LEADER BYTE-VIEW CELL SPAN:MAKE read drop
   0 LATE-LEADER @ setpgid drop
   JOINED-WR @ s" j" write drop
   LATE-NAP ;

: MIDDLE-RUN ( -- )
   PROC-FORK:CHECKED PID>N LATE-ORPHAN !
   LATE-ORPHAN @ 0= if ORPHAN-RUN then
   MID-WR @ LATE-ORPHAN BYTE-VIEW CELL >str write drop
   s" " 0 die ;

: LEADER-RUN ( -- )
   0 0 setpgid drop
   LATE-NAP ;

: LATE-ROOT-RUN ( -- )
   PROC-FORK:CHECKED PID>N {: mid:n :}
   mid 0= if MIDDLE-RUN then
   MID-RD @ LATE-ORPHAN BYTE-VIEW CELL SPAN:MAKE read drop
   mid >PID PROCESS:WAIT drop
   PROC-FORK:CHECKED PID>N LATE-LEADER !
   LATE-LEADER @ 0= if LEADER-RUN then
   LATE-LEADER @ dup setpgid drop
   LEAD-WR @ LATE-LEADER BYTE-VIEW CELL >str write drop
   JOINED-RD @ PING-BYTE 1 SPAN:MAKE read drop
   LATE-LEADER @ SIGSTOP-LINUX kill drop
   begin LATE-LEADER @ s" ) T " IN-STATE? 0= while 1 >MS TASK:SLEEP repeat
   PIDS-WR @ LATE-ORPHAN BYTE-VIEW CELL >str write drop
   PIDS-WR @ LATE-LEADER BYTE-VIEW CELL >str write drop
   LATE-NAP ;

: LATE-START ( -- )
   FD:PIPE-PAIR FD>N LATE-WR ! FD>N LATE-RD !
   FD:PIPE-PAIR FD>N MID-WR ! FD>N MID-RD !
   FD:PIPE-PAIR FD>N LEAD-WR ! FD>N LEAD-RD !
   FD:PIPE-PAIR FD>N JOINED-WR ! FD>N JOINED-RD !
   FD:PIPE-PAIR FD>N PIDS-WR ! FD>N PIDS-RD !
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if LATE-ROOT-RUN then
   pid LATE-ROOT !
   LATE-WR PROCESS:CLOSE-CELL
   PIDS-WR PROCESS:CLOSE-CELL ;

\ TRUE once the root wrote both pids and the orphan's is the lower.
: LATE-READY? ( -- bool )
   PIDS-RD @ LATE-ORPHAN BYTE-VIEW CELL SPAN:MAKE read CELL <> if false exit then
   PIDS-RD @ LATE-LEADER BYTE-VIEW CELL SPAN:MAKE read CELL <> if false exit then
   LATE-ORPHAN @ LATE-LEADER @ < ;

: LATE-BODY ( -- )
   LATE-START
   s" late: an orphan is listed before the stopped leader of its group" T-LABEL
   LATE-READY? dup TTRUE
   0= if exit then
   LATE-ROOT @
   s" late: KILL-TREE ends an orphan that only a later leader names"
   s" late: the walk settles"
   KILL-WHOLE
   s" late: no process of the tree outlived the walk" T-LABEL
   LATE-RD @ PING-BYTE 1 SPAN:MAKE read 0 T= ;

\ The leader is the root's child, unreaped while the root lives, so its group's
\ id names nobody else until the root is reaped.
: LATE-END ( -- )
   LATE-WR PROCESS:CLOSE-CELL  LATE-RD PROCESS:CLOSE-CELL
   MID-WR PROCESS:CLOSE-CELL  MID-RD PROCESS:CLOSE-CELL
   LEAD-WR PROCESS:CLOSE-CELL  LEAD-RD PROCESS:CLOSE-CELL
   JOINED-WR PROCESS:CLOSE-CELL  JOINED-RD PROCESS:CLOSE-CELL
   PIDS-WR PROCESS:CLOSE-CELL  PIDS-RD PROCESS:CLOSE-CELL
   LATE-ROOT @ PROCESS:NO-PID <> if
      LATE-ROOT @ PROCESS:SIGKILL kill drop
      LATE-ROOT @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID LATE-ROOT !
   then ;

: LATE ( -- ) [: LATE-BODY ;] [: LATE-END ;] finally ;

\ ENDED: a reaped process's /proc files are gone, which CATCHES? and CPU-NS
\ read as a process that ended, never as a rejection that throws.
: ENDED ( -- )
   VICTIM-START
   VICTIM @ PROCESS:SIGKILL kill drop
   VICTIM @ >PID PROCESS:WAIT drop
   s" ended: CATCHES? of a reaped process answers FALSE" T-LABEL
   VICTIM @ >PID SIGTERM PROC-TREE:CATCHES? TFALSE
   s" ended: CPU-NS of a reaped process answers 0" T-LABEL
   VICTIM @ >PID PROC-TREE:CPU-NS 0 T= ;

\ GROUP-LIVE: a sleeper leading its own group is live; SIGKILLed and left
\ unreaped, a zombie kill(2) still finds, it is not.
5000 constant ZOMBIE-MS              \ a SIGKILLed sleeper is a zombie long before
1 constant EPERM

\ Darwin's kill(2) answers EPERM while a group's last members are zombies.
: ZOMBIE? ( -- bool )
   HB-TARGET-MACOS? if
      VICTIM @ negate 0 kill-errno EPERM negate = exit
   then
   VICTIM @ s" ) Z " IN-STATE? ;

\ FALSE past ZOMBIE-MS.
: ZOMBIE-WAIT ( -- bool )
   ZOMBIE-MS >MS TIME:DEADLINE {: deadline:n :}
   begin ZOMBIE? 0= while
      deadline TIME:LEFT MS>N 0= if false exit then
      1 >MS TASK:SLEEP
   repeat
   true ;

: GROUP-LIVE ( -- )
   VICTIM-START
   s" group-live: a sleeper leading its own group is live" T-LABEL
   VICTIM @ PROC-TREE:GROUP-LIVE? TTRUE
   VICTIM @ PROCESS:SIGKILL kill drop
   s" group-live: the SIGKILLed sleeper turns zombie unreaped" T-LABEL
   ZOMBIE-WAIT TTRUE
   s" group-live: a group of one zombie is not live" T-LABEL
   VICTIM @ PROC-TREE:GROUP-LIVE? TFALSE
   VICTIM @ >PID PROCESS:WAIT drop
   s" group-live: group 0 throws E-PROC-OUTPUT" T-LABEL
   [: 0 PROC-TREE:GROUP-LIVE? drop ;] E-PROC-OUTPUT TTHROWSQ ;

\ ONE-FD, Linux only: with one descriptor free the /proc listing takes it, so
\ no stat opens: a process table that cannot be read, not a group gone.
8 constant SPARE-FDS                 \ the soft limit, past the lowest free fd
SPARE-FDS TYPED-BUFFER FILLED n
variable FILLED-N
variable FDS-SOFT
variable FDS-HARD

: FIRST-FREE ( -- n )
   s" /dev/null" FS:>PATHZ open-rd {: fd:n :}
   fd 0 >= if fd close then
   fd ;

: FILL-ONE ( -- bool )
   FILLED-N @ SPARE-FDS >= if false exit then
   s" /dev/null" FS:>PATHZ open-rd {: fd:n :}
   fd 0 < if false exit then
   fd FILLED-N @ FILLED !
   1 FILLED-N +!
   true ;

: UNFILL ( -- )
   FILLED-N @ 0 ?do i FILLED @ close loop
   0 FILLED-N ! ;

: FREE-LAST ( -- )
   FILLED-N @ 1- {: last:n :}
   last FILLED @ close
   last FILLED-N ! ;

: ONE-FD-IN ( -- )
   FIRST-FREE SPARE-FDS + FDS-HARD @ OS-LIMIT:OPEN-FILES OS-LIMIT:SET
   begin FILL-ONE while repeat
   s" one-fd: a descriptor was free below the lowered limit" T-LABEL
   FILLED-N @ 0 > dup TTRUE
   0= if exit then
   FREE-LAST
   s" one-fd: GROUP-LIVE? with one descriptor free throws E-PROC-OUTPUT" T-LABEL
   [: VICTIM @ PROC-TREE:GROUP-LIVE? drop ;] E-PROC-OUTPUT TTHROWSQ ;

: ONE-FD-END ( -- )
   UNFILL
   FDS-SOFT @ FDS-HARD @ OS-LIMIT:OPEN-FILES OS-LIMIT:SET
   VICTIM @ PROCESS:SIGKILL kill drop
   VICTIM @ >PID PROCESS:WAIT drop ;

: ONE-FD ( -- )
   OS-LIMIT:OPEN-FILES OS-LIMIT:GET FDS-HARD ! FDS-SOFT !
   0 FILLED-N !
   VICTIM-START
   [: ONE-FD-IN ;] [: ONE-FD-END ;] finally ;

\ LEADERLESS, Linux only: a group whose leader's main thread has ended while
\ another of its threads sleeps is live.
TASK:MIN-STACK TASK:TASK NAPPER

PROCESS-SYMBOLS
FUNCTION: RAW-EXIT syscall ( n n -- n ) 1 VARIADIC ;FUNCTION

\ SYS_exit ends the calling thread alone; pthread_exit faults on the engine's
\ main thread, for which libc's unwind finds no jump buffer.
: EXIT-NR ( -- n )
   HB-TARGET-ARM64? if 93 else 60 then ;

: NAP ( -- )
   begin 1000 >MS TASK:SLEEP again ;

: LEADERLESS-RUN ( -- )
   0 0 setpgid drop
   ['] NAP NAPPER TASK:ACTIVATE
   EXIT-NR 0 RAW-EXIT drop
   s" " 1 die ;

: LEADERLESS-BODY ( -- )
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0= if LEADERLESS-RUN then
   pid VICTIM !
   s" leaderless: the child's main thread ended" T-LABEL
   ZOMBIE-WAIT dup TTRUE
   0= if exit then
   s" leaderless: a group whose main thread ended beside a sleeping one is live"
   T-LABEL
   VICTIM @ PROC-TREE:GROUP-LIVE? TTRUE ;

: LEADERLESS-END ( -- )
   VICTIM @ PROCESS:NO-PID = if exit then
   VICTIM @ PROCESS:SIGKILL kill drop
   VICTIM @ >PID PROCESS:WAIT drop
   PROCESS:NO-PID VICTIM ! ;

: LEADERLESS ( -- )
   PROCESS:NO-PID VICTIM !
   [: LEADERLESS-BODY ;] [: LEADERLESS-END ;] finally ;

create RUNS-DIR PATH-CAP allot
variable RUNS-DIR-U
create IDLE-COPY PATH-CAP allot
variable IDLE-COPY-U

: RUNS-DIR$ ( -- str ) RUNS-DIR RUNS-DIR-U @ >str ;
: IDLE-COPY$ ( -- str ) IDLE-COPY IDLE-COPY-U @ >str ;

\ NESTED: a root waits while its child, read as a second root, spins. Had the
\ outer reading counted the child, read after its own, it could not be below it.
200 constant SPIN-MS                  \ the inner root's CPU time before the reading
2 TYPED-BUFFER NESTED-PIDS n
2 TYPED-BUFFER NESTED-NS n

: NESTED-SCRIPT$ ( -- str )
   s" while :; do :; done >/dev/null & echo $!; exec >&-; wait" ;

\ The one pid the root reported, its newline dropped.
: REPORTED-PID ( -- n )
   LISTING-U @ 0= if 0 exit then
   0 LISTING LISTING-U @ 1- >str STR:>NUMBER? MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

: SPUN ( -- )
   begin
      1 NESTED-PIDS @ >PID PROC-TREE:CPU-NS
      SPIN-MS TIME:NS-PER-MS * <
   while
      10 >MS TASK:SLEEP
   repeat ;

: NESTED-BODY ( -- )
   NESTED-SCRIPT$ ROOT-START
   ROOT-READ
   ROOT @ 0 NESTED-PIDS !
   REPORTED-PID 1 NESTED-PIDS !
   SPUN
   0 NESTED-PIDS 0 NESTED-NS 2 PROC-TREE:CPU-NS-EACH
   s" nested: the outer root's reading leaves out the inner root's time" T-LABEL
   0 NESTED-NS @ 1 NESTED-NS @ < TTRUE ;

: NESTED ( -- )
   [: NESTED-BODY ;] [: ROOT-END ;] finally ;

: RUNS-BODY ( -- )
   RUNS-DIR$ s" hb" IDLE-COPY FS:JOIN-PATH IDLE-COPY-U !
   PROCESS:OWN-PATH IDLE-COPY$ FS:COPY-FILE-STREAM
   s" runs: the running engine runs its own path" T-LABEL
   PROCESS:OWN-PATH PROC-TREE:RUNS? TTRUE
   s" runs: nothing runs a byte copy of the engine" T-LABEL
   IDLE-COPY$ PROC-TREE:RUNS? TFALSE ;

\ MKTEMP-DIR's answer lasts until this task's next temp, so RUNS-DIR keeps it.
: RUNS ( -- )
   s" proc-tree-runs" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA RUNS-DIR dir STR:LEN BYTE-COPY
   dir STR:LEN RUNS-DIR-U !
   [: RUNS-BODY ;] [: RUNS-DIR$ FS:REMOVE-TREE ;] finally ;

: SANDBOX$ ( -- str )
   s" sandbox-exec" SANDBOX FIND-EXECUTABLE MATCH option
      none OF s" process-tree-test: required executable missing on PATH: sandbox-exec"
         EXIT-STATUS:UNAVAILABLE die ENDOF
      some OF ENDOF
   ;MATCH
   SANDBOX swap >str ;

: CAPTURE>RC ( result<pcap:captured,pcap:failed> -- n n n )   \ outn errn rc
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE  {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

\ This file again as the walker named mode, under a profile that denies one
\ operation: its stdout and stderr lengths and its exit code.
: SANDBOXED ( str str -- n n n )
   {: profile:str mode:str :}
   PROC-ARGV-RESET
   s" -p" PROC-ARGV+
   profile PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ PROC-ARGV+
   s" --load" PROC-ARGV+
   s" src/lib/process-tree-test.f" PROC-ARGV+
   s" --" PROC-ARGV+
   mode PROC-ARGV+
   SANDBOX$ OUT CAP >LEN ERR CAP >LEN TIME:FOREVER RUN-ARGV-CAPTURE
   CAPTURE>RC ;

\ A walker's own report is its verdict; on a failure it is printed here.
: VERDICT ( n n n str -- )
   {: outn:n errn:n rc:n label:str :}
   label T-LABEL
   rc 0 T=
   rc 0<> if
      s" the walker's output:" type cr
      OUT outn >str type ERR errn >str type cr
   then ;

: REJECTED ( str str -- )
   {: profile:str label:str :}
   profile s" walker" SANDBOXED label VERDICT ;

\ What stderr gets from src/lib/process.f for n walks the kernel rejected.
: WALK-LINES$ ( n -- str ) {: walks:n :}
   SB-RESET
   walks 0 ?do
      s" process: process tree of a killed child not ended, code " SB-APPEND
      E-PROC-OUTPUT FMT:SB-INT
      $0A SB-APPEND-C
   loop
   SB$ ;

: REJECTED-CAPTURE ( -- )
   s" (version 1)(allow default)(deny process-info-listpids)"
   s" capture" SANDBOXED {: outn:n errn:n rc:n :}
   outn errn rc
   s" a capture whose tree walk is rejected keeps its own answer" VERDICT
   s" the walker's stderr names each rejected walk" T-LABEL
   ERR errn >str CAPTURES WALK-LINES$ T$= ;

: REJECTED-PTY ( -- )
   s" (version 1)(allow default)(deny process-info-listpids)"
   s" pty" SANDBOXED {: outn:n errn:n rc:n :}
   outn errn rc
   s" a session whose tree walk is rejected is torn down" VERDICT
   s" the walker's stderr names each rejected walk" T-LABEL
   ERR errn >str SUPERVISED WALK-LINES$ T$= ;

: CASES ( -- )
   T-RESET
   CROWD
   RESUME
   ENDED
   GROUP-LIVE
   NESTED
   RUNS
   HB-TARGET-MACOS? 0= if
      ONE-FD
      LEADERLESS
      HALF-SPAWN
      HELD
      STORMS 0 ?do STORM loop
      LATE
      s" process-tree-test: the rejection cases need macOS sandbox-exec" type cr
      exit
   then
   s" (version 1)(allow default)(deny process-info-listpids)"
   s" a rejected listing throws, and the named process still dies" REJECTED
   s" (version 1)(allow default)(deny process-info-pidinfo)"
   s" a rejected record throws, and the named process still dies" REJECTED
   REJECTED-CAPTURE
   REJECTED-PTY ;

public

: MAIN ( -- )
   SCRIPT-ARGC 0 > if
      0 SCRIPT-ARGV$ s" walker" STR:= if WALK exit then
      0 SCRIPT-ARGV$ s" capture" STR:= if CAPTURE-WALK exit then
      0 SCRIPT-ARGV$ s" pty" STR:= if PTY-WALK exit then
      s" process-tree-test: unknown mode" EXIT-STATUS:USAGE die
   then
   CASES
   T-REPORT ;

;package

PROC-TREE-TEST:MAIN
[then]
