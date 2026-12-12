\ process-tree-test.f - a walk the kernel rejects says so; a big tree dies whole,
\ and so does one that spawns or sleeps uninterruptibly while it is stopped.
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
require src/lib/spawn.f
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

\ The Linux trees are cases of src/lib/process-tree-fixture.f.
: TREE ( str -- PROCESS:request )
   {: name:str :}
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG
   s" src/lib/process-tree-fixture.f" PROCESS:ARG
   s" --" PROCESS:ARG
   name PROCESS:ARG ;

variable TREE-RD                     \ from the tree: ends once all of it is dead
variable TREE-WR                     \ to the tree: closed, a survivor marks TREE-RD
PROCESS:NO-FD TREE-RD !
PROCESS:NO-FD TREE-WR !

: TREE-START ( str -- n )
   FD:PIPE {: in-r:fd in-w:fd :}
   FD:PIPE {: out-r:fd out-w:fd :}
   in-w FD>N TREE-WR !
   out-r FD>N TREE-RD !
   TREE
   FD:STDIN in-r PROCESS:FD
   FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N
   in-r FD>N close
   out-w FD>N close ;

: TREE-CLOSE ( -- )
   TREE-WR PROCESS:CLOSE-CELL
   TREE-RD PROCESS:CLOSE-CELL ;

\ One cell of the tree's report; FALSE once the tree is dead.
: TREE-CELL? ( ^n -- bool ) {: cell:^ :}
   TREE-RD @ cell BYTE-VIEW CELL SPAN:MAKE read CELL = ;

\ One byte of it.
: TREE-BYTE? ( -- bool )
   TREE-RD @ PING-BYTE 1 SPAN:MAKE read 1 = ;

\ Processes of the tree the walk missed.
: SURVIVORS ( -- n )
   TREE-WR PROCESS:CLOSE-CELL
   0 begin TREE-BYTE? while 1+ repeat ;

\ HALF-SPAWN, Linux only: the spawner waits, in state D, for the exec of its
\ CLONE_VFORK child, which stops before any exec, beside a spinning sibling
\ thread. The walk must still settle.

19 constant SIGSTOP-LINUX
512 constant HALF-STAT-CAP

create HALF-STAT HALF-STAT-CAP allot
variable SPAWNER
variable HALF-CHILD                  \ the child's pid, as it wrote it
PROCESS:NO-PID SPAWNER !
PROCESS:NO-PID HALF-CHILD !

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

\ A child the walk missed, still stopped, would hold the pipe open.
: HALF-BODY ( -- )
   s" half" TREE-START SPAWNER !
   s" half-spawn: the spawner's clone made its child" T-LABEL
   HALF-CHILD TREE-CELL? dup TTRUE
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
   TREE-BYTE? TFALSE
   PROCESS:NO-PID HALF-CHILD !
   s" half-spawn: the spawner died of SIGKILL" T-LABEL
   SPAWNER @ >PID PROCESS:WAIT PROCESS:SIGKILL KILLED-BY? TTRUE
   PROCESS:NO-PID SPAWNER ! ;

: HALF-END ( -- )
   TREE-CLOSE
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

variable HOLDER                      \ the process until it is reaped
variable HOLDER-TID                  \ its sibling thread, as it wrote it
PROCESS:NO-PID HOLDER !

PROCESS-SYMBOLS
FUNCTION: RAW-PTRACE syscall ( n n n n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-WAIT4 syscall ( n n n n n -- n ) 1 VARIADIC ;FUNCTION

: PTRACE-NR ( -- n ) HB-TARGET-ARM64? if 117 else 101 then ;
: WAIT4-NR ( -- n ) HB-TARGET-ARM64? if 260 else 61 then ;

\ The sibling, waited on as a thread: its stop at its exit, then its end.
: SIBLING-WAIT ( -- n )
   WAIT4-NR HOLDER-TID @ 0 WALL 0 RAW-WAIT4 ;

\ TRUE once the sibling is held at its exit and the exec waits for it.
: HOLDER-HELD? ( -- bool )
   HOLDER-TID TREE-CELL? 0= if false exit then
   PTRACE-NR PTRACE-SEIZE HOLDER-TID @ 0 TRACE-EXIT RAW-PTRACE 0<> if false exit then
   TREE-WR PROCESS:CLOSE-CELL
   SIBLING-WAIT HOLDER-TID @ <> if false exit then
   HOLDER @ ASLEEP? ;

\ The kernel keeps the process's end from its parent until the tracer has
\ reaped the sibling. A tid of 0 is a sibling that never ran.
: HOLDER-REAP ( -- PROCESS:status )
   HOLDER-TID @ 0<> if begin SIBLING-WAIT 0 < until then
   HOLDER @ >PID PROCESS:WAIT
   PROCESS:NO-PID HOLDER ! ;

: HELD-BODY ( -- )
   s" holder" TREE-START HOLDER !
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
   TREE-CLOSE
   HOLDER @ PROCESS:NO-PID <> if
      HOLDER @ PROCESS:SIGKILL kill drop
      HOLDER-REAP drop
   then ;

: HELD ( -- ) [: HELD-BODY ;] [: HELD-END ;] finally ;

\ STORM, Linux only: a tree that spawns without pause while the walk stops it.
12 constant STORMS                   \ a walk that lists once misses a child in about half

variable STORM-ROOT
PROCESS:NO-PID STORM-ROOT !

: STORM-BODY ( -- )
   s" storm" TREE-START STORM-ROOT !
   s" storm: every spawner of the tree has spawned" T-LABEL
   TREE-BYTE? dup TTRUE
   0= if exit then
   STORM-ROOT @
   s" storm: KILL-TREE ends a tree that spawns while it is stopped"
   s" storm: the walk settles"
   KILL-WHOLE
   s" storm: no process of the tree outlived the walk" T-LABEL
   SURVIVORS 0 T= ;

: STORM-END ( -- )
   TREE-CLOSE
   STORM-ROOT @ PROCESS:NO-PID <> if
      STORM-ROOT @ PROCESS:SIGKILL kill drop
      STORM-ROOT @ >PID PROCESS:WAIT drop
      PROCESS:NO-PID STORM-ROOT !
   then ;

: STORM ( -- )
   [: STORM-BODY ;] [: STORM-END ;] finally ;

\ LATE, Linux only: an orphan joined the group of a process spawned after it, so
\ a listing reads the orphan before the leader that names it, and the leader,
\ stopped before the walk, settles as soon as it joins. Only a listing after
\ the one that added the leader finds the orphan.
variable LATE-ROOT
variable LATE-ORPHAN
variable LATE-LEADER
PROCESS:NO-PID LATE-ROOT !

: LEADER-STOP ( -- )
   LATE-LEADER @ SIGSTOP-LINUX kill drop
   begin LATE-LEADER @ s" ) T " IN-STATE? 0= while 1 >MS TASK:SLEEP repeat ;

\ TRUE once the root wrote both pids and the orphan's is the lower.
: LATE-READY? ( -- bool )
   LATE-ORPHAN TREE-CELL? 0= if false exit then
   LATE-LEADER TREE-CELL? 0= if false exit then
   LEADER-STOP
   LATE-ORPHAN @ LATE-LEADER @ < ;

: LATE-BODY ( -- )
   s" late" TREE-START LATE-ROOT !
   s" late: an orphan is listed before the stopped leader of its group" T-LABEL
   LATE-READY? dup TTRUE
   0= if exit then
   LATE-ROOT @
   s" late: KILL-TREE ends an orphan that only a later leader names"
   s" late: the walk settles"
   KILL-WHOLE
   s" late: no process of the tree outlived the walk" T-LABEL
   SURVIVORS 0 T= ;

\ The leader is the root's child, unreaped while the root lives, so its group's
\ id names nobody else until the root is reaped.
: LATE-END ( -- )
   TREE-CLOSE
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
: LEADERLESS-BODY ( -- )
   s" leaderless" TREE PROCESS:SPAWN PID>N VICTIM !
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

\ DESCRIBE: a root, /bin/sh, waits on its sleeping child: one line each, the
\ root's first, each naming its parent, and neither stopped by the reading.
: DESCRIBE-SCRIPT$ ( -- str )
   s" sleep 30 </dev/null >/dev/null 2>&1 & echo $!; exec >&-; wait" ;

\ What DESCRIBE writes for the root's tree.
: DESCRIBED ( -- str )
   FD:PIPE {: r:fd w:fd :}
   ROOT @ >PID w PROC-TREE:DESCRIBE
   w FD>N close
   r FD>N OUT CAP SPAN:MAKE read {: got:n :}
   r FD>N close
   got 0 < if E-PROC-OUTPUT throw then
   OUT got >str ;

: FIELD-NUMBER ( str -- n )
   STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ A line's pid and parent, and the rest of it from the state on.
: LINE-IDS ( str -- n n str )
   STR:SPACE STR:CUT drop {: pid:str rest:str :}
   rest STR:SPACE STR:CUT drop {: ppid:str tail:str :}
   pid FIELD-NUMBER ppid FIELD-NUMBER tail ;

\ Linux shows the root's command line; macOS its executable, the shell /bin/sh
\ re-execs as (/private/var/select/sh: bash, dash or zsh).
: ROOT-LINE ( str -- )
   LINE-IDS {: pid:n ppid:n tail:str :}
   s" describe: the root's line names it and this process as its parent" T-LABEL
   pid ROOT @ T=
   ppid getpid T=
   s" describe: the root is not stopped" T-LABEL
   tail s" T" STR:STARTS-WITH? TFALSE
   s" describe: the root's command is its shell" T-LABEL
   HB-TARGET-LINUX? if
      tail s" /bin/sh" STR:CONTAINS? TTRUE
      tail DESCRIBE-SCRIPT$ STR:ENDS-WITH? TTRUE
   else
      tail s" sh" STR:ENDS-WITH? TTRUE
   then ;

: CHILD-LINE ( str n -- ) {: line:str child:n :}
   line LINE-IDS {: pid:n ppid:n tail:str :}
   s" describe: the child's line names it and the root as its parent" T-LABEL
   pid child T=
   ppid ROOT @ T=
   s" describe: the child is not stopped" T-LABEL
   tail s" T" STR:STARTS-WITH? TFALSE ;

: DESCRIBE-BODY ( -- )
   DESCRIBE-SCRIPT$ ROOT-START
   ROOT-READ
   REPORTED-PID {: child:n :}
   DESCRIBED $0A STR:CUT drop {: first:str rest:str :}
   rest $0A STR:CUT drop {: second:str after:str :}
   first ROOT-LINE
   second child CHILD-LINE
   s" describe: no line follows the child's" T-LABEL
   after STR:LEN 0 T= ;

: DESCRIBE-TREE ( -- )
   [: DESCRIBE-BODY ;] [: ROOT-END ;] finally ;

\ DESCRIBE-ORPHAN: the root, /bin/sh, has a subshell background a sleep, write
\ its pid to a file and exit, which leaves the sleep to a parent outside the
\ tree, in the root's group, where KILL-TREE's tree reaches it; then it runs a
\ sleep of its own in the foreground, before an exit that keeps bash from
\ running that sleep in its place. DESCRIBE lists all three, as KILL-TREE ends
\ all three, and no line for the orphan's parent.
5000 constant ORPHAN-MS              \ well inside the sleeps' 6 s
32 constant PID-TEXT-CAP

create ORPHAN-FILE PATH-CAP allot
variable ORPHAN-FILE-U
create PID-TEXT PID-TEXT-CAP allot
variable ORPHAN                      \ the backgrounded sleep's pid, 0 until read
variable ORPHAN-PARENT               \ its line's parent, 0 while it has no line
variable ORPHAN-LINES
variable ROOT-LINES
variable FOREGROUND                  \ a live line's pid whose parent is the root
variable PARENT-LINES                \ lines for the orphan's parent

: ORPHAN-FILE$ ( -- str ) ORPHAN-FILE ORPHAN-FILE-U @ >str ;

: ORPHAN-SCRIPT$ ( -- str )
   SB-RESET
   s" (sleep 6 & echo $! > '" SB-APPEND
   ORPHAN-FILE$ SB-APPEND
   s" '); sleep 6; exit" SB-APPEND
   SB$ ;

\ TRUE once the file holds a whole line, its pid in ORPHAN.
: ORPHAN-READ? ( -- bool )
   ORPHAN-FILE$ FS:>PATHZ open-rd {: fd:n :}
   fd 0 < if false exit then
   fd PID-TEXT PID-TEXT-CAP SPAN:MAKE read {: got:n :}
   fd close
   got 1 < if false exit then
   PID-TEXT got + 1- c@ $0A <> if false exit then
   PID-TEXT got 1- >str FIELD-NUMBER ORPHAN !
   ORPHAN @ 0 > ;

\ FALSE past the deadline.
: ORPHAN-WAIT ( n -- bool ) {: deadline:n :}
   begin ORPHAN-READ? 0= while
      deadline TIME:LEFT MS>N 0= if false exit then
      1 >MS TASK:SLEEP
   repeat
   true ;

: ORPHAN-LINE ( str -- ) {: line:str :}
   line STR:LEN 0= if exit then
   line LINE-IDS {: pid:n ppid:n tail:str :}
   pid ROOT @ = if 1 ROOT-LINES +! then
   pid ORPHAN @ = if 1 ORPHAN-LINES +!  ppid ORPHAN-PARENT ! then
   ppid ROOT @ = tail s" Z" STR:STARTS-WITH? 0= and
   if pid FOREGROUND ! then ;

: PARENT-LINE ( str -- ) {: line:str :}
   line STR:LEN 0= if exit then
   line LINE-IDS {: pid:n ppid:n tail:str :}
   pid ORPHAN-PARENT @ = if 1 PARENT-LINES +! then ;

: ORPHAN-SCAN ( -- )
   0 ROOT-LINES !
   0 ORPHAN-LINES !
   0 ORPHAN-PARENT !
   0 FOREGROUND !
   0 PARENT-LINES !
   DESCRIBED {: text:str :}
   text $0A [: ORPHAN-LINE ;] STR:EACH-SPLIT
   text $0A [: PARENT-LINE ;] STR:EACH-SPLIT ;

\ TRUE once a reading lists a live child of the root that is not the
\ orphan's parent: the foreground sleep, the subshell gone. FALSE past the
\ deadline.
: FOREGROUND-WAIT ( n -- bool ) {: deadline:n :}
   begin
      ORPHAN-SCAN
      FOREGROUND @ 0= FOREGROUND @ ORPHAN-PARENT @ = or
   while
      deadline TIME:LEFT MS>N 0= if false exit then
      1 >MS TASK:SLEEP
   repeat
   true ;

: DESCRIBE-ORPHAN-BODY ( -- )
   s" proc-tree-orphan" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" pid" ORPHAN-FILE FS:JOIN-PATH ORPHAN-FILE-U !
   ORPHAN-SCRIPT$ ROOT-START
   ORPHAN-MS >MS TIME:DEADLINE {: deadline:n :}
   s" describe-orphan: the subshell wrote its sleep's pid" T-LABEL
   deadline ORPHAN-WAIT dup TTRUE
   0= if exit then
   s" describe-orphan: DESCRIBE lists the root's foreground sleep" T-LABEL
   deadline FOREGROUND-WAIT dup TTRUE
   0= if exit then
   s" describe-orphan: DESCRIBE lists the root once" T-LABEL
   ROOT-LINES @ 1 T=
   s" describe-orphan: DESCRIBE lists the sleep left in the root's group" T-LABEL
   ORPHAN-LINES @ 1 T=
   s" describe-orphan: no line is that sleep's parent" T-LABEL
   PARENT-LINES @ 0 T= ;

\ KILL-TREE ends the orphan with the rest and waits for it; the root, which it
\ leaves to its caller, ROOT-END reaps.
: DESCRIBE-ORPHAN-END ( -- )
   ROOT @ PROCESS:NO-PID = if ROOT-END exit then
   [: ROOT @ >PID PROC-TREE:KILL-TREE ;] [: ROOT-END ;] finally ;

: DESCRIBE-ORPHAN ( -- )
   0 ORPHAN !
   [: DESCRIBE-ORPHAN-BODY ;] [: DESCRIBE-ORPHAN-END ;] finally ;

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
   DESCRIBE-TREE
   DESCRIBE-ORPHAN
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
