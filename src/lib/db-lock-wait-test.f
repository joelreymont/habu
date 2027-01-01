\ db-lock-wait-test.f - a store's lock file between processes, each case on
\ a fresh store in a private directory: a writer waits for one another
\ process holds in the kernel's lock queue on its own task, with no poll
\ (WAIT-LOCK), and processes that find none make one, whole (MAKE-LOCK):
\ 1. A writer process, traced by strace, whose try finds the store's lock
\    held by another process's DB:WRITE: one of its threads blocks in
\    flock(2) and none sleeps; at the holder's release its write commits,
\    and its trace holds one try, one blocking flock and no sleep.
\ 2. A writer task of this process halted while it waits stays blocked in
\    flock(2) while the holder holds; at the holder's release it takes the
\    lock and serves the halt: its JOIN answers the halt, with no thread
\    and no descriptor of the lock file left, and a third process then
\    writes.
\ 3. DB:WITH-WRITER-WAIT's open waits the same way for another process's
\    DB:WITH-WRITER, and opens at its release.
\ 4. MAKERS processes that write a new store at once hold their locks on one
\    inode, the lock file's at the end, and each write is kept.
\ 5. The trace of a new store's first writer: the tag written to a sibling
\    and synced, the sibling renamed to the name only while that is free, the
\    directory synced, then the lock tried, with no write to the lock file.
\ 6. A maker stopped before its rename while another process makes the lock
\    file: it leaves that file under the name and goes on under it, its
\    write kept.
\ 7. The same where that process's collector has taken the stopped maker's
\    sibling for a killed one's and removed it.
\ 8. A maker whose sibling's sync is refused: its write fails with
\    E-STORE-FILE, no lock file or sibling is left, and its next one is kept.
\ Each wait is found by a thread blocked in flock(2) on the case's target
\ file, the lock file (cases 1 and 2) or the pages file (case 3), never by
\ a sleep; a thread found asleep is a poll, and fails the case.
\ This file is its own children: `-- hold PAGES ROOT` writes `holding`
\ inside a DB:WRITE, `-- hold-handle PAGES ROOT` inside DB:WITH-WRITER, and
\ each ends its body at its standard input's end; `-- write PAGES ROOT`
\ commits WRITTEN at KEY and writes `written`; `-- again PAGES ROOT` first
\ does the same for a write that must fail with E-STORE-FILE, writes `refused`
\ and waits for its standard input's end; `-- make PAGES ROOT N` writes `ready`, then at its standard input's end commits WRITTEN at KEY
\ less N and writes `held` and the inode of the lock file it held for that,
\ 0 for one whose name is gone. Linux only (strace, /proc):
\ with no strace on PATH the run says so and fails.
\ Run: bin/hb --load src/lib/db-lock-wait-test.f
HB-TARGET-LINUX? ?TARGET
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/adt/result.f
require src/lib/db.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-mutate.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/signal.f
require src/lib/process-env.f
require src/os/script-argv.f

package DB-LOCK-WAIT-TEST
private
EXPORT DB:GC-ATTEMPT
-1 constant KEY
77 constant WRITTEN
8 constant MAKERS
512 constant LINE-CAP
65536 constant TRACE-CAP
create DIR PATH-CAP allot
variable DIR-U
create CASE-AT PATH-CAP allot
variable CASE-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create LOCK-AT PATH-CAP allot
variable LOCK-U
create TRACE-AT PATH-CAP allot
variable TRACE-U
create STRACE-AT PATH-CAP allot
variable STRACE-U
create TASKS-AT PATH-CAP allot
variable TASKS-U
create FILE-AT PATH-CAP allot  \ the file whose blocking flock a scan counts
variable FILE-U
create TID-AT PATH-CAP allot
create SYS-AT PATH-CAP allot
create FD-AT PATH-CAP allot
create FDS-AT PATH-CAP allot
create NUM-AT 32 allot
create LINK PATH-CAP allot
create SYS-BUF 256 allot
create LINE LINE-CAP allot
variable LINE-U
create TRACE-BUF TRACE-CAP allot
create ONE 1 allot
create RAW DB:HANDLE-BYTES allot
create WAIT-RAW DB:HANDLE-BYTES allot
TYPED-VARIABLE STORE DB:database
variable IN-FLOCK      \ threads a scan found blocked in flock(2)
variable ASLEEP        \ threads a scan found in nanosleep(2)
variable LOCK-FDS      \ this process's descriptors of the lock file
variable LOCK-INO      \ the inode of the last one a scan found
variable THREAD-N      \ this process's threads
variable HOLDER-PID    \ the holder's group leader, 0 once reaped
variable HOLDER-LIFE   \ the write end of the holder's standard input
variable HOLDER-OUT
variable WRITER-PID    \ the writer's group leader, strace or the engine
variable WRITER-OUT
create MAKER-PIDS MAKERS cells allot   \ 0 once reaped
create MAKER-OUTS MAKERS cells allot
create HELD-INOS MAKERS cells allot    \ the inode each held its lock on
variable SIBLING-N     \ the case's atomic writes' siblings
variable TRACE-NEXT    \ where the trace's unread lines begin
TYPED-VARIABLE WAITER ^n   \ the task that waits in this process, or null
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: CASE$ ( -- str ) CASE-AT CASE-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: LOCK$ ( -- str ) LOCK-AT LOCK-U @ >str ;
: TRACE$ ( -- str ) TRACE-AT TRACE-U @ >str ;
: STRACE$ ( -- str ) STRACE-AT STRACE-U @ >str ;
: TASKS$ ( -- str ) TASKS-AT TASKS-U @ >str ;
: FILE$ ( -- str ) FILE-AT FILE-U @ >str ;
: SELF$ ( -- str ) s" src/lib/db-lock-wait-test.f" ;
\ A case's check failed past going on: its text named, then the case
\ thrown out to RUN, which cleans up.
: FAILED ( str -- ) T-FAIL-AS E-PROC-OUTPUT throw ;
: CLOSE-N ( n -- ) OS-FILE:CLOSE ;

\ ---- the store's files ----
\ The store at the paths, its lock file beside its root.
: STORE-AT ( str str -- ) {: pages:str root:str :}
   root STR:DATA LOCK-AT root STR:LEN BYTE-COPY
   s" .native-lock" {: ext:str :}
   ext STR:DATA LOCK-AT root STR:LEN + ext STR:LEN BYTE-COPY
   root STR:LEN ext STR:LEN + LOCK-U !
   pages root STORE DB:CONFIGURE ;
\ This process's descriptor, counted when its link names the lock file.
: FD-ENTRY ( str -- ) {: name:str :}
   s" /proc/self/fd" name FD-AT FS:JOIN-PATH {: n:n :}
   0 [: drop FD-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
   dup 0<> if 2drop exit then drop {: u:n :}
   LINK u >str LOCK$ STR:= if
      1 LOCK-FDS +!
      FD-AT n >str FS:TRY-STAT if FS:STAT-INO@ LOCK-INO ! then
   then ;
: LOCKS ( -- n ) 0 LOCK-FDS !  s" /proc/self/fd" [: FD-ENTRY ;] FS-LIST:EACH LOCK-FDS @ ;

\ ---- the children ----
: SAY ( str -- ) FD:STDOUT swap FD:WRITE-FULL ;
\ Standard input read until its end, the test's.
: LINGER ( -- ) begin 0 ONE 1 SPAN:MAKE OS-FILE:READ 0 > while repeat ;
: ARGS ( -- str str ) 1 SCRIPT-ARGV$ 2 SCRIPT-ARGV$ ;
: HOLD-MAIN ( -- )
   ARGS STORE DB:CONFIGURE
   STORE [: [: S\" holding\n" SAY LINGER ;] DB:WRITE ;] DB:WITH-SESSION ;
: HOLD-HANDLE-MAIN ( -- )
   RAW ARGS [: S\" holding\n" SAY LINGER ;] DB:WITH-WRITER ;
: WRITE-KEY ( -- ) STORE [: [: KEY WRITTEN DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION ;
: WRITE-MAIN ( -- ) ARGS STORE DB:CONFIGURE  WRITE-KEY  S\" written\n" SAY ;
: AGAIN-MAIN ( -- )
   ARGS STORE DB:CONFIGURE
   ['] WRITE-KEY catch {: code:n :}
   code DB:E-STORE-FILE = if S\" refused\n" SAY else code throw then
   LINGER  WRITE-KEY  S\" written\n" SAY ;
: MAKER-N ( -- n )
   3 SCRIPT-ARGV$ STR:>NUMBER? MATCH option none OF -1 throw ENDOF some OF ENDOF ;MATCH ;
: MAKE-MAIN ( -- )
   ARGS STORE-AT  0 LOCK-INO !
   S\" ready\n" SAY LINGER
   STORE [: [: KEY MAKER-N - WRITTEN DB:PUT  LOCKS drop ;] DB:UPDATE ;] DB:WITH-SESSION
   s" held " SAY LOCK-INO @ FMT:INT$ SAY S\" \n" SAY ;

\ ---- the test's processes ----
: STRACE? ( -- bool )
   s" strace" STRACE-AT FIND-EXECUTABLE MATCH option
      none OF false ENDOF
      some OF STRACE-U ! true ENDOF
   ;MATCH ;
: ENGINE-ARGS ( PROCESS:request -- PROCESS:request )
   s" --load" PROCESS:ARG SELF$ PROCESS:ARG s" --" PROCESS:ARG ;
: DIRECT ( -- PROCESS:request ) PROCESS:OWN-PATH PROCESS:NEW ENGINE-ARGS ;
\ strace following every thread, the paths of descriptors shown, with the -e
\ options given (an empty one left out), writing into TRACE, running this
\ engine.
: TRACING ( str str -- PROCESS:request ) {: traced:str inject:str :}
   STRACE$ PROCESS:NEW s" -f" PROCESS:ARG s" -qq" PROCESS:ARG s" -yy" PROCESS:ARG
   s" -e" PROCESS:ARG traced PROCESS:ARG
   inject STR:LEN 0<> if s" -e" PROCESS:ARG inject PROCESS:ARG then
   s" -o" PROCESS:ARG TRACE$ PROCESS:ARG
   PROCESS:OWN-PATH PROCESS:ARG ENGINE-ARGS ;
\ Tracing flock(2) and the sleeps.
: TRACED ( -- PROCESS:request ) s" trace=flock,nanosleep,clock_nanosleep" s" " TRACING ;
\ The next line of the pipe without its newline; the bytes before the
\ pipe's end when it ends first. A hang here is the case's WAIT.
: LINE-FROM ( n -- str ) {: f:n :}
   0 LINE-U !
   begin
      LINE-U @ LINE-CAP < if f LINE LINE-U @ + 1 SPAN:MAKE OS-FILE:READ else 0 then
      1 =
   while
      LINE LINE-U @ + c@ 10 = if LINE LINE-U @ >str exit then
      1 LINE-U +!
   repeat LINE LINE-U @ >str ;
\ The child's line, which must be want.
: EXPECT ( n str -- ) {: f:n want:str :}
   f LINE-FROM want STR:= 0= if s" a child's line is not the one awaited" FAILED then ;
\ The holder the request runs, acting verb, started and holding.
: HOLDER ( PROCESS:request str -- ) {: verb:str :}
   verb PROCESS:ARG PAGES$ PROCESS:ARG ROOT$ PROCESS:ARG
   FD:PIPE {: life-r:fd life-w:fd :}
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:STDIN life-r PROCESS:FD FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N HOLDER-PID !
   life-r FD>N CLOSE-N out-w FD>N CLOSE-N
   life-w FD>N HOLDER-LIFE !  out-r FD>N HOLDER-OUT !
   HOLDER-OUT @ s" holding" EXPECT ;
\ The writer the request runs started; its standard output read later.
: WRITER ( PROCESS:request -- )
   s" write" PROCESS:ARG PAGES$ PROCESS:ARG ROOT$ PROCESS:ARG
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N WRITER-PID !
   out-w FD>N CLOSE-N  out-r FD>N WRITER-OUT ! ;
: REAPED ( ^n -- n ) {: v:^n :}
   v @ >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N  0 v ! ;
\ The holder's standard input ended, so its body ends and it releases the
\ lock and exits.
: RELEASED ( -- )
   HOLDER-LIFE @ CLOSE-N 0 HOLDER-LIFE !
   HOLDER-PID REAPED 0 T=  HOLDER-OUT @ CLOSE-N 0 HOLDER-OUT ! ;
: WRITER-DONE ( -- )
   WRITER-OUT @ s" written" EXPECT
   WRITER-PID REAPED 0 T=  WRITER-OUT @ CLOSE-N 0 WRITER-OUT ! ;
: KILLED ( ^n -- ) {: v:^n :}
   v @ 0<> if v @ negate PROCESS:SIGKILL kill drop v REAPED drop then ;
: MAKER-PID ( n -- ^n ) cells MAKER-PIDS + ;
: MAKER-OUT ( n -- ^n ) cells MAKER-OUTS + ;
: HELD-INO ( n -- ^n ) cells HELD-INOS + ;
: MAKERS-KILLED ( -- )
   MAKERS 0 do
      i MAKER-PID KILLED
      i MAKER-OUT @ 0<> if i MAKER-OUT @ CLOSE-N 0 i MAKER-OUT ! then
   loop ;
: KILL-ALL ( -- )
   HOLDER-PID KILLED  WRITER-PID KILLED  MAKERS-KILLED
   HOLDER-LIFE @ 0<> if HOLDER-LIFE @ CLOSE-N 0 HOLDER-LIFE ! then
   HOLDER-OUT @ 0<> if HOLDER-OUT @ CLOSE-N 0 HOLDER-OUT ! then
   WRITER-OUT @ 0<> if WRITER-OUT @ CLOSE-N 0 WRITER-OUT ! then ;

\ ---- threads and descriptors, read from /proc ----
: FLOCK-NR ( -- n ) HB-TARGET-X86-64? if 73 else 32 then ;
\ nanosleep(2) or clock_nanosleep(2), where TASK:SLEEP blocks.
: SLEEP-NR? ( n -- bool ) {: nr:n :}
   HB-TARGET-X86-64? if nr 35 = nr 230 = or else nr 101 = nr 115 = or then ;
\ Whether the descriptor a syscall's first argument names, in hex, links
\ to FILE: its entry in the fd directory of the process whose task
\ directory TASKS is. One closed since has no link.
: ON-FILE? ( str -- bool ) {: arg:str :}
   arg s" 0x" STR:STARTS-WITH? 0= if false exit then
   arg 2 arg STR:LEN 2 - STR:SLICE STR:HEX>NUMBER? MATCH option
      none OF false ENDOF
      some OF FMT:INT$ {: num:str :}
         num STR:DATA NUM-AT num STR:LEN BYTE-COPY  NUM-AT num STR:LEN >str {: fd:str :}
         TASKS-AT TASKS-U @ 5 - >str s" fd" FDS-AT FS:JOIN-PATH {: k:n :}
         FDS-AT k >str fd FD-AT FS:JOIN-PATH {: n:n :}
         0 [: drop FD-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
         dup 0<> if 2drop false else drop {: u:n :} LINK u >str FILE$ STR:= then
      ENDOF
   ;MATCH ;
\ The thread's syscall counted: a blocking flock(2) on FILE, whose
\ operation is LOCK_EX alone (a try's is LOCK_EX|LOCK_NB, which strace can
\ hold at its entry), or a sleep. A thread that ended after the listing has
\ no file to read.
: TID-CALL ( str -- ) {: tid:str :}
   TASKS$ tid TID-AT FS:JOIN-PATH {: n:n :}
   TID-AT n >str s" syscall" SYS-AT FS:JOIN-PATH {: m:n :}
   0 [: drop SYS-AT m >str SYS-BUF 256 FS:READ-ALL ;] catch
   dup 0<> if 2drop exit then drop {: len:n :}
   SYS-BUF len >str {: line:str :}
   line STR:SPACE 0 STR:SPLIT-NEXT drop {: nr:str at:n :}
   line STR:SPACE at STR:SPLIT-NEXT drop {: fd:str at2:n :}
   line STR:SPACE at2 STR:SPLIT-NEXT drop drop {: op:str :}
   nr STR:>NUMBER? MATCH option
      none OF ENDOF
      some OF {: call:n :}
         call FLOCK-NR = op s" 0x2" STR:= and if
            fd ON-FILE? if 1 IN-FLOCK +! then
         then
         call SLEEP-NR? if 1 ASLEEP +! then
      ENDOF
   ;MATCH ;
\ The threads of the process whose task directory is dir counted.
: SCAN ( str -- ) {: dir:str :}
   dir STR:DATA TASKS-AT dir STR:LEN BYTE-COPY dir STR:LEN TASKS-U !
   0 IN-FLOCK !  0 ASLEEP !
   dir [: TID-CALL ;] FS-LIST:EACH ;
\ Waits until a thread of the process is blocked in flock(2) on file, the
\ case's wait reached; one asleep first is a poll, which fails the case.
: BLOCKED ( str str -- ) {: dir:str file:str :}
   file STR:DATA FILE-AT file STR:LEN BYTE-COPY file STR:LEN FILE-U !
   [: dir SCAN IN-FLOCK @ 0<> ASLEEP @ 0<> or ;] TEST-WAIT:POLL
   ASLEEP @ 0<> if s" the waiting writer sleeps: it polls the lock" FAILED then ;
: THREAD+ ( str -- ) drop 1 THREAD-N +! ;
: THREADS ( -- n ) 0 THREAD-N !  s" /proc/self/task" [: THREAD+ ;] FS-LIST:EACH THREAD-N @ ;
\ The task directory of the engine strace runs: the child in strace's
\ children list that is not strace's own, as strace first forks a child
\ of its own that tests ptrace and ends.
create PID-AT 32 allot
create P1 PATH-CAP allot
create P2 PATH-CAP allot
create P3 PATH-CAP allot
create P4 PATH-CAP allot
create COMM 64 allot
create TRACEE-AT PATH-CAP allot
variable TRACEE-U
\ Whether the pid is not strace's, its task directory kept when so; one
\ that ended has no comm to read.
: ENGINE? ( str -- bool ) {: kid:str :}
   s" /proc" kid P1 FS:JOIN-PATH {: e:n :}
   P1 e >str s" comm" P2 FS:JOIN-PATH {: g:n :}
   0 [: drop P2 g >str COMM 64 FS:READ-ALL ;] catch
   dup 0<> if 2drop false exit then drop {: len:n :}
   COMM len >str STR:TRIM s" strace" STR:= if false exit then
   P1 e >str s" task" TRACEE-AT FS:JOIN-PATH TRACEE-U ! true ;
\ Whether one of the pids listed in children is the engine's.
: LISTED? ( str -- bool ) {: list:str :}
   0 begin
      list STR:SPACE rot STR:SPLIT-NEXT {: kid:str next:n more:bool :}
      kid STR:LEN 0<> if kid ENGINE? if true exit then then
      more 0= if false exit then
      next
   again ;
: TRACEE ( -- str )
   WRITER-PID @ FMT:INT$ {: pid:str :}
   pid STR:DATA PID-AT pid STR:LEN BYTE-COPY  PID-AT pid STR:LEN >str {: me:str :}
   s" /proc" me P3 FS:JOIN-PATH {: a:n :}
   P3 a >str s" task" P4 FS:JOIN-PATH {: b:n :}
   P4 b >str me P3 FS:JOIN-PATH {: c:n :}
   P3 c >str s" children" P4 FS:JOIN-PATH {: d:n :}
   [: P4 d >str SYS-BUF 256 FS:READ-ALL SYS-BUF swap >str STR:TRIM LISTED? ;]
   TEST-WAIT:POLL
   TRACEE-AT TRACEE-U @ >str ;

\ ---- the cases ----
\ The case's store, made in a directory of its own.
: FRESH ( str -- ) {: name:str :}
   DIR$ name CASE-AT FS:JOIN-PATH CASE-U !  CASE$ FS:MAKE-DIR
   CASE$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   CASE$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   CASE$ s" trace" TRACE-AT FS:JOIN-PATH TRACE-U !
   RAW [: PAGES$ ROOT$ DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
   PAGES$ ROOT$ STORE-AT ;
: HOLDS? ( n -- bool ) {: key:n :}
   STORE [: [: key DB:GET swap WRITTEN = and ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
: WRITTEN? ( -- bool ) KEY HOLDS? ;
\ The case's trace so far.
: TRACE-TEXT ( -- str )
   TRACE$ FS:EXISTS? 0= if s" " exit then
   TRACE$ TRACE-BUF TRACE-CAP FS:READ-ALL TRACE-BUF swap >str ;
: TRACED-CASE ( -- )
   s" another process's writer waits blocked in flock(2), never asleep, and writes at the release" T-LABEL
   s" traced" FRESH
   DIRECT s" hold" HOLDER
   TRACED WRITER
   TRACEE LOCK$ BLOCKED
   RELEASED WRITER-DONE
   WRITTEN? TTRUE
   TRACE-TEXT {: trace:str :}
   s" the writer's trace holds one try, one blocking flock and no sleep" T-LABEL
   trace s" .native-lock>, LOCK_EX|LOCK_NB" STR:COUNT-SUB {: tries:n :}
   trace s" .native-lock>, LOCK_EX)" STR:COUNT-SUB
   trace s" .native-lock>, LOCK_EX <unfinished" STR:COUNT-SUB + {: blocking:n :}
   trace s" nanosleep(" STR:COUNT-SUB {: sleeps:n :}
   tries 1 = blocking 1 = and sleeps 0= and 0= if s" the trace:" type cr trace type cr then
   tries 1 T=  blocking 1 T=  sleeps 0 T= ;

: WAIT-RUN ( -- ) STORE [: [: ;] DB:WRITE ;] DB:WITH-SESSION 0 TASK:RETURN ;
: HALTED-CASE ( -- )
   s" a halted waiter stays blocked in flock(2) while the holder holds" T-LABEL
   s" halted" FRESH
   DIRECT s" hold" HOLDER
   THREADS {: before:n :}
   1048576 TASK:NEW dup WAITER ! {: task:^n :}
   ['] WAIT-RUN task TASK:ACTIVATE
   s" /proc/self/task" LOCK$ BLOCKED
   task TASK:HALT
   s" /proc/self/task" LOCK$ BLOCKED
   LOCKS 1 T=
   s" the halt is served at the release, no thread or descriptor left" T-LABEL
   RELEASED
   task TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF drop true ENDOF
   ;MATCH TTRUE
   task TASK:FREE  NULL-PTR WAITER !
   LOCKS 0 T=
   [: THREADS before = ;] TEST-WAIT:POLL
   DIRECT WRITER WRITER-DONE
   WRITTEN? TTRUE ;

: OPEN-RUN ( -- ) WAIT-RAW PAGES$ ROOT$ [: ;] DB:WITH-WRITER-WAIT 0 TASK:RETURN ;
: COOPERATING-CASE ( -- )
   s" WITH-WRITER-WAIT waits blocked in flock(2), never asleep, and opens at the release" T-LABEL
   s" handle" FRESH
   DIRECT s" hold-handle" HOLDER
   1048576 TASK:NEW dup WAITER ! {: task:^n :}
   ['] OPEN-RUN task TASK:ACTIVATE
   s" /proc/self/task" PAGES$ BLOCKED
   RELEASED
   task TASK:JOIN MATCH result
      ok OF drop true ENDOF
      err OF drop false ENDOF
   ;MATCH TTRUE
   task TASK:FREE  NULL-PTR WAITER ! ;

\ ---- making the lock file ----
: SIBLING+ ( str -- ) s" .tmp-" STR:STARTS-WITH? if 1 SIBLING-N +! then ;
: SIBLINGS ( -- n ) 0 SIBLING-N !  CASE$ [: SIBLING+ ;] FS-LIST:EACH SIBLING-N @ ;
\ Maker n started, its standard input life.
: MAKER ( n fd -- ) {: n:n life:fd :}
   DIRECT s" make" PROCESS:ARG PAGES$ PROCESS:ARG ROOT$ PROCESS:ARG n FMT:INT$ PROCESS:ARG
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:STDIN life PROCESS:FD FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N n MAKER-PID !
   out-w FD>N CLOSE-N  out-r FD>N n MAKER-OUT ! ;
\ Maker n ended with 0, its write kept, the inode it held in HELD-INO.
: MAKER-DONE ( n -- ) {: n:n :}
   n MAKER-OUT @ LINE-FROM {: line:str :}
   line s" held " STR:STARTS-WITH? 0= if s" a maker ended before its write" FAILED then
   line 5 line STR:LEN 5 - STR:SLICE STR:>NUMBER? MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH
   n HELD-INO !
   n MAKER-PID REAPED 0 T=
   KEY n - HOLDS? TTRUE ;
: FILE-INO ( -- n ) LOCK$ FS:TRY-STAT TTRUE FS:STAT-INO@ ;
: MAKERS-CASE ( -- )
   s" processes that write a new store at once hold their locks on one file" T-LABEL
   s" makers" FRESH
   FD:PIPE {: life-r:fd life-w:fd :}
   life-w FD>N HOLDER-LIFE !
   MAKERS 0 do i life-r MAKER loop
   life-r FD>N CLOSE-N
   MAKERS 0 do i MAKER-OUT @ s" ready" EXPECT loop
   HOLDER-LIFE @ CLOSE-N 0 HOLDER-LIFE !
   MAKERS 0 do i MAKER-DONE loop
   MAKERS 0 do i HELD-INO @ FILE-INO T= loop
   SIBLINGS 0 T= ;

\ Goes past the next line of the trace that holds both parts.
: TRACE-STEP ( str str -- ) {: one:str two:str :}
   TRACE-TEXT {: trace:str :}
   begin
      trace 10 TRACE-NEXT @ STR:SPLIT-NEXT {: line:str next:n more:bool :}
      next TRACE-NEXT !
      line one STR:COUNT-SUB 0<> line two STR:COUNT-SUB 0<> and if exit then
      more 0=
   until
   s" the trace holds no later line with " type one type s"  and " type two type cr trace type cr
   s" the lock file is not made in its order" FAILED ;
\ Goes past the next sync of the case's directory.
: DIR-STEP ( -- )
   CASE$ STR:DATA LINE CASE-U @ BYTE-COPY  s" >) = 0" STR:DATA LINE CASE-U @ + 6 BYTE-COPY
   s" fsync(" LINE CASE-U @ 6 + >str TRACE-STEP ;
: ORDER-CASE ( -- )
   s" a lock file is whole and synced before its name, its name before its use" T-LABEL
   s" order" FRESH  0 TRACE-NEXT !
   s" trace=write,pwrite64,fsync,renameat,renameat2,linkat,flock" s" " TRACING WRITER WRITER-DONE
   s" write(" s" zen-native-pair/v1" TRACE-STEP
   s" fsync(" s" /.tmp-" TRACE-STEP
   s" renameat2(" S\" .native-lock\", RENAME_NOREPLACE) = 0" TRACE-STEP
   DIR-STEP
   s" flock(" s" .native-lock>" TRACE-STEP
   s" and no byte is written under its name" T-LABEL
   TRACE-TEXT S\" .native-lock>, \"" STR:COUNT-SUB 0 T=
   SIBLINGS 0 T= ;

\ A maker stopped once its sibling is synced, before its rename, while this
\ process makes the lock file, writes and runs body; then its rename fails as
\ error, and it syncs the directory, then locks the file that stands,
\ each write kept.
: OVERTAKEN ( [ -- ] str -- ) {: body error:str :}
   s" trace=fsync,renameat2,flock" s" inject=fsync:signal=SIGSTOP:when=1" TRACING WRITER
   [: TRACE-TEXT s" stopped by SIGSTOP" STR:COUNT-SUB 0<> ;] TEST-WAIT:POLL
   SIBLINGS 1 T=  LOCK$ FS:EXISTS? TFALSE
   STORE [: [: KEY 1- WRITTEN DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   FILE-INO {: ino:n :}
   body execute
   WRITER-PID @ negate SIGNAL:SIGCONT kill drop
   WRITER-DONE
   0 TRACE-NEXT !  s" renameat2(" error TRACE-STEP  DIR-STEP
   s" flock(" s" .native-lock>" TRACE-STEP
   FILE-INO ino T=  SIBLINGS 0 T=
   WRITTEN? TTRUE  KEY 1- HOLDS? TTRUE ;
: LATE-CASE ( -- )
   s" a maker that comes second leaves the first one's file under the name" T-LABEL
   s" late" FRESH  [: ;] s" = -1 EEXIST" OVERTAKEN ;
: TAKEN-CASE ( -- )
   s" a maker whose sibling a collector removed goes on under the file made meanwhile" T-LABEL
   s" taken" FRESH  [: STORE GC-ATTEMPT TFALSE  SIBLINGS 0 T= ;] s" = -1 ENOENT" OVERTAKEN ;
: REFUSED-CASE ( -- )
   s" a maker whose sibling's sync is refused fails, leaves nothing, and makes the file at its next write" T-LABEL
   s" refused" FRESH
   s" trace=fsync" s" inject=fsync:error=EIO:when=1" TRACING
   s" again" PROCESS:ARG PAGES$ PROCESS:ARG ROOT$ PROCESS:ARG
   FD:PIPE {: life-r:fd life-w:fd :}
   FD:PIPE {: out-r:fd out-w:fd :}
   FD:STDIN life-r PROCESS:FD FD:STDOUT out-w PROCESS:FD
   PROCESS:SPAWN PID>N WRITER-PID !
   life-r FD>N CLOSE-N out-w FD>N CLOSE-N
   life-w FD>N HOLDER-LIFE !  out-r FD>N WRITER-OUT !
   WRITER-OUT @ s" refused" EXPECT
   LOCK$ FS:EXISTS? TFALSE  SIBLINGS 0 T=
   HOLDER-LIFE @ CLOSE-N 0 HOLDER-LIFE !
   WRITER-DONE
   TRACE-TEXT s" (INJECTED)" STR:COUNT-SUB 1 T=
   LOCK$ FS:EXISTS? TTRUE  SIBLINGS 0 T=
   WRITTEN? TTRUE ;

\ A waiter a failed case left, halted and given back.
: WAITER-FREED ( -- )
   WAITER @ NULL-PTR = if exit then
   WAITER @ TASK:HALT  WAITER @ TASK:JOIN drop  WAITER @ TASK:FREE  NULL-PTR WAITER ! ;
\ The case run, and whatever it left given back; a throw fails it, stated,
\ and the next case runs.
: ONE-CASE ( [ -- ] -- ) {: body :}
   body catch {: code:n :}
   code REASON:CAUGHT$ {: why:str :}
   code 0<> code E-PROC-OUTPUT <> and if
      s" throw: " type code FMT:.INT s" : " type why type cr
      s" a case ended by a throw" T-FAIL-AS
   then
   KILL-ALL WAITER-FREED ;
: CASES ( -- )
   STRACE? 0= if s" strace is not on PATH: the writer's trace is strace's" FAILED then
   ['] TRACED-CASE ONE-CASE  ['] HALTED-CASE ONE-CASE  ['] COOPERATING-CASE ONE-CASE
   ['] MAKERS-CASE ONE-CASE  ['] ORDER-CASE ONE-CASE
   ['] LATE-CASE ONE-CASE  ['] TAKEN-CASE ONE-CASE  ['] REFUSED-CASE ONE-CASE ;
: SETUP ( -- )
   s" hb-db-lock-wait" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U ! ;
: RUN ( -- )
   T-RESET SETUP
   ['] CASES catch {: code:n :}
   KILL-ALL DIR$ FS:REMOVE-TREE
   code 0<> if s" a case ended the run" T-FAIL-AS then
   T-REPORT ;
: MAIN ( -- )
   SCRIPT-ARGC 0= if RUN exit then
   0 SCRIPT-ARGV$ s" hold" STR:= if HOLD-MAIN exit then
   0 SCRIPT-ARGV$ s" hold-handle" STR:= if HOLD-HANDLE-MAIN exit then
   0 SCRIPT-ARGV$ s" write" STR:= if WRITE-MAIN exit then
   0 SCRIPT-ARGV$ s" again" STR:= if AGAIN-MAIN exit then
   0 SCRIPT-ARGV$ s" make" STR:= if MAKE-MAIN exit then
   s" db-lock-wait-test: no argument, or hold, hold-handle, write or again PAGES ROOT, or make PAGES ROOT N" type cr
   -1 throw ;
MAIN
;package
