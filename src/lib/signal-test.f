\ signal-test.f - package SIGNAL against real deliveries. This process raises
\ only SIGUSR1 and SIGUSR2: SIGTERM and SIGINT would end the run on any path
\ that reaches them before their disposition is installed. A subject child
\ raises SIGTERM at itself.
\ Off on Windows: every case uses POSIX signals, fork, fcntl or /bin programs.
HB-TARGET-WINDOWS? 0= [if]

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/fd.f
require src/lib/process.f
require src/lib/process-fork.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/task.f
require src/lib/signal.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/signal-children.f
require src/habu/layout.f
require src/lib/time.f
require src/lib/adt/result.f

package SIGNAL-TEST
private

\ src/lib/signal.f selects SA_RESTART and the SIGUSR, SIGSTOP and SIGCONT
\ numbers per target. These arms spell the same platform facts
\ independently, so a wrong library arm fails here; asserting one host's values
\ would make this suite red on the other target. A third target is rejected by
\ name.
: EXPECT-SIGUSR1 ( -- n )
   HB-TARGET-LINUX? if 10 else 30 then ;

: EXPECT-SIGUSR2 ( -- n )
   HB-TARGET-LINUX? if 12 else 31 then ;

: EXPECT-SIGSTOP ( -- n )
   HB-TARGET-LINUX? if 19 else 17 then ;

: EXPECT-SIGCONT ( -- n )
   HB-TARGET-LINUX? if 18 else 19 then ;

: SA-RESTART ( -- n )
   HB-TARGET-LINUX? if $10000000 else 2 then ;

\ glibc supplies the x86-64 restorer when it installs a sigaction, including
\ the default disposition restored by RELEASE. It is part of the observed
\ action flags, while ARM Linux and macOS leave this bit clear.
: EXPECT-FLAGS ( n -- n )
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if $04000000 or then ;

0 constant SA-NO-FLAGS
0 constant SIG-DFL                 \ the handler an unarmed signal carries
$FFFFFFFF constant INT-MASK        \ sa_flags is an int; the cell read carries its padding
1 constant F-GETFD                 \ fcntl's F_GETFD, which src/lib/fd.f does not name

0 constant SIG-BELOW               \ one below the lowest signal sigaction installs
65 constant SIG-ABOVE              \ one above the highest

40 constant QUIET-MS               \ the window a WAIT with nothing raised waits out
10 constant TASK-RAISE-MS          \ the raiser waits this long, inside the main task's sleep
120 constant TASK-SLEEP-MS

400 constant RACE-WINDOW-MS        \ the window both racing tasks give their WAIT
1 constant RACE-SIGNAL             \ the kinds a racing task records
2 constant RACE-TIMEOUT
1 constant NOT-RUN                 \ no throw code and no kind, so an idle task fails

create SIGNO-OUT 1 cells allot    \ the bytes a stub writes for one signal

PTR-VARIABLE ABI-KEPT
variable MAIN-FD-WORD
variable TASK-RAISED
variable WORK-MS                   \ the window FOREVER-WORK's WAIT is given
variable RELEASED-FD

variable A-KIND                    \ what the first racing task's WAIT answered
variable A-SIGNO
variable A-MS
variable B-KIND
variable B-SIGNO
variable B-MS

variable OUTSIDER-CATCH            \ what CATCH, RELEASE and FD threw off-owner
variable OUTSIDER-RELEASE
variable OUTSIDER-FD

create DIE-ROOT PATH-CAP allot     \ the stopped child's scratch, removed at exit
variable DIE-ROOT-U
create DIE-PATH PATH-CAP allot     \ the path the stopped child is judged by
variable DIE-PATH-U

TASK:MIN-STACK TASK:TASK SIG-RAISER
TASK:MIN-STACK TASK:TASK RACER-A
TASK:MIN-STACK TASK:TASK RACER-B
TASK:MIN-STACK TASK:TASK OUTSIDER
TASK:MIN-STACK TASK:TASK WAITER

\ Read in the MAIN task, where the boot wrote it: the fd word's absolute
\ address.
: KEEP-FD-WORD ( -- )
   SIGNAL-ABI:FD ABI-KEPT ! ;

: FD-WORD ( -- ^n )
   ABI-KEPT @ ;

: FD-OPEN? ( n -- bool ) {: fd:n :}
   fd F-GETFD 0 fcntl 0 >= ;

\ F_GETFL reads the flags back, so "INIT asked for non-blocking" and "the
\ descriptor IS non-blocking" are different claims and this is the second one.
: NONBLOCK? ( n -- bool ) {: fd:n :}
   fd FD:F-GETFL 0 fcntl {: flags :}
   flags 0 < if false exit then
   flags FD:O-NONBLOCK and 0 <> ;

: ELAPSED-MS ( n -- n ) {: started:n :}
   mono-ns started - TIME:NS-PER-MS / ;

: REINSTALL ( n -- ) {: sig:n :}
   sig SIGNAL-ABI:STUB SA-RESTART SET-DISPOSITION ;

: RE-DEFAULT ( n -- ) {: sig:n :}
   sig SIG-DFL SA-NO-FLAGS SET-DISPOSITION ;

: OLD-HANDLER ( -- n )
   SA-OLD cell-view @ ;

: OLD-FLAGS ( -- n )
   SA-OLD SA-FLAGS-OFF + cell-view @ INT-MASK and ;

: WANT-SIGNAL ( SIGNAL:signal-result n -- ) {: want:n :}
   MATCH SIGNAL:signal-result
      signal OF want T= ENDOF
      timeout OF 0 want T= ENDOF
   ;MATCH ;

: WANT-TIMEOUT ( SIGNAL:signal-result -- )
   MATCH SIGNAL:signal-result
      signal OF -1 T= ENDOF
      timeout OF 0 0 T= ENDOF
   ;MATCH ;

\ SIGUSR1/2 10/12 on Linux and 30/31 on macOS, SIGSTOP/CONT 19/18 and 17/19,
\ against this file's own arm rather than the library's: a library that spelled
\ one host's number everywhere would agree with itself on both and fail here on
\ one.

: HOST-CASE ( -- )
   s" SIGUSR1 carries this host's number, not the other host's" T-LABEL
   SIGNAL:SIGUSR1 EXPECT-SIGUSR1 T=

   s" ... and so does SIGUSR2" T-LABEL
   SIGNAL:SIGUSR2 EXPECT-SIGUSR2 T=

   s" ... and so does SIGSTOP" T-LABEL
   SIGNAL:SIGSTOP EXPECT-SIGSTOP T=

   s" ... and so does SIGCONT" T-LABEL
   SIGNAL:SIGCONT EXPECT-SIGCONT T= ;

: COLD-CASE ( -- )
   s" FD before INIT is rejected by name" T-LABEL
   [: SIGNAL:FD drop ;] E-SIGNAL-STATE TTHROWSQ

   s" PENDING? before INIT is rejected by name" T-LABEL
   [: SIGNAL:PENDING? drop ;] E-SIGNAL-STATE TTHROWSQ

   s" WAIT before INIT is rejected by name" T-LABEL
   [: 0 >MS SIGNAL:WAIT drop ;] E-SIGNAL-STATE TTHROWSQ

   s" CATCH before INIT is rejected by name" T-LABEL
   [: SIGNAL:SIGUSR1 SIGNAL:CATCH ;] E-SIGNAL-STATE TTHROWSQ

   s" IGNORE before INIT is rejected by name" T-LABEL
   [: SIGNAL:SIGUSR1 SIGNAL:IGNORE ;] E-SIGNAL-STATE TTHROWSQ

   s" RELEASE before INIT is rejected by name" T-LABEL
   [: SIGNAL:RELEASE drop ;] E-SIGNAL-STATE TTHROWSQ ;

: ARMED-CASE ( -- )
   s" INIT armed the fd word with a descriptor" T-LABEL
   FD-WORD @ 0 <> TTRUE

   s" ... which is the write end, not the read end a program polls" T-LABEL
   FD-WORD @ SIGNAL:FD FD>N <> TTRUE

   s" the write end the stub writes really is non-blocking" T-LABEL
   FD-WORD @ NONBLOCK? TTRUE

   s" ... and so is the read end WAIT reads, so a lost race is rejected" T-LABEL
   SIGNAL:FD FD>N NONBLOCK? TTRUE

   s" a second INIT without RELEASE is rejected by name" T-LABEL
   [: SIGNAL:INIT ;] E-SIGNAL-STATE TTHROWSQ ;

\ The facility already ON, as a program that caught SIGUSR1 before its stops.
: STOPS-CASE ( -- )
   s" CATCH-STOPS after INIT and a CATCH is not rejected" T-LABEL
   [: SIGNAL:CATCH-STOPS ;] 0 TTHROWSQ

   s" ... and SIGTERM's handler is the engine's stub" T-LABEL
   SIGNAL:SIGTERM REINSTALL
   OLD-HANDLER SIGNAL-ABI:STUB T= ;

: CAUGHT-CASE ( -- )
   SIGNAL:SIGUSR1 REINSTALL

   s" CATCH installed the engine's published stub, not a Forth word" T-LABEL
   OLD-HANDLER SIGNAL-ABI:STUB T=

   s" ... with SA_RESTART, so a blocked read or write resumes" T-LABEL
   OLD-FLAGS SA-RESTART EXPECT-FLAGS T=

   s" a signal number below the range sigaction installs is rejected" T-LABEL
   [: SIG-BELOW SIGNAL:CATCH ;] E-SIGNAL-NUMBER TTHROWSQ

   s" ... and one above it" T-LABEL
   [: SIG-ABOVE SIGNAL:CATCH ;] E-SIGNAL-NUMBER TTHROWSQ ;

: DELIVERED-CASE ( -- )
   SIGNAL:SIGUSR1 RAISE

   s" a raised signal is answered by WAIT as its own number" T-LABEL
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR1 WANT-SIGNAL

   s" ... once, not once per WAIT" T-LABEL
   0 >MS SIGNAL:WAIT WANT-TIMEOUT ;

: ORDER-CASE ( -- )
   SIGNAL:SIGUSR1 RAISE
   SIGNAL:SIGUSR2 RAISE

   s" two signals raised before one WAIT answer in the order raised" T-LABEL
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR1 WANT-SIGNAL

   s" ... and the second WAIT answers the second" T-LABEL
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR2 WANT-SIGNAL ;

: TIMEOUT-CASE ( -- )
   mono-ns {: started :}
   QUIET-MS >MS SIGNAL:WAIT {: answer :}

   s" WAIT with nothing raised answers a timeout" T-LABEL
   answer WANT-TIMEOUT

   s" ... after waiting out the window it was given" T-LABEL
   started ELAPSED-MS QUIET-MS >= TTRUE ;

: PASSED-CASE ( -- )
   s" a window of 0 with nothing raised answers a timeout" T-LABEL
   0 >MS SIGNAL:WAIT WANT-TIMEOUT

   SIGNAL:SIGUSR2 RAISE
   s" a window of 0 answers a signal already raised" T-LABEL
   0 >MS SIGNAL:WAIT SIGNAL:SIGUSR2 WANT-SIGNAL ;

: PENDING-CASE ( -- )
   s" PENDING? is false with nothing on the descriptor" T-LABEL
   SIGNAL:PENDING? 0= TTRUE

   SIGNAL:SIGUSR2 RAISE

   s" ... true once a signal has been written to it" T-LABEL
   SIGNAL:PENDING? TTRUE

   s" ... and still true, because PENDING? consumes nothing" T-LABEL
   SIGNAL:PENDING? TTRUE

   s" the WAIT that answers it is what consumes it" T-LABEL
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR2 WANT-SIGNAL

   s" ... after which PENDING? is false again" T-LABEL
   SIGNAL:PENDING? 0= TTRUE ;

\ The handler runs on whichever thread the kernel hands the signal to, and the
\ main task is inside TASK:SLEEP for the whole of it.

: RAISER-WORK ( -- )
   TASK-RAISE-MS >MS TASK:SLEEP
   SIGNAL:SIGUSR1 RAISE
   1 TASK-RAISED ! ;

: JOIN-TASK ( ^n -- )
   [: dup TASK:DONE? ;] TEST-WAIT:POLL drop ;

: TASK-CASE ( -- )
   0 TASK-RAISED !
   ['] RAISER-WORK SIG-RAISER TASK:ACTIVATE
   TASK-SLEEP-MS >MS TASK:SLEEP
   SIG-RAISER JOIN-TASK

   s" the spawned task ran and raised the signal" T-LABEL
   TASK-RAISED @ 1 T=

   s" a signal raised while the main task slept is still answered" T-LABEL
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR1 WANT-SIGNAL ;

\ The signal a WAIT of WORK-MS answered, 0 for a timeout.
: FOREVER-WORK ( -- )
   WORK-MS @ >MS SIGNAL:WAIT MATCH SIGNAL:signal-result
      signal OF ENDOF
      timeout OF 0 ENDOF
   ;MATCH TASK:RETURN ;

\ WAITER-BLOCKED returns once the waiter is blocked in its wait, given
\ WAITER-BASE as read before it started.
HB-TARGET-LINUX? [if]
: WAITER-BASE ( -- n ) TEST-WAIT:WAIT-BLOCKED ;

: WAITER-BLOCKED ( n -- ) 1+ WAITER TEST-WAIT:FOR-WAIT-BLOCKED ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in: the raise may come first.
: WAITER-BASE ( -- n ) 0 ;

: WAITER-BLOCKED ( n -- ) drop ;
[then]

: RAISED-LATE ( ms -- ) {: window:ms :}
   window MS>N WORK-MS !
   WAITER-BASE {: blocked:n :}
   ['] FOREVER-WORK WAITER TASK:ACTIVATE
   blocked WAITER-BLOCKED
   SIGNAL:SIGUSR1 RAISE
   WAITER TASK:JOIN MATCH result
      ok OF SIGNAL:SIGUSR1 T= ENDOF
      err OF throw ENDOF
   ;MATCH ;

: FOREVER-CASE ( -- )
   s" TIME:FOREVER waits for a signal raised after the wait began" T-LABEL
   TIME:FOREVER RAISED-LATE

   s" ... and so does a window of -1, poll(2)'s wait without end" T-LABEL
   -1 >MS RAISED-LATE ;

\ Both tasks are blocked in one WAIT window, each on its own task's queue, when
\ the signal lands, so both waits may be answered with POLLIN while only one of
\ them finds four bytes left to read. The loser's read is rejected, it waits
\ again against the deadline it had, and its own window closes on a timeout.
\ With a BLOCKING read end the loser parks in read until the NEXT signal
\ instead, a task that never joins. A loaded host may run a racer only after
\ its window has passed: that WAIT answers a timeout and leaves the signal for
\ the next read. Whatever the host does, the signal is answered once or left,
\ and a timeout comes only after its whole window.

: RACE-RUN ( ^n ^n ^n -- )
   {: kind:^ signo:^ elapsed:^ :}
   mono-ns {: started :}
   RACE-WINDOW-MS >MS SIGNAL:WAIT {: answer :}
   started ELAPSED-MS elapsed !
   answer MATCH SIGNAL:signal-result
      signal OF signo ! RACE-SIGNAL kind ! ENDOF
      timeout OF RACE-TIMEOUT kind ! ENDOF
   ;MATCH ;

: RACE-A-WORK ( -- )
   A-KIND A-SIGNO A-MS RACE-RUN ;

: RACE-B-WORK ( -- )
   B-KIND B-SIGNO B-MS RACE-RUN ;

\ RACERS-BLOCKED returns once both racers are blocked in their WAIT, given
\ WAITER-BASE as read before they started, or once either has ended: a racer
\ run only after its window answered a timeout without blocking.
HB-TARGET-LINUX? [if]
: RACERS-IN? ( n -- n bool ) {: base:n :}
   base
   RACER-A TASK:DONE?  RACER-B TASK:DONE?  or
   TEST-WAIT:WAIT-BLOCKED base 2 + >=  or ;

: RACERS-BLOCKED ( n -- ) ['] RACERS-IN? TEST-WAIT:POLL drop ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in: a sleep stands in for it.
80 constant RACE-ARM-MS

: RACERS-BLOCKED ( n -- ) drop RACE-ARM-MS >MS TASK:SLEEP ;
[then]

\ Whether a racer that answered a timeout had waited out its whole window.
: WAITED-OUT? ( n n -- bool ) {: kind:n elapsed:n :}
   kind RACE-TIMEOUT <>  elapsed RACE-WINDOW-MS >=  or ;

: RACE-CASE ( -- )
   0 A-KIND !  0 A-SIGNO !  0 A-MS !
   0 B-KIND !  0 B-SIGNO !  0 B-MS !
   WAITER-BASE {: base:n :}
   ['] RACE-A-WORK RACER-A TASK:ACTIVATE
   ['] RACE-B-WORK RACER-B TASK:ACTIVATE
   base RACERS-BLOCKED
   SIGNAL:SIGUSR1 RAISE
   RACER-A JOIN-TASK
   RACER-B JOIN-TASK
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF ENDOF
      timeout OF 0 ENDOF
   ;MATCH {: left:n :}

   s" both racing waits answered" T-LABEL
   A-KIND @ 0<>  B-KIND @ 0<>  and TTRUE

   s" the signal raised was answered by one wait or left for the next read" T-LABEL
   A-SIGNO @ B-SIGNO @ + left + SIGNAL:SIGUSR1 T=

   \ A host may run a racer late, so only the lower bound holds.
   s" a wait that answered a timeout had waited out its whole window" T-LABEL
   A-KIND @ A-MS @ WAITED-OUT?  B-KIND @ B-MS @ WAITED-OUT?  and TTRUE ;

\ They install through the one SA-ACT and read back the one SA-OLD, so a second
\ task in either would be overwriting a record the owner is using. FD shares
\ none of that and stays callable.

: OUTSIDER-WORK ( -- )
   [: SIGNAL:SIGUSR1 SIGNAL:CATCH ;] catch OUTSIDER-CATCH !
   [: SIGNAL:RELEASE drop ;] catch OUTSIDER-RELEASE !
   [: SIGNAL:FD drop ;] catch OUTSIDER-FD ! ;

: OWNER-CASE ( -- )
   NOT-RUN OUTSIDER-CATCH !
   NOT-RUN OUTSIDER-RELEASE !
   NOT-RUN OUTSIDER-FD !
   ['] OUTSIDER-WORK OUTSIDER TASK:ACTIVATE
   OUTSIDER JOIN-TASK

   s" CATCH from a task that did not run INIT is rejected by name" T-LABEL
   OUTSIDER-CATCH @ E-SIGNAL-STATE T=

   s" ... and so is RELEASE, which writes the same two records" T-LABEL
   OUTSIDER-RELEASE @ E-SIGNAL-STATE T=

   s" ... while FD, which writes neither, answers that task too" T-LABEL
   OUTSIDER-FD @ 0 T= ;

: RELEASE-CASE ( -- )
   SIGNAL:FD FD>N RELEASED-FD !
   FD-WORD @ MAIN-FD-WORD !
   SIGNAL:SIGUSR1 RAISE
   [: SIGNAL:PENDING? ;] TEST-WAIT:POLL
   SIGNAL:SIGUSR2 SIGNO-OUT cell-view !
   MAIN-FD-WORD @ SIGNO-OUT 4 >str write 4 <> if E-PROC-OUTPUT throw then
   SIGNAL:RELEASE {: last:n :}

   s" RELEASE answers the last of two signals never taken" T-LABEL
   last SIGNAL:SIGUSR2 T=

   s" RELEASE cleared the fd word, so a late signal writes nothing" T-LABEL
   FD-WORD @ 0 T=

   s" ... and the read end a program polled is closed" T-LABEL
   RELEASED-FD @ FD-OPEN? 0= TTRUE

   s" ... as is the write end it had armed" T-LABEL
   MAIN-FD-WORD @ FD-OPEN? 0= TTRUE

   SIGNAL:SIGUSR1 RE-DEFAULT

   s" RELEASE restored the default disposition of a caught signal" T-LABEL
   OLD-HANDLER SIG-DFL T=

   s" ... and took the stub's flags off with it" T-LABEL
   OLD-FLAGS SA-NO-FLAGS EXPECT-FLAGS T=

   SIGNAL:SIGUSR2 RE-DEFAULT

   s" ... for every signal in the caught set, not just the first" T-LABEL
   OLD-HANDLER SIG-DFL T=

   s" the facility rejects its words again once released" T-LABEL
   [: SIGNAL:FD drop ;] E-SIGNAL-STATE TTHROWSQ ;

\ The read end closed: epoll_ctl rejects the POLL with EBADF on the REJECTED
\ arm, so a wait answers at once, never spinning to the deadline.

: BROKEN-CASE ( -- )
   SIGNAL:INIT
   SIGNAL:FD FD>N close-rc drop

   s" PENDING? on a read end poll rejects is not true, it is rejected" T-LABEL
   [: SIGNAL:PENDING? drop ;] E-SIGNAL-POLL TTHROWSQ

   s" WAIT on a read end poll rejects names the poll, not a timeout" T-LABEL
   [: QUIET-MS >MS SIGNAL:WAIT drop ;] E-SIGNAL-POLL TTHROWSQ

   FD-WORD @ MAIN-FD-WORD !
   s" ... and RELEASE names the read it could not make" T-LABEL
   [: SIGNAL:RELEASE drop ;] E-SIGNAL-READ TTHROWSQ

   s" ... and the facility is released" T-LABEL
   [: SIGNAL:FD drop ;] E-SIGNAL-STATE TTHROWSQ

   s" ... with the write end it had armed closed" T-LABEL
   MAIN-FD-WORD @ FD-OPEN? 0= TTRUE ;

\ SIGUSR1 carries SIG_DFL here (case eleven), and its default action ends the
\ process: a raise the ignore did not take ends this run with that signal.

: IGNORE-CASE ( -- )
   SIGNAL:INIT
   SIGNAL:SIGUSR1 SIGNAL:IGNORE

   s" IGNORE leaves the signal ignored" T-LABEL
   SIGNAL:SIGUSR1 SIGNAL:IGNORED? TTRUE

   SIGNAL:SIGUSR1 RAISE

   s" ... so a raise leaves the process running and the pipe empty" T-LABEL
   SIGNAL:PENDING? 0= TTRUE

   \ On SIGUSR2, so that SIGUSR1 reaches RELEASE ignored and never caught.
   s" a later CATCH replaces the ignore, so a raise reaches the pipe" T-LABEL
   SIGNAL:SIGUSR2 SIGNAL:IGNORE
   SIGNAL:SIGUSR2 SIGNAL:CATCH
   SIGNAL:SIGUSR2 RAISE
   TIME:FOREVER SIGNAL:WAIT SIGNAL:SIGUSR2 WANT-SIGNAL

   s" IGNORE rejects a signal number outside the range by name" T-LABEL
   [: SIG-ABOVE SIGNAL:IGNORE ;] E-SIGNAL-NUMBER TTHROWSQ

   s" RELEASE answers 0 when nothing arrived after the last take" T-LABEL
   SIGNAL:RELEASE 0 T=

   SIGNAL:INIT

   s" RELEASE restored the default disposition of an ignored signal" T-LABEL
   SIGNAL:SIGUSR1 SIGNAL:IGNORED? 0= TTRUE

   SIGNAL:RELEASE drop ;

\ The child raises both: the ignored SIGUSR1 leaves it running, and the caught
\ SIGUSR2, back under the default action, ends it.
: FORKED-RAISES ( -- )
   SIGNAL:SIGUSR1 RAISE
   SIGNAL:SIGUSR2 RAISE ;

: FORK-CASE ( -- )
   SIGNAL:INIT
   SIGNAL:SIGUSR1 SIGNAL:IGNORE
   SIGNAL:SIGUSR2 SIGNAL:CATCH
   PROC-FORK:CHECKED {: pid:pid :}
   pid PID>N 0= if [: FORKED-RAISES ;] ERROR:CHILD-TOP then
   pid PROCESS:WAIT PROCESS:STATUS>ENDING {: done :}
   SIGNAL:RELEASE drop

   s" a forked child keeps an ignore and drops the stub of a catch" T-LABEL
   s" FORKED-RAISES" s" " s" " done SIGNAL:SIGUSR2 T-ENDING-SIGNALED= ;

\ A file under the scratch root, made by this process, so the child only
\ registers it.
: DIE-FILE ( str ^u8 -- n )
   {: name:str dst:^ :}
   DIE-ROOT DIE-ROOT-U @ >str name dst FS:JOIN-PATH {: u :}
   dst u >str s" made" FS:ATOMIC-WRITE-FILE
   u ;

: CHILD-WAIT ( str -- str str PROCESS:ending ) {: src:str :}
   SB-RESET s\" require src/lib/signal-children.f\n" SB-APPEND src SB-APPEND
   SB$ TIME:FOREVER SUBJECT:RUN ;

: DIE-WAIT ( -- str str PROCESS:ending )
   SB-RESET s\" require src/lib/signal-children.f\ns\q " SB-APPEND
   DIE-PATH DIE-PATH-U @ >str SB-APPEND
   s\" \q SIGNAL-TEST:DIE-CHILD" SB-APPEND
   SB$ TIME:FOREVER SUBJECT:RUN ;

: DIE-OF-CASE ( -- )
   s" signal-test" FS:MKTEMP-DIR {: root:str :}
   root STR:DATA DIE-ROOT root STR:LEN BYTE-COPY
   root STR:LEN DIE-ROOT-U !
   DIE-ROOT DIE-ROOT-U @ >str FS:CLEANUP-TREE+

   s" stopped" DIE-PATH DIE-FILE DIE-PATH-U !
   DIE-WAIT {: out:str err:str done :}

   s" a child whose exit action throws still dies of the SIGTERM it caught" T-LABEL
   s" DIE-CHILD" out err done SIGNAL:SIGTERM T-ENDING-SIGNALED=

   s" ... after its exit action's throw reached its stderr" T-LABEL
   err s" E-FS-IO" STR:CONTAINS? TTRUE

   s" ... once its exit actions removed the path it registered" T-LABEL
   DIE-PATH DIE-PATH-U @ >str FS:EXISTS? 0= TTRUE ;

: BROKEN-DIE-CASE ( -- )
   s" SIGNAL-TEST:BROKEN-DIE-CHILD" CHILD-WAIT {: out:str err:str done :}
   s" a child whose drain read fails still dies of its signal" T-LABEL
   s" BROKEN-DIE-CHILD" out err done SIGNAL:SIGTERM T-ENDING-SIGNALED= ;

: RESEND-CASE ( -- )
   s" SIGNAL-TEST:RESEND-CHILD" CHILD-WAIT {: out:str err:str done :}
   s" a stub RELEASE replaced sends its signal on to the default" T-LABEL
   s" RESEND-CHILD" out err done
   SIGNAL:SIGUSR1 T-ENDING-SIGNALED= ;

public

: RUN ( -- )
   T-RESET
   HOST-CASE
   COLD-CASE
   SIGNAL:INIT
   KEEP-FD-WORD
   ARMED-CASE
   SIGNAL:SIGUSR1 SIGNAL:CATCH
   SIGNAL:SIGUSR2 SIGNAL:CATCH
   STOPS-CASE
   CAUGHT-CASE
   DELIVERED-CASE
   ORDER-CASE
   TIMEOUT-CASE
   PASSED-CASE
   PENDING-CASE
   TASK-CASE
   FOREVER-CASE
   RACE-CASE
   OWNER-CASE
   RELEASE-CASE
   BROKEN-CASE
   IGNORE-CASE
   FORK-CASE
   DIE-OF-CASE
   BROKEN-DIE-CASE
   RESEND-CASE
   T-REPORT ;

;package

SIGNAL-TEST:RUN
[then]
