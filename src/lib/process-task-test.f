\ process-task-test.f - two tasks through the per-task process buffers.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-command.f
require src/lib/task.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/fd.f
require src/lib/adt/result.f

package PROCESS-TASK-TEST

\ One task captures children through CMD:RUN-OUTCOME while this thread polls its
\ own always-ready pipe through PROCESS:POLL-IN; both reach src/lib/process.f's per-task
\ buffers. With one shared pollfd slot the capture loop reads a descriptor that is
\ not ready and blocks: this program ran past 90 s without finishing one capture,
\ against under a second with per-task buffers.
\ A shared slot spoils a capture only when a poll lands inside it: four children
\ passed one run in nine and twelve failed or hung in each of twelve runs, so
\ twelve miss it about once in 700 runs.
12 constant PTT-CAPTURES                 \ children the captor runs
50 constant PTT-POLL-MS                  \ one PROCESS:POLL-IN wait

create PTT-BYTE 120 c,                   \ the one byte that keeps the pipe ready

variable PTT-DONE                        \ the captor ran every child
variable PTT-DID                         \ children the captor actually ran to the end
variable PTT-CAP-BAD                     \ children that did not exit 0 with "hello"
variable PTT-POLLS
variable PTT-POLL-BAD                    \ polls that did not answer the one ready byte
variable PTT-PIPE-R
variable PTT-PIPE-W

TASK:MIN-STACK TASK:TASK PTT-CAPTOR

\ Each child program's path, its leading arguments staged: hello echoed, the
\ arguments after it said, the environment entry HABU_CMD_TASK listed and stdin
\ copied. Windows runs cmd.exe builtins and more.com, which end with CRLF.
HB-TARGET-WINDOWS? 0= [if]
: PTT-HELLO ( CMD:command -- CMD:command str )
   s" hello" CMD:ARG+ s" /bin/echo" ;
: PTT-SAY ( CMD:command -- CMD:command str ) s" /usr/bin/printf" ;
: PTT-ENV ( CMD:command -- CMD:command str ) s" /usr/bin/env" ;
: PTT-COPY ( -- str ) s" /bin/cat" ;
: PTT-EOL$ ( -- str ) s\" \n" ;
: PTT-SAID$ ( -- str ) s" " ;
: PTT-COPIED$ ( -- str ) s" " ;
[then]
HB-TARGET-WINDOWS? [if]
\ The System32 paths of cmd.exe and more.com, made at load, before any task
\ reads them.
create PTT-CMD-PATH PATH-CAP allot
variable PTT-CMD-U
create PTT-MORE-PATH PATH-CAP allot
variable PTT-MORE-U

: PTT-SYS+ ( str ^u8 ^n -- ) {: s:str at:^ u:^ :}
   s STR:DATA at u @ + s STR:LEN BYTE-COPY
   s STR:LEN u +! ;

: PTT-SYS! ( str ^u8 ^n -- ) {: name:str at:^ u:^ :}
   0 u !
   s" SystemRoot" GETENV at u PTT-SYS+
   s" \System32\" at u PTT-SYS+  name at u PTT-SYS+ ;

s" cmd.exe" PTT-CMD-PATH PTT-CMD-U PTT-SYS!
s" more.com" PTT-MORE-PATH PTT-MORE-U PTT-SYS!

\ cmd.exe's path, `/c` and the builtin staged.
: PTT-CMD ( CMD:command str -- CMD:command str )
   {: word:str :}
   s" /c" CMD:ARG+ word CMD:ARG+ PTT-CMD-PATH PTT-CMD-U @ >str ;

: PTT-HELLO ( CMD:command -- CMD:command str )
   s" echo" PTT-CMD {: p:str :} s" hello" CMD:ARG+ p ;
: PTT-SAY ( CMD:command -- CMD:command str ) s" echo" PTT-CMD ;
: PTT-ENV ( CMD:command -- CMD:command str )
   s" set" PTT-CMD {: p:str :} s" HABU_CMD_TASK" CMD:ARG+ p ;
: PTT-COPY ( -- str ) PTT-MORE-PATH PTT-MORE-U @ >str ;
: PTT-EOL$ ( -- str ) s\" \r\n" ;
: PTT-SAID$ ( -- str ) s\" \r\n" ;
: PTT-COPIED$ ( -- str ) s\" \r\n" ;
[then]

\ Whether out is head followed by tail.
: PTT-LINE? ( str str str -- bool ) {: out:str head:str tail:str :}
   out STR:LEN head STR:LEN tail STR:LEN + <> if false exit then
   out head STR:STARTS-WITH? out tail STR:ENDS-WITH? and ;

: PTT-CAP-BAD+ ( -- )
   PTT-CAP-BAD @ 1 + PTT-CAP-BAD ! ;

\ Runs INSIDE the captor task, so it asserts nothing: it counts, and this
\ thread reads the counts after the join.
: PTT-ONE-CAPTURE ( CMD:command -- CMD:command )
   CMD:RESET
   PTT-HELLO PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N 0<> if PTT-CAP-BAD+ then
   CMD:OUT$ s" hello" PTT-EOL$ PTT-LINE? 0= if PTT-CAP-BAD+ then
   PTT-DID @ 1 + PTT-DID ! ;

: PTT-CAPTURE-ALL ( CMD:command -- CMD:command )
   0 begin dup PTT-CAPTURES < while
      swap PTT-ONE-CAPTURE swap
      1 +
   repeat drop ;

\ The answer is stored BEFORE the done flag, so this thread never reaches
\ TASK:JOIN between the last capture and TASK:RETURN.
: PTT-CAPTOR-BODY ( -- )
   [: PTT-CAPTURE-ALL ;] CMD:WITH-COMMAND
   PTT-DID @ TASK:RETURN
   1 PTT-DONE ! ;

: PTT-POLL-ONCE ( -- )
   PTT-PIPE-R @ >FD PTT-POLL-MS >MS PROCESS:POLL-IN COUNT>N 1 <> if
      PTT-POLL-BAD @ 1 + PTT-POLL-BAD !
   then
   PTT-POLLS @ 1 + PTT-POLLS ! ;

\ Polls this thread's own pipe until the captor has ended.
: PTT-POLL-UNTIL-DONE ( -- )
   begin PTT-CAPTOR TASK:DONE? 0= while
      PTT-POLL-ONCE
   repeat ;

\ Joins a worker, read here because a task asserts nothing: the answer it
\ returned must be want, and a code it threw fails.
: PTT-JOIN= ( ^n n -- )
   {: t:^ want:n :}
   t TASK:JOIN MATCH result
     ok  OF want T= ENDOF
     err OF 0 T= ENDOF
   ;MATCH ;

\ A worker's answer: what it returned, or the code it threw.
: PTT-JOIN-CODE ( ^n -- n )
   TASK:JOIN MATCH result
     ok  OF ENDOF
     err OF ENDOF
   ;MATCH ;

\ Joins two workers that wait on each other before reading either, and answers
\ true when both answered 0. A worker that fails ends its peer's wait with its
\ code, and the case reads nothing the workers left.
: PTT-JOIN-PAIR ( ^n ^n -- bool )
   {: ta:^ tb:^ :}
   ta PTT-JOIN-CODE tb PTT-JOIN-CODE {: a:n b:n :}
   a 0<> if a 0 T= then
   b 0<> if b 0 T= then
   a 0= b 0= and ;

: PTT-CONCURRENT-CAPTURE-AND-POLL ( -- )
   0 PTT-DONE !  0 PTT-DID !  0 PTT-CAP-BAD !  0 PTT-POLLS !  0 PTT-POLL-BAD !
   FD:PIPE-PAIR {: rd:fd wr:fd :}
   rd FD>N PTT-PIPE-R !
   wr FD>N PTT-PIPE-W !
   wr FD>N PTT-BYTE 1 >str write 1 T=
   ['] PTT-CAPTOR-BODY PTT-CAPTOR TASK:ACTIVATE
   PTT-POLL-UNTIL-DONE
   PTT-PIPE-R @ close
   PTT-PIPE-W @ close
   PTT-CAPTOR PTT-CAPTURES PTT-JOIN=
   PTT-CAP-BAD @ 0 T=
   PTT-POLL-BAD @ 0 T=
   PTT-POLLS @ 0 > TTRUE ;

\ Task A states its arguments, task B states its own in between, and A's run
\ must still be A's command; with one process-wide command A ran B's arguments.
\ The two-command handshake forces the
\ interleave every round; the four-command case relies on four tasks
\ interleaving over their spawns.
3 constant PTT-ROUNDS

TASK:MIN-STACK TASK:TASK PTT-A
TASK:MIN-STACK TASK:TASK PTT-B

variable PTT-A-READY                     \ rounds task A has stated its arguments for
variable PTT-B-DONE                      \ rounds task B has run its own command for

\ Runs INSIDE a worker, so it asserts nothing: a bad completion throws and the
\ join reports the code; a wrong capture is counted and returned.
: PTT-PRINT ( CMD:command str -- CMD:command )
   PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME
   MATCH PROCESS:ending
      exited OF 0<> if E-PROC-OUTPUT throw then ENDOF
      signaled OF drop E-PROC-OUTPUT throw ENDOF
      timeout OF E-PROC-TIMEOUT throw ENDOF
   ;MATCH ;

\ ( bad round -- bad round+1 ): the counter rides the stack because a local
\ binds once per definition, so a round cannot bind one of its own.
: PTT-A-ROUND ( CMD:command n n -- CMD:command n n )
   {: bad:n r:n :}
   CMD:RESET
   PTT-SAY {: say:str :}
   s" alpha" CMD:ARG+
   r 1 + PTT-A-READY atomic!
   PTT-B-DONE r 1 + PTT-B TEST-WAIT:FOR-CELL
   say PTT-PRINT
   CMD:OUT$ s" alpha" PTT-SAID$ PTT-LINE? if bad else bad 1 + then
   r 1 + ;

: PTT-A-RUN ( CMD:command -- n CMD:command )
   0 0 begin dup PTT-ROUNDS < while
      PTT-A-ROUND
   repeat drop swap ;

: PTT-A-BODY ( -- ) [: PTT-A-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-B-ROUND ( CMD:command n n -- CMD:command n n )
   {: bad:n r:n :}
   PTT-A-READY r 1 + PTT-A TEST-WAIT:FOR-CELL
   CMD:RESET
   PTT-SAY {: say:str :}
   s" beta" CMD:ARG+
   say PTT-PRINT
   CMD:OUT$ s" beta" PTT-SAID$ PTT-LINE? {: kept:bool :}
   r 1 + PTT-B-DONE atomic!
   kept if bad else bad 1 + then
   r 1 + ;

: PTT-B-RUN ( CMD:command -- n CMD:command )
   0 0 begin dup PTT-ROUNDS < while
      PTT-B-ROUND
   repeat drop swap ;

: PTT-B-BODY ( -- ) [: PTT-B-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-TWO-COMMANDS ( -- )
   0 PTT-A-READY !  0 PTT-B-DONE !
   ['] PTT-A-BODY PTT-A TASK:ACTIVATE
   ['] PTT-B-BODY PTT-B TASK:ACTIVATE
   PTT-A PTT-B PTT-JOIN-PAIR drop ;      \ each answers its rounds whose capture was not its own

\ Each task holds its own environment entry and its own stdin across a run, so
\ every part of a context the tasks could have shared is read back per task.
TASK:MIN-STACK TASK:TASK PTT-T0
TASK:MIN-STACK TASK:TASK PTT-T1
TASK:MIN-STACK TASK:TASK PTT-T2
TASK:MIN-STACK TASK:TASK PTT-T3

: PTT-VALUE$ ( n -- str ) {: ix:n :}
   ix 0 = if s" zero" exit then
   ix 1 = if s" one" exit then
   ix 2 = if s" two" exit then
   s" three" ;

: PTT-ENV-OUT$ ( n -- str ) {: ix:n :}
   ix 0 = if s" HABU_CMD_TASK=zero" exit then
   ix 1 = if s" HABU_CMD_TASK=one" exit then
   ix 2 = if s" HABU_CMD_TASK=two" exit then
   s" HABU_CMD_TASK=three" ;

: PTT-STDIN$ ( n -- str ) {: ix:n :}
   ix 0 = if s" stdin for zero" exit then
   ix 1 = if s" stdin for one" exit then
   ix 2 = if s" stdin for two" exit then
   s" stdin for three" ;

: PTT-RUN-OK ( CMD:command str -- CMD:command )
   PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if rc throw then ;

: PTT-ENV-ROUND ( CMD:command n n -- CMD:command n )
   {: bad:n ix:n :}
   CMD:RESET
   CMD:ENV-HERMETIC
   s" HABU_CMD_TASK" ix PTT-VALUE$ CMD:ENV+
   PTT-ENV PTT-RUN-OK
   CMD:OUT$ ix PTT-ENV-OUT$ PTT-EOL$ PTT-LINE? if bad else bad 1 + then ;

: PTT-STDIN-ROUND ( CMD:command n n -- CMD:command n )
   {: bad:n ix:n :}
   CMD:RESET
   ix PTT-STDIN$ CMD:IN!
   PTT-COPY PTT-RUN-OK
   CMD:OUT$ ix PTT-STDIN$ PTT-COPIED$ PTT-LINE? if bad else bad 1 + then ;

: PTT-T-ROUND ( CMD:command n n n -- CMD:command n n ) {: bad:n r:n ix:n :}
   bad ix PTT-ENV-ROUND ix PTT-STDIN-ROUND
   r 1 + ;

\ Task ix answers the rounds whose capture was not its own.
: PTT-T-RUN ( n CMD:command -- n CMD:command )
   >r {: ix:n :} r>
   0 0 begin dup PTT-ROUNDS < while
      ix PTT-T-ROUND
   repeat drop swap ;

: PTT-T0-BODY ( -- ) 0 [: PTT-T-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;
: PTT-T1-BODY ( -- ) 1 [: PTT-T-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;
: PTT-T2-BODY ( -- ) 2 [: PTT-T-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;
: PTT-T3-BODY ( -- ) 3 [: PTT-T-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-FOUR-COMMANDS ( -- )
   ['] PTT-T0-BODY PTT-T0 TASK:ACTIVATE
   ['] PTT-T1-BODY PTT-T1 TASK:ACTIVATE
   ['] PTT-T2-BODY PTT-T2 TASK:ACTIVATE
   ['] PTT-T3-BODY PTT-T3 TASK:ACTIVATE
   PTT-T0 0 PTT-JOIN=
   PTT-T1 0 PTT-JOIN=
   PTT-T2 0 PTT-JOIN=
   PTT-T3 0 PTT-JOIN= ;

\ This thread spawns both children before a task starts, because the argv table
\ is process-wide. Then it waits out a window on the held child while one task
\ reaps the sleeper and another captures a command of its own context. Each
\ answers for its own pid: the sleeper's exit, the capture's output and status,
\ and the window's timeout, after which the held child is still ours to reap.
300 constant PTT-HOLD-MS                 \ outlasts the sleeper and the captured child

TASK:MIN-STACK TASK:TASK PTT-WAITER
TASK:MIN-STACK TASK:TASK PTT-CAPTURER

variable PTT-SLEEPER                     \ exits 22 a fifth of a second after its spawn
variable PTT-HELD                        \ exits 21 once its stdin closes
variable PTT-HELD-W                      \ that stdin's write end

: PTT-SH-ARGS ( str -- )
   {: s:str :}
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s PROC-ARGV+ ;

: PTT-HOLD-SCRIPT ( -- str )
   s" read x; exit 21" ;

\ Both pipe ends are close-on-exec, so the held child's stdin is the one copy
\ on its fd 0 and closing the write end here releases it.
: PTT-SPAWN-CHILDREN ( -- )
   s" sleep 0.2; exit 22" PTT-SH-ARGS
   s" /bin/sh" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO PID>N PTT-SLEEPER !
   FD:PIPE-PAIR {: in-r:fd in-w:fd :}
   in-r FD:FD-CLOEXEC!  in-w FD:FD-CLOEXEC!
   PTT-HOLD-SCRIPT PTT-SH-ARGS
   s" /bin/sh" in-r -1 >FD -1 >FD PROC-SPAWN-ARGV-IO PID>N PTT-HELD !
   in-r FD>N close
   in-w FD>N PTT-HELD-W ! ;

\ Runs INSIDE a worker: answers the sleeper's rc.
: PTT-WAITER-BODY ( -- )
   PTT-SLEEPER @ >PID PROCESS:WAIT
   PROCESS:STATUS>RC RC>N TASK:RETURN ;

\ 0 when `/bin/sh -c script` printed exactly want, else 1.
: PTT-SH-PRINTS ( CMD:command str str -- n CMD:command )
   {: script:str want:str :}
   s" -c" CMD:ARG+
   script CMD:ARG+
   s" /bin/sh" PTT-RUN-OK
   CMD:OUT$ want STR:= if 0 else 1 then swap ;

: PTT-CAPTURER-RUN ( CMD:command -- n CMD:command )
   s" sleep 0.2; printf capture-ok" s" capture-ok" PTT-SH-PRINTS ;

: PTT-CAPTURER-BODY ( -- ) [: PTT-CAPTURER-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-WAITS-BESIDE-CAPTURE ( -- )
   PTT-SPAWN-CHILDREN
   ['] PTT-WAITER-BODY PTT-WAITER TASK:ACTIVATE
   ['] PTT-CAPTURER-BODY PTT-CAPTURER TASK:ACTIVATE
   PTT-HELD @ >PID PTT-HOLD-MS >MS PROCESS:WAIT-BOUNDED T-ENDING-TIMEOUT
   PTT-WAITER 22 PTT-JOIN=
   PTT-CAPTURER 0 PTT-JOIN=
   PTT-HELD-W @ close
   PTT-HELD @ >PID PROCESS:WAIT PROCESS:STATUS>ENDING {: done :}
   PTT-HOLD-SCRIPT s" " s" " done 21 T-ENDING-EXITED= ;

\ Each child receives a different argv, environment and 70 KiB stdin, and its
\ stdout, the mark line and that stdin, outgrows the capture's first region. A
\ task asserts nothing: it records what its scope read, and this thread checks.
70000 constant PTT-GROW-U
create PTT-GROW-IN-A PTT-GROW-U allot
create PTT-GROW-IN-B PTT-GROW-U allot
variable PTT-GROW-OUT-A-U
variable PTT-GROW-OUT-B-U
variable PTT-GROW-ERR-A-U
variable PTT-GROW-ERR-B-U
variable PTT-GROW-A-BAD                  \ 1: stdout was not the mark line and the stdin
variable PTT-GROW-B-BAD
TASK:MIN-STACK TASK:TASK PTT-GROW-TA
TASK:MIN-STACK TASK:TASK PTT-GROW-TB

: PTT-GROW-STAGE ( CMD:command str str -- CMD:command )
   {: v:str script:str :}
   CMD:ENV-HERMETIC
   s" PTT_MARK" v CMD:ENV+
   s" -c" CMD:ARG+
   script CMD:ARG+ ;

\ The rc of /bin/sh run with the PTT-GROW-U bytes at in as its stdin.
: PTT-GROW-RUN ( CMD:command ^u8 -- CMD:command n )
   PTT-GROW-U >str CMD:IN!
   s" /bin/sh" PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N ;

\ 0 when stdout is the mark line followed by the whole stdin at in, else 1.
: PTT-GROW-BAD ( CMD:command str ^u8 -- CMD:command n )
   {: mark:str in:^ :}
   CMD:OUT$ {: out:str :}
   out STR:LEN mark STR:LEN PTT-GROW-U + <> if 1 exit then
   out STR:DATA mark STR:LEN >str mark STR:=
   out STR:DATA mark STR:LEN + PTT-GROW-U >str in PTT-GROW-U >str STR:= and if 0 else 1 then ;

: PTT-GROW-A-RUN ( CMD:command -- n CMD:command )
   s" alpha" s" echo A:$PTT_MARK; /bin/cat" PTT-GROW-STAGE
   1 PTT-A-READY atomic!
   PTT-B-DONE 1 PTT-GROW-TB TEST-WAIT:FOR-CELL
   PTT-GROW-IN-A PTT-GROW-RUN {: rc:n :}
   CMD:OUT$ STR:LEN PTT-GROW-OUT-A-U !
   CMD:ERR$ STR:LEN PTT-GROW-ERR-A-U !
   S\" A:alpha\n" PTT-GROW-IN-A PTT-GROW-BAD PTT-GROW-A-BAD !
   rc swap ;

: PTT-GROW-B-RUN ( CMD:command -- n CMD:command )
   s" beta" s" echo B:$PTT_MARK; /bin/cat" PTT-GROW-STAGE
   1 PTT-B-DONE atomic!
   PTT-A-READY 1 PTT-GROW-TA TEST-WAIT:FOR-CELL
   PTT-GROW-IN-B PTT-GROW-RUN {: rc:n :}
   CMD:OUT$ STR:LEN PTT-GROW-OUT-B-U !
   CMD:ERR$ STR:LEN PTT-GROW-ERR-B-U !
   S\" B:beta\n" PTT-GROW-IN-B PTT-GROW-BAD PTT-GROW-B-BAD !
   rc swap ;

: PTT-GROW-A-BODY ( -- ) [: PTT-GROW-A-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;
: PTT-GROW-B-BODY ( -- ) [: PTT-GROW-B-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-GROW-CAPTURES ( -- )
   PTT-GROW-U 0 ?do
      97 PTT-GROW-IN-A i + c!
      98 PTT-GROW-IN-B i + c!
   loop
   0 PTT-A-READY ! 0 PTT-B-DONE !
   ['] PTT-GROW-A-BODY PTT-GROW-TA TASK:ACTIVATE
   ['] PTT-GROW-B-BODY PTT-GROW-TB TASK:ACTIVATE
   PTT-GROW-TA PTT-GROW-TB PTT-JOIN-PAIR 0= if exit then
   PTT-GROW-OUT-A-U @ PTT-GROW-U 8 + T=
   PTT-GROW-OUT-B-U @ PTT-GROW-U 7 + T=
   PTT-GROW-ERR-A-U @ 0 T= PTT-GROW-ERR-B-U @ 0 T=
   PTT-GROW-A-BAD @ 0 T= PTT-GROW-B-BAD @ 0 T= ;

\ Three tasks capture /usr/bin/true beside one whose shells leave a five-second
\ sleep behind and one that lists /dev/fd. A spawned child gets exactly its
\ map, fds 0, 1 and 2. Failure cases: a spawn that also passes another task's
\ capture pipe or /dev/null reaches the sleep, which holds a capture's write
\ end past its deadline (a timeout), and shows in a listing as a descriptor
\ the quiet baseline lacks (a leak).
100 constant PTT-INHERIT-CAPTURES        \ captures per capture task
3000 constant PTT-INHERIT-MS             \ one capture's deadline, inside the sleep's 5 s
256 constant PTT-FD-BASE-CAP

TASK:MIN-STACK TASK:TASK PTT-I0
TASK:MIN-STACK TASK:TASK PTT-I1
TASK:MIN-STACK TASK:TASK PTT-I2
TASK:MIN-STACK TASK:TASK PTT-SH
TASK:MIN-STACK TASK:TASK PTT-LS

variable PTT-INHERIT-ON                  \ the shell and listing tasks run while set
variable PTT-INHERIT-TIMEOUTS
variable PTT-INHERIT-BAD                 \ children that did not exit 0
variable PTT-INHERIT-LEAKS               \ listings unlike the baseline
create PTT-FD-BASE PTT-FD-BASE-CAP allot
variable PTT-FD-BASE-U

\ Runs INSIDE a worker, so it counts and asserts nothing.
: PTT-INHERIT-COUNT ( PROCESS:ending -- )
   MATCH PROCESS:ending
      exited OF 0<> if 1 PTT-INHERIT-BAD atomic-add drop then ENDOF
      signaled OF drop 1 PTT-INHERIT-BAD atomic-add drop ENDOF
      timeout OF 1 PTT-INHERIT-TIMEOUTS atomic-add drop ENDOF
   ;MATCH ;

: PTT-INHERIT-RUN ( CMD:command -- CMD:command )
   PTT-INHERIT-CAPTURES 0 ?do
      CMD:RESET
      s" /usr/bin/true" PTT-INHERIT-MS >MS CMD:RUN-OUTCOME
      PTT-INHERIT-COUNT
   loop ;

: PTT-I-BODY ( -- ) [: PTT-INHERIT-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

\ The shell exits at once; its sleep keeps every descriptor the shell inherited.
: PTT-SH-RUN ( CMD:command -- CMD:command )
   begin
      CMD:RESET
      s" -c" CMD:ARG+
      s" /bin/sleep 5 </dev/null >/dev/null 2>&1 &" CMD:ARG+
      s" /bin/sh" PTT-INHERIT-MS >MS CMD:RUN-OUTCOME PTT-INHERIT-COUNT
      PTT-INHERIT-ON atomic@ 0=
   until ;

: PTT-SH-BODY ( -- ) [: PTT-SH-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

: PTT-LIST-FDS ( CMD:command -- CMD:command PROCESS:ending )
   CMD:RESET
   s" /dev/fd" CMD:ARG+
   s" /bin/ls" PTT-INHERIT-MS >MS CMD:RUN-OUTCOME ;

: PTT-LS-RUN ( CMD:command -- CMD:command )
   begin
      PTT-LIST-FDS PTT-INHERIT-COUNT
      CMD:OUT$ PTT-FD-BASE PTT-FD-BASE-U @ >str STR:= 0= if
         1 PTT-INHERIT-LEAKS atomic-add drop
      then
      PTT-INHERIT-ON atomic@ 0=
   until ;

: PTT-LS-BODY ( -- ) [: PTT-LS-RUN ;] CMD:WITH-COMMAND 0 TASK:RETURN ;

: PTT-FD-BASE! ( CMD:command -- CMD:command )
   PTT-LIST-FDS PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ {: out:str :}
   out STR:LEN PTT-FD-BASE-CAP <= TTRUE
   out STR:DATA PTT-FD-BASE out STR:LEN BYTE-COPY
   out STR:LEN PTT-FD-BASE-U ! ;

: PTT-FD-BASELINE ( -- ) [: PTT-FD-BASE! ;] CMD:WITH-COMMAND ;

: PTT-NO-INHERIT ( -- )
   0 PTT-INHERIT-TIMEOUTS !  0 PTT-INHERIT-BAD !  0 PTT-INHERIT-LEAKS !
   PTT-FD-BASELINE
   1 PTT-INHERIT-ON !
   ['] PTT-SH-BODY PTT-SH TASK:ACTIVATE
   ['] PTT-LS-BODY PTT-LS TASK:ACTIVATE
   ['] PTT-I-BODY PTT-I0 TASK:ACTIVATE
   ['] PTT-I-BODY PTT-I1 TASK:ACTIVATE
   ['] PTT-I-BODY PTT-I2 TASK:ACTIVATE
   PTT-I0 0 PTT-JOIN=
   PTT-I1 0 PTT-JOIN=
   PTT-I2 0 PTT-JOIN=
   0 PTT-INHERIT-ON atomic!
   PTT-SH 0 PTT-JOIN=
   PTT-LS 0 PTT-JOIN=
   PTT-INHERIT-TIMEOUTS @ 0 T=
   PTT-INHERIT-LEAKS @ 0 T=
   PTT-INHERIT-BAD @ 0 T= ;

\ Failure cases: a ready cancellation must wake a capture blocked writing its
\ stdin, run caller cleanup, and leave the other command alone. Descendants can
\ hold capture pipes open; EOF can precede child exit. Neither may turn
\ cancellation into a blocking reap. HALT remains cooperative: explicit
\ cancellation is the pipe, never PAUSE. The throw ends the command's scope, so
\ the caller catches it outside CMD:WITH-COMMAND.
variable PTT-CANCEL-R
variable PTT-CANCEL-W
variable PTT-CANCEL-MODE
variable PTT-CANCEL-CLEAN
variable PTT-CANCEL-CODE
variable PTT-CANCEL-PID
create PTT-CANCEL-BYTE 99 c,

: PTT-CANCEL-SCRIPT ( -- str )
   PTT-CANCEL-MODE @ 1 = if
      s" sleep 10 & printf out; printf err >&2; wait" exit
   then
   PTT-CANCEL-MODE @ 2 = if
      s" printf out; printf err >&2; exec 0<&- 1>&- 2>&-; exec sleep 10" exit
   then
   s" printf out; printf err >&2; exec sleep 10" ;

\ Mode 3 runs through RUN-RC, the others through RUN-OUTCOME.
: PTT-CANCEL-RUN ( CMD:command -- CMD:command )
   PTT-CANCEL-R @ >FD CMD:CANCEL-FD!
   s" -c" CMD:ARG+
   PTT-CANCEL-SCRIPT CMD:ARG+
   PTT-GROW-IN-A PTT-GROW-U >str CMD:IN!
   PTT-CANCEL-MODE @ 3 = if
      s" /bin/sh" PROCESS:WAIT-FOREVER CMD:RUN-RC drop exit
   then
   s" /bin/sh" PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME drop ;

: PTT-CANCEL-CLEANUP ( -- )
   1 PTT-CANCEL-CLEAN atomic! ;

: PTT-CANCEL-BODY ( -- )
   [: [: [: PTT-CANCEL-RUN ;] CMD:WITH-COMMAND ;] [: PTT-CANCEL-CLEANUP ;] finally ;]
   catch PTT-CANCEL-CODE !
   PROCESS:PID @ PTT-CANCEL-PID !
   0 TASK:RETURN ;

: PTT-CANCEL-CONTROL-RUN ( CMD:command -- n CMD:command )
   s" sleep 0.2; printf unaffected" s" unaffected" PTT-SH-PRINTS ;

: PTT-CANCEL-CONTROL ( -- )
   [: PTT-CANCEL-CONTROL-RUN ;] CMD:WITH-COMMAND TASK:RETURN ;

: PTT-CANCEL-OPEN ( -- )
   FD:PIPE-PAIR {: rd:fd wr:fd :}
   rd FD:FD-CLOEXEC! wr FD:FD-CLOEXEC!
   rd FD>N PTT-CANCEL-R ! wr FD>N PTT-CANCEL-W ! ;

: PTT-CANCEL-SIGNAL ( -- )
   PTT-CANCEL-W @ PTT-CANCEL-BYTE 1 >str write 1 T= ;

\ Inspect only this live task's process buffers, before JOIN releases its region.
\ Copied bytes establish the capture state, rather than assuming a scheduler
\ delay is long enough. The tree child starts before those bytes are printed.
\ Closed owned descriptors additionally establish the EOF/reap boundary.
: PTT-CANCEL-READY? ( -- bool )
   PTT-A TASK:DONE? if
      PTT-A 0 PTT-JOIN=
      PTT-CANCEL-CODE @ dup 0<> if throw then drop
      E-PROC-OUTPUT throw
   then
   PTT-A PROCESS:PID TASK:HIS atomic@ 0 <= if false exit then
   PTT-A PROCESS:OUT-LEN TASK:HIS atomic@ 3 < if false exit then
   PTT-A PROCESS:ERR-LEN TASK:HIS atomic@ 3 < if false exit then
   PTT-CANCEL-MODE @ 2 <> if true exit then
   PTT-A PROCESS:OUT-R TASK:HIS atomic@ 0 <
   PTT-A PROCESS:ERR-R TASK:HIS atomic@ 0 < and
   PTT-A PROCESS:IN-W TASK:HIS atomic@ 0 < and ;

: PTT-CANCEL-ONE ( n -- )
   PTT-CANCEL-MODE !
   PTT-CANCEL-OPEN
   0 PTT-CANCEL-CLEAN ! 0 PTT-CANCEL-CODE !
   ['] PTT-CANCEL-BODY PTT-A TASK:ACTIVATE
   ['] PTT-CANCEL-CONTROL PTT-B TASK:ACTIVATE
   [: PTT-CANCEL-READY? ;] TEST-WAIT:POLL
   mono-ns {: start:n :}
   PTT-CANCEL-SIGNAL
   PTT-A 0 PTT-JOIN=
   mono-ns start - 1000000000 < TTRUE
   PTT-B 0 PTT-JOIN=
   PTT-CANCEL-CODE @ E-PROC-CANCELLED T=
   PTT-CANCEL-CLEAN atomic@ 1 T=
   PTT-CANCEL-PID @ PROCESS:NO-PID T=
   \ The borrowed fd is still open and its byte was never consumed.
   PTT-CANCEL-W @ close
   PTT-CANCEL-R @ PTT-CANCEL-BYTE 1 SPAN:MAKE read 1 T=
   PTT-CANCEL-R @ close ;

create PTT-CANCEL-MARK PATH-CAP allot
variable PTT-CANCEL-MARK-U

: PTT-CANCEL-MARK$ ( -- str )
   PTT-CANCEL-MARK PTT-CANCEL-MARK-U @ >str ;

: PTT-CANCEL-PRE-RUN ( CMD:command -- CMD:command )
   s" /bin/sh" PROCESS:WAIT-FOREVER CMD:RUN-OUTCOME drop ;

: PTT-CANCEL-PRE-SETUP ( CMD:command -- CMD:command )
   s" -c" CMD:ARG+
   S\" printf spawned > \q$PC_CANCEL_MARK\q" CMD:ARG+
   s" PC_CANCEL_MARK" PTT-CANCEL-MARK$ CMD:ENV+ ;

\ Run the mark command with fd lent to it.
: PTT-CANCEL-PRE-LENT ( n CMD:command -- CMD:command )
   >r {: fd:n :} r>
   PTT-CANCEL-PRE-SETUP
   fd >FD CMD:CANCEL-FD!
   PTT-CANCEL-PRE-RUN ;

\ RESET and a lent PROCESS:NO-FD each disconnect a lent pipe that stays readable.
: PTT-CANCEL-PRE-RELENT ( CMD:command -- CMD:command )
   PTT-CANCEL-PRE-SETUP
   PTT-CANCEL-PRE-RUN
   PTT-CANCEL-MARK$ FS:FILE? TTRUE
   CMD:RESET
   CMD:OUTCOME@ PROCESS:ENDING>RC RC>N 0 T=
   PTT-CANCEL-R @ >FD CMD:CANCEL-FD!
   CMD:RESET
   s" /usr/bin/true" PTT-RUN-OK
   PTT-CANCEL-R @ >FD CMD:CANCEL-FD!
   PROCESS:NO-FD >FD CMD:CANCEL-FD!
   s" /usr/bin/true" PTT-RUN-OK ;

\ A cancelled run leaves its code: OUTCOME@ and RC@ throw it again. The catch
\ sits inside the scope.
: PTT-CANCEL-PRE-KEPT ( CMD:command -- CMD:command )
   PTT-CANCEL-PRE-SETUP
   PTT-CANCEL-R @ >FD CMD:CANCEL-FD!
   [: PTT-CANCEL-PRE-RUN ;] catch E-PROC-CANCELLED T=
   [: CMD:OUTCOME@ drop ;] catch E-PROC-CANCELLED T=
   [: CMD:RC@ drop ;] catch E-PROC-CANCELLED T= ;

: PTT-CANCEL-PRE ( -- )
   FS:CLEANUP-RESET
   s" cmd-cancel" FS:MKTEMP-DIR {: root:str :}
   root FS:CLEANUP-TREE+
   root s" spawned" PTT-CANCEL-MARK FS:JOIN-PATH PTT-CANCEL-MARK-U !
   PTT-CANCEL-OPEN PTT-CANCEL-SIGNAL
   [: PTT-CANCEL-R @ [: PTT-CANCEL-PRE-LENT ;] CMD:WITH-COMMAND ;]
   E-PROC-CANCELLED TTHROWSQ
   [: PTT-CANCEL-PRE-KEPT ;] CMD:WITH-COMMAND
   PTT-CANCEL-MARK$ FS:FILE? TFALSE
   [: PTT-CANCEL-PRE-RELENT ;] CMD:WITH-COMMAND
   \ POLLHUP cancels too, without a byte to read or a writer left alive.
   PTT-CANCEL-W @ close
   PTT-CANCEL-R @ PTT-CANCEL-BYTE 1 SPAN:MAKE read 1 T=
   [: PTT-CANCEL-R @ [: PTT-CANCEL-PRE-LENT ;] CMD:WITH-COMMAND ;]
   E-PROC-CANCELLED TTHROWSQ
   PTT-CANCEL-R @ close
   [: 1000000 [: PTT-CANCEL-PRE-LENT ;] CMD:WITH-COMMAND ;] E-PROC-OUTPUT TTHROWSQ
   FS:CLEANUP-RUN ;

\ These cases need /bin/sh's sub-second sleep, background job, closed standard
\ handles, byte-exact copy of stdin or /dev/fd, which cmd.exe lacks.
HB-TARGET-WINDOWS? 0= [if]
: PTT-SHELL-CASES ( -- )
   s" bounded waits answer for their own pids beside a capture" T-LABEL
   PTT-WAITS-BESIDE-CAPTURE
   s" growing captures keep argv, env, stdin and large stdout apart" T-LABEL
   PTT-GROW-CAPTURES
   s" a capture's descriptors never reach another task's child" T-LABEL
   PTT-NO-INHERIT
   s" cancelling plain, tree-held, EOF and RUN-RC captures isolates another call" T-LABEL
   4 0 ?do i PTT-CANCEL-ONE loop
   s" pre-signalled cancellation never spawns and reset disconnects the lent pipe" T-LABEL
   PTT-CANCEL-PRE ;
[then]
HB-TARGET-WINDOWS? [if]
: PTT-SHELL-CASES ( -- ) ;
[then]

public

: MAIN ( -- )
   T-RESET
   PTT-CONCURRENT-CAPTURE-AND-POLL
   s" a task's own command arguments survive another task's" T-LABEL
   PTT-TWO-COMMANDS
   s" four tasks keep their own environment entry and stdin" T-LABEL
   PTT-FOUR-COMMANDS
   PTT-SHELL-CASES
   T-REPORT
   s" process-task-test: ok" type cr ;

MAIN

;package
