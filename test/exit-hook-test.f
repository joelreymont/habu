\ Process exit and the build boundary, one child per case: the exit actions
\ (src/lib/at-exit.f) and the cleanup registry on each exit path, and what a
\ built program keeps from its build, a semaphore its build defined included. A
\ child registers inside this fixture's temp root, so a failing case leaves its
\ evidence where the fixture removes it; it resolves
\ `require src/lib/fs-mutate.f` against the checkout: the cwd, else the tree
\ above the engine.
\ A child is judged by what it left on disk or its exit code, a built program
\ by what it printed or removed.
require src/lib/test/assert.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require test/pcap-result.f
require src/lib/engine-candidate.f
require src/lib/fmt.f
require tools/chain-run.f
require src/lib/build-out.f
require src/lib/time.f
require src/lib/engine-id.f
require src/core/include.f
require src/habu/linker.f
require tools/hb-build-core.f

package EXIT-HOOK-TEST

$10000 constant CAP
4096 constant TEXT-CAP
create OUT CAP allot
create ERR CAP allot
create TEXT-BUF TEXT-CAP allot
create ROOT-BUF PATH-CAP allot
create SCRIPT-BUF PATH-CAP allot
create TREE-BUF PATH-CAP allot
create DRIVER-BUF PATH-CAP allot
create HOME-BUF PATH-CAP allot
create WANT-BUF TEXT-CAP allot
variable TEXT-U
variable ROOT-U
variable SCRIPT-U
variable TREE-U
variable WANT-U

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;
: SCRIPT$ ( -- str ) SCRIPT-BUF SCRIPT-U @ >str ;
: TREE$ ( -- str ) TREE-BUF TREE-U @ >str ;
: TEXT$ ( -- str ) TEXT-BUF TEXT-U @ >str ;

\ Child sources are built a line at a time: one 255-byte source line of this
\ file cannot hold a whole script, and the pieces read as the program they are.
: TEXT+ ( str -- ) {: src:str :}
   TEXT-U @ src STR:LEN + TEXT-CAP > if E-FS-CAPACITY throw then
   src STR:DATA TEXT-BUF TEXT-U @ + src STR:LEN BYTE-COPY
   TEXT-U @ src STR:LEN + TEXT-U ! ;

: PREPARE ( -- )
   FS:CLEANUP-RESET
   s" exit-hook" FS:MKTEMP-DIR {: path:str :}
   path STR:DATA ROOT-BUF path STR:LEN BYTE-COPY path STR:LEN ROOT-U !
   ROOT$ FS:CLEANUP-TREE+ ;

: TREE-PATH ( str -- ) {: name:str :}
   ROOT$ name TREE-BUF FS:JOIN-PATH TREE-U ! ;

\ The script path, the directory the child is told to register, and the two
\ lines every child script starts with.
: CASE-PATHS ( str str -- ) {: script:str tree:str :}
   ROOT$ script SCRIPT-BUF FS:JOIN-PATH SCRIPT-U !
   tree TREE-PATH
   0 TEXT-U !
   S\" require src/lib/fs-mutate.f\n" TEXT+
   S\" : CHILD-TREE ( -- str ) 0 SCRIPT-ARGV$ ;\n" TEXT+ ;

: SHOW-FAILURE ( n n n -- ) {: outu:n erru:n rc:n :}
   s" exit-hook child rc " type rc . cr
   OUT outu >str type ERR erru >str type ;

: EXPECT-RC ( n n n n -- ) {: outu:n erru:n rc:n want:n :}
   rc want = 0= if outu erru rc SHOW-FAILURE then
   rc want T= ;

: ERR-HAS? ( n str -- bool ) {: erru:n want:str :}
   ERR erru >str want STR:CONTAINS? ;

\ The child runs the program at the path with the arguments put so far, and
\ with this process's environment, so TMPDIR and the working directory are the
\ ones the suite itself runs with. Capture gives the child no stdin, so the
\ program's own exit is what the case measures.
: RUN-PATH ( str -- n n n ) {: path:str :}
   PROC-ENV-INHERIT-MISSING
   path
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   outu LEN>N erru LEN>N rc ;

: RUN-ARGS ( -- n n n ) ENGINE-CANDIDATE:PATH$ RUN-PATH ;

\ The script, with the case's directory as its one application argument.
: RUN-CHILD ( -- n n n )
   SCRIPT$ TEXT$ FS:ATOMIC-WRITE-FILE
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   SCRIPT$ PROC-ARGV+
   s" --" PROC-ARGV+
   TREE$ PROC-ARGV+
   RUN-ARGS ;

\ hb-build at the driver path with the flag, if any, the script as its source
\ and the case's path as its -o.
: BUILD-ARGV ( str str -- ) {: driver:str flag:str :}
   SCRIPT$ TEXT$ FS:ATOMIC-WRITE-FILE
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   driver PROC-ARGV+
   s" --" PROC-ARGV+
   flag STR:LEN 0<> if flag PROC-ARGV+ then
   SCRIPT$ PROC-ARGV+
   s" -o" PROC-ARGV+
   TREE$ PROC-ARGV+ ;

: RUN-BUILD-AS ( str -- n n n ) {: flag:str :}
   s" tools/hb-build.f" flag BUILD-ARGV RUN-ARGS ;

\ RUN-BUILD-AS run in the directory, which names the checkout's hb-build.f
\ whole, under the out root a build run here takes, so both share hb's objects.
: RUN-BUILD-IN ( str str -- n n n ) {: flag:str dir:str :}
   SOURCE-ROOT:CWD$ s" tools/hb-build.f" DRIVER-BUF FS:JOIN-PATH {: u:n :}
   DRIVER-BUF u >str flag BUILD-ARGV
   s" HABU_OUT" BUILD-OUT:BASE$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ dir
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE PCAP-RESULT:>N ;

: RUN-BUILD ( -- n n n ) s" " RUN-BUILD-AS ;

\ The program RUN-BUILD wrote, with no arguments.
: RUN-TARGET ( -- n n n )
   PROC-ARGV-ENV-RESET
   TREE$ RUN-PATH ;

: OUT-HAS? ( n str -- bool ) {: outu:n want:str :}
   OUT outu >str want STR:CONTAINS? ;

\ A normal top-level exit reaches the vector.
: CASE-NORMAL ( -- )
   s" normal.f" s" normal-tree" CASE-PATHS
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-TREE FS:CLEANUP-TREE+ ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a normal exit removes the registered tree" T-LABEL
   outu erru rc 0 EXPECT-RC
   erru 0 T=
   TREE$ FS:EXISTS? TFALSE ;

\ `die` writes its message and exits with its own code; the hook runs between
\ the two and the code it is carrying is untouched.
: CASE-DIE ( -- )
   s" die.f" s" die-tree" CASE-PATHS
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-TREE FS:CLEANUP-TREE+ s\q child: dying\q 7 die ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" die removes the registered tree and keeps its exit code" T-LABEL
   outu erru rc 7 EXPECT-RC
   erru s" child: dying" ERR-HAS? TTRUE
   TREE$ FS:EXISTS? TFALSE ;

\ An uncaught top-level throw: 1 is kernel-representable, so the engine exits
\ with the thrown code itself.
: CASE-THROW ( -- )
   s" throw.f" s" throw-tree" CASE-PATHS
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-TREE FS:CLEANUP-TREE+ 1 throw ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" an uncaught throw removes the registered tree" T-LABEL
   outu erru rc 1 EXPECT-RC
   TREE$ FS:EXISTS? TFALSE ;

\ The text the report states after the code: the registered directory and the
\ host's reason, ENOTEMPTY's.
: REPORT-WANT$ ( -- str )
   WANT-U BUF-RESET
   s" cannot remove `" WANT-BUF TEXT-CAP WANT-U BUF-APPEND
   TREE$ WANT-BUF TEXT-CAP WANT-U BUF-APPEND
   s" `: Directory not empty" WANT-BUF TEXT-CAP WANT-U BUF-APPEND
   WANT-BUF WANT-U BUF-LEN@ >str ;

\ A removal that fails is reported on fd 2 and changes nothing else. FS:CLEANUP-RUN
\ no-ops on a path that is already gone, so the failure has to come from a
\ removal the kernel rejects: a non-empty directory registered with FS:CLEANUP-DIR+
\ is rmdir ENOTEMPTY, which fs.f names E-FS-IO (-2105).
: CASE-REPORT ( -- )
   s" report.f" s" report-tree" CASE-PATHS
   S\" require src/lib/fs.f\n" TEXT+
   S\" create CHILD-BUF PATH-CAP allot\n" TEXT+
   S\" : CHILD-INNER ( -- ) CHILD-TREE s\q inner\q CHILD-BUF FS:JOIN-PATH\n" TEXT+
   S\"    {: u :} CHILD-BUF u >str FS:MAKE-DIR ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-INNER CHILD-TREE FS:CLEANUP-DIR+ s\q child: dying\q 9 die ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a cleanup that throws is reported on fd 2 and keeps the exit code" T-LABEL
   outu erru rc 9 EXPECT-RC
   erru s" child: dying" ERR-HAS? TTRUE
   erru s" hb: cleanup at exit threw -2105" ERR-HAS? TTRUE
   erru REPORT-WANT$ ERR-HAS? TTRUE
   TREE$ FS:EXISTS? TTRUE ;

\ A spawn the child catches writes nothing to fd 2; the same one uncaught
\ ends the child with its record, which shows the cause the spawn stated.
: CASE-SPAWN-CAUSE ( -- )
   s" spawn.f" s" spawn-tree" CASE-PATHS
   S\" require src/lib/error.f\nrequire src/lib/process.f\n" TEXT+
   S\" require src/lib/process-command.f\nrequire src/lib/time.f\n" TEXT+
   S\" : CHILD-RUN ( CMD:command -- CMD:command )\n" TEXT+
   S\"    s\q /nonexistent-exit-hook\q TIME:FOREVER CMD:RUN-RC drop ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) [: CHILD-RUN ;] CMD:WITH-COMMAND ;\n" TEXT+
   S\" : CHILD-CAUGHT ( -- ) [: CHILD-MAIN ;] catch\n" TEXT+
   S\"    E-PROC-SPAWN = if s\q caught\q type cr then ;\n" TEXT+
   S\" CHILD-CAUGHT\nCHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" an uncaught spawn failure's record states its cause; a caught one writes nothing" T-LABEL
   outu erru rc EXIT-STATUS:UNCAUGHT EXPECT-RC
   outu s" caught" OUT-HAS? TTRUE
   ERR erru >str s" error[E-PROC-SPAWN]: " STR:STARTS-WITH? TTRUE
   0 TEXT-U !
   s"   = reason: cannot start `/nonexistent-exit-hook`: " TEXT+
   OS-FILE:ENOENT FS:ERRNO$ TEXT+
   ERR erru >str TEXT$ STR:COUNT-SUB 1 T=
   ERR erru >str s" error[" STR:COUNT-SUB 1 T= ;

\ Actions run newest first, each taken off before it runs. The child's action,
\ added after the registry's, dies inside `die`'s call of the vector, which runs
\ the older actions in turn, so the tree goes and the process exits 3, the
\ action's code, not 5: the action's `die` exits before the outer exit_group.
: CASE-CHAIN ( -- )
   s" chain.f" s" chain-tree" CASE-PATHS
   S\" require src/lib/at-exit.f\n" TEXT+
   S\" : CHILD-ACTION ( -- ) s\q action: dying\q 3 die ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-TREE FS:CLEANUP-TREE+\n" TEXT+
   S\"    [: CHILD-ACTION ;] AT-EXIT:ADD s\q outer: dying\q 5 die ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" an action that dies leaves the older actions to run" T-LABEL
   outu erru rc 3 EXPECT-RC
   erru s" outer: dying" ERR-HAS? TTRUE
   erru s" action: dying" ERR-HAS? TTRUE
   TREE$ FS:EXISTS? TFALSE ;

\ An action that throws, added while `die` runs inside a `catch`. The engine
\ runs the vector with the handler chain empty, so the throw is uncaught and
\ ends the process with the action's code, as CASE-CHAIN's action ends it with
\ its own; it never resumes the program's catch, which would return from `die`
\ and print the caught code and `after` on stdout, rc 0.
: CASE-HOOK-THROW ( -- )
   s" hook-throw.f" s" hook-throw-tree" CASE-PATHS
   S\" require src/lib/at-exit.f\n" TEXT+
   S\" : CHILD-ACTION ( -- ) 9 throw ;\n" TEXT+
   S\" : CHILD-ADD ( -- ) [: CHILD-ACTION ;] AT-EXIT:ADD ;\n" TEXT+
   S\" CHILD-ADD\n" TEXT+
   S\" : CHILD-DIE ( n -- ) 0< if s\q neg\q 3 die then ;\n" TEXT+
   S\" : CHILD-MAIN ( -- n ) [: -1 CHILD-DIE ;] catch ;\n" TEXT+
   S\" CHILD-MAIN . cr\n" TEXT+
   S\" s\q after\q type cr\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" an action that throws ends the process instead of returning from die" T-LABEL
   outu erru rc 9 EXPECT-RC
   erru s" neg" ERR-HAS? TTRUE
   outu 0 T= ;

\ An action reads AT-EXIT:EXIT-CODE as the status the process ends with, so
\ a program tells its own exit from a kill that ends it with the same status.
\ Each exit path is its own child: the ending under test ends the process.
: EXIT-CODE-RUN ( str str n -- ) {: ending:str label:str want:n :}
   s" exit-code.f" s" exit-code-tree" CASE-PATHS
   S\" require src/lib/at-exit.f\n" TEXT+
   S\" : CHILD-ACTION ( -- ) s\q code \q type AT-EXIT:EXIT-CODE . cr ;\n" TEXT+
   S\" : CHILD-ADD ( -- ) [: CHILD-ACTION ;] AT-EXIT:ADD ;\n" TEXT+
   S\" CHILD-ADD\n" TEXT+
   ending TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   label T-LABEL
   outu erru rc want EXPECT-RC
   0 TEXT-U !  s" code " TEXT+  want FMT:INT$ TEXT+
   outu TEXT$ OUT-HAS? TTRUE ;

: CASE-EXIT-CODE ( -- )
   S\" s\q x\q 7 die\n" s" an exit action reads die's code" 7 EXIT-CODE-RUN
   S\" 9 throw\n" s" an exit action reads an uncaught throw's code" 9 EXIT-CODE-RUN
   s" " s" an exit action reads 0 at a normal end" 0 EXIT-CODE-RUN ;

\ Action k counts itself into RAN; action 1, added first, runs last and prints
\ the count.
: ACTION-DEF ( n -- ) {: k:n :}
   s" : A" TEXT+ k FMT:INT$ TEXT+
   k 1 = if S\"  ( -- ) RAN @ . cr ;\n" TEXT+ exit then
   S\"  ( -- ) 1 RAN +! ;\n" TEXT+ ;

: ACTION-ADD ( n -- ) {: k:n :}
   s" ' A" TEXT+ k FMT:INT$ TEXT+ S\"  AT-EXIT:ADD\n" TEXT+ ;

\ A program's 70 distinct exit actions all run at its exit.
: CASE-ACTIONS-MANY ( -- )
   s" actions-many.f" s" actions-many-tree" CASE-PATHS
   S\" require src/lib/at-exit.f\nvariable RAN\n" TEXT+
   71 1 ?do i ACTION-DEF i ACTION-ADD loop
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a program's 70 exit actions all run" T-LABEL
   outu erru rc 0 EXPECT-RC
   outu s" 69" OUT-HAS? TTRUE ;

\ Reset k counts itself into RAN in the forked child, which exits with the
\ count.
: RESET-DEF ( n -- ) {: k:n :}
   s" : R" TEXT+ k FMT:INT$ TEXT+ S\"  ( -- ) 1 RAN +! ;  ' R" TEXT+
   k FMT:INT$ TEXT+ S\"  FORK-CHILD:REGISTER\n" TEXT+ ;

\ A build is the boundary under test: the fork resets a source's top level
\ registers are entries in its data, which the built program's forked child runs.
: CASE-RESETS-MANY ( -- )
   s" resets-many.f" s" resets-many-out" CASE-PATHS
   0 TEXT-U !
   S\" require src/lib/process.f\nrequire src/lib/process-fork.f\nrequire src/lib/fork-child.f\nvariable RAN\n" TEXT+
   21 1 ?do i RESET-DEF loop
   S\" : MAIN ( -- ) PROC-FORK:CHECKED {: pid:pid :}\n" TEXT+
   S\"    pid PID>N 0= if s\q \q RAN @ die then\n" TEXT+
   S\"    pid PROCESS:WAIT PROCESS:STATUS>RC RC>N s\q reaped \q type . cr ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build carries its source's 20 fork resets into the target" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   RUN-TARGET {: poutu:n perru:n prc:n :}
   s" a child the target forks runs each carried reset" T-LABEL
   poutu s" reaped 20" OUT-HAS? TTRUE
   poutu perru prc 0 EXPECT-RC ;

\ FS:REPLACE-STAGED registers its stage directory, so a `die` inside the
\ filler - the image writer's on a failed open or write - takes the stage
\ with it, and the file it was replacing stays as it was: one file, its old
\ bytes.
16 constant STAGED-CAP
create STAGED-BUF STAGED-CAP allot
create STAGED-OUT-BUF PATH-CAP allot
variable STAGED-OUT-U
variable STAGED-FILES

: STAGED-OUT$ ( -- str ) STAGED-OUT-BUF STAGED-OUT-U @ >str ;

: STAGED-COUNT ( str -- )
   drop STAGED-FILES @ 1+ STAGED-FILES ! ;

: STAGED-FILES# ( -- n )
   0 STAGED-FILES !
   TREE$ [: STAGED-COUNT ;] FS:WALK-FILES
   STAGED-FILES @ ;

: CASE-STAGED ( -- )
   s" staged.f" s" staged-tree" CASE-PATHS
   S\" require src/lib/fs.f\n" TEXT+
   S\" create CHILD-BUF PATH-CAP allot\nvariable CHILD-U\n" TEXT+
   S\" : CHILD-OUT ( -- str ) CHILD-BUF CHILD-U @ >str ;\n" TEXT+
   S\" : CHILD-OUT! ( -- ) CHILD-TREE s\q out\q CHILD-BUF FS:JOIN-PATH\n" TEXT+
   S\"    CHILD-U ! ;\n" TEXT+
   S\" : CHILD-FILL ( str -- ) drop s\q child: dying\q 7 die ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-OUT!\n" TEXT+
   S\"    CHILD-OUT s\q previous\q FS:WRITE-ALL\n" TEXT+
   S\"    CHILD-OUT [: CHILD-FILL ;] FS:REPLACE-STAGED ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a die while a file is replaced keeps it and removes the stage" T-LABEL
   outu erru rc 7 EXPECT-RC
   erru s" child: dying" ERR-HAS? TTRUE
   TREE$ s" out" STAGED-OUT-BUF FS:JOIN-PATH STAGED-OUT-U !
   STAGED-OUT$ STAGED-BUF STAGED-CAP FS:READ-ALL {: u:n :}
   STAGED-BUF u >str s" previous" T$=
   STAGED-FILES# 1 T= ;

\ An exit action a task alone adds runs at the main thread's exit: the action
\ table is process-wide, and hb starts with the main thread's vector armed.
: CASE-TASK-ADD ( -- )
   s" task-add.f" s" task-add-tree" CASE-PATHS
   S\" require src/lib/task.f\nrequire src/lib/adt/result.f\n$10000 TASK:TASK CHILD-TASK\n" TEXT+
   S\" : CHILD-WORK ( -- ) CHILD-TREE FS:CLEANUP-TREE+ 0 TASK:RETURN ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR [: CHILD-WORK ;] CHILD-TASK TASK:ACTIVATE\n" TEXT+
   S\"    CHILD-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF . ENDOF ;MATCH ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" an exit action a task alone adds runs at the main thread's exit" T-LABEL
   outu erru rc 0 EXPECT-RC
   outu 0 T=
   TREE$ FS:EXISTS? TFALSE ;

\ A task that never added an action dies: its exit runs the process's vector,
\ so the action the main thread added removes the tree.
: CASE-TASK-DIE ( -- )
   s" task-die.f" s" task-die-tree" CASE-PATHS
   S\" require src/lib/task.f\nrequire src/lib/adt/result.f\n$10000 TASK:TASK CHILD-TASK\n" TEXT+
   S\" : CHILD-WORK ( -- ) s\q task: dying\q 3 die ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR CHILD-TREE FS:CLEANUP-TREE+\n" TEXT+
   S\"    [: CHILD-WORK ;] CHILD-TASK TASK:ACTIVATE\n" TEXT+
   S\"    CHILD-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a task's die runs the action the main thread added" T-LABEL
   outu erru rc 3 EXPECT-RC
   erru s" task: dying" ERR-HAS? TTRUE
   TREE$ FS:EXISTS? TFALSE ;

\ The main thread dies and its action runs; a task dies while the action
\ waits. The task's exit waits for the main thread's, so the action ends, its
\ line printed and the tree removed, and the process exits 5, main's code.
: CASE-TASK-WAIT ( -- )
   s" task-wait.f" s" task-wait-tree" CASE-PATHS
   S\" require src/lib/task.f\nrequire src/lib/at-exit.f\n$10000 TASK:TASK CHILD-TASK\n" TEXT+
   S\" variable STARTED\n" TEXT+
   S\" : ACT ( -- ) 1 STARTED atomic! 200 >MS TASK:SLEEP\n" TEXT+
   S\"    s\q action: done\q type cr CHILD-TREE FS:REMOVE-TREE ;\n" TEXT+
   S\" : WORK ( -- ) begin STARTED atomic@ 0= while 1 >MS TASK:SLEEP repeat\n" TEXT+
   S\"    s\q task: dying\q 3 die ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) CHILD-TREE FS:MAKE-DIR [: ACT ;] AT-EXIT:ADD\n" TEXT+
   S\"    [: WORK ;] CHILD-TASK TASK:ACTIVATE s\q main: dying\q 5 die ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a task's exit waits for the main thread's exit actions" T-LABEL
   outu erru rc 5 EXPECT-RC
   outu s" action: done" OUT-HAS? TTRUE
   TREE$ FS:EXISTS? TFALSE ;

\ The main thread's exit runs an action that blocks on a pipe until a task has
\ forked a child that dies 9 and reaped it. The child starts with no exit owner,
\ so it exits rather than waiting on the action's owner for good.
: CASE-FORK-OWNER ( -- )
   s" fork-owner.f" s" fork-owner-tree" CASE-PATHS
   S\" require src/lib/task.f\nrequire src/lib/at-exit.f\nrequire src/lib/process.f\n" TEXT+
   S\" require src/lib/process-fork.f\n$10000 TASK:TASK FORKER\n" TEXT+
   S\" variable GO-R variable GO-W variable REL-R variable REL-W\ncreate BYTE 8 allot\n" TEXT+
   S\" : PIPE-RC ( n -- ) 0<> if s\q pipe\q 2 die then ;\n" TEXT+
   S\" : PIPES ( -- ) pipe PIPE-RC GO-W ! GO-R ! pipe PIPE-RC REL-W ! REL-R ! ;\n" TEXT+
   S\" : ACT ( -- ) GO-W @ BYTE 1 >str write drop REL-R @ BYTE 1 SPAN:MAKE read drop\n" TEXT+
   S\"    s\q action: done\q type cr ;\n" TEXT+
   S\" : WORK ( -- ) GO-R @ BYTE 1 SPAN:MAKE read drop PROC-FORK:CHECKED {: pid:pid :}\n" TEXT+
   S\"    pid PID>N 0= if s\q \q 9 die then\n" TEXT+
   S\"    pid PROCESS:WAIT PROCESS:STATUS>RC RC>N s\q reaped \q type . cr\n" TEXT+
   S\"    REL-W @ BYTE 1 >str write drop 0 TASK:RETURN ;\n" TEXT+
   S\" : CHILD-MAIN ( -- ) PIPES [: ACT ;] AT-EXIT:ADD\n" TEXT+
   S\"    [: WORK ;] FORKER TASK:ACTIVATE s\q main: dying\q 5 die ;\n" TEXT+
   S\" CHILD-MAIN\n" TEXT+
   RUN-CHILD {: outu:n erru:n rc:n :}
   s" a child forked while another thread runs the exit actions exits" T-LABEL
   outu erru rc 5 EXPECT-RC
   outu s" reaped 9" OUT-HAS? TTRUE
   outu s" action: done" OUT-HAS? TTRUE ;

\ hb-build loads its source in its own process, so a source whose top level
\ ends the process ends hb-build inside the build: the build fails 70 naming
\ the source, and -o keeps its bytes.
: CASE-BUILD ( -- )
   s" build.f" s" build-out" CASE-PATHS
   0 TEXT-U !
   S\" s\q \q 0 die\n" TEXT+
   TREE$ s" previous" FS:WRITE-ALL
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build whose source exits fails and keeps -o" T-LABEL
   outu erru rc 70 EXPECT-RC
   erru SCRIPT$ ERR-HAS? TTRUE
   erru s" ended the process during the build" ERR-HAS? TTRUE
   TREE$ STAGED-BUF STAGED-CAP FS:READ-ALL {: u:n :}
   STAGED-BUF u >str s" previous" T$= ;

\ Code the build runs dies INTERNAL, as a build's copy of the checker does at a
\ failed invariant: hb-build keeps 89, never reading it as a rejection (70).
: CASE-BUILD-INTERNAL ( -- )
   s" build-internal.f" s" build-internal-out" CASE-PATHS
   0 TEXT-U !
   S\" require src/core/exit-status.f\n" TEXT+
   S\" s\q internal: dying\q EXIT-STATUS:INTERNAL die\n: MAIN ( -- ) ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build that dies INTERNAL exits 89" T-LABEL
   outu erru rc EXIT-STATUS:INTERNAL EXPECT-RC
   erru s" internal: dying" ERR-HAS? TTRUE
   erru s" ended the process during the build" ERR-HAS? TTRUE ;

\ The entry every program gets runs MAIN as an input, so a MAIN that never
\ returns builds, and its target exits with MAIN's code.
: CASE-BUILD-DIE ( -- )
   s" build-die.f" s" build-die-out" CASE-PATHS
   0 TEXT-U !
   S\" : MAIN ( -- ) s\q x\q 3 die ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a program whose MAIN dies builds" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   RUN-TARGET {: pu:n pe:n prc:n :}
   s" a program whose MAIN dies exits with its code" T-LABEL
   pu pe prc 3 EXPECT-RC ;

\ The build of MAIN, then the text, fails 70 with E-ENTRY-AT-LOAD and runs no MAIN.
: ENTRY-REJECTED ( str str -- ) {: body:str at:str :}
   s" build-entry.f" s" build-entry-out" CASE-PATHS
   0 TEXT-U !
   S\" : MAIN ( -- ) .\q x\q ;\n" TEXT+  body TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   outu erru rc 70 EXPECT-RC
   outu 0 T=
   erru s" error[E-ENTRY-AT-LOAD]" ERR-HAS? TTRUE
   erru at ERR-HAS? TTRUE ;

\ A word's declared output alone gives each quotation to the top level.
: CASE-BUILD-ENTRY ( -- )
   s" a top-level execute of a quotation that runs MAIN is rejected" T-LABEL
   S\" : Q ( -- [ -- ] ) [: MAIN ;] ;\nQ execute\n" s" build-entry.f:3:1" ENTRY-REJECTED
   s" a does> clause that returns a quotation that runs MAIN is rejected" T-LABEL
   S\" : DEF ( -- ) create does> ( -- [ -- ] ) drop [: MAIN ;] ;\nDEF GET\nGET execute\n"
   s" build-entry.f:2:54" ENTRY-REJECTED ;

\ The source's top level dies; its newer exit action dies too, and the older one still
\ runs, before hb-build's line; hb-build exits with the action's status.
: CASE-BUILD-EXIT ( -- )
   s" build-exit.f" s" build-exit-out" CASE-PATHS
   0 TEXT-U !
   S\" require src/lib/at-exit.f\n" TEXT+
   S\" : OLDER ( -- ) 2 s\q older \q write drop ;\n" TEXT+
   S\" : BYE ( -- ) s\q bye\q type cr s\q bye: dying\q 5 die ;\n" TEXT+
   S\" : ARM ( -- ) [: OLDER ;] AT-EXIT:ADD [: BYE ;] AT-EXIT:ADD ;\n" TEXT+
   S\" ARM\ns\q x\q 3 die\n: MAIN ( -- ) ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build's exit action runs before hb-build's when its source exits" T-LABEL
   outu erru rc 5 EXPECT-RC
   erru SCRIPT$ ERR-HAS? TTRUE
   erru s" ended the process during the build" ERR-HAS? TTRUE
   outu s" bye" OUT-HAS? TTRUE
   erru s" older hb-build: " ERR-HAS? TTRUE ;

\ The source's task dies during the build: its exit runs hb's vector, so the
\ source's action runs and hb-build fails with the task's status and its line.
: CASE-BUILD-TASK ( -- )
   s" build-task.f" s" build-task-out" CASE-PATHS
   0 TEXT-U !
   S\" require src/lib/task.f\nrequire src/lib/adt/result.f\nrequire src/lib/at-exit.f\n$10000 TASK:TASK CHILD-TASK\n" TEXT+
   S\" : BYE ( -- ) s\q bye\q type cr ;\n: WORK ( -- ) s\q task: dying\q 3 die ;\n" TEXT+
   S\" : GO ( -- ) [: BYE ;] AT-EXIT:ADD [: WORK ;] CHILD-TASK TASK:ACTIVATE\n" TEXT+
   S\"    CHILD-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH ;\n" TEXT+
   S\" GO\n: MAIN ( -- ) ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build whose task dies fails with its status after the source's action" T-LABEL
   outu erru rc 3 EXPECT-RC
   erru SCRIPT$ ERR-HAS? TTRUE
   erru s" ended the process during the build" ERR-HAS? TTRUE
   outu s" bye" OUT-HAS? TTRUE ;

create RUN-FILE-BUF PATH-CAP allot
variable RUN-FILE-U

: RUN-FILE$ ( -- str ) RUN-FILE-BUF RUN-FILE-U @ >str ;

\ It builds and runs a program because the build boundary is under test: the
\ exit actions and cleanups its source's top level registers run when the
\ build's part ends, the built program starts with none of them, and
\ registering at run time works from empty; it inits a semaphore its build
\ defined, whose record address the build must carry; it reads SRCLOC:TOKEN$,
\ data of src/core/checker.f, which the program reaches without the checker;
\ a task it starts reads its argument, which a task finds through the
\ application entry only in a built program.
: CASE-BUILT ( -- )
   s" built.f" s" built-out" CASE-PATHS
   ROOT$ s" built-run" RUN-FILE-BUF FS:JOIN-PATH RUN-FILE-U !
   0 TEXT-U !
   S\" require src/lib/fs-mutate.f\nrequire src/lib/task.f\nrequire src/lib/at-exit.f\nrequire src/lib/fs.f\n" TEXT+
   S\" require src/lib/adt/result.f\n$10000 TASK:TASK ARG-TASK\n" TEXT+
   S\" : ARG-WORK ( -- ) s\q task arg: \q type 0 SCRIPT-ARGV$ type cr 0 TASK:RETURN ;\n" TEXT+
   S\" TASK:SEMAPHORE JOBS\n" TEXT+
   S\" : BUILD-ACTION ( -- ) s\q build-time exit action ran\q type cr ;\n" TEXT+
   S\" : RUN-ACTION ( -- ) s\q run-time exit action ran\q type cr ;\n" TEXT+
   S\" : BUILT-FILE ( -- str ) s\q " TEXT+  TREE$ TEXT+  S\" .built\q ;\n" TEXT+
   S\" : RUN-FILE ( -- str ) s\q " TEXT+  RUN-FILE$ TEXT+  S\" \q ;\n" TEXT+
   S\" ' BUILD-ACTION AT-EXIT:ADD\n" TEXT+
   S\" BUILT-FILE s\q b\q FS:WRITE-ALL BUILT-FILE FS:CLEANUP+\n" TEXT+
   S\" : MAIN ( -- ) SRCLOC:TOKEN$ 2drop ['] RUN-ACTION AT-EXIT:ADD\n" TEXT+
   S\"    RUN-FILE s\q r\q FS:WRITE-ALL RUN-FILE FS:CLEANUP+ 0 JOBS TASK:SEMAPHORE-INIT\n" TEXT+
   S\"    [: ARG-WORK ;] ARG-TASK TASK:ACTIVATE\n" TEXT+
   S\"    ARG-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF . ENDOF ;MATCH\n" TEXT+
   S\"    s\q main done\q type cr ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a program that reaches the checker's data builds" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   s" a built program starts with none of the build's exit actions and cleanups" T-LABEL
   outu s" build-time exit action ran" OUT-HAS? TTRUE
   0 TEXT-U !  TREE$ TEXT+  s" .built" TEXT+
   TEXT$ FS:EXISTS? TFALSE
   PROC-ARGV-ENV-RESET s" arg-zero" PROC-ARGV+ TREE$ RUN-PATH {: pu:n pe:n prc:n :}
   pu pe prc 0 EXPECT-RC
   pu s" main done" OUT-HAS? TTRUE
   pu s" run-time exit action ran" OUT-HAS? TTRUE
   pu s" build-time exit action ran" OUT-HAS? TFALSE
   RUN-FILE$ FS:EXISTS? TFALSE
   s" a built program's task reads its arguments" T-LABEL
   pu s" task arg: arg-zero" OUT-HAS? TTRUE ;

\ A MAIN that throws the record its TMPDIR gives, else its own code with a
\ stated reason; with BUILT_PLAIN set, it catches a REASON:THROW of its own
\ code, then throws that code plainly.
: RECORD-TEXT ( -- )
   0 TEXT-U !
   S\" require src/lib/fs-mutate.f\n" TEXT+
   S\" require src/lib/reason.f\n" TEXT+
   S\" -100001 s\q the program's own failure\q\n" TEXT+
   S\" ERROR:CODE E-BUILT-CASE\n" TEXT+
   S\" : MAIN ( -- ) s\q built\q FS:MKTEMP-DIR drop\n" TEXT+
   S\"    s\q BUILT_PLAIN\q GETENV drop STR:LEN 0<> if\n" TEXT+
   S\"       [: s\q a caught reason\q E-BUILT-CASE REASON:THROW ;] catch drop\n" TEXT+
   S\"       E-BUILT-CASE throw then\n" TEXT+
   S\"    s\q the stated reason\q E-BUILT-CASE REASON:THROW ;\n" TEXT+ ;

\ The built program under a TMPDIR that is a directory ends with the record of
\ E-BUILT-CASE and its stated reason, once, and status 85.
: EXPECT-CASE-RECORD ( -- )
   PROC-ARGV-ENV-RESET
   s" TMPDIR" ROOT$ PROC-ENV+
   TREE$ RUN-PATH {: qu:n qe:n qrc:n :}
   qu qe qrc EXIT-STATUS:UNCAUGHT EXPECT-RC
   0 TEXT-U !
   S\" error[E-BUILT-CASE]: the program's own failure\n" TEXT+
   S\"   = reason: the stated reason\n  = code: -100001\n" TEXT+
   ERR qe >str TEXT$ STR:COUNT-SUB 1 T=
   qe s" uncaught throw" ERR-HAS? TFALSE ;

\ With BUILT_PLAIN set, the record of E-BUILT-CASE has no reason note: the
\ uncaught throw stated none, though a caught one of the same code did.
: EXPECT-PLAIN-RECORD ( -- )
   PROC-ARGV-ENV-RESET
   s" TMPDIR" ROOT$ PROC-ENV+
   s" BUILT_PLAIN" s" 1" PROC-ENV+
   TREE$ RUN-PATH {: qu:n qe:n qrc:n :}
   qu qe qrc EXIT-STATUS:UNCAUGHT EXPECT-RC
   0 TEXT-U !
   S\" error[E-BUILT-CASE]: the program's own failure\n  = code: -100001\n" TEXT+
   ERR qe >str TEXT$ STR:COUNT-SUB 1 T= ;

\ A built program ends an uncaught throw with one record and status 85, no
\ kernel line: the record its throw carried, else its code's declaration.
: CASE-BUILT-RECORD ( -- )
   s" built-record.f" s" built-record-out" CASE-PATHS
   RECORD-TEXT
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a built program prints the record its uncaught throw carries" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   ROOT$ s" missing" RUN-FILE-BUF FS:JOIN-PATH RUN-FILE-U !
   PROC-ARGV-ENV-RESET
   s" TMPDIR" RUN-FILE$ PROC-ENV+
   TREE$ RUN-PATH {: pu:n pe:n prc:n :}
   pu pe prc EXIT-STATUS:UNCAUGHT EXPECT-RC
   0 TEXT-U !
   S\" error[E-FS-DIR]: the temporary directory is not a directory\n  = TMPDIR: " TEXT+
   RUN-FILE$ TEXT+
   S\" \n  = reason: TMPDIR `" TEXT+  RUN-FILE$ TEXT+
   s" ` names no directory: " TEXT+  FS:ENOENT FS:ERRNO$ TEXT+
   S\" \n  = help: point TMPDIR at an existing directory\n" TEXT+
   ERR pe >str TEXT$ STR:COUNT-SUB 1 T=
   pe s" uncaught throw" ERR-HAS? TFALSE
   s" a built program's record of a code its throw carries none for shows the stated reason" T-LABEL
   EXPECT-CASE-RECORD
   s" it shows no reason for a plain throw after a caught REASON:THROW of the code" T-LABEL
   EXPECT-PLAIN-RECORD ;

variable AWAY-KERNELS

\ A kernel file's name starts with its kind, and its directory is named after
\ a tree, so one whose path names the fixture's root was filed by that root.
: AWAY-KERNEL ( str -- ) {: path:str :}
   path FS:BASENAME s" kernel-" STR:STARTS-WITH?
   path ROOT$ FS:BASENAME STR:CONTAINS? and if 1 AWAY-KERNELS +! then ;

create OBJ-BUF PATH-CAP allot
DYNAMIC-BUFFER AWAY-LOG u8
variable AWAY-LOGS
variable AWAY-HELD

\ An engine kernel's inputs log, counted, and counted again when it holds.
: AWAY-HOLDS ( str -- ) {: path:str :}
   path FS:BASENAME s" kernel-engine.inputs" STR:= 0= if exit then
   path SOURCE-ROOT:CWD$ STR:CONTAINS? 0= if exit then
   1 AWAY-LOGS +!
   path FS:FILE-SIZE HB-BUILD-CORE:INPUTS-HEAD-LEN - {: u:n :}
   u AWAY-LOG-RESERVE  path HB-BUILD-CORE:INPUTS-HEAD-LEN 0 AWAY-LOG u FS:READ-AT
   0 AWAY-LOG u >str LINKER:INPUTS-HOLD? if 1 AWAY-HELD +! then ;

\ The kernel logs the builds' engine left under this tree's root.
: AWAY-WALK ( -- )
   BUILD-OUT:BASE$ s" obj" HOME-BUF FS:JOIN-PATH {: u:n :}
   HOME-BUF u >str ENGINE-CANDIDATE:PATH$ ENGINE-ID:PATH-KEY$ OBJ-BUF FS:JOIN-PATH {: v:n :}
   OBJ-BUF v >str [: AWAY-HOLDS ;] FS:WALK-FILES ;

\ A third build, run in the fixture's root outside the tree, since the build's
\ directory is the boundary: it names hb's files under the tree as a build run
\ in the tree does, so it writes the same program and adopts its kernel object.
: CASE-REPL-AWAY ( -- )
   RECORD-TEXT
   s" repl-record-away" TREE-PATH
   s" --repl" ROOT$ RUN-BUILD-IN {: outu:n erru:n rc:n :}
   s" a --repl build run outside the tree builds its program" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   EXPECT-CASE-RECORD
   s" it writes the program a --repl build run in the tree writes" T-LABEL
   ROOT$ s" repl-record-out" HOME-BUF FS:JOIN-PATH {: u:n :}
   TREE$ HOME-BUF u >str CHAIN-RUN:SAME-FILES? TTRUE
   s" it files no kernel object under its own directory" T-LABEL
   0 AWAY-KERNELS !
   BUILD-OUT:BASE$ s" obj" HOME-BUF FS:JOIN-PATH {: ou:n :}
   HOME-BUF ou >str [: AWAY-KERNEL ;] FS:WALK-FILES
   AWAY-KERNELS @ 0 T=
   s" every engine kernel's inputs log it leaves holds read from the tree's root" T-LABEL
   0 AWAY-LOGS !  0 AWAY-HELD !
   SOURCE-ROOT:CWD$ [: AWAY-WALK ;] SOURCE-ROOT:WITH
   AWAY-LOGS @ 0 > TTRUE  AWAY-HELD @ AWAY-LOGS @ T= ;

\ A second build: a --repl program runs MAIN from hb's own command line, not from
\ the entry a plain build gives it.
: CASE-REPL-RECORD ( -- )
   s" repl-record.f" s" repl-record-out" CASE-PATHS
   RECORD-TEXT
   s" --repl" RUN-BUILD-AS {: outu:n erru:n rc:n :}
   s" a --repl program prints the record of its MAIN's uncaught throw" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   EXPECT-CASE-RECORD
   CASE-REPL-AWAY ;

\ hb-build dies after a failed build has unmapped its source's own AT-EXIT; it
\ starts a build because only a build closes the source's space before the exit.
: CASE-BUILD-ACTION ( -- )
   s" build-action.f" s" build-action-out" CASE-PATHS
   0 TEXT-U !
   S\" require src/lib/at-exit.f\n" TEXT+
   S\" : ACT ( -- ) s\q act ran\q type cr ;  ' ACT AT-EXIT:ADD\n" TEXT+
   S\" NOSUCHWORD\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a failed build whose source added an exit action fails 70" T-LABEL
   outu erru rc 70 EXPECT-RC
   erru SCRIPT$ ERR-HAS? TTRUE
   erru s" habu-crash" ERR-HAS? TFALSE
   outu s" act ran" OUT-HAS? TTRUE ;

\ The task and the two cleanups both build sources start with.
: CLEANUPS-TEXT ( -- )
   0 TEXT-U !
   S\" require src/lib/task.f\nrequire src/lib/adt/result.f\nTASK:MIN-STACK TASK:TASK CHILD-TASK\nvariable CHILD-MARK\n" TEXT+
   S\" : CHILD-FIRST ( -- ) CHILD-MARK @ 10 * 1 + CHILD-MARK ! ;\n" TEXT+
   S\" : CHILD-SECOND ( -- ) CHILD-MARK @ 10 * 2 + CHILD-MARK ! ;\n" TEXT+ ;

\ A build is the boundary under test: cleanups a source's top level registers
\ on a defined task hold entries in the table (src/lib/task.f TASK-EXIT-QT), which
\ the target carries; it prints 21, each cleanup run once, newest first.
: CASE-BUILD-CLEANUPS ( -- )
   s" cleanups.f" s" cleanups-out" CASE-PATHS
   CLEANUPS-TEXT
   S\" ' CHILD-FIRST CHILD-TASK TASK:AT-EXIT\n' CHILD-SECOND CHILD-TASK TASK:AT-EXIT\n" TEXT+
   S\" : MAIN ( -- ) [: 0 TASK:RETURN ;] CHILD-TASK TASK:ACTIVATE CHILD-TASK TASK:JOIN\n" TEXT+
   S\"    MATCH result ok OF drop ENDOF err OF . ENDOF ;MATCH CHILD-MARK @ . ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build carries its task's cleanups into the target" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   RUN-TARGET {: poutu:n perru:n prc:n :}
   s" the target's task runs each carried cleanup once, newest first" T-LABEL
   OUT poutu >str S\" 21\n" T$=
   poutu perru prc 0 EXPECT-RC ;

\ Cleanup k declared on CHILD-TASK.
: HOLD-TEXT ( n -- ) {: k:n :}
   s" : H" TEXT+ k FMT:INT$ TEXT+ S\"  ( -- ) ; ' H" TEXT+
   k FMT:INT$ TEXT+ S\"  HOLD\n" TEXT+ ;

\ HOLD, which declares a cleanup on CHILD-TASK, and n cleanups declared with it.
: HOLDS-TEXT ( n -- ) {: n:n :}
   S\" : HOLD ( [ -- ] -- ) CHILD-TASK TASK:AT-EXIT ;\n" TEXT+
   n 0 ?do i HOLD-TEXT loop ;

\ Builds the source, whose last declared cleanup the table has no room for: its
\ run entry is in a mapped chunk, which no target can carry, and the linker
\ rejects the cell EXIT-SPILL, exit 70.
: EXPECT-SPILL ( str -- ) {: label:str :}
   S\" : MAIN ( -- ) ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   label T-LABEL
   outu erru rc 70 EXPECT-RC
   erru SCRIPT$ ERR-HAS? TTRUE
   erru S\" in EXIT-SPILL +0\n" ERR-HAS? TTRUE
   erru s" outside hb's data and the build's space" ERR-HAS? TTRUE
   erru s" or clear the cell before the file ends" ERR-HAS? TTRUE ;

\ 129 declared cleanups are one more than the table holds.
: CASE-BUILD-CHUNK ( -- )
   s" cleanups-chunk.f" s" cleanups-chunk-out" CASE-PATHS
   CLEANUPS-TEXT
   129 HOLDS-TEXT
   s" a source that declares more cleanups than the table holds is rejected" EXPECT-SPILL ;

\ A load whose task registers CLEAN on itself and is joined.
: SELF-CLEAN-TEXT ( -- )
   0 TEXT-U !
   S\" require src/lib/task.f\nrequire src/lib/adt/result.f\nTASK:MIN-STACK TASK:TASK CHILD-TASK\n" TEXT+
   S\" : CLEAN ( -- ) s\q cleaned\q type cr ;\n" TEXT+
   S\" : SEED ( -- ) ['] CLEAN TASK:SELF TASK:AT-EXIT 0 TASK:RETURN ;\n" TEXT+
   S\" : GO ( [ -- ] -- ) CHILD-TASK TASK:ACTIVATE CHILD-TASK TASK:JOIN\n" TEXT+
   S\"    MATCH result ok OF drop ENDOF err OF . ENDOF ;MATCH ;\n" TEXT+
   S\" ' SEED GO\n" TEXT+ ;

\ The entry the task's own registration took is the load's; the target carries
\ the declared one.
: CASE-BUILD-SELF-CLEANUP ( -- )
   s" cleanups-self.f" s" cleanups-self-out" CASE-PATHS
   SELF-CLEAN-TEXT
   S\" ' CLEAN CHILD-TASK TASK:AT-EXIT\n: MAIN ( -- ) [: 0 TASK:RETURN ;] GO ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build whose task registered the cleanup it declares" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   RUN-TARGET {: poutu:n perru:n prc:n :}
   s" the target's task runs a cleanup the load's task had registered" T-LABEL
   OUT poutu >str S\" cleaned\n" T$=
   poutu perru prc 0 EXPECT-RC ;

\ The run entry that holds CLEAN serves its declaration, the table being full.
: CASE-BUILD-SELF-CHUNK ( -- )
   s" cleanups-self-chunk.f" s" cleanups-self-chunk-out" CASE-PATHS
   SELF-CLEAN-TEXT
   128 HOLDS-TEXT
   S\" ' CLEAN HOLD\n" TEXT+
   s" a source that declares a run entry's cleanup past the table is rejected" EXPECT-SPILL ;

create KEPT-BUF PATH-CAP allot
variable KEPT-U
: KEPT$ ( -- str ) KEPT-BUF KEPT-U @ >str ;

\ The file is the first the built program opens and keeps.
: CASE-BUILD-NO-STDOUT ( -- )
   s" no-stdout.f" s" no-stdout-out" CASE-PATHS
   ROOT$ s" kept" KEPT-BUF FS:JOIN-PATH KEPT-U !
   0 TEXT-U !
   S\" require src/lib/fs.f\nrequire src/lib/fd.f\n: MAIN ( -- ) s\q " TEXT+ KEPT$ TEXT+
   S\" \q FS:OPEN-APPEND-FD >FD {: f:fd :}\n" TEXT+
   S\"    f s\q kept\q FD:WRITE-FULL  s\q printed\q type cr  f FD>N close ;\n" TEXT+
   RUN-BUILD {: outu:n erru:n rc:n :}
   s" a build of a program that writes a file and prints" T-LABEL
   outu erru rc 0 EXPECT-RC
   rc 0<> if exit then
   s" the target started with no standard output prints nothing into its file" T-LABEL
   TREE$ PROCESS:NEW 1 >FD PROCESS:CLOSED
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   OUT KEPT$ OUT CAP FS:READ-ALL >str s" kept" T$= ;

: BODY ( -- )
   PREPARE
   CASE-NORMAL
   CASE-DIE
   CASE-THROW
   CASE-REPORT
   CASE-SPAWN-CAUSE
   CASE-CHAIN
   CASE-HOOK-THROW
   CASE-EXIT-CODE
   CASE-ACTIONS-MANY
   CASE-RESETS-MANY
   CASE-STAGED
   CASE-TASK-ADD
   CASE-TASK-DIE
   CASE-TASK-WAIT
   CASE-FORK-OWNER
   CASE-BUILD
   CASE-BUILD-INTERNAL
   CASE-BUILD-DIE
   CASE-BUILD-ENTRY
   CASE-BUILD-EXIT
   CASE-BUILD-TASK
   CASE-BUILT
   CASE-BUILT-RECORD
   CASE-REPL-RECORD
   CASE-BUILD-ACTION
   CASE-BUILD-CLEANUPS
   CASE-BUILD-CHUNK
   CASE-BUILD-SELF-CLEANUP
   CASE-BUILD-SELF-CHUNK
   CASE-BUILD-NO-STDOUT ;

: RUN ( -- )
   T-RESET
   [: BODY ;] [: FS:CLEANUP-RUN ;] finally
   T-REPORT
   s" exit-hook-test: ok" type cr ;

RUN
;package
