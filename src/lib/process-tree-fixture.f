\ process-tree-fixture.f - the Linux trees src/lib/process-tree-test.f walks,
\ run as `hb --load src/lib/process-tree-fixture.f -- <case>`. fds 0 and 1 are
\ pipes to and from the test. A case reports on fd 1; a process the walk missed
\ marks it once the test closes fd 0, and its end of file says all are dead.
\ Each process leads a group of its own, so only its parent names it.
HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/string.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/task.f

package PROC-TREE-FIXTURE
private

3 >FD constant DOWN                  \ an orphan's pipe from its root
4 >FD constant UP                    \ and the one to it

TASK:MIN-STACK TASK:TASK SIBLING
variable SELF
variable ORPHAN
variable LEADER
create GATE 1 allot

PROCESS-SYMBOLS
FUNCTION: RAW-CLONE syscall ( n n n n n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-GETTID syscall ( n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-EXECVE syscall ( n ^u8 n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: RAW-EXIT syscall ( n n -- n ) 1 VARIADIC ;FUNCTION

: CLONE-NR ( -- n ) HB-TARGET-ARM64? if 220 else 56 then ;
: GETTID-NR ( -- n ) HB-TARGET-ARM64? if 178 else 186 then ;
: EXECVE-NR ( -- n ) HB-TARGET-ARM64? if 221 else 59 then ;
: EXIT-NR ( -- n ) HB-TARGET-ARM64? if 93 else 60 then ;

: CELL-WRITE ( fd ^n -- )
   BYTE-VIEW CELL >str FD:WRITE-FULL ;

\ Ends the program where the writer died first.
: CELL-READ ( fd ^n -- )
   BYTE-VIEW CELL SPAN:MAKE FD:READ-EXACT MATCH FD:fill
      full OF ENDOF
      eof OF s" " 1 die ENDOF
   ;MATCH ;

\ Until the test writes or closes fd 0.
: GATE-WAIT ( -- )
   0 GATE 1 SPAN:MAKE read drop ;

: OUTLIVE ( -- )
   GATE-WAIT
   FD:STDOUT s" x" FD:WRITE-FULL ;

\ This file again as the case named.
: CASE-NEW ( str -- PROCESS:request )
   {: name:str :}
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG
   s" src/lib/process-tree-fixture.f" PROCESS:ARG
   s" --" PROCESS:ARG
   name PROCESS:ARG ;

\ `half`: the main thread waits, in state D, for the exec of a CLONE_VFORK child
\ that reports its pid and stops before any exec, beside a spinning thread.
\ The process's stop goes to the main thread, which cannot take it before the
\ exec: the sibling shows it pending and spins on until sent a stop of its own.
$4000 constant CLONE-VFORK
17 constant SIGCHLD
19 constant SIGSTOP

\ Only system calls: the child has none of its parent's other threads.
: HALF-CHILD ( -- )
   getpid SELF !
   1 SELF BYTE-VIEW CELL >str write drop
   begin getpid SIGSTOP kill drop again ;

: SPIN ( -- )
   begin again ;

: HALF ( -- )
   ['] SPIN SIBLING TASK:ACTIVATE
   CLONE-NR CLONE-VFORK SIGCHLD or 0 0 0 0 RAW-CLONE
   0= if HALF-CHILD then
   s" " 1 die ;

\ `holder`: a sibling thread reports its id; past the gate the main thread
\ execs, which waits for the sibling to end.
: SLEEP-ON ( -- )
   begin 1000 >MS TASK:SLEEP again ;

: REPORT-TID ( -- )
   GETTID-NR RAW-GETTID SELF !
   FD:STDOUT SELF CELL-WRITE
   SLEEP-ON ;

: HOLDER ( -- )
   ['] REPORT-TID SIBLING TASK:ACTIVATE
   GATE-WAIT
   EXECVE-NR s" /bin/sleep" FS:>PATHZ 0 0 RAW-EXECVE drop
   s" " 1 die ;

\ `leaderless`: the main thread ends while another sleeps. SYS_exit ends the
\ calling thread alone; pthread_exit faults on the engine's main thread, for
\ which libc's unwind finds no jump buffer.
: LEADERLESS ( -- )
   ['] SLEEP-ON SIBLING TASK:ACTIVATE
   EXIT-NR 0 RAW-EXIT drop
   s" " 1 die ;

\ `storm`: processes that spawn without pause, so a walk stops one inside the
\ call, whose child is then born after a listing that had reached its parent.
2 constant SPAWNERS

\ Left alive, the children would be listed after the spawner, and the listing
\ would last past that birth.
: SPAWN-KILL ( -- )
   s" outlive" CASE-NEW PROCESS:SPAWN {: child:pid :}
   child PROCESS:SIGKILL PROCESS:KILL-RAW drop
   child PROCESS:WAIT drop ;

\ The test has closed fd 0.
: GATE-SHUT? ( -- bool )
   FD:STDIN 0 FD:READABLE-WITHIN ;

: SPAWNER ( -- )
   SPAWN-KILL
   UP SELF CELL-WRITE
   begin SPAWN-KILL GATE-SHUT? until
   OUTLIVE ;

\ Reports once every spawner has spawned.
: STORM ( -- )
   FD:PIPE {: up-r:fd up-w:fd :}
   SPAWNERS 0 ?do
      s" spawner" CASE-NEW UP up-w PROCESS:FD PROCESS:SPAWN drop
   loop
   SPAWNERS 0 ?do up-r SELF CELL-READ loop
   FD:STDOUT s" s" FD:WRITE-FULL
   OUTLIVE ;

\ `late`: an orphan joins the group of a process spawned after it. The root
\ reports both pids once it has.
: ORPHAN-RUN ( -- )
   getpid SELF !
   UP SELF CELL-WRITE
   DOWN LEADER CELL-READ
   0 LEADER @ setpgid drop
   UP SELF CELL-WRITE
   OUTLIVE ;

\ A case given an orphan's two pipes.
: PIPED ( str fd fd -- pid )
   {: name:str down:fd up:fd :}
   name CASE-NEW
   DOWN down PROCESS:FD
   UP up PROCESS:FD
   PROCESS:SPAWN ;

\ It ends at once, which leaves its child an orphan.
: MIDDLE ( -- )
   s" orphan" DOWN UP PIPED drop ;

: LATE ( -- )
   FD:PIPE {: down-r:fd down-w:fd :}
   FD:PIPE {: up-r:fd up-w:fd :}
   s" middle" down-r up-w PIPED PROCESS:WAIT drop
   up-w FD>N close
   up-r ORPHAN CELL-READ
   s" outlive" CASE-NEW PROCESS:SPAWN PID>N LEADER !
   down-w LEADER CELL-WRITE
   up-r ORPHAN CELL-READ
   FD:STDOUT ORPHAN CELL-WRITE
   FD:STDOUT LEADER CELL-WRITE
   OUTLIVE ;

public

: RUN ( -- )
   SCRIPT-ARGC 0= if s" process-tree-fixture: no case" EXIT-STATUS:USAGE die then
   0 SCRIPT-ARGV$ {: name:str :}
   name s" half" STR:= if HALF then
   name s" holder" STR:= if HOLDER then
   name s" leaderless" STR:= if LEADERLESS then
   name s" storm" STR:= if STORM exit then
   name s" spawner" STR:= if SPAWNER exit then
   name s" late" STR:= if LATE exit then
   name s" middle" STR:= if MIDDLE exit then
   name s" orphan" STR:= if ORPHAN-RUN exit then
   name s" outlive" STR:= if OUTLIVE exit then
   s" process-tree-fixture: unknown case" EXIT-STATUS:USAGE die ;

;package

PROC-TREE-FIXTURE:RUN
