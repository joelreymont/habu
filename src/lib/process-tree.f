split-str
\ process-tree.f - end a process and every process descended from it
\ (KILL-TREE), read the CPU time they have run (CPU-NS) or what each is doing
\ (DESCRIBE), or ask whether any process runs a file (RUNS?) or a group has a
\ live member (GROUP-LIVE?).
\ macOS asks libproc; Linux reads /proc, written from proc(5).
\ STORAGE CLASS. PROCESS-WIDE, one walk, reading or look at a time (WALKING):
\ the member table and listings grow with the tree and are released as each
\ ends, and the scratch buffers each reads /proc or libproc into. SCOPE-OWNED:
\ a kill's list of the members it killed, and the wait's line, freed however
\ the kill ends.
\
\ THE TREE is the process named, every process whose parent is in it, and every
\ process whose group a member leads (a forked orphan keeps its group). A zombie
\ is a member: the group it led may hold what it forked and nothing else names.
\ Never the caller or another child of the caller, zombie or not. Out of reach:
\ a process whose parent is outside the tree and whose group names no member,
\ such as a daemon that called setsid.
\ A PEER WALK (KILL-PEERS) has no named pid: every process in the group the
\ caller leads but the caller's children is a member, and the tree grows from
\ them.
\ FREEZE, THEN LIST. A process killed while its children run leaves them to
\ init, where no link names them again, and a process listed while it runs may
\ spawn one more the moment after, so a process is stopped before its children
\ are asked for. A stopped process spawns nothing and reaps nothing, so a dying
\ member's child stays a zombie under it and its pid is not handed on. An orphan
\ member, reached through its group, has no such pin: a stranger handed its pid
\ before the walk ends is killed with the tree, which takes the host's pid
\ counter coming round during the walk, whose wall time nothing bounds. SIGKILL
\ ends a stopped process without running it again.
\ A STOPPED PROCESS STILL FINISHES THE SYSTEM CALL IT WAS IN, and a spawn is
\ one. So a member is settled only when no thread of it can spawn before it
\ stops: each is stopped, or, on Linux, sleeps uninterruptibly with its stop
\ pending in a call that makes no process, or in the wait for the exec of a
\ child it has made. A thread found with no stop pending is awake, and is
\ stopped again. Threads with a stop pending that may still be in a spawn are
\ stopping if runnable and held if asleep, and no host reports their stop to a
\ process that is not their parent, so the walk looks again after a sleep.
\ A DYING THREAD, in its exit or with SIGKILL pending, spawns nothing, but the
\ death of its process resumes any stopped group it orphans: beside another
\ member it is stopping or held, alone it is settled.
\ macOS shows no pending stop: there a runnable thread is awake.
\
\ THE WALK'S PHASES (SETTLE). A check reads the members alone; a listing, the
\ costly step on Linux, reads every process in /proc and adds whoever belongs.
\   freezing    a check: settled lists, held sweeps, else freezing again
\   sweeping    a listing while a member is held, which stops the rest of the
\               tree meanwhile: holding, or freezing if it added a member
\   holding     a check after which a held member is slept on: settled lists
\   listing     the listing that counts, as no member could spawn when it
\               began: confirming, or freezing if it added a member
\   confirming  a check that no member was resumed since: settled is frozen,
\               any other as in freezing
\   frozen      the tree is whole
\   overrun     the walk is cut off
\ So a lone process takes one listing, and a tree one more for each time a
\ listing finds it grown. On macOS a check also lists the children and group of
\ each member it reads, and the listing phases add nothing.
\ The walk is cut off once its steps have taken SETTLE-MS: the members are
\ killed as they stand, and one line, in one write, says so on fd 2. CPU time
\ and the sleeps on a held member count, and a check that finds threads stopping
\ but none held or awake does not. Wall time would count time the host keeps the
\ walker from running.
\
\ THE KILL IS WAITED OUT (ENDED-WAIT). SIGKILL ends a process only when the
\ host next runs it, so on a loaded host a member outlives the kill, holding
\ its files, for as long as it is kept off a CPU. KILL-TREE and KILL-PEERS
\ therefore return only once every member they killed has ended: on Linux each
\ thread of it shows Z or X or its stat is gone, on macOS it answers no live
\ record, and on either its pid now has another start time, reaped and handed
\ to a process the wait does not wait for. A zombie has ended: it holds
\ nothing, and its parent reaps it (the caller, for the process named). No
\ other member is a child of the caller, so no wait call answers for them: the
\ wait reads them as the walk's checks do, on either host, sleeping between
\ looks.
\ Before the kill, the walk copies each member, with its start time, into a
\ list the call owns; the kill done, it lets WALKING go: the wait reads that
\ list and takes WALKING for each look alone, as a look reads into the shared
\ buffers, so a member stuck in the kernel holds its own kill and no other
\ walk or reading.
\ A member asleep with its SIGKILL pending ends when its call returns, and one
\ in an uninterruptible sleep (on a disk or a file server that does not
\ answer) may never: nothing the walk could send ends it sooner, and the wait
\ has no other end, so such a member holds the kill. The wait is counted as
\ the walk is, from nothing: the CPU time of its looks and each HELD-MS slept
\ on a member with a thread asleep count, a sleep while every thread left is
\ runnable does not. At SETTLE-MS one line on fd 2 names each member still to
\ end, with the kernel function its main thread sleeps in (its wchan, which
\ macOS does not show), and the wait goes on. A walk that throws has killed
\ what it found and waits for none of it.
\
\ CPU-NS adds up the CPU time, user and system, that a process and every live
\ process descended from it have run, each with the time of the children it
\ reaped: a child's time passes to its parent when the parent waits for it, so
\ the tree's work is counted whole while its processes come and go. Nothing is
\ stopped; a reading is a moment of a running tree.
\ THROUGH PARENTS ONLY. A member's children join it; the groups KILL-TREE also
\ follows do not. A process whose parent exited before it - an orphan - has
\ left the tree, and its time with it.
\ ONE LISTING FOR EVERY ROOT. CPU-NS-EACH reads its roots, then lists the
\ process table once; each pass over the listing reads every listed process
\ outside the trees and joins one whose parent is a member to that member's
\ tree. A child may be listed before its parent, so passes repeat until one
\ adds nobody. A process born after the listing is in a reading only through
\ what its parent reaped.
\ EACH MEMBER IS READ BEFORE ITS CHILDREN ARE. A child its parent reaps
\ between the two reads is in neither count rather than in both, so a reading
\ may fall short of the tree's time and never exceeds it.
\ DESCRIBE LISTS THE TREE KILL-TREE ENDS. One rule (BELONGS?) says who joins
\ THE TREE: KILL-TREE's walk joins by it, and so does DESCRIBE, which lists the
\ process table once and passes over the listing as CPU-NS-EACH does, joining
\ by that rule, until a pass adds nobody. It stops nothing and lists once, so
\ a tree that keeps forking cannot keep it walking: a process born after its
\ listing has no line. Then it reads each member's state, wchan and command
\ line.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/adt/option.f
require src/lib/le.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-identity.f
require src/lib/task.f
require src/lib/time.f
require src/lib/time-cpu.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fd.f

package PROC-TREE

private

2000 constant SETTLE-MS             \ counted: the walk's cut-off, the wait's line
1 constant STOPPING-MS              \ slept to leave stopping threads the CPU
10 constant HELD-MS                 \ slept on a held member, as long as a disk's wait

DYNAMIC-BUFFER MEMBERS n
DYNAMIC-BUFFER OWNERS n             \ a CPU reading's, by member: its root's index
DYNAMIC-BUFFER TIMES n              \ a CPU reading's, by root: Linux ticks or macOS time units
SCRATCH-VARIABLE MEMBER-N
SCRATCH-VARIABLE SELF
SCRATCH-VARIABLE ROOT
SCRATCH-VARIABLE GROUP              \ a peer walk's group, 0 in a tree walk
SCRATCH-VARIABLE ADDED
SCRATCH-VARIABLE AWAKE
SCRATCH-VARIABLE STOPPING
SCRATCH-VARIABLE HELD
SCRATCH-VARIABLE UNENDED            \ the wait's look: threads still to end, members on macOS
SCRATCH-VARIABLE SLEEPING           \ of those, the ones not runnable
SCRATCH-VARIABLE SPENT              \ the walk's nanoseconds that count toward SETTLE-MS
SCRATCH-VARIABLE WALKING            \ 1 while a walk, reading or look holds the storage above and below

\ SIGKILL is 9 on every host; SIGSTOP is not one number.
9 constant SIGKILL
: SIGSTOP ( -- n )
   HB-TARGET-MACOS? if 17 else 19 then ;

1 constant EPERM
\ A member the caller may not signal can be neither stopped nor killed: the
\ walk cannot end its tree.
: STOP ( n -- ) {: pid:n :}
   pid SIGSTOP kill-errno EPERM negate = if E-PROC-OUTPUT throw then ;

\ A thread's; a check's is its least settled thread's, or awake if it adds a member.
ENUM freeze DERIVE eq settled stopping held awake ;ENUM

ENUM phase DERIVE eq
   freezing sweeping holding listing confirming frozen overrun ;ENUM

\ The wait's look: no thread left, some left and all runnable, or one asleep.
ENUM look ended running asleep ;ENUM

: MEMBER ( n -- n ) {: i:n :}
   i MEMBERS @ ;

: MEMBER-AT ( n -- n ) {: pid:n :}
   MEMBER-N @ 0 ?do
      i MEMBER pid = if i unloop exit then
   loop
   -1 ;

: MEMBER? ( n -- bool )
   MEMBER-AT 0 >= ;

: JOIN ( n -- ) {: pid:n :}
   MEMBER-N @ 1+ MEMBERS-RESERVE
   pid MEMBER-N @ MEMBERS !
   MEMBER-N @ 1+ MEMBER-N !
   ADDED @ 1+ ADDED ! ;

\ One that ended since the scan saw it has nothing left to stop.
: MEMBER+ ( n -- ) {: pid:n :}
   pid JOIN
   pid STOP ;

\ THE TREE's rule: TRUE when pid, whose parent is ppid and group pgid, joins
\ the members: neither a member already, nor the caller or its child, and its
\ parent a member, its group led by a member, or its group a peer walk's.
: BELONGS? ( n n n -- bool ) {: pid:n ppid:n pgid:n :}
   pid MEMBER? if false exit then
   pid SELF @ = if false exit then
   ppid SELF @ = if false exit then
   ppid MEMBER? pgid MEMBER? or
   GROUP @ 0 > pgid GROUP @ = and or ;

\ macOS, sys/proc_info.h in the local SDK. proc_listpids filters the kernel's
\ own process list by parent (PROC_PPID_ONLY) or by group (PROC_PGRP_ONLY) and
\ answers the bytes it wrote, four a pid. The list holds a child from the
\ moment its parent's spawn creates it, which is long before the spawn
\ returns: that is what lets the walk see a child still being made.
\ PROC_PIDT_SHORTBSDINFO (13) fills a proc_bsdshortinfo of 64 bytes whose first
\ four fields are the u32 pid, parent pid, group id and status; SSTOP is 4.
\ PROC_PIDTASKINFO (4) fills a proc_taskinfo of 96 bytes whose pti_numrunning,
\ at 88, counts the threads that are runnable.
\ PROC_PIDTBSDINFO (3) fills a proc_bsdinfo of 136 bytes whose u64s
\ pbi_start_tvsec and pbi_start_tvusec, at 120 and 128, are when the process
\ started.
\
\ Both lists hold zombies, and a zombie's group listing holds what it forked and
\ left. proc_pidinfo's third argument, 1, asks for a zombie's record as well
\ (the short flavor only: the task flavor answers ESRCH for one), and a zombie
\ answers with its own parent and group and status SZOMB; with 0 it answers
\ ESRCH, as for a pid nobody has. So a listed pid that answers no record even
\ with 1 is not yet born. SIGSTOP and SIGKILL to a zombie succeed and do
\ nothing.
\
\ A REJECTION IS NOT AN ABSENCE. libproc answers a rejected call the way it
\ answers an empty one - 0 bytes - and says which it was only in errno, which a
\ call that succeeds leaves as it found it. A zombie or a missing pid leaves
\ ESRCH, a sandbox that denies the call EPERM, and a pid or group nobody has
\ lists nothing and leaves errno alone. So errno is cleared before each call
\ and read after a short answer, and anything but a plain absence throws: a
\ walk that took a rejection for "nobody there" would kill a tree it had not
\ seen and report it whole.

1 constant LIST-ALL                 \ PROC_ALL_PIDS
2 constant LIST-GROUP
6 constant LIST-CHILDREN
13 constant SHORT-FLAVOR
64 constant SHORT-BYTES
4 constant SHORT-PPID
8 constant SHORT-PGID
12 constant SHORT-STATUS
4 constant SSTOP
4 constant TASK-FLAVOR
96 constant TASK-BYTES
88 constant TASK-RUNNING
3 constant BSD-FLAVOR
136 constant BSD-BYTES
120 constant BSD-START-S
128 constant BSD-START-US
4 constant PID-BYTES
3 constant ESRCH
0 constant LIVE-ONLY                \ proc_pidinfo's third argument
1 constant ZOMBIE-TOO
4096 constant LIST-FIRST

DYNAMIC-BUFFER LIST u8
SCRATCH-VARIABLE LIST-BYTES         \ what LIST offers the kernel, 0 outside a walk
create SHORT SHORT-BYTES SCRATCH-ALLOT
create TASK TASK-BYTES SCRATCH-ALLOT
create BSD BSD-BYTES SCRATCH-ALLOT

PROCESS-SYMBOLS

FUNCTION: LIST-PIDS proc_listpids ( n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: PID-INFO proc_pidinfo ( n n n ^u8 n -- i32 ) ;FUNCTION

\ TRUE with the record of the given flavor and size filled, FALSE when pid is
\ not there - or, asked LIVE-ONLY, is a zombie.
: RECORD? ( n n n str -- bool ) {: pid:n flavor:n arg:n buf:^ size:n :}
   FFI:ERRNO-CLEAR
   pid flavor arg buf size PID-INFO size = if true exit then
   FFI:ERRNO ESRCH = if false exit then
   E-PROC-OUTPUT throw ;

: SHORT? ( n -- bool )
   SHORT-FLAVOR LIVE-ONLY SHORT SHORT-BYTES RECORD? ;

\ TRUE with SHORT filled for a live process or a zombie, FALSE for one not yet
\ born or already reaped.
: BORN? ( n -- bool )
   SHORT-FLAVOR ZOMBIE-TOO SHORT SHORT-BYTES RECORD? ;

: SHORT-IDS ( -- n n ) SHORT SHORT-PPID + LE:U32@ SHORT SHORT-PGID + LE:U32@ ;

\ Threads of pid that are runnable; a process that ended since has none. libproc
\ counts RUNNABLE threads, so a thread inside a spawn blocked in the kernel
\ before the child is made (a page-in, an allocation, a lock such as the walk's
\ own libproc calls take) is not counted and its member reads as settled; the
\ SIGKILL then lets the spawn finish, and the child, leading its own group under
\ launchd, outlives the walk. Two settled checks in a row narrow that window to a
\ spawn blocked across both; they do not close it. Linux reads each
\ thread's own state, where a blocked thread is not a stopped one.
: RUNNING ( n -- n )
   TASK-FLAVOR LIVE-ONLY TASK TASK-BYTES RECORD? 0= if 0 exit then
   TASK TASK-RUNNING + LE:U32@ ;

\ A member is settled when it is stopped and none of its threads can run. The
\ stop is sent again until the first holds: a member that was not yet born
\ when it joined took no signal. One that answers no live record - a zombie,
\ or one reaped since - runs nothing.
: MEMBER-SETTLE ( n -- ) {: pid:n :}
   pid SHORT? 0= if exit then
   SHORT SHORT-STATUS + LE:U32@ SSTOP <> if
      pid STOP
      AWAKE @ 1+ AWAKE !
      exit
   then
   pid RUNNING 0 > if AWAKE @ 1+ AWAKE ! then ;

\ A process listed as a member's child, or in a member's or the peer walk's
\ group, joins by its record read now, as on Linux, not by the listing; an
\ unborn one keeps the check from settling and is met again, born, on the next.
: CANDIDATE ( n -- ) {: pid:n :}
   pid MEMBER? if exit then
   pid BORN? 0= if AWAKE @ 1+ AWAKE ! exit then
   pid SHORT-IDS BELONGS? if pid MEMBER+ then ;

\ A full buffer is a list that may have been cut: the kernel fills what fits
\ and says nothing of the rest. So a full one is asked again in twice the room,
\ which a walk keeps for the listings after it.
: LIST! ( n n -- n ) {: kind:n pid:n :}
   LIST-BYTES @ 0= if LIST-FIRST LIST-BYTES ! then
   begin
      LIST-BYTES @ LIST-RESERVE
      FFI:ERRNO-CLEAR
      kind pid 0 LIST LIST-BYTES @ LIST-PIDS {: bytes:n :}
      bytes 0= FFI:ERRNO 0<> and if E-PROC-OUTPUT throw then
      bytes LIST-BYTES @ < if bytes PID-BYTES / exit then
      LIST-BYTES @ 2 * LIST-BYTES !
   again ;

: LISTED@ ( n -- n ) {: i:n :}
   i PID-BYTES * LIST LE:U32@ ;

: LISTED ( n n -- )
   LIST! 0 ?do i LISTED@ CANDIDATE loop ;

\ The table grows under the loop, so a member found in this check has its own
\ children asked for in the same check.
: CHECK-MACOS ( -- )
   GROUP @ 0 > if LIST-GROUP GROUP @ LISTED then
   0 begin dup MEMBER-N @ < while
      dup MEMBER MEMBER-SETTLE
      LIST-CHILDREN over MEMBER LISTED
      LIST-GROUP over MEMBER LISTED
      1+
   repeat drop ;

\ Linux, proc(5): /proc/<pid>/stat is one line, `pid (comm) state ppid pgrp
\ ...`. comm may itself hold spaces and parentheses, so the fields are read
\ after the LAST `)`. The fields wanted, the walk's three, CPU-NS's 14 to 17
\ and the start time, 22, end within STAT-CAP: the state ends by byte 89, comm
\ being at most 64, and fields 4 to 22 add a space and at most 20 characters
\ each.
\
\ That state is the main thread's alone, and any thread may spawn.
\ /proc/<pid>/task/<tid>/stat holds each thread's, in the same form. A thread
\ shows T, stopped by a signal, or t, by a tracer, only on its way back out of
\ the kernel, so a clone it was in has returned and the child it made, if any,
\ is already listed; Z and X are a thread that has exited. A member is settled
\ when every thread of it shows one of the four, or sleeps in state D where the
\ header settles it; a SIGCONT drops every stop pending in its process. A
\ thread made after its task directory was listed stops with its process or is
\ met awake on the next check.
\
\ A stat file or task directory that is gone (ENOENT or ESRCH) is a process or
\ thread that ended since it was listed. A rejected one (EACCES under hidepid,
\ say) leaves its member awake, so the walk stops it again until it is cut
\ off; a listed pid whose stat is rejected is not known to be a member and is
\ passed over.

512 constant STAT-CAP
64 constant STAT-PATH-CAP           \ /proc/<pid>/task/<tid>/status, each id at most seven digits
32 constant TASK-DIR-CAP
$29 constant CLOSE-PAREN
10 constant RADIX
4 constant PF-EXITING               \ in a stat line's flags, field 9

create STAT STAT-CAP SCRATCH-ALLOT
create STAT-PATH STAT-PATH-CAP SCRATCH-ALLOT
create TASK-DIR TASK-DIR-CAP SCRATCH-ALLOT
SCRATCH-VARIABLE STAT-U
SCRATCH-VARIABLE STAT-PATH-U
SCRATCH-VARIABLE TASK-DIR-U
SCRATCH-VARIABLE CUR

ENUM load DERIVE eq loaded gone rejected ;ENUM

\ Called straight after the open-rd or read that failed, or the catch of an
\ FS-LIST:E-OPEN or E-READ, while FS:ERRNO is still that failure's.
: FAILURE ( -- load )
   FS:ERRNO FS:ENOENT = FS:ERRNO ESRCH = or
   if LOAD-GONE else LOAD-REJECTED then ;

: PATH+ ( str -- )
   STAT-PATH STAT-PATH-CAP STAT-PATH-U BUF-APPEND ;

: STAT-PATHZ ( str -- ^u8 )
   {: name:^ nameu:n :}
   STAT-PATH-U BUF-RESET
   s" /proc/" PATH+
   name nameu PATH+
   s" /stat" PATH+
   STAT-PATH STAT-PATH-U BUF-LEN@ FS:>PATHZ ;

\ A live process's /proc file is never empty, so 0 bytes is rejected.
: LOAD-INTO ( ^u8 ^u8 n ^n -- load )
   {: pathz:^ buf:^ cap:n used:^ :}
   pathz open-rd {: fd:n :}
   fd 0 < if FAILURE exit then
   fd buf cap SPAN:MAKE read {: got:n :}
   got 0 < if FAILURE fd close exit then
   fd close
   got 0= if FS:CAUSE-CLEAR LOAD-REJECTED exit then
   got used !
   LOAD-LOADED ;

: LOAD-STAT ( ^u8 -- load )
   STAT STAT-CAP STAT-U LOAD-INTO ;

: LAST-PAREN ( -- n )
   -1
   STAT-U @ 0 ?do
      STAT i + c@ CLOSE-PAREN = if drop i then
   loop ;

: FIELD-BYTE? ( -- bool )
   CUR @ STAT-U @ >= if false exit then
   STAT CUR @ + c@ STR:SPACE <> ;

: SKIP-SPACES ( -- )
   begin
      CUR @ STAT-U @ < if STAT CUR @ + c@ STR:SPACE = else false then
   while
      CUR @ 1+ CUR !
   repeat ;

: TAKE-INT ( -- n )
   SKIP-SPACES
   CUR @ {: start:n :}
   begin FIELD-BYTE? while CUR @ 1+ CUR ! repeat
   STAT start + CUR @ start - STR:>NUMBER? MATCH option
      none OF E-PROC-OUTPUT throw ENDOF
      some OF ENDOF
   ;MATCH ;

: TAKE-STATE ( -- n )
   LAST-PAREN {: close:n :}
   close 0 < if E-PROC-OUTPUT throw then
   close 1+ CUR !
   SKIP-SPACES
   FIELD-BYTE? 0= if E-PROC-OUTPUT throw then
   STAT CUR @ + c@
   CUR @ 1+ CUR ! ;

: STAT-IDS ( -- n n ) TAKE-STATE drop TAKE-INT TAKE-INT ;

\ CUR past the state.
: EXITING? ( -- bool )
   5 0 ?do TAKE-INT drop loop
   TAKE-INT PF-EXITING and 0<> ;

: VISIT ( n n n -- ) {: pid:n ppid:n pgid:n :}
   pid ppid pgid BELONGS? if pid MEMBER+ then ;

: VISIT-STAT ( str n -- ) {: name:^ nameu:n pid:n :}
   name nameu STAT-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if exit then
   STAT-IDS {: ppid:n pgid:n :}
   pid ppid pgid VISIT ;

: VISIT-LINUX ( str -- ) {: name:^ nameu:n :}
   name nameu STR:>NUMBER? MATCH option
      none OF ENDOF
      some OF name nameu rot VISIT-STAT ENDOF
   ;MATCH ;

: SETTLED-STATE? ( n -- bool ) {: c:n :}
   c [char] T = c [char] t = or c [char] Z = or c [char] X = or ;

: TASK-DIR+ ( str -- )
   TASK-DIR TASK-DIR-CAP TASK-DIR-U BUF-APPEND ;

: DIGITS+ ( n -- ) {: pid:n :}
   1 begin dup RADIX * pid <= while RADIX * repeat
   begin dup 0 > while
      pid over / RADIX mod [char] 0 + TASK-DIR TASK-DIR-CAP TASK-DIR-U BUF-APPEND-C
      RADIX /
   repeat drop ;

: THREAD-PATHZ ( str str -- ^u8 )
   {: tid:^ tidu:n file:^ fileu:n :}
   STAT-PATH-U BUF-RESET
   TASK-DIR TASK-DIR-U BUF-LEN@ PATH+
   s" /" PATH+
   tid tidu PATH+
   file fileu PATH+
   STAT-PATH STAT-PATH-U BUF-LEN@ FS:>PATHZ ;

: STAT-IS? ( str -- bool )
   STAT STAT-U @ STR:= ;

\ A /proc status file holds a signal set as a line, its name and sixteen hex
\ digits (proc(5)).
4096 constant STATUS-FIRST
DYNAMIC-BUFFER STATUS u8
SCRATCH-VARIABLE STATUS-BYTES       \ what STATUS offers the kernel, 0 outside a walk
SCRATCH-VARIABLE STATUS-U

\ A read that fills the buffer may have been cut, so it is asked again in twice
\ the room: the Groups line before the sets has no small bound.
: LOAD-STATUS ( ^u8 -- load ) {: pathz:^ :}
   STATUS-BYTES @ 0= if STATUS-FIRST STATUS-BYTES ! then
   begin
      STATUS-BYTES @ STATUS-RESERVE
      pathz 0 STATUS STATUS-BYTES @ STATUS-U LOAD-INTO {: got:load :}
      got LOAD-LOADED LOAD-EQ 0= if got exit then
      STATUS-U @ STATUS-BYTES @ < if got exit then
      STATUS-BYTES @ 2 * STATUS-BYTES !
   again ;

\ Each host keeps a signal set as one bit per signal, bit n-1 for signal n.
: SIGNAL-IN? ( n n -- bool ) {: set:n sig:n :}
   set 1 sig 1- lshift and 0<> ;

: HEX-DIGIT ( n -- n ) {: c:n :}
   c [char] 0 >= c [char] 9 <= and if c [char] 0 - exit then
   c [char] a >= c [char] f <= and if c [char] a - 10 + exit then
   -1 ;

: STATUS-LINE-AT ( str -- n ) {: key:^ keyu:n :}
   STATUS-U @ 0 ?do
      i 0= if true else i 1- STATUS c@ 10 = then
      if
         i STATUS STATUS-U @ i - key keyu STR:STARTS-WITH? if i keyu + unloop exit then
      then
   loop
   E-PROC-OUTPUT throw ;

: BLANK? ( n -- bool ) {: c:n :}
   c 9 = c STR:SPACE = or ;

: HEX-AT ( n -- n ) {: at:n :}
   at begin
      dup STATUS-U @ < if dup STATUS c@ BLANK? else false then
   while 1+ repeat
   0 swap begin
      dup STATUS-U @ < if dup STATUS c@ HEX-DIGIT 0 >= else false then
   while
      dup STATUS c@ HEX-DIGIT rot 4 lshift or swap 1+
   repeat drop ;

: STATUS-SET ( str -- n )
   STATUS-LINE-AT HEX-AT ;

\ A kernel that names this wait otherwise costs only the cut-off.
: EXEC-WAIT? ( str -- bool )
   s" /wchan" THREAD-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if false exit then
   s" kernel_clone" STAT-IS?
   s" _do_fork" STAT-IS? or
   s" wait_for_vfork_done" STAT-IS? or ;

: THREAD-STATUS? ( str -- bool )
   s" /status" THREAD-PATHZ LOAD-STATUS LOAD-LOADED LOAD-EQ ;

\ The signals sent to the thread itself. The shared set does not count: the
\ kernel marks one thread to take a stop from it, and a sibling never looks.
: OWN-PENDING ( str -- n )
   THREAD-STATUS? 0= if 0 exit then
   s" SigPnd:" STATUS-SET ;

$40000000 constant X32-BIT          \ __X32_SYSCALL_BIT, set in an x32 task's call number

\ fork, clone, vfork and clone3, with the numbers a 32-bit process has for
\ them; an x32 task's carry X32-BIT.
: SPAWN-CALL? ( n -- bool ) {: nr:n :}
   nr 2 = nr 120 = or nr 190 = or if true exit then
   HB-TARGET-X86-64? if nr X32-BIT invert and else nr then {: call:n :}
   call 435 = if true exit then
   HB-TARGET-X86-64? if call 56 >= call 58 <= and else call 220 = then ;

\ STAT's bytes before its first space.
: FIRST-FIELD ( -- str )
   0 CUR !
   begin FIELD-BYTE? while 1 CUR +! repeat
   STAT CUR @ ;

\ TRUE for a thread asleep in a call that makes no process, or in none (-1, a
\ page fault). /proc's syscall file starts with the call's number, or reads
\ `running`; where Yama lets a process trace only its descendants, the kernel
\ rejects the read for an orphan and for a peer.
: SPAWNLESS? ( str -- bool )
   s" /syscall" THREAD-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if false exit then
   FIRST-FIELD STR:>NUMBER? MATCH option
      none OF false ENDOF
      some OF SPAWN-CALL? 0= ENDOF
   ;MATCH ;

\ The given freeze beside another member, whose stop the death may undo.
: DYING ( freeze -- freeze )
   MEMBER-N @ 1 = if drop FREEZE-SETTLED then ;

: RUNNABLE-FREEZE ( bool str -- freeze )
   {: exiting:bool tid:^ tidu:n :}
   exiting if FREEZE-STOPPING DYING exit then
   tid tidu OWN-PENDING {: own:n :}
   own SIGKILL SIGNAL-IN? if FREEZE-STOPPING DYING exit then
   own SIGSTOP SIGNAL-IN? if FREEZE-STOPPING else FREEZE-AWAKE then ;

\ Where the thread sleeps is read before its stop: the other way round, a
\ SIGCONT between the two lets it spawn again and still read as settled.
: ASLEEP-FREEZE ( bool str -- freeze )
   {: exiting:bool tid:^ tidu:n :}
   exiting if FREEZE-HELD DYING exit then
   tid tidu EXEC-WAIT? tid tidu SPAWNLESS? or {: safe:bool :}
   tid tidu OWN-PENDING {: own:n :}
   own SIGKILL SIGNAL-IN? if FREEZE-HELD DYING exit then
   own SIGSTOP SIGNAL-IN? 0= if FREEZE-AWAKE exit then
   safe if FREEZE-SETTLED else FREEZE-HELD then ;

: THREAD-FREEZE ( n bool str -- freeze )
   {: state:n exiting:bool tid:^ tidu:n :}
   state SETTLED-STATE? if FREEZE-SETTLED exit then
   state [char] R = if exiting tid tidu RUNNABLE-FREEZE exit then
   state [char] D = if exiting tid tidu ASLEEP-FREEZE exit then
   FREEZE-AWAKE ;

FUNCTION: TGKILL-CALL syscall ( n n n n -- n ) 1 VARIADIC ;FUNCTION

: NR-TGKILL ( -- n ) HB-TARGET-X86-64? if 234 else 131 then ;

\ The process's stop also holds a thread being made. The thread's own reaches one
\ asleep while the main thread, waiting for an exec, keeps the other pending.
: THREAD-STOP ( n str -- )
   {: pid:n tid:^ tidu:n :}
   pid STOP
   tid tidu STR:>NUMBER? MATCH option
      none OF E-PROC-OUTPUT throw ENDOF
      some OF NR-TGKILL pid rot SIGSTOP TGKILL-CALL drop ENDOF
   ;MATCH ;

: THREAD-VISIT ( str n -- )
   {: tid:^ tidu:n pid:n :}
   tid tidu s" /stat" THREAD-PATHZ LOAD-STAT MATCH load
      loaded OF TAKE-STATE EXITING? tid tidu THREAD-FREEZE ENDOF
      gone OF FREEZE-SETTLED ENDOF
      rejected OF FREEZE-AWAKE ENDOF
   ;MATCH MATCH freeze
      settled OF ENDOF
      stopping OF 1 STOPPING +! ENDOF
      held OF 1 HELD +! ENDOF
      awake OF 1 AWAKE +!  pid tid tidu THREAD-STOP ENDOF
   ;MATCH ;

: THREADS-LIST ( n -- ) {: pid:n :}
   TASK-DIR TASK-DIR-U BUF-LEN@ [: pid THREAD-VISIT ;] FS-LIST:EACH ;

\ A member whose task directory is gone, at its open or at a later read, has
\ ended; one whose task directory will not open stays awake.
: MEMBER-SETTLE-LINUX ( n -- ) {: pid:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   pid DIGITS+
   s" /task" TASK-DIR+
   [: pid THREADS-LIST ;] catch {: code:n :}
   code 0= if exit then
   code FS-LIST:E-OPEN <> code FS-LIST:E-READ <> and if code throw then
   FAILURE LOAD-GONE LOAD-EQ if exit then
   code FS-LIST:E-READ = if code throw then
   AWAKE @ 1+ AWAKE !
   pid STOP ;

: CHECK-LINUX ( -- )
   MEMBER-N @ 0 ?do
      i MEMBER MEMBER-SETTLE-LINUX
   loop ;

: CHECK-MEMBERS ( -- freeze )
   0 ADDED !
   0 AWAKE !
   0 STOPPING !
   0 HELD !
   HB-TARGET-MACOS? if CHECK-MACOS else CHECK-LINUX then
   ADDED @ 0<> AWAKE @ 0<> or if FREEZE-AWAKE exit then
   HELD @ 0<> if FREEZE-HELD exit then
   STOPPING @ 0<> if FREEZE-STOPPING exit then
   FREEZE-SETTLED ;

\ Into the given count of nanoseconds toward SETTLE-MS: the walk's SPENT or
\ a wait's own.
: SPENT+ ( n ^n -- ) {: start:n spent:^ :}
   TIME:THREAD-CPU-NS start - spent +! ;

: CHECK ( -- freeze )
   TIME:THREAD-CPU-NS CHECK-MEMBERS {: start:n found:freeze :}
   found FREEZE-STOPPING FREEZE-EQ 0= if start SPENT SPENT+ then
   found ;

\ TRUE when the listing added a member.
: GROWN? ( -- bool )
   TIME:THREAD-CPU-NS {: start:n :}
   0 ADDED !
   HB-TARGET-MACOS? 0= if s" /proc" [: VISIT-LINUX ;] FS-LIST:EACH then
   start SPENT SPENT+
   ADDED @ 0<> ;

\ The root's pid, or a peer walk's group.
: WALK-NAME ( n n -- ) {: root:n group:n :}
   group 0<> if s" group " SB-APPEND  group FMT:SB-U exit then
   root FMT:SB-U ;

\ A raw write, as ERROR-TEXT:TYPE: a failed diagnostic write has nowhere
\ further to go, and this runs on a kill path.
: CUT-OFF ( -- )
   SB-RESET
   s" proc-tree: walk of " SB-APPEND  ROOT @ GROUP @ WALK-NAME
   s"  cut off at " SB-APPEND  SETTLE-MS FMT:SB-U
   s"  ms of its counted time, " SB-APPEND  MEMBER-N @ FMT:SB-U
   s"  members killed as they stood" SB-APPEND  $0A SB-APPEND-C
   2 SB$ write drop ;

: SPENT-OUT? ( ^n -- bool )
   @ SETTLE-MS TIME:NS-PER-MS * >= ;

: IN-TIME ( phase -- phase )
   SPENT SPENT-OUT? if drop PHASE-OVERRUN then ;

: STOPPING-WAIT ( -- )
   STOPPING-MS >MS TASK:SLEEP ;

: HELD-WAIT ( ^n -- ) {: spent:^ :}
   HELD-MS >MS TASK:SLEEP
   HELD-MS TIME:NS-PER-MS * spent +! ;

\ Freezing and confirming, given the phase after a settled check.
: CHECK-TURN ( phase -- phase )
   CHECK MATCH freeze
      settled OF ENDOF
      stopping OF drop STOPPING-WAIT PHASE-FREEZING ENDOF
      held OF drop PHASE-SWEEPING ENDOF
      awake OF drop PHASE-FREEZING ENDOF
   ;MATCH ;

: HOLDING-TURN ( -- phase )
   CHECK MATCH freeze
      settled OF PHASE-LISTING ENDOF
      stopping OF STOPPING-WAIT PHASE-HOLDING ENDOF
      held OF SPENT HELD-WAIT PHASE-HOLDING ENDOF
      awake OF PHASE-FREEZING ENDOF
   ;MATCH ;

\ Sweeping and listing, given the phase after one that added nobody.
: LIST-TURN ( phase -- phase )
   GROWN? if drop PHASE-FREEZING then ;

: TURN ( phase -- phase )
   MATCH phase
      freezing OF PHASE-LISTING CHECK-TURN ENDOF
      sweeping OF PHASE-HOLDING LIST-TURN ENDOF
      holding OF HOLDING-TURN ENDOF
      listing OF PHASE-CONFIRMING LIST-TURN ENDOF
      confirming OF PHASE-FROZEN CHECK-TURN ENDOF
      frozen OF PHASE-FROZEN ENDOF
      overrun OF PHASE-OVERRUN ENDOF
   ;MATCH ;

: SETTLE ( -- )
   0 SPENT !
   PHASE-FREEZING begin
      dup PHASE-FROZEN PHASE-EQ if drop exit then
      IN-TIME
      dup PHASE-OVERRUN PHASE-EQ if drop CUT-OFF exit then
      TURN
   again ;

\ Last joined first: a member's death resumes any stopped group it orphans,
\ which by then holds its SIGKILL. A member that ended has nothing to kill.
: END-MEMBERS ( -- )
   MEMBER-N @ 0 ?do
      MEMBER-N @ 1- i - MEMBER SIGKILL kill drop
   loop ;

\ The named pid last, so a walk whose first join threw still kills it.
: END-TREE ( -- )
   END-MEMBERS
   ROOT @ SIGKILL kill drop ;

\ A kill's member as the call keeps it: its pid and when it started, which
\ tells it from a process handed the pid since.
STRUCTURE killed DERIVE addr
   FIELD who n
   FIELD born n
;STRUCTURE

\ A kill's own: the members it killed, the walk it names and the wait's
\ counted time.
STRUCTURE wait DERIVE addr
   FIELD kills ^VEC:vector<killed>
   FIELD root n
   FIELD group n
   FIELD spent n
;STRUCTURE

1000 constant NS-PER-US

\ /proc/<pid> and the file's own part, `/stat` say, built in TASK-DIR.
: PROC-FILEZ ( n str -- ^u8 ) {: pid:n file:^ fileu:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   pid DIGITS+
   file fileu TASK-DIR+
   TASK-DIR TASK-DIR-U BUF-LEN@ FS:>PATHZ ;

: STAT-OF ( n -- load )
   s" /stat" PROC-FILEZ LOAD-STAT ;

\ Field 22, in clock ticks since boot.
: START-LINUX ( n -- n load )
   STAT-OF {: got:load :}
   got LOAD-LOADED LOAD-EQ 0= if 0 got exit then
   TAKE-STATE drop
   18 0 ?do TAKE-INT drop loop
   TAKE-INT got ;

\ In nanoseconds since the epoch; a zombie answers no live record.
: START-MACOS ( n -- n load )
   BSD-FLAVOR LIVE-ONLY BSD BSD-BYTES RECORD? 0= if 0 LOAD-GONE exit then
   BSD BSD-START-S + LE:U64@ TIME:NS-PER-S *
   BSD BSD-START-US + LE:U64@ NS-PER-US * +
   LOAD-LOADED ;

\ When pid started; gone for a pid nobody has.
: START ( n -- n load )
   HB-TARGET-MACOS? if START-MACOS else START-LINUX then ;

\ Sleeps between tries: a walk can hold WALKING for seconds.
: WALK-GET ( -- )
   begin 0 1 WALKING atomic-cas 0<> while 1 >MS TASK:SLEEP repeat ;

: WALK-RELEASE ( -- )
   0 WALKING atomic! ;

\ A thread still to end; asleep is whether nothing shows it runnable.
: THREAD-UNENDED ( bool -- ) {: asleep:bool :}
   1 UNENDED +!
   asleep if 1 SLEEPING +! then ;

: STATE-UNENDED ( n -- ) {: c:n :}
   c [char] Z = c [char] X = or if exit then
   c [char] R <> THREAD-UNENDED ;

\ A stat that is gone is a thread released; one that will not read shows
\ nothing running.
: THREAD-ENDED ( str -- ) {: tid:^ tidu:n :}
   tid tidu s" /stat" THREAD-PATHZ LOAD-STAT MATCH load
      loaded OF TAKE-STATE STATE-UNENDED ENDOF
      gone OF ENDOF
      rejected OF true THREAD-UNENDED ENDOF
   ;MATCH ;

: THREADS-ENDED ( -- )
   TASK-DIR TASK-DIR-U BUF-LEN@ [: THREAD-ENDED ;] FS-LIST:EACH ;

\ A member whose task directory is gone has been reaped; one whose task
\ directory will not open shows nothing running.
: MEMBER-ENDED-LINUX ( n -- ) {: pid:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   pid DIGITS+
   s" /task" TASK-DIR+
   [: THREADS-ENDED ;] catch {: code:n :}
   code 0= if exit then
   code FS-LIST:E-OPEN <> code FS-LIST:E-READ <> and if code throw then
   FAILURE LOAD-GONE LOAD-EQ if exit then
   code FS-LIST:E-READ = if code throw then
   true THREAD-UNENDED ;

\ One that has ended since its start was read answers no runnable thread.
: MEMBER-ENDED-MACOS ( n -- )
   RUNNING 0= THREAD-UNENDED ;

\ A pid that is gone, or that a process started at another time holds, has
\ ended; one whose stat will not read shows nothing running.
: MEMBER-ENDED ( ^killed -- ) {: k :}
   k KILLED-WHO @ {: pid:n :}
   pid START {: start:n got:load :}
   got MATCH load
      loaded OF
         start k KILLED-BORN @ <> if exit then
         pid HB-TARGET-MACOS? if MEMBER-ENDED-MACOS else MEMBER-ENDED-LINUX then
      ENDOF
      gone OF ENDOF
      rejected OF true THREAD-UNENDED ENDOF
   ;MATCH ;

: ENDED-MEMBERS ( ^wait -- look ) {: w :}
   0 UNENDED !
   0 SLEEPING !
   w WAIT-KILLS @ {: kills :}
   kills VEC:COUNT 0 ?do kills i VEC:AT MEMBER-ENDED loop
   SLEEPING @ 0<> if LOOK-ASLEEP exit then
   UNENDED @ 0<> if LOOK-RUNNING exit then
   LOOK-ENDED ;

: LOOK-HELD ( ^wait -- look ) {: w :}
   TIME:THREAD-CPU-NS w ENDED-MEMBERS {: start:n found:look :}
   start w WAIT-SPENT SPENT+
   found ;

: ENDED-LOOK ( ^wait -- look )
   WALK-GET
   [: LOOK-HELD ;] [: WALK-RELEASE ;] finally ;

\ One look and the sleep it earns; TRUE once no member has a thread left.
: ENDED-TURN ( ^wait -- bool ) {: w :}
   w ENDED-LOOK MATCH look
      ended OF true ENDOF
      running OF STOPPING-WAIT false ENDOF
      asleep OF w WAIT-SPENT HELD-WAIT false ENDOF
   ;MATCH ;

: UNENDED? ( ^killed -- bool )
   0 UNENDED !
   0 SLEEPING !
   MEMBER-ENDED
   UNENDED @ 0<> ;

\ TASK-DIR holds the path.
: WCHAN-PATHZ ( n -- ^u8 )
   s" /wchan" PROC-FILEZ ;

\ A running thread's wchan reads 0; one that will not read adds nothing.
: WCHAN+ ( n -- ) {: pid:n :}
   HB-TARGET-MACOS? if exit then
   pid WCHAN-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if exit then
   s"  in " SB-APPEND  STAT STAT-U @ SB-APPEND ;

\ One member still to end, built in SB and added to the line; the count of
\ members named before it.
: LEFT+ ( ^VEC:vector<u8> n n -- n ) {: line named:n pid:n :}
   SB-RESET
   named 0 > if s" ," SB-APPEND then
   s"  " SB-APPEND  pid FMT:SB-U
   pid WCHAN+
   SB$ line VEC:APPEND
   named 1+ ;

\ A raw write, as CUT-OFF's, of the members still to end, read afresh; none if
\ every member has ended since the last look.
: LEFT-LINE ( ^VEC:vector<u8> ^wait -- ) {: line w :}
   SB-RESET
   s" proc-tree: wait for the killed tree of " SB-APPEND
   w WAIT-ROOT @ w WAIT-GROUP @ WALK-NAME
   s"  past " SB-APPEND  SETTLE-MS FMT:SB-U
   s"  ms of its counted time, still to end:" SB-APPEND
   SB$ line VEC:APPEND
   w WAIT-KILLS @ {: kills :}
   0 kills VEC:COUNT 0 ?do
      kills i VEC:AT dup UNENDED? if KILLED-WHO @ line -rot LEFT+ else drop then
   loop
   $0A line VEC:PUSH c!
   0 > if 2 line VEC:BYTES write drop then ;

: ENDED-LEFT ( ^wait -- ) {: w :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: line :}
   [: WALK-GET  line w [: LEFT-LINE ;] [: WALK-RELEASE ;] finally ;]
   [: line VEC:DELETE ;] finally ;

\ After the kill. The line at SETTLE-MS is written once.
: ENDED-WAIT ( ^wait -- ) {: w :}
   begin w ENDED-TURN if exit then w WAIT-SPENT SPENT-OUT? until
   w ENDED-LEFT
   begin w ENDED-TURN until ;

\ Safe to repeat.
: STORAGE-RELEASE ( -- )
   MEMBERS-RELEASE
   OWNERS-RELEASE
   TIMES-RELEASE
   LIST-RELEASE
   0 LIST-BYTES !
   STATUS-RELEASE
   0 STATUS-BYTES ! ;

\ A member gone since the walk found it has ended and is not listed. One whose
\ stat will not read cannot be told from a process handed its pid.
: KILLED+ ( ^wait n -- ) {: w pid:n :}
   pid START {: start:n got:load :}
   got MATCH load
      loaded OF ENDOF
      gone OF exit ENDOF
      rejected OF E-PROC-OUTPUT throw ENDOF
   ;MATCH
   w WAIT-KILLS @ VEC:PUSH {: k :}
   pid k KILLED-WHO !
   start k KILLED-BORN ! ;

\ Into the call's list before the kill, so each start read is of the process
\ the kill signals.
: KILLED! ( ^wait -- ) {: w :}
   ROOT @ w WAIT-ROOT !
   GROUP @ w WAIT-GROUP !
   MEMBER-N @ 0 ?do w i MEMBER KILLED+ loop ;

: WALK-MEMBERS ( n ^wait -- ) {: pid:n w :}
   0 MEMBER-N !
   0 GROUP !
   pid ROOT !
   pid [: MEMBER+ SETTLE w KILLED! ;] [: END-TREE ;] finally ;

: WALK ( pid ^wait -- ) {: pid:pid w :}
   getpid SELF !
   pid PID>N SELF @ = if E-PROC-OUTPUT throw then
   pid PID>N w [: WALK-MEMBERS ;] [: STORAGE-RELEASE ;] finally ;

\ The caller's process group: macOS reads its record, Linux /proc/self/stat.
: OWN-GROUP ( -- n )
   HB-TARGET-MACOS? if
      getpid SHORT? 0= if E-PROC-OUTPUT throw then
      SHORT SHORT-PGID + LE:U32@ exit
   then
   s" self" STAT-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if
      E-PROC-OUTPUT throw
   then
   TAKE-STATE drop
   TAKE-INT drop TAKE-INT ;

: WALK-PEERS ( ^wait -- ) {: w :}
   getpid SELF !
   OWN-GROUP {: g:n :}
   g SELF @ <> if E-PROC-OUTPUT throw then
   0 MEMBER-N !
   g GROUP !
   [: SETTLE w KILLED! ;] [: END-MEMBERS ;] finally ;

: PEERS ( ^wait -- )
   [: WALK-PEERS ;] [: STORAGE-RELEASE ;] finally ;

\ The walk given kills a tree and fills w's list, holding WALKING.
: KILL-WAIT ( ^wait [ ^wait -- ] -- ) {: w walk :}
   HEAP:ALLOCATOR 0 [type] killed VEC:NEW w WAIT-KILLS !
   [: WALK-GET  w walk [: WALK-RELEASE ;] finally  w ENDED-WAIT ;]
   [: w WAIT-KILLS @ VEC:DELETE ;] finally ;

\ The caught set.
\
\ macOS: sysctl {CTL_KERN, KERN_PROC, KERN_PROC_PID, pid} fills a struct
\ kinfo_proc of 648 bytes whose kp_proc.p_sigcatch, a u32, sits at 236
\ (sys/sysctl.h and sys/proc.h in the local SDK; size and offset measured with
\ its clang). A pid nobody has fills nothing and still answers 0.
\
\ Linux: the status line `SigCgt:`. A status file that is gone is a process that
\ ended; a rejected one throws E-PROC-OUTPUT.

1 constant CTL-KERN
14 constant KERN-PROC
1 constant KERN-PROC-PID
4 constant MIB-N
648 constant KINFO-BYTES
236 constant KINFO-SIGCATCH

create MIB MIB-N 4 * SCRATCH-ALLOT
create KINFO KINFO-BYTES SCRATCH-ALLOT
SCRATCH-VARIABLE KINFO-U            \ sysctl's size_t in and out

FUNCTION: SYSCTL sysctl ( ^u8 n ^u8 ^u8 str -- i32 ) ;FUNCTION

: CATCHES-MACOS? ( n n -- bool ) {: pid:n sig:n :}
   CTL-KERN MIB LE:U32!
   KERN-PROC MIB 4 + LE:U32!
   KERN-PROC-PID MIB 8 + LE:U32!
   pid MIB 12 + LE:U32!
   KINFO-BYTES KINFO-U !
   MIB MIB-N KINFO KINFO-U BYTE-VIEW NULL-PTR 0 SYSCTL 0 <> if E-PROC-OUTPUT throw then
   KINFO-U @ KINFO-BYTES <> if false exit then
   KINFO KINFO-SIGCATCH + LE:U32@ sig SIGNAL-IN? ;

: CATCHES-LINUX? ( n n -- bool )
   {: pid:n sig:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   pid DIGITS+
   s" /status" TASK-DIR+
   TASK-DIR TASK-DIR-U BUF-LEN@ FS:>PATHZ
   LOAD-STATUS MATCH load
      loaded OF ENDOF
      gone OF false exit ENDOF
      rejected OF E-PROC-OUTPUT throw ENDOF
   ;MATCH
   s" SigCgt:" STATUS-SET sig SIGNAL-IN? ;

: CATCHES-HOST? ( n n -- bool ) {: pid:n sig:n :}
   HB-TARGET-MACOS? if pid sig CATCHES-MACOS? else pid sig CATCHES-LINUX? then ;

\ macOS: proc_pid_rusage with RUSAGE_INFO_V2 (2) fills a struct rusage_info_v2
\ of 160 bytes (sys/resource.h in the local SDK): ri_user_time and
\ ri_system_time at 16 and 24 are the process's own, ri_child_user_time and
\ ri_child_system_time at 96 and 104 what it reaped. They count mach absolute
\ time units, which mach_timebase_info's numer/denom scales to nanoseconds. A
\ zombie answers with its final times, a pid already reaped with ESRCH,
\ another user's process with EPERM (measured).
\
\ Linux: fields 14 to 17 of /proc/<pid>/stat are utime, stime, cutime and
\ cstime, in clock ticks of USER_HZ, 100 on every architecture this engine
\ targets (proc(5)).

2 constant RUSAGE-FLAVOR
160 constant RUSAGE-BYTES
16 constant RU-USER
24 constant RU-SYSTEM
96 constant RU-CHILD-USER
104 constant RU-CHILD-SYSTEM
8 constant TIMEBASE-BYTES           \ u32 numer, then u32 denom
100 constant USER-HZ

create RUSAGE RUSAGE-BYTES SCRATCH-ALLOT
create TIMEBASE TIMEBASE-BYTES SCRATCH-ALLOT
SCRATCH-VARIABLE LISTED-N           \ pids in LIST; a member's is struck to 0
SCRATCH-VARIABLE ONE-ROOT
SCRATCH-VARIABLE ONE-NS

FUNCTION: PID-RUSAGE proc_pid_rusage ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: TIMEBASE-INFO mach_timebase_info ( ^u8 -- i32 ) ;FUNCTION

: RU@ ( n -- n ) {: off:n :}
   RUSAGE off + LE:U64@ ;

\ The time units pid ran and reaped; 0 for one already reaped.
: UNITS-MACOS ( n -- n ) {: pid:n :}
   FFI:ERRNO-CLEAR
   pid RUSAGE-FLAVOR RUSAGE PID-RUSAGE 0= if
      RU-USER RU@ RU-SYSTEM RU@ + RU-CHILD-USER RU@ + RU-CHILD-SYSTEM RU@ + exit
   then
   FFI:ERRNO ESRCH = if 0 exit then
   E-PROC-OUTPUT throw ;

: UNITS>NS ( n -- n ) {: units:n :}
   TIMEBASE TIMEBASE-INFO 0<> if E-PROC-OUTPUT throw then
   units TIMEBASE LE:U32@ * TIMEBASE 4 + LE:U32@ / ;

\ Fields 14 to 17 of the line in STAT, with CUR past field 4, the parent.
: TAKE-TIMES ( -- n )
   9 0 ?do TAKE-INT drop loop
   TAKE-INT TAKE-INT + TAKE-INT + TAKE-INT + ;

\ The root's own line; 0 once it is reaped.
: ROOT-TICKS-LINUX ( n -- n )
   STAT-OF MATCH load
      loaded OF ENDOF
      gone OF 0 exit ENDOF
      rejected OF E-PROC-OUTPUT throw ENDOF
   ;MATCH
   TAKE-STATE drop
   TAKE-INT drop
   TAKE-TIMES ;

: ROOT-TIMES ( n -- n )
   HB-TARGET-MACOS? if UNITS-MACOS else ROOT-TICKS-LINUX then ;

: TIMES>NS ( n -- n )
   HB-TARGET-MACOS? if UNITS>NS else TIME:NS-PER-S USER-HZ / * then ;

: TIMES+ ( n n -- ) {: t:n root:n :}
   root TIMES @ t + root TIMES ! ;

: JOIN-TO ( n n -- ) {: pid:n root:n :}
   MEMBER-N @ 1+ OWNERS-RESERVE
   root MEMBER-N @ OWNERS !
   pid JOIN ;

\ Members 0 to n-1 are the roots, each its own tree's.
: ROOTS-JOIN ( ^n n -- ) {: roots:^ n:n :}
   0 MEMBER-N !
   n TIMES-RESERVE
   n 0 ?do roots i cells + @ i JOIN-TO loop
   n 0 ?do i MEMBER ROOT-TIMES i TIMES ! loop ;

: LIST-PUT ( n -- ) {: pid:n :}
   LISTED-N @ 1+ PID-BYTES * LIST-RESERVE
   pid LISTED-N @ PID-BYTES * LIST LE:U32!
   LISTED-N @ 1+ LISTED-N ! ;

: LIST-VISIT-LINUX ( str -- )
   STR:>NUMBER? MATCH option
      none OF ENDOF
      some OF LIST-PUT ENDOF
   ;MATCH ;

\ A /proc that will not open or read is a process table that cannot be listed.
: PROC-THROW ( n -- ) {: code:n :}
   code 0= if exit then
   code FS-LIST:E-OPEN = code FS-LIST:E-READ = or if E-PROC-OUTPUT throw then
   code throw ;

: LIST-TAKE ( -- )
   HB-TARGET-MACOS? if LIST-ALL 0 LIST! LISTED-N ! exit then
   0 LISTED-N !
   [: s" /proc" [: LIST-VISIT-LINUX ;] FS-LIST:EACH ;] catch PROC-THROW ;

\ The member index of pid's parent, -1 for none or a pid not read. pid's record
\ stays read: on Linux STAT with CUR past the parent, on macOS SHORT.
: PARENT-AT ( n -- n ) {: pid:n :}
   HB-TARGET-MACOS? if
      pid BORN? 0= if -1 exit then
      SHORT SHORT-PPID + LE:U32@ MEMBER-AT exit
   then
   pid STAT-OF LOAD-LOADED LOAD-EQ 0= if -1 exit then
   TAKE-STATE drop
   TAKE-INT MEMBER-AT ;

\ TRUE when pid joined its parent's tree; on Linux its times come from the
\ same stat line.
: CPU-JOIN ( n -- bool ) {: pid:n :}
   pid PARENT-AT {: parent:n :}
   parent 0 < if false exit then
   parent OWNERS @ {: root:n :}
   pid root JOIN-TO
   HB-TARGET-MACOS? if pid UNITS-MACOS else TAKE-TIMES then root TIMES+
   true ;

\ join answers TRUE when the listed pid joined a tree, which strikes it.
: LISTED-JOIN ( n [ n -- bool ] -- ) {: at:n join :}
   at PID-BYTES * {: off:n :}
   off LIST LE:U32@ {: pid:n :}
   pid 0= if exit then
   pid MEMBER? if 0 off LIST LE:U32! exit then
   pid join execute if 0 off LIST LE:U32! then ;

\ One pass over the listing; TRUE when it added nobody.
: TREE-PASS ( [ n -- bool ] -- bool ) {: join :}
   0 ADDED !
   LISTED-N @ 0 ?do i join LISTED-JOIN loop
   ADDED @ 0= ;

: CPU-HOST ( ^n ^n n -- ) {: roots:^ out:^ n:n :}
   roots n ROOTS-JOIN
   LIST-TAKE
   begin [: CPU-JOIN ;] TREE-PASS until
   n 0 ?do i TIMES @ TIMES>NS out i cells + ! loop ;

\ CPU-NS-EACH's reading, run with WALKING held.
: CPU-READ ( ^n ^n n -- )
   [: CPU-HOST ;] [: STORAGE-RELEASE ;] finally ;

: CPU-ONE ( n -- n )
   ONE-ROOT !
   ONE-ROOT ONE-NS 1 CPU-READ
   ONE-NS @ ;

: ROOTS-CHECK ( ^n n -- ) {: roots:^ n:n :}
   n 0 ?do
      roots i cells + @ 1 <= if E-PROC-OUTPUT throw then
   loop ;

11 constant PATH-FLAVOR             \ proc_pidinfo's PROC_PIDPATHINFO
1024 constant EXE-PATH-BYTES        \ PROC_PIDPATHINFO_SIZE

create EXE-PATH EXE-PATH-BYTES SCRATCH-ALLOT
SCRATCH-VARIABLE RUN-DEVICE
SCRATCH-VARIABLE RUN-INODE
SCRATCH-VARIABLE RUN-N

\ An executable the caller may not stat (on Linux, another user's) is skipped.
: EXE-MATCH ( str -- )
   FS:TRY-PATH-IDENTITY 0= if 2drop exit then
   RUN-INODE @ = swap RUN-DEVICE @ = and if 1 RUN-N +! then ;

\ The NUL-terminated path, empty for a pid that ended (errno ESRCH, cleared
\ first) or that names no executable.
: EXE-PATH-MACOS ( n -- str ) {: pid:n :}
   0 EXE-PATH c!
   FFI:ERRNO-CLEAR
   pid PATH-FLAVOR 0 EXE-PATH EXE-PATH-BYTES PID-INFO drop
   FFI:ERRNO ESRCH = if EXE-PATH 0 exit then
   FFI:ERRNO 0<> if E-PROC-OUTPUT throw then
   EXE-PATH dup ZLEN ;

: RUNS-MACOS ( -- )
   LIST-ALL 0 LIST! 0 ?do
      i LISTED@ EXE-PATH-MACOS {: path:^ pathu:n :}
      pathu 0 > if path pathu EXE-MATCH then
   loop ;

: EXE-PATH-LINUX ( str -- str ) {: name:^ nameu:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   name nameu TASK-DIR+
   s" /exe" TASK-DIR+
   TASK-DIR TASK-DIR-U BUF-LEN@ ;

: EXE-VISIT-LINUX ( str -- ) {: name:^ nameu:n :}
   name nameu STR:>NUMBER? MATCH option
      none OF ENDOF
      some OF drop name nameu EXE-PATH-LINUX EXE-MATCH ENDOF
   ;MATCH ;

: RUNS-LINUX ( -- )
   [: s" /proc" [: EXE-VISIT-LINUX ;] FS-LIST:EACH ;] catch PROC-THROW ;

: RUNS-SCAN ( n n -- bool )
   RUN-INODE ! RUN-DEVICE !
   0 RUN-N !
   HB-TARGET-MACOS? if RUNS-MACOS else RUNS-LINUX then
   RUN-N @ 0 > ;

\ RUNS?'s scan, run with WALKING held.
: RUNS-READ ( n n -- bool )
   [: RUNS-SCAN ;] [: STORAGE-RELEASE ;] finally ;

SCRATCH-VARIABLE LIVE-GROUP
SCRATCH-VARIABLE LIVE-N

\ Only a zombie is not live: a pid with no record even with ZOMBIE-TOO may be
\ unborn, and a later scan no longer lists one reaped since.
: LIVE-MACOS ( -- )
   LIST-GROUP LIVE-GROUP @ LIST! 0 ?do
      i LISTED@ dup SHORT? if drop 1 LIVE-N +! else BORN? 0= if 1 LIVE-N +! then then
   loop ;

\ Called straight after the failed load, while FS:ERRNO is still its failure's.
: UNREAD ( load -- )
   LOAD-GONE LOAD-EQ if exit then
   FS:ERRNO FS:EACCES = FS:ERRNO FS:EPERM = or if exit then
   E-PROC-OUTPUT throw ;

: STAT-READ? ( ^u8 -- bool )
   LOAD-STAT {: got:load :}
   got LOAD-LOADED LOAD-EQ if true exit then
   got UNREAD false ;

\ STAT's line read past state c: a thread neither exited nor exiting.
: ALIVE? ( n -- bool ) {: c:n :}
   c [char] Z = c [char] X = or if false exit then
   EXITING? 0= ;

: THREAD-LIVE ( str -- ) {: tid:^ tidu:n :}
   tid tidu s" /stat" THREAD-PATHZ STAT-READ? 0= if exit then
   TAKE-STATE ALIVE? if 1 LIVE-N +! then ;

: THREADS-EACH ( -- )
   TASK-DIR TASK-DIR-U BUF-LEN@ [: THREAD-LIVE ;] FS-LIST:EACH ;

\ A process whose task directory is gone has ended; a denial, which only a
\ credential change since its stat was read can bring, is not counted.
: THREADS-LIVE ( str -- ) {: name:^ nameu:n :}
   TASK-DIR-U BUF-RESET
   s" /proc/" TASK-DIR+
   name nameu TASK-DIR+
   s" /task" TASK-DIR+
   [: THREADS-EACH ;] catch {: code:n :}
   code 0= if exit then
   code FS-LIST:E-OPEN = code FS-LIST:E-READ = or if FAILURE UNREAD exit then
   code throw ;

\ CUR stays past the state.
: IN-GROUP? ( -- bool )
   CUR @ {: past:n :}
   TAKE-INT drop TAKE-INT LIVE-GROUP @ =
   past CUR ! ;

\ A stat denied (EACCES under hidepid) names no group, so its process is not
\ counted; a gone one has ended; any other failure is a table that cannot be read.
: LIVE-STAT ( str -- ) {: name:^ nameu:n :}
   name nameu STAT-PATHZ STAT-READ? 0= if exit then
   TAKE-STATE IN-GROUP? 0= if drop exit then
   ALIVE? if 1 LIVE-N +! exit then
   name nameu THREADS-LIVE ;

: LIVE-VISIT-LINUX ( str -- ) {: name:^ nameu:n :}
   name nameu STR:>NUMBER? MATCH option
      none OF ENDOF
      some OF drop name nameu LIVE-STAT ENDOF
   ;MATCH ;

: LIVE-LINUX ( -- )
   [: s" /proc" [: LIVE-VISIT-LINUX ;] FS-LIST:EACH ;] catch PROC-THROW ;

: LIVE-SCAN ( n -- bool )
   LIVE-GROUP !
   0 LIVE-N !
   HB-TARGET-MACOS? if LIVE-MACOS else LIVE-LINUX then
   LIVE-N @ 0 > ;

\ GROUP-LIVE?'s scan, run with WALKING held.
: LIVE-READ ( n -- bool )
   [: LIVE-SCAN ;] [: STORAGE-RELEASE ;] finally ;

\ A DESCRIBE line's fields. Linux gives proc(5)'s state letter, the main
\ thread's wchan (0 while it runs, - when it will not read) and the command
\ line, each byte below a space made one, or for a process with none (a
\ zombie, a kernel thread) its name in brackets. macOS gives p_stat as a
\ letter, SRUN as R or S by whether a thread can run, - for the wchan it does
\ not show, and the executable's path.

: IDS+ ( ^VEC:vector<u8> n n n -- ) {: line pid:n ppid:n state:n :}
   SB-RESET
   pid FMT:SB-U  s"  " SB-APPEND
   ppid FMT:SB-U  s"  " SB-APPEND
   state SB-APPEND-C  s"  " SB-APPEND
   SB$ line VEC:APPEND ;

: TEXT+ ( ^VEC:vector<u8> str -- ) {: line text:^ textu:n :}
   textu 0 ?do
      text i + c@
      dup STR:SPACE < if drop STR:SPACE >U8 then
      line VEC:PUSH c!
   loop ;

: WCHAN-FIELD+ ( ^VEC:vector<u8> n -- ) {: line pid:n :}
   pid WCHAN-PATHZ LOAD-STAT LOAD-LOADED LOAD-EQ if
      line STAT STAT-U @ TEXT+
   else
      s" -" line VEC:APPEND
   then
   s"  " line VEC:APPEND ;

\ STATUS's command line less the NUL that ends its last argument.
: ARGS$ ( -- str )
   0 STATUS STATUS-U @ {: buf:^ n:n :}
   buf n + 1- c@ 0= if buf n 1- else buf n then ;

: NAME+ ( ^VEC:vector<u8> n -- ) {: line pid:n :}
   pid s" /comm" PROC-FILEZ LOAD-STAT LOAD-LOADED LOAD-EQ 0= if exit then
   s" [" line VEC:APPEND
   line STAT STAT-U @ STR:RTRIM TEXT+
   s" ]" line VEC:APPEND ;

: COMMAND-LINUX+ ( ^VEC:vector<u8> n -- ) {: line pid:n :}
   pid s" /cmdline" PROC-FILEZ LOAD-STATUS LOAD-LOADED LOAD-EQ if
      line ARGS$ TEXT+
   else
      line pid NAME+
   then ;

\ None for a member gone since it joined.
: LINE-LINUX ( ^VEC:vector<u8> n -- ) {: line pid:n :}
   pid STAT-OF MATCH load
      loaded OF ENDOF
      gone OF exit ENDOF
      rejected OF E-PROC-OUTPUT throw ENDOF
   ;MATCH
   TAKE-STATE TAKE-INT {: state:n ppid:n :}
   line pid ppid state IDS+
   line pid WCHAN-FIELD+
   line pid COMMAND-LINUX+
   $0A line VEC:PUSH c! ;

\ p_stat, sys/proc.h: SIDL 1, SRUN 2, SSTOP 4, SZOMB 5. XNU keeps every live
\ process that is not stopped SRUN, asleep or not (it never sets SSLEEP, 3),
\ so SRUN reads R while a thread of it can run (RUNNING) and S while none can.
: STATE-MACOS ( n n -- n ) {: pid:n stat:n :}
   stat 2 = if
      pid RUNNING 0 > if [char] R else [char] S then exit
   then
   stat 1 < stat 5 > or if [char] ? exit then
   s" IRSTZ" drop stat 1- + c@ ;

: LINE-MACOS ( ^VEC:vector<u8> n -- ) {: line pid:n :}
   pid BORN? 0= if exit then
   SHORT SHORT-PPID + LE:U32@ {: ppid:n :}
   pid SHORT SHORT-STATUS + LE:U32@ STATE-MACOS {: state:n :}
   line pid ppid state IDS+
   s" - " line VEC:APPEND
   line pid EXE-PATH-MACOS TEXT+
   $0A line VEC:PUSH c! ;

\ pid's parent and group, and TRUE; FALSE for a pid not read: on Linux a stat
\ gone or rejected, on macOS a pid not born or reaped.
: PARENT-GROUP? ( n -- n n bool ) {: pid:n :}
   HB-TARGET-MACOS? if
      pid BORN? 0= if 0 0 false exit then
      SHORT-IDS true exit
   then
   pid STAT-OF LOAD-LOADED LOAD-EQ 0= if 0 0 false exit then
   STAT-IDS true ;

\ TRUE when pid joined THE TREE by its rule.
: TREE-JOIN ( n -- bool ) {: pid:n :}
   pid PARENT-GROUP? {: ppid:n pgid:n read:bool :}
   read 0= if false exit then
   pid ppid pgid BELONGS? 0= if false exit then
   pid JOIN
   true ;

\ The walk's own state, as KILL-TREE's: the caller, and no peer group.
: DESCRIBE-HOST ( n ^VEC:vector<u8> -- ) {: root:n line :}
   getpid SELF !
   0 GROUP !
   0 MEMBER-N !
   root JOIN
   LIST-TAKE
   begin [: TREE-JOIN ;] TREE-PASS until
   MEMBER-N @ 0 ?do
      line i MEMBER HB-TARGET-MACOS? if LINE-MACOS else LINE-LINUX then
   loop ;

\ DESCRIBE's reading, run with WALKING held.
: DESCRIBE-READ ( n ^VEC:vector<u8> -- )
   [: DESCRIBE-HOST ;] [: STORAGE-RELEASE ;] finally ;

public

\ SIGKILL pid and every process descended from it. A spawned child leads a
\ process group of its own, so a kill of pid's group misses what it spawned. A
\ pid at or below 1 names init or a group rather than a process, and the caller
\ cannot be its own tree.
\ Whatever the walk throws - a process table it could not read, a member it may
\ not signal, memory the host would not map - every member found by then is
\ still killed, so none is left stopped. A SIGKILL of the caller runs no
\ finally: what the walk had stopped is left stopped.
\ A walk that has not settled once its steps have taken SETTLE-MS (a member
\ held asleep that long, say) is cut off: it kills the members as they stand,
\ writes one line on fd 2 and returns normally, and a child a member makes
\ after the last listing survives.
\ It returns once every member it killed has ended, however long that takes
\ (the header's ENDED-WAIT), unless a read of a member throws, every member
\ killed by then. The caller still reaps pid.
: KILL-TREE ( pid -- ) {: pid:pid :}
   pid PID>N 1 <= if E-PROC-OUTPUT throw then
   [type] wait [: [: pid swap WALK ;] KILL-WAIT ;] MEM:WITH-RECORD ;

\ SIGKILL every process in the group the caller leads but the caller and its
\ children, each with its tree, and return once they have ended as KILL-TREE
\ does; a caller leading no group throws E-PROC-OUTPUT.
: KILL-PEERS ( -- )
   [type] wait [: [: PEERS ;] KILL-WAIT ;] MEM:WITH-RECORD ;

\ TRUE when pid runs a handler for signal sig; FALSE when the default action
\ or SIG_IGN takes it, or when nobody has pid.
: CATCHES? ( pid n -- bool ) {: pid:pid sig:n :}
   WALK-GET
   pid PID>N sig [: CATCHES-HOST? ;] [: STORAGE-RELEASE WALK-RELEASE ;] finally ;

\ The CPU time, in nanoseconds, pid and every live process descended from it
\ have run, user and system, with what each of them reaped; 0 once pid is
\ reaped. Nothing is stopped. A rejection throws, as in a walk; an absence is
\ none.
: CPU-NS ( pid -- n ) {: pid:pid :}
   pid PID>N 1 <= if E-PROC-OUTPUT throw then
   WALK-GET
   pid PID>N [: CPU-ONE ;] [: WALK-RELEASE ;] finally ;

\ CPU-NS of each of n roots (first array) into the second, from one listing; a
\ root inside another root's tree counts toward its own reading alone.
: CPU-NS-EACH ( ^n ^n n -- ) {: roots:^ out:^ n:n :}
   roots n ROOTS-CHECK
   WALK-GET
   roots out n [: CPU-READ ;] [: WALK-RELEASE ;] finally ;

\ Writes to fd one line for pid and one for each other process of the tree
\ KILL-TREE of pid would end, by the rule its walk joins by (the header's THE
\ TREE), a zombie included, pid's first: its pid, parent, state, wchan and
\ command, a space apart. Nothing is stopped: a reading is a moment of a
\ running tree, and a member gone before its line is read has none. A pid
\ KILL-TREE rejects (at or below 1, or the caller's own), a member's record
\ it may not read or a process table it cannot list throws E-PROC-OUTPUT, a
\ failed write E-FS-IO.
: DESCRIBE ( pid fd -- ) {: pid:pid fd:fd :}
   pid PID>N 1 <= if E-PROC-OUTPUT throw then
   pid PID>N getpid = if E-PROC-OUTPUT throw then
   HEAP:ALLOCATOR VEC:NEW-BYTES {: line :}
   [: WALK-GET
      pid PID>N line [: DESCRIBE-READ ;] [: WALK-RELEASE ;] finally
      fd line VEC:BYTES FD:WRITE-FULL ;]
   [: line VEC:DELETE ;] finally ;

\ TRUE when a process the caller may inspect, itself included, runs the path's
\ file (device and inode). E-FS-STAT: no stat; E-PROC-OUTPUT: no process list.
: RUNS? ( str -- bool )
   FS:PATH-IDENTITY {: device:n inode:n :}
   WALK-GET
   device inode [: RUNS-READ ;] [: WALK-RELEASE ;] finally ;

\ TRUE while a process of group n that the caller may read is neither a zombie
\ nor exiting. E-PROC-OUTPUT: n at or below 0, or no process list.
: GROUP-LIVE? ( n -- bool ) {: g:n :}
   g 0 <= if E-PROC-OUTPUT throw then
   WALK-GET
   g [: LIVE-READ ;] [: WALK-RELEASE ;] finally ;

\ Frees the walk a forked child inherits held (no walk forks), or its first walk
\ waits for ever; it runs in the child alone.
: CHILD-RESET ( -- )
   WALK-RELEASE ;

;package
