\ process.f - spawn, capture, poll and reap child processes.
\ The path buffer, pollfd table, probe byte and capture record are TASK:+USER
\ storage per task, so any number of tasks run children at once; the STOP vector is
\ a process-wide policy. Spawn requests
\ are src/lib/spawn.f's, tree kills OS-PROCESS's; process-argv.f,
\ process-env.f and process-cwd.f add spawn shapes.
\
\ SPAWN. A spawned child is in its request's group, by default one of its own,
\ or in its DETACHED session before it execs: a setpgid by the parent would race
\ the exec. On Linux the parent answers only once the child has exec'd, with
\ its pid, or has failed before its exec, with -errno: CLONE_VFORK holds it
\ until then (src/habu/habu1.f's note "spawn-fds on Linux"). The child's fds 0, 1 and 2 are the fds a
\ PROC-RAW word names; a negative one inherits the parent's fd of that number
\ while it is open, close-on-exec or not, and the child gets no other descriptor.
\ A forked child (src/lib/process-fork.f) copies every
\ descriptor and keeps across exec those not marked close-on-exec: mark
\ parent-only pipe and pty ends close-on-exec, or that child holds a writer and
\ the parent never sees EOF. src/lib/fd-lock.f orders the mark against forks.
\
\ CAPTURE. A pipe, the null device or fcntl rejected before the child exists
\ throws E-PROC-SPAWN, its errno in ERRNO; a read or poll that fails once it
\ runs, E-PROC-OUTPUT.
\ A child that closes its input, or ends, before taking all of a stdin capture
\ is no error: the capture stops writing, reads what the child wrote and
\ answers the exit status, since whether the child read the bytes the pipe
\ took cannot be seen.
\ A capture ends on its child's exit, not on end of file, and runs one machine
\ (spec/Capture.tla). RUNNING: each poll covers both pipes, stdin, the stop and
\ cancel descriptors and the child's exit watch (OS-PROCESS:WATCH); it drains a
\ ready pipe, writes stdin and, with both pipes at end of file, waits for the
\ exit alone. A poll waits no longer than the next WITH-TICK tick, which runs
\ when due. The deadline, the ms a capture's begin word takes, starts when
\ CAPTURE-ADOPT-SPAWN has the child running: the wait for FD-LOCK, the pipes
\ and the spawn are not the child's time. At it a child that has exited is
\ drained; for any other the WITH-DEADLINE-LOOK look runs, then the tree is
\ ended and the child reaped. DRAINING: once the child has exited, all it
\ wrote is in the pipes, so each open pipe's queued count is taken once and
\ exactly that many bytes are read, a byte past a span among them throwing its
\ overflow code (a head's dropped, a sink's handed over). A pipe a poll before
\ the counts finds hung up has no writer left; any other has a holder, and the
\ tree is killed after the counts. What a holder writes after the counts is
\ lost, and a holder outside the child's tree lives on. stdin not yet written
\ is dropped.
\ ENDED: the child is reaped and every descriptor, the watch's too, closed.
\
\ RUN. Runs a spawn.f request with stdin, stdout and stderr each chosen
\ (stdio) and waits for it with no deadline, on this file's per-task capture
\ record; STOP-FD is heard as in every capture. RUN-BOUNDED's ms is the
\ capture's deadline, at which its ending is timeout. inherit keeps the slot as the
\ request has it: by default the parent's fd of that number, closed in the
\ child while the parent's is closed. null is the null device, read-only as
\ stdin and write-only as an output. pipe as stdin has RUN write the span's
\ bytes and close the pipe; as an output RUN captures the stream into the
\ span, whose length bounds it. head is an output only: RUN keeps the stream's
\ first bytes, as many as the span holds, reads the rest to its end and drops
\ it, so the child runs on and its own status is answered; the stream's cell,
\ OUT-LEN or ERR-LEN, counts every byte read. sink is an output only: RUN
\ hands take each piece it reads, in order and never an empty one, and keeps
\ none; a piece is take's until it returns, and the stream's cell counts every
\ byte, those of the piece in hand included. A throw from take, or a halt
\ observed in it, ends the run as a throw from STOP does (tree killed,
\ descriptors closed, child reaped) and leaves RUN with its code and text. take
\ runs inside the capture, on its task: the deadline is next looked at once it
\ returns, and a capture it starts on this task overwrites the running one's
\ record. A rejection before the child exists, head or sink as stdin among them
\ (EINVAL), throws E-PROC-SPAWN, its errno in ERRNO. Once the child runs,
\ E-PROC-OUTPUT, E-PROC-WAIT, or, for a pipe's byte past its span,
\ E-PROC-STDOUT-CAPACITY or E-PROC-STDERR-CAPACITY is thrown after its tree is
\ ended and it is reaped.

require src/lib/os-process.f
require src/lib/engine-id.f
require src/core/exit-status.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/time.f
s" src/lib/error.f" required
s" src/lib/memory.f" required
s" src/lib/adt/result.f" required            \ result<n,n> for RUN-IO-RC
s" src/lib/adt/option.f" required            \ option<[ -- ]>, the capture's tick
s" src/lib/task.f" required                  \ TASK:+USERS carries the per-task buffers
s" src/lib/fd-lock.f" required               \ FD-LOCK:WITH orders descriptor creation against forks
s" src/lib/fd.f" required                    \ FD:PIPE, the capture pipes
s" src/lib/os-file.f" required               \ OS-FILE:POLL and the descriptor marks
s" src/lib/fs.f" required                    \ FS:O-RDONLY and O-WRONLY
s" src/lib/span.f" required
s" src/lib/ffi-abi.f" required
s" src/lib/spawn.f" required                 \ PROCESS:request and PROCESS:SPAWN, the spawn every PROC-RAW word makes
s" src/lib/time.f" required

\ pcap - a bounded capture's two output lengths: captured on a clean exit, failed
\ on a nonzero completion with its code (a nonzero exit code or 128+signal, never
\ an errno: spawn and wait failures throw E-PROC-SPAWN and E-PROC-WAIT). The
\ lengths are valid on both arms; callers replay the output either way.
package PCAP
public
STRUCTURE captured
  FIELD out len
  FIELD err len
;STRUCTURE
STRUCTURE failed
  FIELD out len
  FIELD err len
  FIELD code rc
;STRUCTURE
private
;package

package PROCESS
public
EXPORT ENGINE-ID:OWN-PATH

\ status - how an ended child ended: what a wait with no deadline answers.
ENUM status
  VARIANT exited FIELD code n ;VARIANT
  VARIANT signaled FIELD signal n ;VARIANT
;ENUM

\ ending - how the child's run ended, or that it had not by the deadline. After
\ a timeout a capture has ended its child's tree and reaped the child.
ENUM ending
  VARIANT exited FIELD code n ;VARIANT
  VARIANT signaled FIELD signal n ;VARIANT
  VARIANT timeout ;VARIANT
;ENUM

\ stdio - what RUN gives a child's fd 0, 1 or 2; this file's header says
\ what each means.
ENUM stdio
  VARIANT inherit ;VARIANT
  VARIANT null ;VARIANT
  VARIANT pipe FIELD bytes SPAN:span<u8> ;VARIANT
  VARIANT head FIELD bytes SPAN:span<u8> ;VARIANT
  VARIANT sink FIELD take [ &str -- ] ;VARIANT
;ENUM

PATH-CAP 1 + constant PATHZ-CAP          \ a path of PATH-CAP bytes and its NUL
3 constant ESRCH#                        \ process unavailable (Linux/macOS)
9 constant SIGKILL
private
$7F constant WAIT-TERM-MASK
1 constant EPERM#                        \ the process exists; signalling it is denied
\ A Windows exit code is 32 bits. A POSIX wait status for an exited child holds
\ its code in bits 8 to 15 and nothing above (Linux sets higher bits only for a
\ traced child's ptrace-event stop), so the wider mask reads the same code.
$FFFFFFFF constant WAIT-EXIT-MASK
public
4096 constant STDIN-CHUNK-CAP

-1 constant NO-FD                        \ a closed / never-opened descriptor cell
-1 constant NO-PID                       \ no child

private
\ These buffers are per task: a poll table shared by two tasks hands each the
\ other's descriptors. A fresh task's buffers read 0: every entry point resets
\ them through CAPTURE-RESET before any word reads a descriptor, and every pid
\ guard is `0 >`, treating 0 like NO-PID. KILL-CAPTURE also runs outside a
\ capture (tools/check-core.f answering a stop), where they can read 0, and
\ kill(0) or wait4(0) would reach the caller's whole process group.
6 constant PFD-SLOTS                     \ stdout, stderr, stdin, stop, per-call cancellation, exit watch

PATHZ-CAP TASK:+USERS PATHZ-BYTES u8
PFD-SLOTS TASK:+USERS PFD-TABLE FD:pollfd
1 TASK:+USERS PROBE-BYTE u8
OS-PROCESS:USAGE-CAP TASK:+USERS USAGE-BYTES u8

STRUCTURE capture DERIVE addr
  FIELD pid n
  FIELD rc n
  FIELD out-r n
  FIELD out-w n
  FIELD err-r n
  FIELD err-w n
  FIELD in-r n
  FIELD in-w n
  FIELD out-len n
  FIELD err-len n
  FIELD in-off n
  FIELD run-ms n
  FIELD deadline n
  FIELD rd n
  FIELD status n
  FIELD timed-out n
  FIELD cancel-fd n
  FIELD watch n
  FIELD cpu n
  FIELD peak n
;STRUCTURE

TASK:+USER CAPTURE capture

: PATHZ-BUF ( -- ^u8 ) 0 PATHZ-BYTES ;
: PFD ( -- ^FD:pollfd ) 0 PFD-TABLE ;
: PROBE ( -- ^u8 ) 0 PROBE-BYTE ;
: USAGE ( -- ^u8 ) 0 USAGE-BYTES ;

public
\ The record's cells are `^n`: the fd, pid, rc, len and off roles are converted
\ where a value enters a word that names the role.
: PID ( -- ^n ) CAPTURE CAPTURE-PID ;
: RC ( -- ^n ) CAPTURE CAPTURE-RC ;
: OUT-R ( -- ^n ) CAPTURE CAPTURE-OUT-R ;
: OUT-W ( -- ^n ) CAPTURE CAPTURE-OUT-W ;
: ERR-R ( -- ^n ) CAPTURE CAPTURE-ERR-R ;
: ERR-W ( -- ^n ) CAPTURE CAPTURE-ERR-W ;
: IN-R ( -- ^n ) CAPTURE CAPTURE-IN-R ;
: IN-W ( -- ^n ) CAPTURE CAPTURE-IN-W ;
: OUT-LEN ( -- ^n ) CAPTURE CAPTURE-OUT-LEN ;
: ERR-LEN ( -- ^n ) CAPTURE CAPTURE-ERR-LEN ;
: IN-OFF ( -- ^n ) CAPTURE CAPTURE-IN-OFF ;
\ The reaped child's CPU time, user plus system, in ns, over it and the
\ descendants it waited for, and the largest peak resident memory in bytes of
\ any one of them as OS-PROCESS:USAGE-PEAK reads it (on Windows, each the
\ child's alone); 0 until a capture reaps its child.
: CPU ( -- ^n ) CAPTURE CAPTURE-CPU ;
: PEAK ( -- ^n ) CAPTURE CAPTURE-PEAK ;
private
\ The ms the deadline allows from the child's start, and that deadline.
: RUN-MS ( -- ^n ) CAPTURE CAPTURE-RUN-MS ;
: DEADLINE ( -- ^n ) CAPTURE CAPTURE-DEADLINE ;
: RD ( -- ^n ) CAPTURE CAPTURE-RD ;
: STATUS ( -- ^n ) CAPTURE CAPTURE-STATUS ;
: TIMED-OUT ( -- ^n ) CAPTURE CAPTURE-TIMED-OUT ;
\ OS-PROCESS:WATCH's descriptor for the capture child.
: WATCH ( -- ^n ) CAPTURE CAPTURE-WATCH ;
public
\ Borrowed, never read, duplicated or closed. CMD installs it after BEGIN.
: CANCEL-FD ( -- ^n ) CAPTURE CAPTURE-CANCEL-FD ;
;package

\ The spawn of each shape: a HERMETIC request, so the child's environment is
\ only the entries it is given; answers the pid.
package PROC-RAW
private

CAST: >STRINGS ( n -- ^^u8 )

: STRINGS ( ^a -- ^^u8 ) PTR>N >STRINGS ;

: FD ( PROCESS:request n fd -- PROCESS:request ) {: child parent :}
   parent FD>N 0 >= if child >FD parent PROCESS:FD then ;

: STDIO ( PROCESS:request fd fd fd -- PROCESS:request ) {: infd outfd errfd :}
   0 infd FD
   1 outfd FD
   2 errfd FD ;

: LAUNCH ( PROCESS:request fd fd fd -- pid )
   STDIO PROCESS:SPAWN ;

public

: SPAWN ( ^u8 fd fd fd -- pid )
   {: pathz:^ infd outfd errfd :}
   pathz dup ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   infd outfd errfd LAUNCH ;

;package

package PROCESS

public
: KILL-RAW ( pid n -- rc ) {: pid sig :}
   pid PID>N sig OS-PROCESS:KILL >RC ;

\ True while pid names a process, whether or not the caller may signal it;
\ false once it is gone or for a pid below 1. Any other failure throws.
: ALIVE? ( pid -- bool ) {: p:pid :}
   p PID>N 0 <= if false exit then
   p PID>N OS-PROCESS:ALIVE? {: r:n :}
   r 0= if true exit then
   r ESRCH# negate = if false exit then
   r EPERM# negate = if true exit then
   E-PROC-OUTPUT throw ;

: ZCOPY ( str ^u8 len -- ^u8 ) {: s:str dst:^ cap :}
   s STR:LEN cap LEN>N >= if E-PROC-OUTPUT throw then
   s dst cap LEN>N SPAN:MAKE FFI:CSTR ;

: PATHZ ( str -- ^u8 )
   PATHZ-BUF PATHZ-CAP >LEN ZCOPY ;

private
\ The kernel's wait status.
: WAIT-RAW ( pid -- n )
   PID>N OS-PROCESS:WAIT-STATUS {: raw:n :}
   raw 0 < if E-PROC-WAIT throw then
   raw ;

: >STATUS ( n -- status ) {: raw:n :}
   raw WAIT-TERM-MASK and {: term:n :}
   term 0= if
      raw 8 rshift WAIT-EXIT-MASK and PROCESS-STATUS:EXITED
      exit
   then
   term PROCESS-STATUS:SIGNALED ;

public
: STATUS>ENDING ( status -- ending )
   MATCH status
     exited OF PROCESS-ENDING:EXITED ENDOF
     signaled OF PROCESS-ENDING:SIGNALED ENDOF
   ;MATCH ;

\ A timeout throws E-PROC-TIMEOUT rather than reading as an rc, so an assertion
\ on it fails as a deadline.
: ENDING>RC ( ending -- rc )
   MATCH ending
     exited OF >RC ENDOF
     signaled OF 128 + >RC ENDOF
     timeout OF E-PROC-TIMEOUT throw ENDOF
   ;MATCH ;

: STATUS>RC ( status -- rc )
   STATUS>ENDING ENDING>RC ;

\ A throw code does not cross a process boundary: the uncaught-throw exit turns
\ a negative code into EXIT-STATUS:UNCAUGHT, or SYSTEM for a failed map. A tool
\ whose work can end on a deadline exits EXIT-STATUS:TIMEOUT for E-PROC-TIMEOUT,
\ and the process that runs it throws E-PROC-TIMEOUT again on that status, so
\ the verdict reaches the top of a chain of tools.
: EXIT-RC ( n n -- n ) {: code:n fail:n :}
   code 0= if 0 exit then
   code E-PROC-TIMEOUT = if EXIT-STATUS:TIMEOUT exit then
   fail ;

\ ENDING>RC with a timeout read as EXIT-STATUS:TIMEOUT instead of thrown: a
\ caller that throws E-PROC-TIMEOUT again on that rc reports this deadline and
\ one that expired inside the child alike.
: ENDING>DEADLINE-RC ( ending -- rc )
   MATCH ending
     exited OF >RC ENDOF
     signaled OF 128 + >RC ENDOF
     timeout OF EXIT-STATUS:TIMEOUT >RC ENDOF
   ;MATCH ;

\ Waits for the child to end, with no deadline; a failed wait throws
\ E-PROC-WAIT.
: WAIT ( pid -- status ) WAIT-RAW >STATUS ;

\ ok is a clean exit, err the nonzero rc (an exit code, or 128 + signal).
: RC>RESULT ( rc -- result<n,n> )
   RC>N {: rc:n :}
   rc 0 = if rc RESULT:OK else rc RESULT:ERR then ;

: SPAWN-IO ( str fd fd fd -- pid ) {: s:str infd outfd errfd :}
   s PATHZ infd outfd errfd PROC-RAW:SPAWN ;

: RUN-IO-RC ( str fd fd fd -- result<n,n> )
   SPAWN-IO WAIT STATUS>RC RC>RESULT ;

: RUN-RC ( str -- result<n,n> )
   -1 >FD -1 >FD -1 >FD RUN-IO-RC ;

private
\ A slot runs from 0 to PFD-SLOTS - 1; nothing checks it.
: PFD-SLOT ( idx -- ^FD:pollfd ) IDX>N PFD-TABLE ;

public
: PFD-AT! ( fd n idx -- ) {: fd events idx :}
   fd events FD:>POLLFD idx PFD-SLOT ! ;

: PFD! ( fd n -- ) {: fd events :}
   fd events 0 >IDX PFD-AT! ;

: PFD-REVENTS ( idx -- n )
   PFD-SLOT @ FD:REVENTS ;

private
\ This file's one call of OS-FILE:POLL: slots 0..n-1.
: PFD-POLL ( n n -- n )
   {: nfds:n ms:n :}
   PFD BYTE-VIEW nfds ms OS-FILE:POLL ;

public
\ SA_RESTART never restarts poll(2): a signal before any event gives -EINTR and
\ the poll runs again for what is left, so no signal storm outlasts the deadline.
: POLL-RESTART ( n n -- n ) {: nfds deadline :}
   begin
      nfds deadline TIME:LEFT MS>N PFD-POLL {: rc :}
      rc FD:EINTR# negate <> if rc exit then
      deadline mono-ns <= if 0 exit then
   again ;

\ Polls slots 0..n-1 as they stand, armed or not (NO-FD leaves one out), for an event
\ PFD-REVENTS reads; n runs from 1 to PFD-SLOTS and nothing checks it.
\ E-PROC-OUTPUT; E-PROC-TIMEOUT.
: POLL ( n ms -- count ) {: nfds ms :}
   ms TIME:DEADLINE {: deadline :}
   nfds deadline POLL-RESTART {: rc :}
   rc 0 < if E-PROC-OUTPUT throw then
   rc 0= if E-PROC-TIMEOUT throw then
   rc >COUNT ;

\ A signal is reported as -EINTR: this word owns no deadline to restart against.
: POLL-IN ( fd ms -- count ) {: fd ms :}
   fd FD:POLLIN PFD!
   1 ms MS>N PFD-POLL >COUNT ;

: POLL-IN-OR-TIMEOUT ( fd ms -- count ) {: fd ms :}
   fd FD:POLLIN PFD!  1 ms POLL ;

private
\ wait4's pid_t bound, the same on Linux and macOS.
$7FFFFFFF constant PID-MAX    \ the largest signed 32-bit pid_t

TASK:+USER BOUNDED-STATUS n

public
\ A zero return leaves the cleared cell unread; a stop (status low bits $7F,
\ which only a traced child reports without WUNTRACED) ends nothing. EINTR
\ collects nothing; any other failure, ECHILD included, is E-PROC-WAIT. wait4
\ writes a C int, so the whole cell is cleared first.
: WAIT-PROBE ( pid -- bool )
   {: pid:pid :}
   0 BOUNDED-STATUS !
   pid PID>N BOUNDED-STATUS BYTE-VIEW USAGE OS-PROCESS:TRY-STATUS {: got:n :}
   got pid PID>N = if
      BOUNDED-STATUS @ WAIT-TERM-MASK and WAIT-TERM-MASK <> exit
   then
   got 0= if 0 0= 0= exit then
   got negate FD:EINTR# <> if E-PROC-WAIT throw then
   0 0= 0= ;

\ pid must be a pid_t above zero (wait4's C int would narrow a wider one). A
\ window of 0 reaps a child that has ended, else answers a timeout; a negative
\ one waits without end. A timeout leaves the child for the caller.
: WAIT-BOUNDED ( pid ms -- ending )
   {: pid:pid timeout:ms :}
   pid PID>N 0 <= if E-PROC-WAIT throw then
   pid PID>N PID-MAX > if E-PROC-WAIT throw then
   timeout TIME:DEADLINE {: deadline:n :}
   begin pid WAIT-PROBE 0= while
      deadline TIME:LEFT MS>N 0= if PROCESS-ENDING:TIMEOUT exit then
      1 >MS TASK:SLEEP
   repeat
   BOUNDED-STATUS @ >STATUS STATUS>ENDING ;

: CAPTURE-RESET ( -- )
   NO-PID PID !
   -1 RC !
   NO-FD OUT-R !
   NO-FD OUT-W !
   NO-FD ERR-R !
   NO-FD ERR-W !
   NO-FD IN-R !
   NO-FD IN-W !
   NO-FD CANCEL-FD !
   NO-FD WATCH !
   0 OUT-LEN !
   0 ERR-LEN !
   0 IN-OFF !
   0 STATUS !
   0 TIMED-OUT !
   0 CPU !
   0 PEAK !
   TIME:FOREVER MS>N RUN-MS !
   TIME:FOREVER TIME:DEADLINE DEADLINE ! ;

: CLOSE-CELL ( ^n -- ) {: p:^ :}
   p @ dup 0 >= if
      OS-FILE:CLOSE
      NO-FD p !
   else
      drop
   then ;

: CLOSE-CAPTURE-FDS ( -- )
   OUT-R CLOSE-CELL
   OUT-W CLOSE-CELL
   ERR-R CLOSE-CELL
   ERR-W CLOSE-CELL ;

: CLOSE-STDIN-FDS ( -- )
   IN-R CLOSE-CELL
   IN-W CLOSE-CELL ;

: CLOSE-ALL-CAPTURE-FDS ( -- )
   CLOSE-STDIN-FDS
   CLOSE-CAPTURE-FDS
   WATCH CLOSE-CELL ;

private
\ Keeps the reaped capture child's usage and rc and forgets its pid. Its
\ callers clear STATUS before the reap: wait4 writes four bytes of it.
: CAPTURE-REAPED ( -- )
   USAGE OS-PROCESS:USAGE-CPU CPU !
   USAGE OS-PROCESS:USAGE-PEAK PEAK !
   STATUS @ >STATUS STATUS>RC RC>N RC !
   NO-PID PID ! ;

public
: REAP-CAPTURE ( -- )
   PID @ 0 > if
      0 STATUS !
      PID @ STATUS BYTE-VIEW USAGE OS-PROCESS:REAP-STATUS
      0 < if E-PROC-WAIT throw then
      CAPTURE-REAPED
   then ;

\ A throw while a child is ended must neither replace its caller's reason nor
\ vanish: CODE-REPORT names it on stderr from constant text, sharing no storage.

private
: DIAG ( str -- )
   {: s:str :}
   2 s write drop ;

\ v is at most 0, so MIN-N has a magnitude too: / and mod truncate toward zero.
: DIAG-DIGITS ( n -- )
   {: v:n :}
   v -10 <= if v 10 / RECURSE then
   s" 0123456789" STR:DATA v 10 mod negate + 1 >str DIAG ;

: CODE-REPORT ( str n -- )
   {: what:str code:n :}
   code 0= if exit then
   what DIAG
   code 0 < if s" -" DIAG code else code negate then DIAG-DIGITS
   s\" \n" DIAG ;

: WALK-REPORT ( n -- )
   {: code:n :}
   s" process: process tree of a killed child not ended, code "
   code CODE-REPORT ;

public
\ Never throws. A kill that fails has still ended the child, so the caller
\ reaps it all the same.
\ A kill that succeeds returns once what it killed has ended (PROC-TREE:KILL-TREE).
: KILL-TREE ( pid -- )
   PID>N OS-PROCESS:KILL-TREE WALK-REPORT ;

private
\ SIGNAL:SIGTERM's number: src/lib/signal.f requires this file.
15 constant SIGTERM
\ How long END-TREE waits on a child that catches SIGTERM.
10000 constant END-GRACE-MS

: CATCHES-TERM? ( pid -- bool ) {: pid:pid :}
   [: pid PID>N SIGTERM OS-PROCESS:CATCHES? ;] catch {: v code:n :}
   code 0= if v exit then
   s" process: signals of a killed child not read, throw " code CODE-REPORT
   false ;

\ Until the asked child exits or END-GRACE-MS passes; OS-PROCESS:WATCH's negative
\ errno (on macOS, a child already gone) or a failed poll ends the wait.
: AWAIT-END ( pid -- ) {: pid:pid :}
   END-GRACE-MS >MS TIME:DEADLINE {: deadline:n :}
   pid PID>N OS-PROCESS:WATCH {: w:n :}
   w 0 < if exit then
   w >FD FD:POLLIN PFD!
   1 deadline POLL-RESTART drop
   w OS-FILE:CLOSE ;

public
\ Kills the child's tree and never throws: a child that catches SIGTERM gets it
\ first and up to END-GRACE-MS to end. The caller reaps the child; unreaped,
\ its pid names no other process when its tree is killed.
: END-TREE ( pid -- ) {: pid:pid :}
   pid CATCHES-TERM? if
      pid SIGTERM KILL-RAW drop
      pid AWAIT-END
   then
   pid KILL-TREE ;

\ Ends the capture child's tree and reaps the child; only the reap throws
\ (E-PROC-WAIT). It waits up to END-GRACE-MS on a child that catches SIGTERM.
: KILL-CAPTURE ( -- )
   PID @ 0 > if
      PID @ >PID END-TREE
      REAP-CAPTURE
   then ;

private
\ The tree is killed before the capture descriptors close, and they close
\ whatever the kill throws: closing first could end the child before the walk
\ froze it, leaving what it spawned to init.
: END-CAPTURE ( -- )
   [: KILL-CAPTURE ;] [: CLOSE-ALL-CAPTURE-FDS ;] finally ;

\ A halt passes every catch and runs only finally (docs/forth.md "finally"),
\ so a word that ends the capture on a caught throw catches the caller's code
\ run under HALT-ENDS, which ends it as a halt unwinds through; a halt
\ requested but not yet unwinding leaves it running.
: HALT-ENDS ( R [ R -- S ] -- S )
   [: TASK:HALT-UNWINDING? if END-CAPTURE then ;] finally ;

public
: REAP-CAPTURE-TIMEOUT ( -- )
   END-CAPTURE
   1 TIMED-OUT ! ;

: THROW-CAPTURE ( n -- ) {: code :}
   END-CAPTURE
   code throw ;

: CAPTURE-PID! ( pid -- )
   PID>N PID ! ;

private
\ Ends the capture, whose step the errno stopped before its child existed.
: SETUP-STOP ( str n -- ) {: step:str errno:n :}
   END-CAPTURE
   step errno STEP-STOP ;

\ The answer of an OS-FILE word that marks a descriptor: 0 or -errno.
: CHECK-MARK ( n -- ) {: rc:n :}
   rc 0= if exit then
   s" mark a child's descriptor" rc negate SETUP-STOP ;

\ The pipe's read and write ends into the cells.
: ENDS! ( fd fd ^n ^n -- ^n ^n ) {: r:fd w:fd rp:^ wp:^ :}
   r FD>N rp !  w FD>N wp !
   rp wp ;

: PIPE-CELLS ( ^n ^n -- ^n ^n ) {: rp:^ wp:^ :}
   FD:PIPE rp wp ENDS! ;

\ A pipe whose read end the child gets as stdin.
: CHILD-CELLS ( ^n ^n -- ^n ^n ) {: rp:^ wp:^ :}
   FD:PIPE-TO-CHILD rp wp ENDS! ;

\ The pipe make opens into the cells.
: OPEN-PIPE ( ^n ^n [ ^n ^n -- ^n ^n ] -- ) {: make :}
   make catch {: code:n :} 2drop
   code 0<> if s" open a pipe to a child" FS:ERRNO SETUP-STOP then ;

\ The null device into the cell, close-on-exec, under the caller's FD-LOCK;
\ flags are open(2)'s access mode.
: OPEN-NULL ( ^n n -- )
   {: cell:^ flags :}
   OS-FILE:NULL-PATH STR:DATA flags 0 OS-FILE:OPEN
   dup 0 < if
      drop s" open the null device for a child" FS:ERRNO SETUP-STOP
   then
   cell !
   cell @ OS-FILE:CLOEXEC! CHECK-MARK ;

public
\ A capture's default stdin is EOF, whatever the parent's terminal or pipe; the
\ fd sits in the capture record so a failed spawn closes it too.
: CAPTURE-NULL-INPUT ( -- fd )
   [: IN-R FS:O-RDONLY OPEN-NULL ;] FD-LOCK:WITH
   IN-R @ >FD ;

: NONBLOCK! ( fd -- )
   FD>N true OS-FILE:NONBLOCK! 0 <> if E-PROC-OUTPUT THROW-CAPTURE then ;

: SETUP-CAPTURE-FDS ( -- )
   OUT-R OUT-W [: PIPE-CELLS ;] OPEN-PIPE
   ERR-R ERR-W [: PIPE-CELLS ;] OPEN-PIPE ;

: SETUP-STDIN-FDS ( -- )
   IN-R IN-W [: CHILD-CELLS ;] OPEN-PIPE
   IN-W @ true OS-FILE:NOSIGPIPE! CHECK-MARK
   IN-W @ true OS-FILE:NONBLOCK! CHECK-MARK ;

\ The deadline, ms from now.
: CAPTURE-DEADLINE! ( ms -- ) {: timeout :}
   timeout TIME:DEADLINE DEADLINE ! ;

: REMAINING-MS ( -- ms ) DEADLINE @ TIME:LEFT ;

private
3 constant STOP-SLOT

public
\ A program answering stops (CATCH-STOPS) sets STOP-FD and STOP, as
\ LSP-CHECK:MAIN does. STOP runs when STOP-FD is readable: in each capture poll
\ and reap turn, on the capturing task, and in the main thread's waits that ask
\ CURL:STOP-ASK, CURL's own and MODEL's rests among them; CURL's loop reads
\ STOP-FD each turn, so it is set before that loop starts.
\ STOP takes what made STOP-FD readable or does not return. A code it throws
\ ends the wait it ran in and is never one a caller retries (MODEL's RESENDS?
\ class, SCRAPE's backoff), so a stop stops every retrying caller. A halt seen
\ in STOP during a capture ends that capture.
variable STOP-FD
NO-FD STOP-FD !

defer STOP ( -- )
private
: STOP-NONE ( -- ) ;
public
: STOP-DEFAULT ( -- )
   [: STOP-NONE ;] is STOP ;
STOP-DEFAULT

private
: ARM-STOP-PFD ( -- )
   STOP-FD @ >FD FD:POLLIN STOP-SLOT >IDX PFD-AT! ;

: STOP-HEARD ( -- )
   STOP-SLOT >IDX PFD-REVENTS 0= if exit then
   [: [: STOP ;] HALT-ENDS ;] catch {: code:n :}
   code 0<> if code THROW-CAPTURE then ;

4 constant CANCEL-SLOT

: ARM-CANCEL-PFD ( -- )
   CANCEL-FD @ >FD FD:POLLIN CANCEL-SLOT >IDX PFD-AT! ;

: CANCEL-HEARD ( -- )
   CANCEL-SLOT >IDX PFD-REVENTS {: events:n :}
   events FD:POLLERR FD:POLLNVAL or and 0<> if E-PROC-OUTPUT THROW-CAPTURE then
   events FD:POLLIN FD:POLLHUP or and 0<> if E-PROC-CANCELLED THROW-CAPTURE then ;

\ The task's tick, its period and when it next falls due; a tick belongs to
\ its own task's captures. A fresh task's TICK reads none.
TASK:+USER TICK option<[ -- ]>
TASK:+USER TICK-MS n
TASK:+USER TICK-DUE n

\ A capture's first tick falls due a period after its child starts, each
\ later one a period after the last returned.
: TICK-START ( -- )
   TICK-MS @ >MS TIME:DEADLINE TICK-DUE ! ;

\ When the tick next falls due; MEM-MAX-N, which no clock reaches, with none.
: TICK-END ( -- n )
   TICK @ MATCH option
     none OF MEM-MAX-N ENDOF
     some OF drop TICK-DUE @ ENDOF
   ;MATCH ;

\ A throw from the tick ends the capture as STOP-HEARD's does.
: TICK-RUN ( [ -- ] -- ) {: tick :}
   TICK-DUE @ TIME:MONO-NS > if exit then
   [: tick HALT-ENDS ;] catch {: code:n :}
   TICK-START
   code 0<> if code THROW-CAPTURE then ;

: TICK-HEARD ( -- )
   TICK @ MATCH option
     none OF ENDOF
     some OF TICK-RUN ENDOF
   ;MATCH ;

public
\ Runs body with tick called at most once every ms while a capture of this
\ task runs; a throw from tick ends that capture as a throw from STOP does
\ (tree killed, descriptors closed, child reaped; OUT-LEN and ERR-LEN keep what
\ was read) and leaves body, and so does a halt observed in tick. The previous
\ tick, if any, is back when body returns or throws. tick runs inside the
\ capture, on its task: a capture the tick starts on this task overwrites the
\ running one's record.
: WITH-TICK ( [ -- ] ms [ -- ] -- )
   {: tick period body :}
   TICK @ {: old :}
   TICK-MS @ {: old-ms:n :}
   tick OPTION:SOME TICK !
   period MS>N TICK-MS !
   body [: old TICK !  old-ms TICK-MS ! ;] finally ;

private
\ The task's deadline look; a fresh task's reads none.
TASK:+USER LOOK option<[ -- ]>

: LOOK-RUN ( [ -- ] -- ) {: look :}
   [: look HALT-ENDS ;] catch {: code:n :}
   s" process: the look at a child past its deadline threw, code "
   code CODE-REPORT ;

: LOOK-HEARD ( -- )
   LOOK @ MATCH option
     none OF ENDOF
     some OF LOOK-RUN ENDOF
   ;MATCH ;

public
\ Runs body with look called when a capture of this task passes its deadline,
\ before the capture ends the child's tree: PID names the child, not yet
\ reaped, and nothing of its tree is stopped or killed. A throw from look is
\ reported on fd 2 and the capture ends all the same; a halt seen in look ends
\ it too. The previous look, if any, is back when body returns or throws. look
\ runs inside the capture, on its task: a capture the look starts on this task
\ overwrites the running one's record.
: WITH-DEADLINE-LOOK ( [ -- ] [ -- ] -- )
   {: look body :}
   LOOK @ {: old :}
   look OPTION:SOME LOOK !
   body [: old LOOK ! ;] finally ;

private
5 constant WATCH-SLOT

\ A capture without stdin leaves that slot empty: every capture poll covers
\ every slot, the stop descriptor's included.
: ARM-CAPTURE-PFD ( -- )
   OUT-R @ >FD FD:POLLIN 0 >IDX PFD-AT!
   ERR-R @ >FD FD:POLLIN 1 >IDX PFD-AT!
   NO-FD >FD 0 2 >IDX PFD-AT!
   WATCH @ >FD FD:POLLIN WATCH-SLOT >IDX PFD-AT! ;

\ Where one capture poll ends: the capture deadline or the next tick, the
\ earlier, so a restart after a signal waits out what is left.
: POLL-END ( -- n ) DEADLINE @ TICK-END min ;

: POLL-CAPTURE-RC ( -- n )
   ARM-STOP-PFD
   ARM-CANCEL-PFD
   PFD-SLOTS POLL-END POLL-RESTART {: rc:n :}
   rc 0 > if STOP-HEARD CANCEL-HEARD then
   rc ;

\ Reads up to want bytes into buf past lenp's count; end of file closes fdp.
: READ-UPTO ( ^n ^u8 n ^n -- ) {: fdp:^ buf:^ want:n lenp:^ :}
   fdp @ buf lenp @ + want SPAN:MAKE OS-FILE:READ RD !
   RD @ 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   RD @ want > if E-PROC-OUTPUT THROW-CAPTURE then
   RD @ 0= if
      fdp CLOSE-CELL
   else
      lenp @ RD @ + lenp !
   then ;

public
: READ-STREAM ( ^n ^u8 len ^n -- ) {: fdp:^ buf:^ cap lenp:^ :}
   lenp @ cap LEN>N > if E-PROC-OUTPUT THROW-CAPTURE then
   cap LEN>N lenp @ - 0 <= if E-PROC-OUTPUT THROW-CAPTURE then
   fdp buf cap LEN>N lenp @ - lenp READ-UPTO ;

private
\ overflow - what a byte past a stream's span does: throws its capacity
\ code, drops, or goes to take in the piece one read fills. buf is scratch
\ that RUN owns; nothing reads what drops into it.
ENUM overflow
  VARIANT throws FIELD code n ;VARIANT
  VARIANT drops FIELD buf SPAN:span<u8> ;VARIANT
  VARIANT hands FIELD buf SPAN:span<u8> FIELD take [ &str -- ] ;VARIANT
;ENUM

: UPTO ( SPAN:span<u8> n -- SPAN:span<u8> ) {: buf limit:n :}
   buf  buf SPAN:LEN limit min  SPAN:TAKE ;

\ A throw from take ends the capture as STOP-HEARD's does.
: HAND ( [ &str -- ] SPAN:span<u8> -- ) {: take piece :}
   [: piece SPAN:$ take HALT-ENDS ;] catch {: code:n :}
   code 0<> if code THROW-CAPTURE then ;

\ Reads past the span: one byte for a throwing stream, up to limit bytes, at
\ most buf's, for any other. End of file closes fdp.
: PROBE-FULL-STREAM ( ^n ^n overflow n -- ) {: fdp:^ lenp:^ past limit:n :}
   past MATCH overflow
     throws OF drop PROBE 1 SPAN:MAKE ENDOF
     drops OF limit UPTO ENDOF
     hands OF drop limit UPTO ENDOF
   ;MATCH {: into :}
   fdp @ into OS-FILE:READ RD !
   RD @ 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   RD @ into SPAN:LEN > if E-PROC-OUTPUT THROW-CAPTURE then
   RD @ 0= if fdp CLOSE-CELL exit then
   past MATCH overflow
     throws OF THROW-CAPTURE ENDOF
     drops OF drop RD @ lenp +! ENDOF
     hands OF nip RD @ lenp +!  into RD @ SPAN:TAKE HAND ENDOF
   ;MATCH ;

\ A filled span may leave bytes past it: probe without waiting, on poll slot
\ 0 (stderr's is the drain's), before an expired deadline ends the capture.
: PROBE-READY-FULL-STREAM ( ^n ^n overflow n -- ) {: fdp:^ lenp:^ past limit:n :}
   fdp @ >FD 0 >MS POLL-IN COUNT>N {: ready:n :}
   ready FD:EINTR# negate = if exit then
   ready 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   ready 0 > if fdp lenp past limit PROBE-FULL-STREAM then ;

\ Reads at most limit bytes. A span left full with limit not yet read probes
\ past it; the count of bytes dropped or handed leaves lenp past the span.
: READ-OR-PROBE-STREAM ( ^n ^u8 len ^n overflow n -- )
   {: fdp:^ buf:^ cap lenp:^ past limit:n :}
   cap LEN>N lenp @ - {: room:n :}
   room 0 <= if fdp lenp past limit PROBE-FULL-STREAM exit then
   fdp buf room limit min lenp READ-UPTO
   cap LEN>N lenp @ = limit RD @ > and if
      fdp lenp past limit RD @ - PROBE-READY-FULL-STREAM
   then ;

\ A drain reads at most its first limit from stdout and its second from
\ stderr; a limit of 0 leaves that stream.
: DRAIN-SPANS ( n n ^u8 len overflow ^u8 len overflow -- )
   {: olim:n elim:n out:^ outcap opast err:^ errcap epast :}
   olim 0 > if
      OUT-R out outcap OUT-LEN opast olim READ-OR-PROBE-STREAM
   then
   elim 0 > if
      ERR-R err errcap ERR-LEN epast elim READ-OR-PROBE-STREAM
   then ;

: DRAIN-FIXED ( n n ^u8 len ^u8 len -- )
   {: olim:n elim:n out:^ outcap err:^ errcap :}
   olim elim
   out outcap E-PROC-STDOUT-CAPACITY construct overflow throws
   err errcap E-PROC-STDERR-CAPACITY construct overflow throws
   DRAIN-SPANS ;

\ A growing capture reads at most this many bytes a turn; SINK grows the
\ caller's storage, keeping its bytes, and answers byte 0, or fails the capture,
\ as a halt seen in it does.
$10000 constant GROW-CHUNK

\ SINK's first byte replaces the none READ-GROWING hands in, since catch
\ keeps the shape of the stack.
: SINK-ROOM ( nullable<u8> [ n -- ^u8 ] ^n -- ^u8 [ n -- ^u8 ] ^n )
   {: old sink lenp:^ :}
   lenp @ GROW-CHUNK + sink execute sink lenp ;

: READ-GROWING ( ^n ^n [ n -- ^u8 ] n -- )
   {: fdp:^ lenp:^ sink limit:n :}
   NULLABLE:NONE sink lenp
   [: [: SINK-ROOM ;] HALT-ENDS ;] catch {: buf s lp code:n :}
   code 0= if fdp buf GROW-CHUNK limit min lp READ-UPTO exit then
   code THROW-CAPTURE ;

: DRAIN-GROWING ( n n [ n -- ^u8 ] ^u8 len -- )
   {: olim:n elim:n sink err:^ errcap :}
   olim 0 > if OUT-R OUT-LEN sink olim READ-GROWING then
   elim 0 > if
      ERR-R err errcap ERR-LEN E-PROC-STDERR-CAPACITY construct overflow throws
      elim READ-OR-PROBE-STREAM
   then ;

: DRAIN-GROWING-BOTH ( n n [ n -- ^u8 ] [ n -- ^u8 ] -- )
   {: olim:n elim:n out err :}
   olim 0 > if OUT-R OUT-LEN out olim READ-GROWING then
   elim 0 > if ERR-R ERR-LEN err elim READ-GROWING then ;

public
: CAPTURE-DONE? ( -- bool )
   OUT-R @ 0 < ERR-R @ 0 < and ;

private
: STDIN-CHUNK ( len -- len ) {: u :}
   u LEN>N STDIN-CHUNK-CAP > if
      STDIN-CHUNK-CAP >LEN
   else
      u
   then ;

: CLOSE-STDIN-DONE ( n -- ) {: inu :}
   IN-OFF @ inu >= if IN-W CLOSE-CELL then ;

: BROKEN-STDIN? ( n -- bool ) {: events :}
   events FD:POLLERR and 0= 0= if 0 0= exit then
   events FD:POLLHUP and 0= 0= if 0 0= exit then
   events FD:POLLNVAL and 0= 0= if E-PROC-OUTPUT THROW-CAPTURE then
   0 0= 0= ;

\ A rejected write on the non-blocking end is back pressure: the child
\ stopped reading, since the caller has already asked poll whether the
\ reader is gone. The offset stays and the next POLLOUT under the deadline
\ resumes; a short write advances by what landed. Closing here would
\ truncate the child's stdin.
: WRITE-STDIN-ACTIVE ( str -- ) {: src:str :}
   src STR:LEN IN-OFF @ - >LEN STDIN-CHUNK {: chunk :}
   IN-W @ src STR:DATA IN-OFF @ + chunk LEN>N >str OS-FILE:WRITE {: wrote :}
   wrote 0 < if exit then
   wrote chunk LEN>N > if E-PROC-OUTPUT THROW-CAPTURE then
   IN-OFF @ wrote + IN-OFF !
   src STR:LEN CLOSE-STDIN-DONE ;

public
: WRITE-STDIN ( str -- ) {: src:str :}
   IN-W @ 0 < if exit then
   IN-OFF @ src STR:LEN >= if IN-W CLOSE-CELL exit then
   src WRITE-STDIN-ACTIVE ;

private
: ARM-IO-PFD ( -- )
   ARM-CAPTURE-PFD
   IN-W @ 0 >= if
      IN-W @ >FD FD:POLLOUT 2 >IDX PFD-AT!
   else
      NO-FD >FD 0 2 >IDX PFD-AT!
   then ;

public
: DRIVE-STDIN ( str -- ) {: in:str :}
   2 >IDX PFD-REVENTS {: events :}
   events BROKEN-STDIN? if IN-W CLOSE-CELL exit then
   events FD:POLLOUT and 0= 0= if
      in WRITE-STDIN
   then ;

\ Interrupted zero-time polls retry without waiting out the deadline. CMD calls
\ this before spawning, so an interruption cannot skip a pending cancellation.
: STOP-ASK ( -- )
   ARM-IO-PFD
   ARM-STOP-PFD
   ARM-CANCEL-PFD
   begin
      PFD-SLOTS 0 PFD-POLL
      dup FD:EINTR# negate =
   while drop repeat {: rc:n :}
   rc 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   rc 0 > if STOP-HEARD CANCEL-HEARD then ;

private
\ The capture's machine; this file's header says what each phase does.
ENUM phase running draining ended ;ENUM

: ENDED? ( phase -- bool )
   MATCH phase
     running OF false ENDOF
     draining OF false ENDOF
     ended OF true ENDOF
   ;MATCH ;

\ ESRCH: the child has exited (macOS gives no watch of an unreaped one) or
\ was reaped elsewhere (Linux), so its exit is heard.
: WATCH-START ( -- phase )
   PID @ 0 <= if E-PROC-WAIT THROW-CAPTURE then
   PID @ OS-PROCESS:WATCH {: w:n :}
   w ESRCH# negate = if construct phase draining exit then
   w 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   w WATCH !
   construct phase running ;

: EXIT-HEARD? ( -- bool )
   WATCH-SLOT >IDX PFD-REVENTS {: events:n :}
   events FD:POLLERR FD:POLLNVAL or and 0<> if E-PROC-OUTPUT THROW-CAPTURE then
   events FD:POLLIN FD:POLLHUP or and 0<> ;

\ A ready slot's stream drains without bound, any other not at all.
: READY-LIMIT ( n -- n )
   >IDX PFD-REVENTS 0<> if MEM-MAX-N else 0 then ;

: DEADLINE-PASSED ( bool -- phase ) {: throws:bool :}
   LOOK-HEARD
   throws if E-PROC-TIMEOUT THROW-CAPTURE then
   REAP-CAPTURE-TIMEOUT
   construct phase ended ;

\ A poll that heard nothing ended at the deadline or at a tick.
: QUIET-TURN ( bool -- phase ) {: throws:bool :}
   REMAINING-MS MS>N 0= if throws DEADLINE-PASSED exit then
   construct phase running ;

\ Arms the capture's slots afresh and polls slots 0 to n-1 without waiting.
: POLL-NOW ( n -- ) {: nfds:n :}
   ARM-CAPTURE-PFD
   begin
      nfds 0 PFD-POLL
      dup FD:EINTR# negate =
   while drop repeat {: rc:n :}
   rc 0 < if E-PROC-OUTPUT THROW-CAPTURE then ;

\ The child may have exited in time while the drain ran a slow sink, so the
\ deadline ends only one whose exit is not heard now.
: LATE-TURN ( bool -- phase ) {: throws:bool :}
   PFD-SLOTS POLL-NOW
   EXIT-HEARD? if construct phase draining exit then
   throws DEADLINE-PASSED ;

\ One ready read per stream survives an expired deadline, and the check after
\ the drain ends the capture before another turn, even when a child floods
\ output. The tick runs before the turn arms the poll table, so a poll it
\ makes on this task is never read as the capture's.
: RUNNING-TURN ( str [ n n -- ] bool -- phase ) {: in:str drain throws:bool :}
   TICK-HEARD
   ARM-IO-PFD
   POLL-CAPTURE-RC {: rc:n :}
   rc 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   rc 0= if throws QUIET-TURN exit then
   EXIT-HEARD? {: heard:bool :}
   in DRIVE-STDIN
   0 READY-LIMIT 1 READY-LIMIT drain execute
   heard if construct phase draining exit then
   REMAINING-MS MS>N 0= if throws LATE-TURN exit then
   construct phase running ;

\ Whether an open pipe may have a writer besides the exited child.
: HELD? ( ^n n -- bool ) {: fdp:^ slot:n :}
   fdp @ 0 < if false exit then
   slot >IDX PFD-REVENTS FD:POLLHUP and 0= ;

\ The stream's count once its queued bytes are read.
: COUNT-END ( ^n ^n -- n ) {: fdp:^ lenp:^ :}
   fdp @ 0 < if lenp @ exit then
   fdp @ OS-FILE:QUEUED {: queued:n :}
   queued 0 < if E-PROC-OUTPUT THROW-CAPTURE then
   lenp @ queued + ;

: LEFT ( ^n ^n n -- n ) {: fdp:^ lenp:^ end:n :}
   fdp @ 0 < if 0 exit then
   end lenp @ - ;

: READ-COUNTED ( [ n n -- ] n n -- ) {: drain out-end:n err-end:n :}
   begin
      OUT-R OUT-LEN out-end LEFT ERR-R ERR-LEN err-end LEFT
      2dup 0 > swap 0 > or
   while drain execute repeat
   2drop ;

: DRAIN-STEP ( [ n n -- ] -- phase ) {: drain :}
   WATCH CLOSE-CELL
   2 POLL-NOW                             \ for the pipes' POLLHUP
   OUT-R 0 HELD? ERR-R 1 HELD? or {: held:bool :}
   OUT-R OUT-LEN COUNT-END {: out-end:n :}
   ERR-R ERR-LEN COUNT-END {: err-end:n :}
   held if PID @ >PID KILL-TREE then
   drain out-end err-end READ-COUNTED
   CLOSE-ALL-CAPTURE-FDS
   REAP-CAPTURE
   construct phase ended ;

\ drain takes the stdout and stderr limits; a throwing capture throws
\ E-PROC-TIMEOUT at the deadline, any other records it.
: RUN-MACHINE ( str [ n n -- ] bool -- ) {: in:str drain throws:bool :}
   in STR:LEN 0= if IN-W CLOSE-CELL then
   WATCH-START
   TICK-START
   begin dup ENDED? 0= while
      MATCH phase
        running OF in drain throws RUNNING-TURN ENDOF
        draining OF drain DRAIN-STEP ENDOF
        ended OF construct phase ended ENDOF
      ;MATCH
   repeat
   drop ;

public
: RUN-CAPTURE-LOOP ( ^u8 len ^u8 len -- ) {: out:^ outcap err:^ errcap :}
   s" " [: out outcap err errcap DRAIN-FIXED ;] true RUN-MACHINE ;

: RUN-CAPTURE-ENDING-LOOP ( ^u8 len ^u8 len -- ) {: out:^ outcap err:^ errcap :}
   s" " [: out outcap err errcap DRAIN-FIXED ;] false RUN-MACHINE ;

: RUN-STDIN-CAPTURE-LOOP ( str ^u8 len ^u8 len -- )
   {: in:str out:^ outcap err:^ errcap :}
   in [: out outcap err errcap DRAIN-FIXED ;] true RUN-MACHINE ;

: RUN-STDIN-CAPTURE-ENDING-LOOP ( str ^u8 len ^u8 len -- )
   {: in:str out:^ outcap err:^ errcap :}
   in [: out outcap err errcap DRAIN-FIXED ;] false RUN-MACHINE ;

: RUN-STDIN-GROWING-CAPTURE-ENDING-LOOP ( str [ n -- ^u8 ] ^u8 len -- )
   {: in:str sink err:^ errcap :}
   in [: sink err errcap DRAIN-GROWING ;] false RUN-MACHINE ;

: RUN-STDIN-GROWING-BOTH-CAPTURE-ENDING-LOOP ( str [ n -- ^u8 ] [ n -- ^u8 ] -- )
   {: in:str out err :}
   in [: out err DRAIN-GROWING-BOTH ;] false RUN-MACHINE ;

: CAPTURE-CHECK-CAP ( len -- )
   {: cap :}
   cap LEN>N 0 < if E-PROC-OUTPUT throw then ;

: CAPTURE-CHECK-CAPS ( len len -- ) {: outcap errcap :}
   outcap CAPTURE-CHECK-CAP
   errcap CAPTURE-CHECK-CAP ;

: CAPTURE-CHECK-STDIN ( n -- ) {: inu :}
   inu 0 < if E-PROC-OUTPUT throw then ;

\ A capture of ms from its child's start, with no deadline until then.
: CAPTURE-BEGIN ( ms -- ) {: timeout :}
   CAPTURE-RESET
   timeout MS>N RUN-MS !
   SETUP-CAPTURE-FDS ;

\ CAPTURE-BEGIN, with a pipe for the child's stdin.
: STDIN-CAPTURE-BEGIN ( ms -- ) {: timeout :}
   timeout CAPTURE-BEGIN
   SETUP-STDIN-FDS ;

private
: CAPTURE>RESULT ( len len rc -- result<pcap:captured,pcap:failed> )
   {: o:len e:len r:rc :}
   r RC>N 0 = if
      o e PCAP-CAPTURED:MAKE RESULT:OK
   else
      o e r PCAP-FAILED:MAKE RESULT:ERR
   then ;

public
: CAPTURE-RC@ ( -- result<pcap:captured,pcap:failed> )
   OUT-LEN @ >LEN ERR-LEN @ >LEN RC @ >RC CAPTURE>RESULT ;

\ Derived from the raw wait status and the timed-out flag: no stored ending can
\ drift from them.
: CAPTURE-ENDING ( -- ending )
   TIMED-OUT @ 0 <> if PROCESS-ENDING:TIMEOUT exit then
   STATUS @ >STATUS STATUS>ENDING ;

: CAPTURE-ENDING@ ( -- len len ending )
   OUT-LEN @ >LEN ERR-LEN @ >LEN
   CAPTURE-ENDING ;

: CAPTURE-FINISH-RC ( -- result<pcap:captured,pcap:failed> )
   CLOSE-ALL-CAPTURE-FDS
   CAPTURE-RC@ ;

: CAPTURE-FINISH-ENDING ( -- len len ending )
   CLOSE-ALL-CAPTURE-FDS
   CAPTURE-ENDING@ ;

\ Runs a capture's spawn and starts the deadline once it answers with the
\ child running. A caught code is thrown in this body, so it keeps its stated
\ text; a negative pid, a failed fork's, holds no errno.
: CAPTURE-ADOPT-SPAWN ( [ -- pid ] -- ) {: spawn :}
   [: spawn HALT-ENDS ;] catch {: pid code:n :}
   code 0<> if END-CAPTURE code throw then
   pid PID>N 0 < if
      END-CAPTURE
      s" cannot start a child: the fork failed" E-PROC-SPAWN REASON:THROW
   then
   RUN-MS @ >MS CAPTURE-DEADLINE!
   pid CAPTURE-PID!
   IN-R CLOSE-CELL
   OUT-W CLOSE-CELL
   ERR-W CLOSE-CELL ;

private
: SPAWN-CAPTURE ( ^u8 -- ) {: pathz:^ :}
   [: pathz CAPTURE-NULL-INPUT OUT-W @ >FD ERR-W @ >FD PROC-RAW:SPAWN ;]
   CAPTURE-ADOPT-SPAWN ;

public
\ ms bounds the child from its start, as CAPTURE-BEGIN's.
: RUN-CAPTURE ( str ^u8 len ^u8 len ms -- result<pcap:captured,pcap:failed> )
   {: path:str out:^ outcap err:^ errcap timeout :}
   outcap errcap CAPTURE-CHECK-CAPS
   path PATHZ {: pathz:^ :}
   timeout CAPTURE-BEGIN
   pathz SPAWN-CAPTURE
   out outcap err errcap RUN-CAPTURE-LOOP
   CAPTURE-FINISH-RC ;

private

\ The child's slot names the capture cell's fd.
: SLOT! ( ^n n ^n -- ) {: h:^ slot cell:^ :}
   h slot >FD cell @ >FD SET-FD drop drop drop ;

\ Whether RUN leaves the child's slot as the request maps it.
: KEPT? ( stdio -- bool )
   MATCH stdio
     inherit OF true ENDOF
     null OF false ENDOF
     pipe OF drop false ENDOF
     head OF drop false ENDOF
     sink OF drop false ENDOF
   ;MATCH ;

\ Rejects the slot's parent fd as CHECK-FD does; a slot naming no fd passes.
: CHECK-SLOT ( ^n n -- )
   {: h:^ slot :}
   h MAP @ slot VEC:AT @ {: parent :}
   parent 0 < if exit then
   parent >FD CHECK-FD ;

\ Each parent fd the child gets as the request maps it: slots 3 and up,
\ and those of 0-2 chosen inherit.
: CHECK-KEPT ( stdio stdio stdio ^n -- )
   {: in out err h:^ :}
   in KEPT? if h 0 CHECK-SLOT then
   out KEPT? if h 1 CHECK-SLOT then
   err KEPT? if h 2 CHECK-SLOT then
   h MAP-LEN 3 ?do h i CHECK-SLOT loop ;

\ The bytes a capture loop writes to stdin or reads an output into.
: BYTES$ ( stdio -- str )
   MATCH stdio
     inherit OF s" " ENDOF
     null OF s" " ENDOF
     pipe OF SPAN:$ ENDOF
     head OF SPAN:$ ENDOF
     sink OF drop s" " ENDOF
   ;MATCH ;

\ Whether RUN reads an output past its span, into scratch.
: EXCESS? ( stdio -- bool )
   MATCH stdio
     inherit OF false ENDOF
     null OF false ENDOF
     pipe OF drop false ENDOF
     head OF drop true ENDOF
     sink OF drop true ENDOF
   ;MATCH ;

: OVERFLOW ( stdio n SPAN:span<u8> -- overflow ) {: code:n buf :}
   MATCH stdio
     head OF drop buf construct overflow drops ENDOF
     sink OF buf swap construct overflow hands ENDOF
     inherit OF code construct overflow throws ENDOF
     null OF code construct overflow throws ENDOF
     pipe OF drop code construct overflow throws ENDOF
   ;MATCH ;

\ The bytes an output's span keeps of what its length cell counts.
: KEPT-LEN ( stdio ^n -- len ) {: lenp:^ :}
   BYTES$ STR:LEN lenp @ min >LEN ;

\ Rejects an output's choice given as stdin; step is what it cannot do.
: INPUT-STOP ( str -- ) {: step:str :}
   step OS-FILE:EINVAL CANNOT
   REASON:FIX  s" head and sink take an output; give stdin " REASON:APPEND
   s" inherit, null or pipe" REASON:APPEND
   E-PROC-SPAWN REASON:STOP ;

: OPEN-INPUT ( stdio ^n -- ) {: h:^ :}
   MATCH stdio
     inherit OF ENDOF
     null OF
        [: IN-R FS:O-RDONLY OPEN-NULL ;] FD-LOCK:WITH
        h 0 IN-R SLOT!
     ENDOF
     pipe OF drop SETUP-STDIN-FDS h 0 IN-R SLOT! ENDOF
     head OF drop s" give a child's stdin a head" INPUT-STOP ENDOF
     sink OF drop s" give a child's stdin a sink" INPUT-STOP ENDOF
   ;MATCH ;

: OPEN-CAPTURED ( ^n n ^n ^n -- ) {: h:^ slot rp:^ wp:^ :}
   rp wp [: PIPE-CELLS ;] OPEN-PIPE
   h slot wp SLOT! ;

\ rp and wp are the stream's capture cells; the child's slot gets the write end.
: OPEN-OUTPUT ( stdio ^n n ^n ^n -- )
   {: h:^ slot rp:^ wp:^ :}
   MATCH stdio
     inherit OF ENDOF
     null OF
        [: wp FS:O-WRONLY OPEN-NULL ;] FD-LOCK:WITH
        h slot wp SLOT!
     ENDOF
     pipe OF drop h slot rp wp OPEN-CAPTURED ENDOF
     head OF drop h slot rp wp OPEN-CAPTURED ENDOF
     sink OF drop h slot rp wp OPEN-CAPTURED ENDOF
   ;MATCH ;

\ RUN-BOUNDED once its buffer is taken; frees the request if the opening
\ fails. CAPTURE-ADOPT-SPAWN starts the ms once the child runs.
: RUN-TAKEN ( stdio stdio stdio ^n SPAN:span<u8> ms -- )
   {: in out err h:^ excess timeout :}
   [: in out err h CHECK-KEPT
      CAPTURE-RESET
      timeout MS>N RUN-MS !
      in h OPEN-INPUT
      out h 1 OUT-R OUT-W OPEN-OUTPUT
      err h 2 ERR-R ERR-W OPEN-OUTPUT ;] catch {: code:n :}
   code 0<> if h RELEASE code throw then
   [: h MINT SPAWN ;] CAPTURE-ADOPT-SPAWN
   out BYTES$ {: o:str :}
   err BYTES$ {: e:str :}
   out E-PROC-STDOUT-CAPACITY excess OVERFLOW {: opast :}
   err E-PROC-STDERR-CAPACITY excess OVERFLOW {: epast :}
   in BYTES$
   [: o STR:DATA o STR:LEN >LEN opast e STR:DATA e STR:LEN >LEN epast DRAIN-SPANS ;]
   false RUN-MACHINE
   CLOSE-ALL-CAPTURE-FDS ;

public

\ Frees the request whatever the outcome. Answers the bytes each output's
\ span holds, 0 for inherit, null and sink, and how the child ended, timeout
\ once ms from its start passed.
: RUN-BOUNDED ( PROCESS:request stdio stdio stdio ms -- len len ending )
   {: in out err timeout :}
   ERASE {: h:^ :}
   \ Before any descriptor opens, so none takes a closed slot's number.
   3 0 do h i INHERIT-SLOT loop
   \ The heads' and sinks' scratch, taken before any descriptor opens; both
   \ outputs share it, as the drain reads one stream at a time.
   PROBE 0 SPAN:MAKE
   [: out EXCESS? err EXCESS? or if
         drop GROW-CHUNK MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN
      then ;] catch {: got rc:n :}
   rc 0<> if h RELEASE rc throw then
   \ Bound past the check, since a quotation reads the caught cell as stale.
   got {: excess :}
   [: in out err h excess timeout RUN-TAKEN ;]
   [: excess MEM:FREE-SPAN ;] finally
   out OUT-LEN KEPT-LEN err ERR-LEN KEPT-LEN CAPTURE-ENDING ;

private
\ RUN's deadline never passes, so its child's ending is never a timeout.
: ENDING>STATUS ( ending -- status )
   MATCH ending
     exited OF PROCESS-STATUS:EXITED ENDOF
     signaled OF PROCESS-STATUS:SIGNALED ENDOF
     timeout OF E-PROC-TIMEOUT throw ENDOF
   ;MATCH ;

public
\ RUN-BOUNDED with no deadline, answering the status.
: RUN ( PROCESS:request stdio stdio stdio -- len len status )
   TIME:FOREVER RUN-BOUNDED ENDING>STATUS ;

HB-TARGET-WINDOWS? 0= [if]
private
EXPORT OS-FILE:GETEUID

public
\ This process's effective user id, geteuid(2). POSIX only: Windows has no
\ user id, so a Windows build that calls it is rejected E-UNDEFINED.
: EUID ( -- n ) GETEUID ;
[then]
;package

s" src/lib/process-reaper.f" required        \ PROCESS:REAPER-START, a pool's reaper, over WAIT
