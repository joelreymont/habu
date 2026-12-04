\ gate-pool.f - checked process pool for native tests.
\
\ A caller starts rows - an executable spawned with the argv and environment it
\ prepared (GT-POOL-START, GT-POOL-START-STDIN) - and GT-POOL-DRAIN waits for
\ every one: a red row's report, then exit 1. A row starts when its caller
\ starts it, beside every row still running: nothing counts or queues them. A
\ start the host rejects (EMFILE, EAGAIN) makes that row red with the errno,
\ and the pool goes on. A row's stdout and stderr go to capture files; its red
\ line keeps the tail of each.
\
\ EVERY ROW gets its own scratch directory as TMPDIR, which the pool
\ removes when the row retires, whatever the row left in it; a scratch that
\ will not go turns the row red. A row whose caller set TMPDIR itself owns that
\ directory. It also gets a short directory for Unix-domain sockets as
\ HB_SOCK_TMP, inside the HB_SOCK_TMP this pool was given, else inside one
\ socket root per pool session.
\
\ A ROW ENDS WHEN ITS PROCESS EXITS, and its kind is exit or signal. The pool
\ sets it no deadline. One heartbeat clock serves the pool: every
\ GT-HEARTBEAT-MS each live row that has run that long prints a WAIT line with
\ its wall time and its tree's CPU time, all from one process listing. Output
\ still open after the exit is held by something the row left behind, and the
\ pool kills the row's tree.
\ When the run ends early every row ends with its tree; a row that catches
\ SIGTERM is sent it first and given GT-POOL-GRACE-MS. A row whose stdout holds
\ a failure record line is red even when it exits 0: a test file that never
\ reports its failed assertions still exits 0.
\
\ A ROW'S PHASE: starting while its start runs, rejected once the host rejected
\ a start step, live once the start returned, ended once its process exited,
\ asked while GT-POOL-KILL-ALL gives its root the grace, and killed once it
\ killed the tree. spec/GatePool.tla has ended as EXITED then DRAINING, asked
\ as KILLING, and no rejected: StartFail or StartKill retires that row at once.
\
\ A program that calls GT-POOL-CATCH-SIGNALS answers SIGTERM, SIGINT and SIGHUP
\ at its next GT-POOL-STEP: it prints each live row's WAIT line and output tail,
\ ends every live row, removes its roots and dies of the same signal. A SIGKILL
\ of the pool leaves what its rows spawned, its temporary root and its socket
\ root; one that lands during a tree walk leaves what the walk had stopped
\ stopped. Only an orphaned process group is resumed: POSIX has the kernel send
\ each member SIGHUP and then SIGCONT when a death orphans a group with a
\ stopped member, which ends a member that does not ignore SIGHUP.
\
\ A ROW'S SOCKET DIRECTORY IS SHORT: a Unix-domain socket's path has to fit
\ sun_path - 104 bytes on macOS, 108 on Linux - and a gate test's TMPDIR may
\ take most of that already. It is `<seq>`, the row's capture sequence
\ number, in the socket root, and goes with the row's scratch. Each is made
\ fresh, never shared: a `<seq>` already there - a sibling pool given the same
\ HB_SOCK_TMP counts from 1 too, and a root killed before its cleanup leaves
\ its own - moves on to `<seq>-1`, `<seq>-2`, up to GT-POOL-SOCK-TRIES.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs-mutate.f
require src/lib/process-fork.f
require src/lib/process-env.f
require src/lib/process-tree.f
require src/lib/signal.f
require src/lib/test/runner.f
require src/lib/test/record.f
require src/lib/test/suite.f
require src/lib/process.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/spawn.f
require src/lib/process-argv.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/os-file.f
require src/lib/test/fd-limit.f

5000 constant GT-HEARTBEAT-MS
3 constant GT-POOL-FDS                    \ stdout, stderr and the exit watch
$64 constant GT-POOL-POLL-MS
$1000 constant GT-POOL-CHUNK-CAP
64 constant GT-POOL-NAME-CAP
32 constant GT-POOL-NUM-CAP
10000 constant GT-POOL-GRACE-MS         \ a root that catches SIGTERM ends itself inside this (GT-POOL-ASK-END)
16 constant GT-POOL-SOCK-TRIES          \ suffixes a taken socket directory moves through (GT-POOL-CHILD-SOCK!)
\ The bytes of each stream's tail a red row keeps.
32768 constant GT-POOL-TAIL-CAP

create GT-POOL-CHUNK GT-POOL-CHUNK-CAP allot
create GT-POOL-NUM-BUF GT-POOL-NUM-CAP allot
create GT-POOL-NAME-BUF GT-POOL-NAME-CAP allot
create GT-POOL-FALLBACK-BUF PATH-CAP allot
create GT-POOL-SOCK-ROOT-BUF PATH-CAP allot
create GT-POOL-RED-PATH-BUF PATH-CAP allot
create GT-POOL-RED-DIR-BUF PATH-CAP allot

\ A red row's report, copied from the row as it retires, so a complete
\ run reports every red with its outcome and capture paths.
STRUCTURE gt-pool-red DERIVE addr
   BUFFER label GT-FAIL-NAME-CAP
   FIELD label-u n
   FIELD exited bool
   FIELD code n
   FIELD seq n
   FIELD scratch-code n
   FIELD reaper-fault bool
   FIELD reaper-exited bool
   FIELD reaper-code n
   FIELD moved n
   FIELD opened n
   FIELD recorded bool
   FIELD failed str        \ the start step the host rejected, else empty
   FIELD errno n
;STRUCTURE

TYPED-VARIABLE GT-POOL-REDS ^VEC:vector<gt-pool-red> SCRATCH-ONLY

\ The rows one CPU reading covers, by index, with their root pids and their
\ trees' CPU ns at the same positions.
TYPED-VARIABLE GT-POOL-READ-ROWS ^VEC:vector<n> SCRATCH-ONLY
TYPED-VARIABLE GT-POOL-READ-PIDS ^VEC:vector<n> SCRATCH-ONLY
TYPED-VARIABLE GT-POOL-READ-NS ^VEC:vector<n> SCRATCH-ONLY

variable GT-POOL-LIVE
variable GT-POOL-READ-AT     \ mono-ns of the last heartbeat or GT-POOL-RESET
variable GT-POOL-RD
variable GT-POOL-SEQ
variable GT-POOL-NUM-U
variable GT-POOL-NAME-U
variable GT-POOL-WR
variable GT-POOL-WR-OFF
variable GT-POOL-RED-PATH-U
variable GT-POOL-FALLBACK-U
variable GT-POOL-RED-DIR-U
variable GT-POOL-DEATH-RD
variable GT-POOL-DEATH-WR
variable GT-POOL-DEATH-MADE

: GT-POOL-REDS-VEC ( -- ^VEC:vector<gt-pool-red> )
   GT-POOL-REDS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] gt-pool-red VEC:NEW GT-POOL-REDS !
   then
   GT-POOL-REDS @ ;

ENUM phase DERIVE eq starting live ended rejected asked killed ;ENUM

\ A started row, made at its start and released when it retires; a killed row
\ stays until GT-POOL-RESET.
STRUCTURE row DERIVE addr
   FIELD pid pid
   FIELD reaper pid
   FIELD out-r fd
   FIELD out-w fd
   FIELD err-r fd
   FIELD err-w fd
   FIELD out-fd fd
   FIELD err-fd fd
   FIELD watch fd
   FIELD out-u n
   FIELD err-u n
   FIELD out-total n
   FIELD err-total n
   FIELD exited bool
   FIELD phase phase
   FIELD code n
   FIELD start n
   FIELD seq n
   FIELD cpu-used n
   FIELD scratch-code n
   FIELD reaper-fault bool
   FIELD reaper-exited bool
   FIELD reaper-code n
   FIELD moved n
   FIELD opened n
   FIELD recorded bool
   FIELD failed str        \ the start step the host rejected; empty once started
   FIELD errno n           \ that rejection's errno, 0 where the host gives none
   FIELD label-u n
   FIELD out-path-u n
   FIELD err-path-u n
   FIELD tmp-path-u n
   FIELD sock-path-u n
   FIELD text SPAN:span<u8>  \ GT-POOL-ROW-BYTES, laid out by the -AT offsets
;STRUCTURE
HEAP GT-POOL-ROWS row

\ A row's bytes, too many for a record: its label, four paths and two tails.
0 constant GT-POOL-LABEL-AT
GT-POOL-LABEL-AT GT-FAIL-NAME-CAP + constant GT-POOL-OUT-PATH-AT
GT-POOL-OUT-PATH-AT PATH-CAP + constant GT-POOL-ERR-PATH-AT
GT-POOL-ERR-PATH-AT PATH-CAP + constant GT-POOL-TMP-PATH-AT
GT-POOL-TMP-PATH-AT PATH-CAP + constant GT-POOL-SOCK-PATH-AT
GT-POOL-SOCK-PATH-AT PATH-CAP + constant GT-POOL-OUT-TAIL-AT
GT-POOL-OUT-TAIL-AT GT-POOL-TAIL-CAP + constant GT-POOL-ERR-TAIL-AT
GT-POOL-ERR-TAIL-AT GT-POOL-TAIL-CAP + constant GT-POOL-ROW-BYTES

\ Each started row by its index, null once it retired; a start takes the
\ first null index or a new one. The poll entries are GT-POOL-FDS per index.
TYPED-VARIABLE GT-POOL-TABLE ^VEC:vector<^row>
TYPED-VARIABLE GT-POOL-PFDS ^VEC:vector<FD:pollfd>

: GT-POOL-RED# ( -- n )
   GT-POOL-REDS-VEC VEC:COUNT ;

: GT-POOL-RED-RESET ( -- )
   GT-POOL-REDS-VEC 0 VEC:RESIZE ;

\ Name-builder overflows are infra failures that can happen while children
\ are live (capture-start runs inside the pool). Route them through this
\ defer so they kill the pool like any other infra throw; it is installed to
\ GT-POOL-THROW once that word exists (below), staying a bare throw only for
\ the pre-pool build-time self-tests.
defer GT-POOL-ABORT ( n -- )
: GT-POOL-ABORT-BARE ( n -- ) throw ;
: GT-POOL-ABORT-BARE! ( -- ) [: GT-POOL-ABORT-BARE ;] is GT-POOL-ABORT ;
GT-POOL-ABORT-BARE!

: GT-POOL-NUM-C+ ( n -- ) {: c:n :}
   GT-POOL-NUM-U @ GT-POOL-NUM-CAP >= if E-STR-CAPACITY GT-POOL-ABORT then
   c GT-POOL-NUM-BUF GT-POOL-NUM-U @ + c!
   GT-POOL-NUM-U @ 1+ GT-POOL-NUM-U ! ;

: GT-POOL-NUM+ ( n -- ) {: v:n :}
   v 10 >= if v 10 / RECURSE then
   v 10 mod STR:ZERO + GT-POOL-NUM-C+ ;

: GT-POOL-NUM$ ( n -- str ) {: v:n :}
   v 0 < if E-STR-BOUNDS GT-POOL-ABORT then
   0 GT-POOL-NUM-U !
   v GT-POOL-NUM+
   GT-POOL-NUM-BUF GT-POOL-NUM-U @ >str ;

: GT-POOL-NAME-RESET ( -- )
   0 GT-POOL-NAME-U ! ;

: GT-POOL-NAME+ ( str -- ) {: s:str :}
   s STR:LEN 0 < if E-STR-BOUNDS GT-POOL-ABORT then
   GT-POOL-NAME-U @ s STR:LEN + GT-POOL-NAME-CAP > if E-STR-CAPACITY GT-POOL-ABORT then
   s STR:DATA GT-POOL-NAME-BUF GT-POOL-NAME-U @ + s STR:LEN BYTE-COPY
   GT-POOL-NAME-U @ s STR:LEN + GT-POOL-NAME-U ! ;

: GT-POOL-NAME$ ( -- str )
   GT-POOL-NAME-BUF GT-POOL-NAME-U @ >str ;

: GT-POOL-CAPTURE-NAME ( n str -- str ) {: seq:n suf:str :}
   GT-POOL-NAME-RESET
   s" pool-" GT-POOL-NAME+
   getpid GT-POOL-NUM$ GT-POOL-NAME+
   s" -" GT-POOL-NAME+
   seq GT-POOL-NUM$ GT-POOL-NAME+
   suf GT-POOL-NAME+
   GT-POOL-NAME$ ;

: GT-POOL-N ( -- n )
   GT-POOL-TABLE @ NULL-PTR = if 0 exit then  \ before the first GT-POOL-RESET
   GT-POOL-TABLE @ VEC:COUNT ;

: GT-POOL-ENTRY ( idx -- ^^row )
   IDX>N GT-POOL-TABLE @ swap VEC:AT ;

: GT-POOL-ROW ( idx -- ^row )
   GT-POOL-ENTRY @ ;

\ No row holds the index: it retired, or no start reached it.
: GT-POOL-FREE? ( idx -- bool ) {: idx:idx :}
   idx IDX>N GT-POOL-N >= if true exit then
   idx GT-POOL-ROW NULL-PTR = ;

: GT-POOL-BYTES ( idx n -- ^u8 ) {: idx:idx at:n :}
   idx GT-POOL-ROW ROW:TEXT @ at SPAN:AT ;

: GT-POOL-PID-PTR ( idx -- ^pid )
   GT-POOL-ROW ROW:PID ;

: GT-POOL-REAPER-PID-PTR ( idx -- ^pid )
   GT-POOL-ROW ROW:REAPER ;

: GT-POOL-OUT-R-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:OUT-R ;

: GT-POOL-OUT-W-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:OUT-W ;

: GT-POOL-ERR-R-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:ERR-R ;

: GT-POOL-ERR-W-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:ERR-W ;

: GT-POOL-OUT-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:OUT-U ;

: GT-POOL-ERR-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:ERR-U ;

: GT-POOL-EXITED-PTR ( idx -- ^bool )
   GT-POOL-ROW ROW:EXITED ;

: GT-POOL-WATCH-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:WATCH ;

: GT-POOL-PHASE-PTR ( idx -- ^phase )
   GT-POOL-ROW ROW:PHASE ;

: GT-POOL-PHASE! ( phase idx -- )
   GT-POOL-PHASE-PTR ! ;

: GT-POOL-PHASE? ( idx phase -- bool ) {: idx:idx p:phase :}
   idx GT-POOL-PHASE-PTR @ p PHASE:EQ ;

: GT-POOL-CODE-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:CODE ;

\ Two cells, not an rc: exit codes >= 128 stay distinct from signal deaths.
: GT-POOL-OUTCOME! ( PROCESS:status idx -- ) {: idx:idx :}
   MATCH PROCESS:status
     exited OF idx GT-POOL-CODE-PTR ! true idx GT-POOL-EXITED-PTR ! ENDOF
     signaled OF idx GT-POOL-CODE-PTR ! false idx GT-POOL-EXITED-PTR ! ENDOF
   ;MATCH ;

: GT-POOL-KIND-NAME. ( bool -- ) {: exited:bool :}
   exited if s" exit" type exit then
   s" signal" type ;

\ A start step the host rejected, with its errno where the host gave one.
: GT-POOL-REJECTED. ( str n -- ) {: step:str e:n :}
   s" start rejected at " type step type
   e 0 <= if exit then
   s" , errno " type e FMT:.INT
   s"  (" type e FS:ERRNO$ type s" )" type ;

: GT-POOL-START-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:START ;

: GT-POOL-LABEL-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:LABEL-U ;

: GT-POOL-OUT-FD-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:OUT-FD ;

: GT-POOL-ERR-FD-PTR ( idx -- ^fd )
   GT-POOL-ROW ROW:ERR-FD ;

: GT-POOL-OUT-TOTAL-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:OUT-TOTAL ;

: GT-POOL-ERR-TOTAL-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:ERR-TOTAL ;

: GT-POOL-SEQ-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:SEQ ;

\ The CPU time in ms the row's process tree had run at its last reading.
: GT-POOL-CPU-USED-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:CPU-USED ;

: GT-POOL-FAILED-PTR ( idx -- ^str )
   GT-POOL-ROW ROW:FAILED ;

: GT-POOL-ERRNO-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:ERRNO ;

: GT-POOL-OUT-PATH-BUF ( idx -- ^u8 )
   GT-POOL-OUT-PATH-AT GT-POOL-BYTES ;

: GT-POOL-ERR-PATH-BUF ( idx -- ^u8 )
   GT-POOL-ERR-PATH-AT GT-POOL-BYTES ;

: GT-POOL-OUT-PATH-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:OUT-PATH-U ;

: GT-POOL-ERR-PATH-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:ERR-PATH-U ;

: GT-POOL-TMP-PATH-BUF ( idx -- ^u8 )
   GT-POOL-TMP-PATH-AT GT-POOL-BYTES ;

: GT-POOL-TMP-PATH-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:TMP-PATH-U ;

\ The scratch directory this pool made for the row's child, empty when the
\ caller chose the child's TMPDIR (GT-POOL-ENV-TMPDIR-OWN?) or the row retired.
: GT-POOL-TMP$ ( idx -- str ) {: idx:idx :}
   idx GT-POOL-FREE? if s" " exit then
   idx GT-POOL-TMP-PATH-BUF idx GT-POOL-TMP-PATH-U-PTR @ >str ;

: GT-POOL-SOCK-PATH-BUF ( idx -- ^u8 )
   GT-POOL-SOCK-PATH-AT GT-POOL-BYTES ;

: GT-POOL-SOCK-PATH-U-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:SOCK-PATH-U ;

\ The code the last rejected removal of the row's directories threw, 0 while
\ they all went (GT-POOL-CHILD-TMP-REMOVE).
: GT-POOL-SCRATCH-CODE-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:SCRATCH-CODE ;

\ The row's reaper ended other than by the pool's SIGKILL (GT-POOL-KILL-REAPER).
: GT-POOL-REAPER-FAULT-PTR ( idx -- ^bool )
   GT-POOL-ROW ROW:REAPER-FAULT ;

\ A faulted reaper's ending: an exit status or a signal number.
: GT-POOL-REAPER-EXITED-PTR ( idx -- ^bool )
   GT-POOL-ROW ROW:REAPER-EXITED ;

: GT-POOL-REAPER-CODE-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:REAPER-CODE ;

\ How many of the row's two captures GT-POOL-RED-KEEP moved to the red directory.
: GT-POOL-MOVED-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:MOVED ;

\ How many of the row's two captures it opened, stdout first: a start the host
\ rejected may open fewer.
: GT-POOL-OPENED-PTR ( idx -- ^n )
   GT-POOL-ROW ROW:OPENED ;

\ The row's stdout capture holds a failure record line (GT-POOL-RECORD?).
: GT-POOL-RECORDED-PTR ( idx -- ^bool )
   GT-POOL-ROW ROW:RECORDED ;

\ The short directory this pool made for the row's child's sockets
\ (GT-POOL-CHILD-SOCK!), empty once the row retired.
: GT-POOL-SOCK$ ( idx -- str ) {: idx:idx :}
   idx GT-POOL-FREE? if s" " exit then
   idx GT-POOL-SOCK-PATH-BUF idx GT-POOL-SOCK-PATH-U-PTR @ >str ;

: GT-POOL-OUT-FILE$ ( idx -- str ) {: idx:idx :}
   idx GT-POOL-OUT-PATH-BUF idx GT-POOL-OUT-PATH-U-PTR @ >str ;

: GT-POOL-ERR-FILE$ ( idx -- str ) {: idx:idx :}
   idx GT-POOL-ERR-PATH-BUF idx GT-POOL-ERR-PATH-U-PTR @ >str ;

: GT-POOL-PID@ ( idx -- pid )
   GT-POOL-PID-PTR @ ;

: GT-POOL-REAPER-PID@ ( idx -- pid )
   GT-POOL-REAPER-PID-PTR @ ;

: GT-POOL-OUT-R@ ( idx -- fd )
   GT-POOL-OUT-R-PTR @ ;

: GT-POOL-ERR-R@ ( idx -- fd )
   GT-POOL-ERR-R-PTR @ ;

: GT-POOL-OUT-BUF ( idx -- ^u8 )
   GT-POOL-OUT-TAIL-AT GT-POOL-BYTES ;

: GT-POOL-ERR-BUF ( idx -- ^u8 )
   GT-POOL-ERR-TAIL-AT GT-POOL-BYTES ;

: GT-POOL-LABEL-BUF ( idx -- ^u8 )
   GT-POOL-LABEL-AT GT-POOL-BYTES ;

: GT-POOL-LABEL$ ( idx -- str ) {: idx :}
   idx GT-POOL-LABEL-BUF
   idx GT-POOL-LABEL-U-PTR @ >str ;

: GT-POOL-LABEL! ( str idx -- ) {: s:str idx :}
   s STR:LEN 0 < if E-TBL-FIELD throw then
   s STR:LEN GT-FAIL-NAME-CAP > if E-TBL-FIELD throw then
   s STR:DATA idx GT-POOL-LABEL-BUF s STR:LEN BYTE-COPY
   s STR:LEN idx GT-POOL-LABEL-U-PTR ! ;

: GT-POOL-CLOSE-FD ( ^fd -- ) {: p:^ :}
   p @ dup FD>N 0 >= if
      FD>N close
      -1 >FD p !
   else
      drop
   then ;

: GT-POOL-CLOSE-WRITES ( idx -- ) {: idx :}
   idx GT-POOL-OUT-W-PTR GT-POOL-CLOSE-FD
   idx GT-POOL-ERR-W-PTR GT-POOL-CLOSE-FD ;

: GT-POOL-CLOSE-READS ( idx -- ) {: idx :}
   idx GT-POOL-OUT-R-PTR GT-POOL-CLOSE-FD
   idx GT-POOL-ERR-R-PTR GT-POOL-CLOSE-FD ;

: GT-POOL-CLOSE-WATCH ( idx -- ) {: idx:idx :}
   idx GT-POOL-WATCH-PTR GT-POOL-CLOSE-FD ;

: GT-POOL-CLOSE-CAPTURE ( idx -- ) {: idx:idx :}
   idx GT-POOL-OUT-FD-PTR GT-POOL-CLOSE-FD
   idx GT-POOL-ERR-FD-PTR GT-POOL-CLOSE-FD ;

\ Every reaper the pool ends dies of its SIGKILL; any other ending left the
\ row unwatched, so it is named and the row fails (GT-POOL-OK?).
: GT-POOL-REAPER-ENDING ( n bool idx -- ) {: n:n exited:bool idx:idx :}
   exited 0= n PROCESS:SIGKILL = and if exit then
   s" test pool: reaper of " type idx GT-POOL-LABEL$ type
   s"  ended " type exited GT-POOL-KIND-NAME.
   s"  " type n FMT:.INT cr
   exited idx GT-POOL-REAPER-EXITED-PTR !
   n idx GT-POOL-REAPER-CODE-PTR !
   true idx GT-POOL-REAPER-FAULT-PTR ! ;

: GT-POOL-REAPER-STATUS ( PROCESS:status idx -- ) {: idx:idx :}
   MATCH PROCESS:status
     exited OF true idx GT-POOL-REAPER-ENDING ENDOF
     signaled OF false idx GT-POOL-REAPER-ENDING ENDOF
   ;MATCH ;

\ Runs while the child is unreaped: a zombie keeps its group, so only a fault
\ ends the reaper other than by this SIGKILL. A failed reaper fork leaves pid -1.
: GT-POOL-KILL-REAPER ( idx -- ) {: idx:idx :}
   idx GT-POOL-REAPER-PID@ PID>N 0 >= if
      idx GT-POOL-REAPER-PID@ PROCESS:SIGKILL PROCESS:KILL-RAW drop
      idx GT-POOL-REAPER-PID@ PROCESS:WAIT idx GT-POOL-REAPER-STATUS
      -1 >PID idx GT-POOL-REAPER-PID-PTR !
   then ;

\ The group kill below reaches the child and what it forked. What it spawned
\ leads groups of its own. A walk that throws is named and the row is ended
\ all the same: the kill has to go on whatever the process table answered.
: GT-POOL-KILL-TREE ( idx -- ) {: idx:idx :}
   idx GT-POOL-PID@ [: dup PROC-TREE:KILL-TREE ;] catch {: code:n :}
   drop
   code 0= if exit then
   s" test pool: process tree of " type idx GT-POOL-LABEL$ type
   s"  not walked, throw " type code FMT:.INT cr ;

: GT-POOL-KILL-CHILD ( idx -- ) {: idx :}
   idx GT-POOL-PID@ PID>N 0 >= if
      idx GT-POOL-KILL-TREE
      idx GT-POOL-PID@ PROCESS:SIGKILL PROC-FORK:KILL-GROUP drop
      idx GT-POOL-PID@ PROCESS:SIGKILL PROCESS:KILL-RAW drop
      idx GT-POOL-KILL-REAPER
      idx GT-POOL-PID@ PROCESS:WAIT drop
      -1 >PID idx GT-POOL-PID-PTR !
   then
   idx GT-POOL-CLOSE-WRITES
   idx GT-POOL-CLOSE-READS
   idx GT-POOL-CLOSE-WATCH
   idx GT-POOL-CLOSE-CAPTURE ;

\ Absence is tolerated: a directory is gone already when a child removed it
\ itself, and a row whose caller chose its TMPDIR never had one.
: GT-POOL-TREE-REMOVE ( str -- ) {: s:str :}
   s STR:LEN 0 <= if exit then
   s FS:EXISTS? 0= if exit then
   s FS:REMOVE-TREE ;

\ catch moves a quotation literal's input as one cell: a str crosses it
\ through this row.
: GT-POOL-TREE-TRY ( str -- str )
   dup GT-POOL-TREE-REMOVE ;

\ A removal that throws - a tree its child left with a directory it locked - is
\ named, and the code is the row's (GT-POOL-OK?): the row fails and the pool
\ goes on.
: GT-POOL-SCRATCH-REMOVE ( str idx -- ) {: s:str idx:idx :}
   s [: GT-POOL-TREE-TRY ;] catch {: code:n :}
   drop
   code 0= if exit then
   s" test pool: scratch " type s type
   s"  of " type idx GT-POOL-LABEL$ type
   s"  not removed, throw " type code FMT:.INT cr
   code idx GT-POOL-SCRATCH-CODE-PTR ! ;

\ The child's scratch and its socket directory (GT-POOL-CHILD-TMP!), once
\ nothing is left to write into them.
: GT-POOL-CHILD-TMP-REMOVE ( idx -- ) {: idx:idx :}
   idx GT-POOL-TMP$ idx GT-POOL-SCRATCH-REMOVE
   idx GT-POOL-SOCK$ idx GT-POOL-SCRATCH-REMOVE ;

\ THE SOCKET ROOT holds every spawned child's socket directory
\ (GT-POOL-CHILD-SOCK!). A pool given HB_SOCK_TMP uses that directory itself:
\ the pool that made it removes it with this process's test, and this process's
\ own sockets live there too, so this pool never registers or removes it. A
\ root of its own there would add about 27 bytes per level; postgres rejects a
\ socket path past 103 bytes on macOS.
\
\ A pool without HB_SOCK_TMP makes its root under /tmp, not TMPDIR: TMPDIR's
\ length is the caller's, and sun_path holds 103 bytes on macOS. It spells /tmp
\ canonically, since a row compares the paths it builds there with the
\ canonical ones the engine answers. It registers it once: one entry per test
\ would keep hundreds in the registry until a FS:CLEANUP-RUN. So an uncaught
\ throw or a die still removes every row's directory with the root.
\ GT-POOL-RESET removes the one before: no live row's directory is in it by
\ then.
variable GT-POOL-SOCK-ROOT-U
0 GT-POOL-SOCK-ROOT-U !

\ The root this pool made; empty when it was given one or has made none yet.
: GT-POOL-SOCK-ROOT$ ( -- str )
   GT-POOL-SOCK-ROOT-BUF GT-POOL-SOCK-ROOT-U @ >str ;

: GT-POOL-SOCK-ROOT-REMOVE ( -- )
   GT-POOL-SOCK-ROOT$ GT-POOL-TREE-REMOVE
   0 GT-POOL-SOCK-ROOT-U ! ;

: GT-POOL-SOCK-ROOT-NEW ( -- str )
   s" /tmp" SOURCE-ROOT:CANONICAL drop s" hb-sock" FS:MKTEMP-DIR-IN ;

: GT-POOL-SOCK-ROOT-MAKE ( -- str )
   s" HB_SOCK_TMP" GETENV dup STR:LEN 0 > if exit then drop
   GT-POOL-SOCK-ROOT-U @ 0 > if
      GT-POOL-SOCK-ROOT$ FS:EXISTS? if GT-POOL-SOCK-ROOT$ exit then
   then
   GT-POOL-SOCK-ROOT-NEW {: d:str :}
   d STR:DATA GT-POOL-SOCK-ROOT-BUF d STR:LEN BYTE-COPY
   d STR:LEN GT-POOL-SOCK-ROOT-U !
   GT-POOL-SOCK-ROOT$ FS:CLEANUP-TREE+
   GT-POOL-SOCK-ROOT$ ;

\ The kill below freezes a tree and SIGKILLs every member, and a process
\ SIGKILLed runs none of its own exit path: a server it was running loses what
\ only that path releases. PostgreSQL removes its SysV shared-memory segment
\ there, and nothing else ever does: the key is the data directory's inode,
\ which APFS does not hand out again, and kern.sysv.shmmni caps the segments
\ host-wide. So a root that catches SIGTERM is sent it, and the kill waits until
\ that root has exited or GT-POOL-GRACE-MS has passed. In that time the root
\ owes the pool its whole tree: a process it spawned leads a group of its own
\ and goes to init when the root exits, out of the walk's reach.
\
\ A root that does not catch SIGTERM is not sent it: the default action would
\ end it at once and leave what it spawned to init before the walk could list
\ it.

\ A read of the process table that throws is named, and the root is not asked:
\ the kill has to go on whatever the table answered.
TYPED-VARIABLE GT-POOL-CAUGHT bool
false GT-POOL-CAUGHT !

: GT-POOL-CATCHES-TERM? ( idx -- bool ) {: idx:idx :}
   false GT-POOL-CAUGHT !
   idx GT-POOL-PID@
   [: dup SIGNAL:SIGTERM PROC-TREE:CATCHES? GT-POOL-CAUGHT ! ;] catch {: code:n :}
   drop
   code 0= if GT-POOL-CAUGHT @ exit then
   s" test pool: signals of " type idx GT-POOL-LABEL$ type
   s"  not read, throw " type code FMT:.INT cr
   false ;

: GT-POOL-ASK-END ( idx -- ) {: idx:idx :}
   idx GT-POOL-PID@ PID>N 0 < if exit then
   idx GT-POOL-CATCHES-TERM? 0= if exit then
   idx GT-POOL-PID@ SIGNAL:SIGTERM PROCESS:KILL-RAW drop
   construct phase asked idx GT-POOL-PHASE! ;

\ macOS cannot watch a process that has already exited: proc-watch-open
\ answers -1 for one, and there is nothing left to wait for.
: GT-POOL-AWAIT-END ( idx n -- ) {: idx:idx deadline:n :}
   idx GT-POOL-PID@ PID>N proc-watch-open {: w:n :}
   w 0 < if exit then
   w >FD FD:POLLIN PROCESS:PFD!
   1 deadline PROCESS:LEFT-MS MS>N deadline PROCESS:POLL-RESTART drop
   w close ;

\ A row killed here is never reaped, so it never retires: its directories go
\ here, after the kill. Its TMPDIR is under the root a signalled run
\ removes anyway; the socket directory is not. Every root that catches SIGTERM
\ is asked before any row is killed, so their graces run together and beside
\ the other rows' kills.
: GT-POOL-KILL-ROW ( idx -- ) {: idx:idx :}
   idx GT-POOL-KILL-CHILD
   idx GT-POOL-CHILD-TMP-REMOVE
   construct phase killed idx GT-POOL-PHASE! ;

\ The row's tree is still to end: GT-POOL-KILL-ALL asks or kills it.
: GT-POOL-TO-END? ( idx -- bool ) {: idx:idx :}
   idx GT-POOL-FREE? if false exit then
   idx GT-POOL-PHASE-PTR @ MATCH phase
      starting OF true ENDOF
      live OF true ENDOF
      ended OF true ENDOF
      rejected OF false ENDOF
      asked OF false ENDOF
      killed OF false ENDOF
   ;MATCH ;

: GT-POOL-ASKED? ( idx -- bool ) {: idx:idx :}
   idx GT-POOL-FREE? if false exit then
   idx construct phase asked GT-POOL-PHASE? ;

: GT-POOL-KILL-ALL ( -- )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-TO-END? if i >IDX GT-POOL-ASK-END then
   loop
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-TO-END? if i >IDX GT-POOL-KILL-ROW then
   loop
   GT-POOL-GRACE-MS >MS PROCESS:DEADLINE-AT {: deadline:n :}
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-ASKED? if
         i >IDX deadline GT-POOL-AWAIT-END
         i >IDX GT-POOL-KILL-ROW
      then
   loop ;

: GT-POOL-THROW ( n -- ) {: code :}
   GT-POOL-KILL-ALL
   code throw ;

: GT-POOL-ABORT-KILL! ( -- ) [: GT-POOL-THROW ;] is GT-POOL-ABORT ;
GT-POOL-ABORT-KILL!

\ ---- a signal that stops the run ---------------------------------------------
\
\ Under the default action SIGTERM, SIGINT and SIGHUP end the pool where it
\ stands. Its reapers then kill each row's group, the rows' own children live
\ on, and nothing removes the root: the engine calls the exit hook only on its
\ own way out.
\
\ A program that is a pool from its first row to its exit - the gate - calls
\ GT-POOL-CATCH-SIGNALS before it makes its root. No Forth word runs in a
\ handler, so a signal is answered at the next GT-POOL-STEP: the signal itself
\ interrupts a step's poll, and a caller's starts run between two steps.
\
\ IT IS ASKED FOR, NOT INSTALLED BY GT-POOL-RESET. The catch lasts as long as
\ the process and only a step answers it, so a program that ran a pool and
\ went on to other work would never answer SIGTERM again.
\
\ The catch leaves a signal the process was started with ignored as it was.
TYPED-VARIABLE GT-POOL-CATCHING bool
false GT-POOL-CATCHING !

: GT-POOL-CATCH-SIGNALS ( -- )
   GT-POOL-CATCHING @ if exit then
   SIGNAL:CATCH-STOPS
   true GT-POOL-CATCHING ! ;

\ A start step the host rejected: the row, rejected, keeps the step and errno;
\ GT-POOL-STARTED turns its throw into a red row.
: GT-POOL-START-FAIL ( n str idx -- ) {: errno:n what:str idx:idx :}
   construct phase rejected idx GT-POOL-PHASE!
   what idx GT-POOL-FAILED-PTR !
   errno idx GT-POOL-ERRNO-PTR !
   E-PROC-SPAWN throw ;

: GT-POOL-PIPE ( idx -- fd fd ) {: idx:idx :}
   OS-FILE:PIPE {: r:n w:n rc:n :}
   rc 0 <> if rc negate s" pipe" idx GT-POOL-START-FAIL then
   r >FD w >FD ;

: GT-POOL-OPEN-PIPE ( ^fd ^fd idx -- ) {: rp:^ wp:^ idx:idx :}
   idx GT-POOL-PIPE {: r:fd w:fd :}
   r rp !
   w wp ! ;

: GT-POOL-CLOEXEC@ ( ^fd -- ) {: p:^ :}
   p @ FD:FD-CLOEXEC! ;

: GT-POOL-PIPES ( idx -- ) {: idx :}
   idx GT-POOL-OUT-R-PTR idx GT-POOL-OUT-W-PTR idx GT-POOL-OPEN-PIPE
   idx GT-POOL-ERR-R-PTR idx GT-POOL-ERR-W-PTR idx GT-POOL-OPEN-PIPE
   idx GT-POOL-OUT-R-PTR GT-POOL-CLOEXEC@
   idx GT-POOL-OUT-W-PTR GT-POOL-CLOEXEC@
   idx GT-POOL-ERR-R-PTR GT-POOL-CLOEXEC@
   idx GT-POOL-ERR-W-PTR GT-POOL-CLOEXEC@ ;

\ A new row is zero-filled: these are the fields whose empty value is not 0.
: GT-POOL-ROW-INIT ( ^row -- ) {: r:^ :}
   -1 >PID r ROW:PID !
   -1 >PID r ROW:REAPER !
   -1 >FD r ROW:OUT-R !
   -1 >FD r ROW:OUT-W !
   -1 >FD r ROW:ERR-R !
   -1 >FD r ROW:ERR-W !
   -1 >FD r ROW:OUT-FD !
   -1 >FD r ROW:ERR-FD !
   -1 >FD r ROW:WATCH !
   true r ROW:EXITED ! ;

: GT-POOL-DEATH-RD@ ( -- fd )
   GT-POOL-DEATH-RD @ >FD ;

\ The parent keeps WR; every row's reaper keeps RD.
: GT-POOL-DEATH-MAKE ( -- )
   GT-POOL-DEATH-MADE @ 0 <> if exit then
   PROC-FORK:DEATH-PIPE {: rd:fd wr:fd :}
   rd FD>N GT-POOL-DEATH-RD !
   wr FD>N GT-POOL-DEATH-WR !
   -1 GT-POOL-DEATH-MADE ! ;

: GT-POOL-TABLE-MAKE ( -- )
   GT-POOL-TABLE @ NULL-PTR <> if exit then
   HEAP:ALLOCATOR 0 [type] ^row VEC:NEW GT-POOL-TABLE !
   HEAP:ALLOCATOR 0 [type] FD:pollfd VEC:NEW GT-POOL-PFDS ! ;

: GT-POOL-ROW-FREE ( idx -- ) {: idx:idx :}
   idx GT-POOL-ROW ROW:TEXT @ MEM:FREE-SPAN
   idx GT-POOL-ROW GT-POOL-ROWS-RELEASE
   NULL-PTR idx GT-POOL-ENTRY ! ;

\ The rows a GT-POOL-KILL-ALL ended were never reaped: they go here.
: GT-POOL-TABLE-CLEAR ( -- )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-FREE? 0= if i >IDX GT-POOL-ROW-FREE then
   loop
   GT-POOL-TABLE @ 0 VEC:RESIZE
   GT-POOL-PFDS @ 0 VEC:RESIZE ;

\ The soft descriptor limit before the first GT-POOL-RESET raised it: a row
\ starts at it on Linux, as `bin/hb --load` alone would.
variable GT-POOL-OPEN-FILES

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
: GT-POOL-OPEN-FILES! ( -- )
   GT-POOL-OPEN-FILES @ 0= if FD-LIMIT:SOFT GT-POOL-OPEN-FILES ! then ;
[then]
HB-TARGET-WINDOWS? [if]
: GT-POOL-OPEN-FILES! ( -- ) ;
[then]

: GT-POOL-RESET ( -- )
   GT-POOL-SOCK-ROOT-REMOVE
   GT-POOL-OPEN-FILES!
   FD-LIMIT:RAISE-ALL
   GT-POOL-TABLE-MAKE
   GT-POOL-TABLE-CLEAR
   0 GT-POOL-LIVE !
   mono-ns GT-POOL-READ-AT !
   GT-POOL-DEATH-MAKE ;

\ A start takes the first index no row holds, else a new one with its poll
\ entries.
: GT-POOL-FREE-IDX ( -- idx )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-FREE? if i >IDX unloop exit then
   loop
   GT-POOL-TABLE @ VEC:PUSH drop
   GT-POOL-PFDS @ GT-POOL-N GT-POOL-FDS * VEC:RESIZE
   GT-POOL-N 1- >IDX ;

\ A record that cannot be made frees the text made for it.
: GT-POOL-ROW-RECORD ( SPAN:span<u8> -- ^row ) {: text :}
   [: GT-POOL-ROWS-NEW ;] catch {: r code:n :}
   code 0<> if text MEM:FREE-SPAN code throw then
   text r ROW:TEXT !
   r ;

\ The table holds the row only once it is whole.
: GT-POOL-ROW-NEW ( -- idx )
   GT-POOL-FREE-IDX {: idx:idx :}
   GT-POOL-ROW-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN
   GT-POOL-ROW-RECORD {: r:^ :}
   r GT-POOL-ROW-INIT
   construct phase starting r ROW:PHASE !
   r idx GT-POOL-ENTRY !
   GT-POOL-LIVE @ 1+ GT-POOL-LIVE !
   idx ;

: GT-POOL-ELAPSED-MS ( idx -- n ) {: idx :}
   mono-ns idx GT-POOL-START-PTR @ - PROCESS:NS-PER-MS / ;

: GT-POOL-PASS-LINE ( idx -- )
   {: idx :}
   s" PASS: " type
   idx GT-POOL-LABEL$ type
   s"  (" type
   idx GT-POOL-ELAPSED-MS GT-U-TYPE
   s" ms)" type cr
   idx GT-POOL-CPU-USED-PTR @ {: cpu:n :}
   cpu 0 <= if exit then
   s"   sampled CPU: " type cpu GT-U-TYPE s" ms" type cr ;

\ Empties the reading's rows, making the vectors on first use.
: GT-POOL-READ-RESET ( -- )
   GT-POOL-READ-ROWS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-ROWS !
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-PIDS !
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-NS !
   then
   GT-POOL-READ-ROWS @ 0 VEC:RESIZE
   GT-POOL-READ-PIDS @ 0 VEC:RESIZE ;

: GT-POOL-READ+ ( idx -- ) {: idx:idx :}
   idx IDX>N GT-POOL-READ-ROWS @ VEC:PUSH !
   idx GT-POOL-PID@ PID>N GT-POOL-READ-PIDS @ VEC:PUSH ! ;

: GT-POOL-READ# ( -- n )
   GT-POOL-READ-ROWS @ VEC:COUNT ;

: GT-POOL-READ-ROW ( n -- idx )
   GT-POOL-READ-ROWS @ swap VEC:AT @ >IDX ;

: GT-POOL-READ-EACH ( -- )
   GT-POOL-READ-PIDS @ 0 VEC:AT
   GT-POOL-READ-NS @ 0 VEC:AT
   GT-POOL-READ# PROC-TREE:CPU-NS-EACH ;

\ Every read row's tree, from one scan of the process table. A reading that
\ throws ends the run.
: GT-POOL-CPU-READ ( -- )
   GT-POOL-READ# 0= if exit then
   GT-POOL-READ-NS @ GT-POOL-READ# VEC:RESIZE
   [: GT-POOL-READ-EACH ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: CPU time of " type GT-POOL-READ# GT-U-TYPE
   s"  rows not read, throw " type code FMT:.INT cr
   code GT-POOL-THROW ;

\ The at-th read row's WAIT line: a CPU delta stuck at 0 is a blocked row, one
\ always growing a spinning row, a negative one a process that left the tree.
: GT-POOL-WAIT. ( n -- ) {: at:n :}
   at GT-POOL-READ-ROW {: idx:idx :}
   idx GT-POOL-CPU-USED-PTR @ {: was:n :}
   GT-POOL-READ-NS @ at VEC:AT @ PROCESS:NS-PER-MS / {: cur:n :}
   cur idx GT-POOL-CPU-USED-PTR !
   s" WAIT: " type
   idx GT-POOL-LABEL$ type
   s"  (" type idx GT-POOL-ELAPSED-MS GT-U-TYPE
   s"  ms, cpu " type cur GT-U-TYPE
   s"  ms, " type cur was - {: d:n :}
   d 0 >= if $2B emit then d FMT:.INT
   s"  ms)" type cr ;

: GT-POOL-READ-DUE ( idx -- ) {: idx:idx :}
   idx GT-POOL-FREE? if exit then
   idx GT-POOL-ELAPSED-MS GT-HEARTBEAT-MS < if exit then
   idx GT-POOL-READ+ ;

: GT-POOL-BEAT? ( -- bool )
   mono-ns GT-POOL-READ-AT @ - PROCESS:NS-PER-MS /
   GT-HEARTBEAT-MS >= ;

: GT-POOL-LINE$ ( str str -- ) {: name:str val:str :}
   name type s" : " type val type cr ;

: GT-POOL-N-TYPE ( n -- ) {: val:n :}
   val 0 < if $2D emit val negate GT-U-TYPE exit then
   val GT-U-TYPE ;

: GT-POOL-LINE-N ( str n -- ) {: name:str val:n :}
   name type s" : " type val GT-POOL-N-TYPE cr ;

: GT-POOL-LINE-FD ( str fd -- ) {: name:str val:fd :}
   name type s" : " type val FD>N GT-POOL-N-TYPE cr ;

: GT-POOL-SPAWN-FAIL. ( idx str -- ) {: idx:idx path:str :}
   s" FAIL: test pool spawn" type cr
   s" test" idx GT-POOL-LABEL$ GT-POOL-LINE$
   s" path" path GT-POOL-LINE$
   s" errno" PROCESS:ERRNO GT-POOL-LINE-N
   s" argv-count" PROC-ARGV-N @ COUNT>N GT-POOL-LINE-N
   s" env-count" PROC-ENV-N @ COUNT>N GT-POOL-LINE-N
   s" pool-live" GT-POOL-LIVE @ GT-POOL-LINE-N
   s" stdout-fd" idx GT-POOL-OUT-W-PTR @ GT-POOL-LINE-FD
   s" stderr-fd" idx GT-POOL-ERR-W-PTR @ GT-POOL-LINE-FD ;

: GT-POOL-SPAWN-REAPER! ( idx -- idx ) {: idx:idx :}
   GT-POOL-DEATH-RD@ idx GT-POOL-PID@ PROC-FORK:SPAWN-REAPER
   idx GT-POOL-REAPER-PID-PTR !
   idx ;

\ A row whose reaper the host would not fork is red, its child's tree killed
\ (GT-POOL-START-RED). The engine's fork answers -1 without the errno.
: GT-POOL-ARM-SPAWN-REAPER ( idx -- ) {: idx:idx :}
   idx [: GT-POOL-SPAWN-REAPER! ;] catch {: code:n :}
   drop
   code 0<> if 0 s" reaper fork" idx GT-POOL-START-FAIL then ;

\ macOS rejects a watch on a process that has already exited (ESRCH): that row
\ has ended.
: GT-POOL-WATCH-OPEN ( idx -- ) {: idx:idx :}
   idx GT-POOL-PID@ PID>N proc-watch-open {: w:n :}
   w 0 >= if w >FD idx GT-POOL-WATCH-PTR ! exit then
   w PROCESS:ESRCH# negate = if
      construct phase ended idx GT-POOL-PHASE! exit
   then
   w negate s" process watch" idx GT-POOL-START-FAIL ;

: GT-POOL-LAUNCH ( idx str fd -- idx str fd ) {: idx:idx path:str stdin:fd :}
   path PROC-ARGV-PREPARE {: pathz:^ argv:^ :}
   PROC-ENV-PREPARE {: envp:^ :}
   pathz dup ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   argv PROCESS:ARGV-ROWS
   envp PROCESS:ENV-ROWS
   stdin FD>N 0 >= if 0 >FD stdin PROCESS:FD then
   1 >FD idx GT-POOL-OUT-W-PTR @ PROCESS:FD
   2 >FD idx GT-POOL-ERR-W-PTR @ PROCESS:FD
   GT-POOL-OPEN-FILES @ PROCESS:OPEN-FILES-LIMIT
   PROCESS:SPAWN idx GT-POOL-PID-PTR !
   idx path stdin ;

: GT-POOL-SPAWN-FD ( idx str fd -- ) {: idx:idx path:str stdin:fd :}
   path PROC-ARGV-CHECK-PATH
   idx path stdin [: GT-POOL-LAUNCH ;] catch {: code:n :}
   drop drop drop
   code 0<> if
      idx path GT-POOL-SPAWN-FAIL.
      PROC-ARGV-ENV-RESET
      PROCESS:ERRNO s" spawn" idx GT-POOL-START-FAIL
   then
   PROC-ARGV-ENV-RESET
   idx GT-POOL-WATCH-OPEN
   idx GT-POOL-CLOSE-WRITES
   idx GT-POOL-ARM-SPAWN-REAPER ;

: GT-POOL-SPAWN ( idx str -- )
   -1 >FD GT-POOL-SPAWN-FD ;

: GT-POOL-STREAM-FILE-FD-PTR ( idx n -- ^fd ) {: idx:idx stream:n :}
   stream 0= if idx GT-POOL-OUT-FD-PTR exit then
   idx GT-POOL-ERR-FD-PTR ;

: GT-POOL-STREAM-TOTAL-PTR ( idx n -- ^n ) {: idx:idx stream:n :}
   stream 0= if idx GT-POOL-OUT-TOTAL-PTR exit then
   idx GT-POOL-ERR-TOTAL-PTR ;

: GT-POOL-STREAM-FILE$ ( idx n -- str ) {: idx:idx stream:n :}
   stream 0= if idx GT-POOL-OUT-FILE$ exit then
   idx GT-POOL-ERR-FILE$ ;

: GT-POOL-STREAM-SUFFIX$ ( n -- str ) {: stream:n :}
   stream 0= if s" -out.log" exit then
   s" -err.log" ;

: GT-POOL-STREAM-PATH-BUF ( idx n -- ^u8 ) {: idx:idx stream:n :}
   stream 0= if idx GT-POOL-OUT-PATH-BUF exit then
   idx GT-POOL-ERR-PATH-BUF ;

: GT-POOL-STREAM-PATH-U-PTR ( idx n -- ^n ) {: idx:idx stream:n :}
   stream 0= if idx GT-POOL-OUT-PATH-U-PTR exit then
   idx GT-POOL-ERR-PATH-U-PTR ;

\ The path is copied out because the task's next temp reuses the span.
: GT-POOL-TEMP-DIR$ ( str ^u8 ^n -- str )
   {: pre:str buf:^ up:^ :}
   up @ 0 > if buf up @ >str exit then
   pre FS:MKTEMP-DIR {: d:str :}
   d STR:DATA buf d STR:LEN BYTE-COPY d STR:LEN up !
   buf up @ >str ;

\ Suite-less pool users get one capture directory so parallel runs sharing
\ TMPDIR cannot clobber each other's capture files.
: GT-POOL-FALLBACK-ROOT$ ( -- str )
   s" hb-pool" GT-POOL-FALLBACK-BUF GT-POOL-FALLBACK-U
   GT-POOL-TEMP-DIR$ ;

: GT-POOL-CAPTURE-ROOT$ ( -- str )
   GT-ROOT-U @ 0 > if GT-ROOT exit then
   GT-POOL-FALLBACK-ROOT$ ;

\ The fallback root belongs to the process, not to one pool: every pool a
\ suite-less user runs captures into the same directory until a drain removes
\ it. A suite's root is the runner's, so this exits when there is one. Clearing
\ the memo is what lets a later pool in the same process capture again: it
\ makes a fresh root, where a stale memo would open the captures under a
\ removed directory (E-FS-OPEN).
: GT-POOL-FALLBACK-REMOVE ( -- )
   GT-ROOT-U @ 0 > if exit then
   GT-POOL-FALLBACK-U @ 0 <= if exit then
   GT-POOL-FALLBACK-BUF GT-POOL-FALLBACK-U @ >str FS:EXISTS? if
      GT-POOL-FALLBACK-BUF GT-POOL-FALLBACK-U @ >str FS:REMOVE-TREE
   then
   0 GT-POOL-FALLBACK-U ! ;

: GT-POOL-CAPTURE-PATH! ( idx n -- ) {: idx:idx stream:n :}
   GT-POOL-CAPTURE-ROOT$
   idx GT-POOL-SEQ-PTR @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   idx stream GT-POOL-STREAM-PATH-BUF FS:JOIN-PATH
   idx stream GT-POOL-STREAM-PATH-U-PTR ! ;

: GT-POOL-CAPTURE-OPEN-FD ( str idx -- fd ) {: ps:str idx:idx :}
   ps FS:>PATHZ FS:O-WRONLY FS:O-CREAT or FS:O-TRUNC or FS:MODE-0644 open {: raw:n :}
   raw 0 < if FS:ERRNO s" capture open" idx GT-POOL-START-FAIL then
   raw >FD ;

: GT-POOL-CAPTURE-FD! ( idx n -- ) {: idx:idx stream:n :}
   idx stream GT-POOL-STREAM-FILE$ idx GT-POOL-CAPTURE-OPEN-FD {: fd:fd :}
   fd FD:FD-CLOEXEC!
   fd idx stream GT-POOL-STREAM-FILE-FD-PTR !
   stream 1+ idx GT-POOL-OPENED-PTR ! ;

: GT-POOL-CAPTURE-START ( idx -- ) {: idx:idx :}
   GT-POOL-SEQ @ 1+ GT-POOL-SEQ !
   GT-POOL-SEQ @ idx GT-POOL-SEQ-PTR !
   idx 0 GT-POOL-CAPTURE-PATH!
   idx 1 GT-POOL-CAPTURE-PATH!
   idx 0 GT-POOL-CAPTURE-FD!
   idx 1 GT-POOL-CAPTURE-FD! ;

\ PROC-ENV-SET, not PROC-ENV+, because the caller has already inherited its
\ environment into the table and an inherited TMPDIR has to be replaced rather
\ than shadowed.
\
\ A TMPDIR row already in the caller's table is one of two things: the copy
\ from this process's own environment, which is the pool's to replace, or a
\ value the caller chose for its child - a scratch root the caller owns and
\ reaps - which stays, and then the row gets no directory at all. A set
\ TMPDIR is no private root by itself: macOS hands every process the same
\ per-user one, which this process's own copy names.
: GT-POOL-ENV-TMPDIR-OWN? ( -- bool )
   s" TMPDIR=" {: k:str :}
   s" TMPDIR" PROC-ENV-NAME-IDX {: i:n :}
   i 0 < if false exit then
   i >IDX PROC-ENV-SLOT @ {: z:^ :}
   z k STR:LEN BYTE+ z ZLEN k STR:LEN - >str
   s" TMPDIR" GETENV STR:= 0= ;

: GT-POOL-DIR-TRY ( str -- str )
   dup FS:MAKE-DIR ;

\ The code making the row's socket directory threw, 0 once it is made.
: GT-POOL-SOCK-MAKE ( idx -- n )
   {: idx:idx :}
   idx GT-POOL-SOCK$ [: GT-POOL-DIR-TRY ;] catch {: code:n :}
   drop code ;

: GT-POOL-SOCK-TAKEN? ( idx n -- bool )
   {: idx:idx code:n :}
   code 0= if false exit then
   idx GT-POOL-SOCK$ FS:EXISTS? ;

\ The row's socket path as `<root>/<seq>-<k>`; an overflow clears the length
\ first, as the abort's kill would remove the taken directory it names.
: GT-POOL-SOCK-SUFFIX! ( idx n n -- )
   {: idx:idx u:n k:n :}
   k GT-POOL-NUM$ {: kn:str :}
   u kn STR:LEN + 1+ PATH-CAP > if
      0 idx GT-POOL-SOCK-PATH-U-PTR !
      E-STR-CAPACITY GT-POOL-ABORT
   then
   [char] - idx GT-POOL-SOCK-PATH-BUF u + c!
   kn STR:DATA idx GT-POOL-SOCK-PATH-BUF u + 1+ kn STR:LEN BYTE-COPY
   u kn STR:LEN + 1+ idx GT-POOL-SOCK-PATH-U-PTR ! ;

\ The code the last try threw, 0 once a directory is made.
: GT-POOL-SOCK-MAKE-FREE ( idx -- n )
   {: idx:idx :}
   idx GT-POOL-SOCK-PATH-U-PTR @ {: u:n :}
   idx GT-POOL-SOCK-MAKE
   GT-POOL-SOCK-TRIES 1+ 1 ?do
      idx over GT-POOL-SOCK-TAKEN? 0= if unloop exit then
      drop
      idx u i GT-POOL-SOCK-SUFFIX!
      idx GT-POOL-SOCK-MAKE
   loop ;

\ EACH SPAWNED CHILD ALSO GETS A SHORT DIRECTORY FOR ITS SOCKETS. Every spawned
\ row gets one, whoever owns its TMPDIR: the value inherited in its place
\ would name this process's own, which a sibling may be using.
: GT-POOL-CHILD-SOCK! ( idx -- )
   {: idx:idx :}
   GT-POOL-SOCK-ROOT-MAKE idx GT-POOL-SEQ-PTR @ GT-POOL-NUM$
   idx GT-POOL-SOCK-PATH-BUF FS:JOIN-PATH idx GT-POOL-SOCK-PATH-U-PTR !
   idx GT-POOL-SOCK-MAKE-FREE {: code:n :}
   code 0 <> if
      s" test pool: socket directory " type idx GT-POOL-SOCK$ type
      s"  not made, throw " type code FMT:.INT cr
      0 idx GT-POOL-SOCK-PATH-U-PTR !
      code throw
   then
   s" HB_SOCK_TMP" idx GT-POOL-SOCK$ PROC-ENV-SET ;

: GT-POOL-CHILD-TMP! ( idx -- ) {: idx:idx :}
   idx GT-POOL-CHILD-SOCK!
   GT-POOL-ENV-TMPDIR-OWN? if 0 idx GT-POOL-TMP-PATH-U-PTR ! exit then
   GT-POOL-CAPTURE-ROOT$
   idx GT-POOL-SEQ-PTR @ s" -tmp" GT-POOL-CAPTURE-NAME
   idx GT-POOL-TMP-PATH-BUF FS:JOIN-PATH idx GT-POOL-TMP-PATH-U-PTR !
   idx GT-POOL-TMP$ FS:MAKE-DIRS
   s" TMPDIR" idx GT-POOL-TMP$ PROC-ENV-SET ;

\ The one place a row leaves the live set. The child's scratch goes here,
\ after the kill, so nothing is still writing into it.
: GT-POOL-RETIRE ( idx -- ) {: idx:idx :}
   idx GT-POOL-CHILD-TMP-REMOVE
   GT-POOL-LIVE @ 1- GT-POOL-LIVE ! ;

: GT-POOL-RED-REC ( n -- ^gt-pool-red )
   GT-POOL-REDS-VEC swap VEC:AT ;

: GT-POOL-RED-LABEL-BUF ( n -- ^u8 )
   GT-POOL-RED-REC GT--POOL--RED:LABEL SPAN:$ STR:DATA ;

: GT-POOL-RED-LABEL-U-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:LABEL-U ;

: GT-POOL-RED-EXITED-PTR ( n -- ^bool )
   GT-POOL-RED-REC GT--POOL--RED:EXITED ;

: GT-POOL-RED-CODE-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:CODE ;

: GT-POOL-RED-SEQ-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:SEQ ;

: GT-POOL-RED-SCRATCH-CODE-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:SCRATCH-CODE ;

: GT-POOL-RED-REAPER-FAULT-PTR ( n -- ^bool )
   GT-POOL-RED-REC GT--POOL--RED:REAPER-FAULT ;

: GT-POOL-RED-REAPER-EXITED-PTR ( n -- ^bool )
   GT-POOL-RED-REC GT--POOL--RED:REAPER-EXITED ;

: GT-POOL-RED-REAPER-CODE-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:REAPER-CODE ;

: GT-POOL-RED-MOVED-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:MOVED ;

: GT-POOL-RED-OPENED-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:OPENED ;

: GT-POOL-RED-RECORDED-PTR ( n -- ^bool )
   GT-POOL-RED-REC GT--POOL--RED:RECORDED ;

: GT-POOL-RED-FAILED-PTR ( n -- ^str )
   GT-POOL-RED-REC GT--POOL--RED:FAILED ;

: GT-POOL-RED-ERRNO-PTR ( n -- ^n )
   GT-POOL-RED-REC GT--POOL--RED:ERRNO ;

: GT-POOL-RED-LABEL$ ( n -- str ) {: i:n :}
   i GT-POOL-RED-LABEL-BUF i GT-POOL-RED-LABEL-U-PTR @ >str ;

\ A red test's captures move here, out of the capture root the cleanup removes;
\ nothing registers this directory for cleanup, so the logs outlive the process.
: GT-POOL-RED-DIR$ ( -- str )
   s" habu-red" GT-POOL-RED-DIR-BUF GT-POOL-RED-DIR-U
   GT-POOL-TEMP-DIR$ ;

: GT-POOL-RED-MOVE ( idx n -- ) {: idx:idx stream:n :}
   GT-POOL-RED-DIR$
   idx GT-POOL-SEQ-PTR @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   GT-POOL-RED-PATH-BUF FS:JOIN-PATH {: u:n :}
   idx stream GT-POOL-STREAM-FILE$ GT-POOL-RED-PATH-BUF u >str FS:RENAME-FILE
   GT-POOL-RED-PATH-BUF idx stream GT-POOL-STREAM-PATH-BUF u BYTE-COPY
   u idx stream GT-POOL-STREAM-PATH-U-PTR !
   stream 1+ idx GT-POOL-MOVED-PTR ! ;

\ A moved capture lies in the red directory, whose path its move memoised; an
\ unmoved one lies in the capture root, which the cleanup removes after this.
: GT-POOL-RED-STREAM$ ( n n -- str ) {: i:n stream:n :}
   stream i GT-POOL-RED-MOVED-PTR @ < if GT-POOL-RED-DIR$ else GT-POOL-CAPTURE-ROOT$ then
   i GT-POOL-RED-SEQ-PTR @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   GT-POOL-RED-PATH-BUF FS:JOIN-PATH GT-POOL-RED-PATH-U !
   GT-POOL-RED-PATH-BUF GT-POOL-RED-PATH-U @ >str ;

: GT-POOL-RED-OUT$ ( n -- str )
   0 GT-POOL-RED-STREAM$ ;

: GT-POOL-RED-ERR$ ( n -- str )
   1 GT-POOL-RED-STREAM$ ;

: GT-POOL-RED-COPY$ ( str ^u8 ^n n -- ) {: s:str dst:^ up:^ cap:n :}
   s STR:LEN 0 < if E-TBL-FIELD throw then
   s STR:LEN cap > if E-TBL-FIELD throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN up ! ;

: GT-POOL-RED-STORE ( n idx -- ) {: i:n idx:idx :}
   idx GT-POOL-LABEL$ i GT-POOL-RED-LABEL-BUF i GT-POOL-RED-LABEL-U-PTR GT-FAIL-NAME-CAP GT-POOL-RED-COPY$
   idx GT-POOL-EXITED-PTR @ i GT-POOL-RED-EXITED-PTR !
   idx GT-POOL-CODE-PTR @ i GT-POOL-RED-CODE-PTR !
   idx GT-POOL-SCRATCH-CODE-PTR @ i GT-POOL-RED-SCRATCH-CODE-PTR !
   idx GT-POOL-REAPER-FAULT-PTR @ i GT-POOL-RED-REAPER-FAULT-PTR !
   idx GT-POOL-REAPER-EXITED-PTR @ i GT-POOL-RED-REAPER-EXITED-PTR !
   idx GT-POOL-REAPER-CODE-PTR @ i GT-POOL-RED-REAPER-CODE-PTR !
   idx GT-POOL-SEQ-PTR @ i GT-POOL-RED-SEQ-PTR !
   idx GT-POOL-MOVED-PTR @ i GT-POOL-RED-MOVED-PTR !
   idx GT-POOL-OPENED-PTR @ i GT-POOL-RED-OPENED-PTR !
   idx GT-POOL-RECORDED-PTR @ i GT-POOL-RED-RECORDED-PTR !
   idx GT-POOL-FAILED-PTR @ i GT-POOL-RED-FAILED-PTR !
   idx GT-POOL-ERRNO-PTR @ i GT-POOL-RED-ERRNO-PTR ! ;

: GT-POOL-RED+ ( idx -- ) {: idx:idx :}
   GT-POOL-RED#
   GT-POOL-REDS-VEC VEC:PUSH drop
   idx GT-POOL-RED-STORE ;

: GT-POOL-RED-FIND-SEQ ( n -- n ) {: seq:n :}
   0 begin dup GT-POOL-RED# < while
      dup GT-POOL-RED-SEQ-PTR @ seq = if exit then
      1+
   repeat drop
   -1 ;

: GT-POOL-RED-REAPER-LINE ( n -- ) {: i:n :}
   i GT-POOL-RED-REAPER-FAULT-PTR @ 0= if exit then
   s"  reaper-kind=" type
   i GT-POOL-RED-REAPER-EXITED-PTR @ GT-POOL-KIND-NAME.
   s"  reaper-code=" type
   i GT-POOL-RED-REAPER-CODE-PTR @ GT-POOL-N-TYPE ;

: GT-POOL-RED-OUTCOME ( n -- ) {: i:n :}
   i GT-POOL-RED-FAILED-PTR @ {: step:str :}
   step STR:LEN 0 > if
      s"  " type step i GT-POOL-RED-ERRNO-PTR @ GT-POOL-REJECTED. exit
   then
   s"  kind=" type
   i GT-POOL-RED-EXITED-PTR @ GT-POOL-KIND-NAME.
   s"  code=" type i GT-POOL-RED-CODE-PTR @ GT-POOL-N-TYPE ;

: GT-POOL-RED-CAPTURES ( n -- ) {: i:n :}
   i GT-POOL-RED-OPENED-PTR @ {: n:n :}
   n 0 > if s"  out=" type i GT-POOL-RED-OUT$ type then
   n 1 > if s"  err=" type i GT-POOL-RED-ERR$ type then ;

: GT-POOL-RED-LINE ( n -- ) {: i:n :}
   s" RED: " type i GT-POOL-RED-LABEL$ type
   i GT-POOL-RED-OUTCOME
   i GT-POOL-RED-RECORDED-PTR @ if s"  record=" type TREC-TAG$ type then
   i GT-POOL-RED-REAPER-LINE
   i GT-POOL-RED-CAPTURES
   i GT-POOL-RED-SCRATCH-CODE-PTR @ 0<> if
      s"  scratch=" type i GT-POOL-RED-SCRATCH-CODE-PTR @ GT-POOL-N-TYPE
   then
   cr ;

: GT-POOL-RED-REPORT ( -- )
   GT-POOL-RED# 0= if exit then
   s" red tests: " type GT-POOL-RED# GT-POOL-N-TYPE cr
   0 begin dup GT-POOL-RED# < while
      dup GT-POOL-RED-LINE
      1+
   repeat drop ;

\ The label comes first, so a start the host rejects reports its row.
: GT-POOL-OPEN-ROW ( str idx -- ) {: label:str idx :}
   label idx GT-POOL-LABEL!
   mono-ns idx GT-POOL-START-PTR !
   idx GT-POOL-CAPTURE-START
   idx GT-POOL-PIPES ;

: GT-POOL-START-ROW ( str str idx -- ) {: path:str label:str idx :}
   label idx GT-POOL-OPEN-ROW
   idx GT-POOL-CHILD-TMP!
   idx path GT-POOL-SPAWN ;

\ Up to 4096 bytes go into the new pipe in one write, which cannot block: Linux
\ makes a pipe at least that big. The write end closes before a fork copies it.
4096 constant GT-POOL-STDIN-CAP

: GT-POOL-FEED-STDIN ( fd str -- ) {: w:fd bytes:str :}
   bytes STR:LEN GT-POOL-STDIN-CAP > if E-TBL-BOUNDS GT-POOL-THROW then
   bytes STR:LEN 0 > if
      w FD>N bytes write bytes STR:LEN <> if
         E-PROC-OUTPUT GT-POOL-THROW
      then
   then
   w FD>N close ;

: GT-POOL-SPAWN-STDIN ( idx str fd -- ) {: idx:idx path:str r:fd :}
   [: idx path r GT-POOL-SPAWN-FD ;] catch {: code:n :}
   r FD>N close
   code 0<> if code throw then ;

: GT-POOL-START-STDIN-ROW ( str str str idx -- )
   {: path:str label:str bytes:str idx :}
   label idx GT-POOL-OPEN-ROW
   idx GT-POOL-CHILD-TMP!
   idx GT-POOL-PIPE {: r:fd w:fd :}
   r FD:FD-CLOEXEC!
   w bytes GT-POOL-FEED-STDIN
   idx path r GT-POOL-SPAWN-STDIN ;

\ An entry runs from 0 to GT-POOL-N * GT-POOL-FDS - 1; nothing checks it.
: GT-POOL-PFD-SLOT ( idx -- ^FD:pollfd )
   IDX>N GT-POOL-PFDS @ swap VEC:AT ;

: GT-POOL-PFD! ( fd n idx -- ) {: fd events idx :}
   fd events FD:>POLLFD idx GT-POOL-PFD-SLOT ! ;

: GT-POOL-PFD-REVENTS ( idx -- n )
   GT-POOL-PFD-SLOT @ FD:REVENTS ;

: GT-POOL-OUT-SLOT ( idx -- idx )
   IDX>N GT-POOL-FDS * >IDX ;

: GT-POOL-ERR-SLOT ( idx -- idx )
   IDX>N GT-POOL-FDS * 1+ >IDX ;

: GT-POOL-WATCH-SLOT ( idx -- idx )
   IDX>N GT-POOL-FDS * 2 + >IDX ;

: GT-POOL-POLL-ROW ( idx -- ) {: idx :}
   idx GT-POOL-FREE? if
      -1 >FD 0 idx GT-POOL-OUT-SLOT GT-POOL-PFD!
      -1 >FD 0 idx GT-POOL-ERR-SLOT GT-POOL-PFD!
      -1 >FD 0 idx GT-POOL-WATCH-SLOT GT-POOL-PFD!
      exit
   then
   idx GT-POOL-OUT-R@ FD:POLLIN idx GT-POOL-OUT-SLOT GT-POOL-PFD!
   idx GT-POOL-ERR-R@ FD:POLLIN idx GT-POOL-ERR-SLOT GT-POOL-PFD!
   idx GT-POOL-WATCH-PTR @ FD:POLLIN idx GT-POOL-WATCH-SLOT GT-POOL-PFD! ;

: GT-POOL-POLL-BUILD ( -- )
   GT-POOL-N 0 ?do i >IDX GT-POOL-POLL-ROW loop ;

\ poll(2) is the one wait SA_RESTART never restarts, so a caught signal ends
\ it with -EINTR: nothing failed and no descriptor is ready.
: GT-POOL-POLL ( -- n )
   GT-POOL-POLL-BUILD
   GT-POOL-PFDS @ 0 VEC:AT GT-POOL-N GT-POOL-FDS * GT-POOL-POLL-MS poll
   {: rc :}
   rc FD:EINTR# negate = if 0 exit then
   rc 0 < if E-PROC-OUTPUT GT-POOL-THROW then
   rc ;

: GT-POOL-STREAM-FD-PTR ( idx n -- ^fd ) {: idx stream :}
   stream 0= if idx GT-POOL-OUT-R-PTR exit then
   idx GT-POOL-ERR-R-PTR ;

: GT-POOL-STREAM-U-PTR ( idx n -- ^n ) {: idx stream :}
   stream 0= if idx GT-POOL-OUT-U-PTR exit then
   idx GT-POOL-ERR-U-PTR ;

: GT-POOL-STREAM-BUF ( idx n -- ^u8 ) {: idx stream :}
   stream 0= if idx GT-POOL-OUT-BUF exit then
   idx GT-POOL-ERR-BUF ;

: GT-POOL-FILE-WRITE ( fd str -- ) {: fd:fd s:str :}
   0 GT-POOL-WR-OFF !
   begin GT-POOL-WR-OFF @ s STR:LEN < while
      fd FD>N s STR:DATA GT-POOL-WR-OFF @ + s STR:LEN GT-POOL-WR-OFF @ - >str write GT-POOL-WR !
      GT-POOL-WR @ 0 <= if E-FS-IO GT-POOL-THROW then
      GT-POOL-WR @ s STR:LEN GT-POOL-WR-OFF @ - > if E-FS-IO GT-POOL-THROW then
      GT-POOL-WR-OFF @ GT-POOL-WR @ + GT-POOL-WR-OFF !
   repeat ;

: GT-POOL-TAIL+ ( idx n str -- ) {: idx:idx stream:n s:str :}
   idx stream GT-POOL-STREAM-U-PTR {: up:^ :}
   idx stream GT-POOL-STREAM-BUF {: buf:^ :}
   GT-POOL-TAIL-CAP {: cap:n :}
   s STR:LEN cap >= if
      s STR:DATA s STR:LEN cap - + buf cap BYTE-COPY
      cap up !
      exit
   then
   up @ s STR:LEN + cap > if
      up @ s STR:LEN + cap - {: shift:n :}
      buf shift + buf up @ shift - BYTE-COPY
      up @ shift - up !
   then
   s STR:DATA buf up @ + s STR:LEN BYTE-COPY
   up @ s STR:LEN + up ! ;

: GT-POOL-READ-STREAM ( idx n -- ) {: idx:idx stream:n :}
   idx stream GT-POOL-STREAM-FD-PTR {: fdp:^ :}
   fdp @ FD>N GT-POOL-CHUNK GT-POOL-CHUNK-CAP SPAN:MAKE read GT-POOL-RD !
   GT-POOL-RD @ 0 < if E-PROC-OUTPUT GT-POOL-THROW then
   GT-POOL-RD @ GT-POOL-CHUNK-CAP > if E-PROC-OUTPUT GT-POOL-THROW then
   GT-POOL-RD @ 0= if fdp GT-POOL-CLOSE-FD exit then
   idx stream GT-POOL-STREAM-FILE-FD-PTR @ GT-POOL-CHUNK GT-POOL-RD @ >str GT-POOL-FILE-WRITE
   idx stream GT-POOL-CHUNK GT-POOL-RD @ >str GT-POOL-TAIL+
   idx stream GT-POOL-STREAM-TOTAL-PTR {: tp:^ :}
   tp @ GT-POOL-RD @ + tp ! ;

: GT-POOL-DRAIN-ROW ( idx -- ) {: idx :}
   idx GT-POOL-OUT-SLOT GT-POOL-PFD-REVENTS 0 <> if idx 0 GT-POOL-READ-STREAM then
   idx GT-POOL-ERR-SLOT GT-POOL-PFD-REVENTS 0 <> if idx 1 GT-POOL-READ-STREAM then
   idx GT-POOL-WATCH-SLOT GT-POOL-PFD-REVENTS 0 <> if
      construct phase ended idx GT-POOL-PHASE!
   then ;

: GT-POOL-READY-NOW? ( idx n -- bool ) {: idx:idx stream:n :}
   idx stream GT-POOL-STREAM-FD-PTR @ {: fd:fd :}
   fd FD>N 0 < if false exit then
   idx IDX>N GT-POOL-FDS * stream + >IDX {: ps:idx :}
   fd FD:POLLIN ps GT-POOL-PFD!
   begin ps GT-POOL-PFD-SLOT 1 0 poll dup FD:EINTR# negate = while drop repeat
   {: rc:n :}
   rc 0 < if E-PROC-OUTPUT GT-POOL-THROW then
   rc 0 > ;

: GT-POOL-READ-NOW ( idx n -- ) {: idx:idx stream:n :}
   idx stream GT-POOL-READY-NOW? if idx stream GT-POOL-READ-STREAM then ;

: GT-POOL-DRAIN-NOW ( idx n -- ) {: idx:idx stream:n :}
   begin idx stream GT-POOL-READY-NOW? while
      idx stream GT-POOL-READ-STREAM
   repeat ;

: GT-POOL-CAPTURE-DONE? ( idx -- bool ) {: idx :}
   idx GT-POOL-OUT-R@ FD>N 0 < idx GT-POOL-ERR-R@ FD>N 0 < and ;

\ How much of a record's tag and its tab the stdout line read so far starts
\ with; -1 once the line cannot be a record.
variable GT-POOL-SCAN-AT

: GT-POOL-SCAN-WANT ( n -- n ) {: at:n :}
   at TREC-TAG$ STR:LEN = if STR:TAB exit then
   TREC-TAG$ STR:DATA at + c@ ;

\ True at the tab that ends a record's tag at the start of a line.
: GT-POOL-SCAN-C ( n -- bool ) {: c:n :}
   c STR:LF = if 0 GT-POOL-SCAN-AT ! false exit then
   GT-POOL-SCAN-AT @ {: at:n :}
   at 0 < if false exit then
   at GT-POOL-SCAN-WANT c <> if -1 GT-POOL-SCAN-AT ! false exit then
   at 1+ GT-POOL-SCAN-AT !
   at TREC-TAG$ STR:LEN = ;

: GT-POOL-SCAN-CHUNK ( n -- bool ) {: u:n :}
   u 0 ?do
      GT-POOL-CHUNK i + c@ GT-POOL-SCAN-C if true unloop exit then
   loop
   false ;

\ Leaves GT-POOL-RD at the last read's answer, negative for a failed read.
: GT-POOL-SCAN-FD ( n -- bool ) {: fd:n :}
   0 GT-POOL-SCAN-AT !
   begin
      fd GT-POOL-CHUNK GT-POOL-CHUNK-CAP SPAN:MAKE read GT-POOL-RD !
      GT-POOL-RD @ 0 >
   while
      GT-POOL-RD @ GT-POOL-SCAN-CHUNK if true exit then
   repeat
   false ;

: GT-POOL-RECORD? ( idx -- bool ) {: idx:idx :}
   idx GT-POOL-OUT-FILE$ FS:>PATHZ
   FS:O-RDONLY FS:MODE-0644 open {: fd:n :}
   fd 0 < if E-FS-OPEN GT-POOL-THROW then
   fd GT-POOL-SCAN-FD {: found:bool :}
   fd close
   GT-POOL-RD @ 0 < if E-FS-IO GT-POOL-THROW then
   found ;

: GT-POOL-OK? ( idx -- bool ) {: idx :}
   idx GT-POOL-EXITED-PTR @
   idx GT-POOL-CODE-PTR @ 0= and
   idx GT-POOL-RECORDED-PTR @ 0= and
   idx GT-POOL-SCRATCH-CODE-PTR @ 0= and
   idx GT-POOL-REAPER-FAULT-PTR @ 0= and
   idx construct phase rejected GT-POOL-PHASE? 0= and ;

: GT-POOL-TRUNC-LINE ( idx n -- ) {: idx:idx stream:n :}
   idx stream GT-POOL-STREAM-TOTAL-PTR @ idx stream GT-POOL-STREAM-U-PTR @ - {: cut:n :}
   cut 0 <= if exit then
   s" [tail truncated " type cut GT-U-TYPE
   s"  bytes; full capture: " type
   idx stream GT-POOL-STREAM-FILE$ type
   s" ]" type cr ;

: GT-POOL-OUTPUT ( idx -- ) {: idx :}
   idx 0 GT-POOL-TRUNC-LINE
   idx GT-POOL-OUT-BUF idx GT-POOL-OUT-U-PTR @ >str type
   idx 1 GT-POOL-TRUNC-LINE
   idx GT-POOL-ERR-BUF idx GT-POOL-ERR-U-PTR @ >str type ;

: GT-POOL-START-LINE ( idx -- ) {: idx:idx :}
   s" outcome: " type
   idx GT-POOL-FAILED-PTR @ idx GT-POOL-ERRNO-PTR @ GT-POOL-REJECTED. cr ;

: GT-POOL-OUTCOME-LINE ( idx -- ) {: idx :}
   idx construct phase rejected GT-POOL-PHASE? if
      idx GT-POOL-START-LINE exit
   then
   idx GT-POOL-EXITED-PTR @ idx GT-POOL-CODE-PTR @ 0= and
   idx GT-POOL-RECORDED-PTR @ and if
      s" outcome: printed a failure record and exited 0" type cr exit
   then
   s" outcome: " type
   idx GT-POOL-EXITED-PTR @ GT-POOL-KIND-NAME.
   s"  code: " type idx GT-POOL-CODE-PTR @ FMT:.INT cr ;

: GT-POOL-CAPTURE-LINES ( idx -- ) {: idx:idx :}
   idx GT-POOL-OPENED-PTR @ {: n:n :}
   n 0 > if s" stdout-file" idx 0 GT-POOL-STREAM-FILE$ GT-POOL-LINE$ then
   n 1 > if s" stderr-file" idx 1 GT-POOL-STREAM-FILE$ GT-POOL-LINE$ then ;

\ Only the captures the row opened move, stream 0 first, so stream s moved iff
\ s < the moved count.
: GT-POOL-RED-MOVES ( idx -- idx ) {: idx:idx :}
   idx GT-POOL-OPENED-PTR @ 0 ?do idx i GT-POOL-RED-MOVE loop
   idx ;

\ A move that throws is named; the row and its RED line still name each capture
\ where it lies.
: GT-POOL-RED-KEEP ( idx -- ) {: idx:idx :}
   idx [: GT-POOL-RED-MOVES ;] catch {: code:n :}
   drop
   code 0= if exit then
   s" test pool: captures of " type idx GT-POOL-LABEL$ type
   s"  not kept, throw " type code FMT:.INT cr ;

: GT-POOL-FAIL ( idx -- ) {: idx :}
   idx GT-POOL-RED-KEEP
   idx GT-POOL-OUTPUT
   idx GT-POOL-OUTCOME-LINE
   idx GT-POOL-CAPTURE-LINES
   s" FAIL: " type idx GT-POOL-LABEL$ type cr
   idx GT-POOL-RED+ ;

\ The row's last use: it retires, reports and is released.
: GT-POOL-REPORT ( idx -- ) {: idx:idx :}
   idx GT-POOL-RETIRE
   idx GT-POOL-OK? if idx GT-POOL-PASS-LINE else idx GT-POOL-FAIL then
   idx GT-POOL-ROW-FREE ;

: GT-POOL-REAP ( idx -- ) {: idx :}
   idx GT-POOL-KILL-REAPER
   idx GT-POOL-PID@ PROCESS:WAIT idx GT-POOL-OUTCOME!
   -1 >PID idx GT-POOL-PID-PTR !
   idx GT-POOL-CLOSE-CAPTURE
   idx GT-POOL-RECORD? idx GT-POOL-RECORDED-PTR !
   idx GT-POOL-REPORT ;

\ The row has exited, so the wait returns at once. A pipe not at EOF after one
\ read may be held by something the row left behind, and a drain then could
\ read a live writer forever: the tree is killed first, and only then is each
\ pipe drained.
: GT-POOL-FINISH ( idx -- ) {: idx:idx :}
   idx 0 GT-POOL-READ-NOW
   idx 1 GT-POOL-READ-NOW
   idx GT-POOL-CAPTURE-DONE? 0= if idx GT-POOL-KILL-TREE then
   idx 0 GT-POOL-DRAIN-NOW
   idx 1 GT-POOL-DRAIN-NOW
   idx GT-POOL-CLOSE-READS
   idx GT-POOL-CLOSE-WATCH
   idx GT-POOL-REAP ;

: GT-POOL-REAP-DONE ( idx -- ) {: idx :}
   idx GT-POOL-FREE? if exit then
   idx construct phase ended GT-POOL-PHASE? if idx GT-POOL-FINISH then ;

: GT-POOL-DRAIN-READY ( -- )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-DRAIN-ROW
      i >IDX GT-POOL-REAP-DONE
   loop ;

\ One heartbeat, GT-HEARTBEAT-MS after the pool's last: a WAIT line for each
\ row that has run that long, from one CPU reading.
: GT-POOL-WAIT-LINES ( -- )
   GT-POOL-BEAT? 0= if exit then
   mono-ns GT-POOL-READ-AT !
   GT-POOL-READ-RESET
   GT-POOL-N 0 ?do i >IDX GT-POOL-READ-DUE loop
   GT-POOL-CPU-READ
   GT-POOL-READ# 0 ?do i GT-POOL-WAIT. loop ;

: GT-POOL-SIGNAL@ ( -- n )
   GT-POOL-CATCHING @ 0= if 0 exit then
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF ENDOF
      timeout OF 0 ENDOF
   ;MATCH ;

\ A removal that throws is named here, and the run still ends the way it was
\ ending. The registry goes with the report: the exit hook's retry would throw
\ at the same entry and name it a second time.
: GT-POOL-CLEANUP ( -- )
   [: GT-CLEANUP GT-POOL-FALLBACK-REMOVE ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: cleanup threw " type code GT-POOL-N-TYPE cr
   FS:CLEANUP-RESET ;

: GT-POOL-LIVE-ROW ( n -- ) {: at:n :}
   at GT-POOL-READ-ROW {: idx:idx :}
   idx 0 GT-POOL-READ-NOW
   idx 1 GT-POOL-READ-NOW
   at GT-POOL-WAIT.
   idx GT-POOL-OUTPUT ;

\ Each live row's WAIT facts and output tail, with what its pipes hold now, so a
\ hang is named on the terminal before the cleanup removes its capture.
: GT-POOL-LIVE-REPORT ( -- )
   GT-POOL-READ-RESET
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-TO-END? if i >IDX GT-POOL-READ+ then
   loop
   GT-POOL-CPU-READ
   GT-POOL-READ# 0 ?do i GT-POOL-LIVE-ROW loop ;

: GT-POOL-SIGNAL-DIE ( n -- ) {: sig:n :}
   s" test pool: signal " type sig GT-POOL-N-TYPE
   s" , ending " type GT-POOL-LIVE @ GT-POOL-N-TYPE s"  live rows" type cr
   GT-POOL-LIVE-REPORT
   GT-POOL-KILL-ALL
   GT-POOL-CLEANUP
   s" test pool: signal" sig SIGNAL:DIE-OF ;

\ A program that caught signals asks once more when its own cleanup is done,
\ for the one that arrived after its last step.
: GT-POOL-SIGNAL-CHECK ( -- )
   GT-POOL-SIGNAL@ dup 0= if drop exit then
   GT-POOL-SIGNAL-DIE ;

: GT-POOL-STEP ( -- )
   GT-POOL-POLL drop
   GT-POOL-SIGNAL-CHECK
   GT-POOL-DRAIN-READY
   GT-POOL-WAIT-LINES ;

\ What the rejected start made goes, the child's tree too once spawned, and
\ the row reports red.
: GT-POOL-START-RED ( idx -- ) {: idx:idx :}
   PROC-ARGV-ENV-RESET
   idx GT-POOL-KILL-CHILD
   idx GT-POOL-REPORT ;

: GT-POOL-ARMED ( idx -- ) {: idx:idx :}
   idx construct phase starting GT-POOL-PHASE? 0= if exit then
   construct phase live idx GT-POOL-PHASE! ;

\ A returned start leaves its row live, or ended if gone at the watch; a host
\ rejection turns it red and the pool goes on; any other throw ends the run.
: GT-POOL-STARTED ( n idx -- ) {: code:n idx:idx :}
   code 0= if idx GT-POOL-ARMED exit then
   idx GT-POOL-PHASE-PTR @ MATCH phase
      rejected OF idx GT-POOL-START-RED ENDOF
      starting OF code GT-POOL-THROW ENDOF
      live OF code GT-POOL-THROW ENDOF
      ended OF code GT-POOL-THROW ENDOF
      asked OF code GT-POOL-THROW ENDOF
      killed OF code GT-POOL-THROW ENDOF
   ;MATCH ;

: GT-POOL-ROW-MAKE ( -- idx )
   [: GT-POOL-ROW-NEW ;] catch {: idx code:n :}
   code 0<> if code GT-POOL-THROW then
   idx ;

: GT-POOL-START ( str str -- ) {: path:str label:str :}
   GT-POOL-ROW-MAKE {: idx:idx :}
   [: path label idx GT-POOL-START-ROW ;] catch idx GT-POOL-STARTED ;

: GT-POOL-START-STDIN ( str str str -- )
   {: path:str label:str bytes:str :}
   GT-POOL-ROW-MAKE {: idx:idx :}
   [: path label bytes idx GT-POOL-START-STDIN-ROW ;] catch
   idx GT-POOL-STARTED ;

: GT-POOL-DRAIN-SOFT ( -- )
   begin GT-POOL-LIVE @ 0 > while
      GT-POOL-STEP
   repeat ;

\ The die ends the process, so the cleanup runs in front of it or the pool root
\ outlives every red run.
: GT-POOL-RED-DIE ( -- )
   GT-POOL-RED-REPORT
   GT-POOL-CLEANUP
   s" test pool failed" EXIT-STATUS:FAILURE die ;

\ Green path: every row has retired and nothing reads the captures after this,
\ so the suite-less user's root goes here.
: GT-POOL-DRAIN ( -- )
   GT-POOL-DRAIN-SOFT
   GT-POOL-RED# 0 > if GT-POOL-RED-DIE then
   GT-POOL-FALLBACK-REMOVE ;
