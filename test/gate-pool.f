\ gate-pool.f - checked process pool for native tests.
\
\ A caller makes its root (GT-START) and starts children, each an executable
\ spawned with the argv and environment it prepared (GT-POOL-START);
\ GT-POOL-DRAIN waits for every one, and the caller reports the red ones
\ (GT-POOL-RED-REPORT) and picks its exit status. Each child runs on a task of
\ its own beside every other: nothing counts or queues them, and no child waits
\ for the pool to read its output or notice its exit. A start the host rejects
\ (EMFILE, EAGAIN) makes that child red with the errno, and the pool goes on. A
\ child's stdout and stderr are capture files in the root; a red child's report
\ prints the tail of each.
\
\ EVERY CHILD gets its own scratch directory as TMPDIR, which its task
\ removes when the child ends, whatever the child left in it; a scratch that
\ will not go turns the child red. A child whose caller set TMPDIR itself owns that
\ directory. It also gets a short directory for Unix-domain sockets as
\ HB_SOCK_TMP, inside the HB_SOCK_TMP this pool was given, else inside one
\ socket root per pool session.
\
\ A CHILD ENDS WHEN IT EXITS, and its kind is exit or signal. The pool
\ sets it no deadline. One heartbeat clock serves the pool: every
\ GT-HEARTBEAT-MS each live child that has run that long prints a WAIT line with
\ its wall time, from its spawn, and its tree's CPU time, all from one process
\ listing; a child starting or ended for that long prints one with its time in
\ that phase. A child whose stdout holds a failure record line is red even when it
\ exits 0: a test file that never reports its failed assertions still exits 0.
\ Each child has a reaper (src/lib/process-reaper.f), whose group holds the child
\ and what it forked: stopping it ends whatever the child left running.
\
\ THE MACHINE. A child's task (GT-POOL-RUN) takes it through its phases alone;
\ no step but the end waits on the main thread:
\   starting  makes the directories, the captures, the reaper and the process.
\             A capture, reaper, spawn or exit watch the host rejects goes to
\             retired with the step named (failed), through ended once the reaper
\             runs; a directory that cannot be made is a fault.
\   live      waits for the exit watch or the end pipe, whichever is ready, and
\             goes to ended.
\   ended     After the exit: stops the reaper, which ends the tree, reaps the
\             process, scans the stdout capture, removes the directories and goes
\             to retired. After the end pipe's end of file: asks a root that
\             catches SIGTERM to end, gives it GT-POOL-GRACE-MS, stops the reaper,
\             reaps, removes the directories and goes to killed.
\   retired   the main thread joins the task, reports the child and frees it.
\   killed    the main thread joins the task; the record stays, unreported,
\             until GT-POOL-RESET.
\ Any other throw, in any phase, is the child's fault: the child goes to killed
\ and the join prints the fault and ends the run with its code, or only prints it
\ when the run is already ending. Whatever happens once the reaper runs, the child
\ goes to ended with end-at stamped, the reaper is stopped, the process killed and
\ reaped and the directories removed, in that order (GT-POOL-WITH-REAPER,
\ GT-POOL-RUN). spec/GatePool.tla models this; it splits ended into exited, stopped
\ and ending.
\
\ WHO WRITES WHAT. The main thread fills a child's record before its task starts
\ and reads the task's answers after the join. While the task runs the main
\ thread reads only the phase and end-at, both atomic, and what the task wrote
\ before live. end-at still 0 after a CPU reading means no reap came before it,
\ so the pid it read was the child's. Only the main thread prints, so no WAIT
\ line follows its child's report. It alone holds the table, the red list and
\ the end pipe's write end: closing that (GT-POOL-KILL-ALL) ends every child, and
\ a child started between it and the next GT-POOL-RESET ends at once. GT-POOL-DRAIN
\ returns, and a start or a step throws or dies, only with every task joined.
\
\ A program that calls GT-POOL-CATCH-SIGNALS answers SIGTERM, SIGINT and SIGHUP
\ at its next GT-POOL-STEP: it prints each live child's WAIT line and output tail
\ and a WAIT line for each child starting or ended, ends every child, removes its
\ roots and dies of the same signal. Without the call the default action ends the
\ pool where it stands: its reapers end the children and nothing removes the roots.
\ A SIGKILL of the pool does the same.
\
\ A CHILD'S SOCKET DIRECTORY IS SHORT: a Unix-domain socket's path has to fit
\ sun_path - 104 bytes on macOS, 108 on Linux - and a gate test's TMPDIR may
\ take most of that already. It is `<seq>`, the child's capture sequence
\ number, in the socket root, and goes with the child's scratch. Each is made
\ fresh, never shared: a `<seq>` already there - a sibling pool given the same
\ HB_SOCK_TMP counts from 1 too, and a root killed before its cleanup leaves
\ its own - moves on to `<seq>-1`, `<seq>-2`, up to GT-POOL-SOCK-TRIES.
\
\ THE SOCKET ROOT. A pool given HB_SOCK_TMP uses that directory itself: the pool
\ that made it removes it with this process's test, and this process's own
\ sockets live there too, so this pool never registers or removes it. A root of
\ its own there would add about 27 bytes per level; postgres rejects a socket
\ path past 103 bytes on macOS. A pool without HB_SOCK_TMP makes its root under
\ /tmp, not TMPDIR, whose length is the caller's. It registers it once: one entry
\ per test would keep hundreds in the registry until a FS:CLEANUP-RUN. So an
\ uncaught throw or a die still removes every child's directory with the root.
\
\ WHY A ROOT IS ASKED FIRST. A process SIGKILLed runs none of its own exit path:
\ a server loses what only that path releases. PostgreSQL removes its SysV
\ shared-memory segment there, and nothing else ever does: the key is the data
\ directory's inode, which APFS does not hand out again, and kern.sysv.shmmni
\ caps the segments host-wide. In its grace the root owes the pool its whole
\ tree: a process it spawned leads a group of its own and goes to init when the
\ root exits, out of the reaper's reach. A root that does not catch SIGTERM is not
\ sent it: the default action would end it at once and leave what it spawned to
\ init before the reaper could list it.

require src/lib/error.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs-mutate.f
require src/lib/process-env.f
require src/lib/process-reaper.f
require src/lib/process-tree.f
require src/lib/signal.f
require src/lib/task.f
require src/lib/test/runner.f
require src/lib/test/record.f
require src/lib/test/suite.f
require src/lib/process.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/spawn.f
require src/lib/process-argv.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/time.f
require src/lib/adt/result.f

5000 constant GT-HEARTBEAT-MS
$64 constant GT-POOL-POLL-MS
$1000 constant GT-POOL-CHUNK-CAP
64 constant GT-POOL-NAME-CAP
\ A root that catches SIGTERM ends itself inside this (GT-POOL-ASK-END).
10000 constant GT-POOL-GRACE-MS
\ Suffixes a taken socket directory moves through (GT-POOL-CHILD-SOCK!).
16 constant GT-POOL-SOCK-TRIES
\ The bytes of each stream's tail a red child's report prints.
32768 constant GT-POOL-TAIL-CAP

\ The main thread's buffers.
create GT-POOL-TAIL-BUF GT-POOL-TAIL-CAP allot
create GT-POOL-NAME-BUF GT-POOL-NAME-CAP allot
create GT-POOL-SOCK-ROOT-BUF PATH-CAP allot
create GT-POOL-RED-PATH-BUF PATH-CAP allot
create GT-POOL-RED-DIR-BUF PATH-CAP allot

\ A red child's report, copied from the child as it retires, so a complete
\ run reports every red with its outcome and capture paths.
STRUCTURE gt-pool-red DERIVE addr
   BUFFER label GT-FAIL-NAME-CAP
   FIELD label-u n
   FIELD exited bool
   FIELD code n
   FIELD seq n
   FIELD scratch-code n
   FIELD reaper-code n
   FIELD moved n
   FIELD opened n
   FIELD recorded bool
   FIELD failed str        \ the start step the host rejected, else empty
   FIELD errno n
;STRUCTURE

TYPED-VARIABLE GT-POOL-REDS ^VEC:vector<gt-pool-red> SCRATCH-ONLY

\ The children one CPU reading covers, by index, with their root pids and their
\ trees' CPU ns at the same positions.
TYPED-VARIABLE GT-POOL-READ-CHILDREN ^VEC:vector<n> SCRATCH-ONLY
TYPED-VARIABLE GT-POOL-READ-PIDS ^VEC:vector<n> SCRATCH-ONLY
TYPED-VARIABLE GT-POOL-READ-NS ^VEC:vector<n> SCRATCH-ONLY

\ The staged path, arguments and environment a start copies (GT-POOL-STAGE).
TYPED-VARIABLE GT-POOL-STAGED ^VEC:vector<u8> SCRATCH-ONLY

variable GT-POOL-LIVE        \ children whose task is not joined
variable GT-POOL-READ-AT     \ mono-ns of the last heartbeat or GT-POOL-RESET
variable GT-POOL-SEQ
variable GT-POOL-NAME-U
variable GT-POOL-SOCK-ROOT-U
variable GT-POOL-RED-PATH-U
variable GT-POOL-RED-DIR-U

\ The end pipe: every task polls the read end, and only the main thread holds
\ the write end, -1 once closed.
variable GT-POOL-END-RD
variable GT-POOL-END-WR
-1 GT-POOL-END-RD !
-1 GT-POOL-END-WR !

: GT-POOL-REDS-VEC ( -- ^VEC:vector<gt-pool-red> )
   GT-POOL-REDS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] gt-pool-red VEC:NEW GT-POOL-REDS !
   then
   GT-POOL-REDS @ ;

ENUM phase DERIVE eq DERIVE tag DERIVE name starting live ended retired killed ;ENUM

\ A started child, made at its start and released when it is reported; a killed
\ child stays until GT-POOL-RESET.
STRUCTURE child DERIVE addr
   FIELD pid pid
   FIELD phase n           \ the phase's tag, read and written atomically
   FIELD made n            \ mono-ns when starting began
   FIELD start n           \ mono-ns once the spawn returned
   FIELD end-at n          \ mono-ns of the end, 0 until then, stored atomically
   FIELD exited bool
   FIELD code n
   FIELD seq n
   FIELD cpu-used n        \ ms its tree had run at the main thread's last reading
   FIELD scratch-code n    \ the last rejected removal's throw, 0 for none
   FIELD reaper-code n     \ PROCESS:REAPER-STOP's throw, 0 for none
   FIELD signals-code n    \ a throw reading the signals it catches, 0 for none
   FIELD fault n           \ a throw that is no host rejection, 0 for none
   FIELD fault-u n         \ the bytes of its text, kept in the scan buffer
   FIELD moved n           \ captures GT-POOL-RED-KEEP moved, stdout first
   FIELD opened n          \ captures opened, stdout first
   FIELD recorded bool     \ the stdout capture holds a failure record line
   FIELD failed str        \ the start step the host rejected, else empty
   FIELD errno n           \ that rejection's errno, 0 where the host gives none
   FIELD sock-made bool    \ the socket directory is this child's, and there
   FIELD task ^n           \ NULL-PTR until it runs and once joined
   FIELD label-u n
   FIELD out-path-u n
   FIELD err-path-u n
   FIELD tmp-path-u n      \ 0 when the caller chose the child's TMPDIR
   FIELD sock-path-u len
   FIELD argv-n n
   FIELD env-n n
   FIELD text SPAN:span<u8>  \ laid out by the -AT offsets
;STRUCTURE
HEAP GT-POOL-CHILDREN child

\ A child's bytes, too many for a record: its label, four paths, its task's scan
\ buffer, then its staged strings (GT-POOL-STAGE).
0 constant GT-POOL-LABEL-AT
GT-POOL-LABEL-AT GT-FAIL-NAME-CAP + constant GT-POOL-OUT-PATH-AT
GT-POOL-OUT-PATH-AT PATH-CAP + constant GT-POOL-ERR-PATH-AT
GT-POOL-ERR-PATH-AT PATH-CAP + constant GT-POOL-TMP-PATH-AT
GT-POOL-TMP-PATH-AT PATH-CAP + constant GT-POOL-SOCK-PATH-AT
GT-POOL-SOCK-PATH-AT PATH-CAP + constant GT-POOL-CHUNK-AT
GT-POOL-CHUNK-AT GT-POOL-CHUNK-CAP + constant GT-POOL-STAGED-AT

\ Each started child by its index, null once it retired; a start takes the
\ first null index or a new one.
TYPED-VARIABLE GT-POOL-TABLE ^VEC:vector<^child>

: GT-POOL-RED# ( -- n )
   GT-POOL-REDS-VEC VEC:COUNT ;

: GT-POOL-RED-RESET ( -- )
   GT-POOL-REDS-VEC 0 VEC:RESIZE ;

\ ---- names -------------------------------------------------------------------

\ Appends n's digits to the caller's buffer, as BUF-APPEND-C does.
: GT-POOL-N+ ( n ^u8 n ^len -- ) {: v:n dst:^ cap:n lenp:^ :}
   v 10 >= if v 10 / dst cap lenp RECURSE then
   v 10 mod STR:ZERO + dst cap lenp BUF-APPEND-C ;

: GT-POOL-NAME+ ( str -- )
   GT-POOL-NAME-BUF GT-POOL-NAME-CAP GT-POOL-NAME-U BUF-APPEND ;

: GT-POOL-NAME-N+ ( n -- )
   GT-POOL-NAME-BUF GT-POOL-NAME-CAP GT-POOL-NAME-U GT-POOL-N+ ;

: GT-POOL-NAME$ ( -- str )
   GT-POOL-NAME-BUF GT-POOL-NAME-U BUF-LEN@ >str ;

: GT-POOL-CAPTURE-NAME ( n str -- str ) {: seq:n suf:str :}
   GT-POOL-NAME-U BUF-RESET
   s" pool-" GT-POOL-NAME+
   getpid GT-POOL-NAME-N+
   s" -" GT-POOL-NAME+
   seq GT-POOL-NAME-N+
   suf GT-POOL-NAME+
   GT-POOL-NAME$ ;

: GT-POOL-SEQ-NAME ( n -- str )
   GT-POOL-NAME-U BUF-RESET
   GT-POOL-NAME-N+
   GT-POOL-NAME$ ;

\ ---- the table ---------------------------------------------------------------

: GT-POOL-N ( -- n )
   GT-POOL-TABLE @ NULL-PTR = if 0 exit then  \ before the first GT-POOL-RESET
   GT-POOL-TABLE @ VEC:COUNT ;

: GT-POOL-ENTRY ( idx -- ^^child )
   IDX>N GT-POOL-TABLE @ swap VEC:AT ;

: GT-POOL-CHILD ( idx -- ^child )
   GT-POOL-ENTRY @ ;

\ No child holds the index: it retired, or no start reached it.
: GT-POOL-FREE? ( idx -- bool ) {: idx:idx :}
   idx IDX>N GT-POOL-N >= if true exit then
   idx GT-POOL-CHILD NULL-PTR = ;

\ ---- a child's fields --------------------------------------------------------

: GT-POOL-PHASE! ( phase ^child -- )
   swap PHASE:TAG swap CHILD:PHASE atomic! ;

: GT-POOL-PHASE ( ^child -- phase )
   CHILD:PHASE atomic@ PHASE:TAG> ;

: GT-POOL-PHASE? ( ^child phase -- bool ) {: c:^ p:phase :}
   c GT-POOL-PHASE p PHASE:EQ ;

: GT-POOL-BYTES ( ^child n -- ^u8 ) {: c:^ at:n :}
   c CHILD:TEXT @ at SPAN:AT ;

: GT-POOL-LABEL$ ( ^child -- str ) {: c:^ :}
   c GT-POOL-LABEL-AT GT-POOL-BYTES c CHILD:LABEL-U @ >str ;

: GT-POOL-LABEL! ( str ^child -- ) {: s:str c:^ :}
   s STR:LEN GT-FAIL-NAME-CAP > if E-TBL-FIELD throw then
   s STR:DATA c GT-POOL-LABEL-AT GT-POOL-BYTES s STR:LEN BYTE-COPY
   s STR:LEN c CHILD:LABEL-U ! ;

: GT-POOL-STREAM-SUFFIX$ ( n -- str ) {: stream:n :}
   stream 0= if s" -out.log" exit then
   s" -err.log" ;

: GT-POOL-STREAM-PATH-BUF ( ^child n -- ^u8 ) {: c:^ stream:n :}
   stream 0= if c GT-POOL-OUT-PATH-AT GT-POOL-BYTES exit then
   c GT-POOL-ERR-PATH-AT GT-POOL-BYTES ;

: GT-POOL-STREAM-PATH-U-PTR ( ^child n -- ^n ) {: c:^ stream:n :}
   stream 0= if c CHILD:OUT-PATH-U exit then
   c CHILD:ERR-PATH-U ;

: GT-POOL-STREAM-FILE$ ( ^child n -- str ) {: c:^ stream:n :}
   c stream GT-POOL-STREAM-PATH-BUF
   c stream GT-POOL-STREAM-PATH-U-PTR @ >str ;

: GT-POOL-SCRATCH$ ( ^child -- str ) {: c:^ :}
   c GT-POOL-TMP-PATH-AT GT-POOL-BYTES c CHILD:TMP-PATH-U @ >str ;

\ The scratch directory this pool made for the child, empty when the
\ caller chose the child's TMPDIR (GT-POOL-ENV-TMPDIR-OWN?) or the child retired.
: GT-POOL-TMP$ ( idx -- str ) {: idx:idx :}
   idx GT-POOL-FREE? if s" " exit then
   idx GT-POOL-CHILD GT-POOL-SCRATCH$ ;

: GT-POOL-SOCK-PATH-BUF ( ^child -- ^u8 )
   GT-POOL-SOCK-PATH-AT GT-POOL-BYTES ;

: GT-POOL-SOCK$ ( ^child -- str ) {: c:^ :}
   c GT-POOL-SOCK-PATH-BUF c CHILD:SOCK-PATH-U BUF-LEN@ >str ;

: GT-POOL-SPAWNED? ( ^child -- bool )
   CHILD:PID @ PID>N 0 >= ;

: GT-POOL-REJECTED? ( ^child -- bool )
   CHILD:FAILED @ STR:LEN 0 > ;

\ Two cells, not an rc: exit codes >= 128 stay distinct from signal deaths.
: GT-POOL-OUTCOME! ( PROCESS:status ^child -- ) {: c:^ :}
   MATCH PROCESS:status
     exited OF c CHILD:CODE ! true c CHILD:EXITED ! ENDOF
     signaled OF c CHILD:CODE ! false c CHILD:EXITED ! ENDOF
   ;MATCH ;

\ ---- a child's directories ---------------------------------------------------

\ An empty path is a directory this pool never made; a child may have removed its
\ own, so a missing one is no error.
: GT-POOL-TREE-REMOVE ( str -- ) {: s:str :}
   s STR:LEN 0 <= if exit then
   s FS:REMOVE-TREE ;

\ A removal that throws - a tree its child left with a directory it locked -
\ makes the child red (GT-POOL-OK?).
: GT-POOL-DIR-REMOVE ( str ^child -- ) {: s:str c:^ :}
   [: s GT-POOL-TREE-REMOVE ;] catch {: code:n :}
   code 0<> if code c CHILD:SCRATCH-CODE ! then ;

\ The child's scratch and its socket directory, once nothing is left to write
\ into them.
: GT-POOL-DIRS-REMOVE ( ^child -- ) {: c:^ :}
   c GT-POOL-SCRATCH$ c GT-POOL-DIR-REMOVE
   c CHILD:SOCK-MADE @ 0= if exit then
   c GT-POOL-SOCK$ c GT-POOL-DIR-REMOVE
   c GT-POOL-SOCK$ FS:EXISTS? c CHILD:SOCK-MADE ! ;

: GT-POOL-DIR-LEFT. ( str ^child -- ) {: s:str c:^ :}
   s STR:LEN 0= if exit then
   s FS:EXISTS? 0= if exit then
   s" test pool: scratch " type s type
   s"  of " type c GT-POOL-LABEL$ type
   s"  not removed, throw " type c CHILD:SCRATCH-CODE @ FMT:.INT cr ;

: GT-POOL-SCRATCH-NOTE ( ^child -- ) {: c:^ :}
   c CHILD:SCRATCH-CODE @ 0= if exit then
   c GT-POOL-SCRATCH$ c GT-POOL-DIR-LEFT.
   c CHILD:SOCK-MADE @ if c GT-POOL-SOCK$ c GT-POOL-DIR-LEFT. then ;

\ A joined child's directories again, for a caller that found them left.
: GT-POOL-CHILD-TMP-REMOVE ( idx -- ) {: idx:idx :}
   idx GT-POOL-FREE? if exit then
   idx GT-POOL-CHILD GT-POOL-DIRS-REMOVE
   idx GT-POOL-CHILD GT-POOL-SCRATCH-NOTE ;

\ The root this pool made; empty when it was given one or has made none yet.
: GT-POOL-SOCK-ROOT$ ( -- str )
   GT-POOL-SOCK-ROOT-BUF GT-POOL-SOCK-ROOT-U @ >str ;

: GT-POOL-SOCK-ROOT-REMOVE ( -- )
   GT-POOL-SOCK-ROOT$ GT-POOL-TREE-REMOVE
   0 GT-POOL-SOCK-ROOT-U ! ;

\ /tmp is spelled canonically: a child compares the paths it builds there with
\ the canonical ones the engine answers.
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

\ ---- a child's task ----------------------------------------------------------

\ A start step the host rejected: the child keeps the step and errno, and
\ GT-POOL-RUN turns this throw into a red child.
: GT-POOL-START-FAIL ( n str ^child -- ) {: errno:n what:str c:^ :}
   what c CHILD:FAILED !
   errno c CHILD:ERRNO !
   E-PROC-SPAWN throw ;

\ Keeps the first caught code that is no host rejection, with its text. Called
\ at once after the catch: the task's next throw replaces the text.
: GT-POOL-FAULT! ( n ^child -- ) {: code:n c:^ :}
   code 0= c CHILD:FAULT @ 0<> or if exit then
   code E-PROC-SPAWN = c GT-POOL-REJECTED? and if exit then
   code c CHILD:FAULT !
   code REASON:CAUGHT$ {: s:str :}
   s STR:LEN GT-POOL-CHUNK-CAP min {: u:n :}
   s STR:DATA c GT-POOL-CHUNK-AT GT-POOL-BYTES u BYTE-COPY
   u c CHILD:FAULT-U ! ;

\ The code making the child's socket directory threw, 0 once it is made.
: GT-POOL-SOCK-MAKE ( ^child -- n ) {: c:^ :}
   [: c GT-POOL-SOCK$ FS:MAKE-DIR ;] catch ;

: GT-POOL-SOCK-TAKEN? ( ^child n -- bool ) {: c:^ code:n :}
   code 0= if false exit then
   c GT-POOL-SOCK$ FS:EXISTS? ;

\ The child's socket path as `<root>/<seq>-<k>`, u the length of `<root>/<seq>`.
: GT-POOL-SOCK-SUFFIX! ( ^child len n -- ) {: c:^ u:len k:n :}
   u c CHILD:SOCK-PATH-U !
   [char] - c GT-POOL-SOCK-PATH-BUF PATH-CAP c CHILD:SOCK-PATH-U BUF-APPEND-C
   k c GT-POOL-SOCK-PATH-BUF PATH-CAP c CHILD:SOCK-PATH-U GT-POOL-N+ ;

\ The code the last try threw, 0 once a directory is made.
: GT-POOL-SOCK-MAKE-FREE ( ^child -- n ) {: c:^ :}
   c CHILD:SOCK-PATH-U @ {: u:len :}
   c GT-POOL-SOCK-MAKE
   GT-POOL-SOCK-TRIES 1+ 1 ?do
      c over GT-POOL-SOCK-TAKEN? 0= if unloop exit then
      drop
      c u i GT-POOL-SOCK-SUFFIX!
      c GT-POOL-SOCK-MAKE
   loop ;

\ Every child gets one, whoever owns its TMPDIR: the value inherited in its
\ place would name this process's own, which a sibling may be using.
: GT-POOL-CHILD-SOCK! ( ^child -- ) {: c:^ :}
   c GT-POOL-SOCK-MAKE-FREE {: code:n :}
   code 0= if true c CHILD:SOCK-MADE ! exit then
   REASON:OPEN
   s" socket directory " REASON:APPEND c GT-POOL-SOCK$ REASON:APPEND
   s"  not made" REASON:APPEND
   code REASON:STOP ;

: GT-POOL-CHILD-TMP! ( ^child -- ) {: c:^ :}
   c GT-POOL-SCRATCH$ STR:LEN 0= if exit then
   c GT-POOL-SCRATCH$ FS:MAKE-DIRS ;

: GT-POOL-CAPTURE-OPEN ( ^child n -- fd ) {: c:^ stream:n :}
   [: c stream GT-POOL-STREAM-FILE$ FS:MODE-0644 FS:CREATE-NEW ;] catch
   {: f code:n :}
   code E-FS-OPEN = if FS:ERRNO s" capture open" c GT-POOL-START-FAIL then
   code 0<> if code throw then
   stream 1+ c CHILD:OPENED !
   f ;

: GT-POOL-CAPTURES ( ^child -- fd fd ) {: c:^ :}
   c 0 GT-POOL-CAPTURE-OPEN {: o:fd :}
   [: c 1 GT-POOL-CAPTURE-OPEN ;] catch {: e code:n :}
   code 0<> if o FD>N close code throw then
   o e ;

\ A rejected reaper closes the captures; its errno is the spawn's or the pipe's.
: GT-POOL-REAPER ( ^child fd fd -- PROCESS:reaper ) {: c:^ o:fd e:fd :}
   [: PROCESS:REAPER-START ;] catch {: rp code:n :}
   code 0= if rp exit then
   code E-PROC-SPAWN = if PROCESS:ERRNO else FS:ERRNO then {: errno:n :}
   o FD>N close
   e FD>N close
   errno s" reaper" c GT-POOL-START-FAIL ;

\ Each adds the staged string to the request and steps past its NUL.
: GT-POOL-ARG ( PROCESS:request ^u8 -- PROCESS:request ^u8 ) {: z:^ :}
   z z ZLEN >str PROCESS:ARG
   z z ZLEN + 1+ ;

: GT-POOL-ENV ( PROCESS:request ^u8 -- PROCESS:request ^u8 ) {: z:^ :}
   z ZLEN {: u:n :}
   z u >str PROC-ENV-NAME-LEN {: nameu:n :}
   z nameu >str
   z nameu + 1+ u nameu - 1- >str PROCESS:ENV
   z u + 1+ ;

: GT-POOL-REQUEST ( ^child -- PROCESS:request ) {: c:^ :}
   c GT-POOL-STAGED-AT GT-POOL-BYTES {: z:^ :}
   z z ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   z z ZLEN + 1+
   c CHILD:ARGV-N @ 0 ?do GT-POOL-ARG loop
   c CHILD:ENV-N @ 0 ?do GT-POOL-ENV loop
   drop
   c GT-POOL-SCRATCH$ STR:LEN 0 > if s" TMPDIR" c GT-POOL-SCRATCH$ PROCESS:ENV then
   s" HB_SOCK_TMP" c GT-POOL-SOCK$ PROCESS:ENV ;

: GT-POOL-LAUNCH ( ^child PROCESS:reaper fd fd -- ) {: c:^ rp o:fd e:fd :}
   c GT-POOL-REQUEST
   1 >FD o PROCESS:FD
   2 >FD e PROCESS:FD
   rp PROCESS:REAPED
   PROCESS:SPAWN c CHILD:PID !
   mono-ns c CHILD:START ! ;

\ The captures close here either way: the child holds them now.
: GT-POOL-SPAWN ( ^child PROCESS:reaper fd fd -- ) {: c:^ rp o:fd e:fd :}
   [: c rp o e GT-POOL-LAUNCH ;] catch {: code:n :}
   o FD>N close
   e FD>N close
   code 0<> if PROCESS:ERRNO s" spawn" c GT-POOL-START-FAIL then ;

\ end-at is stored before the phase and always before the reap: the main thread's
\ beat relies on both.
: GT-POOL-ENDED ( ^child -- ) {: c:^ :}
   c CHILD:END-AT @ 0<> if exit then
   mono-ns c CHILD:END-AT atomic!
   construct phase ended c GT-POOL-PHASE! ;

\ The kill goes on whatever the process table answered; the code is the child's.
: GT-POOL-CATCHES-TERM? ( ^child -- bool ) {: c:^ :}
   [: c CHILD:PID @ SIGNAL:SIGTERM PROC-TREE:CATCHES? ;] catch {: caught code:n :}
   code 0= if caught exit then
   code c CHILD:SIGNALS-CODE !
   false ;

\ Every task asks its own root, so the graces run together.
: GT-POOL-ASK-END ( ^child fd -- ) {: c:^ w:fd :}
   c GT-POOL-CATCHES-TERM? 0= if exit then
   c CHILD:PID @ SIGNAL:SIGTERM PROCESS:KILL-RAW drop
   GT-POOL-GRACE-MS >MS PROCESS:DEADLINE-AT {: deadline:n :}
   w FD:POLLIN PROCESS:PFD!
   1 GT-POOL-GRACE-MS deadline PROCESS:POLL-RESTART drop ;

\ The live phase: true at the child's exit, false at the end pipe's end of file,
\ the child's grace over.
: GT-POOL-WATCH ( ^child fd -- bool ) {: c:^ w:fd :}
   w FD:POLLIN 0 >IDX PROCESS:PFD-AT!
   GT-POOL-END-RD @ >FD FD:POLLIN 1 >IDX PROCESS:PFD-AT!
   2 -1 0 PROCESS:POLL-RESTART 0 < if E-PROC-OUTPUT throw then
   c GT-POOL-ENDED
   0 >IDX PROCESS:PFD-REVENTS 0<> if true exit then
   c w GT-POOL-ASK-END
   false ;

\ The process's exit watch, or -1 for a process that has exited: macOS rejects a
\ watch on one (ESRCH).
: GT-POOL-WATCH-OPEN ( ^child -- n ) {: c:^ :}
   c CHILD:PID @ PID>N proc-watch-open {: w:n :}
   w 0 >= if w exit then
   w PROCESS:ESRCH# negate = if -1 exit then
   w negate s" process watch" c GT-POOL-START-FAIL ;

: GT-POOL-REAPED ( ^child PROCESS:reaper fd fd -- bool )
   {: c:^ rp o:fd e:fd :}
   c rp o e GT-POOL-SPAWN
   c GT-POOL-WATCH-OPEN {: w:n :}
   w 0 < if true exit then
   construct phase live c GT-POOL-PHASE!
   [: c w >FD GT-POOL-WATCH ;] [: w close ;] finally ;

\ The wait for the process has no deadline, and a reaper that failed, or whose
\ group the process left, has not ended it.
: GT-POOL-REAPER-END ( ^child PROCESS:reaper -- ) {: c:^ rp :}
   [: rp PROCESS:REAPER-STOP ;] catch c CHILD:REAPER-CODE !
   c GT-POOL-SPAWNED? if c CHILD:PID @ PROCESS:SIGKILL PROCESS:KILL-RAW drop then ;

: GT-POOL-REAP ( ^child -- ) {: c:^ :}
   c GT-POOL-SPAWNED? 0= if exit then
   c CHILD:PID @ PROCESS:WAIT c GT-POOL-OUTCOME! ;

\ The one place a reaper stops and a process is reaped, whatever the body did. The
\ process keeps its pid until the reap, so the walk and the kill meet no stranger.
: GT-POOL-WITH-REAPER ( ^child PROCESS:reaper fd fd -- bool )
   {: c:^ rp o:fd e:fd :}
   [: c rp o e GT-POOL-REAPED ;] catch {: seen code:n :}
   code c GT-POOL-FAULT!
   c GT-POOL-ENDED
   c rp GT-POOL-REAPER-END
   c GT-POOL-REAP
   code 0<> if code throw then
   seen ;

\ How much of a record's tag and its tab a stdout line starts with: the state a
\ scan carries from byte to byte, -1 once the line cannot be a record.
: GT-POOL-SCAN-WANT ( n -- n ) {: at:n :}
   at TREC-TAG$ STR:LEN = if STR:TAB exit then
   TREC-TAG$ STR:DATA at + c@ ;

: GT-POOL-SCAN-C ( n n -- n ) {: at:n b:n :}
   b STR:LF = if 0 exit then
   at 0 < if at exit then
   at GT-POOL-SCAN-WANT b <> if -1 exit then
   at 1+ ;

\ The state after the bytes, and true at the tab that ends a record's tag.
: GT-POOL-SCAN-CHUNK ( n str -- n bool ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ GT-POOL-SCAN-C
      dup TREC-TAG$ STR:LEN > if true unloop exit then
   loop
   false ;

: GT-POOL-SCAN-READ ( ^child n -- str ) {: c:^ fd:n :}
   c GT-POOL-CHUNK-AT GT-POOL-BYTES {: buf:^ :}
   fd buf GT-POOL-CHUNK-CAP SPAN:MAKE read {: got:n :}
   got 0 < if E-FS-IO throw then
   buf got >str ;

: GT-POOL-SCAN-FD ( ^child n -- bool ) {: c:^ fd:n :}
   0 begin
      c fd GT-POOL-SCAN-READ {: s:str :}
      s STR:LEN 0= if drop false exit then
      s GT-POOL-SCAN-CHUNK if drop true exit then
   again ;

: GT-POOL-RECORD? ( ^child -- bool ) {: c:^ :}
   c 0 GT-POOL-STREAM-FILE$ FS:>PATHZ
   FS:O-RDONLY FS:MODE-0644 open {: fd:n :}
   fd 0 < if E-FS-OPEN throw then
   [: c fd GT-POOL-SCAN-FD ;] [: fd close ;] finally ;

: GT-POOL-CHILD-RUN ( ^child -- phase ) {: c:^ :}
   c GT-POOL-CHILD-SOCK!
   c GT-POOL-CHILD-TMP!
   c GT-POOL-CAPTURES {: o:fd e:fd :}
   c o e GT-POOL-REAPER {: rp :}
   c rp o e GT-POOL-WITH-REAPER 0= if construct phase killed exit then
   c GT-POOL-RECORD? c CHILD:RECORDED !
   construct phase retired ;

\ The task's body. A run that threw without a fault is a host rejection, red.
: GT-POOL-RUN ( ^child -- ) {: c:^ :}
   [: c GT-POOL-CHILD-RUN ;] catch {: last code:n :}
   code c GT-POOL-FAULT!
   code 0= if last else
      c CHILD:FAULT @ 0= if construct phase retired else construct phase killed then
   then {: p:phase :}
   c GT-POOL-DIRS-REMOVE
   p c GT-POOL-PHASE!
   0 TASK:RETURN ;

\ ---- what the main thread prints ----------------------------------------------

: GT-POOL-N-TYPE ( n -- ) {: val:n :}
   val 0 < if $2D emit val negate GT-U-TYPE exit then
   val GT-U-TYPE ;

: GT-POOL-LINE$ ( str str -- ) {: name:str val:str :}
   name type s" : " type val type cr ;

: GT-POOL-LINE-N ( str n -- ) {: name:str val:n :}
   name type s" : " type val GT-POOL-N-TYPE cr ;

: GT-POOL-KIND-NAME. ( bool -- ) {: exited:bool :}
   exited if s" exit" type exit then
   s" signal" type ;

\ A start step the host rejected, with its errno where the host gave one.
: GT-POOL-REJECTED. ( str n -- ) {: step:str e:n :}
   s" start rejected at " type step type
   e 0 <= if exit then
   s" , errno " type e FMT:.INT
   s"  (" type e FS:ERRNO$ type s" )" type ;

: GT-POOL-SPAN-MS ( ^child n -- n ) {: c:^ at:n :}
   at c CHILD:START @ - TIME:NS-PER-MS / ;

: GT-POOL-PASS-LINE ( ^child -- ) {: c:^ :}
   s" PASS: " type
   c GT-POOL-LABEL$ type
   s"  (" type
   c c CHILD:END-AT @ GT-POOL-SPAN-MS GT-U-TYPE
   s" ms)" type cr
   c CHILD:CPU-USED @ {: cpu:n :}
   cpu 0 <= if exit then
   s"   sampled CPU: " type cpu GT-U-TYPE s" ms" type cr ;

: GT-POOL-SIGNALS-NOTE ( ^child -- ) {: c:^ :}
   c CHILD:SIGNALS-CODE @ 0= if exit then
   s" test pool: signals of " type c GT-POOL-LABEL$ type
   s"  not read, throw " type c CHILD:SIGNALS-CODE @ FMT:.INT cr ;

: GT-POOL-REAPER-NOTE ( ^child -- ) {: c:^ :}
   c CHILD:REAPER-CODE @ 0= if exit then
   s" test pool: reaper of " type c GT-POOL-LABEL$ type
   s"  not stopped cleanly, throw " type c CHILD:REAPER-CODE @ FMT:.INT cr ;

: GT-POOL-FAULT-NOTE ( ^child -- ) {: c:^ :}
   c CHILD:FAULT @ 0= if exit then
   s" test pool: task of " type c GT-POOL-LABEL$ type
   s"  threw " type c CHILD:FAULT @ FMT:.INT
   s" : " type
   c GT-POOL-CHUNK-AT GT-POOL-BYTES c CHILD:FAULT-U @ >str type cr ;

\ ---- a child's captures ------------------------------------------------------

: GT-POOL-TRUNC-LINE ( str n -- ) {: path:str cut:n :}
   cut 0 <= if exit then
   s" [tail truncated " type cut GT-U-TYPE
   s"  bytes; full capture: " type path type
   s" ]" type cr ;

: GT-POOL-TAIL ( str -- ) {: path:str :}
   path FS:FILE-SIZE {: size:n :}
   size GT-POOL-TAIL-CAP min {: u:n :}
   path size u - GT-POOL-TAIL-BUF u FS:READ-AT
   path size u - GT-POOL-TRUNC-LINE
   GT-POOL-TAIL-BUF u >str type ;

\ A capture that cannot be read is named and the report goes on.
: GT-POOL-TAIL-TRY ( str -- ) {: path:str :}
   [: path GT-POOL-TAIL ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: capture " type path type
   s"  not read, throw " type code FMT:.INT cr ;

: GT-POOL-OUTPUT ( ^child -- ) {: c:^ :}
   c CHILD:OPENED @ 0 ?do
      c i GT-POOL-STREAM-FILE$ GT-POOL-TAIL-TRY
   loop ;

: GT-POOL-CAPTURE-LINES ( ^child -- ) {: c:^ :}
   c CHILD:OPENED @ {: n:n :}
   n 0 > if s" stdout-file" c 0 GT-POOL-STREAM-FILE$ GT-POOL-LINE$ then
   n 1 > if s" stderr-file" c 1 GT-POOL-STREAM-FILE$ GT-POOL-LINE$ then ;

\ A red test's captures move here, out of the root the cleanup removes;
\ nothing registers this directory for cleanup, so the logs outlive the process.
: GT-POOL-RED-DIR$ ( -- str )
   GT-POOL-RED-DIR-U @ 0= if
      s" habu-red" FS:MKTEMP-DIR {: d:str :}
      \ Copied out: the task's next temp reuses the span.
      d STR:DATA GT-POOL-RED-DIR-BUF d STR:LEN BYTE-COPY
      d STR:LEN GT-POOL-RED-DIR-U !
   then
   GT-POOL-RED-DIR-BUF GT-POOL-RED-DIR-U @ >str ;

: GT-POOL-RED-MOVE ( ^child n -- ) {: c:^ stream:n :}
   GT-POOL-RED-DIR$
   c CHILD:SEQ @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   GT-POOL-RED-PATH-BUF FS:JOIN-PATH {: u:n :}
   c stream GT-POOL-STREAM-FILE$ GT-POOL-RED-PATH-BUF u >str FS:RENAME-FILE
   GT-POOL-RED-PATH-BUF c stream GT-POOL-STREAM-PATH-BUF u BYTE-COPY
   u c stream GT-POOL-STREAM-PATH-U-PTR !
   stream 1+ c CHILD:MOVED ! ;

\ Only the captures the child opened move, stream 0 first, so stream s moved iff
\ s < the moved count.
: GT-POOL-RED-MOVES ( ^child -- ) {: c:^ :}
   c CHILD:OPENED @ 0 ?do c i GT-POOL-RED-MOVE loop ;

\ A move that throws is named; the child and its RED line still name each capture
\ where it lies.
: GT-POOL-RED-KEEP ( ^child -- ) {: c:^ :}
   [: c GT-POOL-RED-MOVES ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: captures of " type c GT-POOL-LABEL$ type
   s"  not kept, throw " type code FMT:.INT cr ;

\ ---- the red list ------------------------------------------------------------

: GT-POOL-RED-REC ( n -- ^gt-pool-red )
   GT-POOL-REDS-VEC swap VEC:AT ;

\ A moved capture lies in the red directory, whose path its move memoised; an
\ unmoved one lies in GT-ROOT, which the cleanup removes after this.
: GT-POOL-RED-STREAM$ ( n n -- str ) {: i:n stream:n :}
   i GT-POOL-RED-REC {: r:^ :}
   stream r GT--POOL--RED:MOVED @ < if GT-POOL-RED-DIR$ else GT-ROOT then
   r GT--POOL--RED:SEQ @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   GT-POOL-RED-PATH-BUF FS:JOIN-PATH GT-POOL-RED-PATH-U !
   GT-POOL-RED-PATH-BUF GT-POOL-RED-PATH-U @ >str ;

: GT-POOL-RED-OUT$ ( n -- str )
   0 GT-POOL-RED-STREAM$ ;

: GT-POOL-RED-ERR$ ( n -- str )
   1 GT-POOL-RED-STREAM$ ;

\ The label's length is checked where the child takes it (GT-POOL-LABEL!).
: GT-POOL-RED-LABEL! ( str ^gt-pool-red -- ) {: s:str r:^ :}
   s STR:DATA r GT--POOL--RED:LABEL SPAN:$ STR:DATA s STR:LEN BYTE-COPY
   s STR:LEN r GT--POOL--RED:LABEL-U ! ;

: GT-POOL-RED+ ( ^child -- ) {: c:^ :}
   GT-POOL-REDS-VEC VEC:PUSH {: r:^ :}
   c GT-POOL-LABEL$ r GT-POOL-RED-LABEL!
   c CHILD:EXITED @ r GT--POOL--RED:EXITED !
   c CHILD:CODE @ r GT--POOL--RED:CODE !
   c CHILD:SCRATCH-CODE @ r GT--POOL--RED:SCRATCH-CODE !
   c CHILD:REAPER-CODE @ r GT--POOL--RED:REAPER-CODE !
   c CHILD:SEQ @ r GT--POOL--RED:SEQ !
   c CHILD:MOVED @ r GT--POOL--RED:MOVED !
   c CHILD:OPENED @ r GT--POOL--RED:OPENED !
   c CHILD:RECORDED @ r GT--POOL--RED:RECORDED !
   c CHILD:FAILED @ r GT--POOL--RED:FAILED !
   c CHILD:ERRNO @ r GT--POOL--RED:ERRNO ! ;

: GT-POOL-RED-OUTCOME ( ^gt-pool-red -- ) {: r:^ :}
   r GT--POOL--RED:FAILED @ {: step:str :}
   step STR:LEN 0 > if
      s"  " type step r GT--POOL--RED:ERRNO @ GT-POOL-REJECTED. exit
   then
   s"  kind=" type
   r GT--POOL--RED:EXITED @ GT-POOL-KIND-NAME.
   s"  code=" type r GT--POOL--RED:CODE @ GT-POOL-N-TYPE ;

: GT-POOL-RED-CAPTURES ( n -- ) {: i:n :}
   i GT-POOL-RED-REC GT--POOL--RED:OPENED @ {: n:n :}
   n 0 > if s"  out=" type i GT-POOL-RED-OUT$ type then
   n 1 > if s"  err=" type i GT-POOL-RED-ERR$ type then ;

\ A throw code as ` name=code`, nothing for 0.
: GT-POOL-RED-CODE. ( str n -- ) {: name:str code:n :}
   code 0= if exit then
   s"  " type name type s" =" type code GT-POOL-N-TYPE ;

: GT-POOL-RED-LINE ( n -- ) {: i:n :}
   i GT-POOL-RED-REC {: r:^ :}
   s" RED: " type
   r GT--POOL--RED:LABEL SPAN:$ STR:DATA r GT--POOL--RED:LABEL-U @ >str type
   r GT-POOL-RED-OUTCOME
   r GT--POOL--RED:RECORDED @ if s"  record=" type TREC-TAG$ type then
   s" reaper" r GT--POOL--RED:REAPER-CODE @ GT-POOL-RED-CODE.
   i GT-POOL-RED-CAPTURES
   s" scratch" r GT--POOL--RED:SCRATCH-CODE @ GT-POOL-RED-CODE.
   cr ;

: GT-POOL-RED-REPORT ( -- )
   GT-POOL-RED# 0= if exit then
   s" red tests: " type GT-POOL-RED# GT-POOL-N-TYPE cr
   GT-POOL-RED# 0 ?do i GT-POOL-RED-LINE loop ;

\ ---- a retired child's report ------------------------------------------------

: GT-POOL-OK? ( ^child -- bool ) {: c:^ :}
   c CHILD:EXITED @
   c CHILD:CODE @ 0= and
   c CHILD:RECORDED @ 0= and
   c CHILD:SCRATCH-CODE @ 0= and
   c CHILD:REAPER-CODE @ 0= and
   c GT-POOL-REJECTED? 0= and ;

: GT-POOL-OUTCOME-LINE ( ^child -- ) {: c:^ :}
   s" outcome: " type
   c GT-POOL-REJECTED? if
      c CHILD:FAILED @ c CHILD:ERRNO @ GT-POOL-REJECTED. cr exit
   then
   c CHILD:EXITED @ c CHILD:CODE @ 0= and c CHILD:RECORDED @ and if
      s" printed a failure record and exited 0" type cr exit
   then
   c CHILD:EXITED @ GT-POOL-KIND-NAME.
   s"  code: " type c CHILD:CODE @ FMT:.INT cr ;

: GT-POOL-SPAWN-FAIL. ( ^child -- ) {: c:^ :}
   c CHILD:FAILED @ s" spawn" STR:= 0= if exit then
   s" FAIL: test pool spawn" type cr
   s" test" c GT-POOL-LABEL$ GT-POOL-LINE$
   s" path" c GT-POOL-STAGED-AT GT-POOL-BYTES dup ZLEN >str GT-POOL-LINE$
   s" errno" c CHILD:ERRNO @ GT-POOL-LINE-N
   s" argv-count" c CHILD:ARGV-N @ GT-POOL-LINE-N
   s" env-count" c CHILD:ENV-N @ GT-POOL-LINE-N ;

: GT-POOL-FAIL ( ^child -- ) {: c:^ :}
   c GT-POOL-SPAWN-FAIL.
   c GT-POOL-RED-KEEP
   c GT-POOL-OUTPUT
   c GT-POOL-OUTCOME-LINE
   c GT-POOL-CAPTURE-LINES
   s" FAIL: " type c GT-POOL-LABEL$ type cr
   c GT-POOL-RED+ ;

: GT-POOL-CHILD-DELETE ( ^child -- ) {: c:^ :}
   c CHILD:TEXT @ MEM:FREE-SPAN
   c GT-POOL-CHILDREN-RELEASE ;

: GT-POOL-CHILD-FREE ( idx -- ) {: idx:idx :}
   idx GT-POOL-CHILD GT-POOL-CHILD-DELETE
   NULL-PTR idx GT-POOL-ENTRY ! ;

\ The child's last use.
: GT-POOL-REPORT ( idx -- ) {: idx:idx :}
   idx GT-POOL-CHILD {: c:^ :}
   c GT-POOL-OK? if c GT-POOL-PASS-LINE else c GT-POOL-FAIL then
   idx GT-POOL-CHILD-FREE ;

\ ---- joining -----------------------------------------------------------------

\ GT-POOL-RUN catches its child's throws, so a task that ended by one is a fault.
: GT-POOL-TASK-END ( ^child -- ) {: c:^ :}
   c CHILD:TASK @ {: t:^ :}
   t TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF c CHILD:FAULT ! construct phase killed c GT-POOL-PHASE! ENDOF
   ;MATCH
   NULL-PTR c CHILD:TASK !
   -1 GT-POOL-LIVE +!
   t TASK:FREE ;

\ The child's fault, 0 for none. A killed child is not reported.
: GT-POOL-JOIN ( idx -- n ) {: idx:idx :}
   idx GT-POOL-CHILD {: c:^ :}
   c GT-POOL-TASK-END
   c GT-POOL-SIGNALS-NOTE
   c GT-POOL-REAPER-NOTE
   c GT-POOL-SCRATCH-NOTE
   c GT-POOL-FAULT-NOTE
   c construct phase retired GT-POOL-PHASE? if idx GT-POOL-REPORT 0 exit then
   c CHILD:FAULT @ ;

: GT-POOL-TASKED? ( idx -- bool ) {: idx:idx :}
   idx GT-POOL-FREE? if false exit then
   idx GT-POOL-CHILD CHILD:TASK @ NULL-PTR <> ;

: GT-POOL-DONE? ( idx -- bool ) {: idx:idx :}
   idx GT-POOL-TASKED? 0= if false exit then
   idx GT-POOL-CHILD CHILD:TASK @ TASK:DONE? ;

: GT-POOL-JOIN-DONE ( -- )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-DONE? if
         i >IDX GT-POOL-JOIN {: code:n :}
         code 0<> if code throw then
      then
   loop ;

\ ---- the heartbeat -----------------------------------------------------------

\ Empties the reading's children, making the vectors on first use.
: GT-POOL-READ-RESET ( -- )
   GT-POOL-READ-CHILDREN @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-CHILDREN !
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-PIDS !
      HEAP:ALLOCATOR 0 [type] n VEC:NEW GT-POOL-READ-NS !
   then
   GT-POOL-READ-CHILDREN @ 0 VEC:RESIZE
   GT-POOL-READ-PIDS @ 0 VEC:RESIZE ;

\ A live child that has run ms or longer joins the reading.
: GT-POOL-READ+ ( idx n -- ) {: idx:idx ms:n :}
   idx GT-POOL-FREE? if exit then
   idx GT-POOL-CHILD {: c:^ :}
   c construct phase live GT-POOL-PHASE? 0= if exit then
   c mono-ns GT-POOL-SPAN-MS ms < if exit then
   idx IDX>N GT-POOL-READ-CHILDREN @ VEC:PUSH !
   c CHILD:PID @ PID>N GT-POOL-READ-PIDS @ VEC:PUSH ! ;

: GT-POOL-READ# ( -- n )
   GT-POOL-READ-CHILDREN @ VEC:COUNT ;

: GT-POOL-READ-CHILD ( n -- ^child )
   GT-POOL-READ-CHILDREN @ swap VEC:AT @ >IDX GT-POOL-CHILD ;

: GT-POOL-READ-EACH ( -- )
   GT-POOL-READ-PIDS @ 0 VEC:AT
   GT-POOL-READ-NS @ 0 VEC:AT
   GT-POOL-READ# PROC-TREE:CPU-NS-EACH ;

\ Every read child's tree, from one scan of the process table. A reading that
\ throws ends the run.
: GT-POOL-CPU-READ ( -- )
   GT-POOL-READ# 0= if exit then
   GT-POOL-READ-NS @ GT-POOL-READ# VEC:RESIZE
   [: GT-POOL-READ-EACH ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: CPU time of " type GT-POOL-READ# GT-U-TYPE
   s"  children not read, throw " type code FMT:.INT cr
   code throw ;

\ Reads the tree of each live child that has run ms or longer.
: GT-POOL-READ-LIVE ( n -- ) {: ms:n :}
   GT-POOL-READ-RESET
   GT-POOL-N 0 ?do i >IDX ms GT-POOL-READ+ loop
   GT-POOL-CPU-READ ;

\ The at-th read child's WAIT line, or false for a child that has ended. A CPU delta
\ stuck at 0 is a blocked child, a negative one a process that left its tree.
: GT-POOL-WAIT. ( n -- bool ) {: at:n :}
   at GT-POOL-READ-CHILD {: c:^ :}
   c CHILD:END-AT atomic@ 0<> if false exit then
   c CHILD:CPU-USED @ {: was:n :}
   GT-POOL-READ-NS @ at VEC:AT @ TIME:NS-PER-MS / {: cur:n :}
   cur c CHILD:CPU-USED !
   s" WAIT: " type
   c GT-POOL-LABEL$ type
   s"  (" type c mono-ns GT-POOL-SPAN-MS GT-U-TYPE
   s"  ms, cpu " type cur GT-U-TYPE
   s"  ms, " type cur was - {: d:n :}
   d 0 >= if $2B emit then d FMT:.INT
   s"  ms)" type cr
   true ;

\ When the child entered the phase, 0 for a phase with no line here: a live child's
\ has its CPU time, and a retired or killed one's task has only to return.
: GT-POOL-PHASE-AT ( ^child phase -- n ) {: c:^ p:phase :}
   p MATCH phase
      starting OF c CHILD:MADE @ ENDOF
      live OF 0 ENDOF
      ended OF c CHILD:END-AT atomic@ ENDOF
      retired OF 0 ENDOF
      killed OF 0 ENDOF
   ;MATCH ;

\ The WAIT line of a child that has been starting or ended for ms or longer.
: GT-POOL-PHASE-WAIT. ( idx n -- ) {: idx:idx ms:n :}
   idx GT-POOL-TASKED? 0= if exit then
   idx GT-POOL-CHILD {: c:^ :}
   c GT-POOL-PHASE {: p:phase :}
   c p GT-POOL-PHASE-AT {: at:n :}
   at 0= if exit then
   mono-ns at - TIME:NS-PER-MS / {: spent:n :}
   spent ms < if exit then
   s" WAIT: " type
   c GT-POOL-LABEL$ type
   s"  (" type spent GT-U-TYPE
   s"  ms, " type p PHASE:NAME$ type s" )" type cr ;

: GT-POOL-PHASE-WAITS ( n -- ) {: ms:n :}
   GT-POOL-N 0 ?do i >IDX ms GT-POOL-PHASE-WAIT. loop ;

: GT-POOL-BEAT? ( -- bool )
   mono-ns GT-POOL-READ-AT @ - TIME:NS-PER-MS /
   GT-HEARTBEAT-MS >= ;

\ One heartbeat, GT-HEARTBEAT-MS after the pool's last.
: GT-POOL-WAIT-LINES ( -- )
   GT-POOL-BEAT? 0= if exit then
   mono-ns GT-POOL-READ-AT !
   GT-HEARTBEAT-MS GT-POOL-READ-LIVE
   GT-POOL-READ# 0 ?do i GT-POOL-WAIT. drop loop
   GT-HEARTBEAT-MS GT-POOL-PHASE-WAITS ;

\ ---- ending every child ------------------------------------------------------

\ The pool takes no step while it ends, so this wait prints the phase lines.
: GT-POOL-END-WAIT ( idx -- ) {: idx:idx :}
   begin idx GT-POOL-DONE? 0= while
      GT-POOL-POLL-MS >MS TASK:SLEEP
      GT-POOL-BEAT? if
         mono-ns GT-POOL-READ-AT !
         GT-HEARTBEAT-MS GT-POOL-PHASE-WAITS
      then
   repeat ;

\ Ends every child and joins its task; a child that had already ended reports.
\ The run is ending, so a fault is printed and goes no further.
: GT-POOL-KILL-ALL ( -- )
   GT-POOL-END-WR @ 0 >= if
      GT-POOL-END-WR @ close
      -1 GT-POOL-END-WR !
   then
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-TASKED? if i >IDX GT-POOL-END-WAIT  i >IDX GT-POOL-JOIN drop then
   loop ;

: GT-POOL-THROW ( n -- ) {: code:n :}
   GT-POOL-KILL-ALL
   code throw ;

\ ---- the pool's session ------------------------------------------------------

: GT-POOL-TABLE-MAKE ( -- )
   GT-POOL-TABLE @ NULL-PTR <> if exit then
   HEAP:ALLOCATOR 0 [type] ^child VEC:NEW GT-POOL-TABLE ! ;

: GT-POOL-TABLE-CLEAR ( -- )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-FREE? 0= if i >IDX GT-POOL-CHILD-FREE then
   loop
   GT-POOL-TABLE @ 0 VEC:RESIZE ;

: GT-POOL-END-PIPE ( -- )
   GT-POOL-END-RD @ 0 >= if
      GT-POOL-END-RD @ close
      -1 GT-POOL-END-RD !
   then
   FD:PIPE {: rd:fd wr:fd :}
   rd FD>N GT-POOL-END-RD !
   wr FD>N GT-POOL-END-WR ! ;

\ Ends the session before this one, its children included. OWN-PATH's first call
\ writes the process's copy of the engine's path, so it runs here, before any task.
: GT-POOL-RESET ( -- )
   GT-POOL-KILL-ALL
   GT-POOL-SOCK-ROOT-REMOVE
   GT-POOL-TABLE-MAKE
   GT-POOL-TABLE-CLEAR
   0 GT-POOL-LIVE !
   mono-ns GT-POOL-READ-AT !
   PROCESS:OWN-PATH drop
   GT-POOL-END-PIPE ;

\ A removal that throws is named here, and the run still ends the way it was
\ ending. The registry goes with the report: the exit hook's retry would throw
\ at the same entry and name it a second time.
: GT-POOL-CLEANUP ( -- )
   GT-POOL-KILL-ALL
   [: GT-CLEANUP ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: cleanup threw " type code GT-POOL-N-TYPE cr
   FS:CLEANUP-RESET ;

\ ---- a signal that stops the run ---------------------------------------------

TYPED-VARIABLE GT-POOL-CATCHING bool
false GT-POOL-CATCHING !

\ Asked for, not installed by GT-POOL-RESET: the catch lasts as long as the
\ process and only a step answers it. A signal it was started ignoring stays so.
: GT-POOL-CATCH-SIGNALS ( -- )
   GT-POOL-CATCHING @ if exit then
   SIGNAL:CATCH-STOPS
   true GT-POOL-CATCHING ! ;

\ A WAIT line for each child live, starting or ended, a live one's with its output
\ tail, so a hang is named on the terminal before the cleanup removes its capture.
: GT-POOL-LIVE-REPORT ( -- )
   0 GT-POOL-PHASE-WAITS
   0 GT-POOL-READ-LIVE
   GT-POOL-READ# 0 ?do
      i GT-POOL-WAIT. if i GT-POOL-READ-CHILD GT-POOL-OUTPUT then
   loop ;

\ A report that throws is named, and the run still ends of its signal.
: GT-POOL-LIVE-REPORT-TRY ( -- )
   [: GT-POOL-LIVE-REPORT ;] catch {: code:n :}
   code 0= if exit then
   s" test pool: live report threw " type code GT-POOL-N-TYPE cr ;

: GT-POOL-SIGNAL-DIE ( n -- ) {: sig:n :}
   s" test pool: signal " type sig GT-POOL-N-TYPE
   s" , ending " type GT-POOL-LIVE @ GT-POOL-N-TYPE s"  live children" type cr
   GT-POOL-LIVE-REPORT-TRY
   GT-POOL-CLEANUP
   s" test pool: signal" sig SIGNAL:DIE-OF ;

: GT-POOL-ANSWER ( SIGNAL:signal-result -- )
   MATCH SIGNAL:signal-result
      signal OF GT-POOL-SIGNAL-DIE ENDOF
      timeout OF ENDOF
   ;MATCH ;

\ A program that caught signals asks once more when its own cleanup is done,
\ for the one that arrived after its last step.
: GT-POOL-SIGNAL-CHECK ( -- )
   GT-POOL-CATCHING @ 0= if exit then
   SIGNAL:TAKE GT-POOL-ANSWER ;

: GT-POOL-PAUSE ( -- )
   GT-POOL-CATCHING @ if GT-POOL-POLL-MS >MS SIGNAL:WAIT GT-POOL-ANSWER exit then
   GT-POOL-POLL-MS >MS TASK:SLEEP ;

: GT-POOL-STEP-RUN ( -- )
   GT-POOL-PAUSE
   GT-POOL-JOIN-DONE
   GT-POOL-WAIT-LINES ;

: GT-POOL-STEP ( -- )
   [: GT-POOL-STEP-RUN ;] catch {: code:n :}
   code 0<> if code GT-POOL-THROW then ;

: GT-POOL-DRAIN ( -- )
   begin GT-POOL-LIVE @ 0 > while
      GT-POOL-STEP
   repeat ;

\ ---- starting a child --------------------------------------------------------

\ True when the caller chose its child's TMPDIR, a root it owns and reaps: the entry
\ differs from this process's own TMPDIR, which macOS gives every process alike.
: GT-POOL-ENV-TMPDIR-OWN? ( -- bool )
   s" TMPDIR=" {: k:str :}
   s" TMPDIR" PROC-ENV-NAME-IDX {: i:n :}
   i 0 < if false exit then
   i >IDX PROC-ENV-SLOT @ {: z:^ :}
   z k STR:LEN BYTE+ z ZLEN k STR:LEN - >str
   s" TMPDIR" GETENV STR:= 0= ;

: GT-POOL-STAGE-RESET ( -- )
   GT-POOL-STAGED @ NULL-PTR = if
      HEAP:ALLOCATOR VEC:NEW-BYTES GT-POOL-STAGED !
   then
   GT-POOL-STAGED @ 0 VEC:RESIZE ;

: GT-POOL-STAGE+ ( str -- )
   GT-POOL-STAGED @ VEC:APPEND
   0 GT-POOL-STAGED @ VEC:PUSH c! ;

\ The entries the task sets itself: HB_SOCK_TMP, and TMPDIR unless it is the
\ caller's own.
: GT-POOL-ENV-REPLACED? ( str bool -- bool ) {: s:str own:bool :}
   s s" HB_SOCK_TMP=" STR:STARTS-WITH? if true exit then
   own if false exit then
   s s" TMPDIR=" STR:STARTS-WITH? ;

\ The number of entries staged.
: GT-POOL-STAGE-ENV ( bool -- n ) {: own:bool :}
   0
   PROC-ENV-N @ COUNT>N 0 ?do
      i >IDX PROC-ENV-SLOT @ dup ZLEN >str {: s:str :}
      s own GT-POOL-ENV-REPLACED? 0= if s GT-POOL-STAGE+ 1+ then
   loop ;

\ The path, the arguments, then the environment, each NUL-terminated; answers the
\ environment's count.
: GT-POOL-STAGE ( str bool -- n ) {: path:str own:bool :}
   GT-POOL-STAGE-RESET
   path GT-POOL-STAGE+
   PROC-ARGV-N @ COUNT>N 0 ?do
      i 1+ >IDX PROC-ARGV-SLOT @ dup ZLEN >str GT-POOL-STAGE+
   loop
   own GT-POOL-STAGE-ENV ;

\ A record that cannot be made frees the text made for it.
: GT-POOL-CHILD-RECORD ( SPAN:span<u8> -- ^child ) {: text :}
   [: GT-POOL-CHILDREN-NEW ;] catch {: c code:n :}
   code 0<> if text MEM:FREE-SPAN code throw then
   text c CHILD:TEXT !
   c ;

\ A new record is zero-filled: these are the fields that start at another value.
: GT-POOL-CHILD-ALLOC ( n -- ^child )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN GT-POOL-CHILD-RECORD {: c:^ :}
   -1 >PID c CHILD:PID !
   NULL-PTR c CHILD:TASK !
   mono-ns c CHILD:MADE !
   construct phase starting c GT-POOL-PHASE!
   c ;

: GT-POOL-CAPTURE-PATH! ( ^child n -- ) {: c:^ stream:n :}
   c CHILD:SEQ @ stream GT-POOL-STREAM-SUFFIX$ GT-POOL-CAPTURE-NAME
   c stream GT-POOL-STREAM-PATH-BUF GT-PATH
   c stream GT-POOL-STREAM-PATH-U-PTR ! ;

: GT-POOL-TMP-PATH! ( ^child -- ) {: c:^ :}
   c CHILD:SEQ @ s" -tmp" GT-POOL-CAPTURE-NAME
   c GT-POOL-TMP-PATH-AT GT-POOL-BYTES GT-PATH c CHILD:TMP-PATH-U ! ;

: GT-POOL-SOCK-PATH! ( ^child -- ) {: c:^ :}
   GT-POOL-SOCK-ROOT-MAKE c CHILD:SEQ @ GT-POOL-SEQ-NAME
   c GT-POOL-SOCK-PATH-BUF FS:JOIN-PATH >LEN c CHILD:SOCK-PATH-U ! ;

: GT-POOL-CHILD-FILL ( str bool ^child -- ) {: label:str own:bool c:^ :}
   label c GT-POOL-LABEL!
   1 GT-POOL-SEQ +!
   GT-POOL-SEQ @ c CHILD:SEQ !
   c 0 GT-POOL-CAPTURE-PATH!
   c 1 GT-POOL-CAPTURE-PATH!
   own 0= if c GT-POOL-TMP-PATH! then
   c GT-POOL-SOCK-PATH!
   GT-POOL-STAGED @ VEC:BYTES {: s:str :}
   s STR:DATA c GT-POOL-STAGED-AT GT-POOL-BYTES s STR:LEN BYTE-COPY ;

\ A child with everything its task reads, from the path, the label and the
\ arguments and environment the caller prepared.
: GT-POOL-CHILD-NEW ( str str -- ^child ) {: path:str label:str :}
   path PROC-ARGV-CHECK-PATH
   GT-POOL-ENV-TMPDIR-OWN? {: own:bool :}
   path own GT-POOL-STAGE {: envn:n :}
   GT-POOL-STAGED-AT GT-POOL-STAGED @ VEC:COUNT + GT-POOL-CHILD-ALLOC {: c:^ :}
   PROC-ARGV-N @ COUNT>N c CHILD:ARGV-N !
   envn c CHILD:ENV-N !
   [: label own c GT-POOL-CHILD-FILL ;] catch {: code:n :}
   code 0<> if c GT-POOL-CHILD-DELETE code throw then
   c ;

\ A start takes the first index no child holds, else a new one.
: GT-POOL-FREE-IDX ( -- idx )
   GT-POOL-N 0 ?do
      i >IDX GT-POOL-FREE? if i >IDX unloop exit then
   loop
   NULL-PTR GT-POOL-TABLE @ VEC:PUSH !
   GT-POOL-N 1- >IDX ;

\ The host's answer is read before the kill, which may replace it.
: GT-POOL-TASK-START ( ^child -- ) {: c:^ :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   [: c ['] GT-POOL-RUN t TASK:ACTIVATE-WITH ;] catch {: code:n :}
   code 0<> if
      FS:ERRNO c CHILD:ERRNO !
      t TASK:KILL t TASK:FREE
      code throw
   then
   t c CHILD:TASK !
   1 GT-POOL-LIVE +! ;

\ A host that rejects the task makes the child red, as any start step does.
: GT-POOL-TASK-REJECTED ( idx -- ) {: idx:idx :}
   idx GT-POOL-CHILD {: c:^ :}
   s" task" c CHILD:FAILED !
   construct phase retired c GT-POOL-PHASE!
   idx GT-POOL-REPORT ;

: GT-POOL-START-CHILD ( str str -- ) {: path:str label:str :}
   GT-POOL-FREE-IDX {: idx:idx :}
   [: path label GT-POOL-CHILD-NEW ;] [: PROC-ARGV-ENV-RESET ;] finally {: c:^ :}
   c idx GT-POOL-ENTRY !
   [: c GT-POOL-TASK-START ;] catch {: code:n :}
   code 0= if exit then
   code E-TASK-THREAD <> if code throw then
   idx GT-POOL-TASK-REJECTED ;

\ Any throw but a host's rejection ends the run.
: GT-POOL-START ( str str -- ) {: path:str label:str :}
   [: path label GT-POOL-START-CHILD ;] catch {: code:n :}
   code 0<> if code GT-POOL-THROW then ;
