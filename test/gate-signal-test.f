\ gate-signal-test.f - a stopped gate leaves no process and no scratch behind.
\ The subject is test/gate-signal-root.f, test/run.f's adapter on a one-suite
\ registry, started as a child with a private TMPDIR; its suite
\ (test/gate-signal-row.f) runs a second engine that starts a burst of writers,
\ each its own process group, writing under the suite's scratch and then reading
\ LIFE, a FIFO whose write end this process alone holds. The root is signalled
\ once both engines have reported, mid-burst except in the nohup case. A root
\ that waits for its writers never lets the case end, and one that leaves a
\ writer fails it; this process's end, by any means, ends every writer.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/le.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-fork.f
require src/lib/signal.f
require src/lib/engine-candidate.f
require src/lib/test/runner.f
require src/lib/test/fifo.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/adt/option.f

package GATE-SIGNAL-TEST

5 constant AGAIN-GAP-MS              \ the second signal, while the first is being answered
500 constant IGNORED-MS              \ how long an ignored signal is given to stop the root after all
\ The root is reaped, so only a writer still in its exit may hold the FIFO: one
\ that holds it this long has outlived the root, and SWEEP ends it.
2000 constant EXITING-MS
10 constant SETTLE-MS
2 constant REPORT-N                  \ the suite's pid, then its leaf's
REPORT-N cells constant REPORT-BYTES
$8000 constant LOG-CAP

create REPORTS REPORT-BYTES allot
create STARTS REPORT-BYTES allot     \ the start of each reported process, 0 for none
create LOG-TEXT LOG-CAP allot
create PAUSE-PFD 8 allot
create TMP PATH-CAP allot
create LOG PATH-CAP allot
create NOHUP PATH-CAP allot
create FIFO PATH-CAP allot
create LIFE PATH-CAP allot

variable REPORT-U                    \ bytes of REPORTS read so far
variable FIFO-U
variable FIFO-RD
variable LIFE-U
variable LIFE-WR
variable ROOT-PID
variable ROOT-WATCH
variable CASE-SIG
variable TMP-U
variable LOG-U
variable ENTRY-N

TYPED-VARIABLE ROOT-LIVE bool        \ started and not yet reaped
TYPED-VARIABLE FIFO-DONE bool        \ the read end has reported end of file
TYPED-VARIABLE CASE-AGAIN bool       \ the case sends its signal twice
TYPED-VARIABLE CASE-NOHUP bool       \ the root is started under nohup and sent SIGHUP first
false ROOT-LIVE !
true FIFO-DONE !
false CASE-AGAIN !
false CASE-NOHUP !
PROCESS:NO-FD FIFO-RD !
PROCESS:NO-FD LIFE-WR !
PROCESS:NO-FD ROOT-WATCH !

: TMP$ ( -- str )    TMP TMP-U @ >str ;
: LOG$ ( -- str )    LOG LOG-U @ >str ;

: PAUSE ( n -- ) {: ms:n :}
   PAUSE-PFD 0 ms poll drop ;

\ Failure mode 8. RELEASE restores the default action for every signal CATCH
\ installed, whatever this process inherited for it.
: SIGNALS-DEFAULT ( -- )
   SIGNAL:INIT
   SIGNAL:SIGTERM SIGNAL:CATCH
   SIGNAL:SIGINT SIGNAL:CATCH
   SIGNAL:SIGHUP SIGNAL:CATCH
   SIGNAL:RELEASE {: last:n :}
   last 0<> if getpid >PID last PROCESS:KILL-RAW drop then ;

\ ---- the scratch ------------------------------------------------------------

\ TMP, under this test's runner root, is the TMPDIR a root is handed, so what
\ a root leaves is whatever TMP holds; the root's own output sits beside it.
: PATHS! ( -- )
   GT-ROOT s" tmp" TMP FS:JOIN-PATH TMP-U !
   GT-ROOT s" root.log" LOG FS:JOIN-PATH LOG-U !
   TMP$ FS:MAKE-DIRS ;

: ENTRY+ ( str -- )
   drop ENTRY-N @ 1+ ENTRY-N ! ;

: TMP-ENTRIES ( -- n )
   0 ENTRY-N !
   TMP$ [: ENTRY+ ;] FS-LIST:EACH
   ENTRY-N @ ;

: TMP-CLEAR ( -- )
   TMP$ FS:REMOVE-TREE
   TMP$ FS:MAKE-DIRS ;

\ ---- the two FIFOs ----------------------------------------------------------

: FIFO$ ( -- str )
   FIFO FIFO-U @ >str ;

\ A new FIFO for the case, its read end open before the suite starts, so the
\ suite's open of the write end does not wait.
: OPEN-FIFO ( -- )
   GT-ROOT FIFO TEST-FIFO:MAKE {: u:n r:fd :}
   u FIFO-U !
   r FD>N FIFO-RD !
   0 REPORT-U !
   REPORT-N 0 ?do 0 i cells STARTS + ! loop
   false FIFO-DONE ! ;

: LIFE$ ( -- str )
   LIFE LIFE-U @ >str ;

\ A write end opens only while a read end is open, so MAKE's closes after it.
: OPEN-LIFE ( -- )
   GT-ROOT LIFE TEST-FIFO:MAKE {: u:n r:fd :}
   u LIFE-U !
   [: LIFE$ FD:TRY-FIFO-WRITER MATCH option
         none OF E-FS-OPEN throw ENDOF
         some OF FD>N LIFE-WR ! ENDOF
      ;MATCH ;]
   [: r FD>N close ;] finally
   LIFE-WR @ >FD FD:FD-CLOEXEC! ;

: FD-TEXT$ ( n -- str )
   SB-RESET FMT:SB-INT SB$ ;

\ ---- who reported -----------------------------------------------------------
\
\ A reported pid names the engine that wrote it only while that engine lives.
\ Once it is reaped the number can go to a stranger, and other gates run on
\ this host, so a process is known by its pid AND its start, taken as soon as
\ the reports are in, and nothing is signalled or counted by pid alone.
\ macOS: proc_pidinfo's proc_bsdinfo (flavor 3, 136 bytes, sys/proc_info.h)
\ holds the start at 120 (seconds) and 128 (microseconds); measured here, a
\ zombie, a reaped pid and a missing one answer no record. Linux: field 22 of
\ /proc/<pid>/stat, in clock ticks since boot (proc(5)); a zombie keeps it.
\ Either way 0 is "no such process".

PROCESS-SYMBOLS
FUNCTION: PID-INFO proc_pidinfo ( n n n ^u8 n -- i32 )
;FUNCTION

3 constant BSD-FLAVOR
136 constant BSD-BYTES
120 constant BSD-START-S
128 constant BSD-START-US
1000000 constant US-PER-S
512 constant STAT-CAP
\ Fields 3, 4, 5 and 22 of the stat line, counted from the state, after comm's `)`.
0 constant STAT-STATE
1 constant STAT-PPID
2 constant STAT-PGID
19 constant STAT-START
$29 constant CLOSE-PAREN

create BSD BSD-BYTES allot
create STAT STAT-CAP allot
create STAT-PATH PATH-CAP allot
variable STAT-PATH-U

: STARTED-MACOS ( n -- n ) {: pid:n :}
   pid BSD-FLAVOR 0 BSD BSD-BYTES PID-INFO BSD-BYTES <> if 0 exit then
   BSD BSD-START-S + LE:U64@ US-PER-S * BSD BSD-START-US + LE:U64@ + ;

variable READ-U

: STAT-PATH+ ( str -- )
   STAT-PATH PATH-CAP STAT-PATH-U BUF-APPEND ;

\ /proc/<pid>/<file>, in STAT-PATH.
: PROC-PATH ( n str -- str )
   {: pid:n file:str :}
   STAT-PATH-U BUF-RESET
   s" /proc/" STAT-PATH+
   pid FD-TEXT$ STAT-PATH+
   s" /" STAT-PATH+
   file STAT-PATH+
   STAT-PATH STAT-PATH-U BUF-LEN@ >str ;

\ Up to n bytes of the file at the path into the buffer, read to its end; -1
\ when it does not open.
: READ-UPTO ( str ^u8 n -- n )
   {: path:str dst:^ cap:n :}
   path FS:>PATHZ open-rd {: fd:n :}
   fd 0 < if -1 exit then
   0 READ-U !
   begin
      READ-U @ cap < if
         fd dst READ-U @ + cap READ-U @ - SPAN:MAKE read
      else 0 then
      dup 0 >
   while READ-U @ + READ-U ! repeat
   drop
   fd close
   READ-U @ ;

\ The length of the pid's stat line, read into STAT; 0 for none.
: STAT-READ ( n -- n )
   s" stat" PROC-PATH STAT STAT-CAP READ-UPTO 0 max ;

\ The first index from at, below end, that is not a space; then that is one.
: PAST-SPACES ( n n -- n ) {: at:n end:n :}
   at begin dup end < if STAT over + c@ STR:SPACE = else false then while 1+ repeat ;

: PAST-WORD ( n n -- n ) {: at:n end:n :}
   at begin dup end < if STAT over + c@ STR:SPACE <> else false then while 1+ repeat ;

\ Field k of the n bytes of STAT, empty past their end. comm may hold spaces
\ and parentheses, so the fields are counted from after the LAST `)`.
: STAT-FIELD ( n n -- str )
   {: got:n k:n :}
   -1 got 0 ?do STAT i + c@ CLOSE-PAREN = if drop i then loop {: close:n :}
   close 0 < if s" " exit then
   close 1+
   k 0 ?do got PAST-SPACES got PAST-WORD loop
   got PAST-SPACES {: start:n :}
   start got PAST-WORD {: stop:n :}
   STAT start + stop start - >str ;

: STARTED-LINUX ( n -- n )
   STAT-READ {: got:n :}
   got STAT-START STAT-FIELD STR:>NUMBER? MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

: STARTED ( pid -- n )
   PID>N
   HB-TARGET-MACOS? if STARTED-MACOS exit then
   STARTED-LINUX ;

: REPORT-ENV ( -- )
   s" GATE_SIGNAL_FIFO" FIFO$ PROC-ENV+
   s" GATE_SIGNAL_LIFE" LIFE$ PROC-ENV+ ;

\ TRUE once fd has bytes to read or has reached end of file, FALSE when ms ran
\ out first, a negative ms none. A failed poll, or a descriptor the poll
\ reports broken, is no answer: it throws E-PROC-OUTPUT.
: READY-WITHIN? ( n n -- bool )
   {: fd:n ms:n :}
   fd >FD FD:POLLIN PROCESS:PFD!
   1 ms ms >MS PROCESS:DEADLINE-AT PROCESS:POLL-RESTART {: rc:n :}
   rc 0 < if E-PROC-OUTPUT throw then
   0 >IDX TEST-FIFO:BROKEN? if E-PROC-OUTPUT throw then
   rc 0 > ;

\ Both pids. The root ending first, end of file or a short report answers
\ false; the root's end also ends the wait where poll never reports a FIFO's
\ end of file (macOS).
: REPORTS-READ? ( -- bool )
   begin REPORT-U @ REPORT-BYTES < while
      FIFO-RD @ >FD ROOT-WATCH @ >FD TEST-FIFO:REPORT-OR-END
      0 >IDX PROCESS:PFD-REVENTS 0= if false exit then
      FIFO-RD @ REPORTS REPORT-U @ + REPORT-BYTES REPORT-U @ - SPAN:MAKE read {: got:n :}
      got 0 <= if false exit then
      REPORT-U @ got + REPORT-U !
   repeat
   true ;

\ End of file within ms, a negative ms none: nothing under the subject holds
\ the write end. FALSE when ms ran out first, which the zero-time probe of an
\ ignored signal expects. A failed read or poll throws E-PROC-OUTPUT.
: GONE-WITHIN? ( n -- bool )
   {: ms:n :}
   FIFO-DONE @ if true exit then
   FIFO-RD @ >FD ms TEST-FIFO:EOF-WITHIN {: eof:n :}
   eof 0 < if E-PROC-OUTPUT throw then
   eof 0= if false exit then
   true FIFO-DONE !
   true ;

: REPORTED ( n -- pid ) {: i:n :}
   i cells REPORTS + @ >PID ;

: REPORTED# ( -- n )
   REPORT-U @ 1 cells / ;

\ A FIFO no writer has opened yet reads end of file too, so a case judges end
\ of file only after both reports show the suite and its leaf hold the write end.
\ In, and each with a start: without one a reporter cannot be told from a
\ stranger, and every later claim about it would hold by default.
: REPORTS-IN? ( -- bool )
   REPORTS-READ?
   REPORTED# 0 ?do i REPORTED STARTED i cells STARTS + ! loop
   REPORTED# 0 ?do i cells STARTS + @ 0= if drop false then loop ;

\ Still the process that reported i: a start was taken, and the pid has it.
: REPORTED-SAME? ( n -- bool ) {: i:n :}
   i cells STARTS + @ {: was:n :}
   was 0<> i REPORTED STARTED was = and ;

\ Returns once no engine that reported is still the process that reported. A
\ killed engine takes a moment to die, and on Linux its zombie keeps its start
\ until its new parent reaps it, so "gone" is asked again until it holds.
: REPORTED-GONE ( -- )
   begin
      true
      REPORTED# 0 ?do i REPORTED-SAME? if drop false then loop
      if exit then
      SETTLE-MS PAUSE
   again ;

\ ---- what outlived the root -------------------------------------------------
\
\ Linux: a writer that outlived the root still holds this case's
\ GATE_SIGNAL_FIFO in /proc/<pid>/environ. Its record is read before any of it
\ prints, and one that ends while it is read answers none and is skipped. Its
\ fd 2 reaches the suite's capture file even once that is deleted, and the
\ writer's own output follows whatever the suite wrote there before it.

$20000 constant ENV-CAP
4096 constant CMD-CAP
4096 constant ERR-CAP

create ENV-TEXT ENV-CAP allot
create CMD-TEXT CMD-CAP allot
create ERR-TEXT ERR-CAP allot
variable ENTRY-AT                    \ where ENV-TEXT's current entry starts

\ The last n bytes, at most, of the regular file at the path into the buffer;
\ -1 when it names none or does not open. The open does not block, should a
\ FIFO be there by then.
: TAIL-READ ( str ^u8 n -- n )
   {: path:str dst:^ cap:n :}
   path FS:TRY-STAT 0= if -1 exit then
   FS:STAT-MODE@ FS:S-IFMT and FS:S-IFREG <> if -1 exit then
   FS:STAT-SIZE@ {: size:n :}
   path FS:>PATHZ FS:O-RDONLY FS:O-NONBLOCK or 0 open {: fd:n :}
   fd 0 < if -1 exit then
   size cap min {: want:n :}
   fd dst want size want - OS-FILE:PREAD {: got:n :}
   fd close
   got ;

: FIFO-KEY$ ( -- str ) s" GATE_SIGNAL_FIFO=" ;

: FIFO-ENTRY? ( str -- bool )
   {: e:str :}
   e FIFO-KEY$ STR:STARTS-WITH? 0= if false exit then
   e STR:DATA FIFO-KEY$ STR:LEN +
   e STR:LEN FIFO-KEY$ STR:LEN - >str FIFO$ STR:= ;

\ Whether the n bytes of ENV-TEXT, NUL-ended entries, hold this case's FIFO.
: ENV-HOLDS-FIFO? ( n -- bool )
   {: got:n :}
   0 ENTRY-AT !
   got 0 ?do
      ENV-TEXT i + c@ 0= if
         ENV-TEXT ENTRY-AT @ + i ENTRY-AT @ - >str
         FIFO-ENTRY? if unloop true exit then
         i 1+ ENTRY-AT !
      then
   loop
   false ;

\ The n bytes of CMD-TEXT, NUL-ended words, joined by spaces.
: CMD. ( n -- )
   {: u:n :}
   u 0 ?do
      CMD-TEXT i + c@ 0= if
         i 1+ u < if space then
      else CMD-TEXT i + 1 >str type then
   loop ;

: STAT. ( n str n -- )
   {: got:n label:str k:n :}
   space label type space got k STAT-FIELD type ;

\ The text of a TAIL-READ of n bytes into the buffer.
: TAIL. ( ^u8 n -- )
   {: buf:^ got:n :}
   got 0 < if s"  none" type cr exit then
   cr buf got >str type cr ;

: WRITER. ( n n n -- )
   {: pid:n got:n cmd:n :}
   s" signal: outlived the root: pid " type pid FMT:.INT
   got s" ppid" STAT-PPID STAT.
   got s" pgid" STAT-PGID STAT.
   got s" state" STAT-STATE STAT.
   got s" start" STAT-START STAT.
   s"  (clock ticks since boot)" type cr
   s"   command line: " type cmd CMD. cr
   s"   the last of what its fd 2 reaches:" type
   ERR-TEXT pid s" fd/2" PROC-PATH ERR-TEXT ERR-CAP TAIL-READ TAIL. ;

\ The record of the process the /proc entry names, if it holds this case's FIFO.
: OUTLIVED? ( str -- )
   {: name:str :}
   name STR:>NUMBER? MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: pid:n :}
   pid s" environ" PROC-PATH ENV-TEXT ENV-CAP READ-UPTO
   ENV-HOLDS-FIFO? 0= if exit then
   pid STAT-READ {: got:n :}
   pid s" cmdline" PROC-PATH CMD-TEXT CMD-CAP READ-UPTO {: cmd:n :}
   got 0= cmd 0 <= or if exit then
   pid got cmd WRITER. ;

\ Every process that holds this case's FIFO, then the root's log.
: OUTLIVED. ( -- )
   HB-TARGET-LINUX? 0= if exit then
   s" /proc" [: OUTLIVED? ;] FS-LIST:EACH
   s" the root's log:" type
   LOG-TEXT LOG$ LOG-TEXT LOG-CAP TAIL-READ TAIL. ;

\ What a failed case owes. The reaper of a killed root's suite outlives the root
\ and kills what it stopped; a writer it did not reach ends when LIFE closes.
: SWEEP ( -- )
   LIFE-WR PROCESS:CLOSE-CELL
   REPORTED# 0 ?do
      i REPORTED-SAME? if i REPORTED PROCESS:SIGKILL PROCESS:KILL-RAW drop then
   loop
   -1 GONE-WITHIN? drop ;

\ The two claims that outlive the subject, asked of whichever process ended the
\ suite: nothing holds the FIFO, and the engines that reported are gone.
: EXPECT-GONE ( -- )
   s" signal: no writer outlived the root" T-LABEL
   EXITING-MS GONE-WITHIN? {: gone:bool :}
   gone TTRUE
   gone 0= if OUTLIVED. then
   REPORTED-GONE ;

\ ---- the gate root ----------------------------------------------------------

: OPEN-NULL ( -- n )
   s\" /dev/null\z" STR:DATA open-rd {: fd:n :}
   fd 0 < if E-FS-OPEN throw then
   fd ;

: OPEN-LOG ( -- n )
   LOG$ FS:>PATHZ FS:O-WRONLY FS:O-CREAT or FS:O-TRUNC or FS:MODE-0644 open {: fd:n :}
   fd 0 < if E-FS-OPEN throw then
   fd ;

: NOHUP$ ( -- str )
   s" nohup" NOHUP FIND-EXECUTABLE MATCH option
      none OF s" gate-signal-test: required executable missing on PATH: nohup"
         EXIT-STATUS:UNAVAILABLE die ENDOF
      some OF ENDOF
   ;MATCH
   NOHUP swap >str ;

\ Stages the root's argv and answers the executable: the engine, or nohup with
\ the engine as its first argument. nohup sets SIGHUP to ignored and becomes
\ the engine, so the pid spawned is the root's either way.
: ROOT-ARGV ( -- str )
   PROC-ARGV-ENV-RESET
   CASE-NOHUP @ if ENGINE-CANDIDATE:PATH$ PROC-ARGV+ then
   s" --load" PROC-ARGV+
   s" test/gate-signal-root.f" PROC-ARGV+
   CASE-NOHUP @ if NOHUP$ exit then
   ENGINE-CANDIDATE:PATH$ ;

\ The watch is opened while the root is alive: macOS cannot register a process
\ that has already exited.
: ROOT-START ( -- )
   OPEN-FIFO
   OPEN-LIFE
   ROOT-ARGV {: exe:str :}
   s" TMPDIR" TMP$ PROC-ENV+
   REPORT-ENV
   PROC-ENV-INHERIT-MISSING
   OPEN-NULL OPEN-LOG {: in:n log:n :}
   exe in >FD log >FD log >FD PROC-SPAWN-ARGV-ENV-IO
   PID>N ROOT-PID !
   true ROOT-LIVE !
   in close
   log close
   ROOT-PID @ proc-watch-open dup 0 < if drop E-PROC-OUTPUT throw then ROOT-WATCH ! ;

\ A second signal may find the root already gone, so the answer is not read.
: ROOT-SIGNAL ( n -- ) {: sig:n :}
   ROOT-PID @ >PID sig PROCESS:KILL-RAW drop ;

: ROOT-REAP ( -- PROCESS:status )
   ROOT-PID @ >PID PROCESS:WAIT
   false ROOT-LIVE ! ;

: KILLED-BY? ( PROCESS:status n -- bool ) {: sig:n :}
   MATCH PROCESS:status
      exited OF drop false ENDOF
      signaled OF sig = ENDOF
   ;MATCH ;

\ A case that threw before the reap leaves the root to end here. The kill's own
\ outcome is no claim of this test.
: ROOT-END ( -- )
   ROOT-LIVE @ 0= if exit then
   ROOT-PID @ >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop
   ROOT-REAP drop
   s" the killed root's output:" type cr
   LOG-TEXT LOG$ LOG-TEXT LOG-CAP FS:READ-ALL >str type cr ;

\ Failure mode 8: SIGHUP is no signal to a root under nohup, so the root and
\ every process under it are still there IGNORED-MS later.
: EXPECT-IGNORED ( -- )
   SIGNAL:SIGHUP ROOT-SIGNAL
   s" ignored: SIGHUP did not end a root under nohup" T-LABEL
   ROOT-WATCH @ IGNORED-MS READY-WITHIN? TFALSE
   s" ignored: nor anything under it" T-LABEL
   0 GONE-WITHIN? TFALSE ;

: SIGNAL-BODY ( -- )
   ROOT-START
   s" signal: the suite and its leaf came up" T-LABEL
   REPORTS-IN? TTRUE
   CASE-NOHUP @ if EXPECT-IGNORED then
   CASE-SIG @ ROOT-SIGNAL
   CASE-AGAIN @ if AGAIN-GAP-MS PAUSE CASE-SIG @ ROOT-SIGNAL then
   s" signal: the root's status names the signal" T-LABEL
   ROOT-REAP CASE-SIG @ KILLED-BY? TTRUE
   s" signal: the scratch is gone when the root has ended" T-LABEL
   TMP-ENTRIES 0 T=
   EXPECT-GONE
   s" signal: nothing put the scratch back" T-LABEL
   TMP-ENTRIES 0 T= ;

\ Whatever the body asserted or threw. Every step is a no-op for a case that
\ passed. The sweep runs even when ending the root throws, and the descriptors
\ close and the scratch clears even when the sweep's wait throws.
: SIGNAL-END ( -- )
   [: [: ROOT-END ;]
      [: FIFO-DONE @ 0= if SWEEP then ;] finally ;]
   [: ROOT-WATCH PROCESS:CLOSE-CELL
      FIFO-RD PROCESS:CLOSE-CELL
      LIFE-WR PROCESS:CLOSE-CELL
      TMP-CLEAR ;] finally ;

\ The signal the root is to answer, whether it is sent twice, and whether the
\ root runs under nohup.
: SIGNAL-CASE ( n bool bool -- )
   CASE-NOHUP ! CASE-AGAIN ! CASE-SIG !
   [: SIGNAL-BODY ;] [: SIGNAL-END ;] finally ;

public

\ The ways this can fail, each asserted by a case MAIN runs:
\  1. An orphaned grandchild. Every spawned child leads its own process group
\     (src/lib/process-tree.f), so killing a suite's group leaves what the suite
\     spawned running. The suite and its leaf open the write end of a FIFO
\     (src/lib/test/fifo.f) at the path GATE_SIGNAL_FIFO names, the leaf maps it
\     into each process it spawns, and the read end reports end of file only
\     when the last holder is gone. The root holds no write end: its wait
\     status is the evidence it ended.
\  2. A suite mid-spawn. A child that appears after the suite's descendants were
\     listed, or after its parent was killed, is nobody's to end. The leaf is
\     inside its burst when the signal lands, and one writer that got away
\     holds the FIFO open.
\  3. A signal during cleanup. A root ending its suites or removing its tree that
\     takes the default action for the next signal dies half way.
\  4. A second signal. SIGTERM twice, AGAIN-GAP-MS apart, has the first one's
\     outcome.
\  5. Scratch in use. A tree removed while a writer lives comes back: every
\     writer makes its directory with `mkdir -p` and then a file in it.
\  6. A status that hides the signal. A root that cleans up and then exits 0,
\     or 1 like a red run, tells its caller the run finished.
\  7. An ignored signal. A root starts with its caller's ignored signals still
\     ignored: nohup's SIGHUP, the SIGINT of a background job under a shell
\     without job control. A root that catches one undoes the caller's choice,
\     and a test that inherits one never sees it delivered. A root under nohup
\     takes no action on SIGHUP, then answers SIGTERM; every other case gives
\     its children the default action for all three before it starts a root.
: MAIN ( -- )
   T-RESET
   SIGNALS-DEFAULT
   s" gate-signal" GT-START
   PATHS!
   s" gate-signal: SIGTERM" type cr
   SIGNAL:SIGTERM false false SIGNAL-CASE
   s" gate-signal: SIGINT" type cr
   SIGNAL:SIGINT false false SIGNAL-CASE
   s" gate-signal: SIGHUP" type cr
   SIGNAL:SIGHUP false false SIGNAL-CASE
   s" gate-signal: SIGTERM twice" type cr
   SIGNAL:SIGTERM true false SIGNAL-CASE
   s" gate-signal: SIGHUP ignored, then SIGTERM" type cr
   SIGNAL:SIGTERM false true SIGNAL-CASE
   GT-CLEANUP ;

;package

GATE-SIGNAL-TEST:MAIN
T-REPORT
s" gate-signal-test: ok" type cr
