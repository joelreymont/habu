\ genio-test.f - GENIO:READ-LINE answers a device's lines of any length, an
\ empty one included.
\ The device's accept reads an in-process source that holds every line before
\ the first read, so no read waits; its end is the end of input.
\ A device write that faults is caught with the output state its catch saved,
\ so the next write reaches its device rather than fd 1.
\ A writer device's emit hands its byte to its quotation as a one-byte str.
\ A device's write that types reaches fd 1, not that write again.
\ WITH-IO puts its caller back on the terminal when the body closed the
\ caller's device and a device it opened took that entry.
\ WITH-IO onto a closed device throws E-STATE and leaves its caller on the
\ devices it was on.
\ A task whose region was made before a device opened sends `type` to that
\ device once it selects it.
\ Three tasks each open two devices and close both 1,000,000 times while the
\ main task holds three; the next open takes one of the first nine entries.
\ One task opens 300 devices, types to each and closes each; a device opened
\ after takes an entry one of them held, and the old handle is stale.
\ Three tasks close one shared handle 1,000,000 times each, the winner opening
\ the next; a stale handle's close never closes a later open of its entry.
\ A device's close operation reads its own state.
\ A close returns while a write runs on its device, and the write's end runs
\ the close operation; the writer's next `type` then reaches the terminal.
\ A device's operation may close its own device: its close operation runs
\ once, after the operation returns, and a second close is E-GENIO-STATE.
\ A close wakes a read blocked on its device through the device's shutdown,
\ and the close operation runs once that read returned.
\ Two writes that each close the other's device both end, and each device's
\ close operation runs once.
\ 200,000 opens and closes, each racing another task's `type` to the device,
\ run each close operation once, and the next open takes the rounds' entry.
\ The REPL reads the current input device's lines, an empty one and one a word
\ reads included, and ends at its end of input.
\ Run: bin/hb --load src/lib/genio-test.f </dev/null
\ Off on Windows: its harness drives a pseudoterminal, which only POSIX has.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/task.f
require src/lib/genio-core.f
require src/lib/process.f
require src/lib/pty-harness.f
require src/lib/engine-candidate.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/adt/result.f

package GENIO-TEST
private

$A constant LF
$61 constant CH-A
$62 constant CH-B
$63 constant CH-C
$64 constant CH-D
1000 constant LONG-LEN                 \ several READ-LINE reads, the last partial
512 constant EVEN-LEN                  \ READ-LINE's reads end on the line's end
700 constant TASK-LEN                  \ read by the worker
256 constant TAIL-LEN                  \ a last line that fills its chunk
$1000 constant SRC-CAP
$10 constant SINK-CAP

create SRC SRC-CAP allot
create SINK SINK-CAP allot

variable SRC-LEN
variable SRC-AT
variable DEV
variable GOT-LEN
variable GOT-SAME
variable GOT-END
variable WANT-CH
variable GOT-CODE
variable SINK-N
variable SINK-DEV
variable FAULTY-DEV
variable CALLER-DEV
variable REUSE-DEV
300 constant MANY-N                    \ more entries than one chunk holds
MANY-N TYPED-BUFFER MANY n
variable MANY-OPENED
variable MANY-WRITES
variable MANY-SUM
TASK:MIN-STACK TASK:TASK READER
TASK:MIN-STACK TASK:TASK WRITER

\ ---- the source --------------------------------------------------------------

: PUT-BYTES ( n u8 -- ) {: len:n c:u8 :}
   len 0 ?do c SRC SRC-LEN @ + i + c! loop
   SRC-LEN @ len + SRC-LEN ! ;

: PUT-LINE ( n u8 -- )
   PUT-BYTES
   LF SRC SRC-LEN @ + c!
   SRC-LEN @ 1+ SRC-LEN ! ;

: PUT-ALL ( -- )
   0 SRC-LEN !  0 SRC-AT !
   LONG-LEN CH-A PUT-LINE
   EVEN-LEN CH-B PUT-LINE
   TASK-LEN CH-C PUT-LINE
   0 CH-A PUT-LINE
   TAIL-LEN CH-D PUT-BYTES ;

\ A line, without its newline, or its first `cap` bytes; the rest of a longer
\ line stays in the source for the next accept. -1 once the source is spent.
: SRC-ACCEPT ( ^u8 n -- n ) {: bytes:^ cap:n :}
   SRC-AT @ SRC-LEN @ >= if -1 exit then
   0
   begin ( len )
      dup cap >= if exit then
      SRC-AT @ SRC-LEN @ >= if exit then
      SRC-AT @ 1+ SRC-AT !
      SRC SRC-AT @ 1- + c@ LF = if exit then
      SRC SRC-AT @ 1- + c@ over bytes swap + c!
      1+
   again ;

: NO-EMIT ( n -- ) drop ;
: NO-KEY ( -- n ) GENIO:E-IO throw ;
: NO-READY? ( -- bool ) false ;
: NO-READ ( ^u8 n -- n ) {: a:^ cap:n :} 0 ;
: NO-ACCEPT ( ^u8 n -- n ) {: a:^ cap:n :} -1 ;
: NO-WRITE ( str -- ) {: s:str :} ;
: NOTHING ( -- ) ;

: OPEN-SRC ( -- )
   [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   [: NO-WRITE ;] [: SRC-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   [: NOTHING ;] 0 GENIO:DEVICE GENIO:DEVICE>N DEV ! ;

\ ---- reading through the device ------------------------------------------------

: SAME? ( str n -- bool ) {: s:str c:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c <> if false unloop exit then loop
   true ;

: DEV@ ( -- GENIO:device )
   DEV @ GENIO:>DEVICE ;


: LINE-BODY ( -- )
   GENIO:READ-LINE {: s:str more:bool :}
   more 0= GOT-END !  s STR:LEN GOT-LEN !  s WANT-CH @ SAME? GOT-SAME ! ;

: LINE-TRY ( -- )
   ['] LINE-BODY catch GOT-CODE ! ;

: TERMINAL-RUN ( [ -- ] n -- ) {: body c:n :}
   -1 GOT-LEN !  false GOT-SAME !  false GOT-END !  0 GOT-CODE !  c WANT-CH !
   DEV@ GENIO:TERMINAL body GENIO:WITH-IO ;

: T-LINE ( n n str -- ) {: want:n c:n ls:str :}
   ls T-LABEL
   [: LINE-TRY ;] c TERMINAL-RUN
   GOT-CODE @ 0 T=
   GOT-LEN @ want T=
   GOT-SAME @ TTRUE
   GOT-END @ TFALSE ;

: T-END-LINE ( str -- ) {: ls:str :}
   ls T-LABEL
   [: LINE-TRY ;] 0 TERMINAL-RUN
   GOT-CODE @ 0 T=
   GOT-END @ TTRUE ;

\ ---- a device write that faults ---------------------------------------------
\ The sink appends what it is written; the faulty device's write reads address 0.

: SINK-WRITE ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      SINK-N @ SINK-CAP < if s STR:DATA i + c@ SINK SINK-N @ + c!  SINK-N @ 1+ SINK-N ! then
   loop ;

: FAULTY-WRITE ( str -- ) {: s:str :}
   NULL-PTR BYTE-VIEW c@ drop ;

: FAULT-TYPE ( -- ) s" x" type ;
: SINK-TYPE ( -- ) s" y" type ;

: T-FAULTING-WRITE ( -- )
   s" a write after a caught faulting device write reaches its device" T-LABEL
   [: SINK-WRITE ;] GENIO:WRITER GENIO:DEVICE>N SINK-DEV !
   [: FAULTY-WRITE ;] GENIO:WRITER GENIO:DEVICE>N FAULTY-DEV !
   0 SINK-N !
   [: GENIO:TERMINAL FAULTY-DEV @ GENIO:>DEVICE [: FAULT-TYPE ;] GENIO:WITH-IO ;]
   catch GOT-CODE !
   GENIO:SELF GENIO:DEVICE>N {: self:n :}
   GENIO:TERMINAL SINK-DEV @ GENIO:>DEVICE [: SINK-TYPE ;] GENIO:WITH-IO
   FAULTY-DEV @ GENIO:>DEVICE GENIO:CLOSE
   SINK-DEV @ GENIO:>DEVICE GENIO:CLOSE
   GOT-CODE @ 110 T=
   self GENIO:TERMINAL GENIO:DEVICE>N T=
   SINK SINK-N @ >str s" y" T$= ;

\ A device's write that types reaches fd 1, read back from a pipe there, and
\ not that write again: the funnel is busy while the device's write runs.
variable FD1-KEPT
variable INNER-R
variable INNER-W
create INNER-BUF SINK-CAP allot

: NESTED-WRITE ( str -- ) SINK-WRITE s" !" type ;
: NESTED-BODY ( -- ) s" hi" type ;
: FREE-FD ( n -- n ) begin dup 1 0 fcntl 0 < 0= while 1+ repeat ;

: T-WRITE-INSIDE-WRITE ( -- )
   s" a device write's own type reaches fd 1, not its device" T-LABEL
   [: NESTED-WRITE ;] GENIO:WRITER {: dev:GENIO:device :}
   0 SINK-N !
   pipe 0 <> if 1 throw then INNER-W ! INNER-R !
   10 FREE-FD FD1-KEPT !  1 FD1-KEPT @ dup2 drop
   INNER-W @ 1 dup2 drop  INNER-W @ close
   GENIO:TERMINAL dev [: NESTED-BODY ;] GENIO:WITH-IO
   FD1-KEPT @ 1 dup2 drop  FD1-KEPT @ close
   INNER-R @ INNER-BUF SINK-CAP SPAN:MAKE read {: got:n :}
   INNER-R @ close
   dev GENIO:CLOSE
   SINK SINK-N @ >str s" hi" T$=
   INNER-BUF got 0 max >str s" !" T$= ;

: EMIT-BODY ( -- ) [char] e GENIO:EMIT ;

: T-WRITER-EMIT ( -- )
   s" a writer device's emit hands its byte to the quotation" T-LABEL
   [: SINK-WRITE ;] GENIO:WRITER {: dev:GENIO:device :}
   0 SINK-N !
   GENIO:TERMINAL dev [: EMIT-BODY ;] GENIO:WITH-IO
   dev GENIO:CLOSE
   SINK SINK-N @ >str s" e" T$= ;

: REUSE-BODY ( -- )
   CALLER-DEV @ GENIO:>DEVICE GENIO:CLOSE
   [: NO-WRITE ;] GENIO:WRITER GENIO:DEVICE>N REUSE-DEV ! ;

: T-RESTORE-REUSED ( -- )
   s" WITH-IO leaves its caller on the terminal when the body closed the caller's device" T-LABEL
   [: NO-WRITE ;] GENIO:WRITER dup GENIO:DEVICE>N CALLER-DEV !
   GENIO:OUTPUT!
   [: GENIO:TERMINAL GENIO:TERMINAL [: REUSE-BODY ;] GENIO:WITH-IO ;]
   catch GOT-CODE !
   GENIO:OUTPUT@ GENIO:DEVICE>N {: out:n :}
   GOT-CODE @ 0 T=
   out GENIO:TERMINAL GENIO:DEVICE>N T=
   REUSE-DEV @ GENIO:>DEVICE GENIO:CLOSE ;

\ ---- a task made before its output device -------------------------------------
\ WRITER's region, routing cells included, is made before the sink opens.
: WRITER-BODY ( -- )
   SINK-DEV @ GENIO:>DEVICE GENIO:OUTPUT!
   s" w" type
   0 TASK:RETURN ;

: T-EARLY-TASK ( -- )
   s" a task made before a device sends type to it once it selects it" T-LABEL
   WRITER TASK:PREPARE
   [: SINK-WRITE ;] GENIO:WRITER GENIO:DEVICE>N SINK-DEV !
   0 SINK-N !
   ['] WRITER-BODY WRITER TASK:ACTIVATE
   WRITER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH
   SINK-DEV @ GENIO:>DEVICE GENIO:CLOSE
   SINK SINK-N @ >str s" w" T$= ;

\ ---- entries released while other tasks claim ------------------------------
\ It runs before any other device opens, so its first device's entry is the
\ process's first.
1000000 constant CHURN-ROUNDS
TASK:MIN-STACK TASK:TASK CHURN-A
TASK:MIN-STACK TASK:TASK CHURN-B
TASK:MIN-STACK TASK:TASK CHURN-C

: QUIET ( -- GENIO:device )
   [: NO-WRITE ;] GENIO:WRITER ;

: CHURN-BODY ( -- )
   CHURN-ROUNDS 0 ?do QUIET QUIET GENIO:CLOSE GENIO:CLOSE loop
   0 TASK:RETURN ;

: CHURN-JOIN ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

\ A handle's low 32 bits are its entry.
: ENTRY-INDEX ( GENIO:device -- n )
   GENIO:DEVICE>N $FFFFFFFF and ;

: T-CHURN ( -- )
   s" an open after tasks churned entries takes one of the first nine"
   T-LABEL
   QUIET QUIET QUIET {: d1:GENIO:device d2:GENIO:device d3:GENIO:device :}
   ['] CHURN-BODY CHURN-A TASK:ACTIVATE
   ['] CHURN-BODY CHURN-B TASK:ACTIVATE
   ['] CHURN-BODY CHURN-C TASK:ACTIVATE
   CHURN-A CHURN-JOIN  CHURN-B CHURN-JOIN  CHURN-C CHURN-JOIN
   QUIET {: next:GENIO:device :}
   next ENTRY-INDEX d1 ENTRY-INDEX - {: offset:n :}
   \ The offset, or 8 when it is more, so a failure prints it.
   offset dup 8 min T=
   d1 GENIO:CLOSE  d2 GENIO:CLOSE  d3 GENIO:CLOSE  next GENIO:CLOSE ;

\ ---- more devices than one chunk's entries ----------------------------------
\ Device i's state is i, and its write adds the state of the device it runs for.
: MANY-WRITE ( str -- ) {: s:str :}
   MANY-WRITES @ 1+ MANY-WRITES !
   MANY-SUM @ GENIO:SELF-STATE + MANY-SUM ! ;

: MANY-OPEN ( -- )
   MANY-N 0 ?do
      [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
      [: MANY-WRITE ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
      [: NOTHING ;] i GENIO:DEVICE
      GENIO:DEVICE>N i MANY !
      i 1+ MANY-OPENED !
   loop ;

: MANY-TYPE ( -- ) s" m" type ;

: T-MANY-DEVICES ( -- )
   s" one task opens, writes to and closes 300 devices" T-LABEL
   0 MANY-OPENED !  0 MANY-WRITES !  0 MANY-SUM !
   [: MANY-OPEN ;] catch GOT-CODE !
   GOT-CODE @ 0 T=
   MANY-OPENED @ MANY-N T=
   MANY-OPENED @ 0 ?do
      GENIO:TERMINAL i MANY @ GENIO:>DEVICE [: MANY-TYPE ;] GENIO:WITH-IO
   loop
   MANY-OPENED @ 0 ?do i MANY @ GENIO:>DEVICE GENIO:CLOSE loop
   MANY-WRITES @ MANY-N T=
   MANY-SUM @ MANY-N dup 1- * 2 / T=
   s" a device opened after them takes an entry one held, and its old handle is stale" T-LABEL
   [: NO-WRITE ;] GENIO:WRITER GENIO:DEVICE>N {: fresh:n :}
   \ The entry released last is the first a claim takes again.
   MANY-N 1- MANY @ {: old:n :}
   fresh GENIO:>DEVICE ENTRY-INDEX  old GENIO:>DEVICE ENTRY-INDEX T=
   [: old GENIO:>DEVICE GENIO:CLOSE ;] catch GENIO:E-STATE T=
   [: fresh GENIO:>DEVICE GENIO:CLOSE ;] catch 0 T= ;

\ ---- closes racing on one handle ---------------------------------------------
\ Each handle published is closed once, but the last: were a stale handle's
\ close to close a later open of its entry, the sums would differ by a multiple
\ of 2^32, that open's handle never counted won. Correct code never fails it;
\ a two-step close fails it by chance, hence the rounds.
1000000 constant RACE-ROUNDS
TASK:MIN-STACK TASK:TASK RACE-A
TASK:MIN-STACK TASK:TASK RACE-B
TASK:MIN-STACK TASK:TASK RACE-C
variable RACE-H                        \ the shared handle
variable RACE-PUB                      \ the sum of the handles published
variable RACE-WON                      \ the sum of the handles whose close won
variable RACE-ODD                      \ closes failed with a code but E-STATE

: RACE-PUBLISH ( -- )
   QUIET GENIO:DEVICE>N {: new:n :}
   new RACE-PUB atomic-add drop
   new RACE-H atomic! ;

: RACE-ROUND ( -- )
   RACE-H atomic@ {: h:n :}
   [: h GENIO:>DEVICE GENIO:CLOSE ;] catch {: code:n :}
   code 0= if h RACE-WON atomic-add drop RACE-PUBLISH exit then
   code GENIO:E-STATE <> if 1 RACE-ODD atomic-add drop then ;

: RACE-BODY ( -- )
   RACE-ROUNDS 0 ?do RACE-ROUND loop
   0 TASK:RETURN ;

: T-STALE-CLOSE ( -- )
   s" a stale handle's close never closes a later open of its entry" T-LABEL
   0 RACE-PUB !  0 RACE-WON !  0 RACE-ODD !
   RACE-PUBLISH
   ['] RACE-BODY RACE-A TASK:ACTIVATE
   ['] RACE-BODY RACE-B TASK:ACTIVATE
   ['] RACE-BODY RACE-C TASK:ACTIVATE
   RACE-A CHURN-JOIN  RACE-B CHURN-JOIN  RACE-C CHURN-JOIN
   RACE-ODD @ 0 T=
   RACE-PUB @ RACE-WON @ - RACE-H @ - 0 T=
   RACE-H @ GENIO:>DEVICE GENIO:CLOSE ;

\ ---- a close operation's own state -------------------------------------------
variable CLOSE-STATE

: CLOSE-SEES ( -- ) GENIO:SELF-STATE CLOSE-STATE ! ;

: T-CLOSE-STATE ( -- )
   s" a device's close operation reads its own state" T-LABEL
   0 CLOSE-STATE !
   [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   [: NO-WRITE ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   [: CLOSE-SEES ;] 77 GENIO:DEVICE
   GENIO:CLOSE
   CLOSE-STATE @ 77 T= ;

\ ---- a close racing a write on its device -------------------------------------
\ LIVE-A waits inside LIVE-D's write while the main task closes LIVE-D; the
\ free stack is last in, first out, so the next open takes LIVE-D's entry.
TASK:MIN-STACK TASK:TASK LIVE-A
variable LIVE-D
variable LIVE-STARTED
variable LIVE-GO                       \ ends LIVE-A's first write
variable LIVE-WROTE                    \ LIVE-A's first `type` returned
variable LIVE-AGAIN                    \ lets LIVE-A write again
variable D-WRITES
variable D-CLOSES
variable E-WRITES

: LIVE-DEV ( -- GENIO:device )
   LIVE-D @ GENIO:>DEVICE ;

: D-WRITE ( str -- ) {: s:str :}
   1 D-WRITES atomic-add drop
   1 LIVE-STARTED atomic!
   [: LIVE-GO atomic@ 0<> ;] TEST-WAIT:POLL ;

: D-CLOSE ( -- ) 1 D-CLOSES atomic-add drop ;
: E-WRITE ( str -- ) {: s:str :} 1 E-WRITES atomic-add drop ;

: LIVE-A-BODY ( -- )
   LIVE-DEV GENIO:OUTPUT!
   s" " type
   1 LIVE-WROTE atomic!
   [: LIVE-AGAIN atomic@ 0<> ;] TEST-WAIT:POLL
   s" " type
   GENIO:OUTPUT@ GENIO:DEVICE>N TASK:RETURN ;

: T-CLOSED-SELECT ( -- )
   s" WITH-IO onto a closed device leaves its caller on its devices" T-LABEL
   [: NO-WRITE ;] GENIO:WRITER {: dev:GENIO:device :}
   [: NO-WRITE ;] GENIO:WRITER {: shut:GENIO:device :}
   shut GENIO:CLOSE
   dev GENIO:INPUT!
   GENIO:INPUT@ GENIO:DEVICE>N {: in:n :}
   GENIO:OUTPUT@ GENIO:DEVICE>N {: out:n :}
   [: GENIO:TERMINAL shut [: ;] GENIO:WITH-IO ;] catch
   GENIO:E-STATE T=
   GENIO:INPUT@ GENIO:DEVICE>N in T=
   GENIO:OUTPUT@ GENIO:DEVICE>N out T=
   dev GENIO:CLOSE ;

: LIVE-OPEN ( -- )
   [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   [: D-WRITE ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   [: D-CLOSE ;] 0 GENIO:DEVICE
   GENIO:DEVICE>N LIVE-D ! ;

: T-WRITE-LIVE ( -- )
   s" a close returns while a write is on its device, whose end closes it" T-LABEL
   0 LIVE-STARTED !  0 LIVE-GO !  0 LIVE-WROTE !  0 LIVE-AGAIN !
   0 D-WRITES !  0 D-CLOSES !  0 E-WRITES !
   LIVE-OPEN
   ['] LIVE-A-BODY LIVE-A TASK:ACTIVATE
   LIVE-STARTED 1 LIVE-A TEST-WAIT:FOR-CELL
   LIVE-DEV GENIO:CLOSE
   D-CLOSES atomic@ 0 T=
   1 LIVE-GO atomic!
   LIVE-WROTE 1 LIVE-A TEST-WAIT:FOR-CELL
   D-CLOSES atomic@ 1 T=
   [: E-WRITE ;] GENIO:WRITER {: e:GENIO:device :}
   e ENTRY-INDEX LIVE-DEV ENTRY-INDEX T=
   1 LIVE-AGAIN atomic!
   LIVE-A TASK:JOIN MATCH result
      ok OF GENIO:TERMINAL GENIO:DEVICE>N T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH
   D-WRITES @ 1 T=
   E-WRITES @ 0 T=
   e GENIO:CLOSE ;

\ ---- an operation closing its own device -------------------------------------
variable SELF-CODE
variable SELF-CLOSES
variable SELF-SEEN                     \ SELF-CLOSES once the CLOSE returned

: SELF-CLOSE ( str -- ) {: s:str :}
   [: GENIO:SELF GENIO:CLOSE ;] catch SELF-CODE !
   SELF-CLOSES @ SELF-SEEN ! ;

: SELF-CLOSED ( -- ) 1 SELF-CLOSES +! ;

: SELF-OPEN ( -- GENIO:device )
   [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   [: SELF-CLOSE ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   [: SELF-CLOSED ;] 0 GENIO:DEVICE ;

: T-CLOSE-SELF ( -- )
   s" a device's operation closes its own device, closed once it returns" T-LABEL
   -1 SELF-CODE !  0 SELF-CLOSES !  -1 SELF-SEEN !
   SELF-OPEN {: d:GENIO:device :}
   GENIO:TERMINAL d [: s" " GENIO:WRITE ;] GENIO:WITH-IO
   SELF-CODE @ 0 T=
   SELF-SEEN @ 0 T=
   SELF-CLOSES @ 1 T=
   [: d GENIO:CLOSE ;] catch GENIO:E-STATE T= ;

\ ---- a close waking a blocked read -------------------------------------------
\ BLOCKED's key parks on BLOCK-SEM, which only the shutdown signals, then
\ waits for BLOCK-GO, so the close operation runs after CLOSE returned.
TASK:MIN-STACK TASK:TASK BLOCKED
TASK:SEMAPHORE BLOCK-SEM
variable BLOCK-D
variable BLOCK-IN                      \ BLOCKED is inside the key operation
variable BLOCK-GO                      \ lets the woken key answer
variable BLOCK-CLOSES

: BLOCK-KEY ( -- n )
   1 BLOCK-IN atomic!
   BLOCK-SEM TASK:WAIT-SEM
   [: BLOCK-GO atomic@ 0<> ;] TEST-WAIT:POLL
   CH-A ;

: BLOCK-SHUTDOWN ( -- ) BLOCK-SEM TASK:SIGNAL-SEM ;
: BLOCK-CLOSE ( -- ) 1 BLOCK-CLOSES atomic-add drop ;

: BLOCK-OPEN ( -- GENIO:device )
   [: NO-EMIT ;] [: BLOCK-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   [: NO-WRITE ;] [: NO-ACCEPT ;] [: NOTHING ;] [: BLOCK-SHUTDOWN ;]
   [: BLOCK-CLOSE ;] 0 GENIO:DEVICE ;

: BLOCKED-BODY ( -- )
   BLOCK-D @ GENIO:>DEVICE GENIO:INPUT!
   GENIO:KEY TASK:RETURN ;

: T-BLOCKED-READ ( -- )
   s" a close wakes a read blocked on its device" T-LABEL
   0 BLOCK-IN !  0 BLOCK-GO !  0 BLOCK-CLOSES !
   0 BLOCK-SEM TASK:SEMAPHORE-INIT
   BLOCK-OPEN {: d:GENIO:device :}
   d GENIO:DEVICE>N BLOCK-D !
   ['] BLOCKED-BODY BLOCKED TASK:ACTIVATE
   BLOCK-IN 1 BLOCKED TEST-WAIT:FOR-CELL
   d GENIO:CLOSE
   BLOCK-CLOSES atomic@ 0 T=
   1 BLOCK-GO atomic!
   BLOCKED TASK:JOIN MATCH result
      ok OF CH-A T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH
   BLOCK-CLOSES atomic@ 1 T=
   BLOCK-SEM TASK:SEMAPHORE-DESTROY ;

\ ---- two writes closing each other's device ----------------------------------
\ Each write waits until the other is inside too, so each close finds the
\ other task inside the device it closes.
TASK:MIN-STACK TASK:TASK MUTUAL-A
TASK:MIN-STACK TASK:TASK MUTUAL-B
variable X-D
variable Y-D
variable X-IN
variable Y-IN
variable X-CLOSES
variable Y-CLOSES

: OPEN-WRITER ( [ str -- ] [ -- ] -- n ) {: qwrite qclose :}
   [: NO-EMIT ;] [: NO-KEY ;] [: NO-READY? ;] [: NO-READ ;]
   qwrite [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   qclose 0 GENIO:DEVICE GENIO:DEVICE>N ;

: CROSS ( ^n ^n ^n -- ) {: mine:^ theirs:^ dev:^ :}
   1 mine atomic!
   [: theirs atomic@ 0<> ;] TEST-WAIT:POLL
   dev @ GENIO:>DEVICE GENIO:CLOSE ;

: X-WRITE ( str -- ) {: s:str :} X-IN Y-IN Y-D CROSS ;
: Y-WRITE ( str -- ) {: s:str :} Y-IN X-IN X-D CROSS ;
: X-CLOSE ( -- ) 1 X-CLOSES atomic-add drop ;
: Y-CLOSE ( -- ) 1 Y-CLOSES atomic-add drop ;

: TYPE-TO ( ^n -- ) {: dev:^ :}
   dev @ GENIO:>DEVICE GENIO:OUTPUT!
   s" " type ;

: MUTUAL-A-BODY ( -- ) X-D TYPE-TO 0 TASK:RETURN ;
: MUTUAL-B-BODY ( -- ) Y-D TYPE-TO 0 TASK:RETURN ;

: T-MUTUAL-CLOSE ( -- )
   s" two writes that close each other's device both end" T-LABEL
   0 X-IN !  0 Y-IN !  0 X-CLOSES !  0 Y-CLOSES !
   [: X-WRITE ;] [: X-CLOSE ;] OPEN-WRITER X-D !
   [: Y-WRITE ;] [: Y-CLOSE ;] OPEN-WRITER Y-D !
   ['] MUTUAL-A-BODY MUTUAL-A TASK:ACTIVATE
   ['] MUTUAL-B-BODY MUTUAL-B TASK:ACTIVATE
   MUTUAL-A CHURN-JOIN  MUTUAL-B CHURN-JOIN
   X-CLOSES atomic@ 1 T=
   Y-CLOSES atomic@ 1 T= ;

\ ---- opens and closes racing a writer ----------------------------------------
\ Each round TYPIST types to the round's device while the main task closes it;
\ whichever leaves last runs the close operation, so before the round ends.
200000 constant TYPE-ROUNDS
TASK:MIN-STACK TASK:TASK TYPIST
TASK:SEMAPHORE TYPE-GO                 \ the round's device is in TYPE-D
TASK:SEMAPHORE TYPE-ROUTED             \ TYPIST's output is on it
TASK:SEMAPHORE TYPE-DONE               \ TYPIST's `type` returned
variable TYPE-D
variable TYPE-CLOSES

: TYPE-CLOSE ( -- ) 1 TYPE-CLOSES atomic-add drop ;

: TYPIST-ROUND ( -- )
   TYPE-GO TASK:WAIT-SEM
   TYPE-D @ GENIO:>DEVICE GENIO:OUTPUT!
   TYPE-ROUTED TASK:SIGNAL-SEM
   s" " type
   TYPE-DONE TASK:SIGNAL-SEM ;

: TYPIST-BODY ( -- )
   TYPE-ROUNDS 0 ?do TYPIST-ROUND loop
   0 TASK:RETURN ;

: CLOSE-ROUND ( -- )
   [: NO-WRITE ;] [: TYPE-CLOSE ;] OPEN-WRITER TYPE-D !
   TYPE-GO TASK:SIGNAL-SEM
   TYPE-ROUTED TASK:WAIT-SEM
   TYPE-D @ GENIO:>DEVICE GENIO:CLOSE
   TYPE-DONE TASK:WAIT-SEM ;

: TYPE-SEMS-INIT ( -- )
   0 TYPE-GO TASK:SEMAPHORE-INIT
   0 TYPE-ROUTED TASK:SEMAPHORE-INIT
   0 TYPE-DONE TASK:SEMAPHORE-INIT ;

: TYPE-SEMS-DESTROY ( -- )
   TYPE-GO TASK:SEMAPHORE-DESTROY
   TYPE-ROUTED TASK:SEMAPHORE-DESTROY
   TYPE-DONE TASK:SEMAPHORE-DESTROY ;

: T-CLOSE-RACE ( -- )
   s" opens and closes racing a writer leak no entry" T-LABEL
   0 TYPE-CLOSES !
   TYPE-SEMS-INIT
   ['] TYPIST-BODY TYPIST TASK:ACTIVATE
   CLOSE-ROUND  TYPE-D @ GENIO:>DEVICE ENTRY-INDEX {: entry:n :}
   TYPE-ROUNDS 1 ?do CLOSE-ROUND loop
   TYPIST CHURN-JOIN
   TYPE-CLOSES atomic@ TYPE-ROUNDS T=
   QUIET {: after:GENIO:device :}
   after ENTRY-INDEX entry T=
   after GENIO:CLOSE
   TYPE-SEMS-DESTROY ;

\ ---- the worker ---------------------------------------------------------------
\ The worker's line is released on its exit chain, which TASK:JOIN has run.
: READER-BODY ( -- )
   DEV@ GENIO:INPUT!
   GENIO:READ-LINE drop {: s:str :}
   s CH-C SAME? if s STR:LEN else -1 then TASK:RETURN ;

: T-WORKER ( -- )
   s" a worker reads a 700-byte line" T-LABEL
   ['] READER-BODY READER TASK:ACTIVATE
   READER TASK:JOIN MATCH result
      ok OF TASK-LEN T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

: CLOSE-ALL ( -- )
   DEV@ GENIO:CLOSE ;

\ ---- the REPL over a device -----------------------------------------------------
\ Only a tty runs the REPL, so a child on a pty includes the fixture. It exits,
\ prompts on the tty again, or says ok to lines the device never sent.
0 constant REPL-HUNG-UP
1 constant REPL-AT-TTY
2 constant REPL-LOOPED

: REPL-ENDING ( -- n )
   begin
      s\"  ok\r\n\r\x1B[K🐍> " PTY-HARNESS:IN-BUF? if REPL-AT-TTY exit then
      s" DEVICE-AFTER" s\"  ok\r\n ok\r\n" PTY-HARNESS:AFTER? if REPL-LOOPED exit then
      PTY-HARNESS:MASTER-FD PTY-HARNESS:READ-STEP 0 < if REPL-HUNG-UP exit then
   again ;

\ A child left reading the tty gets its ^D; one that never ends is killed.
: REPL-STOP ( n -- ) {: how:n :}
   how REPL-AT-TTY = if 4 PTY-HARNESS:SEND-BYTE then
   how REPL-LOOPED = if PTY-HARNESS:CHILD-PID PROCESS:SIGKILL PROCESS:KILL-RAW drop then ;

: T-REPL-DEVICE ( -- )
   s" the REPL reads the input device's lines and ends at its end of input" T-LABEL
   ENGINE-CANDIDATE:PATH$ PTY-HARNESS:SPAWN-ON-PTY
   s" 🐍> " PTY-HARNESS:WAIT-FOR dup TTRUE if
      PTY-HARNESS:BUF-CLEAR
      s" include test/fixtures/genio-repl-device.f" PTY-HARNESS:SEND-LINE
      REPL-ENDING {: how:n :}
      how REPL-STOP
      how REPL-HUNG-UP T=
      s\" 300\r\nDEVICE-REPL" PTY-HARNESS:IN-BUF? TTRUE
      s" DEVICE-AFTER" PTY-HARNESS:IN-BUF? TTRUE
   then
   PTY-HARNESS:REAP {: oc :}
   ENGINE-CANDIDATE:PATH$ PTY-HARNESS:BUF$ s" " oc 0 T-ENDING-EXITED=
   PTY-HARNESS:CLOSE-MASTER ;

public

: GENIO-TEST-RUN ( -- )
   T-RESET
   T-CHURN
   PUT-ALL
   OPEN-SRC
   LONG-LEN CH-A s" READ-LINE answers a 1000-byte line whole" T-LINE
   EVEN-LEN CH-B s" READ-LINE answers a 512-byte line whole" T-LINE
   T-WORKER
   0 CH-A s" READ-LINE answers an empty line, not the end of input" T-LINE
   TAIL-LEN CH-D s" READ-LINE answers a last line that fills its chunk and has no newline" T-LINE
   s" the end of input answers no line" T-END-LINE
   CLOSE-ALL
   T-FAULTING-WRITE
   T-WRITER-EMIT
   T-WRITE-INSIDE-WRITE
   T-RESTORE-REUSED
   T-EARLY-TASK
   T-MANY-DEVICES
   T-STALE-CLOSE
   T-CLOSE-STATE
   T-WRITE-LIVE
   T-CLOSED-SELECT
   T-CLOSE-SELF
   T-BLOCKED-READ
   T-MUTUAL-CLOSE
   T-CLOSE-RACE
   T-REPL-DEVICE
   T-REPORT ;

;package

GENIO-TEST:GENIO-TEST-RUN
[then]
