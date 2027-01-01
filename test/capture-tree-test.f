\ capture-tree-test.f - a capture that ends its child early ends what the
\ child started. An overflow ends the sleeper the child started
\ (test/check-signal-subject.f), which leads its own process group as every
\ spawn does: a kill of the child's pid or group reaches neither.
\ A capture ends on its child's exit while a process the child left holds its
\ pipes, idle or writing, and the capture ends that holder. One that holds no
\ pipe lives on, and a writer outside the child's tree ends once the capture
\ closes the pipes. A capturing program that answers a stop ends the sleeper too
\ and dies of the signal, whether the capture waits for output or, its child's
\ output closed, for the child's exit. A window of -1 on the report FIFO waits
\ for its end of file.

require src/lib/error.f
require src/lib/fs.f
require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/test/fifo.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/time.f
require src/lib/signal.f
require src/lib/test/ending.f

package CAPTURE-TREE-TEST

1 cells constant REPORT-BYTES        \ the subject's pid
64 constant CAP
8 constant SHORT-CAP                 \ shorter than the subject's line

create REPORT REPORT-BYTES allot
create OUT-BUF CAP allot
create ERR-BUF CAP allot
create FIFO PATH-CAP allot
create IN PATH-CAP allot
create HOLD PATH-CAP allot

variable REPORT-U                    \ bytes of REPORT read so far
variable FIFO-U
variable FIFO-RD
variable IN-U
variable IN-RD
variable HOLD-U
variable HOLD-WR                     \ the write end of the FIFO the sleeper reads
variable STOP-PID
variable STOP-WATCH

TYPED-VARIABLE REPORTED bool         \ the subject's pid arrived
TYPED-VARIABLE FIFO-DONE bool        \ the read end has reported end of file
false REPORTED !
true FIFO-DONE !
PROCESS:NO-FD FIFO-RD !
PROCESS:NO-FD IN-RD !
PROCESS:NO-FD HOLD-WR !
PROCESS:NO-FD STOP-WATCH !

\ ---- the report FIFO --------------------------------------------------------
\ The subject first opens the write end, by the path CHECK_SIGNAL_FIFO names,
\ and maps it into the sleeper, so the read end reports end of file only when
\ neither is left. A FIFO no writer has opened reads end of file too, so end of
\ file counts only after the subject's report.

: FIFO$ ( -- str )
   FIFO FIFO-U @ >str ;

: IN$ ( -- str )
   IN IN-U @ >str ;

: HOLD$ ( -- str )
   HOLD HOLD-U @ >str ;

\ A new FIFO for the case, its read end open before the capture starts, so the
\ subject's open of the write end does not wait.
: OPEN-FIFO ( -- )
   GT-ROOT FIFO TEST-FIFO:MAKE {: u:n r:fd :}
   u FIFO-U !
   r FD>N FIFO-RD !
   0 REPORT-U !
   false REPORTED !
   false FIFO-DONE ! ;

\ IN, its read end kept so the test's write finds a reader whatever the
\ capture left.
: OPEN-IN ( -- )
   GT-ROOT IN TEST-FIFO:MAKE {: u:n r:fd :}
   u IN-U !
   r FD>N IN-RD ! ;

\ A new FIFO for the subject's sleeper to read (test/check-signal-subject.f),
\ its write end this test's alone: the sleeper ends when the capture kills it,
\ when HOLD-RELEASE closes the write end, or with this process.
: OPEN-HOLD ( -- )
   GT-ROOT HOLD TEST-FIFO:MAKE {: u:n r:fd :}
   u HOLD-U !
   HOLD$ FD:TRY-FIFO-WRITER MATCH option
      none OF E-FS-OPEN throw ENDOF
      some OF ENDOF
   ;MATCH {: w:fd :}
   w FD:FD-CLOEXEC!
   w FD>N HOLD-WR !
   r FD>N close ;

\ Ends a sleeper the capture left; safe to repeat.
: HOLD-RELEASE ( -- )
   HOLD-WR PROCESS:CLOSE-CELL ;

\ The read end within ms: a positive count once it has bytes or has reached end
\ of file, 0 when ms ran out first, a negative errno when the poll failed.
: READY-WITHIN ( n -- n )
   {: ms:n :}
   FIFO-RD @ >FD FD:POLLIN PROCESS:PFD!
   1 ms >MS TIME:DEADLINE PROCESS:POLL-RESTART ;

\ The subject's pid, already in the FIFO or never coming, since the capture has
\ reaped the subject or REPORT-AWAITED? saw the FIFO readable: anything else
\ read or polled is a failed report.
: REPORT-READ? ( -- bool )
   begin REPORT-U @ REPORT-BYTES < while
      0 READY-WITHIN {: ready:n :}
      ready 0 <= if false exit then
      FIFO-RD @ REPORT REPORT-U @ + REPORT-BYTES REPORT-U @ - SPAN:MAKE read {: got:n :}
      got 0 <= if false exit then
      REPORT-U @ got + REPORT-U !
   repeat
   true ;

\ End of file: nothing the subject started holds the write end. A failed read
\ or poll answers false.
: GONE? ( -- bool )
   FIFO-DONE @ if true exit then
   FIFO-RD @ >FD TIME:FOREVER MS>N TEST-FIFO:EOF-WITHIN {: eof:n :}
   eof 0 <= if false exit then
   true FIFO-DONE !
   true ;

\ One read of the report FIFO finds no writer: the sleeper is held, so only
\ the capture's kill ends it, and the capture returns once what it killed has
\ ended. The release ends a sleeper that was left, for LEFT-ENDED to wait out.
: SLEEPER-ENDED ( -- )
   FIFO-RD @ >FD 0 TEST-FIFO:EOF-WITHIN {: eof:n :}
   eof 1 T=
   eof 1 = FIFO-DONE !
   HOLD-RELEASE ;

\ ---- the capture ------------------------------------------------------------

: SUBJECT-ARGS ( -- )
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/check-signal-subject.f" PROC-ARGV+
   s" CHECK_SIGNAL_FIFO" FIFO$ PROC-ENV+
   s" CHECK_SIGNAL_HOLD" HOLD$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING ;

\ No case expects the capture to return its result.
: DROP-RESULT ( result<pcap:captured,pcap:failed> -- )
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE 2drop ENDOF
     err OF PCAP-FAILED:UNMAKE drop 2drop ENDOF
   ;MATCH ;

\ The subject reports its sleeper before it writes the line SHORT-CAP overflows.
: OVERFLOW-CAPTURE ( -- )
   SUBJECT-ARGS
   ENGINE-CANDIDATE:PATH$ OUT-BUF SHORT-CAP >LEN ERR-BUF CAP >LEN
   TIME:FOREVER RUN-ARGV-ENV-CAPTURE DROP-RESULT ;

\ The script opens the FIFO read and write as fd 3, which the holder keeps, so
\ the FIFO's end of file says the holder is gone.
: HOLDER-ARGS ( str -- ) {: script:str :}
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   script PROC-ARGV+
   s" CAPTURE_TREE_FIFO" FIFO$ PROC-ENV+
   s" CAPTURE_TREE_IN" IN$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING ;

: LINE$ ( -- str )
   s\" before-exit\n" ;

: WRITE-LINE ( fd -- ) {: w:fd :}
   s\" end\n" {: line:str :}
   w FD>N line write {: put:n :}
   w FD>N close
   put line STR:LEN <> if E-FS-IO throw then ;

DYNAMIC-BUFFER HELD-OUT u8
DYNAMIC-BUFFER HELD-ERR u8

: HELD-OUT-ROOM ( n -- ^u8 )
   HELD-OUT-RESERVE 0 HELD-OUT ;

: HELD-ERR-ROOM ( n -- ^u8 )
   HELD-ERR-RESERVE 0 HELD-ERR ;

\ ---- the cases ---------------------------------------------------------------

: ASSERT-KILLED ( -- )
   s" the capture reaped its child after a SIGKILL" T-LABEL
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:RC @ 128 PROCESS:SIGKILL + T= ;

: OVERFLOW-BODY ( -- )
   OPEN-FIFO
   OPEN-HOLD
   s" a line past the stdout capture throws E-PROC-STDOUT-CAPACITY" T-LABEL
   [: OVERFLOW-CAPTURE ;] E-PROC-STDOUT-CAPACITY TTHROWSQ
   REPORT-READ? REPORTED !
   s" the subject started its sleeper and reported" T-LABEL
   REPORTED @ TTRUE
   ASSERT-KILLED
   s" nothing the subject started is left" T-LABEL
   SLEEPER-ENDED ;

\ The program whose capture is stopped, its subject as SUBJECT-ARGS stages it.
\ The watch opens while it waits for that subject: macOS cannot register a
\ process that has exited.
: STOP-START ( bool -- ) {: closed:bool :}
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/capture-stop-child.f" PROC-ARGV+
   s" CHECK_SIGNAL_FIFO" FIFO$ PROC-ENV+
   s" CHECK_SIGNAL_HOLD" HOLD$ PROC-ENV+
   closed if s" CHECK_SIGNAL_CLOSED" s" 1" PROC-ENV+ then
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-ENV-IO
   PID>N STOP-PID !
   STOP-PID @ proc-watch-open {: w:n :}
   w 0 < if E-PROC-OUTPUT throw then
   w STOP-WATCH ! ;

\ The subject's report; false when the capturing program ends without one.
: REPORT-AWAITED? ( -- bool )
   FIFO-RD @ >FD STOP-WATCH @ >FD TEST-FIFO:REPORT-OR-END
   0 >IDX PROCESS:PFD-REVENTS 0= if false exit then
   REPORT-READ? ;

\ SIGTERM reaches a capture that polls its child's output or, with closed, one
\ that read end of file on both pipes and waits for the child's exit. One deaf to
\ it waits on the held sleeper and never ends.
: STOP-BODY ( bool -- ) {: closed:bool :}
   OPEN-FIFO
   OPEN-HOLD
   closed STOP-START
   s" a stop: the subject started its sleeper and reported" T-LABEL
   REPORT-AWAITED? TTRUE
   STOP-PID @ >PID SIGNAL:SIGTERM PROCESS:KILL-RAW drop
   STOP-PID @ >PID PROCESS:WAIT PROCESS:STATUS>ENDING {: oc :}
   s" a stop: the capturing program died of the signal" T-LABEL
   s" test/capture-stop-child.f" s" " s" " oc SIGNAL:SIGTERM
   T-ENDING-SIGNALED=
   s" a stop: nothing the subject started is left" T-LABEL
   SLEEPER-ENDED ;

\ The child writes its line and exits; the holder only reads the FIFO.
: IDLE-BODY ( -- )
   OPEN-FIFO
   s\" exec 3<>\"$CAPTURE_TREE_FIFO\"; read x <&3 & echo before-exit"
   HOLDER-ARGS
   s" /bin/sh" OUT-BUF CAP >LEN ERR-BUF CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   s" an idle holder: the child's line, whole" T-LABEL
   outu LEN>N LINE$ STR:LEN T=
   OUT-BUF LINE$ STR:LEN >str LINE$ T$=
   erru LEN>N 0 T=
   s" an idle holder: the child's status, the child reaped" T-LABEL
   oc PROCESS:ENDING>RC RC>N 0 T=
   PROCESS:PID @ PROCESS:NO-PID T=
   s" an idle holder: the capture ended it" T-LABEL
   GONE? TTRUE ;

\ The holder writes stdout for as long as it lives.
: WRITING-BODY ( -- )
   OPEN-FIFO
   s\" exec 3<>\"$CAPTURE_TREE_FIFO\"; echo before-exit; /usr/bin/yes &"
   HOLDER-ARGS
   s" /bin/sh" s" " [: HELD-OUT-ROOM ;] [: HELD-ERR-ROOM ;] TIME:FOREVER
   RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   s" a writing holder: the child's line, first" T-LABEL
   outu LEN>N LINE$ STR:LEN >= TTRUE
   0 HELD-OUT LINE$ STR:LEN >str LINE$ T$=
   erru LEN>N 0 T=
   s" a writing holder: the child's status, the child reaped" T-LABEL
   oc PROCESS:ENDING>RC RC>N 0 T=
   PROCESS:PID @ PROCESS:NO-PID T=
   s" a writing holder: the capture ended it" T-LABEL
   GONE? TTRUE ;

\ The script gives up both pipes before it starts the reader, which keeps the
\ FIFO and reads a second one, IN: a line written into IN after the capture
\ returns is taken only by a reader the capture left running.
: DETACHED-BODY ( -- )
   OPEN-FIFO
   OPEN-IN
   s\" exec 3<>\"$CAPTURE_TREE_FIFO\" 4<>\"$CAPTURE_TREE_IN\"; echo before-exit; exec >/dev/null 2>&1; read x <&4 &"
   HOLDER-ARGS
   s" /bin/sh" OUT-BUF CAP >LEN ERR-BUF CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   s" a detached reader: the child's line and status" T-LABEL
   outu LEN>N LINE$ STR:LEN T=
   OUT-BUF LINE$ STR:LEN >str LINE$ T$=
   oc PROCESS:ENDING>RC RC>N 0 T=
   IN$ FD:TRY-FIFO-WRITER MATCH option
      none OF E-FS-OPEN throw ENDOF
      some OF WRITE-LINE ENDOF
   ;MATCH
   s" a detached reader: a line ends it" T-LABEL
   GONE? TTRUE
   s" a detached reader: the capture left it running to take the line" T-LABEL
   IN-RD @ OS-FILE:QUEUED 0 T= ;

\ hb spawns the writer, which leads a group of its own, and exits.
: OUTSIDE-BODY ( -- )
   OPEN-FIFO
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/capture-tree-subject.f" PROC-ARGV+
   s" CAPTURE_TREE_FIFO" FIFO$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ s" " [: HELD-OUT-ROOM ;] [: HELD-ERR-ROOM ;]
   TIME:FOREVER
   RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   s" an outside writer: the child's line, first" T-LABEL
   outu LEN>N LINE$ STR:LEN >= TTRUE
   0 HELD-OUT LINE$ STR:LEN >str LINE$ T$=
   erru LEN>N 0 T=
   s" an outside writer: the child's status, the child reaped" T-LABEL
   oc PROCESS:ENDING>RC RC>N 0 T=
   PROCESS:PID @ PROCESS:NO-PID T=
   s" an outside writer: it is gone" T-LABEL
   GONE? TTRUE ;

\ A writer holds the FIFO past many of EOF-WITHIN's slices: a window of -1
\ waits for its end of file without end, a slice at a time.
: SLICED-BODY ( -- )
   OPEN-FIFO
   FIFO$ FD:TRY-FIFO-WRITER MATCH option
      none OF E-FS-OPEN throw ENDOF
      some OF ENDOF
   ;MATCH {: w:fd :}
   mono-ns {: started:n :}
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   s" sleep 0.1" PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   s" /bin/sh" -1 >FD -1 >FD -1 >FD w TEST-FIFO:SPAWN {: pid:pid :}
   w FD>N close
   s" a window of -1 waits for the writer's end of file" T-LABEL
   FIFO-RD @ >FD -1 TEST-FIFO:EOF-WITHIN 1 T=
   s" ... which came only once the writer ended" T-LABEL
   mono-ns started - 100 TIME:NS-PER-MS * >= TTRUE
   pid PROCESS:WAIT drop
   true FIFO-DONE ! ;

: HELD-RELEASE ( -- )
   HELD-OUT-RELEASE HELD-ERR-RELEASE ;

\ What a failed case left ends on its own.
: LEFT-ENDED ( -- )
   FIFO-DONE @ 0= if
      s" the processes the capture left ended on their own" T-LABEL
      GONE? TTRUE
   then ;

: CLOSE-ENDS ( -- )
   [: FIFO-RD PROCESS:CLOSE-CELL  STOP-WATCH PROCESS:CLOSE-CELL ;]
   [: IN-RD PROCESS:CLOSE-CELL ;] finally ;

\ Whatever the body asserted or threw. Every step is a no-op for a case that
\ passed.
: CASE-END ( -- )
   [: HOLD-RELEASE LEFT-ENDED ;] [: CLOSE-ENDS ;] finally ;

public

: MAIN ( -- )
   T-RESET
   s" capture-tree" GT-START
   s" capture-tree: an overflow" type cr
   [: OVERFLOW-BODY ;] [: CASE-END ;] finally
   s" capture-tree: a stop heard in the output poll" type cr
   [: false STOP-BODY ;] [: CASE-END ;] finally
   s" capture-tree: a stop heard in the wait for the exit" type cr
   [: true STOP-BODY ;] [: CASE-END ;] finally
   s" capture-tree: an idle holder of the child's pipes" type cr
   [: IDLE-BODY ;] [: CASE-END ;] finally
   s" capture-tree: a writing holder of the child's pipes" type cr
   [: WRITING-BODY ;] [: [: CASE-END ;] [: HELD-RELEASE ;] finally ;] finally
   s" capture-tree: a reader that holds no pipe" type cr
   [: DETACHED-BODY ;] [: CASE-END ;] finally
   s" capture-tree: a writer outside the child's tree" type cr
   [: OUTSIDE-BODY ;] [: [: CASE-END ;] [: HELD-RELEASE ;] finally ;] finally
   s" capture-tree: a window of -1 on the report FIFO" type cr
   [: SLICED-BODY ;] [: CASE-END ;] finally
   GT-CLEANUP ;

;package

CAPTURE-TREE-TEST:MAIN
T-REPORT
s" capture-tree-test: ok" type cr
