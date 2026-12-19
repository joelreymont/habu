\ serial-test.f - package SERIAL over pseudoterminal pairs, in one process: the
\ test holds each pair's master as the peer, and SERIAL:OPEN8N1 opens the slave.
\ Where both sides must run at once the port's side is a task.
\ Run: bin/hb --load src/lib/serial-test.f

\ Off on Windows: its peer is a pseudoterminal, which only POSIX has.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/string.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/aio.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/pty.f
require src/lib/serial.f
require src/lib/time.f

package SERIAL-TEST
private

CAST: BLEN>N ( NUM:byte-len -- n )

115200 constant SPEED
123457 constant ODD-SPEED          \ no Bnnn constant names it
30 constant IDLE-MS                \ the window an idle port waits out

1 constant K-MOVED                 \ the four io-result variants, as numbers
2 constant K-TIMEOUT
3 constant K-CLOSED
4 constant K-FAILED

2 constant ENOENT#
5 constant EIO#                    \ the errno a hung-up terminal answers a write with
9 constant EBADF#                  \ ... and the one a closed handle answers with
25 constant ENOTTY#
: ENAMETOOLONG# ( -- n ) HB-TARGET-LINUX? if 36 else 63 then ;

create SLAVE PTY:SLAVE-PATH-CAP allot
create SPARE PTY:SLAVE-PATH-CAP allot
TYPED-VARIABLE BUF ^VEC:vector<u8>   \ what the cases read into, one task at a time
TYPED-VARIABLE OCTETS ^VEC:vector<u8>   \ every byte value once, in order

variable MASTER
variable HANDLE                    \ the open slave, as a number
variable PARK-KIND                 \ what the parked task's READ answered
variable PARK-COUNT

TASK:MIN-STACK TASK:TASK READER

: PORT ( -- SERIAL:handle )
   HANDLE @ SERIAL:>HANDLE ;

: PEER ( -- PTY:master )
   MASTER @ PTY:>MASTER ;

: FRESH ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ BUF emptied for a read that starts over.
: EMPTY ( -- ^VEC:vector<u8> )
   BUF @ dup 0 VEC:RESIZE ;

\ The io-result as a kind and its payload: the bytes moved, the errno, or zero.
: CLASSIFY ( SERIAL:io-result -- n n )
   MATCH SERIAL:io-result
      transferred OF BLEN>N K-MOVED swap ENDOF
      timeout OF K-TIMEOUT 0 ENDOF
      closed OF K-CLOSED 0 ENDOF
      failed OF SERIAL:ERRNO>N K-FAILED swap ENDOF
   ;MATCH ;

: WANT ( SERIAL:io-result n n -- ) {: kind:n payload:n :}
   CLASSIFY {: got-kind:n got-payload:n :}
   got-kind kind T=
   got-payload payload T= ;

: OPENED ( SERIAL:open-result -- n )
   MATCH SERIAL:open-result
      opened OF SERIAL:HANDLE>N ENDOF
      failed OF SERIAL:ERRNO>N negate ENDOF
      unsupported OF -1 ENDOF
   ;MATCH ;

\ The errno, or 0 for ok.
: CLOSE-PORT ( SERIAL:handle -- n )
   SERIAL:CLOSE MATCH SERIAL:status
      ok OF 0 ENDOF
      failed OF SERIAL:ERRNO>N ENDOF
   ;MATCH ;

\ A new pair whose slave is the open PORT.
: SPARE-PORT ( -- PTY:master )
   SPARE PTY:SLAVE-PATH-CAP PTY:OPEN {: len:n :}
   SPARE len >str SPEED SERIAL:BAUD SERIAL:OPEN8N1 OPENED {: fd:n :}
   fd 0 >= TTRUE
   fd HANDLE ! ;

: ELAPSED-NS ( n -- n ) {: started:n :}
   mono-ns started - ;

\ One chunk at a time until the vector holds n bytes in all, so a split answer
\ from the terminal is not read as a short transfer.
: PEER-EXACT ( PTY:master ^VEC:vector<u8> n -- )
   {: peer:PTY:master v:^ size:n :}
   begin v VEC:COUNT size < while
      peer v size v VEC:COUNT - TIME:FOREVER PTY:READ
      0 <= if E-PROC-OUTPUT throw then
   repeat ;

: PORT-EXACT ( SERIAL:handle ^VEC:vector<u8> n -- )
   {: port:SERIAL:handle v:^ size:n :}
   begin v VEC:COUNT size < while
      port v size v VEC:COUNT - SERIAL:BYTES TIME:FOREVER SERIAL:READ
      CLASSIFY drop K-MOVED <> if E-PROC-OUTPUT throw then
   repeat ;

: JOIN-READER ( -- )
   [: READER TASK:DONE? ;] TEST-WAIT:POLL ;

\ AWAIT-PARKED returns once the reader is blocked in its wait, given
\ PARK-BASE as read before the reader started.
HB-TARGET-LINUX? [if]
: PARK-BASE ( -- n )
   TEST-WAIT:WAIT-BLOCKED ;

: AWAIT-PARKED ( n -- )
   1+ READER TEST-WAIT:FOR-WAIT-BLOCKED ;
[then]
HB-TARGET-LINUX? 0= [if]
50 constant PARK-MS

\ No reader of the call a thread is blocked in: a sleep stands in for it.
: PARK-BASE ( -- n )
   0 ;

: AWAIT-PARKED ( n -- )
   drop PARK-MS >MS TASK:SLEEP ;
[then]

: OPERAND-CASE ( -- )
   s" a speed outside 1 to $FFFFFFFF is rejected" T-LABEL
   [: 0 SERIAL:BAUD drop ;] SERIAL:E-OPERAND TTHROWSQ
   [: -1 SERIAL:BAUD drop ;] SERIAL:E-OPERAND TTHROWSQ
   [: $100000000 SERIAL:BAUD drop ;] SERIAL:E-OPERAND TTHROWSQ

   s" a negative length is rejected" T-LABEL
   [: -1 SERIAL:BYTES drop ;] SERIAL:E-OPERAND TTHROWSQ ;

: OPEN-FAILS ( str n -- ) {: path:str errno:n :}
   path SPEED SERIAL:BAUD SERIAL:OPEN8N1 OPENED errno negate T= ;

\ The lowest free descriptor number, which a descriptor left open moves.
: NEXT-FD ( -- n )
   s" /dev/null" FS:>PATHZ FS:O-RDONLY 0 open dup close ;

: NO-PORT-CASE ( -- )
   s" a path that names nothing answers ENOENT, the empty path too" T-LABEL
   s" /no/such/habu-serial-port" ENOENT# OPEN-FAILS
   s" " ENOENT# OPEN-FAILS

   s" a path too long for the OS answers its ENAMETOOLONG" T-LABEL
   $41 EMPTY 4096 VEC:EXTEND SPAN:FILL
   BUF @ VEC:BYTES ENAMETOOLONG# OPEN-FAILS

   s" a device that is no terminal answers ENOTTY and is closed again" T-LABEL
   NEXT-FD {: free:n :}
   s" /dev/null" ENOTTY# OPEN-FAILS
   NEXT-FD free T= ;

: NUL-OPEN ( -- )
   S\" /dev/tty\x00x" SPEED SERIAL:BAUD SERIAL:OPEN8N1 OPENED drop ;

: OPEN-CASE ( -- )
   SLAVE PTY:SLAVE-PATH-CAP PTY:OPEN {: m:PTY:master len:n :}
   m PTY:MASTER>N MASTER !

   s" the slave path of a pty pair opens at 115200 8N1" T-LABEL
   SLAVE len >str SPEED SERIAL:BAUD SERIAL:OPEN8N1 OPENED {: fd:n :}
   fd 0 >= TTRUE
   fd HANDLE !

   s" a device path holding a 0 byte is rejected before the OS sees it" T-LABEL
   [: NUL-OPEN ;] E-FFI-NUL TTHROWSQ ;

1 constant F-GETFD

: FLAGS-CASE ( -- )
   s" the port is nonblocking and closes on exec" T-LABEL
   HANDLE @ FD:F-GETFL 0 fcntl FD:O-NONBLOCK and FD:O-NONBLOCK T=
   HANDLE @ F-GETFD 0 fcntl FD:FD-CLOEXEC and FD:FD-CLOEXEC T= ;

\ Linux's struct termios2, asm-generic/termbits.h: four 32-bit flag words, the
\ line discipline's byte, 19 control characters and two 32-bit speeds.
$802C542A constant TCGETS2
44 constant TERMIOS2-BYTES
TERMIOS2-BYTES BUFFER: TERMIOS2

: TERM-U32 ( n -- n ) TERMIOS2 + LE:U32@ ;
: TERM-U8 ( n -- n ) TERMIOS2 + c@ ;

\ The slave's settings: a pair's master answers for its slave.
: TERMIOS2-LOAD ( PTY:master -- )
   PTY:MASTER>N TCGETS2 TERMIOS2 ioctl 0 T= ;

: SPEEDS-WANT ( n -- ) {: speed:n :}
   36 TERM-U32 speed T=
   40 TERM-U32 speed T= ;

: SETTINGS-CASE ( -- )
   HB-TARGET-LINUX? 0= if exit then
   PEER TERMIOS2-LOAD

   s" the kernel holds the port's speed both ways" T-LABEL
   SPEED SPEEDS-WANT

   s" ... no input, output or local processing, and N_TTY" T-LABEL
   0 TERM-U32 0 T=
   4 TERM-U32 0 T=
   12 TERM-U32 0 T=
   16 TERM-U8 0 T=

   s" ... CS8, CREAD and CLOCAL alone beside the speed bits and HUPCL" T-LABEL
   8 TERM-U32 $100F140F invert and $8B0 T=

   s" ... and VTIME 0, VMIN 1" T-LABEL
   22 TERM-U8 0 T=
   23 TERM-U8 1 T= ;

: READ-CASE ( -- )
   PEER s" habu!" PTY:WRITE

   s" five bytes written at the master are read at the port" T-LABEL
   PORT EMPTY 5 SERIAL:BYTES TIME:FOREVER SERIAL:READ K-MOVED 5 WANT

   s" ... and they are the bytes the master wrote" T-LABEL
   BUF @ VEC:BYTES s" habu!" STR:= TTRUE ;

\ A read appends: what the vector held stays, through a timeout and a read.
: APPEND-CASE ( -- )
   s" ab" EMPTY VEC:APPEND

   s" a read that times out leaves the bytes a vector holds" T-LABEL
   PORT BUF @ 1 SERIAL:BYTES 0 >MS SERIAL:READ K-TIMEOUT 0 WANT
   BUF @ VEC:BYTES s" ab" STR:= TTRUE

   PEER s" cd" PTY:WRITE
   s" ... and a read appends after them" T-LABEL
   PORT BUF @ 2 SERIAL:BYTES TIME:FOREVER SERIAL:READ K-MOVED 2 WANT
   BUF @ VEC:BYTES s" abcd" STR:= TTRUE ;

: BINARY-CASE ( -- )
   PEER OCTETS @ VEC:BYTES PTY:WRITE

   s" a read takes no more bytes than it asks for" T-LABEL
   PORT EMPTY 7 SERIAL:BYTES TIME:FOREVER SERIAL:READ
   CLASSIFY 7 <= TTRUE K-MOVED T=

   s" ... and the reads after it the rest, every byte value unchanged" T-LABEL
   PORT BUF @ 256 PORT-EXACT
   BUF @ VEC:BYTES OCTETS @ VEC:BYTES STR:= TTRUE

   s" every byte value written at the port reaches the master unchanged" T-LABEL
   PORT OCTETS @ VEC:BYTES TIME:FOREVER SERIAL:WRITE K-MOVED 256 WANT
   PEER EMPTY 256 PEER-EXACT
   BUF @ VEC:BYTES OCTETS @ VEC:BYTES STR:= TTRUE ;

\ On the idle port a read that waited would answer a timeout, and an empty
\ write that reached the OS would answer closed.
: NOTHING-CASE ( -- )
   s" a zero-byte read or write moves nothing at once" T-LABEL
   PORT EMPTY 0 SERIAL:BYTES -1 >MS SERIAL:READ K-MOVED 0 WANT
   PORT s" " -1 >MS SERIAL:WRITE K-MOVED 0 WANT ;

: IDLE-CASE ( -- )
   mono-ns {: started:n :}
   PORT EMPTY 1 SERIAL:BYTES IDLE-MS >MS SERIAL:READ {: answer :}
   started ELAPSED-NS {: elapsed:n :}

   s" a read of an idle port answers a timeout" T-LABEL
   answer K-TIMEOUT 0 WANT

   s" ... after waiting out the window it was given" T-LABEL
   elapsed IDLE-MS TIME:NS-PER-MS * >= TTRUE ;

\ Blocks until the port is readable. Any other outcome leaves its bytes
\ missing, which the zero-window read after it reports.
: AWAIT-INPUT ( -- )
   HANDLE @ >FD AIO:READABLE TIME:FOREVER AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;

\ A zero timeout links a zero-length timeout behind the poll. The kernel serves
\ the poll inline before that timer is armed, so a port that already has bytes
\ answers with them and only an idle one answers the timeout.

: ZERO-CASE ( -- )
   s" a zero-millisecond read of an idle port answers a timeout" T-LABEL
   PORT EMPTY 1 SERIAL:BYTES 0 >MS SERIAL:READ K-TIMEOUT 0 WANT

   PEER s" abc" PTY:WRITE
   AWAIT-INPUT

   s" ... and one whose bytes are already there answers with them" T-LABEL
   PORT EMPTY 3 SERIAL:BYTES 0 >MS SERIAL:READ K-MOVED 3 WANT ;

: PASSED-CASE ( -- )
   s" a read of an idle port at a negative window answers a timeout" T-LABEL
   PORT EMPTY 1 SERIAL:BYTES -1 >MS SERIAL:READ K-TIMEOUT 0 WANT

   PEER s" z" PTY:WRITE
   AWAIT-INPUT

   s" ... and one whose byte is already there answers with it" T-LABEL
   PORT EMPTY 1 SERIAL:BYTES -1 >MS SERIAL:READ K-MOVED 1 WANT
   BUF @ VEC:BYTES s" z" STR:= TTRUE ;

: WRITE-CASE ( -- )
   s" six bytes written at the port are accepted whole" T-LABEL
   PORT s" forth!" TIME:FOREVER SERIAL:WRITE K-MOVED 6 WANT

   s" ... and the master reads exactly those six" T-LABEL
   PEER EMPTY 6 PEER-EXACT
   BUF @ VEC:BYTES s" forth!" STR:= TTRUE ;

\ A task asserts nothing: the reader records what its READ answered.

: PARK-WORK ( -- )
   PORT EMPTY 4 SERIAL:BYTES TIME:FOREVER SERIAL:READ
   CLASSIFY PARK-COUNT ! PARK-KIND ! ;

: PARK-READER ( -- )
   0 PARK-KIND ! 0 PARK-COUNT !
   PARK-BASE {: blocked:n :}
   ['] PARK-WORK READER TASK:ACTIVATE
   blocked AWAIT-PARKED ;

: PARKED-CASE ( -- )
   PARK-READER
   PEER s" tick" PTY:WRITE
   JOIN-READER

   s" a read parked in a task answers the bytes the main task wrote at the master" T-LABEL
   PARK-KIND @ K-MOVED T=
   PARK-COUNT @ 4 T= ;

: AFTER-CLOSE-CASE ( -- )
   s" CLOSE of the open port succeeds" T-LABEL
   PORT CLOSE-PORT 0 T=

   s" ... and a read, a write and a CLOSE of the closed handle fail with EBADF" T-LABEL
   PORT EMPTY 1 SERIAL:BYTES 0 >MS SERIAL:READ K-FAILED EBADF# WANT
   PORT s" x" 0 >MS SERIAL:WRITE K-FAILED EBADF# WANT
   PORT CLOSE-PORT EBADF# T=

   PEER PTY:CLOSE ;

\ The hang-up reaches the wait as POLLHUP and the read after it is rejected with
\ EAGAIN: the answered bits are what makes that a hang-up rather than a retry.

: HANGUP-CASE ( -- )
   SPARE-PORT PTY:CLOSE

   s" a read of a port whose master closed answers closed" T-LABEL
   PORT EMPTY 1 SERIAL:BYTES TIME:FOREVER SERIAL:READ K-CLOSED 0 WANT

   s" ... and the write after it fails with EIO" T-LABEL
   PORT s" x" 0 >MS SERIAL:WRITE K-FAILED EIO# WANT

   PORT CLOSE-PORT 0 T= ;

: PARKED-HANGUP-CASE ( -- )
   SPARE-PORT {: peer:PTY:master :}
   PARK-READER
   peer PTY:CLOSE
   JOIN-READER

   s" a read parked when the master closes answers closed" T-LABEL
   PARK-KIND @ K-CLOSED T=

   PORT CLOSE-PORT 0 T= ;

$100000 constant FLOOD-BYTES       \ more than a terminal's queues hold

\ One write of the flood: the bytes it moved and whether it timed out.
: FLOOD ( -- n bool )
   PORT BUF @ VEC:BYTES IDLE-MS >MS SERIAL:WRITE CLASSIFY {: kind:n moved:n :}
   kind K-MOVED <> kind K-TIMEOUT <> and if E-PROC-OUTPUT throw then
   moved kind K-TIMEOUT = ;

\ The master reads nothing here, so its queue fills.
: FULL-CASE ( -- )
   SPARE-PORT {: peer:PTY:master :}
   BUF @ FLOOD-BYTES VEC:RESIZE

   s" a write larger than the terminal's queue is accepted in part" T-LABEL
   PORT BUF @ VEC:BYTES 0 >MS SERIAL:WRITE CLASSIFY {: kind:n moved:n :}
   kind K-MOVED T=
   moved 0 > moved FLOOD-BYTES < and TTRUE

   s" ... and the writes after it time out once the queue is full" T-LABEL
   0 begin FLOOD >r + r> until
   FLOOD-BYTES < TTRUE

   PORT CLOSE-PORT 0 T=
   peer PTY:CLOSE ;

\ One of two ports driven at once, each by its own task.
STRUCTURE link DERIVE addr
   FIELD path str
   FIELD speed n
   FIELD peer PTY:master
   FIELD ask str
   FIELD answer str
   FIELD reopens n
   FIELD failures n                \ the reopens that did not open and close
   FIELD sent n                    \ the asks the task has written
;STRUCTURE

TYPED-VARIABLE LINK-A link
TYPED-VARIABLE LINK-B link
TASK:MIN-STACK TASK:TASK DRIVER-A
TASK:MIN-STACK TASK:TASK DRIVER-B

\ The fewest each task makes: two opens meet inside SERIAL:OPEN8N1 only by
\ chance, and 2000 can miss settings the tasks share.
10000 constant REOPENS
16 constant ROUNDS

: LINK-OPENED ( ^link -- n ) {: l:^ :}
   l LINK-PATH @ l LINK-SPEED @ SERIAL:BAUD SERIAL:OPEN8N1 OPENED ;

: REOPENS? ( ^link -- bool )
   LINK-REOPENS atomic@ REOPENS >= ;

: REOPEN ( ^link -- ) {: l:^ :}
   l LINK-OPENED {: fd:n :}
   fd 0 < if 1 else fd SERIAL:>HANDLE CLOSE-PORT then
   0 <> if 1 l LINK-FAILURES +! then
   1 l LINK-REOPENS atomic-add drop ;

\ Each task goes on until both have made their reopens, so one runs against the
\ other however late either starts.
: REOPEN-BOTH ( ^link -- ) {: l:^ :}
   begin LINK-A REOPENS? LINK-B REOPENS? and 0= while l REOPEN repeat ;

: DRIVE-OPEN ( ^link -- SERIAL:handle )
   LINK-OPENED dup 0 < if E-PROC-OUTPUT throw then
   SERIAL:>HANDLE ;

: DRIVE-ASK ( ^link SERIAL:handle -- ) {: l:^ port:SERIAL:handle :}
   port l LINK-ASK @ TIME:FOREVER SERIAL:WRITE CLASSIFY drop
   K-MOVED <> if E-PROC-OUTPUT throw then
   1 l LINK-SENT atomic-add drop ;

: DRIVE-ANSWER ( ^link SERIAL:handle ^VEC:vector<u8> -- )
   {: l:^ port:SERIAL:handle v:^ :}
   v 0 VEC:RESIZE
   port v l LINK-ANSWER @ STR:LEN PORT-EXACT
   v VEC:BYTES l LINK-ANSWER @ STR:= 0= if E-PROC-OUTPUT throw then ;

: DRIVE ( ^link -- ) {: l:^ :}
   l REOPEN-BOTH
   l DRIVE-OPEN {: port:SERIAL:handle :}
   FRESH {: v:^ :}
   ROUNDS 0 do l port DRIVE-ASK l port v DRIVE-ANSWER loop
   v VEC:DELETE
   port CLOSE-PORT TASK:RETURN ;

: LINK! ( ^u8 n str str ^link -- )
   {: path speed:n ask:str answer:str l:^ :}
   path PTY:SLAVE-PATH-CAP PTY:OPEN {: m:PTY:master len:n :}
   path len >str l LINK-PATH !
   speed l LINK-SPEED !
   m l LINK-PEER !
   ask l LINK-ASK !
   answer l LINK-ANSWER !
   0 l LINK-REOPENS !
   0 l LINK-FAILURES !
   0 l LINK-SENT ! ;

\ Takes round n's ask at the master, once the link's driver has written it.
: ASKED ( n ^link ^n -- ) {: round:n l:^ driver:^ :}
   l LINK-SENT round 1+ driver TEST-WAIT:FOR-CELL
   l LINK-PEER @ EMPTY 1 PEER-EXACT
   BUF @ VEC:BYTES l LINK-ASK @ STR:= TTRUE
   HB-TARGET-LINUX? if
      l LINK-PEER @ TERMIOS2-LOAD  l LINK-SPEED @ SPEEDS-WANT
   then ;

: ANSWER ( ^link -- ) {: l:^ :}
   l LINK-PEER @ l LINK-ANSWER @ PTY:WRITE ;

: DRIVEN ( ^link ^n -- ) {: l:^ driver:^ :}
   driver TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH
   l LINK-FAILURES @ 0 T=
   l LINK-PEER @ PTY:CLOSE ;

\ Both drivers wait for an answer before either is sent one.
: TWO-PORTS-CASE ( -- )
   SLAVE SPEED s" a" s" AAA" LINK-A LINK!
   SPARE ODD-SPEED s" b" s" BBBBBBBBBBB" LINK-B LINK!
   LINK-A ['] DRIVE DRIVER-A TASK:ACTIVATE-WITH
   LINK-B ['] DRIVE DRIVER-B TASK:ACTIVATE-WITH

   s" two tasks' ports each keep their own speed and bytes" T-LABEL
   ROUNDS 0 do
      i LINK-A DRIVER-A ASKED
      i LINK-B DRIVER-B ASKED
      LINK-B ANSWER
      LINK-A ANSWER
   loop
   LINK-A DRIVER-A DRIVEN
   LINK-B DRIVER-B DRIVEN ;

public

: RUN ( -- )
   T-RESET
   FRESH BUF !
   FRESH OCTETS !
   256 0 do i >U8 OCTETS @ VEC:PUSH c! loop
   OPERAND-CASE
   NO-PORT-CASE
   OPEN-CASE
   FLAGS-CASE
   SETTINGS-CASE
   READ-CASE
   APPEND-CASE
   BINARY-CASE
   NOTHING-CASE
   IDLE-CASE
   ZERO-CASE
   PASSED-CASE
   WRITE-CASE
   PARKED-CASE
   AFTER-CLOSE-CASE
   HANGUP-CASE
   PARKED-HANGUP-CASE
   FULL-CASE
   TWO-PORTS-CASE
   OCTETS @ VEC:DELETE
   BUF @ VEC:DELETE
   T-REPORT
   s" serial-test: ok" type cr ;

;package

SERIAL-TEST:RUN
[then]
