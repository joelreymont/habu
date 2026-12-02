\ aio/windows.f - AIO's host layer on Windows, loaded by src/lib/aio.f before
\ its shared code. A task's queue is its wake event (TASK:QUEUE), which every
\ socket the task has armed also sets (WSAEventSelect). Q-WAIT polls the armed
\ sockets (WSAPoll, timeout 0); then it waits, for no time when a socket was
\ ready, on the wake and on the task's slots, each a pipe's pending zero-byte
\ overlapped read, which ends once the pipe has bytes or its writer is gone;
\ then, unless the wait timed out, it polls the sockets again. A socket or a
\ slot is one-shot: the Q-WAIT that takes its event frees it, and a re-arm
\ selects or reads again. Sockets and slots are the calling task's, and a
\ pending read ends with the thread that began it, so Q-ARM answers EAGAIN for
\ another task's queue (POLL-INTO) and the holder arms the record. A socket is
\ a handle GetFileType calls a pipe and GetNamedPipeInfo rejects. A disk file
\ is ready at once, as poll(2) answers a regular file; a console is too, as no
\ zero-byte read waits on one. Contract: src/lib/aio.f.
\ SLOT STATES. FREE (S-FD 0); PENDING, a read the kernel holds; ENDED, S-EARLY
\ set or the event signalled. FREE->PENDING or ENDED: SLOT-OPEN. PENDING->ENDED:
\ the pipe's bytes or hang-up, SLOT-CANCEL, or the close of the last handle.
\ ENDED->FREE: SLOT-FREE, from SLOT-TAKE, Q-ARM or Q-DISARM; Q-ARM keeps a
\ PENDING slot. Nothing frees a PENDING slot: the kernel writes its OVERLAPPED.
\ SOCKET STATES. FREE, no row; ARMED, a row and the socket selected on the
\ queue. FREE->ARMED: Q-ARM. ARMED->ARMED: Q-ARM, with the row's events and
\ id replaced. ARMED->FREE, the selection cleared and the row gone: ROW-TAKE
\ once a WSAPoll answers it ready, Q-DISARM, a failed select, Q-RELEASE.
\ ARMED->FREE, the row gone with no event, its socket closed and the selection
\ gone with it: ROW-TAKE once a WSAPoll answers it POLLNVAL, ROWS-POLL once a
\ WSAPoll fails WSAENOTSOCK.
\ STORAGE CLASS. TASK-LOCAL: the slots, their OVERLAPPEDs, the wait's handle
\ list and its events, TASK:+USERS rows; the socket rows, each a WSAPOLLFD
\ and an id, in a mapping that doubles when full and Q-RELEASE frees.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/error.f
require src/lib/le.f
require src/lib/log.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/memory.f
require src/lib/os-socket.f

package AIO
private

LIBRARY KERNEL32.dll
FUNCTION: ZERO-READ ReadFile ( n ^u8 n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: IO-RESULT GetOverlappedResult ( n ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: SET-EVENT SetEvent ( n -- i32 ) ;FUNCTION
FUNCTION: WAIT-ANY WaitForMultipleObjects ( n ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: WAIT-ONE WaitForSingleObject ( n n -- i32 ) ;FUNCTION
FUNCTION: FILE-TYPE GetFileType ( n -- i32 ) ;FUNCTION
FUNCTION: HANDLE-INFO GetHandleInformation ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: PIPE-INFO GetNamedPipeInfo ( n n n n n -- i32 ) ;FUNCTION

OS-FILE:ENOMEM constant ERR-NOMEM

\ Q-ARM's answer for a handle that is always ready: EPERM, which no other arm
\ answers.
OS-FILE:EPERM constant Q-READY-NOW

1 constant TYPE-DISK
2 constant TYPE-CHAR
3 constant TYPE-PIPE

258 constant WAIT-TIMEOUT
-1 constant WAIT-FAILED
$FFFFFFFF constant INFINITE
109 constant ERROR-BROKEN-PIPE
10038 constant WSAENOTSOCK
997 constant ERROR-IO-PENDING
995 constant ERROR-OPERATION-ABORTED

\ MAXIMUM_WAIT_OBJECTS less the wake event.
63 constant SLOT-MAX
\ The socket events one Q-WAIT takes; more stay armed for the next.
64 constant SOCKET-TAKE
SLOT-MAX 1 + SOCKET-TAKE + constant OUT-MAX
\ The rows a first mapping holds, in one page.
128 constant ROW-FIRST

SLOT-MAX TASK:+USERS S-FD n        \ the pipe's handle, 0 for a free slot
SLOT-MAX TASK:+USERS S-ID n
SLOT-MAX TASK:+USERS S-EARLY n     \ revents of a read that ended as it
                                   \ began, else 0
SLOT-MAX OS-FILE-ABI:OVL-BYTES * TASK:+USERS OVLS u8
SLOT-MAX 1 + TASK:+USERS WAIT-SET n
OUT-MAX TASK:+USERS OUT-ID n
OUT-MAX TASK:+USERS OUT-REV n
8 TASK:+USERS GOT u8
\ ROW-CAP WSAPOLLFDs, then ROW-CAP ids; the first ROW-LEN of each are rows.
TASK:+USER ROWS ^u8
TASK:+USER ROW-LEN n
TASK:+USER ROW-CAP n

: WIN-ERRNO ( -- n )
   FFI:ERRNO OS-FILE:WIN>ERRNO ;

\ Logs a failed call's code before the throw, so it is not lost behind a
\ named code.
: DIAG-ERRNO ( str -- ) {: label:str :}
   FFI:ERRNO {: code:n :}
   LOG:ERROR s" aio" LOG:LINE
   label LOG:TEXT+
   code LOG:INT+
   LOG:;LINE ;

\ ---- the socket rows -----------------------------------------------------------
: ROW-BYTES ( n -- NUM:alloc-byte-len )
   OS-SOCKET:POLLFD-BYTES 1 cells + * MEM:BYTES-ALLOC-LEN ;

\ Row n's WSAPOLLFD.
: ROW-FD ( n -- ^u8 )
   OS-SOCKET:POLLFD-BYTES * ROWS @ swap + ;

: ROW-ID ( n -- ^u8 ) {: k:n :}
   ROWS @ ROW-CAP @ OS-SOCKET:POLLFD-BYTES * + k cells + ;

: ROW-SOCKET ( n -- n )
   ROW-FD LE:U64@ ;

\ The socket's row, or -1.
: ROW-OF ( n -- n ) {: sock:n :}
   ROW-LEN @ 0 ?do
      i ROW-SOCKET sock = if i unloop exit then
   loop -1 ;

: ROWS-RELEASE ( -- )
   ROW-CAP @ 0= if exit then
   ROWS @ ROW-CAP @ ROW-BYTES MEM:RELEASE-BYTES
   NULL-PTR ROWS !  0 ROW-CAP !  0 ROW-LEN ! ;

\ Copies the rows into a mapping of n rows.
: ROWS-COPY ( ^u8 n -- ) {: base:^ cap:n :}
   ROW-LEN @ 0= if exit then
   0 ROW-FD base ROW-LEN @ OS-SOCKET:POLLFD-BYTES * BYTE-COPY
   0 ROW-ID base cap OS-SOCKET:POLLFD-BYTES * + ROW-LEN @ cells BYTE-COPY ;

: ROWS-GROW ( -- )
   ROW-CAP @ 2 * ROW-FIRST max {: cap:n :}
   cap ROW-BYTES MEM:ALLOC-BYTES drop {: base:^ :}
   ROW-LEN @ {: len:n :}
   base cap ROWS-COPY
   ROWS-RELEASE
   base ROWS !  cap ROW-CAP !  len ROW-LEN ! ;

\ 0 when a row can be added, else ENOMEM.
: ROW-ROOM ( -- n )
   ROW-LEN @ ROW-CAP @ < if 0 exit then
   [: ROWS-GROW ;] catch 0<> if ERR-NOMEM exit then
   0 ;

: ROW-ADD ( n -- n ) {: sock:n :}
   ROW-LEN @ {: k:n :}
   sock k ROW-FD LE:U64!
   0 k ROW-FD OS-SOCKET:REVENTS-OFF + LE:U16!
   k 1 + ROW-LEN !
   k ;

: ROW-SET ( n n n -- ) {: k:n events:n id:n :}
   events OS-SOCKET:>WSA-EVENTS
   k ROW-FD OS-SOCKET:EVENTS-OFF + LE:U16!
   id k ROW-ID LE:U64! ;

: ROW-MOVE ( n n -- ) {: from:n into:n :}
   from ROW-FD into ROW-FD OS-SOCKET:POLLFD-BYTES BYTE-COPY
   from ROW-ID LE:U64@ into ROW-ID LE:U64! ;

\ The last row moves into row n.
: ROW-REMOVE ( n -- ) {: k:n :}
   ROW-LEN @ 1 - {: last:n :}
   last ROW-LEN !
   k last = if exit then
   last k ROW-MOVE ;

: UNSELECT ( n -- )
   0 0 OS-SOCKET:SELECT-EVENTS drop ;

: ROW-DROP ( n -- ) {: k:n :}
   k ROW-SOCKET UNSELECT
   k ROW-REMOVE ;

\ Selects the socket on queue q for the events in n under event id n: 0, or
\ the errno with no row left for it.
: ROW-ARM ( n n n n -- n ) {: q:n sock:n events:n id:n :}
   sock ROW-OF {: k:n :}
   k 0 < if ROW-ROOM dup 0<> if exit then drop then
   sock q events OS-SOCKET:>NETWORK-EVENTS OS-SOCKET:SELECT-EVENTS 0<> if
      OS-SOCKET:ERRNO
      k 0 >= if k ROW-DROP then
      exit
   then
   k 0 < if sock ROW-ADD else k then events id ROW-SET
   0 ;

: SOCKET? ( n -- bool ) {: h:n :}
   h FILE-TYPE TYPE-PIPE <> if false exit then
   h 0 0 0 0 PIPE-INFO 0= ;

\ ---- the pipe slots -------------------------------------------------------------
: SLOT-OVL ( n -- ^u8 )
   OS-FILE-ABI:OVL-BYTES * OVLS ;

: SLOT-EVENT ( n -- n )
   SLOT-OVL OS-FILE:OVL-EVENT + LE:U64@ ;

: SLOT-HOLDING ( n -- n ) {: fd:n :}
   SLOT-MAX 0 ?do i S-FD @ fd = if i unloop exit then loop -1 ;

: SLOT-OF ( n -- n ) dup 0= if drop -1 exit then SLOT-HOLDING ;

: FREE-SLOT ( -- n ) 0 SLOT-HOLDING ;

: SLOT-FREE ( n -- ) {: k:n :}
   k SLOT-OVL OS-FILE:OVL-CLOSE
   0 k S-FD ! ;

\ A read that ended as it began: its revents, signalled for Q-WAIT to take.
: SETTLE ( n n -- ) {: k:n revents:n :}
   revents k S-EARLY !
   k SLOT-EVENT SET-EVENT drop ;

\ Begins the pipe's zero-byte read in a free slot: 0 or the errno.
: SLOT-OPEN ( n n -- n ) {: fd:n id:n :}
   FREE-SLOT {: k:n :}
   k 0 < if OS-FILE:ENOSPC exit then
   k SLOT-OVL OS-FILE:OVL-OPEN 0= if WIN-ERRNO exit then
   fd k S-FD !  id k S-ID !  0 k S-EARLY !
   fd 0 GOT 0 0 k SLOT-OVL ZERO-READ 0<> if k FD:POLLIN SETTLE 0 exit then
   FFI:ERRNO {: code:n :}
   code ERROR-IO-PENDING = if 0 exit then
   code ERROR-BROKEN-PIPE = if k FD:POLLHUP SETTLE 0 exit then
   k SLOT-FREE
   code OS-FILE:WIN>ERRNO ;

\ 0 when a slot can wait on the handle for the events in n, else Q-ARM's
\ answer.
: ARM-CHECK ( n n -- n ) {: fd:n events:n :}
   fd FILE-TYPE {: kind:n :}
   kind 0= FFI:ERRNO 0<> and if WIN-ERRNO exit then
   kind TYPE-DISK = kind TYPE-CHAR = or if Q-READY-NOW exit then
   kind TYPE-PIPE <> if OS-FILE:EINVAL exit then
   events FD:POLLIN and 0= if Q-READY-NOW exit then
   fd OS-FILE:OVERLAPPED? 0= if OS-FILE:EINVAL exit then
   0 ;

\ 0 when the process has the handle open, else the errno.
: FD-ERRNO ( n -- n )
   OS-FILE:HANDLE-OF 0 GOT HANDLE-INFO 0= if WIN-ERRNO exit then
   0 ;

\ After the handle's close no cancel reaches the read: it ends at the close of
\ the last handle, a child's included, or once the pipe has bytes or no writer.
: SLOT-CANCEL ( n -- ) {: k:n :}
   k S-EARLY @ 0<> if exit then
   k S-FD @ k SLOT-OVL OS-FILE:OVL-CANCEL ;

: ENDED? ( n -- bool ) {: k:n :}
   k S-EARLY @ 0<> if true exit then
   k SLOT-EVENT 0 WAIT-ONE 0= ;

: Q-DISARM ( n -- ) OS-FILE:HANDLE-OF {: fd:n :}
   fd ROW-OF dup 0 >= if ROW-DROP exit then drop
   fd SLOT-OF {: k:n :}
   k 0 < if exit then
   k SLOT-CANCEL
   k SLOT-FREE ;

\ Arms fd in queue q for the events in n under event id n, keeping a slot whose
\ read is still pending: 0, or the errno with no slot or row left for fd.
: Q-ARM ( n n n n -- n )
   2swap OS-FILE:HANDLE-OF 2swap {: q:n fd:n events:n id:n :}
   q TASK:OWN-QUEUE <> if OS-FILE:EAGAIN exit then
   fd SOCKET? if q fd events id ROW-ARM exit then
   fd events ARM-CHECK {: rc:n :}
   rc 0<> if fd Q-DISARM rc exit then
   fd SLOT-OF {: k:n :}
   k 0 >= if
      k ENDED? 0= if id k S-ID ! 0 exit then
      k SLOT-FREE
   then
   fd id SLOT-OPEN ;

\ The handles one wait takes: the wake event, then each slot's event.
: WAIT-LIST ( -- n )
   TASK:QUEUE 0 WAIT-SET !
   1 SLOT-MAX 0 ?do
      i S-FD @ 0<> if i SLOT-EVENT over WAIT-SET ! 1 + then
   loop ;

: PUSH ( n n n -- n ) {: count:n id:n revents:n :}
   id count OUT-ID !
   revents count OUT-REV !
   count 1 + ;

\ A failed read's revents; 0 for one the close of its handle cancelled, which
\ leaves the queue with no event.
: FAIL-REVENTS ( n -- n ) {: code:n :}
   code ERROR-OPERATION-ABORTED = if 0 exit then
   code ERROR-BROKEN-PIPE = if FD:POLLHUP exit then
   FD:POLLERR ;

\ An ended read's revents.
: SLOT-REVENTS ( n -- n ) {: k:n :}
   k S-EARLY @ dup 0<> if exit then drop
   k S-FD @ k SLOT-OVL 0 GOT 0 IO-RESULT 0<> if FD:POLLIN exit then
   FFI:ERRNO FAIL-REVENTS ;

\ The count of events taken, with slot k's when its read has ended, which
\ frees the slot.
: SLOT-TAKE ( n n -- n ) {: count:n k:n :}
   k S-FD @ 0= if count exit then
   k ENDED? 0= if count exit then
   k SLOT-REVENTS {: revents:n :}
   k S-ID @ {: id:n :}
   k SLOT-FREE
   revents 0= if count exit then
   count id revents PUSH ;

\ The count with the events of a wait that ended signalled: the wake under id
\ 0 when it was set, then each ended read's. woke is whether the wake ended
\ the wait, which reset it.
: EVENTS-OUT ( n bool -- n ) {: count:n woke:bool :}
   woke if true else TASK:QUEUE 0 WAIT-ONE 0= then {: wake:bool :}
   count wake if 0 0 PUSH then
   SLOT-MAX 0 ?do i SLOT-TAKE loop ;

\ The count, with row k's event when WSAPoll answered it ready below limit,
\ and whether the row stays; a row answered POLLNVAL goes with no event.
: ROW-TAKE ( n n n -- n bool ) {: count:n limit:n k:n :}
   k ROW-FD OS-SOCKET:REVENTS-OFF + LE:U16@ OS-SOCKET:>REVENTS
   {: revents:n :}
   revents FD:POLLNVAL and 0<> if count false exit then
   revents 0= count limit >= or if count true exit then
   k ROW-SOCKET UNSELECT
   count k ROW-ID LE:U64@ revents PUSH false ;

\ Row k's turn in a pass that has kept the rows below kept: the next kept
\ and the count.
: ROW-STEP ( n n n n -- n n ) {: kept:n count:n limit:n k:n :}
   count limit k ROW-TAKE {: next:n stays:bool :}
   stays 0= if kept next exit then
   k kept <> if k kept ROW-MOVE then
   kept 1 + next ;

\ One zero-timeout WSAPoll over the rows: whether it answered them. Winsock
\ fails it WSAENOTSOCK only when no row's socket is open: every row goes.
: ROWS-POLL ( -- bool )
   ROW-LEN @ {: len:n :}
   len 0= if false exit then
   0 ROW-FD len 0 OS-SOCKET:WSA-POLL 0 >= if true exit then
   FFI:ERRNO WSAENOTSOCK <> if
      s" WSAPoll error " DIAG-ERRNO
      E-AIO-WAIT throw
   then
   0 ROW-LEN !
   false ;

\ The count with the events of one WSAPoll over the rows, taken in row order
\ until the count reaches limit; the rest keep their order, so none starves.
: ROWS-TAKE ( n n -- n ) {: count:n limit:n :}
   ROWS-POLL 0= if count exit then
   0 count ROW-LEN @ 0 ?do limit i ROW-STEP loop
   swap ROW-LEN ! ;

: DWORD-MS ( n -- n )
   dup 0 < if drop INFINITE then ;

\ WaitForMultipleObjects on the wake and the slots for up to n ms, -1 for no
\ bound: its answer.
: WAIT-HANDLES ( n -- n ) {: ms:n :}
   WAIT-LIST 0 WAIT-SET BYTE-VIEW 0 ms DWORD-MS WAIT-ANY {: rc:n :}
   rc WAIT-FAILED = if
      s" WaitForMultipleObjects error " DIAG-ERRNO
      E-AIO-WAIT throw
   then
   rc ;

\ Waits up to ms, -1 for no bound, and answers the events taken.
: Q-WAIT ( n -- n ) {: ms:n :}
   0 SOCKET-TAKE ROWS-TAKE {: first:n :}
   first 0<> if 0 else ms then WAIT-HANDLES {: rc:n :}
   rc WAIT-TIMEOUT = if first exit then
   first rc 0= EVENTS-OUT
   dup SOCKET-TAKE first - + ROWS-TAKE ;

\ Clears every armed socket's selection, since the TCB keeps the queue for its
\ next task, and frees the rows.
: Q-RELEASE ( -- )
   ROW-LEN @ 0 ?do i ROW-SOCKET UNSELECT loop
   ROWS-RELEASE ;

: EV-ID ( n -- n )
   OUT-ID @ ;

\ Its bits are poll(2)'s revents.
: EV-REVENTS ( n -- n )
   OUT-REV @ ;

;package
