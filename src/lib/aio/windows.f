\ aio/windows.f - AIO's host layer on Windows, loaded by src/lib/aio.f before
\ its shared code. A task's queue is its wake event (TASK:QUEUE). Q-WAIT waits
\ on it and on the task's slots, each a pipe's pending zero-byte overlapped
\ read, which ends once the pipe has bytes or its writer is gone. A slot is
\ one-shot: the Q-WAIT that takes its event frees it, and a re-arm reads again.
\ The slots are the calling task's, and a pending read ends with the thread that
\ began it, so Q-ARM answers EAGAIN for another task's queue (POLL-INTO) and the
\ holder arms the record. A disk file is ready at once, as poll(2) answers a
\ regular file; a console is too, as no zero-byte read waits on one. Contract:
\ src/lib/aio.f.
\ SLOT STATES. FREE (S-FD 0); PENDING, a read the kernel holds; ENDED, S-EARLY
\ set or the event signalled. FREE->PENDING or ENDED: SLOT-OPEN. PENDING->ENDED:
\ the pipe's bytes or hang-up, SLOT-CANCEL, or the close of the last handle.
\ ENDED->FREE: SLOT-FREE, from SLOT-TAKE, Q-ARM or Q-DISARM; Q-ARM keeps a
\ PENDING slot. Nothing frees a PENDING slot: the kernel writes its OVERLAPPED.
\ STORAGE CLASS. TASK-LOCAL: the slots, their OVERLAPPEDs, the wait's handle
\ list and its events, TASK:+USERS rows.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/error.f
require src/lib/le.f
require src/lib/log.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/os-file.f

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

OS-FILE:ENOMEM constant ERR-NOMEM

\ Q-ARM's answer for a handle that is always ready: EPERM, which no other arm
\ answers.
OS-FILE:EPERM constant Q-READY-NOW

1 constant POLLIN
8 constant POLLERR
16 constant POLLHUP

1 constant TYPE-DISK
2 constant TYPE-CHAR
3 constant TYPE-PIPE

258 constant WAIT-TIMEOUT
-1 constant WAIT-FAILED
$FFFFFFFF constant INFINITE
109 constant ERROR-BROKEN-PIPE
997 constant ERROR-IO-PENDING
995 constant ERROR-OPERATION-ABORTED

\ MAXIMUM_WAIT_OBJECTS less the wake event.
63 constant SLOT-MAX

SLOT-MAX TASK:+USERS S-FD n        \ the pipe's handle, 0 for a free slot
SLOT-MAX TASK:+USERS S-ID n
SLOT-MAX TASK:+USERS S-EARLY n     \ revents of a read that ended as it
                                   \ began, else 0
SLOT-MAX OS-FILE-ABI:OVL-BYTES * TASK:+USERS OVLS u8
SLOT-MAX 1 + TASK:+USERS WAIT-SET n
SLOT-MAX 1 + TASK:+USERS OUT-ID n
SLOT-MAX 1 + TASK:+USERS OUT-REV n
8 TASK:+USERS GOT u8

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
   fd 0 GOT 0 0 k SLOT-OVL ZERO-READ 0<> if k POLLIN SETTLE 0 exit then
   FFI:ERRNO {: code:n :}
   code ERROR-IO-PENDING = if 0 exit then
   code ERROR-BROKEN-PIPE = if k POLLHUP SETTLE 0 exit then
   k SLOT-FREE
   code OS-FILE:WIN>ERRNO ;

\ 0 when a slot can wait on the handle for the events in n, else Q-ARM's
\ answer.
: ARM-CHECK ( n n -- n ) {: fd:n events:n :}
   fd FILE-TYPE {: kind:n :}
   kind 0= FFI:ERRNO 0<> and if WIN-ERRNO exit then
   kind TYPE-DISK = kind TYPE-CHAR = or if Q-READY-NOW exit then
   kind TYPE-PIPE <> if OS-FILE:EINVAL exit then
   events POLLIN and 0= if Q-READY-NOW exit then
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
   fd SLOT-OF {: k:n :}
   k 0 < if exit then
   k SLOT-CANCEL
   k SLOT-FREE ;

\ Arms fd in queue q for the events in n under event id n, keeping a slot whose
\ read is still pending: 0, or the errno with no slot left for fd.
: Q-ARM ( n n n n -- n )
   2swap OS-FILE:HANDLE-OF 2swap {: q:n fd:n events:n id:n :}
   q TASK:OWN-QUEUE <> if OS-FILE:EAGAIN exit then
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
   code ERROR-BROKEN-PIPE = if POLLHUP exit then
   POLLERR ;

\ An ended read's revents.
: SLOT-REVENTS ( n -- n ) {: k:n :}
   k S-EARLY @ dup 0<> if exit then drop
   k S-FD @ k SLOT-OVL 0 GOT 0 IO-RESULT 0<> if POLLIN exit then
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

\ The events of a wait that ended signalled: the wake under id 0 when it was
\ set, then each ended read's. woke is whether the wake ended the wait, which
\ reset it.
: EVENTS-OUT ( bool -- n ) {: woke:bool :}
   woke if true else TASK:QUEUE 0 WAIT-ONE 0= then {: wake:bool :}
   wake if 0 0 0 PUSH else 0 then
   SLOT-MAX 0 ?do i SLOT-TAKE loop ;

: DWORD-MS ( n -- n )
   dup 0 < if drop INFINITE then ;

\ Waits up to ms, -1 for no bound, and answers the events taken.
: Q-WAIT ( n -- n ) {: ms:n :}
   WAIT-LIST 0 WAIT-SET BYTE-VIEW 0 ms DWORD-MS WAIT-ANY {: rc:n :}
   rc WAIT-TIMEOUT = if 0 exit then
   rc WAIT-FAILED = if
      s" WaitForMultipleObjects error " DIAG-ERRNO
      E-AIO-WAIT throw
   then
   rc 0= EVENTS-OUT ;

: EV-ID ( n -- n )
   OUT-ID @ ;

\ Its bits are poll(2)'s revents.
: EV-REVENTS ( n -- n )
   OUT-REV @ ;

;package
