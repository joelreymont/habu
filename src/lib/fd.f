\ fd.f - the standard descriptors, a descriptor's copy, standard output and
\ error sent to another descriptor's file, close-on-exec pipes, the
\ non-blocking mark, exact reads and full writes on blocking descriptors (the
\ engine reports EAGAIN as a failed call), one write that never waits on a
\ non-blocking descriptor, a bounded wait for a descriptor to turn readable,
\ syncing, resizing, changing the mode and modification time of and seeking in
\ a file, and whether a descriptor is a terminal. A rejected PIPE or
\ PIPE-TO-CHILD, mark, read, write, wait, sync, resize, mode change,
\ modification time or seek, nanoseconds outside 0 to 999999999, a write that
\ takes no byte and a count past the asked one are E-FS-IO, which
\ TRY-WRITE-FULL answers as how far its write got; TRY-WRITE answers 0 for a
\ full descriptor or a signal. A negative length or offset is E-SPAN-LENGTH.
\ A rejected PIPE-PAIR, FD-CLOEXEC!, FD-NOSIGPIPE!, WITH-NOSIGPIPE, DUPLICATE,
\ STDOUT! or STDERR! is E-PROC-OUTPUT, as is OPEN-STANDARD's on Windows when the
\ handle cannot be set; a null device it cannot open is E-FS-OPEN.
\ Every rejected call leaves its errno in FS:ERRNO and states its text and
\ number on the throw; a write that takes no byte, a count past the asked
\ one, a mark the host drops and nanoseconds out of range make no failed
\ call, so FS:ERRNO holds no errno of theirs and the throw states what
\ happened.
\ Signals and descriptors stay the caller's.
\ STORAGE CLASS. TASK-LOCAL: one pollfd slot, MTIME!'s two timespecs, the new
\ handle of DUPLICATE on Windows, TERMINAL?'s termios or console mode, and
\ src/lib/fs.f's task-local path and stat buffers for TRY-FIFO-WRITER; byte
\ spans stay with the caller. PROCESS-WIDE: standard output and error, which
\ STDOUT! and STDERR! replace, and the standard descriptors OPEN-STANDARD
\ opens.

require src/lib/error.f
require src/lib/os-file.f
require src/lib/span.f
require src/lib/task.f
require src/lib/fd-lock.f
require src/lib/fs.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/adt/option.f
require src/lib/ffi-abi.f
require src/lib/time.f

package FD
using SPAN
public

: STDIN ( -- fd ) 0 >FD ;
: STDOUT ( -- fd ) 1 >FD ;
: STDERR ( -- fd ) 2 >FD ;

\ How READ-EXACT ended: the span is full, or end of file came first, after the
\ bytes the span now starts with.
ENUM fill
   VARIANT full ;VARIANT
   VARIANT eof FIELD bytes n ;VARIANT
;ENUM

\ How TRY-WRITE-FULL ended: every byte moved, the first write was rejected with
\ nothing moved, or some bytes moved and then a write was rejected.
ENUM wrote all none part ;ENUM

1 constant POLLIN
4 constant POLLOUT
8 constant POLLERR
16 constant POLLHUP
32 constant POLLNVAL

\ One struct pollfd in a cell, as poll(2) reads it on a little-endian
\ LP64 host: the descriptor in the low 32 bits, the events asked in the
\ next 16 and the revents poll fills in the top 16.
NEWTYPE pollfd

private
CAST: N>POLLFD ( n -- pollfd )
CAST: POLLFD>N ( pollfd -- n )

public
\ A pollfd asking for events n on fd, its revents clear.
: >POLLFD ( fd n -- pollfd ) {: f:fd events:n :}
   events 32 lshift  f FD>N $FFFFFFFF and  or  N>POLLFD ;

: REVENTS ( pollfd -- n ) POLLFD>N 48 rshift ;

4 constant EINTR#                  \ "interrupted by a signal" (POSIX, identical on Linux/macOS)
: EAGAIN# ( -- n ) OS-FILE:EAGAIN ;
EXPORT OS-FILE:O-NONBLOCK
EXPORT OS-FILE:F-DUPFD-CLOEXEC

\ fcntl(2)'s numbers on macOS and Linux, for callers that read a descriptor's
\ flags themselves.
3 constant F-GETFL
74 constant F-GETNOSIGPIPE            \ Darwin's
1 constant FD-CLOEXEC

private

\ Throws n with -rc, an engine call's -errno answer, as this task's FS:ERRNO.
: RC-FAIL ( n n -- )
   {: rc:n code:n :}
   rc negate code FS:ERRNO-STOP ;

public

: FD-CLOEXEC! ( fd -- ) {: fd :}
   fd FD>N OS-FILE:CLOEXEC! {: rc:n :}
   rc 0 <> if rc E-PROC-OUTPUT RC-FAIL then ;

: FD-NOSIGPIPE! ( fd -- ) {: fd :}
   fd FD>N true OS-FILE:NOSIGPIPE! {: rc:n :}
   rc 0 <> if rc E-PROC-OUTPUT RC-FAIL then ;


\ Holds SIGPIPE off on fd for the quotation; on macOS it then puts fd's flag
\ back, throw or not, and overlapping holds on dups undo it unless nested.
: WITH-NOSIGPIPE ( fd [ -- ] -- )
   {: f:fd body :}
   HB-TARGET-LINUX? if f FD-NOSIGPIPE! body execute exit then
   f FD>N OS-FILE:NOSIGPIPE? {: old:n :}
   old 0 < if old E-PROC-OUTPUT RC-FAIL then
   f FD-NOSIGPIPE!
   body catch {: code:n :}
   f FD>N old 0<> OS-FILE:NOSIGPIPE! {: rc:n :}
   rc 0 <> if rc E-PROC-OUTPUT RC-FAIL then
   code 0<> if code throw then ;


: PIPE-PAIR ( -- fd fd )
   OS-FILE:PIPE {: r w rc :}
   rc 0 <> if rc E-PROC-OUTPUT RC-FAIL then
   r >FD w >FD ;

private

0 constant SEEK-SET                  \ the same number on every host


\ Throws n with the failed libc call's errno as this task's FS:ERRNO.
: ERRNO-FAIL ( n -- )
   OS-FILE:ERRNO swap FS:ERRNO-STOP ;

\ Throws E-FS-IO stating the text: a rejection no call set errno for.
: STATED ( str -- )  E-FS-IO REASON:THROW ;

\ Throws E-FS-IO stating "VERB answered K bytes, past the N WHAT".
: PAST ( str n n str -- ) {: verb:str k:n ask:n what:str :}
   REASON:OPEN  verb REASON:APPEND
   s"  answered " REASON:APPEND  k FMT:INT$ REASON:APPEND
   s"  bytes, past the " REASON:APPEND
   ask FMT:INT$ REASON:APPEND  what REASON:APPEND
   E-FS-IO REASON:STOP ;

\ Throws E-FS-IO for a write of n bytes that moved none and set no errno.
: TOOK-NONE ( n -- ) {: ask:n :}
   REASON:OPEN  s" write took no byte of " REASON:APPEND
   ask FMT:INT$ REASON:APPEND  E-FS-IO REASON:STOP ;

\ Throws E-FS-IO for n nanoseconds outside a second.
: NS-OUTSIDE ( n -- ) {: ns:n :}
   REASON:OPEN  s" nanoseconds " REASON:APPEND
   ns FMT:INT$ REASON:APPEND
   s"  outside 0 to 999999999" REASON:APPEND  E-FS-IO REASON:STOP ;

TASK:+USER POLL-SLOT pollfd
2 TASK:+USERS TIMES TASK:timespec     \ futimens's access, then modification time

: TIMES! ( n n -- )
   {: sec:n ns:n :}
   OS-FILE:UTIME-OMIT 0 TIMES TASK-TIMESPEC:NSEC !
   sec 1 TIMES TASK-TIMESPEC:SEC !
   ns 1 TIMES TASK-TIMESPEC:NSEC ! ;

: RESTORE ( fd -- )
   FD>N false OS-FILE:NONBLOCK! {: rc:n :}
   rc 0 < if rc E-FS-IO RC-FAIL then ;

\ Marks fd non-blocking: whether this call set the mark. The host may drop the
\ bit silently, so check the mark it kept.
: ARM ( fd -- bool )
   {: f:fd :}
   f FD>N OS-FILE:NONBLOCK? {: was:n :}
   was 0 < if was E-FS-IO RC-FAIL then
   was 1 = if false exit then
   f FD>N true OS-FILE:NONBLOCK! {: rc:n :}
   rc 0 < if f RESTORE rc E-FS-IO RC-FAIL then
   f FD>N OS-FILE:NONBLOCK? {: armed:n :}
   armed 0 < if f RESTORE armed E-FS-IO RC-FAIL then
   armed 1 <> if
      f RESTORE  s" the host kept no non-blocking mark" STATED
   then
   true ;

\ A positive poll count includes POLLERR/HUP/NVAL. The next write names that
\ fault as E-FS-IO; POLLOUT readiness alone never proves a write will succeed.
\ A passed deadline still polls once for room.
: WAIT-OUT ( fd n -- )
   {: f:fd deadline:n :}
   begin
      f POLLOUT >POLLFD POLL-SLOT !
      POLL-SLOT BYTE-VIEW 1
      deadline TIME:LEFT MS>N OS-FILE:POLL {: rc:n :}
      rc 0 > if exit then
      rc 0 < rc EINTR# negate <> and if rc E-FS-IO RC-FAIL then
      deadline mono-ns <= if E-FS-TIMEOUT throw then
   again ;

public

\ Whether fd turns readable within n ms, checked once at 0 or less; any revents
\ counts, and the next read reports POLLERR/HUP/NVAL as a fault. A signal does
\ not shorten the wait.
: READABLE-WITHIN ( fd n -- bool )
   {: f:fd ms:n :}
   ms >MS TIME:DEADLINE {: deadline:n :}
   begin
      f POLLIN >POLLFD POLL-SLOT !
      POLL-SLOT BYTE-VIEW 1
      deadline TIME:LEFT MS>N OS-FILE:POLL {: rc:n :}
      rc 0 > if true exit then
      rc 0 < rc EINTR# negate <> and if rc E-FS-IO RC-FAIL then
      deadline mono-ns <= if false exit then
   again ;

\ One write to a descriptor the caller made non-blocking: the bytes it moved.
: TRY-WRITE ( fd str -- n )
   {: f:fd src:str :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   src STR:LEN 0= if 0 exit then
   f FD>N src OS-FILE:WRITE-ERRNO {: k:n :}
   k src STR:LEN > if
      s" write" k src STR:LEN s"  asked" PAST
   then
   k 0 > if k exit then
   k 0= if src STR:LEN TOOK-NONE then
   OS-FILE:ERRNO {: cause:n :}
   cause EINTR# = cause EAGAIN# = or if 0 exit then
   cause E-FS-IO FS:ERRNO-STOP ;

private

\ Only the first wait may look past the deadline: a later one would let a peer
\ that keeps making room hold the write open.
: SEND-ALL-UNTIL ( fd str n -- )
   {: f:fd src:str deadline:n :}
   0 false begin over src STR:LEN < while
      {: done:n waited:bool :}
      f src STR:DATA done + src STR:LEN done - >str TRY-WRITE {: k:n :}
      k 0= if
         waited deadline mono-ns <= and if E-FS-TIMEOUT throw then
         f deadline WAIT-OUT
      then
      done k +  waited k 0= or
   repeat 2drop ;

: SEND-KEEP ( fd str n -- fd str n )
   {: f:fd src:str deadline:n :}
   f src deadline SEND-ALL-UNTIL
   f src deadline ;

: MORE ( n fd SPAN:span<u8> -- n )
   {: got:n f:fd dst :}
   dst got SPAN:SKIP {: room :}
   f FD>N room OS-FILE:READ {: k:n :}
   k 0 < if FS:ERRNO E-FS-IO FS:ERRNO-STOP then
   k room SPAN:LEN > if
      s" read" k room SPAN:LEN s"  of room" PAST
   then
   k ;

\ What one write of the bytes past n answered: the bytes it moved, a count
\ past the asked one as the call gave it, below 0 when it failed with its
\ errno in FS:ERRNO.
: SENT ( n fd str -- n )
   {: done:n f:fd src:str :}
   f FD>N src STR:DATA done + src STR:LEN done - >str OS-FILE:WRITE ;

\ Throws E-FS-IO for the write that ended a full write short, which answered
\ n1 of the n2 bytes it asked: its errno when it failed, else what it answered.
: SHORT ( n n -- ) {: k:n ask:n :}
   k 0 < if FS:ERRNO E-FS-IO FS:ERRNO-STOP then
   k 0= if ask TOOK-NONE then
   s" write" k ask s"  asked" PAST ;

\ TRY-WRITE-FULL, with what the last write answered and the bytes it asked;
\ 0 0 for `all`.
: WRITE-LAST ( fd str -- wrote n n )
   {: f:fd src:str :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   0 begin dup src STR:LEN < while
      {: done:n :}
      src STR:LEN done - {: ask:n :}
      done f src SENT {: k:n :}
      k 0 <= if
         done 0= if FD-WROTE:NONE else FD-WROTE:PART then k ask exit
      then
      k ask > if FD-WROTE:PART k ask exit then
      done k +
   repeat drop FD-WROTE:ALL 0 0 ;

\ A pipe's ends from its OS-FILE call, both marked close-on-exec.
: HOLD-ENDS ( n n n -- fd fd )
   {: r:n w:n rc:n :}
   rc 0 <> if rc E-FS-IO RC-FAIL then
   r OS-FILE:CLOEXEC! w OS-FILE:CLOEXEC! min {: set:n :}
   set 0 <> if r OS-FILE:CLOSE w OS-FILE:CLOSE set E-FS-IO RC-FAIL then
   r >FD w >FD ;

public

\ A read may answer short (a pipe holds only what its writer has put in), so it
\ reads until the span is full. `eof` after zero bytes is a stream that ended
\ on the boundary.
: READ-EXACT ( fd SPAN:span<u8> -- fill )
   {: f:fd dst :}
   dst LEN {: want:n :}
   0 begin dup want < while
      dup f dst MORE
      dup 0= if drop FD-FILL:EOF exit then
      +
   repeat
   drop FD-FILL:FULL ;

\ A blocking write answers short when a caught signal lands after some bytes
\ moved. Every handler that returns (the profiler's, src/lib/signal.f's) sets
\ SA_RESTART, so a blocked write that moved nothing resumes. A write to a pipe
\ with no reader raises SIGPIPE, which ends the process unless the caller armed
\ FD-NOSIGPIPE! or writes inside WITH-NOSIGPIPE; then the write is rejected. A
\ count past the asked one is `part`: bytes moved, but not the ones asked.
: TRY-WRITE-FULL ( fd str -- wrote )  WRITE-LAST 2drop ;


\ TRY-WRITE-FULL, with E-FS-IO for anything short of `all`, stating the last
\ write's errno or what it answered.
: WRITE-FULL ( fd str -- )
   WRITE-LAST {: k:n ask:n :} MATCH wrote
      all OF ENDOF
      none OF k ask SHORT ENDOF
      part OF k ask SHORT ENDOF
   ;MATCH ;

\ Arms O_NONBLOCK for the call, writes through libc to keep errno, and waits for
\ POLLOUT until the deadline, an absolute mono-ns reading a caller can share
\ with a later reply wait. The caller owns the open-file description while it
\ runs: duped and inherited descriptors share O_NONBLOCK. The original status
\ flags are restored before success or a catchable failure is reported. On
\ timeout or failure some bytes may have reached the peer; the caller decides
\ whether to discard that conversation.
: WRITE-FULL-UNTIL ( fd str n -- )
   {: f:fd src:str deadline:n :}
   src STR:LEN 0 < if E-SPAN-LENGTH throw then
   src STR:LEN 0= if exit then
   f ARM {: changed:bool :}
   f src deadline [: SEND-KEEP ;] catch
   >r 2drop drop r> {: code:n :}
   changed if f RESTORE then
   code 0<> if code throw then ;

\ Returns once the file's bytes and length, or a directory's entries, are on the
\ device; on macOS that is the drive's cache, as PostgreSQL's default is.
: SYNC ( fd -- )
   FD>N OS-FILE:FSYNC 0<> if E-FS-IO ERRNO-FAIL then ;

\ Sets the file's length: bytes past it go and a shorter file grows with zero
\ bytes. A descriptor opened for append writes next at the new end.
: RESIZE ( fd n -- )
   {: f:fd len:n :}
   len 0 < if E-SPAN-LENGTH throw then
   f FD>N len OS-FILE:FTRUNCATE 0<> if E-FS-IO ERRNO-FAIL then ;

\ Sets the file's permission bits to n, as chmod(2) takes them; Windows keeps
\ only the owner-write bit.
: MODE! ( fd n -- )
   {: f:fd mode:n :}
   f FD>N mode OS-FILE:FCHMOD 0<> if E-FS-IO ERRNO-FAIL then ;

\ Sets the file's modification time to n seconds and n nanoseconds since the
\ epoch, rounded down to the file system's resolution (100 ns on Windows), and
\ leaves its access time as it was.
: MTIME! ( fd n n -- )
   {: f:fd sec:n ns:n :}
   ns 0 <  ns TIME:NS-PER-S >= or if ns NS-OUTSIDE then
   sec ns TIMES!
   f FD>N 0 TIMES BYTE-VIEW OS-FILE:FUTIMENS 0<> if E-FS-IO ERRNO-FAIL then ;

\ Moves the descriptor's offset to n bytes from the file's start, where its
\ next read or write begins.
: SEEK ( fd n -- )
   {: f:fd at:n :}
   at 0 < if E-SPAN-LENGTH throw then
   f FD>N at SEEK-SET OS-FILE:LSEEK 0 < if E-FS-IO ERRNO-FAIL then ;

\ Marks the descriptor non-blocking, or leaves it so; a mark rejected or not kept
\ restores its flags.
: NONBLOCK! ( fd -- )
   {: f:fd :}
   f ARM drop ;

\ A pipe, read end then write end, both close-on-exec, made and marked under
\ FD-LOCK:WITH (see fd-lock.f); a rejected mark closes both before E-FS-IO.
: PIPE ( -- fd fd )
   [: OS-FILE:PIPE HOLD-ENDS ;] FD-LOCK:WITH ;

\ PIPE for a pipe whose read end a child gets as stdin.
: PIPE-TO-CHILD ( -- fd fd )
   [: OS-FILE:PIPE-TO-CHILD HOLD-ENDS ;] FD-LOCK:WITH ;

\ One attempt to open the write end of the existing FIFO at the path, followed
\ through symlinks; O_NONBLOCK answers ENXIO at once while no reader has it
\ open. none: no reader, and nothing stays open. some: the write end, blocking,
\ which the caller closes. A path that is not a FIFO and any other rejection of
\ the open throw E-FS-OPEN; a descriptor whose O_NONBLOCK cannot be cleared is
\ closed and throws E-FS-IO. It neither sleeps nor polls: the caller owns the
\ deadline and the retries.
: TRY-FIFO-WRITER ( str -- option<fd> )
   {: ps:str :}
   ps FS:FIFO? 0= if FS:ERRNO E-FS-OPEN FS:ERRNO-STOP then
   ps FS:>PATHZ FS:O-WRONLY O-NONBLOCK or 0 OS-FILE:OPEN-ERRNO {: opened:n :}
   opened 0 < if
      OS-FILE:ERRNO FS:ENXIO = if OPTION:NONE exit then
      E-FS-OPEN ERRNO-FAIL
   then
   opened false OS-FILE:NONBLOCK! {: rc:n :}
   rc 0 < if opened OS-FILE:CLOSE rc E-FS-IO RC-FAIL then
   opened >FD OPTION:SOME ;

private
\ Not close-on-exec: a child inherits the standard descriptor it fills.
: NULL-FD ( -- n )
   OS-FILE:NULL-PATH STR:DATA FS:O-RDWR 0 OS-FILE:OPEN {: d:n :}
   d 0 < if FS:ERRNO E-FS-OPEN FS:ERRNO-STOP then
   d ;

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
\ dup2(2) through libc: Linux's dup2 entry is dup3, which rejects fd already
\ being descriptor n; dup2 leaves it as it is.
FUNCTION: DUP2-ERRNO dup2 ( n n -- i32 ) ;FUNCTION

\ Descriptor n, one of 0-2, writes to a copy of fd's file, as dup2 makes it.
: STD! ( fd n -- )
   {: f:fd d:n :}
   f FD>N d DUP2-ERRNO 0 < if E-PROC-OUTPUT ERRNO-FAIL then ;

\ Descriptor n is the null device's if it is closed, the ones below it open: an
\ open takes the lowest free number.
: STD-FILL ( n -- )
   OS-FILE:OPEN? if exit then
   NULL-FD drop ;

public
\ A new descriptor for fd's open file, from 3 up, close-on-exec.
: DUPLICATE ( fd -- fd )
   FD>N OS-FILE:F-DUPFD-CLOEXEC 3 fcntl {: rc:n :}
   rc 0 < if rc E-PROC-OUTPUT RC-FAIL then
   rc >FD ;

private
\ A termios: 72 bytes on macOS (TIOCGETA's size field), 36 on Linux.
80 TASK:+USERS TERMIOS u8

public
\ Whether fd is a terminal: the host's request for its termios, macOS's
\ TIOCGETA or Linux's TCGETS (one value on aarch64 and x86-64), succeeds.
: TERMINAL? ( fd -- bool )
   FD>N HB-TARGET-MACOS? if $40487413 else $5401 then 0 TERMIOS ioctl 0= ;
[then]

HB-TARGET-WINDOWS? [if]
private
LIBRARY KERNEL32.dll
FUNCTION: SET-STD-HANDLE SetStdHandle ( n n -- i32 ) ;FUNCTION
FUNCTION: SELF GetCurrentProcess ( -- n ) ;FUNCTION
FUNCTION: DUPLICATE-HANDLE DuplicateHandle ( n n n ^u8 n n n -- i32 )
;FUNCTION
FUNCTION: CONSOLE-MODE GetConsoleMode ( n ^u8 -- i32 ) ;FUNCTION

2 constant SAME-ACCESS                  \ DUPLICATE_SAME_ACCESS
TASK:+USER DUPED n                      \ DuplicateHandle's new handle
TASK:+USER CONSOLE n                    \ GetConsoleMode's answer

\ Throws n with the failed call's last error as this task's FS:ERRNO.
: LAST-FAIL ( n -- )
   FFI:ERRNO OS-FILE:WIN>ERRNO swap FS:ERRNO-STOP ;

public
\ A new handle for fd's open file, not inherited by children.
: DUPLICATE ( fd -- fd )
   FD>N OS-FILE:HANDLE-OF {: h:n :}
   SELF h SELF DUPED BYTE-VIEW 0 0 SAME-ACCESS DUPLICATE-HANDLE
   0= if E-PROC-OUTPUT LAST-FAIL then
   DUPED @ >FD ;

\ Whether fd is a console: GetConsoleMode fails on a pipe, a file and NUL.
: TERMINAL? ( fd -- bool )
   FD>N OS-FILE:HANDLE-OF CONSOLE BYTE-VIEW CONSOLE-MODE 0<> ;

private
EXPORT OS-FILE:STD-HELD?

\ Closes handle n, the copy SetStdHandle rejected, and throws with that cause.
: SET-FAIL ( n -- )
   {: h:n :}
   FFI:ERRNO {: e:n :}
   h OS-FILE:CLOSE
   e OS-FILE:WIN>ERRNO E-PROC-OUTPUT FS:ERRNO-STOP ;

\ Descriptor n, one of 0-2, writes to a copy of fd's file; the handle it named
\ closes unless fd or 0-2 name it. Not atomic: no task may write to n meanwhile.
: STD! ( fd n -- )
   {: f:fd d:n :}
   d OS-FILE:HANDLE-OF {: old:n :}
   f DUPLICATE FD>N {: new:n :}
   -10 d - new SET-STD-HANDLE 0= if new SET-FAIL then
   old 0= if exit then
   f FD>N OS-FILE:HANDLE-OF old = if exit then
   old STD-HELD? if exit then
   old OS-FILE:CLOSE ;

\ Descriptor n, one of 0-2, is the null device's if its handle is missing or not open.
: STD-FILL ( n -- )
   {: d:n :}
   d OS-FILE:OPEN? if exit then
   NULL-FD {: new:n :}
   -10 d - new SET-STD-HANDLE 0= if new SET-FAIL then ;
[then]

public
\ Standard output writes to a copy of fd's file and lets go of the one it wrote
\ to before, as dup2(fd, 1) does. fd stays open and the caller's.
: STDOUT! ( fd -- ) STDOUT FD>N STD! ;

\ STDOUT! for standard error.
: STDERR! ( fd -- ) STDERR FD>N STD! ;

\ Opens the null device as each standard descriptor the process was started
\ without. An entry runs it before anything opens a file, which would take the
\ missing one's number and receive what the program prints.
: OPEN-STANDARD ( -- )
   3 0 do i STD-FILL loop ;

;using
;package
