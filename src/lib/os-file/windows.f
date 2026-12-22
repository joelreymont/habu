\ os-file/windows.f - OS-FILE on Windows: file and pipe calls over KERNEL32
\ and ntdll.
\ A POSIX-named word has its POSIX twin's effect and answers as that call does,
\ in Linux's errno numbers: a row-named word leaves the cause in the task's
\ FS-ABI errno cell as the rows do, a libc-named one in ERRNO. A descriptor
\ is a HANDLE or, as the runtime's rows read it, 0, 1 or 2 for a standard
\ handle (HANDLE-OF); a path is NUL-terminated WTF-8, converted to UTF-16 for
\ each call.
\ A marked WRITE to an overlapped handle goes through the handle's write
\ record, made at its first such write, so a write that would wait stays in
\ flight. Windows cancels a pending write when the thread that started it
\ exits, so a write that may wait starts on a thread-pool thread, which
\ Windows does not end while I/O it started is pending: a task's end cancels
\ nothing. The record keeps an estimate of the pipe's room, and a write of 1
\ or more bytes that fits it does not wait, so the calling thread makes it.
\ The record's machine has the states IDLE, IN-FLIGHT, BROKEN and CLOSING.
\ Any WRITE, POLL or CLOSE first frees each CLOSING record whose handle its
\ wait has closed, then observes the handle's IN-FLIGHT write without
\ waiting: ended well, IDLE; failed, BROKEN.
\ IDLE takes a marked WRITE of n bytes and answers the bytes moved. When n
\ does not fit the estimate, the estimate becomes the pipe's write quota, 0
\ when Windows does not answer it. When n is above 0 and fits, the calling
\ thread writes all n bytes, waiting for one Windows leaves pending anyway,
\ and the record stays IDLE. Else the estimate empties and the thread pool
\ writes up to PIPE-BYTES: done at once it stays IDLE, pending it is
\ IN-FLIGHT. A write that fails, or that the pool does not take, answers its
\ errno: EPIPE makes it BROKEN, any other leaves it IDLE. An unmarked WRITE
\ empties the estimate in every state. IN-FLIGHT answers a marked WRITE
\ EAGAIN; an unmarked WRITE waits for its end. BROKEN is final, since a pipe
\ whose reader left gets no other: every WRITE answers EPIPE.
\ POLL asking POLLOUT reports POLLOUT for IDLE and POLLERR for BROKEN, as
\ Linux does for a write end with no reader, and waits on IN-FLIGHT's event
\ after the reads'. CLOSE takes the handle out of the table. It frees an
\ IDLE or BROKEN record and closes the handle; IN-FLIGHT becomes CLOSING
\ and CLOSE returns at once, a thread-pool wait closing the handle when the
\ write ends (CLOSE waits for the end when Windows makes no wait). A write
\ in flight when the process ends is lost; the bytes already in the pipe
\ stay for the reader. A CLOSE must not race a WRITE or POLL of the same
\ handle, as on POSIX a closed descriptor's number may be reused at once.
\ STORAGE CLASS. TASK-LOCAL: CAUSE, POLL's slots and every call's buffers, in
\ the running task's OS-FILE-ABI block. PROCESS-WIDE: the marked handles'
\ table, their write records and the CLOSING records, under TABLE-LOCK, and
\ PIPES, which one atomic add advances.
\ CALLER-OWNED: every buffer and handle a word takes or answers. PREAD and
\ PWRITE must not race a call that moves the same handle's file pointer.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/utf16.f
require src/lib/time.f

package OS-FILE

EXPORT BOOT:data-base

LIBRARY KERNEL32.dll
FUNCTION: CREATE-FILE CreateFileW ( ^u8 n n n n n n -- n ) ;FUNCTION
FUNCTION: READ-FILE ReadFile ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: WRITE-FILE WriteFile ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: FILE-INFO GetFileInformationByHandle ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: FILE-INFO-EX GetFileInformationByHandleEx ( n n ^u8 n -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: CREATE-DIRECTORY CreateDirectoryW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: FILE-ATTRS GetFileAttributesW ( ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: FLUSH-FILE FlushFileBuffers ( n -- i32 ) ;FUNCTION
FUNCTION: SET-POINTER SetFilePointerEx ( n n nullable<u8> n -- i32 ) ;FUNCTION
FUNCTION: SET-FILE-INFO SetFileInformationByHandle ( n n ^u8 n -- i32 )
;FUNCTION
FUNCTION: HARD-LINK CreateHardLinkW ( ^u8 ^u8 n -- i32 ) ;FUNCTION
\ CreateSymbolicLinkW answers a BOOLEAN, which only the low byte holds.
FUNCTION: SYMBOLIC-LINK CreateSymbolicLinkW ( ^u8 ^u8 n -- n ) ;FUNCTION
FUNCTION: DOS-DEVICE QueryDosDeviceW ( ^u8 ^u8 n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: FULL-PATH GetFullPathNameW ( ^u8 n ^u8 n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: DEVICE-CONTROL DeviceIoControl ( n n n n ^u8 n ^u8 n -- i32 )
;FUNCTION
FUNCTION: CREATE-PIPE CreateNamedPipeW ( ^u8 n n n n n n n -- n )
;FUNCTION
FUNCTION: PEEK-PIPE PeekNamedPipe ( n n n n ^u8 n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: PIPE-STATE GetNamedPipeHandleStateW ( n ^u8 n n n n n -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: SET-PIPE-STATE SetNamedPipeHandleState ( n ^u8 n n -- i32 )
;FUNCTION
FUNCTION: FILE-TYPE GetFileType ( n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: SET-HANDLE-INFO SetHandleInformation ( n n n -- i32 ) ;FUNCTION
FUNCTION: HANDLE-INFO GetHandleInformation ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: CREATE-EVENT CreateEventW ( n n n n -- n ) ;FUNCTION
FUNCTION: WAIT-ANY WaitForMultipleObjects ( n n n n -- i32 ) ;FUNCTION
FUNCTION: WAIT-ONE WaitForSingleObject ( n n -- i32 ) ;FUNCTION
FUNCTION: CANCEL-IO CancelIoEx ( n n -- i32 ) ;FUNCTION
FUNCTION: IO-RESULT GetOverlappedResult ( n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: REGISTER-WAIT RegisterWaitForSingleObject ( ^u8 n n n n n -- i32 )
;FUNCTION
FUNCTION: UNREGISTER-WAIT UnregisterWait ( n -- i32 ) ;FUNCTION
FUNCTION: QUEUE-WORK QueueUserWorkItem ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: LOCK-FILE LockFileEx ( n n n n n n -- i32 ) ;FUNCTION
FUNCTION: UNLOCK-FILE UnlockFileEx ( n n n n n -- i32 ) ;FUNCTION
FUNCTION: SLEEP Sleep ( n -- ) ;FUNCTION
FUNCTION: SRW-LOCK AcquireSRWLockExclusive ( ^u8 -- ) ;FUNCTION
FUNCTION: SRW-UNLOCK ReleaseSRWLockExclusive ( ^u8 -- ) ;FUNCTION
FUNCTION: STD-HANDLE GetStdHandle ( n -- n ) READ-ONLY ;FUNCTION
FUNCTION: TEMP-PATH GetTempPathW ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: CURRENT-PATH GetCurrentDirectoryW ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: CREATE-MAPPING CreateFileMappingW ( n n n n n n -- n )
   ;FUNCTION
FUNCTION: MAP-VIEW MapViewOfFile ( n n n n n -- nullable<u8> ) ;FUNCTION
FUNCTION: UNMAP-VIEW UnmapViewOfFile ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: FLUSH-VIEW FlushViewOfFile ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: SET-EOF SetEndOfFile ( n -- i32 ) ;FUNCTION
FUNCTION: VIRTUAL-ALLOC VirtualAlloc ( n n n n -- n ) ;FUNCTION
FUNCTION: VIRTUAL-FREE VirtualFree ( ^u8 n n -- i32 ) ;FUNCTION

LIBRARY ntdll.dll
FUNCTION: CREATE-RELATIVE NtCreateFile ( ^u8 n ^u8 ^u8 n n n n n n n -- i32 )
;FUNCTION
FUNCTION: QUERY-FILE NtQueryInformationFile ( n ^u8 ^u8 n n -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: QUERY-VOLUME NtQueryVolumeInformationFile ( n ^u8 ^u8 n n -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: QUERY-PROCESS NtQueryInformationProcess ( n n ^u8 n ^u8 -- i32 )
   READ-ONLY
;FUNCTION
FUNCTION: STATUS>WIN RtlNtStatusToDosError ( n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: SET-INFORMATION NtSetInformationFile ( n ^u8 ^u8 n n -- i32 )
;FUNCTION

\ The calling thread's OS-FILE-ABI block, under FS's path block in its
\ task-variable area.
: BLOCK ( -- ^u8 )
   data-base USER-BAND:AREA-CELL + 0 ptr-field @
   REJECTION:BLOCK-BYTES - FS-PATH-ABI:BYTES - OS-FILE-ABI:BYTES - ;

: BLOCK-CELL ( n -- ^n ) BLOCK + cell-view ;

public
EXPORT FFI:CSTR
EXPORT FFI:CSTR!

\ Linux's errno numbers (asm-generic/errno.h), in which a Windows program's
\ causes are answered.
1 constant EPERM
2 constant ENOENT
3 constant ESRCH
4 constant EINTR                 \ no Windows call answers it
6 constant ENXIO
9 constant EBADF
12 constant ENOMEM
13 constant EACCES
17 constant EEXIST
18 constant EXDEV
20 constant ENOTDIR
21 constant EISDIR
22 constant EINVAL
23 constant ENFILE
24 constant EMFILE
28 constant ENOSPC
34 constant ERANGE
36 constant ENAMETOOLONG
40 constant ELOOP
39 constant ENOTEMPTY
116 constant ESTALE
61 constant ENODATA
\ "Try again": a non-blocking read or write that would wait.
11 constant EAGAIN

private
5 constant EIO
29 constant ESPIPE
32 constant EPIPE

public
\ GetLastError's code as an errno; a code with no POSIX twin is EIO.
: WIN>ERRNO ( n -- n )
   case
      2 of ENOENT endof        3 of ENOENT endof
      15 of ENOENT endof       53 of ENOENT endof
      67 of ENOENT endof       123 of ENOENT endof
      161 of ENOENT endof      4 of EMFILE endof
      5 of EACCES endof        19 of EACCES endof
      32 of EACCES endof       33 of EACCES endof
      6 of EBADF endof         8 of ENOMEM endof
      14 of ENOMEM endof       17 of EXDEV endof
      39 of ENOSPC endof       112 of ENOSPC endof
      80 of EEXIST endof       183 of EEXIST endof
      87 of EINVAL endof       1113 of EINVAL endof
      122 of ENAMETOOLONG endof
      206 of ENAMETOOLONG endof
      145 of ENOTEMPTY endof   267 of ENOTDIR endof
      1921 of ELOOP endof
      1314 of EPERM endof      \ ERROR_PRIVILEGE_NOT_HELD
      \ ERROR_INVALID_ADDRESS: an address no view maps, msync's ENOMEM.
      487 of ENOMEM endof
      \ ERROR_BROKEN_PIPE and ERROR_NO_DATA: the pipe's other end is gone.
      109 of EPIPE endof       232 of EPIPE endof
      EIO swap
   endcase ;

private
\ The last call's failure: -1 and its errno.
: FAILED ( -- n n ) -1 FFI:ERRNO WIN>ERRNO ;

\ A call's success as its answer and errno: 0 0, or FAILED.
: OUTCOME ( bool -- n n ) if 0 0 else FAILED then ;

\ A row's answer: the errno goes to the task's cell, 0 on success, and a
\ failure answers -1.
: ROW ( n n -- n ) {: rc e :}
   e data-base FS-ABI:ERRNO-OFF + !
   e 0<> if -1 else rc then ;

: CAUSE ( -- ^n ) OS-FILE-ABI:CAUSE-OFF BLOCK-CELL ;

\ A libc call's answer: a failure's errno goes to CAUSE and answers -1.
: LIBC ( n n -- n ) {: rc e :}
   e 0<> if e CAUSE ! -1 else rc then ;

public
\ The cause of the last failed libc-named word.
: ERRNO ( -- n ) CAUSE @ ;

private
OS-FILE-ABI:WIDE-UNITS constant WIDE-UNITS
: WIDE-A ( -- ^u8 ) BLOCK OS-FILE-ABI:WIDE-A-OFF + ;
: WIDE-B ( -- ^u8 ) BLOCK OS-FILE-ABI:WIDE-B-OFF + ;

\ The units before the NUL of the UTF-16 at p.
: WIDE-LEN ( ^u8 -- n ) {: p:^ :}
   0 begin p over 2 * + LE:U16@ 0<> while 1+ repeat ;

: CONT? ( n -- bool ) $C0 and $80 = ;

public
\ The NUL-terminated WTF-8 at src as NUL-terminated UTF-16 in dst's cap units,
\ at least 1: 0, or EINVAL for malformed WTF-8, ENAMETOOLONG when it does not fit.
: >WIDE-CAP ( ^u8 ^u8 n -- n ) {: src:^ dst:^ cap :}
   src dup ZLEN >str  dst cap 1- 2 * SPAN:MAKE
   [: UTF16:WTF8>LE ;] catch {: len rc:n :}
   rc UTF16:E-UTF8 = if EINVAL exit then
   rc 0<> if rc throw then
   len 0 < if ENAMETOOLONG exit then
   0 dst len + LE:U16! 0 ;

private
\ The path as UTF-16 in dst's WIDE-UNITS.
: >WIDE ( ^u8 ^u8 -- n ) WIDE-UNITS >WIDE-CAP ;

OS-FILE-ABI:DIR-BYTES constant DIR-BYTES
: DIR-BLOCK ( -- ^u8 ) BLOCK OS-FILE-ABI:DIR-BLOCK-OFF + ;
DIR-BYTES 2 / constant DIR-UNITS

\ Whether the units at w, units of them, start with \\?\ or \\.\.
: DEVICE-PREFIX? ( ^u8 n -- bool ) {: w:^ units :}
   units 4 < if false exit then
   w 4 + LE:U16@ {: mark :}
   w LE:U16@ PATH-SEP? w 2 + LE:U16@ PATH-SEP? and
   mark [char] ? = mark [char] . = or and
   w 6 + LE:U16@ PATH-SEP? and ;

\ Whether the UTF-16 path at w starts with the NT form \??\; a shorter path's
\ NUL fails a test.
: NT-PREFIX? ( ^u8 -- bool ) {: w:^ :}
   w LE:U16@ [char] \ =  w 2 + LE:U16@ [char] ? = and
   w 4 + LE:U16@ [char] ? = and  w 6 + LE:U16@ [char] \ = and ;

\ The ASCII text as UTF-16 units at dst.
: UNITS! ( str ^u8 -- ) {: text:str dst:^ :}
   text STR:LEN 0 ?do text STR:DATA i + c@ dst i 2 * + LE:U16! loop ;

\ The full path's n units at DIR-BLOCK's unit 8 made \\?\ in place: their
\ start and units. A share's \\ becomes \\?\UNC\; a device path stays.
: VERBATIM ( n -- ^u8 n ) {: n :}
   DIR-BLOCK 16 + {: r:^ :}
   r n DEVICE-PREFIX? if r n exit then
   r LE:U16@ PATH-SEP? r 2 + LE:U16@ PATH-SEP? and if
      s" \\?\UNC" DIR-BLOCK 4 + UNITS!  DIR-BLOCK 4 + n 6 + exit
   then
   s" \\?\" DIR-BLOCK 8 + UNITS!  DIR-BLOCK 8 + n 4 + ;

\ DIR-BLOCK's n units at unit 8, a full base, joined to the k units at name:
\ none written for k 0; else a separator between unless the base ends in one,
\ then the units unchanged and a NUL. Their units; at least WIDE-UNITS, with
\ nothing written past DIR-BLOCK, when they do not fit.
: JOIN-NAME ( n ^u8 n -- n ) {: n name:^ k :}
   k 0= if n exit then
   DIR-BLOCK 16 + {: r:^ :}
   r n 1- 2 * + LE:U16@ PATH-SEP? if n else
      [char] \ r n 2 * + LE:U16!  n 1+
   then {: at :}
   at k + WIDE-UNITS >= if at k + exit then
   name r at 2 * + k 2 * BYTE-COPY
   0 r at k + 2 * + LE:U16!
   at k + ;

: LETTER? ( n -- bool ) $20 or dup [char] a >= swap [char] z <= and ;

\ Whether the UTF-16 path at w starts with a drive `X:`.
: DRIVE-PATH? ( ^u8 -- bool ) {: w:^ :}
   w LE:U16@ LETTER?  w 2 + LE:U16@ [char] : = and ;

\ The first unit from unit at of the UTF-16 at w that is a separator or its
\ NUL.
: SEG-STOP ( ^u8 n -- n ) {: w:^ at :}
   at begin w over 2 * + LE:U16@ dup 0<> swap PATH-SEP? 0= and while
      1+
   repeat ;

\ The unit past the `\\server\share` that starts the UTF-16 at w and the
\ separator after it.
: SHARE-STOP ( ^u8 -- n ) {: w:^ :}
   w 2 SEG-STOP {: e :}
   w e 2 * + LE:U16@ 0= if e exit then
   w e 1+ SEG-STOP {: f :}
   w f 2 * + LE:U16@ 0<> if f 1+ else f then ;

\ The units of the root that starts the full path at r: `X:` and the separator
\ after it, or a share's `\\server\share` and the separator after it, else 0.
: ROOT-UNITS ( ^u8 -- n ) {: r:^ :}
   r 2 + LE:U16@ [char] : = if
      r 4 + LE:U16@ PATH-SEP? if 3 else 2 then exit
   then
   r LE:U16@ PATH-SEP? r 2 + LE:U16@ PATH-SEP? and if r SHARE-STOP exit then
   0 ;

\ The root `X:\` of the path at w at r, NUL after: its units.
: DRIVE-ROOT ( ^u8 ^u8 -- n ) {: w:^ r:^ :}
   w LE:U16@ r LE:U16!  [char] : r 2 + LE:U16!
   [char] \ r 4 + LE:U16!  0 r 6 + LE:U16!  3 ;

\ Drive X's working directory at r, GetFullPathNameW of the `X:` that starts
\ w alone: its units, 0 or not less than WIDE-UNITS when it answers none.
: DRIVE-BASE ( ^u8 ^u8 -- n ) {: w:^ r:^ :}
   w 4 + LE:U16@ {: kept :}
   0 w 4 + LE:U16!
   w WIDE-UNITS r 0 FULL-PATH
   kept w 4 + LE:U16! ;

\ The `\\server\share\` that starts w at r as given, `/` made `\`, NUL after:
\ its units.
: SHARE-BASE ( ^u8 ^u8 -- n ) {: w:^ r:^ :}
   w SHARE-STOP {: f :}
   f 0 ?do
      w i 2 * + LE:U16@ dup PATH-SEP? if drop [char] \ then
      r i 2 * + LE:U16!
   loop
   0 r f 2 * + LE:U16!  f ;

\ w's base at DIR-BLOCK's unit 8, NUL after, and the unit where w's rest
\ starts, as the path rows' BASE, makes them: for `X:\` that root; for `X:`
\ and a name drive X's working directory; for a share its `\\server\share\`;
\ else the working directory. Its units are 0, or not less than WIDE-UNITS,
\ when Windows answers none.
: PATH-BASE ( ^u8 -- n n ) {: w:^ :}
   DIR-BLOCK 16 + {: r:^ :}
   w DRIVE-PATH? if
      w 4 + LE:U16@ PATH-SEP? if w r DRIVE-ROOT else w r DRIVE-BASE then
      2 exit
   then
   w LE:U16@ PATH-SEP? w 2 + LE:U16@ PATH-SEP? and if
      w r SHARE-BASE dup exit
   then
   WIDE-UNITS r CURRENT-PATH 0 ;

\ The base's units at r of n, above its root's f: only the root for a path w
\ that starts with a separator, else without a `\` ending it.
: BASE-END ( ^u8 ^u8 n n -- n ) {: w:^ r:^ n f :}
   w LE:U16@ PATH-SEP? if f exit then
   n f > r n 1- 2 * + LE:U16@ [char] \ = and if n 1- else n then ;

\ The end of the n units at p without their last segment above unit f: at
\ that segment's `\`, else at f.
: SEG-UP ( ^u8 n n -- n ) {: p:^ n f :}
   n begin dup f > while
      1- p over 2 * + LE:U16@ [char] \ = if exit then
   repeat ;

\ Whether the k units at w's unit at are all dots.
: DOT-SEG? ( ^u8 n n -- bool ) {: w:^ at k :}
   true k 0 ?do w at i + 2 * + LE:U16@ [char] . = and loop ;

\ The k units at w's unit at kept from unit o, after a `\` when units from s
\ are kept before them: the new o.
: KEEP-SEG ( ^u8 n n n n -- n ) {: w:^ s o at k :}
   o s > if [char] \ w o 2 * + LE:U16! o 1+ else o then {: put :}
   w at 2 * + w put 2 * + k 2 * BYTE-COPY
   put k + ;

\ COLLAPSE's step on the segment at w's unit at, the rest from unit s kept to
\ unit o and the base's n units at r above its root's f: the next unit, o and
\ n, and whether a segment follows.
: REST-STEP ( n n n ^u8 n ^u8 n -- n n n bool )
   {: at o n w:^ s r:^ f :}
   w at SEG-STOP {: e :}
   w e 2 * + LE:U16@ 0<> {: more :}
   more if e 1+ else e then  e at - {: next k :}
   k 0= k 1 = w at 1 DOT-SEG? and or if next o n more exit then
   k 2 = w at 2 DOT-SEG? and if
      o s > if next w o s SEG-UP n else next o r n f SEG-UP then more exit
   then
   next w s o at k KEEP-SEG n more ;

\ w's rest from unit s collapsed in place as the path rows' COLLAPSE, does,
\ each `..` with no segment kept before it taking the last segment of the
\ base's n units at r above its root's f: the units kept to and the base's.
: COLLAPSE ( ^u8 n ^u8 n n -- n n ) {: w:^ s r:^ n f :}
   s s n begin w s r f REST-STEP 0= until
   rot drop ;

\ Whether w's rest from unit s to its len units ends in a separator.
: TRAILING? ( ^u8 n n -- bool ) {: w:^ s len :}
   len s > if w len 1- 2 * + LE:U16@ PATH-SEP? else false then ;

\ DIR-BLOCK's n units at unit 8 with a `\` after them unless they end in one:
\ their units; not less than WIDE-UNITS, with nothing written, when they and
\ a NUL do not fit.
: ADD-SEP ( n -- n ) {: n :}
   DIR-BLOCK 16 + {: r:^ :}
   r n 1- 2 * + LE:U16@ [char] \ = if n exit then
   n 1+ WIDE-UNITS >= if n 1+ exit then
   [char] \ r n 2 * + LE:U16!  n 1+ ;

\ The rest of w from unit s, len units in all, collapsed and joined to the
\ base's n units at r above its root's f, NUL after: their units, not less
\ than WIDE-UNITS when they do not fit.
: JOIN-REST ( ^u8 n n ^u8 n n -- n ) {: w:^ s len r:^ n f :}
   w s len TRAILING? {: trail :}
   w s r n f COLLAPSE {: o m :}
   m w s 2 * + o s - JOIN-NAME {: j :}
   j WIDE-UNITS >= if j exit then
   trail if j ADD-SEP else j then {: t :}
   t WIDE-UNITS >= if t exit then
   0 r t 2 * + LE:U16!  t ;

\ w's full path at DIR-BLOCK's unit 8, NUL after, as the path rows' FULL-PATH,
\ builds it: its units, not less than WIDE-UNITS when it does not fit or
\ Windows answers no base.
: FULL-UNITS ( ^u8 n -- n ) {: w:^ len :}
   w PATH-BASE {: got s :}
   got 0= got WIDE-UNITS >= or if WIDE-UNITS exit then
   DIR-BLOCK 16 + {: r:^ :}
   r ROOT-UNITS {: f :}
   w s len r  w r got f BASE-END  f JOIN-REST ;

\ w's UTF-16 path as \\?\ and its full path in DIR-BLOCK, which Win32 takes past
\ MAX_PATH; a device path stays at w, as does the empty path. GetFullPathNameW
\ strips a last component's trailing spaces and dots and an inner one's
\ trailing dot, and makes a reserved name such as NUL, CON or COM1 its device,
\ so it gets no component of the path: the base comes from PATH-BASE and the
\ rest follows it collapsed (JOIN-REST), every component but an empty, `.` or
\ `..` one as given and `/` made `\`, so `a `, `c.` and `a./b` stay themselves
\ and a bare reserved name is an ordinary name, as on Linux. The path rows'
\ FULL-PATH, (src/os/windows-x86-64/rows.f) follows the same rule. Fails when
\ the full path passes WIDE-UNITS with its NUL. 0 or errno.
: >VERBATIM ( ^u8 -- ^u8 n n ) {: w:^ :}
   w WIDE-LEN {: len :}
   len 0= if w 0 0 exit then
   w len DEVICE-PREFIX? if w len 0 exit then
   w len FULL-UNITS {: n :}
   n WIDE-UNITS >= if w 0 ENAMETOOLONG exit then
   n VERBATIM 0 ;

\ NAME_MAX, which NTFS shares: a longer component is POSIX's ENAMETOOLONG,
\ where CreateFileW answers ERROR_INVALID_NAME.
255 constant NAME-MAX

\ The unit where the UTF-16 path at w's first component past NAME-MAX units
\ starts, or -1; `X:` and a name name it in drive X's working directory, so the
\ count starts past the drive.
: LONG-AT ( ^u8 -- n )
   {: w:^ :}
   w LE:U16@ LETTER?  w 2 + LE:U16@ [char] : = and  if 2 else 0 then {: from :}
   0 w WIDE-LEN from ?do
      w i 2 * + LE:U16@ PATH-SEP? if drop 0 else 1+ then
      dup NAME-MAX > if drop i NAME-MAX - unloop exit then
   loop
   drop -1 ;

\ The path as UTF-16 in dst's WIDE-UNITS, as >WIDE makes it: 0 or errno,
\ ENAMETOOLONG for a component past NAME-MAX units.
: >WIDE-NAMES ( ^u8 ^u8 -- n ) {: path:^ dst:^ :}
   path dst >WIDE {: bad :}
   bad 0<> if bad exit then
   dst LONG-AT 0 < if 0 else ENAMETOOLONG then ;

public
\ The n UTF-16 units at src as WTF-8 in dst's cap bytes, unterminated: their
\ length, or -1 when they do not fit.
: WIDE> ( ^u8 n ^u8 n -- n ) {: src:^ units dst:^ cap :}
   src units 2 * >str  dst cap SPAN:MAKE UTF16:LE>WTF8 ;

private
\ OPEN's flags: Habu's portable open bits, with Darwin's numbers for the
\ rest.
3 constant O-ACCMODE
1 constant O-WRONLY
2 constant O-RDWR
$8 constant O-APPEND
$200 constant O-CREAT
$400 constant O-TRUNC
$800 constant O-EXCL
$100 constant O-NOFOLLOW
$100000 constant O-DIRECTORY
$40000000 constant O-SEARCH

public
\ AT_FDCWD, AT_SYMLINK_NOFOLLOW and AT_REMOVEDIR in Linux's numbers.
-100 constant AT-CWD
$100 constant AT-NOFOLLOW
$200 constant AT-REMOVEDIR
\ O_WRONLY|O_CREAT|O_EXCL and O_RDWR|O_CREAT|O_EXCL.
$A01 constant EXCL-WRITE-FLAGS
$A02 constant EXCL-RDWR-FLAGS
\ O_WRONLY|O_CREAT|O_EXCL: a handle is never inherited, so no O_CLOEXEC.
$A01 constant CREATE-NEW-FLAGS
\ O_RDWR|O_NOFOLLOW.
$102 constant RDWR-NOFOLLOW-FLAGS
\ O_RDONLY|O_DIRECTORY|O_NOFOLLOW.
$100100 constant OPEN-DIR-FLAGS
\ OPEN-DIR-FLAGS with O_SEARCH: the directory only names later calls' files.
$40100100 constant SEARCH-DIR-FLAGS
\ SEARCH-DIR-FLAGS without O_NOFOLLOW, so every link is followed.
$40100000 constant FOLLOW-DIR-FLAGS
\ O_RDONLY|O_NOFOLLOW: a link is ELOOP.
$100 constant READ-NOFOLLOW-FLAGS

private
$80000000 constant GENERIC-READ
$40000000 constant GENERIC-WRITE
\ FILE_GENERIC_WRITE less FILE_WRITE_DATA: every write lands at the end.
$120114 constant APPEND-WRITE
$80 constant FILE-READ-ATTRIBUTES
$100 constant FILE-WRITE-ATTRIBUTES
$2 constant FILE-WRITE-DATA              \ FILE_ADD_FILE on a directory
\ FILE_SHARE_READ|WRITE|DELETE: a held file or directory may be renamed or
\ removed, as on Linux.
7 constant SHARE-ALL
1 constant CREATE-NEW
2 constant CREATE-ALWAYS
3 constant OPEN-EXISTING
4 constant OPEN-ALWAYS
5 constant TRUNCATE-EXISTING
$80 constant ATTR-NORMAL
\ FILE_FLAG_BACKUP_SEMANTICS, without which a directory does not open.
$02000000 constant BACKUP-SEMANTICS
\ FILE_FLAG_OPEN_REPARSE_POINT, the same bit as NtCreateFile's
\ FILE_OPEN_REPARSE_POINT.
$00200000 constant OPEN-REPARSE
-1 constant INVALID-HANDLE
1 constant ATTR-READONLY
$10 constant ATTR-DIRECTORY
$400 constant ATTR-REPARSE
\ A reparse tag with this bit names another file: a symbolic link or a
\ junction.
$20000000 constant NAME-SURROGATE
9 constant ATTRIBUTE-TAG-INFO

: ACCESS-OF ( n -- n ) {: flags :}
   flags O-SEARCH and 0<> if FILE-READ-ATTRIBUTES exit then
   flags O-APPEND and 0<> if APPEND-WRITE else GENERIC-WRITE then {: write :}
   flags O-ACCMODE and
   case
      O-WRONLY of write endof
      O-RDWR of GENERIC-READ write or endof
      GENERIC-READ swap
   endcase ;

: DISPOSITION-OF ( n -- n ) {: flags :}
   flags O-CREAT and 0<> if
      flags O-EXCL and 0<> if CREATE-NEW exit then
      flags O-TRUNC and 0<> if CREATE-ALWAYS exit then
      OPEN-ALWAYS exit
   then
   flags O-TRUNC and 0<> if TRUNCATE-EXISTING else OPEN-EXISTING then ;

\ NtCreateFile's dispositions.
1 constant NT-OPEN
2 constant NT-CREATE
3 constant NT-OPEN-IF
4 constant NT-OVERWRITE
5 constant NT-OVERWRITE-IF

: NT-DISPOSITION-OF ( n -- n ) {: flags :}
   flags O-CREAT and 0<> if
      flags O-EXCL and 0<> if NT-CREATE exit then
      flags O-TRUNC and 0<> if NT-OVERWRITE-IF exit then
      NT-OPEN-IF exit
   then
   flags O-TRUNC and 0<> if NT-OVERWRITE else NT-OPEN then ;

\ S_IWUSR: a file created with a mode that lacks it is read-only.
$80 constant OWNER-WRITE

: CREATE-ATTRIBUTES ( n -- n )
   OWNER-WRITE and 0<> if ATTR-NORMAL else ATTR-READONLY then ;

: REPARSE-OF ( n -- n ) O-NOFOLLOW and 0<> if OPEN-REPARSE else 0 then ;

: ATTRIBUTES-OF ( n n -- n ) {: flags mode :}
   flags O-CREAT and 0<> if mode CREATE-ATTRIBUTES else BACKUP-SEMANTICS then
   flags REPARSE-OF or ;

\ NtCreateFile's FILE_DIRECTORY_FILE and FILE_NON_DIRECTORY_FILE.
$1 constant DIRECTORY-FILE
$40 constant NON-DIRECTORY-FILE

\ Whether Linux's open of a directory with these flags fails EISDIR: it
\ writes, creates or truncates.
: EISDIR-FLAGS? ( n -- bool ) {: flags :}
   flags O-ACCMODE and 0<> flags O-CREAT O-TRUNC or and 0<> or ;

\ NtCreateFile's options for OPEN's flags.
: OPTIONS-OF ( n -- n ) {: flags :}
   flags O-DIRECTORY and 0<> if DIRECTORY-FILE
   else flags EISDIR-FLAGS? if NON-DIRECTORY-FILE else 0 then then
   flags REPARSE-OF or ;

\ FILE_ATTRIBUTE_TAG_INFO: the attributes at 0, the reparse tag at 4.
: TAG ( -- ^u8 ) BLOCK OS-FILE-ABI:TAG-OFF + ;

: TAG@ ( n -- bool )
   ATTRIBUTE-TAG-INFO TAG OS-FILE-ABI:TAG-BYTES FILE-INFO-EX 0<> ;

\ Whether a file of these attributes and reparse tag is a link.
: LINK-TAG? ( n n -- bool ) {: attrs tag :}
   attrs ATTR-REPARSE and 0<> tag NAME-SURROGATE and 0<> and ;

\ Whether TAG holds a link.
: LINK? ( -- bool ) TAG LE:U32@ TAG 4 + LE:U32@ LINK-TAG? ;

\ The handle's errno: a failed TAG@'s; ENOTDIR for a directory open of a link or
\ non-directory, as Linux answers before ELOOP; ELOOP for another link; else 0.
: OPENED-ERRNO ( n n -- n ) {: h flags :}
   flags O-NOFOLLOW O-DIRECTORY or and 0= if 0 exit then
   h TAG@ 0= if FAILED nip exit then
   flags O-DIRECTORY and 0<>
   LINK? TAG LE:U32@ ATTR-DIRECTORY and 0= or and if ENOTDIR exit then
   flags O-NOFOLLOW and 0<> LINK? and if ELOOP exit then
   0 ;

\ The handle h opened with flags, or -1 and OPENED-ERRNO's errno, h closed.
: OPEN-CHECKED ( n n -- n n ) {: h flags :}
   h flags OPENED-ERRNO {: e :}
   e 0<> if h CLOSE-HANDLE drop -1 e exit then
   h 0 ;

3 constant ERROR-PATH-NOT-FOUND
267 constant ERROR-DIRECTORY

\ ENOTDIR when the wide path w's deepest existing ancestor is no directory,
\ else ENOENT; it cuts w.
: ANCESTOR-ERRNO ( ^u8 -- n ) {: w:^ :}
   w WIDE-LEN
   begin dup 0 > while
      1- dup 2 * w + dup LE:U16@ dup [char] / = swap [char] \ = or if
         0 swap LE:U16!
         w FILE-ATTRS dup -1 <> if
            nip ATTR-DIRECTORY and 0<> if ENOENT else ENOTDIR then exit
         then
         drop
      else drop then
   repeat
   drop ENOENT ;

\ FAILED for code from a call on the wide path w, which it may cut.
: PATH-FAILED ( n ^u8 -- n n ) {: code w:^ :}
   code ERROR-PATH-NOT-FOUND <> if -1 code WIN>ERRNO exit then
   -1 w ANCESTOR-ERRNO ;

\ Whether the wide path w is a directory; a link answers by its own attributes.
: DIR? ( ^u8 -- bool )
   FILE-ATTRS dup -1 <> swap ATTR-DIRECTORY and 0<> and ;

\ The wide path w opened for its attributes, links followed: a handle or
\ INVALID-HANDLE.
: ATTR-HANDLE ( ^u8 -- n )
   FILE-READ-ATTRIBUTES SHARE-ALL 0 OPEN-EXISTING
   BACKUP-SEMANTICS 0 CREATE-FILE ;

\ Whether the handle h names a directory.
: HANDLE-DIR? ( n -- bool )
   TAG@ TAG LE:U32@ ATTR-DIRECTORY and 0<> and ;

\ The errno of a component past NAME-MAX under the prefix src, by h,
\ src's ATTR-HANDLE, which it closes; a failed open may cut src.
: PREFIX-ERRNO ( ^u8 n -- n )
   {: src:^ h :}
   h INVALID-HANDLE = if FFI:ERRNO src PATH-FAILED nip exit then
   h HANDLE-DIR?  h CLOSE-HANDLE drop
   if ENAMETOOLONG else ENOTDIR then ;

\ Linux's errno for the wide path w, cut at unit at, whose component there
\ passes NAME-MAX: Linux's walk, links followed, fails first on the prefix.
: LONG-ERRNO ( ^u8 n -- n )
   {: w:^ at :}
   at 0= if ENAMETOOLONG exit then
   0 w at 2 * + LE:U16!
   w >VERBATIM {: src:^ units long :}
   long 0<> if long exit then
   src ATTR-HANDLE {: h :}
   \ A file link opened with a trailing separator answers ERROR_DIRECTORY
   \ whatever it resolves to, so the prefix opens again without it.
   h INVALID-HANDLE = FFI:ERRNO ERROR-DIRECTORY = and if
      0 src units 1- 2 * + LE:U16!
      src src ATTR-HANDLE PREFIX-ERRNO exit
   then
   src h PREFIX-ERRNO ;

\ The path in dst's WIDE-UNITS as >VERBATIM makes it, an NT \??\ first made
\ \\?\, which Win32 maps to the same object and path rules know. 0 or errno.
: >WIDE-PATH ( ^u8 ^u8 -- n ) {: path:^ dst:^ :}
   path dst >WIDE {: bad :}
   bad 0<> if bad exit then
   dst NT-PREFIX? if [char] \ dst 2 + LE:U16! then
   dst LONG-AT {: at :}
   at 0 >= if dst at LONG-ERRNO exit then
   dst >VERBATIM {: src:^ units long :}
   long 0<> if long exit then
   src dst = if 0 exit then
   units WIDE-UNITS >= if ENAMETOOLONG exit then
   src dst units 1+ 2 * BYTE-COPY 0 ;

: OPEN-WIDE ( n n -- n n ) {: flags mode :}
   WIDE-A flags ACCESS-OF SHARE-ALL 0 flags DISPOSITION-OF
   flags mode ATTRIBUTES-OF 0 CREATE-FILE {: h :}
   h INVALID-HANDLE = if FFI:ERRNO WIDE-A PATH-FAILED exit then
   h flags OPEN-CHECKED ;

\ `.` or a drive alone such as `C:`: CreateFileW opens a working directory by
\ its path, so a reparse flag would open the link that path may end in.
: CWD-PATH? ( ^u8 -- bool ) {: path:^ :}
   path c@ {: c :}
   c 0= if false exit then
   path 1+ c@ {: next :}
   c [char] . = next 0= and if true exit then
   c LETTER? next [char] : = and 0= if false exit then
   path 2 + c@ 0= ;

: OPEN-CORE ( ^u8 n n -- n n ) {: path:^ flags mode :}
   path WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad exit then
   path CWD-PATH? if flags O-NOFOLLOW invert and else flags then
   mode OPEN-WIDE ;

\ The handles NONBLOCK! has marked or cleared, each with its mark in MARKS: 1
\ while marked non-blocking; and in RECS its write record, none before its
\ first marked WRITE.
DYNAMIC-BUFFER HELD n
DYNAMIC-BUFFER MARKS n
DYNAMIC-BUFFER RECS nullable<u8>
variable HELD-COUNT
\ An SRWLOCK, zero when free: any task may use or close a handle another
\ made, so every access to the table holds it.
1 cells SCRATCH-BUFFER: TABLE-LOCK

\ SRWLOCK is not recursive: no body calls a word that runs LOCKED.
: LOCKED ( R [ R -- S ] -- S )
   TABLE-LOCK SRW-LOCK  [: TABLE-LOCK SRW-UNLOCK ;] finally ;

\ The words up to MARKED? run holding TABLE-LOCK.
\ The handle's index in HELD, or -1.
: HELD-AT ( n -- n ) {: h :}
   HELD-COUNT @ 0 ?do i HELD @ h = if i unloop exit then loop -1 ;

\ The handle's index in HELD, adding it unmarked when absent.
: TABLE-ADD ( n -- n ) {: h :}
   h HELD-AT dup 0 >= if exit then drop
   HELD-COUNT @ {: at :}
   at 1+ HELD-RESERVE  at 1+ MARKS-RESERVE  at 1+ RECS-RESERVE
   h at HELD !  0 at MARKS !  NULLABLE:NONE at RECS !
   at 1+ HELD-COUNT !
   at ;

\ Drops the handle, the last entry taking its place: its write record.
: TABLE-DROP ( n -- nullable<u8> ) HELD-AT {: at :}
   at 0 < if NULLABLE:NONE exit then
   at RECS @ {: rec :}
   HELD-COUNT @ 1- {: last :}
   last HELD @ at HELD !  last MARKS @ at MARKS !
   last RECS @ at RECS !
   last HELD-COUNT !  rec ;

: TABLE-MARKED? ( n -- bool ) HELD-AT {: at :}
   at 0 < if false exit then
   at MARKS @ 0<> ;

: TABLE-MARK! ( n bool -- ) {: h on:bool :}
   on if 1 else 0 then h TABLE-ADD MARKS ! ;

: MARKED? ( n -- bool ) [: TABLE-MARKED? ;] LOCKED ;
: MARK! ( n bool -- ) [: TABLE-MARK! ;] LOCKED ;

public
: OPEN ( ^u8 n n -- n ) OPEN-CORE ROW ;
: OPEN-RD ( ^u8 -- n ) 0 0 OPEN ;
: OPEN-ERRNO ( ^u8 n n -- n ) OPEN-CORE LIBC ;
\ The null device's path, NUL-terminated: its device path, since a bare NUL is
\ an ordinary name as on Linux (>VERBATIM).
: NULL-PATH ( -- str ) s\" \\\\.\\NUL\z" ;

\ flock(2)'s operations in its numbers.
1 constant LOCK-SH
2 constant LOCK-EX
4 constant LOCK-NB
8 constant LOCK-UN

\ The HANDLE descriptor n names: 0, 1 and 2 name this process's standard
\ input, output and error, 0 when it has none; any other value is itself.
: HANDLE-OF ( n -- n ) {: v :}
   v 0 < v 2 > or if v exit then
   -10 v - STD-HANDLE {: h :}
   h -1 = if 0 else h then ;

private
\ ReadFile and WriteFile count in a DWORD; a longer span is a short transfer.
$7FFFFFFF constant IO-MAX
\ The DWORD ReadFile and WriteFile answer the bytes moved in.
: GOT ( -- ^u8 ) BLOCK OS-FILE-ABI:GOT-OFF + ;
: IOSB ( -- ^u8 ) BLOCK OS-FILE-ABI:IOSB-OFF + ;
\ BY_HANDLE_FILE_INFORMATION, or another answer of at most its 52 bytes.
: INFO ( -- ^u8 ) BLOCK OS-FILE-ABI:INFO-OFF + ;

public
\ Whether the handle was opened for overlapped I/O, which a zero-byte read
\ waits on.
: OVERLAPPED? ( n -- bool ) {: h :}
   h IOSB GOT 4 OS-FILE-ABI:FILE-MODE-INFO QUERY-FILE 0=
   GOT LE:U32@ OS-FILE-ABI:MODE-SYNCHRONOUS and 0= and ;

private
: MOVED ( bool -- n n ) OUTCOME dup 0= if nip GOT LE:U32@ swap then ;

109 constant ERROR-BROKEN-PIPE
232 constant ERROR-NO-DATA
995 constant ERROR-OPERATION-ABORTED
5 constant ERROR-ACCESS-DENIED

\ ReadFile's outcome: a pipe whose writer is gone is at end of file, and an
\ empty synchronous pipe end in PIPE_NOWAIT answers EAGAIN.
: READ-OUTCOME ( bool -- n n )
   dup 0= FFI:ERRNO ERROR-BROKEN-PIPE = and if drop 0 0 exit then
   dup 0= FFI:ERRNO ERROR-NO-DATA = and if drop -1 EAGAIN exit then
   MOVED ;

: ZERO ( ^u8 n -- ) {: buf:^ len :} len 0 ?do 0 buf i + c! loop ;

OS-FILE-ABI:OVL-BYTES constant OVL-BYTES

public
\ ovl zeroed with a new manual-reset event: false when Windows made none. Its
\ offsets stay 0, which a pipe ignores.
: OVL-OPEN ( ^u8 -- bool ) {: ovl:^ :}
   ovl OVL-BYTES ZERO
   0 1 0 0 CREATE-EVENT {: ev :}
   ev ovl OS-FILE-ABI:OVL-EVENT + LE:U64!
   ev 0<> ;

private
: OVL-EVENT@ ( ^u8 -- n ) OS-FILE-ABI:OVL-EVENT + LE:U64@ ;

public
: OVL-CLOSE ( ^u8 -- ) {: ovl:^ :}
   ovl OVL-EVENT@ CLOSE-HANDLE drop
   0 ovl OS-FILE-ABI:OVL-EVENT + LE:U64! ;

\ Cancels handle n's read on the OVERLAPPED and waits for it to end, so the
\ OVERLAPPED is free.
: OVL-CANCEL ( n ^u8 -- ) {: h ovl:^ :}
   h ovl PTR>N CANCEL-IO drop
   h ovl PTR>N GOT 1 IO-RESULT drop ;

private
: IO-OVL ( -- ^u8 ) BLOCK OS-FILE-ABI:IO-OVL-OFF + ;

\ A cancelled transfer's answer: the bytes it moved first, or EAGAIN.
: CANCELLED ( -- n n )
   GOT LE:U32@ {: moved :}
   moved 0<> if moved 0 else -1 EAGAIN then ;

\ The transfer pending on IO-OVL, waited for, its success read by outcome;
\ a marked handle's is cancelled first, so one that would wait answers
\ CANCELLED.
: FINISH ( n [ bool -- n n ] -- n n ) {: h outcome :}
   h MARKED? if h IO-OVL PTR>N CANCEL-IO drop then
   h IO-OVL PTR>N GOT 1 IO-RESULT 0<> {: ok :}
   ok 0= FFI:ERRNO ERROR-OPERATION-ABORTED = and if CANCELLED exit then
   ok outcome execute ;

\ The ReadFile or WriteFile start makes on the overlapped handle, with
\ IO-OVL, finished: its success read by outcome.
: TRANSFER ( n ^u8 n [ n ^u8 n -- bool ] [ bool -- n n ] -- n n )
   {: h buf:^ len start outcome :}
   IO-OVL OVL-OPEN 0= if FAILED exit then
   h buf len start execute FFI:ERRNO OS-FILE-ABI:ERROR-IO-PENDING = or
   if h outcome FINISH else false outcome execute then
   IO-OVL OVL-CLOSE ;

public
: READ ( n SPAN:span<u8> -- n ) SPAN:$ {: fd buf:str :}
   fd HANDLE-OF {: h :}
   buf STR:DATA buf STR:LEN IO-MAX min {: data:^ len :}
   h OVERLAPPED? if
      h data len [: GOT IO-OVL PTR>N READ-FILE 0<> ;]
      [: READ-OUTCOME ;] TRANSFER ROW exit
   then
   h data len GOT 0 READ-FILE 0<> READ-OUTCOME ROW ;

private
\ Linux's 64 KiB of pipe buffer.
65536 constant PIPE-BYTES

\ A write record's states.
0 constant IDLE
1 constant IN-FLIGHT
2 constant BROKEN
3 constant CLOSING

\ A write record: its OVERLAPPED, state, the DWORD its write moved, the thread
\ pool's wait, the next CLOSING record, the room estimate, its WRITE-ABI
\ frame, then the buffer.
OVL-BYTES constant STATE-OFF
STATE-OFF 1 cells + constant MOVED-OFF
MOVED-OFF 1 cells + constant WAIT-OFF
WAIT-OFF 1 cells + constant LINK-OFF
LINK-OFF 1 cells + constant ROOM-OFF
ROOM-OFF 1 cells + constant FRAME-OFF
FRAME-OFF WRITE-ABI:BYTES + constant BUF-OFF
BUF-OFF PIPE-BYTES + constant REC-BYTES

CAST: >LINK ( ^n -- ^nullable<u8> )
: REC-STATE ( ^u8 -- ^n ) STATE-OFF + cell-view ;
: REC-MOVED ( ^u8 -- ^u8 ) MOVED-OFF + ;
: REC-WAIT ( ^u8 -- ^u8 ) WAIT-OFF + ;
\ The next CLOSING record.
: REC-NEXT ( ^u8 -- ^nullable<u8> ) LINK-OFF + cell-view >LINK ;
\ The room estimate, at most the bytes the pipe has room for: the reader only
\ raises the room, and every write lowers the estimate or empties it.
: REC-ROOM ( ^u8 -- ^n ) ROOM-OFF + cell-view ;
: REC-BUF ( ^u8 -- ^u8 ) BUF-OFF + ;
\ The frame's cell at a WRITE-ABI offset.
: REC-FRAME ( ^u8 n -- ^u8 ) FRAME-OFF + + ;

$1000 constant MEM-COMMIT
$2000 constant MEM-RESERVE
$8000 constant MEM-RELEASE
4 constant PAGE-READWRITE
996 constant ERROR-IO-INCOMPLETE
$FFFFFFFF constant INFINITE
8 constant WT-EXECUTE-ONLY-ONCE
$80 constant WT-EXECUTE-IN-PERSISTENT-THREAD
\ The first CLOSING record, each linking the next.
TYPED-VARIABLE CLOSINGS nullable<u8> SCRATCH-ONLY

\ The address VirtualAlloc answered, as the pointer of the pages it made.
CAST: MAPPED>PTR ( n -- ^u8 )

\ None and the errno, the record's pages released.
: UNMAPPED ( ^u8 n -- nullable<u8> n ) {: rec:^ e :}
   rec 0 MEM-RELEASE VIRTUAL-FREE drop  NULLABLE:NONE e ;

\ A new IDLE write record and 0, or none and the errno. It is
\ VirtualAlloc's own pages, which nothing moves while a write is in flight.
\ Its frame's DONE is an auto-reset event and its data, moved and OVERLAPPED
\ cells are the record's own.
: REC-ALLOC ( -- nullable<u8> n )
   0 REC-BYTES MEM-COMMIT MEM-RESERVE or PAGE-READWRITE VIRTUAL-ALLOC
   {: at :}
   at 0= if FAILED nip NULLABLE:NONE swap exit then
   at MAPPED>PTR {: rec:^ :}
   rec OVL-OPEN 0= if rec FAILED nip UNMAPPED exit then
   0 0 0 0 CREATE-EVENT {: done :}
   done 0= if FAILED nip {: e :} rec OVL-CLOSE  rec e UNMAPPED exit then
   done rec WRITE-ABI:DONE-OFF REC-FRAME LE:U64!
   rec REC-BUF PTR>N rec WRITE-ABI:DATA-OFF REC-FRAME LE:U64!
   rec REC-MOVED PTR>N rec WRITE-ABI:MOVED-OFF REC-FRAME LE:U64!
   rec PTR>N rec WRITE-ABI:OVL-OFF REC-FRAME LE:U64!
   IDLE rec REC-STATE !  0 rec REC-ROOM !  rec NULLABLE:SOME 0 ;

: REC-FREE ( ^u8 -- ) {: rec:^ :}
   rec WRITE-ABI:DONE-OFF REC-FRAME LE:U64@ CLOSE-HANDLE drop
   rec OVL-CLOSE  rec 0 MEM-RELEASE VIRTUAL-FREE drop ;

\ An IN-FLIGHT write observed without waiting.
: REC-OBSERVE ( n ^u8 -- ) {: h rec:^ :}
   rec REC-STATE @ IN-FLIGHT <> if exit then
   h rec PTR>N rec REC-MOVED 0 IO-RESULT 0<>
   if IDLE rec REC-STATE ! exit then
   FFI:ERRNO ERROR-IO-INCOMPLETE = if exit then
   BROKEN rec REC-STATE ! ;

: REC-AWAIT ( n ^u8 -- ) {: h rec:^ :}
   h rec PTR>N rec REC-MOVED 1 IO-RESULT drop ;

\ A record's failed write of Windows error cause: -1 and the errno, EPIPE
\ making the record BROKEN.
: REC-FAILED ( ^u8 n -- n n ) {: rec:^ cause :}
   -1 cause WIN>ERRNO dup EPIPE = if BROKEN rec REC-STATE ! then ;

\ An IDLE record's pool write: the bytes it took and 0, or -1 and the errno.
\ The caller's TABLE-LOCK spans WriteFile's return, never the write's end.
: REC-START ( n ^u8 ^u8 n -- n n ) {: h rec:^ data:^ len :}
   0 rec REC-ROOM !
   len PIPE-BYTES min {: take :}
   data rec REC-BUF take BYTE-COPY
   h rec WRITE-ABI:HANDLE-OFF REC-FRAME LE:U64!
   take rec WRITE-ABI:LEN-OFF REC-FRAME LE:U64!
   write-entry rec FRAME-OFF + WT-EXECUTE-IN-PERSISTENT-THREAD QUEUE-WORK 0=
   if FAILED exit then
   1 rec WRITE-ABI:DONE-OFF REC-FRAME PTR>N 0 INFINITE WAIT-ANY drop
   rec WRITE-ABI:ANSWER-OFF REC-FRAME LE:U64@ 0<>
   if rec REC-MOVED LE:U32@ 0 exit then
   rec WRITE-ABI:CAUSE-OFF REC-FRAME LE:U64@ {: cause :}
   cause OS-FILE-ABI:ERROR-IO-PENDING <> if rec cause REC-FAILED exit then
   IN-FLIGHT rec REC-STATE !  take 0 ;

\ An IDLE record's write of bytes the room estimate holds, on this thread: the
\ bytes moved and 0, or -1 and the errno. TABLE-LOCK spans the write's end.
: REC-INLINE ( n ^u8 ^u8 n -- n n ) {: h rec:^ data:^ len :}
   h data len rec REC-MOVED rec PTR>N WRITE-FILE 0= if
      FFI:ERRNO OS-FILE-ABI:ERROR-IO-PENDING <> if rec FFI:ERRNO REC-FAILED exit then
      0 rec REC-ROOM !
   then
   h rec PTR>N rec REC-MOVED 1 IO-RESULT
   0= if rec FFI:ERRNO REC-FAILED exit then
   rec REC-MOVED LE:U32@ {: moved :}
   rec REC-ROOM @ moved - 0 max rec REC-ROOM !  moved 0 ;

24 constant PIPE-LOCAL-INFO             \ FilePipeLocalInformation
40 constant PIPE-LOCAL-BYTES
28 constant WRITE-QUOTA-OFF             \ its WriteQuotaAvailable, a ULONG

\ A lower bound on the bytes a write to h takes without waiting; 0 when
\ Windows does not answer, as for a file.
: WRITE-QUOTA ( n -- n )
   IOSB INFO PIPE-LOCAL-BYTES PIPE-LOCAL-INFO QUERY-FILE 0<>
   if 0 exit then
   INFO WRITE-QUOTA-OFF + LE:U32@ ;

\ The bytes of len an IDLE record writes inline: all when the room estimate,
\ refreshed from the write quota when short, holds them, else 0.
: REC-FIT ( n ^u8 n -- n ) {: h rec:^ len :}
   len rec REC-ROOM @ <= if len exit then
   h WRITE-QUOTA {: quota :}
   quota rec REC-ROOM !  len quota <= if len else 0 then ;

\ The words up to REAP run holding TABLE-LOCK.
\ Whether close-entry has run: REC-START's wait takes write-entry's set of DONE.
: REC-CLOSED? ( ^u8 -- bool )
   1 swap WRITE-ABI:DONE-OFF REC-FRAME PTR>N 0 0 WAIT-ANY 0= ;

\ The CLOSING record rec at link, unlinked and freed once its wait's callback
\ has closed the handle: the next link.
: REAP-AT ( ^nullable<u8> ^u8 -- ^nullable<u8> ) {: link:^ rec:^ :}
   rec REC-CLOSED? 0= if rec REC-NEXT exit then
   rec REC-NEXT @ link !
   rec REC-WAIT LE:U64@ UNREGISTER-WAIT drop
   rec REC-FREE  link ;

\ The next link and true, or link and false at the list's end.
: REAP-NEXT ( ^nullable<u8> -- ^nullable<u8> bool ) {: link:^ :}
   link link @ MATCH nullable
      none OF false ENDOF
      some OF REAP-AT true ENDOF
   ;MATCH ;

: TABLE-REAP ( -- )
   CLOSINGS begin REAP-NEXT 0= until drop ;

\ The record's state, observed.
: OBSERVED-STATE ( n ^u8 -- n ) {: h rec:^ :}
   h rec REC-OBSERVE  rec REC-STATE @ ;

\ The handle's record, observed, and its state; none and IDLE for none.
: TABLE-OBSERVED ( n -- nullable<u8> n ) {: h :}
   h HELD-AT {: at :}
   at 0 < if NULLABLE:NONE IDLE exit then
   at RECS @ dup MATCH nullable
      none OF IDLE ENDOF
      some OF h swap OBSERVED-STATE ENDOF
   ;MATCH ;

\ Whether the handle's record is BROKEN.
: TABLE-BROKEN? ( n -- bool ) TABLE-OBSERVED nip BROKEN = ;

\ TABLE-OBSERVED for an unmarked write, which the room estimate cannot see.
: TABLE-UNMARKED ( n -- nullable<u8> n ) TABLE-OBSERVED {: rec state :}
   rec MATCH nullable
      none OF ENDOF
      some OF 0 swap REC-ROOM ! ENDOF
   ;MATCH  rec state ;

\ Empties the estimate in the start's hold, so no quota refresh falls between.
: UNMARKED-START ( n ^u8 n -- bool ) {: h data:^ len :}
   h TABLE-UNMARKED drop drop
   h data len GOT IO-OVL PTR>N WRITE-FILE 0<> ;

\ The handle's record, made at its first marked WRITE, and 0; or none and
\ the errno.
: TABLE-REC ( n -- nullable<u8> n ) HELD-AT {: at :}
   at 0 < if NULLABLE:NONE EBADF exit then
   at RECS @ dup MATCH nullable
      none OF drop REC-ALLOC over at RECS ! ENDOF
      some OF drop 0 ENDOF
   ;MATCH ;

\ The write through the handle's record.
: REC-WRITE ( n ^u8 ^u8 n -- n n ) {: h rec:^ data:^ len :}
   rec REC-STATE @ IN-FLIGHT = if -1 EAGAIN exit then
   h rec len REC-FIT {: fit :}
   fit 0 > if h rec data fit REC-INLINE exit then
   h rec data len REC-START ;

: TABLE-WRITE ( n ^u8 n -- n n ) {: h data:^ len :}
   h TABLE-BROKEN? if -1 EPIPE exit then
   h TABLE-REC {: rec e :}
   rec MATCH nullable
      none OF -1 e ENDOF
      some OF h swap data len REC-WRITE ENDOF
   ;MATCH ;

\ The event of the handle's write in flight, or 0, and whether its record
\ is BROKEN.
: TABLE-EVENT ( n -- n bool )
   TABLE-OBSERVED {: rec state :}
   state IN-FLIGHT <> if 0 state BROKEN = exit then
   rec MATCH nullable
      none OF 0 ENDOF
      some OF OVL-EVENT@ ENDOF
   ;MATCH  false ;

\ Makes the IN-FLIGHT record CLOSING, a thread-pool wait running close-entry
\ on the frame when its write ends: false when Windows made no wait.
: REC-CLOSING ( n ^u8 -- bool ) {: h rec:^ :}
   h rec WRITE-ABI:HANDLE-OFF REC-FRAME LE:U64!
   rec REC-WAIT rec OVL-EVENT@ close-entry rec FRAME-OFF + PTR>N
   INFINITE WT-EXECUTE-ONLY-ONCE REGISTER-WAIT 0= if false exit then
   CLOSING rec REC-STATE !
   CLOSINGS @ rec REC-NEXT !  rec NULLABLE:SOME CLOSINGS !  true ;

\ The record out of the table: itself for REC-END, or none once CLOSING, and
\ whether the handle is still to close.
: REC-RELEASE ( n ^u8 -- nullable<u8> bool ) {: h rec:^ :}
   h rec REC-OBSERVE
   rec REC-STATE @ IN-FLIGHT <> if rec NULLABLE:SOME true exit then
   h rec REC-CLOSING if NULLABLE:NONE false else rec NULLABLE:SOME true then ;

\ The handle out of the table: its record for REC-END, or none, and whether
\ the handle is still to close.
: TABLE-RELEASE ( n -- nullable<u8> bool ) {: h :}
   TABLE-REAP
   h TABLE-DROP MATCH nullable
      none OF NULLABLE:NONE true ENDOF
      some OF h swap REC-RELEASE ENDOF
   ;MATCH ;

: REAP ( -- ) [: TABLE-REAP ;] LOCKED ;
: WRITE-EVENT ( n -- n ) [: TABLE-EVENT drop ;] LOCKED ;

\ Waits for the write in flight of an observed record.
: AWAIT-OBSERVED ( n nullable<u8> n -- ) {: h rec state :}
   state IN-FLIGHT <> if exit then
   rec MATCH nullable
      none OF ENDOF
      some OF h swap REC-AWAIT ENDOF
   ;MATCH ;

\ An unmarked WRITE on an overlapped handle: its record's write in flight
\ is waited for, and one that failed answers EPIPE.
: WAITED-WRITE ( n ^u8 n -- n n ) {: h data:^ len :}
   h h [: TABLE-UNMARKED ;] LOCKED AWAIT-OBSERVED
   h [: TABLE-BROKEN? ;] LOCKED if -1 EPIPE exit then
   h data len [: [: UNMARKED-START ;] LOCKED ;] [: MOVED ;] TRANSFER ;

\ Frees a record out of the table once its write ends.
: REC-END ( n ^u8 -- ) {: h rec:^ :}
   rec REC-STATE @ IN-FLIGHT = if h rec REC-AWAIT then
   rec REC-FREE ;

\ Whether the handle is still to close.
: RELEASE ( n -- bool ) {: h :}
   h [: TABLE-RELEASE ;] LOCKED {: rec open:bool :}
   rec MATCH nullable
      none OF ENDOF
      some OF h swap REC-END ENDOF
   ;MATCH  open ;

\ PIPE_BUF: write(2) keeps a pipe write of at most this many bytes whole.
4096 constant PIPE-BUF

: SYNC-WRITE ( n ^u8 n -- n n ) {: h data:^ len :}
   h data len GOT 0 WRITE-FILE 0<> MOVED ;

\ A write that moved none: over PIPE-BUF bytes it takes what fits in the
\ pipe's room, as write(2) does; else, or when none moves, EAGAIN.
: FIT-WRITE ( n ^u8 n -- n n ) {: h data:^ len :}
   h WRITE-QUOTA {: room :}
   room 0= len PIPE-BUF <= or if -1 EAGAIN exit then
   h data len room min SYNC-WRITE {: rc e :}
   e 0= rc 0= and if -1 EAGAIN exit then
   rc e ;

\ A synchronous pipe end in PIPE_NOWAIT moves none of a write larger than
\ its room.
: WRITE-CORE ( n str -- n n ) {: fd text:str :}
   REAP
   fd HANDLE-OF {: h :}
   text STR:DATA text STR:LEN IO-MAX min {: data:^ len :}
   h MARKED? if h data len [: TABLE-WRITE ;] LOCKED exit then
   h OVERLAPPED? 0= if
      h data len SYNC-WRITE {: rc e :}
      e 0= rc 0= and len 0<> and if h data len FIT-WRITE exit then
      rc e exit
   then
   h data len WAITED-WRITE ;

public
: WRITE ( n str -- n ) WRITE-CORE ROW ;

\ write(2) through libc: a failure's cause is in ERRNO.
: WRITE-ERRNO ( n str -- n ) WRITE-CORE LIBC ;

: CLOSE ( n -- )
   HANDLE-OF dup RELEASE if CLOSE-HANDLE drop else drop then ;
: CLOSE-ERRNO ( n -- n )
   HANDLE-OF dup RELEASE 0= if drop 0 exit then
   CLOSE-HANDLE 0<> OUTCOME LIBC ;

private
-1 constant SELF-PROCESS                \ GetCurrentProcess's pseudo-handle
51 constant PROCESS-HANDLES             \ ProcessHandleInformation
$C0000004 constant LENGTH-MISMATCH      \ STATUS_INFO_LENGTH_MISMATCH
\ PROCESS_HANDLE_SNAPSHOT_INFORMATION (x64): the count, a reserved cell, then
\ 40-byte entries, the HANDLE at 0 and the ULONG HandleAttributes at 32.
16 constant SNAPSHOT-HEAD
40 constant ENTRY-BYTES
32 constant ENTRY-ATTRS
2 constant OBJ-INHERIT
4096 constant SNAPSHOT-FIRST
\ The ULONG NtQueryInformationProcess answers the snapshot's length in.
4 SCRATCH-BUFFER: SNAPSHOT-LEN

\ Whether one of descriptors 0-2 names handle n, which a parent may pass as
\ both stdout and stderr.
: STD-HELD? ( n -- bool ) {: h :}
   3 0 do i HANDLE-OF h = if true unloop exit then loop
   false ;

\ Closes each inheritable handle in the snapshot that 0-2 do not name, the
\ rest too after a failure: 0, or -1 with the first failure's cause in the
\ task's errno cell.
: CLOSE-INHERITABLE ( ^u8 -- n ) {: snap:^ :}
   0 0  snap LE:U64@ 0 ?do
      snap SNAPSHOT-HEAD + i ENTRY-BYTES * + {: e:^ :}
      e LE:U64@ {: h :}
      e ENTRY-ATTRS + LE:U32@ OBJ-INHERIT and 0<>  h STD-HELD? 0=  and if
         h CLOSE-HANDLE 0= if dup 0= if 2drop FAILED then then
      then
   loop ROW ;

\ Closes the inheritable handles of a snapshot that fits len bytes: 0, the
\ length to try when it does not fit, or -1 with the cause in the task's errno
\ cell.
: SNAPSHOT-CLOSE ( n ^u8 NUM:alloc-byte-len -- n ) drop {: len buf:^ :}
   SELF-PROCESS PROCESS-HANDLES buf len SNAPSHOT-LEN QUERY-PROCESS {: rc :}
   rc 0= if buf CLOSE-INHERITABLE exit then
   rc $FFFFFFFF and LENGTH-MISMATCH <> if
      -1 rc STATUS>WIN WIN>ERRNO ROW exit
   then
   SNAPSHOT-LEN LE:U32@ len max  16 ENTRY-BYTES * + ;

public
\ Closes every handle this process holds that a child would inherit, but
\ those 0-2 name: before the process makes one, those it inherited. 0, or -1
\ with the cause in the task's errno cell.
: CLOSE-INHERITED ( -- n )
   SNAPSHOT-FIRST begin dup 0 > while
      dup MEM:BYTES-ALLOC-LEN [: SNAPSHOT-CLOSE ;] MEM:WITH-BYTES
   repeat ;

private
\ The stat64 layout's fields FS-ABI does not name.
0 constant STAT-DEV-OFF                 \ 32 bits
6 constant STAT-NLINK-OFF               \ 16 bits
8 constant STAT-INO-OFF

\ BY_HANDLE_FILE_INFORMATION's fields.
0 constant INFO-ATTRS
20 constant INFO-WRITE-TIME
28 constant INFO-VOLUME
32 constant INFO-SIZE-HIGH
40 constant INFO-LINKS
44 constant INFO-INDEX-HIGH

\ The u32 pair at buf, high then low, as one number.
: U64-HL@ ( ^u8 -- n ) {: buf:^ :}
   buf LE:U32@ 32 lshift buf 4 + LE:U32@ or ;

\ A FILETIME counts 100 ns ticks from 1601.
116444736000000000 constant EPOCH-TICKS
10000000 constant TICKS-PER-S

\ The FILETIME at ft as seconds and nanoseconds since 1970.
: FILETIME> ( ^u8 -- n n ) {: ft:^ :}
   ft 4 + LE:U32@ 32 lshift ft LE:U32@ or EPOCH-TICKS - {: t :}
   t TICKS-PER-S / {: s :}
   t s TICKS-PER-S * - {: rem :}
   rem 0 < if s 1- rem TICKS-PER-S + else s rem then 100 * ;

\ The mode of the file INFO and the handle's TAG describe.
: MODE ( n -- n ) {: attrs :}
   attrs ATTR-REPARSE and 0<> LINK? and if FS-ABI:S-IFLNK $1FF or exit then
   attrs ATTR-DIRECTORY and 0<> if FS-ABI:S-IFDIR $1FF or exit then
   attrs ATTR-READONLY and 0<> if FS-ABI:S-IFREG $124 or exit then
   FS-ABI:S-IFREG $1B6 or ;

\ The handle's facts into buf in the stat64 layout; ctime is the last write,
\ since Windows keeps no change time here. False leaves the cause in
\ GetLastError.
: STAT-HANDLE ( n ^u8 -- bool ) {: h buf:^ :}
   h INFO FILE-INFO 0= if false exit then
   INFO INFO-ATTRS + LE:U32@ {: attrs :}
   attrs ATTR-REPARSE and 0<> if h TAG@ 0= if false exit then then
   INFO INFO-VOLUME + LE:U32@ buf STAT-DEV-OFF + LE:U32!
   attrs MODE buf FS-ABI:STAT-MODE-OFF + LE:U16!
   INFO INFO-LINKS + LE:U32@ $FFFF min buf STAT-NLINK-OFF + LE:U16!
   INFO INFO-INDEX-HIGH + U64-HL@ buf STAT-INO-OFF + LE:U64!
   INFO INFO-WRITE-TIME + FILETIME> {: sec ns :}
   sec buf FS-ABI:STAT-MTIME-SEC-OFF + LE:U64!
   ns buf FS-ABI:STAT-MTIME-NS-OFF + LE:U64!
   sec buf FS-ABI:STAT-CTIME-SEC-OFF + LE:U64!
   ns buf FS-ABI:STAT-CTIME-NS-OFF + LE:U64!
   INFO INFO-SIZE-HIGH + U64-HL@ buf FS-ABI:STAT-SIZE-OFF + LE:U64!
   true ;

: STAT-CLOSE ( n ^u8 -- n n ) {: h buf:^ :}
   h buf STAT-HANDLE OUTCOME
   h CLOSE-HANDLE drop ;

4 constant R-OK
2 constant W-OK
$120089 constant FILE-GENERIC-READ
$120116 constant FILE-GENERIC-WRITE
1 constant LIST-DIRECTORY
\ FILE_ADD_FILE|FILE_ADD_SUBDIRECTORY.
6 constant ADD-ENTRY

: RIGHTS-OF ( n bool -- n ) {: mode dir :}
   dir if LIST-DIRECTORY ADD-ENTRY
   else FILE-GENERIC-READ FILE-GENERIC-WRITE then {: read write :}
   mode R-OK and 0<> if read else 0 then
   mode W-OK and 0<> if write or then ;

\ Adding an entry meets no sharing check, and a local volume checks access
\ before sharing; a redirector checks its own handles' sharing first.
32 constant ERROR-SHARING-VIOLATION
4 constant FS-DEVICE-INFO               \ FileFsDeviceInformation
\ FILE_FS_DEVICE_INFORMATION: DeviceType, then Characteristics, ULONGs.
8 constant FS-DEVICE-BYTES
4 constant CHARACTERISTICS-OFF
$10 constant REMOTE-DEVICE              \ FILE_REMOTE_DEVICE

\ Whether WIDE-A's volume is local; false when its device cannot be read.
: LOCAL? ( -- bool )
   WIDE-A ATTR-HANDLE {: h :}
   h INVALID-HANDLE = if false exit then
   h IOSB INFO FS-DEVICE-BYTES FS-DEVICE-INFO QUERY-VOLUME {: status :}
   h CLOSE-HANDLE drop
   status 0<> if false exit then
   INFO CHARACTERISTICS-OFF + LE:U32@ REMOTE-DEVICE and 0= ;

\ WIDE-A's object opened with the rights and closed at once: 0 0, or the
\ open's failure; a local adding open's sharing violation is 0 0.
: RIGHTS-OPEN ( n bool -- n n ) {: rights dir :}
   WIDE-A rights SHARE-ALL 0 OPEN-EXISTING
   dir if BACKUP-SEMANTICS else 0 then 0 CREATE-FILE {: h :}
   h INVALID-HANDLE = if
      FFI:ERRNO {: code :}
      code ERROR-SHARING-VIOLATION = rights ADD-ENTRY = and dir and
      if LOCAL? if 0 0 exit then then
      code WIDE-A PATH-FAILED exit
   then
   h CLOSE-HANDLE drop 0 0 ;

\ A folder opens each right alone, so a listing open's sharing violation is
\ never taken for the adding open's.
: MODE-OPEN ( n bool -- n n ) {: mode dir :}
   R-OK W-OK or {: both :}
   dir 0= mode both and both <> or
   if mode dir RIGHTS-OF dir RIGHTS-OPEN exit then
   LIST-DIRECTORY true RIGHTS-OPEN {: rc e :}
   rc 0<> if rc e exit then
   ADD-ENTRY true RIGHTS-OPEN ;

public
: STAT64 ( ^u8 ^u8 -- n ) stat64 ;
: LSTAT64 ( ^u8 ^u8 -- n ) lstat64 ;
\ Fills the stat64 layout, which the LIBC- readers below read.
: FSTAT ( n ^u8 -- n ) swap HANDLE-OF swap STAT-HANDLE OUTCOME LIBC ;

\ The access row never reads the ACL, so R_OK and W_OK also open the path with
\ those rights.
: ACCESS ( ^u8 n -- n ) {: path:^ mode :}
   path mode access {: rc :}
   rc 0<> mode R-OK W-OK or and 0= or if rc exit then
   path WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad ROW exit then
   WIDE-A FILE-ATTRS {: attrs :}
   attrs -1 = if FFI:ERRNO WIDE-A PATH-FAILED ROW exit then
   mode attrs ATTR-DIRECTORY and 0<> MODE-OPEN ROW ;

\ The mode is unused: Windows ignores a directory's read-only attribute.
: MKDIR ( ^u8 n -- n ) drop {: path:^ :}
   path WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad ROW exit then
   WIDE-A 0 CREATE-DIRECTORY 0<> if 0 0 else FFI:ERRNO WIDE-A PATH-FAILED then
   ROW ;

\ FSTAT leaves the stat64 layout, so these read it.
: LIBC-MODE@ ( ^u8 -- n ) FS-ABI:STAT-MODE-OFF + LE:U16@ ;
: LIBC-SIZE@ ( ^u8 -- n ) FS-ABI:STAT-SIZE-OFF + LE:U64@ ;
: LIBC-CTIME@ ( ^u8 -- n n ) {: buf:^ :}
   buf FS-ABI:STAT-CTIME-SEC-OFF + LE:U64@
   buf FS-ABI:STAT-CTIME-NS-OFF + LE:U64@ ;
: LIBC-NLINK@ ( ^u8 -- n ) STAT-NLINK-OFF + LE:U16@ ;
: LIBC-MTIME@ ( ^u8 -- n n ) {: buf:^ :}
   buf FS-ABI:STAT-MTIME-SEC-OFF + LE:U64@
   buf FS-ABI:STAT-MTIME-NS-OFF + LE:U64@ ;
: LIBC>STAT ( ^u8 -- ) drop ;
: LIBC-DEV@ ( ^u8 -- n ) STAT-DEV-OFF + LE:U32@ ;

private
\ The stat64 layout holds no owner here: every file counts as the caller's.
: LIBC-UID@ ( ^u8 -- n ) drop 0 ;
\ Nor a block count: every file counts as stored.
: LIBC-STORED? ( ^u8 -- bool ) drop true ;
: GETEUID ( -- u32 ) 0 ;

\ glibc's strerror text for each errno this file names, empty for any other.
: KNOWN-TEXT ( n -- str )
   dup EPERM = if drop s" Operation not permitted" exit then
   dup ENOENT = if drop s" No such file or directory" exit then
   dup ESRCH = if drop s" No such process" exit then
   dup EIO = if drop s" Input/output error" exit then
   dup ENXIO = if drop s" No such device or address" exit then
   dup EBADF = if drop s" Bad file descriptor" exit then
   dup ENOMEM = if drop s" Cannot allocate memory" exit then
   dup EACCES = if drop s" Permission denied" exit then
   dup EEXIST = if drop s" File exists" exit then
   dup EXDEV = if drop s" Invalid cross-device link" exit then
   dup ENOTDIR = if drop s" Not a directory" exit then
   dup EISDIR = if drop s" Is a directory" exit then
   dup EINVAL = if drop s" Invalid argument" exit then
   dup ENFILE = if drop s" Too many open files in system" exit then
   dup EMFILE = if drop s" Too many open files" exit then
   dup ENOSPC = if drop s" No space left on device" exit then
   dup ESPIPE = if drop s" Illegal seek" exit then
   dup ERANGE = if drop s" Numerical result out of range" exit then
   dup ENAMETOOLONG = if drop s" File name too long" exit then
   dup ENOTEMPTY = if drop s" Directory not empty" exit then
   dup ELOOP = if drop s" Too many levels of symbolic links" exit then
   dup ENODATA = if drop s" No data available" exit then
   dup EAGAIN = if drop s" Resource temporarily unavailable" exit then
   dup EPIPE = if drop s" Broken pipe" exit then
   ESTALE = if s" Stale file handle" exit then
   s" " ;

\ u's decimal digits at buf+len, each that fits below cap; the new length.
: DIGITS+ ( n ^u8 n n -- n ) {: u buf:^ len cap :}
   u 9 > if u 10 / buf len cap RECURSE else len then {: at :}
   at cap < if u 10 mod [char] 0 + >U8 buf at + c! at 1+ else at then ;

\ str at buf+len, as much as fits below cap; the new length.
: TEXT+ ( str ^u8 n n -- n ) {: text:str buf:^ len cap :}
   text STR:LEN cap len - min 0 max {: k :}
   k 0 ?do text STR:DATA i + c@ buf len i + + c! loop
   len k + ;

\ "Unknown error N" in buf, N the C int glibc reads from e.
: UNKNOWN-TEXT ( n ^u8 n -- str ) {: e buf:^ cap :}
   e $FFFFFFFF and dup $7FFFFFFF > if $100000000 - then {: v :}
   s" Unknown error " buf 0 cap TEXT+ {: len :}
   v 0 < if s" -" buf len cap TEXT+ else len then {: at :}
   v abs buf at cap DIGITS+ {: end :}
   buf end >str ;

public
\ Errno e's text and the host call's result, 0: glibc's text for a name this
\ file defines, else "Unknown error N" in the buffer.
: ERRNO-TEXT ( n ^u8 n -- str n ) {: e buf:^ cap :}
   e KNOWN-TEXT {: text:str :}
   text STR:LEN 0<> if text 0 exit then
   e buf cap UNKNOWN-TEXT 0 ;

private
\ OPEN-UNDER's area at WIDE-A's head: OBJECT_ATTRIBUTES; the UNICODE_STRING
\ naming WIDE-B, its lengths in bytes; the handle NtCreateFile answers.
48 constant OBJECT-BYTES
8 constant OBJECT-ROOT
16 constant OBJECT-NAME
24 constant OBJECT-ATTRS
OBJECT-BYTES constant NAME-STRING
64 constant OUT-HANDLE
72 constant UNDER-BYTES
$40 constant CASE-INSENSITIVE           \ OBJ_CASE_INSENSITIVE
$100000 constant SYNCHRONIZE
$20 constant SYNC-NONALERT              \ FILE_SYNCHRONOUS_IO_NONALERT
\ STATUS_FILE_IS_A_DIRECTORY, which RtlNtStatusToDosError makes
\ ERROR_ACCESS_DENIED.
$C00000BA constant IS-DIRECTORY

\ The name as UTF-16 in WIDE-B, empty for ".", which names the directory
\ itself: 0 or the errno.
: UNDER-NAME ( ^u8 -- n ) {: name:^ :}
   name c@ [char] . = if
      name 1+ c@ 0= if 0 WIDE-B LE:U16! 0 exit then
   then
   name WIDE-B >WIDE-NAMES ;

\ OBJECT_ATTRIBUTES at WIDE-A's head naming name under dir's object, which no
\ rename swaps; the empty name names that object: 0 or the errno.
: UNDER-OBJECT ( n ^u8 -- n ) {: dir name:^ :}
   name UNDER-NAME {: bad :}
   bad 0<> if bad exit then
   WIDE-A NAME-STRING + {: str:^ :}
   WIDE-B WIDE-LEN 2 * {: bytes :}
   WIDE-A UNDER-BYTES ZERO
   OBJECT-BYTES WIDE-A LE:U32!
   dir WIDE-A OBJECT-ROOT + LE:U64!
   str PTR>N WIDE-A OBJECT-NAME + LE:U64!
   CASE-INSENSITIVE WIDE-A OBJECT-ATTRS + LE:U32!
   bytes str LE:U16!
   bytes str 2 + LE:U16!
   WIDE-B PTR>N str 8 + LE:U64!
   0 ;

\ UNDER-OBJECT's object opened with access and FILE_READ_ATTRIBUTES, for
\ TAG@: the handle, or -1, and NtCreateFile's status.
: UNDER-CALL ( n n n n -- n n ) {: access attrs disp opts :}
   WIDE-A OUT-HANDLE + access SYNCHRONIZE or FILE-READ-ATTRIBUTES or
   WIDE-A IOSB 0 attrs SHARE-ALL disp opts SYNC-NONALERT or 0 0
   CREATE-RELATIVE {: status :}
   status 0 >= if WIDE-A OUT-HANDLE + LE:U64@ else -1 then status ;

\ UNDER-CALL's answer as the handle and 0, or -1 and the errno.
: UNDER-OUTCOME ( n n -- n n ) {: h status :}
   status 0 >= if h 0 exit then
   status $FFFFFFFF and IS-DIRECTORY = if -1 EISDIR exit then
   -1 status STATUS>WIN WIN>ERRNO ;

\ name under dir's object, which no rename swaps; the empty name opens that
\ object, with FILE_READ_ATTRIBUTES for TAG@. The handle and 0, or -1 and errno.
: OPEN-UNDER ( n ^u8 n n n n -- n n ) {: dir name:^ access attrs disp opts :}
   dir name UNDER-OBJECT {: bad :}
   bad 0<> if -1 bad exit then
   access attrs disp opts UNDER-CALL UNDER-OUTCOME ;

\ The :habu-lock stream of the directory handle dir, created when absent: its
\ handle and 0, or -1 and the errno.
: LOCK-STREAM ( n -- n n )
   s\" :habu-lock\z" STR:DATA GENERIC-READ ATTR-NORMAL NT-OPEN-IF 0 OPEN-UNDER ;

public
\ A descriptor to FLOCK the directory by, links followed: its :habu-lock
\ stream, since LockFileEx rejects a directory's handle.
: OPEN-LOCK-DIR ( ^u8 -- n )
   O-SEARCH O-DIRECTORY or 0 OPEN-CORE {: dir e :}
   e 0<> if -1 e LIBC exit then
   dir LOCK-STREAM {: h err :}
   dir CLOSE-HANDLE drop
   h err LIBC ;

\ fstatat(2) into the stat64 layout, which the LIBC- readers read; the link
\ itself under AT-NOFOLLOW.
: STAT-AT ( n ^u8 ^u8 n -- n ) {: dir name:^ buf:^ flags :}
   flags AT-NOFOLLOW and 0<> {: nofollow :}
   dir AT-CWD = if
      name buf nofollow if lstat64 else stat64 then
      data-base FS-ABI:ERRNO-OFF + @ LIBC exit then
   nofollow if OPEN-REPARSE else 0 then {: extra :}
   dir name FILE-READ-ATTRIBUTES 0 NT-OPEN extra OPEN-UNDER {: h e :}
   e 0<> if -1 e LIBC exit then
   h buf STAT-CLOSE LIBC ;

\ openat(2) with OPEN's flags and mode.
: OPEN-AT ( n ^u8 n n -- n ) {: dir name:^ flags mode :}
   dir AT-CWD = if name flags mode OPEN-CORE LIBC exit then
   flags O-CREAT and 0<> if mode CREATE-ATTRIBUTES else 0 then {: attrs :}
   dir name flags ACCESS-OF attrs flags NT-DISPOSITION-OF flags OPTIONS-OF
   OPEN-UNDER {: h e :}
   e 0<> if -1 e LIBC exit then
   h flags OPEN-CHECKED LIBC ;

private
\ A second handle on h's object, file or directory, with access, and 0; or -1
\ and the errno.
: REOPEN ( n n -- n n ) {: h access :}
   h s\" \z" STR:DATA access 0 NT-OPEN 0 OPEN-UNDER ;

\ call's outcome on h, or, when h lacks the access call needs, on a second
\ handle with access.
: WITH-ACCESS ( n n [ n -- bool ] -- n n ) {: h access call :}
   h call execute if 0 0 exit then
   FFI:ERRNO ERROR-ACCESS-DENIED <> if FAILED exit then
   h access REOPEN {: w e :}
   e 0<> if -1 e exit then
   w call execute OUTCOME
   w CLOSE-HANDLE drop ;

public
\ FlushFileBuffers needs write access: a read-only descriptor, a directory's
\ too, flushes through a second handle, which a READONLY file denies (EACCES).
: FSYNC ( n -- n )
   HANDLE-OF FILE-WRITE-DATA [: FLUSH-FILE 0<> ;] WITH-ACCESS LIBC ;
\ The flush writes the drive's cache through, so every sync is FSYNC.
: FULL-SYNC ( n -- n ) FSYNC ;
: ORDER-SYNC ( n -- n ) FSYNC ;
: DIR-SYNC ( n -- n ) FSYNC ;
: WRITEBACK-HINT ( n -- ) drop ;
: SYNCFS? ( -- bool ) false ;

private
38 constant ENOSYS

public
: SYNCFS ( n -- n ) drop -1 ENOSYS LIBC ;

private
\ FILE_BASIC_INFO: four FILETIMEs, which 0 leaves as they are, then the
\ attributes at 32, which 0 also leaves; FILE_ATTRIBUTE_NORMAL clears them.
: BASIC ( -- ^u8 ) BLOCK OS-FILE-ABI:BASIC-OFF + ;
0 constant BASIC-INFO
32 constant BASIC-ATTRS

: SET-BASIC ( n -- bool )
   BASIC-INFO BASIC OS-FILE-ABI:BASIC-BYTES SET-FILE-INFO 0<> ;

\ The attributes a mode gives a file with attrs: READONLY without the
\ owner-write bit.
: MODE-ATTRIBUTES ( n n -- n ) {: attrs mode :}
   attrs ATTR-READONLY ATTR-NORMAL or invert and {: rest :}
   mode OWNER-WRITE and 0= if rest ATTR-READONLY or else rest then {: want :}
   want 0= if ATTR-NORMAL else want then ;

\ Sets h's attributes, through a second handle when h lacks
\ FILE_WRITE_ATTRIBUTES: 0 0, or -1 and the errno.
: ATTRS! ( n n -- n n ) {: h attrs :}
   BASIC 32 ZERO
   attrs BASIC BASIC-ATTRS + LE:U32!
   h FILE-WRITE-ATTRIBUTES [: SET-BASIC ;] WITH-ACCESS ;

\ Only the owner-write bit counts, as READONLY; an unchanged file is not
\ written. A READONLY file still grants FILE_WRITE_ATTRIBUTES.
: HANDLE-MODE ( n n -- n n ) {: h mode :}
   h BASIC-INFO BASIC OS-FILE-ABI:BASIC-BYTES FILE-INFO-EX
   0= if FAILED exit then
   BASIC BASIC-ATTRS + LE:U32@ {: attrs :}
   attrs mode MODE-ATTRIBUTES {: want :}
   want attrs = if 0 0 exit then
   h want ATTRS! ;

public
: FCHMOD ( n n -- n ) swap HANDLE-OF swap HANDLE-MODE LIBC ;

private
$10000 constant DELETE-ACCESS

\ The flags the path name opens by: a link itself, but the current directory's
\ path as itself.
: ENTRY-FLAGS ( ^u8 -- n )
   CWD-PATH? if BACKUP-SEMANTICS else BACKUP-SEMANTICS OPEN-REPARSE or then ;

\ WIDE-A's entry opened with access and flags: the handle, or INVALID-HANDLE,
\ and 0 or the Win32 error.
: PATH-CALL ( n n -- n n ) {: access flags :}
   WIDE-A access SHARE-ALL 0 OPEN-EXISTING flags 0 CREATE-FILE {: h :}
   h INVALID-HANDLE = if h FFI:ERRNO else h 0 then ;

\ PATH-CALL's answer as the handle and 0, or -1 and the errno.
: PATH-OUTCOME ( n n -- n n ) {: h code :}
   code 0<> if code WIDE-A PATH-FAILED exit then
   h 0 ;

\ The entry the path names, a link itself, opened with access: the handle and
\ 0, or -1 and the errno.
: OPEN-PATH-ENTRY ( ^u8 n -- n n ) {: name:^ access :}
   name WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad exit then
   access name ENTRY-FLAGS PATH-CALL PATH-OUTCOME ;

\ Go's cmd/go waits a hold out as long.
2000 constant HELD-MS
\ STATUS_SHARING_VIOLATION, which RtlNtStatusToDosError makes
\ ERROR_SHARING_VIOLATION.
$C0000043 constant SHARING-STATUS

\ A scanner may hold an entry a moment after a write: try runs again while
\ held? takes its code for a hold, after sleeps doubling to HELD-MS in all.
: WAIT-OUT-AFTER ( [ -- n n ] [ n -- bool ] n -- n n ) {: try held? slept :}
   try execute {: result code :}
   code held? execute 0= if result code exit then
   slept HELD-MS >= if result code exit then
   slept 1+ HELD-MS slept - min {: ms :}
   ms SLEEP
   try held? slept ms + RECURSE ;

: WAIT-OUT ( [ -- n n ] [ n -- bool ] -- n n ) 0 WAIT-OUT-AFTER ;

\ The entry name names under dir, opened to be removed or renamed, a hold
\ waited out: the handle and 0, or -1 and the errno.
: UNDER-ENTRY ( n ^u8 -- n n ) {: dir name:^ :}
   dir name UNDER-OBJECT {: bad :}
   bad 0<> if -1 bad exit then
   [: DELETE-ACCESS 0 NT-OPEN OPEN-REPARSE UNDER-CALL ;]
   [: $FFFFFFFF and SHARING-STATUS = ;] WAIT-OUT UNDER-OUTCOME ;

\ The entry the path names, opened to be removed or renamed, a hold waited
\ out: the handle and 0, or -1 and the errno.
: PATH-ENTRY ( ^u8 -- n n ) {: name:^ :}
   name WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad exit then
   [: DELETE-ACCESS FILE-READ-ATTRIBUTES or name ENTRY-FLAGS PATH-CALL ;]
   [: ERROR-SHARING-VIOLATION = ;] WAIT-OUT PATH-OUTCOME ;

\ The entry name names under dir, or the path name for AT-CWD, a link itself,
\ opened to be removed or renamed: the handle and 0, or -1 and the errno.
: OPEN-ENTRY ( n ^u8 -- n n ) {: dir name:^ :}
   dir AT-CWD <> if dir name UNDER-ENTRY exit then
   name PATH-ENTRY ;

\ unlinkat's check of the entry h holds: EISDIR for a directory without
\ AT-REMOVEDIR, ENOTDIR for a non-directory, a link included, with it; else 0.
: KIND-ERRNO ( n n -- n ) {: h flags :}
   h TAG@ 0= if FAILED nip exit then
   TAG LE:U32@ ATTR-DIRECTORY and 0<> LINK? 0= and {: dir:bool :}
   flags AT-REMOVEDIR and 0<> {: rmdir:bool :}
   dir rmdir 0= and if EISDIR exit then
   dir 0= rmdir and if ENOTDIR exit then
   0 ;

\ The information a rename or removal sets: FILE_RENAME_INFO, whose name is
\ WIDE-B, or FILE_DISPOSITION_INFO or _EX.
: RECORD ( -- ^u8 ) BLOCK OS-FILE-ABI:RECORD-OFF + ;
3 constant RENAME-INFO
22 constant RENAME-EX-INFO
\ NtSetInformationFile's FileRenameInformation and FileRenameInformationEx.
10 constant RENAME-CLASS
65 constant RENAME-EX-CLASS
4 constant DISPOSITION-INFO
21 constant DISPOSITION-EX-INFO
\ FILE_DISPOSITION_FLAG_DELETE, _POSIX_SEMANTICS and
\ _IGNORE_READONLY_ATTRIBUTE: the name goes now, though a handle holds it.
$13 constant DISPOSE-FLAGS
\ FILE_RENAME_FLAG_POSIX_SEMANTICS and _IGNORE_READONLY_ATTRIBUTE; REPLACE is
\ _REPLACE_IF_EXISTS, and the plain class's ReplaceIfExists.
$42 constant RENAME-FLAGS
1 constant REPLACE
87 constant ERROR-INVALID-PARAMETER
50 constant ERROR-NOT-SUPPORTED

\ Whether a call's Win32 error is the want of an _EX class, as on FAT and
\ exFAT.
: NO-EX? ( n -- bool ) {: code :}
   code ERROR-INVALID-PARAMETER = code ERROR-NOT-SUPPORTED = or ;

\ The plain class denies a READONLY file: READONLY is cleared first and set
\ again if the removal fails. TAG holds the entry's attributes.
: DISPOSE-PLAIN ( n -- n n ) {: h :}
   TAG LE:U32@ {: attrs :}
   attrs ATTR-READONLY and 0<> {: ro:bool :}
   ro if
      h attrs OWNER-WRITE MODE-ATTRIBUTES ATTRS! {: rc e :}
      e 0<> if rc e exit then
   then
   1 RECORD LE:U32!
   h DISPOSITION-INFO RECORD 1 SET-FILE-INFO 0<> OUTCOME {: rc e :}
   e 0<> ro and if h attrs ATTRS! 2drop then
   rc e ;

\ h's entry removed: 0 0, or -1 and the errno.
: DISPOSE ( n -- n n ) {: h :}
   DISPOSE-FLAGS RECORD LE:U32!
   h DISPOSITION-EX-INFO RECORD 4 SET-FILE-INFO 0<> if 0 0 exit then
   FFI:ERRNO NO-EX? 0= if FAILED exit then
   h DISPOSE-PLAIN ;

\ unlinkat(2) by the entry's handle.
: REMOVE-AT ( n ^u8 n -- n n ) {: dir name:^ flags :}
   dir name OPEN-ENTRY {: h e :}
   e 0<> if -1 e exit then
   h flags KIND-ERRNO {: bad :}
   bad 0<> if -1 bad else h DISPOSE then
   h CLOSE-HANDLE drop ;

\ RECORD for dst under the directory handle to, or the path dst for AT-CWD,
\ with flags: 0 or the errno.
: RECORD! ( n ^u8 n -- n ) {: to dst:^ flags :}
   to AT-CWD = if dst WIDE-B >WIDE-PATH else dst WIDE-B >WIDE-NAMES then
   {: bad :}
   bad 0<> if bad exit then
   flags RECORD LE:U64!
   to AT-CWD = if 0 else to then RECORD 8 + LE:U64!
   WIDE-B WIDE-LEN 2 * RECORD 16 + LE:U32!
   0 ;

\ RECORD's bytes: its fields, the name and the name's NUL.
: RECORD-BYTES ( -- n ) RECORD 16 + LE:U32@ 22 + ;

\ NtSetInformationFile's status as 0 or its Win32 error.
: STATUS-CODE ( n -- n ) {: status :}
   status 0 >= if 0 exit then
   status STATUS>WIN ;

\ RECORD set on h: 0 or the Win32 error. SetFileInformationByHandle rejects a
\ root (ERROR_INVALID_PARAMETER), so under one NtSetInformationFile sets it.
: RENAME-SET ( n n n -- n ) {: h win nt :}
   RECORD 8 + LE:U64@ 0<> if
      h IOSB RECORD RECORD-BYTES nt SET-INFORMATION STATUS-CODE exit
   then
   h win RECORD RECORD-BYTES SET-FILE-INFO 0<> if 0 exit then
   FFI:ERRNO ;

\ A rename's Win32 error under to as an outcome: 0 0, or -1 and its errno.
: CODE-OUTCOME ( n n -- n n ) {: code to :}
   code 0= if 0 0 exit then
   to AT-CWD = if code WIDE-B PATH-FAILED exit then
   -1 code WIN>ERRNO ;

\ RENAME-SET, a hold waited out: Windows denies a folder's rename
\ (ERROR_ACCESS_DENIED) while any process holds a file in it open.
: RENAME-HELD ( n n n -- n ) {: h win nt :}
   [: 0 h win nt RENAME-SET ;]
   [: ERROR-ACCESS-DENIED = if h HANDLE-DIR? else false then ;] WAIT-OUT nip ;

\ h's entry renamed to dst under to; replace is REPLACE or 0.
: RENAME-HANDLE ( n n ^u8 n -- n n ) {: h to dst:^ replace :}
   to dst replace RENAME-FLAGS or RECORD! {: bad :}
   bad 0<> if -1 bad exit then
   h RENAME-EX-INFO RENAME-EX-CLASS RENAME-HELD {: code :}
   code NO-EX? 0= if code to CODE-OUTCOME exit then
   replace RECORD LE:U64!
   h RENAME-INFO RENAME-CLASS RENAME-HELD to CODE-OUTCOME ;

\ renameat(2) by the source's handle; replace is REPLACE or 0.
: RENAME-ENTRY ( n ^u8 n ^u8 n -- n n ) {: from src:^ to dst:^ replace :}
   from src OPEN-ENTRY {: h e :}
   e 0<> if -1 e exit then
   h to dst replace RENAME-HANDLE
   h CLOSE-HANDLE drop ;

public
: UNLINK ( ^u8 -- n ) AT-CWD swap 0 REMOVE-AT ROW ;
: RMDIR ( ^u8 -- n ) AT-CWD swap AT-REMOVEDIR REMOVE-AT ROW ;
: UNLINK-AT ( n ^u8 n -- n ) REMOVE-AT LIBC ;
: RENAME ( ^u8 ^u8 -- n ) {: src:^ dst:^ :}
   AT-CWD src AT-CWD dst REPLACE RENAME-ENTRY ROW ;
: RENAME-AT ( n ^u8 n ^u8 -- n ) REPLACE RENAME-ENTRY LIBC ;
: RENAME-AT-NOREPLACE ( n ^u8 n ^u8 -- n ) 0 RENAME-ENTRY LIBC ;

private
6 constant END-OF-FILE-INFO
: END-OF-FILE ( -- ^u8 ) BLOCK OS-FILE-ABI:END-OF-FILE-OFF + ;
: SET-END ( n -- bool )
   END-OF-FILE-INFO END-OF-FILE OS-FILE-ABI:END-OF-FILE-BYTES SET-FILE-INFO 0<> ;

public
\ Setting the end needs FILE_WRITE_DATA, which an append descriptor lacks: it
\ sets the end through a second handle, as POSIX truncates through O_APPEND.
: FTRUNCATE ( n n -- n ) swap HANDLE-OF swap {: h len :}
   len END-OF-FILE LE:U64!
   h FILE-WRITE-DATA [: SET-END ;] WITH-ACCESS LIBC ;

\ A tv_nsec FUTIMENS leaves that time for.
-2 constant UTIME-OMIT

private
8 constant BASIC-ACCESS
16 constant BASIC-WRITE

\ The timespec at ts as FILETIME ticks in BASIC at offset n; UTIME-OMIT leaves
\ the 0 there, which keeps that time.
: TIMESPEC>BASIC ( ^u8 n -- ) {: ts:^ at :}
   ts 8 + LE:U64@ {: ns :}
   ns UTIME-OMIT = if exit then
   ts LE:U64@ TICKS-PER-S * ns 100 / + EPOCH-TICKS + BASIC at + LE:U64! ;

: POS ( -- ^u8 ) BLOCK OS-FILE-ABI:POS-OFF + ;

public
\ futimens's two timespecs, access then modification.
: FUTIMENS ( n ^u8 -- n ) swap HANDLE-OF swap {: h times:^ :}
   BASIC OS-FILE-ABI:BASIC-BYTES ZERO
   times BASIC-ACCESS TIMESPEC>BASIC
   times 16 + BASIC-WRITE TIMESPEC>BASIC
   h FILE-WRITE-ATTRIBUTES [: SET-BASIC ;] WITH-ACCESS LIBC ;

private
\ GetFileType's FILE_TYPE_CHAR and FILE_TYPE_PIPE.
2 constant TYPE-CHAR
3 constant TYPE-PIPE

public
\ SetFilePointerEx's FILE_BEGIN, FILE_CURRENT and FILE_END are SEEK_SET,
\ SEEK_CUR and SEEK_END. A pipe or character device has no offset: ESPIPE,
\ where SetFilePointerEx answers ERROR_INVALID_PARAMETER.
: LSEEK ( n n n -- n ) rot HANDLE-OF -rot {: h off whence :}
   h FILE-TYPE {: kind :}
   kind TYPE-PIPE =  kind TYPE-CHAR = or if -1 ESPIPE LIBC exit then
   h off POS NULLABLE:SOME whence SET-POINTER 0<> OUTCOME LIBC 0<> if -1 exit then
   POS LE:U64@ ;

private
\ OVERLAPPED: the offset's low and high halves at 16 and 20, the rest 0.
: OVL ( -- ^u8 ) BLOCK OS-FILE-ABI:OVL-OFF + ;
38 constant ERROR-HANDLE-EOF

\ OVL set to the offset, as the OVERLAPPED argument.
: OVL-AT ( n -- n ) {: off :}
   OVL OVL-BYTES ZERO
   off $FFFFFFFF and OVL 16 + LE:U32!
   off 32 rshift OVL 20 + LE:U32!
   OVL PTR>N ;

\ CreateFileMappingW's PAGE_READONLY (PAGE-READWRITE is VirtualAlloc's too),
\ and MapViewOfFile's FILE_MAP_READ and FILE_MAP_WRITE.
2 constant PAGE-READONLY
4 constant FILE-MAP-READ
2 constant FILE-MAP-WRITE

\ SetFilePointerEx's FILE_BEGIN and FILE_CURRENT.
0 constant FILE-BEGIN
1 constant FILE-CURRENT

\ The handle's file pointer read into POS: 0, or the errno.
: SAVE-POINTER ( n -- n )
   0 POS NULLABLE:SOME FILE-CURRENT SET-POINTER 0<> OUTCOME nip ;

\ The handle's file pointer put back at POS: the answer and errno given,
\ or FAILED when it cannot be put back.
: RESTORE-POINTER ( n n n -- n n )
   {: rc e h :}
   h POS LE:U64@ NULLABLE:NONE FILE-BEGIN SET-POINTER
   0= if FAILED exit then
   rc e ;

\ ReadFile's bytes read and errno; at or past the end, 0 0.
: READ-MOVED ( bool -- n n )
   {: ok :}
   ok 0= FFI:ERRNO ERROR-HANDLE-EOF = and if 0 0 exit then
   ok MOVED ;

public
\ ReadFile at the offset; the handle's file pointer is put back, as pread
\ leaves it.
: PREAD ( n ^u8 n n -- n )
   {: fd buf:^ len off :}
   fd HANDLE-OF {: h :}
   h SAVE-POINTER {: e :}
   e 0<> if -1 e LIBC exit then
   h buf len IO-MAX min GOT off OVL-AT READ-FILE 0<> READ-MOVED
   h RESTORE-POINTER LIBC ;

\ WriteFile at the offset; the handle's file pointer is put back, as pwrite
\ leaves it.
: PWRITE ( n str n -- n )
   {: fd bytes:str off :}
   fd HANDLE-OF {: h :}
   h SAVE-POINTER {: e :}
   e 0<> if -1 e LIBC exit then
   bytes STR:DATA bytes STR:LEN IO-MAX min {: data:^ len :}
   h data len GOT off OVL-AT WRITE-FILE 0<> MOVED
   h RESTORE-POINTER LIBC ;

\ A read-only mapping of the file's first n bytes, or none with the cause in
\ ERRNO. The view keeps the mapping, so its handle closes here.
: MAP-READ ( n n -- nullable<u8> ) {: fd len :}
   fd HANDLE-OF 0 PAGE-READONLY 0 0 0 CREATE-MAPPING {: map :}
   map 0= if FAILED LIBC drop NULLABLE:NONE exit then
   map FILE-MAP-READ 0 0 len MAP-VIEW {: view :}
   view MATCH nullable
      none OF FAILED LIBC drop ENDOF
      some OF drop ENDOF
   ;MATCH
   map CLOSE-HANDLE drop view ;

: UNMAP-FILE ( ^u8 n -- n ) drop UNMAP-VIEW 0<> OUTCOME LIBC ;

\ A shared read-write mapping of the file's first n bytes, or none with the
\ cause in ERRNO: EACCES for a handle not open to read and write, and a range
\ past the file's end fails, so the caller RESERVEs it first. A store through
\ it reaches the file, which MSYNC makes durable. The view keeps the mapping,
\ so its handle closes here.
: MAP-WRITE ( n n -- nullable<u8> ) {: fd len :}
   fd HANDLE-OF 0 PAGE-READWRITE 0 0 0 CREATE-MAPPING {: map :}
   map 0= if FAILED LIBC drop NULLABLE:NONE exit then
   map FILE-MAP-WRITE 0 0 len MAP-VIEW {: view :}
   view MATCH nullable
      none OF FAILED LIBC drop ENDOF
      some OF drop ENDOF
   ;MATCH
   map CLOSE-HANDLE drop view ;

\ The changed pages of a MAP-WRITE range at the address, n bytes long, written
\ to the file, and the file's own buffers through the descriptor, so a failed
\ write-back is reported: 0, or -1 with the cause in ERRNO (EBADF for a handle
\ that is not open).
: MSYNC ( n ^u8 n -- n ) {: fd at:^ len :}
   at len FLUSH-VIEW 0= if FAILED LIBC exit then
   fd FSYNC ;

\ The changed pages of a MAP-WRITE range at the address, n bytes long, written
\ back to the file, a failed write-back reported, nothing made durable (MSYNC
\ does that): 0, or -1 with the cause in ERRNO (ENOMEM for an address not
\ mapped). It reads only the address: FlushViewOfFile takes no handle.
\ Microsoft's FlushViewOfFile page: a zero answer is a failure GetLastError
\ names; it "does not wait to return until the changes are flushed from the
\ underlying hardware disk cache", which FlushFileBuffers after it does; over
\ a network it "guarantees that the data has been written from the local
\ computer".
: WRITE-BACK ( n ^u8 n -- n ) rot drop FLUSH-VIEW 0<> OUTCOME LIBC ;

private
\ SetEndOfFile at the length in END-OF-FILE, through the handle's file pointer.
: END-AT ( n -- bool ) {: h :}
   h END-OF-FILE LE:U64@ NULLABLE:NONE FILE-BEGIN SET-POINTER
   0= if false exit then
   h SET-EOF 0<> ;

public
\ Blocks reserved for the file's first n bytes, the file made at least that
\ long and never shortened: 0, or -1 with the cause in ERRNO (ENOSPC for a full
\ volume, EBADF for a handle that is not open). NTFS allocates a file's
\ extension, which is not sparse. SetEndOfFile needs FILE_WRITE_DATA, so an
\ append descriptor extends through a second handle, as FTRUNCATE does; the
\ handle's file pointer is put back.
: RESERVE ( n n -- n ) swap HANDLE-OF swap {: h len :}
   h INFO FILE-INFO 0= if FAILED LIBC exit then
   INFO INFO-SIZE-HIGH + U64-HL@ len >= if 0 exit then
   h SAVE-POINTER {: e :}
   e 0<> if -1 e LIBC exit then
   len END-OF-FILE LE:U64!
   h FILE-WRITE-DATA [: END-AT ;] WITH-ACCESS
   h RESTORE-POINTER LIBC ;

private
\ LockFileEx's flags (minwinbase.h).
1 constant FAIL-IMMEDIATELY
2 constant EXCLUSIVE-LOCK
33 constant ERROR-LOCK-VIOLATION
158 constant ERROR-NOT-LOCKED
\ OVERLAPPED's high offset half for the locked byte, 2^62: past any file
\ Windows holds, so reads and writes never meet it.
$40000000 constant LOCK-AT-HIGH

\ LockFileEx's flags for flock(2)'s op: exclusive only under LOCK-EX, so
\ LOCK-SH shares the byte with other shared holders.
: LOCK-FLAGS ( n -- n ) {: op :}
   op LOCK-EX and 0<> if EXCLUSIVE-LOCK else 0 then
   op LOCK-NB and 0<> if FAIL-IMMEDIATELY or then ;

\ LockFileEx or UnlockFileEx of the byte through OVL, waited for when the
\ handle is overlapped and the call pending: whether it succeeded.
: LOCK-CALL ( n n -- bool ) {: h op :}
   op LOCK-UN and 0<> if h 0 1 0 OVL PTR>N UNLOCK-FILE
   else h op LOCK-FLAGS 0 1 0 OVL PTR>N LOCK-FILE then 0<> {: ok :}
   ok FFI:ERRNO OS-FILE-ABI:ERROR-IO-PENDING <> or if ok exit then
   h OVL PTR>N GOT 1 IO-RESULT 0<> ;

\ A failed lock call's errno: EAGAIN while a handle holds the byte, 0 for an
\ unlock of a byte not locked, as flock(LOCK_UN) answers.
: LOCK-ERRNO ( n -- n ) {: op :}
   FFI:ERRNO {: code :}
   code ERROR-LOCK-VIOLATION = if EAGAIN exit then
   code ERROR-NOT-LOCKED = op LOCK-UN and 0<> and if 0 exit then
   code WIN>ERRNO ;

\ link(2)'s errno for CreateHardLinkW's failure code, the old path in WIDE-A
\ and the new in WIDE-B.
: LINK-ERRNO ( n -- n )
   {: code :}
   \ link(2) answers EPERM for a directory source, which CreateHardLinkW
   \ denies access to.
   code ERROR-ACCESS-DENIED = if WIDE-A DIR? if EPERM exit then then
   \ CreateHardLinkW answers ERROR_INVALID_PARAMETER for a new name under a file.
   code ERROR-INVALID-PARAMETER = if
      WIDE-B ANCESTOR-ERRNO ENOTDIR = if ENOTDIR exit then
   then
   \ The old path is the one that fails unless it exists.
   code WIDE-A FILE-ATTRS -1 = if WIDE-A else WIDE-B then PATH-FAILED nip ;

public
\ flock(2), except that a handle holding the lock that locks again waits on
\ itself, or under LOCK-NB answers EAGAIN.
: FLOCK ( n n -- n ) swap HANDLE-OF swap {: h op :}
   OVL OVL-OPEN 0= if FAILED LIBC exit then
   LOCK-AT-HIGH OVL 20 + LE:U32!
   h op LOCK-CALL if 0 else op LOCK-ERRNO then {: e :}
   OVL OVL-CLOSE
   e 0<> if -1 else 0 then e LIBC ;

: LINK ( ^u8 ^u8 -- n )
   {: old:^ new:^ :}
   old WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad LIBC exit then
   new WIDE-B >WIDE-PATH {: e :}
   e 0<> if
      \ link(2) looks the old path up before it walks the new one.
      WIDE-A FILE-ATTRS -1 = if FFI:ERRNO WIDE-A PATH-FAILED LIBC exit then
      -1 e LIBC exit
   then
   WIDE-B WIDE-A 0 HARD-LINK 0<> if 0 exit then
   -1 FFI:ERRNO LINK-ERRNO LIBC ;

\ FCHMOD's rule on the file the path names, its links followed.
: CHMOD ( ^u8 n -- n ) {: path:^ mode :}
   path WIDE-A >WIDE-PATH {: bad :}
   bad 0<> if -1 bad ROW exit then
   WIDE-A ATTR-HANDLE {: h :}
   h INVALID-HANDLE = if FFI:ERRNO WIDE-A PATH-FAILED ROW exit then
   h mode HANDLE-MODE
   h CLOSE-HANDLE drop  ROW ;

private
: SLASHES ( ^u8 n -- ) {: p:^ len :}
   len 0 ?do p i + c@ [char] \ = if [char] / p i + c! then loop ;

\ The directory a GetTempPathW-shaped call answering len left in WIDE-A, as
\ WTF-8 with / in dst, no NUL: its length, -2 if it does not fit, -1 and ERRNO.
: WIDE-DIR ( n str -- n ) {: len dst:str :}
   len 0= if FAILED LIBC exit then
   len WIDE-UNITS >= if -2 exit then
   WIDE-A len dst STR:DATA dst STR:LEN WIDE> {: n :}
   n 0 < if -2 exit then
   dst STR:DATA n SLASHES
   n ;

public
\ The realpath row's answer; a failure's errno also goes to ERRNO, where
\ POSIX's row, a libc realpath call, leaves it.
: REALPATH ( ^u8 SPAN:span<u8> -- n )
   realpath data-base FS-ABI:ERRNO-OFF + @ LIBC ;

\ GetTempPathW's directory, as WIDE-DIR answers it.
: TEMP-DIR ( SPAN:span<u8> -- n ) SPAN:$ {: dst:str :}
   WIDE-UNITS WIDE-A TEMP-PATH dst WIDE-DIR ;

\ GetCurrentDirectoryW's directory, as WIDE-DIR answers it.
: CURRENT-DIR ( SPAN:span<u8> -- n ) SPAN:$ {: dst:str :}
   WIDE-UNITS WIDE-A CURRENT-PATH dst WIDE-DIR ;

private
\ FILE_ID_BOTH_DIR_INFO (winbase.h): the offset of the next record, 0 on the
\ last; the name is FileNameLength bytes of UTF-16 with no NUL.
10 constant ID-BOTH-DIR-INFO
18 constant NO-MORE-FILES
0 constant NEXT-OFF
56 constant ATTRS-OFF
60 constant NAME-BYTES-OFF
\ A reparse point's tag, in place of the extended attributes' size.
64 constant REPARSE-TAG-OFF
96 constant FILE-ID-OFF
104 constant NAME-OFF

\ Linux's dirent64, which GETDIRENTRIES64 writes: inode at 0, offset at 8,
\ length at 16, type at 18, the NUL-ended name at 19, padded to 8 bytes.
8 constant DIRENT-NEXT-OFF
16 constant DIRENT-RECLEN-OFF
18 constant DIRENT-TYPE-OFF
4 constant DT-DIR
8 constant DT-REG
10 constant DT-LNK

public
19 constant DIRENT-NAME-OFFSET

: DIRENT-RECLEN ( ^u8 -- n ) DIRENT-RECLEN-OFF + LE:U16@ ;

: DIRENT-TYPE ( ^u8 -- u8 ) DIRENT-TYPE-OFF + c@ ;

private
: NAMELEN-SCAN ( str -- n ) {: ent:str :}
   0 begin dup DIRENT-NAME-OFFSET + ent STR:LEN < while
      ent STR:DATA over DIRENT-NAME-OFFSET + BYTE@ 0= if exit then
      1+
   repeat
   drop -1 ;

public
\ The entry's name length, or -1 for a record with no NUL in it.
: DIRENT-NAMELEN ( ^u8 -- n ) {: ent:^ :}
   ent ent DIRENT-RECLEN >str NAMELEN-SCAN ;

private
\ The type of the record info: a link, a directory or a file.
: DT-OF ( ^u8 -- u8 ) {: info:^ :}
   info ATTRS-OFF + LE:U32@ {: attrs :}
   attrs info REPARSE-TAG-OFF + LE:U32@ LINK-TAG? if DT-LNK >U8 exit then
   attrs ATTR-DIRECTORY and 0<> if DT-DIR >U8 exit then
   DT-REG >U8 ;

\ The record at off of DIR-BLOCK as a dirent64 at byte at of out's cap bytes:
\ the byte after it, or -1 when it does not fit.
: DIRENT! ( n n ^u8 n -- n ) {: off at out:^ cap :}
   DIR-BLOCK off + {: info:^ :}
   out at + {: ent:^ :}
   cap at - DIRENT-NAME-OFFSET - 1- {: room :}
   room 0 < if -1 exit then
   info NAME-OFF + info NAME-BYTES-OFF + LE:U32@ 2 /
   ent DIRENT-NAME-OFFSET + room WIDE>
   {: len :}
   len 0 < if -1 exit then
   DIRENT-NAME-OFFSET len + 1+ 7 + -8 and {: rec :}
   at rec + cap > if -1 exit then
   rec DIRENT-NAME-OFFSET len + ?do 0 ent i + c! loop
   info FILE-ID-OFF + LE:U64@ ent LE:U64!
   0 ent DIRENT-NEXT-OFF + LE:U64!
   rec ent DIRENT-RECLEN-OFF + LE:U16!
   info DT-OF ent DIRENT-TYPE-OFF + c!
   at rec + ;

\ DIR-BLOCK's records as dirent64s in out's cap bytes: their length, or -1
\ when they do not fit.
: RECORDS ( ^u8 n -- n ) {: out:^ cap :}
   0 0 begin
      over swap out cap DIRENT!
      over DIR-BLOCK swap + NEXT-OFF + LE:U32@
      over 0 >= over 0<> and while
      rot + swap
   repeat
   drop nip ;

\ The bytes asked for in a span of n: a record of L units takes 104 + 2L
\ bytes and its dirent64 at most 27 + 3L, so three quarters of the span fits
\ every name up to 335 units, past Windows' 255.
: ASK ( n -- n ) 3 * 4 / DIR-BYTES min ;

\ A failed listing's errno: getdents64's ENOTDIR for a handle that is no
\ directory, where Windows answers ERROR_INVALID_PARAMETER; else the code's.
: LIST-ERRNO ( n n -- n ) {: h code :}
   h TAG@ if TAG LE:U32@ ATTR-DIRECTORY and 0= if ENOTDIR exit then then
   code WIN>ERRNO ;

public
\ The directory's next entries as dirent64 records in span: their bytes, 0
\ past the last. Like Linux's getdents64, it keeps no cookie.
: GETDIRENTRIES64 ( n SPAN:span<u8> ^n -- n ) drop SPAN:$ {: h out:str :}
   h ID-BOTH-DIR-INFO DIR-BLOCK out STR:LEN ASK FILE-INFO-EX 0= if
      FFI:ERRNO {: code :}
      code NO-MORE-FILES = if 0 0 ROW exit then
      -1 h code LIST-ERRNO ROW exit
   then
   out STR:DATA out STR:LEN RECORDS {: got :}
   got 0 < if -1 EINVAL ROW exit then
   got 0 ROW ;

private
\ FSCTL_GET_REPARSE_POINT's REPARSE_DATA_BUFFER: the tag at 0, then the
\ substitute name's offset from the names and its bytes at 8 and 10; a
\ symbolic link's flags at 16 and names at 20, a junction's names at 16.
$900A8 constant GET-REPARSE
$A000000C constant TAG-SYMLINK
$A0000003 constant TAG-JUNCTION
1 constant LINK-RELATIVE                \ SYMLINK_FLAG_RELATIVE
4390 constant ERROR-NOT-REPARSE

\ The reparse data of the entry h holds into DIR-BLOCK, which fits the largest
\ (16 KiB): 0, EINVAL when it is no reparse point, or the errno.
: REPARSE@ ( n -- n ) {: h :}
   h GET-REPARSE 0 0 DIR-BLOCK DIR-BYTES GOT 0 DEVICE-CONTROL
   0<> if 0 exit then
   FFI:ERRNO {: code :}
   code ERROR-NOT-REPARSE = if EINVAL exit then
   code WIN>ERRNO ;

\ Whether the units at p, units of them, start with the ASCII text.
: UNITS-START? ( ^u8 n str -- bool ) {: p:^ units text:str :}
   text STR:LEN units > if false exit then
   text STR:LEN 0 ?do
      p i 2 * + LE:U16@ text STR:DATA i + c@ <> if false unloop exit then
   loop true ;

\ An absolute substitute name, an NT path, as the Win32 path it names, in
\ place: \??\C:\x is C:\x, \??\UNC\s\x is \\s\x, any other \??\x is \\?\x.
: WIN32-NAME ( ^u8 n -- ^u8 n ) {: p:^ units :}
   p units s" \??\" UNITS-START? 0= if p units exit then
   p units s" \??\UNC\" UNITS-START? if
      [char] \ p 12 + LE:U16!  p 12 + units 6 - exit
   then
   units 6 >= if
      p 10 + LE:U16@ [char] : = if p 8 + units 4 - exit then
   then
   [char] \ p 2 + LE:U16!  p units ;

\ DIR-BLOCK's link target as Win32 units: address, count and 0; EINVAL for no
\ link or junction, EIO for a name past the GOT bytes the file system answered.
: TARGET-UNITS ( -- ^u8 n n )
   DIR-BLOCK LE:U32@ {: tag :}
   tag TAG-SYMLINK = if 20 else tag TAG-JUNCTION = if 16 else 0 then then
   {: names :}
   names 0= if DIR-BLOCK 0 EINVAL exit then
   DIR-BLOCK 8 + LE:U16@ {: off :}
   DIR-BLOCK 10 + LE:U16@ {: len :}
   names off + len + GOT LE:U32@ > if DIR-BLOCK 0 EIO exit then
   DIR-BLOCK names + off + {: p:^ :}
   len 2 / {: units :}
   tag TAG-SYMLINK = DIR-BLOCK 16 + LE:U32@ LINK-RELATIVE and 0<> and if
      p units 0 exit
   then
   p units WIN32-NAME 0 ;

: BACKSLASHES ( ^u8 -- ) {: w:^ :}
   w WIDE-LEN 0 ?do
      w i 2 * + LE:U16@ [char] / = if [char] \ w i 2 * + LE:U16! then
   loop ;

\ A chain of more subst drives than there are letters repeats one: a cycle.
26 constant DRIVES

\ Whether unit i of the units at w, units of them, starts a drive `X:` and a
\ separator.
: DRIVE-AT? ( ^u8 n n -- bool ) {: w:^ units i :}
   units i 2 + <= if false exit then
   w i 2 * + LE:U16@ $20 or {: c :}
   c [char] a >= c [char] z <= and
   w i 1+ 2 * + LE:U16@ [char] : = and
   w i 2 + 2 * + LE:U16@ PATH-SEP? and ;

\ n units from src to dst, last first, so a dst above an overlapping src
\ gets them whole.
: COPY-BACK ( ^u8 ^u8 n -- ) {: src:^ dst:^ n :}
   n 0 ?do
      src n 1- i - 2 * + LE:U16@ dst n 1- i - 2 * + LE:U16!
   loop ;

\ The path from unit c to DIR-BLOCK's end with its subst drive replaced: its
\ new c and true, c and false for none, -1 and false if QueryDosDeviceW fails.
: SUBST-STEP ( n -- n bool ) {: c :}
   DIR-BLOCK c 2 * + {: w:^ :}
   DIR-UNITS c - {: units :}
   w units DEVICE-PREFIX? if 4 else 0 then {: d :}
   w units d DRIVE-AT? 0= if c false exit then
   w d 2 * + LE:U16@ DIR-BLOCK LE:U16!
   [char] : DIR-BLOCK 2 + LE:U16!
   0 DIR-BLOCK 4 + LE:U16!
   DIR-BLOCK 8 + {: ans:^ :}
   DIR-BLOCK ans c 4 - DOS-DEVICE 0= if -1 false exit then
   ans WIDE-LEN {: m :}
   ans m s" \??\" UNITS-START? 0= if c false exit then
   d 0= if ans m WIN32-NAME else
      [char] \ ans 2 + LE:U16!  w 4 + LE:U16@ ans 4 + LE:U16!  ans m
   then {: p:^ u :}
   c d + 2 + u - {: next :}
   p DIR-BLOCK next 2 * + u COPY-BACK
   next true ;

\ WIDE-A with its subst drives replaced, at DIR-BLOCK's end: its first unit, or
\ -1 when SUBST-STEP answers -1, the substs cycle or WIDE-A is the empty path,
\ which CreateSymbolicLinkW then refuses with its own errno: the -1 loses none.
\ >WIDE-PATH already made WIDE-A `\\?\` and its full path, every component as
\ given, or kept a device path or the empty path.
: SUBST-PATH ( -- n )
   WIDE-A WIDE-LEN {: n :}
   n 0= if -1 exit then
   DIR-UNITS n - {: c :}
   WIDE-A DIR-BLOCK c 2 * + n 2 * BYTE-COPY
   c DRIVES 0 ?do SUBST-STEP 0= if unloop exit then loop drop -1 ;

\ The bytes of the path s's root without a separator ending it.
: VOLUME-BYTES ( str -- n ) {: s:str :}
   s PATH-ROOT-END {: root :}
   root 0 > if s STR:DATA root 1- + c@ PATH-SEP? if root 1- exit then then
   root ;

\ The bytes of the path s up to its last separator and that separator, 0
\ when it has none.
: FOLDER-BYTES ( str -- n ) {: s:str :}
   s STR:LEN begin dup 0 > while
      s STR:DATA over 1- + c@ PATH-SEP? if exit then
      1-
   repeat ;

\ The UTF-16 units of the n bytes of whole WTF-8 characters at p.
: UNITS-OF ( ^u8 n -- n ) {: p:^ n :}
   0 n 0 ?do
      p i + c@ CONT? 0= if 1+ then
      p i + c@ $F0 >= if 1+ then
   loop ;

\ SUBST-PATH's path to its volume when volume, else its folder, at DIR-BLOCK's
\ start, and its root: their units; -1 for SUBST-PATH's -1 or WTF-8 too long.
: LINK-UNITS ( bool -- n n ) {: volume :}
   SUBST-PATH {: c :}
   c 0 < if -1 0 exit then
   DIR-BLOCK c 2 * + {: w:^ :}
   w DIR-UNITS c - DIR-BLOCK c 2 * WIDE> {: len :}
   len 0 < if -1 0 exit then
   DIR-BLOCK len >str {: s:str :}
   DIR-BLOCK s PATH-ROOT-END UNITS-OF {: root :}
   volume if s VOLUME-BYTES else s FOLDER-BYTES then {: bytes :}
   DIR-BLOCK bytes UNITS-OF {: k :}
   w DIR-BLOCK k 2 * BYTE-COPY
   k root ;

: UNIT@ ( n -- n ) 2 * DIR-BLOCK + LE:U16@ ;

\ The end of the segment at unit i of DIR-BLOCK's n units: its \ or n.
: PART-END ( n n -- n ) {: i n :}
   i begin dup n < while
      dup UNIT@ [char] \ = if exit then
      1+
   repeat ;

\ The start of the last segment kept before o, which its \ ends; -1 for none
\ above floor.
: PART-UP ( n n -- n ) {: o floor :}
   o floor <= if -1 exit then
   o 1- begin dup floor > while
      dup 1- UNIT@ [char] \ = if exit then
      1-
   repeat ;

\ RESOLVE-DOTS's step on the segment at unit i, kept from unit o: the next i
\ and o.
: DOT-STEP ( n n n n -- n n ) {: i o n floor :}
   i n PART-END {: e :}
   e n < if e 1+ else e then {: next :}
   e i = e i - 1 = i UNIT@ [char] . = and or if next o exit then
   e i - 2 = i UNIT@ [char] . = and i 1+ UNIT@ [char] . = and if
      next o floor PART-UP exit
   then
   i 2 * DIR-BLOCK + o 2 * DIR-BLOCK + next i - 2 * BYTE-COPY
   next o next i - + ;

\ The relative link target joined at n units in DIR-BLOCK with its empty, `.` and
\ `..` segments resolved above floor as Windows does; false for a `..` past it.
: RESOLVE-DOTS ( n n -- bool ) {: n floor :}
   floor floor begin over n < over 0 >= and while n floor DOT-STEP repeat
   nip {: o :}
   o 0 < if false exit then
   0 o 2 * DIR-BLOCK + LE:U16! true ;

\ Whether the target in WIDE-B names a directory as Windows resolves it from the
\ link at WIDE-A, links followed; false when DIR-BLOCK cannot hold the path.
: TARGET-DIR? ( -- bool )
   WIDE-B WIDE-LEN 1+ {: units :}
   WIDE-B LE:U16@ PATH-SEP? {: rooted :}
   units 1 > if WIDE-B 2 + LE:U16@ else 0 then {: second :}
   \ CreateSymbolicLinkW stores a rooted target, \??\ included, relative to the
   \ link's volume.
   rooted second PATH-SEP? and second [char] : = or if 0 0 else
      rooted LINK-UNITS
   then {: k root :}
   k 0 < if false exit then
   k units + DIR-UNITS > if false exit then
   WIDE-B DIR-BLOCK k 2 * + units 2 * BYTE-COPY
   k 0 > if k units + 1- root RESOLVE-DOTS 0= if false exit then then
   DIR-BLOCK ATTR-HANDLE {: h :}
   h INVALID-HANDLE = if false exit then
   h HANDLE-DIR?  h CLOSE-HANDLE drop ;

1 constant SYMLINK-DIRECTORY            \ SYMBOLIC_LINK_FLAG_DIRECTORY
\ SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE: under Developer Mode a process
\ that is not elevated makes links.
2 constant SYMLINK-UNPRIVILEGED

public
\ readlink(2): the target of the symbolic link or junction the path names
\ into dst as WTF-8 with / separators, no NUL: its length. A target past dst
\ answers dst's length, as readlink's cut does.
: READLINK ( ^u8 SPAN:span<u8> -- n ) SPAN:$ {: path:^ dst:str :}
   path FILE-READ-ATTRIBUTES OPEN-PATH-ENTRY {: h opened :}
   opened 0<> if -1 opened ROW exit then
   h REPARSE@ {: read :}
   h CLOSE-HANDLE drop
   read 0<> if -1 read ROW exit then
   TARGET-UNITS {: p:^ units kind :}
   kind 0<> if -1 kind ROW exit then
   p units dst STR:DATA dst STR:LEN WIDE> {: n :}
   n 0 < if dst STR:LEN 0 ROW exit then
   dst STR:DATA n SLASHES
   n 0 ROW ;

\ symlink(2): a link at link to target, its / written as \, made a directory
\ link when the target resolved from the link's folder is a directory.
: SYMLINK ( ^u8 ^u8 -- n ) {: target:^ link:^ :}
   link WIDE-A >WIDE-PATH {: bad :}
   bad 0= if target WIDE-B >WIDE else bad then {: e :}
   e 0<> if -1 e ROW exit then
   WIDE-B BACKSLASHES
   TARGET-DIR? if SYMLINK-DIRECTORY else 0 then
   SYMLINK-UNPRIVILEGED or {: flags :}
   WIDE-A WIDE-B flags SYMBOLIC-LINK $FF and 0<> if 0 0 ROW exit then
   FFI:ERRNO WIDE-A PATH-FAILED ROW ;

public
\ O_NONBLOCK in the numbers OPEN reads, which it ignores; F_DUPFD_CLOEXEC,
\ which nothing here takes, is Linux's.
4 constant O-NONBLOCK
1030 constant F-DUPFD-CLOEXEC

\ The longest wait one pass of POLL takes: WaitForMultipleObjects counts a
\ DWORD of ms.
$7FFFFFFF constant MAX-POLL-MS

\ The words below answer as the POSIX form's do: the result, or the errno
\ negated.

private
: ANSWER ( n n -- n ) {: rc e :} e 0<> if e negate else rc then ;

\ 0 for a handle Windows knows, else EBADF.
: KNOWN ( n -- n ) FILE-TYPE 0= FFI:ERRNO 0<> and if EBADF else 0 then ;

\ A pipe's server end: the read end, a first instance of a byte pipe that
\ only local clients reach, with PIPE-BYTES of buffer.
1 constant ACCESS-INBOUND
\ FILE_FLAG_OVERLAPPED, to CreateNamedPipeW and CreateFileW alike.
$40000000 constant FLAG-OVERLAPPED
$80000 constant FIRST-INSTANCE
8 constant REJECT-REMOTE
\ The wait-mode bit of a pipe end's state.
1 constant PIPE-NOWAIT
231 constant ERROR-PIPE-BUSY

variable PIPES                          \ the pipe names this process made
: PIPE-NAME ( -- ^u8 ) BLOCK OS-FILE-ABI:PIPE-NAME-OFF + ;

\ \\.\pipe\habu-<pid>-<k> as UTF-16 in WIDE-A: 0 or the errno.
: PIPE-WIDE ( n -- n ) {: k :}
   s" \\.\pipe\habu-" PIPE-NAME 0 OS-FILE-ABI:PIPE-NAME-BYTES 1- TEXT+ {: at :}
   getpid PIPE-NAME at OS-FILE-ABI:PIPE-NAME-BYTES 1- DIGITS+ {: dash :}
   s" -" PIPE-NAME dash OS-FILE-ABI:PIPE-NAME-BYTES 1- TEXT+ {: num :}
   k PIPE-NAME num OS-FILE-ABI:PIPE-NAME-BYTES 1- DIGITS+ {: end :}
   0 PIPE-NAME end + c!
   PIPE-NAME WIDE-A >WIDE ;

\ Whether CreateNamedPipeW failed for a name another instance holds.
: NAME-TAKEN? ( -- bool )
   FFI:ERRNO {: code :}
   code ERROR-ACCESS-DENIED = code ERROR-PIPE-BUSY = or ;

\ A new pipe's server end with the flags given, named in WIDE-A, and 0; or -1
\ and the errno. A name another process's instance holds moves on to the next.
: NEW-PIPE ( n -- n n ) {: flags :}
   begin
      1 PIPES atomic-add 1+ PIPE-WIDE {: e :}
      e 0<> if -1 e exit then
      WIDE-A ACCESS-INBOUND flags or FIRST-INSTANCE or
      REJECT-REMOTE 1 0 PIPE-BYTES 0 0 CREATE-PIPE {: h :}
      h INVALID-HANDLE <> if h 0 exit then
      NAME-TAKEN? 0= if FAILED exit then
   again ;

\ The server read end with the first flags, the client write end, which alone
\ answers WRITE-QUOTA, with the second; and 0, or -1 -1 and the errno negated.
: PIPE-ENDS ( n n -- n n n ) {: srv-flags cli-flags :}
   srv-flags NEW-PIPE {: srv e :}
   e 0<> if -1 -1 e negate exit then
   WIDE-A GENERIC-WRITE FILE-READ-ATTRIBUTES or 0 0 OPEN-EXISTING
   cli-flags 0 CREATE-FILE {: cli :}
   cli INVALID-HANDLE = if
      FAILED nip {: why :}
      srv CLOSE-HANDLE drop
      -1 -1 why negate exit
   then
   srv cli 0 ;

public
\ A pipe: read end, write end and 0. The read end is overlapped, so POLL can
\ wait on it; the write end is synchronous. Neither is inherited.
: PIPE ( -- n n n ) FLAG-OVERLAPPED 0 PIPE-ENDS ;

\ PIPE's mirror, for a child's stdin: a synchronous read end, which a
\ child's plain ReadFile expects, and an overlapped write end.
: PIPE-TO-CHILD ( -- n n n ) 0 FLAG-OVERLAPPED PIPE-ENDS ;

private
1 constant HANDLE-FLAG-INHERIT
\ The DWORD GetHandleInformation answers the handle's flags in.
4 SCRATCH-BUFFER: HANDLE-FLAGS

: SYNC-PIPE? ( n -- bool ) {: h :}
   h FILE-TYPE TYPE-PIPE = h OVERLAPPED? 0= and ;

\ The pipe end's state into GOT: 0, or the errno negated.
: PIPE-STATE@ ( n -- n ) GOT 0 0 0 0 0 PIPE-STATE 0<> OUTCOME ANSWER ;

\ Sets the pipe end's wait mode, keeping its read mode: 0, or the errno negated.
: PIPE-WAIT! ( n bool -- n ) {: h on:bool :}
   h PIPE-STATE@ {: rc :}
   rc 0<> if rc exit then
   GOT LE:U32@ PIPE-NOWAIT invert and on if PIPE-NOWAIT or then GOT LE:U32!
   h GOT 0 0 SET-PIPE-STATE 0<> OUTCOME ANSWER ;

public
\ Keeps the handle from a child: 0.
: CLOEXEC! ( n -- n )
   HANDLE-OF HANDLE-FLAG-INHERIT 0 SET-HANDLE-INFO 0<> OUTCOME ANSWER ;

\ Whether the handle is open.
: OPEN? ( n -- bool ) HANDLE-OF HANDLE-FLAGS HANDLE-INFO 0<> ;

\ Whether the handle is non-blocking: 1 or 0. A marked handle is, and so is a
\ synchronous pipe end in PIPE_NOWAIT.
: NONBLOCK? ( n -- n ) HANDLE-OF {: h :}
   h KNOWN {: e :}
   e 0<> if e negate exit then
   h MARKED? if 1 exit then
   h SYNC-PIPE? 0= if 0 exit then
   h PIPE-STATE@ {: rc :}
   rc 0<> if rc exit then
   GOT LE:U32@ PIPE-NOWAIT and 0<> if 1 else 0 then ;

\ Sets or clears non-blocking, 0: a synchronous pipe end's wait mode, else the
\ mark, which only an overlapped handle keeps, since only it can answer EAGAIN.
: NONBLOCK! ( n bool -- n ) swap HANDLE-OF swap {: h on:bool :}
   h KNOWN {: e :}
   e 0<> if e negate exit then
   h SYNC-PIPE? if h on PIPE-WAIT! exit then
   h on h OVERLAPPED? and MARK!
   0 ;

\ Windows raises no SIGPIPE: a write with no reader is always EPIPE.
: NOSIGPIPE? ( n -- n ) drop 1 ;
: NOSIGPIPE! ( n bool -- n ) drop drop 0 ;

private
1 constant POLLIN
4 constant POLLOUT
8 constant POLLERR
16 constant POLLHUP
32 constant POLLNVAL
\ struct pollfd: int fd, short events, short revents.
8 constant POLLFD-BYTES
4 constant EVENTS-OFF
6 constant REVENTS-OFF

: POLLFD ( ^u8 n -- ^u8 ) POLLFD-BYTES * + ;
: ROW-FD ( ^u8 n -- n ) POLLFD LE:S32@ HANDLE-OF ;
: ROW-EVENTS ( ^u8 n -- n ) POLLFD EVENTS-OFF + LE:U16@ ;

\ A pipe's revents, read without waiting: POLLHUP once it is empty and its
\ writer gone. A write end, which cannot be peeked, is writable unless its
\ write is in flight, and POLLERR once its record is BROKEN.
: PIPE-REVENTS ( n n -- n ) {: h events :}
   h 0 0 0 GOT 0 PEEK-PIPE 0<> if
      GOT LE:U32@ 0<> if POLLIN else 0 then
   else
      FFI:ERRNO ERROR-BROKEN-PIPE = if POLLHUP else 0 then
   then
   events POLLIN and POLLHUP or and
   events POLLOUT and 0= if exit then
   h [: TABLE-EVENT ;] LOCKED {: ev broken:bool :}
   broken if POLLERR or exit then
   ev 0= if POLLOUT or then ;

\ A process HANDLE's revents, read without waiting: POLLIN once the process
\ ended. Windows gives it no file type, as it gives a handle it does not know,
\ whose wait fails.
: PROCESS-REVENTS ( n n -- n ) {: h events :}
   h 0 WAIT-ONE {: got :}
   got -1 = if POLLNVAL exit then
   got 0= if events POLLIN and else 0 then ;

\ A handle's revents, read without waiting; a file or device is always
\ ready.
: HANDLE-REVENTS ( n n -- n ) {: h events :}
   h FILE-TYPE {: kind :}
   kind 0= FFI:ERRNO 0<> and if h events PROCESS-REVENTS exit then
   kind TYPE-PIPE = if h events PIPE-REVENTS exit then
   events POLLIN POLLOUT or and ;

\ Row i's revents written: a negative descriptor asks nothing.
: ROW-REVENTS ( ^u8 n -- n ) {: fds:^ i :}
   fds i ROW-FD {: h :}
   h 0 < if 0 else h fds i ROW-EVENTS HANDLE-REVENTS then {: got :}
   got fds i POLLFD REVENTS-OFF + LE:U16!
   got ;

\ Every row's revents: the rows that have any.
: ASSESS ( ^u8 n -- n ) {: fds:^ nfds :}
   0 nfds 0 ?do fds i ROW-REVENTS 0<> if 1+ then loop ;

\ The zero-byte reads POLL waits on, one a slot: each completes once its
\ pipe has bytes or its writer is gone.
OS-FILE-ABI:MAX-WAIT constant MAX-WAIT
: SLOT-OVLS ( -- ^u8 ) BLOCK OS-FILE-ABI:SLOT-OVLS-OFF + ;
\ HANDLE[]: each slot's event, then each armed write's and each process.
: EVENTS ( -- ^u8 ) BLOCK OS-FILE-ABI:EVENTS-OFF + ;
\ Each slot's handle, 0 when done.
: PENDING ( -- ^u8 ) BLOCK OS-FILE-ABI:PENDING-OFF + ;
\ Slots in use.
: ARMED ( -- ^n ) OS-FILE-ABI:ARMED-OFF BLOCK-CELL ;
\ Write events and processes in HANDLE[] after the slots'.
: WRITES ( -- ^n ) OS-FILE-ABI:WRITES-OFF BLOCK-CELL ;
CAST: >FLAG ( ^n -- ^bool )
\ A read ended as it began, or a write was no longer in flight.
: SETTLED ( -- ^bool ) OS-FILE-ABI:SETTLED-OFF BLOCK-CELL >FLAG ;

: SLOT-OVL ( n -- ^u8 ) SLOT-OVLS swap OVL-BYTES * + ;
: SLOT ( ^u8 n -- ^u8 ) 8 * + ;

\ Begins the handle's zero-byte read in the next slot: 0 or the errno.
: ARM ( n -- n ) {: h :}
   ARMED @ {: k :}
   k MAX-WAIT = if EINVAL exit then
   k SLOT-OVL {: ovl:^ :}
   0 PENDING k SLOT LE:U64!
   ovl OVL-OPEN 0= if FAILED nip exit then
   ovl OS-FILE-ABI:OVL-EVENT + LE:U64@ EVENTS k SLOT LE:U64!
   k 1+ ARMED !
   h GOT 0 GOT ovl PTR>N READ-FILE 0<> {: ok :}
   ok 0= FFI:ERRNO OS-FILE-ABI:ERROR-IO-PENDING = and
   if h PENDING k SLOT LE:U64! else true SETTLED ! then
   0 ;

\ Whether the handle, one ASSESS found open, is a process's.
: PROCESS? ( n -- bool ) KNOWN 0<> ;

\ Row i's read, when it asks POLLIN: 0 or the errno. ROW-ARM-PROCESS takes a
\ process; any other handle that is not overlapped cannot be waited on: EINVAL.
: ROW-ARM ( ^u8 n -- n ) {: fds:^ i :}
   fds i ROW-FD {: h :}
   h 0 < fds i ROW-EVENTS POLLIN and 0= or if 0 exit then
   h OVERLAPPED? if h ARM exit then
   h PROCESS? if 0 else EINVAL then ;

\ Puts an event or a process in the wait set after the reads': 0, or EINVAL
\ past MAX-WAIT.
: WAIT-ON ( n -- n ) {: ev :}
   ARMED @ WRITES @ + {: k :}
   k MAX-WAIT = if EINVAL exit then
   ev EVENTS k SLOT LE:U64!
   WRITES @ 1+ WRITES !  0 ;

\ Waits on the handle's write event: 0 or the errno. A write no longer in
\ flight settles the wait.
: ARM-WRITE ( n -- n )
   WRITE-EVENT {: ev :}
   ev 0= if true SETTLED ! 0 exit then
   ev WAIT-ON ;

\ Row i's process, when it asks POLLIN: 0 or the errno.
: ROW-ARM-PROCESS ( ^u8 n -- n ) {: fds:^ i :}
   fds i ROW-FD {: h :}
   h 0 < fds i ROW-EVENTS POLLIN and 0= or if 0 exit then
   h PROCESS? if h WAIT-ON else 0 then ;

\ Row i's write, when it asks POLLOUT: 0 or the errno.
: ROW-ARM-WRITE ( ^u8 n -- n ) {: fds:^ i :}
   fds i ROW-FD {: h :}
   h 0 < fds i ROW-EVENTS POLLOUT and 0= or if 0 exit then
   h ARM-WRITE ;

\ arm on each row: 0, or the first errno.
: EACH-ROW ( ^u8 n [ ^u8 n -- n ] -- n ) {: fds:^ nfds arm :}
   nfds 0 ?do
      fds i arm execute dup 0<> if unloop exit then drop
   loop 0 ;

\ Every row's read, then every row's write, then every row's process.
: ARM-ALL ( ^u8 n -- n ) {: fds:^ nfds :}
   fds nfds [: ROW-ARM ;] EACH-ROW dup 0<> if exit then drop
   fds nfds [: ROW-ARM-WRITE ;] EACH-ROW dup 0<> if exit then drop
   fds nfds [: ROW-ARM-PROCESS ;] EACH-ROW ;

: DISARM-SLOT ( n -- ) {: k :}
   PENDING k SLOT LE:U64@ {: h :}
   h 0<> if h k SLOT-OVL OVL-CANCEL then
   k SLOT-OVL OVL-CLOSE ;

: DISARM ( -- )
   ARMED @ 0 ?do i DISARM-SLOT loop
   0 ARMED !  0 WRITES !  false SETTLED ! ;

\ Waits up to ms for an armed read, write or process to end: 0 or the errno.
: WAIT-ARMED ( n -- n ) {: ms :}
   SETTLED @ if 0 exit then
   ARMED @ WRITES @ + {: count :}
   count 0= if ms SLEEP 0 exit then
   count EVENTS PTR>N 0 ms WAIT-ANY -1 = if FAILED nip exit then
   0 ;

\ One pass of POLL: its answer and whether it is final. A pass whose wait
\ ended with no row ready runs again until the deadline.
: POLL-PASS ( ^u8 n n -- n bool ) {: fds:^ nfds deadline :}
   fds nfds ASSESS {: ready :}
   ready 0<> if ready true exit then
   deadline MAX-POLL-MS >MS TIME:DEADLINE min TIME:LEFT MS>N {: ms :}
   ms 0= if 0 true exit then
   fds nfds ARM-ALL {: e :}
   e 0= if ms WAIT-ARMED else e then {: why :}
   DISARM
   why 0<> if why negate true exit then
   0 false ;

public
\ poll(2) over n struct pollfd rows: a pipe end PIPE made waits for data or for its
\ write in flight; a process HANDLE is ready once it ended; a file or device always is.
\ A negative window waits without end, in passes of MAX-POLL-MS; 0 checks once.
: POLL ( ^u8 n n -- n ) {: fds:^ nfds ms :}
   REAP
   ms >MS TIME:DEADLINE {: deadline :}
   begin fds nfds deadline POLL-PASS 0= while drop repeat ;

\ The bytes a read of the pipe takes without waiting: PeekNamedPipe's
\ TotalBytesAvail, 0 once it is empty and its writer gone.
: QUEUED ( n -- n )
   HANDLE-OF 0 0 0 GOT 0 PEEK-PIPE 0<> if GOT LE:U32@ exit then
   FFI:ERRNO ERROR-BROKEN-PIPE = if 0 exit then
   FFI:ERRNO WIN>ERRNO negate ;

;package
