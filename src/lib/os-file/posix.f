\ os-file/posix.f - OS-FILE on macOS and Linux: the file primitives and libc's file
\ calls. Each word answers as its call does: a negative number on failure, the
\ libc calls' cause in ERRNO.

HB-TARGET-MACOS? HB-TARGET-LINUX? or
   HB-TARGET-ARM64? HB-TARGET-X86-64? or and ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/os-task.f                    \ OS-TASK:LOCK and UNLOCK, around SIGPIPE's changes

package OS-FILE

public
EXPORT FFI:CSTR
EXPORT FFI:CSTR!
EXPORT FFI:ERRNO

\ Host errnos: macOS sys/errno.h, Linux asm-generic/errno.h on every arch.
1 constant EPERM
2 constant ENOENT
3 constant ESRCH
4 constant EINTR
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
25 constant ENOTTY
28 constant ENOSPC
34 constant ERANGE

\ Each target section in this file holds one system's own numbers or record
\ layout, which a cross-build's build machine does not share.
target
: ENAMETOOLONG ( -- n )
   HB-TARGET-MACOS? if 63 else 36 then ;
: ELOOP ( -- n )
   HB-TARGET-MACOS? if 62 else 40 then ;
: ENOTEMPTY ( -- n )
   HB-TARGET-MACOS? if 66 else 39 then ;
: ESTALE ( -- n )
   HB-TARGET-MACOS? if 70 else 116 then ;
: ENODATA ( -- n )
   HB-TARGET-MACOS? if 96 else 61 then ;

\ AT_SYMLINK_NOFOLLOW, fstatat's flag for the link itself, never its target.
\ Darwin: xnu bsd/sys/fcntl.h. Linux: include/uapi/linux/fcntl.h, every arch.
: AT-NOFOLLOW ( -- n )
   HB-TARGET-MACOS? if $20 else $100 then ;

\ AT_FDCWD, the descriptor that names the working directory.
: AT-CWD ( -- n )
   HB-TARGET-MACOS? if -2 else -100 then ;

\ AT_REMOVEDIR, unlinkat's flag to remove an empty directory as rmdir does.
\ Darwin: xnu bsd/sys/fcntl.h. Linux: include/uapi/linux/fcntl.h, every arch.
: AT-REMOVEDIR ( -- n )
   HB-TARGET-MACOS? if $80 else $200 then ;

\ openat's flags for a directory: O_RDONLY|O_DIRECTORY|O_NOFOLLOW|O_CLOEXEC,
\ so a symlink in the last component is rejected, never followed. Darwin: xnu
\ bsd/sys/fcntl.h. Linux arm64: arch/arm64 asm/fcntl.h overrides the generic
\ directory/nofollow bits; x86-64 uses the generic bits.
: OPEN-DIR-FLAGS ( -- n )
   HB-TARGET-MACOS? if $100000 $100 or $1000000 or exit then
   HB-TARGET-X86-64? if $10000 $20000 or $80000 or exit then
   $4000 $8000 or $80000 or ;

\ openat's flags for a directory used only as later calls' directory, which
\ needs search permission, not read: OPEN-DIR-FLAGS with Darwin's O_SEARCH
\ (O_EXEC $40000000 with O_DIRECTORY, xnu bsd/sys/fcntl.h) or Linux's O_PATH
\ $200000 (include/uapi/asm-generic/fcntl.h, which arm64 does not override).
: SEARCH-DIR-FLAGS ( -- n )
   HB-TARGET-MACOS? if $40000000 OPEN-DIR-FLAGS or exit then
   $200000 OPEN-DIR-FLAGS or ;

\ SEARCH-DIR-FLAGS without O_NOFOLLOW, so every link is followed; arm64's
\ asm/fcntl.h overrides Linux's O_DIRECTORY.
: FOLLOW-DIR-FLAGS ( -- n )
   HB-TARGET-MACOS? if $40000000 $100000 or $1000000 or exit then
   HB-TARGET-X86-64? if $200000 $10000 or $80000 or exit then
   $200000 $4000 or $80000 or ;

\ O_RDONLY|O_NOFOLLOW|O_CLOEXEC|O_NONBLOCK|O_NOCTTY: a FIFO opens without
\ waiting, a link is ELOOP. Linux arm64's asm/fcntl.h overrides O_NOFOLLOW.
: READ-NOFOLLOW-FLAGS ( -- n )
   HB-TARGET-MACOS? if $100 $1000000 or $4 or $20000 or exit then
   HB-TARGET-X86-64? if $20000 $80000 or $800 or $100 or exit then
   $8000 $80000 or $800 or $100 or ;

\ Habu's portable `open` flags do not include O_EXCL. The host's
\ exclusive-create flags below go to libc's open, so creation stays one syscall.

\ O_WRONLY|O_CREAT|O_EXCL for the host.
: EXCL-WRITE-FLAGS ( -- n )
   HB-TARGET-LINUX? if $C1 else $A01 then ;

\ O_RDWR|O_CREAT|O_EXCL for the host.
: EXCL-RDWR-FLAGS ( -- n )
   HB-TARGET-LINUX? if $C2 else $A02 then ;

\ O_WRONLY|O_CREAT|O_EXCL|O_CLOEXEC. Darwin: xnu bsd/sys/fcntl.h. Linux:
\ include/uapi/asm-generic/fcntl.h on every arch.
: CREATE-NEW-FLAGS ( -- n )
   HB-TARGET-MACOS? if $1 $200 or $800 or $1000000 or exit then
   $1 $40 or $80 or $80000 or ;

\ O_RDWR|O_NOFOLLOW|O_CLOEXEC. Darwin: xnu bsd/sys/fcntl.h. Linux arm64:
\ arch/arm64 asm/fcntl.h overrides the generic nofollow bit; x86-64 uses
\ include/uapi/asm-generic/fcntl.h.
: RDWR-NOFOLLOW-FLAGS ( -- n )
   HB-TARGET-MACOS? if $2 $100 or $1000000 or exit then
   HB-TARGET-X86-64? if $2 $20000 or $80000 or exit then
   $2 $8000 or $80000 or ;

\ The mode field of libc's struct stat, which lstat64's layout puts elsewhere
\ on Linux.
: LIBC-MODE@ ( ^u8 -- n )
   HB-TARGET-MACOS? if 4 + LE:U16@ exit then
   HB-TARGET-X86-64? if 24 + LE:U16@ exit then
   16 + LE:U16@ ;

\ The size field of libc's struct stat.
: LIBC-SIZE@ ( ^u8 -- n )
   HB-TARGET-MACOS? if 96 + LE:U64@ exit then
   48 + LE:U64@ ;

\ The change time of libc's struct stat, seconds then nanoseconds.
: LIBC-CTIME@ ( ^u8 -- n n ) {: buf:^ :}
   HB-TARGET-MACOS? if buf 64 + LE:U64@ buf 72 + LE:U64@ exit then
   buf 104 + LE:U64@ buf 112 + LE:U64@ ;

\ The link count of libc's struct stat; the last branch is the generic layout
\ Linux arm64 uses.
: LIBC-NLINK@ ( ^u8 -- n )
   HB-TARGET-MACOS? if 6 + LE:U16@ exit then
   HB-TARGET-X86-64? if 16 + LE:U64@ exit then
   20 + LE:U32@ ;

private
\ The owner's user id in libc's struct stat; the last branch is the generic
\ layout Linux arm64 uses.
: LIBC-UID@ ( ^u8 -- n )
   HB-TARGET-MACOS? if 16 + LE:U32@ exit then
   HB-TARGET-X86-64? if 28 + LE:U32@ exit then
   24 + LE:U32@ ;

\ Whether libc's struct stat counts blocks kept for the file: st_blocks, at 104
\ on macOS and 64 on Linux. kernfs and procfs never set i_blocks.
: LIBC-STORED? ( ^u8 -- bool )
   HB-TARGET-MACOS? if 104 + else 64 + then LE:U64@ 0<> ;

public
\ The modification time of libc's struct stat, seconds then nanoseconds.
: LIBC-MTIME@ ( ^u8 -- n n ) {: buf:^ :}
   HB-TARGET-MACOS? if buf 48 + LE:U64@ buf 56 + LE:U64@ exit then
   buf 88 + LE:U64@ buf 96 + LE:U64@ ;

\ Rewrites libc's struct stat in the buffer into the layout the stat64 primitives
\ leave, which macOS's struct stat already is. Every field is read before one
\ is written: on Linux the size and the modification time trade places.
: LIBC>STAT ( ^u8 -- ) {: buf:^ :}
   HB-TARGET-MACOS? if exit then
   buf LIBC-MODE@ buf LIBC-SIZE@ buf LIBC-MTIME@ buf LIBC-CTIME@
   {: mode size msec mns csec cns :}
   mode buf FS-ABI:STAT-MODE-OFF + LE:U32!
   size buf FS-ABI:STAT-SIZE-OFF + LE:U64!
   msec buf FS-ABI:STAT-MTIME-SEC-OFF + LE:U64!
   mns buf FS-ABI:STAT-MTIME-NS-OFF + LE:U64!
   csec buf FS-ABI:STAT-CTIME-SEC-OFF + LE:U64!
   cns buf FS-ABI:STAT-CTIME-NS-OFF + LE:U64! ;

\ The device field of libc's struct stat.
: LIBC-DEV@ ( ^u8 -- n )
   HB-TARGET-LINUX? if LE:U64@ else LE:U32@ then ;

host

16 constant DIRENT-RECLEN-OFF
18 constant DIRENT-NAMELEN-OFF
21 constant DIRENT-NAME-OFF
19 constant LINUX-DIRENT-NAME-OFF

: DIRENT-RECLEN ( ^u8 -- n )
   DIRENT-RECLEN-OFF BYTE+ LE:U16@ ;

target
: DIRENT-NAME-OFFSET ( -- n )
   HB-TARGET-LINUX? if LINUX-DIRENT-NAME-OFF else DIRENT-NAME-OFF then ;

\ Keep the kernel byte, including zero for DT_UNKNOWN.
: DIRENT-TYPE ( ^u8 -- u8 )
   HB-TARGET-LINUX? if 18 + c@ else 20 + c@ then ;

private
: LINUX-DIRENT-NAMELEN-SCAN ( str -- n ) {: ent:str :}
   0 begin dup LINUX-DIRENT-NAME-OFF + ent STR:LEN < while
      ent STR:DATA over LINUX-DIRENT-NAME-OFF + BYTE@ 0= if exit then
      1+
   repeat
   drop -1 ;

: LINUX-DIRENT-NAMELEN ( ^u8 -- n ) {: ent:^ :}
   ent ent DIRENT-RECLEN >str LINUX-DIRENT-NAMELEN-SCAN ;

public
\ The entry's name length, or -1 for a Linux record with no NUL in it.
: DIRENT-NAMELEN ( ^u8 -- n )
   HB-TARGET-LINUX? if LINUX-DIRENT-NAMELEN
   else DIRENT-NAMELEN-OFF BYTE+ LE:U16@ then ;

host

: OPEN ( ^u8 n n -- n ) open ;
\ The null device's path, NUL-terminated.
: NULL-PATH ( -- str ) s\" /dev/null\z" ;
: OPEN-RD ( ^u8 -- n ) open-rd ;
: ACCESS ( ^u8 n -- n ) access ;
: STAT64 ( ^u8 ^u8 -- n ) stat64 ;
: LSTAT64 ( ^u8 ^u8 -- n ) lstat64 ;
target
: GETDIRENTRIES64 ( n SPAN:span<u8> ^n -- n ) getdirentries64 ;

host
: UNLINK ( ^u8 -- n ) unlink ;
: RENAME ( ^u8 ^u8 -- n ) rename ;
: CHMOD ( ^u8 n -- n ) chmod ;
: SYMLINK ( ^u8 ^u8 -- n ) symlink ;
: READLINK ( ^u8 SPAN:span<u8> -- n ) readlink ;
: MKDIR ( ^u8 n -- n ) mkdir ;
: RMDIR ( ^u8 -- n ) rmdir ;
: REALPATH ( ^u8 SPAN:span<u8> -- n ) realpath ;
\ The host's temporary directory into dst, no NUL: its length, or -2 when it
\ does not fit.
: TEMP-DIR ( SPAN:span<u8> -- n ) SPAN:$ {: dst:str :}
   s" /tmp" {: tmp:str :}
   tmp STR:LEN dst STR:LEN > if -2 exit then
   tmp STR:DATA dst STR:DATA tmp STR:LEN BYTE-COPY
   tmp STR:LEN ;
: CLOSE ( n -- ) close ;

\ Closes every descriptor above 2: before the process opens one, those it
\ inherited. 0, or -1 with the cause in the task's errno cell.
: CLOSE-INHERITED ( -- n ) 3 -1 close-range ;

private
\ The most one read or write asks: macOS answers EINVAL to a count above INT_MAX,
\ so a longer span is a short transfer.
$7FFFFFFF constant IO-MAX
: CAPPED ( str -- str ) {: bytes:str :}
   bytes STR:DATA bytes STR:LEN IO-MAX min >str ;

public
: READ ( n SPAN:span<u8> -- n )
   {: fd dst :}
   fd dst dst SPAN:LEN IO-MAX min SPAN:TAKE read ;
: WRITE ( n str -- n ) CAPPED write ;

target
\ futimens(2)'s UTIME_OMIT, a tv_nsec that leaves that time as it is:
\ (1 << 30) - 2 on Linux, -2 on macOS.
: UTIME-OMIT ( -- n )
   HB-TARGET-LINUX? if $3FFFFFFE else -2 then ;

\ "Try again", EWOULDBLOCK on both hosts.
: EAGAIN ( -- n ) HB-TARGET-MACOS? if 35 else 11 then ;

\ O_NONBLOCK is not one number: $800 (0o4000) on Linux, 4 on macOS. F_SETFL
\ silently drops a bit the host does not know, so the wrong constant arms
\ nothing at all and the descriptor stays blocking.
: O-NONBLOCK ( -- n )
   HB-TARGET-LINUX? if $800 else 4 then ;

\ F_DUPFD_CLOEXEC is not one number either: 1030 (F_LINUX_SPECIFIC_BASE + 6) on
\ both Linux targets, 67 on macOS.
: F-DUPFD-CLOEXEC ( -- n )
   HB-TARGET-LINUX? if 1030 else 67 then ;

host

\ The longest wait one poll(2) call takes: Darwin's timeout is an int of ms.
$7FFFFFFF constant MAX-POLL-MS

private
1 constant F-GETFD
2 constant F-SETFD
3 constant F-GETFL
4 constant F-SETFL
73 constant F-SETNOSIGPIPE            \ Darwin's
74 constant F-GETNOSIGPIPE            \ Darwin's
1 constant FD-CLOEXEC

public
\ The words below answer as the engine's primitives do: the result, or the errno
\ negated.

\ A pipe: read end, write end and 0, both ends close-on-exec.
: PIPE ( -- n n n ) pipe ;

\ A pipe whose read end a child gets as stdin: PIPE's ends, which POSIX
\ makes alike.
: PIPE-TO-CHILD ( -- n n n ) pipe ;

\ poll(2) over n struct pollfd records in its layout, waiting at most n ms: a
\ negative window waits without end, as poll(2)'s -1 (the only negative one
\ Darwin takes), 0 checks once, and a longer one than MAX-POLL-MS waits in
\ parts. A count or an error, -EINTR included, ends it.
: POLL ( ^u8 n n -- n )
   {: fds:^ nfds:n ms:n :}
   ms 0 < if fds nfds -1 poll exit then
   ms begin {: left:n :}
      fds nfds left MAX-POLL-MS min poll {: rc:n :}
      rc 0<> left MAX-POLL-MS <= or if rc exit then
      left MAX-POLL-MS -
   again ;

target
private
\ FIONREAD: Linux asm-generic/ioctls.h on every arch, Darwin sys/filio.h.
: FIONREAD ( -- n ) HB-TARGET-LINUX? if $541B else $4004667F then ;

\ FIONREAD writes a C int.
: QUEUED-INTO ( n ^u8 NUMBER:alloc-byte-len -- n ) drop {: fd buf:^ :}
   fd FIONREAD buf ioctl {: rc :}
   rc 0 < if rc exit then
   buf LE:U32@ ;

public
\ The bytes a read of the descriptor's pipe takes without waiting: FIONREAD.
: QUEUED ( n -- n )
   8 MEM:BYTES-ALLOC-LEN [: QUEUED-INTO ;] MEM:WITH-BYTES ;

host

\ Marks the descriptor close-on-exec: 0.
: CLOEXEC! ( n -- n ) F-SETFD FD-CLOEXEC fcntl ;

\ Whether the descriptor is open.
: OPEN? ( n -- bool ) F-GETFD 0 fcntl 0 >= ;

target
\ Whether the descriptor is non-blocking: 1 or 0.
: NONBLOCK? ( n -- n ) {: fd :}
   fd F-GETFL 0 fcntl {: flags:n :}
   flags 0 < if flags exit then
   flags O-NONBLOCK and 0<> if 1 else 0 then ;

\ Sets or clears the descriptor's non-blocking mark, keeping its other status
\ flags: 0. The host may drop the bit silently; NONBLOCK? reads what it kept.
: NONBLOCK! ( n bool -- n ) {: fd on:bool :}
   fd F-GETFL 0 fcntl {: flags:n :}
   flags 0 < if flags exit then
   flags O-NONBLOCK invert and
   on if O-NONBLOCK or then {: want:n :}
   fd F-SETFL want fcntl ;

\ Whether a write to the descriptor's pipe or socket with no reader is
\ rejected instead of raising SIGPIPE: 1 or 0. Darwin's fcntl, which belongs to
\ the open file description; Linux has no such query.
: NOSIGPIPE? ( n -- n ) F-GETNOSIGPIPE 0 fcntl ;

host

private
PROCESS-SYMBOLS
\ signal(2): the old action, or SIG_ERR (-1) with the cause in ERRNO.
FUNCTION: SIGNAL-CALL signal ( n n -- n ) ;FUNCTION
13 constant SIGPIPE
1 constant SIG-IGN
\ The count of CHANGE-SIGPIPE's changes to SIGPIPE's action.
SCRATCH-VARIABLE SIGPIPE-CHANGES
\ The count a hold read before it ignored SIGPIPE, plus 1: a change after
\ that read leaves the next hold calling again. A fork keeps both.
SCRATCH-VARIABLE SIGPIPE-IGNORED
\ Held by every change Habu makes to SIGPIPE's action, a hold's ignore
\ included, so no ignore replaces an action set after its hold read the count.
create SIGPIPE-LOCK OS-TASK:LOCK-BYTES SCRATCH-ALLOT

\ For an OS-TASK:LOCK or UNLOCK answer: a mutex fails only when broken, which
\ no caller can recover from, so the process ends, naming the call and errno.
: DIE-RC0 ( n str -- ) {: rc:n why:str :}
   rc 0= if exit then
   rc why OS-TASK:DIE-ERRNO ;

: SIGPIPE-UNLOCK ( -- )
   SIGPIPE-LOCK BYTE-VIEW OS-TASK:UNLOCK
   s" os-file: unlocking the SIGPIPE lock failed" DIE-RC0 ;

\ q's answer, run under SIGPIPE-LOCK.
: SIGPIPE-LOCKED ( [ -- n ] -- n ) {: q :}
   SIGPIPE-LOCK BYTE-VIEW OS-TASK:LOCK
   s" os-file: locking the SIGPIPE lock failed" DIE-RC0
   q [: SIGPIPE-UNLOCK ;] finally ;

: IGNORE-LOCKED ( -- n )
   SIGPIPE-CHANGES atomic@ 1+ {: mark:n :}
   SIGPIPE-IGNORED atomic@ mark = if 0 exit then
   SIGPIPE SIG-IGN SIGNAL-CALL -1 = if ERRNO negate exit then
   mark SIGPIPE-IGNORED atomic!  0 ;

\ Ignoring a signal walks every thread under the signal lock, so holds call
\ only until one succeeds after the last change, and take the lock only
\ until then: 0, or the errno negated.
: IGNORE-SIGPIPE ( -- n )
   SIGPIPE-CHANGES atomic@ 1+
   SIGPIPE-IGNORED atomic@ = if 0 exit then
   [: IGNORE-LOCKED ;] SIGPIPE-LOCKED ;

\ On Linux the next hold ignores a default SIGPIPE again, and leaves any
\ other action alone.
: RECORD-CHANGE ( bool -- ) {: dfl:bool :}
   1 SIGPIPE-CHANGES atomic-add 1+ {: count:n :}
   dfl if exit then
   count 1+ SIGPIPE-IGNORED atomic! ;

public
\ Runs q, which sets SIGPIPE's action, under the lock every hold's ignore
\ takes, and records the change, the flag true for the default: q's answer.
: CHANGE-SIGPIPE ( [ -- n ] bool -- n ) {: q dfl:bool :}
   [: q execute  dfl RECORD-CHANGE ;] SIGPIPE-LOCKED ;

\ Runs the fork under SIGPIPE-LOCK, so no child copies an uncounted change;
\ parent and child each unlock their own copy: the fork's answer.
: ACROSS-FORK ( [ -- n ] -- n )
   SIGPIPE-LOCKED ;

target
\ Sets or clears macOS's no-SIGPIPE flag: 0. Linux has none and ignores SIGPIPE
\ for the whole process unless it has an action other than the default.
: NOSIGPIPE! ( n bool -- n ) {: fd on:bool :}
   HB-TARGET-LINUX? if IGNORE-SIGPIPE exit then
   fd F-SETNOSIGPIPE on if 1 else 0 then fcntl ;

host

private
PROCESS-SYMBOLS
FUNCTION: PREAD-CALL pread ( n ^u8 n n -- n ) READ-ONLY ;FUNCTION
FUNCTION: PWRITE-CALL pwrite ( n str n -- n ) ;FUNCTION
FUNCTION: WRITE-CALL write ( n str -- n ) ;FUNCTION

public
PROCESS-SYMBOLS
\ close(2) through libc: a failure's cause is in ERRNO.
FUNCTION: CLOSE-ERRNO close ( n -- i32 ) ;FUNCTION

\ libc's struct stat, not the normalized stat64 layout.
FUNCTION: FSTAT fstat ( n ^u8 -- i32 ) READ-ONLY ;FUNCTION

\ pread(fd, buf, count, offset), answering ssize_t: bytes read, 0 at end of
\ file, or -1 with errno set.
: PREAD ( n ^u8 n n -- n )
   {: fd buf:^ len off :}
   fd buf len IO-MAX min off PREAD-CALL ;

\ pwrite(fd, bytes, offset), answering ssize_t: bytes written, or -1 with
\ errno set.
: PWRITE ( n str n -- n )
   {: fd bytes:str off :}
   fd bytes CAPPED off PWRITE-CALL ;

\ `strerror_r` is the XSI form on macOS, copying the text into the buffer, and the
\ GNU form on glibc, answering a static text or the buffer holding "Unknown error N".
FUNCTION: STRERROR strerror_r ( n ^u8 n -- i32 ) READ-ONLY ;FUNCTION
FUNCTION: GNU-STRERROR strerror_r ( n ^u8 n -- ^u8 ) READ-ONLY ;FUNCTION

\ Errno n's text in the buffer, NUL-terminated, and strerror-r's result.
: ERRNO-TEXT ( n ^u8 n -- str n ) {: e buf:^ cap :}
   buf cap >str  e buf cap SPAN:MAKE strerror-r ;

\ fstatat(2): the NUL-terminated name relative to a directory descriptor into a
\ buffer of libc's struct stat, not lstat64's layout.
FUNCTION: STAT-AT fstatat ( n ^u8 ^u8 n -- i32 ) READ-ONLY ;FUNCTION

\ openat(2) and unlinkat(2): the NUL-terminated name relative to a directory
\ descriptor.
FUNCTION: OPEN-AT openat ( n ^u8 n n -- i32 ) 3 VARIADIC ;FUNCTION
FUNCTION: UNLINK-AT unlinkat ( n ^u8 n -- i32 ) ;FUNCTION

\ write(2) through libc: a failure's cause is in ERRNO.
: WRITE-ERRNO ( n str -- n ) CAPPED WRITE-CALL ;
\ open(2) through libc: a failure's cause is in ERRNO, where OPEN's primitive leaves
\ it in the task's errno cell.
FUNCTION: OPEN-ERRNO open ( ^u8 n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: FSYNC fsync ( n -- i32 ) ;FUNCTION
FUNCTION: FTRUNCATE ftruncate ( n n -- i32 ) ;FUNCTION
FUNCTION: FCHMOD fchmod ( n n -- i32 ) ;FUNCTION
FUNCTION: FUTIMENS futimens ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: LSEEK lseek ( n n n -- n ) ;FUNCTION
FUNCTION: LINK link ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: RENAME-AT renameat ( n ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SYNCFS syncfs ( n -- i32 ) ;FUNCTION
FUNCTION: SYNC-FILE-RANGE sync_file_range ( n n n n -- i32 ) ;FUNCTION

\ flock(2)'s operations: both targets' sys/file.h.
1 constant LOCK-SH
2 constant LOCK-EX
4 constant LOCK-NB
8 constant LOCK-UN
FUNCTION: FLOCK flock ( n n -- i32 ) ;FUNCTION

private
target
\ open's flags for a directory to lock: O_RDONLY|O_DIRECTORY|O_CLOEXEC, a
\ symlink followed, in the hosts' bits OPEN-DIR-FLAGS cites.
: LOCK-DIR-FLAGS ( -- n )
   HB-TARGET-MACOS? if $1100000 exit then
   HB-TARGET-X86-64? if $90000 exit then
   $84000 ;

host

public
\ A descriptor to FLOCK the directory by, close-on-exec.
: OPEN-LOCK-DIR ( ^u8 -- n ) LOCK-DIR-FLAGS 0 OPEN-ERRNO ;

private
\ Darwin's fcntl that flushes the drive's own cache, which its fsync leaves to
\ a power loss: xnu bsd/sys/fcntl.h.
51 constant F-FULLFSYNC

\ Darwin's fcntl that orders writes without a drive flush: xnu bsd/sys/fcntl.h.
85 constant F-BARRIERFSYNC

\ Darwin's sys/errno.h ENOTSUP, which only the macOS arm reads.
45 constant ENOTSUP

PROCESS-SYMBOLS
FUNCTION: LIBC-FCNTL fcntl ( n n n -- i32 ) 2 VARIADIC ;FUNCTION

target
\ Darwin's fcntl cmd, or fsync on a file system that rejects it and elsewhere.
: FCNTL-SYNC ( n n -- n ) {: fd cmd :}
   HB-TARGET-MACOS? if
      fd cmd 0 LIBC-FCNTL 0= if 0 exit then
      ERRNO dup EINVAL = over ENOTTY = or swap ENOTSUP = or
      0= if -1 exit then
   then
   fd FSYNC ;

host

public
: FULL-SYNC ( n -- n ) F-FULLFSYNC FCNTL-SYNC ;

\ Orders the data before the rename; Darwin's barrier spares the drive flush.
: ORDER-SYNC ( n -- n ) F-BARRIERFSYNC FCNTL-SYNC ;

target
\ A SEARCH-DIR-FLAGS directory's entries on disk; -1 leaves the cause in ERRNO.
\ Linux's O_PATH fd rejects fsync (EBADF), so it syncs the dir reopened to read.
: DIR-SYNC ( n -- n ) {: dir :}
   HB-TARGET-MACOS? if dir FULL-SYNC exit then
   dir S\" .\z" STR:DATA OPEN-DIR-FLAGS 0 OPEN-AT {: fd:n :}
   fd 0 < if -1 exit then
   fd FSYNC {: rc:n :}
   fd CLOSE-ERRNO drop
   rc ;

host

private
\ sync_file_range(2) and its SYNC_FILE_RANGE_WRITE, Linux's: starts the
\ writeback of a file's dirty pages without waiting for it.
2 constant SFR-WRITE

\ Linux's preadv2 RWF_NOWAIT and posix_fadvise POSIX_FADV_WILLNEED.
8 constant RWF-NOWAIT
3 constant FADV-WILLNEED
EXPORT BOOT:data-base
PROCESS-SYMBOLS
FUNCTION: PREADV2 preadv2 ( n ^u8 n n n -- n ) READ-ONLY ;FUNCTION
FUNCTION: FADVISE posix_fadvise ( n n n n -- i32 ) ;FUNCTION

public
target
\ Starting each file's writeback as it is written lets a group's blocks be
\ allocated in one journal transaction and each later fsync find its data under
\ way, as PostgreSQL's pre_sync_fname does. A hint: its result is unread.
\ Darwin has no such call.
: WRITEBACK-HINT ( n -- ) {: fd :}
   HB-TARGET-LINUX? if
      fd 0 0 SFR-WRITE SYNC-FILE-RANGE drop
   then ;

\ As PREAD, but -1 with EAGAIN where the bytes are not in memory, EOPNOTSUPP
\ where the file system cannot say. Off Linux no call: -1, ERRNO not set.
: PREAD-NOWAIT ( n ^u8 n n -- n )
   {: fd buf:^ len off :}
   HB-TARGET-LINUX? 0= if -1 exit then
   data-base FS-ABI:IOVEC-OFF + {: iov:^u8 :}
   buf PTR>N iov LE:U64!
   len IO-MAX min iov 8 + LE:U64!
   fd iov 1 off RWF-NOWAIT PREADV2 ;

\ Asks the kernel to start reading the file's range, offset then length, into
\ memory. A hint: its result is unread. Darwin has no such call.
: PREFETCH-HINT ( n n n -- )
   {: fd off len :}
   HB-TARGET-LINUX? if
      fd off len FADV-WILLNEED FADVISE drop
   then ;

host

private
4 constant RENAME-EXCL                \ renameatx_np's RENAME_EXCL
1 constant NO-REPLACE                 \ renameat2's RENAME_NOREPLACE
2 constant EXCHANGE                   \ its RENAME_EXCHANGE, and Darwin's RENAME_SWAP
PROCESS-SYMBOLS
FUNCTION: RENAMEAT2 renameat2 ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: RENAMEATX-NP renameatx_np ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION

public
target
: RENAME-AT-NOREPLACE ( n ^u8 n ^u8 -- n ) {: from src:^ to dst:^ :}
   HB-TARGET-MACOS? if from src to dst RENAME-EXCL RENAMEATX-NP
   else from src to dst NO-REPLACE RENAMEAT2 then ;
\ The two entries, which must both stand, exchanged in one step.
: RENAME-AT-EXCHANGE ( n ^u8 n ^u8 -- n ) {: from src:^ to dst:^ :}
   HB-TARGET-MACOS? if from src to dst EXCHANGE RENAMEATX-NP
   else from src to dst EXCHANGE RENAMEAT2 then ;

\ Whether SYNCFS exists: Linux's syncfs; Darwin has none.
: SYNCFS? ( -- bool ) HB-TARGET-LINUX? ;

host

private
PROCESS-SYMBOLS
FUNCTION: MAP-CALL mmap ( n n n n n n -- ^u8 ) ;FUNCTION

public
\ A shared read-only mapping of the file's first n bytes, or none with the
\ cause in ERRNO. Shared, so a later write to the file within the range shows
\ through; POSIX leaves that unspecified for a private mapping. PROT_READ 1
\ and MAP_SHARED 1 are the same on both hosts.
: MAP-READ ( n n -- nullable<u8> ) {: fd len :}
   0 len 1 1 fd 0 MAP-CALL {: at:^ :}
   at PTR>N -1 = if NULLABLE:NONE exit then
   at NULLABLE:SOME ;

\ A shared read-write mapping of the file's first n bytes, or none with the
\ cause in ERRNO: EACCES for a descriptor not open to read and write. A store
\ through it reaches the file, which MSYNC makes durable; one past the file's
\ end faults, so the caller RESERVEs the range first. PROT_READ|PROT_WRITE 3
\ is the same on both hosts.
: MAP-WRITE ( n n -- nullable<u8> ) {: fd len :}
   0 len 3 1 fd 0 MAP-CALL {: at:^ :}
   at PTR>N -1 = if NULLABLE:NONE exit then
   at NULLABLE:SOME ;

PROCESS-SYMBOLS
FUNCTION: UNMAP-FILE munmap ( ^u8 n -- i32 ) ;FUNCTION

private
PROCESS-SYMBOLS
\ posix_fallocate(3) answers its error, leaving errno alone; errno-cell
\ takes it. Linux only.
FUNCTION: FALLOCATE-CALL posix_fallocate ( n n n -- i32 ) ;FUNCTION
FUNCTION: MSYNC-CALL msync ( ^u8 n n -- i32 ) ;FUNCTION
\ Linux only.
FUNCTION: SYNC-RANGE sync_file_range ( n n n n -- i32 ) ;FUNCTION

\ Darwin's fcntl that reserves a file's blocks, and its fstore_t's
\ F_ALLOCATEALL and F_PEOFPOSMODE: xnu bsd/sys/fcntl.h. fstore_t is the flags
\ (u32), the mode (int), then the offset, the length and the bytes it
\ allocated (off_t each).
42 constant F-PREALLOCATE
4 constant ALLOCATE-ALL
3 constant PEOF-MODE

\ libc's struct stat fits: 144 bytes on macOS and Linux x86-64, 128 on arm64.
256 constant STAT-BYTES

target
\ msync's MS_SYNC: Linux asm-generic/mman-common.h, Darwin sys/mman.h.
: MS-SYNC ( -- n ) HB-TARGET-MACOS? if $10 else 4 then ;

host

\ posix_fallocate answers EINVAL for no bytes, where Darwin and Windows have
\ nothing to reserve.
: LINUX-RESERVE ( n n -- n ) {: fd len :}
   len 0= if 0 exit then
   fd 0 len FALLOCATE-CALL {: e :}
   e 0= if 0 exit then
   e >U32 errno-cell !  -1 ;

\ Darwin reserves blocks only past the file's physical end: the bytes from
\ its size to len, all or none, which ftruncate then makes the file's.
: MACOS-RESERVE-INTO ( n n ^u8 NUMBER:alloc-byte-len -- n ) drop
   {: fd len buf:^ :}
   fd buf FSTAT 0<> if -1 exit then
   buf LIBC-SIZE@ {: size :}
   size len >= if 0 exit then
   ALLOCATE-ALL buf LE:U32!
   PEOF-MODE buf 4 + LE:U32!
   0 buf 8 + LE:U64!
   len size - buf 16 + LE:U64!
   0 buf 24 + LE:U64!
   fd F-PREALLOCATE buf PTR>N LIBC-FCNTL -1 = if -1 exit then
   fd len FTRUNCATE ;

public
target
\ Blocks reserved for the file's first n bytes, the file made at least that
\ long and never shortened, so a store through MAP-WRITE within them cannot
\ fault for want of space: 0, or -1 with the cause in ERRNO (ENOSPC for a full
\ file system, EBADF for a descriptor not open to write). Linux's
\ posix_fallocate also fills the file's holes; Darwin reserves only past its
\ end.
: RESERVE ( n n -- n ) {: fd len :}
   HB-TARGET-LINUX? if fd len LINUX-RESERVE exit then
   fd len STAT-BYTES MEM:BYTES-ALLOC-LEN
   [: MACOS-RESERVE-INTO ;] MEM:WITH-BYTES ;

\ The changed pages of a MAP-WRITE range at the address, n bytes long, written
\ to the file, a failed write-back reported: 0, or -1 with the cause in ERRNO
\ (EINVAL for an address not on a page, ENOMEM for one not mapped), then made
\ durable. Linux's msync MS_SYNC does both and reads no descriptor. Apple's
\ msync(2) MS_SYNC only writes the pages back to the file system and its
\ fsync(2) says only fcntl F_FULLFSYNC asks the drive to flush, so macOS then
\ FULL-SYNCs the descriptor, its failure answered as MSYNC's.
: MSYNC ( n ^u8 n -- n ) {: fd at:^ len :}
   at len MS-SYNC MSYNC-CALL {: rc:n :}
   HB-TARGET-LINUX? rc 0<> or if rc exit then
   fd FULL-SYNC ;

\ The changed pages of a MAP-WRITE range at the address, n bytes long, written
\ back to the file, a failed write-back reported, nothing made durable (MSYNC
\ does that): 0, or -1 with the cause in ERRNO. Linux reads only the
\ descriptor (EBADF for a bad one) and writes back the whole file:
\ sync_file_range(2) takes file offsets, not the mapping's address, and
\ SYNC_FILE_RANGE_WAIT_BEFORE|WRITE|WAIT_AFTER (1|2|4, linux/fs.h) waits for
\ every dirty page's write and reports its failure without flushing the
\ device. macOS reads only the address (EINVAL for one off a page): Apple's
\ msync(2) MS_SYNC writes the pages back to the file system, and its fsync(2)
\ says only fcntl F_FULLFSYNC asks the drive to flush.
: WRITE-BACK ( n ^u8 n -- n ) {: fd at:^ len :}
   HB-TARGET-LINUX? if fd 0 0 7 SYNC-RANGE exit then
   at len MS-SYNC MSYNC-CALL ;

\ Whether a write-back of the file of a MAP-WRITE range at the address, n
\ bytes long, has failed since the descriptor last learned of one: 0, or -1
\ with the cause in ERRNO. Linux reads only the descriptor (EBADF for a bad
\ one) and starts no write: sync_file_range(2) with only
\ SYNC_FILE_RANGE_WAIT_BEFORE (1) over the whole file waits for write-backs
\ in flight and reports the file's write-back error. Linux v6.17, the
\ running 6.17.0 kernel's base: fs/sync.c:276-277 calls
\ file_fdatawait_range for that flag, which mm/filemap.c:608-614 ends with
\ file_check_and_advance_wb_err, 741-766, the file's error reported once
\ per descriptor. macOS has no call that reports without writing back, so
\ it writes back as WRITE-BACK does.
: CHECK-WRITE-BACK ( n ^u8 n -- n ) {: fd at:^ len :}
   HB-TARGET-LINUX? if fd 0 0 1 SYNC-RANGE exit then
   fd at len WRITE-BACK ;

host

private
PROCESS-SYMBOLS
FUNCTION: GETCWD getcwd ( ^u8 n -- nullable<u8> ) READ-ONLY ;FUNCTION
FUNCTION: GETEUID geteuid ( -- u32 ) READ-ONLY ;FUNCTION

public
\ Whether a status returned by FSTAT or STAT-AT belongs to this effective user.
: OWNED-STAT? ( ^u8 -- bool ) LIBC-UID@ GETEUID = ;

\ getcwd(3)'s directory into dst, no NUL: its length, -2 when it and its NUL
\ do not fit, or -1 with the cause in ERRNO.
: CURRENT-DIR ( SPAN:span<u8> -- n ) SPAN:$ {: dst:str :}
   dst STR:DATA dst STR:LEN GETCWD MATCH nullable
      none OF ERRNO ERANGE = if -2 else -1 then ENDOF
      some OF drop dst STR:DATA ZLEN ENDOF
   ;MATCH ;

;package
