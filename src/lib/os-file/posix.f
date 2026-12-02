\ os-file/posix.f - OS-FILE on macOS and Linux: the file rows and libc's file
\ calls. Each word answers as its call does: a negative number on failure, the
\ libc calls' cause in ERRNO.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f

package OS-FILE

public
EXPORT FFI:CSTR
EXPORT FFI:CSTR!
EXPORT FFI:ERRNO

\ Host errnos: macOS sys/errno.h, Linux asm-generic/errno.h on every arch.
1 constant EPERM
2 constant ENOENT
3 constant ESRCH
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
   HB-TARGET-LINUX-X86-64? if $10000 $20000 or $80000 or exit then
   $4000 $8000 or $80000 or ;

\ openat's flags for a directory used only as later calls' directory, which
\ needs search permission, not read: OPEN-DIR-FLAGS with Darwin's O_SEARCH
\ (O_EXEC $40000000 with O_DIRECTORY, xnu bsd/sys/fcntl.h) or Linux's O_PATH
\ $200000 (include/uapi/asm-generic/fcntl.h, which arm64 does not override).
: SEARCH-DIR-FLAGS ( -- n )
   HB-TARGET-MACOS? if $40000000 OPEN-DIR-FLAGS or exit then
   $200000 OPEN-DIR-FLAGS or ;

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
   HB-TARGET-LINUX-X86-64? if $2 $20000 or $80000 or exit then
   $2 $8000 or $80000 or ;

: OPEN ( ^u8 n n -- n ) open ;
: OPEN-RD ( ^u8 -- n ) open-rd ;
: ACCESS ( ^u8 n -- n ) access ;
: STAT64 ( ^u8 ^u8 -- n ) stat64 ;
: LSTAT64 ( ^u8 ^u8 -- n ) lstat64 ;
: GETDIRENTRIES64 ( n SPAN:span<u8> ^n -- n ) getdirentries64 ;
: UNLINK ( ^u8 -- n ) unlink ;
: RENAME ( ^u8 ^u8 -- n ) rename ;
: CHMOD ( ^u8 n -- n ) chmod ;
: SYMLINK ( ^u8 ^u8 -- n ) symlink ;
: MKDIR ( ^u8 n -- n ) mkdir ;
: RMDIR ( ^u8 -- n ) rmdir ;
: REALPATH ( ^u8 SPAN:span<u8> -- n ) realpath ;
: CLOSE ( n -- ) close ;

PROCESS-SYMBOLS
\ close(2) through libc: a failure's cause is in ERRNO.
FUNCTION: CLOSE-ERRNO close ( n -- i32 ) ;FUNCTION

\ libc's struct stat, not the normalized stat64 layout.
FUNCTION: FSTAT fstat ( n ^u8 -- i32 ) ;FUNCTION

\ pread(fd, buf, count, offset), answering ssize_t: bytes read, 0 at end of
\ file, or -1 with errno set.
FUNCTION: PREAD pread ( n ^u8 n n -- n ) ;FUNCTION

\ `strerror_r` is the XSI form on macOS, copying the text into the buffer, and the
\ GNU form on glibc, answering a static text or the buffer holding "Unknown error N".
FUNCTION: STRERROR strerror_r ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: GNU-STRERROR strerror_r ( n ^u8 n -- ^u8 ) ;FUNCTION

\ fstatat(2): the NUL-terminated name relative to a directory descriptor into a
\ buffer of libc's struct stat, not lstat64's layout.
FUNCTION: STAT-AT fstatat ( n ^u8 ^u8 n -- i32 ) ;FUNCTION

\ openat(2) and unlinkat(2): the NUL-terminated name relative to a directory
\ descriptor.
FUNCTION: OPEN-AT openat ( n ^u8 n n -- i32 ) 3 VARIADIC ;FUNCTION
FUNCTION: UNLINK-AT unlinkat ( n ^u8 n -- i32 ) ;FUNCTION

FUNCTION: WRITE write ( n str -- n ) ;FUNCTION
\ open(2) through libc: a failure's cause is in ERRNO, where OPEN's row leaves
\ it in the task's errno cell.
FUNCTION: OPEN-ERRNO open ( ^u8 n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: FSYNC fsync ( n -- i32 ) ;FUNCTION
FUNCTION: FTRUNCATE ftruncate ( n n -- i32 ) ;FUNCTION
FUNCTION: FCHMOD fchmod ( n n -- i32 ) ;FUNCTION
FUNCTION: FUTIMENS futimens ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: LSEEK lseek ( n n n -- n ) ;FUNCTION
FUNCTION: FCNTL fcntl ( n n n -- i32 ) 2 VARIADIC ;FUNCTION
FUNCTION: LINK link ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: RENAMEAT2 renameat2 ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: RENAMEATX-NP renameatx_np ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: RENAME-AT renameat ( n ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SYNCFS syncfs ( n -- i32 ) ;FUNCTION
FUNCTION: SYNC-FILE-RANGE sync_file_range ( n n n n -- i32 ) ;FUNCTION

;package
