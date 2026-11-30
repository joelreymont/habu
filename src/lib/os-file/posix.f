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
EXPORT FFI:ERRNO-CLEAR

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
FUNCTION: GETEUID geteuid ( -- u32 ) ;FUNCTION

\ fstatat(2): the NUL-terminated name relative to a directory descriptor into a
\ buffer of libc's struct stat, not lstat64's layout.
FUNCTION: STAT-AT fstatat ( n ^u8 ^u8 n -- i32 ) ;FUNCTION

FUNCTION: PATHCONF fpathconf ( n n -- n ) ;FUNCTION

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
