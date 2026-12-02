\ os-file/windows.f - OS-FILE on Windows: the file calls over KERNEL32. Each
\ word has its POSIX twin's effect and answers as that call does, in Linux's
\ errno numbers: a row-named word leaves the cause in the task's FS-ABI errno
\ cell as the rows do, a libc-named one in ERRNO. A descriptor is a HANDLE; a
\ path is NUL-terminated UTF-8, converted to UTF-16 for each call.
\ STORAGE CLASS. PROCESS-WIDE: every SCRATCH-BUFFER and CAUSE, since a
\ Windows program runs no tasks; CALLER-OWNED: every buffer and handle a word
\ takes or answers.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f

package OS-FILE

EXPORT BOOT:data-base

LIBRARY KERNEL32.dll
FUNCTION: CREATE-FILE CreateFileW ( ^u8 n n n n n n -- n ) ;FUNCTION
FUNCTION: READ-FILE ReadFile ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: WRITE-FILE WriteFile ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: FILE-INFO GetFileInformationByHandle ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: FILE-INFO-EX GetFileInformationByHandleEx ( n n ^u8 n -- i32 )
;FUNCTION
FUNCTION: GET-ATTRIBUTES GetFileAttributesW ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: CREATE-DIRECTORY CreateDirectoryW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: MULTI>WIDE MultiByteToWideChar ( n n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: WIDE>MULTI WideCharToMultiByte ( n n ^u8 n ^u8 n n n -- i32 )
;FUNCTION
FUNCTION: FINAL-PATH GetFinalPathNameByHandleW ( n ^u8 n n -- i32 )
;FUNCTION
FUNCTION: DELETE-FILE DeleteFileW ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: REMOVE-DIRECTORY RemoveDirectoryW ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-ATTRIBUTES SetFileAttributesW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: MOVE-FILE MoveFileExW ( ^u8 ^u8 n -- i32 ) ;FUNCTION
FUNCTION: FLUSH-FILE FlushFileBuffers ( n -- i32 ) ;FUNCTION
FUNCTION: SET-FILE-INFO SetFileInformationByHandle ( n n ^u8 n -- i32 )
;FUNCTION
FUNCTION: HARD-LINK CreateHardLinkW ( ^u8 ^u8 n -- i32 ) ;FUNCTION

public
\ Linux's errno numbers (asm-generic/errno.h), in which a Windows program's
\ causes are answered.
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
36 constant ENAMETOOLONG
40 constant ELOOP
39 constant ENOTEMPTY
116 constant ESTALE
61 constant ENODATA

private
5 constant EIO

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
      EIO swap
   endcase ;

\ The last call's failure: -1 and its errno.
: FAILED ( -- n n ) -1 FFI:ERRNO WIN>ERRNO ;

\ A call's success as its answer and errno: 0 0, or FAILED.
: OUTCOME ( bool -- n n ) if 0 0 else FAILED then ;

\ A row's answer: the errno goes to the task's cell, 0 on success, and a
\ failure answers -1.
: ROW ( n n -- n ) {: rc e :}
   e data-base FS-ABI:ERRNO-OFF + !
   e 0<> if -1 else rc then ;

variable CAUSE

\ A libc call's answer: a failure's errno goes to CAUSE and answers -1.
: LIBC ( n n -- n ) {: rc e :}
   e 0<> if e CAUSE ! -1 else rc then ;

public
\ The cause of the last failed libc-named word.
: ERRNO ( -- n ) CAUSE @ ;

private
65001 constant CP-UTF8
8 constant MB-ERR-INVALID-CHARS
\ Each UTF-8 byte makes at most one UTF-16 unit, so a path of PATH-CAP bytes
\ and its NUL fit.
PATH-CAP 1+ constant WIDE-UNITS
WIDE-UNITS 2 * SCRATCH-BUFFER: WIDE-A

\ The NUL-terminated UTF-8 path as NUL-terminated UTF-16 at dst. False leaves
\ the cause in GetLastError: 1113 for invalid UTF-8, 122 past PATH-CAP.
: >WIDE ( ^u8 ^u8 -- bool ) {: src:^ dst:^ :}
   CP-UTF8 MB-ERR-INVALID-CHARS src -1 dst WIDE-UNITS MULTI>WIDE 0<> ;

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

private
$80000000 constant GENERIC-READ
$40000000 constant GENERIC-WRITE
\ FILE_GENERIC_WRITE less FILE_WRITE_DATA: every write lands at the end.
$120114 constant APPEND-WRITE
$80 constant FILE-READ-ATTRIBUTES
\ FILE_SHARE_READ|WRITE|DELETE, and without DELETE, which keeps a directory
\ from being renamed or removed while its handle lives.
7 constant SHARE-ALL
3 constant SHARE-NO-DELETE
1 constant CREATE-NEW
2 constant CREATE-ALWAYS
3 constant OPEN-EXISTING
4 constant OPEN-ALWAYS
5 constant TRUNCATE-EXISTING
$80 constant ATTR-NORMAL
\ FILE_FLAG_BACKUP_SEMANTICS, without which a directory does not open.
$02000000 constant BACKUP-SEMANTICS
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

: SHARE-OF ( n -- n )
   O-DIRECTORY and 0<> if SHARE-NO-DELETE else SHARE-ALL then ;

: DISPOSITION-OF ( n -- n ) {: flags :}
   flags O-CREAT and 0<> if
      flags O-EXCL and 0<> if CREATE-NEW exit then
      flags O-TRUNC and 0<> if CREATE-ALWAYS exit then
      OPEN-ALWAYS exit
   then
   flags O-TRUNC and 0<> if TRUNCATE-EXISTING else OPEN-EXISTING then ;

\ S_IWUSR: a file created with a mode that lacks it is read-only.
$80 constant OWNER-WRITE

: CREATE-ATTRIBUTES ( n -- n )
   OWNER-WRITE and 0<> if ATTR-NORMAL else ATTR-READONLY then ;

: ATTRIBUTES-OF ( n n -- n ) {: flags mode :}
   flags O-CREAT and 0<> if mode CREATE-ATTRIBUTES else BACKUP-SEMANTICS then
   flags O-NOFOLLOW and 0<> if OPEN-REPARSE or then ;

\ FILE_ATTRIBUTE_TAG_INFO: the attributes at 0, the reparse tag at 4.
8 SCRATCH-BUFFER: TAG

: TAG@ ( n -- bool ) ATTRIBUTE-TAG-INFO TAG 8 FILE-INFO-EX 0<> ;

\ Whether TAG holds a link.
: LINK? ( -- bool )
   TAG LE:U32@ ATTR-REPARSE and 0<>
   TAG 4 + LE:U32@ NAME-SURROGATE and 0<> and ;

\ The errno a nofollow or directory open answers for the handle it opened:
\ ELOOP for a link, ENOTDIR for a directory open of anything else, else 0.
: OPENED-ERRNO ( n n -- n ) {: h flags :}
   flags O-NOFOLLOW O-DIRECTORY or and 0= if 0 exit then
   h TAG@ 0= if FAILED nip exit then
   flags O-NOFOLLOW and 0<> LINK? and if ELOOP exit then
   flags O-DIRECTORY and 0<> TAG LE:U32@ ATTR-DIRECTORY and 0= and
   if ENOTDIR exit then
   0 ;

: OPEN-WIDE ( n n -- n n ) {: flags mode :}
   WIDE-A flags ACCESS-OF flags SHARE-OF 0 flags DISPOSITION-OF
   flags mode ATTRIBUTES-OF 0 CREATE-FILE {: h :}
   h INVALID-HANDLE = if FAILED exit then
   h flags OPENED-ERRNO {: e :}
   e 0<> if h CLOSE-HANDLE drop -1 e exit then
   h 0 ;

: OPEN-CORE ( ^u8 n n -- n n ) {: path:^ flags mode :}
   path WIDE-A >WIDE 0= if FAILED exit then
   flags mode OPEN-WIDE ;

public
: OPEN ( ^u8 n n -- n ) OPEN-CORE ROW ;
: OPEN-RD ( ^u8 -- n ) 0 0 OPEN ;
: OPEN-ERRNO ( ^u8 n n -- n ) OPEN-CORE LIBC ;
: CLOSE ( n -- ) CLOSE-HANDLE drop ;
: CLOSE-ERRNO ( n -- n ) CLOSE-HANDLE 0<> OUTCOME LIBC ;

private
\ ReadFile and WriteFile count in a DWORD; a longer span is a short transfer.
$7FFFFFFF constant IO-MAX
\ The DWORD ReadFile and WriteFile answer the bytes moved in.
4 SCRATCH-BUFFER: GOT

: MOVED ( bool -- n n ) OUTCOME dup 0= if nip GOT LE:U32@ swap then ;

public
: READ ( n SPAN:span<u8> -- n ) SPAN:$ {: h buf:str :}
   h buf STR:DATA buf STR:LEN IO-MAX min GOT 0 READ-FILE 0<> MOVED ROW ;

: WRITE ( n str -- n ) {: h text:str :}
   h text STR:DATA text STR:LEN IO-MAX min GOT 0 WRITE-FILE 0<> MOVED ROW ;

private
\ The stat64 layout's fields FS-ABI does not name.
0 constant STAT-DEV-OFF                 \ 32 bits
6 constant STAT-NLINK-OFF               \ 16 bits
8 constant STAT-INO-OFF

\ BY_HANDLE_FILE_INFORMATION.
52 SCRATCH-BUFFER: INFO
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

\ Stats the path in WIDE-A into buf, opened with the extra CreateFileW flags.
: STAT-WIDE ( ^u8 n -- n n ) {: buf:^ extra :}
   WIDE-A FILE-READ-ATTRIBUTES SHARE-ALL 0 OPEN-EXISTING
   BACKUP-SEMANTICS extra or 0 CREATE-FILE {: h :}
   h INVALID-HANDLE = if FAILED exit then
   h buf STAT-HANDLE OUTCOME
   h CLOSE-HANDLE drop ;

: STAT-PATH ( ^u8 ^u8 n -- n n ) {: path:^ buf:^ extra :}
   path WIDE-A >WIDE 0= if FAILED exit then
   buf extra STAT-WIDE ;

public
: STAT64 ( ^u8 ^u8 -- n ) 0 STAT-PATH ROW ;
: LSTAT64 ( ^u8 ^u8 -- n ) OPEN-REPARSE STAT-PATH ROW ;
\ Fills the stat64 layout, which the LIBC- readers below read.
: FSTAT ( n ^u8 -- n ) STAT-HANDLE OUTCOME LIBC ;

private
2 constant W-OK

public
\ W_OK fails EACCES for a read-only file; Windows has no execute bit.
: ACCESS ( ^u8 n -- n ) {: path:^ mode :}
   path WIDE-A >WIDE 0= if FAILED ROW exit then
   WIDE-A GET-ATTRIBUTES {: attrs :}
   attrs -1 = if FAILED ROW exit then
   mode W-OK and 0<> attrs ATTR-READONLY and 0<> and
   attrs ATTR-DIRECTORY and 0= and if -1 EACCES ROW exit then
   0 0 ROW ;

\ The mode is unused: Windows ignores a directory's read-only attribute.
: MKDIR ( ^u8 n -- n ) drop {: path:^ :}
   path WIDE-A >WIDE 0= if FAILED ROW exit then
   WIDE-A 0 CREATE-DIRECTORY 0<> OUTCOME ROW ;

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
   dup ERANGE = if drop s" Numerical result out of range" exit then
   dup ENAMETOOLONG = if drop s" File name too long" exit then
   dup ENOTEMPTY = if drop s" Directory not empty" exit then
   dup ELOOP = if drop s" Too many levels of symbolic links" exit then
   dup ENODATA = if drop s" No data available" exit then
   ESTALE = if s" Stale file handle" exit then
   s" " ;

\ u's decimal digits at buf+len, each that fits below cap; the new length.
: DIGITS+ ( n ^u8 n n -- n ) {: u buf:^ len cap :}
   u 9 > if u 10 / buf len cap RECURSE else len then {: at :}
   at cap < if u 10 mod [char] 0 + buf at + c! at 1+ else at then ;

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
\ The name under the directory handle dir, or under the working directory for
\ AT-CWD, as a NUL-terminated UTF-16 path at dst; "." is the directory itself.
\ The answer is 0 or the errno.
: AT-WIDE ( n ^u8 ^u8 -- n ) {: dir name:^ dst:^ :}
   dir AT-CWD = if name dst >WIDE if 0 else FAILED nip then exit then
   dir dst WIDE-UNITS 0 FINAL-PATH {: len :}
   len 0= if FAILED nip exit then
   \ A larger answer is the size the path needs; the name needs the
   \ separator and a NUL besides.
   len WIDE-UNITS 2 - > if ENAMETOOLONG exit then
   name c@ [char] . = name 1+ c@ 0= and if 0 exit then
   [char] \ dst len 2 * + LE:U16!
   CP-UTF8 MB-ERR-INVALID-CHARS name -1
   dst len 1+ 2 * + WIDE-UNITS len 1+ - MULTI>WIDE 0= if FAILED nip exit then
   0 ;

\ Removes the entry WIDE-A names: a directory under AT-REMOVEDIR, and a
\ reparse point on a directory, which is a link, by RemoveDirectoryW; anything
\ else by DeleteFileW. A read-only entry is made writable first, and is
\ read-only again if the removal fails.
: REMOVE-WIDE ( n -- n n ) {: flags :}
   WIDE-A GET-ATTRIBUTES {: attrs :}
   attrs -1 = if FAILED exit then
   attrs ATTR-READONLY and 0<> {: ro :}
   ro if
      attrs ATTR-READONLY invert and {: rest :}
      rest 0= if ATTR-NORMAL else rest then {: plain :}
      WIDE-A plain SET-ATTRIBUTES 0= if FAILED exit then
   then
   flags AT-REMOVEDIR and 0<>
   attrs ATTR-REPARSE and 0<> attrs ATTR-DIRECTORY and 0<> and or
   if WIDE-A REMOVE-DIRECTORY else WIDE-A DELETE-FILE then
   0<> if 0 0 exit then
   FAILED
   ro if WIDE-A attrs SET-ATTRIBUTES drop then ;

\ The name under dir removed with the flags: the path's outcome.
: REMOVE-AT ( n ^u8 n -- n n ) {: dir name:^ flags :}
   dir name WIDE-A AT-WIDE {: e :}
   e 0<> if -1 e exit then
   flags REMOVE-WIDE ;

public
: UNLINK ( ^u8 -- n ) AT-CWD swap 0 REMOVE-AT ROW ;
: RMDIR ( ^u8 -- n ) AT-CWD swap AT-REMOVEDIR REMOVE-AT ROW ;

\ fstatat(2) into the stat64 layout, which the LIBC- readers read; the link
\ itself under AT-NOFOLLOW.
: STAT-AT ( n ^u8 ^u8 n -- n ) {: dir name:^ buf:^ flags :}
   dir name WIDE-A AT-WIDE {: e :}
   e 0<> if -1 e LIBC exit then
   flags AT-NOFOLLOW and 0<> if OPEN-REPARSE else 0 then {: extra :}
   buf extra STAT-WIDE LIBC ;

\ openat(2) with OPEN's flags and mode.
: OPEN-AT ( n ^u8 n n -- n ) {: dir name:^ flags mode :}
   dir name WIDE-A AT-WIDE {: e :}
   e 0<> if -1 e LIBC exit then
   flags mode OPEN-WIDE LIBC ;

: UNLINK-AT ( n ^u8 n -- n ) REMOVE-AT LIBC ;

private
WIDE-UNITS 2 * SCRATCH-BUFFER: WIDE-B

\ src under from into WIDE-A and dst under to into WIDE-B: 0 or the errno.
: WIDE-PAIR ( n ^u8 n ^u8 -- n ) {: from src:^ to dst:^ :}
   from src WIDE-A AT-WIDE {: e :}
   e 0<> if e exit then
   to dst WIDE-B AT-WIDE ;

1 constant REPLACE-EXISTING
8 constant WRITE-THROUGH

\ src under from renamed to dst under to, the rename on disk before the
\ answer; flags is 0 or REPLACE-EXISTING.
: MOVE-AT ( n ^u8 n ^u8 n -- n n ) {: from src:^ to dst:^ flags :}
   from src to dst WIDE-PAIR {: e :}
   e 0<> if -1 e exit then
   WIDE-A WIDE-B flags WRITE-THROUGH or MOVE-FILE 0<> OUTCOME ;

public
: RENAME ( ^u8 ^u8 -- n ) {: src:^ dst:^ :}
   AT-CWD src AT-CWD dst REPLACE-EXISTING MOVE-AT ROW ;
: RENAME-AT ( n ^u8 n ^u8 -- n ) REPLACE-EXISTING MOVE-AT LIBC ;
: RENAME-AT-NOREPLACE ( n ^u8 ^u8 -- n ) {: dir src:^ dst:^ :}
   dir src dir dst 0 MOVE-AT LIBC ;

\ FlushFileBuffers writes the drive's cache through as well, so the three
\ syncs are one.
: FSYNC ( n -- n ) FLUSH-FILE 0<> OUTCOME LIBC ;
: FULL-SYNC ( n -- n ) FSYNC ;
: ORDER-SYNC ( n -- n ) FSYNC ;
\ Windows has no directory flush; MOVE-AT's rename is on disk already.
: DIR-SYNC ( n -- n ) drop 0 ;
: WRITEBACK-HINT ( n -- ) drop ;
: SYNCFS? ( -- bool ) false ;

private
38 constant ENOSYS

public
: SYNCFS ( n -- n ) drop -1 ENOSYS LIBC ;

private
: ZERO ( ^u8 n -- ) {: buf:^ len :} len 0 ?do 0 buf i + c! loop ;

\ FILE_BASIC_INFO: four FILETIMEs, which 0 leaves as they are, then the
\ attributes at 32, which 0 also leaves; FILE_ATTRIBUTE_NORMAL clears them.
40 SCRATCH-BUFFER: BASIC
0 constant BASIC-INFO
32 constant BASIC-ATTRS

\ The attributes a mode gives a file with attrs: READONLY without the
\ owner-write bit.
: MODE-ATTRIBUTES ( n n -- n ) {: attrs mode :}
   attrs ATTR-READONLY ATTR-NORMAL or invert and {: rest :}
   mode OWNER-WRITE and 0= if rest ATTR-READONLY or else rest then {: want :}
   want 0= if ATTR-NORMAL else want then ;

public
\ Only the owner-write bit counts, as READONLY; an unchanged file is not
\ written.
: FCHMOD ( n n -- n ) {: h mode :}
   h BASIC-INFO BASIC 40 FILE-INFO-EX 0= if FAILED LIBC exit then
   BASIC BASIC-ATTRS + LE:U32@ {: attrs :}
   attrs mode MODE-ATTRIBUTES {: want :}
   want attrs = if 0 exit then
   BASIC 32 ZERO
   want BASIC BASIC-ATTRS + LE:U32!
   h BASIC-INFO BASIC 40 SET-FILE-INFO 0<> OUTCOME LIBC ;

private
6 constant END-OF-FILE-INFO
8 SCRATCH-BUFFER: END-OF-FILE

public
: FTRUNCATE ( n n -- n ) {: h len :}
   len END-OF-FILE LE:U64!
   h END-OF-FILE-INFO END-OF-FILE 8 SET-FILE-INFO 0<> OUTCOME LIBC ;

private
\ OVERLAPPED: the offset's low and high halves at 16 and 20, the rest 0.
32 SCRATCH-BUFFER: OVL
38 constant ERROR-HANDLE-EOF

public
\ ReadFile at the offset, which also moves the handle's file pointer there
\ and past the bytes read; at or past the end it answers 0.
: PREAD ( n ^u8 n n -- n ) {: h buf:^ len off :}
   OVL 32 ZERO
   off $FFFFFFFF and OVL 16 + LE:U32!
   off 32 rshift OVL 20 + LE:U32!
   h buf len IO-MAX min GOT OVL PTR>N READ-FILE 0<> {: ok :}
   ok 0= FFI:ERRNO ERROR-HANDLE-EOF = and if 0 exit then
   ok MOVED LIBC ;

: LINK ( ^u8 ^u8 -- n ) {: old:^ new:^ :}
   AT-CWD old AT-CWD new WIDE-PAIR {: e :}
   e 0<> if -1 e LIBC exit then
   WIDE-B WIDE-A 0 HARD-LINK 0<> OUTCOME LIBC ;

\ The rows: Windows has neither, so a program that calls one is rejected
\ when it is linked.
: CHMOD ( ^u8 n -- n ) chmod ;
: SYMLINK ( ^u8 ^u8 -- n ) symlink ;

;package
