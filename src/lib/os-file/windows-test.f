\ E2E of OS-FILE:ACCESS's R_OK and W_OK against what the file system decides,
\ of a path past MAX_PATH and of renaming a folder or removing a tree whose file
\ is held open,
\ in a scratch folder under TMPDIR, and of a link named 3 spaces in the working
\ directory; the folder, its denies and the link are removed even when a case
\ fails. A windows-x86-64 program:
\ build it and run its MAIN by hand; it runs icacls, so it runs in no suite.
\ Fails on: a plain file or folder not readable or writable; a folder denied
\ adding entries writable or not readable; a folder held open without write
\ sharing not writable; a folder held open without read sharing readable; a
\ file denied reading readable; a read-only file writable; a missing path, or
\ one under a missing folder of C: or a missing share, not ENOENT; a nest of
\ folders past MAX_PATH that cannot be made or removed, or whose file cannot
\ be written, found, read, renamed or removed; the longest full path Windows
\ takes, under missing folders, not ENOENT, or one unit longer not
\ ENAMETOOLONG, or not ERROR_FILENAME_EXCED_RANGE from CreateFileW behind
\ `\\?\`; a relative path whose full path, its `./` collapsed, is LONGEST
\ units not ENOENT from both the access row and OPEN-RD, or one unit longer
\ not ENAMETOOLONG from both; a
\ name of NAME-MAX letters or spaces not ENOENT from each path row, the
\ open-rd, access, stat64, lstat64 and realpath rows, or one unit longer not
\ ENAMETOOLONG from each, nor ENAMETOOLONG under a folder, ENOTDIR under a file
\ and ENOENT under a missing folder, as Linux answers them; a missing path's
\ REALPATH after an EACCES from OPEN-ERRNO not ENOENT in OS-FILE:ERRNO;
\ OS-FILE:RESERVE not growing a file to its length or not allocating its
\ clusters, a store through MAP-WRITE not read back by another handle after
\ WRITE-BACK, after CHECK-WRITE-BACK or after MSYNC, MAP-WRITE of a read-only
\ handle not none with EACCES, RESERVE or MSYNC of a bad handle not -1 with
\ EBADF, or WRITE-BACK or CHECK-WRITE-BACK of an unmapped address not -1 with
\ ENOMEM; a link
\ named 3 spaces in the working directory, or 255 spaces in the scratch folder,
\ not made, seen by FS:SYMLINK? and read back, the second a directory link to a
\ folder; files named `a ` and `c.` not listed as given, or FS:EXISTS? not
\ seeing `a ` or seeing `a`; a path ending in `..` not its parent; `a./b`
\ made by FS:MAKE-DIRS not listed as `a.` holding `b`, or `a./b` and `c./.`
\ not found by the access row and OPEN-RD, or a link at `a./l` to `b` not a
\ directory link; NULL-PATH not taking a write or not
\ reading end of file; a file named NUL not an ordinary file FS:EXISTS? sees;
\ a link given in \??\ form to a folder not made a directory link;
\ a folder not renamed when its held file is closed 50 ms later, or not
\ answering EACCES while it stays held; a tree, or a file by its path, not
\ removed when its file, held without delete sharing, is closed 50 ms later;
\ a tree not answering E-FS-IO and EACCES while its file stays held; a folder
\ holding a file made before a listing time, one after it and one kept open
\ after plain FileDispositionInfo not failing its removal with ENOTEMPTY, or
\ OS-FILE-NOT-EMPTY:EVIDENCE not giving STATUS_DIRECTORY_NOT_EMPTY and marking
\ them skipped, late creator and late writer, and delete pending with
\ STATUS_DELETE_PENDING, or not ending in "and 2 more" within a cap that
\ holds one, or the folder not removed by REMOVE-TREE once the file closes.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/test/assert.f
require src/lib/codegen.f
require src/lib/string.f
require src/lib/adt/result.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/time.f
require src/lib/span.f
require src/lib/os-file/not-empty.f

package OS-FILE-WINDOWS-E2E
private

LIBRARY KERNEL32.dll
FUNCTION: CREATE-FILE CreateFileW ( ^u8 n n n n n n -- n ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: FILE-ATTRS GetFileAttributesW ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-FILE-INFO SetFileInformationByHandle ( n n ^u8 n -- i32 )
;FUNCTION
FUNCTION: FILE-INFO-EX GetFileInformationByHandleEx ( n n ^u8 n -- i32 )
;FUNCTION

4 constant R-OK
2 constant W-OK
$80000000 constant GENERIC-READ
1 constant FILE-SHARE-READ
3 constant OPEN-EXISTING
$02000000 constant BACKUP-SEMANTICS
-1 constant INVALID-HANDLE
-1 constant INVALID-ATTRS
$10 constant ATTR-DIRECTORY
206 constant ERROR-FILENAME-EXCED-RANGE

CODEGEN:BUFFER TEST-ROOT
CODEGEN:BUFFER TEST-PATH
CODEGEN:BUFFER NT-PATH
variable FIRST

: ROOT$ ( -- str ) TEST-ROOT CODEGEN:CONTENTS ;

\ The scratch folder's entry as a path, borrowed until the next AT.
: AT ( str -- str ) {: name:str :}
   TEST-PATH CODEGEN:RESET
   ROOT$ TEST-PATH CODEGEN:APPEND-STRING
   s" \" TEST-PATH CODEGEN:APPEND-STRING
   name TEST-PATH CODEGEN:APPEND-STRING
   TEST-PATH CODEGEN:CONTENTS ;

: RESULT-CODE ( result<n,n> -- n )
   MATCH result ok OF ENDOF err OF ENDOF ;MATCH ;

\ icacls's exit code for the path, the switch and its argument.
: ICACLS ( str str str -- n ) {: path:str switch:str arg:str :}
   [: path CMD:ARG+ switch CMD:ARG+ arg CMD:ARG+
      s" C:\Windows\System32\icacls.exe" TIME:FOREVER CMD:RUN-RC
      RESULT-CODE swap ;] CMD:WITH-COMMAND ;

\ Adds the deny ACE the argument spells, SID:(rights), to the path.
: DENY ( str str -- ) {: path:str rights:str :}
   path s" /deny" rights ICACLS 0 T= ;

: UNDENY ( str -- n ) s" /remove:d" s" *S-1-1-0" ICACLS ;

\ ACCESS's answer for the path and mode, and the errno a failure leaves.
: ACCESS? ( str n -- n n ) {: path:str mode :}
   path FS:>PATHZ mode OS-FILE:ACCESS FS:ERRNO ;

: GRANTED ( str n -- ) ACCESS? drop 0 T= ;

: DENIED ( str n n -- ) {: path:str mode want :}
   path mode ACCESS? want T= -1 T= ;

: TEST-MAKE ( -- )
   s" file" AT s" x" FS:WRITE-ALL
   s" dir" AT FS:MAKE-DIR
   s" no-add" AT FS:MAKE-DIR
   s" held" AT FS:MAKE-DIR
   s" unshared" AT FS:MAKE-DIR
   s" no-read" AT s" x" FS:WRITE-ALL
   s" read-only" AT s" x" FS:WRITE-ALL
   s" read-only" AT $124 FS:CHMOD-MODE ;

: TEST-PLAIN ( -- )
   s" a plain file answers 0 for R_OK and W_OK" T-LABEL
   s" file" AT R-OK GRANTED
   s" file" AT W-OK GRANTED
   s" a plain folder answers 0 for R_OK and W_OK" T-LABEL
   s" dir" AT R-OK GRANTED
   s" dir" AT W-OK GRANTED ;

: TEST-DENIED ( -- )
   s" icacls denies adding to a folder and reading a file" T-LABEL
   s" no-add" AT s" *S-1-1-0:(WD,AD)" DENY
   s" no-read" AT s" *S-1-1-0:(RD)" DENY
   s" a folder denied adding entries answers EACCES for W_OK" T-LABEL
   s" no-add" AT W-OK OS-FILE:EACCES DENIED
   s" a folder denied adding entries answers 0 for R_OK" T-LABEL
   s" no-add" AT R-OK GRANTED
   s" a file denied reading answers EACCES for R_OK" T-LABEL
   s" no-read" AT R-OK OS-FILE:EACCES DENIED ;

\ The path as UTF-16 with a NUL, in a vector the caller deletes.
: >WIDE ( str -- ^VEC:vector<u8> ) {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: wide:^ :}
   path wide UTF16:APPEND-UTF8>LE
   s\" \x00\x00" wide VEC:APPEND
   wide ;

\ The path's handle, or INVALID-HANDLE when the open fails.
: HOLD ( str n -- n ) {: path:str share :}
   path >WIDE {: wide:^ :}
   wide VEC:BYTES STR:DATA GENERIC-READ share 0 OPEN-EXISTING
   BACKUP-SEMANTICS 0 CREATE-FILE
   wide VEC:DELETE ;

: TEST-HELD ( -- )
   s" a folder held open without write sharing answers 0 for W_OK" T-LABEL
   s" held" AT FILE-SHARE-READ HOLD {: h :}
   h INVALID-HANDLE T<>
   s" held" AT W-OK GRANTED
   h CLOSE-HANDLE drop
   s" a folder held open without read sharing answers EACCES for R_OK" T-LABEL
   s" unshared" AT 0 HOLD {: u :}
   u INVALID-HANDLE T<>
   s" unshared" AT R-OK OS-FILE:EACCES DENIED
   u CLOSE-HANDLE drop ;

: TEST-OTHERS ( -- )
   s" a read-only file answers EACCES for W_OK" T-LABEL
   s" read-only" AT W-OK OS-FILE:EACCES DENIED
   s" a missing path answers ENOENT" T-LABEL
   s" missing" AT R-OK OS-FILE:ENOENT DENIED ;

\ A step's throw counts as a failure, its errno printed.
: RUNS ( [ -- ] -- ) catch {: code:n :}
   code 0<> if s" errno " type FS:ERRNO FMT:.INT cr then
   code 0 T= ;

: >BACKSLASH ( n -- n ) dup [char] / = if drop [char] \ then ;

\ The scratch folder's entry after the prefix, with each / made \: Win32
\ rewrites no / past `\??\` or `\\?\`.
: PREFIXED-AT ( str str -- str ) {: pre:str name:str :}
   NT-PATH CODEGEN:RESET
   pre NT-PATH CODEGEN:APPEND-STRING
   name AT {: path:str :}
   path STR:LEN 0 ?do
      path STR:DATA i + c@ >BACKSLASH NT-PATH CODEGEN:APPEND-BYTE
   loop
   NT-PATH CODEGEN:CONTENTS ;

\ The scratch folder's entry in NT form, \??\ and its path.
: NT-AT ( str -- str ) s" \??\" swap PREFIXED-AT ;

\ GetFileAttributesW's answer for the path: a link's own attributes.
: ATTRS ( str -- n ) {: path:str :}
   path >WIDE {: wide:^ :}
   wide VEC:BYTES STR:DATA FILE-ATTRS
   wide VEC:DELETE ;

\ Whether the scratch folder's link was made a directory link; read in
\ `\\?\` form, which Win32 takes past MAX_PATH and leaves the name as given.
: DIR-LINK? ( str -- bool )
   s" \\?\" swap PREFIXED-AT ATTRS {: a :}
   a INVALID-ATTRS <> a ATTR-DIRECTORY and 0<> and ;

\ Removes the link at the path if one is there, keeping the errno a failed
\ step left for RUNS.
: DROP-AT ( str -- ) {: path:str :}
   FS:ERRNO {: e :}
   [: path FS:REMOVE-FILE ;] catch drop
   e FS:CAUSE! ;

: DROP-LINK ( str -- ) AT DROP-AT ;


: NT-LINK ( -- )
   s" dir" s" nt-link" NT-AT FS:MAKE-SYMLINK
   s" nt-link" DIR-LINK? TTRUE ;

: TEST-NT-LINK ( -- )
   s" a link given as \??\ to a relative folder is a directory link" T-LABEL
   [: [: NT-LINK ;] [: s" nt-link" DROP-LINK ;] finally ;] RUNS ;

\ x under top's folder or share named as the scratch folder, which is missing.
: MISSING-UNDER ( str -- str ) {: top:str :}
   TEST-PATH CODEGEN:RESET
   top TEST-PATH CODEGEN:APPEND-STRING
   ROOT$ FS:BASENAME TEST-PATH CODEGEN:APPEND-STRING
   s" \x" TEST-PATH CODEGEN:APPEND-STRING
   TEST-PATH CODEGEN:CONTENTS ;

: GONE ( str -- ) {: path:str :}
   path FS:>PATHZ 0 OS-FILE:MKDIR FS:ERRNO OS-FILE:ENOENT T= -1 T=
   path FS:>PATHZ OS-FILE:OPEN-RD FS:ERRNO OS-FILE:ENOENT T= -1 T= ;

: TEST-MISSING ( -- )
   s" MKDIR and OPEN-RD under a missing folder of C: answer ENOENT" T-LABEL
   s" C:\" MISSING-UNDER GONE
   s" MKDIR and OPEN-RD under a missing share answer ENOENT" T-LABEL
   s" \\localhost\" MISSING-UNDER GONE ;

\ The longest full path Windows takes: `\\?\` before it and a NUL after it
\ fill WIDE-UNITS.
: LONGEST ( -- n ) OS-FILE-ABI:WIDE-UNITS 1- s" \\?\" STR:LEN - ;
255 constant NAME-MAX                   \ NTFS's UTF-16 units in a name
260 constant MAX-PATH                   \ Win32's units without `\\?\`
1024 constant DISK-BYTES                \ longest path a test makes on disk
2 constant DEPTH                        \ the nest's folders
100 constant PART                       \ UTF-16 units of a nest's name
variable FOLDERS                        \ the far path's NAME-MAX folders
variable LAST-UNITS                     \ the far path's last folder
variable FILE-UNITS
CODEGEN:BUFFER FOLDER-BUF
CODEGEN:BUFFER LEAF-BUF
CODEGEN:BUFFER NEST-PATH
CODEGEN:BUFFER NEST-OTHER
16 BUFFER: READ-BACK

\ Four UTF-16 units: a, U+4E00, and U+1F600 as a surrogate pair.
: MIXED ( -- str ) s\" a\xE4\xB8\x80\xF0\x9F\x98\x80" ;

: GROW ( n n ^n -- n ) {: done units buf:^ :}
   done 4 + units > if
      [char] a buf CODEGEN:APPEND-BYTE  done 1+ exit
   then
   MIXED buf CODEGEN:APPEND-STRING  done 4 + ;

\ A name of units UTF-16 units in buf: c, then MIXED while it fits, then a's.
: NAME ( n n ^n -- str ) {: units c buf:^ :}
   buf CODEGEN:RESET  c buf CODEGEN:APPEND-BYTE
   1 begin dup units < while units buf GROW repeat drop
   buf CODEGEN:CONTENTS ;

: FROM-ROOT ( ^n -- ) {: buf:^ :}
   buf CODEGEN:RESET  ROOT$ buf CODEGEN:APPEND-STRING ;

: ENTRY+ ( str ^n -- ) {: name:str buf:^ :}
   s" \" buf CODEGEN:APPEND-STRING  name buf CODEGEN:APPEND-STRING ;

\ The scratch folder's nest depth folders deep, then the file named from c
\ unless c is 0, in buf.
: NEST ( ^n n n -- str ) {: buf:^ depth c :}
   buf FROM-ROOT
   depth 0 ?do PART [char] d FOLDER-BUF NAME buf ENTRY+ loop
   c 0<> if PART c LEAF-BUF NAME buf ENTRY+ then
   buf CODEGEN:CONTENTS ;

: IN-NEST ( n -- str ) NEST-PATH DEPTH rot NEST ;

: READS ( str str -- ) {: path:str want:str :}
   path READ-BACK 16 FS:READ-ALL {: got :}
   READ-BACK got >str want T$= ;

: NEST-RUN ( -- )
   NEST-PATH DEPTH 0 NEST FS:MAKE-DIRS
   [char] f IN-NEST s" long" FS:WRITE-ALL
   [char] f IN-NEST FS:FILE? TTRUE
   [char] f IN-NEST s" long" READS
   [char] f IN-NEST  NEST-OTHER DEPTH [char] m NEST  FS:RENAME-FILE
   [char] m IN-NEST s" long" READS
   [char] m IN-NEST FS:REMOVE-FILE
   DEPTH 0 ?do NEST-PATH DEPTH i - 0 NEST FS:REMOVE-DIR loop ;

\ Nothing is made unless the nest's file fits DISK-BYTES.
: TEST-NEST ( -- )
   s" the nest's file is past MAX_PATH and fits DISK-BYTES" T-LABEL
   [char] f IN-NEST {: path:str :}
   path UTF16:UNITS MAX-PATH > TTRUE
   path STR:LEN DISK-BYTES < {: fits :}
   fits TTRUE
   fits if
      s" a nest is made, its file written, found, read, renamed and removed"
      T-LABEL
      [: NEST-RUN ;] RUNS
   then ;

\ LONGEST units under the scratch folder: FOLDERS of NAME-MAX units, a last
\ folder, and a file name short enough that one unit more is still a name.
: SHAPE ( -- )
   LONGEST ROOT$ UTF16:UNITS - {: rest :}
   rest 4 - NAME-MAX 1+ / FOLDERS !
   rest FOLDERS @ NAME-MAX 1+ * - 2 - {: both :}
   both 1- NAME-MAX 1- min FILE-UNITS !
   both FILE-UNITS @ - LAST-UNITS ! ;

: FOLDER ( n -- str )
   FOLDERS @ < if NAME-MAX else LAST-UNITS @ then
   [char] x FOLDER-BUF NAME ;

\ The far path, more units past LONGEST, in NEST-PATH; its folders are never
\ made.
: FAR ( n -- str ) {: more :}
   NEST-PATH FROM-ROOT
   FOLDERS @ 1+ 0 ?do i FOLDER NEST-PATH ENTRY+ loop
   FILE-UNITS @ more + [char] f LEAF-BUF NAME NEST-PATH ENTRY+
   NEST-PATH CODEGEN:CONTENTS ;

: FAR-READ ( n -- ) FAR READ-BACK 16 FS:READ-ALL drop ;

\ CreateFileW's GetLastError for `\\?\` and the far path one unit past
\ LONGEST; the open must fail.
: FAR-OPEN ( -- n )
   TEST-PATH CODEGEN:RESET
   s" \\?\" TEST-PATH CODEGEN:APPEND-STRING
   1 FAR TEST-PATH CODEGEN:APPEND-STRING
   TEST-PATH CODEGEN:CONTENTS >WIDE {: wide:^ :}
   wide VEC:BYTES STR:DATA GENERIC-READ 0 0 OPEN-EXISTING
   BACKUP-SEMANTICS 0 CREATE-FILE  FFI:ERRNO {: h e :}
   wide VEC:DELETE
   h INVALID-HANDLE T=  e ;

: TEST-FAR ( -- )
   SHAPE
   s" the far path is LONGEST UTF-16 units" T-LABEL
   0 FAR UTF16:UNITS LONGEST T=
   s" at LONGEST units a missing folder is ENOENT" T-LABEL
   [: 0 FAR-READ ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   s" one unit more is ENAMETOOLONG" T-LABEL
   [: 1 FAR-READ ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENAMETOOLONG T=
   s" CreateFileW one unit more is ERROR_FILENAME_EXCED_RANGE" T-LABEL
   FAR-OPEN ERROR-FILENAME-EXCED-RANGE T= ;

CODEGEN:BUFFER REL-PATH

\ The working directory's UTF-16 units and the separator a relative path
\ joined to it gains.
: BASE-UNITS ( -- n )
   FS:CURRENT-DIR {: cwd:str :}
   cwd UTF16:UNITS
   cwd STR:DATA cwd STR:LEN + 1- c@ [char] / <> if 1+ then ;

200 constant REL-PART                   \ letters of a relative path's folder

\ A relative path both layers build as n UTF-16 units past BASE-UNITS: `./`,
\ which collapses, then missing folders of REL-PART letters, then a missing
\ name of at least 16 letters.
: REL ( n -- str ) {: n :}
   s" habu-rel-missing" {: leaf:str :}
   n leaf STR:LEN - {: k :}
   REL-PATH CODEGEN:RESET
   s" ./" REL-PATH CODEGEN:APPEND-STRING
   k REL-PART 1+ / 0 ?do
      REL-PART 0 ?do [char] d REL-PATH CODEGEN:APPEND-BYTE loop
      [char] / REL-PATH CODEGEN:APPEND-BYTE
   loop
   leaf REL-PATH CODEGEN:APPEND-STRING
   k REL-PART 1+ mod 0 ?do [char] x REL-PATH CODEGEN:APPEND-BYTE loop
   REL-PATH CODEGEN:CONTENTS ;

\ ACCESS's F_OK, the access row alone, and OPEN-RD, OS-FILE's own resolve,
\ both fail on the path with the errno.
: BOTH ( str n -- ) {: path:str want :}
   path FS:>PATHZ 0 OS-FILE:ACCESS -1 T=  FS:ERRNO want T=
   path FS:>PATHZ OS-FILE:OPEN-RD -1 T=  FS:ERRNO want T= ;

\ Both take a relative path whose full path, its `./` collapsed, is LONGEST
\ units, and refuse one unit more.
: TEST-RELATIVE ( -- )
   LONGEST BASE-UNITS - {: n :}
   s" a relative path built at LONGEST units is ENOENT from both" T-LABEL
   n REL UTF16:UNITS n 2 + T=
   n REL OS-FILE:ENOENT BOTH
   s" one unit more is ENAMETOOLONG from both, not ENOENT" T-LABEL
   n 1+ REL OS-FILE:ENAMETOOLONG BOTH ;

CODEGEN:BUFFER NAME-PATH
FS-ABI:STAT-BYTES BUFFER: STAT-OUT
512 constant REAL-BYTES
REAL-BYTES BUFFER: REAL-OUT

\ The prefix and n copies of the byte c.
: LONG-NAME ( str n n -- str ) {: pre:str n c :}
   NAME-PATH CODEGEN:RESET
   pre NAME-PATH CODEGEN:APPEND-STRING
   n 0 ?do c NAME-PATH CODEGEN:APPEND-BYTE loop
   NAME-PATH CODEGEN:CONTENTS ;

\ Each path row, open-rd, ACCESS's F_OK, stat64, lstat64 and realpath, fails on
\ the path with the errno.
: ROWS ( str n -- ) {: path:str want :}
   path FS:>PATHZ open-rd -1 T=  FS:ERRNO want T=
   path FS:>PATHZ 0 OS-FILE:ACCESS -1 T=  FS:ERRNO want T=
   path FS:>PATHZ STAT-OUT OS-FILE:STAT64 -1 T=  FS:ERRNO want T=
   path FS:>PATHZ STAT-OUT OS-FILE:LSTAT64 -1 T=  FS:ERRNO want T=
   path FS:>PATHZ REAL-OUT REAL-BYTES SPAN:MAKE OS-FILE:REALPATH -1 T=
   FS:ERRNO want T= ;

\ A failed REALPATH answers its own errno through OS-FILE:ERRNO, as POSIX's
\ does, not the one an earlier libc-named word left there.
: TEST-REAL-CAUSE ( -- )
   s" REALPATH of a missing file after an EACCES answers ENOENT in ERRNO"
   T-LABEL
   s" no-read" AT FS:>PATHZ FS:O-RDONLY 0 OS-FILE:OPEN-ERRNO -1 T=
   OS-FILE:ERRNO OS-FILE:EACCES T=
   s" absent" AT FS:>PATHZ REAL-OUT REAL-BYTES SPAN:MAKE OS-FILE:REALPATH -1 T=
   OS-FILE:ERRNO OS-FILE:ENOENT T= ;

65536 constant MAP-LEN
\ FileStandardInfo's class and FILE_STANDARD_INFO: AllocationSize, then
\ EndOfFile, then the links and two flags.
1 constant STANDARD-INFO
24 constant STANDARD-BYTES
STANDARD-BYTES BUFFER: STANDARD
\ A handle past the handle table's reach: every call answers
\ ERROR_INVALID_HANDLE.
$3FFFFFFC constant BAD-HANDLE

: MAP-BYTE ( n n -- n ) {: fd off :}
   fd READ-BACK 1 off OS-FILE:PREAD 1 T=
   READ-BACK c@ ;

\ Another handle reads the spill's first and last bytes as the two given.
: SPILL-HOLDS ( n n -- ) {: b0 b1 :}
   s" spill" AT FS:>PATHZ OS-FILE:OPEN-RD {: r :}
   r 0 >= TTRUE
   r 0 >= if
      r 0 MAP-BYTE b0 T=  r MAP-LEN 1- MAP-BYTE b1 T=
      r OS-FILE:CLOSE
   then ;

\ Another handle reads the bytes before MSYNC runs.
: MAP-WRITTEN-BACK ( n ^u8 -- ) {: fd at:^ :}
   s" a store through MAP-WRITE reads back after WRITE-BACK" T-LABEL
   fd at MAP-LEN OS-FILE:WRITE-BACK 0 T=
   $A5 $3C SPILL-HOLDS ;

\ Another store, which another handle reads after CHECK-WRITE-BACK: on
\ Windows it writes back as WRITE-BACK does.
: MAP-CHECKED-BACK ( n ^u8 -- ) {: fd at:^ :}
   $5A at c!  $C3 at MAP-LEN 1- + c!
   s" a store through MAP-WRITE reads back after CHECK-WRITE-BACK" T-LABEL
   fd at MAP-LEN OS-FILE:CHECK-WRITE-BACK 0 T=
   $5A $C3 SPILL-HOLDS ;

: MAP-SYNCED ( n ^u8 -- ) {: fd at:^ :}
   $A5 at c!  $3C at MAP-LEN 1- + c!
   fd at MAP-WRITTEN-BACK
   fd at MAP-CHECKED-BACK
   s" a store through MAP-WRITE reads back after MSYNC" T-LABEL
   fd at MAP-LEN OS-FILE:MSYNC 0 T=
   s" MSYNC of a bad handle answers -1 with EBADF" T-LABEL
   BAD-HANDLE at MAP-LEN OS-FILE:MSYNC -1 T=
   OS-FILE:ERRNO OS-FILE:EBADF T=
   at MAP-LEN OS-FILE:UNMAP-FILE 0 T=
   s" WRITE-BACK of an unmapped address answers -1 with ENOMEM" T-LABEL
   fd at MAP-LEN OS-FILE:WRITE-BACK -1 T=
   OS-FILE:ERRNO OS-FILE:ENOMEM T=
   s" CHECK-WRITE-BACK of an unmapped address answers -1 with ENOMEM" T-LABEL
   fd at MAP-LEN OS-FILE:CHECK-WRITE-BACK -1 T=
   OS-FILE:ERRNO OS-FILE:ENOMEM T= ;

: MAPPED ( n -- ) {: fd :}
   s" RESERVE grows a file and allocates its clusters" T-LABEL
   fd MAP-LEN OS-FILE:RESERVE 0 T=
   fd STANDARD-INFO STANDARD STANDARD-BYTES FILE-INFO-EX 0<> TTRUE
   STANDARD 8 + LE:U64@ MAP-LEN T=
   STANDARD LE:U64@ MAP-LEN >= TTRUE
   s" MAP-WRITE maps a read-write handle" T-LABEL
   fd MAP-LEN OS-FILE:MAP-WRITE MATCH nullable
      none OF T-FAIL ENDOF
      some OF fd swap MAP-SYNCED ENDOF
   ;MATCH ;

: MAP-READ-ONLY ( n -- ) {: fd :}
   fd 0 MAP-BYTE $A5 T=  fd MAP-LEN 1- MAP-BYTE $3C T=
   s" MAP-WRITE of a read-only handle answers none with EACCES" T-LABEL
   fd MAP-LEN OS-FILE:MAP-WRITE MATCH nullable
      none OF OS-FILE:ERRNO OS-FILE:EACCES T= ENDOF
      some OF MAP-LEN OS-FILE:UNMAP-FILE drop T-FAIL ENDOF
   ;MATCH ;

\ A file reserved, mapped read-write and synced, read back by another handle.
: TEST-MAP ( -- )
   s" a scratch file opens to read and write" T-LABEL
   s" spill" AT FS:>PATHZ FS:O-RDWR FS:O-CREAT or FS:MODE-0644 OS-FILE:OPEN
   {: fd :}
   fd 0 >= TTRUE
   fd 0 < if exit then
   fd MAPPED
   fd OS-FILE:CLOSE
   s" a separate handle reads the stored bytes" T-LABEL
   s" spill" AT FS:>PATHZ OS-FILE:OPEN-RD {: r :}
   r 0 >= TTRUE
   r 0 >= if r MAP-READ-ONLY r OS-FILE:CLOSE then
   s" RESERVE of a bad handle answers -1 with EBADF" T-LABEL
   BAD-HANDLE MAP-LEN OS-FILE:RESERVE -1 T=
   OS-FILE:ERRNO OS-FILE:EBADF T= ;

\ A link to itself, which the prefix's open reaches only without its trailing
\ separator: ELOOP, as Linux's walk answers.
: LOOP-LONG ( -- )
   s" loop" s" loop" AT FS:MAKE-SYMLINK
   s" loop\" AT NAME-MAX 1+ [char] a LONG-NAME OS-FILE:ELOOP ROWS ;

\ A component past NAME-MAX fails as Linux's walk, links followed, fails first:
\ the path's first component, or one under a folder, is ENAMETOOLONG; under a
\ file ENOTDIR, under a missing folder ENOENT. A blank one counts as any
\ other.
: TEST-NAMES ( -- )
   NAME-MAX 1+ {: long :}
   s" a name of NAME-MAX letters or spaces is ENOENT from each path row" T-LABEL
   s" " NAME-MAX [char] a LONG-NAME OS-FILE:ENOENT ROWS
   s" " NAME-MAX STR:SPACE LONG-NAME OS-FILE:ENOENT ROWS
   s" after a drive a name of NAME-MAX letters is ENOENT from each path row" T-LABEL
   s" C:" NAME-MAX [char] a LONG-NAME OS-FILE:ENOENT ROWS
   s" C:" NAME-MAX [char] a LONG-NAME OS-FILE:ENOENT BOTH
   s" one unit more is ENAMETOOLONG from each, letters or spaces" T-LABEL
   s" " long [char] a LONG-NAME OS-FILE:ENAMETOOLONG ROWS
   s" " long STR:SPACE LONG-NAME OS-FILE:ENAMETOOLONG ROWS
   s" under a folder it is ENAMETOOLONG from each path row" T-LABEL
   s" dir\" AT long [char] a LONG-NAME OS-FILE:ENAMETOOLONG ROWS
   s" under a file it is ENOTDIR from each path row" T-LABEL
   s" file\" AT long [char] a LONG-NAME OS-FILE:ENOTDIR ROWS
   s" under a missing folder it is ENOENT from each path row" T-LABEL
   s" missing\" AT long [char] a LONG-NAME OS-FILE:ENOENT ROWS
   s" under a link to itself it is ELOOP from each path row" T-LABEL
   [: [: LOOP-LONG ;] [: s" loop" DROP-LINK ;] finally ;] RUNS ;

REAL-BYTES BUFFER: REAL-UP
64 constant LISTED-BYTES
LISTED-BYTES BUFFER: LISTED

\ A link at the path to the target, which FS:SYMLINK? sees and READ-LINK reads
\ back.
: LINKED ( str str -- ) {: target:str path:str :}
   target path FS:MAKE-SYMLINK
   path FS:SYMLINK? TTRUE
   path READ-BACK 16 SPAN:MAKE FS:READ-LINK {: n :}
   READ-BACK n >str target T$= ;

\ The path's final path, links followed, in dst's REAL-BYTES.
: REAL-IN ( str ^u8 -- str ) {: path:str dst:^ :}
   path FS:>PATHZ dst REAL-BYTES SPAN:MAKE OS-FILE:REALPATH {: n :}
   n 0 >= TTRUE
   dst n 0 max >str ;

\ Both layers keep a last component as given, which Win32 path rules would
\ strip of trailing spaces and dots or make a device, and make a last `..` its
\ parent.
: TEST-AS-GIVEN ( -- )
   s" a link named 3 spaces in the working directory is made and read back"
   T-LABEL
   [: [: s" x" s" " 3 STR:SPACE LONG-NAME LINKED ;]
      [: s" " 3 STR:SPACE LONG-NAME DROP-AT ;] finally ;] RUNS
   s" one named NAME-MAX spaces is a directory link to a folder, read back"
   T-LABEL
   [: [: s" dir" s" " NAME-MAX STR:SPACE LONG-NAME AT LINKED
         s" " NAME-MAX STR:SPACE LONG-NAME DIR-LINK? TTRUE ;]
      [: s" " NAME-MAX STR:SPACE LONG-NAME DROP-LINK ;] finally ;] RUNS
   s" as-given" AT FS:MAKE-DIR
   s" as-given\a " AT s" x" FS:WRITE-ALL
   s" as-given\c." AT s" x" FS:WRITE-ALL
   s" files named `a ` and `c.` are listed as given" T-LABEL
   s" as-given" AT LISTED LISTED-BYTES FS-LIST:NAMES {: n :}
   LISTED n >str s\" a \nc." T$=
   s" FS:EXISTS? sees `a ` and not `a`" T-LABEL
   s" as-given\a " AT FS:EXISTS? TTRUE
   s" as-given\a" AT FS:EXISTS? TFALSE
   s" a path ending in `..` is its parent" T-LABEL
   s" as-given\.." AT R-OK GRANTED
   s" as-given\.." AT REAL-OUT REAL-IN  ROOT$ REAL-UP REAL-IN  T$=
   s" a file named NUL is an ordinary file, as on Linux" T-LABEL
   [: s" NUL" AT s" x" FS:WRITE-ALL ;] RUNS
   s" NUL" AT FS:EXISTS? TTRUE
   [: s" NUL" AT s" x" READS ;] RUNS ;

\ The access row alone and OPEN-RD, OS-FILE's own resolve, both find the path.
: FOUND ( str -- ) {: path:str :}
   path FS:>PATHZ 0 OS-FILE:ACCESS 0 T=
   path FS:>PATHZ OS-FILE:OPEN-RD {: fd :}
   fd 0 >= TTRUE
   fd 0 >= if fd OS-FILE:CLOSE then ;

\ Both layers keep every component as given, not only the last, which Win32
\ path rules would strip of a trailing dot: `a.` before `b` and `c.` before `.`
\ name themselves.
: TEST-INNER ( -- )
   s" FS:MAKE-DIRS makes `a./b` as `a.` holding `b`" T-LABEL
   [: s" inner\a./b" AT FS:MAKE-DIRS ;] RUNS
   s" inner" AT LISTED LISTED-BYTES FS-LIST:NAMES {: n :}
   LISTED n >str s" a." T$=
   s" inner\a." AT LISTED LISTED-BYTES FS-LIST:NAMES {: m :}
   LISTED m >str s" b" T$=
   s" `a./b` is found by the access row and OPEN-RD" T-LABEL
   s" inner\a./b" AT FOUND
   s" `c./.` names `c.` in the access row and OPEN-RD" T-LABEL
   s" inner\c." AT FS:MAKE-DIR
   s" inner\c./." AT FOUND
   s" a link at `a./l` to `b` is a directory link" T-LABEL
   [: [: s" b" s" inner\a./l" AT FS:MAKE-SYMLINK
         s" inner\a./l" DIR-LINK? TTRUE ;]
      [: s" inner\a./l" DROP-LINK ;] finally ;] RUNS ;

\ NULL-PATH, a device path, stays the null device though a bare NUL is a name.
: TEST-NULL ( -- )
   s" NULL-PATH takes a write" T-LABEL
   OS-FILE:NULL-PATH STR:DATA FS:O-WRONLY 0 OS-FILE:OPEN {: w :}
   w -1 T<>
   w 0 < if exit then
   w s" x" OS-FILE:WRITE 1 T=
   w OS-FILE:CLOSE
   s" NULL-PATH reads end of file" T-LABEL
   OS-FILE:NULL-PATH STR:DATA open-rd {: r :}
   r -1 T<>
   r 0 < if exit then
   r READ-BACK 16 SPAN:MAKE OS-FILE:READ 0 T=
   r OS-FILE:CLOSE ;

variable BUSY-FD

\ Holds the scratch folder's entry open with OS-FILE's own open, which is
\ enough to keep its folder from being renamed.
: HOLD-BUSY ( str -- )
   AT FS:>PATHZ OS-FILE:OPEN-RD dup BUSY-FD ! -1 T<> ;

: RELEASE ( -- )
   50 >MS TASK:SLEEP
   BUSY-FD @ OS-FILE:CLOSE
   0 TASK:RETURN ;

: MOVED-BUSY ( -- str )
   NEST-OTHER FROM-ROOT  s" busy-moved" NEST-OTHER ENTRY+
   NEST-OTHER CODEGEN:CONTENTS ;

: TEST-BUSY ( -- )
   s" busy" AT FS:MAKE-DIR
   s" busy\f" AT s" x" FS:WRITE-ALL
   s" a folder is renamed once its file held open is closed" T-LABEL
   s" busy\f" HOLD-BUSY
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   ['] RELEASE t TASK:ACTIVATE
   [: s" busy" AT MOVED-BUSY FS:RENAME-FILE ;] RUNS
   t TASK:JOIN RESULT-CODE 0 T=
   t TASK:FREE ;

: TEST-HELD-BUSY ( -- )
   s" a folder whose file stays held answers EACCES" T-LABEL
   s" busy-moved\f" HOLD-BUSY
   [: MOVED-BUSY s" busy" AT FS:RENAME-FILE ;] catch 0<> TTRUE
   FS:ERRNO OS-FILE:EACCES T=
   BUSY-FD @ OS-FILE:CLOSE ;

\ FILE_SHARE_READ|FILE_SHARE_WRITE: a hold that refuses an open for DELETE.
3 constant SHARE-NO-DELETE
variable HOLD-H

\ A folder and its file, which the test holds open without FILE_SHARE_DELETE.
: HOLD-TREE ( str str -- ) {: dir:str file:str :}
   dir AT FS:MAKE-DIR
   file AT s" x" FS:WRITE-ALL
   file AT SHARE-NO-DELETE HOLD dup HOLD-H !
   INVALID-HANDLE T<> ;

: RELEASE-HOLD ( -- )
   50 >MS TASK:SLEEP
   HOLD-H @ CLOSE-HANDLE drop
   0 TASK:RETURN ;

\ The removal runs while a task closes HOLD-H 50 ms later; then path is gone.
: REMOVED-ONCE-RELEASED ( str [ -- ] -- ) {: path:str remove :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   ['] RELEASE-HOLD t TASK:ACTIVATE
   remove RUNS
   t TASK:JOIN RESULT-CODE 0 T=
   t TASK:FREE
   path AT FS:EXISTS? TFALSE ;

: TEST-REMOVE-RELEASED ( -- )
   s" a tree is removed once its file held without delete sharing is closed"
   T-LABEL
   s" released" s" released\f" HOLD-TREE
   s" released" [: s" released" AT FS:REMOVE-TREE ;] REMOVED-ONCE-RELEASED
   s" a file held without delete sharing is removed by its path once closed"
   T-LABEL
   s" lone" s" lone\f" HOLD-TREE
   s" lone\f" [: s" lone\f" AT FS:REMOVE-FILE ;] REMOVED-ONCE-RELEASED ;

: TEST-REMOVE-HELD ( -- )
   s" a tree whose file stays held without delete sharing answers EACCES"
   T-LABEL
   s" kept" s" kept\f" HOLD-TREE
   [: s" kept" AT FS:REMOVE-TREE ;] catch E-FS-IO T=
   FS:ERRNO OS-FILE:EACCES T=
   HOLD-H @ CLOSE-HANDLE drop ;

\ DELETE with all sharing, and FILE_DISPOSITION_INFO's class.
$10000 constant DELETE-ACCESS
7 constant SHARE-ALL
4 constant DISPOSITION-INFO
variable PENDING-H
8 BUFFER: DISPOSE-REC
4096 constant EVIDENCE-BYTES
EVIDENCE-BYTES BUFFER: EVIDENCE-BUF

\ The path opened for DELETE with all sharing and marked for delete by plain
\ FileDispositionInfo, in PENDING-H: its name stays listed while it is open.
: MARK-PENDING ( str -- ) {: path:str :}
   path >WIDE {: wide:^ :}
   wide VEC:BYTES STR:DATA DELETE-ACCESS SHARE-ALL 0 OPEN-EXISTING 0 0
   CREATE-FILE
   wide VEC:DELETE
   dup PENDING-H ! INVALID-HANDLE T<>
   1 DISPOSE-REC c!
   PENDING-H @ DISPOSITION-INFO DISPOSE-REC 1 SET-FILE-INFO 0<> TTRUE ;

\ The scratch folder's handle, for removals under it.
: ROOT-DIR ( -- n )
   OS-FILE:AT-CWD ROOT$ FS:>PATHZ OS-FILE:OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT ;

\ The removal of `full` under dir and, straight after, its evidence in cap
\ bytes: the removal's answer, its errno and the text.
: FULL-EVIDENCE ( n n n -- n n str ) {: dir listed cap :}
   dir s\" full\z" STR:DATA OS-FILE:AT-REMOVEDIR OS-FILE:UNLINK-AT {: rc :}
   OS-FILE:ERRNO {: e :}
   dir s\" full\z" STR:DATA listed EVIDENCE-BUF cap
   OS-FILE-NOT-EMPTY:EVIDENCE {: k :}
   rc e EVIDENCE-BUF k >str ;

: IDX ( option<idx> -- n )
   MATCH option
     none OF -1 ENDOF
     some OF IDX>N ENDOF
   ;MATCH ;

: HAS? ( str str -- bool ) STR:FIND-SUB IDX 0 >= ;

\ The text's entry that starts with name, up to the next `;`; empty when
\ the text has none.
: ENTRY ( str str -- str ) {: text:str name:str :}
   text name STR:FIND-SUB IDX {: at :}
   at 0 < if s" " exit then
   text STR:DATA at + text STR:LEN at - >str {: rest:str :}
   rest s" ;" STR:FIND-SUB IDX {: end :}
   end 0 < if rest exit then
   rest STR:DATA end >str ;

: MARKED ( str str str -- ) {: text:str name:str mark:str :}
   text name ENTRY mark STR:ENDS-WITH? TTRUE ;

: NOT-EMPTY-RUN ( n n -- ) {: dir listed :}
   s" the folder's removal fails with ENOTEMPTY" T-LABEL
   dir listed EVIDENCE-BYTES FULL-EVIDENCE {: rc e text:str :}
   rc -1 T=  e OS-FILE:ENOTEMPTY T=
   s" the evidence gives STATUS_DIRECTORY_NOT_EMPTY" T-LABEL
   text s" ; NTSTATUS 0xC0000101 at " HAS? TTRUE
   s" an entry made before the listing is skipped" T-LABEL
   text s" `early`" s"  open 0 skipped" MARKED
   s" an entry made after it is a late creator and writer" T-LABEL
   text s" `late`" s"  open 0 late creator, late writer" MARKED
   s" an entry kept open after plain disposition is delete pending" T-LABEL
   text s" `pending`" s"  open 0xC0000056 delete pending" MARKED
   s" every entry fits 4096 bytes" T-LABEL
   text s" more" HAS? TFALSE
   s" a cap that holds one entry counts the other two" T-LABEL
   dir listed 300 FULL-EVIDENCE {: rc2 e2 cut:str :}
   cut STR:LEN 300 <= TTRUE
   cut s" `early`" HAS? TTRUE
   cut s" ; and 2 more" STR:ENDS-WITH? TTRUE ;

: TEST-NOT-EMPTY ( -- )
   s" full" AT FS:MAKE-DIR
   s" full\early" AT s" x" FS:WRITE-ALL
   s" full\pending" AT s" x" FS:WRITE-ALL
   s" full\pending" AT MARK-PENDING
   50 >MS TASK:SLEEP
   epoch-ns {: listed :}
   50 >MS TASK:SLEEP
   s" full\late" AT s" x" FS:WRITE-ALL
   ROOT-DIR {: dir :}
   dir 0 >= TTRUE
   [: dir listed NOT-EMPTY-RUN ;] [: dir OS-FILE:CLOSE ;] finally
   PENDING-H @ CLOSE-HANDLE drop
   s" the folder is removed once the pending file is closed" T-LABEL
   [: s" full" AT FS:REMOVE-TREE ;] RUNS
   s" full" AT FS:EXISTS? TFALSE ;

: TEST-RUN ( -- )
   TEST-MAKE TEST-PLAIN TEST-DENIED TEST-HELD TEST-OTHERS TEST-MISSING
   TEST-REAL-CAUSE TEST-MAP
   TEST-NT-LINK TEST-NEST TEST-FAR TEST-RELATIVE TEST-NAMES TEST-AS-GIVEN
   TEST-INNER TEST-NULL TEST-BUSY
   TEST-HELD-BUSY TEST-REMOVE-RELEASED TEST-REMOVE-HELD TEST-NOT-EMPTY ;

: KEEP ( n -- ) FIRST @ 0= if FIRST ! else drop then ;

\ Each step runs even when one before it failed; the first failure is reported.
: TEST-CLEANUP ( -- )
   0 FIRST !
   [: s" no-add" AT UNDENY KEEP ;] catch KEEP
   [: s" no-read" AT UNDENY KEEP ;] catch KEEP
   [: ROOT$ FS:REMOVE-TREE ;] catch KEEP
   s" every deny and the scratch folder are removed" T-LABEL FIRST @ 0 T= ;

global
: MAIN ( -- )
   T-RESET
   s" habu-access" FS:MKTEMP-DIR {: root:str :}
   TEST-ROOT CODEGEN:RESET root TEST-ROOT CODEGEN:APPEND-STRING
   [: TEST-RUN ;] [: TEST-CLEANUP ;] finally
   T-REPORT ;
private
;package
