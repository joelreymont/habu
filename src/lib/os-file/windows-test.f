\ E2E of OS-FILE:ACCESS's R_OK and W_OK against what the file system decides,
\ of a path past MAX_PATH and of renaming a folder whose file is held open,
\ in a scratch folder under TMPDIR whose denies
\ and itself are removed even when a case fails. A windows-x86-64 program:
\ build it and run its MAIN by hand; it runs icacls, so it runs in no suite.
\ Fails on: a plain file or folder not readable or writable; a folder denied
\ adding entries writable or not readable; a folder held open without write
\ sharing not writable; a folder held open without read sharing readable; a
\ file denied reading readable; a read-only file writable; a missing path, or
\ one under a missing folder of C: or a missing share, not ENOENT; a nest of
\ folders past 300 UTF-16 units that cannot be made or removed, or whose file
\ cannot be written, read, renamed or removed; a link given in \??\ form to a
\ folder not made a directory link; a folder not renamed when its held file
\ is closed 50 ms later, or not answering EACCES while it stays held.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/fs-mutate.f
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
require src/lib/fmt.f
require src/lib/task.f

package OS-FILE-WINDOWS-E2E
private

LIBRARY KERNEL32.dll
FUNCTION: CREATE-FILE CreateFileW ( ^u8 n n n n n n -- n ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: FILE-ATTRS GetFileAttributesW ( ^u8 -- i32 ) ;FUNCTION

4 constant R-OK
2 constant W-OK
$80000000 constant GENERIC-READ
1 constant FILE-SHARE-READ
3 constant OPEN-EXISTING
$02000000 constant BACKUP-SEMANTICS
-1 constant INVALID-HANDLE
-1 constant INVALID-ATTRS
$10 constant ATTR-DIRECTORY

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
      s" C:\Windows\System32\icacls.exe" PROCESS:WAIT-FOREVER CMD:RUN-RC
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

\ GetFileAttributesW's answer for the path: a link's own attributes.
: ATTRS ( str -- n ) {: path:str :}
   path >WIDE {: wide:^ :}
   wide VEC:BYTES STR:DATA FILE-ATTRS
   wide VEC:DELETE ;

\ Whether the scratch folder's link was made a directory link.
: DIR-LINK? ( str -- bool )
   AT ATTRS {: a :}
   a INVALID-ATTRS <> a ATTR-DIRECTORY and 0<> and ;

\ Removes the scratch folder's link if it was made, keeping the errno a failed
\ step left for RUNS.
: DROP-LINK ( str -- ) {: name:str :}
   FS:ERRNO {: e :}
   name AT FS:SYMLINK? if name AT FS:REMOVE-FILE then
   e FS:CAUSE! ;

: >BACKSLASH ( n -- n ) dup [char] / = if drop [char] \ then ;

\ The scratch folder's entry in NT form, \??\ and its path with each / made \:
\ Win32 rewrites no / past that prefix.
: NT-AT ( str -- str ) {: name:str :}
   NT-PATH CODEGEN:RESET
   s" \??\" NT-PATH CODEGEN:APPEND-STRING
   name AT {: path:str :}
   path STR:LEN 0 ?do
      path STR:DATA i + c@ >BACKSLASH NT-PATH CODEGEN:APPEND-BYTE
   loop
   NT-PATH CODEGEN:CONTENTS ;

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

\ A folder name of 50 bytes: six nested pass 300 UTF-16 units, under PATH-CAP.
: SEGMENT ( -- str ) s" a-folder-name-of-fifty-bytes-past-max-path-0000000" ;
6 constant DEPTH
CODEGEN:BUFFER NEST-PATH
CODEGEN:BUFFER NEST-OTHER
16 BUFFER: READ-BACK

\ The scratch folder's nest depth folders deep, then the name unless it is
\ empty, in buf.
: NEST ( ^n n str -- str ) {: buf:^ depth name:str :}
   buf CODEGEN:RESET
   ROOT$ buf CODEGEN:APPEND-STRING
   depth 0 ?do
      s" \" buf CODEGEN:APPEND-STRING  SEGMENT buf CODEGEN:APPEND-STRING
   loop
   name STR:LEN 0 > if
      s" \" buf CODEGEN:APPEND-STRING  name buf CODEGEN:APPEND-STRING
   then
   buf CODEGEN:CONTENTS ;

: LONG ( str -- str ) {: name:str :} NEST-PATH DEPTH name NEST ;

: READS ( str str -- ) {: path:str want:str :}
   path READ-BACK 16 FS:READ-ALL {: got :}
   READ-BACK got >str want T$= ;

: LONG-RUN ( -- )
   NEST-PATH DEPTH s" " NEST FS:MAKE-DIRS
   s" file" LONG s" long" FS:WRITE-ALL
   s" file" LONG s" long" READS
   s" file" LONG  NEST-OTHER DEPTH s" moved" NEST  FS:RENAME-FILE
   s" moved" LONG s" long" READS
   s" moved" LONG FS:REMOVE-FILE
   DEPTH 0 ?do NEST-PATH DEPTH i - s" " NEST FS:REMOVE-DIR loop ;

: TEST-LONG ( -- )
   s" the nest is past 300 UTF-16 units and under PATH-CAP" T-LABEL
   s" moved" LONG STR:LEN {: len :}
   len 300 > TTRUE  len PATH-CAP < TTRUE
   s" a nest past MAX_PATH is made, its file written, read, renamed and removed"
   T-LABEL
   [: LONG-RUN ;] RUNS ;

variable BUSY-FD

\ Holds the scratch folder's entry open with OS-FILE's own open, which is
\ enough to keep its folder from being renamed.
: HOLD-BUSY ( str -- )
   AT FS:>PATHZ OS-FILE:OPEN-RD dup BUSY-FD ! -1 T<> ;

: RELEASE ( -- )
   50 >MS TASK:SLEEP
   BUSY-FD @ OS-FILE:CLOSE
   0 TASK:RETURN ;

: MOVED-BUSY ( -- str ) NEST-OTHER 0 s" busy-moved" NEST ;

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

: TEST-RUN ( -- )
   TEST-MAKE TEST-PLAIN TEST-DENIED TEST-HELD TEST-OTHERS TEST-MISSING
   TEST-NT-LINK TEST-LONG TEST-BUSY TEST-HELD-BUSY ;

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
