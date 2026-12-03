\ E2E of OS-FILE:ACCESS's R_OK and W_OK against what the file system decides,
\ in a scratch folder under TMPDIR whose denies and itself are removed even
\ when a case fails. A windows-x86-64 program: build it and run its MAIN by
\ hand; it runs icacls, so it runs in no suite. Fails on: a plain file or
\ folder not readable or writable; a folder denied adding entries writable or
\ not readable; a folder held open without write sharing not writable; a
\ folder held open without read sharing readable; a file denied reading
\ readable; a read-only file writable; a missing path not ENOENT.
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

package OS-FILE-WINDOWS-E2E
private

LIBRARY KERNEL32.dll
FUNCTION: CREATE-FILE CreateFileW ( ^u8 n n n n n n -- n ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION

4 constant R-OK
2 constant W-OK
$80000000 constant GENERIC-READ
1 constant FILE-SHARE-READ
3 constant OPEN-EXISTING
$02000000 constant BACKUP-SEMANTICS
-1 constant INVALID-HANDLE

CODEGEN:BUFFER TEST-ROOT
CODEGEN:BUFFER TEST-PATH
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

\ The path's handle, or INVALID-HANDLE when the open fails.
: HOLD ( str n -- n ) {: path:str share :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: wide:^ :}
   path wide UTF16:APPEND-UTF8>LE
   s\" \x00\x00" wide VEC:APPEND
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

: TEST-RUN ( -- ) TEST-MAKE TEST-PLAIN TEST-DENIED TEST-HELD TEST-OTHERS ;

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
