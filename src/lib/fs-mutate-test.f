\ fs-mutate-test.f - focused tests for src/lib/fs-mutate.f.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/fs.f src/lib/fs-mutate.f src/lib/fs-mutate-test.f
\ The real FIFO fixture requires mkfifo on PATH.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/fs.f
require src/lib/span.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/fmt.f                               \ the TMPDIR child's uncaught code
require src/lib/process-env.f
require src/lib/test/fd-limit.f
require src/lib/engine-candidate.f                  \ the TMPDIR child's engine
require src/lib/test/ending.f                      \ the TMPDIR child's outcome
require src/lib/task.f                              \ the two-task tests at the end
require src/lib/test/wait.f                         \ the workers' waits on each other
require src/lib/test/stderr.f                       \ the staged cleanup line
require src/lib/fs-identity.f
require src/lib/fd.f
require src/lib/process-argv.f
require src/lib/process.f
require src/lib/process-cwd.f
require src/lib/ffi-abi.f
require src/lib/adt/result.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs-lock.f
require src/lib/fs-list.f
require src/lib/fs-anchored.f
require src/lib/time.f
require src/lib/net/tcp4.f                          \ the bound socket's listener
require src/lib/net/unix.f                          \ the bound Unix socket

variable FMT-ROOT-U
variable FMT-REMOVE-U
variable FMT-RENAME-SRC-U
variable FMT-RENAME-DST-U
variable FMT-CHMOD-U
variable FMT-COPY-SRC-U
variable FMT-COPY-DST-U
variable FMT-STREAM-SRC-U
variable FMT-STREAM-DST-U
variable FMT-ATOMIC-U
variable FMT-MKDIR-U
variable FMT-NEST-A-U
variable FMT-NEST-B-U
variable FMT-NEST-C-U
variable FMT-TREE-U
variable FMT-TREE-CHILD-U
variable FMT-TREE-GRAND-U
variable FMT-TREE-DOTS-U
variable FMT-TREE-ROOT-FILE-U
variable FMT-TREE-LEAF-U
variable FMT-TREE-DOTS-FILE-U
variable FMT-LINK-TARGET-U
variable FMT-LINK-U
variable FMT-BROKEN-TARGET-U
variable FMT-BROKEN-LINK-U
variable FMT-LINK-DIR-U
variable FMT-LINK-DIR-FILE-U
variable FMT-TREE-DIR-LINK-U
variable FMT-COLLIDE-U
variable FMT-PARENT-A-U
variable FMT-PARENT-B-U
variable FMT-PARENT-LINK-U
variable FMT-PARENT-BOUND-U
variable FMT-STAGED-TMP-U
variable FMT-STAGED-FORGOT-U
variable FMT-STAGE-BAD-U
variable FMT-SIBLING-MODE

create FMT-ROOT-BUF PATH-CAP allot
create FMT-REMOVE-BUF PATH-CAP allot
create FMT-RENAME-SRC-BUF PATH-CAP allot
create FMT-RENAME-DST-BUF PATH-CAP allot
create FMT-CHMOD-BUF PATH-CAP allot
create FMT-COPY-SRC-BUF PATH-CAP allot
create FMT-COPY-DST-BUF PATH-CAP allot
create FMT-STREAM-SRC-BUF PATH-CAP allot
create FMT-STREAM-DST-BUF PATH-CAP allot
create FMT-ATOMIC-BUF PATH-CAP allot

create FMT-LONG-BUF PATH-CAP 1 + allot

: FMT-LONG! ( -- )
   PATH-CAP 1 + 0 ?do 97 FMT-LONG-BUF i + c! loop ;

: FMT-LONG$ ( -- str )
   FMT-LONG-BUF PATH-CAP 1 + >str ;

: FMT-FULL$ ( -- str )
   FMT-LONG-BUF PATH-CAP >str ;

create FMT-MKDIR-BUF PATH-CAP allot
create FMT-NEST-A-BUF PATH-CAP allot
create FMT-NEST-B-BUF PATH-CAP allot
create FMT-NEST-C-BUF PATH-CAP allot
create FMT-TREE-BUF PATH-CAP allot
create FMT-TREE-CHILD-BUF PATH-CAP allot
create FMT-TREE-GRAND-BUF PATH-CAP allot
create FMT-TREE-DOTS-BUF PATH-CAP allot
create FMT-TREE-ROOT-FILE-BUF PATH-CAP allot
create FMT-TREE-LEAF-BUF PATH-CAP allot
create FMT-TREE-DOTS-FILE-BUF PATH-CAP allot
create FMT-LINK-TARGET-BUF PATH-CAP allot
create FMT-LINK-BUF PATH-CAP allot
create FMT-BROKEN-TARGET-BUF PATH-CAP allot
create FMT-BROKEN-LINK-BUF PATH-CAP allot
create FMT-LINK-DIR-BUF PATH-CAP allot
create FMT-LINK-DIR-FILE-BUF PATH-CAP allot
create FMT-TREE-DIR-LINK-BUF PATH-CAP allot
create FMT-COLLIDE-BUF PATH-CAP allot
create FMT-UNIQUE-BUF PATH-CAP allot
create FMT-PARENT-A-BUF PATH-CAP allot
create FMT-PARENT-B-BUF PATH-CAP allot
create FMT-PARENT-LINK-BUF PATH-CAP allot
create FMT-PARENT-BOUND-BUF PATH-CAP allot
create FMT-STAGED-TMP-BUF PATH-CAP allot
create FMT-STAGED-FORGOT-BUF PATH-CAP allot
variable FMT-STAGE-FILL-U
create FMT-STAGE-FILL-BUF PATH-CAP allot
create FMT-STAGE-DIR-BUF PATH-CAP allot
create FMT-STAGE-OUT-BUF PATH-CAP allot
create FMT-STAGE-ENTRY-BUF PATH-CAP allot
create FMT-STAGE-BAD-BUF PATH-CAP allot
create FMT-STAGE-SUB-BUF PATH-CAP allot
create FMT-KILL-PROG-BUF PATH-CAP allot
create FMT-KILL-BYTE 1 allot
variable FMT-STAGE-HELD                     \ 1 when the second TRY took the lock
variable FMT-STAGE-SEEN                     \ the scan's .habu-stage- entries
create FMT-REAL-BUF FS:PATHZ-CAP allot
create FMT-ERR-PATH-BUF PATH-CAP allot
PATH-CAP 128 + constant FMT-ERR-CAP      \ a staged cleanup line: path and text
create FMT-ERR-BUF FMT-ERR-CAP allot

9217 constant FMT-STREAM-LEN
384 constant FMT-MODE-0600
416 constant FMT-MODE-0640
400 constant FMT-MODE-0620
292 constant FMT-MODE-0444
128 constant FMT-MODE-0200
$16D constant FMT-MODE-0555
13 constant FMT-EACCES                  \ a denied mkdir's errno on both targets
20 constant FMT-ENOTDIR                 \ ENOTDIR on both targets
$1000 constant FMT-S-IFIFO              \ S_IFIFO on both targets
$FFF constant FMT-MODE-PERM             \ st_mode's permission bits
$49 constant FMT-MODE-EXEC              \ 0111, execute for all
$1ED constant FMT-MODE-0755
$140 constant FMT-MODE-0500
$C0 constant FMT-MODE-0300
create FMT-STREAM-SRC-DATA FMT-STREAM-LEN allot
create FMT-STREAM-DST-DATA FMT-STREAM-LEN allot

: FMT-COPY! ( str ^u8 ^n -- ) {: s:str dst:^ up:^ :}
   s STR:LEN PATH-CAP > if E-FS-PATH throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN up ! ;

: FMT-ROOT$ ( -- str )
   FMT-ROOT-BUF FMT-ROOT-U @ >str ;

: FMT-REMOVE-PATH ( -- str )
   FMT-REMOVE-BUF FMT-REMOVE-U @ >str ;

: FMT-RENAME-SRC ( -- str )
   FMT-RENAME-SRC-BUF FMT-RENAME-SRC-U @ >str ;

: FMT-RENAME-DST ( -- str )
   FMT-RENAME-DST-BUF FMT-RENAME-DST-U @ >str ;

: FMT-CHMOD-PATH ( -- str )
   FMT-CHMOD-BUF FMT-CHMOD-U @ >str ;

: FMT-COPY-SRC ( -- str )
   FMT-COPY-SRC-BUF FMT-COPY-SRC-U @ >str ;

: FMT-COPY-DST ( -- str )
   FMT-COPY-DST-BUF FMT-COPY-DST-U @ >str ;

: FMT-STREAM-SRC ( -- str )
   FMT-STREAM-SRC-BUF FMT-STREAM-SRC-U @ >str ;

: FMT-STREAM-DST ( -- str )
   FMT-STREAM-DST-BUF FMT-STREAM-DST-U @ >str ;

: FMT-ATOMIC-PATH ( -- str )
   FMT-ATOMIC-BUF FMT-ATOMIC-U @ >str ;

: FMT-PARENT-A ( -- str )
   FMT-PARENT-A-BUF FMT-PARENT-A-U @ >str ;

: FMT-PARENT-B ( -- str )
   FMT-PARENT-B-BUF FMT-PARENT-B-U @ >str ;

: FMT-PARENT-LINK ( -- str )
   FMT-PARENT-LINK-BUF FMT-PARENT-LINK-U @ >str ;

: FMT-PARENT-BOUND ( -- str )
   FMT-PARENT-BOUND-BUF FMT-PARENT-BOUND-U @ >str ;

: FMT-MKDIR-PATH ( -- str )
   FMT-MKDIR-BUF FMT-MKDIR-U @ >str ;

: FMT-NEST-A ( -- str )
   FMT-NEST-A-BUF FMT-NEST-A-U @ >str ;

: FMT-NEST-B ( -- str )
   FMT-NEST-B-BUF FMT-NEST-B-U @ >str ;

: FMT-NEST-C ( -- str )
   FMT-NEST-C-BUF FMT-NEST-C-U @ >str ;

: FMT-TREE ( -- str )
   FMT-TREE-BUF FMT-TREE-U @ >str ;

: FMT-TREE-CHILD ( -- str )
   FMT-TREE-CHILD-BUF FMT-TREE-CHILD-U @ >str ;

: FMT-TREE-GRAND ( -- str )
   FMT-TREE-GRAND-BUF FMT-TREE-GRAND-U @ >str ;

: FMT-TREE-DOTS ( -- str )
   FMT-TREE-DOTS-BUF FMT-TREE-DOTS-U @ >str ;

: FMT-TREE-ROOT-FILE ( -- str )
   FMT-TREE-ROOT-FILE-BUF FMT-TREE-ROOT-FILE-U @ >str ;

: FMT-TREE-LEAF ( -- str )
   FMT-TREE-LEAF-BUF FMT-TREE-LEAF-U @ >str ;

: FMT-TREE-DOTS-FILE ( -- str )
   FMT-TREE-DOTS-FILE-BUF FMT-TREE-DOTS-FILE-U @ >str ;

: FMT-LINK-TARGET ( -- str )
   FMT-LINK-TARGET-BUF FMT-LINK-TARGET-U @ >str ;

: FMT-LINK ( -- str )
   FMT-LINK-BUF FMT-LINK-U @ >str ;

: FMT-BROKEN-TARGET ( -- str )
   FMT-BROKEN-TARGET-BUF FMT-BROKEN-TARGET-U @ >str ;

: FMT-BROKEN-LINK ( -- str )
   FMT-BROKEN-LINK-BUF FMT-BROKEN-LINK-U @ >str ;

: FMT-LINK-DIR ( -- str )
   FMT-LINK-DIR-BUF FMT-LINK-DIR-U @ >str ;

: FMT-LINK-DIR-FILE ( -- str )
   FMT-LINK-DIR-FILE-BUF FMT-LINK-DIR-FILE-U @ >str ;

: FMT-TREE-DIR-LINK ( -- str )
   FMT-TREE-DIR-LINK-BUF FMT-TREE-DIR-LINK-U @ >str ;

: FMT-COLLIDE ( -- str )
   FMT-COLLIDE-BUF FMT-COLLIDE-U @ >str ;

: FMT-TEMP-BASE ( -- str )
   FMT-ROOT$ ;

\ The root prefers HB_SOCK_TMP to TMPDIR: REMOVE-SPECIAL-TREE binds a Unix
\ socket at <root>/remove-tree/root.txt, sun_path holds 107 bytes on Linux and
\ 103 on macOS, which a pool child's nested TMPDIR can outgrow. HB_SOCK_TMP is
\ the short directory the gate pool makes for each child and removes at its end
\ (test/gate-pool.f GT-POOL-CHILD-SOCK!). Without it the
\ root goes under TMPDIR, then /tmp. FMT-PREPARE registers the root as a tree,
\ so a throw before FMT-TEST-CLEANUP still removes it at exit.
: FMT-ROOT-COPY! ( str -- ) {: s:str :}
   s STR:DATA FMT-ROOT-BUF s STR:LEN BYTE-COPY
   s STR:LEN FMT-ROOT-U ! ;

: FMT-ROOT! ( -- )
   s" HB_SOCK_TMP" GETENV drop dup STR:LEN 0 > if FMT-ROOT-COPY! exit then
   drop
   s" habu-fs-mutate" FS:MKTEMP-DIR FMT-ROOT-COPY! ;

: FMT-REMOVE! ( -- )
   FMT-ROOT$ s" remove.txt" FMT-REMOVE-BUF FS:JOIN-PATH FMT-REMOVE-U ! ;

: FMT-RENAME-SRC! ( -- )
   FMT-ROOT$ s" rename-src.txt" FMT-RENAME-SRC-BUF FS:JOIN-PATH FMT-RENAME-SRC-U ! ;

: FMT-RENAME-DST! ( -- )
   FMT-ROOT$ s" rename-dst.txt" FMT-RENAME-DST-BUF FS:JOIN-PATH FMT-RENAME-DST-U ! ;

: FMT-CHMOD! ( -- )
   FMT-ROOT$ s" chmod.txt" FMT-CHMOD-BUF FS:JOIN-PATH FMT-CHMOD-U ! ;

: FMT-COPY-SRC! ( -- )
   FMT-ROOT$ s" copy-src.txt" FMT-COPY-SRC-BUF FS:JOIN-PATH FMT-COPY-SRC-U ! ;

: FMT-COPY-DST! ( -- )
   FMT-ROOT$ s" copy-dst.txt" FMT-COPY-DST-BUF FS:JOIN-PATH FMT-COPY-DST-U ! ;

: FMT-STREAM-SRC! ( -- )
   FMT-ROOT$ s" stream-src.bin" FMT-STREAM-SRC-BUF FS:JOIN-PATH FMT-STREAM-SRC-U ! ;

: FMT-STREAM-DST! ( -- )
   FMT-ROOT$ s" stream-dst.bin" FMT-STREAM-DST-BUF FS:JOIN-PATH FMT-STREAM-DST-U ! ;

: FMT-ATOMIC! ( -- )
   FMT-ROOT$ s" atomic.txt" FMT-ATOMIC-BUF FS:JOIN-PATH FMT-ATOMIC-U ! ;

: FMT-PARENT-PATHS! ( -- )
   FMT-ROOT$ s" parent-a" FMT-PARENT-A-BUF FS:JOIN-PATH FMT-PARENT-A-U !
   FMT-ROOT$ s" parent-b" FMT-PARENT-B-BUF FS:JOIN-PATH FMT-PARENT-B-U !
   FMT-ROOT$ s" parent-link" FMT-PARENT-LINK-BUF FS:JOIN-PATH FMT-PARENT-LINK-U ! ;

: FMT-MKDIR! ( -- )
   FMT-ROOT$ s" mkdir-one" FMT-MKDIR-BUF FS:JOIN-PATH FMT-MKDIR-U ! ;

: FMT-NEST-A! ( -- )
   FMT-ROOT$ s" nested" FMT-NEST-A-BUF FS:JOIN-PATH FMT-NEST-A-U ! ;

: FMT-NEST-B! ( -- )
   FMT-NEST-A s" child" FMT-NEST-B-BUF FS:JOIN-PATH FMT-NEST-B-U ! ;

: FMT-NEST-C! ( -- )
   FMT-NEST-B s" grand" FMT-NEST-C-BUF FS:JOIN-PATH FMT-NEST-C-U ! ;

: FMT-TREE! ( -- )
   FMT-ROOT$ s" remove-tree" FMT-TREE-BUF FS:JOIN-PATH FMT-TREE-U ! ;

: FMT-TREE-CHILD! ( -- )
   FMT-TREE s" child" FMT-TREE-CHILD-BUF FS:JOIN-PATH FMT-TREE-CHILD-U ! ;

: FMT-TREE-GRAND! ( -- )
   FMT-TREE-CHILD s" grand" FMT-TREE-GRAND-BUF FS:JOIN-PATH FMT-TREE-GRAND-U ! ;

: FMT-TREE-DOTS! ( -- )
   FMT-TREE s" .dots" FMT-TREE-DOTS-BUF FS:JOIN-PATH FMT-TREE-DOTS-U ! ;

: FMT-TREE-ROOT-FILE! ( -- )
   FMT-TREE s" root.txt" FMT-TREE-ROOT-FILE-BUF FS:JOIN-PATH FMT-TREE-ROOT-FILE-U ! ;

: FMT-TREE-LEAF! ( -- )
   FMT-TREE-GRAND s" leaf.txt" FMT-TREE-LEAF-BUF FS:JOIN-PATH FMT-TREE-LEAF-U ! ;

: FMT-TREE-DOTS-FILE! ( -- )
   FMT-TREE-DOTS s" kept-by-walk.txt" FMT-TREE-DOTS-FILE-BUF FS:JOIN-PATH FMT-TREE-DOTS-FILE-U ! ;

: FMT-LINK-TARGET! ( -- )
   FMT-ROOT$ s" link-target.txt" FMT-LINK-TARGET-BUF FS:JOIN-PATH FMT-LINK-TARGET-U ! ;

: FMT-LINK! ( -- )
   FMT-ROOT$ s" link.txt" FMT-LINK-BUF FS:JOIN-PATH FMT-LINK-U ! ;

: FMT-BROKEN-TARGET! ( -- )
   FMT-ROOT$ s" no-such-link-target.txt" FMT-BROKEN-TARGET-BUF FS:JOIN-PATH FMT-BROKEN-TARGET-U ! ;

: FMT-BROKEN-LINK! ( -- )
   FMT-ROOT$ s" broken-link.txt" FMT-BROKEN-LINK-BUF FS:JOIN-PATH FMT-BROKEN-LINK-U ! ;

: FMT-LINK-DIR! ( -- )
   FMT-ROOT$ s" link-dir-target" FMT-LINK-DIR-BUF FS:JOIN-PATH FMT-LINK-DIR-U ! ;

: FMT-LINK-DIR-FILE! ( -- )
   FMT-LINK-DIR s" kept.txt" FMT-LINK-DIR-FILE-BUF FS:JOIN-PATH FMT-LINK-DIR-FILE-U ! ;

: FMT-TREE-DIR-LINK! ( -- )
   FMT-TREE s" dir-link" FMT-TREE-DIR-LINK-BUF FS:JOIN-PATH FMT-TREE-DIR-LINK-U ! ;

: FMT-PATHS! ( -- )
   FMT-ROOT!
   FMT-REMOVE!
   FMT-RENAME-SRC!
   FMT-RENAME-DST!
   FMT-CHMOD!
   FMT-COPY-SRC!
   FMT-COPY-DST!
   FMT-STREAM-SRC!
   FMT-STREAM-DST!
   FMT-ATOMIC!
   FMT-PARENT-PATHS!
   FMT-MKDIR!
   FMT-NEST-A!
   FMT-NEST-B!
   FMT-NEST-C!
   FMT-TREE!
   FMT-TREE-CHILD!
   FMT-TREE-GRAND!
   FMT-TREE-DOTS!
   FMT-TREE-ROOT-FILE!
   FMT-TREE-LEAF!
   FMT-TREE-DOTS-FILE!
   FMT-LINK-TARGET!
   FMT-LINK!
   FMT-BROKEN-TARGET!
   FMT-BROKEN-LINK!
   FMT-LINK-DIR!
   FMT-LINK-DIR-FILE!
   FMT-TREE-DIR-LINK! ;

: FMT-WRITE-FIXTURES ( -- )
   FMT-REMOVE-PATH s" delete-me" FS:WRITE-ALL
   FMT-RENAME-SRC s" rename-me" FS:WRITE-ALL
   FMT-CHMOD-PATH s" #!/bin/sh\nexit 0\n" FS:WRITE-ALL
   FMT-COPY-SRC s" copy-src" FS:WRITE-ALL ;

: FMT-WRITE-TREE ( -- )
   FMT-TREE-GRAND FS:MAKE-DIRS
   FMT-TREE-DOTS FS:MAKE-DIRS
   FMT-TREE-ROOT-FILE s" root" FS:WRITE-ALL
   FMT-TREE-LEAF s" leaf" FS:WRITE-ALL
   FMT-TREE-DOTS-FILE s" dot" FS:WRITE-ALL ;

: FMT-PREPARE ( -- )
   FS:CLEANUP-RESET
   FMT-LONG!
   FMT-PATHS!
   FMT-ROOT$ FS:CLEANUP-TREE+
   FMT-WRITE-FIXTURES ;

: FMT-REMOVE-MISSING ( -- )
   s" no-such-habu-fs-remove-file" FS:REMOVE-FILE ;

: FMT-TEST-SYNC-DIR ( -- )
   FMT-ROOT$ FS:SYNC-DIR
   s" syncing a missing directory is E-FS-OPEN with ENOENT" T-LABEL
   [: s" no-such-habu-fs-sync-dir" FS:SYNC-DIR ;] catch FS:ERRNO
   {: code:n cause:n :}
   code E-FS-OPEN T=
   cause FS:ENOENT T= ;

\ A directory its owner may write and search but not list: Linux cannot open
\ it to sync, Darwin syncs it. The mode is restored before any assert.
: FMT-TEST-SYNC-UNLISTED ( -- )
   FMT-ROOT$ FS:STAT-MODE FMT-MODE-PERM and {: mode:n :}
   FMT-ROOT$ FMT-MODE-0300 FS:CHMOD-MODE
   [: FMT-ROOT$ FS:SYNC-DIR ;] catch FS:ERRNO {: code:n cause:n :}
   FMT-ROOT$ mode FS:CHMOD-MODE
   s" syncing an unlisted directory is E-FS-SYNC with EACCES on Linux" T-LABEL
   HB-TARGET-LINUX? if
      code E-FS-SYNC T=
      cause FS:EACCES T=
   else
      code 0 T=
   then ;

: FMT-RENAME-MISSING ( -- )
   FMT-RENAME-SRC FMT-RENAME-DST FS:RENAME-FILE ;

: FMT-CHMOD-MISSING ( -- )
   s" no-such-habu-fs-chmod-file" FS:CHMOD-X ;

: FMT-CHMOD-MODE-MISSING ( -- )
   s" no-such-habu-fs-chmod-mode-file" FS:MODE-PRIVATE-DIR FS:CHMOD-MODE ;

: FMT-RMDIR-MISSING ( -- )
   s" no-such-habu-fs-rmdir" FS:REMOVE-DIR ;

: FMT-MKDIR-EXISTS ( -- )
   FMT-MKDIR-PATH FS:MAKE-DIR ;

: FMT-REMOVE-TREE-EMPTY ( -- )
   s" " FS:REMOVE-TREE ;

create FMT-READ-BUF 64 allot

: FMT-CLEANUP-PATH-TOO-LONG ( -- )
   FMT-LONG$ FS:CLEANUP+ ;

package FS-TEST
public
\ A relative destination of PATH-CAP bytes, whose absolute spelling under
\ the working directory cannot fit PATH-CAP.
: ATOMIC-TARGET-NO-ROOM ( -- )
   FMT-FULL$ s" x" FS:ATOMIC-WRITE-FILE ;
;package

: FMT-REAL ( str -- str )
   FS:>PATHZ FMT-REAL-BUF FS:PATHZ-CAP SPAN:MAKE realpath {: u:n :}
   u 0 > TTRUE
   FMT-REAL-BUF u >str ;


\ A real chain whose canonical spelling is n bytes, for a test whose subject is
\ that length. Its first name is registered for cleanup.
: FMT-DEEP-DIR ( n -- str )
   {: n:n :}
   FMT-ROOT$ FMT-REAL STR:LEN {: r:n :}
   n r ?do
      i r - 201 mod 0= i n 1- < and if FS:SLASH else 97 then >U8
      FMT-REAL-BUF i + c!
   loop
   FMT-REAL-BUF n >str FS:MAKE-DIRS
   FMT-REAL-BUF r 201 + >str FS:CLEANUP-TREE+
   FMT-REAL-BUF n >str ;


\ A base one byte past the longest FS:MKTEMP-DIR-IN builds in for its prefix,
\ whatever seed it would draw. A stale cause is left first: the rejection
\ is semantic, so it must clear FS:ERRNO.
: FMT-TEMP-BASE-NO-ROOM ( -- )
   FS:ENOENT FS:CAUSE!
   FMT-LONG-BUF s" nr" STR:LEN FS:TEMP-DIR-BASE-MAX 1+ >str s" nr" FS:MKTEMP-DIR-IN drop ;

: FMT-SUFFIX-NO-ROOM ( -- )
   s" ab" s" .c" FMT-READ-BUF 3 SPAN:MAKE FS:SUFFIX-PATH drop ;

\ A body FS:ATOMIC-CREATE-FILES never asks for: its count is negative.
: FMT-NO-FILE ( n -- str str ) drop s" " s" " ;

: FMT-NEGATIVE-COUNT ( -- )
   s" ." -1 [: FMT-NO-FILE ;] FS:ATOMIC-CREATE-FILES 2drop ;

\ The text the throw of code just caught stated.
: FMT-STATED ( n str -- ) {: code:n want:str :}
   code REASON:TEXT$ want T$=
   REASON:RELEASE ;

: FMT-MAKE-SYMLINK-EXISTS ( -- )
   FMT-LINK-TARGET FMT-LINK FS:MAKE-SYMLINK ;

package FS-TEST
: MAKE-LINK-EXISTS ( -- )
   FMT-LINK-TARGET FMT-LINK FS:MAKE-LINK ;

public
: HARD-LINK ( -- )
   s" a hard link names its target's file" T-LABEL
   FMT-LINK-TARGET s" link-target" FS:WRITE-ALL
   FMT-LINK-TARGET FMT-LINK FS:MAKE-LINK
   FMT-LINK FS:SYMLINK? TFALSE
   FMT-LINK FS:PATH-IDENTITY FMT-LINK-TARGET FS:PATH-IDENTITY
   {: link-dev:n link-ino:n dev:n ino:n :}
   link-dev dev T=
   link-ino ino T=
   s" an existing hard-link name is rejected" T-LABEL
   [: MAKE-LINK-EXISTS ;] E-FS-IO TTHROWSQ
   FMT-LINK FS:REMOVE-FILE
   FMT-LINK-TARGET FMT-READ-BUF 64 FS:READ-ALL 11 T=
   FMT-READ-BUF 11 >str s" link-target" T$=
   FMT-LINK-TARGET FS:REMOVE-FILE ;
;package

package FS-TEST
1 constant F-GETFD
3 constant F-GETFL
3 constant ACCESS-MODE                  \ O_ACCMODE on both targets
$192 constant MODE-0622
create LOCK-PATH-BUF PATH-CAP allot
create LOCK-LINK-BUF PATH-CAP allot
variable CREATED-FD

: LOCK-PATH$ ( str -- str )
   FMT-ROOT$ swap LOCK-PATH-BUF FS:JOIN-PATH LOCK-PATH-BUF swap >str ;

: LOCK-LINK$ ( str -- str )
   FMT-ROOT$ swap LOCK-LINK-BUF FS:JOIN-PATH LOCK-LINK-BUF swap >str ;

\ Windows has no fcntl to read a descriptor's access mode or close-on-exec
\ mark.
HB-TARGET-WINDOWS? 0= [if]
: CLOEXEC? ( fd -- bool )
   FD>N F-GETFD 0 fcntl FD:FD-CLOEXEC and FD:FD-CLOEXEC = ;

: ACCESS ( fd -- n )
   FD>N F-GETFL 0 fcntl ACCESS-MODE and ;

: READ-WRITE-CLOEXEC ( fd -- )
   {: file:fd :}
   s" a no-follow open of a file is read-write, close-on-exec" T-LABEL
   file ACCESS FS:O-RDWR T=
   file CLOEXEC? TTRUE ;
[then]
HB-TARGET-WINDOWS? [if]
: READ-WRITE-CLOEXEC ( fd -- ) drop ;
[then]

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: UMASK-CALL umask ( u32 -- u32 ) ;FUNCTION

\ The new file's descriptor and mode under umask 0, which keeps the group and
\ other write bits a default umask clears; the umask is restored first.
: CREATED-MODE ( -- fd n )
   0 UMASK-CALL {: saved:u32 :}
   [: s" lock.new" LOCK-PATH$ MODE-0622 FS:CREATE-NEW FD>N CREATED-FD ! ;]
   catch {: code:n :}
   saved UMASK-CALL drop
   code 0<> if code throw then
   CREATED-FD @ >FD
   s" lock.new" LOCK-PATH$ FS:STAT-MODE FMT-MODE-PERM and ;
[then]

: CREATE-PRESENT ( -- )
   s" lock.new" LOCK-PATH$ FMT-MODE-0600 FS:CREATE-NEW FD>N close ;

: CREATE-DANGLING ( -- )
   s" lock.dangling" LOCK-LINK$ FMT-MODE-0600 FS:CREATE-NEW FD>N close ;

: OPEN-LINK ( -- )
   s" lock.link" LOCK-LINK$ FS:OPEN-RDWR-NOFOLLOW FD>N close ;

: OPEN-MISSING ( -- )
   s" lock.missing" LOCK-PATH$ FS:OPEN-RDWR-NOFOLLOW FD>N close ;

\ Run the quotation, which must throw E-FS-OPEN with cause in FS:ERRNO.
: OPEN-REJECTED ( [ -- ] n -- ) {: cause:n :}
   catch FS:ERRNO {: code:n got:n :}
   code E-FS-OPEN T=
   got cause T= ;

public
HB-TARGET-WINDOWS? 0= [if]
\ FS:CREATE-NEW makes a write-only, close-on-exec file at the mode asked, and
\ rejects a present file and a dangling link alike with EEXIST.
: CREATE-NEW ( -- )
   s" a new file takes its mode and is write-only, close-on-exec" T-LABEL
   CREATED-MODE {: file:fd mode:n :}
   mode MODE-0622 T=
   file ACCESS FS:O-WRONLY T=
   file CLOEXEC? TTRUE
   file FD>N close
   s" an exclusive create of a present file is EEXIST" T-LABEL
   [: CREATE-PRESENT ;] FS:EEXIST OPEN-REJECTED
   s" lock.absent" LOCK-PATH$ s" lock.dangling" LOCK-LINK$ FS:MAKE-SYMLINK
   s" an exclusive create of a dangling link is EEXIST" T-LABEL
   [: CREATE-DANGLING ;] FS:EEXIST OPEN-REJECTED
   s" lock.absent" LOCK-PATH$ FS:EXISTS? TFALSE
   T-LABEL-CLEAR
   s" lock.dangling" LOCK-LINK$ FS:REMOVE-FILE
   s" lock.new" LOCK-PATH$ FS:REMOVE-FILE ;
[then]

\ Windows has no umask, which the case sets.
HB-TARGET-WINDOWS? [if]
: CREATE-NEW ( -- ) ;
[then]

\ FS:OPEN-RDWR-NOFOLLOW opens a present file read-write and close-on-exec,
\ rejects a link to it with ELOOP and a missing path with ENOENT.
: OPEN-RDWR-NOFOLLOW ( -- )
   s" lock.file" LOCK-PATH$ s" x" FS:WRITE-ALL
   s" lock.file" LOCK-PATH$ FS:OPEN-RDWR-NOFOLLOW {: file:fd :}
   file READ-WRITE-CLOEXEC
   file FD>N close
   s" lock.file" LOCK-PATH$ s" lock.link" LOCK-LINK$ FS:MAKE-SYMLINK
   s" a no-follow open of a link is ELOOP" T-LABEL
   [: OPEN-LINK ;] FS:ELOOP OPEN-REJECTED
   s" a no-follow open of a missing path is ENOENT" T-LABEL
   [: OPEN-MISSING ;] FS:ENOENT OPEN-REJECTED
   T-LABEL-CLEAR
   s" lock.link" LOCK-LINK$ FS:REMOVE-FILE
   s" lock.file" LOCK-PATH$ FS:REMOVE-FILE ;
;package

: FMT-TEST-COPY ( -- )
   FMT-COPY-SRC FMT-COPY-DST FS:COPY-FILE-STREAM
   FMT-COPY-DST FS:FILE? TTRUE
   FMT-COPY-DST FMT-READ-BUF 64 FS:READ-ALL 8 T=
   FMT-READ-BUF 8 >str s" copy-src" T$= ;

HB-TARGET-WINDOWS? 0= [if]
create FMT-DIR-DST-BUF PATH-CAP allot

: FMT-DIR-DST$ ( -- str )
   FMT-ROOT$ s" copy-dir-dst.txt" FMT-DIR-DST-BUF FS:JOIN-PATH
   FMT-DIR-DST-BUF swap >str ;

: FMT-COPY-DIR ( -- )
   FMT-ROOT$ FMT-DIR-DST$ FS:COPY-FILE-STREAM ;

\ A directory opens for reading but its read fails: E-FS-IO stating EISDIR.
: FMT-TEST-COPY-DIR ( -- )
   s" copying from a directory is E-FS-IO, EISDIR" T-LABEL
   [: FMT-COPY-DIR ;] E-FS-IO TTHROWSQ
   FS:ERRNO FS:EISDIR T=
   E-FS-IO REASON:TEXT$ {: got:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   FS:EISDIR FS:ERRNO$ want VEC:APPEND
   s"  (errno " want VEC:APPEND  FS:EISDIR FMT:INT$ want VEC:APPEND
   s" )" want VEC:APPEND
   got want VEC:BYTES T$=
   REASON:RELEASE
   want VEC:DELETE
   T-LABEL-CLEAR
   FMT-DIR-DST$ FS:REMOVE-FILE ;
[then]
HB-TARGET-WINDOWS? [if]
: FMT-TEST-COPY-DIR ( -- ) ;
[then]

\ The copy destination followed by a NUL byte.
: FMT-NUL-DST$ ( -- str )
   FMT-COPY-DST {: dst:str :}
   dst STR:DATA FMT-LONG-BUF dst STR:LEN BYTE-COPY
   0 FMT-LONG-BUF dst STR:LEN + c!
   FMT-LONG-BUF BYTE-VIEW dst STR:LEN 1+ >str ;

: FMT-NUL-SECOND-COPY ( -- )
   FMT-COPY-SRC FMT-NUL-DST$ FS:COPY-FILE-STREAM ;

: FMT-TEST-NUL-SECOND-PATH ( -- )
   [: FMT-NUL-SECOND-COPY ;] E-FFI-NUL TTHROWSQ
   FMT-COPY-SRC FS:FILE? TTRUE
   FMT-COPY-DST FMT-READ-BUF 64 FS:READ-ALL 8 T=
   FMT-READ-BUF 8 >str s" copy-src" T$= ;

\ The descriptor open would hand out next: the lowest one free.
: FMT-NEXT-FD ( -- n )
   FMT-ROOT$ FS:OPEN-DIR-READ dup close ;

: FMT-LONG-STREAM-COPY ( -- )
   FMT-LONG! FMT-COPY-SRC FMT-LONG$ FS:COPY-FILE-STREAM ;

: FMT-TEST-STREAM-REJECTED-DST ( -- )
   FMT-NEXT-FD {: before:n :}
   s" FS:COPY-FILE-STREAM to a NUL destination throws and leaves no fd open" T-LABEL
   [: FMT-NUL-SECOND-COPY ;] E-FFI-NUL TTHROWSQ
   FMT-NEXT-FD before T=
   s" FS:COPY-FILE-STREAM to a too-long destination throws and leaves no fd open" T-LABEL
   [: FMT-LONG-STREAM-COPY ;] E-FS-PATH TTHROWSQ
   FMT-NEXT-FD before T= ;

: FMT-FILL-STREAM-DATA ( -- )
   0 begin dup FMT-STREAM-LEN < while
      dup 251 mod >U8 over FMT-STREAM-SRC-DATA + c!
      1+
   repeat drop ;

: FMT-TEST-STREAM-COPY ( -- )
   FMT-FILL-STREAM-DATA
   FMT-STREAM-SRC FMT-STREAM-SRC-DATA FMT-STREAM-LEN >str FS:WRITE-ALL
   FMT-STREAM-SRC FMT-STREAM-DST FS:COPY-FILE-STREAM
   FMT-STREAM-DST FS:FILE? TTRUE
   FMT-STREAM-DST FS:FILE-SIZE FMT-STREAM-LEN T=
   FMT-STREAM-DST FMT-STREAM-DST-DATA FMT-STREAM-LEN FS:READ-ALL FMT-STREAM-LEN T=
   FMT-STREAM-DST-DATA FMT-STREAM-LEN >str FMT-STREAM-SRC-DATA FMT-STREAM-LEN >str T$= ;

: FMT-TEST-ATOMIC-WRITE ( -- )
   FMT-ATOMIC-PATH s" old" FS:WRITE-ALL
   FMT-ATOMIC-PATH s" new-data" FS:ATOMIC-WRITE-FILE
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 8 T=
   FMT-READ-BUF 8 >str s" new-data" T$= ;

: FMT-TEST-ATOMIC-ALIASES ( -- )
   SB-RESET s" builder-source" SB-APPEND
   FMT-ATOMIC-PATH SB$ FS:ATOMIC-WRITE-FILE
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 14 T=
   FMT-READ-BUF 14 >str s" builder-source" T$=
   SB-RESET FMT-ATOMIC-PATH SB-APPEND
   SB$ s" builder-target" FS:ATOMIC-WRITE-FILE
   SB$ FMT-ATOMIC-PATH T$=
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 14 T=
   FMT-READ-BUF 14 >str s" builder-target" T$=
   \ Both creation paths apply the process umask to the same requested mode.
   FMT-REMOVE-PATH s" mode-control" FS:WRITE-ALL
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and
   FMT-REMOVE-PATH FS:STAT-MODE FMT-MODE-PERM and T=
   FMT-REMOVE-PATH FS:REMOVE-FILE ;

: FMT-TEST-ATOMIC-LINK-MODE ( -- )
   FMT-ATOMIC-PATH FMT-MODE-0600 FS:CHMOD-MODE
   s" atomic.txt" FMT-LINK FS:MAKE-SYMLINK
   s" link.txt" FMT-BROKEN-LINK FS:MAKE-SYMLINK
   FMT-BROKEN-LINK s" through-links" FS:ATOMIC-WRITE-FILE
   FMT-LINK FS:SYMLINK? TTRUE
   FMT-BROKEN-LINK FS:SYMLINK? TTRUE
   FMT-BROKEN-LINK FMT-READ-BUF 64 FS:READ-ALL 13 T=
   FMT-READ-BUF 13 >str s" through-links" T$=
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 13 T=
   FMT-READ-BUF 13 >str s" through-links" T$=
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0600 T=
   FMT-BROKEN-LINK FS:REMOVE-FILE
   FMT-LINK FS:REMOVE-FILE ;

\ The text the last throw of code stated: head, the path in backquotes, then
\ tail.
: FMT-REASON-TEXT ( str str str n -- )
   {: head:str path:str tail:str code:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   head want VEC:APPEND  s" `" want VEC:APPEND  path want VEC:APPEND
   s" `" want VEC:APPEND  tail want VEC:APPEND
   code REASON:TEXT$ want VEC:BYTES T$=
   REASON:RELEASE
   want VEC:DELETE ;

: FMT-STAT-TEXT ( str str str -- )  E-FS-STAT FMT-REASON-TEXT ;

: FMT-IO-TEXT ( str str str -- )  E-FS-IO FMT-REASON-TEXT ;

\ The E-FS-IO text of a call on two paths: head, the first in backquotes,
\ ` to `, the second in backquotes, `: ` and why.
: FMT-TO-TEXT ( str str str str -- )
   {: head:str path:str to:str why:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: tail:^ :}
   s"  to `" tail VEC:APPEND  to tail VEC:APPEND
   s" `: " tail VEC:APPEND  why tail VEC:APPEND
   head path tail VEC:BYTES FMT-IO-TEXT
   tail VEC:DELETE ;

: FMT-TEST-ATOMIC-DANGLING-LINK ( -- )
   s" no-such-link-target.txt" FMT-BROKEN-LINK FS:MAKE-SYMLINK
   s" an atomic write through a dangling link is E-FS-STAT" T-LABEL
   [: FMT-BROKEN-LINK s" rejected" FS:ATOMIC-WRITE-FILE ;] E-FS-STAT TTHROWSQ
   s" " FMT-BROKEN-LINK
   s"  is a symbolic link whose target cannot be resolved: No such file or directory"
   FMT-STAT-TEXT
   FMT-BROKEN-LINK FS:SYMLINK? TTRUE
   FMT-BROKEN-TARGET FS:EXISTS? TFALSE
   FMT-BROKEN-LINK FS:REMOVE-FILE ;

: FMT-PARENT-OUTPUT ( -- str )
   SB-RESET FMT-PARENT-LINK SB-APPEND s" /entry.f" SB-APPEND SB$ ;

: FMT-PARENT-B-ENTRY ( -- str )
   SB-RESET FMT-PARENT-B SB-APPEND s" /entry.f" SB-APPEND SB$ ;

: FMT-PARENT-A-ENTRY ( -- str )
   SB-RESET FMT-PARENT-A SB-APPEND s" /entry.f" SB-APPEND SB$ ;

: FMT-PARENT-FILL ( str -- )
   s" published" FS:WRITE-ALL ;

: FMT-STAGED-TMP ( -- str )
   FMT-STAGED-TMP-BUF FMT-STAGED-TMP-U @ >str ;

\ The stage a staged fill's path names: the path without its `/f`.
: FMT-STAGE-OF ( str -- str ) {: path:str :}
   path STR:DATA path STR:LEN 2 - >str ;

\ The fill's own rejection remains the error when removing its stage also
\ fails. A stage its owner may not write keeps f, so the removal rejects.
: FMT-STAGED-CLEAN-FAIL ( str -- )
   FMT-STAGE-OF dup FMT-STAGED-TMP-BUF FMT-STAGED-TMP-U FMT-COPY!
   FMT-MODE-0555 FS:CHMOD-MODE
   E-FS-CAPACITY throw ;

\ A diagnostic line's class: the code's declared name, else its number.
: FMT-CLASS$ ( n -- str ) {: code :}
   code ERROR:NAME$ {: name:str :}
   name STR:LEN 0= if code FMT:INT$ exit then
   name ;

: FMT-ERR-PATH ( -- str )
   FMT-ROOT$ s" stderr.txt" FMT-ERR-PATH-BUF FS:JOIN-PATH {: u:n :}
   FMT-ERR-PATH-BUF u >str ;

: FMT-STAGED-CAPTURED ( [ str -- ] -- ) {: fill :}
   FMT-ERR-PATH STDERR:CAPTURE
   [: FMT-ATOMIC-PATH fill FS:REPLACE-STAGED ;]
   [: STDERR:;CAPTURE ;] finally ;

: FMT-STAGED-WANT ( str -- str ) {: stage:str :}
   SB-RESET
   E-FS-IO FMT-CLASS$ SB-APPEND
   s"  habu: " SB-APPEND
   stage SB-APPEND
   s" : staged replacement cleanup failed, errno " SB-APPEND
   SB$ ;

\ The line stage's failed removal wrote; the errno's digits sit between the
\ fixed text and the line's end.
: FMT-STAGED-LINE ( str -- ) {: stage:str :}
   FMT-ERR-PATH FMT-ERR-BUF FMT-ERR-CAP FS:READ-ALL {: u:n :}
   stage FMT-STAGED-WANT {: want:str :}
   u want STR:LEN 1+ > TTRUE
   FMT-ERR-BUF want STR:LEN >str want T$=
   FMT-ERR-BUF u + 1- c@ 10 T=
   FMT-ERR-BUF want STR:LEN + u want STR:LEN - 1- >str STR:>NUMBER? MATCH option
      none OF false TTRUE ENDOF
      some OF 0 > TTRUE ENDOF
   ;MATCH
   FMT-ERR-PATH FS:REMOVE-FILE ;

: FMT-STAGED-EXTRA-FILL ( str -- ) {: path:str :}
   path FMT-STAGE-OF FMT-STAGED-TMP-BUF FMT-STAGED-TMP-U FMT-COPY!
   path s" new" FS:WRITE-ALL
   SB-RESET path SB-APPEND s" 2" SB-APPEND SB$ s" extra" FS:WRITE-ALL ;

: FMT-TEST-STAGED-EXTRA ( -- )
   FMT-ATOMIC-PATH s" previous" FS:WRITE-ALL
   s" a fill's second entry in the stage does not fail the staged write" T-LABEL
   [: [: FMT-STAGED-EXTRA-FILL ;] FMT-STAGED-CAPTURED ;] catch 0 T=
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL {: u:n :}
   FMT-READ-BUF u >str s" new" T$=
   s" the stage it keeps is one line on fd 2" T-LABEL
   FMT-STAGED-TMP FMT-STAGED-LINE
   FMT-STAGED-TMP FS:DIR? TTRUE
   FMT-STAGED-TMP FS:REMOVE-TREE
   FMT-ATOMIC-PATH FS:REMOVE-FILE ;

: FMT-TEST-STAGED-PRIMARY ( -- )
   FMT-ATOMIC-PATH s" previous" FS:WRITE-ALL
   s" staged fill error survives cleanup rejection" T-LABEL
   [: [: FMT-STAGED-CLEAN-FAIL ;] FMT-STAGED-CAPTURED ;] E-FS-CAPACITY TTHROWSQ
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL {: u:n :}
   FMT-READ-BUF u >str s" previous" T$=
   s" the cleanup rejection's line names its operation and errno" T-LABEL
   FMT-STAGED-TMP FMT-STAGED-LINE
   FMT-STAGED-TMP FS:DIR? TTRUE
   FMT-STAGED-TMP FMT-MODE-0755 FS:CHMOD-MODE
   \ No slot names the stage now: FMT-TEST-CLEANUP's run must leave it.
   FMT-ATOMIC-PATH FS:REMOVE-FILE ;

HB-TARGET-WINDOWS? 0= [if]
create FMT-SUB-BUF PATH-CAP allot
create FMT-SUB-X-BUF PATH-CAP allot
create FMT-GONE-BUF PATH-CAP allot
create FMT-KEPT-STAGE-BUF PATH-CAP allot
variable FMT-SUB-U
variable FMT-KEPT-STAGE-U

: FMT-KEPT-STAGE$ ( -- str ) FMT-KEPT-STAGE-BUF FMT-KEPT-STAGE-U @ >str ;

: FMT-SUB$ ( -- str ) FMT-SUB-BUF FMT-SUB-U @ >str ;

: FMT-GONE$ ( -- str )
   FMT-ROOT$ s" no-such-file" FMT-GONE-BUF FS:JOIN-PATH {: u:n :}
   FMT-GONE-BUF u >str ;

\ Makes <stage>/sub/x and leaves sub unwritable, so the stage's removal
\ fails, then throws the stated E-FS-IO of removing a missing file.
: FMT-STAGED-SUB-FAIL ( str -- )
   FMT-STAGE-OF {: stage:str :}
   stage FMT-KEPT-STAGE-BUF FMT-KEPT-STAGE-U FMT-COPY!
   stage s" sub" FMT-SUB-BUF FS:JOIN-PATH FMT-SUB-U !
   FMT-SUB$ FS:MAKE-DIR
   FMT-SUB$ s" x" FMT-SUB-X-BUF FS:JOIN-PATH {: u:n :}
   FMT-SUB-X-BUF u >str s" x" FS:WRITE-ALL
   FMT-SUB$ FMT-MODE-0500 FS:CHMOD-MODE
   FMT-GONE$ FS:REMOVE-FILE ;

\ The fill's code, errno and text survive the stage's failed removal, whose
\ REMOVE-TREE states a text of its own. Root removes x whatever sub's mode.
: FMT-TEST-STAGED-KEPT ( -- )
   PROCESS:EUID 0= if exit then
   FMT-ATOMIC-PATH s" previous" FS:WRITE-ALL
   s" a staged fill's stated rejection keeps its text past a failed cleanup"
   T-LABEL
   [: [: FMT-STAGED-SUB-FAIL ;] FMT-STAGED-CAPTURED ;] E-FS-IO TTHROWSQ
   E-FS-IO REASON:TEXT$ {: got:str :}
   FS:ERRNO FS:ENOENT T=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   s" cannot remove `" want VEC:APPEND  FMT-GONE$ want VEC:APPEND
   s" `: " want VEC:APPEND  FS:ENOENT FS:ERRNO$ want VEC:APPEND
   got want VEC:BYTES T$=
   REASON:RELEASE
   want VEC:DELETE
   FMT-KEPT-STAGE$ FMT-STAGED-LINE
   FMT-SUB$ FMT-MODE-0755 FS:CHMOD-MODE
   FMT-KEPT-STAGE$ FS:REMOVE-TREE
   FMT-ATOMIC-PATH FS:REMOVE-FILE ;
[then]
HB-TARGET-WINDOWS? [if]
: FMT-TEST-STAGED-KEPT ( -- ) ;
[then]

: FMT-STAGED-STR ( str str -- str )
   {: data:str path:str :}
   path data FS:WRITE-ALL
   data ;

: FMT-STAGED-FAIL ( str str -- str )
   {: data:str path:str :}
   path FMT-STAGE-OF FMT-STAGED-FORGOT-BUF FMT-STAGED-FORGOT-U FMT-COPY!
   path data FS:WRITE-ALL
   E-FS-IO throw ;

: FMT-STAGED-FORGOT ( -- str )
   FMT-STAGED-FORGOT-BUF FMT-STAGED-FORGOT-U @ >str ;

: FMT-TEST-STAGED-CONTEXT ( -- )
   s" staged callbacks preserve a complete layout value" T-LABEL
   s" context" FMT-ATOMIC-PATH [: FMT-STAGED-STR ;] FS:REPLACE-STAGED
   s" context" T$=
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" context" T$=
   s" a throwing callback preserves the old file and releases its sibling" T-LABEL
   [: s" partial" FMT-ATOMIC-PATH
      [: FMT-STAGED-FAIL ;] FS:REPLACE-STAGED drop ;] E-FS-IO TTHROWSQ
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" context" T$=
   FMT-STAGED-FORGOT FS:EXISTS? TFALSE
   \ No slot names the stage now: FMT-TEST-CLEANUP's run must leave this file.
   FMT-STAGED-FORGOT s" unowned" FS:WRITE-ALL
   s" a staged callback cannot consume its caller's context" T-LABEL
   s" FMT-BAD-STAGED ( n str -- ) [: 2drop drop ;] FS:REPLACE-STAGED"
      CHECK-QUIET-CANDIDATE! 0 T= ;

: FMT-STAGED-MODE-FILL ( str -- ) {: path:str :}
   path FS:STAT-MODE FMT-MODE-PERM and FMT-SIBLING-MODE !
   path s" private" FS:WRITE-ALL ;

: FMT-STAGED-X-FILL ( str -- )
   dup FS:CHMOD-X FMT-STAGED-MODE-FILL ;

: FMT-TEST-STAGED-MODE ( -- )
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and {: before:n :}
   FMT-ATOMIC-PATH FMT-MODE-0620 FS:CHMOD-MODE
   s" a staged sibling is owner-only until filled, then takes path's mode" T-LABEL
   FMT-ATOMIC-PATH [: FMT-STAGED-MODE-FILL ;] FS:REPLACE-STAGED
   FMT-SIBLING-MODE @ FMT-MODE-0600 T=
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0620 T=
   s" a read-only target is replaced and stays read-only" T-LABEL
   FMT-ATOMIC-PATH s" old" FS:WRITE-ALL
   FMT-ATOMIC-PATH FMT-MODE-0444 FS:CHMOD-MODE
   FMT-ATOMIC-PATH [: FMT-STAGED-MODE-FILL ;] FS:REPLACE-STAGED
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" private" T$=
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0444 T=
   s" a write-only target is replaced and stays write-only" T-LABEL
   FMT-ATOMIC-PATH FMT-MODE-0200 FS:CHMOD-MODE
   FMT-ATOMIC-PATH s" old" FS:WRITE-ALL
   FMT-ATOMIC-PATH [: FMT-STAGED-MODE-FILL ;] FS:REPLACE-STAGED
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0200 T=
   FMT-ATOMIC-PATH FMT-MODE-0600 FS:CHMOD-MODE
   FMT-ATOMIC-PATH FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" private" T$=
   s" execute bits the fill sets on the sibling are kept" T-LABEL
   FMT-ATOMIC-PATH FS:MODE-0644 FS:CHMOD-MODE
   FMT-ATOMIC-PATH [: FMT-STAGED-X-FILL ;]
      FS:REPLACE-STAGED
   FMT-ATOMIC-PATH FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0755 T=
   FMT-ATOMIC-PATH before FS:CHMOD-MODE ;

\ The scratch directory each stage test's target lives in, alone.
: FMT-STAGE-DIR ( -- str )
   FMT-ROOT$ s" stage" FMT-STAGE-DIR-BUF FS:JOIN-PATH {: u:n :}
   FMT-STAGE-DIR-BUF u >str ;

: FMT-STAGE-OUT ( -- str )
   FMT-STAGE-DIR s" out" FMT-STAGE-OUT-BUF FS:JOIN-PATH {: u:n :}
   FMT-STAGE-OUT-BUF u >str ;

: FMT-STAGE-FILL$ ( -- str )
   FMT-STAGE-FILL-BUF FMT-STAGE-FILL-U @ >str ;

\ flock binds per open file description, so this second open of the stage
\ meets the writer's lock though the process is the same.
: FMT-STAGE-PROBE ( str -- ) {: path:str :}
   path FMT-STAGE-FILL-BUF FMT-STAGE-FILL-U FMT-COPY!
   path FMT-STAGE-OF FS-LOCK:OPEN-DIR {: dir:fd :}
   dir FS-LOCK:TRY if 1 else 0 then FMT-STAGE-HELD !
   dir FD>N FS:CLOSE-FD 0 T=
   path s" staged" FS:WRITE-ALL ;

: FMT-STAGE-THROW ( str -- )
   s" partial" FS:WRITE-ALL
   E-FS-IO throw ;

\ `<dir>/.habu-stage-`, 8 digits, then `/f`.
: FMT-STAGE-SHAPE ( -- )
   FMT-STAGE-FILL$ {: got:str :}
   SB-RESET FMT-STAGE-DIR SB-APPEND s" /.habu-stage-" SB-APPEND SB$ {: head:str :}
   got STR:LEN head STR:LEN 10 + T=
   got STR:DATA head STR:LEN >str head T$=
   got STR:DATA got STR:LEN + 2 - 2 >str s" /f" T$= ;

: FMT-STAGE-COUNT ( str -- ) {: name:str :}
   name s" .habu-stage-" STR:STARTS-WITH? if 1 FMT-STAGE-SEEN +! then ;

: FMT-STAGE-LEFT ( -- n )
   0 FMT-STAGE-SEEN !
   FMT-STAGE-DIR [: FMT-STAGE-COUNT ;] FS-LIST:EACH
   FMT-STAGE-SEEN @ ;

: FMT-TEST-STAGE-DIR ( -- )
   FMT-STAGE-DIR FS:MAKE-DIR
   s" the fill writes f in a .habu-stage- directory the writer holds locked" T-LABEL
   FMT-STAGE-OUT [: FMT-STAGE-PROBE ;] FS:REPLACE-STAGED
   FMT-STAGE-SHAPE
   FMT-STAGE-HELD @ 0 T=
   s" a returned staged write leaves no stage directory" T-LABEL
   FMT-STAGE-LEFT 0 T=
   FMT-STAGE-OUT FMT-READ-BUF 64 FS:READ-ALL 6 T=
   s" a staged fill's throw leaves no stage directory" T-LABEL
   [: FMT-STAGE-OUT [: FMT-STAGE-THROW ;] FS:REPLACE-CACHED ;] E-FS-IO TTHROWSQ
   FMT-STAGE-LEFT 0 T=
   FMT-STAGE-OUT FMT-READ-BUF 64 FS:READ-ALL 6 T=
   FMT-STAGE-DIR FS:REMOVE-TREE ;

\ The path stays until the next call.
: FMT-STAGE-ENTRY ( str -- str ) {: name:str :}
   FMT-STAGE-DIR name FMT-STAGE-ENTRY-BUF FS:JOIN-PATH {: u:n :}
   FMT-STAGE-ENTRY-BUF u >str ;

\ `a` has no lock, the test locks `b`, and the rest are not stages.
: FMT-RECLAIM-MAKE ( -- )
   FMT-STAGE-DIR FS:MAKE-DIR
   s" .habu-stage-0000000a" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" .habu-stage-0000000a/f" FMT-STAGE-ENTRY s" dead" FS:WRITE-ALL
   s" .habu-stage-0000000b" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" .habu-stage-notes" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" .habu-stage-0000000d" FMT-STAGE-ENTRY s" file" FS:WRITE-ALL
   s" target" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" target/kept" FMT-STAGE-ENTRY s" kept" FS:WRITE-ALL
   s" target" s" .habu-stage-0000000e" FMT-STAGE-ENTRY FS:MAKE-SYMLINK ;

: FMT-RECLAIM-KEPT ( -- )
   s" .habu-stage-notes" FMT-STAGE-ENTRY FS:DIR? TTRUE
   s" .habu-stage-0000000d" FMT-STAGE-ENTRY FS:FILE? TTRUE
   s" .habu-stage-0000000e" FMT-STAGE-ENTRY FS:SYMLINK? TTRUE
   s" target/kept" FMT-STAGE-ENTRY FS:FILE? TTRUE ;

: FMT-TEST-RECLAIM ( -- )
   FMT-RECLAIM-MAKE
   s" .habu-stage-0000000b" FMT-STAGE-ENTRY FS-LOCK:OPEN-DIR {: dir:fd :}
   dir FS-LOCK:TRY TTRUE
   FMT-STAGE-DIR FS:RECLAIM-STAGED
   s" an unlocked stage directory is reclaimed with its file" T-LABEL
   s" .habu-stage-0000000a" FMT-STAGE-ENTRY FS:EXISTS? TFALSE
   s" a locked stage directory is not reclaimed" T-LABEL
   s" .habu-stage-0000000b" FMT-STAGE-ENTRY FS:DIR? TTRUE
   s" an entry that is no stage directory is not reclaimed" T-LABEL
   FMT-RECLAIM-KEPT
   dir FD>N FS:CLOSE-FD 0 T=
   FMT-STAGE-DIR FS:RECLAIM-STAGED
   s" a stage directory is reclaimed once its lock is dropped" T-LABEL
   s" .habu-stage-0000000b" FMT-STAGE-ENTRY FS:EXISTS? TFALSE
   FMT-RECLAIM-KEPT
   FMT-STAGE-DIR FS:REMOVE-TREE ;

\ The first entry of FMT-STAGE-DIR, as FS-LIST:EACH orders them.
: FMT-STAGE-FIRST ( -- str )
   0 FMT-STAGE-BAD-U !
   FMT-STAGE-DIR [:
      FMT-STAGE-BAD-U @ 0= if
         FMT-STAGE-ENTRY FMT-STAGE-BAD-BUF FMT-STAGE-BAD-U FMT-COPY!
      else drop then ;] FS-LIST:EACH
   FMT-STAGE-BAD-BUF FMT-STAGE-BAD-U @ >str ;

\ Three dead stages. The first listed cannot be removed, so the others are
\ reached after its failure: its `sub`, closed to writes, holds a file.
: FMT-RECLAIM-BAD-MAKE ( -- str str )
   FMT-STAGE-DIR FS:MAKE-DIR
   s" .habu-stage-0000000a" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" .habu-stage-0000000g" FMT-STAGE-ENTRY FS:MAKE-DIR
   s" .habu-stage-0000000v" FMT-STAGE-ENTRY FS:MAKE-DIR
   FMT-STAGE-FIRST {: bad:str :}
   bad s" sub" FMT-STAGE-SUB-BUF FS:JOIN-PATH {: u:n :}
   FMT-STAGE-SUB-BUF u >str {: sub:str :}
   sub FS:MAKE-DIR
   sub s" kept" FMT-STAGE-ENTRY-BUF FS:JOIN-PATH {: keptu:n :}
   FMT-STAGE-ENTRY-BUF keptu >str s" kept" FS:WRITE-ALL
   sub $140 FS:CHMOD-MODE
   bad sub ;

: FMT-TEST-RECLAIM-FAILED ( -- )
   FMT-RECLAIM-BAD-MAKE {: bad:str sub:str :}
   s" a stage directory that cannot be removed is the reclaim's throw" T-LABEL
   [: FMT-STAGE-DIR FS:RECLAIM-STAGED ;] E-FS-IO TTHROWSQ
   s" the throw's text names it" T-LABEL
   SB-RESET s" cannot remove `" SB-APPEND bad SB-APPEND s" `: " SB-APPEND
   E-FS-IO REASON:TEXT$ SB$ STR:STARTS-WITH? TTRUE
   s" every other stage directory is still reclaimed" T-LABEL
   FMT-STAGE-LEFT 1 T=
   bad FS:DIR? TTRUE
   sub FS:MODE-PRIVATE-DIR FS:CHMOD-MODE
   FMT-STAGE-DIR FS:REMOVE-TREE ;

\ The child's fill writes a byte to stdout, then blocks reading stdin, a pipe
\ this process never writes.
: FMT-KILL-SRC$ ( -- str )
   SB-RESET
   S\" require src/lib/fs.f\nrequire src/lib/fs-mutate.f\n" SB-APPEND
   S\" require src/lib/span.f\n" SB-APPEND
   S\" create IN 1 allot\n" SB-APPEND
   S\" : FILL ( str -- ) s\q new\q FS:WRITE-ALL 1 s\q x\q write drop" SB-APPEND
   S\"  0 IN 1 SPAN:MAKE read drop ;\n" SB-APPEND
   S\" : GO ( -- ) s\q " SB-APPEND  FMT-STAGE-OUT SB-APPEND
   S\" \q [: FILL ;] FS:REPLACE-STAGED ;\nGO\n" SB-APPEND
   SB$ ;

\ The child, the write end of its stdin and the read end of its stdout. Each
\ end is close-on-exec, so the child holds only its own two.
: FMT-KILL-SPAWN ( str -- pid fd fd ) {: prog:str :}
   FD:PIPE-PAIR FD:PIPE-PAIR {: inr:fd inw:fd outr:fd outw:fd :}
   inr FD:FD-CLOEXEC!  inw FD:FD-CLOEXEC!
   outr FD:FD-CLOEXEC!  outw FD:FD-CLOEXEC!
   PROC-ARGV-RESET  prog PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ inr outw -1 >FD PROC-SPAWN-ARGV-IO
   inr FD>N FS:CLOSE-FD 0 T=
   outw FD>N FS:CLOSE-FD 0 T=
   inw outr ;

: FMT-TEST-RECLAIM-KILLED ( -- )
   FMT-STAGE-DIR FS:MAKE-DIR
   FMT-STAGE-OUT s" old" FS:WRITE-ALL
   FMT-ROOT$ s" kill-child.f" FMT-KILL-PROG-BUF FS:JOIN-PATH {: u:n :}
   FMT-KILL-PROG-BUF u >str {: prog:str :}
   prog FMT-KILL-SRC$ FS:WRITE-ALL
   prog FMT-KILL-SPAWN {: child:pid inw:fd outr:fd :}
   s" the child is inside its staged fill" T-LABEL
   outr FD>N FMT-KILL-BYTE 1 SPAN:MAKE read 1 T=
   s" a live writer's stage directory is not reclaimed" T-LABEL
   FMT-STAGE-DIR FS:RECLAIM-STAGED
   FMT-STAGE-LEFT 1 T=
   child PROCESS:SIGKILL PROCESS:KILL-RAW RC>N 0 T=
   child PROCESS:WAIT drop
   s" a killed writer's stage directory is reclaimed, its target untouched"
   T-LABEL
   FMT-STAGE-LEFT 1 T=
   FMT-STAGE-DIR FS:RECLAIM-STAGED
   FMT-STAGE-LEFT 0 T=
   FMT-STAGE-OUT FMT-READ-BUF 64 FS:READ-ALL {: got:n :}
   FMT-READ-BUF got >str s" old" T$=
   inw FD>N FS:CLOSE-FD 0 T=
   outr FD>N FS:CLOSE-FD 0 T=
   prog FS:REMOVE-FILE
   FMT-STAGE-DIR FS:REMOVE-TREE ;

: FMT-TEST-ATOMIC-RELATIVE ( -- )
   s" ./src/lib/../lib/fs-mutate.f" FS:ATOMIC-TARGET
   FMT-PARENT-BOUND-BUF FMT-PARENT-BOUND-U FMT-COPY!
   s" src/lib/fs-mutate.f" FS:ATOMIC-TARGET FMT-PARENT-BOUND T$=
   FMT-PARENT-BOUND-BUF c@ FS:SLASH T= ;

\ FMT-BROKEN-TARGET names nothing, so neither spelling under it resolves.
: FMT-ATOMIC-NO-DIR ( -- )
   FMT-BROKEN-TARGET s" x" FMT-COLLIDE-BUF FS:JOIN-PATH FMT-COLLIDE-U !
   FMT-COLLIDE FS:ATOMIC-TARGET drop ;

: FMT-ATOMIC-NO-NAME ( -- )
   FMT-BROKEN-TARGET FMT-COLLIDE-BUF FMT-COLLIDE-U FMT-COPY!
   FS:SLASH FMT-COLLIDE-BUF FMT-COLLIDE-U @ + c!
   FMT-COLLIDE-U @ 1+ FMT-COLLIDE-U !
   FMT-COLLIDE FS:ATOMIC-TARGET drop ;

: FMT-TEST-ATOMIC-UNRESOLVED ( -- )
   s" an atomic target in a missing directory is E-FS-STAT" T-LABEL
   [: FMT-ATOMIC-NO-DIR ;] E-FS-STAT TTHROWSQ
   s" cannot resolve the directory of " FMT-COLLIDE
   s" : No such file or directory" FMT-STAT-TEXT
   s" an atomic target with no file name is E-FS-STAT" T-LABEL
   [: FMT-ATOMIC-NO-NAME ;] E-FS-STAT TTHROWSQ
   s" " FMT-COLLIDE s"  names no file; pass a path that ends in a file name"
   FMT-STAT-TEXT ;

\ Binding an absent basename through a parent link must keep the directory
\ selected at bind time even if that link changes before the staged rename.
: FMT-TEST-ATOMIC-PARENT-LINK ( -- )
   FMT-PARENT-A FS:MAKE-DIR
   FMT-PARENT-B FS:MAKE-DIR
   FMT-PARENT-B-ENTRY s" source" FS:WRITE-ALL
   FMT-PARENT-A FMT-PARENT-LINK FS:MAKE-SYMLINK
   FMT-PARENT-OUTPUT FS:ATOMIC-TARGET
   FMT-PARENT-BOUND-BUF FMT-PARENT-BOUND-U FMT-COPY!
   FMT-PARENT-BOUND FMT-PARENT-A-ENTRY T$=
   FMT-PARENT-LINK FS:REMOVE-FILE
   FMT-PARENT-B FMT-PARENT-LINK FS:MAKE-SYMLINK
   FMT-PARENT-BOUND [: FMT-PARENT-FILL ;] FS:REPLACE-STAGED
   FMT-PARENT-BOUND FMT-READ-BUF 64 FS:READ-ALL 9 T=
   FMT-READ-BUF 9 >str s" published" T$=
   FMT-PARENT-B-ENTRY FMT-READ-BUF 64 FS:READ-ALL 6 T=
   FMT-READ-BUF 6 >str s" source" T$=
   FMT-PARENT-LINK FS:REMOVE-FILE
   FMT-PARENT-BOUND FS:REMOVE-FILE
   FMT-PARENT-B-ENTRY FS:REMOVE-FILE
   FMT-PARENT-A FS:REMOVE-DIR
   FMT-PARENT-B FS:REMOVE-DIR ;

\ A directory at the destination rejects the rename; the emptied parent's
\ removal shows no sibling stayed.
: FMT-TEST-ATOMIC-FAILURE ( -- )
   FMT-MKDIR-PATH s" dest" FMT-COLLIDE-BUF FS:JOIN-PATH FMT-COLLIDE-U !
   FMT-MKDIR-PATH FS:MAKE-DIR
   FMT-COLLIDE FS:MAKE-DIR
   FMT-COLLIDE FS:ATOMIC-TARGET
   FMT-PARENT-BOUND-BUF FMT-PARENT-BOUND-U FMT-COPY!
   s" an atomic write onto a directory states the target and EISDIR" T-LABEL
   [: FMT-COLLIDE s" replacement" FS:ATOMIC-WRITE-FILE ;] E-FS-IO TTHROWSQ
   FS:ERRNO FS:EISDIR T=
   s" cannot rename the temporary file onto " FMT-PARENT-BOUND
   s" : Is a directory" E-FS-IO FMT-REASON-TEXT
   FMT-COLLIDE FS:DIR? TTRUE
   FMT-COLLIDE FS:REMOVE-DIR
   FMT-MKDIR-PATH FS:REMOVE-DIR ;

package FS-TEST
$C0 constant MODE-0300
$140 constant MODE-0500
create DROP-BOX-BUF PATH-CAP allot
variable DROP-BOX-U

: DROP-BOX$ ( -- str )
   DROP-BOX-BUF DROP-BOX-U @ >str ;

public
\ A drop box (0300) gets the file, but Linux cannot sync it: E-FS-SYNC, EACCES.
\ The mode is restored before any assert; the empty directory's removal is what
\ shows no sibling stayed.
: ATOMIC-SEARCH-DIR ( -- )
   FMT-MKDIR-PATH FS:MAKE-DIR
   FMT-MKDIR-PATH s" drop.txt" DROP-BOX-BUF FS:JOIN-PATH DROP-BOX-U !
   FMT-MKDIR-PATH MODE-0300 FS:CHMOD-MODE
   [: DROP-BOX$ s" dropped" FS:ATOMIC-WRITE-FILE ;] catch FS:ERRNO
   {: code:n cause:n :}
   FMT-MKDIR-PATH FMT-MODE-0755 FS:CHMOD-MODE
   HB-TARGET-LINUX? if
      code E-FS-SYNC T=
      cause FS:EACCES T=
   else
      code 0 T=
   then
   DROP-BOX$ FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" dropped" T$=
   DROP-BOX$ FS:REMOVE-FILE
   FMT-MKDIR-PATH FS:REMOVE-DIR ;
;package

package FS-TEST
create PRIVATE-DIR-BUF PATH-CAP allot
variable PRIVATE-DIR-U
create PRIVATE-OUT-BUF PATH-CAP allot
variable PRIVATE-OUT-U

: PRIVATE-DIR$ ( -- str ) PRIVATE-DIR-BUF PRIVATE-DIR-U @ >str ;
: PRIVATE-OUT$ ( -- str ) PRIVATE-OUT-BUF PRIVATE-OUT-U @ >str ;


\ The destination holds exactly body at mode.
: PRIVATE-IS ( str n -- )
   {: body:str mode :}
   PRIVATE-OUT$ FMT-READ-BUF 64 FS:READ-ALL body STR:LEN T=
   FMT-READ-BUF body STR:LEN >str body T$=
   PRIVATE-OUT$ FS:STAT-MODE FMT-MODE-PERM and mode T= ;


public
\ FS:ATOMIC-WRITE-PRIVATE publishes 0600 whether the destination is new or
\ held 0644; FS:ATOMIC-WRITE-FILE gives a new destination WRITE-ALL's mode,
\ 0644 under the umask. The emptied directory's removal proves no sibling stayed.
: ATOMIC-PRIVATE ( -- )
   FMT-ROOT$ s" private" PRIVATE-DIR-BUF FS:JOIN-PATH PRIVATE-DIR-U !
   PRIVATE-DIR$ s" out.txt" PRIVATE-OUT-BUF FS:JOIN-PATH PRIVATE-OUT-U !
   PRIVATE-DIR$ FS:MAKE-DIR
   PRIVATE-OUT$ s" first" FS:ATOMIC-WRITE-PRIVATE
   s" first" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-OUT$ FS:MODE-0644 FS:CHMOD-MODE
   PRIVATE-OUT$ s" narrowed" FS:ATOMIC-WRITE-PRIVATE
   s" narrowed" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-OUT$ FS:REMOVE-FILE
   FMT-REMOVE-PATH s" mode-control" FS:WRITE-ALL
   FMT-REMOVE-PATH FS:STAT-MODE FMT-MODE-PERM and {: fresh:n :}
   FMT-REMOVE-PATH FS:REMOVE-FILE
   PRIVATE-OUT$ s" default" FS:ATOMIC-WRITE-FILE
   s" default" fresh PRIVATE-IS
   PRIVATE-OUT$ FS:REMOVE-FILE
   PRIVATE-DIR$ FS:REMOVE-DIR ;


\ FS:ATOMIC-CREATE-PRIVATE publishes 0600 only to a free name; a taken one keeps
\ text and mode, in a 0300 or 0500 directory too; REMOVE-DIR shows no sibling.
\ A 0300 directory gets the file, but Linux cannot sync it: E-FS-SYNC, EACCES.
: ATOMIC-CREATE ( -- )
   FMT-ROOT$ s" create" PRIVATE-DIR-BUF FS:JOIN-PATH PRIVATE-DIR-U !
   PRIVATE-DIR$ s" out.txt" PRIVATE-OUT-BUF FS:JOIN-PATH PRIVATE-OUT-U !
   PRIVATE-DIR$ FS:MAKE-DIR
   PRIVATE-OUT$ s" first" FS:ATOMIC-CREATE-PRIVATE TTRUE
   s" first" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-OUT$ s" second" FS:ATOMIC-CREATE-PRIVATE TFALSE
   s" first" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-OUT$ FS:REMOVE-FILE
   PRIVATE-OUT$ s" written" FS:WRITE-ALL
   PRIVATE-OUT$ FS:STAT-MODE FMT-MODE-PERM and {: written:n :}
   PRIVATE-OUT$ s" second" FS:ATOMIC-CREATE-PRIVATE TFALSE
   s" written" written PRIVATE-IS
   PRIVATE-OUT$ FS:REMOVE-FILE
   PRIVATE-DIR$ MODE-0300 FS:CHMOD-MODE
   false
   [: drop PRIVATE-OUT$ s" boxed" FS:ATOMIC-CREATE-PRIVATE ;] catch FS:ERRNO
   {: code:n cause:n :}
   false
   [: drop PRIVATE-OUT$ s" again" FS:ATOMIC-CREATE-PRIVATE ;] catch
   {: again-code:n :}
   PRIVATE-DIR$ FMT-MODE-0755 FS:CHMOD-MODE
   again-code 0 T=
   again-code 0= if TFALSE else drop then
   HB-TARGET-LINUX? if
      drop
      code E-FS-SYNC T=
      cause FS:EACCES T=
   else
      code 0 T=
      code 0= if TTRUE else drop then
   then
   s" boxed" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-DIR$ MODE-0500 FS:CHMOD-MODE
   false
   [: drop PRIVATE-OUT$ s" rejected" FS:ATOMIC-CREATE-PRIVATE ;]
   catch {: denied:n :}
   PRIVATE-DIR$ FMT-MODE-0755 FS:CHMOD-MODE
   denied 0 T=
   denied 0= if TFALSE else drop then
   s" boxed" FMT-MODE-0600 PRIVATE-IS
   PRIVATE-OUT$ FS:REMOVE-FILE
   PRIVATE-DIR$ FS:REMOVE-DIR ;

private
create MOVED-DIR-BUF PATH-CAP allot
variable MOVED-DIR-U
create MOVED-OUT-BUF PATH-CAP allot
variable MOVED-OUT-U
variable PUBLISH-FD
create DEST-BUF PATH-CAP allot
variable DEST-U

: MOVED-DIR$ ( -- str ) MOVED-DIR-BUF MOVED-DIR-U @ >str ;
: MOVED-OUT$ ( -- str ) MOVED-OUT-BUF MOVED-OUT-U @ >str ;
: DEST$ ( -- str ) DEST-BUF DEST-U @ >str ;

: PUBLISH-SLASHED ( -- )
   PUBLISH-FD @ >FD s" sub/out.txt" s" slashed" FS:PUBLISH-AT ;

\ The mode is restored before any assert.
: PUBLISH-DENIED ( -- )
   s" FS:PUBLISH-AT in a 0500 directory: E-FS-OPEN, EACCES" T-LABEL
   PRIVATE-DIR$ FMT-MODE-0500 FS:CHMOD-MODE
   [: PUBLISH-FD @ >FD s" out.txt" s" denied" FS:PUBLISH-AT ;] catch FS:ERRNO
   {: code:n cause:n :}
   PRIVATE-DIR$ FMT-MODE-0755 FS:CHMOD-MODE
   code E-FS-OPEN T=
   cause FMT-EACCES T=
   E-FS-OPEN
   s" cannot make a temporary file for `out.txt` in an open directory: Permission denied"
   FMT-STATED ;

: PUBLISH-ONTO-DIR ( -- )
   s" FS:PUBLISH-AT onto a directory: E-FS-IO, EISDIR" T-LABEL
   PRIVATE-DIR$ s" dest" DEST-BUF FS:JOIN-PATH DEST-U !
   DEST$ FS:MAKE-DIR
   [: PUBLISH-FD @ >FD s" dest" s" over" FS:PUBLISH-AT ;] E-FS-IO TTHROWSQ
   FS:ERRNO FS:EISDIR T=
   E-FS-IO s" cannot rename the temporary file onto `dest`: Is a directory"
   FMT-STATED
   DEST$ FS:REMOVE-DIR ;

public
\ FS:PUBLISH-AT replaces a file in a directory FS:OPEN-DIR opened, whole
\ and 0600, and rejects a name with a separator, . and .., and on Windows one
\ holding :. Once the directory is renamed and a new one made at its old path,
\ a publish lands in the renamed one only.
\ Each directory's removal proves no sibling stayed.
: PUBLISH-IN-DIR ( -- )
   FMT-ROOT$ s" publish" PRIVATE-DIR-BUF FS:JOIN-PATH PRIVATE-DIR-U !
   PRIVATE-DIR$ s" out.txt" PRIVATE-OUT-BUF FS:JOIN-PATH PRIVATE-OUT-U !
   FMT-ROOT$ s" published" MOVED-DIR-BUF FS:JOIN-PATH MOVED-DIR-U !
   MOVED-DIR$ s" out.txt" MOVED-OUT-BUF FS:JOIN-PATH MOVED-OUT-U !
   PRIVATE-DIR$ FS:MAKE-DIR
   PRIVATE-DIR$ FS:ATOMIC-TARGET FS:OPEN-DIR {: dir:fd :}
   dir FD>N PUBLISH-FD !
   s" FS:PUBLISH-AT makes a new file 0600" T-LABEL
   dir s" out.txt" s" first" FS:PUBLISH-AT
   s" first" FMT-MODE-0600 PRIVATE-IS
   s" FS:PUBLISH-AT replaces a longer 0644 file whole, 0600" T-LABEL
   PRIVATE-OUT$ s" an older and longer body" FS:WRITE-ALL
   PRIVATE-OUT$ FS:MODE-0644 FS:CHMOD-MODE
   dir s" out.txt" s" second" FS:PUBLISH-AT
   s" second" FMT-MODE-0600 PRIVATE-IS
   s" FS:PUBLISH-AT rejects a name with a separator: E-FS-PATH" T-LABEL
   [: PUBLISH-SLASHED ;] E-FS-PATH TTHROWSQ
   E-FS-PATH s" the name `sub/out.txt` is not one component" FMT-STATED
   s" FS:PUBLISH-AT rejects the name .: E-FS-PATH" T-LABEL
   [: PUBLISH-FD @ >FD s" ." s" dot" FS:PUBLISH-AT ;] E-FS-PATH TTHROWSQ
   s" FS:PUBLISH-AT rejects the name ..: E-FS-PATH" T-LABEL
   [: PUBLISH-FD @ >FD s" .." s" dots" FS:PUBLISH-AT ;] E-FS-PATH TTHROWSQ
   HB-TARGET-WINDOWS? if
      s" FS:PUBLISH-AT rejects a name holding : on Windows: E-FS-PATH" T-LABEL
      [: PUBLISH-FD @ >FD s" a:b" s" stream" FS:PUBLISH-AT ;] E-FS-PATH
      TTHROWSQ
   then
   HB-TARGET-WINDOWS? 0= if PUBLISH-DENIED then
   PUBLISH-ONTO-DIR
   s" FS:PUBLISH-AT lands in the renamed directory, not at its old path" T-LABEL
   PRIVATE-DIR$ MOVED-DIR$ FS:RENAME-FILE
   PRIVATE-DIR$ FS:MAKE-DIR
   dir s" out.txt" s" moved" FS:PUBLISH-AT
   PRIVATE-OUT$ FS:EXISTS? TFALSE
   MOVED-OUT$ FMT-READ-BUF 64 FS:READ-ALL 5 T=
   FMT-READ-BUF 5 >str s" moved" T$=
   MOVED-OUT$ FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0600 T=
   T-LABEL-CLEAR
   dir FD>N FS:CLOSE-FD 0 T=
   PRIVATE-DIR$ FS:REMOVE-DIR
   MOVED-OUT$ FS:REMOVE-FILE
   MOVED-DIR$ FS:REMOVE-DIR ;
;package

package FS-TEST
70 constant MANY-COUNT        \ one group, or several under MANY-SPARE
5 constant MANY-TAKEN         \ a name written before the call
66 constant MANY-THROW-AT     \ in a later group under MANY-SPARE
8 constant MANY-SPARE         \ descriptors free under the lowered limit
8192 constant MANY-CAP
create MANY-DIR-BUF PATH-CAP allot
variable MANY-DIR-U
create MANY-PATH-BUF PATH-CAP allot
create MANY-BYTES-BUF MANY-CAP allot
create MANY-GOT-BUF MANY-CAP allot

: MANY-DIR$ ( -- str ) MANY-DIR-BUF MANY-DIR-U @ >str ;

: MANY-PATH$ ( n -- str )
   MANY-DIR$ swap FMT:INT$ MANY-PATH-BUF FS:JOIN-PATH
   MANY-PATH-BUF swap >str ;

\ File i's byte count.
: MANY-SIZE ( n -- n ) 97 * 1+ ;

\ File i's bytes.
: MANY-BYTES ( n -- str ) {: idx :}
   idx MANY-SIZE {: size :}
   size 0 ?do i idx 7 * + >U8 MANY-BYTES-BUF i + c! loop
   MANY-BYTES-BUF size >str ;

\ The body: file i's name and bytes.
: MANY-FILE ( n -- str str ) {: idx :}
   idx MANY-BYTES idx FMT:INT$ swap ;

\ E-FS-BAND is a code FS:ATOMIC-CREATE-FILES never throws itself.
: MANY-THROWS ( n -- str str )
   dup MANY-THROW-AT = if E-FS-BAND throw then
   MANY-FILE ;

\ The body: both files are named `twice`, the second's name taken since FILL.
: MANY-TWICE ( n -- str str ) {: idx :}
   s" twice" idx 0= if s" first" else s" second" then ;

: MANY-HOLDS ( n -- ) {: idx :}
   idx MANY-PATH$ MANY-GOT-BUF MANY-CAP FS:READ-ALL {: gotu :}
   MANY-GOT-BUF gotu >str idx MANY-BYTES T$= ;

: MANY-REMOVE ( n -- )
   0 ?do i MANY-PATH$ FS:REMOVE-FILE loop
   MANY-DIR$ FS:REMOVE-DIR ;

\ The byte sum CREATE-MANY's first call publishes.
: MANY-PUBLISHED-BYTES ( -- n )
   0 MANY-COUNT 0 ?do i MANY-TAKEN <> if i MANY-SIZE + then loop ;

public
\ FS:ATOMIC-CREATE-FILES: a name taken before it and one taken since FILL keep
\ their bytes and go uncounted; REMOVE-DIR finds no sibling.
: CREATE-MANY ( -- )
   FMT-ROOT$ s" many" MANY-DIR-BUF FS:JOIN-PATH MANY-DIR-U !
   MANY-DIR$ FS:MAKE-DIR
   MANY-TAKEN MANY-PATH$ s" taken" FS:WRITE-ALL
   MANY-DIR$ MANY-COUNT [: MANY-FILE ;] FS:ATOMIC-CREATE-FILES
   {: published bytes :}
   s" FS:ATOMIC-CREATE-FILES answers how many names it published" T-LABEL
   published MANY-COUNT 1- T=
   s" ... and the sum of their bytes" T-LABEL
   bytes MANY-PUBLISHED-BYTES T=
   s" a name taken before FS:ATOMIC-CREATE-FILES keeps its bytes" T-LABEL
   MANY-TAKEN MANY-PATH$ MANY-GOT-BUF MANY-CAP FS:READ-ALL {: takenu :}
   MANY-GOT-BUF takenu >str s" taken" T$=
   s" every other name FS:ATOMIC-CREATE-FILES made holds its bytes" T-LABEL
   MANY-COUNT 0 ?do i MANY-TAKEN <> if i MANY-HOLDS then loop
   MANY-DIR$ 2 [: MANY-TWICE ;] FS:ATOMIC-CREATE-FILES {: twice-pub twice-bytes :}
   s" ... and counts no name taken since FILL" T-LABEL
   twice-pub 1 T=
   twice-bytes s" first" STR:LEN T=
   s" a name taken since FILL keeps the first file's bytes" T-LABEL
   MANY-DIR$ s" twice" MANY-PATH-BUF FS:JOIN-PATH {: twiceu :}
   MANY-PATH-BUF twiceu >str MANY-GOT-BUF MANY-CAP FS:READ-ALL {: gotu :}
   MANY-GOT-BUF gotu >str s" first" T$=
   T-LABEL-CLEAR
   MANY-PATH-BUF twiceu >str FS:REMOVE-FILE
   MANY-COUNT MANY-REMOVE ;

\ A body's throw in the one group: none of its names is made, and
\ REMOVE-DIR shows no sibling.
: CREATE-MANY-THROW ( -- )
   MANY-DIR$ FS:MAKE-DIR
   s" a body's throw passes through FS:ATOMIC-CREATE-FILES" T-LABEL
   [: MANY-DIR$ MANY-COUNT [: MANY-THROWS ;] FS:ATOMIC-CREATE-FILES 2drop ;]
   E-FS-BAND TTHROWSQ
   s" ... and none of the group's names is made" T-LABEL
   MANY-COUNT 0 ?do i MANY-PATH$ FS:TRY-LSTAT TFALSE loop
   T-LABEL-CLEAR
   0 MANY-REMOVE ;

private
variable MANY-KEYED

\ Counts a name file 0's sibling begins: `.tmp-`, the SHA-256 of `0`, `-`.
: MANY-KEY-COUNT ( str -- ) {: name:str :}
   name s" .tmp-5feceb66ffc86f38d952786c6d696c79c2dbc239dd4e91b46729d73a27fb57e9-"
   STR:STARTS-WITH? if 1 MANY-KEYED +! then ;

\ The body: MANY-FILE; file 1's call counts file 0's sibling, still open.
: MANY-KEYED-FILE ( n -- str str ) {: idx :}
   idx 1 = if MANY-DIR$ [: MANY-KEY-COUNT ;] FS-LIST:EACH then
   idx MANY-FILE ;

public
\ FS:ATOMIC-CREATE-FILES keys each sibling by its file's name.
: CREATE-MANY-KEYED ( -- )
   MANY-DIR$ FS:MAKE-DIR
   0 MANY-KEYED !
   MANY-DIR$ 2 [: MANY-KEYED-FILE ;] FS:ATOMIC-CREATE-FILES 2drop
   s" an FS:ATOMIC-CREATE-FILES sibling begins with its name's key" T-LABEL
   MANY-KEYED @ 1 T=
   T-LABEL-CLEAR
   2 MANY-REMOVE ;

HB-TARGET-WINDOWS? 0= [if]
private
\ The soft descriptor limit under which spare descriptors are free.
: MANY-SHORT-SOFT ( n -- n ) {: spare :}
   0 0 begin over spare < while
      dup OS-FILE:OPEN? 0= if swap 1+ swap then 1+
   repeat nip ;

\ How many times the body was asked for each file.
create MANY-CALLS-BUF MANY-COUNT allot

\ The body: MANY-FILE, counting the call in MANY-CALLS-BUF.
: MANY-COUNTED ( n -- str str ) {: idx :}
   MANY-CALLS-BUF idx + {: at:^ :}
   at c@ 1+ >U8 at c!
   idx MANY-FILE ;

: MANY-SHORT-CALL ( -- n n )
   MANY-COUNT 0 ?do 0 MANY-CALLS-BUF i + c! loop
   MANY-DIR$ MANY-COUNT [: MANY-COUNTED ;] FS:ATOMIC-CREATE-FILES ;

: MANY-SHORT-THROW ( -- )
   [: MANY-DIR$ MANY-COUNT [: MANY-THROWS ;] FS:ATOMIC-CREATE-FILES 2drop ;]
   E-FS-BAND TTHROWSQ ;

: MANY-NO-DESCRIPTOR ( -- )
   [: MANY-DIR$ 1 [: MANY-FILE ;] FS:ATOMIC-CREATE-FILES 2drop ;] FS:EMFILE OPEN-REJECTED ;

public
\ Fewer descriptors free than files: every name is still made, holding its
\ bytes, and REMOVE-DIR shows no sibling.
: CREATE-MANY-SHORT ( -- )
   MANY-DIR$ FS:MAKE-DIR
   FD-LIMIT:SOFT {: saved:n :}
   MANY-SPARE MANY-SHORT-SOFT FD-LIMIT:SOFT!
   [: MANY-SHORT-CALL ;] [: saved FD-LIMIT:SOFT! ;] finally
   {: published:n bytes:n :}
   s" FS:ATOMIC-CREATE-FILES short of descriptors publishes every name" T-LABEL
   published MANY-COUNT T=
   s" ... and every one holds its bytes" T-LABEL
   MANY-COUNT 0 ?do i MANY-HOLDS loop
   s" ... and asks the body once for each file" T-LABEL
   MANY-COUNT 0 ?do MANY-CALLS-BUF i + c@ 1 T= loop
   T-LABEL-CLEAR
   MANY-COUNT MANY-REMOVE ;

\ A body's throw in a later group, short of descriptors: earlier groups'
\ names hold their bytes, none from the throw on is made, and REMOVE-DIR
\ shows no sibling.
: CREATE-MANY-SHORT-THROW ( -- )
   MANY-DIR$ FS:MAKE-DIR
   FD-LIMIT:SOFT {: saved:n :}
   MANY-SPARE MANY-SHORT-SOFT FD-LIMIT:SOFT!
   s" a body's throw in a later group passes through FS:ATOMIC-CREATE-FILES" T-LABEL
   [: MANY-SHORT-THROW ;] [: saved FD-LIMIT:SOFT! ;] finally
   s" ... and earlier groups' names hold their bytes" T-LABEL
   MANY-THROW-AT MANY-SPARE - 0 ?do i MANY-HOLDS loop
   s" ... and none from the throw on is made" T-LABEL
   MANY-COUNT MANY-THROW-AT ?do i MANY-PATH$ FS:TRY-LSTAT TFALSE loop
   T-LABEL-CLEAR
   MANY-THROW-AT 0 ?do
      i MANY-PATH$ FS:TRY-LSTAT if i MANY-PATH$ FS:REMOVE-FILE then
   loop
   0 MANY-REMOVE ;

\ No descriptor free and no sibling held: E-FS-OPEN with FS:ERRNO EMFILE, and
\ REMOVE-DIR shows no sibling.
: CREATE-MANY-NO-DESCRIPTOR ( -- )
   MANY-DIR$ FS:MAKE-DIR
   FD-LIMIT:SOFT {: saved:n :}
   1 MANY-SHORT-SOFT FD-LIMIT:SOFT!
   s" FS:ATOMIC-CREATE-FILES with no descriptor free is E-FS-OPEN, EMFILE" T-LABEL
   [: MANY-NO-DESCRIPTOR ;] [: saved FD-LIMIT:SOFT! ;] finally
   T-LABEL-CLEAR
   0 MANY-REMOVE ;
[then]
\ Windows has no descriptor limit to lower.
HB-TARGET-WINDOWS? [if]
public
: CREATE-MANY-SHORT ( -- ) ;
: CREATE-MANY-SHORT-THROW ( -- ) ;
: CREATE-MANY-NO-DESCRIPTOR ( -- ) ;
[then]
;package

: FMT-TEST-DIRS ( -- )
   FMT-MKDIR-PATH FS:MAKE-DIR
   FMT-MKDIR-PATH FS:DIR? TTRUE
   FMT-NEST-C FS:MAKE-DIRS
   FMT-NEST-A FS:DIR? TTRUE
   FMT-NEST-B FS:DIR? TTRUE
   FMT-NEST-C FS:DIR? TTRUE ;

\ Under a parent it cannot write, FS:MAKE-DIRS keeps the folder already there
\ and fails the one it must make with mkdir's own FS:ERRNO, EACCES, which the
\ mode restored after it does not replace. Each call is caught so the mode comes
\ back before an assert; the first runs while FMT-NEST-C exists, and a throw from
\ it would leave a folder the exit cleanup cannot remove.
: FMT-TEST-DIRS-DENIED ( -- )
   FMT-NEST-B FMT-MODE-0555 FS:CHMOD-MODE
   [: FMT-NEST-C FS:MAKE-DIRS ;] catch
   FMT-NEST-B FMT-MODE-0755 FS:CHMOD-MODE
   0 T=
   FMT-NEST-C FS:REMOVE-DIR
   FMT-NEST-B FMT-MODE-0555 FS:CHMOD-MODE
   [: FMT-NEST-C FS:MAKE-DIRS ;] catch FS:ERRNO {: code:n cause:n :}
   FMT-NEST-B FMT-MODE-0755 FS:CHMOD-MODE
   code E-FS-IO T=
   cause FMT-EACCES T=
   FMT-NEST-C FS:DIR? TFALSE ;

: FMT-TEST-DIRS-FILE ( -- )
   FMT-RENAME-DST s" x" FMT-COLLIDE-BUF FS:JOIN-PATH FMT-COLLIDE-U !
   s" FS:MAKE-DIRS under a file throws E-FS-IO with ENOTDIR" T-LABEL
   [: FMT-COLLIDE FS:MAKE-DIRS ;] catch FS:ERRNO {: code:n cause:n :}
   code E-FS-IO T=
   cause FMT-ENOTDIR T=
   s" the throw's text names the file in the way" T-LABEL
   SB-RESET s" cannot make `" SB-APPEND FMT-RENAME-DST SB-APPEND s" `: " SB-APPEND
   E-FS-IO REASON:TEXT$ SB$ STR:STARTS-WITH? TTRUE
   s" FS:MAKE-DIRS of a file throws E-FS-IO with EEXIST" T-LABEL
   [: FMT-RENAME-DST FS:MAKE-DIRS ;] catch FS:ERRNO {: fcode:n fcause:n :}
   fcode E-FS-IO T=
   fcause FS:EEXIST T=
   FMT-RENAME-DST FMT-COLLIDE-BUF FMT-COLLIDE-U FMT-COPY!
   FS:SLASH FMT-COLLIDE-BUF FMT-COLLIDE-U @ + c!
   FMT-COLLIDE-U @ 1+ FMT-COLLIDE-U !
   s" FS:MAKE-DIRS of a file and a separator throws E-FS-IO with EEXIST" T-LABEL
   [: FMT-COLLIDE FS:MAKE-DIRS ;] catch FS:ERRNO {: scode:n scause:n :}
   scode E-FS-IO T=
   scause FS:EEXIST T=
   T-LABEL-CLEAR ;

\ FS:MKTEMP-DIR-IN under a base it cannot write fails with mkdir's own
\ FS:ERRNO, EACCES, which the collision probe and the mode restored after it do
\ not replace. The call is caught so the mode comes back before an assert.
\ FMT-TEST-DIRS-DENIED left FMT-NEST-B for the base.
: FMT-TEST-TEMP-DENIED ( -- )
   FMT-NEST-B FMT-MODE-0555 FS:CHMOD-MODE
   [: FMT-NEST-B s" denied" FS:MKTEMP-DIR-IN drop ;] catch FS:ERRNO
   {: code:n cause:n :}
   FMT-NEST-B FMT-MODE-0755 FS:CHMOD-MODE
   s" FS:MKTEMP-DIR-IN under an unwritable base keeps mkdir's cause" T-LABEL
   code E-FS-IO T=
   cause FMT-EACCES T=
   T-LABEL-CLEAR ;

package FS-TEST
create NAMED-BUF PATH-CAP allot
create NAMED-DIR-BUF PATH-CAP allot

\ The directory each name below goes in; a case that empties it removes it.
: NAMED-DIR$ ( -- str )
   FMT-ROOT$ s" named" NAMED-DIR-BUF FS:JOIN-PATH NAMED-DIR-BUF swap >str ;

: NAMED$ ( n -- str )
   {: n:n :}
   NAMED-DIR$ {: dir:str :}
   dir STR:DATA NAMED-BUF dir STR:LEN BYTE-COPY
   FS:SLASH NAMED-BUF dir STR:LEN + c!
   dir STR:LEN 1+ n + dir STR:LEN 1+ ?do 110 NAMED-BUF i + c! loop
   NAMED-BUF dir STR:LEN 1+ n + >str ;

public
\ Past NAME_MAX, the host rejects the component: E-FS-IO with its cause.
: DIRS-NAME-TOO-LONG ( -- )
   [: 300 NAMED$ FS:MAKE-DIRS ;] catch FS:ERRNO {: code:n cause:n :}
   code E-FS-IO T=
   cause FS:ENAMETOOLONG T=
   NAMED-DIR$ FS:REMOVE-DIR ;

\ The sibling carries the name only as its key, so any last name up to NAME_MAX
\ is written and no sibling stays behind.
: ATOMIC-NAMED ( n -- )
   {: n:n :}
   NAMED-DIR$ FS:MAKE-DIR
   n NAMED$ s" long" FS:ATOMIC-WRITE-FILE
   n NAMED$ FMT-READ-BUF 64 FS:READ-ALL 4 T=
   FMT-READ-BUF 4 >str s" long" T$=
   n NAMED$ FS:REMOVE-FILE
   NAMED-DIR$ FS:REMOVE-DIR ;

\ A last name past NAME_MAX is the host's rejection, named by its cause; the
\ sibling it staged goes.
: ATOMIC-NAME-TOO-LONG ( -- )
   NAMED-DIR$ FS:MAKE-DIR
   [: 300 NAMED$ s" x" FS:ATOMIC-WRITE-FILE ;] catch
   FS:ERRNO {: code:n cause:n :}
   code E-FS-IO T=
   cause FS:ENAMETOOLONG T=
   NAMED-DIR$ FS:REMOVE-DIR ;

\ FS:ATOMIC-TARGET's realpath drops the /. pad, and the target's directory
\ leaves no room within PATH-CAP for a sibling.
: ATOMIC-PATH-CAP ( -- )
   PATH-CAP 8 - {: least:n :}
   least PATH-CAP least - 1 and + FMT-DEEP-DIR {: deep:str :}
   deep STR:DATA {: dir:^ :}
   PATH-CAP 2 - deep STR:LEN ?do
      FS:SLASH dir i + c!  [char] . dir i 1+ + c!
   2 +loop
   FS:SLASH dir PATH-CAP 2 - + c!
   [char] x dir PATH-CAP 1- + c!
   dir PATH-CAP >str s" capped" FS:ATOMIC-WRITE-FILE
   dir PATH-CAP >str FMT-READ-BUF 64 FS:READ-ALL 6 T=
   FMT-READ-BUF 6 >str s" capped" T$= ;

private
\ NAMED$ n's sibling, in NAMED-DIR$, has a 92-byte name that begins with head.
: SIBLING-NAMED ( n str -- ) {: n:n head:str :}
   n NAMED$ FS:RESERVE-SIBLING {: sib:str fd:n :}
   fd FS:CLOSE-FD 0 T=
   NAMED-DIR$ STR:LEN 1+ {: at:n :}
   sib STR:DATA NAMED-DIR$ STR:LEN >str NAMED-DIR$ T$=
   sib STR:DATA at + head STR:LEN >str head T$=
   sib STR:LEN at 92 + T=
   sib FS:REMOVE-FILE ;

public
: ATOMIC-SIBLING-NAME ( -- )
   s" a reserved sibling's name is its last name's key and 92 bytes" T-LABEL
   NAMED-DIR$ FS:MAKE-DIR
   1 s" .tmp-1b16b1df538ba12dc3f97edbb85caa7050d46c148134290feba80f8236c83db9-"
   SIBLING-NAMED
   255 s" .tmp-3bb555e4ed3e8c6e1818a52c8917ddaa25e9333eeb43a22a9890047c3ded92cc-"
   SIBLING-NAMED
   NAMED-DIR$ FS:REMOVE-DIR ;

HB-TARGET-WINDOWS? 0= [if]
private
\ The mode a new sibling of NAMED$ 1 has at its creation under umask 0022, from
\ FS:RESERVE-SIBLING-PRIVATE if private?, else FS:RESERVE-SIBLING; the umask is
\ restored first and the sibling removed.
: RESERVED-MODE ( bool -- n ) {: private?:bool :}
   $12 UMASK-CALL {: saved:u32 :}
   [: private? if 1 NAMED$ FS:RESERVE-SIBLING-PRIVATE
      else 1 NAMED$ FS:RESERVE-SIBLING then ;]
   catch {: code:n :}
   saved UMASK-CALL drop
   code 0<> if code throw then
   {: sib:str fd:n :}
   sib FS:STAT-MODE FMT-MODE-PERM and {: mode:n :}
   fd FS:CLOSE-FD 0 T=
   sib FS:REMOVE-FILE
   mode ;

public
\ FS:RESERVE-SIBLING-PRIVATE creates its file 0600 under a umask that lets
\ others read, where FS:RESERVE-SIBLING's is 0644.
: RESERVE-PRIVATE ( -- )
   NAMED-DIR$ FS:MAKE-DIR
   s" a private sibling is 0600 from its creation" T-LABEL
   true RESERVED-MODE FMT-MODE-0600 T=
   s" a plain sibling is 0644 under umask 0022" T-LABEL
   false RESERVED-MODE FS:MODE-0644 T=
   T-LABEL-CLEAR
   NAMED-DIR$ FS:REMOVE-DIR ;
[then]

\ Windows has no umask, which the case sets.
HB-TARGET-WINDOWS? [if]
public
: RESERVE-PRIVATE ( -- ) ;
[then]
;package

\ A base of the longest length FS:MKTEMP-DIR-IN builds in still takes a temp.
: FMT-TEMP-BASE-MAX ( -- )
   s" max" STR:LEN FS:TEMP-DIR-BASE-MAX FMT-DEEP-DIR {: base:str :}
   base s" max" FS:MKTEMP-DIR-IN {: temp:str :}
   temp FS:DIR? TTRUE
   temp STR:DATA base STR:LEN >str base T$= ;

\ The name's length does not grow with mono-ns, its seed, as the host stays up.
: FMT-TEMP-NAME-LEN ( -- )
   s" a temp's name has 8 characters after its prefix" T-LABEL
   FMT-TEMP-BASE s" len" FS:MKTEMP-DIR-IN {: temp:str :}
   temp FS:DIR? TTRUE
   FMT-TEMP-BASE s" len-" FMT-UNIQUE-BUF FS:JOIN-PATH {: wantu:n :}
   temp FMT-UNIQUE-BUF wantu >str STR:STARTS-WITH? TTRUE
   temp STR:LEN wantu 8 + T=
   temp FS:CLEANUP-DIR+ ;

: FMT-TEST-TEMPS ( -- )
   FMT-TEMP-BASE s" one" FS:MKTEMP-DIR-IN dup FS:DIR? TTRUE FS:CLEANUP-DIR+
   FMT-TEMP-BASE s" two" FS:MKTEMP-DIR-IN dup FS:DIR? TTRUE FS:CLEANUP-DIR+
   s" habu-fs-mut" FS:MKTEMP-DIR dup FS:DIR? TTRUE FS:CLEANUP-DIR+
   FMT-TEMP-BASE-MAX
   FMT-TEMP-NAME-LEN ;

\ A base that already ends in a slash, as macOS's TMPDIR does, takes no second
\ one. FMT-TEST-DIRS left FMT-MKDIR-PATH for the base.
: FMT-TEST-TEMP-SLASH ( -- )
   FMT-MKDIR-PATH FMT-COLLIDE-BUF FMT-COLLIDE-U FMT-COPY!
   FS:SLASH FMT-COLLIDE-BUF FMT-COLLIDE-U @ + c!
   FMT-COLLIDE-U @ 1+ FMT-COLLIDE-U !
   FMT-COLLIDE s" slash" FS:MKTEMP-DIR-IN {: temp:str :}
   temp FS:DIR? TTRUE
   FMT-MKDIR-PATH s" slash-" FMT-UNIQUE-BUF FS:JOIN-PATH {: wantu:n :}
   temp FMT-UNIQUE-BUF wantu >str STR:STARTS-WITH? TTRUE
   temp FS:REMOVE-DIR ;

: FMT-TEST-MKTEMP ( -- )
   s" FS:MKTEMP makes a private read-write file under the temp root" T-LABEL
   s" habu-fs-mkf" FS:MKTEMP {: path:str file:fd :}
   path FMT-COLLIDE-BUF FMT-COLLIDE-U FMT-COPY!
   FMT-COLLIDE FS:CLEANUP+
   s" TMPDIR" GETENV drop dup STR:LEN 0= if drop s" /tmp" then FMT-REAL
   s" habu-fs-mkf-" FMT-UNIQUE-BUF FS:JOIN-PATH {: wantu:n :}
   FMT-COLLIDE FMT-UNIQUE-BUF wantu >str STR:STARTS-WITH? TTRUE
   FMT-COLLIDE FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0600 T=
   file FD>N s" mkstemp" write 7 T=
   file FD>N FMT-READ-BUF 64 SPAN:MAKE read 0 T=
   file FD>N FS:CLOSE-FD 0 T=
   FMT-COLLIDE FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" mkstemp" T$=
   s" habu-fs-mkf" FS:MKTEMP {: next:str nextfd:fd :}
   next FS:CLEANUP+
   nextfd FD>N FS:CLOSE-FD 0 T=
   next FMT-COLLIDE T$<> ;

\ Child engines: TMPDIR is read from the process environment, which a running
\ process does not change for itself. A child whose TMPDIR cannot hold a temp
\ directory or file exits nonzero with one stderr line naming TMPDIR and the
\ value, and the uncaught code. One whose TMPDIR reaches a directory through a
\ symlink (macOS /tmp is /private/tmp) makes its directory under the canonical
\ spelling. Paths and child programs live under this test's root.
package FMT-TMPDIR
private

\ A child's stderr line can echo a TMPDIR of nearly PATH-CAP bytes.
PATH-CAP 1+ 4 * constant CAP
10 constant NL

create OUT CAP allot
create ERR CAP allot
create MISSING-BUF PATH-CAP allot
create PROG-BUF PATH-CAP allot
create FILE-PROG-BUF PATH-CAP allot
create CANON-PROG-BUF PATH-CAP allot
create CAUGHT-PROG-BUF PATH-CAP allot
create TEXT-PROG-BUF PATH-CAP allot
create OVER-BUF PATH-CAP 1+ allot
create WANT-BUF PATH-CAP 2 * 512 + allot  \ a record's code, message, value, reason and help
variable MISSING-U
variable PROG-U
variable FILE-PROG-U
variable CANON-PROG-U
variable CAUGHT-PROG-U
variable TEXT-PROG-U
variable WANT-U

: MISSING$ ( -- str )
   MISSING-BUF MISSING-U @ >str ;

: PROG$ ( -- str )
   PROG-BUF PROG-U @ >str ;

: FILE-PROG$ ( -- str )
   FILE-PROG-BUF FILE-PROG-U @ >str ;

: CANON-PROG$ ( -- str )
   CANON-PROG-BUF CANON-PROG-U @ >str ;

: CAUGHT-PROG$ ( -- str )
   CAUGHT-PROG-BUF CAUGHT-PROG-U @ >str ;

: TEXT-PROG$ ( -- str )
   TEXT-PROG-BUF TEXT-PROG-U @ >str ;

: PATHS! ( -- )
   FMT-ROOT$ s" no-such-tmpdir" MISSING-BUF FS:JOIN-PATH MISSING-U !
   FMT-ROOT$ s" tmpdir-child.f" PROG-BUF FS:JOIN-PATH PROG-U !
   FMT-ROOT$ s" tmpdir-file.f" FILE-PROG-BUF FS:JOIN-PATH FILE-PROG-U !
   FMT-ROOT$ s" tmpdir-canon.f" CANON-PROG-BUF FS:JOIN-PATH CANON-PROG-U !
   FMT-ROOT$ s" tmpdir-caught.f" CAUGHT-PROG-BUF FS:JOIN-PATH CAUGHT-PROG-U !
   FMT-ROOT$ s" tmpdir-text.f" TEXT-PROG-BUF FS:JOIN-PATH TEXT-PROG-U ! ;

: PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\ns\q tmpdir-child\q FS:MKTEMP-DIR drop\n" ;

: FILE-PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\ns\q tmpdir-file\q FS:MKTEMP drop drop\n" ;

: CAUGHT-PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\n: GO ( -- ) [: s\q tmpdir-caught\q FS:MKTEMP drop drop ;] catch E-FS-DIR <> if 3 throw then 1 s\q on\q write drop ;\nGO\n" ;

: TEXT-PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\nrequire src/lib/reason.f\n: GO ( -- ) [: s\q tmpdir-child\q FS:MKTEMP-DIR drop ;] catch {: rc:n :} rc 0= if 3 throw then rc . rc REASON:TEXT$ type ;\nGO\n" ;

: CANON-PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\n: LINE ( str -- ) {: s :} 1 s write drop 1 S\\\q \\n\q write drop ;\ns\q canon\q FS:MKTEMP-DIR LINE\n" ;

\ A directory one byte past the longest TMPDIR with room for the temp name
\ PROG-SRC$ asks for, whose prefix is tmpdir-child.
: LONG$ ( -- str )
   s" tmpdir-child" STR:LEN FS:TEMP-DIR-BASE-MAX 1+ FMT-DEEP-DIR ;

: CHILD-ENV ( str -- ) {: s:str :}
   PROC-ARGV-ENV-RESET
   s" TMPDIR" s PROC-ENV-SET ;

: CAPTURE ( str -- len len PROCESS:ending ) {: prog:str :}
   PROC-ENV-INHERIT-MISSING
   prog PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-CAPTURE-OUTCOME ;

: WANT+ ( str -- ) {: s:str :}
   s STR:DATA WANT-BUF WANT-U @ + s STR:LEN BYTE-COPY
   WANT-U @ s STR:LEN + WANT-U ! ;

\ The prose record of TMPDIR s, kept out of SB: RECORD-ONCE reads it after the
\ library calls that run the child, which may reset SB. The quotation appends
\ its reason with WANT+.
: WANT! ( str str str [ -- ] str -- )
   {: name:str why:str s:str reason h:str :}
   0 WANT-U !
   s" error[" WANT+  name WANT+  s" ]: " WANT+  why WANT+
   S\" \n  = TMPDIR: " WANT+  s WANT+
   S\" \n  = reason: " WANT+  reason execute
   S\" \n  = help: " WANT+  h WANT+  S\" \n\n" WANT+ ;

: WANT$ ( -- str ) WANT-BUF WANT-U @ >str ;

: DIR-WANT! ( str -- ) {: s:str :}
   s" E-FS-DIR" s" the temporary directory is not a directory" s
   [: s" TMPDIR `" WANT+  s WANT+  s" ` names no directory: " WANT+
      FS:ENOENT FS:ERRNO$ WANT+ ;]
   s" point TMPDIR at an existing directory" WANT! ;

\ The record of a TMPDIR whose real path leaves no room for the temp name.
: LONG-WANT! ( -- )
   LONG$ {: long:str :}
   s" E-FS-CAPACITY" s" the temporary directory is too long for a temp path" long
   [: s" the real path of TMPDIR `" WANT+  long WANT+  s" ` is " WANT+
      long STR:LEN FMT:INT$ WANT+  s"  bytes, past the " WANT+
      s" tmpdir-child" STR:LEN FS:TEMP-DIR-BASE-MAX FMT:INT$ WANT+
      s" -byte cap" WANT+ ;]
   s" point TMPDIR at a directory with a shorter path" WANT! ;

\ The child failed printing WANT$ once, as the record its uncaught throw of code
\ carries, in place of the engine's own record of that throw.
: RECORD-ONCE ( str len len PROCESS:ending n -- )
   {: prog:str outu:len erru:len oc code:n :}
   oc MATCH PROCESS:ending
     exited OF 0 T<> ENDOF
     signaled OF s" exit" s" signal" T-ENDING-MISS ENDOF
     timeout OF prog OUT outu LEN>N >str ERR erru LEN>N >str T-TIMED-OUT ENDOF
   ;MATCH
   ERR erru LEN>N >str WANT$ STR:COUNT-SUB 1 T=
   ERR erru LEN>N >str code TEST-EVAL:THROWN-HEAD$ STR:CONTAINS? TFALSE ;

: REJECTED ( str str n -- )
   {: prog:str s:str code:n :}
   s CHILD-ENV prog CAPTURE {: outu:len erru:len oc :}
   prog outu erru oc code RECORD-ONCE ;

\ tools/check.f checking prog under TMPDIR s: its run makes a temp directory.
: CHECK-REJECTED ( str str n -- )
   {: prog:str s:str code:n :}
   s CHILD-ENV
   s" --load" PROC-ARGV+  s" tools/check.f" PROC-ARGV+
   s" --" PROC-ARGV+
   prog CAPTURE {: outu:len erru:len oc :}
   prog outu erru oc code RECORD-ONCE ;

\ A child that catches FS:MKTEMP's E-FS-DIR goes on and prints no record.
: CAUGHT ( -- )
   MISSING$ CHILD-ENV CAUGHT-PROG$ CAPTURE {: outu:len erru:len oc :}
   CAUGHT-PROG$ OUT outu LEN>N >str ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   OUT outu LEN>N >str s" on" T$=
   ERR erru LEN>N >str s" " T$= ;

\ Code n's line, as `.` prints it, the start of what TEXT-PROG$ prints.
: TEXT-WANT ( n -- ^VEC:vector<u8> ) {: code:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   code FMT:INT$ v VEC:APPEND  S\" \n" v VEC:APPEND
   v ;

\ A child that catches FS:MKTEMP-DIR's rejection under TMPDIR s prints its
\ code and the text it states, the bytes v holds; v is deleted.
: STATED ( str ^VEC:vector<u8> -- ) {: s:str v:^ :}
   s CHILD-ENV TEXT-PROG$ CAPTURE {: outu:len erru:len oc :}
   TEXT-PROG$ OUT outu LEN>N >str ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   OUT outu LEN>N >str v VEC:BYTES T$=
   v VEC:DELETE ;

\ A child under TMPDIR path states code n's text: TMPDIR `PATH`, then rest.
: ROOT-WANT ( n str str -- ) {: code:n path:str rest:str :}
   code TEXT-WANT {: v:^ :}
   s" TMPDIR `" v VEC:APPEND  path v VEC:APPEND  s" `" v VEC:APPEND
   rest v VEC:APPEND
   path v STATED ;

\ The texts of a missing TMPDIR, one naming a file, one past PATH-CAP and one
\ whose real path leaves no room for the temp name.
: TEXTS ( -- )
   TEXT-PROG$ TEXT-PROG-SRC$ FS:WRITE-ALL
   TEXT-PROG$ FS:CLEANUP+
   E-FS-DIR TEXT-WANT {: v:^ :}
   s" TMPDIR `" v VEC:APPEND  MISSING$ v VEC:APPEND
   s" ` names no directory: " v VEC:APPEND  FS:ENOENT FS:ERRNO$ v VEC:APPEND
   MISSING$ v STATED
   E-FS-DIR PROG$ s"  names no directory" ROOT-WANT
   [char] / OVER-BUF c!
   [char] a >U8 OVER-BUF 1+ PATH-CAP SPAN:MAKE SPAN:FILL
   OVER-BUF PATH-CAP 1+ >str {: over:str :}
   E-FS-CAPACITY TEXT-WANT {: w:^ :}
   s" TMPDIR is " w VEC:APPEND  PATH-CAP 1+ FMT:INT$ w VEC:APPEND
   s"  bytes, past the " w VEC:APPEND  PATH-CAP FMT:INT$ w VEC:APPEND
   s" -byte cap" w VEC:APPEND
   over w STATED
   LONG$ {: long:str :}
   E-FS-CAPACITY TEXT-WANT {: x:^ :}
   s" the real path of TMPDIR `" x VEC:APPEND  long x VEC:APPEND
   s" ` is " x VEC:APPEND  long STR:LEN FMT:INT$ x VEC:APPEND
   s"  bytes, past the " x VEC:APPEND
   s" tmpdir-child" STR:LEN FS:TEMP-DIR-BASE-MAX FMT:INT$ x VEC:APPEND
   s" -byte cap" x VEC:APPEND
   long x STATED ;

\ With TMPDIR a link to a directory, the line the child prints is its own
\ realpath. The directory is removed by name, so the parent's removal shows the
\ child made nothing else there.
: CANONICAL ( -- )
   FMT-PARENT-A FS:MAKE-DIR
   FMT-PARENT-A FMT-PARENT-LINK FS:MAKE-SYMLINK
   CANON-PROG$ CANON-PROG-SRC$ FS:WRITE-ALL
   CANON-PROG$ FS:CLEANUP+
   FMT-PARENT-LINK CHILD-ENV
   CANON-PROG$ CAPTURE {: outu:len erru:len oc :}
   CANON-PROG$ OUT outu LEN>N >str ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   OUT outu LEN>N >str NL 0 STR:SPLIT-NEXT drop drop {: td:str :}
   td td FMT-REAL T$=
   td FS:REMOVE-DIR
   FMT-PARENT-LINK FS:REMOVE-FILE
   FMT-PARENT-A FS:REMOVE-DIR ;

public

: RUN ( -- )
   PATHS!
   PROG$ PROG-SRC$ FS:WRITE-ALL
   PROG$ FS:CLEANUP+
   FILE-PROG$ FILE-PROG-SRC$ FS:WRITE-ALL
   FILE-PROG$ FS:CLEANUP+
   s" a missing TMPDIR is rejected by a record naming it" T-LABEL
   MISSING$ DIR-WANT!  PROG$ MISSING$ E-FS-DIR REJECTED
   s" FS:MKTEMP rejects a missing TMPDIR by a record naming it" T-LABEL
   MISSING$ DIR-WANT!  FILE-PROG$ MISSING$ E-FS-DIR REJECTED
   s" tools/check.f rejects a missing TMPDIR by a record naming it" T-LABEL
   MISSING$ DIR-WANT!  PROG$ MISSING$ E-FS-DIR CHECK-REJECTED
   s" a TMPDIR with no room for the temp name is rejected by a record naming it"
   T-LABEL
   LONG-WANT!
   PROG$ LONG$ E-FS-CAPACITY REJECTED
   s" a caught rejection of a missing TMPDIR prints no record" T-LABEL
   CAUGHT-PROG$ CAUGHT-PROG-SRC$ FS:WRITE-ALL
   CAUGHT-PROG$ FS:CLEANUP+
   CAUGHT
   s" a caught rejection of a TMPDIR states what it found" T-LABEL
   TEXTS
   s" a TMPDIR through a link makes a canonical temp directory" T-LABEL
   CANONICAL ;

;package

\ getcwd answers the resolved path. The link case runs a child started there:
\ this process's working directory is every other test's too.
package FMT-CWD
private

PATH-CAP 1+ constant CAP
create OUT CAP allot
create ERR CAP allot
create PROG-BUF PATH-CAP allot
create GONE-PROG-BUF PATH-CAP allot
create GONE-BUF PATH-CAP allot
variable PROG-U
variable GONE-PROG-U
variable GONE-U

: PROG$ ( -- str ) PROG-BUF PROG-U @ >str ;

: GONE-PROG$ ( -- str ) GONE-PROG-BUF GONE-PROG-U @ >str ;

: GONE$ ( -- str ) GONE-BUF GONE-U @ >str ;

: PROG-SRC$ ( -- str ) S\" require src/lib/fs-mutate.f\nFS:CURRENT-DIR type\n" ;

\ Removes the directory it starts in, then prints the code and the text of
\ FS:CURRENT-DIR's rejection.
: GONE-PROG-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\nrequire src/lib/reason.f\n: GO ( -- ) FS:CURRENT-DIR FS:REMOVE-DIR [: FS:CURRENT-DIR drop ;] catch {: rc:n :} rc 0= if 3 throw then rc . rc REASON:TEXT$ type ;\nGO\n" ;

: PROG! ( -- )
   FMT-ROOT$ s" cwd-child.f" PROG-BUF FS:JOIN-PATH PROG-U !
   PROG$ PROG-SRC$ FS:WRITE-ALL
   PROG$ FS:CLEANUP+ ;

\ What program prog, run in directory cwd, printed; it exits 0.
: RUN-IN ( str str -- str ) {: prog:str cwd:str :}
   PROC-ARGV-ENV-RESET  PROC-ENV-INHERIT-MISSING  prog PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ cwd s" "
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   prog OUT outu LEN>N >str ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   OUT outu LEN>N >str ;

: CHILD ( str -- str ) {: cwd:str :}
   PROG$ cwd RUN-IN ;

\ getcwd fails with ENOENT once the directory it would name is removed, on
\ Linux; Windows removes no process's current directory.
: GONE ( -- )
   FMT-ROOT$ s" cwd-gone.f" GONE-PROG-BUF FS:JOIN-PATH GONE-PROG-U !
   GONE-PROG$ GONE-PROG-SRC$ FS:WRITE-ALL
   GONE-PROG$ FS:CLEANUP+
   FMT-ROOT$ s" cwd-gone" GONE-BUF FS:JOIN-PATH GONE-U !
   GONE$ FS:MAKE-DIR
   GONE$ FS:CLEANUP-TREE+
   GONE-PROG$ GONE$ RUN-IN {: got:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   E-FS-IO FMT:INT$ want VEC:APPEND
   S\" \nthe host cannot name the current directory: " want VEC:APPEND
   FS:ENOENT FS:ERRNO$ want VEC:APPEND
   got want VEC:BYTES T$=
   want VEC:DELETE ;

: THROUGH-LINK ( -- )
   FMT-PARENT-A FS:MAKE-DIR
   FMT-PARENT-A FMT-PARENT-LINK FS:MAKE-SYMLINK
   FMT-PARENT-LINK CHILD {: got:str :}
   got FMT-PARENT-A FMT-REAL T$=
   FMT-PARENT-LINK FS:REMOVE-FILE
   FMT-PARENT-A FS:REMOVE-DIR ;

: AT-PATH-CAP ( -- )
   PATH-CAP FMT-DEEP-DIR {: deep:str :}
   deep CHILD deep T$= ;

public

: RUN ( -- )
   PROG!
   s" FS:CURRENT-DIR is getcwd's spelling of ." T-LABEL
   FS:CURRENT-DIR s" ." FMT-REAL T$=
   s" FS:CURRENT-DIR under a symlinked directory is the resolved directory" T-LABEL
   THROUGH-LINK
   s" FS:CURRENT-DIR answers a directory of PATH-CAP bytes" T-LABEL
   AT-PATH-CAP
   HB-TARGET-LINUX? if
      s" FS:CURRENT-DIR in a removed directory states getcwd's errno" T-LABEL
      GONE
   then ;

;package

\ Each FS word that answers a path answers a view only its own next call
\ writes: a call of another FS word between the answer and its use leaves it
\ whole.
package FS-TEST
package ANSWERS
private

PATH-CAP 1+ constant CAP
10 constant NL
create SAVED PATH-CAP allot
create OTHER PATH-CAP allot
create OUT CAP allot
create ERR CAP allot
create PROG-BUF PATH-CAP allot
variable SAVED-U
variable OTHER-U
variable PROG-U

: SAVE ( str -- ) {: s:str :}
   s STR:DATA SAVED s STR:LEN BYTE-COPY  s STR:LEN SAVED-U ! ;

: SAVED$ ( -- str ) SAVED SAVED-U @ >str ;

: OTHER$ ( -- str ) OTHER OTHER-U @ >str ;

: PROG$ ( -- str ) PROG-BUF PROG-U @ >str ;

: KEPT ( str -- ) SAVED$ T$= ;

: PATHZ-KEPT ( -- )
   s" FS:>PATHZ's path survives another FS call" T-LABEL
   s" answer-pathz" FS:>PATHZ {: z:^ :}
   s" no-such-answer-path" FS:DIR? TFALSE
   z s" answer-pathz" STR:LEN >str s" answer-pathz" T$=
   z s" answer-pathz" STR:LEN + c@ 0 T= ;

: TARGET-KEPT ( -- )
   s" FS:ATOMIC-TARGET's path survives another FS call" T-LABEL
   FMT-ROOT$ s" target" OTHER FS:JOIN-PATH OTHER-U !
   OTHER$ FS:ATOMIC-TARGET {: t:str :}
   t SAVE
   s" habu-answer-target" FS:MKTEMP-DIR FS:CLEANUP-DIR+
   t KEPT ;

\ The sibling outlasts ATOMIC-TARGET's stash of the target's last name.
: SIBLING-KEPT ( [ str -- str n ] -- ) {: reserve :}
   FMT-ROOT$ s" sibling-target" OTHER FS:JOIN-PATH OTHER-U !
   OTHER$ reserve execute {: sib:str fd:n :}
   sib SAVE
   fd FS:CLOSE-FD 0 T=
   OTHER$ FS:ATOMIC-TARGET drop
   sib KEPT
   SAVED$ FS:REMOVE-FILE ;

: MKTEMP-DIR-IN-KEPT ( -- )
   s" FS:MKTEMP-DIR-IN's path survives another FS call" T-LABEL
   FMT-ROOT$ s" answer-in" FS:MKTEMP-DIR-IN {: d:str :}
   d SAVE
   s" habu-answer-in" FS:MKTEMP-DIR FS:CLEANUP-DIR+
   d KEPT
   SAVED$ FS:REMOVE-DIR ;

: MKTEMP-DIR-KEPT ( -- )
   s" FS:MKTEMP-DIR's path survives another FS call" T-LABEL
   s" habu-answer-dir" FS:MKTEMP-DIR {: d:str :}
   d SAVE
   FMT-ROOT$ s" answer-dir" FS:MKTEMP-DIR-IN FS:CLEANUP-DIR+
   d KEPT
   SAVED$ FS:REMOVE-DIR ;

\ REPLACE-STAGED makes its stage, a temp directory, beside the file it
\ replaces.
: MKTEMP-KEPT ( -- )
   s" FS:MKTEMP's path survives FS:REPLACE-STAGED onto it" T-LABEL
   s" habu-answer-file" FS:MKTEMP {: p:str file:fd :}
   p SAVE
   file FD>N FS:CLOSE-FD 0 T=
   p [: s" staged" FS:WRITE-ALL ;] FS:REPLACE-STAGED
   p KEPT
   SAVED$ OUT CAP FS:READ-ALL {: u:n :}
   OUT u >str s" staged" T$=
   SAVED$ FS:REMOVE-FILE ;

: CURRENT-DIR-KEPT ( -- )
   s" FS:CURRENT-DIR's path survives another FS call" T-LABEL
   FS:CURRENT-DIR {: c:str :}
   c SAVE
   s" habu-answer-cwd" FS:MKTEMP-DIR FS:CLEANUP-DIR+
   c KEPT ;

\ With TMPDIR empty FS:TEMP-DIR answers the host's directory, which the child
\ prints after an FS:CURRENT-DIR, then again on its own line.
: HOST-SRC$ ( -- str )
   S\" require src/lib/fs-mutate.f\n: GO ( -- ) FS:TEMP-DIR {: t:str :} FS:CURRENT-DIR drop t type 10 emit FS:TEMP-DIR type ;\nGO\n" ;

: HOST-OUT ( -- str )
   FMT-ROOT$ s" answer-host.f" PROG-BUF FS:JOIN-PATH PROG-U !
   PROG$ HOST-SRC$ FS:WRITE-ALL
   PROG$ FS:CLEANUP+
   PROC-ARGV-ENV-RESET  s" TMPDIR" s" " PROC-ENV-SET
   PROC-ENV-INHERIT-MISSING  PROG$ PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ FMT-ROOT$ s" "
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   PROC-CWD:RUN-ARGV-ENV-CWD-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   PROG$ OUT outu LEN>N >str ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   OUT outu LEN>N >str ;

: TEMP-DIR-KEPT ( -- )
   s" FS:TEMP-DIR's host directory survives another FS call" T-LABEL
   HOST-OUT {: out:str :}
   out STR:LEN 2 / {: k:n :}
   k 0 > TTRUE
   out STR:LEN k 2 * 1+ T=
   out STR:DATA k + c@ NL T=
   out STR:DATA k >str  out STR:DATA k 1+ + k >str T$= ;

public

: RUN ( -- )
   PATHZ-KEPT
   TARGET-KEPT
   s" FS:RESERVE-SIBLING's path survives another FS call" T-LABEL
   [: FS:RESERVE-SIBLING ;] SIBLING-KEPT
   s" FS:RESERVE-SIBLING-PRIVATE's path survives another FS call" T-LABEL
   [: FS:RESERVE-SIBLING-PRIVATE ;] SIBLING-KEPT
   MKTEMP-DIR-IN-KEPT
   MKTEMP-DIR-KEPT
   MKTEMP-KEPT
   CURRENT-DIR-KEPT
   TEMP-DIR-KEPT ;

;package

public
: PATH-ANSWERS ( -- ) ANSWERS:RUN ;
;package

\ A task takes an answer slot from the heap only when it calls the slot's
\ word, reuses it on the word's next call, and gives it back when it ends.
\ A task's first heap block claims its region a heap record, whose lists hold
\ what is left of each region of its heap not yet given back whole. The
\ offset below is src/core/block-heap.f's heap record's on a 64-bit target.
HB-TARGET-LINUX? [if]
package FS-TEST
package SLOTS
private

CAST: >CELL ( n -- ^n )
136 constant FL-MAP-OFF                 \ the levels whose lists hold a block

$10000 constant STACK-BYTES
STACK-BYTES TASK:TASK WORKER
variable QUIET-HEAP
variable TWICE-HEAP
variable FIRST
variable SECOND

\ The cell of the running task's region that holds its heap record, 0 before
\ its first take: a fresh task's empty SB text lies in its region's band.
: HEAP-CELL ( -- ^n )
   SB$ STR:DATA STRING-ABI:START - BLOCK-HEAP-ABI:HEAP-OFF + CELL-VIEW ;

\ Calls an FS word that answers no path.
: QUIET ( -- )
   HEAP-CELL {: heap:^ :}
   s" no-such-slot-path" FS:DIR? drop
   heap @ QUIET-HEAP !
   0 TASK:RETURN ;

\ Two temp directories, each removed at once; where each answer lay.
: TWICE ( -- )
   HEAP-CELL {: heap:^ :}
   s" habu-slot" FS:MKTEMP-DIR {: a:str :}
   a STR:DATA NULL-PTR - FIRST !
   a FS:REMOVE-DIR
   s" habu-slot" FS:MKTEMP-DIR {: b:str :}
   b STR:DATA NULL-PTR - SECOND !
   b FS:REMOVE-DIR
   heap @ TWICE-HEAP !
   0 TASK:RETURN ;

\ Runs the body on WORKER and joins it.
: RUN-JOINED ( [ -- ] -- ) {: body :}
   body WORKER TASK:ACTIVATE
   WORKER TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

public

: RUN ( -- )
   s" a task calling no path-answering FS word takes no heap" T-LABEL
   [: QUIET ;] RUN-JOINED  QUIET-HEAP @ 0 T=
   s" FS:MKTEMP-DIR's second call on a task reuses its slot" T-LABEL
   [: TWICE ;] RUN-JOINED
   SECOND @ FIRST @ T=
   s" a finished task gives its answer slots back" T-LABEL
   TWICE-HEAP @ 0 T<>  TWICE-HEAP @ FL-MAP-OFF + >CELL @ 0 T= ;

;package

public
: ANSWER-SLOTS ( -- ) SLOTS:RUN ;
;package
[then]
HB-TARGET-LINUX? 0= [if]
package FS-TEST
public
: ANSWER-SLOTS ( -- ) ;
;package
[then]

: FMT-PATH-IDENTITY-MISSING ( -- )
   FMT-BROKEN-TARGET FS:PATH-IDENTITY 2drop ;

\ A path under a regular file: its stat fails with ENOTDIR.
: FMT-UNDER-FILE ( -- str )
   FMT-LINK-TARGET s" x" FMT-COLLIDE-BUF FS:JOIN-PATH FMT-COLLIDE-U !
   FMT-COLLIDE ;

: FMT-SAMEFILE-NOTDIR ( -- )
   FMT-UNDER-FILE FMT-LINK-TARGET FS:SAMEFILE drop ;

: FMT-TRY-IDENTITY-NOTDIR ( -- )
   FMT-UNDER-FILE FS:TRY-PATH-IDENTITY drop 2drop ;

: FMT-PATH-IDENTITY-NUL ( -- )
   S\" a\zb" FS:PATH-IDENTITY 2drop ;

\ The link and its target name one file; the copy source is another.
: FMT-TEST-PATH-IDENTITY ( -- )
   s" a symlink and its target have one identity" T-LABEL
   FMT-LINK FS:PATH-IDENTITY FMT-LINK-TARGET FS:PATH-IDENTITY
   {: link-dev:n link-ino:n dev:n ino:n :}
   link-dev dev T=
   link-ino ino T=
   s" two files have different identities" T-LABEL
   FMT-COPY-SRC FS:PATH-IDENTITY {: other-dev:n other-ino:n :}
   other-dev dev = other-ino ino = and TFALSE
   s" a missing path has no identity" T-LABEL
   [: FMT-PATH-IDENTITY-MISSING ;] E-FS-STAT TTHROWSQ
   s" cannot read the status of " FMT-BROKEN-TARGET
   s" : No such file or directory" FMT-STAT-TEXT
   s" a path under a file is not compared" T-LABEL
   [: FMT-SAMEFILE-NOTDIR ;] E-FS-STAT TTHROWSQ
   s" cannot read the status of " FMT-COLLIDE s" : Not a directory" FMT-STAT-TEXT
   s" a path under a file is not inspected" T-LABEL
   [: FMT-TRY-IDENTITY-NOTDIR ;] E-FS-STAT TTHROWSQ
   s" cannot read the status of " FMT-COLLIDE s" : Not a directory" FMT-STAT-TEXT
   s" a path holding a NUL has no identity" T-LABEL
   [: FMT-PATH-IDENTITY-NUL ;] E-FFI-NUL TTHROWSQ ;

: FMT-TEST-SYMLINK ( -- )
   FMT-LINK-TARGET s" link-target" FS:WRITE-ALL
   FMT-LINK-TARGET FMT-LINK FS:MAKE-SYMLINK
   FMT-LINK FS:SYMLINK? TTRUE
   FMT-LINK FS:FILE? TTRUE
   FMT-TEST-PATH-IDENTITY
   FMT-LINK FMT-READ-BUF 64 FS:READ-ALL 11 T=
   FMT-READ-BUF 11 >str s" link-target" T$=
   FMT-LINK FS:REMOVE-FILE
   FMT-LINK FS:SYMLINK? TFALSE
   FMT-LINK-TARGET FS:FILE? TTRUE
   FMT-LINK-TARGET FS:REMOVE-FILE
   FMT-LINK-TARGET FS:EXISTS? TFALSE ;

: FMT-TEST-BROKEN-SYMLINK ( -- )
   FMT-BROKEN-TARGET FMT-BROKEN-LINK FS:MAKE-SYMLINK
   FMT-BROKEN-LINK FS:EXISTS? TFALSE
   FMT-BROKEN-LINK FS:SYMLINK? TTRUE
   \ It still names its target: a file made there reads through it.
   FMT-BROKEN-TARGET s" arrived" FS:WRITE-ALL
   FMT-BROKEN-LINK FMT-READ-BUF 64 FS:READ-ALL 7 T=
   FMT-READ-BUF 7 >str s" arrived" T$=
   FMT-BROKEN-TARGET FS:REMOVE-FILE
   FMT-BROKEN-LINK FS:REMOVE-FILE
   FMT-BROKEN-LINK FS:SYMLINK? TFALSE ;

create FMT-TARGET-BUF PATH-CAP allot

: FMT-READ-LINK ( str -- str )
   FMT-TARGET-BUF PATH-CAP SPAN:MAKE FS:READ-LINK {: n :}
   FMT-TARGET-BUF n >str ;

: FMT-READ-LINK-FILE ( -- )
   FMT-LINK-TARGET FMT-READ-LINK drop ;

: FMT-READ-LINK-INTO ( n -- ) {: len :}
   FMT-LINK FMT-TARGET-BUF len SPAN:MAKE FS:READ-LINK drop ;

: FMT-TEST-READ-LINK ( -- )
   FMT-LINK-TARGET s" link-target" FS:WRITE-ALL
   s" a link's absolute target reads back" T-LABEL
   FMT-LINK-TARGET FMT-LINK FS:MAKE-SYMLINK
   FMT-LINK FMT-READ-LINK FMT-LINK-TARGET T$=
   FMT-LINK FS:REMOVE-FILE
   s" a link's relative target reads back" T-LABEL
   s" link-target.txt" FMT-LINK FS:MAKE-SYMLINK
   FMT-LINK FMT-READ-LINK s" link-target.txt" T$=
   s" a target exactly filling its span is E-FS-CAPACITY" T-LABEL
   [: 15 FMT-READ-LINK-INTO ;] E-FS-CAPACITY TTHROWSQ
   s" a link read into an empty span is E-FS-CAPACITY" T-LABEL
   [: 0 FMT-READ-LINK-INTO ;] E-FS-CAPACITY TTHROWSQ
   FMT-LINK FS:REMOVE-FILE
   s" a plain file read as a link is E-FS-IO with EINVAL" T-LABEL
   [: FMT-READ-LINK-FILE ;] E-FS-IO TTHROWSQ
   FS:ERRNO FS:EINVAL T=
   s" cannot read the symbolic link " FMT-LINK-TARGET s" : Invalid argument"
   FMT-IO-TEXT
   T-LABEL-CLEAR
   FMT-LINK-TARGET FS:REMOVE-FILE ;

\ A failed symlink and a failed remove state what they could not do, on
\ which paths, and the host's reason.
: FMT-TEST-NAMED-FAILURES ( -- )
   FMT-LINK-TARGET s" link-target" FS:WRITE-ALL
   FMT-LINK-TARGET FMT-LINK FS:MAKE-SYMLINK
   s" a symlink over a taken name is E-FS-IO stating both paths" T-LABEL
   [: FMT-MAKE-SYMLINK-EXISTS ;] E-FS-IO TTHROWSQ
   s" cannot make the symbolic link " FMT-LINK FMT-LINK-TARGET s" File exists"
   FMT-TO-TEXT
   FMT-LINK FS:REMOVE-FILE
   FMT-LINK-TARGET FS:REMOVE-FILE
   s" removing a missing file is E-FS-IO stating the path" T-LABEL
   [: FMT-REMOVE-MISSING ;] E-FS-IO TTHROWSQ
   s" cannot remove " s" no-such-habu-fs-remove-file"
   s" : No such file or directory" FMT-IO-TEXT
   T-LABEL-CLEAR ;

: FMT-TEST-REMOVE-TREE ( -- )
   FMT-WRITE-TREE
   FMT-TREE-ROOT-FILE FS:FILE? TTRUE
   FMT-TREE-LEAF FS:FILE? TTRUE
   FMT-TREE-DOTS-FILE FS:FILE? TTRUE
   FMT-TREE FS:REMOVE-TREE
   FMT-TREE FS:EXISTS? TFALSE
   FMT-TREE FS:REMOVE-TREE
   s" no-such-habu-fs-remove-tree" FS:REMOVE-TREE ;

: FMT-TEST-REMOVE-TREE-SYMLINK-DIR ( -- )
   FMT-LINK-DIR FS:MAKE-DIR
   FMT-LINK-DIR-FILE s" kept" FS:WRITE-ALL
   FMT-TREE FS:MAKE-DIR
   FMT-LINK-DIR FMT-TREE-DIR-LINK FS:MAKE-SYMLINK
   FMT-TREE-DIR-LINK FS:SYMLINK? TTRUE
   FMT-TREE FS:REMOVE-TREE
   FMT-TREE FS:EXISTS? TFALSE
   FMT-LINK-DIR FS:DIR? TTRUE
   FMT-LINK-DIR-FILE FS:FILE? TTRUE ;

create FMT-ROOT-PATH-BUF PATH-CAP allot

\ FMT-TREE with a trailing slash: lstat of `link/` resolves the link.
: FMT-TREE-SLASH$ ( -- str )
   FMT-TREE {: s:str :}
   s STR:DATA FMT-ROOT-PATH-BUF s STR:LEN BYTE-COPY
   FS:SLASH FMT-ROOT-PATH-BUF s STR:LEN + c!
   FMT-ROOT-PATH-BUF s STR:LEN 1 + >str ;

: FMT-REMOVE-TREE-SLASH ( -- )
   FMT-TREE-SLASH$ FS:REMOVE-TREE ;

: FMT-TEST-REMOVE-TREE-SLASHED-LINK ( -- )
   FMT-LINK-DIR FMT-TREE FS:MAKE-SYMLINK
   FMT-REMOVE-TREE-SLASH
   s" FS:REMOVE-TREE of link/ unlinks the link" T-LABEL
   FMT-TREE FS:SYMLINK? TFALSE
   s" FS:REMOVE-TREE of link/ keeps the target and its file" T-LABEL
   FMT-LINK-DIR FS:DIR? TTRUE
   FMT-LINK-DIR-FILE FS:FILE? TTRUE ;

: FMT-TEST-REMOVE-TREE-DANGLING ( -- )
   FMT-BROKEN-TARGET FMT-BROKEN-LINK FS:MAKE-SYMLINK
   FMT-BROKEN-LINK FS:REMOVE-TREE
   s" FS:REMOVE-TREE unlinks a dangling link root" T-LABEL
   FMT-BROKEN-LINK FS:SYMLINK? TFALSE
   FMT-TREE FS:MAKE-DIR
   FMT-BROKEN-TARGET FMT-TREE-DIR-LINK FS:MAKE-SYMLINK
   FMT-TREE FS:REMOVE-TREE
   s" FS:REMOVE-TREE unlinks a dangling link inside the tree" T-LABEL
   FMT-TREE FS:EXISTS? TFALSE ;

\ kept.txt/x: a root whose parent component is a regular file.
: FMT-REMOVE-TREE-NOTDIR ( -- )
   FMT-LINK-DIR-FILE s" x" FMT-ROOT-PATH-BUF FS:JOIN-PATH {: u:n :}
   FMT-ROOT-PATH-BUF u >str FS:REMOVE-TREE ;

\ kept.txt/: a regular file spelled as a directory.
: FMT-REMOVE-FILE-SLASH ( -- )
   FMT-LINK-DIR-FILE {: s:str :}
   s STR:DATA FMT-ROOT-PATH-BUF s STR:LEN BYTE-COPY
   FS:SLASH FMT-ROOT-PATH-BUF s STR:LEN + c!
   FMT-ROOT-PATH-BUF s STR:LEN 1 + >str FS:REMOVE-TREE ;

: FMT-TEST-REMOVE-TREE-NOTDIR ( -- )
   [: FMT-REMOVE-TREE-NOTDIR ;] catch FS:ERRNO {: code:n cause:n :}
   s" FS:REMOVE-TREE of a root under a file throws E-FS-STAT" T-LABEL
   code E-FS-STAT T=
   s" cannot read the status of "
   FMT-ROOT-PATH-BUF FMT-LINK-DIR-FILE STR:LEN 2 + >str
   s" : Not a directory" FMT-STAT-TEXT
   s" FS:ERRNO names ENOTDIR" T-LABEL
   cause FMT-ENOTDIR T=
   [: FMT-REMOVE-FILE-SLASH ;] catch FS:ERRNO {: fcode:n fcause:n :}
   s" FS:REMOVE-TREE of file/ throws E-FS-STAT with ENOTDIR" T-LABEL
   fcode E-FS-STAT T=
   fcause FMT-ENOTDIR T=
   s" and keeps the file" T-LABEL
   FMT-LINK-DIR-FILE FS:FILE? TTRUE ;

: FMT-DEEP$ ( n -- str ) {: level:n :}
   FMT-TREE {: s:str :}
   s STR:DATA FMT-ROOT-PATH-BUF s STR:LEN BYTE-COPY
   level 0 ?do
      FS:SLASH FMT-ROOT-PATH-BUF s STR:LEN i 2 * + + c!
      100 FMT-ROOT-PATH-BUF s STR:LEN i 2 * + 1 + + c!
   loop
   FMT-ROOT-PATH-BUF s STR:LEN level 2 * + >str ;

: FMT-TEST-RMDIR-ERRNO ( -- )
   [: FMT-RMDIR-MISSING ;] catch FS:ERRNO {: code:n cause:n :}
   s" removing a missing directory is E-FS-IO with ENOENT" T-LABEL
   code E-FS-IO T=
   cause FS:ENOENT T=
   s" cannot remove the directory " s" no-such-habu-fs-rmdir"
   s" : No such file or directory" FMT-IO-TEXT
   1 FMT-DEEP$ FS:MAKE-DIRS
   [: FMT-TREE FS:REMOVE-DIR ;] catch FS:ERRNO {: full:n full-cause:n :}
   s" removing a directory that holds one is E-FS-IO with ENOTEMPTY" T-LABEL
   full E-FS-IO T=
   full-cause FS:ENOTEMPTY T=
   FMT-TREE FS:REMOVE-TREE ;

\ A tree deeper than the walk's starting frames whose last directory is
\ locked: the removal grows its frames on the way down, then unlinkat rejects
\ the deepest level with EACCES while every level above it is open. A leaked
\ descriptor would hold the lowest free number.
40 constant FMT-DEEP-LEVELS

: FMT-TEST-REMOVE-TREE-DEPTH-FDS ( -- )
   FMT-DEEP-LEVELS FMT-DEEP$ FS:MAKE-DIRS
   FMT-DEEP-LEVELS 1 - FMT-DEEP$ FMT-MODE-0555 FS:CHMOD-MODE
   FMT-NEXT-FD {: before:n :}
   [: FMT-TREE FS:REMOVE-TREE ;] catch FS:ERRNO {: code:n cause:n :}
   FMT-DEEP-LEVELS 1 - FMT-DEEP$ FMT-MODE-0755 FS:CHMOD-MODE
   s" a deep FS:REMOVE-TREE rejected below a locked level is E-FS-IO, EACCES" T-LABEL
   code E-FS-IO T=
   cause FS:EACCES T=
   s" cannot remove " s" d" s" : Permission denied" FMT-IO-TEXT
   s" a rejected FS:REMOVE-TREE closes every descriptor it opened" T-LABEL
   FMT-NEXT-FD before T=
   FMT-TREE FS:REMOVE-TREE ;

\ Linux only: no test makes a tree Finder cannot delete.
HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: FMT-MKDIRAT mkdirat ( n ^u8 n -- i32 ) ;FUNCTION

\ Each level's name: PATH-CAP FMT-PAST-NAME-U / 1+ levels of it pass PATH-CAP.
200 constant FMT-PAST-NAME-U
create FMT-PAST-NAME FMT-PAST-NAME-U allot

: FMT-PAST-NAME$ ( -- str )
   FMT-PAST-NAME-U 0 ?do 112 FMT-PAST-NAME i + c! loop
   FMT-PAST-NAME FMT-PAST-NAME-U >str ;

\ The level under directory fd, made and opened; fd is closed.
: FMT-PAST-LEVEL ( n -- n ) {: fd:n :}
   fd FMT-PAST-NAME$ FS:>PATHZ FMT-MODE-0755 FMT-MKDIRAT 0 T=
   fd FMT-PAST-NAME$ FS:>PATHZ OS-FILE:OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT {: child:n :}
   fd OS-FILE:CLOSE
   child 0 >= TTRUE
   child ;

\ A tree made a level at a time under its parent's descriptor, whose deepest
\ paths pass PATH-CAP, so no path FS takes reaches them.
: FMT-TEST-REMOVE-TREE-PAST-PATH-CAP ( -- )
   FMT-TREE FS:MAKE-DIR
   FMT-NEXT-FD {: before:n :}
   OS-FILE:AT-CWD FMT-TREE FS:>PATHZ OS-FILE:OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT
   PATH-CAP FMT-PAST-NAME-U / 1+ 0 ?do FMT-PAST-LEVEL loop
   OS-FILE:CLOSE
   FMT-TREE FS:REMOVE-TREE
   s" FS:REMOVE-TREE removes a tree whose paths pass PATH-CAP" T-LABEL
   FMT-TREE FS:EXISTS? TFALSE
   s" ... and closes every descriptor it opened" T-LABEL
   FMT-NEXT-FD before T= ;
[then]
HB-TARGET-LINUX? 0= [if]
: FMT-TEST-REMOVE-TREE-PAST-PATH-CAP ( -- ) ;
[then]

package FMT-SPECIAL

variable LISTENER          \ the bound socket's descriptor, -1 when none
create MKFIFO-PATH PATH-CAP allot
variable MKFIFO-U


: TOOL ( str ^u8 -- n ) {: name:str dst:^ :}
   name dst FIND-EXECUTABLE MATCH option
      none OF
         2 s" fs-mutate-test: required executable missing: " write drop
         2 name write drop 2 S\" \n" write drop
         E-PROC-PATH throw
      ENDOF
      some OF ENDOF
   ;MATCH ;


: FIND-TOOLS ( -- )
   s" mkfifo" MKFIFO-PATH TOOL MKFIFO-U ! ;


: MAKE-FIFO ( -- )
   PROC-ARGV-RESET
   FMT-TREE-LEAF PROC-ARGV+
   MKFIFO-PATH MKFIFO-U @ >str -1 >FD -1 >FD -1 >FD PROC-RUN-ARGV-IO-RC
   MATCH result
      ok OF drop ENDOF
      err OF drop E-FS-IO throw ENDOF
   ;MATCH ;


\ A real filesystem socket stays bound until the tree has been removed.
\ Closing it leaves its file: FS:REMOVE-TREE owns that claim.
: BIND-SOCKET ( -- )
   FMT-TREE-ROOT-FILE UNIX:BIND MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N LISTENER ! ENDOF
      failed OF drop E-FS-IO throw ENDOF
   ;MATCH ;


: UNBIND ( -- )
   LISTENER @ 0 >= if
      LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER MATCH TCP4:status
         ok OF ENDOF
         failed OF TCP4:ERRNO>N 0 T= ENDOF
      ;MATCH
   then ;


: REMOVE-SPECIAL-TREE ( -- )
   BIND-SOCKET
   s" the path is a bound Unix socket" T-LABEL
   FMT-TREE-ROOT-FILE FS:STAT-MODE FS:S-IFMT and $C000 T=
   s" the nested inode is a FIFO" T-LABEL
   FMT-TREE-LEAF FS:STAT-MODE FS:S-IFMT and FMT-S-IFIFO T=
   FMT-TREE FS:REMOVE-TREE ;


public

: RUN ( -- )
   FIND-TOOLS
   FMT-TREE-GRAND FS:MAKE-DIRS
   MAKE-FIFO
   -1 LISTENER !
   [: REMOVE-SPECIAL-TREE ;] catch {: rc:n :}
   UNBIND
   s" FS:REMOVE-TREE unlinks a bound Unix socket and a nested FIFO" T-LABEL
   rc 0 T=
   FMT-TREE FS:EXISTS? TFALSE
   FMT-TREE-ROOT-FILE FS:EXISTS? if FMT-TREE-ROOT-FILE FS:REMOVE-FILE then
   FMT-TREE-LEAF FS:EXISTS? if FMT-TREE-LEAF FS:REMOVE-FILE then
   FMT-TREE FS:REMOVE-TREE ;

;package

\ Each test runs one module word in two tasks at once and asserts what the other
\ task could not disturb. T1 is the witnessed failure, a task's returned temp
\ directory path replaced by another task's: it fails when fs-mutate.f stages
\ that name process-wide. T7 fails when FS:COPY-FILE-STREAM pumps through one
\ process-wide buffer. T4's paths stay registered on purpose:
\ FMT-TEST-CLEANUP's FS:CLEANUP-RUN removes them before the root goes.
package FMT-TASKS
private

$10000 constant STACK-BYTES
STACK-BYTES TASK:TASK WORKER-A
STACK-BYTES TASK:TASK WORKER-B

20 constant ROUNDS
200 constant SWAPS
16 constant REGS

\ Round counters, not flags, so no round clears what the next one sets.
variable A-READY
variable B-DONE
variable T1-BAD
PATH-CAP SPAN-BUFFER: A-TMP
PATH-CAP SPAN-BUFFER: B-TMP
variable A-TMP-U
variable B-TMP-U
PATH-CAP SPAN-BUFFER: A-REG
PATH-CAP SPAN-BUFFER: B-REG

create P-A1 PATH-CAP allot   variable P-A1-U
create P-A2 PATH-CAP allot   variable P-A2-U
create P-B1 PATH-CAP allot   variable P-B1-U
create P-B2 PATH-CAP allot   variable P-B2-U
create P-AW PATH-CAP allot   variable P-AW-U
create P-BW PATH-CAP allot   variable P-BW-U
create P-RA PATH-CAP allot   variable P-RA-U
create P-RAS PATH-CAP allot  variable P-RAS-U
create P-RAF PATH-CAP allot  variable P-RAF-U
create P-RAG PATH-CAP allot  variable P-RAG-U
create P-RB PATH-CAP allot   variable P-RB-U
create P-RBS PATH-CAP allot  variable P-RBS-U
create P-RBF PATH-CAP allot  variable P-RBF-U
create P-RBG PATH-CAP allot  variable P-RBG-U
create P-KEEP PATH-CAP allot variable P-KEEP-U
create P-W5 PATH-CAP allot   variable P-W5-U
create P-W5S PATH-CAP allot  variable P-W5S-U
create P-W5F1 PATH-CAP allot variable P-W5F1-U
create P-W5F2 PATH-CAP allot variable P-W5F2-U
create P-W5D PATH-CAP allot  variable P-W5D-U
create P-W5DS PATH-CAP allot variable P-W5DS-U
create P-W5DF PATH-CAP allot variable P-W5DF-U
create P-CAS PATH-CAP allot  variable P-CAS-U
create P-CAD PATH-CAP allot  variable P-CAD-U
create P-CBS PATH-CAP allot  variable P-CBS-U
create P-CBD PATH-CAP allot  variable P-CBD-U

: A1$ ( -- str ) P-A1 P-A1-U @ >str ;
: A2$ ( -- str ) P-A2 P-A2-U @ >str ;
: B1$ ( -- str ) P-B1 P-B1-U @ >str ;
: B2$ ( -- str ) P-B2 P-B2-U @ >str ;
: AW$ ( -- str ) P-AW P-AW-U @ >str ;
: BW$ ( -- str ) P-BW P-BW-U @ >str ;
: RA$ ( -- str ) P-RA P-RA-U @ >str ;
: RAS$ ( -- str ) P-RAS P-RAS-U @ >str ;
: RAF$ ( -- str ) P-RAF P-RAF-U @ >str ;
: RAG$ ( -- str ) P-RAG P-RAG-U @ >str ;
: RB$ ( -- str ) P-RB P-RB-U @ >str ;
: RBS$ ( -- str ) P-RBS P-RBS-U @ >str ;
: RBF$ ( -- str ) P-RBF P-RBF-U @ >str ;
: RBG$ ( -- str ) P-RBG P-RBG-U @ >str ;
: KEEP$ ( -- str ) P-KEEP P-KEEP-U @ >str ;
: W5$ ( -- str ) P-W5 P-W5-U @ >str ;
: W5S$ ( -- str ) P-W5S P-W5S-U @ >str ;
: W5F1$ ( -- str ) P-W5F1 P-W5F1-U @ >str ;
: W5F2$ ( -- str ) P-W5F2 P-W5F2-U @ >str ;
: W5D$ ( -- str ) P-W5D P-W5D-U @ >str ;
: W5DS$ ( -- str ) P-W5DS P-W5DS-U @ >str ;
: W5DF$ ( -- str ) P-W5DF P-W5DF-U @ >str ;
: CAS$ ( -- str ) P-CAS P-CAS-U @ >str ;
: CAD$ ( -- str ) P-CAD P-CAD-U @ >str ;
: CBS$ ( -- str ) P-CBS P-CBS-U @ >str ;
: CBD$ ( -- str ) P-CBD P-CBD-U @ >str ;
: A-BODY$ ( -- str ) s" task-a wrote this" ;
: B-BODY$ ( -- str ) s" b" ;

: PATHS! ( -- )
   FMT-ROOT$ s" task-a-1.txt" P-A1 FS:JOIN-PATH P-A1-U !
   FMT-ROOT$ s" task-a-2.txt" P-A2 FS:JOIN-PATH P-A2-U !
   FMT-ROOT$ s" task-b-1.txt" P-B1 FS:JOIN-PATH P-B1-U !
   FMT-ROOT$ s" task-b-2.txt" P-B2 FS:JOIN-PATH P-B2-U !
   FMT-ROOT$ s" task-a-atomic.txt" P-AW FS:JOIN-PATH P-AW-U !
   FMT-ROOT$ s" task-b-atomic.txt" P-BW FS:JOIN-PATH P-BW-U !
   FMT-ROOT$ s" rmt-a" P-RA FS:JOIN-PATH P-RA-U !
   RA$ s" sub" P-RAS FS:JOIN-PATH P-RAS-U !
   RA$ s" f.txt" P-RAF FS:JOIN-PATH P-RAF-U !
   RAS$ s" g.txt" P-RAG FS:JOIN-PATH P-RAG-U !
   FMT-ROOT$ s" rmt-b" P-RB FS:JOIN-PATH P-RB-U !
   RB$ s" sub" P-RBS FS:JOIN-PATH P-RBS-U !
   RB$ s" f.txt" P-RBF FS:JOIN-PATH P-RBF-U !
   RBS$ s" g.txt" P-RBG FS:JOIN-PATH P-RBG-U !
   FMT-ROOT$ s" rmt-keep.txt" P-KEEP FS:JOIN-PATH P-KEEP-U !
   FMT-ROOT$ s" w5" P-W5 FS:JOIN-PATH P-W5-U !
   W5$ s" sub" P-W5S FS:JOIN-PATH P-W5S-U !
   W5$ s" f-1.txt" P-W5F1 FS:JOIN-PATH P-W5F1-U !
   W5S$ s" f-2.txt" P-W5F2 FS:JOIN-PATH P-W5F2-U !
   FMT-ROOT$ s" w5-doomed" P-W5D FS:JOIN-PATH P-W5D-U !
   W5D$ s" sub" P-W5DS FS:JOIN-PATH P-W5DS-U !
   W5DS$ s" x.txt" P-W5DF FS:JOIN-PATH P-W5DF-U !
   FMT-ROOT$ s" copy-a-src.bin" P-CAS FS:JOIN-PATH P-CAS-U !
   FMT-ROOT$ s" copy-a-dst.bin" P-CAD FS:JOIN-PATH P-CAD-U !
   FMT-ROOT$ s" copy-b-src.bin" P-CBS FS:JOIN-PATH P-CBS-U !
   FMT-ROOT$ s" copy-b-dst.bin" P-CBD FS:JOIN-PATH P-CBD-U ! ;

: FILE-IS? ( str str -- ) {: path:str body:str :}
   path FMT-READ-BUF 64 FS:READ-ALL body STR:LEN T=
   FMT-READ-BUF body STR:LEN >str body T$= ;

\ A worker's answer: what it returned, which is 0, or the code it threw.
: JOIN-CODE ( ^n -- n )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH ;

\ Joins both workers before reading either; true when both answered 0. A
\ worker's throw ends its peer's wait with the same code, so both may answer it.
: JOIN-BOTH ( -- bool )
   WORKER-A JOIN-CODE WORKER-B JOIN-CODE {: a b :}
   a 0<> if a 0 T= then
   b 0<> if b 0 T= then
   a 0= b 0= and ;

: A-TMP$ ( -- str ) A-TMP A-TMP-U @ SPAN:TAKE SPAN:$ ;
: B-TMP$ ( -- str ) B-TMP B-TMP-U @ SPAN:TAKE SPAN:$ ;

\ A keeps a copy of the path FS:MKTEMP-DIR-IN handed it, waits until B has made one
\ of its own, and only then reads the span it is still holding.
: T1-A-ROUND ( n -- ) {: round :}
   FMT-ROOT$ s" race-a" FS:MKTEMP-DIR-IN {: path:str :}
   path A-TMP SPAN:COPY  path STR:LEN A-TMP-U !
   round A-READY atomic!
   B-DONE round WORKER-B TEST-WAIT:FOR-CELL
   path A-TMP$ STR:= 0= if 1 T1-BAD atomic-add drop then
   A-TMP$ FS:REMOVE-DIR ;

: T1-B-ROUND ( n -- ) {: round :}
   A-READY round WORKER-A TEST-WAIT:FOR-CELL
   FMT-ROOT$ s" race-b" FS:MKTEMP-DIR-IN {: path:str :}
   path B-TMP SPAN:COPY  path STR:LEN B-TMP-U !
   round B-DONE atomic!
   B-TMP$ FS:REMOVE-DIR ;

: T1-A ( -- ) ROUNDS 0 ?do i 1+ T1-A-ROUND loop 0 TASK:RETURN ;
: T1-B ( -- ) ROUNDS 0 ?do i 1+ T1-B-ROUND loop 0 TASK:RETURN ;

: T1-RUN ( -- )
   0 A-READY !  0 B-DONE !  0 T1-BAD !
   ['] T1-A WORKER-A TASK:ACTIVATE
   ['] T1-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH 0= if exit then
   s" another task cannot replace my returned temporary directory path" T-LABEL
   T1-BAD @ 0 T= ;

\ An even round moves the file out, an odd one moves it back, so SWAPS rounds
\ end where they started.
: T2-ROUND ( n str str -- ) {: round p1:str p2:str :}
   round 1 and 0= if p1 p2 FS:RENAME-FILE else p2 p1 FS:RENAME-FILE then ;

: T2-A ( -- ) SWAPS 0 ?do i A1$ A2$ T2-ROUND loop 0 TASK:RETURN ;
: T2-B ( -- ) SWAPS 0 ?do i B1$ B2$ T2-ROUND loop 0 TASK:RETURN ;

: T2-RUN ( -- )
   A1$ A-BODY$ FS:WRITE-ALL
   B1$ B-BODY$ FS:WRITE-ALL
   ['] T2-A WORKER-A TASK:ACTIVATE
   ['] T2-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH 0= if exit then
   s" two tasks renaming at once each moved only their own file" T-LABEL
   A1$ A-BODY$ FILE-IS?
   B1$ B-BODY$ FILE-IS?
   A2$ FS:EXISTS? TFALSE
   B2$ FS:EXISTS? TFALSE
   A1$ FS:REMOVE-FILE
   B1$ FS:REMOVE-FILE ;

: T3-A ( -- ) SWAPS 0 ?do AW$ A-BODY$ FS:ATOMIC-WRITE-FILE loop 0 TASK:RETURN ;
: T3-B ( -- ) SWAPS 0 ?do BW$ B-BODY$ FS:ATOMIC-WRITE-FILE loop 0 TASK:RETURN ;

: T3-RUN ( -- )
   ['] T3-A WORKER-A TASK:ACTIVATE
   ['] T3-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH 0= if exit then
   s" two tasks writing atomically at once each kept their own contents" T-LABEL
   AW$ A-BODY$ FILE-IS?
   BW$ B-BODY$ FILE-IS?
   AW$ FS:REMOVE-FILE
   BW$ FS:REMOVE-FILE ;

\ A replacement keeps the destination's regular mode.
: STAGE-RUN ( -- )
   AW$ s" old" FS:WRITE-ALL
   AW$ FMT-MODE-0640 FS:CHMOD-MODE
   AW$ s" replacement" FS:ATOMIC-WRITE-FILE
   s" the published replacement preserves content and mode" T-LABEL
   AW$ s" replacement" FILE-IS?
   AW$ FS:STAT-MODE FMT-MODE-PERM and FMT-MODE-0640 T=
   AW$ FS:REMOVE-FILE ;

: REG-NAME ( n n SPAN:span<u8> -- str ) {: which i dst :}
   SB-RESET
   FMT-ROOT$ SB-APPEND
   s" /reg-" SB-APPEND
   97 which + SB-APPEND-C
   s" -" SB-APPEND
   i FMT:SB-U
   SB$ {: s:str :}
   s dst SPAN:COPY
   dst s STR:LEN SPAN:TAKE SPAN:$ ;

: T4-REG-ONE ( n n SPAN:span<u8> -- ) {: which i dst :}
   which i dst REG-NAME {: name:str :}
   name s" reg" FS:WRITE-ALL
   name FS:CLEANUP+ ;

: T4-A ( -- ) REGS 0 ?do 0 i A-REG T4-REG-ONE loop 0 TASK:RETURN ;
: T4-B ( -- ) REGS 0 ?do 1 i B-REG T4-REG-ONE loop 0 TASK:RETURN ;

\ A lost registration leaves its file in the root, which FMT-TEST-CLEANUP's run
\ must empty.
: T4-RUN ( -- )
   ['] T4-A WORKER-A TASK:ACTIVATE
   ['] T4-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH drop ;

\ Two tasks remove two trees at once with FS:REMOVE-TREE, and a FS:WALK-FILES
\ callback removes a subtree while its walk stands: each walk owns its context.
variable T6-SEEN
variable T6-BAD

: A-TREE! ( -- )
   RA$ FS:MAKE-DIR  RAS$ FS:MAKE-DIR
   RAF$ A-BODY$ FS:WRITE-ALL  RAG$ A-BODY$ FS:WRITE-ALL ;

: B-TREE! ( -- )
   RB$ FS:MAKE-DIR  RBS$ FS:MAKE-DIR
   RBF$ B-BODY$ FS:WRITE-ALL  RBG$ B-BODY$ FS:WRITE-ALL ;

: T5-A ( -- ) ROUNDS 0 ?do A-TREE! RA$ FS:REMOVE-TREE loop 0 TASK:RETURN ;
: T5-B ( -- ) ROUNDS 0 ?do B-TREE! RB$ FS:REMOVE-TREE loop 0 TASK:RETURN ;

: T5-RUN ( -- )
   KEEP$ s" keep" FS:WRITE-ALL
   ['] T5-A WORKER-A TASK:ACTIVATE
   ['] T5-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH 0= if exit then
   s" two tasks removing trees at once each removed only its own" T-LABEL
   RA$ FS:EXISTS? TFALSE
   RB$ FS:EXISTS? TFALSE
   KEEP$ FS:FILE? TTRUE
   KEEP$ FS:REMOVE-FILE ;

\ The removed tree is not the walked one: a walk holds its directory open, and
\ getdirentries64 on a removed directory's descriptor answers -1, which the walk
\ reports as E-FS-DIR (measured). Two walks in flight cover disjoint trees. The
\ test proves the removal moves no part of the walk's state: every path the
\ callback gets starts at the walked root, and both files are still found.
: UNDER? ( str str -- bool ) {: s:str rs:str :}
   s STR:LEN rs STR:LEN <= if false exit then
   s STR:DATA rs STR:LEN >str rs STR:= ;

: T6-CB ( str -- ) {: s:str :}
   s W5$ UNDER? 0= if 1 T6-BAD +! then
   T6-SEEN @ 0= if W5D$ FS:REMOVE-TREE then
   1 T6-SEEN +! ;

: T6-TREES! ( -- )
   W5$ FS:MAKE-DIR  W5S$ FS:MAKE-DIR
   W5F1$ s" 1" FS:WRITE-ALL  W5F2$ s" 2" FS:WRITE-ALL
   W5D$ FS:MAKE-DIR  W5DS$ FS:MAKE-DIR  W5DF$ s" x" FS:WRITE-ALL ;

: T6-RUN ( -- )
   T6-TREES!
   0 T6-SEEN !  0 T6-BAD !
   W5$ [: T6-CB ;] FS:WALK-FILES
   s" a callback removed a tree, the walk stood" T-LABEL
   T6-BAD @ 0 T=
   T6-SEEN @ 2 T=
   W5D$ FS:EXISTS? TFALSE
   W5F1$ FS:FILE? TTRUE
   W5F2$ FS:FILE? TTRUE
   W5$ FS:REMOVE-TREE
   W5$ FS:EXISTS? TFALSE ;

\ Each source is five 8192-byte copy chunks and an odd remainder. A's byte at i
\ is i mod 251, B's its complement, so the two differ at every offset.
5 8192 * 37 + constant T7-LEN
create T7-A-SRC T7-LEN allot
create T7-B-SRC T7-LEN allot
create T7-A-GOT T7-LEN allot
create T7-B-GOT T7-LEN allot
variable T7-A-BAD
variable T7-B-BAD
variable T7-READY

: T7-FILL ( ^u8 n -- ) {: buf:^ mask :}
   T7-LEN 0 ?do i 251 mod mask xor >U8 buf i + c! loop ;

\ Counts a round whose destination is not byte for byte its own source.
: T7-CHECK ( str ^u8 ^u8 ^n -- )
   {: dst:str src:^ got:^ bad:^ :}
   dst got T7-LEN FS:READ-ALL {: u :}
   got u >str src T7-LEN >str STR:= 0= if 1 bad atomic-add drop then ;

: T7-A-ROUND ( -- )
   CAS$ CAD$ FS:COPY-FILE-STREAM
   CAD$ T7-A-SRC T7-A-GOT T7-A-BAD T7-CHECK ;

: T7-B-ROUND ( -- )
   CBS$ CBD$ FS:COPY-FILE-STREAM
   CBD$ T7-B-SRC T7-B-GOT T7-B-BAD T7-CHECK ;

\ Neither worker begins its rounds until both have started, so the copies
\ overlap.
: T7-GO ( ^n -- ) {: peer:^ :}
   1 T7-READY atomic-add drop  T7-READY 2 peer TEST-WAIT:FOR-CELL ;

: T7-A ( -- ) WORKER-B T7-GO ROUNDS 0 ?do T7-A-ROUND loop 0 TASK:RETURN ;
: T7-B ( -- ) WORKER-A T7-GO ROUNDS 0 ?do T7-B-ROUND loop 0 TASK:RETURN ;

: T7-RUN ( -- )
   T7-A-SRC 0 T7-FILL  T7-B-SRC 255 T7-FILL
   CAS$ T7-A-SRC T7-LEN >str FS:WRITE-ALL
   CBS$ T7-B-SRC T7-LEN >str FS:WRITE-ALL
   0 T7-A-BAD !  0 T7-B-BAD !  0 T7-READY !
   ['] T7-A WORKER-A TASK:ACTIVATE
   ['] T7-B WORKER-B TASK:ACTIVATE
   JOIN-BOTH 0= if exit then
   s" two tasks copying files at once each copied only its own bytes" T-LABEL
   T7-A-BAD @ 0 T=
   T7-B-BAD @ 0 T=
   CAS$ FS:REMOVE-FILE  CAD$ FS:REMOVE-FILE
   CBS$ FS:REMOVE-FILE  CBD$ FS:REMOVE-FILE ;

public

: RUN ( -- )
   PATHS!
   T1-RUN
   T2-RUN
   T3-RUN
   STAGE-RUN
   T4-RUN
   T5-RUN
   T6-RUN
   T7-RUN ;

;package

\ A directory and then GROWS files inside it are registered, enough to grow the
\ registry several times over; one middle file is forgotten once removed.
\ FS:CLEANUP-RUN must take every file before the directory, a plain rmdir: a
\ slot the growth or the forget's shift lost leaves its file.
package FMT-GROW
private

100 constant GROWS
50 constant GONE

PATH-CAP SPAN-BUFFER: NAME-BUF
PATH-CAP SPAN-BUFFER: DIR-BUF
variable DIR-U

: DIR$ ( -- str ) DIR-BUF DIR-U @ SPAN:TAKE SPAN:$ ;

\ File i's path, valid until the next call.
: NAME$ ( n -- str ) {: i :}
   SB-RESET
   DIR$ SB-APPEND
   s" /f-" SB-APPEND
   i FMT:SB-U
   SB$ {: s:str :}
   s NAME-BUF SPAN:COPY
   NAME-BUF s STR:LEN SPAN:TAKE SPAN:$ ;

public

: REGISTER ( -- )
   SB-RESET
   FMT-ROOT$ SB-APPEND
   s" /grow" SB-APPEND
   SB$ {: s:str :}
   s DIR-BUF SPAN:COPY
   s STR:LEN DIR-U !
   DIR$ FS:MAKE-DIR
   DIR$ FS:CLEANUP-DIR+
   GROWS 0 ?do
      i NAME$ s" grow" FS:WRITE-ALL
      i NAME$ FS:CLEANUP+
   loop
   GONE NAME$ FS:REMOVE-FILE
   GONE NAME$ FS:CLEANUP-FORGET ;

\ After FS:CLEANUP-RUN.
: GONE? ( -- )
   s" FS:CLEANUP-RUN removed every registered file before their directory" T-LABEL
   DIR$ FS:EXISTS? TFALSE ;

;package

\ A file and then a directory holding a file nothing registered: the run's
\ rmdir of the directory, its newest slot, fails, and the file must still go.
package FMT-STUCK
private

create P-FILE PATH-CAP allot  variable P-FILE-U
create P-DIR PATH-CAP allot  variable P-DIR-U
create P-HELD PATH-CAP allot  variable P-HELD-U

: FILE$ ( -- str ) P-FILE P-FILE-U @ >str ;
: DIR$ ( -- str ) P-DIR P-DIR-U @ >str ;
: HELD$ ( -- str ) P-HELD P-HELD-U @ >str ;

: PATHS! ( -- )
   FMT-ROOT$ s" stuck-file" P-FILE FS:JOIN-PATH P-FILE-U !
   FMT-ROOT$ s" stuck" P-DIR FS:JOIN-PATH P-DIR-U !
   DIR$ s" held" P-HELD FS:JOIN-PATH P-HELD-U ! ;

public

: RUN ( -- )
   PATHS!
   DIR$ FS:MAKE-DIRS
   FILE$ s" stuck" FS:WRITE-ALL
   HELD$ s" stuck" FS:WRITE-ALL
   FILE$ FS:CLEANUP+
   DIR$ FS:CLEANUP-DIR+
   [: FS:CLEANUP-RUN ;] catch FS:ERRNO {: code:n cause:n :}
   s" a run whose directory holds an unregistered file is E-FS-IO, ENOTEMPTY" T-LABEL
   code E-FS-IO T=
   cause FS:ENOTEMPTY T=
   s" ... and still removes the file registered before the directory" T-LABEL
   FILE$ FS:EXISTS? TFALSE
   s" ... and leaves nothing registered for a second run" T-LABEL
   [: FS:CLEANUP-RUN ;] catch 0 T=
   FMT-ROOT$ FS:REMOVE-TREE ;

;package

\ The worker registers once the run removes the marker, its newest slot. Without
\ FS:CLEANUP-RUN's hold, a run over FILES entries reads freed entries: SIGSEGV.
package FMT-RACE
private

1000 constant FILES
16384 constant REGS

create P-MARK PATH-CAP allot  variable P-MARK-U
create P-NONE PATH-CAP allot  variable P-NONE-U
create P-NAME PATH-CAP allot
$10000 TASK:TASK WORKER

variable DONE

: MARK$ ( -- str ) P-MARK P-MARK-U @ >str ;
: NONE$ ( -- str ) P-NONE P-NONE-U @ >str ;

\ File i's path, valid until the next call.
: NAME$ ( n -- str ) {: i :}
   SB-RESET
   s" f-" SB-APPEND
   i FMT:SB-U
   FMT-ROOT$ SB$ P-NAME FS:JOIN-PATH {: u :}
   P-NAME u >str ;

: PATHS! ( -- )
   FMT-ROOT$ s" mark" P-MARK FS:JOIN-PATH P-MARK-U !
   FMT-ROOT$ s" none" P-NONE FS:JOIN-PATH P-NONE-U ! ;

\ DONE ends the wait when the run returns without taking the marker.
: WORK ( -- )
   begin MARK$ FS:EXISTS? DONE atomic@ 0= and while repeat
   REGS 0 ?do NONE$ FS:CLEANUP+ loop
   0 TASK:RETURN ;

: JOIN-CODE ( -- n )
   WORKER TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH ;

public

: RUN ( -- )
   PATHS!
   FMT-ROOT$ FS:MAKE-DIRS
   FMT-ROOT$ FS:CLEANUP-TREE+
   FILES 0 ?do i NAME$ s" race" FS:WRITE-ALL loop
   MARK$ s" race" FS:WRITE-ALL
   MARK$ FS:CLEANUP+
   0 DONE atomic!
   ['] WORK WORKER TASK:ACTIVATE
   [: FS:CLEANUP-RUN ;] catch {: code :}
   1 DONE atomic!
   JOIN-CODE {: worker :}
   s" the run removed its tree while another task grew the registry" T-LABEL
   code 0 T=
   worker 0 T=
   FMT-ROOT$ FS:EXISTS? TFALSE
   s" the worker's registrations wait for a later run" T-LABEL
   FMT-ROOT$ FS:MAKE-DIRS
   NONE$ s" race" FS:WRITE-ALL
   FS:CLEANUP-RUN
   NONE$ FS:EXISTS? TFALSE
   FMT-ROOT$ FS:REMOVE-TREE ;

;package

\ The root's tree slot is forgotten just before the registry runs, so the
\ registry removes every fixture one by one and the root must then be empty: an
\ rmdir that fails is a fixture nothing registered. A throw before that still
\ leaves the root to the exit cleanup. The root goes as a tree afterwards
\ either way.
: FMT-TEST-CLEANUP ( -- )
   FMT-WRITE-TREE
   FMT-TREE FS:CLEANUP-TREE+
   FMT-RENAME-DST FS:CLEANUP+
   FMT-CHMOD-PATH FS:CLEANUP+
   FMT-COPY-SRC FS:CLEANUP+
   FMT-COPY-DST FS:CLEANUP+
   FMT-STREAM-SRC FS:CLEANUP+
   FMT-STREAM-DST FS:CLEANUP+
   FMT-ATOMIC-PATH FS:CLEANUP+
   FMT-MKDIR-PATH FS:CLEANUP-DIR+
   FMT-NEST-A FS:CLEANUP-TREE+
   FMT-LINK-DIR FS:CLEANUP-TREE+
   FMT-GROW:REGISTER
   FMT-ROOT$ FS:CLEANUP-FORGET
   s" habu-fs-mkf" FS:MKTEMP {: path:str file:fd :}
   file FD>N FS:CLOSE-FD 0 T=
   path FMT-COLLIDE-BUF FMT-COLLIDE-U FMT-COPY!
   [: FS:CLEANUP-RUN ;] catch 0 T=
   s" FS:MKTEMP registers nothing for the run to remove" T-LABEL
   FMT-COLLIDE FS:FILE? dup TTRUE if FMT-COLLIDE FS:REMOVE-FILE then
   s" a staged sibling forgotten after its callback threw outlives the run" T-LABEL
   FMT-STAGED-FORGOT FS:FILE? dup TTRUE if FMT-STAGED-FORGOT FS:REMOVE-FILE then
   s" a stage whose removal failed is forgotten and outlives the run" T-LABEL
   FMT-STAGED-TMP FS:DIR? dup TTRUE if FMT-STAGED-TMP FS:REMOVE-TREE then
   FMT-GROW:GONE?
   FMT-COPY-DST FS:EXISTS? TFALSE
   FMT-ATOMIC-PATH FS:EXISTS? TFALSE
   FMT-MKDIR-PATH FS:EXISTS? TFALSE
   FMT-NEST-A FS:EXISTS? TFALSE
   FMT-LINK-DIR FS:EXISTS? TFALSE
   FMT-TREE FS:EXISTS? TFALSE
   [: FMT-ROOT$ FS:REMOVE-DIR ;] catch 0 T=
   FMT-ROOT$ FS:CLEANUP-TREE+
   FS:CLEANUP-RUN ;

: FS-MUTATE-TEST-MAIN ( -- )
   T-RESET
   FMT-PREPARE
   FMT-REMOVE-PATH FS:FILE? TTRUE
   FMT-REMOVE-PATH FS:REMOVE-FILE
   FMT-REMOVE-PATH FS:EXISTS? TFALSE
   FMT-RENAME-SRC FS:FILE? TTRUE
   FMT-RENAME-DST FS:EXISTS? TFALSE
   FMT-RENAME-SRC FMT-RENAME-DST FS:RENAME-FILE
   FMT-RENAME-SRC FS:EXISTS? TFALSE
   FMT-RENAME-DST FS:FILE? TTRUE
   FMT-CHMOD-PATH FS:CHMOD-X
   FMT-CHMOD-PATH FS:STAT-MODE FMT-MODE-EXEC and FMT-MODE-EXEC = TTRUE
   FMT-CHMOD-PATH FS:MODE-PRIVATE-DIR FS:CHMOD-MODE
   FMT-CHMOD-PATH FS:STAT-MODE FMT-MODE-PERM and FS:MODE-PRIVATE-DIR T=
   FS-TEST:HARD-LINK
   FS-TEST:CREATE-NEW
   FS-TEST:OPEN-RDWR-NOFOLLOW
   FMT-TEST-COPY
   FMT-TEST-COPY-DIR
   FMT-TEST-NUL-SECOND-PATH
   FMT-TEST-STREAM-REJECTED-DST
   FMT-TEST-STREAM-COPY
   FMT-TEST-ATOMIC-WRITE
   FMT-TEST-ATOMIC-ALIASES
   FMT-TEST-ATOMIC-LINK-MODE
   FMT-TEST-ATOMIC-DANGLING-LINK
   FMT-TEST-ATOMIC-RELATIVE
   FMT-TEST-ATOMIC-UNRESOLVED
   FMT-TEST-ATOMIC-PARENT-LINK
   FMT-TEST-STAGED-CONTEXT
   FMT-TEST-STAGED-MODE
   FMT-TEST-STAGE-DIR
   FMT-TEST-RECLAIM
   FMT-TEST-RECLAIM-FAILED
   FMT-TEST-RECLAIM-KILLED
   FMT-TEST-ATOMIC-FAILURE
   FS-TEST:ATOMIC-SEARCH-DIR
   FS-TEST:ATOMIC-PRIVATE
   FS-TEST:ATOMIC-CREATE
   FS-TEST:PUBLISH-IN-DIR
   FS-TEST:CREATE-MANY
   FS-TEST:CREATE-MANY-THROW
   FS-TEST:CREATE-MANY-KEYED
   FS-TEST:CREATE-MANY-SHORT
   FS-TEST:CREATE-MANY-SHORT-THROW
   FS-TEST:CREATE-MANY-NO-DESCRIPTOR
   FMT-TEST-STAGED-EXTRA
   FMT-TEST-STAGED-PRIMARY
   FMT-TEST-STAGED-KEPT
   FMT-TEST-DIRS
   FMT-TEST-DIRS-DENIED
   FMT-TEST-DIRS-FILE
   FMT-TEST-TEMP-DENIED
   FS-TEST:DIRS-NAME-TOO-LONG
   250 FS-TEST:ATOMIC-NAMED
   255 FS-TEST:ATOMIC-NAMED
   FS-TEST:ATOMIC-NAME-TOO-LONG
   FS-TEST:ATOMIC-PATH-CAP
   FS-TEST:ATOMIC-SIBLING-NAME
   FS-TEST:RESERVE-PRIVATE
   FMT-TEST-TEMPS
   FMT-TEST-TEMP-SLASH
   FMT-TEST-MKTEMP
   FMT-TMPDIR:RUN
   FMT-CWD:RUN
   FS-TEST:PATH-ANSWERS
   FS-TEST:ANSWER-SLOTS
   FMT-TEST-SYMLINK
   FMT-TEST-BROKEN-SYMLINK
   FMT-TEST-READ-LINK
   FMT-TEST-NAMED-FAILURES
   FMT-TEST-SYNC-DIR
   FMT-TEST-SYNC-UNLISTED
   s" renaming a missing file is E-FS-IO" T-LABEL
   [: FMT-RENAME-MISSING ;] E-FS-IO TTHROWSQ
   s" cannot rename " FMT-RENAME-SRC FMT-RENAME-DST
   s" No such file or directory" FMT-TO-TEXT
   s" making a missing file executable is E-FS-STAT" T-LABEL
   [: FMT-CHMOD-MISSING ;] E-FS-STAT TTHROWSQ
   s" setting a missing file's mode is E-FS-IO" T-LABEL
   [: FMT-CHMOD-MODE-MISSING ;] E-FS-IO TTHROWSQ
   s" cannot change the mode of " s" no-such-habu-fs-chmod-mode-file"
   s" : No such file or directory" FMT-IO-TEXT
   s" making a directory that exists is E-FS-IO" T-LABEL
   [: FMT-MKDIR-EXISTS ;] E-FS-IO TTHROWSQ
   s" cannot make the directory " FMT-MKDIR-PATH s" : File exists" FMT-IO-TEXT
   FMT-LONG!
   s" a cleanup path past PATH-CAP is E-FS-PATH" T-LABEL
   [: FMT-CLEANUP-PATH-TOO-LONG ;] E-FS-PATH TTHROWSQ
   s" an atomic target join past PATH-CAP is E-FS-CAPACITY" T-LABEL
   [: FS-TEST:ATOMIC-TARGET-NO-ROOM ;] E-FS-CAPACITY TTHROWSQ
   s" a suffixed path past its span is E-FS-CAPACITY" T-LABEL
   [: FMT-SUFFIX-NO-ROOM ;] E-FS-CAPACITY TTHROWSQ
   E-FS-CAPACITY s" the suffixed path is 4 bytes, past the 3-byte cap"
   FMT-STATED
   s" a negative count of files is E-FS-CAPACITY" T-LABEL
   [: FMT-NEGATIVE-COUNT ;] E-FS-CAPACITY TTHROWSQ
   E-FS-CAPACITY s" the count -1 is negative" FMT-STATED
   s" a temp base with no room for the name is E-FS-CAPACITY" T-LABEL
   [: FMT-TEMP-BASE-NO-ROOM ;] E-FS-CAPACITY TTHROWSQ
   s" ... and leaves no cause in FS:ERRNO" T-LABEL
   FS:ERRNO 0 T=
   s" removing a tree at an empty path is E-FS-PATH" T-LABEL
   [: FMT-REMOVE-TREE-EMPTY ;] E-FS-PATH TTHROWSQ
   T-LABEL-CLEAR
   FMT-TEST-REMOVE-TREE
   FMT-SPECIAL:RUN
   FMT-TEST-REMOVE-TREE-SYMLINK-DIR
   FMT-TEST-REMOVE-TREE-SLASHED-LINK
   FMT-TEST-REMOVE-TREE-DANGLING
   FMT-TEST-REMOVE-TREE-NOTDIR
   FMT-TEST-RMDIR-ERRNO
   FMT-TEST-REMOVE-TREE-DEPTH-FDS
   FMT-TEST-REMOVE-TREE-PAST-PATH-CAP
   FMT-TASKS:RUN
   FMT-TEST-CLEANUP
   FMT-RACE:RUN
   FMT-STUCK:RUN
   T-REPORT
   s" fs-mutate-test: ok" type cr ;

FS-MUTATE-TEST-MAIN
