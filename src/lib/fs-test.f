\ fs-test.f - focused tests for checked stdlib filesystem helpers.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f
\   src/lib/fs.f src/lib/fs-mutate.f src/lib/fs-test.f
\ bin/hb is this tree's engine (docs/bootstrap.md): an engine carries fs.f and
\ fs-mutate.f, so --load under another engine keeps that engine's FS.
\ The FIFO tests, package FS-TEST-FIFO with its check of `/`'s owner against
\ geteuid, run on POSIX only: they require mkfifo and cat on PATH, fcntl and
\ a uid, which Windows has not.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-anchored.f
require src/lib/reason.f
require src/lib/memory.f                \ MEM-MAX-N for the join overflow tests
require src/lib/heap.f
require src/lib/vector.f
require src/lib/task.f                  \ two tasks through FS:READ-ALL / FS:FILE-SIZE at once
require src/lib/test/wait.f
require src/lib/adt/result.f            \ the join's answer is MATCHed here
require src/lib/fmt.f                   \ FMT:.INT - report numbers inline
require src/lib/process.f               \ the FIFO tests' reader child and its pipe
require src/lib/process-argv.f
require src/lib/process-env.f           \ RESOLVE-EXECUTABLE finds mkfifo and cat
require src/lib/fd.f                    \ FD:TRY-FIFO-WRITER, WRITE-FULL, READ-EXACT
require src/lib/os-file.f               \ OS-FILE:ACCESS - the OS's path cap
HB-TARGET-LINUX? [if] require src/lib/fs-statx.f [then]
require src/lib/ffi-abi.f               \ geteuid, to tell whether the test runs as root
require src/core/exit-status.f

$4000 constant FS-TEST-S-IFDIR             \ S_IFDIR on both targets
2 constant FS-TEST-ENOENT                   \ ENOENT on both targets
$78 constant FS-TEST-FILL-C
3 constant FS-TEST-WRITE-LEN
4 constant FS-TEST-EXACT-CAP
8 constant FS-TEST-READ-CAP
40 constant FS-TEST-DEEP-LIMIT
292 constant FS-TEST-MODE-READONLY
420 constant FS-TEST-MODE-UNSEARCHABLE   \ 0644: read, no search
493 constant FS-TEST-MODE-DIR            \ 0755
$40 constant FS-TEST-PAR-CAP
150 constant FS-TEST-PAR-ITERS
$61 constant FS-TEST-PAR-A-C
$62 constant FS-TEST-PAR-B-C
16 constant FS-TEST-PAR-A-N
32 constant FS-TEST-PAR-B-N

variable FS-TEST-CASE
variable FS-TEST-FAIL
variable FS-TEST-WALK-COUNT
variable FS-TEST-DOTTED-COUNT
variable FS-TEST-DEEP-IDX
variable FS-TEST-LEAF-N
variable FS-TEST-LEAF-U
variable FS-TEST-NEST-N
variable FS-TEST-AFTER-IDX
variable FS-TEST-BETA-IDX
variable FS-TEST-FILE-COUNT
variable FS-TEST-GONE-N
variable FS-TEST-FD
variable FS-TEST-BASE-U
variable FS-TEST-PAR-A-U
variable FS-TEST-PAR-B-U
variable FS-TEST-PAR-BAD
variable FS-TEST-PAR-READY
variable FS-TEST-WA-U
variable FS-TEST-WB-U
variable FS-TEST-WB-SUB-U
variable FS-TEST-ROOT-U
variable FS-TEST-ALPHA-U
variable FS-TEST-CHILD-U
variable FS-TEST-ROOT-GIT-U
variable FS-TEST-DEEP-U
variable FS-TEST-DEEP-CUR-U
variable FS-TEST-IO-U
variable FS-TEST-BIG-U
variable FS-TEST-EMPTY-U
variable FS-TEST-RANGE-U
variable FS-TEST-LINKS-U
variable FS-TEST-CAP-U
variable FS-TEST-CAP-ROOT-U
variable FS-TEST-CAP-SEEN

create FS-TEST-OUT PATH-CAP allot
create FS-TEST-PAR-A-BUF PATH-CAP allot
create FS-TEST-PAR-B-BUF PATH-CAP allot
create FS-TEST-PAR-SEED FS-TEST-PAR-CAP allot
create FS-TEST-PAR-A-DATA FS-TEST-PAR-CAP allot
create FS-TEST-PAR-B-DATA FS-TEST-PAR-CAP allot
create FS-TEST-BASE-BUF PATH-CAP allot
create FS-TEST-WA-BUF PATH-CAP allot
create FS-TEST-WB-BUF PATH-CAP allot
create FS-TEST-WB-SUB-BUF PATH-CAP allot
create FS-TEST-ROOT-BUF PATH-CAP allot
create FS-TEST-ALPHA-BUF PATH-CAP allot
create FS-TEST-CHILD-BUF PATH-CAP allot
create FS-TEST-ROOT-GIT-BUF PATH-CAP allot
create FS-TEST-DEEP-BUF PATH-CAP allot
create FS-TEST-DEEP-CUR-BUF PATH-CAP allot
create FS-TEST-IO-BUF PATH-CAP allot
create FS-TEST-BIG-BUF PATH-CAP allot
create FS-TEST-EMPTY-BUF PATH-CAP allot
create FS-TEST-RANGE-BUF PATH-CAP allot
create FS-TEST-LINKS-BUF PATH-CAP allot
create FS-TEST-LONG PATH-CAP 1 + allot
create FS-TEST-CAP-PATH PATH-CAP 1 + allot
create FS-TEST-OS-PATH PATH-CAP 2 + allot
create FS-TEST-READ-BUF FS-TEST-READ-CAP allot

: FS-TEST-ASSERT ( bool -- ) {: ok :}
   FS-TEST-CASE @ 1 + FS-TEST-CASE !
   ok 0= if
      [char] F emit FS-TEST-CASE @ .
      FS-TEST-FAIL @ 1 + FS-TEST-FAIL !
   then ;

: FS-TEST= ( n n -- ) {: got want :}
   got want = FS-TEST-ASSERT ;

: FS-TEST-TRUE ( bool -- )
   FS-TEST-ASSERT ;

: FS-TEST-FALSE ( bool -- )
   0= FS-TEST-ASSERT ;

: FS-TEST$= ( str str -- )
   STR:= FS-TEST-ASSERT ;

\ The E-FS-STAT just caught states the path, the kinds wanted and the kind
\ found there.
: FS-TEST-IRREGULAR ( str str str -- ) {: path:str want:str kind:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   s" expected " text VEC:APPEND  want text VEC:APPEND
   s"  at `" text VEC:APPEND  path text VEC:APPEND
   s" `, found " text VEC:APPEND  kind text VEC:APPEND
   s" ; pass the path of " text VEC:APPEND  want text VEC:APPEND
   E-FS-STAT REASON:TEXT$ text VEC:BYTES FS-TEST$=
   REASON:RELEASE
   text VEC:DELETE ;

\ The E-FS-STAT just caught states the path and why its status is unread.
: FS-TEST-STAT-TEXT ( str str -- ) {: path:str why:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   s" cannot read the status of `" text VEC:APPEND  path text VEC:APPEND
   s" `: " text VEC:APPEND  why text VEC:APPEND
   E-FS-STAT REASON:TEXT$ text VEC:BYTES FS-TEST$=
   REASON:RELEASE
   text VEC:DELETE ;

\ The E-FS-PATH just caught states a path one byte past PATH-CAP.
: FS-TEST-PATH-CAP-TEXT ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   s" the path is " text VEC:APPEND
   PATH-CAP 1 + FMT:INT$ text VEC:APPEND
   s"  bytes, past the " text VEC:APPEND
   PATH-CAP FMT:INT$ text VEC:APPEND
   s" -byte cap" text VEC:APPEND
   E-FS-PATH REASON:TEXT$ text VEC:BYTES FS-TEST$=
   REASON:RELEASE
   text VEC:DELETE ;

\ Fills dst[0,u) with c; FS-TEST-PARALLEL compares the bytes, so a wrong fill
\ fails there.
: FS-TEST-FILL ( ^u8 n u8 -- ) {: dst:^ u c :}
   0 begin dup u < while
      c over dst + c!
      1+
   repeat drop ;

: FS-TEST-JOIN$ ( str str -- str ) {: ps:str ns:str :}
   ps ns FS-TEST-OUT FS:JOIN-PATH
   FS-TEST-OUT swap >str ;

: FS-TEST-COPY! ( str ^u8 ^n -- ) {: s:str dst:^ lenp:^ :}
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN lenp ! ;

: FS-TEST-PATH! ( str str ^u8 ^n -- ) {: ps:str ns:str dst:^ lenp:^ :}
   ps ns dst FS:JOIN-PATH lenp ! ;

: FS-TEST-BASE ( -- str )
   FS-TEST-BASE-BUF FS-TEST-BASE-U @ >str ;

: FS-TEST-ROOT ( -- str )
   FS-TEST-ROOT-BUF FS-TEST-ROOT-U @ >str ;

\ The two trees the two-context tests walk: separate roots, so a path from one
\ walk can never pass the other's prefix check.
: FS-TEST-WA ( -- str )
   FS-TEST-WA-BUF FS-TEST-WA-U @ >str ;

: FS-TEST-WB ( -- str )
   FS-TEST-WB-BUF FS-TEST-WB-U @ >str ;

: FS-TEST-WB-SUB ( -- str )
   FS-TEST-WB-SUB-BUF FS-TEST-WB-SUB-U @ >str ;

: FS-TEST-ALPHA ( -- str )
   FS-TEST-ALPHA-BUF FS-TEST-ALPHA-U @ >str ;

: FS-TEST-CHILD ( -- str )
   FS-TEST-CHILD-BUF FS-TEST-CHILD-U @ >str ;

: FS-TEST-ROOT-GIT ( -- str )
   FS-TEST-ROOT-GIT-BUF FS-TEST-ROOT-GIT-U @ >str ;

: FS-TEST-DEEP ( -- str )
   FS-TEST-DEEP-BUF FS-TEST-DEEP-U @ >str ;

: FS-TEST-DEEP-CUR ( -- str )
   FS-TEST-DEEP-CUR-BUF FS-TEST-DEEP-CUR-U @ >str ;

: FS-TEST-IO-PATH ( -- str )
   FS-TEST-IO-BUF FS-TEST-IO-U @ >str ;

: FS-TEST-BIG-PATH ( -- str )
   FS-TEST-BIG-BUF FS-TEST-BIG-U @ >str ;

: FS-TEST-EMPTY-PATH ( -- str )
   FS-TEST-EMPTY-BUF FS-TEST-EMPTY-U @ >str ;

: FS-TEST-RANGE-PATH ( -- str )
   FS-TEST-RANGE-BUF FS-TEST-RANGE-U @ >str ;

: FS-TEST-LINKS-PATH ( -- str )
   FS-TEST-LINKS-BUF FS-TEST-LINKS-U @ >str ;

: FS-TEST-BASE! ( -- )
   s" habu-fs" FS:MKTEMP-DIR {: s:str :}
   s FS-TEST-BASE-BUF FS-TEST-BASE-U FS-TEST-COPY! ;

: FS-TEST-PATHS! ( -- )
   FS-TEST-BASE s" root" FS-TEST-ROOT-BUF FS-TEST-ROOT-U FS-TEST-PATH!
   FS-TEST-ROOT s" alpha" FS-TEST-ALPHA-BUF FS-TEST-ALPHA-U FS-TEST-PATH!
   FS-TEST-ALPHA s" aa-child" FS-TEST-CHILD-BUF FS-TEST-CHILD-U FS-TEST-PATH!
   FS-TEST-ROOT s" .git" FS-TEST-ROOT-GIT-BUF FS-TEST-ROOT-GIT-U FS-TEST-PATH!
   FS-TEST-BASE s" walk-a" FS-TEST-WA-BUF FS-TEST-WA-U FS-TEST-PATH!
   FS-TEST-BASE s" walk-b" FS-TEST-WB-BUF FS-TEST-WB-U FS-TEST-PATH!
   FS-TEST-WB s" sub" FS-TEST-WB-SUB-BUF FS-TEST-WB-SUB-U FS-TEST-PATH!
   FS-TEST-BASE s" deep" FS-TEST-DEEP-BUF FS-TEST-DEEP-U FS-TEST-PATH!
   FS-TEST-BASE s" io.txt" FS-TEST-IO-BUF FS-TEST-IO-U FS-TEST-PATH!
   FS-TEST-BASE s" big.txt" FS-TEST-BIG-BUF FS-TEST-BIG-U FS-TEST-PATH!
   FS-TEST-BASE s" empty.txt" FS-TEST-EMPTY-BUF FS-TEST-EMPTY-U FS-TEST-PATH!
   FS-TEST-BASE s" range.txt" FS-TEST-RANGE-BUF FS-TEST-RANGE-U FS-TEST-PATH!
   FS-TEST-BASE s" links.txt" FS-TEST-LINKS-BUF FS-TEST-LINKS-U FS-TEST-PATH! ;

: FS-TEST-MAKE-REGISTERED-DIR ( str -- )
   dup FS:MAKE-DIR FS:CLEANUP-DIR+ ;

: FS-TEST-WRITE-PLAIN ( str str str -- n ) {: ps:str ns:str data:str :}
   ps ns FS-TEST-OUT FS:JOIN-PATH {: pathu :}
   FS-TEST-OUT pathu >str data FS:WRITE-ALL
   pathu ;

\ Each child file is registered for removal at exit.
: FS-TEST-WRITE-CHILD ( str str str -- )
   FS-TEST-WRITE-PLAIN FS-TEST-OUT swap >str FS:CLEANUP+ ;

: FS-TEST-MAKE-WALK-DIRS ( -- )
   FS-TEST-ROOT FS-TEST-MAKE-REGISTERED-DIR
   FS-TEST-ALPHA FS-TEST-MAKE-REGISTERED-DIR
   FS-TEST-CHILD FS-TEST-MAKE-REGISTERED-DIR
   FS-TEST-ROOT-GIT FS-TEST-MAKE-REGISTERED-DIR ;

: FS-TEST-MAKE-WALK-TREES ( -- )
   FS-TEST-WA FS:MAKE-DIR  FS-TEST-WA FS:CLEANUP-TREE+
   FS-TEST-WB FS:MAKE-DIR  FS-TEST-WB FS:CLEANUP-TREE+
   FS-TEST-WB-SUB FS:MAKE-DIR ;

: FS-TEST-WRITE-WALK-FILES ( -- )
   FS-TEST-CHILD s" deep.txt" s" " FS-TEST-WRITE-CHILD
   FS-TEST-ALPHA s" zz-after.txt" s" " FS-TEST-WRITE-CHILD
   FS-TEST-ROOT s" beta.txt" s" " FS-TEST-WRITE-CHILD
   FS-TEST-ROOT-GIT s" dotted.txt" s" " FS-TEST-WRITE-CHILD
   FS-TEST-ALPHA s" dangling" FS-TEST-OUT FS:JOIN-PATH {: linku :}
   s" no-target" FS-TEST-OUT linku >str FS:MAKE-SYMLINK
   FS-TEST-OUT linku >str FS:CLEANUP+
   FS-TEST-ALPHA s" loop" FS-TEST-OUT FS:JOIN-PATH {: loopu :}
   s" loop" FS-TEST-OUT loopu >str FS:MAKE-SYMLINK
   FS-TEST-OUT loopu >str FS:CLEANUP+ ;

: FS-TEST-WRITE-WALK-TREE-FILES ( -- )
   FS-TEST-WA s" a1.txt" s" " FS-TEST-WRITE-PLAIN drop
   FS-TEST-WA s" a2.txt" s" " FS-TEST-WRITE-PLAIN drop
   FS-TEST-WB s" b1.txt" s" " FS-TEST-WRITE-PLAIN drop
   FS-TEST-WB s" b2.txt" s" " FS-TEST-WRITE-PLAIN drop
   FS-TEST-WB-SUB s" b3.txt" s" " FS-TEST-WRITE-PLAIN drop ;

: FS-TEST-DEEP-COMP ( n -- str )
   SB-RESET
   s" d" SB-APPEND
   FMT:SB-U
   SB$ ;

: FS-TEST-DEEP-STEP ( n -- ) {: idx :}
   idx FS-TEST-DEEP-COMP {: c:str :}
   FS-TEST-DEEP-CUR c FS-TEST-OUT FS:JOIN-PATH {: u :}
   FS-TEST-OUT u >str FS-TEST-DEEP-CUR-BUF FS-TEST-DEEP-CUR-U FS-TEST-COPY!
   FS-TEST-DEEP-CUR FS-TEST-MAKE-REGISTERED-DIR ;

: FS-TEST-MAKE-DEEP ( -- )
   FS-TEST-DEEP FS-TEST-MAKE-REGISTERED-DIR
   FS-TEST-DEEP FS-TEST-DEEP-CUR-BUF FS-TEST-DEEP-CUR-U FS-TEST-COPY!
   0 begin dup FS-TEST-DEEP-LIMIT < while
      dup FS-TEST-DEEP-STEP
      1+
   repeat drop
   FS-TEST-DEEP-CUR s" leaf.txt" s" " FS-TEST-WRITE-CHILD ;

: FS-TEST-PREPARE-FIXTURE ( -- )
   FS:CLEANUP-RESET
   FS-TEST-BASE!
   FS-TEST-PATHS!
   FS-TEST-BASE FS:CLEANUP-DIR+
   FS-TEST-MAKE-WALK-DIRS
   FS-TEST-WRITE-WALK-FILES
   FS-TEST-MAKE-WALK-TREES
   FS-TEST-WRITE-WALK-TREE-FILES
   FS-TEST-BIG-PATH s" abcd" FS:WRITE-ALL
   FS-TEST-BIG-PATH FS:CLEANUP+
   FS-TEST-EMPTY-PATH s" " FS:WRITE-ALL
   FS-TEST-EMPTY-PATH FS:CLEANUP+
   FS-TEST-IO-PATH FS:CLEANUP+
   FS-TEST-RANGE-PATH FS:CLEANUP+
   FS-TEST-LINKS-PATH FS:CLEANUP+
   FS-TEST-MAKE-DEEP ;

: FS-TEST-PATH-TOO-LONG ( -- )
   FS-TEST-LONG PATH-CAP 1 + >str FS:>PATHZ drop ;

: FS-TEST-JOIN-TOO-LONG ( -- )
   FS-TEST-LONG PATH-CAP >str s" z" FS-TEST-OUT FS:JOIN-PATH drop ;

: FS-TEST-JOIN-NEG-PARENT ( -- )
   s" root" STR:DATA -1 >str s" child" FS-TEST-OUT FS:JOIN-PATH drop ;

: FS-TEST-JOIN-NEG-NAME ( -- )
   s" root" s" child" STR:DATA -1 >str FS-TEST-OUT FS:JOIN-PATH drop ;

\ A long name joined to a short parent, `extra` bytes past an exact fill.
: FS-TEST-JOIN-NAME-FILL ( n -- n ) {: extra :}
   s" root" {: p:str :}
   p FS-TEST-LONG PATH-CAP p STR:LEN - 1 - extra + >str FS-TEST-OUT FS:JOIN-PATH ;

\ A negative length is malformed whatever the other length is. Each pair sums
\ to exactly PATH-CAP, so only the sign can reject it.
: FS-TEST-JOIN-NEG-PARENT-LONG-NAME ( -- )
   s" root" STR:DATA -2 >str FS-TEST-LONG PATH-CAP 1 + >str FS-TEST-OUT FS:JOIN-PATH drop ;

: FS-TEST-JOIN-LONG-PARENT-NEG-NAME ( -- )
   FS-TEST-LONG PATH-CAP 1 + >str s" child" STR:DATA -2 >str FS-TEST-OUT FS:JOIN-PATH drop ;

\ A length near the maximum cell must meet the join's own capacity rule, not
\ wrap the summed length back under PATH-CAP.
: FS-TEST-JOIN-HUGE-NAME ( -- )
   s" root" FS-TEST-LONG MEM-MAX-N >str FS-TEST-OUT FS:JOIN-PATH drop ;

: FS-TEST-JOIN-HUGE-PARENT ( -- )
   FS-TEST-LONG MEM-MAX-N >str s" z" FS-TEST-OUT FS:JOIN-PATH drop ;

: FS-TEST-JOIN-LONG-PARENT ( -- )
   FS-TEST-LONG PATH-CAP 1 + >str s" z" FS-TEST-OUT FS:JOIN-PATH drop ;

\ "ab/cd" is five bytes, one past the span.
: FS-TEST-JOIN-INTO-SHORT ( -- )
   s" ab" s" cd" FS-TEST-OUT 4 SPAN:MAKE FS:JOIN-PATH-INTO drop ;

: FS-TEST-MISSING-STAT ( -- )
   s" no-such-habu-fs-path-for-stdlib-test" FS:STAT-MODE drop ;

: FS-TEST-MISSING-FILE-SIZE ( -- )
   s" no-such-habu-fs-path-for-stdlib-test" FS:FILE-SIZE drop ;

: FS-TEST-DIR-FILE-SIZE ( -- )
   FS-TEST-ROOT FS:FILE-SIZE drop ;

: FS-TEST-DIR-FILE-META ( -- )
   FS-TEST-ROOT FS:FILE-META 2drop 2drop drop ;

: FS-TEST-SKIP ( str -- ) drop ;

: FS-TEST-MISSING-WALK ( -- )
   s" no-such-habu-fs-path-for-stdlib-test" [: FS-TEST-SKIP ;] FS:WALK-FILES ;

: FS-TEST-UNDER$ ( str -- str )
   {: ns:str :}
   FS-TEST-BASE ns FS-TEST-JOIN$ ;

variable FS-TEST-LOCKED-SEEN

: FS-TEST-LOCKED-CB ( str -- ) {: s:str :}
   FS-TEST-LOCKED-SEEN @ 1 + FS-TEST-LOCKED-SEEN !
   s s" /locked/kept.txt" STR:ENDS-WITH? FS-TEST-TRUE ;

\ kept.txt's stat in a directory that can be read but not searched is EACCES
\ on POSIX. Windows has no search bit: a mode only sets the read-only
\ attribute from its owner-write bit (os-file/windows.f HANDLE-MODE), so
\ there the walk reaches kept.txt.
: FS-TEST-UNSEARCHABLE-WALK ( -- )
   s" locked-walk" FS-TEST-UNDER$ dup FS:MAKE-DIR FS:CLEANUP-TREE+
   s" locked-walk/locked" FS-TEST-UNDER$ FS:MAKE-DIR
   s" locked-walk/locked/kept.txt" FS-TEST-UNDER$ s" k" FS:WRITE-ALL
   s" locked-walk/locked" FS-TEST-UNDER$
   FS-TEST-MODE-UNSEARCHABLE FS:CHMOD-MODE
   HB-TARGET-WINDOWS? if
      0 FS-TEST-LOCKED-SEEN !
      s" locked-walk" FS-TEST-UNDER$ [: FS-TEST-LOCKED-CB ;] FS:WALK-FILES
      FS-TEST-LOCKED-SEEN @ 1 FS-TEST=
   else
      [: s" locked-walk" FS-TEST-UNDER$ [: FS-TEST-SKIP ;] FS:WALK-FILES ;]
      E-FS-STAT TTHROWSQ
      FS:ERRNO FS:EACCES FS-TEST=
   then
   s" locked-walk/locked" FS-TEST-UNDER$ FS-TEST-MODE-DIR FS:CHMOD-MODE ;

: FS-TEST-WALK-ROOT-TOO-LONG ( -- )
   FS-TEST-LONG PATH-CAP 1 + >str [: FS-TEST-SKIP ;] FS:WALK-FILES ;

: FS-TEST-MISSING-READ ( -- )
   s" no-such-habu-fs-read-file" FS-TEST-READ-BUF FS-TEST-READ-CAP FS:READ-ALL drop ;

: FS-TEST-READ-TOO-LARGE ( -- )
   FS-TEST-BIG-PATH FS-TEST-READ-BUF FS-TEST-WRITE-LEN FS:READ-ALL drop ;

: FS-TEST-WRITE-DIR ( -- )
   FS-TEST-ROOT s" x" FS:WRITE-ALL ;

: FS-TEST-APPEND-DIR ( -- )
   FS-TEST-ROOT s" x" FS:APPEND-FILE ;

: FS-TEST-WRITE-MISSING-PARENT ( -- )
   FS-TEST-ROOT s" missing-parent/out.txt" FS-TEST-OUT FS:JOIN-PATH
   FS-TEST-OUT swap >str s" x" FS:WRITE-ALL ;

: FS-TEST-APPEND-MISSING-PARENT ( -- )
   FS-TEST-ROOT s" missing-parent/out.txt" FS-TEST-OUT FS:JOIN-PATH
   FS-TEST-OUT swap >str s" x" FS:APPEND-FILE ;

: FS-TEST-WRITE-READONLY ( -- )
   FS-TEST-IO-PATH FS-TEST-MODE-READONLY FS:CHMOD-MODE
   FS-TEST-IO-PATH s" x" FS:WRITE-ALL ;

: FS-TEST-SETUP ( -- )
   FS-TEST-LONG PATH-CAP 1 + FS-TEST-FILL-C FS-TEST-FILL
   0 FS-TEST-WALK-COUNT !
   0 FS-TEST-DOTTED-COUNT !
   0 FS-TEST-DEEP-IDX !
   0 FS-TEST-AFTER-IDX !
   0 FS-TEST-BETA-IDX !
   0 FS-TEST-FILE-COUNT ! ;

: FS-TEST-PATHS ( -- )
   s" AGENTS.md" FS:EXISTS? FS-TEST-TRUE
   s" no-such-habu-fs-path-for-stdlib-test" FS:EXISTS? FS-TEST-FALSE
   s" no-such-habu-fs-path-for-stdlib-test" FS:FILE? FS-TEST-FALSE
   s" no-such-habu-fs-path-for-stdlib-test" FS:DIR? FS-TEST-FALSE ;

\ The OS rejects a path of one byte more than PATH-CAP: ENAMETOOLONG.
\ On POSIX the OS takes a path of PATH-CAP bytes; on Windows PATH-CAP
\ bounds bytes at 3 per unit, so only the rejection holds.
: FS-TEST-OS-PATH-CAP ( -- )
   FS-TEST-OS-PATH PATH-CAP 2 + [char] / FS-TEST-FILL
   PATH-CAP 2 + 0 ?do [char] . FS-TEST-OS-PATH i + c! 2 +loop
   FS-TEST-OS-PATH PATH-CAP + c@
   0 FS-TEST-OS-PATH PATH-CAP + c!
   HB-TARGET-WINDOWS? 0= if
      FS-TEST-OS-PATH 0 OS-FILE:ACCESS 0 FS-TEST=
   then
   FS-TEST-OS-PATH PATH-CAP + c!
   0 FS-TEST-OS-PATH PATH-CAP 1 + + c!
   FS-TEST-OS-PATH 0 OS-FILE:ACCESS -1 FS-TEST=
   FS:ERRNO FS:ENAMETOOLONG FS-TEST= ;

: FS-TEST-FILE-DIR ( -- )
   s" AGENTS.md" FS:FILE? FS-TEST-TRUE
   s" AGENTS.md" FS:DIR? FS-TEST-FALSE
   s" src" FS:DIR? FS-TEST-TRUE
   s" src" FS:FILE? FS-TEST-FALSE
   s" AGENTS.md" FS:STAT-MODE FS:S-IFMT and FS:S-IFREG = FS-TEST-TRUE
   s" src" FS:STAT-MODE FS:S-IFMT and FS-TEST-S-IFDIR = FS-TEST-TRUE ;

: FS-TEST-EXECUTABLE ( -- )
   s" bin/hb" FS:EXECUTABLE? FS-TEST-TRUE
   s" AGENTS.md" FS:EXECUTABLE?
   HB-TARGET-WINDOWS? if FS-TEST-TRUE else FS-TEST-FALSE then
   s" no-such-habu-fs-path-for-stdlib-test" FS:EXECUTABLE? FS-TEST-FALSE ;

: FS-TEST-FILE-SIZE ( -- )
   FS-TEST-BIG-PATH FS:FILE-SIZE FS-TEST-EXACT-CAP FS-TEST=
   FS-TEST-EMPTY-PATH FS:FILE-SIZE 0 FS-TEST= ;

: FS-TEST-FILE-META ( -- )
   FS-TEST-BIG-PATH FS:FILE-META {: sz:n mt:n mn:n ct:n cn:n :}
   sz FS-TEST-EXACT-CAP FS-TEST=
   mt 0 > FS-TEST-TRUE
   mn 0 >= FS-TEST-TRUE
   ct 0 > FS-TEST-TRUE
   cn 0 >= FS-TEST-TRUE ;

: FS-TEST-BASENAME ( -- )
   s" file.f" FS:BASENAME s" file.f" FS-TEST$=
   s" src/core/checker.f" FS:BASENAME s" checker.f" FS-TEST$=
   s" src/" FS:BASENAME s" " FS-TEST$=
   s" /" FS:BASENAME s" " FS-TEST$=
   s" " FS:BASENAME s" " FS-TEST$= ;

: FS-TEST-JOIN ( -- )
   s" src" s" core" FS-TEST-JOIN$ s" src/core" FS-TEST$=
   s" src/" s" core" FS-TEST-JOIN$ s" src/core" FS-TEST$=
   s" /" s" tmp" FS-TEST-JOIN$ s" /tmp" FS-TEST$=
   FS-TEST-LONG PATH-CAP 2 - >str s" z" FS-TEST-OUT FS:JOIN-PATH
   PATH-CAP FS-TEST=
   0 FS-TEST-JOIN-NAME-FILL PATH-CAP FS-TEST= ;

HB-TARGET-WINDOWS? [if]
: FS-TEST-JOIN-DEVICE ( -- )
   s" \\?\C:\x" s" y" FS-TEST-JOIN$ s" \\?\C:\x\y" FS-TEST$=
   s" C:\x" s" y" FS-TEST-JOIN$ s" C:\x/y" FS-TEST$= ;
[then]
HB-TARGET-WINDOWS? 0= [if]
\ POSIX has no `\\?\` root: the bytes are a plain name.
: FS-TEST-JOIN-DEVICE ( -- )
   s" \\?\x" s" y" FS-TEST-JOIN$ s" \\?\x/y" FS-TEST$= ;
[then]

: FS-TEST-WALK-CB ( str -- ) {: s:str :}
   FS-TEST-WALK-COUNT @ 1 + FS-TEST-WALK-COUNT !
   s s" /alpha/aa-child/deep.txt" STR:ENDS-WITH? if
      FS-TEST-WALK-COUNT @ FS-TEST-DEEP-IDX !
   then
   s s" /alpha/zz-after.txt" STR:ENDS-WITH? if
      FS-TEST-WALK-COUNT @ FS-TEST-AFTER-IDX !
   then
   s s" /beta.txt" STR:ENDS-WITH? if
      FS-TEST-WALK-COUNT @ FS-TEST-BETA-IDX !
   then
   s s" /dotted.txt" STR:ENDS-WITH? if
      FS-TEST-DOTTED-COUNT @ 1 + FS-TEST-DOTTED-COUNT !
   then ;

: FS-TEST-FILE-CB ( str -- ) {: s:str :}
   FS-TEST-FILE-COUNT @ 1 + FS-TEST-FILE-COUNT !
   s s" /beta.txt" STR:ENDS-WITH? FS-TEST-TRUE ;

: FS-TEST-WALK ( -- )
   FS-TEST-ROOT [: FS-TEST-WALK-CB ;] FS:WALK-FILES
   FS-TEST-WALK-COUNT @ 4 FS-TEST=
   FS-TEST-DOTTED-COUNT @ 1 FS-TEST=
   FS-TEST-DEEP-IDX @ 0 > FS-TEST-TRUE
   FS-TEST-AFTER-IDX @ 0 > FS-TEST-TRUE
   FS-TEST-BETA-IDX @ 0 > FS-TEST-TRUE
   FS-TEST-ROOT s" beta.txt" FS-TEST-OUT FS:JOIN-PATH
   FS-TEST-OUT swap >str [: FS-TEST-FILE-CB ;] FS:WALK-FILES
   FS-TEST-FILE-COUNT @ 1 FS-TEST= ;

: FS-TEST-GONE-CB ( str -- ) {: s:str :}
   FS-TEST-GONE-N @ 1 + FS-TEST-GONE-N !
   FS-TEST-GONE-N @ 1 = if
      s s" /one.txt" STR:ENDS-WITH? if s" gone-walk/two.txt"
      else s" gone-walk/one.txt" then
      FS-TEST-UNDER$ FS:REMOVE-FILE
   then ;

\ An entry removed after its directory was read is skipped, not E-FS-STAT.
: FS-TEST-WALK-GONE ( -- )
   0 FS-TEST-GONE-N !
   s" gone-walk" FS-TEST-UNDER$ dup FS:MAKE-DIR FS:CLEANUP-TREE+
   s" gone-walk/one.txt" FS-TEST-UNDER$ s" 1" FS:WRITE-ALL
   s" gone-walk/two.txt" FS-TEST-UNDER$ s" 2" FS:WRITE-ALL
   [: s" gone-walk" FS-TEST-UNDER$ [: FS-TEST-GONE-CB ;] FS:WALK-FILES ;]
   catch 0 FS-TEST=
   FS-TEST-GONE-N @ 1 FS-TEST= ;

: FS-TEST-WALK-THROW-CB ( str -- )
   drop E-A-BOUNDS throw ;       \ no walk path raises the callback's code

: FS-TEST-WALK-THROW ( -- )
   FS-TEST-ROOT [: FS-TEST-WALK-THROW-CB ;] FS:WALK-FILES ;

: FS-TEST-NEST-INNER-CB ( str -- )
   drop FS-TEST-NEST-N @ 1 + FS-TEST-NEST-N ! ;

: FS-TEST-WALK-NEST-CB ( str -- )
   drop FS-TEST-ROOT [: FS-TEST-NEST-INNER-CB ;] FS:WALK-FILES ;

: FS-TEST-WALK-NEST ( -- )
   0 FS-TEST-NEST-N !
   FS-TEST-ROOT [: FS-TEST-WALK-NEST-CB ;] FS:WALK-FILES ;

: FS-TEST-WALK-NEST-THROW-CB ( str -- )
   drop FS-TEST-ROOT [: FS-TEST-WALK-THROW-CB ;] FS:WALK-FILES ;

: FS-TEST-WALK-NEST-THROW ( -- )
   FS-TEST-ROOT [: FS-TEST-WALK-NEST-THROW-CB ;] FS:WALK-FILES ;

\ FS-TEST-DEEP-LIMIT levels is past WALK-FRAMES0, so the walk and the
\ removal both grow their frames while a descriptor is open at every depth
\ above. The leaf's whole path is checked, so every depth the frames moved
\ under still joined its name onto the right parent.
: FS-TEST-DEEP-CB ( str -- ) {: s:str :}
   FS-TEST-LEAF-N @ 1 + FS-TEST-LEAF-N !
   s FS-TEST-OUT FS-TEST-LEAF-U @ >str FS-TEST$= ;

: FS-TEST-DEEP-TREE ( -- )
   0 FS-TEST-LEAF-N !
   FS-TEST-DEEP-CUR s" leaf.txt" FS-TEST-OUT FS:JOIN-PATH FS-TEST-LEAF-U !
   FS-TEST-DEEP [: FS-TEST-DEEP-CB ;] FS:WALK-FILES
   FS-TEST-LEAF-N @ 1 FS-TEST=
   FS-TEST-DEEP FS:REMOVE-TREE
   FS-TEST-DEEP FS:EXISTS? FS-TEST-FALSE ;

\ PATH-CAP bounds the path string, not the tree; past PATH-CAP's lstat limit a
\ failed lstat reads as a vanished entry.
: FS-TEST-CAP ( -- str )
   FS-TEST-CAP-PATH FS-TEST-CAP-U @ >str ;

: FS-TEST-CAP-OVER ( -- str )
   FS-TEST-CAP-PATH FS-TEST-CAP-U @ 1 + >str ;

: FS-TEST-CAP-ROOT ( -- str )
   FS-TEST-CAP-PATH FS-TEST-CAP-ROOT-U @ >str ;

: FS-TEST-CAP-NAME+ ( n -- ) {: k :}
   FS-TEST-CAP-U @ {: u :}
   FS:SLASH FS-TEST-CAP-PATH u + c!
   FS-TEST-CAP-PATH u 1 + + k FS-TEST-FILL-C FS-TEST-FILL
   u 1 + k + FS-TEST-CAP-U ! ;

: FS-TEST-CAP-DOT+ ( -- )
   FS-TEST-CAP-U @ {: u :}
   FS:SLASH FS-TEST-CAP-PATH u + c!
   [char] . FS-TEST-CAP-PATH u 1 + + c!
   u 2 + FS-TEST-CAP-U ! ;

\ `/.` pairs in the root's spelling carry the length, so the walk's joined path
\ is the cap too and the real tree is one directory holding a 1-byte name. The
\ root's name takes 1 or 2 bytes, so the pairs get an even number of bytes.
: FS-TEST-CAP-BUILD ( -- )
   FS-TEST-BASE FS-TEST-CAP-PATH FS-TEST-CAP-U FS-TEST-COPY!
   PATH-CAP FS-TEST-CAP-U @ - 3 - {: m :}
   2 m 1 and - {: r :}
   m r - 2 / 0 ?do FS-TEST-CAP-DOT+ loop
   r FS-TEST-CAP-NAME+
   FS-TEST-CAP-U @ FS-TEST-CAP-ROOT-U !
   1 FS-TEST-CAP-NAME+
   FS-TEST-FILL-C FS-TEST-CAP-PATH FS-TEST-CAP-U @ + c! ;

: FS-TEST-CAP-CB ( str -- )
   FS-TEST-CAP-SEEN @ 1 + FS-TEST-CAP-SEEN !
   FS-TEST-CAP FS-TEST$= ;

\ The tree at the cap is made, read, walked and removed on POSIX only: on
\ Windows PATH-CAP bounds bytes at 3 per UTF-16 unit, so a path of PATH-CAP
\ ASCII bytes exceeds the OS limit there. The build, its length and the
\ over-cap rejections hold on every target.
: FS-TEST-PATH-CAP-EDGE ( -- )
   T-RESET
   FS-TEST-CAP-BUILD
   FS-TEST-CAP-U @ PATH-CAP FS-TEST=
   HB-TARGET-WINDOWS? 0= if
      FS-TEST-CAP-ROOT FS:MAKE-DIRS
      FS-TEST-CAP FS:TRY-LSTAT FS-TEST-FALSE
      FS:ERRNO FS-TEST-ENOENT FS-TEST=
      FS-TEST-CAP s" cap" FS:WRITE-ALL
      FS-TEST-CAP FS:TRY-LSTAT FS-TEST-TRUE  FS:ERRNO 0 FS-TEST=
      FS-TEST-CAP FS:FILE? FS-TEST-TRUE
      FS-TEST-CAP FS-TEST-READ-BUF FS-TEST-READ-CAP FS:READ-ALL
      FS-TEST-WRITE-LEN FS-TEST=
      FS-TEST-READ-BUF FS-TEST-WRITE-LEN >str s" cap" FS-TEST$=
      0 FS-TEST-CAP-SEEN !
      FS-TEST-CAP-ROOT [: FS-TEST-CAP-CB ;] FS:WALK-FILES
      FS-TEST-CAP-SEEN @ 1 FS-TEST=
   then
   [: FS-TEST-CAP-OVER FS:TRY-LSTAT drop ;] E-FS-PATH TTHROWSQ  FS:ERRNO 0 FS-TEST=
   [: FS-TEST-CAP-OVER s" cap" FS:WRITE-ALL ;] E-FS-PATH TTHROWSQ  FS:ERRNO 0 FS-TEST=
   [: FS-TEST-CAP-OVER FS:MAKE-DIRS ;] E-FS-PATH TTHROWSQ  FS:ERRNO 0 FS-TEST=
   HB-TARGET-WINDOWS? 0= if
      FS-TEST-CAP-ROOT FS:REMOVE-TREE
      FS-TEST-CAP-ROOT FS:EXISTS? FS-TEST-FALSE
   then
   T-FAILURES 0 FS-TEST= ;

\ Two tasks walk two trees at once, and a callback walks a second tree while its
\ own walk stands, each through plain FS:WALK-FILES. A crossed path slot is what
\ the prefix check catches: every path a callback is handed starts with its root.
20 constant FS-TEST-WALK-ROUNDS
2 constant FS-TEST-WA-FILES
3 constant FS-TEST-WB-FILES

variable FS-TEST-WA-N
variable FS-TEST-WB-N
variable FS-TEST-WALK-BAD
variable FS-TEST-WALK-READY
TASK:MIN-STACK TASK:TASK FS-TEST-WALK-A-TASK
TASK:MIN-STACK TASK:TASK FS-TEST-WALK-B-TASK

: FS-TEST-UNDER? ( str str -- bool ) {: s:str rs:str :}
   s STR:LEN rs STR:LEN <= if false exit then
   s STR:DATA rs STR:LEN >str rs STR:= ;

: FS-TEST-WA-CB ( str -- ) {: s:str :}
   s FS-TEST-WA FS-TEST-UNDER? 0= if 1 FS-TEST-WALK-BAD atomic-add drop then
   1 FS-TEST-WA-N atomic-add drop ;

: FS-TEST-WB-CB ( str -- ) {: s:str :}
   s FS-TEST-WB FS-TEST-UNDER? 0= if 1 FS-TEST-WALK-BAD atomic-add drop then
   1 FS-TEST-WB-N atomic-add drop ;

\ Both tasks are JOINED rather than watched through a done counter: a walk that
\ throws then ends the test red with its code instead of hanging the suite on a
\ counter that never arrives.
: FS-TEST-WALK-WORK-A ( -- )
   1 FS-TEST-WALK-READY atomic-add drop
   [: FS-TEST-WALK-READY atomic@ 1 > ;] TEST-WAIT:POLL
   FS-TEST-WALK-ROUNDS 0 do
      FS-TEST-WA [: FS-TEST-WA-CB ;] FS:WALK-FILES
   loop
   0 TASK:RETURN ;

: FS-TEST-WALK-WORK-B ( -- )
   1 FS-TEST-WALK-READY atomic-add drop
   [: FS-TEST-WALK-READY atomic@ 1 > ;] TEST-WAIT:POLL
   FS-TEST-WALK-ROUNDS 0 do
      FS-TEST-WB [: FS-TEST-WB-CB ;] FS:WALK-FILES
   loop
   0 TASK:RETURN ;

: FS-TEST-WALK-COUNTS-RESET ( -- )
   0 FS-TEST-WA-N !  0 FS-TEST-WB-N !  0 FS-TEST-WALK-BAD ! ;

: FS-TEST-JOIN-OK ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 FS-TEST= ENDOF
      err OF dup 0 FS-TEST= . ENDOF
   ;MATCH ;

: FS-TEST-WALK-PARALLEL ( -- )
   FS-TEST-WALK-COUNTS-RESET
   0 FS-TEST-WALK-READY !
   ['] FS-TEST-WALK-WORK-A FS-TEST-WALK-A-TASK TASK:ACTIVATE
   ['] FS-TEST-WALK-WORK-B FS-TEST-WALK-B-TASK TASK:ACTIVATE
   FS-TEST-WALK-A-TASK FS-TEST-JOIN-OK
   FS-TEST-WALK-B-TASK FS-TEST-JOIN-OK
   FS-TEST-WALK-BAD @ 0 FS-TEST=
   FS-TEST-WA-N @ FS-TEST-WA-FILES FS-TEST-WALK-ROUNDS * FS-TEST=
   FS-TEST-WB-N @ FS-TEST-WB-FILES FS-TEST-WALK-ROUNDS * FS-TEST= ;

: FS-TEST-WALK-SECOND-CB ( str -- )
   drop FS-TEST-WB [: FS-TEST-WB-CB ;] FS:WALK-FILES ;

: FS-TEST-WALK-SECOND ( -- )
   FS-TEST-WALK-COUNTS-RESET
   FS-TEST-WA [: FS-TEST-WALK-SECOND-CB ;] FS:WALK-FILES
   FS-TEST-WALK-BAD @ 0 FS-TEST=
   FS-TEST-WB-N @ FS-TEST-WA-FILES FS-TEST-WB-FILES * FS-TEST= ;

: FS-TEST-NUL-EXISTS ( -- )
   S\" /tmp/habu-fs-unsafe\x00tail" FS:EXISTS? drop ;

: FS-TEST-NUL-WRITE ( -- )
   S\" /tmp/habu-fs-unsafe\x00tail" s" x" FS:WRITE-ALL ;

: FS-TEST-NUL-APPEND ( -- )
   S\" /tmp/habu-fs-unsafe\x00tail" s" x" FS:APPEND-FILE ;

: FS-TEST-IO ( -- )
   FS-TEST-IO-PATH s" abc" FS:WRITE-ALL
   FS-TEST-IO-PATH FS-TEST-READ-BUF FS-TEST-READ-CAP FS:READ-ALL FS-TEST-WRITE-LEN FS-TEST=
   FS-TEST-READ-BUF FS-TEST-WRITE-LEN >str s" abc" FS-TEST$=
   FS-TEST-IO-PATH FS:>PATHZ FS:O-RDWR 0 OS-FILE:OPEN FS-TEST-FD !
   FS-TEST-FD @ 2 > FS-TEST-TRUE
   FS-TEST-FD @ FS-TEST-READ-BUF 1 SPAN:MAKE read 1 FS-TEST=
   FS-TEST-READ-BUF 1 >str s" a" FS-TEST$=
   FS-TEST-FD @ close
   FS-TEST-IO-PATH s" xy" FS:WRITE-ALL
   FS-TEST-IO-PATH s" z" FS:APPEND-FILE
   FS-TEST-IO-PATH FS:OPEN-APPEND-FD FS-TEST-FD !
   FS-TEST-FD @ s" !" write 1 FS-TEST=
   FS-TEST-FD @ close
   FS-TEST-IO-PATH FS-TEST-READ-BUF FS-TEST-READ-CAP FS:READ-ALL 4 FS-TEST=
   FS-TEST-READ-BUF 4 >str s" xyz!" FS-TEST$=
   FS-TEST-BIG-PATH FS-TEST-READ-BUF FS-TEST-EXACT-CAP FS:READ-ALL
   FS-TEST-EXACT-CAP FS-TEST=
   FS-TEST-READ-BUF FS-TEST-EXACT-CAP >str s" abcd" FS-TEST$= ;

: FS-TEST-THROWS ( -- )
   T-RESET
   [: FS-TEST-PATH-TOO-LONG ;] E-FS-PATH TTHROWSQ
   FS-TEST-PATH-CAP-TEXT
   [: FS-TEST-JOIN-TOO-LONG ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-JOIN-NEG-PARENT ;] E-FS-PATH TTHROWSQ
   [: FS-TEST-JOIN-NEG-NAME ;] E-FS-PATH TTHROWSQ
   [: 1 FS-TEST-JOIN-NAME-FILL drop ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-JOIN-NEG-PARENT-LONG-NAME ;] E-FS-PATH TTHROWSQ
   [: FS-TEST-JOIN-LONG-PARENT-NEG-NAME ;] E-FS-PATH TTHROWSQ
   [: FS-TEST-JOIN-HUGE-NAME ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-JOIN-HUGE-PARENT ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-JOIN-LONG-PARENT ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-JOIN-INTO-SHORT ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-MISSING-STAT ;] E-FS-STAT TTHROWSQ
   s" no-such-habu-fs-path-for-stdlib-test"
   s" No such file or directory" FS-TEST-STAT-TEXT
   [: FS-TEST-MISSING-FILE-SIZE ;] E-FS-STAT TTHROWSQ
   [: FS-TEST-DIR-FILE-SIZE ;] E-FS-STAT TTHROWSQ
   FS-TEST-ROOT s" a regular file" s" a directory" FS-TEST-IRREGULAR
   [: FS-TEST-DIR-FILE-META ;] E-FS-STAT TTHROWSQ
   FS-TEST-ROOT s" a regular file" s" a directory" FS-TEST-IRREGULAR
   [: FS-TEST-MISSING-WALK ;] E-FS-STAT TTHROWSQ
   FS-TEST-UNSEARCHABLE-WALK
   [: FS-TEST-WALK-ROOT-TOO-LONG ;] E-FS-PATH TTHROWSQ
   [: FS-TEST-NUL-EXISTS ;] E-FFI-NUL TTHROWSQ
   [: FS-TEST-NUL-WRITE ;] E-FFI-NUL TTHROWSQ
   [: FS-TEST-NUL-APPEND ;] E-FFI-NUL TTHROWSQ
   [: FS-TEST-MISSING-READ ;] E-FS-OPEN TTHROWSQ
   [: FS-TEST-READ-TOO-LARGE ;] E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-WRITE-DIR ;] E-FS-OPEN TTHROWSQ
   [: FS-TEST-APPEND-DIR ;] E-FS-OPEN TTHROWSQ
   [: FS-TEST-WRITE-MISSING-PARENT ;] E-FS-OPEN TTHROWSQ
   [: FS-TEST-APPEND-MISSING-PARENT ;] E-FS-OPEN TTHROWSQ
   [: FS-TEST-WRITE-READONLY ;] E-FS-OPEN TTHROWSQ
   T-FAILURES 0 FS-TEST= ;

: FS-TEST-TRY-STAT ( -- )
   FS-TEST-BIG-PATH FS:TRY-STAT FS-TEST-TRUE
   FS:STAT-MODE@ FS:S-IFMT and FS:S-IFREG = FS-TEST-TRUE
   FS:STAT-SIZE@ FS-TEST-EXACT-CAP FS-TEST=
   s" no-such-habu-fs-path-for-stdlib-test" FS:TRY-STAT FS-TEST-FALSE
   s" no-such-habu-fs-path-for-stdlib-test" FS:TRY-LSTAT FS-TEST-FALSE
   s" AGENTS.md" FS:TRY-LSTAT FS-TEST-TRUE
   FS:STAT-MODE@ FS:S-IFMT and FS:S-IFREG = FS-TEST-TRUE ;

: FS-TEST-REPORT ( -- )
   FS-TEST-FAIL @ 0 = if s" fs-test: ok" type cr exit then
   s" fs-test: " type FS-TEST-FAIL @ FMT:.INT s"  failure(s)" type cr
   s" fs-test: failures" EXIT-STATUS:FAILURE die ;

: FS-TEST-CLEANUP ( -- )
   FS:CLEANUP-RUN
   FS-TEST-BASE FS:EXISTS? FS-TEST-FALSE ;

\ Two tasks through FS:READ-ALL and FS:FILE-SIZE at once. The two files differ
\ in length and content, so a crossed descriptor is caught either way.
TASK:MIN-STACK TASK:TASK FS-TEST-PAR-A-TASK
TASK:MIN-STACK TASK:TASK FS-TEST-PAR-B-TASK

: FS-TEST-PAR-A ( -- str )
   FS-TEST-PAR-A-BUF FS-TEST-PAR-A-U @ >str ;

: FS-TEST-PAR-B ( -- str )
   FS-TEST-PAR-B-BUF FS-TEST-PAR-B-U @ >str ;

: FS-TEST-PAR-BAD+ ( -- )
   1 FS-TEST-PAR-BAD atomic-add drop ;

: FS-TEST-PAR-ROUND ( str ^u8 n n -- ) {: ps:str buf:^ want:n c :}
   ps FS:FILE-SIZE want <> if FS-TEST-PAR-BAD+ exit then
   ps buf FS-TEST-PAR-CAP FS:READ-ALL want <> if FS-TEST-PAR-BAD+ exit then
   want 0 do buf i + c@ c <> if FS-TEST-PAR-BAD+ unloop exit then loop ;

: FS-TEST-PAR-WORK ( str ^u8 n n -- ) {: ps:str buf:^ want:n c :}
   1 FS-TEST-PAR-READY atomic-add drop
   [: FS-TEST-PAR-READY atomic@ 1 > ;] TEST-WAIT:POLL
   FS-TEST-PAR-ITERS 0 do ps buf want c FS-TEST-PAR-ROUND loop
   0 TASK:RETURN ;

: FS-TEST-PAR-WORK-A ( -- )
   FS-TEST-PAR-A FS-TEST-PAR-A-DATA FS-TEST-PAR-A-N FS-TEST-PAR-A-C FS-TEST-PAR-WORK ;

: FS-TEST-PAR-WORK-B ( -- )
   FS-TEST-PAR-B FS-TEST-PAR-B-DATA FS-TEST-PAR-B-N FS-TEST-PAR-B-C FS-TEST-PAR-WORK ;

: FS-TEST-PAR-WRITE ( str n u8 -- ) {: ps:str n c :}
   FS-TEST-PAR-SEED n c FS-TEST-FILL
   ps FS-TEST-PAR-SEED n >str FS:WRITE-ALL
   ps FS:CLEANUP+ ;

: FS-TEST-PARALLEL ( -- )
   FS-TEST-BASE s" par-a.txt" FS-TEST-PAR-A-BUF FS-TEST-PAR-A-U FS-TEST-PATH!
   FS-TEST-BASE s" par-b.txt" FS-TEST-PAR-B-BUF FS-TEST-PAR-B-U FS-TEST-PATH!
   FS-TEST-PAR-A FS-TEST-PAR-A-N FS-TEST-PAR-A-C FS-TEST-PAR-WRITE
   FS-TEST-PAR-B FS-TEST-PAR-B-N FS-TEST-PAR-B-C FS-TEST-PAR-WRITE
   0 FS-TEST-PAR-BAD !  0 FS-TEST-PAR-READY !
   ['] FS-TEST-PAR-WORK-A FS-TEST-PAR-A-TASK TASK:ACTIVATE
   ['] FS-TEST-PAR-WORK-B FS-TEST-PAR-B-TASK TASK:ACTIVATE
   FS-TEST-PAR-A-TASK FS-TEST-JOIN-OK
   FS-TEST-PAR-B-TASK FS-TEST-JOIN-OK
   FS-TEST-PAR-BAD @ 0= FS-TEST-TRUE ;

\ Replace a symlink between the two FS:FILE? checks. A rejected write that has
\ already opened its target must close it; the lowest free fd stays unchanged.
create FS-TEST-RACE-LIVE-BUF PATH-CAP allot
create FS-TEST-RACE-NEXT-BUF PATH-CAP allot
variable FS-TEST-RACE-LIVE-U
variable FS-TEST-RACE-NEXT-U
variable FS-TEST-RACE-STOP
variable FS-TEST-RACE-SWAPS
variable FS-TEST-RACE-REJECTED
variable FS-TEST-RACE-BAD
TASK:MIN-STACK TASK:TASK FS-TEST-RACE-TASK

: FS-TEST-RACE-LIVE ( -- str )
   FS-TEST-RACE-LIVE-BUF FS-TEST-RACE-LIVE-U @ >str ;
: FS-TEST-RACE-NEXT ( -- str )
   FS-TEST-RACE-NEXT-BUF FS-TEST-RACE-NEXT-U @ >str ;
: FS-TEST-RACE-REPLACE ( str -- )
   FS-TEST-RACE-NEXT FS:MAKE-SYMLINK
   FS-TEST-RACE-NEXT FS-TEST-RACE-LIVE FS:RENAME-FILE ;
: FS-TEST-RACE-WORK ( -- )
   begin FS-TEST-RACE-STOP atomic@ 0= while
      FS-TEST-IO-PATH FS-TEST-RACE-REPLACE
      s" /dev/null" FS-TEST-RACE-REPLACE
      1 FS-TEST-RACE-SWAPS atomic-add drop
   repeat
   0 TASK:RETURN ;
\ The descriptor an open answers now, taken by opening the null device, which
\ exists on every target, and closed again.
: FS-TEST-FREE-FD ( -- n )
   OS-FILE:NULL-PATH STR:DATA open-rd {: fd:n :}
   fd close
   fd ;

\ That no descriptor leaked since FS-TEST-FREE-FD answered before. POSIX
\ open(2) answers the lowest free descriptor, so one left open moves the
\ probe. On Windows a descriptor is a HANDLE (os-file/windows.f), which a
\ close lets Windows reuse but which need not be the lowest free value, so the
\ probe's value says nothing of a leak there: only that the probe opens a
\ real handle holds.
: FS-TEST-SAME-FD ( n -- ) {: before:n :}
   FS-TEST-FREE-FD
   HB-TARGET-WINDOWS? if 0 >= FS-TEST-TRUE else before FS-TEST= then ;

: FS-TEST-WALK-THROW-CLOSES ( -- )
   FS-TEST-FREE-FD {: before:n :}
   [: FS-TEST-WALK-THROW ;] E-A-BOUNDS TTHROWSQ
   before FS-TEST-SAME-FD
   \ A callback walks the same tree again on a context of its own: every
   \ inner walk sees all four files, and both give their descriptors back.
   FS-TEST-FREE-FD {: nested:n :}
   FS-TEST-WALK-NEST
   FS-TEST-NEST-N @ 4 4 * FS-TEST=
   nested FS-TEST-SAME-FD
   \ An inner callback's throw unwinds both walks, and each closes its own.
   FS-TEST-FREE-FD {: inner:n :}
   [: FS-TEST-WALK-NEST-THROW ;] E-A-BOUNDS TTHROWSQ
   inner FS-TEST-SAME-FD ;

\ FS:READ-AT over a file of ten known bytes: a range inside it and a range
\ ending at its last byte read those bytes; one byte past the end is E-FS-IO
\ with no cause and gives its descriptor back; a negative length or offset is
\ E-FS-CAPACITY, len 0 at the end succeeds, and a missing path is E-FS-OPEN.
: FS-TEST-READ-AT ( -- )
   T-RESET
   FS-TEST-RANGE-PATH s" 0123456789" FS:WRITE-ALL
   FS-TEST-RANGE-PATH 3 FS-TEST-READ-BUF 4 FS:READ-AT
   FS-TEST-READ-BUF 4 >str s" 3456" FS-TEST$=
   FS-TEST-RANGE-PATH 6 FS-TEST-READ-BUF 4 FS:READ-AT
   FS-TEST-READ-BUF 4 >str s" 6789" FS-TEST$=
   FS-TEST-FREE-FD {: before:n :}
   [: FS-TEST-RANGE-PATH 7 FS-TEST-READ-BUF 4 FS:READ-AT ;] E-FS-IO TTHROWSQ
   E-FS-IO REASON:TEXT$
   s" the file ends at or before byte 10, short of the 4 bytes asked from byte 7"
   FS-TEST$=
   REASON:RELEASE
   FS:ERRNO 0 FS-TEST=
   before FS-TEST-SAME-FD
   [: FS-TEST-RANGE-PATH 0 FS-TEST-READ-BUF -1 FS:READ-AT ;]
   E-FS-CAPACITY TTHROWSQ
   [: FS-TEST-RANGE-PATH -1 FS-TEST-READ-BUF 1 FS:READ-AT ;]
   E-FS-CAPACITY TTHROWSQ
   FS-TEST-RANGE-PATH 10 FS-TEST-READ-BUF 0 FS:READ-AT
   [: s" no-such-habu-fs-read-at-file" 0 FS-TEST-READ-BUF 1 FS:READ-AT ;]
   E-FS-OPEN TTHROWSQ
   T-FAILURES 0 FS-TEST= ;

\ A descriptor's stat reads as its path's does; a directory under the test's
\ temporary directory takes names of 255 bytes.
: FS-TEST-FD-STAT ( -- )
   FS-TEST-LINKS-PATH s" abcde" FS:WRITE-ALL
   FS-TEST-LINKS-PATH FS:TRY-STAT FS-TEST-ASSERT
   FS:STAT-INO@ FS:STAT-DEV@ {: ino:n dev:n :}
   FS:STAT-MTIME-SEC@ FS:STAT-MTIME-NS@ {: msec:n mns:n :}
   FS:STAT-CTIME-SEC@ FS:STAT-CTIME-NS@ {: csec:n cns:n :}
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: file:fd size:n ok :}
   ok FS-TEST-ASSERT
   file FS:FD-STAT
   FS:STAT-SIZE@ 5 FS-TEST=
   FS:STAT-INO@ ino FS-TEST=
   FS:STAT-DEV@ dev FS-TEST=
   FS:STAT-MTIME-SEC@ msec FS-TEST=
   FS:STAT-MTIME-NS@ mns FS-TEST=
   FS:STAT-CTIME-SEC@ csec FS-TEST=
   FS:STAT-CTIME-NS@ cns FS-TEST=
   file FD>N FS:CLOSE-FD 0 FS-TEST=
   FS-TEST-LINKS-PATH FS:REMOVE-FILE ;

: FS-TEST-FD-LINKS ( -- )
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: file:fd size:n ok :}
   ok FS-TEST-ASSERT
   file FS:FD-LINKS 1 FS-TEST=
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   file FS:FD-LINKS 0 FS-TEST=
   file FD>N FS:CLOSE-FD 0 FS-TEST=
   T-RESET
   [: file FS:FD-LINKS drop ;] E-FS-STAT TTHROWSQ
   FS:ERRNO 9 FS-TEST=
   T-FAILURES 0 FS-TEST= ;

: FS-TEST-SIZED-KEPT ( fd ^VEC:vector<u8> -- )
   {: file:fd v:^ :}
   v VEC:COUNT 2 FS-TEST=
   v VEC:BYTES s" xy" FS-TEST$=
   [: file FS:FD-LINKS drop ;] E-FS-STAT TTHROWSQ
   FS:ERRNO 9 FS-TEST= ;

\ A READ-SIZED that throws, from the room or the read, closes the descriptor
\ and leaves the vector's bytes as they were.
: FS-TEST-READ-SIZED-FAIL ( -- )
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" xy" v VEC:APPEND
   T-RESET
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: a:fd au:n aok :}
   aok FS-TEST-ASSERT
   [: a v MEM-MAX-N 2 - FS:READ-SIZED ;] E-MEM-MAP TTHROWSQ
   a v FS-TEST-SIZED-KEPT
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: b:fd bu:n bok :}
   bok FS-TEST-ASSERT
   [: b v bu 1+ FS:READ-SIZED ;] E-FS-IO TTHROWSQ
   b v FS-TEST-SIZED-KEPT
   v VEC:DELETE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ A 3-byte file the quotation changes between OPEN-SIZED and READ-SIZED is
\ E-FS-IO stating the text, FS:ERRNO 0 over the EINVAL set before it.
: FS-TEST-SIZED-CHANGE ( [ -- ] str -- )
   {: change want:str :}
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: file:fd size:n ok :}
   ok FS-TEST-ASSERT
   change execute
   FS:EINVAL FS:CAUSE!
   [: file v size FS:READ-SIZED ;] E-FS-IO TTHROWSQ
   E-FS-IO REASON:TEXT$ want FS-TEST$=
   REASON:RELEASE
   FS:ERRNO 0 FS-TEST=
   v VEC:DELETE ;

\ A file grown or shrunk between OPEN-SIZED and READ-SIZED states the size
\ its stat gave and the bytes the read found.
: FS-TEST-READ-SIZED-CHANGED ( -- )
   T-RESET
   [: FS-TEST-LINKS-PATH s" d" FS:APPEND-FILE ;]
   s" the file did not hold the 3 bytes expected: at least 4 read"
   FS-TEST-SIZED-CHANGE
   [: FS-TEST-LINKS-PATH s" ab" FS:WRITE-ALL ;]
   s" the file did not hold the 3 bytes expected: 2 read"
   FS-TEST-SIZED-CHANGE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ A file grown after its descriptor was opened is read to its new end, after
\ the vector's bytes, and the descriptor is closed.
: FS-TEST-READ-TO-END ( -- )
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" xy" v VEC:APPEND
   T-RESET
   FS-TEST-LINKS-PATH FS:OPEN-SIZED {: file:fd size:n ok :}
   ok FS-TEST-ASSERT
   size 3 FS-TEST=
   FS-TEST-LINKS-PATH s" defg" FS:APPEND-FILE
   file v FS:READ-TO-END
   v VEC:BYTES s" xyabcdefg" FS-TEST$=
   [: file FS:FD-LINKS drop ;] E-FS-STAT TTHROWSQ
   FS:ERRNO 9 FS-TEST=
   v VEC:DELETE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ A /proc file's size reads 0 although it holds bytes: READ-FILE+ appends
\ them all, here argv's NUL-ended words.
HB-TARGET-LINUX? [if]
: FS-TEST-READ-PROC ( -- )
   s" /proc/self/cmdline" {: path:str :}
   path FS:FILE-SIZE 0 FS-TEST=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" xy" v VEC:APPEND
   path v FS:READ-FILE+ FS-TEST-TRUE
   v VEC:COUNT 2 > FS-TEST-TRUE
   v VEC:BYTES s" xy" STR:STARTS-WITH? FS-TEST-TRUE
   v VEC:BYTES s\" \z" STR:ENDS-WITH? FS-TEST-TRUE
   v VEC:DELETE ;
[then]
HB-TARGET-LINUX? 0= [if]
: FS-TEST-READ-PROC ( -- ) ;
[then]

\ A sysfs file's size reads a page whatever it holds: READ-FILE+ appends what
\ it holds, here the online CPUs' list and its newline. macOS and Windows have
\ no /sys.
HB-TARGET-LINUX? [if]
: FS-TEST-READ-SYSFS ( -- )
   s" /sys/devices/system/cpu/online" {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   path v FS:READ-FILE+ FS-TEST-TRUE
   v VEC:COUNT 0 > FS-TEST-TRUE
   v VEC:COUNT path FS:FILE-SIZE < FS-TEST-TRUE
   v VEC:BYTES s\" \n" STR:ENDS-WITH? FS-TEST-TRUE
   v VEC:DELETE ;
[then]
HB-TARGET-LINUX? 0= [if]
: FS-TEST-READ-SYSFS ( -- ) ;
[then]

: FS-TEST-READ-FILE ( -- )
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-BASE s" read-link" FS-TEST-JOIN$ {: link:str :}
   FS-TEST-LINKS-PATH link FS:MAKE-SYMLINK
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" xy" v VEC:APPEND
   T-RESET
   link v FS:READ-FILE+ FS-TEST-TRUE
   v VEC:BYTES s" xyabc" FS-TEST$=
   link FS:REMOVE-FILE
   s" no-such-habu-fs-path-for-stdlib-test" v FS:READ-FILE+ FS-TEST-FALSE
   v VEC:BYTES s" xyabc" FS-TEST$=
   FS-TEST-LINKS-PATH s" x" FS-TEST-JOIN$ v FS:READ-FILE+ FS-TEST-FALSE
   v VEC:BYTES s" xyabc" FS-TEST$=
   [: FS-TEST-ROOT v FS:READ-FILE+ drop ;] E-FS-STAT TTHROWSQ
   FS-TEST-ROOT s" a regular file" s" a directory" FS-TEST-IRREGULAR
   v VEC:BYTES s" xyabc" FS-TEST$=
   v VEC:DELETE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ FS-TEST-GROWER gives heap blocks, but its first request once FS-TEST-GROW-FD
\ holds a descriptor appends "defg" through it and closes it: a read whose
\ vector grows after its open finds its file grown, with no second process.
TYPED-VARIABLE FS-TEST-GROWER ALLOC:allocator
variable FS-TEST-GROW-FD

: FS-TEST-GROW ( -- )
   FS-TEST-GROW-FD @ {: fd:n :}
   fd 0= if exit then
   0 FS-TEST-GROW-FD !
   fd s" defg" write 4 FS-TEST=
   fd close ;

: FS-TEST-GROW-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   FS-TEST-GROW  HEAP:ALLOCATOR len ALLOC:BYTES drop ;

: FS-TEST-GROW-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   FS-TEST-GROW  HEAP:ALLOCATOR block old new ALLOC:RESIZE drop ;

: FS-TEST-GROW-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   HEAP:ALLOCATOR p ALLOC:FREE ;

\ An empty vector on FS-TEST-GROWER, armed to append to the links file, which
\ holds "abc".
: FS-TEST-GROWING-VEC ( -- ^VEC:vector<u8> )
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-GROWER VEC:NEW-BYTES
   FS-TEST-LINKS-PATH FS:OPEN-APPEND-FD FS-TEST-GROW-FD ! ;

\ A file appended to after READ-FILE+ opened it is E-FS-IO, the vector
\ unchanged; READ-GROWING+ takes the appended bytes. A file nobody appends
\ to READ-GROWING+ reads whole, and a path naming nothing is false.
: FS-TEST-READ-GROWING ( -- )
   FS-TEST-GROWER BYTE-VIEW [: FS-TEST-GROW-ALLOC ;]
   [: FS-TEST-GROW-RESIZE ;] [: FS-TEST-GROW-FREE ;] FS-TEST-GROWER ALLOC:INIT
   T-RESET
   FS-TEST-GROWING-VEC {: v:^ :}
   FS:EINVAL FS:CAUSE!
   [: FS-TEST-LINKS-PATH v FS:READ-FILE+ drop ;] E-FS-IO TTHROWSQ
   E-FS-IO REASON:TEXT$
   s" the file did not hold the 3 bytes expected: at least 4 read" FS-TEST$=
   REASON:RELEASE
   FS:ERRNO 0 FS-TEST=
   FS-TEST-GROW-FD @ 0 FS-TEST=
   v VEC:COUNT 0 FS-TEST=
   v VEC:DELETE
   FS-TEST-GROWING-VEC {: w:^ :}
   FS-TEST-LINKS-PATH w FS:READ-GROWING+ FS-TEST-TRUE
   FS-TEST-GROW-FD @ 0 FS-TEST=
   w VEC:BYTES s" abcdefg" FS-TEST$=
   s" xy" w VEC:APPEND
   FS-TEST-LINKS-PATH w FS:READ-GROWING+ FS-TEST-TRUE
   w VEC:BYTES s" abcdefgxyabcdefg" FS-TEST$=
   s" no-such-habu-fs-path-for-stdlib-test" w FS:READ-GROWING+ FS-TEST-FALSE
   w VEC:BYTES s" abcdefgxyabcdefg" FS-TEST$=
   w VEC:DELETE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ FS-TEST-NESTER gives heap blocks, but its first request once FS-TEST-NESTED
\ is armed runs it: an FS call made while a read grows its vector.
TYPED-VARIABLE FS-TEST-NESTER ALLOC:allocator
TYPED-VARIABLE FS-TEST-NESTED [ -- ]

: FS-TEST-NEST ( -- )
   FS-TEST-NESTED @  [: ;] FS-TEST-NESTED !  execute ;

: FS-TEST-NEST-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   FS-TEST-NEST  HEAP:ALLOCATOR len ALLOC:BYTES drop ;

: FS-TEST-NEST-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   FS-TEST-NEST  HEAP:ALLOCATOR block old new ALLOC:RESIZE drop ;

: FS-TEST-NESTED-PATH ( -- str )
   FS-TEST-BASE s" nested" FS-TEST-JOIN$ ;

\ Once per run: ALLOC:INIT fills a record once.
: FS-TEST-NESTER-INIT ( -- )
   FS-TEST-NESTER BYTE-VIEW [: FS-TEST-NEST-ALLOC ;]
   [: FS-TEST-NEST-RESIZE ;] [: FS-TEST-GROW-FREE ;] FS-TEST-NESTER ALLOC:INIT
   [: ;] FS-TEST-NESTED ! ;

\ FS:APPEND-FILE inside a read's vector growth leaves the read whole:
\ READ-GROWING+ takes the line appended to the file it reads, READ-FILE+
\ reads its file while the line goes to another, and each closes its own
\ descriptor.
: FS-TEST-READ-NESTED ( -- )
   T-RESET
   FS-TEST-FREE-FD {: before:n :}
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-NESTER VEC:NEW-BYTES {: v:^ :}
   [: FS-TEST-LINKS-PATH s\" defg\n" FS:APPEND-FILE ;] FS-TEST-NESTED !
   FS-TEST-LINKS-PATH v FS:READ-GROWING+ FS-TEST-TRUE
   v VEC:BYTES s\" abcdefg\n" FS-TEST$=
   v VEC:DELETE
   FS-TEST-NESTER VEC:NEW-BYTES {: w:^ :}
   [: FS-TEST-NESTED-PATH s\" x\n" FS:APPEND-FILE ;] FS-TEST-NESTED !
   FS-TEST-LINKS-PATH w FS:READ-FILE+ FS-TEST-TRUE
   w VEC:BYTES s\" abcdefg\n" FS-TEST$=
   w VEC:DELETE
   FS-TEST-NESTED-PATH FS:FILE-SIZE 2 FS-TEST=
   before FS-TEST-SAME-FD
   FS-TEST-NESTED-PATH FS:REMOVE-FILE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

\ FS:OPEN-DIR inside FS:READ-FILE-AT's vector growth leaves the read whole: it
\ reads its file and closes its descriptor.
: FS-TEST-READ-AT-NESTED ( -- )
   T-RESET
   FS-TEST-FREE-FD {: before:n :}
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-BASE FS:OPEN-DIR {: dir:fd :}
   FS-TEST-NESTER VEC:NEW-BYTES {: v:^ :}
   [: FS-TEST-BASE FS:OPEN-DIR FS:CLOSE-DIR ;] FS-TEST-NESTED !
   [: dir s" links.txt" v FS:READ-FILE-AT ;] catch 0 FS-TEST=
   v VEC:BYTES s" abc" FS-TEST$=
   FS:ERRNO 0 FS-TEST=
   v VEC:DELETE
   dir FS:CLOSE-DIR
   before FS-TEST-SAME-FD
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;

: FS-TEST-READ-BACK$ ( str -- str )
   FS-TEST-READ-BUF FS-TEST-READ-CAP FS:READ-ALL
   FS-TEST-READ-BUF swap >str ;

\ FS:ATOMIC-WRITE-FILE inside FS:STAGE-CACHED's group growth leaves the file
\ staged the group's: FS:PUBLISH-CACHED renames it over its target.
: FS-TEST-STAGE-NESTED ( -- )
   T-RESET
   FS-TEST-LINKS-PATH s" old" FS:WRITE-ALL
   FS-TEST-NESTER VEC:NEW-BYTES {: g:^ :}
   [: FS-TEST-NESTED-PATH s" nested" FS:ATOMIC-WRITE-FILE ;] FS-TEST-NESTED !
   [: FS-TEST-LINKS-PATH s" staged" FS-TEST-BASE g FS:STAGE-CACHED
      g FS:PUBLISH-CACHED ;] catch 0 FS-TEST=
   g VEC:DELETE
   FS-TEST-LINKS-PATH FS-TEST-READ-BACK$ s" staged" FS-TEST$=
   FS-TEST-NESTED-PATH FS-TEST-READ-BACK$ s" nested" FS-TEST$=
   FS-TEST-NESTED-PATH FS:REMOVE-FILE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   T-FAILURES 0 FS-TEST= ;


: FS-TEST-RACED-REJECTION ( -- )
   FS-TEST-BASE s" race-link" FS-TEST-RACE-LIVE-BUF FS-TEST-RACE-LIVE-U FS-TEST-PATH!
   FS-TEST-BASE s" race-next" FS-TEST-RACE-NEXT-BUF FS-TEST-RACE-NEXT-U FS-TEST-PATH!
   FS-TEST-IO-PATH FS-TEST-RACE-LIVE FS:MAKE-SYMLINK
   0 FS-TEST-RACE-STOP !  0 FS-TEST-RACE-SWAPS !
   0 FS-TEST-RACE-REJECTED !  0 FS-TEST-RACE-BAD !
   FS-TEST-FREE-FD {: before:n :}
   before 0 >= FS-TEST-TRUE
   ['] FS-TEST-RACE-WORK FS-TEST-RACE-TASK TASK:ACTIVATE
   4000 0 do
      i 1 and 0<> if [: FS-TEST-RACE-LIVE s" x" FS:APPEND-FILE ;] catch
      else [: FS-TEST-RACE-LIVE s" x" FS:WRITE-ALL ;] catch then
      dup E-FS-OPEN = if 1 FS-TEST-RACE-REJECTED +! drop
      else 0<> if 1 FS-TEST-RACE-BAD +! then then
   loop
   1 FS-TEST-RACE-STOP atomic!
   FS-TEST-RACE-TASK TASK:JOIN
   MATCH result
      ok OF 0 FS-TEST= ENDOF
      err OF 0 FS-TEST= ENDOF
   ;MATCH
   FS-TEST-RACE-SWAPS atomic@ 0 > FS-TEST-TRUE
   FS-TEST-RACE-REJECTED @ 0 > FS-TEST-TRUE
   FS-TEST-RACE-BAD @ 0 FS-TEST=
   before FS-TEST-SAME-FD
   FS-TEST-RACE-LIVE FS:REMOVE-FILE ;

package FS-TEST-FIFO
HB-TARGET-WINDOWS? 0= [if]
private

$20 constant OUT-CAP
3 constant F-GETFL

\ The open needs O_NONBLOCK; the write end it answers must not keep it, or a
\ write that fills the FIFO would fail instead of waiting for the reader.
: NONBLOCK ( -- n )
   HB-TARGET-MACOS? if 4 else $800 then ;

create DIR-BUF PATH-CAP allot
create FIFO-BUF PATH-CAP allot
create LINK-BUF PATH-CAP allot
create TOOL-BUF PATH-CAP allot
create OUT-BUF OUT-CAP allot
variable DIR-U
variable FIFO-U
variable LINK-U
variable WRITER
variable VISITS

: DIR$ ( -- str )
   DIR-BUF DIR-U @ >str ;

: FIFO$ ( -- str )
   FIFO-BUF FIFO-U @ >str ;

: LINK$ ( -- str )
   LINK-BUF LINK-U @ >str ;

: PAYLOAD$ ( -- str )
   s" through the fifo" ;

\ A system tool's path, resolved through PATH into TOOL-BUF.
: TOOL ( str -- str )
   TOOL-BUF RESOLVE-EXECUTABLE TOOL-BUF swap >str ;

: MAKE-FIFO ( -- )
   PROC-ARGV-RESET
   FIFO$ PROC-ARGV+
   s" mkfifo" TOOL -1 >FD -1 >FD -1 >FD PROC-RUN-ARGV-IO-RC
   MATCH result
      ok OF drop ENDOF
      err OF drop E-FS-IO throw ENDOF
   ;MATCH ;

: SPAWN-CAT ( fd -- pid )
   {: out:fd :}
   PROC-ARGV-RESET
   FIFO$ PROC-ARGV+
   s" cat" TOOL -1 >FD out -1 >FD PROC-SPAWN-ARGV-IO ;

\ True when the attempt opened the write end, which this closes again.
: OPENED? ( option<fd> -- bool )
   MATCH option
      none OF false ENDOF
      some OF FD>N close true ENDOF
   ;MATCH ;

\ One attempt, keeping in WRITER the write end it opened.
: ATTEMPT ( -- bool )
   FIFO$ FD:TRY-FIFO-WRITER MATCH option
      none OF false ENDOF
      some OF FD>N WRITER ! true ENDOF
   ;MATCH ;

\ A zero-window probe, which reaps a cat that has ended.
: ENDED? ( pid -- bool )
   0 >MS PROCESS:WAIT-BOUNDED MATCH PROCESS:ending
      timeout OF false ENDOF
      exited OF drop true ENDOF
      signaled OF drop true ENDOF
   ;MATCH ;

\ The caller's retry loop: an attempt a millisecond until one opens, false
\ once cat has ended without opening the read end.
: AWAIT-READER ( pid -- bool )
   {: child:pid :}
   begin
      ATTEMPT if true exit then
      child ENDED? if false exit then
      1 >MS TASK:SLEEP
   again ;

: PREDICATES ( -- )
   FIFO$ FS:FIFO? FS-TEST-TRUE
   LINK$ FS:SYMLINK? FS-TEST-TRUE
   LINK$ FS:FIFO? FS-TEST-TRUE
   FS-TEST-BIG-PATH FS:FIFO? FS-TEST-FALSE
   FS-TEST-BASE FS:FIFO? FS-TEST-FALSE
   s" no-such-habu-fs-path-for-stdlib-test" FS:FIFO? FS-TEST-FALSE ;

PROCESS-SYMBOLS
FUNCTION: GETEUID geteuid ( -- u32 ) ;FUNCTION

\ A sandbox root can belong to the non-root test user. On Linux compare
\ the path predicate to the actual mount owner, read via statx.
HB-TARGET-LINUX? [if]
: ROOT-CHECK ( -- )
   S\" /\z" STR:DATA OS-FILE:OPEN-RD {: file:n :}
   file 0 >= FS-TEST-TRUE
   file 0 < if exit then
   file >FD FS-STATX:PERMISSIONS {: _mode:n uid:n _attributes:n :}
   file OS-FILE:CLOSE
   s" /" FS:OWN-DIR? uid GETEUID = if FS-TEST-TRUE else FS-TEST-FALSE then ;
[then]
HB-TARGET-LINUX? 0= [if]
: ROOT-CHECK ( -- )
   GETEUID 0<> if s" /" FS:OWN-DIR? FS-TEST-FALSE then ;
[then]

\ FS:OWN-DIR? rejects symlinks, ordinary files and missing paths; the
\ result for an ordinary directory follows its owner.
create OWNER-STAT 256 allot
: OWNED-DESCRIPTOR ( str bool -- ) {: path:str owned:bool :}
   path FS:>PATHZ OS-FILE:OPEN-RD {: file:n :}
   file 0 >= FS-TEST-TRUE
   file 0 < if exit then
   [: file OWNER-STAT OS-FILE:FSTAT 0= FS-TEST-TRUE
      OWNER-STAT OS-FILE:OWNED-STAT? owned if FS-TEST-TRUE else FS-TEST-FALSE then ;]
   [: file OS-FILE:CLOSE ;] finally ;
: OWNED-DESCRIPTORS ( -- )
   DIR$ true OWNED-DESCRIPTOR
   s" /" dup FS:OWN-DIR? OWNED-DESCRIPTOR ;

: OWN-DIR ( -- )
   DIR$ FS:OWN-DIR? FS-TEST-TRUE
   OWNED-DESCRIPTORS
   FS-TEST-BASE s" own-dir-link" FS-TEST-JOIN$ {: link:str :}
   DIR$ link FS:MAKE-SYMLINK
   link FS:OWN-DIR? FS-TEST-FALSE
   link FS:REMOVE-FILE
   FS-TEST-LINKS-PATH s" abc" FS:WRITE-ALL
   FS-TEST-LINKS-PATH FS:OWN-DIR? FS-TEST-FALSE
   FS-TEST-LINKS-PATH FS:REMOVE-FILE
   s" no-such-habu-fs-path-for-stdlib-test" FS:OWN-DIR? FS-TEST-FALSE
   ROOT-CHECK ;

: NO-READER ( -- )
   FS-TEST-FREE-FD {: before:n :}
   FIFO$ FD:TRY-FIFO-WRITER OPENED? FS-TEST-FALSE
   before FS-TEST-SAME-FD ;

: REJECTIONS ( -- )
   T-RESET
   [: FS-TEST-BIG-PATH FD:TRY-FIFO-WRITER OPENED? drop ;] E-FS-OPEN TTHROWSQ
   [: s" no-such-habu-fs-path-for-stdlib-test" FD:TRY-FIFO-WRITER OPENED? drop ;]
   E-FS-OPEN TTHROWSQ
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: FIFO$ v FS:READ-FILE+ drop ;] E-FS-STAT TTHROWSQ
   FIFO$ s" a regular file" s" a FIFO" FS-TEST-IRREGULAR
   [: FIFO$ [: FS-TEST-SKIP ;] FS:WALK-FILES ;] E-FS-STAT TTHROWSQ
   FIFO$ s" a regular file or a directory" s" a FIFO" FS-TEST-IRREGULAR
   v VEC:DELETE
   T-FAILURES 0 FS-TEST= ;

\ Everything cat printed: the payload, then end of file.
: OUTPUT ( fd -- )
   OUT-BUF PAYLOAD$ STR:LEN 1+ SPAN:MAKE FD:READ-EXACT MATCH FD:fill
      full OF false FS-TEST-TRUE ENDOF
      eof OF PAYLOAD$ STR:LEN FS-TEST= ENDOF
   ;MATCH
   OUT-BUF PAYLOAD$ STR:LEN >str PAYLOAD$ FS-TEST$= ;

: REAP ( pid -- )
   PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 FS-TEST= ;

: READER ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w SPAWN-CAT {: child:pid :}
   w FD>N close
   child AWAIT-READER {: opened:bool :}
   opened FS-TEST-TRUE
   opened if
      WRITER @ F-GETFL 0 fcntl NONBLOCK and 0 FS-TEST=
      WRITER @ >FD PAYLOAD$ FD:WRITE-FULL
      WRITER @ close
      child REAP
      r OUTPUT
   then
   r FD>N close ;

: VISIT ( str -- )
   drop VISITS @ 1 + VISITS ! ;

: WALK-DIR ( -- )
   0 VISITS !
   DIR$ [: VISIT ;] FS:WALK-FILES
   VISITS @ 0 FS-TEST= ;

public

: RUN ( -- )
   FS-TEST-BASE s" fifo-dir" DIR-BUF DIR-U FS-TEST-PATH!
   DIR$ s" fifo" FIFO-BUF FIFO-U FS-TEST-PATH!
   DIR$ s" fifo-link" LINK-BUF LINK-U FS-TEST-PATH!
   DIR$ FS:MAKE-DIR
   DIR$ FS:CLEANUP-TREE+
   MAKE-FIFO
   FIFO$ LINK$ FS:MAKE-SYMLINK
   WALK-DIR
   PREDICATES
   OWN-DIR
   NO-READER
   REJECTIONS
   READER ;
[then]
HB-TARGET-WINDOWS? [if]
public
: RUN ( -- ) ;
[then]

;package

: FS-TEST-MAIN ( -- )
   FS-TEST-SETUP
   FS-TEST-NESTER-INIT
   FS-TEST-PREPARE-FIXTURE
   FS-TEST-TRY-STAT
   FS-TEST-PATHS
   FS-TEST-OS-PATH-CAP
   FS-TEST-FILE-DIR
   FS-TEST-EXECUTABLE
   FS-TEST-FILE-SIZE
   FS-TEST-FILE-META
   FS-TEST-BASENAME
   FS-TEST-JOIN
   FS-TEST-JOIN-DEVICE
   FS-TEST-WALK
   FS-TEST-WALK-GONE
   FS-TEST-PATH-CAP-EDGE
   FS-TEST-DEEP-TREE
   FS-TEST-WALK-SECOND
   FS-TEST-WALK-PARALLEL
   FS-TEST-WALK-THROW-CLOSES
   FS-TEST-IO
   FS-TEST-READ-AT
   FS-TEST-FD-STAT
   FS-TEST-FD-LINKS
   FS-TEST-READ-SIZED-FAIL
   FS-TEST-READ-SIZED-CHANGED
   FS-TEST-READ-TO-END
   FS-TEST-READ-FILE
   FS-TEST-READ-GROWING
   FS-TEST-READ-NESTED
   FS-TEST-READ-AT-NESTED
   FS-TEST-STAGE-NESTED
   FS-TEST-READ-PROC
   FS-TEST-READ-SYSFS
   FS-TEST-PARALLEL
   FS-TEST-RACED-REJECTION
   FS-TEST-FIFO:RUN
   FS-TEST-THROWS
   FS-TEST-CLEANUP
   FS-TEST-REPORT ;

FS-TEST-MAIN
