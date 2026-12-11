\ fs-cause-test.f - real filesystem failures through the public FS load path.
\ Run: bin/hb --load src/lib/fs-cause-test.f

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/string-option.f
require src/lib/reason.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fs-anchored.f
require src/lib/task.f
require src/lib/test/wait.f
require src/lib/adt/result.f

package FS-CAUSE-TEST

22 constant DARWIN-EINVAL
\ A plain code no FS word throws.
9 constant FILL-CODE

create ROOT-BUF PATH-CAP allot
create PATH-BUF PATH-CAP allot
create SUB-BUF PATH-CAP allot
create READ-BUF 16 allot
300 constant LONG-U                 \ one name component past NAME_MAX, 255
create LONG-NAME LONG-U allot
variable ROOT-U
variable BARRIER
variable CAUSE-A
variable CAUSE-B
variable CAUSE-A-LATE
variable CAUSE-B-LATE
variable BAD-CODE
TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;
: PATH ( str -- str )
   ROOT$ swap PATH-BUF FS:JOIN-PATH PATH-BUF swap >str ;
: SETUP ( -- )
   s" habu-fs-cause" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA ROOT-BUF made STR:LEN BYTE-COPY made STR:LEN ROOT-U !
   LONG-U 0 do [char] x LONG-NAME i + c! loop
   s" file" PATH s" a" FS:WRITE-ALL
   s" dir" PATH FS:MAKE-DIR
   s" loop" s" loop" PATH FS:MAKE-SYMLINK ;

: MISSING ( -- ) s" missing" PATH READ-BUF 16 FS:READ-ALL drop ;
: INTERMEDIATE ( -- ) s" file/child" PATH READ-BUF 16 FS:READ-ALL drop ;
: LOOPED ( -- ) s" loop" PATH READ-BUF 16 FS:READ-ALL drop ;
: TOO-LONG ( -- ) LONG-NAME LONG-U >str PATH READ-BUF 16 FS:READ-ALL drop ;
: TOO-LONG-WRITE ( -- ) LONG-NAME LONG-U >str PATH s" a" FS:WRITE-ALL ;
: JOIN ( str str -- str ) SUB-BUF FS:JOIN-PATH SUB-BUF swap >str ;
: LONG$ ( -- str ) LONG-NAME LONG-U >str ;
: READ-PATH ( str -- ) READ-BUF 16 FS:READ-ALL drop ;
: LONG-IN ( str -- str ) LONG$ JOIN PATH ;
: LONG-UNDER ( str -- ) LONG-IN READ-PATH ;
: LONG-FIRST ( -- ) LONG$ s" missing" JOIN READ-PATH ;
: LINK-LONG ( -- )
   s" dir" LONG-IN ROOT$ s" missing" JOIN swap FS:MAKE-LINK ;
: NO-ROOM ( -- ) s" file" PATH READ-BUF 0 FS:READ-ALL drop ;
: DENIED ( -- ) s" dir/child" PATH READ-BUF 16 FS:READ-ALL drop ;
: BAD-PATH ( -- ) LONG-NAME PATH-CAP 1 + >str FS:>PATHZ drop ;
: DIR-WRITE ( -- ) s" dir" PATH s" a" FS:WRITE-ALL ;
: IGNORE-ENTRY ( str -- ) drop ;
: REGULAR-LIST ( -- ) s" file" PATH [: IGNORE-ENTRY ;] FS-LIST:EACH ;
: MISSING-LIST ( -- ) s" missing" PATH [: IGNORE-ENTRY ;] FS-LIST:EACH ;
: MISSING-STAT ( -- ) s" missing" PATH FS:STAT-MODE drop ;
: MISSING-LSTAT ( -- ) s" missing" PATH FS:TRY-LSTAT drop ;
: LINK-DIR ( -- ) ROOT$ s" link" PATH FS:MAKE-LINK ;
: CALLBACK-FAIL ( str -- ) drop MISSING ;
: CALLBACK-LIST ( -- ) ROOT$ [: CALLBACK-FAIL ;] FS-LIST:EACH ;

\ Both tasks hold a different failed open across the same barrier. Neither
\ side may change the other's task-local cause while the calls overlap.
: A-BODY ( -- )
   [: MISSING ;] catch E-FS-OPEN <> if 1 BAD-CODE atomic-add drop then
   FS:ERRNO CAUSE-A !
   1 BARRIER atomic-add drop
   BARRIER 2 WORKER-B TEST-WAIT:FOR-CELL
   FS:ERRNO CAUSE-A-LATE !
   0 TASK:RETURN ;

: B-BODY ( -- )
   [: s" AGENTS.md/child" READ-BUF 16 FS:READ-ALL drop ;] catch
   E-FS-OPEN <> if 1 BAD-CODE atomic-add drop then
   FS:ERRNO CAUSE-B !
   1 BARRIER atomic-add drop
   BARRIER 2 WORKER-A TEST-WAIT:FOR-CELL
   FS:ERRNO CAUSE-B-LATE !
   0 TASK:RETURN ;

: JOIN-OK ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

: CHECK-TASKS ( -- )
   0 BARRIER ! 0 BAD-CODE !
   ['] A-BODY WORKER-A TASK:ACTIVATE
   ['] B-BODY WORKER-B TASK:ACTIVATE
   WORKER-A JOIN-OK WORKER-B JOIN-OK
   BAD-CODE @ 0 T=
   CAUSE-A @ FS:ENOENT T=
   CAUSE-A-LATE @ FS:ENOENT T=
   CAUSE-B @ FS:ENOTDIR T=
   CAUSE-B-LATE @ FS:ENOTDIR T= ;

\ Windows has no mode bits that deny a directory's owner, so no open there is
\ EACCES by a mode.
HB-TARGET-WINDOWS? 0= [if]
: CHECK-DENIED ( -- )
   s" dir" PATH FS:>PATHZ 0 chmod 0 T=
   [: DENIED ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:EACCES T=
   s" dir" PATH FS:>PATHZ 448 chmod 0 T=
   [: MISSING ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T= ;
[then]
HB-TARGET-WINDOWS? [if]
: CHECK-DENIED ( -- ) ;
[then]

: CHECK-OS ( -- )
   [: MISSING ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   s" file" PATH FS:EXISTS? TTRUE  FS:ERRNO 0 T=
   [: MISSING-STAT ;] E-FS-STAT TTHROWSQ  FS:ERRNO FS:ENOENT T=
   MISSING-LSTAT FS:ERRNO FS:ENOENT T=
   s" missing" PATH FS:EXISTS? TFALSE  FS:ERRNO FS:ENOENT T=
   [: MISSING-LIST ;] E-FS-LIST-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   [: INTERMEDIATE ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOTDIR T=
   [: LOOPED ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ELOOP T=
   [: TOO-LONG ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENAMETOOLONG T=
   [: TOO-LONG-WRITE ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENAMETOOLONG T=
   CHECK-DENIED
   [: BAD-PATH ;] E-FS-PATH TTHROWSQ  FS:ERRNO 0 T=
   [: MISSING ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   [: NO-ROOM ;] E-FS-CAPACITY TTHROWSQ  FS:ERRNO 0 T=
   [: MISSING ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   [: REGULAR-LIST ;] E-FS-LIST-READ TTHROWSQ
   \ getdirentries64 rejects a regular fd with EINVAL on Darwin; Linux's
   \ getdents64 reports ENOTDIR.
   HB-TARGET-MACOS? if
      FS:ERRNO DARWIN-EINVAL T=
   else
      FS:ERRNO FS:ENOTDIR T=
   then
   [: CALLBACK-LIST ;] E-FS-OPEN TTHROWSQ
   FS:ERRNO FS:ENOENT T=
   [: LINK-DIR ;] E-FS-IO TTHROWSQ  FS:ERRNO FS:EPERM T= ;

\ The host's text for a real open failure's errno, the same on macOS and glibc.
: CHECK-TEXT ( -- )
   [: MISSING ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   FS:ERRNO FS:ERRNO$ s" No such file or directory" T$=
   FS:ERRNO FS:ENOENT T=
   100000 FS:ERRNO$ s" Unknown error" STR:STARTS-WITH? TTRUE ;

\ A failed open's text names the path and the host's reason; a directory
\ written as a file is not a regular file, with no cause.
: CHECK-REASON ( -- )
   [: MISSING ;] E-FS-OPEN TTHROWSQ
   E-FS-OPEN REASON:TEXT$ {: t:str :}
   t s" missing" PATH STR:CONTAINS? TTRUE
   t FS:ENOENT FS:ERRNO$ STR:CONTAINS? TTRUE
   [: DIR-WRITE ;] E-FS-OPEN TTHROWSQ
   E-FS-OPEN REASON:TEXT$ s" not a regular file" STR:CONTAINS? TTRUE
   FS:ERRNO 0 T= ;

: RO-WRITE ( -- ) s" ro/target" PATH s" a" FS:ATOMIC-WRITE-FILE ;
: SELF-COPY ( -- ) s" file" PATH {: f:str :} f f FS:COPY-FILE-STREAM ;

: ONE-NEW ( n -- str str ) drop s" new" s" a" ;
: RO-CREATE ( -- )
   s" ro" PATH 1 [: ONE-NEW ;] FS:ATOMIC-CREATE-FILES 2drop ;
: FILL-THROW ( str -- ) drop s" fill stated" FILL-CODE REASON:THROW ;
: STAGED-THROW ( -- )
   s" file" PATH [: FILL-THROW ;] FS:REPLACE-STAGED ;

\ The text of the newest E-FS-OPEN names the realpath of `ro` and EACCES.
: DENIED-RO ( -- )
   FS:ERRNO FS:EACCES T=
   E-FS-OPEN REASON:TEXT$ {: t:str :}
   t s" ro" PATH FS:ATOMIC-TARGET STR:CONTAINS? TTRUE
   t FS:EACCES FS:ERRNO$ STR:CONTAINS? TTRUE ;

\ Windows has no mode bits that close a directory to writes.
HB-TARGET-WINDOWS? 0= [if]
: CHECK-DENIED-RO ( -- )
   s" ro" PATH FS:>PATHZ 365 chmod 0 T=
   [: RO-WRITE ;] E-FS-OPEN TTHROWSQ  DENIED-RO
   [: RO-CREATE ;] E-FS-OPEN TTHROWSQ  DENIED-RO
   s" ro" PATH FS:>PATHZ 448 chmod 0 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: CHECK-DENIED-RO ( -- ) ;
[then]

\ A cleanup route throws its code on with its text: an atomic write or create
\ names the realpath of a directory closed to writes; a copy onto itself, the
\ rule; a staged replacement, the text its fill stated.
: CHECK-CLEANUP-REASON ( -- )
   s" ro" PATH FS:MAKE-DIR
   CHECK-DENIED-RO
   [: STAGED-THROW ;] FILL-CODE TTHROWSQ
   FILL-CODE REASON:TEXT$ s" fill stated" T$=
   [: SELF-COPY ;] E-FS-OPEN TTHROWSQ
   E-FS-OPEN REASON:TEXT$ s" cannot copy a file onto itself" STR:CONTAINS? TTRUE ;

\ A name past NAME_MAX: an earlier component's failure comes first, as
\ Linux walks the path in order; a rename under a directory checks it too.
: CHECK-LONG ( -- )
   [: s" missing" LONG-UNDER ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOENT T=
   [: s" file" LONG-UNDER ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENOTDIR T=
   [: LONG-FIRST ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ENAMETOOLONG T=
   [: s" loop" LONG-UNDER ;] E-FS-OPEN TTHROWSQ  FS:ERRNO FS:ELOOP T=
   [: LINK-LONG ;] E-FS-IO TTHROWSQ  FS:ERRNO FS:ENOENT T=
   ROOT$ FS:OPEN-DIR {: d:fd :}
   d s" file" d LONG$ FS:TRY-RENAME-NEW-AT TFALSE
   FS:ERRNO FS:ENAMETOOLONG T=
   d FS:CLOSE-DIR ;

\ FS:FAILED? holds for each code a failed host call throws and for no other.
: CHECK-FAILED ( -- )
   E-FS-OPEN FS:FAILED? TTRUE  E-FS-STAT FS:FAILED? TTRUE
   E-FS-DIR FS:FAILED? TTRUE  E-FS-IO FS:FAILED? TTRUE
   E-FS-SYNC FS:FAILED? TTRUE  E-FS-LIST-OPEN FS:FAILED? TTRUE
   E-FS-LIST-READ FS:FAILED? TTRUE
   E-FS-PATH FS:FAILED? TFALSE  E-FS-CAPACITY FS:FAILED? TFALSE
   FILL-CODE FS:FAILED? TFALSE ;

public
: MAIN ( -- )
   SETUP CHECK-OS CHECK-LONG CHECK-TEXT CHECK-REASON CHECK-CLEANUP-REASON
   CHECK-FAILED
   CHECK-TASKS
   ROOT$ FS:REMOVE-TREE
   T-REPORT s" fs-cause-test: ok" type cr ;
;package

FS-CAUSE-TEST:MAIN
