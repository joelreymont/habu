\ db-commit-notice-test.f - DB:AWAIT-COMMIT in DB:WAKE-ON-COMMIT scopes on
\ a store in a fresh private directory: a scope that never calls it opens no
\ inotify instance; the first call opens one and answers true at once; 0
\ then looks once and answers false with no commit; a deadline passes and
\ answers false; another process's commit ends a wait with no deadline, and
\ the waiter reads its value; a write that publishes nothing answers false;
\ the task's own commit answers true, once; and the scope's end closes the
\ instance. A halt ends a wait with no deadline, the scope's end closing
\ its instance. On a store whose directory does not exist the first call is
\ E-STORE-FILE and leaves no descriptor open, and once the directory is
\ made the next call opens. Then, on a store that no database has read, so
\ that nothing holds its directory and the kernel drops the watch at its
\ removal, the directory removed makes a wait with no deadline and the next
\ call E-STORE-FILE, and so it does with the queue filled past
\ max_queued_events first. A store's directory moved makes the next call
\ and the one after E-STORE-FILE. On a store whose root is named root.native,
\ files renamed into its directory answer false: the lock file, by a first
\ writer that commits nothing, a file of each name nearest the root's, and
\ names that fill more than one read; a commit among those answers true,
\ once, and so does one whose event a queue full of other names lost. A
\ store collected into each of its pairs in turn answers true to a commit
\ there. The other process is this file run with `commit DIR`, as the
\ boundary under test is the process's.
\ spec/DbCommitNotice.tla models the wait these cases run.
\ Run: bin/hb --load src/lib/db-commit-notice-test.f
HB-TARGET-LINUX? ?TARGET
require src/lib/db.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/time.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/test/wait.f
require src/os/script-argv.f

package DB-COMMIT-NOTICE-TEST
private
TYPED-VARIABLE STORE DB:database
TYPED-VARIABLE UNREAD DB:database
TYPED-VARIABLE ABSENT DB:database
TYPED-VARIABLE FULL DB:database
TYPED-VARIABLE MOVING DB:database
TYPED-VARIABLE NAMED DB:database
TYPED-VARIABLE PAIRED DB:database
create RAW DB:HANDLE-BYTES allot
create DIR PATH-CAP allot
variable DIR-U
create STORE-AT PATH-CAP allot
variable STORE-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create FD-AT PATH-CAP allot
create LINK PATH-CAP allot
create OUT-AT PATH-CAP allot
variable OUT-U
create IN-AT PATH-CAP allot
variable IN-U
create LIMIT-TEXT 32 allot
variable ALL-FDS
variable INOTIFY-FDS
variable SCOPED
variable PARKING
\ The key every write puts its value at, and the value the other process
\ commits.
-1 constant KEY
4242 constant THEIRS
\ The deadline case's window.
50 constant WINDOW
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: STORE$ ( -- str ) STORE-AT STORE-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: OUT$ ( -- str ) OUT-AT OUT-U @ >str ;
: IN$ ( -- str ) IN-AT IN-U @ >str ;
: SELF$ ( -- str ) s" src/lib/db-commit-notice-test.f" ;
: CHECK ( bool -- ) 0= if -1 throw then ;
\ The store's paths in its directory.
: AT-STORE ( str -- ) {: dir:str :}
   dir s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   dir s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
\ The store's directory, named in DIR, made or not.
: STORE-IN ( str -- ) {: name:str :}
   DIR$ name STORE-AT FS:JOIN-PATH STORE-U !  STORE$ AT-STORE ;
\ A fresh private directory, and in it the store's directory.
: SETUP ( -- )
   s" hb-db-commit-notice" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   s" store" STORE-IN  STORE$ FS:MAKE-DIR ;
: INIT ( -- )
   PATHS DB:CREATE-STORE
   [: KEY 0 DB:PUT ;]
   DB:WITH-TRANSACTION DB:CLOSE ;
: PUT-VALUE ( n ^DB:session -- )
   [: KEY swap DB:PUT ;] DB:UPDATE ;
: READ-VALUE ( ^DB:session -- n )
   [: KEY DB:GET CHECK ;] DB:SNAPSHOT ;

\ A descriptor of this process's, counted, and counted as an inotify
\ instance when its link says so; one closed since the listing is neither.
: FD-ENTRY ( str -- ) {: name:str :}
   s" /proc/self/fd" name FD-AT FS:JOIN-PATH {: n:n :}
   0 [: drop FD-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
   {: code:n :}
   code 0<> if drop exit then
   1 ALL-FDS +!
   LINK swap >str s" anon_inode:inotify" STR:= if 1 INOTIFY-FDS +! then ;
: COUNT-FDS ( -- )
   0 ALL-FDS !  0 INOTIFY-FDS !  s" /proc/self/fd" [: FD-ENTRY ;] FS-LIST:EACH ;
\ This process's descriptors, and its inotify instances.
: FDS ( -- n ) COUNT-FDS ALL-FDS @ ;
: INOTIFIES ( -- n ) COUNT-FDS INOTIFY-FDS @ ;

\ The other process, committing THEIRS to the store.
: COMMITTER ( -- pid )
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG SELF$ PROCESS:ARG s" --" PROCESS:ARG
   s" commit" PROCESS:ARG STORE$ PROCESS:ARG
   PROCESS:SPAWN ;
: REAPED ( pid -- ) PROCESS:WAIT PROCESS:STATUS>RC RC>N 0= CHECK ;

: QUIET ( ^DB:session ^DB:waker -- ) 2drop INOTIFIES SCOPED ! ;
: NEVER-CALLED ( -- )
   INOTIFIES {: before:n :}
   STORE [: dup ['] QUIET DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   SCOPED @ before = CHECK  INOTIFIES before = CHECK
   s" a scope that never calls AWAIT-COMMIT opens no inotify instance" type cr ;

: WAITS ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   INOTIFIES {: before:n :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   INOTIFIES before 1+ = CHECK
   s" the first call opens an inotify instance and answers true" type cr
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   s" 0 looks once and answers false with no commit" type cr
   TIME:MONO-NS {: began:n :}
   w WINDOW >MS DB:AWAIT-COMMIT 0= CHECK
   began TIME:ELAPSED-MS WINDOW >= CHECK
   s" a deadline passes and answers false" type cr
   COMMITTER {: pid :}
   w TIME:FOREVER DB:AWAIT-COMMIT CHECK
   st READ-VALUE THEIRS = CHECK
   pid REAPED
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   s" another process's commit ends a wait with no deadline, its value read" type cr
   st [: ;] DB:UPDATE
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   s" a write that publishes nothing answers false" type cr
   7 st PUT-VALUE
   w 0 >MS DB:AWAIT-COMMIT CHECK
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   s" the task's own commit answers true once" type cr ;
: OPENED ( -- )
   INOTIFIES {: before:n :}
   STORE [: dup ['] WAITS DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   INOTIFIES before = CHECK
   s" the scope's end closes its inotify instance" type cr ;

\ The task's scope, its notice open, waiting with no deadline.
: PARKED ( ^DB:session ^DB:waker -- ) nip {: w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK  1 PARKING !
   w TIME:FOREVER DB:AWAIT-COMMIT drop ;
: PARKER ( -- )
   STORE [: dup ['] PARKED DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   0 TASK:RETURN ;
: HALTS ( -- )
   INOTIFIES {: before:n :}
   0 PARKING !  TEST-WAIT:WAIT-BLOCKED {: blocked:n :}
   1048576 TASK:NEW {: task:^n :}
   ['] PARKER task TASK:ACTIVATE
   PARKING 1 task TEST-WAIT:FOR-CELL
   blocked 1+ task TEST-WAIT:FOR-WAIT-BLOCKED
   task TASK:HALT
   task TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF E-TASK-NO-RESULT = ENDOF
   ;MATCH CHECK
   task TASK:FREE
   INOTIFIES before = CHECK
   s" a halt ends a wait with no deadline, the scope's end closing its instance" type cr ;

: FAILS ( ^DB:session ^DB:waker -- ) nip {: w:^ :}
   FDS {: before:n :}
   [: w 0 >MS DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   FDS before = CHECK
   s" a store's directory that does not exist is E-STORE-FILE, leaving no descriptor open" type cr
   STORE$ FS:MAKE-DIR
   w 0 >MS DB:AWAIT-COMMIT CHECK
   s" a failed open is retried" type cr ;
: FAILED ( -- )
   s" absent" STORE-IN  PATHS ABSENT DB:CONFIGURE
   ABSENT [: dup ['] FAILS DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;

\ A database that has read keeps its pages file mapped, which holds the
\ directory, and the kernel drops a watch only once nothing does.
: GONE ( ^DB:session ^DB:waker -- ) nip {: w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   STORE$ FS:REMOVE-TREE
   [: w TIME:FOREVER DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   [: w 0 >MS DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   s" an unread store's directory removed is E-STORE-FILE, then again" type cr ;
: REMOVED ( -- )
   s" unread" STORE-IN  STORE$ FS:MAKE-DIR
   RAW ['] INIT DB:WITH-HANDLE
   PATHS UNREAD DB:CONFIGURE
   UNREAD [: dup ['] GONE DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;

\ The most events an inotify instance queues, fixed when it opens.
: LIMIT ( -- n )
   s" /proc/sys/fs/inotify/max_queued_events"
   LIMIT-TEXT 32 FS:READ-ALL {: u:n :}
   LIMIT-TEXT u >str STR:TRIM STR:>NUMBER? MATCH option
      none OF false CHECK 0 ENDOF
      some OF ENDOF
   ;MATCH ;
\ The file at OUT$ renamed onto name in the store's directory and out again.
: THROUGH ( str -- )
   STORE$ swap IN-AT FS:JOIN-PATH IN-U !
   OUT$ IN$ FS:RENAME-FILE  IN$ OUT$ FS:RENAME-FILE ;
\ Queues n IN-MOVED-TO events, onto name and other in turn: the kernel merges
\ an event equal in mask and name to the one queued before it.
: FLOOD-AS ( n str -- ) {: name:str :}
   DIR$ s" other" OUT-AT FS:JOIN-PATH OUT-U !
   OUT$ s" x" FS:WRITE-ALL
   0 ?do i 1 and 0= if name else s" other" then THROUGH loop ;
: FLOOD ( n -- ) s" another" FLOOD-AS ;
\ At a full queue the kernel queues its overflow marker in place of the
\ IN-IGNORED the directory's removal brings.
: FLOODS ( ^DB:session ^DB:waker -- ) nip {: w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   LIMIT 1+ FLOOD
   STORE$ FS:REMOVE-TREE
   [: w TIME:FOREVER DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   [: w 0 >MS DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   s" an unread store's directory removed at a full queue is E-STORE-FILE, then again" type cr ;
: OVERFLOWED ( -- )
   s" full" STORE-IN  STORE$ FS:MAKE-DIR
   RAW ['] INIT DB:WITH-HANDLE
   PATHS FULL DB:CONFIGURE
   FULL [: dup ['] FLOODS DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;

\ The watch follows the directory, while commits name its old path.
: MOVES ( ^DB:session ^DB:waker -- ) nip {: w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   DIR$ s" moved" OUT-AT FS:JOIN-PATH OUT-U !
   STORE$ OUT$ FS:RENAME-FILE
   [: w 0 >MS DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   [: w 0 >MS DB:AWAIT-COMMIT drop ;] catch DB:E-STORE-FILE = CHECK
   s" a store's directory moved is E-STORE-FILE, then again" type cr ;
: MOVED ( -- )
   s" moving" STORE-IN  STORE$ FS:MAKE-DIR
   RAW ['] INIT DB:WITH-HANDLE
   PATHS MOVING DB:CONFIGURE
   MOVING [: dup ['] MOVES DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;

: HEARD ( ^DB:waker -- ) {: w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK  w 0 >MS DB:AWAIT-COMMIT 0= CHECK ;
\ The most a name holds; an event of it takes 272 bytes of a 4096-byte read.
255 constant LONGEST
create LONG LONGEST allot
: LONG$ ( -- str ) LONG LONGEST >str ;
: LONG-FLOOD ( -- )
   LONGEST 0 do [char] n LONG i + c! loop
   s" root.native" {: root:str :} root STR:DATA LONG root STR:LEN BYTE-COPY
   120 LONG$ FLOOD-AS ;
\ Names that begin the root's, or that it or a pair's root begins.
: NEAR-NAMES ( -- )
   1 s" root" FLOOD-AS  1 s" root.nativ" FLOOD-AS
   1 s" root.native-lock" FLOOD-AS  1 s" root.native-1.root" FLOOD-AS
   1 s" root.native.native-1.pages" FLOOD-AS  1 s" root.native.native-1.roo" FLOOD-AS
   1 s" root.native.native-2.roots" FLOOD-AS  1 s" root.native.native-3.root" FLOOD-AS ;
: NAMES ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   st [: ;] DB:UPDATE
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   s" a first writer's lock file answers false" type cr
   NEAR-NAMES
   w WINDOW >MS DB:AWAIT-COMMIT 0= CHECK
   s" names that are nearly the root's answer false" type cr
   LONG-FLOOD
   w 0 >MS DB:AWAIT-COMMIT 0= CHECK
   LONG-FLOOD  7 st PUT-VALUE  LONG-FLOOD
   w HEARD
   s" a commit among names that fill several reads answers true once" type cr
   LIMIT 1+ FLOOD  8 st PUT-VALUE
   w HEARD
   s" a commit whose event a full queue lost answers true once" type cr ;
: NAMED-ROOT ( -- )
   s" named" STORE-IN  STORE$ FS:MAKE-DIR
   STORE$ s" root.native" ROOT-AT FS:JOIN-PATH ROOT-U !
   RAW ['] INIT DB:WITH-HANDLE
   PATHS NAMED DB:CONFIGURE
   NAMED [: dup ['] NAMES DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;

1048576 constant BIG
BIG BUFFER: BODY
\ Whether the pair whose root is name holds the store, the file at old gone.
: PAIR? ( str str -- bool ) {: name:str old:str :}
   STORE$ name IN-AT FS:JOIN-PATH IN-U !  STORE$ old OUT-AT FS:JOIN-PATH OUT-U !
   IN$ FS:EXISTS? OUT$ FS:EXISTS? 0= and ;
\ Leaves more dead than live, past the 1024 pages a collection walks from.
: WASTE ( ^DB:session -- ) {: st:^ :}
   3 0 do st [: 1 41 BODY BIG >str DB:PUT-BODY ;] DB:UPDATE loop
   st [: 1 DB:DELETE CHECK ;] DB:UPDATE ;
: COLLECT ( ^DB:session str str -- ) {: st:^ name:str old:str :}
   st WASTE
   PAIRED DB:REQUEST-GC  PAIRED DB:START-GC
   [: [: name old PAIR? ;] TEST-WAIT:POLL ;] [: PAIRED DB:STOP-GC ;] finally ;
: PAIRS ( ^DB:session ^DB:waker -- ) {: st:^ w:^ :}
   w 0 >MS DB:AWAIT-COMMIT CHECK
   st s" root.native-1.root" s" pages" COLLECT
   w 0 >MS DB:AWAIT-COMMIT CHECK
   8 st PUT-VALUE  w HEARD
   st s" root.native-2.root" s" root.native-1.root" COLLECT
   w 0 >MS DB:AWAIT-COMMIT CHECK
   9 st PUT-VALUE  w HEARD
   s" a commit to either pair of a collected store answers true once" type cr ;
: COLLECTED ( -- )
   s" paired" STORE-IN  STORE$ FS:MAKE-DIR
   RAW ['] INIT DB:WITH-HANDLE
   PATHS PAIRED DB:CONFIGURE
   PAIRED [: dup ['] PAIRS DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION ;
: CASES ( -- )
   RAW ['] INIT DB:WITH-HANDLE
   PATHS STORE DB:CONFIGURE
   NEVER-CALLED OPENED HALTS FAILED REMOVED OVERFLOWED MOVED
   NAMED-ROOT COLLECTED ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
\ `commit DIR`: THEIRS committed to the store in DIR.
: COMMIT-MAIN ( -- )
   1 SCRIPT-ARGV$ AT-STORE
   PATHS STORE DB:CONFIGURE
   STORE [: THEIRS swap PUT-VALUE ;] DB:WITH-SESSION ;
: MAIN ( -- )
   SCRIPT-ARGC 0= if RUN exit then
   0 SCRIPT-ARGV$ s" commit" STR:= if COMMIT-MAIN exit then
   s" db-commit-notice-test: no argument, or commit DIR" type cr -1 throw ;
MAIN
;package
