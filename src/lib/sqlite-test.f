\ sqlite-test.f - package SQLITE on database files under the test's own
\ temporary directory.
\ Run: bin/hb --load src/lib/sqlite-test.f
\ Failure modes: a bound value reads back as another kind or loses bytes;
\ CHANGES or LAST-ROWID miss an insert; EXEC runs only a text's first
\ statement; a transaction keeps a failed body's rows, swallows its throw or
\ stays open; WITH-READ holds off a writer; a throw in a statement's scope
\ leaves the statement live, so CLOSE rejects; a malformed file, a full
\ database, a full disk while SQLite sizes a WAL database's -shm or a held
\ lock is thrown as another class; OPEN-READ follows a symlink, or writes.
\ A failure writes to fd 2, or its throw lacks SQLite's message and extended
\ code; a reused statement keeps a failed step's error; a write that fails as it finishes, a RETURNING insert's or a COMMIT's, is dropped;
\ a body hands back another scope's statement unnoticed; a text with a NUL or
\ two statements runs in part; OPEN follows a symlink; an empty bind reads
\ back NULL, an empty column reads back with a NULL base, or a bound buffer
\ is read when the statement steps.
\ This file is its own child: `-- shm-full PATH` reads PATH, a WAL database,
\ and exits 0 when the read throws E-FULL. The test runs it under strace,
\ which fails every write to the -shm with ENOSPC, as a full disk would:
\ Linux only, and with no strace on PATH that case fails.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs-mutate.f
require src/lib/test/stderr.f
require src/lib/ffi-abi.f
require src/lib/reason.f
require src/lib/sqlite.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/error.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-env.f

package SQLITE-TEST

create ROOT PATH-CAP allot
variable ROOT-U
create MAIN-PATH PATH-CAP allot
create LINK-PATH PATH-CAP allot
create SIDE-PATH PATH-CAP allot
create LOG-PATH PATH-CAP allot
4096 constant LOG-CAP
create LOG-BUF LOG-CAP allot
create HELD 3 allot
create SHM-PATH PATH-CAP allot
create STRACE-AT PATH-CAP allot
variable STRACE-U

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

: SETUP ( -- )
   s" hb-sqlite" FS:MKTEMP-DIR {: path:str :}
   path STR:DATA ROOT path STR:LEN BYTE-COPY
   path STR:LEN ROOT-U ! ;

: AT ( str ^u8 -- str )
   {: name:str buf:^ :}
   ROOT$ name buf FS:JOIN-PATH {: u:n :}
   buf u >str ;

: MAIN$ ( -- str ) s" main.db" MAIN-PATH AT ;
: LINK$ ( -- str ) s" link.db" LINK-PATH AT ;
: LOG$ ( -- str ) s" log.txt" LOG-PATH AT ;
: HELD$ ( -- str ) HELD 3 >str ;

\ A blob with a 0 byte inside: its length crosses the FFI, never a NUL.
: BLOB$ ( -- str ) S\" a\x00b\xff" ;

: GARBAGE$ ( -- str )
   s" plain text where SQLite expects its header" ;

\ The answer of a one-row, one-column query.
: COUNT ( SQLITE:connection str -- n )
   [: SQLITE:STEP TTRUE 0 SQLITE:COL-INT swap ;] SQLITE:WITH-STATEMENT ;

\ ---- 1: binds, columns, CHANGES, LAST-ROWID --------------------------------

: BIND-ROW ( SQLITE:statement -- SQLITE:statement )
   42 1 SQLITE:BIND-INT
   s" text" 2 SQLITE:BIND-TEXT
   BLOB$ 3 SQLITE:BIND-BLOB
   4 SQLITE:BIND-NULL
   SQLITE:STEP TFALSE ;

: READ-ROW ( SQLITE:statement -- SQLITE:statement )
   SQLITE:STEP TTRUE
   0 SQLITE:COL-INT 42 T=
   1 SQLITE:COL-TEXT s" text" T$=
   2 SQLITE:COL-BLOB BLOB$ T$=
   3 SQLITE:COL-NULL? TTRUE
   0 SQLITE:COL-NULL? TFALSE
   SQLITE:STEP TFALSE ;

\ Row 40 comes first, so the bound insert's rowid is 41, which no count equals.
: ROUND-TRIP ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" CREATE TABLE t (i INTEGER, s TEXT, b BLOB, z)" SQLITE:EXEC
   c s" INSERT INTO t (rowid, i) VALUES (40, 0)" SQLITE:EXEC
   c s" INSERT INTO t VALUES (?, ?, ?, ?)" [: BIND-ROW ;]
   SQLITE:WITH-STATEMENT
   c SQLITE:CHANGES 1 T=
   c SQLITE:LAST-ROWID 41 T=
   c s" SELECT i, s, b, z FROM t WHERE rowid = 41" [: READ-ROW ;]
   SQLITE:WITH-STATEMENT ;

\ ---- 6f: an empty bind and a copied bind -----------------------------------

: BIND-EMPTY ( SQLITE:statement -- SQLITE:statement )
   NULL-PTR BYTE-VIEW 0 >str 1 SQLITE:BIND-TEXT
   s" abc" STR:DATA HELD 3 BYTE-COPY
   HELD$ 2 SQLITE:BIND-BLOB
   NULL-PTR BYTE-VIEW 0 >str 3 SQLITE:BIND-BLOB
   s" xyz" STR:DATA HELD 3 BYTE-COPY
   SQLITE:STEP TFALSE ;

\ SQLite answers a zero-length blob with a NULL base.
: T-EMPTY ( str -- )
   {: s:str :}
   s STR:LEN 0 T=
   s STR:DATA FFI:>CELL 0= TFALSE ;

: READ-EMPTY ( SQLITE:statement -- SQLITE:statement )
   SQLITE:STEP TTRUE
   0 SQLITE:COL-NULL? TFALSE
   0 SQLITE:COL-TEXT T-EMPTY
   1 SQLITE:COL-BLOB s" abc" T$=
   2 SQLITE:COL-NULL? TFALSE
   2 SQLITE:COL-BLOB T-EMPTY
   SQLITE:STEP TFALSE ;

: EMPTY-AND-COPY ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" CREATE TABLE e (s TEXT, b BLOB, z BLOB)" SQLITE:EXEC
   c s" INSERT INTO e VALUES (?, ?, ?)" [: BIND-EMPTY ;]
   SQLITE:WITH-STATEMENT
   c s" SELECT s, b, z FROM e" [: READ-EMPTY ;] SQLITE:WITH-STATEMENT ;

\ ---- 2: EXEC runs every statement -----------------------------------------

: TWO-STATEMENTS ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" CREATE TABLE u (v INTEGER); INSERT INTO u VALUES (1);" SQLITE:EXEC
   c s" SELECT count(*) FROM u" COUNT 1 T= ;

\ ---- 6d: a text SQLite cannot see whole runs none of it --------------------

: TWO-IN-SCOPE ( SQLITE:connection -- )
   s" INSERT INTO u VALUES (32); INSERT INTO u VALUES (33)"
   [: SQLITE:STEP TFALSE ;] SQLITE:WITH-STATEMENT ;

: NUL-TEXT ( SQLITE:connection -- )
   S\" INSERT INTO u VALUES (30);\x00INSERT INTO u VALUES (31)"
   SQLITE:EXEC ;

: WHOLE-TEXT ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   [: c NUL-TEXT ;] SQLITE:E-SQL TTHROWSQ
   [: c TWO-IN-SCOPE ;] SQLITE:E-SQL TTHROWSQ
   c s" SELECT count(*) FROM u WHERE v >= 30" COUNT 0 T= ;

\ ---- 6a: a statement reused, a failed step included ------------------------

: INSERT-AGAIN ( SQLITE:statement n -- SQLITE:statement )
   1 SQLITE:BIND-INT SQLITE:STEP TFALSE SQLITE:RESET ;

\ The UNIQUE violation is stated on its throw.
: DUPLICATE ( SQLITE:statement -- SQLITE:statement )
   1 1 SQLITE:BIND-INT
   [: SQLITE:STEP drop ;] catch {: code:n :}
   code REASON:TEXT$ s" UNIQUE constraint failed: r.v (extended code 2067)" T$=
   code SQLITE:E-SQL T=
   SQLITE:RESET ;

: REUSE-BODY ( SQLITE:statement -- SQLITE:statement )
   1 INSERT-AGAIN 2 INSERT-AGAIN DUPLICATE 3 INSERT-AGAIN ;

: REUSE-RUN ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" CREATE TABLE r (v INTEGER UNIQUE)" SQLITE:EXEC
   c s" INSERT INTO r VALUES (?)" [: REUSE-BODY ;]
   SQLITE:WITH-STATEMENT ;

: REUSE ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   LOG$ STDERR:CAPTURE
   [: c REUSE-RUN ;] [: STDERR:;CAPTURE ;] finally
   LOG$ LOG-BUF LOG-CAP FS:READ-ALL 0 T=
   c s" SELECT count(*) FROM r" COUNT 3 T= ;

\ ---- 6h: a failed statement's text ----------------------------------------

: MISSING ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   [: c s" SELECT * FROM missing" SQLITE:EXEC ;] catch {: code:n :}
   code REASON:TEXT$ s" no such table: missing (extended code 1)" T$=
   code SQLITE:E-SQL T= ;

: STATED ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   LOG$ STDERR:CAPTURE
   [: c MISSING ;] [: STDERR:;CAPTURE ;] finally
   LOG$ LOG-BUF LOG-CAP FS:READ-ALL 0 T= ;

\ ---- 3: WITH-TRANSACTION --------------------------------------------------

: FAILING-BODY ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" INSERT INTO u VALUES (11)" SQLITE:EXEC
   c s" INSERT INTO nowhere VALUES (1)" SQLITE:EXEC ;

: FAILING-TX ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c [: c FAILING-BODY ;] SQLITE:WITH-TRANSACTION ;

: TX-ROLLBACK ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   [: c FAILING-TX ;] SQLITE:E-SQL TTHROWSQ
   c s" SELECT count(*) FROM u WHERE v = 11" COUNT 0 T= ;

\ Runs after TX-ROLLBACK: its BEGIN fails while that transaction is still open.
\ The count is a second connection's (6g), which sees only a committed row.
: TX-COMMIT ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c [: c s" INSERT INTO u VALUES (10)" SQLITE:EXEC ;]
   SQLITE:WITH-TRANSACTION
   MAIN$ SQLITE:OPEN {: other:SQLITE:connection :}
   other s" SELECT count(*) FROM u WHERE v = 10" COUNT 1 T=
   other SQLITE:CLOSE ;

: IN-TX ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c SQLITE:IN-TRANSACTION? TFALSE
   c [: c SQLITE:IN-TRANSACTION? TTRUE ;] SQLITE:WITH-TRANSACTION
   c SQLITE:IN-TRANSACTION? TFALSE ;

\ ---- 3a: WITH-READ takes no write lock ------------------------------------

: FAILING-READ ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c [: c FAILING-BODY ;] SQLITE:WITH-READ ;

: READ-ROLLBACK ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   [: c FAILING-READ ;] SQLITE:E-SQL TTHROWSQ
   c s" SELECT count(*) FROM u WHERE v = 11" COUNT 0 T= ;

\ a reads a row, then b, which waits for no lock, asks for the write lock.
: READ-THEN-WRITE ( SQLITE:connection SQLITE:connection -- )
   {: a:SQLITE:connection b:SQLITE:connection :}
   a s" SELECT count(*) FROM u" COUNT drop
   b s" BEGIN IMMEDIATE" SQLITE:EXEC
   b s" ROLLBACK" SQLITE:EXEC ;

: WRITE-HELD ( SQLITE:connection SQLITE:connection -- )
   {: a:SQLITE:connection b:SQLITE:connection :}
   a [: a b READ-THEN-WRITE ;] SQLITE:WITH-TRANSACTION ;

: WRITE-REJECTED ( SQLITE:connection SQLITE:connection -- )
   {: a:SQLITE:connection b:SQLITE:connection :}
   [: a b WRITE-HELD ;] catch {: code:n :}
   code REASON:TEXT$ s" (extended code 5)" STR:CONTAINS? TTRUE
   code SQLITE:E-SQL T= ;

\ SQLITE_BUSY is primary code 5, which the stated text names; the rollback
\ that runs as the body's throw leaves keeps that text.
: BUSY ( SQLITE:connection SQLITE:connection -- )
   {: a:SQLITE:connection b:SQLITE:connection :}
   LOG$ STDERR:CAPTURE
   [: a b WRITE-REJECTED ;]
   [: STDERR:;CAPTURE ;] finally
   LOG$ LOG-BUF LOG-CAP FS:READ-ALL 0 T= ;

: READ-TX ( -- )
   MAIN$ SQLITE:OPEN {: a:SQLITE:connection :}
   MAIN$ SQLITE:OPEN {: b:SQLITE:connection :}
   0 b SQLITE:BUSY-MS!
   a READ-ROLLBACK
   a [: a b READ-THEN-WRITE ;] SQLITE:WITH-READ
   a b BUSY
   a SQLITE:CLOSE b SQLITE:CLOSE ;

\ ---- 6c: a body hands back another scope's statement ----------------------

: SWAP-INNER ( SQLITE:statement SQLITE:connection -- SQLITE:statement )
   s" SELECT 2" [: swap ;] SQLITE:WITH-STATEMENT ;

: SWAPPED ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" SELECT 1" [: c SWAP-INNER ;] SQLITE:WITH-STATEMENT ;

: ON-MAIN ( -- )
   MAIN$ SQLITE:OPEN {: c:SQLITE:connection :}
   c ROUND-TRIP c EMPTY-AND-COPY c TWO-STATEMENTS c WHOLE-TEXT
   c REUSE c STATED c TX-ROLLBACK c TX-COMMIT c IN-TX
   [: c SWAPPED ;] SQLITE:E-HANDLE TTHROWSQ
   c SQLITE:CLOSE ;

\ ---- 4: a throw in WITH-STATEMENT finalizes --------------------------------

\ Inside the scope the statement is live, so SQLite rejects the close.
: CLOSE-REJECTED ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   [: c SQLITE:CLOSE ;] SQLITE:E-SQL TTHROWSQ ;

: THROW-INSIDE ( SQLITE:connection -- )
   {: c:SQLITE:connection :}
   c s" SELECT v FROM u WHERE v = ?"
   [: c CLOSE-REJECTED 1 99 SQLITE:BIND-INT ;] SQLITE:WITH-STATEMENT ;

: FINALIZED ( -- )
   MAIN$ SQLITE:OPEN {: c:SQLITE:connection :}
   [: c THROW-INSIDE ;] SQLITE:E-SQL TTHROWSQ
   c SQLITE:CLOSE ;

\ ---- 6b: a write that fails as it finishes --------------------------------

\ A read in an open transaction keeps a SHARED lock on the rollback journal,
\ so a writer's commit is rejected while it lasts.
: HOLD-READ ( SQLITE:connection -- )
   {: b:SQLITE:connection :}
   b s" BEGIN" SQLITE:EXEC
   b s" SELECT count(*) FROM u" SQLITE:EXEC ;

: RETURNING ( SQLITE:connection -- )
   s" INSERT INTO u VALUES (20) RETURNING v"
   [: SQLITE:STEP TTRUE ;] SQLITE:WITH-STATEMENT ;

: COMMIT-REJECTED ( SQLITE:connection -- )
   {: a:SQLITE:connection :}
   a [: a s" INSERT INTO u VALUES (21)" SQLITE:EXEC ;]
   SQLITE:WITH-TRANSACTION ;

: COMMIT-AGAIN ( SQLITE:connection -- )
   {: a:SQLITE:connection :}
   a [: a s" INSERT INTO u VALUES (22)" SQLITE:EXEC ;]
   SQLITE:WITH-TRANSACTION ;

: BUSY-FINISH ( -- )
   MAIN$ SQLITE:OPEN {: a:SQLITE:connection :}
   MAIN$ SQLITE:OPEN {: b:SQLITE:connection :}
   0 a SQLITE:BUSY-MS!
   b HOLD-READ
   [: a RETURNING ;] SQLITE:E-SQL TTHROWSQ
   [: a COMMIT-REJECTED ;] SQLITE:E-SQL TTHROWSQ
   b s" ROLLBACK" SQLITE:EXEC
   a s" SELECT count(*) FROM u WHERE v IN (20, 21)" COUNT 0 T=
   a COMMIT-AGAIN
   b s" SELECT count(*) FROM u WHERE v = 22" COUNT 1 T=
   a SQLITE:CLOSE b SQLITE:CLOSE ;

\ ---- 5: the three classes; a held lock's E-SQL is in 3a and 6b -----------

: QUERY-GARBAGE ( -- )
   s" garbage.db" SIDE-PATH AT SQLITE:OPEN {: c:SQLITE:connection :}
   [: c s" SELECT * FROM sqlite_master" SQLITE:EXEC ;]
   [: c SQLITE:CLOSE ;] finally ;

: GARBAGE ( -- )
   s" garbage.db" SIDE-PATH AT GARBAGE$ FS:WRITE-ALL
   [: QUERY-GARBAGE ;] SQLITE:E-CORRUPT TTHROWSQ ;

: FULL ( -- )
   s" full.db" SIDE-PATH AT SQLITE:OPEN {: c:SQLITE:connection :}
   c s" CREATE TABLE f (b BLOB); PRAGMA max_page_count = 2" SQLITE:EXEC
   [: c s" INSERT INTO f VALUES (zeroblob(100000))" SQLITE:EXEC ;]
   SQLITE:E-FULL TTHROWSQ
   c SQLITE:CLOSE ;

: WAL$ ( -- str ) s" wal.db" SIDE-PATH AT ;
: SHM$ ( -- str ) s" wal.db-shm" SHM-PATH AT ;

: SHM-READ ( str -- )
   SQLITE:OPEN {: c:SQLITE:connection :}
   [: c s" SELECT count(*) FROM w" SQLITE:EXEC ;] [: c SQLITE:CLOSE ;] finally ;

\ The child: path's read exits 0 when it throws E-FULL, and states any
\ other ending.
: SHM-CHILD ( str -- ) {: path:str :}
   [: path SHM-READ ;] catch {: code:n :}
   code SQLITE:E-FULL = if exit then
   code REASON:CAUGHT$ {: why:str :}
   code ERROR:NAME$ {: name:str :}
   s" sqlite-test shm-full: the read ended with " type code FMT:.INT
   name STR:LEN 0<> if space name type then
   why STR:LEN 0<> if s" : " type why type then cr
   s" sqlite-test shm-full: the read did not throw E-FULL"
   EXIT-STATUS:FAILURE die ;

HB-TARGET-LINUX? [if]
: STRACE? ( -- bool )
   s" strace" STRACE-AT FIND-EXECUTABLE MATCH option
      none OF false ENDOF
      some OF STRACE-U ! true ENDOF
   ;MATCH ;
: STRACE$ ( -- str ) STRACE-AT STRACE-U @ >str ;

\ The child on the WAL database, every write to its -shm failed with
\ ENOSPC: SQLite sizes the -shm by writing a byte at each page's end,
\ through pwrite where its build has it.
: SHM-TRACED ( -- PROCESS:request )
   STRACE$ PROCESS:NEW s" -f" PROCESS:ARG s" -qq" PROCESS:ARG
   s" -o" PROCESS:ARG s" /dev/null" PROCESS:ARG
   s" -e" PROCESS:ARG s" trace=pwrite64,write" PROCESS:ARG
   s" -P" PROCESS:ARG SHM$ PROCESS:ARG
   s" -e" PROCESS:ARG s" inject=pwrite64,write:error=ENOSPC" PROCESS:ARG
   PROCESS:OWN-PATH PROCESS:ARG
   s" --load" PROCESS:ARG s" src/lib/sqlite-test.f" PROCESS:ARG
   s" --" PROCESS:ARG s" shm-full" PROCESS:ARG WAL$ PROCESS:ARG ;

\ A WAL database whose -shm, removed by its orderly close, must be made
\ again by its next read, as a full disk fails that.
: SHM-FULL ( -- )
   STRACE? 0= if
      s" strace is not on PATH: the -shm case injects ENOSPC through it"
      T-FAIL-AS exit
   then
   WAL$ SQLITE:OPEN {: c:SQLITE:connection :}
   c s" PRAGMA journal_mode = WAL; CREATE TABLE w (v INTEGER)" SQLITE:EXEC
   c SQLITE:CLOSE
   SHM$ FS:EXISTS? TFALSE
   s" a full disk while SQLite sizes a WAL database's -shm is E-FULL" T-LABEL
   SHM-TRACED PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>RC RC>N
   EXIT-STATUS:SUCCESS T= T-LABEL-CLEAR ;
[then]
HB-TARGET-LINUX? 0= [if]
\ strace, which fails the -shm's writes, is Linux's.
: SHM-FULL ( -- ) ;
[then]

\ ---- 6, 6e: a symlink, and OPEN-READ ---------------------------------------

: OPEN-LINK ( -- ) LINK$ SQLITE:OPEN-READ SQLITE:CLOSE ;
: OPEN-LINK-RW ( -- ) LINK$ SQLITE:OPEN SQLITE:CLOSE ;

: READ-ONLY ( -- )
   MAIN$ LINK$ FS:MAKE-SYMLINK
   [: OPEN-LINK ;] SQLITE:E-SQL TTHROWSQ
   [: OPEN-LINK-RW ;] SQLITE:E-SQL TTHROWSQ
   MAIN$ SQLITE:OPEN-READ {: c:SQLITE:connection :}
   [: c s" UPDATE u SET v = 0" SQLITE:EXEC ;] SQLITE:E-SQL TTHROWSQ
   c s" SELECT count(*) FROM u WHERE v = 0" COUNT 0 T=
   c SQLITE:CLOSE ;

: CASES ( -- )
   ON-MAIN READ-TX FINALIZED BUSY-FINISH GARBAGE FULL SHM-FULL READ-ONLY ;

: RUN ( -- )
   T-RESET SETUP
   [: CASES ;] catch {: code:n :}
   ROOT$ FS:REMOVE-TREE
   code 0<> if code throw then
   T-REPORT ;

: MAIN ( -- )
   SCRIPT-ARGC 0= if RUN exit then
   SCRIPT-ARGC 2 = if
      0 SCRIPT-ARGV$ s" shm-full" STR:= if 1 SCRIPT-ARGV$ SHM-CHILD exit then
   then
   s" sqlite-test: no argument, or shm-full PATH" EXIT-STATUS:USAGE die ;

MAIN
;package
