\ db-spill-test.f - one transaction changes more pages than
\ the writer's cache holds (4,096): pages leave the cache for the
\ transaction's file, are read back and changed again before the commit.
\ The store's counters show it: pages went to the spill and came back
\ before the commit, and the commit wrote more pages than the cache holds.
require src/lib/db.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
package DB-SPILL-TEST
private
\ A prime: i 7919 * KEYS mod visits each index once. Scattered inserts
\ leave leaves about two-thirds full: some 6,000 changed pages.
120011 constant KEYS
create STORE DB:HANDLE-BYTES allot
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-spill" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: CHECK ( bool -- ) 0= if -1 throw then ;
: KEY ( n -- n ) 7919 * KEYS mod 1+ ;
: EXPECTED ( n -- n ) dup 13 mod 0= if negate then ;
: STAT ( n -- n ) DB:TELEMETRY@ ;
: SPILLED ( -- )
   DB:STAT-SPILL-WRITES STAT 0 > CHECK
   DB:STAT-SPILL-READS STAT 0 > CHECK ;
\ Commit writes each changed page still reachable: at most those changed.
: WRITTEN ( -- )
   DB:STAT-PAGE-WRITES STAT DB:HOT-SLOTS > CHECK
   s" spill_writes=" type DB:STAT-SPILL-WRITES STAT FMT:.INT
   s"  spill_reads=" type DB:STAT-SPILL-READS STAT FMT:.INT
   s"  pages_written=" type DB:STAT-PAGE-WRITES STAT FMT:.INT cr ;
: FILL ( -- )
   KEYS 0 do
      i KEY i DB:PUT
      i 97 mod 0= if i 2 / dup KEY DB:GET CHECK = CHECK then
   loop
   KEYS 0 do i 13 mod 0= if i KEY i negate DB:PUT then loop
   SPILLED ;
\ A cold point read cannot spend a write just to move a cached page.
: PROBE-ONLY ( -- )
   DB:STAT-SPILL-WRITES STAT {: before:n :}
   KEYS 0 do
      i KEY DB:GET CHECK i EXPECTED = CHECK
   loop
   DB:STAT-SPILL-WRITES STAT before - {: evicted:n :}
   s" probe_spill_writes=" type evicted FMT:.INT cr
   evicted 0= CHECK ;
: APPLY ( -- ) FILL PROBE-ONLY ;
: EXPECT ( -- )
   DB:VERIFY
   KEYS 0 do i KEY DB:GET CHECK i EXPECTED = CHECK loop ;
: SPILL ( -- )
   STORE [: PATHS DB:CREATE-STORE
      DB:TELEMETRY-RESET true DB:TELEMETRY!
      ['] APPLY DB:WITH-TRANSACTION WRITTEN DB:CLOSE ;]
   DB:WITH-HANDLE
   STORE PATHS ['] EXPECT DB:WITH-READ ;
: RUN ( -- ) SETUP ['] SPILL [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
