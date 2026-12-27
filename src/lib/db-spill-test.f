\ db-spill-test.f - one transaction changes some 5,000 pages, so its changed
\ pages outgrow their heap block and move into the spill; another changes
\ some 10,000, so the spill's mapping grows too. Between growths GETs read
\ pages changed before the latest one, and a second pass changes pages first
\ changed before every later growth again. The store then verifies and,
\ opened afresh, reads every key's last value. A page read or written at a
\ stale base after a growth reads wrong or faults.
require src/lib/db.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
package DB-SPILL-TEST
private
\ A prime count, so i 7919 * KEYS @ mod visits each index once.
variable KEYS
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
: EXPECTED ( n -- n ) dup 13 mod 0= if negate then ;
: WRITTEN ( n -- ) {: least:n :}
   DB:STAT-PAGE-WRITES DB:TELEMETRY@ {: n:n :}
   s" pages_written=" type n FMT:.INT cr
   n least > CHECK ;
: KEY ( n -- n ) 7919 * KEYS @ mod 1+ ;
: APPLY ( -- )
   KEYS @ 0 do
      i KEY i DB:PUT
      i 97 mod 0= if i 2 / dup KEY DB:GET CHECK = CHECK then
   loop
   KEYS @ 0 do i 13 mod 0= if i KEY i negate DB:PUT then loop
   KEYS @ 0 do i KEY DB:GET CHECK i EXPECTED = CHECK loop ;
: EXPECT ( -- )
   DB:VERIFY
   KEYS @ 0 do i KEY DB:GET CHECK i EXPECTED = CHECK loop ;
\ count keys changed in one transaction, more than least pages written.
: SPILL ( n n -- ) {: count:n least:n :}
   count KEYS !
   STORE [: PATHS DB:CREATE-STORE
      DB:TELEMETRY-RESET true DB:TELEMETRY!
      ['] APPLY DB:WITH-TRANSACTION least WRITTEN DB:CLOSE ;]
   DB:WITH-HANDLE
   STORE PATHS ['] EXPECT DB:WITH-READ ;
: RUN ( n n -- ) {: count:n least:n :}
   SETUP [: count least SPILL ;] [: DIR$ FS:REMOVE-TREE ;] finally ;
\ Scattered inserts leave leaves four-fifths full: some 5,000 changed pages,
\ past a heap block's 4,096, and some 10,000, past the spill's first 8,192.
120011 4096 RUN
250007 8192 RUN
;package
