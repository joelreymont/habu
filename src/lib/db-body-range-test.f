\ db-body-range-test.f - DB:BODY-RANGE over a body that starts inside a page
\ and spans several, committed and inside the transaction that wrote it.
\ Run: bin/hb --load src/lib/db-body-range-test.f
\ Failure modes: a range starts or ends on the wrong page or at the wrong
\ place in one; a range reads pages outside it; a range ending at the body's
\ end reads past it; a range past the end or a negative one is not E-RANGE, or
\ its text omits what was asked or the body's length.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/reason.f
require src/lib/db.f

package DB-BODY-RANGE-TEST
private

\ The short body puts the long one's head inside a page; the long one spans
\ five pages or more.
4 constant SHORT-KEY
5 constant LONG-KEY
100 constant SHORT-LEN
20000 constant LONG-LEN
41 constant KIND
create SHORT SHORT-LEN allot
create LONG LONG-LEN allot
create GOT LONG-LEN allot
create HANDLE DB:HANDLE-BYTES allot
create ROOT PATH-CAP allot
create PAGES-AT PATH-CAP allot
create ROOT-AT PATH-CAP allot
variable ROOT-U
variable PAGES-U
variable ROOT-AT-U
\ The full body's chunk lengths, one per page, in order.
create CHUNK-LENS 16 cells allot
variable CHUNK-COUNT

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: PATHS ( -- str str ) PAGES-AT PAGES-U @ >str ROOT-AT ROOT-AT-U @ >str ;

: SETUP ( -- )
   s" hb-db-body-range" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA ROOT made STR:LEN BYTE-COPY made STR:LEN ROOT-U !
   ROOT$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   ROOT$ s" root" ROOT-AT FS:JOIN-PATH ROOT-AT-U !
   SHORT-LEN 0 do i 3 * 1+ 251 mod >U8 SHORT i + c! loop
   LONG-LEN 0 do i 7 * 13 + 251 mod >U8 LONG i + c! loop ;

: LONG$ ( -- str ) LONG LONG-LEN >str ;

\ Appends a visited string to GOT at the count so far, and counts it.
: TAKE ( n n str -- n n ) {: at:n chunks:n part:str :}
   part STR:DATA GOT at + part STR:LEN BYTE-COPY
   at part STR:LEN + chunks 1+ ;

\ Reads off..off+len of the long body: the bytes it visited, compared with
\ the body's own, and the number of strings visited.
: READ ( n n -- n ) {: off:n len:n :}
   LONG-KEY DB:GET TTRUE {: pos:n :}
   0 0 LONG-KEY pos off len ['] TAKE DB:BODY-RANGE {: at:n chunks:n :}
   at len T=
   GOT len >str LONG$ STR:DATA off + len >str T$=
   chunks ;

: KEEP-CHUNK ( str -- ) {: part:str :}
   part STR:LEN CHUNK-LENS CHUNK-COUNT @ cells + !
   1 CHUNK-COUNT +! ;

\ The whole body, one string per page; its chunk lengths give the pages'
\ boundaries the ranges below are placed by.
: WHOLE ( -- )
   0 LONG-LEN READ {: chunks:n :}
   LONG-KEY DB:GET TTRUE {: pos:n :}
   0 CHUNK-COUNT !
   LONG-KEY pos 0 LONG-LEN [: KEEP-CHUNK ;] DB:BODY-RANGE
   CHUNK-COUNT @ chunks T=
   chunks 5 >= TTRUE ;

: CHUNK-LEN ( n -- n ) cells CHUNK-LENS + @ ;
\ The body offset where page n of the body starts.
: PAGE-AT ( n -- n ) {: n:n :} 0 n 0 ?do i CHUNK-LEN + loop ;

: REJECTED ( n n -- ) {: off:n len:n :}
   LONG-KEY DB:GET TTRUE {: pos:n :}
   [: LONG-KEY pos off len [: drop ;] DB:BODY-RANGE ;] catch {: code:n :}
   code REASON:CAUGHT$ {: t:str :}
   code DB:E-RANGE T=
   t s" asked bytes " STR:CONTAINS? TTRUE
   t s" of a body of 20000 bytes" STR:CONTAINS? TTRUE ;

: RANGES ( -- )
   WHOLE
   \ Inside the first page, and inside a middle page.
   10 50 READ 1 T=
   2 PAGE-AT 7 + 100 READ 1 T=
   \ Across one boundary, then across three.
   1 PAGE-AT 5 - 10 READ 2 T=
   0 CHUNK-LEN 1- 2 PAGE-AT 2 + over - READ 3 T=
   \ Ending at the body's end, from its last page and from an earlier one.
   LONG-LEN 30 - 30 READ 1 T=
   1 PAGE-AT 9 + LONG-LEN over - READ CHUNK-COUNT @ 1- T=
   \ Empty at the end: no page is visited.
   LONG-LEN 0 READ 0 T=
   \ Past the end by one byte, wholly past it, and negative.
   LONG-LEN 30 - 31 REJECTED
   LONG-LEN 1 REJECTED
   -1 10 REJECTED
   0 -1 REJECTED ;

\ The same ranges inside the transaction that wrote the bodies, whose last
\ page is still the writer's own.
: WRITE ( -- )
   PATHS DB:CREATE-STORE
   [: SHORT-KEY KIND SHORT SHORT-LEN >str DB:PUT-BODY
      LONG-KEY KIND LONG$ DB:PUT-BODY
      RANGES ;] DB:WITH-TRANSACTION
   DB:CLOSE ;

: RUN ( -- )
   T-RESET SETUP
   [: HANDLE ['] WRITE DB:WITH-HANDLE
      HANDLE PATHS ['] RANGES DB:WITH-READ ;] catch {: code:n :}
   ROOT$ FS:REMOVE-TREE
   code 0<> if code throw then
   T-REPORT ;

RUN
;package
