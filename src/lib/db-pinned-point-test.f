\ db-pinned-point-test.f - point reads, SEEK and RANGE over a fresh scalar
\ store and an empty one, on stores in a fresh private directory; a read
\ pinned before an update keeps the old map while the update commits a
\ scalar and a body, and later reads and a snapshot see the new one.
require src/lib/db.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package DB-PINNED-POINT-TEST
private
create WRITER DB:HANDLE-BYTES allot
create READER DB:HANDLE-BYTES allot
TYPED-VARIABLE DB DB:database
64 BUFFER: BODY-WINDOW
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create EMPTY-PAGES-AT PATH-CAP allot
variable EMPTY-PAGES-U
create EMPTY-ROOT-AT PATH-CAP allot
variable EMPTY-ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
\ The path DIR/name into at, its length into len.
: PLACE ( str ^u8 ^n -- ) {: name:str at:^u8 len:^n :}
   DIR$ name at FS:JOIN-PATH len ! ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-pinned-point" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   s" pages" PAGES-AT PAGES-U PLACE
   s" root" ROOT-AT ROOT-U PLACE
   s" empty-pages" EMPTY-PAGES-AT EMPTY-PAGES-U PLACE
   s" empty-root" EMPTY-ROOT-AT EMPTY-ROOT-U PLACE ;
: CHECK ( bool -- ) 0= if -1 throw then ;
: PATHS ( -- str str ) PAGES-AT PAGES-U @ >str ROOT-AT ROOT-U @ >str ;
: EMPTY-PATHS ( -- str str )
   EMPTY-PAGES-AT EMPTY-PAGES-U @ >str EMPTY-ROOT-AT EMPTY-ROOT-U @ >str ;
\ The kind and size of the body at id, copied into out.
: BODY ( n ^u8 n -- n n ) {: id:n out:^u8 cap:n :}
   id DB:GET CHECK {: head:n :} id head out cap DB:READ-BODY ;
: EXPECT ( n n -- ) {: k:n v:n :}
   k DB:GET CHECK v = CHECK ;
: MISS ( n -- ) DB:GET 0= CHECK 0= CHECK ;
: INIT-ROWS ( -- )
   900 0 do i -900 + 2 * i 1+ DB:PUT loop
   $8000000000000000 702 DB:PUT
   $7FFFFFFFFFFFFFFF -804 DB:PUT
   0 0 DB:PUT ;
: GENESIS-EMPTY ( -- ) EMPTY-PATHS DB:CREATE-STORE DB:CLOSE ;
: CHECK-EMPTY ( -- ) DB:VERIFY 0 MISS ;
: GENESIS ( -- )
   PATHS DB:CREATE-STORE
   ['] INIT-ROWS DB:WITH-TRANSACTION DB:CLOSE ;
: VISIT ( n n n -- n ) {: sum:n key:n value:n :}
   key -6 >= key 1 < and CHECK key 1 and 0= CHECK
   sum value + ;
: RANGE-CHECK ( n -- ) {: expected:n :}
   0 -7 1 ['] VISIT DB:RANGE expected = CHECK
   -7 1 DB:SEEK CHECK 898 = CHECK -6 = CHECK
   1 4 DB:SEEK 0= CHECK 2drop ;
: OLD ( -- )
   DB:VERIFY
   $8000000000000000 702 EXPECT $7FFFFFFFFFFFFFFF -804 EXPECT
   -1801 MISS -1799 MISS 1 MISS 0 0 EXPECT -2 900 EXPECT
   2697 RANGE-CHECK ;
: UPDATE-ROWS ( -- )
   -2 777 DB:PUT -2 777 EXPECT
   5 41 s" compact body after commit" DB:PUT-BODY
   5 BODY-WINDOW 64 BODY 25 = CHECK 41 = CHECK ;
: PINNED ( -- )
   OLD DB [: ['] UPDATE-ROWS DB:UPDATE ;] DB:WITH-SESSION OLD ;
: NEW ( -- )
   DB:VERIFY
   -2 777 EXPECT 0 0 EXPECT -1799 MISS
   2574 RANGE-CHECK
   5 BODY-WINDOW 64 BODY 25 = CHECK 41 = CHECK
   BODY-WINDOW 25 >str s" compact body after commit" STR:= CHECK
   $8000000000000000 702 EXPECT $7FFFFFFFFFFFFFFF -804 EXPECT ;
: CASES ( -- )
   WRITER ['] GENESIS-EMPTY DB:WITH-HANDLE
   READER EMPTY-PATHS ['] CHECK-EMPTY DB:WITH-READ
   WRITER ['] GENESIS DB:WITH-HANDLE
   READER PATHS ['] OLD DB:WITH-READ
   PATHS DB DB:CONFIGURE READER PATHS ['] PINNED DB:WITH-READ
   READER PATHS ['] NEW DB:WITH-READ
   DB [: ['] NEW DB:SNAPSHOT ;] DB:WITH-SESSION
   s" a pinned read keeps the old map past an update; later reads see the new" type cr ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
