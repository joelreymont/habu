\ db-gc-test.f - the collector on a store in a fresh private directory: a
\ snapshot's map outlives the pages file's doubling, a later snapshot's map
\ of the collector's new pair and the removal of its own pair, and
\ CONFIGURE drops the database's map. Mappings are counted on Linux only.
require src/lib/db.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f

package DB-GC-TEST
private
TYPED-VARIABLE STORE DB:database
create RAW DB:HANDLE-BYTES allot
create BEFORE 4096 allot
create AFTER 4096 allot
create READBACK 4096 allot
create MAPS 262144 allot
create NEW-PAIR 4096 allot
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
   s" hb-db-gc" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: CHECK ( bool -- ) 0= if -1 throw then ;
\ The kind and size of the body at id, copied into out.
: BODY ( n ^u8 n -- n n ) {: id:n out:^u8 cap:n :}
   id DB:GET CHECK {: head:n :} id head out cap DB:READ-BODY ;
: EXPECT ( ^u8 -- ) {: expected:^ :}
   1 READBACK 4096 BODY 4096 = CHECK 41 = CHECK
   READBACK 4096 >str expected 4096 >str STR:= CHECK ;
\ A branch-root tree interleaves scalar keys with several leaves of packed
\ records; each long record crosses one or more body-frame boundaries.
: SEED-MIXED ( -- )
   41 2 do
      i 10000 - i 3 * 17 + DB:PUT
      i 41 BEFORE 701 >str DB:PUT-BODY
   loop ;
: EXPECT-MIXED ( -- )
   41 2 do
      i 10000 - DB:GET CHECK i 3 * 17 + = CHECK
      i READBACK 4096 BODY 701 = CHECK 41 = CHECK
      READBACK 701 >str BEFORE 701 >str STR:= CHECK
   loop ;
: INIT ( -- )
   PATHS DB:CREATE-STORE
   [: 1 41 BEFORE 4096 >str DB:PUT-BODY SEED-MIXED ;]
   DB:WITH-TRANSACTION DB:CLOSE ;
: STEP ( ^DB:session n -- ) {: st:^ i:n :}
   i 1 and 0= if BEFORE AFTER else AFTER BEFORE then {: from:^ to:^ :}
   st [: from EXPECT 1 41 to 4096 >str DB:PUT-BODY ;]
   DB:UPDATE ;
: CHURN ( -- )
   STORE [: 513 0 do dup i STEP loop drop ;] DB:WITH-SESSION ;
: WAIT-SWITCH ( -- )
   400 0 do
      ROOT$ FS:FILE-SIZE 32 = PAGES$ FS:EXISTS? 0= and if unloop exit then
      10 >MS TASK:SLEEP
   loop false CHECK ;
: CURRENT ( -- ) STORE [: [: AFTER EXPECT ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ This process's mappings of path: /proc/self/maps names each one's file,
\ with " (deleted)" after a removed one.
: MAPPINGS ( str -- n ) {: path:str :}
   s" /proc/self/maps" MAPS 262144 FS:READ-ALL {: len:n :}
   MAPS len >str path STR:COUNT-SUB ;
: HELD ( str -- ) HB-TARGET-LINUX? if MAPPINGS 0 > CHECK else drop then ;
: GONE ( str -- ) HB-TARGET-LINUX? if MAPPINGS 0= CHECK else drop then ;
\ The collector's pairs: root.native-1.pages and root.native-2.pages.
: PAIRS ( -- str )
   ROOT$ {: root:str :} s" .native-" {: tail:str :}
   root STR:DATA NEW-PAIR root STR:LEN BYTE-COPY
   tail STR:DATA NEW-PAIR root STR:LEN + tail STR:LEN BYTE-COPY
   NEW-PAIR root STR:LEN tail STR:LEN + >str ;
: MAPPED ( n -- ) HB-TARGET-LINUX? if PAGES$ MAPPINGS = CHECK else drop then ;
: LOOK ( -- ) STORE [: [: BEFORE EXPECT ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ CONFIGURE drops the database's map; a leaked one stays mapped beside the next.
: RECONFIGURED ( -- ) LOOK PATHS STORE DB:CONFIGURE LOOK 1 MAPPED ;
\ Writes in pairs, so record 1 holds BEFORE again, until the pages file is past
\ twice size bytes.
: GROW ( n -- ) {: size:n :}
   STORE [: begin PAGES$ FS:FILE-SIZE size 2 * <= while
         dup 0 STEP dup 1 STEP
      repeat drop ;] DB:WITH-SESSION ;
\ A snapshot past the database map's cap gets a new map; the old one lasts
\ while the snapshot holding it does.
: OUTGROWN ( -- )
   PAGES$ FS:FILE-SIZE GROW
   STORE [: [: DB:VERIFY BEFORE EXPECT EXPECT-MIXED 2 MAPPED ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION
   BEFORE EXPECT EXPECT-MIXED ;
: DOUBLED ( -- )
   STORE [: ['] OUTGROWN DB:SNAPSHOT ;] DB:WITH-SESSION 1 MAPPED ;
\ The snapshot's map outlives the file's doubling, a later snapshot's map of
\ the collector's new pair, and the removal of its own pair.
: PINNED ( -- )
   BEFORE EXPECT PAGES$ HELD CHURN WAIT-SWITCH CURRENT
   DB:VERIFY BEFORE EXPECT EXPECT-MIXED ;
: TEST ( -- )
   STORE [: ['] PINNED DB:SNAPSHOT ;] DB:WITH-SESSION
   PAGES$ GONE
   STORE [: [: DB:VERIFY AFTER EXPECT EXPECT-MIXED PAIRS HELD ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION ;
: CASES ( -- )
   4096 0 do 126 AFTER i + c! loop
   RAW ['] INIT DB:WITH-HANDLE
   PATHS STORE DB:CONFIGURE RECONFIGURED DOUBLED
   STORE DB:START-GC
   ['] TEST [: STORE DB:STOP-GC ;] finally
   PAGES$ FS:EXISTS? 0= CHECK
   s" a pinned snapshot keeps its map past doubling and the collector's switch" type cr ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
