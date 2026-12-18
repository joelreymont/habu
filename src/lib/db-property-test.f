\ db-property-test.f - Habu PROP's deterministic draws drive the store against
\ a small sorted array oracle, in a fresh private directory. An absent cell and a cell holding zero are distinct.
require src/lib/db.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/task.f
require src/lib/time.f
require src/lib/fs-mutate.f

package DB-PROPERTY-TEST
private
384 constant HALF
HALF 2 * constant WIDTH
32 constant TRANSACTIONS
32 constant STEPS

create LIVE WIDTH 2 * cells allot
create TRIAL WIDTH 2 * cells allot
create PINNED WIDTH 2 * cells allot
create WRITER DB:HANDLE-BYTES allot
create READER DB:HANDLE-BYTES allot
create REOPEN DB:HANDLE-BYTES allot
TYPED-VARIABLE STORE DB:database
variable SEED
variable EPOCH
variable STEP
variable CHECKS
variable PUTS
variable DELETES
variable COMMITS
variable ABORTS
variable GCS
CAST: MODEL-CELL ( ^u8 -- ^n )

create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create COPY-PAGES-AT PATH-CAP allot
variable COPY-PAGES-U
create COPY-ROOT-AT PATH-CAP allot
variable COPY-ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: COPY-PAGES$ ( -- str ) COPY-PAGES-AT COPY-PAGES-U @ >str ;
: COPY-ROOT$ ( -- str ) COPY-ROOT-AT COPY-ROOT-U @ >str ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-property" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   DIR$ s" copy-pages" COPY-PAGES-AT FS:JOIN-PATH COPY-PAGES-U !
   DIR$ s" copy-root" COPY-ROOT-AT FS:JOIN-PATH COPY-ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: COPY-PATHS ( -- str str ) COPY-PAGES$ COPY-ROOT$ ;
: CHECK ( bool -- ) 0= if
   s" property failed, seed " type SEED @ FMT:.INT
   s" , tx " type EPOCH @ FMT:.INT s" , step " type STEP @ FMT:.INT cr
   -1 throw
   then 1 CHECKS +! ;
: SAME-BIT? ( bool bool -- bool ) if else 0= then ;
: COPY ( ^u8 ^u8 -- ) {: src:^ dest:^ :}
   WIDTH 2 * 0 do src i cells + MODEL-CELL @ dest i cells + MODEL-CELL ! loop ;
: KEY ( n -- n ) HALF - ;
: INDEX ( n -- n ) HALF + ;
: CELL@ ( ^u8 n -- ^n ) INDEX 2 * cells + MODEL-CELL ;
: SET ( ^u8 n n bool -- ) {: model:^ key:n value:n present:bool :}
   model key CELL@ {: at:^n :}
   present if 1 else 0 then at ! value at cell+ ! ;
: POINT ( ^u8 n -- ) {: model:^ key:n :}
   model key CELL@ {: at:^n :}
   key DB:GET at @ 0<> SAME-BIT? CHECK
   at @ 0<> if at cell+ @ = CHECK else drop then ;
: NEXT-KEY ( ^u8 n n -- n ) {: model:^ lo:n hi:n :}
   lo begin dup hi < while dup model swap CELL@ @ 0<> if exit then 1+ repeat ;
: MATCH-ENTRY ( ^u8 n n n n -- ^u8 n n ) {: model:^ next:n hi:n observed:n value:n :}
   model next hi NEXT-KEY {: expected:n :}
   expected hi < observed expected = and CHECK
   model expected CELL@ cell+ @ value = CHECK
   model expected 1+ hi ;
: CHECK-RANGE ( ^u8 n n -- ) {: model:^ lo:n hi:n :}
   model lo hi lo hi ['] MATCH-ENTRY DB:RANGE
   NEXT-KEY hi >= CHECK ;
: CHECK-SEEK ( ^u8 n n -- ) {: model:^ lo:n hi:n :}
   model lo hi NEXT-KEY {: expect:n :}
   lo hi DB:SEEK {: key:n value:n present:bool :}
   expect hi < present SAME-BIT? CHECK
   present if key expect = CHECK model expect CELL@ cell+ @ value = CHECK then ;
: CHECK-ALL ( ^u8 -- ) {: model:^ :}
   DB:VERIFY
   \ Enumerate the entire native map, not just the keys we wrote: a
   \ phantom row outside the oracle's interval must also fail.
   model HALF negate HALF $8000000000000000 $7FFFFFFFFFFFFFFF
   ['] MATCH-ENTRY DB:RANGE NEXT-KEY HALF = CHECK
   $7FFFFFFFFFFFFFFF DB:GET 0= CHECK drop
   WIDTH 0 do model i KEY POINT loop
   model HALF HALF CHECK-SEEK
   model HALF HALF 1- CHECK-RANGE ;
: DRAW-KEY ( -- n ) WIDTH PROP:RND% KEY ;
: DRAW-VALUE ( -- n ) 65537 PROP:RND% 32768 - ;
: PUT-ONE ( n n -- ) {: key:n value:n :}
   key value DB:PUT TRIAL key value true SET
   TRIAL key POINT 1 PUTS +! ;
: DEL-ONE ( n -- ) {: key:n :}
   key DB:DELETE TRIAL key CELL@ @ 0<> SAME-BIT? CHECK
   TRIAL key 0 false SET TRIAL key POINT 1 DELETES +! ;
: RANGE-ONE ( -- )
   DRAW-KEY DRAW-KEY {: a:n b:n :}
   a b min {: lo:n :} a b max 1+ {: hi:n :}
   TRIAL lo hi CHECK-RANGE TRIAL lo hi CHECK-SEEK ;
: EDIT ( -- )
   DRAW-KEY {: key:n :}
   5 PROP:RND% {: op:n :}
   op 2 < if key DRAW-VALUE PUT-ONE exit then
   op 2 = if key DEL-ONE exit then
   op 3 = if TRIAL key POINT exit then RANGE-ONE ;
: INITIAL ( -- )
   PATHS DB:CREATE-STORE
   DB:TX-BEGIN
   WIDTH 0 do i 1 and 0= if i KEY i 31 mod 15 - PUT-ONE then loop
   DB:COMMIT TRIAL LIVE COPY
   LIVE CHECK-ALL DB:CLOSE ;
: TRANSACT ( -- )
   LIVE TRIAL COPY DB:TX-BEGIN
   STEPS 0 do i STEP ! EDIT loop
   TRIAL CHECK-ALL
   3 PROP:RND% 0= if DB:TX-ABORT 1 ABORTS +!
   else DB:COMMIT TRIAL LIVE COPY 1 COMMITS +! then
   LIVE CHECK-ALL ;
: PERMUTE ( -- n n )
   WIDTH PROP:RND% 4 PROP:RND%
   dup 0= if drop 1 exit then
   dup 1 = if drop 5 exit then
   2 = if 7 else 11 then ;
: DRAIN ( -- )
   32 EPOCH ! LIVE TRIAL COPY DB:TX-BEGIN
   PERMUTE {: start:n stride:n :}
   WIDTH 0 do i STEP ! start i stride * + WIDTH mod KEY DEL-ONE loop
   TRIAL CHECK-ALL DB:COMMIT 1 COMMITS +!
   TRIAL LIVE COPY LIVE CHECK-ALL ;
: REFILL ( -- )
   33 EPOCH ! LIVE TRIAL COPY DB:TX-BEGIN
   PERMUTE {: start:n stride:n :}
   WIDTH 0 do i STEP ! start i stride * + WIDTH mod KEY DRAW-VALUE PUT-ONE loop
   TRIAL CHECK-ALL DB:COMMIT 1 COMMITS +!
   TRIAL LIVE COPY LIVE CHECK-ALL ;
: EDIT-ALL ( -- )
   TRANSACTIONS 0 do i EPOCH ! TRANSACT loop
   DRAIN REFILL
   COPY-PATHS [: drop ;] DB:COMPACT-TO ;
: OLD-VIEW ( -- )
   PINNED CHECK-ALL
   WRITER PATHS ['] EDIT-ALL DB:WITH-WRITER
   PINNED CHECK-ALL ;
: GC-CHURN ( ^DB:session -- ) {: writer:^ :}
   34 EPOCH !
   LIVE TRIAL COPY
   \ Separate commits create obsolete pages; write enough to make a
   \ reclaim worthwhile without making every single put an fsync.
   96 0 do i STEP !
      writer [: 16 0 do DRAW-KEY DRAW-VALUE PUT-ONE loop ;] DB:UPDATE
      1 COMMITS +!
   loop
   TRIAL LIVE COPY ;
: WAIT-SWITCH ( -- )
   400 0 do
      ROOT$ FS:FILE-SIZE 32 = if 1 GCS +! unloop exit then
      10 >MS TASK:SLEEP
   loop false CHECK ;
: GC-PINNED ( -- )
   PINNED CHECK-ALL
   STORE ['] GC-CHURN DB:WITH-SESSION
   \ Start the actual worker after generated writes settle, while the old
   \ view is pinned. Its first estimate cannot race a subsequent commit.
   STORE DB:START-GC
   [: WAIT-SWITCH PINNED CHECK-ALL ;]
   [: STORE DB:STOP-GC ;] finally ;
: GC-CASE ( -- )
   LIVE PINNED COPY
   PATHS STORE DB:CONFIGURE
   STORE [: ['] GC-PINNED DB:SNAPSHOT ;] DB:WITH-SESSION
   STORE [: [: LIVE CHECK-ALL ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   PAGES$ FS:EXISTS? 0= CHECK ;
: CASES ( -- )
   PROP:DEFAULT-SEED dup SEED ! TRANSACTIONS PROP:RUN-RESET
   WRITER ['] INITIAL DB:WITH-HANDLE
   LIVE PINNED COPY READER PATHS ['] OLD-VIEW DB:WITH-READ
   REOPEN PATHS [: LIVE CHECK-ALL ;] DB:WITH-READ
   REOPEN COPY-PATHS [: LIVE CHECK-ALL ;] DB:WITH-READ
   GC-CASE
   s" seed=" type SEED @ FMT:.INT s"  puts=" type PUTS @ FMT:.INT
   s"  delete_attempts=" type DELETES @ FMT:.INT s"  commits=" type COMMITS @ FMT:.INT
   s"  aborts=" type ABORTS @ FMT:.INT s"  gc_switches=" type GCS @ FMT:.INT s"  checks=" type CHECKS @ FMT:.INT cr ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
