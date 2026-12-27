\ Randomized public-API compact/reopen against an independent byte oracle;
\ each draw is a testcase ingredient and PROP shrinks failing cases.
require src/lib/db.f
require src/lib/property.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/string.f

package DB-DENSE-COMPACTION-TEST
private
EXPORT DB:COPY-COST
EXPORT DB:COMMITTED-ROOT
1024 constant MAX-ROWS
12288 constant MAX-BYTES
TYPED-VARIABLE CONFIG PROP:config
create WRITER DB:HANDLE-BYTES allot
create READER DB:HANDLE-BYTES allot

create BYTES MAX-BYTES allot
create OUT MAX-BYTES allot
MAX-ROWS 4 * cells constant MODEL-BYTES
create MODEL MODEL-BYTES allot
create PIN-MODEL MODEL-BYTES allot
create AFTER-MODEL MODEL-BYTES allot
create PIN DB:HANDLE-BYTES allot
CAST: CELLS-AT ( ^u8 -- ^n )
create DIR PATH-CAP allot variable DIR-U
create PAGES PATH-CAP allot variable PAGES-U
create ROOT PATH-CAP allot variable ROOT-U
create COPY-PAGES PATH-CAP allot variable COPY-PAGES-U
create COPY-ROOT PATH-CAP allot variable COPY-ROOT-U
create FAIL-PAGES PATH-CAP allot variable FAIL-PAGES-U
create FAIL-ROOT PATH-CAP allot variable FAIL-ROOT-U
variable ROWS
variable CHECKS

: CHECK ( bool -- ) 0= if s" dense compaction disagrees with model" PROP:FAIL then 1 CHECKS +! ;
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PLACE ( str ^u8 ^n -- ) {: name:str at:^u8 len:^n :} DIR$ name at FS:JOIN-PATH len ! ;
: SETUP ( -- )
   s" hb-db-dense-prop" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA DIR dir STR:LEN BYTE-COPY dir STR:LEN DIR-U !
   s" pages" PAGES PAGES-U PLACE s" root" ROOT ROOT-U PLACE
   s" copy-pages" COPY-PAGES COPY-PAGES-U PLACE s" copy-root" COPY-ROOT COPY-ROOT-U PLACE
   s" fail-pages" FAIL-PAGES FAIL-PAGES-U PLACE s" fail-root" FAIL-ROOT FAIL-ROOT-U PLACE ;
: PATHS ( -- str str ) PAGES PAGES-U @ >str ROOT ROOT-U @ >str ;
: COPY-PATHS ( -- str str ) COPY-PAGES COPY-PAGES-U @ >str COPY-ROOT COPY-ROOT-U @ >str ;
: FAIL-PATHS ( -- str str ) FAIL-PAGES FAIL-PAGES-U @ >str FAIL-ROOT FAIL-ROOT-U @ >str ;
: ROW ( n -- ^n ) 4 * cells MODEL + CELLS-AT ;
: KEY ( n -- n ) {: i:n :}
   i 0= if $8000000000000000 exit then
   i 1 = if $7FFFFFFFFFFFFFFF exit then
   i 2 = if 0 exit then
   i 3 and 0= if i negate 100 - else i 127 * then ;
: LENGTH ( -- n )
   10 PROP:RND% {: draw:n :}
   draw 0= if 0 exit then
   draw 1 = if 1 exit then
   draw 2 = if 127 exit then
   draw 3 = if 128 exit then
   draw 4 = if 4041 exit then
   draw 5 = if 4048 exit then
   draw 6 = if 4049 exit then
   draw 7 = if 8096 exit then
   MAX-BYTES 1+ PROP:RND% ;
: BYTES$ ( n n -- str ) {: seed:n len:n :}
   len 0 ?do seed i 131 * + i 7 / xor 255 and >U8 BYTES i + c! loop
   BYTES len >str ;
: WRITE-ROW ( n -- ) {: i:n :}
   i ROW {: row:^ :}
   i KEY {: key:n :}
   key 0 > if
      1 190 PROP:BETWEEN {: kind:n :} LENGTH {: len:n :}
      65536 PROP:RND% {: seed:n :}
      1 row ! kind row cell+ ! len row 2 cells + ! seed row 3 cells + !
      key kind seed len BYTES$ DB:PUT-BODY
   else
      65536 PROP:RND% 32768 - {: value:n :}
      2 row ! value row cell+ ! key value DB:PUT
   then ;
: EXPECT ( n -- ) {: i:n :}
   i ROW {: row:^ :} i KEY {: key:n :}
   key DB:GET {: val:n present:bool :}
   row @ 0= if present 0= CHECK exit then
   present CHECK
   row @ 2 = if val row cell+ @ = CHECK exit then
   key val OUT MAX-BYTES DB:READ-BODY {: kind:n size:n :}
   kind row cell+ @ = CHECK size row 2 cells + @ = CHECK
   OUT size >str row 3 cells + @ size BYTES$ STR:= CHECK ;
: EXPECT-ALL ( -- )
   DB:VERIFY ROWS @ 0 ?do i EXPECT loop
   0 $8000000000000000 $7FFFFFFFFFFFFFFF [: 2drop 1+ ;] DB:RANGE
   $7FFFFFFFFFFFFFFF DB:GET nip if 1+ then
   0 ROWS @ 0 ?do i ROW @ 0<> if 1+ then loop = CHECK ;
: SEED ( -- )
   PATHS DB:CREATE-STORE
   [: [: ROWS @ 0 ?do i WRITE-ROW loop ;] DB:WITH-TRANSACTION EXPECT-ALL ;]
   ['] DB:CLOSE finally ;
: COPY-ONLY ( -- )
   COMMITTED-ROOT @ 0 COPY-COST {: predicted:n :}
   COPY-PATHS [: 6 = CHECK ;] DB:COMPACT-TO
   COPY-PATHS drop FS:FILE-SIZE predicted 512 * = CHECK ;
: CHANGE ( -- )
   DB:TX-BEGIN ROWS @ 0 ?do
      4 PROP:RND% {: op:n :}
      op 0= if i KEY DB:DELETE CHECK 0 i ROW ! else
         op 1 = if i WRITE-ROW then
      then
   loop DB:COMMIT EXPECT-ALL
   \ Abort a replacement before the shadow: the model is unchanged.
   DB:TX-BEGIN ROWS @ 1 > if 1 KEY 41 37 MAX-BYTES BYTES$ DB:PUT-BODY then
   DB:TX-ABORT EXPECT-ALL
   \ A first-leaf callback may fail; no root may then be published.
   [: FAIL-PATHS [: drop -999 throw ;] DB:COMPACT-TO ;] catch -999 = CHECK
   FAIL-PATHS nip FS:EXISTS? 0= CHECK EXPECT-ALL
   COPY-ONLY ;
\ The reader pinned before the edits retains all old record bytes while
\ the writer changes and copies its later committed snapshot.
: PINNED ( -- )
   EXPECT-ALL MODEL PIN-MODEL MODEL-BYTES BYTE-COPY
   WRITER PATHS ['] CHANGE DB:WITH-WRITER
   MODEL AFTER-MODEL MODEL-BYTES BYTE-COPY
   PIN-MODEL MODEL MODEL-BYTES BYTE-COPY EXPECT-ALL
   AFTER-MODEL MODEL MODEL-BYTES BYTE-COPY ;
: REOPEN ( -- )
   READER COPY-PATHS ['] EXPECT-ALL DB:WITH-READ
   READER PATHS ['] EXPECT-ALL DB:WITH-READ ;
\ Guaranteed post-seed cardinality, without random deletion or churn.
: BOUNDARY ( n -- )
   ROWS ! SETUP
   [: WRITER ['] SEED DB:WITH-HANDLE
      WRITER PATHS ['] COPY-ONLY DB:WITH-WRITER REOPEN ;]
   [: DIR$ FS:REMOVE-TREE ;] finally ;
: PACKED-PAIRS ( -- )
   DB:VERIFY
   118 0 do
      i 128 + DB:GET CHECK {: pos:n :}
      i 128 + pos OUT 4039 DB:READ-BODY 4039 = CHECK 1 = CHECK
      OUT 4039 >str 17 4039 BYTES$ STR:= CHECK
      i 246 + DB:GET CHECK {: empty:n :}
      i 246 + empty DB:BODY-INFO 0= CHECK 1 = CHECK
   loop ;
: PACKED-SEED ( -- )
   PATHS DB:CREATE-STORE
   [: [: DB:DENSE-BOOTSTRAP
      118 0 do i 128 + 1 17 4039 BYTES$ DB:PUT-BODY
         i 246 + 1 s" " DB:PUT-BODY loop ;] DB:WITH-TRANSACTION
      PACKED-PAIRS ;] ['] DB:CLOSE finally ;
\ Key-order body packing may use one extra page on a source whose
\ insertion order fills every body frame. The managed profitability
\ check, not a purported universal size invariant, handles this.
: PACKING-COUNTEREXAMPLE ( -- )
   SETUP
   [: WRITER ['] PACKED-SEED DB:WITH-HANDLE
      WRITER PATHS ['] COPY-ONLY DB:WITH-WRITER
      READER COPY-PATHS ['] PACKED-PAIRS DB:WITH-READ
      READER PATHS ['] PACKED-PAIRS DB:WITH-READ
      COPY-PATHS drop FS:FILE-SIZE PATHS drop FS:FILE-SIZE > CHECK
   ;] [: DIR$ FS:REMOVE-TREE ;] finally ;
: CASE-OK? ( -- bool )
   10 PROP:RND% {: shape:n :}
   shape 0= if 0 else
      shape 1 = if 29 else shape 2 = if 30 else
         shape 3 = if 841 else MAX-ROWS 1+ PROP:RND% then then then
   then ROWS !
   SETUP
   [: WRITER ['] SEED DB:WITH-HANDLE
      PIN PATHS ['] PINNED DB:WITH-READ REOPEN
   ;] [: DIR$ FS:REMOVE-TREE ;] finally true ;
: RUN ( -- )
   20261226 1 PROP:RUN-RESET
   0 BOUNDARY 1 BOUNDARY 29 BOUNDARY 30 BOUNDARY
   58 BOUNDARY 59 BOUNDARY 841 BOUNDARY 842 BOUNDARY
   PACKING-COUNTEREXAMPLE
   40 CONFIG PROP-CONFIG:COUNT ! 20261226 CONFIG PROP-CONFIG:SEED !
   CONFIG ['] CASE-OK? PROP:CHECK 0= if -1 throw then
   s" dense compaction checks=" type CHECKS @ . cr ;
RUN
;package
