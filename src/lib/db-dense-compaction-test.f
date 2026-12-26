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
8192 constant MAX-BYTES
TYPED-VARIABLE CONFIG PROP:config
create WRITER DB:HANDLE-BYTES allot
create READER DB:HANDLE-BYTES allot

create BYTES MAX-BYTES allot
create OUT MAX-BYTES allot
create MODEL MAX-ROWS 4 * cells allot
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
   draw 4 = if 457 exit then
   draw 5 = if 464 exit then
   draw 6 = if 465 exit then
   draw 7 = if 928 exit then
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
   PATHS DB:CREATE-STORE DB:TX-BEGIN
   ROWS @ 0 ?do i WRITE-ROW loop
   DB:COMMIT EXPECT-ALL DB:CLOSE ;
: CHANGE ( -- )
   DB:TX-BEGIN ROWS @ 0 ?do
      4 PROP:RND% {: op:n :}
      op 0= if i KEY DB:DELETE CHECK 0 i ROW ! else
         op 1 = if i WRITE-ROW then
      then
   loop DB:COMMIT EXPECT-ALL
   \ Abort a replacement before the shadow: the model is unchanged.
   DB:TX-BEGIN ROWS @ 1 > if 1 KEY 41 s" aborted" DB:PUT-BODY then
   DB:TX-ABORT EXPECT-ALL
   \ A first-leaf callback may fail; no root may then be published.
   [: FAIL-PATHS [: drop -999 throw ;] DB:COMPACT-TO ;] catch -999 = CHECK
   FAIL-PATHS nip FS:EXISTS? 0= CHECK EXPECT-ALL
   COMMITTED-ROOT @ 0 COPY-COST {: predicted:n :}
   COPY-PATHS [: 6 = CHECK ;] DB:COMPACT-TO
   COPY-PATHS drop FS:FILE-SIZE predicted 512 * = CHECK ;
: CASE-OK? ( -- bool )
   10 PROP:RND% {: shape:n :}
   shape 0= if 0 else
      shape 1 = if 29 else shape 2 = if 30 else
         shape 3 = if 841 else MAX-ROWS 1+ PROP:RND% then then then
   then ROWS !
   SETUP
   [: WRITER ['] SEED DB:WITH-HANDLE
      WRITER PATHS ['] CHANGE DB:WITH-WRITER
      READER COPY-PATHS ['] EXPECT-ALL DB:WITH-READ
      READER PATHS ['] EXPECT-ALL DB:WITH-READ
      COPY-PATHS drop FS:FILE-SIZE PATHS drop FS:FILE-SIZE <= CHECK
   ;] [: DIR$ FS:REMOVE-TREE ;] finally true ;
: RUN ( -- )
   40 CONFIG PROP-CONFIG:COUNT ! 20261226 CONFIG PROP-CONFIG:SEED !
   CONFIG ['] CASE-OK? PROP:CHECK 0= if -1 throw then
   s" dense compaction checks=" type CHECKS @ . cr ;
RUN
;package
