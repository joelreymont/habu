\ db-compaction-test.f - COMPACT-TO copies a store to a new pair before and
\ after a change that deletes a value, adds a body and puts a zero, on
\ stores in a fresh private directory; a reader then opens each pair: the
\ first copy holds the old map, the store and the second copy the new.
require src/lib/db.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package DB-COMPACTION-TEST
private
create WRITER DB:HANDLE-BYTES allot
create READER DB:HANDLE-BYTES allot
create BYTES 1837 allot
create RESULT 1837 allot
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create LEGACY-PAGES-AT PATH-CAP allot
variable LEGACY-PAGES-U
create LEGACY-ROOT-AT PATH-CAP allot
variable LEGACY-ROOT-U
create SHADOW-PAGES-AT PATH-CAP allot
variable SHADOW-PAGES-U
create SHADOW-ROOT-AT PATH-CAP allot
variable SHADOW-ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
\ The path DIR/name into at, its length into len.
: PLACE ( str ^u8 ^n -- ) {: name:str at:^u8 len:^n :}
   DIR$ name at FS:JOIN-PATH len ! ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-compaction" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   s" pages" PAGES-AT PAGES-U PLACE
   s" root" ROOT-AT ROOT-U PLACE
   s" legacy-pages" LEGACY-PAGES-AT LEGACY-PAGES-U PLACE
   s" legacy-root" LEGACY-ROOT-AT LEGACY-ROOT-U PLACE
   s" shadow-pages" SHADOW-PAGES-AT SHADOW-PAGES-U PLACE
   s" shadow-root" SHADOW-ROOT-AT SHADOW-ROOT-U PLACE ;
: CHECK ( bool -- ) 0= if -1 throw then ;
: PATHS ( -- str str ) PAGES-AT PAGES-U @ >str ROOT-AT ROOT-U @ >str ;
: LEGACY ( -- str str )
   LEGACY-PAGES-AT LEGACY-PAGES-U @ >str LEGACY-ROOT-AT LEGACY-ROOT-U @ >str ;
: SHADOW ( -- str str )
   SHADOW-PAGES-AT SHADOW-PAGES-U @ >str SHADOW-ROOT-AT SHADOW-ROOT-U @ >str ;
\ The kind and size of the body at id, copied into out.
: BODY ( n ^u8 n -- n n ) {: id:n out:^u8 cap:n :}
   id DB:GET CHECK {: head:n :} id head out cap DB:READ-BODY ;
: SEED ( -- )
   900 0 do i -900 + i 1+ 33 * DB:PUT loop
   99 400 DB:PUT ;
: SCALARS ( -- )
   DB:VERIFY
   900 0 do
      i -900 + DB:GET CHECK
      i 1+ 33 * = CHECK
   loop ;
: BEFORE ( -- )
   SCALARS 99 DB:GET CHECK 400 = CHECK ;
\ The plain value at 99, a key above 0, holds back the store's first body
\ until 99 goes; once the store holds a body, a plain value at a key above
\ 0 is rejected too. Each rejection leaves the transaction as it was.
: UPGRADE ( -- )
   [: 5 41 BYTES 1837 >str DB:PUT-BODY ;] catch DB:E-PLAIN-VALUE = CHECK
   99 DB:DELETE CHECK
   5 41 BYTES 1837 >str DB:PUT-BODY
   [: 7 9 DB:PUT ;] catch DB:E-PLAIN-VALUE = CHECK
   7 DB:GET nip 0= CHECK
   -271 0 DB:PUT ;
: AFTER ( -- )
   DB:VERIFY
   900 0 do
      i -900 + DB:GET CHECK
      i 629 = if 0 else i 1+ 33 * then = CHECK
   loop
   99 DB:GET 0= CHECK drop
   5 RESULT 1837 BODY 1837 = CHECK 41 = CHECK
   RESULT 1837 >str BYTES 1837 >str STR:= CHECK ;
: MADE ( -- )
   PATHS DB:CREATE-STORE
   ['] SEED DB:WITH-TRANSACTION BEFORE
   LEGACY [: 6 = CHECK ;] DB:COMPACT-TO
   ['] UPGRADE DB:WITH-TRANSACTION AFTER
   SHADOW [: 6 = CHECK ;] DB:COMPACT-TO
   DB:CLOSE ;
: CASES ( -- )
   1837 0 do i 31 * 255 and >U8 BYTES i + c! loop
   WRITER ['] MADE DB:WITH-HANDLE
   READER LEGACY ['] BEFORE DB:WITH-READ
   READER PATHS ['] AFTER DB:WITH-READ
   READER SHADOW ['] AFTER DB:WITH-READ
   s" compacted v1 and v3 reopened: 900 scalar values, one 1837-byte body" type cr ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
