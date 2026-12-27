\ case.f - what the stores beside it hold, and the words that wrote them.
\ `open` and `collected` are stores of page VERSION 1, which only a Habu whose
\ DB writes that form can make: at Habu commit d13d06087ddc, for a new
\ directory DIR,
\    printf '%s\n' 'require test/fixtures/db-old/case.f' \
\      's" DIR" false DB-OLD-CASE:MAKE-OPEN' | bin/hb
\ and MAKE-COLLECTED. Each run ends in EXIT-CODE with a writer's transaction
\ open, whose pages stay past the committed root. `cells`, by MAKE-CELLS (DIR
\ alone), holds no body. true instead of false adds
\ the 1 MB body, which is not kept here.
require src/lib/db.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/vector.f

package DB-OLD-CASE
private
EXPORT DB:GC-ATTEMPT
TYPED-VARIABLE STORE DB:database
TYPED-VARIABLE BYTES ^VEC:vector<u8>
create PAGES PATH-CAP allot   variable PAGES-U
create ROOT PATH-CAP allot   variable ROOT-U
variable LARGE
create RAW DB:HANDLE-BYTES allot
3 constant EXIT-CODE
public
400 constant SCALARS        \ keys -400 to -1 hold SCALAR
6 constant LONG-KEY         \ the first body written, at offset 0 of its page
5000 constant LONG-LEN
7 constant LARGE-KEY
1048576 constant LARGE-LEN
$7FFFFFFFFFFFFFFF constant LAST-KEY       \ the largest there is
$8000000000000000 constant LEAST
: SCALAR ( n -- n ) 7919 * ;
\ The other cells beside the bodies by key, to 0 and above it, where a store
\ with bodies takes no value above 0.
: LOW-CELLS ( [ n n -- ] -- ) {: each :}
   LEAST LEAST each execute  LEAST 1+ LAST-KEY each execute  -1000 0 each execute
   SCALARS 0 do i SCALARS - dup SCALAR each execute loop
   0 LAST-KEY each execute ;
: HIGH-CELLS ( [ n n -- ] -- ) {: each :}
   10 0 each execute  11 -5 each execute  12 LEAST each execute ;
\ What `cells` holds.
: ONLY-CELLS ( [ n n -- ] -- ) {: each :}
   LEAST LAST-KEY each execute  -1 -1 each execute  0 0 each execute
   1 1 each execute  2 LEAST each execute  3 LAST-KEY each execute
   LAST-KEY LAST-KEY each execute ;
: KIND-OF ( n -- n ) 200 mod 1+ ;
\ Each body kept as its key and length, by key.
: EACH-BODY ( [ n n -- ] bool -- ) {: each large:bool :}
   1 0 each execute  2 1 each execute  3 463 each execute
   4 464 each execute  5 465 each execute  LONG-KEY LONG-LEN each execute
   large if LARGE-KEY LARGE-LEN each execute then
   160 100 do i i 100 - 17 * each execute loop
   LAST-KEY 300 each execute ;
\ The len bytes of key's body, its last writing's or an earlier one's, lent
\ until the next call.
: BODY-OF ( n n bool -- str ) {: key:n len:n last:bool :}
   BYTES @ dup 0= if drop HEAP:ALLOCATOR VEC:NEW-BYTES dup BYTES ! then
   {: v:^ :} v len VEC:RESIZE-N
   key 31 * last if 101 + then {: seed:n :}
   len 0 ?do seed i 7 * + i 8 rshift + 255 and >U8 v i VEC:AT c! loop
   v VEC:BYTES ;
private
: PATHS ( -- str str ) PAGES PAGES-U @ >str ROOT ROOT-U @ >str ;
: PLACE ( str bool -- ) {: dir:str large:bool :}
   large if 1 else 0 then LARGE !
   dir FS:MAKE-DIR
   dir s" pages" PAGES FS:JOIN-PATH PAGES-U !
   dir s" root" ROOT FS:JOIN-PATH ROOT-U !
   PATHS STORE DB:CONFIGURE ;
: WRITTEN ( n n bool -- ) {: key:n len:n last:bool :}
   key key KIND-OF key len last BODY-OF DB:PUT-BODY ;
: REPLACED? ( n -- bool ) {: key:n :} key 100 >= key 120 < and ;
: WRITE-FIRST ( n n -- ) {: key:n len:n :}
   key LONG-KEY <> if key len key REPLACED? 0= WRITTEN then ;
: WRITE-LAST ( n n -- ) {: key:n len:n :}
   key REPLACED? if key len true WRITTEN then ;
\ Keys 100 to 119 with bytes REPLACE changes, and 200 to 219, which it deletes.
: FILL ( -- )
   LONG-KEY LONG-LEN true WRITTEN
   ['] DB:PUT LOW-CELLS  ['] DB:PUT HIGH-CELLS
   ['] WRITE-FIRST LARGE @ 0<> EACH-BODY
   220 200 do i 700 true WRITTEN loop ;
: REPLACE ( -- )
   ['] WRITE-LAST false EACH-BODY
   220 200 do i DB:DELETE drop loop ;
: UPDATE ( [ -- ] -- ) {: body :} STORE [: body DB:UPDATE ;] DB:WITH-SESSION ;
: EMPTY ( str bool -- )
   PLACE RAW [: PATHS DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;
: CREATED ( str bool -- ) EMPTY  ['] FILL UPDATE ;
\ A body not worth keeping grows the file until a collection is worth it.
: COLLECT ( -- )
   [: 300 LARGE-LEN true WRITTEN ;] UPDATE  [: 300 DB:DELETE drop ;] UPDATE
   2 0 do STORE GC-ATTEMPT drop loop ;
: ENDED ( -- )
   [: 300 LONG-LEN true WRITTEN
      s" a writer ended in its transaction" EXIT-CODE die ;] UPDATE ;
public
: MAKE-OPEN ( str bool -- ) CREATED  ['] REPLACE UPDATE  ENDED ;
: MAKE-COLLECTED ( str bool -- ) CREATED COLLECT  ['] REPLACE UPDATE  ENDED ;
: MAKE-CELLS ( str -- ) false EMPTY  [: ['] DB:PUT ONLY-CELLS ;] UPDATE ;
;package
