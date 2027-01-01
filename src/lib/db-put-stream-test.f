\ db-put-stream-test.f - DB:PUT-STREAM beside DB:PUT-BODY: two stores of one
\ tree id, one written by each, have the same files for bodies of every length
\ about 0, a slot, one piece and two, given in pieces of 1 byte up to all, and
\ for drawn ones; a source that ends early, gives too much or throws leaves
\ nothing, caught outside the transaction or in it, and the handle's next
\ transaction commits; the store's words refuse a source; a body of 64 MB adds
\ less than 1 MB to the process's peak memory.
\ Run: bin/hb --load src/lib/db-put-stream-test.f
require src/lib/test/assert.f
require src/lib/allocator.f
require src/lib/db.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/property.f
require src/lib/reason.f
require src/lib/string.f

package DB-PUT-STREAM-TEST
private
EXPORT DB:PAGE-BYTES
EXPORT DB:PIECE-ROOM
41 constant KIND
32768 constant MOST
create WANT MOST allot
create GOT MOST allot
create PIECE MOST allot
create STORE DB:HANDLE-BYTES allot
create DIR PATH-CAP allot   variable DIR-U
create A-PAGES PATH-CAP allot   variable A-PAGES-U
create A-ROOT PATH-CAP allot   variable A-ROOT-U
create B-PAGES PATH-CAP allot   variable B-PAGES-U
create B-ROOT PATH-CAP allot   variable B-ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: A-PATHS ( -- str str ) A-PAGES A-PAGES-U @ >str A-ROOT A-ROOT-U @ >str ;
: B-PATHS ( -- str str ) B-PAGES B-PAGES-U @ >str B-ROOT B-ROOT-U @ >str ;
: WRITING ( str str [ -- ] -- ) {: pages:str root:str body :}
   STORE pages root body DB:WITH-WRITER ;
: READING ( [ -- ] -- ) {: body :} STORE A-PATHS body DB:WITH-READ ;

\ ---- two stores, one tree id ----
4194304 constant IMAGE-CAP
IMAGE-CAP BUFFER: IMAGE-A
IMAGE-CAP BUFFER: IMAGE-B
: FILE$ ( str ^u8 -- str ) {: path:str buf:^ :}
   buf path buf IMAGE-CAP FS:READ-ALL >str ;
: SAME-FILE? ( str str -- bool ) {: a:str b:str :}
   a IMAGE-A FILE$ b IMAGE-B FILE$ STR:= ;
: SAME-STORES? ( -- bool )
   A-PATHS B-PATHS {: ap:str ar:str bp:str br:str :}
   ap bp SAME-FILE? ar br SAME-FILE? and ;
create NEW-PAGES 4096 allot   variable NEW-PAGES-U
create NEW-ROOT 64 allot   variable NEW-ROOT-U
\ Both stores put back to the one store made, with nothing in it.
: FRESH ( -- )
   NEW-PAGES NEW-PAGES-U @ >str NEW-ROOT NEW-ROOT-U @ >str {: pages:str root:str :}
   A-PATHS root FS:WRITE-ALL pages FS:WRITE-ALL
   B-PATHS root FS:WRITE-ALL pages FS:WRITE-ALL ;
: MADE ( str str -- ) {: pages:str root:str :}
   STORE [: pages root DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;
: SETUP ( -- )
   s" hb-db-put-stream" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" a-pages" A-PAGES FS:JOIN-PATH A-PAGES-U !
   DIR$ s" a-root" A-ROOT FS:JOIN-PATH A-ROOT-U !
   DIR$ s" b-pages" B-PAGES FS:JOIN-PATH B-PAGES-U !
   DIR$ s" b-root" B-ROOT FS:JOIN-PATH B-ROOT-U !
   A-PATHS MADE B-PATHS MADE
   A-PATHS drop NEW-PAGES 4096 FS:READ-ALL NEW-PAGES-U !
   A-PATHS nip NEW-ROOT 64 FS:READ-ALL NEW-ROOT-U ! ;

\ ---- a source ----
variable LEN               \ the bytes WANT holds of the body being put
variable GIVEN             \ those its source has given
variable ENDS              \ how often it said it has no more
: LEFT ( -- n ) LEN @ GIVEN @ - ;
: WANT$ ( n n -- str ) {: key:n len:n :}
   len 0 ?do key 31 * i 7 * + i 9 rshift + >U8 WANT i + c! loop WANT len >str ;
\ The next n bytes, in the one block each piece takes the place of the last in.
: GIVE ( n -- str ) {: n:n :}
   WANT GIVEN @ + PIECE n BYTE-COPY n GIVEN +! PIECE n >str ;
: STREAM ( n n [ -- str ] -- ) {: key:n len:n source :}
   key len WANT$ drop len LEN ! 0 GIVEN ! 0 ENDS !
   key KIND len source DB:PUT-STREAM ;
variable CAP
: CAPPED ( -- str ) LEFT CAP @ min GIVE ;
: HOLDS ( n n -- ) {: key:n len:n :}
   key DB:GET TTRUE {: pos:n :}
   key pos GOT MOST DB:READ-BODY len T= KIND T=
   GOT len >str key len WANT$ STR:= TTRUE ;
: NONE ( n -- ) DB:GET nip TFALSE ;

\ ---- lengths about the bounds ----
create CAPS 1 , 511 , PIECE-ROOM , MOST ,
76 constant ABOUTS
: BOUND ( n -- n ) case
      0 of 0 endof 1 of PAGE-BYTES endof 2 of PIECE-ROOM endof
      PIECE-ROOM 2 * swap
   endcase ;
: LENGTH ( n -- n ) 19 /mod BOUND + 9 - 0 max ;
\ Keys from 110 up, so a head of one length and of the next are both met.
: EACH ( [ n n -- ] -- ) {: put :}
   ABOUTS 4 * 0 do i 110 + i 4 / LENGTH put execute loop ;
: BY-BODY ( n n -- ) {: key:n len:n :} key KIND key len WANT$ DB:PUT-BODY ;
: BY-PIECES ( n n -- )
   over 110 - 3 and cells CAPS + @ CAP !  ['] CAPPED STREAM ;
: BOUNDS-CASE ( -- )
   s" bodies about each bound are stored as PUT-BODY stores them" T-LABEL
   FRESH
   A-PATHS [: [: ['] BY-BODY EACH ;] DB:WITH-TRANSACTION ;] WRITING
   B-PATHS [: [: ['] BY-PIECES EACH ;] DB:WITH-TRANSACTION ;] WRITING
   SAME-STORES? TTRUE
   A-PATHS drop FS:FILE-SIZE 500000 > TTRUE ;

\ ---- drawn bodies and pieces ----
5 constant BODIES
create SIZES BODIES cells allot
create PLAINS BODIES cells allot
create WIDEST BODIES cells allot
variable COUNT
: DRAWN-SIZE ( -- n )
   0 24 PROP:BETWEEN PAGE-BYTES *  -40 40 PROP:BETWEEN + 0 max ;
: DRAW-BODIES ( -- )
   0 COUNT !
   begin COUNT @ BODIES < if 8 PROP:MORE? else false then while
      COUNT @ cells {: at:n :}
      DRAWN-SIZE SIZES at + !
      2 PROP:RND% PLAINS at + !
      1 0 14 PROP:BETWEEN lshift WIDEST at + !
      1 COUNT +!
   repeat ;
\ A plain entry before a body makes a tree page before it.
: EACH-DRAWN ( [ n n -- ] -- ) {: put :}
   COUNT @ 0 ?do
      PLAINS i cells + @ 0<> if i 1+ negate i DB:PUT then
      WIDEST i cells + @ CAP !
      i 1+ SIZES i cells + @ put execute
   loop ;
: DRAWN-PIECE ( -- str ) 1 LEFT CAP @ min PROP:BETWEEN GIVE ;
: SAME-DRAWN? ( -- bool )
   FRESH DRAW-BODIES
   A-PATHS [: [: ['] BY-BODY EACH-DRAWN ;] DB:WITH-TRANSACTION ;] WRITING
   B-PATHS [: [: [: ['] DRAWN-PIECE STREAM ;] EACH-DRAWN ;]
      DB:WITH-TRANSACTION ;] WRITING
   SAME-STORES? ;
TYPED-VARIABLE RUNS PROP:config
: DRAWN-CASE ( -- )
   s" drawn bodies in drawn pieces are stored as PUT-BODY stores them" T-LABEL
   200 RUNS PROP-CONFIG:COUNT !  PROP:DEFAULT-SEED RUNS PROP-CONFIG:SEED !
   RUNS ['] SAME-DRAWN? PROP:CHECK TTRUE ;

\ ---- a source that fails ----
20000 constant CUT-LEN
variable PAGES-WAS
: PAGES-LEN ( -- n ) A-PATHS drop FS:FILE-SIZE ;
\ Gives pieces until little is left, by when the file holds some of the body.
: NEAR-END? ( -- bool ) LEFT 2000 <= dup if PAGES-LEN PAGES-WAS @ > TTRUE then ;
: ENDED ( -- str )
   NEAR-END? 0= if 3000 GIVE exit then
   ENDS @ 0<> if DB:E-DENIED throw then
   1 ENDS ! PIECE 0 >str ;
: LONG ( -- str ) NEAR-END? if PIECE LEFT 1+ >str else 3000 GIVE then ;
: THROWS ( -- str ) NEAR-END? if DB:E-DENIED throw then 3000 GIVE ;
\ B's files made A's.
: KEEP-FILES ( -- )
   A-PATHS B-PATHS {: ap:str ar:str bp:str br:str :}
   bp ap IMAGE-A FILE$ FS:WRITE-ALL  br ar IMAGE-A FILE$ FS:WRITE-ALL
   PAGES-LEN PAGES-WAS ! ;
\ The transaction put, in a store that holds key 1's body, throws code and
\ leaves the files as they were; the same handle's next one commits.
: UNDONE ( [ -- ] n -- ) {: put code:n :}
   FRESH
   A-PATHS [: [: 1 5000 BY-BODY ;] DB:WITH-TRANSACTION
      KEEP-FILES
      put code TTHROWSQ  SAME-STORES? TTRUE
      1 5000 HOLDS 2 NONE
      777 CAP ! [: 3 9000 ['] CAPPED STREAM ;] DB:WITH-TRANSACTION
      3 9000 HOLDS ;] WRITING
   [: DB:VERIFY 1 5000 HOLDS 2 NONE 3 9000 HOLDS ;] READING ;
: CUT ( [ -- str ] -- ) {: source :} 2 CUT-LEN source STREAM ;
\ source's throw of code caught in the transaction, which then only ends.
: CAUGHT ( [ -- str ] n -- ) {: source code:n :}
   [: [: source CUT ;] code TTHROWSQ
      [: 1 DB:GET 2drop ;] DB:E-STATE TTHROWSQ
      [: 4 9 BY-BODY ;] DB:E-STATE TTHROWSQ ;] DB:WITH-TRANSACTION ;
: UNDONE-CASE ( -- )
   s" a source that ends early leaves nothing" T-LABEL
   [: [: ['] ENDED CUT ;] DB:WITH-TRANSACTION ;] DB:E-RANGE UNDONE
   [: ['] ENDED DB:E-RANGE CAUGHT ;] DB:E-STATE UNDONE
   s" and one that gives too much" T-LABEL
   [: [: ['] LONG CUT ;] DB:WITH-TRANSACTION ;] DB:E-RANGE UNDONE
   [: ['] LONG DB:E-RANGE CAUGHT ;] DB:E-STATE UNDONE
   s" and one that throws" T-LABEL
   [: [: ['] THROWS CUT ;] DB:WITH-TRANSACTION ;] DB:E-DENIED UNDONE
   [: ['] THROWS DB:E-DENIED CAUGHT ;] DB:E-STATE UNDONE ;
: TEXT-CASE ( -- )
   s" the wrong length is stated" T-LABEL
   FRESH
   [: A-PATHS [: [: 2 10 [: PIECE 11 >str ;] STREAM ;] DB:WITH-TRANSACTION ;]
      WRITING ;] catch REASON:CAUGHT$
   s" a body of 10 bytes gave 11 with 10 still to come"
   STR:CONTAINS? TTRUE ;
TYPED-VARIABLE MANAGED DB:database
: WRITE-CASE ( -- )
   s" DB:WRITE undoes a source's throw too" T-LABEL
   FRESH A-PATHS MANAGED DB:CONFIGURE  PAGES-LEN PAGES-WAS !
   [: MANAGED [: [: DB:TX-BEGIN [: ['] THROWS CUT ;] DB:E-DENIED TTHROWSQ
         DB:COMMIT ;] DB:WRITE ;] DB:WITH-SESSION ;] DB:E-STATE TTHROWSQ
   777 CAP !
   MANAGED [: [: 2 NONE 3 9000 ['] CAPPED STREAM ;] DB:UPDATE ;] DB:WITH-SESSION
   MANAGED [: [: DB:VERIFY 2 NONE 3 9000 HOLDS ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;

\ ---- what the word and its source may ask ----
: REFUSED ( [ -- ] -- ) DB:E-STATE TTHROWSQ ;
: NEVER ( -- str ) DB:E-DENIED throw ;
: EMPTY-CASE ( -- )
   s" an empty body never calls its source" T-LABEL
   FRESH
   A-PATHS [: [: 1 0 ['] NEVER STREAM ;] DB:WITH-TRANSACTION 1 0 HOLDS ;] WRITING ;
\ Each of the store's words refuses, and the body goes on.
: MEDDLES ( -- str )
   [: 1 DB:GET 2drop ;] REFUSED   [: -1 1 DB:PUT ;] REFUSED
   [: 1 KIND s" x" DB:PUT-BODY ;] REFUSED
   [: 1 KIND 1 ['] NEVER DB:PUT-STREAM ;] REFUSED
   [: 1 DB:DELETE drop ;] REFUSED   [: DB:VERIFY ;] REFUSED
   ['] DB:TX-BEGIN REFUSED   ['] DB:TX-ABORT REFUSED
   ['] DB:COMMIT REFUSED   ['] DB:CLOSE REFUSED
   LEFT 3000 min GIVE ;
: MEDDLES-CASE ( -- )
   s" the store's words refuse a source" T-LABEL
   FRESH
   A-PATHS [: [: 1 9000 ['] MEDDLES STREAM ;] DB:WITH-TRANSACTION ;] WRITING
   [: DB:VERIFY 1 9000 HOLDS ;] READING ;
: ASKED ( n n n -- ) ['] NEVER DB:PUT-STREAM ;
: CHECKS-CASE ( -- )
   s" it refuses what PUT-BODY refuses, the transaction as it was" T-LABEL
   FRESH
   A-PATHS [: [: 1 KIND 5 ASKED ;] REFUSED
      [: [: 0 KIND 5 ASKED ;] REFUSED  [: 1 0 5 ASKED ;] REFUSED
         [: 1 KIND -1 ASKED ;] REFUSED
         5 77 DB:PUT  [: 1 KIND 5 ASKED ;] DB:E-PLAIN-VALUE TTHROWSQ
         6 78 DB:PUT ;] DB:WITH-TRANSACTION ;] WRITING
   [: 5 DB:GET TTRUE 77 T= 6 DB:GET TTRUE 78 T=
      [: 1 KIND 5 ASKED ;] DB:E-READ-ONLY TTHROWSQ ;] READING ;

\ ---- memory ----
HB-TARGET-WINDOWS? 0= [if]
$20 constant MAXRSS-OFF    \ ru_maxrss, past ru_utime and ru_stime
create USAGE $90 allot     \ struct rusage
PROCESS-SYMBOLS
FUNCTION: RESOURCE-USAGE getrusage ( n ^u8 -- i32 ) ;FUNCTION
1048576 constant MB
\ The most bytes the process has had resident; the kernel counts kB on Linux.
: PEAK ( -- n )
   0 USAGE RESOURCE-USAGE 0 T=
   USAGE MAXRSS-OFF + LE:U64@ HB-TARGET-MACOS? 0= if 1024 * then ;
64 MB * constant LARGE
16384 constant BLOCK
\ The len bytes from offset from of the large body, both whole cells.
: LARGE! ( ^u8 n n -- ) {: p:^ from:n len:n :}
   len 0 do from i + 31 * p i + LE:U64! 8 +loop ;
: LARGE-PIECE ( -- str )
   PIECE GIVEN @ BLOCK LARGE!  BLOCK GIVEN +!  PIECE BLOCK >str ;
: PUT-LARGE ( n n -- ) {: key:n len:n :}
   0 GIVEN !
   [: key KIND len ['] LARGE-PIECE DB:PUT-STREAM ;] DB:WITH-TRANSACTION ;
\ Holding the whole body shows that the peak was low enough to see one.
: WHOLE-READS ( n -- ) {: before:n :}
   HEAP:ALLOCATOR LARGE ALLOC:BYTES drop {: p:^ :}
   [: p 0 LARGE LARGE!  PEAK before - 32 MB * > TTRUE
      2 2 DB:GET TTRUE p LARGE >str DB:BODY-MATCH? TTRUE ;]
   [: HEAP:ALLOCATOR p ALLOC:FREE ;] finally ;
: MEASURED ( -- )
   1 MB PUT-LARGE  PEAK {: before:n :}
   2 LARGE PUT-LARGE  PEAK before - MB < TTRUE
   before WHOLE-READS ;
: MEMORY-CASE ( -- )
   s" a body of 64 MB adds less than 1 MB to the peak" T-LABEL
   FRESH A-PATHS ['] MEASURED WRITING ;
[then]
HB-TARGET-WINDOWS? [if]
: MEMORY-CASE ( -- ) ;
[then]

: CASES ( -- )
   BOUNDS-CASE DRAWN-CASE UNDONE-CASE TEXT-CASE WRITE-CASE
   EMPTY-CASE MEDDLES-CASE CHECKS-CASE MEMORY-CASE ;
: RUN ( -- )
   T-RESET SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally T-REPORT ;
RUN
;package
