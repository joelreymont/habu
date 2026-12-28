\ db-body-form-test.f - the bodies of a store (db.f's header): of every length
\ about 0, 8 bytes, a slot, one piece and two, of 1 MB and of 17 MB, read at
\ once after they are put, once their slots are written, after the commit and
\ by a new open, whole and by ranges at every end of a piece; every bit of a
\ body, its zeros and its check flipped, refused in an open that reads them all
\ and through a served store's client; bodies of a slot read in turn; a body
\ asked at another key or place, moved, or whose head claims more than the
\ store; a later piece that starts as a body's head; a body sent through a
\ served store's client with a slot that starts as a tree page; and a store
\ whose second commit was cut at each slot, which opens at its first.
\ Run: bin/hb --load src/lib/db-body-form-test.f
require src/lib/test/assert.f
require src/lib/db.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/le.f
require src/lib/net/http-arena.f
require src/lib/net/http.f
require src/lib/net/http-request.f
require src/lib/net/http-router.f
require src/lib/os-file.f
require src/lib/process.f
require src/lib/string.f

package DB-BODY-FORM-TEST
private
EXPORT DB:BODY-HEAD
EXPORT DB:PIECE-CHECK
EXPORT DB:PIECE-ROOM
EXPORT DB:PIECE-BYTES
EXPORT DB:PAGE-BYTES
EXPORT DB:STAT-PAGE-READS
EXPORT DB:UINT!
EXPORT DB:PAGE-MAGIC
EXPORT DB:PAGE-VERSION
EXPORT DB:TREE-ID
EXPORT DB:COMMITTED-END
41 constant KIND
17 1048576 * constant MOST
MOST BUFFER: WANT
MOST BUFFER: GOT
create STORE DB:HANDLE-BYTES allot
create DIR PATH-CAP allot   variable DIR-U
create PAGES PATH-CAP allot   variable PAGES-U
create ROOT PATH-CAP allot   variable ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PATHS ( -- str str ) PAGES PAGES-U @ >str ROOT ROOT-U @ >str ;
create SOCK PATH-CAP allot   variable SOCK-U
create CACHES PATH-CAP allot   variable CACHES-U
create STORES PATH-CAP allot   variable STORES-U
: SOCK$ ( -- str ) SOCK SOCK-U @ >str ;
: CACHES$ ( -- str ) CACHES CACHES-U @ >str ;
\ The store is one that DB:SERVE of the directory names alpha.
: SETUP ( -- )
   s" hb-db-body-form" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" alpha" STORES FS:JOIN-PATH STORES-U !  STORES STORES-U @ >str {: dir:str :}
   dir FS:MAKE-DIR
   dir s" pages" PAGES FS:JOIN-PATH PAGES-U !  dir s" root" ROOT FS:JOIN-PATH ROOT-U !
   DIR$ s" s" SOCK FS:JOIN-PATH SOCK-U !
   DIR$ s" cache" CACHES FS:JOIN-PATH CACHES-U !  CACHES$ FS:MAKE-DIR ;
: GONE ( -- ) PATHS FS:REMOVE-FILE FS:REMOVE-FILE ;
\ A store whose one commit is body's.
: MADE ( [ -- ] -- ) {: body :}
   STORE [: PATHS DB:CREATE-STORE body DB:WITH-TRANSACTION DB:CLOSE ;] DB:WITH-HANDLE ;
: READING ( R [ R -- S ] -- S ) {: body :} STORE PATHS body DB:WITH-READ ;

\ The body of key, len bytes, in WANT.
: WANT$ ( n n -- str ) {: key:n len:n :}
   len 0 ?do key 31 * i 7 * + i 9 rshift + >U8 WANT i + c! loop WANT len >str ;
: PUT ( n n -- ) {: key:n len:n :} key KIND key len WANT$ DB:PUT-BODY ;
: AT ( n -- n ) DB:GET TTRUE ;
\ Whether the body of key at pos is the len bytes it was put with.
: HOLDS? ( n n n -- bool ) {: key:n pos:n len:n :}
   key pos GOT MOST DB:READ-BODY {: kind:n size:n :}
   kind KIND = size len = and GOT size >str key len WANT$ STR:= and ;
: HOLDS ( n n -- ) {: key:n len:n :} key key AT len HOLDS? TTRUE ;

\ ---- lengths and ranges ----
128 constant MOST-BODIES
create LENGTHS MOST-BODIES cells allot   variable BODIES
: LENGTH ( n -- n ) 1- cells LENGTHS + @ ;
: LENGTH+ ( n -- ) LENGTHS BODIES @ cells + ! 1 BODIES +! ;
: ABOUT ( n -- ) {: len:n :} 10 -9 do len i + dup 0< if drop else LENGTH+ then loop ;
: LENGTHS-MADE ( -- )
   0 BODIES !  0 ABOUT  PAGE-BYTES ABOUT  PIECE-ROOM ABOUT
   PIECE-ROOM 2 * ABOUT  1048576 LENGTH+  MOST LENGTH+  45 LENGTH+ ;
: ALL ( -- ) BODIES @ 1+ 1 do i i LENGTH HOLDS loop ;
: PART ( n str -- n ) {: at:n s:str :}
   s STR:DATA GOT at + s STR:LEN BYTE-COPY at s STR:LEN + ;
\ Bytes from up to end of the body of key, which WANT holds, cut to the body.
: RANGE-HOLDS ( n n n -- ) {: key:n from:n end:n :}
   from 0 max key LENGTH min {: a:n :} end key LENGTH min a max a - {: len:n :}
   0 key key AT a len ['] PART DB:BODY-RANGE len T=
   GOT len >str WANT a + len >str STR:= TTRUE ;
\ The ranges about each end of a piece, and on both sides of the first ones.
: RANGES ( n -- ) {: key:n :}
   key key LENGTH WANT$ {: want:str :}
   key key AT BODY-HEAD {: kind:n size:n start:n :}
   size start + PIECE-ROOM / 2 + 0 do
      i PIECE-ROOM * start - {: cut:n :}
      key cut 1- cut RANGE-HOLDS  key cut cut 1+ RANGE-HOLDS
      key cut 9 - cut 9 + RANGE-HOLDS
      i 3 < if key 0 cut RANGE-HOLDS key cut size RANGE-HOLDS then
   loop ;
: ALL-RANGES ( -- ) BODIES @ 1+ 1 do i RANGES loop ;
: LENGTH-CASES ( -- )
   LENGTHS-MADE
   [: s" a body reads as it was put, at once and when its slots are written" T-LABEL
      BODIES @ 1+ 1 do i i LENGTH PUT i i LENGTH HOLDS loop ALL
      s" and so do its ranges" T-LABEL ALL-RANGES ;] MADE
   s" a new open reads every body and range" T-LABEL
   [: ALL ALL-RANGES DB:VERIFY ;] READING
   GONE ;

\ ---- every bit ----
\ Bodies of one length, as many as each has bits; the one at place i has its
\ bit i flipped. Keys from 128 to 16,383 are two bytes in a head.
200 constant FIRST-KEY
variable BITS
variable LEN
: KEY ( n -- n ) FIRST-KEY + ;
: EACH-PUT ( -- ) BITS @ 0 do i KEY LEN @ PUT loop ;
: EACH-HOLDS ( -- ) BITS @ 0 do i KEY LEN @ HOLDS loop ;
: ON-PAGES ( R [ R fd -- S ] -- S ) {: body :}
   PATHS drop FS:OPEN-RDWR-NOFOLLOW {: f:fd :}
   [: f body execute ;] [: f FD>N OS-FILE:CLOSE ;] finally ;
create ONE 8 allot
\ Bit bit of the byte at position at.
: FLIP ( fd n n -- ) {: f:fd at:n bit:n :}
   f FD>N ONE 1 at PAGE-BYTES - OS-FILE:PREAD 1 T=
   ONE c@ 1 bit lshift xor >U8 ONE c!
   f FD>N ONE 1 >str at PAGE-BYTES - OS-FILE:PWRITE 1 T= ;
create PLACES 16384 cells allot
: PLACE@ ( n -- n ) cells PLACES + @ ;
: PLACES-KEPT ( -- ) BITS @ 0 do i KEY AT PLACES i cells + ! loop ;
: EACH-FLIPPED ( fd -- ) {: f:fd :}
   BITS @ 0 do f i PLACE@ i 3 rshift + i 7 and FLIP loop ;
\ Whether the body of key at pos is refused.
: REFUSED? ( n n -- bool ) {: key:n pos:n :}
   [: key pos GOT MOST DB:READ-BODY 2drop ;] catch {: code:n :}
   code 0<> code DB:E-CORRUPT <> and if code throw then code 0<> ;
: MISSED ( -- n ) 0 BITS @ 0 do i KEY dup AT REFUSED? 0= if 1+ then loop ;
\ A served store's client, over the unix listener of an HTTP server here.
\ SERVING runs body in a snapshot of it and SENDING in a transaction.
TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE ROUTE DB:route
TYPED-VARIABLE CLIENT DB:database
HB-TARGET-WINDOWS? 0= [if]
: SERVED ( HTTP:request HTTP:response -- )
   drop HTTP:TAKE-OVER DIR$ ['] HTTP:STOPPING? DB:SERVE ;
: ATTACHED ( [ -- ] -- ) {: body :}
   SOCK$ ROUTE DB-ROUTE:SOCKET !  PROCESS:EUID ROUTE DB-ROUTE:UID !
   s" /client-store" ROUTE DB-ROUTE:PATH !
   $7F000001 CFG HTTP-CONFIG:ADDRESS !  0 CFG HTTP-CONFIG:PORT !
   10000 >MS CFG HTTP-CONFIG:IDLE !  SOCK$ CFG HTTP-CONFIG:UNIX !
   HTTP:ROUTES-RESET  s" GET" s" /client-store" [: SERVED ;] HTTP:ROUTE
   CFG HTTP:START
   [: ROUTE s" alpha" CACHES$ s" test-token-1" CLIENT DB:ATTACH TTRUE
      body [: CLIENT DB:DETACH ;] finally ;] [: HTTP:STOP ;] finally ;
: SERVING ( [ -- ] -- ) {: body :} [: CLIENT [: body DB:SNAPSHOT ;] DB:WITH-SESSION ;] ATTACHED ;
: SENDING ( [ -- ] -- ) {: body :} [: CLIENT [: body DB:UPDATE ;] DB:WITH-SESSION ;] ATTACHED ;
[then]
HB-TARGET-WINDOWS? [if]
\ No client's route is on Windows, so the file is read once more, or written.
: SERVING ( [ -- ] -- ) READING ;
: SENDING ( [ -- ] -- ) {: body :} STORE PATHS [: body DB:WITH-TRANSACTION ;] DB:WITH-WRITER ;
[then]
\ Bodies of len bytes, size with head, zeros and check, one for each bit.
: BITS-CASE ( n n -- ) {: len:n size:n :}
   len LEN !  size 8 * BITS !  ['] EACH-PUT MADE
   [: PLACES-KEPT EACH-HOLDS  1 PLACE@ 0 PLACE@ - size T= ;] READING
   s" a served store's client reads each body" T-LABEL
   ['] EACH-HOLDS SERVING
   ['] EACH-FLIPPED ON-PAGES
   s" a body with any bit, of its zeros and check too, flipped is refused" T-LABEL
   [: MISSED 0 T= ;] READING
   s" and so it is through a served store's client" T-LABEL
   [: MISSED 0 T= ;] SERVING
   ['] EACH-FLIPPED ON-PAGES
   s" and read again once it is put right" T-LABEL
   ['] EACH-HOLDS READING  GONE ;

\ ---- a body of two pieces, one bit at a time ----
4300 constant TWO-LEN
4320 constant TWO-SIZE
: TWO-REFUSED? ( -- bool ) [: 1 1 AT REFUSED? ;] READING ;
\ How many of its bits, flipped, leave the body read.
: TWO-MISSED ( fd -- n ) {: f:fd :}
   0 TWO-SIZE 8 * 0 do
      0 PLACE@ i 3 rshift + {: at:n :}
      f at i 7 and FLIP  TWO-REFUSED? 0= if 1+ then  f at i 7 and FLIP
   loop ;
: TWO-CASE ( -- )
   s" a body of two pieces with any bit flipped is refused" T-LABEL
   [: 1 TWO-LEN PUT 2 9 PUT ;] MADE
   [: 1 AT PLACES !  2 AT 1 AT - TWO-SIZE T= ;] READING
   ['] TWO-MISSED ON-PAGES 0 T=
   [: 1 TWO-LEN HOLDS ;] READING ;

\ ---- places and heads ----
: READS ( [ -- ] -- n ) {: body :}
   DB:TELEMETRY-RESET true DB:TELEMETRY! body execute STAT-PAGE-READS DB:TELEMETRY@ ;
: PLACE-CASES ( -- )
   \ The store of TWO-CASE, whose second body follows the first.
   [: s" a body asked for another key is refused" T-LABEL
      2 1 AT REFUSED? TTRUE  1 2 AT REFUSED? TTRUE
      s" and at a place no body starts at" T-LABEL
      TWO-SIZE 8 / 1 do 1 1 AT i 8 * + REFUSED? 0= if i 0 T= then loop
      8 1 do 1 1 AT i + REFUSED? TTRUE loop
      s" and past the bodies" T-LABEL
      1 2 AT 1024 + REFUSED? TTRUE  1 1 40 lshift REFUSED? TTRUE
      1 $7FFFFFFFFFFFFFF8 REFUSED? TTRUE  1 8 REFUSED? TTRUE ;] READING
   GONE ;
\ Key 1's body of 5,000 bytes, whose second piece starts as the head of a body
\ of key 7 of len bytes.
: HEADED-PUT ( n -- ) {: len:n :}
   1 5000 WANT$ {: bytes:str :}
   7 WANT 4084 + UINT! KIND swap UINT! len swap UINT! drop
   1 KIND bytes DB:PUT-BODY ;
: LATER-REFUSED ( -- )
   [: 7 1 AT PIECE-BYTES + REFUSED? TTRUE
      1 1 AT GOT MOST DB:READ-BODY 2drop
      7 1 AT PIECE-BYTES + REFUSED? TTRUE ;] READING GONE ;
: LATER-CASE ( -- )
   s" a later piece that starts as a body's head is no body, checked before or not" T-LABEL
   [: 913 HEADED-PUT ;] MADE LATER-REFUSED
   [: 1500 HEADED-PUT ;] MADE LATER-REFUSED ;
\ Key 3's body of 2,000 bytes, a transaction's first, whose second slot starts
\ as this tree's page of that slot.
: LIKE$ ( -- str )
   3 2000 WANT$
   WANT PAGE-BYTES + 4 - {: p:^u8 :}
   PAGE-MAGIC PAGE-VERSION + p LE:U64!  PAGE-VERSION p 8 + LE:U64!
   TREE-ID @ p 16 + LE:U64!  3 p 24 + LE:U64! ;
: LIKE-CASE ( -- )
   s" a body with a slot that starts as a tree page is sent whole" T-LABEL
   [: ;] MADE
   [: COMMITTED-END @ 1 T=  3 KIND LIKE$ DB:PUT-BODY ;] SENDING
   [: 3 3 AT GOT MOST DB:READ-BODY 2000 T= KIND T=
      GOT 2000 >str LIKE$ STR:= TTRUE DB:VERIFY ;] READING GONE ;
: IN-TURN-CASE ( -- )
   s" bodies of one slot read in turn are read from the file once" T-LABEL
   [: 1 20 PUT 2 20 PUT ;] MADE
   [: 1 AT PAGE-BYTES / 2 AT PAGE-BYTES / T=
      1 20 HOLDS
      [: 5 0 do 2 20 HOLDS 1 20 HOLDS loop ;] READS 0 T= ;] READING ;
\ The bytes of a file from position at.
create RAW PIECE-BYTES 2 * allot
: RAW@ ( fd n n -- ) {: f:fd at:n len:n :}
   f FD>N RAW len at PAGE-BYTES - OS-FILE:PREAD len T= ;
: RAW! ( fd n n -- ) {: f:fd at:n len:n :}
   f FD>N RAW len >str at PAGE-BYTES - OS-FILE:PWRITE len T= ;
: FIRST-OVER-SECOND ( fd -- ) {: f:fd :}
   f 0 PLACE@ 112 RAW@  f 1 PLACE@ 112 RAW! ;
: MOVED-CASE ( -- )
   s" a body whole at the place of another is refused" T-LABEL
   GONE  [: 1 100 PUT 2 100 PUT 3 100 PUT ;] MADE
   [: 1 AT PLACES !  2 AT PLACES 1 cells + ! ;] READING
   ['] FIRST-OVER-SECOND ON-PAGES
   [: 1 100 HOLDS  1 2 AT REFUSED? TTRUE  2 2 AT REFUSED? TTRUE  3 100 HOLDS ;]
   READING  GONE ;
\ The head of key 1 made to claim size bytes, its first piece's check made to
\ match by the store's own words.
: CLAIM ( n fd -- ) {: size:n f:fd :}
   f 0 PLACE@ PIECE-BYTES RAW@
   1 RAW UINT! KIND swap UINT! size swap UINT! drop
   RAW PIECE-ROOM 0 PLACE@ PIECE-CHECK RAW PIECE-ROOM + LE:U64!
   f 0 PLACE@ PIECE-BYTES RAW! ;
: CLAIMED ( n -- ) ['] CLAIM ON-PAGES ;
\ In an open, for the identity of its tree.
: CLAIM-CASE ( -- )
   s" a head under its own check that claims more than the store is refused" T-LABEL
   [: 1 5000 PUT 2 5000 PUT ;] MADE  [: 1 AT PLACES ! ;] READING
   [: 1048576 CLAIMED ;] READING  [: 1 1 AT REFUSED? TTRUE ;] READING
   [: 1 60 lshift CLAIMED ;] READING  [: 1 1 AT REFUSED? TTRUE ;] READING
   [: $7FFFFFFFFFFFFFFF CLAIMED ;] READING  [: 1 1 AT REFUSED? TTRUE ;] READING
   s" and one that claims what is there is not" T-LABEL
   [: 5000 CLAIMED ;] READING
   [: 1 1 AT BODY-HEAD drop 5000 T= KIND T= ;] READING
   GONE ;

\ ---- a commit cut short ----
65536 constant IMAGE-CAP
create IMAGE IMAGE-CAP allot
create ROOT-WAS 64 allot   variable ROOT-WAS-U
variable FIRST-END         \ the pages file's bytes after the first commit
: FIRST-PUT ( -- ) 1 700 PUT 2 45 PUT 3 9000 PUT -7 77 DB:PUT ;
: SECOND-PUT ( -- ) 2 600 PUT 4 45 PUT 5 9000 PUT -7 78 DB:PUT ;
: PAGES-LEN ( -- n ) PATHS drop FS:FILE-SIZE ;
: FIRST-HOLDS ( -- )
   DB:VERIFY  1 700 HOLDS 2 45 HOLDS 3 9000 HOLDS -7 AT 77 T=
   4 DB:GET nip TFALSE  5 DB:GET nip TFALSE ;
: CUT-CASE ( -- )
   s" a store whose second commit was cut at any slot opens at its first" T-LABEL
   ['] FIRST-PUT MADE  PAGES-LEN FIRST-END !
   PATHS nip ROOT-WAS 64 FS:READ-ALL ROOT-WAS-U !
   STORE PATHS [: ['] SECOND-PUT DB:WITH-TRANSACTION
      2 600 HOLDS 5 9000 HOLDS ;] DB:WITH-WRITER
   PATHS drop IMAGE IMAGE-CAP FS:READ-ALL {: whole:n :}
   whole FIRST-END @ > TTRUE
   PATHS nip ROOT-WAS ROOT-WAS-U @ >str FS:WRITE-ALL
   whole PAGE-BYTES + FIRST-END @ do
      PATHS drop IMAGE i >str FS:WRITE-ALL
      ['] FIRST-HOLDS READING
      STORE PATHS ['] FIRST-HOLDS DB:WITH-WRITER
      PAGES-LEN FIRST-END @ T=
   PAGE-BYTES +loop GONE ;

: CASES ( -- )
   LENGTH-CASES
   \ 45 bytes after a head of 4, 7 zeros and the check; and more than a slot.
   45 64 BITS-CASE  600 616 BITS-CASE
   TWO-CASE PLACE-CASES LATER-CASE LIKE-CASE IN-TURN-CASE MOVED-CASE CLAIM-CASE CUT-CASE ;
: RUN ( -- ) T-RESET SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally T-REPORT ;
RUN
;package
