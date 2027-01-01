\ db-old-test.f - stores an earlier Habu wrote in the page form before
\ (test/fixtures/db-old), one never collected and one collected then written
\ again, each ending in the pages of a writer that died: every key in order,
\ a cell with its value, at the least, negative, zero and positive keys, a body
\ with its bytes, whole and in pieces, at positive ones to the largest; and one
\ that holds cells alone. On a copy of the first: any bit
\ flipped in a body page's head, its check or its first header's key, and a
\ head or key changed under a check made to match, a key stating the page, the
\ store's root path and the check that failed; a page whose headers are cells;
\ and DB's own word for a body, refused beside a piece of one it would
\ take for its own page. Every other open of such a store is DB:E-FORMAT and
\ leaves the selected pages and root as they are, even beside an open that reads
\ it and in the place of that one, and DB:OLD-SNAPSHOT of a store of this form
\ is too. So is every open, OLD-SNAPSHOT's too, of a store whose bodies end in
\ a fill without a check.
\ Run: bin/hb --load src/lib/db-old-test.f
require src/lib/test/assert.f
require src/lib/db.f
require src/lib/db/old.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f
require test/fixtures/db-old/case.f

package DB-OLD-TEST
private
EXPORT DB:PAGE-BYTES
EXPORT DB-OLD-CASE:LONG-KEY
EXPORT DB-OLD-CASE:LONG-LEN
TYPED-VARIABLE STORE DB:database
create RAW DB:HANDLE-BYTES allot
create PAGES PATH-CAP allot   variable PAGES-U
create ROOT PATH-CAP allot   variable ROOT-U
TYPED-VARIABLE MET ^VEC:vector<n>
TYPED-VARIABLE GOT ^VEC:vector<u8>
variable SEEN           \ keys the store should hold, so far
: PATHS ( -- str str ) PAGES PAGES-U @ >str ROOT ROOT-U @ >str ;
: STORE-IN ( str -- ) {: dir:str :}
   dir s" pages" PAGES FS:JOIN-PATH PAGES-U !
   dir s" root" ROOT FS:JOIN-PATH ROOT-U !
   PATHS STORE DB:CONFIGURE ;
: READ-OLD ( [ -- ] -- ) {: body :}
   STORE [: body DB:OLD-SNAPSHOT ;] DB:WITH-SESSION ;

\ What DB:OLD-EACH visited, a key, its value and -1 for a body or 0 each.
: MEET ( n n bool -- ) {: key:n val:n body:bool :}
   key MET @ VEC:PUSH !  val MET @ VEC:PUSH !
   body if -1 else 0 then MET @ VEC:PUSH ! ;
: MET# ( -- n ) MET @ VEC:COUNT 3 / ;
: MET-AT ( n n -- n ) {: row:n col:n :} MET @ row 3 * col + VEC:AT @ ;
: ROW-OF ( n -- n ) {: key:n :} -1 MET# 0 ?do i 0 MET-AT key = if drop i then loop ;
\ key was met as the value, a body's position or not, and DB:GET agrees.
: MET-AS ( n n n -- ) {: key:n val:n body:n :}
   key ROW-OF {: row:n :}  row 0 >= TTRUE  1 SEEN +!
   row 0 < if exit then
   row 1 MET-AT val T=  row 2 MET-AT body T= ;
: CELL-CASE ( n n -- ) {: key:n val:n :}
   key val 0 MET-AS  key DB:GET TTRUE val T= ;
: ASCENDING ( -- ) MET# 1 ?do i 1- 0 MET-AT i 0 MET-AT < TTRUE loop ;
: POSITION ( n -- n ) DB:GET TTRUE ;
: PIECE+ ( str -- ) dup STR:LEN 0 > TTRUE GOT @ VEC:APPEND ;
: BODY-CASE ( n n -- ) {: key:n len:n :}
   key POSITION {: pos:n :}  key pos -1 MET-AS
   key len true DB-OLD-CASE:BODY-OF {: want:str :}
   GOT @ {: v:^ :}
   v len 1+ VEC:RESIZE-N  0 v 0 VEC:AT c!
   key pos v 0 VEC:AT len 1- DB:OLD-READ-BODY
   len T= key DB-OLD-CASE:KIND-OF T=  v 0 VEC:AT c@ 0 T=
   key pos v 0 VEC:AT len DB:OLD-READ-BODY
   len T= key DB-OLD-CASE:KIND-OF T=
   v 0 VEC:AT len >str want STR:= TTRUE
   v 0 VEC:RESIZE-N  key pos ['] PIECE+ DB:OLD-BODY-CHUNKS
   v VEC:BYTES want STR:= TTRUE ;
: ALL-KEYS ( bool -- ) {: large:bool :}
   MET @ 0 VEC:RESIZE-N  0 SEEN !  ['] MEET DB:OLD-EACH  ASCENDING
   ['] CELL-CASE DB-OLD-CASE:LOW-CELLS  ['] CELL-CASE DB-OLD-CASE:HIGH-CELLS
   ['] BODY-CASE large DB-OLD-CASE:EACH-BODY
   SEEN @ MET# T= ;
\ The store in dir holds what DB-OLD-CASE wrote, its 1 MB body if large.
: WHOLE ( str bool -- ) {: dir:str large:bool :}
   dir STORE-IN  STORE [: [: large ALL-KEYS ;] DB:OLD-SNAPSHOT ;] DB:WITH-SESSION ;

create DIR PATH-CAP allot   variable DIR-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
262144 constant IMAGE-CAP
IMAGE-CAP BUFFER: IMAGE   variable IMAGE-U
\ LONG-KEY's body starts the page after the empty root's; its place in IMAGE.
PAGE-BYTES constant HEAD-AT
: SAVE ( -- ) PATHS drop IMAGE IMAGE-U @ >str FS:WRITE-ALL ;
: COPIED ( -- )
   s" test/fixtures/db-old/open" STORE-IN
   PATHS {: pages:str root:str :}
   pages IMAGE IMAGE-CAP FS:READ-ALL IMAGE-U !
   root RAW 48 FS:READ-ALL {: len:n :}
   DIR$ STORE-IN  SAVE  PATHS nip RAW len >str FS:WRITE-ALL
   48 0 do 0 RAW i + c! loop ;
\ name in dir, lent until the next call.
create NAMED PATH-CAP allot
: IN-DIR ( str str -- str ) NAMED FS:JOIN-PATH NAMED swap >str ;
\ The selector and the pair it names in `collected`.
: EACH-FILE ( [ str -- ] -- ) {: each :}
   s" root" each execute  s" root.native-1.pages" each execute
   s" root.native-1.root" each execute ;
variable CAP            \ the room READ-LONG gives: less than LONG-LEN reads the head
\ A fresh database, so no earlier read's marks answer for a page.
: READ-LONG ( -- )
   PATHS STORE DB:CONFIGURE
   GOT @ LONG-LEN VEC:RESIZE-N
   [: LONG-KEY dup POSITION GOT @ 0 VEC:AT CAP @ DB:OLD-READ-BODY
      LONG-LEN T= drop ;] READ-OLD ;
: READS? ( -- bool ) SAVE ['] READ-LONG catch {: code:n :}
   code 0<> code DB:E-CORRUPT <> and if code throw then  code 0= ;
: LONG-HERE? ( -- bool )
   READS? GOT @ VEC:BYTES LONG-KEY LONG-LEN true DB-OLD-CASE:BODY-OF STR:= and ;
: PAGE-AT ( n -- ^u8 ) PAGE-BYTES * HEAD-AT + IMAGE + ;
\ The check of a root record, or a page of its form, of len bytes, put in its
\ last 8.
: SEALED ( ^u8 n -- ) {: p:^u8 len:n :}
   $CBF29CE484222325 len 8 - 0 do p i + c@ xor $100000001B3 * loop
   p len + 8 - LE:U64! ;
\ Page k of LONG-KEY's body given the check of its form.
: SEAL ( n -- ) PAGE-AT PAGE-BYTES SEALED ;
variable HURT           \ the page of the body FLIP changes
: FLIP ( n n -- ) {: at:n bit:n :}
   HURT @ PAGE-AT at + dup c@ 1 bit lshift xor >U8 swap c! ;
\ The bits of bytes from to to-1 of the page whose flip leaves the body read.
: MISSED ( n n bool -- n ) {: from:n to:n sealed:bool :}
   0 to from do 8 0 do
      j i FLIP sealed if HURT @ SEAL then
      READS? if 1+ then
      j i FLIP sealed if HURT @ SEAL then
   loop loop ;
40 constant DATA-AT         \ LONG-KEY is one byte there
: DAMAGE-CASE ( -- )
   LONG-LEN CAP !  0 HURT !
   s" a flipped bit of a body page's head, check or key is refused" T-LABEL
   LONG-HERE? TTRUE
   0 DATA-AT 1+ false MISSED  PAGE-BYTES 8 - PAGE-BYTES false MISSED + 0 T=
   s" and so is a head or key changed under its own check" T-LABEL
   0 DATA-AT 1+ true MISSED 0 T=
   s" where only the kind and length are read too" T-LABEL
   0 CAP !  0 DATA-AT 1+ true MISSED 0 T=  LONG-LEN CAP !
   s" a later page's head changed under its own check is refused" T-LABEL
   1 HURT !  0 DATA-AT true MISSED 0 T=
   LONG-HERE? TTRUE ;

\ LONG-KEY's body starts in page 2, after the empty root's.
: SAYS-CASE ( -- )
   s" a body whose key changed names its page, the store's root path and the check" T-LABEL
   0 HURT !  DATA-AT 0 FLIP 0 SEAL  READS? TFALSE
   GOT @ {: v:^ :}  v 0 VEC:RESIZE-N
   s" page 2 of " v VEC:APPEND  PATHS nip v VEC:APPEND
   s" : a body's owner, kind or size is wrong" v VEC:APPEND
   DB:E-CORRUPT REASON:TEXT$ v VEC:BYTES T$=
   DATA-AT 0 FLIP 0 SEAL  LONG-HERE? TTRUE ;

464 constant ROOM
\ Page k's level and count made those of a page whose headers are cells.
: CELLS-PAGE ( n -- ) {: k:n :}
   32 32 lshift ROOM or k PAGE-AT 32 + LE:U64!  k SEAL ;
\ LONG-KEY's body as the store's first writers laid it, a header of three cells
\ in the same page and its bytes after it.
: CELLS-CASE ( -- )
   s" a body whose header is three cells reads" T-LABEL
   LONG-KEY LONG-LEN true DB-OLD-CASE:BODY-OF STR:DATA {: src:^u8 :}
   0 PAGE-AT DATA-AT + {: p:^u8 :}
   LONG-KEY p LE:U64!  3 p 8 + LE:U64!  LONG-LEN p 16 + LE:U64!
   LONG-LEN 0 do
      src i + c@  i 24 + ROOM /mod PAGE-AT DATA-AT + + c!
   loop
   LONG-LEN 24 + ROOM / 1+ 0 do i CELLS-PAGE loop
   LONG-HERE? TTRUE
   s" and a length past the store does not" T-LABEL
   1 40 lshift p 16 + LE:U64!  0 SEAL  READS? TFALSE ;

\ DB takes a page id from a position by 4096, not by 512, so LONG-KEY's pages,
\ from id 2, are at the ids it reads for the bodies in pages 16, 24 and on. The
\ first of those bodies is given a header of its own key in the page so met.
variable TWIN
: TWIN? ( n n -- ) {: key:n len:n :}
   key POSITION PAGE-BYTES / {: id:n :}
   TWIN @ 0= key 128 < and id 7 and 0= and id 16 >= and id 80 < and
   if key TWIN ! then ;
: TWIN-MADE ( n -- ) {: pos:n :}
   pos 4096 / 2 - {: k:n :}  k PAGE-AT DATA-AT + pos 4096 mod + {: p:^u8 :}
   TWIN @ >U8 p c!  1 p 1+ c!  5 p 2 + c!  k SEAL ;
: TWIN-REFUSED ( str -- ) drop
   [: TWIN @ dup POSITION NULL-PTR 0 DB:READ-BODY 2drop ;] DB:E-CORRUPT TTHROWSQ ;
: TWIN-CASE ( -- )
   s" DB's own word takes no page of the form before for its own" T-LABEL
   COPIED SAVE  0 TWIN !
   [: ['] TWIN? false DB-OLD-CASE:EACH-BODY  TWIN @ 0 > TTRUE
      TWIN @ POSITION TWIN-MADE ;] READ-OLD
   SAVE  PATHS STORE DB:CONFIGURE
   [: LONG-KEY dup POSITION ['] TWIN-REFUSED DB:OLD-BODY-CHUNKS ;] READ-OLD ;

: ANOTHER ( -- ) STORE [: [: ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
: WRITER ( -- ) RAW PATHS [: ;] DB:WITH-WRITER ;
: REFUSALS ( -- )
   ['] ANOTHER DB:E-FORMAT TTHROWS
   ['] WRITER DB:E-FORMAT TTHROWS
   [: RAW PATHS [: ;] DB:WITH-READ ;] DB:E-FORMAT TTHROWSQ
   [: STORE [: [: ;] DB:WRITE ;] DB:WITH-SESSION ;] DB:E-FORMAT TTHROWSQ ;
: UNWRITTEN ( -- )
   GOT @ {: v:^ :} v IMAGE-CAP VEC:RESIZE-N
   PATHS drop v 0 VEC:AT IMAGE-CAP FS:READ-ALL {: len:n :}
   v 0 VEC:AT len >str IMAGE IMAGE-U @ >str STR:= TTRUE ;
create OTHER PATH-CAP allot
\ The paths of a second store beside this one.
: BESIDE ( -- str str )
   DIR$ s" new.root" OTHER FS:JOIN-PATH {: len:n :}
   DIR$ s" new.pages" IN-DIR OTHER len >str ;

: FORM-CASE ( -- )
   s" every other open is refused as of the form before, writing nothing" T-LABEL
   COPIED REFUSALS
   s" and so beside an open that reads the store, and after it" T-LABEL
   ['] REFUSALS READ-OLD REFUSALS UNWRITTEN
   s" and so is a writer opened in the place of the open that reads" T-LABEL
   [: DB:CLOSE [: PATHS DB:OPEN ;] DB:E-FORMAT TTHROWSQ
      [: LONG-KEY 0 NULL-PTR 0 DB:OLD-READ-BODY 2drop ;] DB:E-STATE TTHROWSQ ;]
   READ-OLD UNWRITTEN
   s" and a writer of a new store opened there answers no word of the form before" T-LABEL
   [: DB:CLOSE BESIDE DB:CREATE-STORE
      [: 1 2 s" x" DB:PUT-BODY ;] DB:WITH-TRANSACTION
      [: 1 dup POSITION NULL-PTR 0 DB:OLD-READ-BODY 2drop ;] DB:E-STATE TTHROWSQ
      [: [: 2drop drop ;] DB:OLD-EACH ;] DB:E-STATE TTHROWSQ ;] READ-OLD UNWRITTEN ;
: COLLECTED ( str -- ) {: name:str :}
   s" test/fixtures/db-old/collected" name IN-DIR
   GOT @ {: v:^ :} v IMAGE-CAP VEC:RESIZE-N
   v 0 VEC:AT IMAGE-CAP FS:READ-ALL v swap VEC:RESIZE-N
   DIR$ name IN-DIR v VEC:BYTES FS:WRITE-ALL ;
: UNCHANGED ( str -- ) {: name:str :}
   s" test/fixtures/db-old/collected" name IN-DIR IMAGE IMAGE-CAP FS:READ-ALL {: was:n :}
   GOT @ {: v:^ :} v IMAGE-CAP VEC:RESIZE-N
   DIR$ name IN-DIR v 0 VEC:AT IMAGE-CAP FS:READ-ALL {: len:n :}
   v 0 VEC:AT len >str IMAGE was >str STR:= TTRUE ;
: COLLECTED-CASE ( -- )
   s" a collected store is refused too, its selected pair and selector left" T-LABEL
   DIR$ FS:REMOVE-TREE  DIR$ FS:MAKE-DIR
   ['] COLLECTED EACH-FILE  s" root.native-lock" COLLECTED  DIR$ STORE-IN
   ['] ANOTHER DB:E-FORMAT TTHROWS
   [: STORE [: [: ;] DB:WRITE ;] DB:WITH-SESSION ;] DB:E-FORMAT TTHROWSQ
   [: STORE [: [: ;] DB:UPDATE ;] DB:WITH-SESSION ;] DB:E-FORMAT TTHROWSQ
   ['] ANOTHER DB:E-FORMAT TTHROWS
   ['] UNCHANGED EACH-FILE ;
\ The root of a store of this form given the version of the form whose fill had
\ no check.
: UNSEALED ( -- )
   PATHS nip {: root:str :}
   root IMAGE IMAGE-CAP FS:READ-ALL {: len:n :}
   4 IMAGE 8 + LE:U64!  IMAGE len SEALED  root IMAGE len >str FS:WRITE-ALL ;
: NEW-FORM-CASE ( -- )
   s" a store of this form is refused as one of the form before" T-LABEL
   DIR$ FS:REMOVE-TREE  DIR$ FS:MAKE-DIR  DIR$ STORE-IN
   RAW [: PATHS DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
   STORE [: [: 1 2 s" x" DB:PUT-BODY ;] DB:UPDATE ;] DB:WITH-SESSION
   [: [: ;] READ-OLD ;] DB:E-FORMAT TTHROWSQ
   s" a body of the form before is read only in OLD-SNAPSHOT" T-LABEL
   STORE [: [: [: 1 dup POSITION NULL-PTR 0 DB:OLD-READ-BODY 2drop ;]
      DB:E-STATE TTHROWSQ
      [: [: 2drop drop ;] DB:OLD-EACH ;] DB:E-STATE TTHROWSQ ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION
   s" a store whose fill has no check is refused by every open" T-LABEL
   UNSEALED REFUSALS [: [: ;] READ-OLD ;] DB:E-FORMAT TTHROWSQ ;
: KEPT-CASES ( -- )
   s" a store never collected reads whole" T-LABEL
   s" test/fixtures/db-old/open" false WHOLE
   s" a collected store reads whole" T-LABEL
   s" test/fixtures/db-old/collected" false WHOLE
   s" one with no body holds cells alone, above 0 too" T-LABEL
   s" test/fixtures/db-old/cells" STORE-IN
   [: MET @ 0 VEC:RESIZE-N  0 SEEN !  ['] MEET DB:OLD-EACH  ASCENDING
      ['] CELL-CASE DB-OLD-CASE:ONLY-CELLS  SEEN @ MET# T= ;] READ-OLD ;
: CASES ( -- ) COPIED DAMAGE-CASE SAYS-CASE CELLS-CASE TWIN-CASE FORM-CASE COLLECTED-CASE NEW-FORM-CASE ;
: RUN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] n VEC:NEW MET !  HEAP:ALLOCATOR VEC:NEW-BYTES GOT !
   KEPT-CASES
   s" hb-db-old" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally
   MET @ VEC:DELETE GOT @ VEC:DELETE  T-REPORT ;
RUN
;package
