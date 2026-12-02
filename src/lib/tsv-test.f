\ tsv-test.f - TSV:EACH-LINE on a text named `src.tsv`: the E-FIELDS
\ rejections' texts, with each line's fields and number as the quotation
\ sees them before the rejection, written into a transcript `n:f|f|f;` per
\ call; the bytes TSV:WRITE-FIELD writes; and rows of drawn fields written
\ then read back as themselves.
\ Run: bin/hb --load src/lib/tsv-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/property.f
require src/lib/unicode/visible.f
require src/lib/tsv.f
require src/lib/test/assert.f

package TSV-TEST
private

TYPED-VARIABLE SEEN ^VEC:vector<u8>
TYPED-VARIABLE BYTES ^VEC:vector<u8>

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: SEEN+ ( str -- ) SEEN @ VEC:APPEND ;

\ Appends `n:` and the fields joined by `|`, then `;`.
: RECORD ( ^VEC:vector<str> n -- )
   {: v:^ at:n :}
   at FMT:INT$ SEEN+  s" :" SEEN+
   v VEC:COUNT 0 ?do
      i 0<> if s" |" SEEN+ then
      v i VEC:AT @ SEEN+
   loop s" ;" SEEN+ ;

\ The text is rejected against the header with E-FIELDS stating the given
\ text, after the lines before the rejected one ran as the transcript says.
: REJECTS ( str str str str -- )
   {: text:str head:str said:str want:str :}
   FRESH SEEN !  FRESH BYTES !
   [: text s" src.tsv" head BYTES @ [: RECORD ;] TSV:EACH-LINE ;] TSV:E-FIELDS TTHROWSQ
   TSV:E-FIELDS REASON:TEXT$ said T$=
   REASON:RELEASE
   SEEN @ VEC:BYTES want T$=
   SEEN @ VEC:DELETE  BYTES @ VEC:DELETE ;

: HEADERS ( -- )
   s" an empty text is TSV:E-FIELDS" T-LABEL
   s" " s\" a\tb"
   s" src.tsv:1:1: expected the header `aU+0009b`, found an empty text; start the text with the header"
   s" " REJECTS
   s" a header with one name different is TSV:E-FIELDS" T-LABEL
   s\" a\tc\nx\ty\n" s\" a\tb"
   s" src.tsv:1:3: expected the header's `b`, found `c`; make line 1 the header"
   s" " REJECTS
   s" a header with one name fewer is TSV:E-FIELDS" T-LABEL
   s\" a\nx\n" s\" a\tb"
   s" src.tsv:1:1: expected the header's `aU+0009b`, found `a`; make line 1 the header"
   s" " REJECTS
   s" a line 1 that differs after byte 32 is TSV:E-FIELDS" T-LABEL
   s\" alpha\tbravo\tcharlie\tdelta\techo\tfoxtrot\r\n"
   s\" alpha\tbravo\tcharlie\tdelta\techo\tfoxtrot"
   s" src.tsv:1:32: expected the header's `foxtrot`, found `foxtrotU+000D`; make line 1 the header"
   s" " REJECTS ;

: COUNTS ( -- )
   s" an empty line 3 is TSV:E-FIELDS" T-LABEL
   s\" a\tb\tc\nx\ty\tz\n\nu\tv\tw\n" s\" a\tb\tc"
   s" src.tsv:3:1: expected 3 tab-separated fields, as the header has, found 1 in ``; give the line one field per header name"
   s" 2:x|y|z;" REJECTS
   s" a line with more fields than the header is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nc\td\te\n" s\" a\tb"
   s" src.tsv:2:1: expected 2 tab-separated fields, as the header has, found 3 in `cU+0009dU+0009e`; give the line one field per header name"
   s" " REJECTS ;

\ A tab, a backslash and an LF are written escaped; an empty field is kept.
: WRITER ( -- )
   s" a line is written as its escaped fields" T-LABEL
   FRESH {: out:^ :}
   s" a" out TSV:WRITE-FIELD  s" b" out TSV:WRITE-FIELD
   s" c" out TSV:WRITE-FIELD  out TSV:WRITE-LINE-END
   s" " out TSV:WRITE-FIELD  s\" x\ty\\z\n" out TSV:WRITE-FIELD
   s" q" out TSV:WRITE-FIELD  out TSV:WRITE-LINE-END
   out VEC:BYTES s\" a\tb\tc\n\tx\\ty\\\\z\\n\tq\n" T$=
   out VEC:DELETE ;

: ESCAPES ( -- )
   s" an unknown escape is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nx\ty\n\\t\tx\\q\n" s\" a\tb"
   s" src.tsv:3:5: expected `\\`, `\t` or `\n`, found `\q`; write a backslash as `\\`"
   s" 2:x|y;" REJECTS
   s" a backslash ending a field is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nx\ty\\\n" s\" a\tb"
   s" src.tsv:2:4: expected `\\`, `\t` or `\n`, found `\`; write a backslash as `\\`"
   s" " REJECTS ;

\ The round trip: rows of 1 to 4 drawn fields, written by WRITE-FIELD and
\ WRITE-LINE-END under a header, read by EACH-LINE into a decode vector
\ already holding drawn bytes, as one reused across calls. The quotation
\ keeps each line's number and fields; once EACH-LINE returns they must
\ still spell the drawn rows. The vector's heap wipes a block it moves, so a
\ field EACH-LINE moves after handing it out no longer reads as drawn. A
\ transcript holds `n:` and each field as `len=bytes,`, then `;`, per line.

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
TYPED-VARIABLE OUT ^VEC:vector<u8>
TYPED-VARIABLE FIELD ^VEC:vector<u8>
TYPED-VARIABLE WANT ^VEC:vector<u8>
TYPED-VARIABLE GOT ^VEC:vector<u8>
TYPED-VARIABLE SHOWN ^VEC:vector<u8>
TYPED-VARIABLE LINES ^VEC:vector<n>
TYPED-VARIABLE FIELDS ^VEC:vector<str>

: OUT+ ( str -- ) OUT @ VEC:APPEND ;
: WANT+ ( str -- ) WANT @ VEC:APPEND ;
: GOT+ ( str -- ) GOT @ VEC:APPEND ;

: ENTRY+ ( str ^VEC:vector<u8> -- )
   {: f:str out:^ :}
   f STR:LEN FMT:INT$ out VEC:APPEND  s" =" out VEC:APPEND
   f out VEC:APPEND  s" ," out VEC:APPEND ;

\ The bytes a field draws, the simplest first; a draw past them is any byte.
: POOL ( -- str ) s\" a\t\n\r\\tn" ;

: BYTE ( -- n )
   POOL STR:LEN 1+ PROP:RND% {: k:n :}
   k POOL STR:LEN = if 256 PROP:RND% exit then
   POOL STR:DATA k + c@ ;

: DRAW-FIELD ( -- str )
   FIELD @ 0 VEC:RESIZE
   begin 4 PROP:RND% 0<> while BYTE FIELD @ VEC:PUSH c! repeat
   FIELD @ VEC:BYTES ;

\ Writes line at, k drawn fields, to OUT and its transcript to WANT.
: DRAW-ROW ( n n -- )
   {: at:n k:n :}
   at FMT:INT$ WANT+  s" :" WANT+
   k 0 ?do
      DRAW-FIELD {: f:str :}
      f OUT @ TSV:WRITE-FIELD  f WANT @ ENTRY+
   loop
   OUT @ TSV:WRITE-LINE-END  s" ;" WANT+ ;

\ Writes the header of k names and answers it.
: HEADER ( n -- str )
   {: k:n :}
   s\" a\tb\tc\td" 0 k 2 * 1- STR:SLICE {: head:str :}
   head OUT+  STR:LF OUT @ VEC:PUSH c!  head ;

\ Drops the final LF, when drawn, unless it ends an empty line.
: CUT ( -- )
   OUT @ VEC:BYTES {: s:str :}
   s STR:DATA s STR:LEN 2 - + c@ STR:LF = if exit then
   2 PROP:RND% 0<> if OUT @ s STR:LEN 1- VEC:RESIZE then ;

\ Draws a text into OUT, its rows' transcript into WANT; answers its header.
: DRAW-TEXT ( -- str )
   OUT @ 0 VEC:RESIZE  WANT @ 0 VEC:RESIZE
   4 PROP:RND% 1+ {: k:n :}
   k HEADER
   2 begin 6 PROP:RND% 0<> while dup k DRAW-ROW 1+ repeat drop
   CUT ;

: KEEP ( ^VEC:vector<str> n -- )
   {: v:^ at:n :}
   at LINES @ VEC:PUSH !  v VEC:COUNT LINES @ VEC:PUSH !
   v VEC:COUNT 0 ?do v i VEC:AT @ FIELDS @ VEC:PUSH ! loop ;

\ Appends line at's count kept fields from idx; answers the next idx.
: LINE+ ( n n n -- n )
   {: at:n count:n from:n :}
   at FMT:INT$ GOT+  s" :" GOT+
   count 0 ?do FIELDS @ from i + VEC:AT @ GOT @ ENTRY+ loop
   s" ;" GOT+  from count + ;

\ The transcript of the kept lines, from their fields' bytes as they are now.
: GOT$ ( -- str )
   GOT @ 0 VEC:RESIZE  LINES @ {: l:^ :}
   0  l VEC:COUNT 0 ?do
      l i VEC:AT @  l i 1+ VEC:AT @  rot LINE+
   2 +loop drop
   GOT @ VEC:BYTES ;

: NOTE-TEXT ( str -- )
   {: text:str :}
   SHOWN @ 0 VEC:RESIZE  text SHOWN @ UNICODE-VISIBLE:APPEND
   s" text `" PROP:NOTE  SHOWN @ VEC:BYTES PROP:NOTE  s" `" PROP:NOTE ;

\ A wiping decode vector holding drawn bytes.
: USED ( -- ^VEC:vector<u8> )
   HEAP:WIPING 0 [type] u8 VEC:NEW {: v:^ :}
   64 PROP:RND% {: k:n :}
   s" holding " k PROP:NOTE-N  v k VEC:RESIZE  v ;

: ROUND-TRIP-OK? ( -- bool )
   DRAW-TEXT {: head:str :}
   OUT @ VEC:BYTES {: text:str :}
   USED {: buf:^ :}
   text NOTE-TEXT
   LINES @ 0 VEC:RESIZE  FIELDS @ 0 VEC:RESIZE
   text s" src.tsv" head buf [: KEEP ;] TSV:EACH-LINE
   GOT$ WANT @ VEC:BYTES STR:=  buf VEC:DELETE ;

: ROUND-TRIP ( -- )
   s" written rows read back as their fields" T-LABEL
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   FRESH OUT !  FRESH FIELD !  FRESH WANT !  FRESH GOT !  FRESH SHOWN !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW LINES !
   HEAP:ALLOCATOR 0 [type] str VEC:NEW FIELDS !
   PROPERTY-RUN [: ROUND-TRIP-OK? ;] PROP:CHECK TTRUE
   OUT @ VEC:DELETE  FIELD @ VEC:DELETE  WANT @ VEC:DELETE
   GOT @ VEC:DELETE  SHOWN @ VEC:DELETE
   LINES @ VEC:DELETE  FIELDS @ VEC:DELETE ;

public
: RUN ( -- )
   T-RESET
   HEADERS COUNTS WRITER ESCAPES ROUND-TRIP
   T-REPORT ;
;package

TSV-TEST:RUN
