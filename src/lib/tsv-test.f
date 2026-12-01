\ tsv-test.f - TSV:EACH-LINE on a text named `src.tsv`: each line's fields
\ and number as the quotation sees them, written into a transcript
\ `n:f|f|f;` per call, and the E-FIELDS rejections' texts; lines that
\ TSV:WRITE-FIELD wrote read back.
\ Run: bin/hb --load src/lib/tsv-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/tsv.f
require src/lib/test/assert.f

package TSV-TEST
private

TYPED-VARIABLE SEEN ^VEC:vector<u8>
TYPED-VARIABLE BYTES ^VEC:vector<u8>
TYPED-VARIABLE KEPT str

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

\ Reads the text against the header and compares the transcript with the
\ one given.
: READS ( str str str -- )
   {: text:str head:str want:str :}
   FRESH SEEN !  FRESH BYTES !
   text s" src.tsv" head BYTES @ [: RECORD ;] TSV:EACH-LINE
   SEEN @ VEC:BYTES want T$=
   SEEN @ VEC:DELETE  BYTES @ VEC:DELETE ;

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

: ROWS ( -- )
   s" empty first, middle and last fields; line 1 never runs, line 2 first"
   T-LABEL
   s\" a\tb\tc\n\tx\ty\nx\t\ty\nx\ty\t\n" s\" a\tb\tc"
   s" 2:|x|y;3:x||y;4:x|y|;" READS
   s" a text of its header alone runs nothing" T-LABEL
   s\" a\tb\n" s\" a\tb" s" " READS ;

: LAST-LINE ( -- )
   s" text after the last LF is a line" T-LABEL
   s\" a\tb\nc\td" s\" a\tb" s" 2:c|d;" READS ;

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

\ Fields holding a tab, a backslash and an LF are written escaped and read
\ back as themselves; an empty field is kept.
: WRITER ( -- )
   s" a written line reads back as its fields" T-LABEL
   FRESH {: out:^ :}
   s" a" out TSV:WRITE-FIELD  s" b" out TSV:WRITE-FIELD
   s" c" out TSV:WRITE-FIELD  out TSV:WRITE-LINE-END
   s" " out TSV:WRITE-FIELD  s\" x\ty\\z\n" out TSV:WRITE-FIELD
   s" q" out TSV:WRITE-FIELD  out TSV:WRITE-LINE-END
   out VEC:BYTES s\" a\tb\tc\n\tx\\ty\\\\z\\n\tq\n" T$=
   out VEC:BYTES s\" a\tb\tc" s\" 2:|x\ty\\z\n|q;" READS
   out VEC:DELETE ;

: KEEP ( ^VEC:vector<str> n -- )
   {: v:^ at:n :}
   at 2 = if v 0 VEC:AT @ KEPT ! then ;

\ An escaped field a caller keeps reads the same after a later line decodes
\ more and after EACH-LINE returns; the wiping heap moves the block on growth.
: KEPT-FIELD ( -- )
   s" a kept escaped field outlives its line" T-LABEL
   HEAP:WIPING 0 [type] u8 VEC:NEW BYTES !
   s\" a\tb\nx\\ty\tz\nu\\tv\tw\n" s" src.tsv" s\" a\tb" BYTES @ [: KEEP ;] TSV:EACH-LINE
   KEPT @ s\" x\ty" T$=
   BYTES @ VEC:DELETE ;

: ESCAPES ( -- )
   s" an unknown escape is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nx\ty\n\\t\tx\\q\n" s\" a\tb"
   s" src.tsv:3:5: expected `\\`, `\t` or `\n`, found `\q`; write a backslash as `\\`"
   s" 2:x|y;" REJECTS
   s" a backslash ending a field is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nx\ty\\\n" s\" a\tb"
   s" src.tsv:2:4: expected `\\`, `\t` or `\n`, found `\`; write a backslash as `\\`"
   s" " REJECTS ;

public
: RUN ( -- )
   T-RESET
   ROWS LAST-LINE HEADERS COUNTS WRITER KEPT-FIELD ESCAPES
   T-REPORT ;
;package

TSV-TEST:RUN
