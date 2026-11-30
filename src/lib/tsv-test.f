\ tsv-test.f - TSV:EACH-LINE: each line's fields and number as the quotation
\ sees them, written into a transcript `n:f|f|f;` per call, and the E-FIELDS
\ rejection's text.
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

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: FIELDS-VEC ( -- ^VEC:vector<str> ) HEAP:ALLOCATOR 0 [type] str VEC:NEW ;

: SEEN+ ( str -- ) SEEN @ VEC:APPEND ;

\ Appends `n:` and the fields joined by `|`, then `;`.
: RECORD ( ^VEC:vector<str> n -- )
   {: v:^ at:n :}
   at FMT:INT$ SEEN+  s" :" SEEN+
   v VEC:COUNT 0 ?do
      i 0<> if s" |" SEEN+ then
      v i VEC:AT @ SEEN+
   loop s" ;" SEEN+ ;

\ Reads the text and compares the transcript with the one given.
: READS ( str str -- )
   {: text:str want:str :}
   FRESH SEEN !  FIELDS-VEC {: v:^ :}
   text v [: RECORD ;] TSV:EACH-LINE
   SEEN @ VEC:BYTES want T$=
   v VEC:DELETE  SEEN @ VEC:DELETE ;

\ The text is rejected with E-FIELDS stating the given text, after the lines
\ before the rejected one ran as the transcript says.
: REJECTS ( str str str -- )
   {: text:str said:str want:str :}
   FRESH SEEN !  FIELDS-VEC {: v:^ :}
   [: text v [: RECORD ;] TSV:EACH-LINE ;] TSV:E-FIELDS TTHROWSQ
   TSV:E-FIELDS REASON:TEXT$ said T$=
   REASON:RELEASE
   SEEN @ VEC:BYTES want T$=
   v VEC:DELETE  SEEN @ VEC:DELETE ;

: ROWS ( -- )
   s" empty first, middle and last fields; nothing after the last LF"
   T-LABEL
   s\" a\tb\tc\n\tx\ty\nx\t\ty\nx\ty\t\n"
   s" 1:a|b|c;2:|x|y;3:x||y;4:x|y|;" READS ;

: LAST-LINE ( -- )
   s" text after the last LF is a line" T-LABEL
   s\" a\tb\nc\td" s" 1:a|b;2:c|d;" READS ;

: EMPTY ( -- )
   s" an empty text runs nothing" T-LABEL
   s" " s" " READS ;

: COUNTS ( -- )
   s" an empty middle line is TSV:E-FIELDS" T-LABEL
   s\" a\tb\tc\nx\ty\tz\n\nu\tv\tw\n"
   s" 3:1: expected 3 tab-separated fields, as the header has, found 1 in ``; give the line one field per header name"
   s" 1:a|b|c;2:x|y|z;" REJECTS
   s" a line with more fields than the header is TSV:E-FIELDS" T-LABEL
   s\" a\tb\nc\td\te\n"
   s" 2:1: expected 2 tab-separated fields, as the header has, found 3 in `cU+0009dU+0009e`; give the line one field per header name"
   s" 1:a|b;" REJECTS ;

public
: RUN ( -- )
   T-RESET
   ROWS LAST-LINE EMPTY COUNTS
   T-REPORT ;
;package

TSV-TEST:RUN
