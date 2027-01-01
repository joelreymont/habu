\ Read PDF image samples with no decoded image retained. Raw or Flate input
\ supplies exact rows; TIFF/PNG prediction needs only the current/prior row.
require src/lib/pdf.f
require src/lib/png-filter.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/cursor.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f

package PDF-IMAGE-STREAM
public
STRUCTURE reader OPAQUE DERIVE addr
   FIELD source ^PDF:stream-reader
   FIELD predictor n
   FIELD row ^VEC:vector<u8>
   FIELD previous ^VEC:vector<u8>
   FIELD bpp n
   FIELD row-bytes n
   FIELD scratch ^VEC:vector<u8>
   FIELD position n
   FIELD available n
   FIELD prefix u8
;STRUCTURE
private
: PARAM-DICT ( ^PDF:index str ^CURSOR:cursor -- str )
   {: ix:^ parms:str c:^ :}
   parms STR:LEN 0= parms s" null" STR:= or if s" " exit then
   ix parms c PDF:RESOLVE c PDF:VALUE {: resolved:str :}
   resolved c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= if
      c PDF:VALUE {: value:str :} c PDF:TOKEN drop s" ]" STR:= 0=
      c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-STREAM-FORM throw then value
   else resolved then {: dict:str :}
   dict s" null" STR:= if s" " else dict then ;
: PARAM ( ^PDF:index str str n ^CURSOR:cursor -- n )
   {: ix:^ dict:str key:str default:n c:^ :}
   ix dict key c PDF:MEMBER {: raw:str :}
   raw STR:LEN 0= if default else ix raw c PDF:RESOLVE c PDF:VALUE PDF:UNSIGNED then ;
public
\ Image width and sample layout are authoritative. A declared predictor must
\ describe the same dimensions; no reinterpretation of mismatched rows.
: OPEN ( ^PDF:index str str str n n n ^ARENA:arena -- ^reader )
   {: ix:^ raw:str filter:str parms:str columns:n colors:n bits:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix parms c PARAM-DICT {: dict:str :}
   ix dict s" /Predictor" 1 c PARAM {: predictor:n :}
   predictor 1 <> if
      filter STR:LEN 0= filter s" null" STR:= or if PDF:E-STREAM-FORM throw then
      predictor 2 <> predictor 10 < predictor 15 > or and if PDF:E-STREAM-FORM throw then
      ix dict s" /Columns" 1 c PARAM columns <> ix dict s" /Colors" 1 c PARAM colors <> or
      ix dict s" /BitsPerComponent" 8 c PARAM bits <> or if PDF:E-STREAM-FORM throw then
      predictor 2 = bits 8 <> and if PDF:E-STREAM-FORM throw then
      columns 0 <= colors 0 <= or bits 0 <= or if PDF:E-SYNTAX throw then
      columns 9223372036854775800 colors / bits / > if PDF:E-SYNTAX throw then
   then
   al [type] reader ALLOC:NEW {: r:^ :}
   raw filter s" " a PDF:STREAM-OPEN r READER-SOURCE !
   predictor r READER-PREDICTOR !
   predictor 1 <> if
      columns colors * bits * 7 + 8 / {: bytes:n :}
      bytes r READER-ROW-BYTES ! al VEC:NEW-BYTES r READER-ROW !
      al bytes 16384 min [type] u8 VEC:NEW-N r READER-SCRATCH !
      predictor 10 >= if al VEC:NEW-BYTES r READER-PREVIOUS ! then
      colors bits * 7 + 8 / r READER-BPP !
   then r ;
private
\ A declared width alone allocates no row. Only actual decoded windows are
\ retained; a short/truncated window refuses before growing the row further.
: READ-ROW ( ^reader ^VEC:vector<u8> -- n )
   {: r:^ row:^ :} r READER-SOURCE @ {: source:^ :}
   r READER-SCRATCH @ VEC:SPAN {: scratch:SPAN:span<u8> :}
   row 0 VEC:RESIZE-N 0 begin dup r READER-ROW-BYTES @ < while {: at:n :}
      r READER-ROW-BYTES @ at - scratch SPAN:LEN min {: wanted:n :}
      source scratch wanted SPAN:TAKE PDF:STREAM-READ {: made:n :}
      made 0= at 0= and if 0 exit then
      made wanted <> if PDF:E-SYNTAX throw then
      scratch made SPAN:TAKE SPAN:$ row VEC:APPEND at made +
   repeat ;
: NEXT ( ^reader -- str )
   {: r:^ :} r READER-SOURCE @ {: source:^ :}
   r READER-PREDICTOR @ {: predictor:n :}
   predictor 10 >= if
      source r READER-PREFIX 1 SPAN:MAKE PDF:STREAM-READ 0= if s" " exit then
      r READER-PREFIX c@ {: mode:n :}
      mode 4 > if PDF:E-SYNTAX throw then
      r READER-ROW @ r READER-PREVIOUS @ r READER-ROW ! r READER-PREVIOUS !
      r READER-ROW @ {: row:^ :}
      r row READ-ROW r READER-ROW-BYTES @ <> if PDF:E-SYNTAX throw then
      r READER-PREVIOUS @ dup VEC:COUNT 0= if r READER-ROW-BYTES @ VEC:RESIZE-N else drop then
      row VEC:BYTES r READER-PREVIOUS @ VEC:BYTES r READER-BPP @ mode PNG-FILTER:UNFILTER
      row VEC:BYTES
   else
      r READER-ROW @ {: row:^ :} r row READ-ROW {: made:n :}
      made 0= if s" " exit then made r READER-ROW-BYTES @ <> if PDF:E-SYNTAX throw then
      row VEC:BYTES s" " r READER-BPP @ 1 PNG-FILTER:UNFILTER
      row VEC:BYTES
   then ;
: READY? ( ^reader -- bool )
   {: r:^ :}
   r READER-POSITION @ r READER-AVAILABLE @ <> if true exit then
   r NEXT STR:LEN dup r READER-AVAILABLE ! 0 r READER-POSITION ! 0<> ;
public
: READ ( ^reader SPAN:span<u8> -- n )
   SPAN:$ {: r:^ dst:str :}
   r READER-PREDICTOR @ 1 = if r READER-SOURCE @ dst STR:DATA dst STR:LEN SPAN:MAKE PDF:STREAM-READ exit then
   0 begin dup dst STR:LEN < while {: made:n :}
      r READY? 0= if made exit then
      r READER-AVAILABLE @ r READER-POSITION @ - dst STR:LEN made - min {: n:n :}
      r READER-ROW @ VEC:BYTES STR:DATA r READER-POSITION @ +
      dst STR:DATA made + n BYTE-COPY
      n r READER-POSITION +! made n +
   repeat ;
\ Borrow decoded chunks directly. Prediction lends each complete decoded
\ row, raw/Flate lends a reused bounded buffer.
: EACH ( ^reader [ str -- ] ^ARENA:arena -- )
   {: r:^ sink a:^ :}
   r READER-PREDICTOR @ 1 = if
      a 16384 ARENA:ALLOC SPAN:MAKE {: buffer:SPAN:span<u8> :}
      begin r buffer READ dup 0<> while buffer swap SPAN:TAKE SPAN:$ sink execute repeat drop
   else
      begin r READY? while
         r READER-ROW @ VEC:BYTES r READER-POSITION @ r READER-AVAILABLE @ r READER-POSITION @ - STR:SLICE
         r READER-AVAILABLE @ r READER-POSITION ! sink execute
      repeat
   then ;
;package
