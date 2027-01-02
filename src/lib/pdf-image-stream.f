\ Read PDF image samples in bounded windows. PNG/TIFF prediction retains
\ only the sample history and preceding window; a wide PNG prior row lives
\ in one anonymous reused file, not in the heap.
require src/lib/pdf.f
require src/lib/png-filter.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/cursor.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-anchored.f
require src/lib/fs-mutate.f
require src/lib/os-file.f

package PDF-IMAGE-STREAM
public
STRUCTURE reader OPAQUE DERIVE addr
   FIELD source ^PDF:stream-reader
   FIELD predictor n
   FIELD row ^VEC:vector<u8>
   FIELD previous ^VEC:vector<u8>
   FIELD bpp n
   FIELD row-bytes n
   FIELD carry ^u8
   FIELD corner ^u8
   FIELD file option<fd>
   FIELD row-at n
   FIELD prior-ready bool
   FIELD mode n
   FIELD position n
   FIELD available n
   FIELD prefix u8
;STRUCTURE
private
CAST: >READER ( ^u8 -- ^reader )
: DISPOSE ( ^u8 -- )
   >READER READER-FILE @ MATCH option
      none OF ENDOF some OF FD>N FS:CLOSE-FD drop ENDOF
   ;MATCH ;
: FILE ( ^reader -- fd )
   {: r:^ :} r READER-FILE @ MATCH option
      some OF ENDOF
      none OF s" habu-predictor" FS:TEMP-FILE dup OPTION:SOME r READER-FILE ! ENDOF
   ;MATCH ;
: CODEC ( str -- n )
   dup s" /FlateDecode" PDF:NAME= if drop 1 exit then s" /LZWDecode" PDF:NAME= if 5 else 0 then ;
: FILTER-COUNT ( ^PDF:index str ^CURSOR:cursor -- n n )
   {: ix:^ raw:str c:^ :} raw STR:LEN 0= raw s" null" STR:= or if 0 0 exit then
   raw c CURSOR:INIT c PDF:TOKEN drop {: first:str :}
   first s" [" STR:= if 0 0 begin {: count:n codec:n :}
      ix c PDF:ELEMENT {: next:str :}
      next s" ]" STR:= if c PDF:TOKEN drop STR:LEN 0<> if PDF:E-SYNTAX throw then count codec exit then
      count 1+ next CODEC
   again else c PDF:TOKEN drop STR:LEN 0<> if PDF:E-SYNTAX throw then 1 first CODEC then ;
: PARAM-DICT ( ^PDF:index str str ^CURSOR:cursor -- str )
   {: ix:^ parms:str filter:str c:^ :}
   parms STR:LEN 0= parms s" null" STR:= or if s" " exit then
   ix filter c FILTER-COUNT {: count:n codec:n :}
   parms c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= if
      count 0= if PDF:E-STREAM-FORM throw then
      count 1- 0 ?do ix c PDF:ELEMENT s" null" STR:= 0= if PDF:E-STREAM-FORM throw then loop
      ix c PDF:ELEMENT {: value:str :} c PDF:TOKEN drop s" ]" STR:= 0=
      c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-STREAM-FORM throw then value
   else count 1 > if PDF:E-STREAM-FORM throw then parms then {: dict:str :}
   dict s" null" STR:= if s" " else codec 0= if PDF:E-STREAM-FORM throw then dict then ;
: PARAM ( ^PDF:index str str n ^CURSOR:cursor -- n )
   {: ix:^ dict:str key:str default:n c:^ :}
   ix dict key c PDF:MEMBER {: raw:str :}
   raw STR:LEN 0= if default else ix raw c PDF:RESOLVE c PDF:VALUE PDF:UNSIGNED then ;
: LAST-PARMS ( n str ^ARENA:arena -- str )
   {: count:n dict:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" [" out VEC:APPEND count 1- 0 ?do s" null " out VEC:APPEND loop
   dict out VEC:APPEND s" ]" out VEC:APPEND out VEC:BYTES ;
: STREAM-PARMS ( ^PDF:index str str ^CURSOR:cursor ^ARENA:arena -- str )
   {: ix:^ dict:str filter:str c:^ a:^ :}
   dict STR:LEN 0= if s" " exit then
   ix dict s" /EarlyChange" c PDF:MEMBER STR:LEN 0= if s" " exit then
   ix filter c FILTER-COUNT {: count:n codec:n :}
   codec 5 <> if PDF:E-STREAM-FORM throw then
   ix dict s" /EarlyChange" 1 c PARAM {: early:n :}
   early 1 > if PDF:E-SYNTAX throw then
   early 1 = if s" " exit then
   count s" << /EarlyChange 0 >>" a LAST-PARMS ;
public
\ Image width and sample layout are authoritative. A declared predictor must
\ describe the same dimensions; no reinterpretation of mismatched rows.
: OPEN ( ^PDF:index str str str n n n ^ARENA:arena -- ^reader )
   {: ix:^ raw:str filter:str parms:str columns:n colors:n bits:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix parms filter c PARAM-DICT {: dict:str :}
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
   a [type] reader width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >READER {: r:^ :}
   OPTION:NONE r READER-FILE !
   ix raw filter ix dict filter c a STREAM-PARMS a PDF:STREAM-OPEN r READER-SOURCE !
   predictor r READER-PREDICTOR !
   predictor 1 <> if
      columns colors * bits * 7 + 8 / {: bytes:n :}
      bytes r READER-ROW-BYTES !
      bytes 16384 min {: window:n :}
      al window [type] u8 VEC:NEW-N r READER-ROW !
      predictor 10 >= if al window [type] u8 VEC:NEW-N r READER-PREVIOUS ! then
      colors bits * 7 + 8 / {: bpp:n :} bpp r READER-BPP !
      a bpp ARENA:ALLOC drop r READER-CARRY ! a bpp ARENA:ALLOC drop r READER-CORNER !
   then r ;
private
: PNG-PRIOR ( ^reader n n -- str )
   {: r:^ at:n n:n :} r READER-PREVIOUS @ VEC:BYTES 0 n STR:SLICE {: prior:str :}
   r READER-PRIOR-READY @ if
      r READER-ROW-BYTES @ 16384 > if
         r FILE {: f:fd :} f at FD:SEEK
         f prior STR:DATA n SPAN:MAKE FD:READ-EXACT MATCH FD:fill
            full OF ENDOF eof OF PDF:E-SYNTAX throw ENDOF ;MATCH
      then
   else 0 >U8 prior STR:DATA n SPAN:MAKE SPAN:FILL then prior ;
: KEEP-PRIOR ( ^reader str n -- )
   {: r:^ bytes:str at:n :}
   r READER-ROW-BYTES @ 16384 > if
      r FILE {: f:fd :} f at FD:SEEK f bytes FD:WRITE-FULL
   else bytes STR:DATA r READER-PREVIOUS @ VEC:BYTES STR:DATA bytes STR:LEN BYTE-COPY then ;
: NEXT ( ^reader -- str )
   {: r:^ :} r READER-SOURCE @ {: source:^ :}
   r READER-PREDICTOR @ 10 >= {: png:bool :}
   r READER-ROW-AT @ {: at:n :}
   at 0= if
      png if
         source r READER-PREFIX 1 SPAN:MAKE PDF:STREAM-READ 0= if s" " exit then
         r READER-PREFIX c@ dup 4 > if PDF:E-SYNTAX throw then r READER-MODE !
      else 1 r READER-MODE ! then
   then
   r READER-ROW @ VEC:BYTES {: window:str :}
   r READER-ROW-BYTES @ at - window STR:LEN min {: n:n :}
   window 0 n STR:SLICE {: bytes:str :}
   source bytes STR:DATA n SPAN:MAKE PDF:STREAM-READ {: made:n :}
   made 0= at 0= and png 0= and if s" " exit then
   made n <> if PDF:E-SYNTAX throw then
   png if r at n PNG-PRIOR else s" " then {: prior:str :}
   at 0= n r READER-ROW-BYTES @ = and if
      bytes prior r READER-BPP @ r READER-MODE @ PNG-FILTER:UNFILTER
   else
      bytes prior r READER-BPP @ r READER-MODE @ at r READER-CARRY @ r READER-CORNER @ PNG-FILTER:UNFILTER-PART
   then
   png if r bytes at KEEP-PRIOR then
   at n + r READER-ROW-BYTES @ = if 0 r READER-ROW-AT ! true r READER-PRIOR-READY !
   else at n + r READER-ROW-AT ! then bytes ;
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
\ Borrow decoded chunks directly, up to one fixed-size window.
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
