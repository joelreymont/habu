\ Pull decoders agree with independently generated source bytes over arbitrary
\ input/output boundaries; interleaved readers own distinct state.
require src/lib/pdf.f
require src/lib/pdf-image-stream.f
require test/pdf-fixture.f
require test/png-filter-fixture.f
require src/lib/fmt.f
require src/lib/zlib.f
require src/lib/hex.f
require src/lib/span.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/string.f
require src/lib/test/assert.f

package PDF-STREAM-TEST
private
TYPED-VARIABLE CONFIG PROP:config
: READ-CHECK? ( ^PDF:stream-reader str ^VEC:vector<u8> n -- bool )
   {: reader:^ expected:str room:^ at:n :}
   reader room VEC:SPAN PDF:STREAM-READ {: made:n :}
   made expected STR:LEN at - room VEC:COUNT min <> if false exit then
   room VEC:BYTES 0 made STR:SLICE expected at made STR:SLICE STR:= ;
: INDEX ( ^ARENA:arena -- ^PDF:index )
   {: a:^ :} s" " s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX ;
: ENCODED ( str n ^ARENA:arena -- str )
   {: raw:str id:n a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   id case
      0 of raw out ZLIB:DEFLATE-FRAMED endof
      1 of raw out HEX:ENCODE+ endof
      2 of raw out PDF-FIXTURE:B85-ENCODE endof
      raw STR:LEN 0 ?do 0 >U8 out VEC:PUSH c! raw STR:DATA i + c@ >U8 out VEC:PUSH c! loop
   endcase out VEC:BYTES ;
: NAME ( n -- str )
   {: id:n :} id 0= if s" /FlateDecode" exit then id 1 = if s" /ASCIIHexDecode" exit then
   id 2 = if s" /ASCII85Decode" else s" /RunLengthDecode" then ;
\ One to five filters in any order, the first decoded being the last applied.
: CHAIN ( ^PDF:index str ^ARENA:arena -- ^PDF:stream-reader )
   {: ix:^ original:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: names:^ :}
   original s" ]" 1 5 PROP:BETWEEN 0 ?do {: raw:str after:str :}
      0 3 PROP:BETWEEN {: id:n :} names 0 VEC:RESIZE-N
      id NAME names VEC:APPEND after names VEC:APPEND
      raw id a ENCODED names VEC:BYTES a ARENA:COPY
   loop {: raw:str after:str :}
   names 0 VEC:RESIZE-N s" [" names VEC:APPEND after names VEC:APPEND
   ix raw names VEC:BYTES s" [null]" a PDF:STREAM-OPEN ;
: CASE? ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: original:^ :} al VEC:NEW-BYTES {: compressed:^ :}
   0 20000 PROP:BETWEEN {: len:n :} 1 4096 PROP:BETWEEN {: chunk:n :}
   0 $7FFFFFFF PROP:BETWEEN {: seed:n :}
   len 0 ?do i seed xor $9E3779B1 * dup 13 rshift xor dup 7 lshift xor 255 and >U8 original VEC:PUSH c! loop
   original VEC:BYTES compressed ZLIB:DEFLATE-FRAMED
   a INDEX {: ix:^ :} ix original VEC:BYTES s" " s" " a PDF:STREAM-OPEN {: raw:^ :}
   ix compressed VEC:BYTES s" [/FlateDecode]" s" [null]" a PDF:STREAM-OPEN {: flate:^ :}
   ix original VEC:BYTES a CHAIN {: chain:^ :}
   al chunk [type] u8 VEC:NEW-N {: room:^ :}
   0 begin dup len < while {: at:n :}
      chain original VEC:BYTES room at READ-CHECK? 0= if false exit then
      raw original VEC:BYTES room at READ-CHECK? 0= if false exit then
      flate original VEC:BYTES room at READ-CHECK? 0= if false exit then
      at chunk + len min
   repeat drop
   chain room VEC:SPAN PDF:STREAM-READ 0=
   raw room VEC:SPAN PDF:STREAM-READ 0= and flate room VEC:SPAN PDF:STREAM-READ 0= and ;
: PROP? ( -- bool ) ARENA:NEW {: a:^ :} [: a CASE? ;] [: a ARENA:RELEASE ;] finally ;
: BAD ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: compressed:^ :}
   s" abcdef" compressed ZLIB:DEFLATE-FRAMED
   al 32 [type] u8 VEC:NEW-N {: room:^ :}
   a INDEX {: ix:^ :}
   ix compressed VEC:BYTES 0 compressed VEC:COUNT 1- STR:SLICE s" /FlateDecode" s" " a PDF:STREAM-OPEN {: cut:^ :}
   [: cut room VEC:SPAN PDF:STREAM-READ drop ;] ZLIB:E-DATA TTHROWSQ
   0 >U8 compressed VEC:PUSH c!
   ix compressed VEC:BYTES s" /FlateDecode" s" " a PDF:STREAM-OPEN {: trailing:^ :}
   trailing room VEC:SPAN PDF:STREAM-READ 6 T= ;
: HUGE-ROW ( ^ARENA:arena ^ARENA:arena -- )
   {: a:^ owner:^ :}
   a INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: encoded:^ :}
   S\" \x00\x80" encoded ZLIB:DEFLATE-FRAMED
   owner 262144 ARENA:LIMIT!
   [: ix encoded VEC:BYTES s" /FlateDecode" s" << /Predictor 15 /Columns 1073741824 >>"
      1073741824 1 8 owner PDF-IMAGE-STREAM:OPEN
      owner 1 ARENA:ALLOC SPAN:MAKE PDF-IMAGE-STREAM:READ drop ;] PDF:E-SYNTAX TTHROWSQ
   owner ARENA:PEAK dup . 81920 <= TTRUE ;
: AMPLIFICATION ( -- )
   ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: a owner HUGE-ROW ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: SAMPLE ( n n -- n ) {: x:n y:n :} x 251 mod y 13 * + 255 and ;
: WIDE-ROW ( n bool ^ARENA:arena ^ARENA:arena -- n )
   {: width:n png:bool a:^ owner:^ :}
   a INDEX {: ix:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: encoded:^ :} al VEC:NEW-BYTES {: compressed:^ :}
   al width 3 * [type] u8 VEC:NEW-N {: current:^ :}
   al width 3 * [type] u8 VEC:NEW-N {: previous:^ :}
   png if 5 else 2 then {: rows:n :}
   rows 0 ?do
      current VEC:COUNT 0 ?do i j SAMPLE >U8 current i VEC:AT c! loop
      png if i >U8 encoded VEC:PUSH c! then
      current VEC:BYTES i 0= if s" " else previous VEC:BYTES then
      3 png if i else 1 then encoded PNG-FILTER-FIXTURE:ROW+
      current VEC:BYTES STR:DATA previous VEC:BYTES STR:DATA current VEC:COUNT BYTE-COPY
   loop
   encoded VEC:BYTES compressed ZLIB:DEFLATE-FRAMED
   owner 262144 ARENA:LIMIT!
   SB-RESET s" << /Predictor " SB-APPEND png if 15 else 2 then FMT:SB-INT
   s"  /Colors 3 /Columns " SB-APPEND width FMT:SB-INT s"  >>" SB-APPEND
   ix compressed VEC:BYTES s" /FlateDecode" SB$ width 3 8 owner PDF-IMAGE-STREAM:OPEN {: reader:^ :}
   owner ARENA:ALLOCATOR 7777 [type] u8 VEC:NEW-N {: room:^ :}
   width 3 * {: stride:n :} stride rows * {: total:n :}
   0 begin dup total < while {: at:n :}
      reader room VEC:SPAN PDF-IMAGE-STREAM:READ {: made:n :}
      made total at - 7777 min T=
      made 0 ?do
         room i VEC:AT c@ at i + stride mod at i + stride / SAMPLE <> if false TTRUE leave then
      loop at made +
   repeat drop
   reader room VEC:SPAN PDF-IMAGE-STREAM:READ 0 T=
   owner ARENA:PEAK ;
: WIDE ( n bool -- n )
   {: width:n png:bool :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: width png a owner WIDE-ROW ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: WIDE-CASES ( -- )
   100003 true WIDE 1000003 true WIDE 2dup T= s" PNG wide row arena bytes: " type . . cr
   100003 false WIDE 1000003 false WIDE 2dup T= s" TIFF wide row arena bytes: " type . . cr ;
: RUN ( -- )
   60 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: PROP? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a BAD ;] [: a ARENA:RELEASE ;] finally AMPLIFICATION WIDE-CASES T-REPORT ;
RUN
;package
