\ Pull decoders agree with independently generated source bytes over arbitrary
\ input/output boundaries; interleaved raw and Flate readers own distinct state.
require src/lib/pdf.f
require src/lib/pdf-image-stream.f
require test/pdf-fixture.f
require src/lib/zlib.f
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
: CASE? ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: original:^ :} al VEC:NEW-BYTES {: compressed:^ :}
   0 20000 PROP:BETWEEN {: len:n :} 1 4096 PROP:BETWEEN {: chunk:n :}
   0 $7FFFFFFF PROP:BETWEEN {: seed:n :}
   len 0 ?do i seed xor $9E3779B1 * dup 13 rshift xor dup 7 lshift xor 255 and >U8 original VEC:PUSH c! loop
   original VEC:BYTES compressed ZLIB:DEFLATE-FRAMED
   original VEC:BYTES s" " s" " a PDF:STREAM-OPEN {: raw:^ :}
   compressed VEC:BYTES s" [/FlateDecode]" s" [null]" a PDF:STREAM-OPEN {: flate:^ :}
   al chunk [type] u8 VEC:NEW-N {: room:^ :}
   0 begin dup len < while {: at:n :}
      raw original VEC:BYTES room at READ-CHECK? 0= if false exit then
      flate original VEC:BYTES room at READ-CHECK? 0= if false exit then
      at chunk + len min
   repeat drop
   raw room VEC:SPAN PDF:STREAM-READ 0= flate room VEC:SPAN PDF:STREAM-READ 0= and ;
: PROP? ( -- bool ) ARENA:NEW {: a:^ :} [: a CASE? ;] [: a ARENA:RELEASE ;] finally ;
: BAD ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: compressed:^ :}
   s" abcdef" compressed ZLIB:DEFLATE-FRAMED
   al 32 [type] u8 VEC:NEW-N {: room:^ :}
   compressed VEC:BYTES 0 compressed VEC:COUNT 1- STR:SLICE s" /FlateDecode" s" " a PDF:STREAM-OPEN {: cut:^ :}
   [: cut room VEC:SPAN PDF:STREAM-READ drop ;] ZLIB:E-DATA TTHROWSQ
   0 >U8 compressed VEC:PUSH c!
   compressed VEC:BYTES s" /FlateDecode" s" " a PDF:STREAM-OPEN {: trailing:^ :}
   [: trailing room VEC:SPAN PDF:STREAM-READ drop ;] ZLIB:E-DATA TTHROWSQ ;
: HUGE-ROW ( ^ARENA:arena ^ARENA:arena -- )
   {: a:^ owner:^ :}
   s" " s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: encoded:^ :}
   S\" \x00\x80" encoded ZLIB:DEFLATE-FRAMED
   owner 262144 ARENA:LIMIT!
   [: ix encoded VEC:BYTES s" /FlateDecode" s" << /Predictor 15 /Columns 1073741824 >>"
      1073741824 1 8 owner PDF-IMAGE-STREAM:OPEN
      owner 1 ARENA:ALLOC SPAN:MAKE PDF-IMAGE-STREAM:READ drop ;] PDF:E-SYNTAX TTHROWSQ
   owner ARENA:PEAK 65536 <= TTRUE ;
: AMPLIFICATION ( -- )
   ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: a owner HUGE-ROW ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: RUN ( -- )
   60 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: PROP? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a BAD ;] [: a ARENA:RELEASE ;] finally AMPLIFICATION T-REPORT ;
RUN
;package
