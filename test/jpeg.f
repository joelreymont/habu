require test/jpeg-fixture.f
require src/lib/jpeg.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/spool.f
require src/lib/fd.f

package JPEG-TEST
private
HB-TARGET-WINDOWS? 0= [if]
TYPED-VARIABLE CONFIG PROP:config
: ROW? ( str n n -- bool )
   {: row:str w:n gray:n :}
   row STR:LEN w <> if false exit then
   row STR:LEN 0 ?do row STR:DATA i + c@ gray <> if false unloop exit then loop true ;
: GRAY-CASE ( n n n ^ARENA:arena -- bool )
   {: w:n h:n gray:n a:^ :}
   w h 1 gray a JPEG-FIXTURE:GRAY VEC:BYTES {: bytes:str :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: rows:^ :}
   a ARENA:ALLOCATOR [type] bool ALLOC:NEW {: ok:^ :} true ok !
   bytes 1 -1 [: h = swap w = and ok ! ;]
   [: w gray ROW? 0= if false ok ! then 1 rows +! ;] JPEG:ROWS
   ok @ rows @ h = and ;
: CHECK? ( -- bool )
   ARENA:NEW {: a:^ :} 1 128 PROP:BETWEEN {: w:n :} 1 128 PROP:BETWEEN {: h:n :}
   0 255 PROP:BETWEEN {: gray:n :}
   [: w h gray a GRAY-CASE ;] [: a ARENA:RELEASE ;] finally ;
: BAD ( ^ARENA:arena -- )
   {: a:^ :} 32 32 1 128 a JPEG-FIXTURE:GRAY VEC:BYTES {: bytes:str :}
   [: s" not JPEG" 1 -1 [: 2drop ;] [: drop ;] JPEG:ROWS ;] JPEG:E-DATA TTHROWSQ
   [: bytes 0 bytes STR:LEN 2 - STR:SLICE 1 -1 [: 2drop ;] [: drop ;] JPEG:ROWS ;] JPEG:E-DATA TTHROWSQ
   [: bytes 1 -1 [: 2drop ;] [: drop JPEG:E-DATA throw ;] JPEG:ROWS ;] JPEG:E-DATA TTHROWSQ
   32 32 128 a GRAY-CASE TTRUE ;
: WRITE-FD ( fd str n n n -- )
   {: file:fd pixels:str w:n h:n stride:n :} pixels w h stride 90 file JPEG:WRITE-BGRA ;
: WRITE-CASE ( n n n ^ARENA:arena -- bool )
   {: w:n h:n gray:n a:^ :}
   w 4 * 8 + {: stride:n :}
   a ARENA:ALLOCATOR stride h * [type] u8 VEC:NEW-N {: pixels:^ :}
   h 0 ?do w 0 ?do
      pixels VEC:BYTES STR:DATA j stride * + i 4 * + {: p:^ :}
      gray >U8 p c! gray >U8 p 1+ c! gray >U8 p 2 + c! 255 >U8 p 3 + c!
   loop loop
   a [: pixels VEC:BYTES w h stride WRITE-FD ;] SPOOL:MAP {: encoded:str :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: rows:^ :}
   a ARENA:ALLOCATOR [type] bool ALLOC:NEW {: ok:^ :} true ok !
   encoded 3 -1 [: h = swap w = and ok ! ;]
   [: w 3 * gray ROW? 0= if false ok ! then 1 rows +! ;] JPEG:ROWS
   ok @ rows @ h = and ;
: WRITE? ( -- bool )
   ARENA:NEW {: a:^ :} 1 128 PROP:BETWEEN {: w:n :} 1 128 PROP:BETWEEN {: h:n :}
   0 255 PROP:BETWEEN {: gray:n :}
   [: w h gray a WRITE-CASE ;] [: a ARENA:RELEASE ;] finally ;
: RUN ( -- )
   80 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: CHECK? ;] PROP:CHECK TTRUE
   CONFIG [: WRITE? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a BAD ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
[then]
;package
