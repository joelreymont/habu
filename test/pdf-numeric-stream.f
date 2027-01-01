\ Numeric spelling fragmentation preserves exact real values and page paint.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/pdf-text.f
require src/lib/pdf-font.f
require src/lib/pdf-render.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/ieee754.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/test/assert.f
require test/pdf-fixture.f
package NUMERIC-STREAM-TEST
private
TYPED-VARIABLE CONFIG PROP:config
: SPLIT? ( ^ARENA:arena -- bool )
   {: a:^ :} SB-RESET 0 1 PROP:BETWEEN 0= if s" -" SB-APPEND then
   0 1000000 PROP:BETWEEN FMT:SB-INT s" ." SB-APPEND
   0 1000000 PROP:BETWEEN FMT:SB-INT SB$ a ARENA:COPY {: raw:str :}
   a PDF:DECIMAL {: d:^ :}
   0 begin dup raw STR:LEN < while {: at:n :}
      1 3 PROP:BETWEEN raw STR:LEN at - min {: len:n :}
      raw at len STR:SLICE d PDF:DECIMAL-FEED at len +
   repeat drop raw PDF:REAL IEEE754:F64>BITS d PDF:DECIMAL-REAL IEEE754:F64>BITS = ;
: GENERATED? ( -- bool ) ARENA:NEW {: a:^ :} [: a SPLIT? ;] [: a ARENA:RELEASE ;] finally ;
: ZEROS+ ( n ^VEC:vector<u8> -- ) {: count:n v:^ :} count 0 ?do 48 >U8 v VEC:PUSH c! loop ;
: BODY ( n ^ARENA:arena -- str )
   {: count:n a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" [" v VEC:APPEND count v ZEROS+ s" 3] 0 d 10 20 " v VEC:APPEND count v ZEROS+ s" 30 40 re f BT /F1 " v VEC:APPEND
   count v ZEROS+ s" 10 Tf 10 20 Td [(A) " v VEC:APPEND count v ZEROS+ s" 0 (B)] TJ ET" v VEC:APPEND v VEC:BYTES ;
: PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> -- )
   {: ix:^ p:^ a:^ out:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE RASTER:PIXELS 2drop drop out VEC:APPEND ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: PAINTED ( n ^ARENA:arena -- str )
   {: count:n a:^ :} count a BODY
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>" a PDF-FIXTURE:STANDARD-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix [: ix swap a out PAGE ;] PDF:PAGES-EACH 1 T= out VEC:BYTES ;
: FIXED-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- n )
   {: ix:^ p:^ a:^ :} a PDF-CONTENT:OPERANDS {: fixed:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: scratch:^ :} a PDF:DECIMAL {: number:^ :}
   ix p [: swap drop fixed scratch number PDF-CONTENT:FIXED-OPERANDS fixed 0 PDF-CONTENT:NUMBER 7.0 f= TTRUE ;] PDF-CONTENT:OPERATORS-STREAMED
   a ARENA:PEAK ;
: FIXED-INDEX ( n ^ARENA:arena -- ^PDF:index )
   {: count:n a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   count v ZEROS+ s" 7 w" v VEC:APPEND
   v VEC:BYTES s" " 1 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX ;
: FIXED-PEAK ( n ^ARENA:arena -- n )
   {: count:n a:^ :} count a FIXED-INDEX {: ix:^ :}
   ARENA:NEW {: work:^ :} work ARENA:ALLOCATOR [type] n ALLOC:NEW {: peak:^ :}
   [: ix [: ix swap work FIXED-PAGE peak ! ;] PDF:PAGES-EACH 1 T= peak @ ;]
   [: work ARENA:RELEASE ;] finally ;
: LEXICAL ( str ^PDF-CONTENT:stream ^n -- )
   {: op:str stream:^ total:^ :} op STR:LEN 32768 T=
   stream PDF-CONTENT:STREAM# 1 T=
   stream [: 2drop STR:LEN total +! ;] PDF-CONTENT:STREAM-EACH ;
: EXTENSION ( ^PDF:index ^PDF:page ^n -- )
   {: ix:^ p:^ total:^ :} ix p [: total LEXICAL ;] PDF-CONTENT:OPERATORS-STREAMED ;
: LONG-NAME ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   s" /" body VEC:APPEND 32768 0 do 65 >U8 body VEC:PUSH c! loop
   s"  " body VEC:APPEND 32768 0 do 88 >U8 body VEC:PUSH c! loop
   body VEC:BYTES s" " 1 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: total:^ :} 0 total !
   ix [: ix swap total EXTENSION ;] PDF:PAGES-EACH 1 T= total @ 32769 T= ;
: CHECK-EXTENSION ( str ^PDF-CONTENT:stream -- )
   {: op:str stream:^ :} op s" 1custom" STR:= TTRUE stream PDF-CONTENT:STREAM# 0 T= ;
: EXTENSION-PAGE ( ^PDF:index ^PDF:page -- )
   [: CHECK-EXTENSION ;] PDF-CONTENT:OPERATORS-STREAMED ;
: SPLIT-EXTENSION ( n ^ARENA:arena -- )
   {: prefix:n a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   prefix 0 ?do 32 >U8 body VEC:PUSH c! loop s" 1custom" body VEC:APPEND
   body VEC:BYTES s" " 1 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap EXTENSION-PAGE ;] PDF:PAGES-EACH 1 T= ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :} 0 a PAINTED 65536 a PAINTED STR:= TTRUE
   0 a FIXED-PEAK 65536 a FIXED-PEAK dup ." fixed numeric owner peak bytes: " . T= a LONG-NAME 0 a SPLIT-EXTENSION 16383 a SPLIT-EXTENSION ;
: RUN ( -- )
   128 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: GENERATED? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a CASES ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
