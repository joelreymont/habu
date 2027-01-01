require test/png-filter-fixture.f
require src/lib/png-filter.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/string.f

package PNG-FILTER-TEST
private
TYPED-VARIABLE CONFIG PROP:config
: CASE? ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: prior:^ :} al VEC:NEW-BYTES {: current:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   1 400 PROP:BETWEEN {: len:n :} 1 8 PROP:BETWEEN {: bpp:n :}
   0 $7FFFFFFF PROP:BETWEEN {: seed:n :}
   len 0 ?do i seed xor 37 * 255 and >U8 prior VEC:PUSH c!
      i seed + $9E3779B1 * dup 13 rshift xor 255 and >U8 current VEC:PUSH c!
   loop
   5 0 ?do
      encoded 0 VEC:RESIZE-N current VEC:BYTES prior VEC:BYTES bpp i encoded PNG-FILTER-FIXTURE:ROW+
      encoded VEC:BYTES prior VEC:BYTES bpp i PNG-FILTER:UNFILTER
      encoded VEC:BYTES current VEC:BYTES STR:= 0= if false unloop exit then
   loop true ;
: PROP? ( -- bool ) ARENA:NEW {: a:^ :} [: a CASE? ;] [: a ARENA:RELEASE ;] finally ;
: RUN ( -- )
   100 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: PROP? ;] PROP:CHECK TTRUE T-REPORT ;
RUN
;package
