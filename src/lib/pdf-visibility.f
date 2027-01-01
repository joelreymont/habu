\ Page-local ownership of pixels attributable to a glyph. A sparse tile is
\ allocated only for ink, and returned when the last owned pixel is covered.
\ The original raster remains authoritative; each paint is sampled through its
\ actual clip, transform, path or stencil in a small temporary Cairo group.
require src/lib/pdf.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/le.f

package PDF-VISIBILITY
private
32 constant SIDE
SIDE SIDE * 2 * constant PIXEL-BYTES
STRUCTURE owner DERIVE addr
   FIELD glyph n
   FIELD pixels n
;STRUCTURE
STRUCTURE tile DERIVE addr
   FIELD used n
   FIELD owners ^u8
   FIELD palette ^VEC:vector<owner>
;STRUCTURE
public
STRUCTURE visibility OPAQUE DERIVE addr
   FIELD raster ^RASTER:surface
   FIELD al ^ALLOC:allocator
   FIELD cols n
   FIELD rows n
   FIELD tiles ^VEC:vector<nullable<tile>>
   FIELD counts ^VEC:vector<n>
;STRUCTURE
private
CAST: >VISIBILITY ( ^u8 -- ^visibility )
CAST: >TILE ( ^u8 -- ^tile )
: DROP-TILE ( ^tile ^visibility -- )
   {: t:^ v:^ :} v VISIBILITY-AL @ {: al:^ :}
   t TILE-PALETTE @ dup NULL-PTR <> if VEC:DELETE else drop then
   al t BYTE-VIEW ALLOC:FREE ;
: DISPOSE ( ^u8 -- )
   >VISIBILITY {: v:^ :} v VISIBILITY-TILES @ {: tiles:^ :} tiles NULL-PTR = if exit then
   tiles VEC:COUNT 0 ?do tiles i VEC:AT @ MATCH nullable
      none OF ENDOF some OF v DROP-TILE ENDOF ;MATCH loop ;
public
: OPEN ( ^RASTER:surface ^ARENA:arena -- ^visibility )
   {: s:^ a:^ :} s RASTER:PIXELS drop {: pixels:str w:n h:n :}
   a [type] visibility width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >VISIBILITY {: v:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al [type] ALLOC:allocator ALLOC:NEW {: charged:^ :} a charged ARENA:ACCOUNTED-HEAP
   charged v VISIBILITY-AL ! s v VISIBILITY-RASTER !
   w SIDE 1- + SIDE / {: cols:n :} h SIDE 1- + SIDE / {: rows:n :}
   cols v VISIBILITY-COLS ! rows v VISIBILITY-ROWS !
   al cols rows * [type] nullable<tile> VEC:NEW-N v VISIBILITY-TILES !
   al 1 [type] n VEC:NEW-N v VISIBILITY-COUNTS ! v ;
: GLYPH ( ^visibility -- n )
   VISIBILITY-COUNTS @ dup VEC:COUNT swap VEC:PUSH drop ;
: VISIBLE? ( ^visibility n -- bool )
   {: v:^ id:n :} v VISIBILITY-COUNTS @ id VEC:AT @ 0 > ;
private
: ADD-TILE ( ^visibility -- ^tile )
   VISIBILITY-AL @ {: al:^ :} al TILE-BYTES PIXEL-BYTES + ALLOC:BYTES drop >TILE {: t:^ :}
   t BYTE-VIEW TILE-BYTES + t TILE-OWNERS !
   [: al 0 [type] owner VEC:NEW t TILE-PALETTE ! ;] catch dup 0<> if al t BYTE-VIEW ALLOC:FREE throw then drop t ;
: OWNER ( ^tile n n -- ^u8 )
   {: t:^ x:n y:n :}
   t TILE-OWNERS @ y SIDE mod SIDE * x SIDE mod + 2 * + ;
: GLYPH-AT ( ^tile ^u8 -- n )
   {: t:^ at:^ :} at LE:U16@ dup 0= if exit then
   1- t TILE-PALETTE @ swap VEC:AT OWNER-GLYPH @ ;
\ At most one live palette entry per occupied tile pixel. The 16-bit index
\ therefore has a geometric bound, independent of a page's total glyph IDs.
: PALETTE-ID ( ^tile n -- n )
   {: t:^ id:n :} t TILE-PALETTE @ {: refs:^ :}
   refs VEC:COUNT 0 ?do
      refs i VEC:AT {: ref:^ :}
      ref OWNER-PIXELS @ 0<> ref OWNER-GLYPH @ id = and if i 1+ unloop exit then
   loop
   refs VEC:COUNT 0 ?do
      refs i VEC:AT {: ref:^ :}
      ref OWNER-PIXELS @ 0= if id ref OWNER-GLYPH ! i 1+ unloop exit then
   loop
   id refs VEC:PUSH OWNER-GLYPH ! refs VEC:COUNT ;
: DECREMENT ( ^visibility ^tile ^u8 -- )
   {: v:^ t:^ at:^ :} at LE:U16@ 1- t TILE-PALETTE @ swap VEC:AT {: ref:^ :}
   v VISIBILITY-COUNTS @ ref OWNER-GLYPH @ VEC:AT dup @ 1- swap !
   ref OWNER-PIXELS dup @ 1- swap !
   t TILE-USED dup @ 1- swap ! 0 at LE:U16! ;
: OWN ( ^visibility ^tile ^u8 n -- )
   {: v:^ t:^ at:^ id:n :}
   t id PALETTE-ID {: ix:n :}
   ix 1- t TILE-PALETTE @ swap VEC:AT OWNER-PIXELS dup @ 1+ swap !
   v VISIBILITY-COUNTS @ id VEC:AT dup @ 1+ swap !
   t TILE-USED dup @ 1+ swap ! ix at LE:U16! ;
\ Pixman integer OVER of one premultiplied channel (rounded division by255).
: OVER-BYTE ( n n n -- n )
   {: src:n dst:n alpha:n :}
   dst 255 alpha - * 128 + dup 8 rshift + 8 rshift src + ;
: CONTRAST? ( ^u8 ^u8 n -- bool )
   {: sample:^ pixel:^ alpha:n :}
   3 0 ?do sample i + c@ pixel i + c@ alpha OVER-BYTE pixel i + c@ <> if true unloop exit then loop false ;
: SAMPLE ( str n n n n n n ^visibility ^nullable<tile> -- )
   {: pixels:str x:n y:n w:n h:n stride:n id:n v:^ slot:^ :}
   v VISIBILITY-RASTER @ RASTER:PIXELS {: original:str ww:n hh:n row:n :}
   h 0 ?do w 0 ?do
      pixels STR:DATA j stride * i 4 * + + {: sample:^ :}
      sample 3 + c@ {: alpha:n :}
      alpha 0<> if
         x i + {: px:n :} y j + {: py:n :}
         id 0<> if
            slot @ MATCH nullable none OF ENDOF some OF {: old-tile:^ :}
               old-tile dup px py OWNER GLYPH-AT dup 0<> swap id <> and if PDF:E-STREAM-FORM throw then
            ENDOF ;MATCH
            original STR:DATA py row * px 4 * + + {: previous:^ :}
            sample previous alpha CONTRAST? if
               slot @ MATCH nullable
                  none OF v ADD-TILE dup NULLABLE:SOME slot ! ENDOF some OF ENDOF ;MATCH {: t:^ :}
               t px py OWNER {: at:^ :}
               at LE:U16@ 0= if v t at id OWN then
            then
         else
            slot @ MATCH nullable
               none OF ENDOF
               some OF {: t:^ :} t px py OWNER {: at:^ :} at LE:U16@ {: old:n :}
                  old 0<> if alpha 255 <> if PDF:E-STREAM-FORM throw then
                     v t at DECREMENT then
               ENDOF
            ;MATCH
         then
      then
   loop loop
   slot @ MATCH nullable none OF ENDOF some OF {: t:^ :}
      t TILE-USED @ 0= if v t swap DROP-TILE NULLABLE:NONE slot ! then
   ENDOF ;MATCH ;
: TILE ( n n n ^visibility [ -- ] -- )
   {: tx:n ty:n id:n v:^ paint :}
   v VISIBILITY-TILES @ ty v VISIBILITY-COLS @ * tx + VEC:AT {: slot:^ :}
   id 0= slot @ NULLABLE:NONE = and if exit then
   v VISIBILITY-RASTER @ tx SIDE * ty SIDE * SIDE SIDE paint
   [: id v slot SAMPLE ;] RASTER:PAINT-SAMPLE ;
public
\ Bounds only accelerate tile selection; actual sampled paint decides ownership.
\ A partial overlay of earlier ink and overlapping visible glyphs explicitly
\ refuse until the exact contribution of every underlying glyph can be tracked.
: TRACK ( n n n n n ^visibility [ -- ] -- )
   {: x:n y:n w:n h:n id:n v:^ paint :}
   w 0 <= h 0 <= or if exit then
   y h + SIDE 1- + SIDE / v VISIBILITY-ROWS @ min y 0 max SIDE / ?do
      x w + SIDE 1- + SIDE / v VISIBILITY-COLS @ min x 0 max SIDE / ?do
         i j id v paint TILE
      loop
   loop ;
;package
