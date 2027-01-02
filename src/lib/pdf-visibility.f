\ Page-local ownership of actual glyph pixels. A single-owner pixel uses a
\ compact tile palette. Only overlapping pixels have additional counterfactual
\ contributions. Tiles with a varied non-text backdrop allocate RGB samples;
\ flat backgrounds use one color. Nothing is retained by render-only callers.
\ A group's visibility holds four channels and counts no glyph: one opened on the
\ page's surface is painted by GROUP-SOURCE into its own tiles and ended by
\ GROUP-END; one opened on a clear surface of its own is painted as a page is, by
\ PAINT and SOURCE, and merged by MERGE.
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
SIDE SIDE * constant PIXELS
PIXELS 2 * constant PIXEL-BYTES
STRUCTURE owner DERIVE addr
   FIELD glyph n
   FIELD pixels n
;STRUCTURE
STRUCTURE short-extra DERIVE addr
   FIELD baseline u32
   FIELD next u16
   FIELD glyph u16
;STRUCTURE
STRUCTURE extra DERIVE addr
   FIELD next n
   FIELD glyph n
   FIELD baseline n
;STRUCTURE
STRUCTURE tile DERIVE addr
   FIELD used n
   FIELD owners ^u8
   FIELD palette ^VEC:vector<owner>
   FIELD background n
   FIELD background-set bool
   FIELD rgba bool
   FIELD backdrop ^u8
   FIELD counter ^u8
   FIELD heads ^u8
   FIELD short ^VEC:vector<short-extra>
   FIELD wide ^VEC:vector<extra>
   FIELD names ^VEC:vector<owner>
   FIELD widened bool
   FIELD free n
   FIELD extra-count n
;STRUCTURE
public
STRUCTURE visibility OPAQUE DERIVE addr
   FIELD raster ^RASTER:surface
   FIELD width n
   FIELD height n
   FIELD al ^ALLOC:allocator
   FIELD cols n
   FIELD rows n
   FIELD tiles ^VEC:vector<nullable<tile>>
   FIELD counts ^VEC:vector<n>
   FIELD group bool
   FIELD tracked bool
   FIELD touched ^VEC:vector<n>
;STRUCTURE
private
CAST: >VISIBILITY ( ^u8 -- ^visibility )
CAST: >TILE ( ^u8 -- ^tile )
: DROP-EXTRAS ( ^tile ^visibility -- )
   {: t:^ v:^ :}
   t TILE-SHORT @ dup NULL-PTR <> if VEC:DELETE else drop then
   t TILE-WIDE @ dup NULL-PTR <> if VEC:DELETE else drop then
   t TILE-NAMES @ dup NULL-PTR <> if VEC:DELETE else drop then
   v VISIBILITY-AL @ t TILE-HEADS @ ALLOC:FREE
   NULL-PTR t TILE-HEADS ! NULL-PTR t TILE-SHORT ! NULL-PTR t TILE-WIDE !
   NULL-PTR t TILE-NAMES ! false t TILE-WIDENED ! 0 t TILE-FREE ! ;
: DROP-TILE ( ^tile ^visibility -- )
   {: t:^ v:^ :} t v DROP-EXTRAS
   t TILE-PALETTE @ dup NULL-PTR <> if VEC:DELETE else drop then
   v VISIBILITY-AL @ {: al:^ :}
   al t TILE-BACKDROP @ ALLOC:FREE al t TILE-COUNTER @ ALLOC:FREE al t BYTE-VIEW ALLOC:FREE ;
: DISPOSE ( ^u8 -- )
   >VISIBILITY {: v:^ :} v VISIBILITY-TILES @ {: tiles:^ :} tiles NULL-PTR = if exit then
   tiles VEC:COUNT 0 ?do tiles i VEC:AT @ MATCH nullable
      none OF ENDOF some OF v DROP-TILE ENDOF ;MATCH loop ;
public
private
: OPEN-IN ( ^RASTER:surface ^ARENA:arena bool bool -- ^visibility )
   {: s:^ a:^ group:bool tracked:bool :} s RASTER:PIXELS drop {: pixels:str w:n h:n :}
   a [type] visibility width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >VISIBILITY {: v:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al [type] ALLOC:allocator ALLOC:NEW {: charged:^ :} a charged ARENA:ACCOUNTED-HEAP
   charged v VISIBILITY-AL ! s v VISIBILITY-RASTER !
   w v VISIBILITY-WIDTH ! h v VISIBILITY-HEIGHT !
   group v VISIBILITY-GROUP ! tracked v VISIBILITY-TRACKED !
   w SIDE 1- + SIDE / {: cols:n :} h SIDE 1- + SIDE / {: rows:n :}
   cols v VISIBILITY-COLS ! rows v VISIBILITY-ROWS !
   al cols rows * [type] nullable<tile> VEC:NEW-N v VISIBILITY-TILES !
   group if al 0 [type] n VEC:NEW v VISIBILITY-TOUCHED !
   else al 1 [type] n VEC:NEW-N v VISIBILITY-COUNTS ! then v ;
public
: OPEN ( ^RASTER:surface ^ARENA:arena -- ^visibility ) false true OPEN-IN ;
: GROUP-OPEN ( ^RASTER:surface ^ARENA:arena bool -- ^visibility )
   {: s:^ a:^ tracked:bool :} s a true tracked OPEN-IN ;
: GLYPH ( ^visibility -- n )
   VISIBILITY-COUNTS @ dup VEC:COUNT swap VEC:PUSH drop ;
: VISIBLE? ( ^visibility n -- bool )
   {: v:^ id:n :} v VISIBILITY-COUNTS @ id VEC:AT @ 0 > ;
private
: ADD-TILE ( ^visibility bool -- ^tile )
   {: v:^ sources:bool :} v VISIBILITY-AL @ {: al:^ :}
   v VISIBILITY-TRACKED @ if PIXEL-BYTES else 0 then {: owners:n :}
   sources if PIXELS 4 * else 0 then {: source:n :}
   al TILE-BYTES owners + source + ALLOC:BYTES drop >TILE {: t:^ :}
   v VISIBILITY-GROUP @ t TILE-RGBA !
   owners 0<> if t BYTE-VIEW TILE-BYTES + t TILE-OWNERS !
      [: al 0 [type] owner VEC:NEW t TILE-PALETTE ! ;] catch dup 0<> if al t BYTE-VIEW ALLOC:FREE throw then drop
   then t ;
: SOURCE-BYTES ( ^tile -- ^u8 )
   {: t:^ :} t BYTE-VIEW TILE-BYTES + t TILE-OWNERS @ NULL-PTR <> if PIXEL-BYTES + then ;
: PIXEL ( n n -- n ) {: x:n y:n :} y SIDE mod SIDE * x SIDE mod + ;
: PIXEL-OWNER ( ^tile n -- ^u8 ) {: t:^ index:n :} t TILE-OWNERS @ index 2 * + ;
: PRIMARY-ID ( ^tile n -- n )
   {: t:^ index:n :} t index PIXEL-OWNER LE:U16@ dup 0= if exit then
   1- t TILE-PALETTE @ swap VEC:AT OWNER-GLYPH @ ;
: PALETTE-ID ( ^VEC:vector<owner> n -- n )
   {: refs:^ id:n :}
   refs VEC:COUNT 0 ?do refs i VEC:AT {: ref:^ :}
      ref OWNER-PIXELS @ 0<> ref OWNER-GLYPH @ id = and if i 1+ unloop exit then
   loop
   refs VEC:COUNT 0 ?do refs i VEC:AT {: ref:^ :}
      ref OWNER-PIXELS @ 0= if id ref OWNER-GLYPH ! i 1+ unloop exit then
   loop id refs VEC:PUSH OWNER-GLYPH ! refs VEC:COUNT ;
: COUNT+ ( ^visibility ^tile n -- )
   {: v:^ t:^ id:n :} v VISIBILITY-GROUP @ 0= if v VISIBILITY-COUNTS @ id VEC:AT dup @ 1+ swap ! then t TILE-USED dup @ 1+ swap ! ;
: COUNT- ( ^visibility ^tile n -- )
   {: v:^ t:^ id:n :} v VISIBILITY-GROUP @ 0= if v VISIBILITY-COUNTS @ id VEC:AT dup @ 1- swap ! then t TILE-USED dup @ 1- swap ! ;
: PRIMARY-ADD ( ^visibility ^tile n n bool -- )
   {: v:^ t:^ index:n id:n count:bool :} t TILE-PALETTE @ id PALETTE-ID {: ix:n :}
   ix 1- t TILE-PALETTE @ swap VEC:AT OWNER-PIXELS dup @ 1+ swap !
   ix t index PIXEL-OWNER LE:U16! count if v t id COUNT+ then ;
: PRIMARY-DROP ( ^visibility ^tile n bool -- )
   {: v:^ t:^ index:n count:bool :} t index PIXEL-OWNER {: at:^ :}
   at LE:U16@ 1- t TILE-PALETTE @ swap VEC:AT {: ref:^ :}
   ref OWNER-PIXELS dup @ 1- swap ! 0 at LE:U16!
   count if v t ref OWNER-GLYPH @ COUNT- then ;
: RGB@ ( ^u8 -- n )
   {: b:^ :} b c@ b 1+ c@ 8 lshift or b 2 + c@ 16 lshift or ;
: RGB! ( n ^u8 -- )
   {: color:n b:^ :} color 255 and >U8 b c!
   color 8 rshift 255 and >U8 b 1+ c! color 16 rshift >U8 b 2 + c! ;
: COLOR-BYTES ( ^tile -- n ) TILE-RGBA @ if 4 else 3 then ;
: COLOR@ ( ^u8 ^tile -- n )
   {: b:^ t:^ :} t TILE-RGBA @ if b LE:U32@ else b RGB@ then ;
: COLOR! ( n ^u8 ^tile -- )
   {: color:n b:^ t:^ :} t TILE-RGBA @ if color >U32 b LE:U32! else color b RGB! then ;
: COMPOSE ( n n n ^tile -- n )
   TILE-RGBA @ if RASTER:OVER-RGBA else RASTER:OVER-RGB then ;
: BACKDROP@ ( ^tile n -- n )
   {: t:^ index:n :} t TILE-BACKDROP @ dup NULL-PTR = if drop t TILE-BACKGROUND @ else index t COLOR-BYTES * + t COLOR@ then ;
: BACKDROP! ( ^visibility ^tile n n -- )
   {: v:^ t:^ index:n color:n :}
   t TILE-BACKDROP @ NULL-PTR = if
      t TILE-BACKGROUND-SET @ 0= if color t TILE-BACKGROUND ! true t TILE-BACKGROUND-SET ! exit then
      color t TILE-BACKGROUND @ = if exit then
      v VISIBILITY-AL @ PIXELS t COLOR-BYTES * ALLOC:BYTES drop {: bytes:^ :}
      bytes t TILE-BACKDROP ! PIXELS 0 ?do t TILE-BACKGROUND @ bytes i t COLOR-BYTES * + t COLOR! loop
   then color t TILE-BACKDROP @ index t COLOR-BYTES * + t COLOR! ;
\ Most sole owners have the all-no-text backdrop as their own witness.
\ Allocate a second RGB tile only when a surviving overlap has a different
\ individual counterfactual. Its baseline must not be replaced by the backdrop.
: COUNTER@ ( ^tile n -- n )
   {: t:^ index:n :} t TILE-COUNTER @ dup NULL-PTR = if drop t index BACKDROP@ else index t COLOR-BYTES * + t COLOR@ then ;
: COUNTER! ( ^visibility ^tile n n -- )
   {: v:^ t:^ index:n color:n :}
   t TILE-COUNTER @ NULL-PTR = if
      color t index BACKDROP@ = if exit then
      v VISIBILITY-AL @ PIXELS t COLOR-BYTES * ALLOC:BYTES drop {: bytes:^ :}
      bytes t TILE-COUNTER ! PIXELS 0 ?do t i BACKDROP@ bytes i t COLOR-BYTES * + t COLOR! loop
   then color t TILE-COUNTER @ index t COLOR-BYTES * + t COLOR! ;
: HEAD@ ( ^tile n -- n )
   {: t:^ index:n :} t TILE-HEADS @ {: heads:^ :}
   heads NULL-PTR = if 0 exit then
   t TILE-WIDENED @ if heads index cells + CELL-VIEW @ else heads index 2 * + LE:U16@ then ;
: HEAD! ( n ^tile n -- )
   {: ix:n t:^ index:n :} t TILE-HEADS @ {: heads:^ :}
   t TILE-WIDENED @ if ix heads index cells + CELL-VIEW ! else ix heads index 2 * + LE:U16! then ;
: SHORT-ENTRY ( ^tile n -- ^short-extra )
   {: t:^ ix:n :} t TILE-SHORT @ ix 1- VEC:AT ;
: WIDE-ENTRY ( ^tile n -- ^extra )
   {: t:^ ix:n :} t TILE-WIDE @ ix 1- VEC:AT ;
: EXTRA-GET ( ^tile n -- n n n )
   {: t:^ ix:n :}
   t TILE-WIDENED @ if
      t ix WIDE-ENTRY {: e:^ :} e EXTRA-NEXT @ e EXTRA-GLYPH @ e EXTRA-BASELINE @
   else
      t ix SHORT-ENTRY {: e:^ :}
      e SHORT-EXTRA-NEXT @ e SHORT-EXTRA-GLYPH @ dup 0<> if
         1- t TILE-NAMES @ swap VEC:AT OWNER-GLYPH @ then e SHORT-EXTRA-BASELINE @
   then ;
: NEXT! ( n ^tile n -- )
   {: next:n t:^ ix:n :}
   t TILE-WIDENED @ if next t ix WIDE-ENTRY EXTRA-NEXT !
   else next >U16 t ix SHORT-ENTRY SHORT-EXTRA-NEXT ! then ;
: BASELINE! ( n ^tile n -- )
   {: baseline:n t:^ ix:n :}
   t TILE-WIDENED @ if baseline t ix WIDE-ENTRY EXTRA-BASELINE !
   else baseline >U32 t ix SHORT-ENTRY SHORT-EXTRA-BASELINE ! then ;
: EXTRA-INIT ( ^visibility ^tile -- )
   {: v:^ t:^ :} t TILE-HEADS @ NULL-PTR <> if exit then
   v VISIBILITY-AL @ {: al:^ :}
   al PIXEL-BYTES ALLOC:BYTES drop t TILE-HEADS !
   al 0 [type] short-extra VEC:NEW t TILE-SHORT !
   al 0 [type] owner VEC:NEW t TILE-NAMES ! ;
\ The compact indices have no global glyph or overlap-count limit. Widen
\ only this tile if its actual live/reused indices outgrow 16 bits.
: WIDEN ( ^visibility ^tile -- )
   {: v:^ t:^ :} v VISIBILITY-AL @ {: al:^ :}
   t TILE-SHORT @ {: old:^ :} t TILE-NAMES @ {: names:^ :}
   al old VEC:COUNT [type] extra VEC:NEW-N {: wide:^ :} wide t TILE-WIDE !
   al PIXELS cells ALLOC:BYTES drop {: heads:^ :}
   PIXELS 0 ?do t i HEAD@ heads i cells + CELL-VIEW ! loop
   old VEC:COUNT 0 ?do old i VEC:AT {: e:^ :} wide i VEC:AT {: n:^ :}
      e SHORT-EXTRA-NEXT @ n EXTRA-NEXT !
      e SHORT-EXTRA-BASELINE @ n EXTRA-BASELINE !
      e SHORT-EXTRA-GLYPH @ dup 0<> if 1- names swap VEC:AT OWNER-GLYPH @ then n EXTRA-GLYPH !
   loop
   al t TILE-HEADS @ ALLOC:FREE old VEC:DELETE names VEC:DELETE
   NULL-PTR t TILE-SHORT ! NULL-PTR t TILE-NAMES ! heads t TILE-HEADS ! true t TILE-WIDENED ! ;
: EXTRA-SLOT ( ^visibility ^tile -- n )
   {: v:^ t:^ :}
   t TILE-FREE @ dup 0<> if t over EXTRA-GET 2drop t TILE-FREE ! exit then drop
   t TILE-WIDENED @ 0= if t TILE-SHORT @ VEC:COUNT 65535 >= if v t WIDEN then then
   t TILE-WIDENED @ if t TILE-WIDE @ dup VEC:PUSH drop VEC:COUNT
   else t TILE-SHORT @ dup VEC:PUSH drop VEC:COUNT then ;
: EXTRA-ADD ( ^visibility ^tile n n n bool -- )
   {: v:^ t:^ index:n id:n baseline:n count:bool :} v t EXTRA-INIT
   v t EXTRA-SLOT {: ix:n :}
   t TILE-WIDENED @ if 0 else t TILE-NAMES @ id PALETTE-ID then {: code:n :}
   code 65535 > if v t WIDEN then
   t index HEAD@ t ix NEXT! baseline t ix BASELINE!
   t TILE-WIDENED @ if id t ix WIDE-ENTRY EXTRA-GLYPH !
   else
      code >U16 t ix SHORT-ENTRY SHORT-EXTRA-GLYPH !
      t TILE-NAMES @ code 1- VEC:AT OWNER-PIXELS dup @ 1+ swap !
   then ix t index HEAD!
   1 t TILE-EXTRA-COUNT +! count if v t id COUNT+ then ;
: EXTRA-DROP ( ^visibility ^tile n n n bool -- n )
   {: v:^ t:^ index:n prior:n ix:n count:bool :}
   t ix EXTRA-GET {: next:n id:n baseline:n :}
   prior 0= if next t index HEAD! else next t prior NEXT! then
   t TILE-WIDENED @ if 0 t ix WIDE-ENTRY EXTRA-GLYPH !
   else t ix SHORT-ENTRY {: e:^ :}
      e SHORT-EXTRA-GLYPH @ 1- t TILE-NAMES @ swap VEC:AT OWNER-PIXELS dup @ 1- swap !
      0 >U16 e SHORT-EXTRA-GLYPH !
   then
   t TILE-FREE @ t ix NEXT! ix t TILE-FREE !
   t TILE-EXTRA-COUNT dup @ 1- swap ! count if v t id COUNT- then next ;
: EXTRA-CLEAN ( ^visibility ^tile -- )
   {: v:^ t:^ :} t TILE-EXTRA-COUNT @ 0= if t v DROP-EXTRAS then ;
: EXTRA-HAS? ( ^tile n n -- bool )
   {: t:^ index:n id:n :}
   t index HEAD@ begin dup 0<> while
      t swap EXTRA-GET {: next:n glyph:n baseline:n :}
      glyph id = if true exit then next
   repeat drop false ;
: CLEAR-PIXEL ( ^visibility ^tile n -- )
   {: v:^ t:^ index:n :}
   t index PRIMARY-ID 0<> if v t index true PRIMARY-DROP then
   t index HEAD@ 0<> if
      begin t index HEAD@ dup 0<> while {: ix:n :} v t index 0 ix true EXTRA-DROP drop repeat drop
      v t EXTRA-CLEAN
   then ;
\ Normal OVER replaces all previous ink only at opacity one. In a
\ knockout source, full geometric shape instead replaces every prior
\ group channel, even for translucent paint. The latest nonempty source
\ is then the exact representative of identical rendered ink.
: REPLACES? ( n n ^tile -- bool )
   {: source:n shape:n t:^ :} shape 255 = t TILE-RGBA @ if source 24 rshift 0<> and then ;
: UPDATE-PRIMARY ( ^visibility ^tile n n n n n n -- )
   {: v:^ t:^ index:n id:n source:n alpha:n original:n final:n :}
   t index PRIMARY-ID {: old:n :} t index BACKDROP@ {: background:n :}
   t index COUNTER@ {: baseline:n :}
   id 0= if
      source background alpha t COMPOSE {: backdrop:n :}
      source baseline alpha t COMPOSE {: absent:n :}
      final absent = final backdrop = or if v t index true PRIMARY-DROP
      else v t index backdrop BACKDROP! v t index absent COUNTER! then exit then
   final background = if v t index true PRIMARY-DROP exit then
   id old = if final baseline = if v t index true PRIMARY-DROP then exit then
   source baseline alpha t COMPOSE {: absent-old:n :}
   absent-old final <> if
      final original <> if
         v t index false PRIMARY-DROP
         v t index old absent-old false EXTRA-ADD v t index id original true EXTRA-ADD
      else v t index absent-old COUNTER! then
   else
      v t index true PRIMARY-DROP
      final original <> if v t index id true PRIMARY-ADD v t index original COUNTER!
      else source alpha t REPLACES? if
         \ A complete replacement represents identical ink.
         v t index id true PRIMARY-ADD v t index background COUNTER!
      then then
   then ;
: UPDATE-EXTRAS ( ^visibility ^tile n n n n n -- )
   {: v:^ t:^ index:n id:n source:n alpha:n final:n :}
   0 t index HEAD@ begin dup 0<> while {: prior:n ix:n :}
      t ix EXTRA-GET {: next:n glyph:n baseline:n :}
      glyph id <> if source baseline alpha t COMPOSE else baseline then {: updated:n :}
      updated final = if v t index prior ix true EXTRA-DROP prior swap
      else updated t ix BASELINE! ix next then
   repeat 2drop ;
: UPDATE-MULTI ( ^visibility ^tile n n n n n n -- )
   {: v:^ t:^ index:n id:n source:n alpha:n original:n final:n :}
   t index BACKDROP@ {: background:n :}
   id 0= if source background alpha t COMPOSE else background then {: backdrop:n :}
   final backdrop = if v t index CLEAR-PIXEL exit then
   v t index backdrop BACKDROP!
   t index id EXTRA-HAS? {: had:bool :}
   v t index id source alpha final UPDATE-EXTRAS
   id 0<> had 0= and final original <> and if v t index id original true EXTRA-ADD then
   t index HEAD@ dup 0= if drop
      id 0<> had 0= and source alpha t REPLACES? and final original = and if
         v t index id true PRIMARY-ADD v t index backdrop COUNTER! then
   else {: ix:n :} t ix EXTRA-GET {: next:n remaining:n baseline:n :}
      next 0= if
         v t index 0 ix false EXTRA-DROP drop v t index remaining false PRIMARY-ADD
         v t index baseline COUNTER!
      then
   then v t EXTRA-CLEAN ;
: UPDATE-PIXEL ( ^visibility ^nullable<tile> n n n n n n -- )
   {: v:^ slot:^ index:n id:n source:n alpha:n original:n final:n :}
   slot @ MATCH nullable
      none OF id 0<> final original <> and if
         v false ADD-TILE dup NULLABLE:SOME slot ! {: t:^ :}
         v t index original BACKDROP! v t index original COUNTER! v t index id true PRIMARY-ADD then
      ENDOF
      some OF {: t:^ :}
         t index PRIMARY-ID 0<> if v t index id source alpha original final UPDATE-PRIMARY
         else t index HEAD@ 0<> if v t index id source alpha original final UPDATE-MULTI
         else id 0<> final original <> and if v t index original BACKDROP! v t index original COUNTER! v t index id true PRIMARY-ADD then then then
      ENDOF
   ;MATCH ;
: SAMPLE ( str n n n n n n ^visibility ^nullable<tile> -- )
   {: pixels:str x:n y:n w:n h:n stride:n id:n v:^ slot:^ :}
   v VISIBILITY-RASTER @ RASTER:PIXELS {: original:str ww:n hh:n row:n :} v VISIBILITY-GROUP @ {: group:bool :}
   h 0 ?do w 0 ?do
      pixels STR:DATA j stride * i 4 * + + {: sample:^ :} sample 3 + c@ {: alpha:n :}
      alpha 0<> if
         x i + {: px:n :} y j + {: py:n :}
         original STR:DATA py row * px 4 * + + {: pixel:^ :}
         group if
            sample LE:U32@ {: source:n :} pixel LE:U32@ {: before:n :}
            source before alpha RASTER:OVER-RGBA {: final:n :}
            v slot px py PIXEL id source alpha before final UPDATE-PIXEL final >U32 pixel LE:U32!
         else
            sample RGB@ {: source:n :} pixel RGB@ {: before:n :}
            source before alpha RASTER:OVER-RGB {: final:n :}
            v slot px py PIXEL id source alpha before final UPDATE-PIXEL final pixel RGB!
         then
      then
   loop loop
   v VISIBILITY-RASTER @ x y w h RASTER:DIRTY
   slot @ MATCH nullable none OF ENDOF some OF {: t:^ :}
      t TILE-USED @ 0= if t v DROP-TILE NULLABLE:NONE slot ! then
   ENDOF ;MATCH ;
: TILE-SLOT ( ^visibility n n -- ^nullable<tile> )
   {: v:^ tx:n ty:n :} v VISIBILITY-TILES @ ty v VISIBILITY-COLS @ * tx + VEC:AT ;
: TILE ( str n n n n n n ^visibility -- )
   {: pixels:str x:n y:n w:n h:n stride:n id:n v:^ :}
   v x SIDE / y SIDE / TILE-SLOT {: slot:^ :}
   pixels x y w h stride id v slot SAMPLE ;
\ A painted rectangle, handed on tile by tile.
: TILES ( str n n n n n n ^visibility -- )
   {: pixels:str x:n y:n w:n h:n stride:n id:n v:^ :}
   y begin dup y h + < while {: top:n :}
      top SIDE / 1+ SIDE * y h + min {: bottom:n :}
      x begin dup x w + < while {: left:n :}
         left SIDE / 1+ SIDE * x w + min {: right:n :}
         top y - stride * left x - 4 * + {: from:n :}
         pixels from pixels STR:LEN from - STR:SLICE left top right left - bottom top - stride id v TILE
         right
      repeat drop
      bottom
   repeat drop ;
\ The rows of tiles painted at once: a path is gone through once for them all,
\ and the pixels held are those of one band.
8 constant BAND
: NEEDS? ( n n n n ^visibility -- bool )
   {: left:n top:n right:n bottom:n v:^ :}
   bottom top ?do right left ?do
      v VISIBILITY-TILES @ j v VISIBILITY-COLS @ * i + VEC:AT @ NULLABLE:NONE <> if true unloop unloop exit then
   loop loop false ;
public
\ Apply an already-clipped source to the actual raster and all witnesses,
\ within one ownership tile. The source is never retained.
: SOURCE ( str n n n n n n ^visibility -- )
   {: pixels:str x:n y:n w:n h:n stride:n id:n v:^ :}
   v VISIBILITY-WIDTH @ v VISIBILITY-HEIGHT @ {: ww:n hh:n :}
   x 0< y 0< or w 0 <= or h 0 <= or x SIDE mod w + SIDE > or y SIDE mod h + SIDE > or if PDF:E-SYNTAX throw then
   x ww > y hh > or w ww x - > or h hh y - > or stride w 4 * < or stride pixels STR:LEN h / > or if PDF:E-SYNTAX throw then
   v x SIDE / y SIDE / TILE-SLOT {: slot:^ :}
   pixels x y w h stride id v slot SAMPLE ;
\ Paint through exact clipped tile samples only when creating new glyph
\ attribution or touching existing glyph ink. The same premultiplied integer
\ OVER updates the actual raster and every no-glyph counterfactual, avoiding
\ Cairo's direct-vs-intermediate rounding differences. A true result means
\ the paint was applied; the caller consumes its path without redrawing.
: PAINT ( n n n n n ^visibility [ -- ] -- bool )
   {: x:n y:n w:n h:n id:n v:^ paint :}
   w 0 <= h 0 <= or if false exit then
   x 0 max SIDE / {: left:n :} y 0 max SIDE / {: top:n :}
   x w + SIDE 1- + SIDE / v VISIBILITY-COLS @ min {: right:n :}
   y h + SIDE 1- + SIDE / v VISIBILITY-ROWS @ min {: bottom:n :}
   id 0= if left top right bottom v NEEDS? 0= if false exit then then
   bottom top ?do
      v VISIBILITY-RASTER @ left SIDE * i SIDE * right left - SIDE * bottom i - BAND min SIDE * paint
      [: id v TILES ;] RASTER:PAINT-SAMPLE
   BAND +loop true ;
private
: GROUP-AT ( ^visibility ^nullable<tile> n n -- ^tile )
   {: g:^ slot:^ x:n y:n :}
   slot @ MATCH nullable
      some OF ENDOF
      none OF
         g true ADD-TILE {: t:^ :} t NULLABLE:SOME slot !
         y SIDE / g VISIBILITY-COLS @ * x SIDE / + g VISIBILITY-TOUCHED @ VEC:PUSH ! t
      ENDOF
   ;MATCH ;
: GROUP-PIXEL ( n n n n n ^visibility ^nullable<tile> -- )
   {: source:n shape:n id:n x:n y:n g:^ slot:^ :}
   shape 0= if exit then
   source 0= slot @ NULLABLE:NONE = and if exit then
   g slot x y GROUP-AT {: t:^ :}
   x y PIXEL {: index:n :} t SOURCE-BYTES index 4 * + {: pixel:^ :}
   pixel LE:U32@ {: original:n :}
   source original shape RASTER:OVER-RGBA {: final:n :}
   g VISIBILITY-TRACKED @ if g slot index source 24 rshift 0= if 0 else id then source shape original final UPDATE-PIXEL then
   final >U32 pixel LE:U32! ;
public
\ Borrow an elementary knockout source and its independently sampled shape.
\ Empty shape means the premultiplied source alpha already is its shape.
: GROUP-SOURCE ( str str n n n n n ^visibility -- )
   {: pixels:str shapes:str x:n y:n w:n h:n id:n g:^ :}
   g VISIBILITY-GROUP @ 0= if PDF:E-SYNTAX throw then
   x 0< y 0< or x SIDE mod 0<> or y SIDE mod 0<> or w 0 <= or h 0 <= or
   w SIDE > or h SIDE > or if PDF:E-SYNTAX throw then
   x g VISIBILITY-WIDTH @ > y g VISIBILITY-HEIGHT @ > or
   w g VISIBILITY-WIDTH @ x - > or h g VISIBILITY-HEIGHT @ y - > or if PDF:E-SYNTAX throw then
   pixels STR:LEN SIDE SIDE * 4 * < if PDF:E-SYNTAX throw then
   shapes STR:LEN dup 0<> swap SIDE SIDE * < and if PDF:E-SYNTAX throw then
   g x SIDE / y SIDE / TILE-SLOT {: slot:^ :}
   h 0 ?do w 0 ?do
      j SIDE * i + {: at:n :} pixels STR:DATA at 4 * + LE:U32@ {: source:n :}
      shapes STR:LEN 0= if source 24 rshift else shapes STR:DATA at + c@ then {: shape:n :}
      source shape id x i + y j + g slot GROUP-PIXEL
   loop loop ;
private
: HAS-INK? ( ^tile n -- bool )
   {: t:^ index:n :} t index PRIMARY-ID 0<> t index HEAD@ 0<> or ;
: WITNESS+ ( ^visibility ^tile n n n -- )
   {: v:^ t:^ index:n id:n baseline:n :}
   t index PRIMARY-ID dup 0<> if {: old:n :}
      t index COUNTER@ {: prior:n :} v t index false PRIMARY-DROP
      v t index old prior false EXTRA-ADD
   else drop then
   t index HEAD@ 0= if v t index id true PRIMARY-ADD v t index baseline COUNTER!
   else v t index id baseline true EXTRA-ADD then ;
: ON-BACKDROP ( n n ^tile -- n )
   {: source:n backdrop:n t:^ :} source 24 rshift {: alpha:n :}
   t TILE-RGBA @ if source backdrop alpha RASTER:OVER-RGBA
   else source $FFFFFF and backdrop alpha RASTER:OVER-RGB then ;
\ A group's premultiplied colour, scaled to the part of it that is drawn.
: PART ( n n -- n ) {: color:n cover:n :} 0 color 255 cover - RASTER:OVER-RGBA ;
: MERGE-WITNESS ( ^visibility ^tile n n n n n -- )
   {: v:^ t:^ index:n id:n absent:n before:n final:n :}
   absent before t ON-BACKDROP {: baseline:n :}
   baseline final <> if v t index id baseline WITNESS+ then ;
\ The glyphs seen before a source, under it; backdrop is the pixel without any.
: MERGE-PRIOR ( ^visibility ^tile n n n n -- )
   {: v:^ t:^ index:n source:n backdrop:n final:n :}
   t index PRIMARY-ID 0<> if
      source t index COUNTER@ t ON-BACKDROP {: after:n :} v t index backdrop BACKDROP!
      after final = if v t index true PRIMARY-DROP else v t index after COUNTER! then
   else
      v t index backdrop BACKDROP!
      v t index 0 t TILE-RGBA @ if source else source $FFFFFF and then source 24 rshift final UPDATE-EXTRAS
   then ;
: NORMALIZE ( ^visibility ^tile n -- )
   {: v:^ t:^ index:n :}
   t index HEAD@ dup 0<> if {: ix:n :}
      t ix EXTRA-GET {: next:n id:n baseline:n :}
      next 0= if v t index 0 ix false EXTRA-DROP drop v t index id false PRIMARY-ADD v t index baseline COUNTER! then
   else drop then v t EXTRA-CLEAN ;
\ The glyph on top at a pixel, 0 without any.
: INK-ID ( ^tile n -- n )
   {: t:^ index:n :} t index PRIMARY-ID dup 0<> if exit then drop
   t index HEAD@ dup 0<> if t swap EXTRA-GET drop nip then ;
\ A group's pixel, `source` as drawn, and each glyph's absence from it. Where the
\ group's ink hides the same ink, none is missed alone: its glyph stands for both.
: MERGE-INK ( ^visibility ^tile ^tile n n n n n -- )
   {: v:^ dst:^ src:^ index:n source:n cover:n before:n final:n :}
   src index HAS-INK? if src index BACKDROP@ cover PART else source then
   dst index HAS-INK? if dst index BACKDROP@ else before then dst ON-BACKDROP {: backdrop:n :}
   final backdrop = if v dst index CLEAR-PIXEL exit then
   v dst index source backdrop final MERGE-PRIOR
   src index PRIMARY-ID dup 0<> if
      {: id:n :} v dst index id src index COUNTER@ cover PART before final MERGE-WITNESS
   else drop
      src index HEAD@ begin dup 0<> while src swap EXTRA-GET {: next:n id:n baseline:n :}
         v dst index id baseline cover PART before final MERGE-WITNESS next
      repeat drop
   then
   v dst index NORMALIZE
   dst index HAS-INK? src index INK-ID 0= or if exit then
   v dst index src index INK-ID true PRIMARY-ADD v dst index backdrop COUNTER! ;
\ A group's tile, its pixels as drawn, onto the destination's surface and glyphs.
\ covers tells how much of each was drawn, all of it when empty.
: MERGE-TILE ( ^visibility ^tile str str n n n n -- )
   {: v:^ src:^ pixels:str covers:str x:n y:n w:n h:n :} v VISIBILITY-GROUP @ {: group:bool :}
   v x SIDE / y SIDE / TILE-SLOT {: slot:^ :}
   v VISIBILITY-RASTER @ RASTER:PIXELS {: raw:str ww:n hh:n stride:n :}
   h 0 ?do w 0 ?do
      j SIDE * i + {: index:n :} pixels STR:DATA index 4 * + LE:U32@ {: source:n :}
      source 24 rshift {: alpha:n :}
      alpha 0<> if
         covers STR:LEN 0= if 255 else covers STR:DATA index + c@ then {: cover:n :}
         raw STR:DATA y j + stride * x i + 4 * + + {: pixel:^ :}
         group if pixel LE:U32@ else pixel RGB@ then {: before:n :}
         group if source before alpha RASTER:OVER-RGBA else source $FFFFFF and before alpha RASTER:OVER-RGB then {: final:n :}
         slot @ NULLABLE:NONE = src index HAS-INK? and if
            v false ADD-TILE NULLABLE:SOME slot !
         then
         slot @ MATCH nullable
            none OF ENDOF
            some OF {: t:^ :}
               t index HAS-INK? src index HAS-INK? or if v t src index source cover before final MERGE-INK then
            ENDOF
         ;MATCH group if final >U32 pixel LE:U32! else final pixel RGB! then
      then
   loop loop
   v VISIBILITY-RASTER @ x y w h RASTER:DIRTY
   slot @ MATCH nullable none OF ENDOF some OF {: t:^ :}
      t TILE-USED @ 0= if t v DROP-TILE NULLABLE:NONE slot ! then ENDOF
   ;MATCH ;
: GROUP-COMMIT-TILE ( ^visibility ^tile n n n n nullable<visibility> -- )
   {: g:^ tile:^ x:n y:n w:n h:n destination:nullable<visibility> :}
   tile SOURCE-BYTES SIDE SIDE * 4 * >str {: pixels:str :}
   destination MATCH nullable
      none OF g VISIBILITY-RASTER @ pixels x y w h SIDE 4 * RASTER:OPAQUE-OVER ENDOF
      some OF {: v:^ :} v tile pixels s" " x y w h MERGE-TILE ENDOF
   ;MATCH ;
public
\ Draw one tile of a group painted on a surface of its own onto destination's. Its
\ rows of 32 pixels are as drawn, each scaled by its byte of covers; a glyph is
\ seen where the destination would show otherwise without it.
: MERGE ( str str n n n n ^visibility ^visibility -- )
   {: pixels:str covers:str x:n y:n w:n h:n g:^ destination:^ :}
   g x SIDE / y SIDE / TILE-SLOT @ MATCH nullable
      none OF pixels x y w h SIDE 4 * 0 destination SOURCE ENDOF
      some OF {: t:^ :} destination t pixels covers x y w h MERGE-TILE ENDOF
   ;MATCH ;
\ Merge each touched tile exactly once, then return all text-object scratch.
: GROUP-END ( ^visibility nullable<visibility> -- )
   {: g:^ destination:nullable<visibility> :}
   g VISIBILITY-GROUP @ 0= if PDF:E-SYNTAX throw then
   destination MATCH nullable none OF ENDOF some OF {: v:^ :}
      g VISIBILITY-TRACKED @ 0= v VISIBILITY-RASTER @ g VISIBILITY-RASTER @ <> or if PDF:E-SYNTAX throw then
   ENDOF ;MATCH
   g VISIBILITY-WIDTH @ g VISIBILITY-HEIGHT @ {: ww:n hh:n :}
   g VISIBILITY-TOUCHED @ {: touched:^ :}
   touched VEC:COUNT 0 ?do
      touched i VEC:AT @ {: index:n :} g VISIBILITY-TILES @ index VEC:AT {: slot:^ :}
      slot @ MATCH nullable
         none OF PDF:E-SYNTAX throw ENDOF
         some OF {: t:^ :}
            index g VISIBILITY-COLS @ mod SIDE * {: x:n :}
            index g VISIBILITY-COLS @ / SIDE * {: y:n :}
            g t x y ww x - SIDE min hh y - SIDE min destination GROUP-COMMIT-TILE
            t g DROP-TILE NULLABLE:NONE slot !
         ENDOF
      ;MATCH
   loop touched 0 VEC:RESIZE-N ;
;package
