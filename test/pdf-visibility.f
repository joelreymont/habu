require src/lib/pdf-visibility.f
require src/lib/raster.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/string.f

package PDF-VISIBILITY-TEST
private
HB-TARGET-WINDOWS? 0= [if]
: FILL ( ^RASTER:surface ^PDF-VISIBILITY:visibility n -- )
   {: s:^ v:^ id:n :}
   s false RASTER:BOUNDS id v [: s false false RASTER:FILL ;] PDF-VISIBILITY:PAINT if s RASTER:PATH exit then
   s false false RASTER:FILL ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :}
   80 60 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   v PDF-VISIBILITY:GLYPH {: first:n :} first 1 = TTRUE
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 29.0 16.0 12.0 8.0 RASTER:RECT s v first FILL
   v first PDF-VISIBILITY:VISIBLE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   s 30.0 15.0 11.0 10.0 RASTER:RECT s v 0 FILL
   v first PDF-VISIBILITY:VISIBLE? TTRUE
   s 28.0 15.0 13.0 10.0 RASTER:RECT s v 0 FILL
   v first PDF-VISIBILITY:VISIBLE? 0= TTRUE
   v PDF-VISIBILITY:GLYPH {: second:n :}
   s 30.0 16.0 10.0 8.0 RASTER:RECT s v second FILL
   v second PDF-VISIBILITY:VISIBLE? 0= TTRUE
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   v PDF-VISIBILITY:GLYPH {: third:n :}
   s 12.0 12.0 8.0 8.0 RASTER:RECT s v third FILL
   v third PDF-VISIBILITY:VISIBLE? TTRUE
   s 0.0 0.0 0.0 0.0 RASTER:COLOUR
   s 0.0 0.0 50.0 50.0 RASTER:RECT s v 0 FILL
   v third PDF-VISIBILITY:VISIBLE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   1000 0 do s 0.0 0.0 50.0 50.0 RASTER:RECT s v 0 FILL loop
   v third PDF-VISIBILITY:VISIBLE? 0= TTRUE ;
: MEMORY ( ^ARENA:arena n bool -- n )
   {: a:^ side:n dense:bool :}
   side side a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   dense if
      side 16 / 0 ?do side 16 / 0 ?do
         s i 16 * s>f j 16 * s>f 8.0 8.0 RASTER:RECT s v v PDF-VISIBILITY:GLYPH FILL
      loop loop
   else s 8.0 8.0 8.0 8.0 RASTER:RECT s v v PDF-VISIBILITY:GLYPH FILL then
   a ARENA:PEAK {: peak:n :}
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   1000 0 ?do s 0.0 0.0 32.0 32.0 RASTER:RECT s v 0 FILL loop
   a ARENA:PEAK peak T= peak ;
: MEASURE ( n bool -- n )
   {: side:n dense:bool :} ARENA:NEW {: a:^ :}
   [: a side dense MEMORY ;] [: a ARENA:RELEASE ;] finally ;
: MEMORY-CASES ( -- )
   1600 false MEASURE {: sparse:n :} 1600 true MEASURE {: dense:n :}
   s" visibility sparse/dense arena peak bytes: " type sparse . dense . cr
   sparse 100000 < TTRUE dense sparse > TTRUE dense 6000000 < TTRUE ;
EXPORT PDF-VISIBILITY:RGB@
EXPORT PDF-VISIBILITY:RGB!
TYPED-VARIABLE CONFIG PROP:config
: EXPECT ( str n n n n n ^VEC:vector<u8> n -- )
   {: bytes:str x:n y:n w:n h:n stride:n out:^ row:n :}
   h 0 ?do w 0 ?do
      bytes STR:DATA j stride * i 4 * + + {: sample:^ :}
      out VEC:BYTES STR:DATA y j + row * x i + 4 * + + {: pixel:^ :}
      sample RGB@ pixel RGB@ sample 3 + c@ RASTER:OVER-RGB pixel RGB!
   loop loop ;
: CHANNEL ( -- r ) 0 255 PROP:BETWEEN s>f 255.0 f/ ;
: WITHIN-LSB? ( str str -- bool )
   {: a:str b:str :} a STR:LEN b STR:LEN <> if false exit then
   a STR:LEN 0 ?do a STR:DATA i + c@ b STR:DATA i + c@ - abs 1 > if false unloop exit then loop true ;
: SAMPLE-CASE? ( ^ARENA:arena -- bool )
   {: a:^ :} 32 32 a RASTER:OPEN {: s:^ :}
   s CHANNEL CHANNEL CHANNEL 1.0 RASTER:CLEAR
   s 1.25 2.75 27.5 26.0 RASTER:RECT s false false RASTER:CLIP
   s CHANNEL CHANNEL CHANNEL CHANNEL RASTER:COLOUR
   s 3.1 5.7 20.6 18.2 RASTER:RECT
   s RASTER:PIXELS {: original:str w:n h:n row:n :}
   a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: saved:^ :} original saved VEC:APPEND
   al VEC:NEW-BYTES {: expected:^ :} original expected VEC:APPEND
   s 0 0 w h [: s false false RASTER:FILL ;] [: expected row EXPECT ;] RASTER:PAINT-SAMPLE
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   s false RASTER:BOUNDS v PDF-VISIBILITY:GLYPH v [: s false false RASTER:FILL ;] PDF-VISIBILITY:PAINT 0= if false exit then
   s RASTER:PIXELS 2drop drop expected VEC:BYTES STR:= 0= if false exit then
   saved VEC:BYTES STR:DATA original STR:DATA saved VEC:COUNT BYTE-COPY s 0 0 w h RASTER:DIRTY
   s false false RASTER:FILL
   s RASTER:PIXELS 2drop drop expected VEC:BYTES WITHIN-LSB? ;
: SAMPLE? ( -- bool ) ARENA:NEW {: a:^ :} [: a SAMPLE-CASE? ;] [: a ARENA:RELEASE ;] finally ;
EXPORT PDF-VISIBILITY:TILE-SLOT
EXPORT PDF-VISIBILITY:WIDEN
: OVERLAP-CASES ( ^ARENA:arena -- )
   {: a:^ :} 48 48 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   v PDF-VISIBILITY:GLYPH {: first:n :} v PDF-VISIBILITY:GLYPH {: second:n :}
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v first FILL
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v second FILL
   v first PDF-VISIBILITY:VISIBLE? 0= TTRUE v second PDF-VISIBILITY:VISIBLE? TTRUE
   v PDF-VISIBILITY:GLYPH {: white:n :}
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v white FILL
   v second PDF-VISIBILITY:VISIBLE? 0= TTRUE v white PDF-VISIBILITY:VISIBLE? 0= TTRUE
   v PDF-VISIBILITY:GLYPH {: black:n :}
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v black FILL
   v PDF-VISIBILITY:GLYPH {: red:n :}
   s 1.0 0.0 0.0 0.5 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v red FILL
   v black PDF-VISIBILITY:VISIBLE? TTRUE v red PDF-VISIBILITY:VISIBLE? TTRUE
   v 0 0 TILE-SLOT @ MATCH nullable none OF false TTRUE ENDOF some OF v swap WIDEN ENDOF ;MATCH
   s 1.0 1.0 1.0 0.5 RASTER:COLOUR s 8.0 8.0 16.0 16.0 RASTER:RECT s v 0 FILL
   v black PDF-VISIBILITY:VISIBLE? TTRUE v red PDF-VISIBILITY:VISIBLE? TTRUE
   12 0 ?do s 8.0 8.0 16.0 16.0 RASTER:RECT s v 0 FILL loop
   v black PDF-VISIBILITY:VISIBLE? 0= TTRUE v red PDF-VISIBILITY:VISIBLE? 0= TTRUE ;
STRUCTURE paint-case DERIVE addr
   FIELD left n FIELD top n FIELD right n FIELD bottom n
   FIELD color n FIELD alpha n FIELD id n
;STRUCTURE
: REF-CHANNEL ( n n n -- n )
   {: src:n dst:n alpha:n :}
   src alpha * 127 + 255 / dst 255 alpha - * 127 + 255 / + ;
: REF-OVER ( n n n -- n )
   {: src:n dst:n alpha:n :}
   src 255 and dst 255 and alpha REF-CHANNEL
   src 8 rshift 255 and dst 8 rshift 255 and alpha REF-CHANNEL 8 lshift or
   src 16 rshift dst 16 rshift alpha REF-CHANNEL 16 lshift or ;
: INSIDE? ( ^paint-case n n -- bool )
   {: op:^ x:n y:n :}
   x op PAINT-CASE-LEFT @ >= x op PAINT-CASE-RIGHT @ < and
   y op PAINT-CASE-TOP @ >= and y op PAINT-CASE-BOTTOM @ < and ;
\ Independent per-pixel oracle: replay all operations except one glyph
\ (omit=0 means all text, omit=-1 means no omission).
: REPLAY ( ^VEC:vector<paint-case> n n n -- n )
   {: ops:^ x:n y:n omit:n :}
   $FFFFFF ops VEC:COUNT 0 ?do {: pixel:n :}
      ops i VEC:AT {: op:^ :}
      op x y INSIDE? omit 0= if op PAINT-CASE-ID @ 0= else op PAINT-CASE-ID @ omit <> then and if
         op PAINT-CASE-COLOR @ pixel op PAINT-CASE-ALPHA @ REF-OVER
      else pixel then
   loop ;
: OP ( ^VEC:vector<paint-case> n n n ^RASTER:surface ^PDF-VISIBILITY:visibility -- )
   {: ops:^ color:n alpha:n id:n s:^ v:^ :}
   0 6 PROP:BETWEEN {: l:n :} 0 6 PROP:BETWEEN {: t:n :}
   l 1+ 8 PROP:BETWEEN {: r:n :} t 1+ 8 PROP:BETWEEN {: b:n :}
   l t r b color alpha id PAINT-CASE-MAKE ops VEC:PUSH !
   s color 16 rshift s>f 255.0 f/ color 8 rshift 255 and s>f 255.0 f/
   color 255 and s>f 255.0 f/ alpha s>f 255.0 f/ RASTER:COLOUR
   s l s>f t s>f r l - s>f b t - s>f RASTER:RECT s v id FILL ;
: ORACLE-VISIBLE? ( ^VEC:vector<paint-case> n -- bool )
   {: ops:^ id:n :} 8 0 ?do 8 0 ?do
      ops i j -1 REPLAY {: final:n :}
      final ops i j 0 REPLAY <> final ops i j id REPLAY <> and if true unloop unloop exit then
   loop loop false ;
: OVERLAP-PROP-IN ( ^ARENA:arena -- bool )
   {: a:^ :} 8 8 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   a ARENA:ALLOCATOR 0 [type] paint-case VEC:NEW {: ops:^ :}
   ops $FF0000 64 255 PROP:BETWEEN v PDF-VISIBILITY:GLYPH s v OP
   ops $0000FF 64 255 PROP:BETWEEN v PDF-VISIBILITY:GLYPH s v OP
   ops $FFFFFF 0 255 PROP:BETWEEN 0 s v OP
   ops $00FF00 64 255 PROP:BETWEEN v PDF-VISIBILITY:GLYPH s v OP
   ops $000000 0 255 PROP:BETWEEN 0 s v OP
   s RASTER:PIXELS {: pixels:str w:n h:n stride:n :}
   8 0 ?do 8 0 ?do pixels STR:DATA j stride * i 4 * + + RGB@ ops i j -1 REPLAY <> if false unloop unloop exit then loop loop
   4 1 ?do v i PDF-VISIBILITY:VISIBLE? ops i ORACLE-VISIBLE? bool>n swap bool>n <> if false unloop exit then loop true ;
: OVERLAP? ( -- bool ) ARENA:NEW {: a:^ :} [: a OVERLAP-PROP-IN ;] [: a ARENA:RELEASE ;] finally ;
: DENSE-OVERLAP ( ^ARENA:arena -- n )
   {: a:^ :} 1600 1600 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   100 0 ?do 100 0 ?do
      s 0.0 0.0 0.0 1.0 RASTER:COLOUR s i 16 * s>f j 16 * s>f 8.0 8.0 RASTER:RECT
      s v v PDF-VISIBILITY:GLYPH FILL
      s 1.0 0.0 0.0 0.5 RASTER:COLOUR s i 16 * s>f j 16 * s>f 8.0 8.0 RASTER:RECT
      s v v PDF-VISIBILITY:GLYPH FILL
   loop loop
   v 1 PDF-VISIBILITY:VISIBLE? TTRUE v 2 PDF-VISIBILITY:VISIBLE? TTRUE
   a ARENA:PEAK {: peak:n :}
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   s 0.0 0.0 1600.0 1600.0 RASTER:RECT s v 0 FILL
   v 1 PDF-VISIBILITY:VISIBLE? 0= TTRUE v 2 PDF-VISIBILITY:VISIBLE? 0= TTRUE
   10 0 ?do s 0.0 0.0 1600.0 1600.0 RASTER:RECT s v 0 FILL loop
   a ARENA:PEAK peak T= peak ;
: OVERLAP-MEMORY ( -- )
   ARENA:NEW {: a:^ :} [: a DENSE-OVERLAP ;] [: a ARENA:RELEASE ;] finally
   s" dense overlapping glyph arena peak bytes: " type . cr ;
: GRAY@ ( ^RASTER:surface n n -- n )
   {: s:^ x:n y:n :} s RASTER:PIXELS {: bytes:str w:n h:n row:n :}
   bytes STR:DATA y row * x 4 * + + c@ ;
: ROUNDING-CASE ( ^ARENA:arena -- )
   {: a:^ :} 16 16 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   v PDF-VISIBILITY:GLYPH {: one:n :} v PDF-VISIBILITY:GLYPH {: two:n :}
   s 0.0 0.0 0.0 1.0 255.0 f/ RASTER:COLOUR
   s 2.0 2.0 8.0 8.0 RASTER:RECT s v one FILL
   s 0.0 0.0 0.0 3.0 255.0 f/ RASTER:COLOUR
   s 2.0 2.0 8.0 8.0 RASTER:RECT s v two FILL
   s 4 4 GRAY@ 251 T= v one PDF-VISIBILITY:VISIBLE? TTRUE v two PDF-VISIBILITY:VISIBLE? TTRUE
   s 10.0 32.0 f/ dup dup 32.0 255.0 f/ RASTER:COLOUR
   s 2.0 2.0 8.0 8.0 RASTER:RECT s v 0 FILL
   s 4 4 GRAY@ 230 T= v one PDF-VISIBILITY:VISIBLE? 0= TTRUE v two PDF-VISIBILITY:VISIBLE? TTRUE
   s 0.0 0.0 0.0 192.0 255.0 f/ RASTER:COLOUR
   s 2.0 2.0 8.0 8.0 RASTER:RECT s v 0 FILL
   s 4 4 GRAY@ 57 T= v two PDF-VISIBILITY:VISIBLE? 0= TTRUE ;
: GROUP-INK ( n n n ^PDF-VISIBILITY:visibility str str -- )
   {: source:n shape:n id:n group:^ bytes:str shapes:str :}
   source >U32 bytes STR:DATA LE:U32!
   shape >U8 shapes STR:DATA c!
   bytes shapes 0 0 1 1 id group PDF-VISIBILITY:GROUP-SOURCE ;
: GROUP-CASES ( ^ARENA:arena -- )
   {: a:^ :} 16 16 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} s a true PDF-VISIBILITY:GROUP-OPEN {: g:^ :}
   a ARENA:ALLOCATOR 4096 ALLOC:BYTES >str {: bytes:str :}
   a ARENA:ALLOCATOR 1024 ALLOC:BYTES >str {: shapes:str :}
   v PDF-VISIBILITY:GLYPH {: prior:n :}
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR s 0.0 0.0 1.0 1.0 RASTER:RECT s v prior FILL
   v PDF-VISIBILITY:GLYPH {: one:n :} v PDF-VISIBILITY:GLYPH {: two:n :}
   $FFFF0000 255 one g bytes shapes GROUP-INK
   $80000080 255 two g bytes shapes GROUP-INK
   g v NULLABLE:SOME PDF-VISIBILITY:GROUP-END
   s 0 0 GRAY@ 128 T= v prior PDF-VISIBILITY:VISIBLE? TTRUE
   v one PDF-VISIBILITY:VISIBLE? 0= TTRUE v two PDF-VISIBILITY:VISIBLE? TTRUE
   v PDF-VISIBILITY:GLYPH {: three:n :} v PDF-VISIBILITY:GLYPH {: four:n :}
   $FFFF0000 255 three g bytes shapes GROUP-INK
   0 255 four g bytes shapes GROUP-INK
   g v NULLABLE:SOME PDF-VISIBILITY:GROUP-END
   s 0 0 GRAY@ 128 T= v prior PDF-VISIBILITY:VISIBLE? TTRUE
   v two PDF-VISIBILITY:VISIBLE? TTRUE
   v three PDF-VISIBILITY:VISIBLE? 0= TTRUE v four PDF-VISIBILITY:VISIBLE? 0= TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR s 0.0 0.0 1.0 1.0 RASTER:RECT s v 0 FILL
   v prior PDF-VISIBILITY:VISIBLE? 0= TTRUE v two PDF-VISIBILITY:VISIBLE? 0= TTRUE ;
: BLEND ( n n n -- n )
   {: source:n dest:n shape:n :} dest 255 shape - * 127 + 255 / source + ;
: GROUP-SAMPLE ( n n -- n )
   {: color:n alpha:n :} color color color 16 lshift or swap 8 lshift or alpha 24 lshift or ;
: GROUP-PROPERTY ( ^ARENA:arena -- bool )
   {: a:^ :}
   8 8 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a false PDF-VISIBILITY:GROUP-OPEN {: g:^ :}
   a ARENA:ALLOCATOR 4096 ALLOC:BYTES >str {: bytes:str :}
   a ARENA:ALLOCATOR 1024 ALLOC:BYTES >str {: shapes:str :}
   0 255 PROP:BETWEEN {: f1:n :} 0 f1 PROP:BETWEEN {: a1:n :} 0 a1 PROP:BETWEEN {: c1:n :}
   0 255 PROP:BETWEEN {: f2:n :} 0 f2 PROP:BETWEEN {: a2:n :} 0 a2 PROP:BETWEEN {: c2:n :}
   c1 a1 GROUP-SAMPLE f1 0 g bytes shapes GROUP-INK
   c2 a2 GROUP-SAMPLE f2 0 g bytes shapes GROUP-INK
   g NULLABLE:NONE PDF-VISIBILITY:GROUP-END
   c2 c1 f2 BLEND 255 a2 a1 f2 BLEND BLEND s 0 0 GRAY@ = ;
: GROUP? ( -- bool ) ARENA:NEW {: a:^ :} [: a GROUP-PROPERTY ;] [: a ARENA:RELEASE ;] finally ;
: BLEND4 ( n n -- n )
   {: source:n dest:n :} source 24 rshift {: alpha:n :}
   0 4 0 ?do source i 8 * rshift 255 and dest i 8 * rshift 255 and alpha BLEND i 8 * lshift or loop ;
: SCALED ( n n -- n )
   {: color:n cover:n :} 0 4 0 ?do 0 color i 8 * rshift 255 and 255 cover - BLEND i 8 * lshift or loop ;
\ One pixel's painting: a colour over what is there for glyph id, no glyph for 0;
\ or the start of a group; or its end, drawn to the part `value` of 255.
ENUM layer-step ink start end ;ENUM
STRUCTURE layer-op DERIVE addr
   FIELD step layer-step FIELD value n FIELD id n
;STRUCTURE
\ The page's colour and each open group's after the first n steps, without glyph
\ omit; 0 omits every glyph and -1 none.
: LAYER-REPLAY ( ^VEC:vector<layer-op> n n ^VEC:vector<n> -- )
   {: ops:^ count:n omit:n stack:^ :} stack 0 VEC:RESIZE-N $FFFFFFFF stack VEC:PUSH !
   count 0 ?do ops i VEC:AT {: op:^ :} op LAYER-OP-VALUE @ {: value:n :}
      stack VEC:COUNT 1- {: top:n :} op LAYER-OP-ID @ {: id:n :}
      op LAYER-OP-STEP @ MATCH layer-step
         ink OF omit 0= if id 0= else id omit <> then if value stack top VEC:AT @ BLEND4 stack top VEC:AT ! then ENDOF
         start OF 0 stack VEC:PUSH ! ENDOF
         end OF stack top VEC:AT @ value SCALED {: drawn:n :} stack top VEC:RESIZE-N
            drawn stack top 1- VEC:AT @ BLEND4 stack top 1- VEC:AT ! ENDOF
      ;MATCH
   loop ;
: LAYER-AT ( ^VEC:vector<layer-op> n n n ^VEC:vector<n> -- n )
   {: ops:^ count:n omit:n level:n stack:^ :} ops count omit stack LAYER-REPLAY stack level VEC:AT @ ;
\ Whether the ink of step `at` is seen at the end: never, where it lies, did all
\ the text or the glyph alone leave the same colour. A glyph whose own ink, or its
\ group's, hides the same ink may stand for both: 1, where 2 is seen and 0 not.
: LAYER-SEEN ( ^VEC:vector<layer-op> n ^VEC:vector<n> -- n )
   {: ops:^ at:n stack:^ :} ops at VEC:AT LAYER-OP-ID @ {: id:n :}
   ops at -1 stack LAYER-REPLAY 2 stack VEC:COUNT 1-
   ops VEC:COUNT at ?do {: seen:n level:n :}
      ops i 1+ -1 stack LAYER-REPLAY
      stack VEC:COUNT 1- level < {: merged:bool :} merged if level 1- else level then {: now:n :}
      ops i 1+ -1 now stack LAYER-AT {: all:n :}
      ops i 1+ 0 now stack LAYER-AT all = if 0 now unloop drop exit then
      ops i 1+ id now stack LAYER-AT all = if
         i at = merged or seen 1 = or if 1 else 0 now unloop drop exit then
      else seen then now
   loop drop ;
: PICK ( n n n -- n ) {: a:n b:n c:n :} 0 3 PROP:BETWEEN case 0 of a endof 1 of b endof 2 of c endof drop 0 255 PROP:BETWEEN 0 endcase ;
: INK ( ^VEC:vector<layer-op> n -- )
   {: ops:^ id:n :} 64 128 255 PICK {: alpha:n :}
   0 0 alpha PICK alpha min {: c:n :} 0 alpha alpha PICK alpha min {: d:n :}
   construct layer-step ink c c 8 lshift or d 16 lshift or alpha 24 lshift or id LAYER-OP-MAKE ops VEC:PUSH ! ;
: LAYER-OPS ( ^VEC:vector<layer-op> ^PDF-VISIBILITY:visibility -- )
   {: ops:^ v:^ :} 0 3 12 PROP:BETWEEN 0 ?do {: depth:n :}
      0 5 PROP:BETWEEN {: kind:n :}
      kind 0= if construct layer-step start 0 0 LAYER-OP-MAKE ops VEC:PUSH ! depth 1+
      else kind 1 = depth 0<> and if construct layer-step end 2 128 255 PICK 0 LAYER-OP-MAKE ops VEC:PUSH ! depth 1-
      else ops kind 3 > if 0 else v PDF-VISIBILITY:GLYPH then INK depth then then
   loop 0 ?do construct layer-step end 2 128 255 PICK 0 LAYER-OP-MAKE ops VEC:PUSH ! loop ;
: LAYER-PAINT ( ^VEC:vector<layer-op> ^RASTER:surface ^PDF-VISIBILITY:visibility ^ARENA:arena -- )
   {: ops:^ s:^ v:^ a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 4096 ALLOC:BYTES >str {: bytes:str :} al 1024 ALLOC:BYTES >str {: covers:str :}
   al 0 [type] ^RASTER:surface VEC:NEW {: faces:^ :} s faces VEC:PUSH !
   al 0 [type] ^PDF-VISIBILITY:visibility VEC:NEW {: views:^ :} v views VEC:PUSH !
   ops VEC:COUNT 0 ?do ops i VEC:AT {: op:^ :} op LAYER-OP-VALUE @ {: value:n :} faces VEC:COUNT 1- {: top:n :}
      op LAYER-OP-STEP @ MATCH layer-step
         ink OF value >U32 bytes STR:DATA LE:U32! bytes 0 0 1 1 4 op LAYER-OP-ID @ views top VEC:AT @ PDF-VISIBILITY:SOURCE ENDOF
         start OF 8 8 a RASTER:OPEN dup faces VEC:PUSH ! a true PDF-VISIBILITY:GROUP-OPEN views VEC:PUSH ! ENDOF
         end OF faces top VEC:AT @ RASTER:PIXELS 2drop drop STR:DATA LE:U32@ value SCALED >U32 bytes STR:DATA LE:U32!
            value >U8 covers STR:DATA c!
            bytes covers 0 0 1 1 views top VEC:AT @ views top 1- VEC:AT @ PDF-VISIBILITY:MERGE
            faces top VEC:RESIZE-N views top VEC:RESIZE-N ENDOF
      ;MATCH
   loop ;
: LAYERED-IN ( ^ARENA:arena -- bool )
   {: a:^ :} 8 8 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] layer-op VEC:NEW {: ops:^ :} al 0 [type] n VEC:NEW {: stack:^ :}
   ops v LAYER-OPS ops s v a LAYER-PAINT
   s RASTER:PIXELS 2drop drop STR:DATA LE:U32@ ops dup VEC:COUNT -1 0 stack LAYER-AT <> if false exit then
   ops VEC:COUNT 0 ?do ops i VEC:AT LAYER-OP-ID @ {: id:n :} id 0<> if
      ops i stack LAYER-SEEN {: seen:n :} v id PDF-VISIBILITY:VISIBLE? {: shown:bool :}
      seen 2 = shown 0= and seen 0= shown and or if false unloop exit then then
   loop true ;
: LAYERED? ( -- bool ) ARENA:NEW {: a:^ :} [: a LAYERED-IN ;] [: a ARENA:RELEASE ;] finally ;
\ A group's black glyph on the page's: neither is missed, the group's is seen.
: SAME-INK ( ^ARENA:arena -- )
   {: a:^ :} 8 8 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} a ARENA:ALLOCATOR 0 [type] layer-op VEC:NEW {: ops:^ :}
   construct layer-step ink $FF000000 v PDF-VISIBILITY:GLYPH LAYER-OP-MAKE ops VEC:PUSH !
   construct layer-step start 0 0 LAYER-OP-MAKE ops VEC:PUSH !
   construct layer-step ink $FF000000 v PDF-VISIBILITY:GLYPH LAYER-OP-MAKE ops VEC:PUSH !
   construct layer-step end 255 0 LAYER-OP-MAKE ops VEC:PUSH !
   ops s v a LAYER-PAINT v 1 PDF-VISIBILITY:VISIBLE? TFALSE v 2 PDF-VISIBILITY:VISIBLE? TTRUE ;
: IDENTICAL-KNOCKOUT ( ^ARENA:arena -- )
   {: a:^ :}
   16 16 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} s a true PDF-VISIBILITY:GROUP-OPEN {: g:^ :}
   a ARENA:ALLOCATOR 4096 ALLOC:BYTES >str {: bytes:str :}
   a ARENA:ALLOCATOR 1024 ALLOC:BYTES >str {: shapes:str :}
   v PDF-VISIBILITY:GLYPH {: one:n :} v PDF-VISIBILITY:GLYPH {: two:n :}
   $80000000 255 one g bytes shapes GROUP-INK
   $80000000 255 two g bytes shapes GROUP-INK
   g v NULLABLE:SOME PDF-VISIBILITY:GROUP-END
   s 0 0 GRAY@ 127 T= v one PDF-VISIBILITY:VISIBLE? 0= TTRUE v two PDF-VISIBILITY:VISIBLE? TTRUE
   v PDF-VISIBILITY:GLYPH {: three:n :}
   $80000000 255 three g bytes shapes GROUP-INK
   g v NULLABLE:SOME PDF-VISIBILITY:GROUP-END
   s 0 0 GRAY@ 63 T= v two PDF-VISIBILITY:VISIBLE? TTRUE v three PDF-VISIBILITY:VISIBLE? TTRUE ;
: GROUP-MEMORY ( ^ARENA:arena n -- n )
   {: a:^ side:n :} side side a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a false PDF-VISIBILITY:GROUP-OPEN {: g:^ :}
   a ARENA:ALLOCATOR 4096 ALLOC:BYTES >str {: bytes:str :}
   a ARENA:ALLOCATOR 1024 ALLOC:BYTES >str {: shapes:str :}
   $80000000 >U32 bytes STR:DATA LE:U32! 255 >U8 shapes STR:DATA c!
   bytes shapes 0 0 1 1 0 g PDF-VISIBILITY:GROUP-SOURCE
   g NULLABLE:NONE PDF-VISIBILITY:GROUP-END
   a ARENA:PEAK {: peak:n :}
   1000 0 ?do bytes shapes 0 0 1 1 0 g PDF-VISIBILITY:GROUP-SOURCE g NULLABLE:NONE PDF-VISIBILITY:GROUP-END loop
   a ARENA:PEAK peak T= peak ;
: GROUP-MEASURE ( n -- n )
   {: side:n :} ARENA:NEW {: a:^ :}
   [: a side GROUP-MEMORY ;] [: a ARENA:RELEASE ;] finally ;
: GROUP-MEMORY-CASES ( -- )
   1600 GROUP-MEASURE {: small:n :} 3200 GROUP-MEASURE {: large:n :}
   s" sparse text-object arena peak bytes at 1600/3200 raster: " type small . large . cr
   large small - 80000 <= TTRUE ;
: RUN ( -- )
   100 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED ! CONFIG [: SAMPLE? ;] PROP:CHECK TTRUE
   CONFIG [: OVERLAP? ;] PROP:CHECK TTRUE
   CONFIG [: GROUP? ;] PROP:CHECK TTRUE
   2000 CONFIG PROP-CONFIG:COUNT ! s" glyphs seen through groups" T-LABEL CONFIG [: LAYERED? ;] PROP:CHECK TTRUE T-LABEL-CLEAR
   ARENA:NEW {: a:^ :} [: a CASES a OVERLAP-CASES a ROUNDING-CASE a GROUP-CASES a SAME-INK a IDENTICAL-KNOCKOUT ;] [: a ARENA:RELEASE ;] finally MEMORY-CASES OVERLAP-MEMORY GROUP-MEMORY-CASES T-REPORT ;
RUN
[then]
;package
