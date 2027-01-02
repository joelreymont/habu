\ Low-level Cairo image surface and vector paint operations. The caller owns
\ geometry, transforms, clipping decisions and page semantics; no document
\ or display list is retained. Pixel bytes are borrowed premultiplied BGRA.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/arena.f
require src/lib/string.f
require src/lib/webp.f
require src/lib/task.f
require src/lib/fmath.f
require src/lib/vector.f

package RASTER
public
-10380 s" Cairo could not allocate or paint an image surface" ERROR:CODE E-IMAGE
private
VERSIONED-LIBRARY cairo 2
FUNCTION: C-IMAGE cairo_image_surface_create ( i32 i32 i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-IMAGE-DATA cairo_image_surface_create_for_data ( ^u8 i32 i32 i32 i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-IMAGE-DROP cairo_surface_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: C-IMAGE-STATUS cairo_surface_status ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-CREATE cairo_create ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-DROP cairo_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: C-STATUS cairo_status ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-FLUSH cairo_surface_flush ( ^u8 -- ) ;FUNCTION
FUNCTION: C-DIRTY cairo_surface_mark_dirty_rectangle ( ^u8 i32 i32 i32 i32 -- ) ;FUNCTION
FUNCTION: C-DATA cairo_image_surface_get_data ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: C-STRIDE cairo_image_surface_get_stride ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-SAVE cairo_save ( ^u8 -- ) ;FUNCTION
FUNCTION: C-RESTORE cairo_restore ( ^u8 -- ) ;FUNCTION
FUNCTION: C-IDENTITY cairo_identity_matrix ( ^u8 -- ) ;FUNCTION
FUNCTION: C-SET-MATRIX cairo_set_matrix ( ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: C-RESET-CLIP cairo_reset_clip ( ^u8 -- ) ;FUNCTION
FUNCTION: C-OPERATOR cairo_set_operator ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-COLOUR cairo_set_source_rgba ( ^u8 r r r r -- ) ;FUNCTION
FUNCTION: C-SOURCE-IMAGE cairo_set_source_surface ( ^u8 ^u8 r r -- ) ;FUNCTION
FUNCTION: C-SOURCE cairo_get_source ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: C-FILTER cairo_pattern_set_filter ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-ANTIALIAS cairo_set_antialias ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-PAINT cairo_paint ( ^u8 -- ) ;FUNCTION
FUNCTION: C-PAINT-ALPHA cairo_paint_with_alpha ( ^u8 r -- ) ;FUNCTION
FUNCTION: C-PATH cairo_new_path ( ^u8 -- ) ;FUNCTION
FUNCTION: C-MOVE cairo_move_to ( ^u8 r r -- ) ;FUNCTION
FUNCTION: C-LINE cairo_line_to ( ^u8 r r -- ) ;FUNCTION
FUNCTION: C-CURVE cairo_curve_to ( ^u8 r r r r r r -- ) ;FUNCTION
FUNCTION: C-CLOSE cairo_close_path ( ^u8 -- ) ;FUNCTION
FUNCTION: C-RECT cairo_rectangle ( ^u8 r r r r -- ) ;FUNCTION
FUNCTION: C-FILL-RULE cairo_set_fill_rule ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-FILL cairo_fill ( ^u8 -- ) ;FUNCTION
FUNCTION: C-FILL-KEEP cairo_fill_preserve ( ^u8 -- ) ;FUNCTION
FUNCTION: C-STROKE cairo_stroke ( ^u8 -- ) ;FUNCTION
FUNCTION: C-STROKE-KEEP cairo_stroke_preserve ( ^u8 -- ) ;FUNCTION
FUNCTION: C-CLIP cairo_clip ( ^u8 -- ) ;FUNCTION
FUNCTION: C-CLIP-KEEP cairo_clip_preserve ( ^u8 -- ) ;FUNCTION
FUNCTION: C-WIDTH cairo_set_line_width ( ^u8 r -- ) ;FUNCTION
FUNCTION: C-CAP cairo_set_line_cap ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-JOIN cairo_set_line_join ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-MITER cairo_set_miter_limit ( ^u8 r -- ) ;FUNCTION
FUNCTION: C-DASH cairo_set_dash ( ^u8 ^u8 i32 r -- ) ;FUNCTION
FUNCTION: C-COPY-PATH cairo_copy_path ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-APPEND-PATH cairo_append_path ( ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: C-PATH-DROP cairo_path_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: C-GET-MATRIX cairo_get_matrix ( ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: C-PUSH-GROUP cairo_push_group_with_content ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: C-POP-GROUP cairo_pop_group ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: C-PATTERN-DROP cairo_pattern_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: C-GROUP-TARGET cairo_get_group_target ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: C-IMAGE-WIDTH cairo_image_surface_get_width ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-IMAGE-HEIGHT cairo_image_surface_get_height ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-DEVICE-OFFSET cairo_surface_get_device_offset ( ^u8 ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: C-PATH-EXTENTS cairo_path_extents ( ^u8 ^u8 ^u8 ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: C-STROKE-EXTENTS cairo_stroke_extents ( ^u8 ^u8 ^u8 ^u8 ^u8 -- ) ;FUNCTION
public
STRUCTURE surface OPAQUE DERIVE addr
   FIELD image nullable<u8>
   FIELD context nullable<u8>
   FIELD width n
   FIELD height n
   FIELD dash-state n
;STRUCTURE
private
STRUCTURE affine DERIVE addr
   FIELD a r
   FIELD b r
   FIELD c r
   FIELD d r
   FIELD e r
   FIELD f r
;STRUCTURE
TASK:+USER MATRIX-CELL affine
TASK:+USER OFFSET-X r
TASK:+USER OFFSET-Y r
TASK:+USER MIN-X r
TASK:+USER MIN-Y r
TASK:+USER MAX-X r
TASK:+USER MAX-Y r
CAST: >SURFACE ( ^u8 -- ^surface )
: NATIVE ( nullable<u8> -- ^u8 )
   MATCH nullable none OF E-IMAGE throw ENDOF some OF ENDOF ;MATCH ;
: IMAGE ( ^surface -- ^u8 ) SURFACE-IMAGE @ NATIVE ;
: CTX ( ^surface -- ^u8 ) SURFACE-CONTEXT @ NATIVE ;
: DISPOSE ( ^u8 -- )
   >SURFACE {: s:^ :}
   s SURFACE-CONTEXT @ MATCH nullable none OF ENDOF some OF C-DROP ENDOF ;MATCH
   s SURFACE-IMAGE @ MATCH nullable none OF ENDOF some OF C-IMAGE-DROP ENDOF ;MATCH ;
public
: CHECK ( ^surface -- )
   {: s:^ :}
   s IMAGE C-IMAGE-STATUS 0<> s CTX C-STATUS 0<> or if E-IMAGE throw then ;
\ ARGB32, with a native premultiplied BGRA image on little-endian hosts.
\ Both the image and its drawing context die with the owner arena.
: OPEN ( n n ^ARENA:arena -- ^surface )
   {: w:n h:n a:^ :}
   w 0 <= h 0 <= or w $7FFFFFFF > or h $7FFFFFFF > or if E-IMAGE throw then
   a [type] surface width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >SURFACE {: s:^ :}
   NULLABLE:NONE s SURFACE-IMAGE ! NULLABLE:NONE s SURFACE-CONTEXT !
   w s SURFACE-WIDTH ! h s SURFACE-HEIGHT !
   0 w h C-IMAGE dup s SURFACE-IMAGE ! NATIVE {: image:^ :}
   image C-IMAGE-STATUS 0<> if E-IMAGE throw then
   image C-CREATE s SURFACE-CONTEXT ! s CHECK s ;
: SAVE ( ^surface -- ) CTX C-SAVE ;
private
: UNKNOWN-DASH ( ^surface -- ) dup SURFACE-DASH-STATE @ 0<> if -1 swap SURFACE-DASH-STATE ! else drop then ;
public
: RESTORE ( ^surface -- ) dup CTX C-RESTORE UNKNOWN-DASH ;
: MATRIX ( ^surface r r r r r r -- )
   {: s:^ a:r b:r c:r d:r e:r f:r :}
   a b c d e f AFFINE-MAKE MATRIX-CELL !
   s CTX MATRIX-CELL BYTE-VIEW C-SET-MATRIX ;
: COLOUR ( ^surface r r r r -- )
   {: s:^ r:r g:r b:r a:r :} s CTX r g b a C-COLOUR ;
: CLEAR ( ^surface r r r r -- )
   {: s:^ r:r g:r b:r a:r :} s CTX {: c:^ :}
   c C-SAVE c C-IDENTITY c C-RESET-CLIP c 1 C-OPERATOR
   c r g b a C-COLOUR c C-PAINT c C-RESTORE ;
: PATH ( ^surface -- ) CTX C-PATH ;
: MOVE ( ^surface r r -- ) {: s:^ x:r y:r :} s CTX x y C-MOVE ;
: LINE ( ^surface r r -- ) {: s:^ x:r y:r :} s CTX x y C-LINE ;
: CURVE ( ^surface r r r r r r -- )
   {: s:^ x0:r y0:r x1:r y1:r x2:r y2:r :} s CTX x0 y0 x1 y1 x2 y2 C-CURVE ;
: CLOSE ( ^surface -- ) CTX C-CLOSE ;
: RECT ( ^surface r r r r -- )
   {: s:^ x:r y:r w:r h:r :} s CTX x y w h C-RECT ;
: FILL ( ^surface bool bool -- )
   {: s:^ even:bool keep:bool :} s CTX {: c:^ :}
   c even if 1 else 0 then C-FILL-RULE
   c keep if C-FILL-KEEP else C-FILL then ;
: CLIP ( ^surface bool bool -- )
   {: s:^ even:bool keep:bool :} s CTX {: c:^ :}
   c even if 1 else 0 then C-FILL-RULE
   c keep if C-CLIP-KEEP else C-CLIP then ;
: PEN ( ^surface r n n r -- )
   {: s:^ width:r cap:n join:n miter:r :} s CTX {: c:^ :}
   c width C-WIDTH c cap C-CAP c join C-JOIN c miter C-MITER ;
: STROKE ( ^surface bool -- ) {: s:^ keep:bool :} s CTX keep if C-STROKE-KEEP else C-STROKE then ;
\ Cairo copies the native doubles. A solid style only clears a non-solid
\ or restored (unknown) native state; the usual stroke needs no extra call.
: DASH ( ^surface ^VEC:vector<r> r -- )
   {: s:^ values:^ phase:r :}
   values NULL-PTR = if
      s SURFACE-DASH-STATE @ dup 1 = swap -1 = or if s CTX NULL-PTR 0 0.0 C-DASH s CHECK 2 s SURFACE-DASH-STATE ! then
      exit
   then
   values VEC:COUNT dup 0= over $7FFFFFFF > or if drop E-IMAGE throw then {: count:n :}
   s CTX values 0 VEC:AT BYTE-VIEW count phase C-DASH s CHECK 1 s SURFACE-DASH-STATE ! ;
private
: BLIT-IN ( ^u8 ^u8 n n r -- )
   {: c:^ image:^ w:n h:n alpha:r :}
   c C-SAVE
   [: c 1 C-ANTIALIAS c image 0.0 0.0 C-SOURCE-IMAGE c C-SOURCE 3 C-FILTER
      c C-PATH c 0.0 0.0 w s>f h s>f C-RECT
      alpha 1.0 f= if c C-FILL else c C-CLIP c alpha C-PAINT-ALPHA then ;]
   [: c C-RESTORE ;] finally ;
public
\ Borrow a premultiplied BGRA tile for one nearest-neighbour paint in the
\ current matrix. No source surface or pixel pointer survives the call.
: BLIT-ALPHA ( ^surface str n n n r -- )
   {: s:^ bytes:str w:n h:n stride:n alpha:r :}
   alpha FMATH:FINITE? 0= alpha 0.0 f< or alpha 1.0 f> or if E-IMAGE throw then
   w 0 <= h 0 <= or w $7FFFFFFF > or h $7FFFFFFF > or if E-IMAGE throw then
   stride w 4 * < stride $7FFFFFFF > or stride bytes STR:LEN h / > or if E-IMAGE throw then
   bytes STR:DATA 0 w h stride C-IMAGE-DATA NATIVE {: image:^ :}
   [: image C-IMAGE-STATUS 0<> if E-IMAGE throw then s CTX image w h alpha BLIT-IN s CHECK ;]
   [: image C-IMAGE-DROP ;] finally ;
\ Borrow the same premultiplied tile at full opacity.
: BLIT ( ^surface str n n n -- ) 1.0 BLIT-ALPHA ;
\ Caller has finished modifying borrowed pixel bytes in this rectangle.
: DIRTY ( ^surface n n n n -- )
   {: s:^ x:n y:n w:n h:n :} s IMAGE x y w h C-DIRTY ;
\ Borrowed top-down rows, width, height and stride. After pixels have
\ been borrowed, further paint can alter them; a consumer must use them now.
: PIXELS ( ^surface -- str n n n )
   {: s:^ :} s CHECK s IMAGE {: image:^ :} image C-FLUSH
   image C-STRIDE {: stride:n :} stride 0 <= if E-IMAGE throw then
   image C-DATA stride s SURFACE-HEIGHT @ * >str
   s SURFACE-WIDTH @ s SURFACE-HEIGHT @ stride ;
\ Pixman integer premultiplied OVER, shared with PDF ownership tracking.
: OVER-BYTE ( n n n -- n )
   {: src:n dst:n alpha:n :} dst 255 alpha - * 128 + dup 8 rshift + 8 rshift src + ;
\ Four-channel source over under an independent geometric shape.
: OVER-RGBA ( n n n -- n )
   {: src:n dst:n shape:n :}
   src 255 and dst 255 and shape OVER-BYTE
   src 8 rshift 255 and dst 8 rshift 255 and shape OVER-BYTE 8 lshift or
   src 16 rshift 255 and dst 16 rshift 255 and shape OVER-BYTE 16 lshift or
   src 24 rshift dst 24 rshift shape OVER-BYTE 24 lshift or ;
: OVER-RGB ( n n n -- n )
   {: src:n dst:n alpha:n :}
   src 255 and dst 255 and alpha OVER-BYTE
   src 8 rshift 255 and dst 8 rshift 255 and alpha OVER-BYTE 8 lshift or
   src 16 rshift dst 16 rshift alpha OVER-BYTE 16 lshift or ;
\ Composite an already-clipped premultiplied tile onto the surface, which stays
\ opaque where it was.
: OPAQUE-OVER ( ^surface str n n n n n -- )
   {: s:^ samples:str x:n y:n w:n h:n stride:n :}
   s PIXELS {: raw:str ww:n hh:n row:n :}
   x 0< y 0< or w 0 <= or h 0 <= or x ww > or y hh > or w ww x - > or h hh y - > or if E-IMAGE throw then
   stride w 4 * < stride samples STR:LEN h / > or if E-IMAGE throw then
   h 0 ?do w 0 ?do
      samples STR:DATA j stride * i 4 * + + {: src:^ :}
      src 3 + c@ {: alpha:n :}
      alpha 0<> if raw STR:DATA y j + row * x i + 4 * + + {: dst:^ :}
         4 0 ?do src i + c@ dst i + c@ alpha OVER-BYTE >U8 dst i + c! loop
      then
   loop loop s x y w h DIRTY ;
\ The caller has made an opaque page (white background, ordinary OVER
\ painting). premultiplied BGRA is then identical to straight-alpha BGRA.
: OPAQUE-WEBP ( ^surface [ str -- ] -- ) {: s:^ sink :} s PIXELS sink WEBP:ENCODE-BGRA ;
private
: GROUP-ROWS ( ^u8 [ str n n n n n -- ] -- )
   {: c:^ sink :} c C-GROUP-TARGET {: image:^ :}
   image C-IMAGE-STATUS 0<> if E-IMAGE throw then
   image C-FLUSH image C-STRIDE {: stride:n :}
   image C-IMAGE-WIDTH {: ww:n :} image C-IMAGE-HEIGHT {: hh:n :}
   ww 0 > hh 0 > and if
      image OFFSET-X BYTE-VIEW OFFSET-Y BYTE-VIEW C-DEVICE-OFFSET
      image C-DATA stride hh * >str
      OFFSET-X @ f>s negate OFFSET-Y @ f>s negate ww hh stride sink execute
   then ;
public
\ Paint on an alpha-only group clipped to an integer device rectangle,
\ retaining the original clip and path. Only the group's borrowed A8 rows
\ reach the consumer; the original raster and graphics state are unchanged.
: GROUP ( ^surface n n n n n [ -- ] [ str n n n n n -- ] -- )
   {: s:^ x:n y:n w:n h:n content:n paint sink :}
   w 0 <= h 0 <= or if exit then
   s CTX {: c:^ :} c C-COPY-PATH NATIVE {: path:^ :}
   c MATRIX-CELL BYTE-VIEW C-GET-MATRIX
   MATRIX-CELL @ {: matrix:affine :}
   c C-SAVE
   [: c C-IDENTITY c C-PATH c x s>f y s>f w s>f h s>f C-RECT c C-CLIP
      matrix MATRIX-CELL ! c MATRIX-CELL BYTE-VIEW C-SET-MATRIX
      c path C-APPEND-PATH c content C-PUSH-GROUP
      [: paint execute c sink GROUP-ROWS ;]
      [: c C-POP-GROUP C-PATTERN-DROP ;] finally ;]
   [: c C-RESTORE s UNKNOWN-DASH c C-PATH c path C-APPEND-PATH path C-PATH-DROP ;] finally
   s CHECK ;
private
public
: COVERAGE ( ^surface n n n n [ -- ] [ str n n n n n -- ] -- )
   {: s:^ x:n y:n w:n h:n paint sink :} s x y w h $2000 paint sink GROUP ;
: PAINT-SAMPLE ( ^surface n n n n [ -- ] [ str n n n n n -- ] -- )
   {: s:^ x:n y:n w:n h:n paint sink :} s x y w h $3000 paint sink GROUP ;
private
: DEVICE ( r r affine -- r r )
   {: x:r y:r m:affine :} m AFFINE-UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   a x f* c y f* f+ e f+ b x f* d y f* f+ f f+ ;
public
\ Conservative device bounds of actual Cairo fill or stroke, clipped to the
\ raster's extent. Transform all four user-space extent corners.
: BOUNDS ( ^surface bool -- n n n n )
   {: s:^ stroke:bool :} s CTX {: c:^ :}
   c MIN-X BYTE-VIEW MIN-Y BYTE-VIEW MAX-X BYTE-VIEW MAX-Y BYTE-VIEW
   stroke if C-STROKE-EXTENTS else C-PATH-EXTENTS then
   MIN-X @ MAX-X @ f>= MIN-Y @ MAX-Y @ f>= or if 0 0 0 0 exit then
   c MATRIX-CELL BYTE-VIEW C-GET-MATRIX MATRIX-CELL @ {: m:affine :}
   MIN-X @ MIN-Y @ m DEVICE {: x0:r y0:r :}
   MAX-X @ MIN-Y @ m DEVICE {: x1:r y1:r :}
   MIN-X @ MAX-Y @ m DEVICE {: x2:r y2:r :}
   MAX-X @ MAX-Y @ m DEVICE {: x3:r y3:r :}
   x0 x1 FMATH:FMIN x2 FMATH:FMIN x3 FMATH:FMIN FMATH:FFLOOR 0 max s SURFACE-WIDTH @ min {: x:n :}
   y0 y1 FMATH:FMIN y2 FMATH:FMIN y3 FMATH:FMIN FMATH:FFLOOR 0 max s SURFACE-HEIGHT @ min {: y:n :}
   x0 x1 FMATH:FMAX x2 FMATH:FMAX x3 FMATH:FMAX FMATH:FCEIL 0 max s SURFACE-WIDTH @ min {: right:n :}
   y0 y1 FMATH:FMAX y2 FMATH:FMAX y3 FMATH:FMAX FMATH:FCEIL 0 max s SURFACE-HEIGHT @ min {: bottom:n :}
   x y right x - bottom y - ;
;package
