\ Low-level Cairo image surface and vector paint operations. The caller owns
\ geometry, transforms, clipping decisions and page semantics; no document
\ or display list is retained. Pixel bytes are borrowed premultiplied BGRA.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/arena.f
require src/lib/string.f
require src/lib/webp.f
require src/lib/task.f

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
public
STRUCTURE surface OPAQUE DERIVE addr
   FIELD image nullable<u8>
   FIELD context nullable<u8>
   FIELD width n
   FIELD height n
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
: RESTORE ( ^surface -- ) CTX C-RESTORE ;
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
private
: BLIT-IN ( ^u8 ^u8 n n -- )
   {: c:^ image:^ w:n h:n :}
   c C-SAVE
   [: c 1 C-ANTIALIAS c image 0.0 0.0 C-SOURCE-IMAGE c C-SOURCE 3 C-FILTER
      c C-PATH c 0.0 0.0 w s>f h s>f C-RECT c C-FILL ;]
   [: c C-RESTORE ;] finally ;
public
\ Borrow a premultiplied BGRA tile for one nearest-neighbour paint in the
\ current matrix. No source surface or pixel pointer survives the call.
: BLIT ( ^surface str n n n -- )
   {: s:^ bytes:str w:n h:n stride:n :}
   w 0 <= h 0 <= or w $7FFFFFFF > or h $7FFFFFFF > or if E-IMAGE throw then
   stride w 4 * < stride $7FFFFFFF > or stride bytes STR:LEN h / > or if E-IMAGE throw then
   bytes STR:DATA 0 w h stride C-IMAGE-DATA NATIVE {: image:^ :}
   [: image C-IMAGE-STATUS 0<> if E-IMAGE throw then s CTX image w h BLIT-IN s CHECK ;]
   [: image C-IMAGE-DROP ;] finally ;
\ Borrowed top-down rows, width, height and stride. After pixels have
\ been borrowed, further paint can alter them; a consumer must use them now.
: PIXELS ( ^surface -- str n n n )
   {: s:^ :} s CHECK s IMAGE {: image:^ :} image C-FLUSH
   image C-STRIDE {: stride:n :} stride 0 <= if E-IMAGE throw then
   image C-DATA stride s SURFACE-HEIGHT @ * >str
   s SURFACE-WIDTH @ s SURFACE-HEIGHT @ stride ;
\ The caller has made an opaque page (white background, ordinary OVER
\ painting). premultiplied BGRA is then identical to straight-alpha BGRA.
: OPAQUE-WEBP ( ^surface [ str -- ] -- ) {: s:^ sink :} s PIXELS sink WEBP:ENCODE-BGRA ;
;package
