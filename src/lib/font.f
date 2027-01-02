\ font.f - one selected font face and one LTR line of SVG glyphs through
\ HarfBuzz 14.2+ (libharfbuzz and libharfbuzz-vector), in `package FONT`. FONT
\ never searches for a font or replaces a missing glyph. The font file and
\ HarfBuzz version are inputs to the SVG bytes: pin both for byte-identical
\ replay. Tests: test/font-native.f. STORAGE CLASS.
\ TASK-LOCAL scratch slots; PROCESS-WIDE registries, which a build leaves out.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/arena.f
require src/lib/utf8-scalar.f
require src/lib/float32.f
require src/lib/ieee754.f
require src/lib/le.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/f64-text.f
require src/lib/adt/result.f
require src/lib/adt/nullable.f

package FONT
public
NEWTYPE font
NEWTYPE image

$7B00 constant E-FIRST
$7BFF constant E-LAST
$7B00 s" a font file HarfBuzz cannot open, or a size or face index out of range" ERROR:CODE E-OPEN
$7B01 s" a font or image handle that is closed or was never made" ERROR:CODE E-HANDLE
$7B02 s" text FONT does not shape: bad UTF-8, a control, an unknown script, not left to right, or a bad size" ERROR:CODE E-TEXT
$7B03 s" a glyph the font lacks or draws only from color data" ERROR:CODE E-GLYPH
$7B04 s" a line HarfBuzz could not draw, or a box outside exact binary32 integers" ERROR:CODE E-RENDER
$7B05 s" a line whose ink is larger than FONT's coordinates hold: shorten the text or lower the size" ERROR:CODE E-EXTENT

private
CAST: >FONT ( n -- font )
CAST: FONT>N ( font -- n )
CAST: >IMAGE ( n -- image )
CAST: IMAGE>N ( image -- n )

$73766720 constant SVG-FORMAT
20 constant GLYPH-INFO-BYTES
20 constant GLYPH-POS-BYTES
16 constant EXTENTS-BYTES
8 constant NODE-CELLS
$7FFFFFFF constant MAX-TEXT
$FFFFFFFF constant MAX-FONT
\ The final viewBox goes through HarfBuzz's binary32 extents.
$1000000 constant MAX-EXACT-F32
$5A797979 constant SCRIPT-COMMON
$5A696E68 constant SCRIPT-INHERITED
$5A7A7A7A constant SCRIPT-UNKNOWN

VERSIONED-LIBRARY harfbuzz 0
FUNCTION: BLOB-CREATE hb_blob_create_or_fail
   ( str n nullable<u8> nullable<u8> -- nullable<u8> ) ;FUNCTION
FUNCTION: BLOB-DESTROY hb_blob_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: BLOB-LEN hb_blob_get_length ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: BLOB-DATA hb_blob_get_data ( ^u8 nullable<u8> -- ^u8 ) ;FUNCTION
FUNCTION: FACE-CREATE hb_face_create_or_fail ( ^u8 n -- nullable<u8> ) ;FUNCTION
FUNCTION: FT-FACE-CREATE hb_ft_face_create_from_blob_or_fail ( ^u8 u32 -- nullable<u8> ) ;FUNCTION
FUNCTION: FT-FUNCS hb_ft_font_set_funcs ( ^u8 -- ) ;FUNCTION
FUNCTION: FT-LOCK hb_ft_font_lock_face ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: FT-UNLOCK hb_ft_font_unlock_face ( ^u8 -- ) ;FUNCTION
FUNCTION: FT-LOAD-FLAGS hb_ft_font_set_load_flags ( ^u8 i32 -- ) ;FUNCTION
FUNCTION: FACE-REF hb_face_reference ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: FACE-DESTROY hb_face_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: FACE-UPEM hb_face_get_upem ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: FACE-GLYPHS hb_face_get_glyph_count ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: FONT-CREATE hb_font_create ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: FONT-FACE hb_font_get_face ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: FONT-DESTROY hb_font_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: FONT-REFERENCE hb_font_reference ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: NOMINAL-GLYPH hb_font_get_nominal_glyph ( ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NAMED-GLYPH hb_font_get_glyph_from_name ( ^u8 ^u8 i32 ^u8 -- i32 ) ;FUNCTION
FUNCTION: NATIVE-NAME hb_font_get_glyph_name ( ^u8 n ^u8 u32 -- i32 ) ;FUNCTION
FUNCTION: GLYPH-EXTENTS hb_font_get_glyph_extents ( ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NATIVE-ADVANCE hb_font_get_glyph_h_advance ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: DRAW-FUNCS hb_draw_funcs_create ( -- nullable<u8> ) ;FUNCTION
FUNCTION: DRAW-FUNCS-DROP hb_draw_funcs_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: DRAW-FUNCS-FREEZE hb_draw_funcs_make_immutable ( ^u8 -- ) ;FUNCTION
FUNCTION: DRAW-FUNCS-IMMUTABLE? hb_draw_funcs_is_immutable ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: DRAW-MOVE hb_draw_funcs_set_move_to_func ( ^u8 n nullable<u8> nullable<u8> -- ) ;FUNCTION
FUNCTION: DRAW-LINE hb_draw_funcs_set_line_to_func ( ^u8 n nullable<u8> nullable<u8> -- ) ;FUNCTION
FUNCTION: DRAW-QUAD hb_draw_funcs_set_quadratic_to_func ( ^u8 n nullable<u8> nullable<u8> -- ) ;FUNCTION
FUNCTION: DRAW-CUBIC hb_draw_funcs_set_cubic_to_func ( ^u8 n nullable<u8> nullable<u8> -- ) ;FUNCTION
FUNCTION: DRAW-CLOSE hb_draw_funcs_set_close_path_func ( ^u8 n nullable<u8> nullable<u8> -- ) ;FUNCTION
FUNCTION: DRAW-OUTLINE hb_font_draw_glyph ( ^u8 n ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: FONT-SCALE hb_font_set_scale ( ^u8 n n -- ) ;FUNCTION
FUNCTION: BUF-CREATE hb_buffer_create ( -- nullable<u8> ) ;FUNCTION
FUNCTION: BUF-DESTROY hb_buffer_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: BUF-CLEAR hb_buffer_clear_contents ( ^u8 -- ) ;FUNCTION
FUNCTION: BUF-APPEND hb_buffer_append ( ^u8 ^u8 n n -- ) ;FUNCTION
FUNCTION: BUF-ADD hb_buffer_add_utf8
   ( ^u8 str n n -- ) ;FUNCTION
FUNCTION: BUF-GUESS hb_buffer_guess_segment_properties ( ^u8 -- ) ;FUNCTION
FUNCTION: BUF-DIRECTION hb_buffer_get_direction ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: BUF-LEN hb_buffer_get_length ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: BUF-INFO hb_buffer_get_glyph_infos
   ( ^u8 nullable<u8> -- ^u8 ) ;FUNCTION
FUNCTION: BUF-POS hb_buffer_get_glyph_positions
   ( ^u8 nullable<u8> -- ^u8 ) ;FUNCTION
FUNCTION: SHAPE hb_shape ( ^u8 ^u8 nullable<u8> n -- ) ;FUNCTION
FUNCTION: UNICODE-DEFAULT hb_unicode_funcs_get_default ( -- ^u8 ) ;FUNCTION
FUNCTION: UNICODE-CATEGORY hb_unicode_general_category ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: UNICODE-SCRIPT hb_unicode_script ( ^u8 n -- n ) ;FUNCTION
FUNCTION: SCRIPT-DIRECTION hb_script_get_horizontal_direction ( n -- i32 ) ;FUNCTION
FUNCTION: COLOR-LAYERS hb_ot_color_glyph_get_layers
   ( ^u8 n n nullable<u8> nullable<u8> -- u32 ) ;FUNCTION
FUNCTION: COLOR-PAINT hb_ot_color_glyph_has_paint
   ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: COLOR-SVG hb_ot_color_glyph_reference_svg
   ( ^u8 n -- ^u8 ) ;FUNCTION
FUNCTION: COLOR-PNG hb_ot_color_glyph_reference_png
   ( ^u8 n -- ^u8 ) ;FUNCTION

VERSIONED-LIBRARY freetype 6
FUNCTION: FT-FORMAT FT_Get_Font_Format ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: FT-CHAR-INDEX FT_Get_Char_Index ( ^u8 n -- u32 ) ;FUNCTION
FUNCTION: FT-SET-CHARMAP FT_Set_Charmap ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: FT-CID-KEYED FT_Get_CID_Is_Internally_CID_Keyed ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: FT-CID FT_Get_CID_From_Glyph_Index ( ^u8 u32 ^u8 -- i32 ) ;FUNCTION
FUNCTION: FT-LOAD-GLYPH FT_Load_Glyph ( ^u8 u32 i32 -- i32 ) ;FUNCTION
VERSIONED-LIBRARY harfbuzz-vector 0
FUNCTION: DRAW-CREATE hb_vector_draw_create_or_fail
   ( n -- nullable<u8> ) ;FUNCTION
FUNCTION: DRAW-DESTROY hb_vector_draw_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: DRAW-TRANSFORM hb_vector_draw_set_transform
   ( ^u8 f32 f32 f32 f32 f32 f32 -- ) ;FUNCTION
FUNCTION: DRAW-GLYPH hb_vector_draw_glyph_or_fail
   ( ^u8 ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: DRAW-PRECISION hb_vector_draw_set_precision ( ^u8 n -- ) ;FUNCTION
FUNCTION: DRAW-EXTENTS hb_vector_draw_get_extents ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: DRAW-SET-EXTENTS hb_vector_draw_set_extents ( ^u8 ^u8 -- ) ;FUNCTION
FUNCTION: DRAW-RENDER hb_vector_draw_render ( ^u8 -- nullable<u8> ) ;FUNCTION

TYPED-VARIABLE FONTS nullable<n> SCRATCH-ONLY
TYPED-VARIABLE IMAGES nullable<n> SCRATCH-ONLY
\ Carried into a built program, so no later font or image gets a kept
\ handle's number.
variable SERIAL
SCRATCH-VARIABLE LOCK-CELL

TASK:+USER REF-CELL nullable<u8>
TASK:+USER FONT-CELL nullable<u8>
TASK:+USER BUF-CELL nullable<u8>
TASK:+USER LINE-CELL nullable<u8>
TASK:+USER DRAW-CELL nullable<u8>
TASK:+USER BLOB-CELL nullable<u8>
TASK:+USER OPEN-CELL nullable<u8>
TASK:+USER GEOMETRY-CELL nullable<u8>
STRUCTURE glyph-box DERIVE addr BUFFER raw 16 ;STRUCTURE
TASK:+USER GLYPH-BOX glyph-box
TASK:+USER H-MINX n
TASK:+USER H-MINY n
TASK:+USER H-MAXX n
TASK:+USER H-MAXY n
TASK:+USER H-X n
TASK:+USER H-PAIR n
TASK:+USER H-SEEN n

: LOCK ( -- )
   begin 0 1 LOCK-CELL atomic-cas 0= until ;
: UNLOCK ( -- ) 0 LOCK-CELL atomic! ;
\ The handle HarfBuzz made, or throw code when it answered none.
: MADE ( nullable<u8> n -- ^u8 )
   {: made code:n :}
   made MATCH nullable
      none OF code throw ENDOF
      some OF ENDOF
   ;MATCH ;
\ Destroys the handle a cell holds, if any, and empties the cell.
: RELEASE-CELL ( ^nullable<u8> [ ^u8 -- ] -- )
   {: cell:^ destroy :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF destroy execute ENDOF
   ;MATCH
   NULLABLE:NONE cell ! ;
CAST: >LINK ( ^n -- ^nullable<n> )
: LINK ( ^n -- ^nullable<n> ) >LINK ;
: IDENT ( ^n -- ^n ) 1 cells + ;
: OBJECT ( ^n -- ^^u8 ) 2 ptr-field ;
\ Font nodes use the otherwise image-only cells for their immutable
\ design-unit font and its units-per-em and glyph count.
: GEOMETRY ( ^n -- ^^u8 ) 3 ptr-field ;
: UPEM ( ^n -- ^n ) 4 cells + ;
: GLYPHS ( ^n -- ^n ) 5 cells + ;
: POSTSCRIPT ( ^n -- ^n ) 6 cells + ;
: BX ( ^n -- ^n ) 3 cells + ;
: BY ( ^n -- ^n ) 4 cells + ;
: BW ( ^n -- ^n ) 5 cells + ;
: BH ( ^n -- ^n ) 6 cells + ;

: NEW-NODE ( ^u8 -- ^n ) {: object:^ :}
   HEAP:ALLOCATOR NODE-CELLS cells ALLOC:BYTES drop CELL-VIEW {: node:^ :}
   NULLABLE:NONE node LINK ! object node OBJECT ! node ;
: DROP-NODE ( ^n -- ) HEAP:ALLOCATOR swap BYTE-VIEW ALLOC:FREE ;
: NEXT-ID ( -- n )
   SERIAL @ 1+ dup 0 <= if E-HANDLE throw then
   dup SERIAL ! ;
\ True at the list's end or at the node numbered wanted.
: STOP? ( n nullable<n> -- bool )
   {: wanted:n at :}
   at MATCH nullable
      none OF true ENDOF
      some OF IDENT @ wanted = ENDOF
   ;MATCH ;
: NEXT ( nullable<n> -- nullable<n> )
   MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF LINK @ ENDOF
   ;MATCH ;
: FIND ( n nullable<n> -- nullable<n> )
   {: wanted:n head :}
   head begin wanted over STOP? 0= while NEXT repeat ;
\ Unlinks node from the list whose head cell is head, if it is there.
: REMOVE ( ^n ^nullable<n> -- ) {: node:^ head:^ :}
   head begin dup @ node NULLABLE:SOME <> while
      @ MATCH nullable
         none OF exit ENDOF
         some OF LINK ENDOF
      ;MATCH
   repeat
   node LINK @ swap ! ;
: FOUND ( nullable<n> -- ^n )
   MATCH nullable
      none OF E-HANDLE throw ENDOF
      some OF ENDOF
   ;MATCH ;
: FONT-NODE ( font -- ^n ) FONT>N FONTS @ FIND FOUND ;
: IMAGE-NODE ( image -- ^n ) IMAGE>N IMAGES @ FIND FOUND ;

\ Public FT_FaceRec prefix (freetype.h); FT_Long is signed long on LP64.
STRUCTURE ft-face-head DERIVE addr
   FIELD num-faces n
   FIELD face-index n
   FIELD face-flags n
   FIELD style-flags n
   FIELD num-glyphs n
   FIELD family-name ^u8
   FIELD style-name ^u8
   FIELD num-fixed-sizes u32
   FIELD available-sizes ^u8
   FIELD num-charmaps u32
   FIELD charmaps ^^u8
   FIELD generic-data ^u8
   FIELD generic-finalizer ^u8
   FIELD x-min n
   FIELD y-min n
   FIELD x-max n
   FIELD y-max n
   FIELD units-per-em u16
   FIELD ascender u16
   FIELD descender u16
   FIELD height u16
   FIELD max-advance-width u16
   FIELD max-advance-height u16
   FIELD underline-position u16
   FIELD underline-thickness u16
   FIELD glyph ^u8
   FIELD size ^u8
   FIELD charmap ^u8
;STRUCTURE
CAST: >FT-FACE ( ^u8 -- ^ft-face-head )
\ The public FT_CharMapRec has a face pointer, encoding tag and two IDs.
STRUCTURE ft-charmap DERIVE addr
   FIELD face ^u8
   FIELD encoding u32
   FIELD platform-id u16
   FIELD encoding-id u16
;STRUCTURE
CAST: >FT-CHARMAP ( ^u8 -- ^ft-charmap )
: FT-FORMAT-IN ( ^u8 -- n )
   {: raw:^ :} raw FT-FORMAT E-OPEN MADE {: ptr:^ :}
   0 begin ptr over + c@ 0<> while 1+ repeat ptr swap >str {: name:str :}
   name s" Type 1" STR:= if 1 exit then
   name s" CFF" STR:= if
      \ Raw CID-keyed CFF faces take sparse CIDs as glyph indices (FT_FACE_FLAG_CID_KEYED).
      raw >FT-FACE FT-FACE-HEAD-FACE-FLAGS @ $1000 and 0<> if 3 exit then
      GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA {: out:^ :}
      raw out FT-CID-KEYED 0<> if E-OPEN throw then out c@ 0<> if 4 else 2 then
   else E-OPEN throw then ;
: FT-INFO-IN ( ^u8 -- n n )
   {: raw:^ :} raw >FT-FACE FT-FACE-HEAD-NUM-GLYPHS @ dup 0 <= if E-OPEN throw then raw FT-FORMAT-IN ;
: FT-INFO ( ^u8 -- n n )
   {: geometry:^ :} geometry FT-LOCK E-OPEN MADE {: face:^ :}
   [: face FT-INFO-IN ;] [: geometry FT-UNLOCK ;] finally ;
: KEEP-FONT ( ^u8 bool -- font )
   {: face:^ postscript:bool :}
   LOCK [: NEXT-ID ;] [: UNLOCK ;] finally {: ident:n :}
   face FACE-UPEM {: units:n :} units 0 <= if E-OPEN throw then
   face FONT-CREATE dup GEOMETRY-CELL ! E-OPEN MADE {: geometry:^ :}
   postscript if geometry FT-FUNCS geometry 10 FT-LOAD-FLAGS then \ FT_LOAD_NO_HINTING | FT_LOAD_NO_BITMAP
   geometry units units FONT-SCALE
   postscript if geometry FT-INFO else face FACE-GLYPHS 0 then {: count:n kind:n :}
   face NEW-NODE {: node:^ :}
   geometry node GEOMETRY ! units node UPEM ! count node GLYPHS ! kind node POSTSCRIPT !
   ident node IDENT !
   LOCK
   FONTS @ node LINK ! node NULLABLE:SOME FONTS !
   UNLOCK NULLABLE:NONE GEOMETRY-CELL ! ident >FONT ;
: KEEP-IMAGE ( ^u8 r r r r -- image )
   {: blob:^ x:r y:r w:r h:r :}
   LOCK [: NEXT-ID ;] [: UNLOCK ;] finally {: ident:n :}
   blob NEW-NODE {: node:^ :}
   x IEEE754:F64>BITS node BX !
   y IEEE754:F64>BITS node BY !
   w IEEE754:F64>BITS node BW !
   h IEEE754:F64>BITS node BH !
   ident node IDENT !
   LOCK
   IMAGES @ node LINK ! node NULLABLE:SOME IMAGES !
   UNLOCK ident >IMAGE ;

: OPEN-BLOB ( str n n bool -- ^u8 )
   {: data:str index:n mode:n postscript:bool :}
   data mode NULLABLE:NONE NULLABLE:NONE BLOB-CREATE
   E-OPEN MADE {: blob:^ :}
   blob index postscript if >U32 FT-FACE-CREATE else FACE-CREATE then
   blob BLOB-DESTROY
   E-OPEN MADE ;

: FONT-REF ( font -- ^u8 )
   LOCK [: FONT-NODE dup POSTSCRIPT @ 0<> if drop E-RENDER throw then OBJECT @ FACE-REF ;] [: UNLOCK ;] finally ;

: KEEP-OPEN ( ^u8 bool -- font )
   KEEP-FONT
   NULLABLE:NONE OPEN-CELL ! ;
: RELEASE-OPEN ( -- )
   GEOMETRY-CELL [: FONT-DESTROY ;] RELEASE-CELL OPEN-CELL [: FACE-DESTROY ;] RELEASE-CELL ;

: METRIC-REF ( font -- ^u8 n n )
   FONT-NODE {: node:^ :}
   node GEOMETRY @ FONT-REFERENCE node UPEM @ node GLYPHS @ ;
: GEOMETRY-REF ( font -- ^u8 n n )
   LOCK [: METRIC-REF ;] [: UNLOCK ;] finally ;
: NOMINAL ( ^u8 n -- n bool )
   {: f:^ scalar:n :} f scalar GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA NOMINAL-GLYPH 0<>
   if GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA LE:U32@ true else 0 false then ;
: EXTENT ( ^u8 n n -- n n n n n bool )
   {: f:^ glyph:n units:n :}
   GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA {: box:^ :}
   f glyph box GLYPH-EXTENTS 0= if 0 0 0 0 units false exit then
   box LE:S32@ {: x:n :} box 4 + LE:S32@ {: y:n :}
   box 8 + LE:S32@ x + {: x2:n :} box 12 + LE:S32@ y + {: y2:n :}
   x x2 min y y2 min x x2 max y y2 max units true ;
public
\ Direct Unicode cmap lookup, not shaping or a guessed PDF code mapping.
: GLYPH-ID ( font n -- n bool )
   {: handle:font scalar:n :}
   scalar 0< scalar $10FFFF > or if 0 false exit then
   handle GEOMETRY-REF 2drop {: geometry:^ :}
   [: geometry scalar NOMINAL ;] [: geometry FONT-DESTROY ;] finally ;
\ Advance in exact design units for an already resolved glyph identity.
private
: NAMED ( ^u8 str -- n bool )
   {: geometry:^ name:str :}
   geometry name STR:DATA name STR:LEN GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA NAMED-GLYPH 0<>
   if GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA LE:U32@ true else 0 false then ;
public
: GLYPH-NAMED ( font str -- n bool )
   {: handle:font name:str :}
   name STR:LEN 0= name STR:LEN $7FFFFFFF > or if 0 false exit then
   handle GEOMETRY-REF 2drop {: geometry:^ :}
   [: geometry name NAMED ;] [: geometry FONT-DESTROY ;] finally ;
: GLYPH-ADVANCE ( font n -- n n bool )
   {: handle:font glyph:n :}
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   [: glyph 0 < glyph count >= or if 0 units false
      else geometry glyph NATIVE-ADVANCE units true then ;]
   [: geometry FONT-DESTROY ;] finally ;
: UNITS ( font -- n )
   {: handle:font :} LOCK [: handle FONT-NODE UPEM @ ;] [: UNLOCK ;] finally ;
\ Exact native glyph extents, y increasing upwards, design-unit coordinates
\ and units per em. One immutable native font per open face; no shaping.
: GLYPH-BOUNDS ( font n -- n n n n n bool )
   {: handle:font glyph:n :}
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   glyph 0< glyph count >= or if
      geometry FONT-DESTROY 0 0 0 0 units false exit
   then
   [: geometry glyph units EXTENT ;] [: geometry FONT-DESTROY ;] finally ;
private
: EM-CHECK ( n -- n )
   dup 0 <= if E-TEXT throw then
   dup $1FFFFFF > if E-TEXT throw then ;

\ 0 for a scalar of no script of its own: a digit, a blank, punctuation or a
\ combining mark.
: OWN-SCRIPT ( n -- n )
   UNICODE-DEFAULT swap UNICODE-SCRIPT {: script:n :}
   script SCRIPT-COMMON = script SCRIPT-INHERITED = or
   if 0 else script then ;

: SCALAR-CHECK ( n n -- n )
   {: ink:n scalar:n :}
   UNICODE-DEFAULT scalar UNICODE-CATEGORY {: category:n :}
   category 0= category 1 = or if E-TEXT throw then
   scalar $2028 = scalar $2029 = or if E-TEXT throw then
   scalar OWN-SCRIPT {: script:n :}
   script SCRIPT-UNKNOWN = if E-TEXT throw then
   script 0<> if
      script SCRIPT-DIRECTION 4 <> if E-TEXT throw then
   then
   ink 0<> category 29 <> or if 1 else 0 then ;

\ The scalar at a cursor and the cursor after it.
: SCALAR-AT ( str n -- n n )
   UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF 2drop E-TEXT throw ENDOF
   ;MATCH ;

: CHECK-STEP ( n n str -- n n )
   {: ink:n cursor:n data:str :}
   data cursor SCALAR-AT {: scalar:n next:n :}
   ink scalar SCALAR-CHECK next ;

: TEXT-CHECK ( str -- n ) {: data:str :}
   data STR:LEN MAX-TEXT > if E-TEXT throw then
   0 0 begin dup data STR:LEN < while data CHECK-STEP repeat drop ;

\ Takes the run's script (0 before its first letter) and a cursor past the
\ scalar there; false, the cursor kept, at a letter of another script.
: RUN-STEP ( n n str -- n n bool )
   {: script:n cursor:n data:str :}
   data cursor SCALAR-AT {: scalar:n next:n :}
   scalar OWN-SCRIPT {: own:n :}
   own 0= if script next true exit then
   script 0= script own = or if own next true exit then
   script cursor false ;

\ The end of the one-script run at a cursor, by UAX 24: a scalar of no script
\ stays with the run before it, at the text's start with the run after it.
: RUN-END ( str n -- n )
   {: data:str start:n :}
   0 start begin
      dup data STR:LEN < if data RUN-STEP else false then
   while repeat nip ;

: BLOB-PRESENT? ( ^u8 -- bool )
   dup BLOB-LEN 0<> swap BLOB-DESTROY ;

: COLOR-GLYPH? ( ^u8 n -- bool ) {: font:^ glyph:n :}
   font FONT-FACE {: face:^ :}
   face glyph 0 NULLABLE:NONE NULLABLE:NONE COLOR-LAYERS 0<>
   face glyph COLOR-PAINT 0<> or
   face glyph COLOR-SVG BLOB-PRESENT? or
   font glyph COLOR-PNG BLOB-PRESENT? or ;

public
ENUM outline-op move line quadratic cubic close ;ENUM
STRUCTURE outline OPAQUE DERIVE addr
   FIELD native nullable<u8>
   FIELD sink [ r r r r r r outline-op ^u8 -- ]
   FIELD context ^u8
   FIELD busy bool
   FIELD seen n
   FIELD failure n
;STRUCTURE
private
CAST: >OUTLINE ( ^u8 -- ^outline )
: NO-SEGMENT ( r r r r r r outline-op ^u8 -- ) 2drop 2drop 2drop 2drop ;
: OUTLINE-DISPOSE ( ^u8 -- )
   >OUTLINE OUTLINE-NATIVE @ MATCH nullable
      none OF ENDOF some OF DRAW-FUNCS-DROP ENDOF
   ;MATCH ;
: SEGMENT ( r r r r r r outline-op ^outline -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r op:outline-op o:^ :}
   o OUTLINE-FAILURE @ 0<> if exit then
   [: x0 y0 x1 y1 x2 y2 op o OUTLINE-CONTEXT @ o OUTLINE-SINK @ execute ;] catch o OUTLINE-FAILURE !
   1 o OUTLINE-SEEN +! ;
CALLBACK: CB-MOVE ( ^u8 ^u8 ^u8 f32 f32 ^u8 -- ) ;CALLBACK
CALLBACK: CB-LINE ( ^u8 ^u8 ^u8 f32 f32 ^u8 -- ) ;CALLBACK
CALLBACK: CB-QUAD ( ^u8 ^u8 ^u8 f32 f32 f32 f32 ^u8 -- ) ;CALLBACK
CALLBACK: CB-CUBIC ( ^u8 ^u8 ^u8 f32 f32 f32 f32 f32 f32 ^u8 -- ) ;CALLBACK
CALLBACK: CB-CLOSE ( ^u8 ^u8 ^u8 ^u8 -- ) ;CALLBACK
: MOVE-SEGMENT ( ^u8 ^u8 ^u8 r r ^u8 -- )
   {: funcs:^ data:^ state:^ x:r y:r user:^ :}
   x y 0.0 0.0 0.0 0.0 construct outline-op move data >OUTLINE SEGMENT ;
: LINE-SEGMENT ( ^u8 ^u8 ^u8 r r ^u8 -- )
   {: funcs:^ data:^ state:^ x:r y:r user:^ :}
   x y 0.0 0.0 0.0 0.0 construct outline-op line data >OUTLINE SEGMENT ;
: QUAD-SEGMENT ( ^u8 ^u8 ^u8 r r r r ^u8 -- )
   {: funcs:^ data:^ state:^ x0:r y0:r x1:r y1:r user:^ :}
   x0 y0 x1 y1 0.0 0.0 construct outline-op quadratic data >OUTLINE SEGMENT ;
: CUBIC-SEGMENT ( ^u8 ^u8 ^u8 r r r r r r ^u8 -- )
   {: funcs:^ data:^ state:^ x0:r y0:r x1:r y1:r x2:r y2:r user:^ :}
   x0 y0 x1 y1 x2 y2 construct outline-op cubic data >OUTLINE SEGMENT ;
: CLOSE-SEGMENT ( ^u8 ^u8 ^u8 ^u8 -- )
   {: funcs:^ data:^ state:^ user:^ :}
   0.0 0.0 0.0 0.0 0.0 0.0 construct outline-op close data >OUTLINE SEGMENT ;
' MOVE-SEGMENT CB-MOVE-BODY !
' LINE-SEGMENT CB-LINE-BODY !
' QUAD-SEGMENT CB-QUAD-BODY !
' CUBIC-SEGMENT CB-CUBIC-BODY !
' CLOSE-SEGMENT CB-CLOSE-BODY !
: DRAW-METHODS ( ^u8 -- )
   {: f:^ :}
   f DRAW-FUNCS-IMMUTABLE? 0<> if E-OPEN throw then
   f CB-MOVE TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE NULLABLE:NONE DRAW-MOVE
   f CB-LINE TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE NULLABLE:NONE DRAW-LINE
   f CB-QUAD TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE NULLABLE:NONE DRAW-QUAD
   f CB-CUBIC TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE NULLABLE:NONE DRAW-CUBIC
   f CB-CLOSE TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE NULLABLE:NONE DRAW-CLOSE
   f DRAW-FUNCS-FREEZE ;
public
\ One reusable drawing context per shape visitor, not shared between tasks. Its native callbacks and
\ function table live with the owner arena, not with each glyph.
: OUTLINE ( ^ARENA:arena -- ^outline )
   {: a:^ :}
   a [type] outline width>n [: OUTLINE-DISPOSE ;] ARENA:ALLOC-DISPOSE drop >OUTLINE {: o:^ :}
   NULLABLE:NONE o OUTLINE-NATIVE ! ['] NO-SEGMENT o OUTLINE-SINK ! NULL-PTR o OUTLINE-CONTEXT ! false o OUTLINE-BUSY !
   DRAW-FUNCS E-OPEN MADE {: f:^ :}
   f NULLABLE:SOME o OUTLINE-NATIVE ! f DRAW-METHODS o ;
private
: VISIT-OUTLINE ( ^u8 n n ^outline ^u8 [ r r r r r r outline-op ^u8 -- ] -- bool )
   {: geometry:^ glyph:n units:n o:^ context:^ sink :}
   o OUTLINE-BUSY @ if E-HANDLE throw then
   geometry glyph COLOR-GLYPH? if E-GLYPH throw then
   o OUTLINE-NATIVE @ E-HANDLE MADE {: f:^ :}
   0 o OUTLINE-FAILURE ! 0 o OUTLINE-SEEN ! sink o OUTLINE-SINK ! context o OUTLINE-CONTEXT ! true o OUTLINE-BUSY !
   [: geometry glyph f o BYTE-VIEW DRAW-OUTLINE ;]
   [: ['] NO-SEGMENT o OUTLINE-SINK ! NULL-PTR o OUTLINE-CONTEXT ! false o OUTLINE-BUSY ! ;] finally
   o OUTLINE-FAILURE @ dup 0<> if throw then drop
   o OUTLINE-SEEN @ 0<> if true exit then
   geometry glyph units EXTENT {: x0:n y0:n x1:n y1:n ignored:n have:bool :}
   have 0= if false exit then
   x0 x1 <> y0 y1 <> and if E-GLYPH throw then true ;
public
\ Native design-unit contours (y up). Move/line put their point first,
\ quadratic emits control and end, cubic emits both controls and end;
\ close has no coordinates. Unused coordinate pairs are zero. No shaping.
\ The callback and its borrowed context cannot outlive this visit.
: GLYPH-OUTLINE ( font n ^outline ^u8 [ r r r r r r outline-op ^u8 -- ] -- n bool )
   {: handle:font glyph:n o:^ context:^ sink :}
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   glyph 0< glyph count >= or if geometry FONT-DESTROY units false exit then
   [: geometry glyph units o context sink VISIT-OUTLINE ;]
   [: geometry FONT-DESTROY ;] finally units swap ;
private
\ HarfBuzz's ink extents can fall inside its decimal path, so the viewBox is the
\ union of the first render's absolute M/L/Q/C points (under scale(1,-1),
\ rounded outward to whole units) and the ink extents; an unexpected path syntax
\ throws E-RENDER, a box outside exact binary32 integers E-EXTENT.
: HULL-RESET ( -- ) 0 H-PAIR ! 0 H-SEEN ! ;
: HULL-FIRST ( r r -- ) {: x:r y:r :}
   x IEEE754:F64>BITS dup H-MINX ! H-MAXX !
   y IEEE754:F64>BITS dup H-MINY ! H-MAXY !
   1 H-SEEN ! ;
: HULL-ADD ( r r -- ) {: x:r y:r :}
   H-SEEN @ 0= if x y HULL-FIRST exit then
   x H-MINX @ IEEE754:BITS>F64 f< if x IEEE754:F64>BITS H-MINX ! then
   x H-MAXX @ IEEE754:BITS>F64 f> if x IEEE754:F64>BITS H-MAXX ! then
   y H-MINY @ IEEE754:BITS>F64 f< if y IEEE754:F64>BITS H-MINY ! then
   y H-MAXY @ IEEE754:BITS>F64 f> if y IEEE754:F64>BITS H-MAXY ! then ;
: HULL-VALUE ( r -- ) {: value:r :}
   H-PAIR @ 0= if
      value IEEE754:F64>BITS H-X ! 1 H-PAIR ! exit
   then
   H-X @ IEEE754:BITS>F64 value HULL-ADD
   0 H-PAIR ! ;
: PATH-SKIP? ( n -- bool ) {: char:n :}
   char $4D = char $4C = or char $51 = or char $43 = or
   char $5A = or char $2C = or char $20 = or ;
: PATH-DELIM? ( n -- bool )
   dup PATH-SKIP? swap $22 = or ;
: TOKEN-END ( str n -- n )
   {: svg:str start:n :}
   start begin dup svg STR:LEN < while
      svg STR:DATA over + c@ PATH-DELIM? if exit then
      1+
   repeat E-RENDER throw ;
: PATH-NUMBER ( str -- r )
   F64-TEXT:PARSE MATCH result
      ok OF ENDOF
      err OF drop E-RENDER throw ENDOF
   ;MATCH ;
: SCAN-NUMBER ( str n -- n )
   {: svg:str start:n :}
   svg start TOKEN-END {: stop:n :}
   stop start = if E-RENDER throw then
   svg STR:DATA start + stop start - >str PATH-NUMBER HULL-VALUE
   stop ;
: SCAN-PATH ( str n -- n )
   {: svg:str start:n :}
   start begin dup svg STR:LEN < while
      svg STR:DATA over + c@ dup $22 = if
         drop H-PAIR @ 0<> if E-RENDER throw then
         1+ exit
      then
      dup PATH-SKIP? if drop 1+ else
         drop svg swap SCAN-NUMBER
      then
   repeat E-RENDER throw ;
: FIND-PATH-AT ( str n -- n )
   {: svg:str start:n :}
   svg STR:DATA start + svg STR:LEN start - >str s" <path d=" STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N start + ENDOF
   ;MATCH ;
: SCAN-SVG ( str -- ) {: svg:str :}
   HULL-RESET
   0 begin dup svg STR:LEN < while
      dup svg swap FIND-PATH-AT dup 0< if 2drop exit then
      nip
      dup 8 + svg STR:LEN >= if E-RENDER throw then
      svg STR:DATA over 8 + + c@ $22 <> if E-RENDER throw then
      9 + svg swap SCAN-PATH
   repeat drop ;

: GLYPH-STEP ( ^u8 ^u8 ^u8 ^u8 n n -- n n )
   {: font:^ draw:^ info:^ pos:^ x:n y:n :}
   info LE:U32@ {: glyph:n :}
   glyph 0= if E-GLYPH throw then
   font glyph COLOR-GLYPH? if E-GLYPH throw then
   draw 0.015625 0.0 0.0 0.015625
      x pos 8 + LE:S32@ + s>f 64.0 f/
      y pos 12 + LE:S32@ + s>f 64.0 f/
      DRAW-TRANSFORM
   draw font glyph 1 DRAW-GLYPH 0= if E-GLYPH throw then
   x pos LE:S32@ + y pos 4 + LE:S32@ + ;

: STEP-AT ( n n ^u8 ^u8 ^u8 ^u8 -- n n )
   {: x:n y:n font:^ draw:^ info:^ pos:^ :}
   font draw info pos x y GLYPH-STEP ;

: DRAW-ALL ( ^u8 ^u8 ^u8 -- )
   {: font:^ buf:^ draw:^ :}
   buf BUF-LEN {: count:n :}
   buf NULLABLE:NONE BUF-INFO {: info:^ :}
   buf NULLABLE:NONE BUF-POS {: pos:^ :}
   0 0 count 0 ?do
      font draw info i GLYPH-INFO-BYTES * +
      pos i GLYPH-POS-BYTES * + STEP-AT
   loop 2drop ;

: EDGE-LOW ( r -- n )
   {: value:r :}
   value f>s {: whole:n :}
   value whole s>f f< if whole 1- else whole then ;
: EDGE-HIGH ( r -- n )
   {: value:r :}
   value f>s {: whole:n :}
   value whole s>f f> if whole 1+ else whole then ;
: F32@ ( ^u8 -- r ) LE:U32@ F32:WIDEN ;
: F32! ( r ^u8 -- ) swap F32:NARROW swap LE:U32! ;
: EMPTY-SVG$ ( -- str )
   s" <svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 0 0' width='0' height='0'/>" ;

: HULL-EDGES ( -- n n n n )
   H-SEEN @ 0= if E-GLYPH throw then
   H-MINX @ IEEE754:BITS>F64 EDGE-LOW
   H-MINY @ IEEE754:BITS>F64 EDGE-LOW
   H-MAXX @ IEEE754:BITS>F64 EDGE-HIGH
   H-MAXY @ IEEE754:BITS>F64 EDGE-HIGH ;
: EXACT-EDGE? ( n -- bool ) {: edge:n :}
   edge MAX-EXACT-F32 negate >= edge MAX-EXACT-F32 <= and ;
: CHECK-BOX ( n n n n -- n n n n )
   {: left:n top:n right:n bottom:n :}
   left EXACT-EDGE? top EXACT-EDGE? and
   right EXACT-EDGE? and bottom EXACT-EDGE? and
   right left - MAX-EXACT-F32 <= and
   bottom top - MAX-EXACT-F32 <= and 0= if E-EXTENT throw then
   right left - 0 > bottom top - 0 > and 0= if E-RENDER throw then
   left top right bottom ;
\ A box lives within one word, so it comes from the heap, not a mapping.
: NEW-BOX ( -- ^u8 ) HEAP:ALLOCATOR EXTENTS-BYTES ALLOC:BYTES drop ;
: DROP-BOX ( ^u8 -- ) HEAP:ALLOCATOR swap ALLOC:FREE ;
: FINAL-BOX? ( ^u8 n n n n -- bool )
   {: draw:^ x0:n y0:n x1:n y1:n :}
   NEW-BOX {: box:^ :}
   draw box DRAW-EXTENTS 0= if box DROP-BOX false exit then
   box F32@ x0 s>f f=
   box 4 + F32@ y0 s>f f= and
   box 8 + F32@ x1 x0 - s>f f= and
   box 12 + F32@ y1 y0 - s>f f= and {: exact:bool :}
   box DROP-BOX exact ;

: BOX-RENDER ( ^u8 ^u8 ^u8 n -- nullable<u8> r r r r )
   {: font:^ buf:^ draw:^ ink:n :}
   NEW-BOX {: box:^ :}
   draw box DRAW-EXTENTS 0= if
      box DROP-BOX
      ink 0<> if E-GLYPH throw then
      EMPTY-SVG$ 0 NULLABLE:NONE NULLABLE:NONE BLOB-CREATE
      0.0 0.0 0.0 0.0 exit
   then
   box F32@ EDGE-LOW {: left:n :}
   box 4 + F32@ EDGE-LOW {: top:n :}
   box F32@ box 8 + F32@ f+ EDGE-HIGH {: right:n :}
   box 4 + F32@ box 12 + F32@ f+ EDGE-HIGH {: bottom:n :}
   box DROP-BOX

   \ The first render contains the exact decimal path coordinates. Rendering
   \ clears the draw context, so the shaped line is drawn once more below.
   draw DRAW-RENDER dup BLOB-CELL ! E-RENDER MADE {: first:^ :}
   first NULLABLE:NONE BLOB-DATA first BLOB-LEN >str SCAN-SVG
   first BLOB-DESTROY NULLABLE:NONE BLOB-CELL !
   HULL-EDGES {: hx:n hy:n hr:n hb:n :}

   font buf draw DRAW-ALL
   left hx min top hy min right hr max bottom hb max CHECK-BOX
      {: x0:n y0:n x1:n y1:n :}
   NEW-BOX {: final-box:^ :}
   x0 s>f final-box F32!
   y0 s>f final-box 4 + F32!
   x1 x0 - s>f final-box 8 + F32!
   y1 y0 - s>f final-box 12 + F32!
   draw final-box DRAW-SET-EXTENTS
   final-box DROP-BOX
   draw x0 y0 x1 y1 FINAL-BOX? 0= if E-RENDER throw then
   draw DRAW-RENDER
   x0 s>f y1 negate s>f x1 x0 - s>f y1 y0 - s>f ;

\ Shapes the run from start to stop, the text round it as its context, and
\ appends its glyphs to the line.
: SHAPE-RUN ( ^u8 ^u8 ^u8 str n n -- )
   {: font:^ buf:^ line:^ data:str start:n stop:n :}
   buf BUF-CLEAR
   buf data start stop start - BUF-ADD
   buf BUF-GUESS
   buf BUF-DIRECTION 4 <> if E-TEXT throw then
   font buf NULLABLE:NONE 0 SHAPE
   line buf 0 buf BUF-LEN BUF-APPEND ;

: NEXT-RUN ( n ^u8 ^u8 ^u8 str -- n )
   {: start:n font:^ buf:^ line:^ data:str :}
   data start RUN-END {: stop:n :}
   font buf line data start stop SHAPE-RUN stop ;

: SHAPE-LINE ( ^u8 ^u8 ^u8 str -- )
   {: font:^ buf:^ line:^ data:str :}
   0 begin dup data STR:LEN < while
      font buf line data NEXT-RUN
   repeat drop ;

: CLEAR-STATE ( -- )
   NULLABLE:NONE REF-CELL ! NULLABLE:NONE FONT-CELL !
   NULLABLE:NONE BUF-CELL ! NULLABLE:NONE LINE-CELL !
   NULLABLE:NONE DRAW-CELL ! NULLABLE:NONE BLOB-CELL ! ;

: RELEASE-STATE ( -- )
   BLOB-CELL [: BLOB-DESTROY ;] RELEASE-CELL
   DRAW-CELL [: DRAW-DESTROY ;] RELEASE-CELL
   LINE-CELL [: BUF-DESTROY ;] RELEASE-CELL
   BUF-CELL [: BUF-DESTROY ;] RELEASE-CELL
   FONT-CELL [: FONT-DESTROY ;] RELEASE-CELL
   REF-CELL [: FACE-DESTROY ;] RELEASE-CELL ;

\ Each handle goes into its cell as HarfBuzz answers it, so RELEASE-STATE
\ finds it.
: RENDER-BODY ( ^u8 str n n -- image )
   {: face:^ data:str em:n ink:n :}
   face FONT-CREATE dup FONT-CELL ! E-RENDER MADE {: font:^ :}
   BUF-CREATE dup BUF-CELL ! E-RENDER MADE {: buf:^ :}
   BUF-CREATE dup LINE-CELL ! E-RENDER MADE {: line:^ :}
   SVG-FORMAT DRAW-CREATE dup DRAW-CELL ! E-RENDER MADE {: draw:^ :}
   font em 64 * dup FONT-SCALE
   font buf line data SHAPE-LINE
   draw 4 DRAW-PRECISION
   font line draw DRAW-ALL
   font line draw ink BOX-RENDER
   {: blob x:r y:r w:r h:r :}
   blob BLOB-CELL !
   blob E-RENDER MADE x y w h KEEP-IMAGE
   NULLABLE:NONE BLOB-CELL ! ;

: RENDER-REF ( ^u8 str n n -- image )
   {: face:^ data:str em:n ink:n :}
   CLEAR-STATE
   face NULLABLE:SOME REF-CELL !
   face data em ink [: RENDER-BODY ;] [: RELEASE-STATE ;] finally ;

: NODE-BOUNDS ( ^n -- r r r r ) {: node:^ :}
   node BX @ IEEE754:BITS>F64
   node BY @ IEEE754:BITS>F64
   node BW @ IEEE754:BITS>F64
   node BH @ IEEE754:BITS>F64 ;

public

private
: OPEN-IN ( str n n -- font )
   {: data:str index:n mode:n :}
   data STR:LEN 0= data STR:LEN MAX-FONT > or if E-OPEN throw then
   index 0 < index MAX-FONT > or if E-OPEN throw then
   data index mode false OPEN-BLOB dup NULLABLE:SOME OPEN-CELL !
   [: false KEEP-OPEN ;] [: RELEASE-OPEN ;] finally ;
public
\ Add payload lengths without exceeding HarfBuzz length representation.
: SIZE+ ( n n -- n )
   {: total:n piece:n :}
   total 0< piece 0< or total MAX-FONT > or piece MAX-FONT total - > or if E-OPEN throw then
   total piece + ;
\ OPEN copies the font bytes, so the caller may release its input on return.
: OPEN ( str n -- font ) 0 OPEN-IN ;
\ Borrow immutable bytes through CLOSE and all in-flight native operations.
\ The caller owns this lifetime; no HarfBuzz duplicate is allocated.
: OPEN-BORROWED ( str n -- font ) 1 OPEN-IN ;
\ Borrow raw Type1 or CFF program for geometry only. As with OPEN-BORROWED,
\ the caller retains immutable bytes until all uses and CLOSE complete.
: OPEN-POSTSCRIPT ( str -- font )
   {: data:str :} HB-TARGET-WINDOWS? if E-OPEN throw then
   data STR:LEN 0= data STR:LEN MAX-FONT > or if E-OPEN throw then
   data 0 1 true OPEN-BLOB dup NULLABLE:SOME OPEN-CELL !
   [: true KEEP-OPEN ;] [: RELEASE-OPEN ;] finally ;
\ Kind of a geometry-only PostScript face: Type1=1, name-keyed CFF=2, raw CID-keyed CFF=3, sfnt CID-keyed CFF=4; other sfnt=0.
: POSTSCRIPT-KIND ( font -- n ) LOCK [: FONT-NODE POSTSCRIPT @ ;] [: UNLOCK ;] finally ;
: GLYPH-COUNT ( font -- n ) LOCK [: FONT-NODE GLYPHS @ ;] [: UNLOCK ;] finally ;
private
: CID-PRESENT-IN ( ^u8 n -- bool )
   {: geometry:^ cid:n :} geometry FT-LOCK E-GLYPH MADE {: face:^ :}
   [: face cid >U32 1 FT-LOAD-GLYPH dup 0= if drop true else $FF and dup 6 = swap 16 = or if false else E-GLYPH throw then then ;] [: geometry FT-UNLOCK ;] finally ;
public
\ Raw CID CFF has sparse indices: a CID below the native count can still
\ be absent. FT_LOAD_NO_SCALE checks the actual glyph, without hinting.
: CID-PRESENT? ( font n -- bool )
   {: handle:font cid:n :} handle POSTSCRIPT-KIND 3 <> if E-GLYPH throw then
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   [: cid 0< cid count >= or if false else geometry cid CID-PRESENT-IN then ;]
   [: geometry FONT-DESTROY ;] finally ;
private
: CID-GIDS-IN ( ^u8 n [ n n -- ] -- )
   {: raw:^ count:n sink :}
   GLYPH-BOX GLYPH-BOX-RAW SPAN:$ STR:DATA {: out:^ :}
   count 0 ?do raw i >U32 out FT-CID 0<> if E-GLYPH throw then
      out LE:U32@ dup 65535 > if E-GLYPH throw then i sink execute
   loop ;
: CID-MAP-IN ( ^u8 n [ n n -- ] -- )
   {: geometry:^ count:n sink :} geometry FT-LOCK E-GLYPH MADE {: face:^ :}
   [: face count sink CID-GIDS-IN ;] [: geometry FT-UNLOCK ;] finally ;
public
\ Visit CID, contiguous GID for a CID CFF in an SFNT wrapper. The sink cannot
\ enter another operation on this locked face. Raw CID CFF needs no map.
: CID-GIDS-EACH ( font [ n n -- ] -- )
   {: handle:font sink :} handle POSTSCRIPT-KIND 4 <> if E-GLYPH throw then
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   [: count 65536 > if E-GLYPH throw then geometry count sink CID-MAP-IN ;]
   [: geometry FONT-DESTROY ;] finally ;
private
: ADOBE-MAP? ( n -- bool )
   dup $41444F42 = over $41444245 = or over $41444243 = or swap $6C617431 = or ;
: FT-ADOBE-MAP ( ^ft-face-head -- ^u8 )
   {: face:^ :} NULL-PTR face FT-FACE-HEAD-NUM-CHARMAPS @ 0 ?do {: found:^ :}
      face FT-FACE-HEAD-CHARMAPS @ i cells + @ {: map:^ :}
      map >FT-CHARMAP FT-CHARMAP-ENCODING @ ADOBE-MAP? if
         found NULL-PTR <> if E-GLYPH throw then map
      else found then
   loop ;
\ FreeType makes a face's Unicode charmap from its glyph names and selects none
\ where no name is known. FT_Set_Charmap takes no null, so that state is put
\ back in the face's own public field.
: FT-CODES-IN ( ^u8 str -- )
   {: raw:^ bytes:str :} raw >FT-FACE {: face:^ :}
   face FT-FACE-HEAD-CHARMAP @ {: previous:^ :}
   face FT-ADOBE-MAP {: map:^ :}
   map NULL-PTR = if E-GLYPH throw then
   raw map FT-SET-CHARMAP 0<> if E-GLYPH throw then
   [: 256 0 ?do raw i FT-CHAR-INDEX dup 65535 > if E-GLYPH throw then bytes STR:DATA i 2 * + LE:U16! loop ;]
   [: previous NULL-PTR = if previous face FT-FACE-HEAD-CHARMAP !
      else raw previous FT-SET-CHARMAP 0<> if E-GLYPH throw then then ;] finally ;
: PS-CODES-IN ( ^u8 str -- )
   {: geometry:^ bytes:str :} geometry FT-LOCK E-GLYPH MADE {: face:^ :}
   [: face bytes FT-CODES-IN ;] [: geometry FT-UNLOCK ;] finally ;
public
\ Write the exact 256-code built-in Adobe charmap in little-endian u16 IDs.
: POSTSCRIPT-CODES ( font SPAN:span<u8> -- )
   SPAN:$ {: handle:font bytes:str :}
   bytes STR:LEN 512 <> handle POSTSCRIPT-KIND dup 1 < swap 2 > or or if E-GLYPH throw then
   handle GEOMETRY-REF 2drop {: geometry:^ :}
   [: geometry bytes PS-CODES-IN ;] [: geometry FONT-DESTROY ;] finally ;
: GLYPH-NAME ( font n SPAN:span<u8> -- n bool )
   SPAN:$ {: handle:font gid:n dst:str :}
   dst STR:LEN 2 < dst STR:LEN $FFFFFFFF > or gid 0< or if 0 false exit then
   handle GEOMETRY-REF {: geometry:^ units:n count:n :}
   gid count >= if geometry FONT-DESTROY 0 false exit then
   [: geometry gid dst STR:DATA dst STR:LEN >U32 NATIVE-NAME 0= if 0 false exit then
      0 begin dup dst STR:LEN < while dup dst STR:DATA + c@ 0= if dup dst STR:LEN 1- < exit then 1+ repeat drop 0 false ;]
   [: geometry FONT-DESTROY ;] finally ;
: CLOSE ( font -- )
   LOCK [: FONT-NODE dup FONTS REMOVE ;] [: UNLOCK ;] finally
      {: node:^ :}
   node GEOMETRY @ FONT-DESTROY node OBJECT @ FACE-DESTROY node DROP-NODE ;
\ Draws a text as one line. It may mix left-to-right scripts: each run of one
\ script is shaped by its own rules and the pen carries on from run to run. The
\ em size is 1..$1FFFFFF, else E-TEXT; the scale uses 26.6 coordinates.
\ Malformed UTF-8, controls, format characters and unknown or right-to-left
\ scripts throw E-TEXT; a missing glyph or one drawn only from COLR, SVG or
\ sbix/CBDT color data throws E-GLYPH; a line whose ink passes 2^24 units
\ throws E-EXTENT. A whitespace-only text is a valid zero-size SVG.
: RENDER ( font str n -- image )
   {: handle:font data:str em:n :}
   data TEXT-CHECK {: ink:n :}
   em EM-CHECK drop
   handle FONT-REF data em ink RENDER-REF ;
\ The bytes are the image's, valid until FREE.
: SVG$ ( image -- str )
   LOCK
   [: IMAGE-NODE OBJECT @
      dup NULLABLE:NONE BLOB-DATA swap BLOB-LEN >str
   ;] [: UNLOCK ;] finally ;
\ In SVG's downward Y axis.
: BOUNDS ( image -- r r r r )
   LOCK
   [: IMAGE-NODE NODE-BOUNDS ;] [: UNLOCK ;] finally ;
: FREE ( image -- )
   LOCK [: IMAGE-NODE dup IMAGES REMOVE ;] [: UNLOCK ;] finally
      {: node:^ :}
   node OBJECT @ BLOB-DESTROY node DROP-NODE ;

;package
