\ svg-pdf.f - completed in-memory SVGs become PDF pages through native
\ librsvg 2.52+/Cairo, in `package SVG-PDF`. Each SVG loads with no base URI:
\ data: resources resolve, external files do not, and librsvg may omit a missing
\ one silently. The destination is replaced by one FS:REPLACE-STAGED only after
\ every page rendered, so a failure leaves it intact. Test: test/svg-pdf-e2e.f.
\ STORAGE CLASS. TASK-LOCAL: the foreign handles and the viewport are TASK:+USER
\ slots.
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/ieee754.f
require src/lib/fmath.f
require src/lib/span.f
require src/lib/adt/nullable.f

package SVG-PDF
public

-9490 constant E-SVG-PDF-FIRST
-9499 constant E-SVG-PDF-LAST
-9490 s" malformed SVG input or a nonpositive page count" ERROR:CODE E-OPEN
-9491 s" an unresolved, nonfinite, nonpositive or oversized dimension" ERROR:CODE E-SIZE
-9492 s" librsvg or Cairo failed to render" ERROR:CODE E-RENDER
-9493 s" page emission, finalization or output failed" ERROR:CODE E-FINISH

private

\ Pages are CSS px * 72/96 points (96 DPI), no rounding or crop; a side over
\ 14,400 pt (200 in, the PDF 1.7 Appendix C limit, no UserUnit) is E-SIZE before
\ that page draws, and both intrinsic dimensions must resolve to finite positive
\ CSS pixels (a percentage or a lone viewBox does not). Nothing is clamped.
14400 constant MAX-PAGE-PT

VERSIONED-LIBRARY rsvg-2 2
FUNCTION: SVG-OPEN rsvg_handle_new_from_data
   ( str ^u8 -- nullable<u8> )
;FUNCTION
FUNCTION: SVG-DPI rsvg_handle_set_dpi ( ^u8 r -- ) ;FUNCTION
FUNCTION: SVG-SIZE rsvg_handle_get_intrinsic_size_in_pixels
   ( ^u8 ^u8 ^u8 -- i32 )
;FUNCTION
FUNCTION: SVG-RENDER rsvg_handle_render_document
   ( ^u8 ^u8 ^u8 ^u8 -- i32 )
;FUNCTION

VERSIONED-LIBRARY glib-2.0 0
FUNCTION: ERROR-FREE g_error_free ( ^u8 -- ) ;FUNCTION

VERSIONED-LIBRARY gobject-2.0 0
FUNCTION: SVG-FREE g_object_unref ( ^u8 -- ) ;FUNCTION

VERSIONED-LIBRARY cairo 2
FUNCTION: PDF-OPEN cairo_pdf_surface_create ( ^u8 r r -- ^u8 ) ;FUNCTION
FUNCTION: PDF-SIZE cairo_pdf_surface_set_size ( ^u8 r r -- ) ;FUNCTION
FUNCTION: SURFACE-STATUS cairo_surface_status ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SURFACE-FINISH cairo_surface_finish ( ^u8 -- ) ;FUNCTION
FUNCTION: SURFACE-FREE cairo_surface_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: CONTEXT-OPEN cairo_create ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: CONTEXT-STATUS cairo_status ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: CONTEXT-FREE cairo_destroy ( ^u8 -- ) ;FUNCTION
FUNCTION: SHOW-PAGE cairo_show_page ( ^u8 -- ) ;FUNCTION
FUNCTION: SCALE cairo_scale ( ^u8 r r -- ) ;FUNCTION
FUNCTION: RECTANGLE cairo_rectangle ( ^u8 r r r r -- ) ;FUNCTION
FUNCTION: CLIP cairo_clip ( ^u8 -- ) ;FUNCTION

\ The four owned foreign handles and the RsvgRectangle are task-local slots; the
\ rectangle holds the bits of the doubles librsvg reads and fills. Both writers
\ are synchronous and expose no handles.
TASK:+USER ERROR-CELL nullable<u8>
TASK:+USER SVG-CELL nullable<u8>
TASK:+USER SURFACE-CELL nullable<u8>
TASK:+USER CONTEXT-CELL nullable<u8>
STRUCTURE rect DERIVE addr
   FIELD x n
   FIELD y n
   FIELD width n
   FIELD height n
;STRUCTURE
TASK:+USER VIEW rect
: WIDTH ( -- r ) VIEW RECT-WIDTH @ IEEE754:BITS>F64 ;
: HEIGHT ( -- r ) VIEW RECT-HEIGHT @ IEEE754:BITS>F64 ;
: CLEAR ( -- )
   NULLABLE:NONE ERROR-CELL ! NULLABLE:NONE SVG-CELL !
   NULLABLE:NONE SURFACE-CELL ! NULLABLE:NONE CONTEXT-CELL !
   0 VIEW RECT-X ! 0 VIEW RECT-Y ! ;

\ Frees the handle a cell holds, if any, and empties the cell.
: RELEASE-CELL ( ^nullable<u8> [ ^u8 -- ] -- ) {: cell:^ free :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF free execute ENDOF
   ;MATCH
   NULLABLE:NONE cell ! ;

: RELEASE-PAGE ( -- )
   ERROR-CELL [: ERROR-FREE ;] RELEASE-CELL
   CONTEXT-CELL [: CONTEXT-FREE ;] RELEASE-CELL
   SVG-CELL [: SVG-FREE ;] RELEASE-CELL ;

: RELEASE ( -- )
   RELEASE-PAGE
   SURFACE-CELL [: SURFACE-FREE ;] RELEASE-CELL
   CLEAR ;

: POSITIVE-FINITE? ( r -- bool )
   {: value:r :}
   value FMATH:FINITE?
   value 0.0 f> and ;

: OPEN-SVG ( str -- ^u8 )
   {: data:str :}
   data STR:LEN 0 < if E-OPEN throw then
   data ERROR-CELL BYTE-VIEW SVG-OPEN dup SVG-CELL !
   MATCH nullable
      none OF E-OPEN throw ENDOF
      some OF ENDOF
   ;MATCH {: svg:^ :}
   svg 96.0 SVG-DPI
   svg VIEW RECT-WIDTH BYTE-VIEW
   VIEW RECT-HEIGHT BYTE-VIEW SVG-SIZE 0= if E-SIZE throw then
   WIDTH POSITIVE-FINITE? HEIGHT POSITIVE-FINITE? and 0= if E-SIZE throw then
   WIDTH 0.75 f* MAX-PAGE-PT s>f f>
   HEIGHT 0.75 f* MAX-PAGE-PT s>f f> or if E-SIZE throw then
   svg ;

: OPEN-PDF ( str -- ^u8 )
   FS:>PATHZ WIDTH 0.75 f* HEIGHT 0.75 f* PDF-OPEN {: surface:^ :}
   surface NULLABLE:SOME SURFACE-CELL !
   surface SURFACE-STATUS 0<> if E-RENDER throw then
   surface ;

\ Draws the SVG on the surface's current page and answers the context.
: RENDER-PAGE ( ^u8 ^u8 -- ^u8 )
   {: svg:^ surface:^ :}
   surface CONTEXT-OPEN {: context:^ :}
   context NULLABLE:SOME CONTEXT-CELL !
   context 0.75 0.75 SCALE
   \ Clip document overflow to the authored page before rendering.
   context 0.0 0.0 WIDTH HEIGHT RECTANGLE
   context CLIP
   svg context VIEW BYTE-VIEW ERROR-CELL BYTE-VIEW
   SVG-RENDER
   0= if E-RENDER throw then
   context CONTEXT-STATUS 0<> if E-RENDER throw then
   context ;

: FINISH-PDF ( ^u8 -- )
   {: surface:^ :}
   surface SURFACE-FINISH
   surface SURFACE-STATUS 0<> if E-FINISH throw then ;

: RENDER-PDF ( str ^u8 -- )
   {: path:str svg:^ :}
   path OPEN-PDF {: surface:^ :}
   svg surface RENDER-PAGE drop
   surface FINISH-PDF ;

: PAGE-AT ( ^SPAN:span<u8> n -- SPAN:span<u8> ) 2 * record-at @ ;

: EMIT-PAGE ( ^u8 ^u8 -- )
   {: context:^ surface:^ :}
   context SHOW-PAGE
   context CONTEXT-STATUS 0<>
   surface SURFACE-STATUS 0<> or if E-FINISH throw then ;

\ Finish omits an unpainted trailing page; emit every supplied page.
: PAGE ( ^u8 ^u8 -- )
   {: svg:^ surface:^ :}
   svg surface RENDER-PAGE surface EMIT-PAGE
   RELEASE-PAGE ;

\ set_size applies to the current page, before any drawing on it.
: PAGE-SIZE ( ^u8 -- )
   {: surface:^ :}
   surface WIDTH 0.75 f* HEIGHT 0.75 f* PDF-SIZE
   surface SURFACE-STATUS 0<> if E-RENDER throw then ;

: RENDER-PAGES ( ^SPAN:span<u8> n str ^u8 -- ^SPAN:span<u8> n )
   {: pages:^ count:n path:str first:^ :}
   path OPEN-PDF {: surface:^ :}
   first surface PAGE
   count 1 ?do
      pages i PAGE-AT SPAN:$ OPEN-SVG
      surface PAGE-SIZE
      surface PAGE
   loop
   surface FINISH-PDF
   pages count ;

: WRITE-BODY ( str str -- )
   {: path:str data:str :}
   data OPEN-SVG {: svg:^ :}
   path [: svg RENDER-PDF ;] FS:REPLACE-STAGED ;

: WRITE-PAGES-BODY ( str ^SPAN:span<u8> n -- )
   {: path:str pages:^ count:n :}
   count 0 <= if E-OPEN throw then
   pages 0 PAGE-AT SPAN:$ OPEN-SVG {: first:^ :}
   pages count path [: first RENDER-PAGES ;] FS:REPLACE-STAGED 2drop ;

public

: WRITE ( str str -- )
   CLEAR
   [: WRITE-BODY ;] [: RELEASE ;] finally ;

: WRITE-PAGES ( str ^SPAN:span<u8> n -- )
   CLEAR
   [: WRITE-PAGES-BODY ;] [: RELEASE ;] finally ;

;package
