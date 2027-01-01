require src/lib/metafile.f
require src/lib/raster.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/le.f
package METAFILE-TEST
private
: HEADER ( ^ARENA:arena -- ^VEC:vector<u8> ) {: ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v 88 VEC:RESIZE-N 88 0 ?do 0 >U8 v i VEC:AT c! loop
   v VEC:BYTES STR:DATA {: p:^ :}
   1 p LE:U32! 88 p 4 + LE:U32! 99 p 16 + LE:U32! 99 p 20 + LE:U32!
   10000 p 32 + LE:U32! 10000 p 36 + LE:U32!
   $464D4520 p 40 + LE:U32! $10000 p 44 + LE:U32! 1 p 52 + LE:U32!
   8 p 56 + LE:U16! 100 p 72 + LE:U32! 100 p 76 + LE:U32! 100 p 80 + LE:U32! 100 p 84 + LE:U32!
   v ;
: RECORD ( ^VEC:vector<u8> n n -- ^u8 ) {: v:^ kind:n bytes:n :}
   v VEC:COUNT {: at:n :} v at bytes + VEC:RESIZE-N
   v VEC:BYTES STR:DATA {: p:^ :}
   bytes 0 ?do 0 >U8 p at + i + c! loop
   kind p at + LE:U32! bytes p at 4 + + LE:U32!
   p 52 + dup LE:U32@ 1+ swap LE:U32! p at + ;
: ARG ( ^VEC:vector<u8> n n -- ) {: v:^ kind:n arg:n :} arg v kind 12 RECORD 8 + LE:U32! ;
: PAIR ( ^VEC:vector<u8> n n n -- ) {: v:^ kind:n x:n y:n :}
   v kind 16 RECORD {: p:^ :} x p 8 + LE:U32! y p 12 + LE:U32! ;
: BOX ( ^VEC:vector<u8> n n n n n -- ) {: v:^ kind:n x:n y:n right:n bottom:n :}
   v kind 24 RECORD {: p:^ :} x p 8 + LE:U32! y p 12 + LE:U32! right p 16 + LE:U32! bottom p 20 + LE:U32! ;
: BRUSH ( ^VEC:vector<u8> n n -- ) {: v:^ idx:n color:n :}
   v 39 24 RECORD {: p:^ :} idx p 8 + LE:U32! color p 16 + LE:U32! ;
: PEN ( ^VEC:vector<u8> n n n -- ) {: v:^ idx:n width:n color:n :}
   v 38 28 RECORD {: p:^ :} idx p 8 + LE:U32! width p 16 + LE:U32! color p 24 + LE:U32! ;
: END ( ^VEC:vector<u8> -- str ) {: v:^ :}
   20 v 14 20 RECORD 16 + LE:U32! v VEC:COUNT v 48 VEC:AT LE:U32! v VEC:BYTES ;
: PIXEL ( ^RASTER:surface n n n -- ) {: s:^ x:n y:n want:n :}
   s RASTER:PIXELS {: pixels:str w:n h:n stride:n :}
   pixels STR:DATA y stride * + x 4 * + LE:U32@ want T= ;
variable CALLS
: STOP-CHECK ( -- ) 1 CALLS +! CALLS @ 2 = if METAFILE:E-FORM throw then ;
: TINY-CROP ( str ^ARENA:arena -- ) {: source:str ar:^ :}
   source 1600 1600 100 100 20 20 1 1 [: ;] ar METAFILE:RENDER-PART {: tiny:^ :}
   tiny 0 0 $FFFF0000 PIXEL tiny 1599 1599 $FFFF0000 PIXEL ;
: BASIC ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :}
   v 1 $0000FF BRUSH v 37 1 ARG v 37 $80000008 ARG
   v 43 10 10 40 40 BOX
   v 33 8 RECORD drop
   v 17 8 ARG v 9 100 100 PAIR v 11 200 200 PAIR
   v 2 $00FF00 BRUSH v 37 2 ARG v 43 25 25 36 36 BOX
   v 34 -1 ARG
   v 3 4 $FF0000 PEN v 37 3 ARG v 27 10 80 PAIR v 54 80 80 PAIR
   v END {: source:str :} source METAFILE:SIZE 10000 T= 10000 T=
   source 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 20 $FFFF0000 PIXEL s 60 60 $FF00FF00 PIXEL s 50 80 $FF0000FF PIXEL s 90 90 $FFFFFFFF PIXEL
   source 50 100 100 100 25 0 50 100 [: ;] ar METAFILE:RENDER-PART {: crop:^ :}
   crop 5 20 $FFFF0000 PIXEL crop 35 60 $FF00FF00 PIXEL crop 49 90 $FFFFFFFF PIXEL
   source ['] TINY-CROP ARENA:WITH
   0 CALLS ! [: source 10 10 100 100 0 0 100 100 ['] STOP-CHECK ar METAFILE:RENDER-PART drop ;] METAFILE:E-FORM TTHROWSQ CALLS @ 2 T=
   [: source 10 10 100 100 10 10 0 10 [: ;] ar METAFILE:RENDER-PART drop ;] METAFILE:E-DATA TTHROWSQ
   [: source 10 10 100 100 95 10 10 10 [: ;] ar METAFILE:RENDER-PART drop ;] METAFILE:E-DATA TTHROWSQ
   [: source 0 source STR:LEN 1- STR:SLICE 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ ;
: PATHS ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :}
   v 1 $FF0000 BRUSH v 37 1 ARG v 37 $80000008 ARG
   v 59 8 RECORD drop v 43 10 10 90 90 BOX v 43 30 30 70 70 BOX
   v 60 8 RECORD drop v 62 0 0 100 100 BOX
   v END 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 20 $FF0000FF PIXEL s 50 50 $FFFFFFFF PIXEL s 5 5 $FFFFFFFF PIXEL ;
: REJECTS ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :}
   v 84 8 RECORD drop v END {: bad:str :}
   [: bad 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-FORM TTHROWSQ
   ar HEADER {: x:^ :}
   x 17 3 ARG x END {: unsupported:str :}
   [: unsupported 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-FORM TTHROWSQ
   ar HEADER {: y:^ :}
   y 37 7 ARG y END {: missing:str :}
   [: missing 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ ;
: PLACE ( ^ARENA:arena -- ^VEC:vector<u8> ) {: ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   v 40 VEC:RESIZE-N 40 0 ?do 0 >U8 v i VEC:AT c! loop
   v VEC:BYTES STR:DATA {: p:^ :}
   $9AC6CDD7 p LE:U32! 10 p 6 + LE:U16! 20 p 8 + LE:U16! 110 p 10 + LE:U16! 120 p 12 + LE:U16!
   100 p 14 + LE:U16!
   0 10 0 do p i 2 * + LE:U16@ xor loop p 20 + LE:U16!
   1 p 22 + LE:U16! 9 p 24 + LE:U16! $300 p 26 + LE:U16! 3 p 32 + LE:U16!
   v ;
: WREC ( ^VEC:vector<u8> n n -- ^u8 ) {: v:^ kind:n words:n :}
   v VEC:COUNT {: at:n :} words 2 * {: bytes:n :} v at bytes + VEC:RESIZE-N
   v VEC:BYTES STR:DATA {: p:^ :} bytes 0 ?do 0 >U8 p at + i + c! loop
   words p at + LE:U32! kind p at 4 + + LE:U16! words p 34 + LE:U32@ max p 34 + LE:U32! p at + ;
: WARG ( ^VEC:vector<u8> n n -- ) {: v:^ kind:n arg:n :} arg v kind 4 WREC 6 + LE:U16! ;
: WPAIR ( ^VEC:vector<u8> n n n -- ) {: v:^ kind:n x:n y:n :}
   v kind 5 WREC {: p:^ :} y p 6 + LE:U16! x p 8 + LE:U16! ;
: WBOX ( ^VEC:vector<u8> n n n n n -- ) {: v:^ kind:n x:n y:n right:n bottom:n :}
   v kind 7 WREC {: p:^ :} bottom p 6 + LE:U16! right p 8 + LE:U16! y p 10 + LE:U16! x p 12 + LE:U16! ;
: WBRUSH ( ^VEC:vector<u8> n -- ) {: v:^ color:n :} color v $02FC 7 WREC 8 + LE:U32! ;
: WNULL-PEN ( ^VEC:vector<u8> -- ) 5 swap $02FA 8 WREC 6 + LE:U16! ;
: WEND ( ^VEC:vector<u8> -- str ) {: v:^ :}
   v 0 3 WREC drop v VEC:COUNT 22 - 2 / v 28 VEC:AT LE:U32! v VEC:BYTES ;
: WMF-CASE ( ^ARENA:arena -- ) {: ar:^ :}
   ar PLACE {: v:^ :}
   v $0103 8 WARG v $020B 10 20 WPAIR v $020C 100 100 WPAIR
   v $0000FF WBRUSH v WNULL-PEN v $012D 0 WARG v $012D 1 WARG v $041B 20 30 50 60 WBOX
   v $00FF00 WBRUSH v $012D 2 WARG v $01F0 0 WARG v $FF0000 WBRUSH v $012D 0 WARG
   v $001E 3 WREC drop v $0416 60 70 90 100 WBOX v $041B 60 70 100 110 WBOX
   v $0127 -1 WARG v $012D 2 WARG v $041B 90 100 100 110 WBOX
   v WEND {: source:str :}
   source METAFILE:WMF? TTRUE source METAFILE:SIZE 100 T= 100 T=
   source 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 20 $FFFF0000 PIXEL s 60 60 $FF0000FF PIXEL s 85 85 $FF00FF00 PIXEL s 88 72 $FFFFFFFF PIXEL
   source 1600 1600 ar METAFILE:RENDER {: large:^ :} large 320 320 $FFFF0000 PIXEL large 960 960 $FF0000FF PIXEL
   source 50 50 100 100 50 50 50 50 [: ;] ar METAFILE:RENDER-PART {: crop:^ :}
   crop 10 10 $FF0000FF PIXEL crop 35 35 $FF00FF00 PIXEL crop 38 22 $FFFFFFFF PIXEL
   source STR:DATA 20 + dup c@ 1 xor >U8 swap c!
   [: source 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ ;
: PATH-CURVE ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :}
   v 1 $0000FF BRUSH v 37 1 ARG v 37 $80000008 ARG
   v 59 8 RECORD drop v 27 10 10 PAIR v 54 80 10 PAIR
   v 5 52 RECORD {: p:^ :}
   3 p 24 + LE:U32! 95 p 28 + LE:U32! 10 p 32 + LE:U32!
   95 p 36 + LE:U32! 90 p 40 + LE:U32! 80 p 44 + LE:U32! 90 p 48 + LE:U32!
   v 54 10 90 PAIR v 61 8 RECORD drop v 60 8 RECORD drop v 63 0 0 100 100 BOX
   v 2 4 $00FF00 PEN v 37 2 ARG
   v 87 36 RECORD {: q:^ :}
   2 q 24 + LE:U32! 20 q 28 + LE:U16! 50 q 30 + LE:U16!
   70 q 32 + LE:U16! 50 q 34 + LE:U16!
   v END 100 100 ar METAFILE:RENDER {: s:^ :}
   s 25 25 $FFFF0000 PIXEL s 50 50 $FF00FF00 PIXEL s 95 5 $FFFFFFFF PIXEL ;
: TRANSFORM ( ^VEC:vector<u8> n -- ) {: v:^ mode:n :}
   v 36 36 RECORD {: p:^ :}
   $3F800000 p 8 + LE:U32! $3F800000 p 20 + LE:U32! mode p 32 + LE:U32! ;
: MODES ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :} v 1 TRANSFORM v 2 TRANSFORM v 3 TRANSFORM v 4 TRANSFORM
   v END 10 10 ar METAFILE:RENDER drop
   ar HEADER {: bad:^ :} bad 5 TRANSFORM bad END {: invalid:str :}
   [: invalid 10 10 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ ;
: XY! ( n n ^u8 n -- ) {: x:n y:n p:^ stride:n :}
   stride 4 = if x p LE:U16! y p 2 + LE:U16! else x p LE:U32! y p 4 + LE:U32! then ;
: RING! ( ^u8 n n -- ) {: p:^ stride:n offset:n :}
   10 offset + 10 offset + p stride XY!
   90 offset - 10 offset + p stride + stride XY!
   90 offset - 90 offset - p stride 2 * + stride XY!
   10 offset + 90 offset - p stride 3 * + stride XY! ;
: EMF-RINGS ( ^VEC:vector<u8> n bool -- ) {: v:^ stride:n reverse:bool :}
   v stride 4 = if 91 else 8 then 40 stride 8 * + RECORD {: p:^ :}
   2 p 24 + LE:U32! 8 p 28 + LE:U32! 4 p 32 + LE:U32! 4 p 36 + LE:U32!
   p 40 + stride 0 RING!
   p 40 stride 4 * + + {: inner:^ :}
   reverse if
      30 30 inner stride XY! 30 70 inner stride + stride XY!
      70 70 inner stride 2 * + stride XY! 70 30 inner stride 3 * + stride XY!
   else inner stride 20 RING! then ;
: EMF-MULTI-FILL ( n bool bool ^ARENA:arena -- ) {: stride:n winding:bool reverse:bool ar:^ :}
   ar HEADER {: v:^ :}
   v 1 $0000FF BRUSH v 37 1 ARG v 37 $80000008 ARG
   winding if v 19 2 ARG then
   v stride reverse EMF-RINGS
   v END 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 20 $FFFF0000 PIXEL
   s 50 50 winding reverse 0= and if $FFFF0000 else $FFFFFFFF then PIXEL
   s 5 5 $FFFFFFFF PIXEL ;
: EMF-MULTI-LINES ( n ^ARENA:arena -- ) {: stride:n ar:^ :}
   ar HEADER {: v:^ :}
   v 1 4 $00FF00 PEN v 37 1 ARG
   v stride 4 = if 90 else 7 then 40 stride 4 * + RECORD {: p:^ :}
   2 p 24 + LE:U32! 4 p 28 + LE:U32! 2 p 32 + LE:U32! 2 p 36 + LE:U32!
   p 40 + {: a:^ :}
   10 10 a stride XY! 30 10 a stride + stride XY!
   70 70 a stride 2 * + stride XY! 90 70 a stride 3 * + stride XY!
   v END 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 10 $FF00FF00 PIXEL s 80 70 $FF00FF00 PIXEL s 50 40 $FFFFFFFF PIXEL ;
: WMF-MULTI-FILL ( ^ARENA:arena -- ) {: ar:^ :}
   ar PLACE {: v:^ :}
   v $0000FF WBRUSH v WNULL-PEN v $012D 0 WARG v $012D 1 WARG
   v $0538 22 WREC {: p:^ :}
   2 p 6 + LE:U16! 4 p 8 + LE:U16! 4 p 10 + LE:U16!
   p 12 + {: a:^ :}
   20 30 a 4 XY! 100 30 a 4 + 4 XY! 100 110 a 8 + 4 XY! 20 110 a 12 + 4 XY!
   40 50 a 16 + 4 XY! 80 50 a 20 + 4 XY! 80 90 a 24 + 4 XY! 40 90 a 28 + 4 XY!
   v WEND 100 100 ar METAFILE:RENDER {: s:^ :}
   s 20 20 $FFFF0000 PIXEL s 50 50 $FFFFFFFF PIXEL s 5 5 $FFFFFFFF PIXEL ;
: CONTOUR-STOP ( -- ) 1 CALLS +! CALLS @ 7 = if METAFILE:E-FORM throw then ;
: MULTI-REJECTS ( ^ARENA:arena -- ) {: ar:^ :}
   ar HEADER {: v:^ :}
   v 1 $0000FF BRUSH v 37 1 ARG v 37 $80000008 ARG
   v VEC:COUNT {: at:n :} v 4 false EMF-RINGS v END {: source:str :}
   0 CALLS ! [: source 100 100 100 100 0 0 100 100 ['] CONTOUR-STOP ar METAFILE:RENDER-PART drop ;] METAFILE:E-FORM TTHROWSQ CALLS @ 7 T=
   5 source STR:DATA at 32 + + LE:U32!
   [: source 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ
   3 source STR:DATA at 32 + + LE:U32!
   [: source 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ
   4 source STR:DATA at 32 + + LE:U32! 7 source STR:DATA at 28 + + LE:U32!
   [: source 100 100 ar METAFILE:RENDER drop ;] METAFILE:E-DATA TTHROWSQ ;
: MULTIS ( ^ARENA:arena -- ) {: ar:^ :}
   8 false false ar EMF-MULTI-FILL 4 true false ar EMF-MULTI-FILL 8 true true ar EMF-MULTI-FILL
   8 ar EMF-MULTI-LINES 4 ar EMF-MULTI-LINES ar WMF-MULTI-FILL ar MULTI-REJECTS ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :} ar BASIC ar PATHS ar PATH-CURVE ar REJECTS ar WMF-CASE ar MODES ar MULTIS ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
METAFILE-TEST:MAIN
