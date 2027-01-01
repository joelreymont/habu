\ Ordinary Windows metafiles, using public MS-EMF and MS-WMF record definitions.
\ Source bytes are borrowed; records are checked before interpretation. One
\ caller-sized raster is painted in source order, without an input copy,
\ retained display list or converter process. The active path, live object
\ table and saved DC nesting are the only variable parser storage.
\ White-backed antialiased vector rendition, not bit-identical GDI pixels.
\ EMF admits MM_TEXT and anisotropic identity world transforms; placeable
\ WMF uses the playback-owned viewport. Text, DIBs, other mapping/ROP and
\ unknown records fail explicitly.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/le.f
require src/lib/string.f
require src/lib/raster.f
require src/lib/fmath.f
package METAFILE
public
-10460 s" invalid Windows metafile record or header" ERROR:CODE E-DATA
-10461 s" unsupported Windows metafile graphics or mapping" ERROR:CODE E-FORM
private
STRUCTURE header DERIVE addr
   FIELD first n FIELD records n FIELD handles n
   FIELD x n FIELD y n FIELD w n FIELD h n
   FIELD device-x n FIELD device-y n FIELD mm-x n FIELD mm-y n
;STRUCTURE
STRUCTURE object DERIVE addr
   FIELD kind n FIELD width n FIELD color n
;STRUCTURE
STRUCTURE dc DERIVE addr
   FIELD mode n FIELD wx n FIELD wy n FIELD ww n FIELD wh n
   FIELD vx n FIELD vy n FIELD vw n FIELD vh n
   FIELD x n FIELD y n FIELD pen object FIELD brush object
   FIELD pen-id n FIELD brush-id n FIELD even bool FIELD arc n
;STRUCTURE
STRUCTURE player DERIVE addr
   FIELD surface ^RASTER:surface FIELD dc dc
   FIELD objects ^VEC:vector<object> FIELD saved ^VEC:vector<dc>
   FIELD fx r FIELD fy r FIELD ox r FIELD oy r
   FIELD path n FIELD figure bool FIELD unclosed bool FIELD first-handle n FIELD next-handle n
;STRUCTURE
: NEED ( str n n -- ) {: s:str at:n bytes:n :}
   at 0< bytes 0< or at s STR:LEN > or bytes s STR:LEN at - > or if E-DATA throw then ;
: EXACT ( str n -- ) swap STR:LEN <> if E-DATA throw then ;
: U32 ( str n -- n ) {: s:str at:n :} s at 4 NEED s STR:DATA at + LE:U32@ ;
: S32 ( str n -- n ) {: s:str at:n :} s at 4 NEED s STR:DATA at + LE:S32@ ;
: U16 ( str n -- n ) {: s:str at:n :} s at 2 NEED s STR:DATA at + LE:U16@ ;
: S16 ( str n -- n ) U16 dup $8000 >= if $10000 - then ;
: HEADER ( str -- header ) {: s:str :}
   s 0 88 NEED s 0 U32 1 <> s 40 U32 $464D4520 <> or if E-DATA throw then
   s 4 U32 {: start:n :} start 88 < start 3 and 0<> or if E-DATA throw then
   s 0 start NEED s 48 U32 s STR:LEN <> if E-DATA throw then
   s 52 U32 {: count:n :} s 56 U16 {: handles:n :}
   count 2 < count s STR:LEN 8 / > or handles 0= or if E-DATA throw then
   s 32 S32 s 24 S32 - {: w:n :} s 36 S32 s 28 S32 - {: h:n :}
   s 72 S32 {: dx:n :} s 76 S32 {: dy:n :} s 80 S32 {: mx:n :} s 84 S32 {: my:n :}
   w 0 <= h 0 <= or dx 0 <= or dy 0 <= or mx 0 <= or my 0 <= or if E-DATA throw then
   s 44 U32 $10000 <> s 68 U32 0<> or if E-FORM throw then
   s 60 U32 {: chars:n :} s 64 U32 {: desc:n :}
   chars 0<> if desc 88 < desc start > or chars start desc - 2 / > or if E-DATA throw then else desc 0<> if E-DATA throw then then
   chars 0<> if desc else start then start min 100 >= if
      s 88 U32 s 92 U32 or s 96 U32 or 0<> if E-FORM throw then
   then
   start count handles s 24 S32 s 28 S32 w h dx dy mx my HEADER-MAKE ;
: STOCK ( n -- object ) {: i:n :}
   i case
      0 of 2 0 $FFFFFF OBJECT-MAKE endof
      1 of 2 0 $C0C0C0 OBJECT-MAKE endof
      2 of 2 0 $808080 OBJECT-MAKE endof
      3 of 2 0 $404040 OBJECT-MAKE endof
      4 of 2 0 0 OBJECT-MAKE endof
      5 of 2 -1 0 OBJECT-MAKE endof
      6 of 1 0 $FFFFFF OBJECT-MAKE endof
      7 of 1 0 0 OBJECT-MAKE endof
      8 of 1 -1 0 OBJECT-MAKE endof
      E-FORM throw
   endcase ;
: COLOR-CHECK ( n -- n ) dup $FFFFFF > if E-FORM throw then ;
: COLOUR ( ^RASTER:surface n -- ) {: s:^ color:n :}
   s color $FF and s>f 255.0 f/ color 8 rshift $FF and s>f 255.0 f/
   color 16 rshift $FF and s>f 255.0 f/ 1.0 RASTER:COLOUR ;
: DEFAULTS ( ^dc -- ) {: d:^ :}
   1 d DC-MODE ! 0 d DC-WX ! 0 d DC-WY ! 0 d DC-VX ! 0 d DC-VY ! 0 d DC-X ! 0 d DC-Y ! 1 d DC-ARC ! 1 d DC-WW ! 1 d DC-WH ! 1 d DC-VW ! 1 d DC-VH !
   7 STOCK d DC-PEN ! 0 STOCK d DC-BRUSH !
   $80000007 d DC-PEN-ID ! $80000000 d DC-BRUSH-ID ! true d DC-EVEN ! ;
: NO-PATH ( ^player -- ) PLAYER-PATH @ 0<> if E-FORM throw then ;
: MATRIX ( ^player -- ) {: p:^ :}
   p PLAYER-DC {: d:^ :}
   d DC-MODE @ 8 = if
      d DC-VW @ s>f d DC-WW @ s>f f/ d DC-VH @ s>f d DC-WH @ s>f f/
   else 1.0 1.0 then {: sx:r sy:r :}
   p PLAYER-SURFACE @ sx p PLAYER-FX @ f* 0.0 0.0 sy p PLAYER-FY @ f*
   d DC-VX @ s>f d DC-WX @ s>f sx f* f- p PLAYER-FX @ f* p PLAYER-OX @ f+
   d DC-VY @ s>f d DC-WY @ s>f sy f* f- p PLAYER-FY @ f* p PLAYER-OY @ f+
   RASTER:MATRIX ;
: IDENTITY ( ^RASTER:surface -- ) 1.0 0.0 0.0 1.0 0.0 0.0 RASTER:MATRIX ;
: READY ( ^player -- ) {: p:^ :}
   p PLAYER-PATH @ 2 = if E-FORM throw then p PLAYER-PATH @ 0= if p PLAYER-SURFACE @ RASTER:PATH then ;
: STROKE ( ^player -- ) {: p:^ :}
   p PLAYER-DC DC-PEN {: pen:^ :} p PLAYER-SURFACE @ {: s:^ :}
   pen OBJECT-WIDTH @ {: width:n :}
   width 0< if s RASTER:PATH exit then
   s pen OBJECT-COLOR @ COLOUR
   width 0= if
      s RASTER:SAVE s IDENTITY s 1.0 0 0 10.0 RASTER:PEN s false RASTER:STROKE s RASTER:RESTORE
   else s width s>f 1 1 10.0 RASTER:PEN s false RASTER:STROKE then ;
: PAINT ( ^player bool bool -- ) {: p:^ fill:bool stroke:bool :}
   p PLAYER-DC {: d:^ :} p PLAYER-SURFACE @ {: s:^ :}
   fill d DC-BRUSH OBJECT-WIDTH @ 0< 0= and if
      s d DC-BRUSH OBJECT-COLOR @ COLOUR s d DC-EVEN @ stroke RASTER:FILL
   then
   stroke if p STROKE else s RASTER:PATH then ;
: FINISH ( ^player bool -- ) {: p:^ fill:bool :}
   p PLAYER-PATH @ 0= if p fill true PAINT then ;
: POINT ( str n n -- r r ) {: s:str at:n stride:n :}
   stride 4 = if s at S16 s>f s at 2 + S16 s>f else s at S32 s>f s at 4 + S32 s>f then ;
: CURRENT ( ^player -- ) {: p:^ :}
   p PLAYER-SURFACE @ p PLAYER-DC DC-X @ s>f p PLAYER-DC DC-Y @ s>f RASTER:MOVE ;
: CONTINUE ( ^player -- )
   {: p:^ :} p PLAYER-PATH @ 0= p PLAYER-FIGURE @ 0= or if p CURRENT then true p PLAYER-FIGURE ! ;
: END-FIGURE ( ^player -- ) {: p:^ :} p PLAYER-PATH @ 1 = p PLAYER-FIGURE @ and if true p PLAYER-UNCLOSED ! then false p PLAYER-FIGURE ! ;
: MOVE ( ^player str -- ) {: p:^ r:str :}
   r 16 EXACT p PLAYER-PATH @ 2 = if E-FORM throw then p END-FIGURE
   r 8 S32 p PLAYER-DC DC-X ! r 12 S32 p PLAYER-DC DC-Y !
   p PLAYER-PATH @ 1 = if p CURRENT true p PLAYER-FIGURE ! then ;
: DRAW-LINE ( ^player n n -- ) {: p:^ x:n y:n :}
   p READY p CONTINUE p PLAYER-SURFACE @ x s>f y s>f RASTER:LINE
   x p PLAYER-DC DC-X ! y p PLAYER-DC DC-Y ! p false FINISH ;
: LINE ( ^player str -- ) {: p:^ r:str :} r 16 EXACT p r 8 S32 r 12 S32 DRAW-LINE ;
: UPDATE-POS ( ^player str n n -- ) {: p:^ r:str at:n stride:n :}
   stride 4 = if r at S16 r at 2 + S16 else r at S32 r at 4 + S32 then
   p PLAYER-DC DC-Y ! p PLAYER-DC DC-X ! ;
: POINTS ( ^player str n n [ -- ] -- ) {: p:^ r:str kind:n stride:n check :}
   r 24 U32 {: count:n :}
   count 1 < count r STR:LEN 28 - stride / > or if E-DATA throw then
   r 28 count stride * + EXACT
   kind 5 = kind 6 = or {: to:bool :}
   kind 2 = kind 5 = or {: bezier:bool :}
   to if count else count 1- then {: rest:n :}
   rest 0 <= bezier rest 3 mod 0<> and or if E-DATA throw then
   p READY p PLAYER-PATH @ 1 = to 0= and kind 3 <> and if E-FORM throw then p PLAYER-SURFACE @ {: s:^ :}
   to if p CONTINUE else p END-FIGURE s r 28 stride POINT RASTER:MOVE then
   to if 28 else 28 stride + then {: start:n :}
   bezier if
      rest 3 / 0 ?do
         i $3FF and 0= if check execute then
         start i 3 * stride * + {: at:n :}
         s r at stride POINT r at stride + stride POINT r at stride 2 * + stride POINT RASTER:CURVE
      loop
   else rest 0 ?do i $3FF and 0= if check execute then s r start i stride * + stride POINT RASTER:LINE loop then
   to if p r 28 count 1- stride * + stride UPDATE-POS then
   kind 3 = if s RASTER:CLOSE then
   p kind 3 = FINISH ;
\ Compound polygons must share one fill operation: independent fills lose
\ holes and overlap parity. Count and point arrays are borrowed from the
\ record, consumed once without accumulating a second geometry representation.
: MULTI ( ^player str str n n bool [ -- ] -- )
   {: p:^ counts:str points:str unit:n stride:n close:bool check :}
   counts STR:LEN unit / {: n:n :}
   points STR:LEN stride / {: total:n :}
   n 0= points STR:LEN stride mod 0<> or counts STR:LEN unit mod 0<> or if E-DATA throw then
   p READY p PLAYER-PATH @ 1 = close 0= and if E-FORM throw then
   p END-FIGURE p PLAYER-SURFACE @ {: s:^ :}
   0 n 0 ?do
      {: at:n :}
      unit 2 = if counts i unit * U16 else counts i unit * U32 then {: count:n :}
      count 2 < count total at - > or if E-DATA throw then
      check execute s points at stride * stride POINT RASTER:MOVE
      count 1 ?do
         i $3FF and 0= if check execute then s points at i + stride * stride POINT RASTER:LINE
      loop
      close if s RASTER:CLOSE then at count +
   loop total <> if E-DATA throw then p close FINISH ;
: EMF-MULTI ( ^player str n bool [ -- ] -- ) {: p:^ r:str stride:n close:bool check :}
   r 24 U32 {: n:n :} r 28 U32 {: total:n :}
   n 4 * {: count-bytes:n :} total stride * {: point-bytes:n :}
   r 32 count-bytes + point-bytes + EXACT
   p r 32 count-bytes STR:SLICE r 32 count-bytes + point-bytes STR:SLICE 4 stride close check MULTI ;
: BOX ( ^player n n n n bool -- ) {: p:^ x:n y:n right:n bottom:n clip:bool :}
   p READY right x - {: w:n :} bottom y - {: h:n :}
   w 0 <= h 0 <= or if E-DATA throw then
   p PLAYER-SURFACE @ {: s:^ :} p END-FIGURE
   clip if s x s>f y s>f w s>f h s>f RASTER:RECT else
      s x s>f y s>f RASTER:MOVE
      p PLAYER-DC DC-ARC @ 1 = if
         s x s>f y h + s>f RASTER:LINE s x w + s>f y h + s>f RASTER:LINE s x w + s>f y s>f RASTER:LINE
      else s x w + s>f y s>f RASTER:LINE s x w + s>f y h + s>f RASTER:LINE s x s>f y h + s>f RASTER:LINE then
      s RASTER:CLOSE
   then
   clip if p NO-PATH s false false RASTER:CLIP else p true FINISH then ;
: RECT ( ^player str bool -- ) {: p:^ r:str clip:bool :}
   r 24 EXACT p r 8 S32 r 12 S32 r 16 S32 r 20 S32 clip BOX ;
: HANDLE ( ^player n -- ^object ) {: p:^ i:n :}
   i p PLAYER-FIRST-HANDLE @ < i p PLAYER-OBJECTS @ VEC:COUNT >= or if E-DATA throw then
   p PLAYER-OBJECTS @ i VEC:AT ;
: STORE ( ^player n object -- ) {: p:^ i:n o:object :}
   p i HANDLE {: entry:^ :} entry OBJECT-KIND @ 0<> if E-DATA throw then o entry ! ;
: CREATE-PEN ( ^player str -- ) {: p:^ r:str :}
   r 28 EXACT r 12 U32 {: style:n :}
   style 0 <> style 5 <> and if E-FORM throw then
   r 16 S32 {: w:n :} w 0< if E-FORM throw then
   p r 8 U32 1 style 5 = if -1 else w then r 24 U32 COLOR-CHECK OBJECT-MAKE STORE ;
: CREATE-BRUSH ( ^player str -- ) {: p:^ r:str :}
   r 24 EXACT r 12 U32 {: style:n :} style 1 > if E-FORM throw then
   p r 8 U32 2 style 1 = if -1 else 0 then r 16 U32 COLOR-CHECK OBJECT-MAKE STORE ;
: SELECT-HANDLE ( ^player n -- ) {: p:^ i:n :}
   i $80000000 and 0<> if i $7FFFFFFF and STOCK else p i HANDLE @ then {: o:object :}
   o OBJECT-UNMAKE {: kind:n width:n color:n :}
   p PLAYER-DC {: d:^ :}
   kind 1 = if o d DC-PEN ! i d DC-PEN-ID ! exit then
   kind 2 = if o d DC-BRUSH ! i d DC-BRUSH-ID ! exit then E-DATA throw ;
: SELECT ( ^player str -- ) {: p:^ r:str :} r 12 EXACT p r 8 U32 SELECT-HANDLE ;
: SELECTED? ( ^dc n -- bool ) {: d:^ i:n :} d DC-PEN-ID @ i = d DC-BRUSH-ID @ i = or ;
: DELETE-HANDLE ( ^player n -- ) {: p:^ index:n :}
   p index HANDLE {: o:^ :} o OBJECT-KIND @ 0= if E-DATA throw then
   p PLAYER-DC index SELECTED? if E-DATA throw then
   p PLAYER-SAVED @ {: saved:^ :}
   saved VEC:COUNT 0 ?do saved i VEC:AT index SELECTED? if E-DATA throw then loop
   0 o OBJECT-KIND ! index p PLAYER-NEXT-HANDLE @ min p PLAYER-NEXT-HANDLE ! ;
: DELETE-OBJECT ( ^player str -- ) {: p:^ r:str :} r 12 EXACT p r 8 U32 DELETE-HANDLE ;
: SAVE ( ^player -- ) {: p:^ :}
   p NO-PATH p PLAYER-DC @ p PLAYER-SAVED @ VEC:PUSH ! p PLAYER-SURFACE @ RASTER:SAVE ;
: RESTORE ( ^player n -- ) {: p:^ index:n :}
   p NO-PATH p PLAYER-SAVED @ {: saved:^ :} saved VEC:COUNT {: n:n :}
   index 0< if n index + else index 1- then {: at:n :}
   at 0< at n >= or if E-DATA throw then
   saved at VEC:AT @ p PLAYER-DC ! n at - 0 ?do p PLAYER-SURFACE @ RASTER:RESTORE loop
   saved at VEC:RESIZE-N ;
: MAP ( ^player str n -- ) {: p:^ r:str kind:n :}
   p NO-PATH r 16 EXACT p PLAYER-DC {: d:^ :}
   r 8 S32 r 12 S32 {: x:n y:n :}
   kind 9 = kind 11 = or if
      d DC-MODE @ 1 = if exit then x 0= y 0= or if E-DATA throw then
      kind 9 = if x d DC-WW ! y d DC-WH ! else x d DC-VW ! y d DC-VH ! then
   else kind 10 = if x d DC-WX ! y d DC-WY ! else x d DC-VX ! y d DC-VY ! then then
   p MATRIX ;
: WORLD-IDENTITY? ( str -- bool ) {: r:str :}
   r 8 U32 $3F800000 = r 12 U32 0= and r 16 U32 0= and r 20 U32 $3F800000 = and
   r 24 U32 0= and r 28 U32 0= and ;
: ONE-OF ( n n n -- ) {: value:n a:n b:n :} value a <> value b <> and if E-FORM throw then ;
: PATH-RECORD ( ^player str n -- ) {: p:^ r:str kind:n :}
   p PLAYER-SURFACE @ {: s:^ :}
   kind case
      59 of r 8 EXACT p NO-PATH s RASTER:PATH 1 p PLAYER-PATH ! false p PLAYER-FIGURE ! false p PLAYER-UNCLOSED ! endof
      60 of r 8 EXACT p PLAYER-PATH @ 1 <> if E-DATA throw then 2 p PLAYER-PATH ! endof
      61 of r 8 EXACT p PLAYER-PATH @ 1 <> p PLAYER-FIGURE @ 0= or if E-FORM throw then
            s RASTER:CLOSE false p PLAYER-FIGURE ! endof
      62 of r 24 EXACT p PLAYER-PATH @ 2 <> if E-DATA throw then p true false PAINT 0 p PLAYER-PATH ! endof
      63 of r 24 EXACT p PLAYER-PATH @ 2 <> if E-DATA throw then
            \ The subset requires figures to be explicitly closed before a compound paint.
            p PLAYER-FIGURE @ p PLAYER-UNCLOSED @ or if E-FORM throw then p true true PAINT 0 p PLAYER-PATH ! endof
      64 of r 24 EXACT p PLAYER-PATH @ 2 <> if E-DATA throw then p false true PAINT 0 p PLAYER-PATH ! endof
      68 of r 8 EXACT s RASTER:PATH 0 p PLAYER-PATH ! false p PLAYER-FIGURE ! endof
      E-FORM throw
   endcase ;
: PLAY ( ^player str n [ -- ] -- ) {: p:^ r:str kind:n check :}
   kind 2 >= kind 6 <= and if p r kind 8 check POINTS exit then
   kind 85 >= kind 89 <= and if p r kind 83 - 4 check POINTS exit then
   kind 7 = kind 8 = or if p r 8 kind 8 = check EMF-MULTI exit then
   kind 90 = kind 91 = or if p r 4 kind 91 = check EMF-MULTI exit then
   kind 9 >= kind 12 <= and if p r kind MAP exit then
   kind 59 >= kind 68 <= and if p r kind PATH-RECORD exit then
   kind case
      17 of r 12 EXACT p NO-PATH r 8 U32 {: mode:n :} mode 1 8 ONE-OF mode p PLAYER-DC DC-MODE ! p MATRIX endof
      18 of r 12 EXACT r 8 U32 1 2 ONE-OF endof
      19 of r 12 EXACT r 8 U32 1 2 ONE-OF r 8 U32 1 = p PLAYER-DC DC-EVEN ! endof
      20 of r 12 EXACT r 8 U32 13 <> if E-FORM throw then endof
      21 of r 12 EXACT r 8 U32 1 < r 8 U32 4 > or if E-FORM throw then endof
      22 of r 12 EXACT endof
      24 of r 12 EXACT endof
      25 of r 12 EXACT endof
      27 of p r MOVE endof
      30 of p r true RECT endof
      33 of r 8 EXACT p SAVE endof
      34 of r 12 EXACT p r 8 S32 RESTORE endof
      35 of r 32 EXACT p NO-PATH r WORLD-IDENTITY? 0= if E-FORM throw then endof
      36 of r 36 EXACT p NO-PATH r 32 U32 {: mode:n :}
            mode 1 < mode 4 > or if E-DATA throw then
            mode 1 <> r WORLD-IDENTITY? 0= and if E-FORM throw then endof
      37 of p r SELECT endof
      38 of p r CREATE-PEN endof
      39 of p r CREATE-BRUSH endof
      40 of p r DELETE-OBJECT endof
      43 of p r false RECT endof
      54 of p r LINE endof
      57 of r 12 EXACT r 8 U32 1 2 ONE-OF r 8 U32 p PLAYER-DC DC-ARC ! endof
      58 of r 12 EXACT endof
      98 of r 12 EXACT r 8 U32 1 <> if E-FORM throw then endof
      E-FORM throw
   endcase ;
: RECORDS ( ^player str n n [ -- ] -- ) {: p:^ s:str at:n count:n check :}
   at 1 begin {: pos:n seen:n :}
      pos 8 + s STR:LEN > if E-DATA throw then
      s pos U32 {: kind:n :} s pos 4 + U32 {: bytes:n :}
      bytes 8 < bytes 3 and 0<> or if E-DATA throw then s pos bytes NEED
      s pos bytes STR:SLICE {: r:str :}
      kind 14 = if
         bytes 20 <> r 8 U32 0<> or r 16 U32 bytes <> or
         pos bytes + s STR:LEN <> or seen 1+ count <> or if E-DATA throw then
         p PLAYER-PATH @ 0<> p PLAYER-SAVED @ VEC:COUNT 0<> or if E-FORM throw then exit
      then
      seen 1+ count >= if E-DATA throw then
      check execute p r kind check PLAY pos bytes + seen 1+
   again ;
STRUCTURE place DERIVE addr
   FIELD x n FIELD y n FIELD w n FIELD h n FIELD inch n FIELD handles n FIELD max-record n
;STRUCTURE
: PLACE ( str -- place ) {: s:str :}
   s 0 40 NEED s 0 U32 $9AC6CDD7 <> if E-FORM throw then
   s 4 U16 s 16 U32 or 0<> if E-DATA throw then
   0 10 0 do s i 2 * U16 xor loop s 20 U16 <> if E-DATA throw then
   s 6 S16 {: x:n :} s 8 S16 {: y:n :}
   s 10 S16 x - {: w:n :} s 12 S16 y - {: h:n :}
   s 14 U16 {: inch:n :}
   w 0 <= h 0 <= or inch 0= or if E-DATA throw then
   s 22 U16 1 2 ONE-OF s 24 U16 9 <> if E-DATA throw then
   s 26 U16 $100 $300 ONE-OF s 28 U32 2 * 22 + s STR:LEN <> if E-DATA throw then
   s 38 U16 0<> if E-DATA throw then
   s 34 U32 {: max:n :} max 3 < max s STR:LEN 40 - 2 / > or if E-DATA throw then
   x y w h inch s 32 U16 max PLACE-MAKE ;
: ADD-OBJECT ( ^player object -- ) {: p:^ o:object :}
   p PLAYER-OBJECTS @ {: v:^ :}
   p PLAYER-NEXT-HANDLE @ begin {: i:n :}
      i v VEC:COUNT >= if E-DATA throw then
      v i VEC:AT OBJECT-KIND @ 0= if o v i VEC:AT ! i 1+ p PLAYER-NEXT-HANDLE ! exit then i 1+
   again ;
: WMF-PEN ( ^player str -- ) {: p:^ r:str :}
   r 16 EXACT r 6 U16 {: style:n :} style 0 5 ONE-OF
   r 8 S16 {: width:n :} width 0< if E-FORM throw then
   p 1 style 5 = if -1 else width then r 12 U32 COLOR-CHECK OBJECT-MAKE ADD-OBJECT ;
: WMF-BRUSH ( ^player str -- ) {: p:^ r:str :}
   r 14 EXACT r 6 U16 {: style:n :} style 0 1 ONE-OF
   p 2 style 1 = if -1 else 0 then r 8 U32 COLOR-CHECK OBJECT-MAKE ADD-OBJECT ;
: WMF-POINTS ( ^player str bool [ -- ] -- ) {: p:^ r:str close:bool check :}
   r 6 U16 {: n:n :} n 2 < n r STR:LEN 8 - 4 / > or if E-DATA throw then
   r 8 n 4 * + EXACT p READY p PLAYER-SURFACE @ {: s:^ :}
   s r 8 4 POINT RASTER:MOVE
   n 1 ?do i $3FF and 0= if check execute then s r 8 i 4 * + 4 POINT RASTER:LINE loop
   close if s RASTER:CLOSE then p close FINISH ;
: WMF-MAP ( ^player str bool -- ) {: p:^ r:str origin:bool :}
   r 10 EXACT p PLAYER-DC {: d:^ :} r 8 S16 {: x:n :} r 6 S16 {: y:n :}
   origin if x d DC-WX ! y d DC-WY !
   else x 0= y 0= or if E-DATA throw then x d DC-WW ! y d DC-WH ! then p MATRIX ;
: WMF-BOX ( ^player str bool -- ) {: p:^ r:str clip:bool :}
   r 14 EXACT p r 12 S16 r 10 S16 r 8 S16 r 6 S16 clip BOX ;
: WMF-MULTI ( ^player str [ -- ] -- ) {: p:^ r:str check :}
   r 6 U16 2 * {: count-bytes:n :}
   r 8 count-bytes NEED
   p r 8 count-bytes STR:SLICE r 8 count-bytes + r STR:LEN 8 count-bytes + - STR:SLICE 2 4 true check MULTI ;
: WMF-PLAY ( ^player str n [ -- ] -- ) {: p:^ r:str kind:n check :}
   kind case
      $0103 of r 8 EXACT r 6 U16 8 <> if E-FORM throw then endof
      $0102 of r 8 EXACT r 6 U16 1 2 ONE-OF endof
      $0104 of r 8 EXACT r 6 U16 13 <> if E-FORM throw then endof
      $0106 of r 8 EXACT r 6 U16 1 2 ONE-OF r 6 U16 1 = p PLAYER-DC DC-EVEN ! endof
      $0107 of r 8 EXACT r 6 U16 1 < r 6 U16 4 > or if E-FORM throw then endof
      $0201 of r 10 EXACT endof
      $0209 of r 10 EXACT endof
      $020B of p r true WMF-MAP endof
      $020C of p r false WMF-MAP endof
      $0213 of r 10 EXACT p r 8 S16 r 6 S16 DRAW-LINE endof
      $0214 of r 10 EXACT r 8 S16 p PLAYER-DC DC-X ! r 6 S16 p PLAYER-DC DC-Y ! endof
      $041B of p r false WMF-BOX endof
      $0416 of p r true WMF-BOX endof
      $0324 of p r true check WMF-POINTS endof
      $0325 of p r false check WMF-POINTS endof
      $0538 of p r check WMF-MULTI endof
      $001E of r 6 EXACT p SAVE endof
      $0127 of r 8 EXACT p r 6 S16 RESTORE endof
      $02FA of p r WMF-PEN endof
      $02FC of p r WMF-BRUSH endof
      $012D of r 8 EXACT r 6 U16 {: i:n :}
               p i SELECT-HANDLE endof
      $01F0 of r 8 EXACT p r 6 U16 DELETE-HANDLE endof
      E-FORM throw
   endcase ;
: WMF-RECORDS ( ^player str n [ -- ] -- ) {: p:^ s:str maximum:n check :}
   40 0 begin {: at:n largest:n :}
      s at 6 NEED s at U32 {: words:n :}
      words 3 < words maximum > or if E-DATA throw then
      words 2 * {: bytes:n :} s at bytes NEED s at bytes STR:SLICE {: r:str :}
      s at 4 + U16 {: kind:n :}
      kind 0= if
         bytes 6 <> at bytes + s STR:LEN <> or largest words max maximum <> or if E-DATA throw then
         p PLAYER-SAVED @ VEC:COUNT 0<> if E-FORM throw then exit
      then
      check execute p r kind check WMF-PLAY at bytes + largest words max
   again ;
: PLAYER ( ^RASTER:surface n n ^ARENA:arena -- ^player ) {: s:^ handles:n first:n ar:^ :}
   ar ARENA:ALLOCATOR {: al:^ :} al [type] player ALLOC:NEW {: p:^ :}
   s p PLAYER-SURFACE ! 0 p PLAYER-PATH ! false p PLAYER-FIGURE ! false p PLAYER-UNCLOSED ! p PLAYER-DC DEFAULTS
   first p PLAYER-FIRST-HANDLE ! first p PLAYER-NEXT-HANDLE !
   al handles [type] object VEC:NEW-N p PLAYER-OBJECTS !
   handles 0 ?do 0 p PLAYER-OBJECTS @ i VEC:AT OBJECT-KIND ! loop
   al 0 [type] dc VEC:NEW p PLAYER-SAVED ! p ;
STRUCTURE viewport
   FIELD w r FIELD h r FIELD x r FIELD y r
;STRUCTURE
: EMF-IN ( ^RASTER:surface str viewport header [ -- ] ^ARENA:arena -- )
   {: s:^ source:str box:viewport hd:header check ar:^ :}
   hd HEADER-UNMAKE {: start:n count:n handles:n x:n y:n fw:n fh:n dx:n dy:n mx:n my:n :}
   box VIEWPORT-UNMAKE {: w:r h:r ox:r oy:r :} s handles 1 ar PLAYER {: p:^ :}
   w mx s>f f* 100.0 f* fw s>f f/ dx s>f f/ p PLAYER-FX !
   h my s>f f* 100.0 f* fh s>f f/ dy s>f f/ p PLAYER-FY !
   x negate s>f w f* fw s>f f/ ox f+ p PLAYER-OX !
   y negate s>f h f* fh s>f f/ oy f+ p PLAYER-OY !
   p MATRIX p source start count check RECORDS s RASTER:CHECK ;
: WMF-IN ( ^RASTER:surface str viewport place [ -- ] ^ARENA:arena -- )
   {: s:^ source:str box:viewport hd:place check ar:^ :}
   hd PLACE-UNMAKE {: x:n y:n fw:n fh:n inch:n handles:n max-record:n :}
   box VIEWPORT-UNMAKE {: w:r h:r ox:r oy:r :} s handles 0 ar PLAYER {: p:^ :}
   p PLAYER-DC {: d:^ :} 8 d DC-MODE ! x d DC-WX ! y d DC-WY ! fw d DC-WW ! fh d DC-WH ! fw d DC-VW ! fh d DC-VH !
   w fw s>f f/ p PLAYER-FX ! h fh s>f f/ p PLAYER-FY !
   ox p PLAYER-OX ! oy p PLAYER-OY ! p MATRIX
   p source max-record check WMF-RECORDS s RASTER:CHECK ;
public
: WMF? ( str -- bool ) dup STR:LEN 4 >= if 0 U32 $9AC6CDD7 = else drop false then ;
: EMF? ( str -- bool ) dup STR:LEN 44 >= if dup 0 U32 1 = swap 40 U32 $464D4520 = and else drop false then ;
\ Intrinsic frame proportions (EMF hundredths of mm, WMF placeable logical units).
: SIZE ( str -- n n ) dup WMF? if
   PLACE PLACE-UNMAKE {: x:n y:n w:n h:n inch:n handles:n largest:n :} w h
   else HEADER HEADER-UNMAKE {: start:n records:n handles:n x:n y:n w:n h:n dx:n dy:n mx:n my:n :} w h then ;
\ Render the x/y/width/height window of a full frame, in any consistent
\ caller units, directly into w/h output pixels. The whole frame is never
\ rasterized or resampled. The caller's check can cancel during playback.
: RENDER-PART ( str n n n n n n n n [ -- ] ^ARENA:arena -- ^RASTER:surface )
   {: source:str w:n h:n fw:n fh:n x:n y:n cw:n ch:n check ar:^ :}
   w 0 <= h 0 <= or fw 0 <= or fh 0 <= or x 0< or y 0< or cw 0 <= or ch 0 <= or
   x fw > or y fh > or cw fw x - > or ch fh y - > or if E-DATA throw then
   check execute
   w s>f cw s>f f/ {: sx:r :} h s>f ch s>f f/ {: sy:r :}
   fw s>f sx f* fh s>f sy f* x negate s>f sx f* y negate s>f sy f* VIEWPORT-MAKE {: box:viewport :}
   source WMF? if
      source PLACE {: hd:place :} w h ar RASTER:OPEN {: s:^ :}
      s 1.0 1.0 1.0 1.0 RASTER:CLEAR s source box hd check ['] WMF-IN ARENA:WITH check execute s exit
   then
   source EMF? if
      source HEADER {: hd:header :} w h ar RASTER:OPEN {: s:^ :}
      s 1.0 1.0 1.0 1.0 RASTER:CLEAR s source box hd check ['] EMF-IN ARENA:WITH check execute s exit
   then E-FORM throw ;
\ Whole white-backed antialiased rendition with no cancellation callback.
: RENDER ( str n n ^ARENA:arena -- ^RASTER:surface )
   {: source:str w:n h:n ar:^ :}
   source w h w h 0 0 w h [: ;] ar RENDER-PART ;
;package
