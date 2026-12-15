\ display.f - checked Wasm peer for SVG images and typed-input control. It
\ echoes a load, focus or highlight event as a text record: the kind's name,
\ a space and the event's bytes in lowercase hex. Typed "fetch" fetches the
\ page-relative path slow. Typed "shelf" sends a tree of Van, open, and its
\ closed child Shelf; opening Shelf sends the text opened and the tree again
\ with Shelf open over its open child and its dim grandchild, and closing it
\ sends the text closed and the first tree again. Typed "draw" sends mesh 1, a square of two triangles of faces 0
\ and 1; mesh 2, one triangle of face 34 with normals (0, 0.8, -0.6); mesh
\ 3, that triangle with normals +x; a highlight of two words, bit 1 of the
\ first and bit 2 of the second set; and a draw of instances of handles 1, 2, 1,
\ 1 and 3: the orange left square, at offset 0, shows face 1 highlighted and
\ face 0 not, the green triangle above it, z scaled by 0.2, at offset 0,
\ shows face 34 highlighted, the white right square selects every face, the
\ blue square above it none, and the green triangle below the left square,
\ its z scaled by 0, none. Typed "unmesh", after "draw", draws the
\ triangle's instance alone, unmeshes mesh 1 and draws that instance
\ again. Typed "metal", after "draw", draws a copy of its instances with
\ the orange square metallic. Typed "zero" draws 0 instances. Typed
\ "occlude", after "draw", sends occlude 7 of two boxes past z 0.5: one
\ behind the left square and one below every instance; its answer comes
\ back as the text occluded, the bytes in hex and the id.
\ Typed "edges" sends occlude 8: a box behind the left square from z -0.5,
\ past the near plane, and one from the square's own z 0.5. Typed "many"
\ sends occlude 9 of 4097 boxes, the last behind the left square, the others
\ below every instance; its text gives bytes 4095 and 4096 in hex, the count
\ of 1s and the id, since the echo holds 1024 bytes. Typed "key" sends
\ occlude 10 of four boxes about the caster display-peer.mjs draws, x and y
\ -0.25 to 0.25 and z 0 to 0.5: behind it from the whole softbox, beside it,
\ around the whole scene, across the light's near plane, and behind it from
\ the key's centre alone. Typed "flush" sends occlude 11 of an 8 by 8 grid of
\ boxes over the left square, each 0.02 wide from x -0.88 and y -0.38 by
\ steps of 0.1, from the square's own z 0.5 to 0.7. Typed "tilt" draws the
\ left square alone through the identity with depth z + x / 4 + y / 8, so
\ the square is tilted against the view. Typed "pick", after
\ "draw", picks with ids 1 to 4 a pixel of the left square's face 1, of the
\ right square's face 0, of the background and one below the canvas, over the
\ flat triangle's plane. Typed "nearer", after
\ "draw", draws no instances, then, held behind that draw, ids 6 and 7, mesh 1
\ at z 0.5 and 0.625, the farther last,
\ through twice the identity moved by x 0.4, y -0.2 and z 0.5, so w is 2,
\ and picks with id 5 a pixel of their face 1 that the identity leaves
\ empty. Each picked event comes back as the text picked and its a, b, c and
\ d in decimal. The light event's bytes are kept for STUDIO:KEY-FIT. Typed
\ "ground" sends the ground record KEY-FIT makes for the ground z = 0, +z up,
\ with the casters' box of the unit box display-peer.mjs draws on it, x and y
\ -0.5 to 0.5 and z 0 to 1, seen straight down through x / 2 and y / 2;
\ "fit " and 208 hex digits, the bytes of a draw's matrix, 16 f32, then a
\ plane and casters' box, ten f32, sends the record KEY-FIT makes for them;
\ "ground-none" no ground. Typed "seam", once, sends meshes 4 and 5, two
\ orange rectangles in one grid plane with origins 100000, 200000, 300000
\ and 139000, 190000, 299000 that share the edge from grid 140000, 200000,
\ 300000 to 140000, 240000, 300000, and draws them, ids 8 and 9, through one
\ transform rotated about x then y. Typed "section" sends the section that
\ keeps x >= -0.5, capped in c03060, and "section-none" none; each draws the
\ last draw again. Typed "warn" writes warned to descriptor 2;
\ "warn-throw" writes it and throws 93; "die" writes warned and dies with an
\ empty message; "die-255" writes byte 255 to descriptor 2 and dies with boom.
\ Typed "bar" sends a toolbar: cluster View of Fit, shortcut Home, and the
\ toggle Grid, shortcut g; the menu Style of the items Shaded, pressed, and
\ Wireframe, shortcut w; cluster Cut of a range 0 to 100 at 50 and the text
\ Find with an icon; and Note, in no group and with no icon. "bar-on" sends
\ it again with Grid and Wireframe pressed and the range at 70, its only
\ changes; "bar-none" sends no toolbar.
\ Typed "labels" sends four labels in world, Centre at 0, 0, 0.5, Hole A at
\ -0.5, 0.5, 0.25, Out at 2, 0, 0.5 and Behind at 0, 0, -0.25; "labels-none"
\ sends labels of none. Typed "still" sends nothing and holds none, so
\ resizes draw nothing until the next draw. Typed "settled" states the last
\ draw or svg settled, its shown mark 0; "shown" states it settled with the mark 7;
\ "fault" states it settled with the mark 7 and a fault in its place;
\ "rest" draws the last draw again, as a resize does, and states that draw
\ settled in the same run; "blue-rest" sends "blue"'s image and states it
\ settled with the mark 3 in the same run; "busy" states the view not
\ settled. Typed "window" sends a tree of 40 entries whose slice is the
\ first alone, Van, and states the last draw settled, both in one run, so
\ the page then asks for the entries it shows; a scrolled event answers
\ the text scrolled, its first and its count in decimal, and states
\ nothing settled.
\ A resize, which clears the canvas, draws the last draw again, unless an SVG
\ has been shown or "still" typed since.
\ Built by `tools/hb-build.f -- --target wasm`, whose entry is MAIN.
require src/lib/string.f
require src/lib/browser/event.f
require src/lib/float32.f
require src/lib/float32-buffer.f
require src/lib/browser/studio.f
require test/browser/turn-revision.f

package DISPLAY
private
using BROWSER-EVENT

CAST: >BYTES ( n -- ^u8 )
CAST: BYTES>N ( ^u8 -- n )

\ A mesh's counts and origin take 20 bytes; these three keep origin 0.
104 BUFFER: SQUARE-MESH
62 BUFFER: TRIANGLE-MESH
62 BUFFER: FLAT-MESH
80 BUFFER: SEAM-A
80 BUFFER: SEAM-B
144 BUFFER: SEAM-INSTANCES
64 BUFFER: SEAM-MATRIX
504 BUFFER: INSTANCE-BUF
360 BUFFER: METAL-INSTANCES
8 BUFFER: WORDS
64 BUFFER: MATRIX
64 BUFFER: TILTED
64 BUFFER: SHIFTED
40 BUFFER: PLANE
48 BUFFER: LIGHT
64 BUFFER: VIEW
84 BUFFER: FITTED
\ Four labels, of 22, 22, 19 and 22 bytes.
85 BUFFER: LABELS
20 BUFFER: SECTION
20 TYPED-BUFFER CULL r
4097 24 * BUFFER: BOXES
512 BUFFER: IMAGE
variable IMAGE-U
1 BUFFER: MALFORMED
1024 constant ECHO-CAP
ECHO-CAP BUFFER: ECHO-BUF
variable ECHO-U

\ The machine a resize reads: none, the zeroed variable, before the first draw
\ and after an SVG, which the host shows in the canvas's place, or "still";
\ drawn, holding the last draw's instances, their count and matrix.
ENUM held
   VARIANT none ;VARIANT
   VARIANT drawn FIELD buf ^u8 FIELD count n FIELD matrix ^u8 ;VARIANT
;ENUM
TYPED-VARIABLE SHOWN held

: FIELD, ( n -- )
   8 0 do dup $FF and emit 8 rshift loop drop ;

: RECORD ( n n n n -- )
   {: kind:n a:n b:n c:n :}
   kind FIELD, a FIELD, b FIELD, c FIELD, ;

: RENDER ( ^u8 n ^u8 -- )
   \ A draw of count instances through the matrix, held as drawn. Every command
   \ that writes a buffer a draw names, instances or matrix, or unmeshes a mesh,
   \ draws afterwards, so a repaint sends the held draw's bytes unchanged,
   \ naming meshes still held.
   {: buf:^ count:n matrix:^ :}
   2 buf BYTES>N count matrix BYTES>N RECORD
   buf count matrix HELD-DRAWN SHOWN ! ;

: REPAINT ( -- )
   \ The resize's move: drawn draws its draw again, none draws nothing.
   SHOWN @ MATCH held
      none OF ENDOF
      drawn OF RENDER ENDOF
   ;MATCH ;

: SVG ( str -- )
   {: s:str :}
   8 s STR:DATA BYTES>N s STR:LEN 0 RECORD
   HELD-NONE SHOWN ! ;

: IMAGE+ ( str -- )
   {: s:str :}
   s STR:DATA IMAGE IMAGE-U @ + s STR:LEN BYTE-COPY
   s STR:LEN IMAGE-U +! ;

: RED ( -- )
   0 IMAGE-U !
   s" <svg xmlns='http://www.w3.org/2000/svg' width='400' height='100' viewBox='0 0 400 100' onload='parent.svgScript=1'>" IMAGE+
   s" <script>parent.svgScript=2</script><a href='/svg-link'><rect width='400' height='100' fill='#d62828'/></a>" IMAGE+
   s" <image href='/svg-external' width='10' height='10'/></svg>" IMAGE+
   IMAGE IMAGE-U @ >str SVG ;

: BLUE ( -- )
   s\" <svg xmlns='http://www.w3.org/2000/svg' width='100' height='400' viewBox='0 0 100 400'><rect width='100' height='400' fill='#245bd6'/></svg>" SVG ;

: U16! ( n ^u8 -- )
   {: bits:n dst:^ :}
   2 0 do bits i 8 * rshift >U8 dst i + c! loop ;

: U32! ( n ^u8 -- )
   {: bits:n dst:^ :}
   4 0 do bits i 8 * rshift >U8 dst i + c! loop ;

: SECTION! ( -- )
   \ The plane 1, 0, 0, 0.5 as f32 bits, then the cap's colour c03060 and 0.
   $3F800000 SECTION U32!  0 SECTION 4 + U32!  0 SECTION 8 + U32!
   $3F000000 SECTION 12 + U32!  $006030C0 SECTION 16 + U32! ;

: VERTEX ( ^u8 n n n n -- )
   \ Vertex k of the mesh at m, at x, y and z 0 on the grid, of a face.
   {: m:^ k:n x:n y:n face:n :}
   m 20 + k 12 * + {: at:^ :}
   x at U16!  y at 2 + U16!  0 at 4 + U16!  face at 6 + U16! ;

: SQUARE ( -- )
   \ The unit square's lower-left triangle is face 0, its upper-right face 1;
   \ its normals are +z, octahedral 0, 0; the six indices end at byte 104.
   SQUARE-MESH {: m:^ :}
   6 m U32!  2 m 4 + U32!
   m 0 0 0 0 VERTEX  m 1 1 0 0 VERTEX  m 2 0 1 0 VERTEX
   m 3 1 0 1 VERTEX  m 4 1 1 1 VERTEX  m 5 0 1 1 VERTEX
   6 0 do i m 92 + i 2 * + U16! loop ;

: TRIANGLE ( ^u8 n n -- )
   \ The unit square's lower-left half as face 34, whose highlight bit is bit
   \ 2 of the second word; the indices end at byte 62.
   {: m:^ ox:n oy:n :}
   3 m U32!  1 m 4 + U32!
   m 0 0 0 34 VERTEX  m 1 1 0 34 VERTEX  m 2 0 1 34 VERTEX
   3 0 do ox m 28 + i 12 * + U16!  oy m 30 + i 12 * + U16! loop
   3 0 do i m 56 + i 2 * + U16! loop ;

: ORIGIN ( ^u8 n n n -- )
   \ The mesh at m's origin x, y, z.
   {: m:^ x:n y:n z:n :}
   x m 8 + U32!  y m 12 + U32!  z m 16 + U32! ;

: CORNER ( ^u8 n n n n -- )
   \ Vertex k of the mesh at m at x, y and z on its grid, of face 0, its
   \ normal +z, octahedral 0, 0.
   {: m:^ k:n x:n y:n z:n :}
   m 20 + k 12 * + {: at:^ :}
   x at U16!  y at 2 + U16!  z at 4 + U16! ;

: QUAD ( ^u8 n n n n n -- )
   \ The mesh at m, the rectangle x0..x1 by y0..y1 at z on its grid: vertices
   \ 0 to 3 counterclockwise from x0, y0 and triangles 0 1 2 and 0 2 3, so
   \ each side is a whole triangle edge; the indices end at byte 80.
   {: m:^ x0:n y0:n x1:n y1:n z:n :}
   4 m U32!  2 m 4 + U32!
   m 0 x0 y0 z CORNER  m 1 x1 y0 z CORNER
   m 2 x1 y1 z CORNER  m 3 x0 y1 z CORNER
   0 m 68 + U16!  1 m 70 + U16!  2 m 72 + U16!
   0 m 74 + U16!  2 m 76 + U16!  3 m 78 + U16! ;

: SEAM-INSTANCE ( n n -- )
   \ Seam instance r draws mesh handle orange, id handle + 4, through 2^-15 R
   \ about the grid's 140000, 220000, 300000, R a turn about x of cos 0.6,
   \ sin 0.8, then one about y of cos 0.8, sin 0.6 (f32 bits, column-major).
   {: r:n handle:n :}
   SEAM-INSTANCES r 72 * + {: at:^ :}
   $37CCCCCD at U32!  0 at 4 + U32!  $B799999A at 8 + U32!
   $3775C28F at 12 + U32!  $3799999A at 16 + U32!  $37A3D70A at 20 + U32!
   $373851EC at 24 + U32!  $B7CCCCCD at 28 + U32!  $3775C28F at 32 + U32!
   $C11EFC00 at 36 + U32!  $4052F000 at 40 + U32!  $C0C41800 at 44 + U32!
   handle at 48 + U32!  handle 4 + at 52 + U32!  $FFFFFFFF at 60 + U32!
   $FF at 64 + c!  $73 at 65 + c!  $14 at 66 + c!  32768 at 70 + U16! ;

: SEAM ( -- )
   \ Mesh 4 spans grid x 100000..140000, mesh 5 140000..180000; both y
   \ 200000..240000 at z 300000. The matrix takes x and y by 0.6 and z to
   \ 0.3z + 0.5.
   SEAM-A 100000 200000 300000 ORIGIN  SEAM-A 0 0 40000 40000 0 QUAD
   SEAM-B 139000 190000 299000 ORIGIN
   SEAM-B 1000 10000 41000 50000 1000 QUAD
   0 4 SEAM-INSTANCE  1 5 SEAM-INSTANCE
   $3F19999A SEAM-MATRIX U32!  $3F19999A SEAM-MATRIX 20 + U32!
   $3E99999A SEAM-MATRIX 40 + U32!  $3F000000 SEAM-MATRIX 56 + U32!
   $3F800000 SEAM-MATRIX 60 + U32!
   13 SEAM-A BYTES>N 80 4 RECORD  13 SEAM-B BYTES>N 80 5 RECORD
   SEAM-INSTANCES 2 SEAM-MATRIX RENDER ;

: PLACE ( n n n n -- )
   \ Instance r draws mesh handle scaled by 0.8 and moved to x tx and y ty (f32
   \ bits) and z 0.5.
   {: r:n handle:n tx:n ty:n :}
   INSTANCE-BUF r 72 * + {: at:^ :}
   $3F4CCCCD at U32!  $3F4CCCCD at 16 + U32!  $3F4CCCCD at 32 + U32!
   tx at 36 + U32!  ty at 40 + U32!  $3F000000 at 44 + U32!
   handle at 48 + U32! ;

: DEPTH ( n n -- )
   \ Instance r's z scale, f32 bits.
   {: r:n z:n :}
   z INSTANCE-BUF r 72 * + 32 + U32! ;

: MARK ( n n n n -- )
   \ Instance r's id, flags and highlight offset.
   {: r:n id:n flags:n offset:n :}
   INSTANCE-BUF r 72 * + {: at:^ :}
   id at 52 + U32!  flags at 56 + U32!  offset at 60 + U32! ;

: PAINT ( n n n n -- )
   \ Instance r's colour $rrggbb, metallic and roughness.
   {: r:n rgb:n metal:n rough:n :}
   INSTANCE-BUF r 72 * + {: at:^ :}
   rgb 16 rshift >U8 at 64 + c!  rgb 8 rshift >U8 at 65 + c!
   rgb >U8 at 66 + c!  metal at 68 + U16!  rough at 70 + U16! ;

: IDENTITY ( -- )
   $3F800000 MATRIX U32!  $3F800000 MATRIX 20 + U32!
   $3F800000 MATRIX 40 + U32!  $3F800000 MATRIX 60 + U32! ;

: DRAW ( ^u8 n -- )
   MATRIX RENDER ;

: LABEL ( n n n n str -- n )
   \ The label at byte at, x, y and z as f32 bits, of text s; answers the
   \ byte after it.
   {: at:n x:n y:n z:n s:str :}
   LABELS at + {: p:^ :}
   x p U32!  y p 4 + U32!  z p 8 + U32!  s STR:LEN p 12 + U32!
   s STR:DATA p 16 + s STR:LEN BYTE-COPY
   at 16 + s STR:LEN + ;

: LABELLED ( -- )
   0 0 0 $3F000000 s" Centre" LABEL
   $BF000000 $3F000000 $3E800000 s" Hole A" LABEL
   $40000000 0 $3F000000 s" Out" LABEL
   0 0 $BE800000 s" Behind" LABEL {: n:n :}
   19 LABELS BYTES>N n 0 RECORD ;

: INSTANCES ( -- )
   \ x -0.9, 0.1 and y -1.2, -0.4, 0.5 as f32 bits; z scales 0.2 and 0.
   0 1 $BF666666 $BECCCCCD PLACE  0 1 0 0 MARK
   1 2 $BF666666 $3F000000 PLACE  1 2 0 0 MARK
   2 1 $3DCCCCCD $BECCCCCD PLACE  2 3 1 $FFFFFFFF MARK
   3 1 $3DCCCCCD $3F000000 PLACE  3 4 0 $FFFFFFFF MARK
   4 3 $BF666666 $BF99999A PLACE  4 5 0 $FFFFFFFF MARK
   1 $3E4CCCCD DEPTH  4 0 DEPTH
   0 $FF7314 0 32768 PAINT  1 $30A040 65535 16384 PAINT
   2 $FFFFFF 0 0 PAINT  3 $2060C0 0 65535 PAINT
   4 $30A040 0 0 PAINT ;

: METAL ( -- )
   \ A copy: the host reads a draw's instances when the turn ends.
   INSTANCE-BUF METAL-INSTANCES 360 BYTE-COPY
   65535 METAL-INSTANCES 68 + U16!  METAL-INSTANCES 5 DRAW ;

: SHOW ( -- )
   SQUARE  TRIANGLE-MESH 14043 32767 TRIANGLE
   FLAT-MESH 32767 0 TRIANGLE
   2 WORDS U32!  4 WORDS 4 + U32!  IDENTITY  INSTANCES
   13 SQUARE-MESH BYTES>N 104 1 RECORD
   13 TRIANGLE-MESH BYTES>N 62 2 RECORD
   13 FLAT-MESH BYTES>N 62 3 RECORD
   6 WORDS BYTES>N 2 0 RECORD
   INSTANCE-BUF 5 DRAW ;

: BOX ( n n n n n n n -- )
   \ Box k's lowest x, y, z, then its highest, as f32 bits.
   {: k:n x0:n y0:n z0:n x1:n y1:n z1:n :}
   BOXES k 24 * + {: at:^ :}
   x0 at U32!  y0 at 4 + U32!  z0 at 8 + U32!
   x1 at 12 + U32!  y1 at 16 + U32!  z1 at 20 + U32! ;

: HIDDEN ( n -- )
   \ Box k at x -0.7..-0.3, y -0.2..0.2, z 0.6..0.8.
   $BF333333 $BE4CCCCD $3F19999A $BE99999A $3E4CCCCD $3F4CCCCD BOX ;

: OPEN ( n -- )
   \ Box k at x -0.6..0.6, y -0.9..-0.6, z 0.6..0.8.
   $BF19999A $BF666666 $3F19999A $3F19999A $BF19999A $3F4CCCCD BOX ;

: OCCLUDE ( -- )
   0 HIDDEN 1 OPEN  16 BOXES BYTES>N 48 7 RECORD ;

: EDGES ( -- )
   \ x -0.7..-0.3, y -0.2..0.2; z -0.5..0.6 and z 0.5..0.8.
   0 $BF333333 $BE4CCCCD $BF000000 $BE99999A $3E4CCCCD $3F19999A BOX
   1 $BF333333 $BE4CCCCD $3F000000 $BE99999A $3E4CCCCD $3F4CCCCD BOX
   16 BOXES BYTES>N 48 8 RECORD ;

: MANY ( -- )
   4096 0 do i OPEN loop  4096 HIDDEN
   16 BOXES BYTES>N 4097 24 * 9 RECORD ;

: KEYED ( -- )
   \ x 0.1..0.2, y -0.35..-0.3 and z 0..0.05; x -0.4..-0.3, y 0.3..0.4 and
   \ z 0..0.1; then -5..5; then x 0.1..0.2, y -0.55..-0.45 and z 0..0.05.
   0 $3DCCCCCD $BEB33333 0 $3E4CCCCD $BE99999A $3D4CCCCD BOX
   1 $BECCCCCD $3E99999A 0 $BE99999A $3ECCCCCD $3DCCCCCD BOX
   2 $C0A00000 $C0A00000 $C0A00000 $40A00000 $40A00000 $40A00000 BOX
   3 $3DCCCCCD $BF0CCCCD 0 $3E4CCCCD $BEE66666 $3D4CCCCD BOX
   16 BOXES BYTES>N 96 10 RECORD ;

: UNMESH ( -- )
   INSTANCE-BUF 72 + 1 DRAW  14 1 0 0 RECORD  INSTANCE-BUF 72 + 1 DRAW ;

: ENTRIES ( str -- )
   \ The tree of count s, Van and its child Shelf, through Shelf's label;
   \ the caller closes Shelf's entry, the entries and the tree.
   {: total:str :}
   SB-RESET
   s\" {\"count\":" SB-APPEND total SB-APPEND s\" ,\"first\":0,\"entries\":[" SB-APPEND
   s\" {\"key\":1,\"depth\":0,\"label\":\"Van\",\"open\":true}," SB-APPEND
   s\" {\"key\":2,\"depth\":1,\"label\":\"Shelf\"" SB-APPEND ;

: TREE ( str -- )
   \ The tree closed by the string, sent with no entry to bring into view.
   SB-APPEND SB$ {: t:str :} 5 t STR:DATA BYTES>N t STR:LEN -1 RECORD ;

\ A text record of s.
: SAID ( str -- )
   {: s:str :} 3 s STR:DATA BYTES>N s STR:LEN 0 RECORD ;

: CLOSED ( -- )
   s" 2" ENTRIES s\" ,\"open\":false}]}" TREE ;

: WINDOW ( -- )
   \ A tree of 40 entries whose slice is the first alone, and the last
   \ draw settled.
   SB-RESET
   s\" {\"count\":40,\"first\":0,\"entries\":[{\"key\":1,\"depth\":0,\"label\":\"Van\"}]}" TREE
   22 1 0 0 RECORD ;

: OPENED ( -- )
   \ Shelf open over its open child Bracket and Bracket's dim child Bolt.
   s" opened" SAID
   s" 4" ENTRIES
   s\" ,\"open\":true},{\"key\":3,\"depth\":2,\"label\":\"Bracket\",\"open\":true}," SB-APPEND
   s\" {\"key\":4,\"depth\":3,\"label\":\"Bolt\",\"dim\":true}]}" TREE ;

\ true or false, as the flag says.
: BOOL+ ( bool -- )
   if s" true" else s" false" then SB-APPEND ;

: VIEW-ENTRIES ( bool -- )
   \ Cluster View, Grid pressed when on.
   {: on:bool :}
   s\" [{\"key\":\"bar-fit\",\"label\":\"Fit\",\"group\":\"View\"," SB-APPEND
   s\" \"shortcut\":\"Home\",\"icon\":\"M4 9V4h5M20 9V4h-5M4 15v5h5M20 15v5h-5\"}," SB-APPEND
   s\" {\"key\":\"bar-grid\",\"label\":\"Grid\",\"group\":\"View\"," SB-APPEND
   s\" \"shortcut\":\"g\",\"icon\":\"M4 4h16v16H4zM4 12h16M12 4v16\",\"pressed\":" SB-APPEND
   on BOOL+  s" }," SB-APPEND ;

: STYLE-ENTRIES ( bool -- )
   \ The menu Style, Wireframe pressed when on, else Shaded.
   {: on:bool :}
   s\" {\"key\":\"bar-shaded\",\"label\":\"Shaded\",\"kind\":\"item\"," SB-APPEND
   s\" \"group\":\"Style\",\"icon\":\"M12 3a9 9 0 1 0 0 18a9 9 0 1 0 0-18\"," SB-APPEND
   s\" \"pressed\":" SB-APPEND
   on if false else true then BOOL+  s" }," SB-APPEND
   s\" {\"key\":\"bar-wire\",\"label\":\"Wireframe\",\"kind\":\"item\"," SB-APPEND
   s\" \"group\":\"Style\",\"shortcut\":\"w\",\"pressed\":" SB-APPEND  on BOOL+
   s\" ,\"icon\":\"M12 3l8 4.5v9L12 21l-8-4.5v-9zM12 12l8-4.5M12 12v9M12 12L4 7.5\"}," SB-APPEND ;

: CUT-ENTRIES ( bool -- )
   \ Cluster Cut, its range at 70 when on, else 50; then Note.
   {: on:bool :}
   s\" {\"key\":\"bar-cut\",\"label\":\"Cut\",\"kind\":\"range\",\"group\":\"Cut\"," SB-APPEND
   s\" \"min\":0,\"max\":100,\"icon\":\"M4 20L20 4M4 4h6M14 20h6\",\"value\":" SB-APPEND
   on if s" 70" else s" 50" then SB-APPEND  s" }," SB-APPEND
   s\" {\"key\":\"bar-find\",\"label\":\"Find\",\"kind\":\"text\",\"group\":\"Cut\"," SB-APPEND
   s\" \"icon\":\"M11 4a7 7 0 1 0 0 14a7 7 0 1 0 0-14M20 20l-4-4\"}," SB-APPEND
   s\" {\"key\":\"bar-note\",\"label\":\"Note\"}]" SB-APPEND ;

: BAR ( bool -- )
   {: on:bool :}
   SB-RESET  on VIEW-ENTRIES  on STYLE-ENTRIES  on CUT-ENTRIES
   SB$ {: t:str :} 18 t STR:DATA BYTES>N t STR:LEN 0 RECORD ;

: PICK ( n n n -- )
   \ The pixel at clip x and y in tenths, from the typed event's buffer width
   \ and height, picked with an id.
   {: x:n y:n id:n :}
   15  10 x + 3 EVENT@ * 20 /  10 y - 4 EVENT@ * 20 /  id RECORD ;

: PICKS ( -- )
   -3 2 1 PICK  4 -2 2 PICK  0 7 3 PICK  -7 -11 4 PICK ;

: SHIFT ( -- )
   \ Twice the identity, w included, then x 0.4, y -0.2 and z 0.5 added.
   $40000000 SHIFTED U32!  $40000000 SHIFTED 20 + U32!
   $40000000 SHIFTED 40 + U32!  $40000000 SHIFTED 60 + U32!
   $3ECCCCCD SHIFTED 48 + U32!  $BE4CCCCD SHIFTED 52 + U32!
   $3F000000 SHIFTED 56 + U32! ;

: NEARER ( -- )
   \ Instances 5 and 6 at x and y -0.4; NDC 0.5, 0.2 is world 0.3, 0.3.
   5 1 $BECCCCCD $BECCCCCD PLACE  5 6 0 $FFFFFFFF MARK
   6 1 $BECCCCCD $BECCCCCD PLACE  6 7 0 $FFFFFFFF MARK
   $3F200000 INSTANCE-BUF 6 72 * + 44 + U32!  SHIFT
   \ A draw of no instances first, read in the same run, holds the RENDER behind
   \ it, so the PICK probes a held frame: it must read that frame's instances.
   INSTANCE-BUF 0 DRAW
   INSTANCE-BUF 360 + 2 SHIFTED RENDER
   5 2 5 PICK ;

: UP ( -- )
   \ The ground's nx, ny, nz and d, f32 bits: the plane z = 0, +z up.
   0 PLANE U32!  0 PLANE 4 + U32!
   $3F800000 PLANE 8 + U32!  0 PLANE 12 + U32! ;

: CASTERS ( -- )
   \ The casters' box after the plane: x, y -0.5..0.5 and z 0..1, f32 bits.
   $BF000000 PLANE 16 + U32!  $BF000000 PLANE 20 + U32!  0 PLANE 24 + U32!
   $3F000000 PLANE 28 + U32!  $3F000000 PLANE 32 + U32!
   $3F800000 PLANE 36 + U32! ;

: CHAR+ ( n -- )
   ECHO-U @ ECHO-CAP >= if -1 throw then
   >U8 ECHO-BUF ECHO-U @ + c!  1 ECHO-U +! ;

: HEX, ( n -- )
   dup 10 < if [char] 0 + else 10 - [char] a + then CHAR+ ;

: DIGITS ( n -- )
   {: v:n :}
   v 10 / {: q:n :}
   q 0<> if q RECURSE then
   v q 10 * - [char] 0 + CHAR+ ;

: BYTE, ( n -- )
   {: v:n :}
   v 4 rshift HEX,  v 15 and HEX, ;

: BYTE@ ( n -- n )
   \ Byte k of the event's bytes.
   1 EVENT@ + >BYTES c@ ;

: NAMED ( str -- )
   {: s:str :}
   s STR:DATA ECHO-BUF s STR:LEN BYTE-COPY s STR:LEN ECHO-U ! ;

\ The name and the event's bytes in ECHO-BUF; rejects an echo past the
\ buffer.
: ECHOED ( str -- )
   {: s:str :}
   s STR:LEN 2 EVENT@ dup + + ECHO-CAP > if -1 throw then
   s NAMED
   2 EVENT@ 0 ?do i BYTE@ BYTE, loop ;

: ECHO-RECORD ( -- )
   3 ECHO-BUF BYTES>N ECHO-U @ 0 RECORD ;

: F32! ( r ^u8 n -- )
   {: v:r p i:n :}
   v F32:NARROW  p i 4 * +  F32-BUF:STORE ;

: FLUSH-BOX ( n n -- )
   \ Box 8 row + column of FLUSH's grid.
   {: row:n column:n :}
   column s>f 0.1 f* -0.88 f+ {: x:r :}
   row s>f 0.1 f* -0.38 f+ {: y:r :}
   row 8 * column + 6 * {: k:n :}
   x BOXES k F32!  y BOXES k 1+ F32!  0.5 BOXES k 2 + F32!
   x 0.02 f+ BOXES k 3 + F32!  y 0.02 f+ BOXES k 4 + F32!
   0.7 BOXES k 5 + F32! ;

: FLUSH ( -- )
   8 0 do 8 0 do j i FLUSH-BOX loop loop
   16 BOXES BYTES>N 64 24 * 11 RECORD ;

: TILT ( -- )
   \ Instance 0 through x, y and depth z + x / 4 + y / 8, column-major.
   16 0 do 0.0 TILTED i F32! loop
   1.0 TILTED 0 F32!  1.0 TILTED 5 F32!  1.0 TILTED 10 F32!
   1.0 TILTED 15 F32!  0.25 TILTED 2 F32!  0.125 TILTED 6 F32!
   INSTANCE-BUF 1 TILTED RENDER ;

: LIGHT! ( -- )
   1 EVENT@ >BYTES LIGHT 48 BYTE-COPY ;

: DOWN ( -- )
   \ x / 2, y / 2 and depth 0.5 - z / 4, column-major.
   16 0 do 0.0 VIEW i F32! loop
   0.5 VIEW 0 F32!  0.5 VIEW 5 F32!  -0.25 VIEW 10 F32!
   0.5 VIEW 14 F32!  1.0 VIEW 15 F32! ;

\ KEY-FIT's ground record for VIEW's matrix and PLANE's ground into
\ FITTED; answers its length.
: FIT ( -- n )
   LIGHT VIEW PLANE FITTED 0 CULL STUDIO:KEY-FIT
   {: n:n count:n pixel:r :} n ;

: DOWN-FIT ( -- n ) UP CASTERS DOWN FIT ;

: GROUND ( n n -- )
   {: b:n c:n :}
   17 FITTED BYTES>N b c RECORD ;

\ Whether the typed text is "fit " and 208 hex digits.
: FIT? ( -- bool )
   2 EVENT@ 212 <> if false exit then
   s" fit " {: s:str :}
   4 0 ?do
      i BYTE@ s STR:DATA i + c@ <> if false unloop exit then
   loop true ;

\ The value of a lowercase hex digit.
: NIBBLE ( n -- n )
   dup [char] a >= if [char] a - 10 + else [char] 0 - then ;

\ Byte k of the hex digits after "fit ".
: HEX-BYTE ( n -- u8 )
   {: k:n :}
   k 2 * 4 + BYTE@ NIBBLE 4 lshift  k 2 * 5 + BYTE@ NIBBLE or >U8 ;

\ The matrix into VIEW, then the plane and casters' box into PLANE.
: FIT-READ ( -- )
   64 0 ?do i HEX-BYTE VIEW i + c! loop
   40 0 ?do i 64 + HEX-BYTE PLANE i + c! loop ;

: IS? ( str -- bool )
   {: s:str :}
   2 EVENT@ s STR:LEN <> if false exit then
   s STR:LEN 0 ?do 1 EVENT@ i + >BYTES c@ s STR:DATA i + c@ <> if false unloop exit then loop
   true ;

: WARNED ( -- )
   2 s" warned" write drop ;

: DIE-255 ( -- )
   255 MALFORMED c!  2 MALFORMED 1 >str write drop
   s" boom" 1 die ;

: COMMAND ( -- )
   s" red" IS? if RED exit then
   s" blue" IS? if BLUE exit then
   s" zero" IS? if INSTANCE-BUF 0 DRAW exit then
   s" draw" IS? if SHOW exit then
   s" unmesh" IS? if UNMESH exit then
   s" metal" IS? if METAL exit then
   s" occlude" IS? if OCCLUDE exit then
   s" edges" IS? if EDGES exit then
   s" many" IS? if MANY exit then
   s" key" IS? if KEYED exit then
   s" flush" IS? if FLUSH exit then
   s" tilt" IS? if TILT exit then
   s" pick" IS? if PICKS exit then
   s" nearer" IS? if NEARER exit then
   s" seam" IS? if SEAM exit then
   s" labels" IS? if LABELLED exit then
   s" labels-none" IS? if 19 0 0 0 RECORD exit then
   s" still" IS? if HELD-NONE SHOWN ! exit then
   s" settled" IS? if 22 1 0 0 RECORD exit then
   s" shown" IS? if 22 1 7 0 RECORD exit then
   s" fault" IS? if 22 1 7 1 RECORD exit then
   s" rest" IS? if REPAINT 22 1 0 0 RECORD exit then
   s" blue-rest" IS? if BLUE 22 1 3 0 RECORD exit then
   s" busy" IS? if 22 0 0 0 RECORD exit then
   s" window" IS? if WINDOW exit then
   s" section" IS? if SECTION! 20 SECTION BYTES>N 20 0 RECORD REPAINT exit then
   s" section-none" IS? if 20 0 0 0 RECORD REPAINT exit then
   FIT? if FIT-READ FIT 0 GROUND exit then

   s" broken" IS? if s" <svg>" SVG exit then
   s" on" IS? if 9 1 0 0 RECORD exit then
   s" off" IS? if 9 0 0 0 RECORD exit then
   s" text" IS? if
      s" still here" {: s:str :}
      3 s STR:DATA BYTES>N s STR:LEN 0 RECORD exit
   then
   s" warn" IS? if WARNED exit then
   s" warn-throw" IS? if WARNED 93 throw then
   s" die" IS? if WARNED s" " 1 die then
   s" die-255" IS? if DIE-255 then
   s" tree" IS? if
      s\" {\"count\":0,\"first\":0,\"entries\":[]}" {: s:str :}
      5 s STR:DATA BYTES>N s STR:LEN -1 RECORD exit
   then
   s" shelf" IS? if CLOSED exit then
   s" bar" IS? if false BAR exit then
   s" bar-on" IS? if true BAR exit then
   s" bar-none" IS? if s" []" {: s:str :} 18 s STR:DATA BYTES>N s STR:LEN 0 RECORD exit then
   s" fetch" IS? if
      s" slow" {: s:str :} 1 s STR:DATA BYTES>N s STR:LEN 0 RECORD exit
   then
   s" empty" IS? if 8 0 0 0 RECORD exit then
   s" negative" IS? if 8 0 -1 0 RECORD exit then
   s" outside" IS? if 8 -1 1 0 RECORD exit then
   s" past" IS? if 8 $7FFFFFFFFFFFFFFF 1 0 RECORD exit then
   s" svg-reserved" IS? if 8 0 1 1 RECORD exit then
   s" flag" IS? if 9 2 0 0 RECORD exit then
   s" negative-flag" IS? if 9 -1 0 0 RECORD exit then
   s" input-b" IS? if 9 1 1 0 RECORD exit then
   s" input-c" IS? if 9 0 0 1 RECORD exit then
   s" settled-a" IS? if 22 2 0 0 RECORD exit then
   s" settled-b" IS? if 22 0 7 0 RECORD exit then
   s" settled-negative" IS? if 22 1 -1 0 RECORD exit then
   s" settled-c" IS? if 22 1 0 2 RECORD exit then
   s" settled-busy-c" IS? if 22 0 0 1 RECORD exit then
   s" ground" IS? if DOWN-FIT 0 GROUND exit then
   s" ground-none" IS? if 17 0 0 0 RECORD exit then
   s" ground-c" IS? if DOWN-FIT 1 GROUND exit then
   s" ground-b" IS? if DOWN-FIT drop 12 0 GROUND exit then
   s" ground-outside" IS? if 17 -1 40 0 RECORD exit then
   \ A fitted record whose nz is NaN.
   s" ground-nan" IS?
   if DOWN-FIT $7FC00000 FITTED 8 + U32! 0 GROUND exit then ;

: ECHO ( str -- )
   ECHOED ECHO-RECORD ;

: SCROLLED ( -- )
   s" scrolled" NAMED
   32 CHAR+ 1 EVENT@ DIGITS  32 CHAR+ 2 EVENT@ DIGITS  ECHO-RECORD ;

: ONES ( -- n )
   0  2 EVENT@ 0 ?do i BYTE@ + loop ;

: SUMMARY ( -- )
   s" occluded " NAMED  4095 BYTE@ BYTE,  4096 BYTE@ BYTE,
   32 CHAR+  ONES DIGITS ;

: OCCLUDED ( -- )
   4 EVENT@ 9 = if SUMMARY else s" occluded " ECHOED then
   32 CHAR+  4 EVENT@ DIGITS  ECHO-RECORD ;

: SIGNED ( n -- )
   dup 0< if [char] - CHAR+ negate then DIGITS ;

: PICKED ( -- )
   s" picked" NAMED
   5 1 do 32 CHAR+ i EVENT@ SIGNED loop
   ECHO-RECORD ;

: DISPATCH ( -- )
   0 EVENT@ 0 = if
      0 EVENT BYTES>N TURN-REVISION:PROTOCOL 0 RECORD
      9 0 0 0 RECORD
      RED exit
   then
   0 EVENT@ 4 = if COMMAND exit then
   0 EVENT@ 9 = if REPAINT exit then
   0 EVENT@ 10 = if
      1 EVENT@ 2 = if
         2 EVENT@ 1 = if OPENED then
         2 EVENT@ 2 = if s" closed" SAID CLOSED then
      then exit
   then
   0 EVENT@ 11 = if s" load " ECHO exit then
   0 EVENT@ 12 = if s" focus " ECHO exit then
   0 EVENT@ 13 = if s" highlight " ECHO exit then
   0 EVENT@ 18 = if PICKED exit then
   0 EVENT@ 19 = if OCCLUDED exit then
   0 EVENT@ 20 = if LIGHT! exit then
   0 EVENT@ 23 = if SCROLLED then ;

public

: TURN ( -- )
   [: DISPATCH ;] HANDLE ;

;using
;package

: MAIN ( -- ) DISPLAY:TURN ;
