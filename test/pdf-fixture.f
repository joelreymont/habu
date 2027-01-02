\ Ordinary PDF generator. The fixture writer computes its offsets from the
\ bytes it emits; it neither calls nor depends on the PDF reader. The caller
\ owns its arena. All page and object identities are known before reading.
require src/lib/arena.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/property.f
require src/lib/zlib.f
require src/lib/le.f
require src/lib/be.f

package PDF-FIXTURE
private
: +$ ( str ^VEC:vector<u8> -- ) VEC:APPEND ;
: NUMBER+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n FMT:INT$ v +$ ;
: PAD+ ( n n ^VEC:vector<u8> -- )
   {: n:n width:n v:^ :} n FMT:INT$ {: digits:str :}
   width digits STR:LEN - 0 ?do 48 v VEC:PUSH c! loop digits v +$ ;
: REF+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n v NUMBER+ s"  0 R" v +$ ;
: OBJ+ ( n ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: num:n v:^ offsets:^ :}
   v VEC:COUNT offsets num VEC:AT ! num v NUMBER+ S\"  0 obj\n" v +$ ;
: CATALOG+ ( ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: v:^ offsets:^ :} 1 v offsets OBJ+
   S\" << /Type /Catalog /Pages 2 0 R >>\nendobj\n" v +$ ;
: PAGES+ ( ^VEC:vector<u8> ^VEC:vector<n> n -- )
   {: v:^ offsets:^ pages:n :} 2 v offsets OBJ+
   s" << /Type /Pages /Count " v +$ pages v NUMBER+ s"  /Kids [ " v +$
   pages 0 ?do i 3 + v REF+ s"  " v +$ loop S\" ] >>\nendobj\n" v +$ ;
: PAGE+ ( ^VEC:vector<u8> ^VEC:vector<n> n -- )
   {: v:^ offsets:^ num:n :} num v offsets OBJ+
   s" << /Type /Page /Parent 2 0 R /Resources << >> /MediaBox [0 0 " v +$
   1 800 PROP:BETWEEN v NUMBER+ s"  " v +$ 1 800 PROP:BETWEEN v NUMBER+
   S\" ] >>\nendobj\n" v +$ ;
: ROW+ ( ^VEC:vector<u8> ^VEC:vector<n> n -- )
   {: v:^ offsets:^ id:n :} id v NUMBER+ S\"  1\n" v +$
   id 0= if S\" 0000000000 65535 f \n" v +$ exit then
   offsets id VEC:AT @ 10 v PAD+ S\"  00000 n \n" v +$ ;

public
\ Standalone classic PDF: 1..N are consecutive objects, catalog 1,
\ Pages 2, blank Page objects 3..N, with independently varied media boxes.
\ Vary physical object order independently from subsection order.
: DOCUMENT ( ^ARENA:arena -- ^VEC:vector<u8> n )
   {: a:^ :} 1 8 PROP:BETWEEN {: pages:n :} pages 2 + {: count:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   a ARENA:ALLOCATOR count 1+ [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$
   0 1 PROP:BETWEEN 0= if
      v offsets CATALOG+ v offsets pages PAGES+
      pages 0 ?do v offsets i 3 + PAGE+ loop
   else pages 0 ?do v offsets count i - PAGE+ loop v offsets pages PAGES+ v offsets CATALOG+ then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   0 1 PROP:BETWEEN 0= if count 1+ 0 ?do v offsets i ROW+ loop
   else count 1+ 0 ?do v offsets count i - ROW+ loop then
   s" trailer" v +$ S\" \n<< /Size " v +$ count 1+ v NUMBER+
   S\"  /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$
   v pages ;
\ Same Page object repeated within its own Pages node. Distinct objects are
\ deliberately allowed to have identical geometry; their identity is not a
\ content hash.
: REPEATED-DOCUMENT ( n ^ARENA:arena -- ^VEC:vector<u8> )
   {: declared:n a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 6 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+
   2 v offsets OBJ+
   s" << /Type /Pages /Count " v +$ declared v NUMBER+
   S\"  /Kids [3 0 R 4 0 R 3 0 R 5 0 R 4 0 R] /MediaBox [0 0 200 200] /Resources << >> >>\nendobj\n" v +$
   6 3 ?do i v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R >>\nendobj\n" v +$ loop
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   6 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 6 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+
   S\" \n%%EOF\n" v +$ v ;
private
: PAIR+ ( ^VEC:vector<u8> ^VEC:vector<n> n -- )
   {: v:^ offsets:^ second:n :} 2 v offsets OBJ+
   s" << /Type /Pages /Count 2 /Resources 6 0 R /Kids [ 3 0 R " v +$
   second v REF+ S\"  ] >>\nendobj\n" v +$ ;
: WIDTH+ ( ^VEC:vector<u8> ^VEC:vector<n> n n -- )
   {: v:^ offsets:^ num:n width:n :} num v offsets OBJ+
   s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 " v +$ width v NUMBER+
   S\"  300] >>\nendobj\n" v +$ ;
: SHARED+ ( ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: v:^ offsets:^ :} 6 v offsets OBJ+ S\" << >>\nendobj\n" v +$ ;
: FREE+ ( ^VEC:vector<u8> n n n -- )
   {: v:^ id:n next:n gen:n :}
   id v NUMBER+ S\"  1\n" v +$ next 10 v PAD+ 32 v VEC:PUSH c!
   gen 5 v PAD+ S\"  f \n" v +$ ;
: TRAILER+ ( ^VEC:vector<u8> n n -- )
   {: v:^ cross:n prev:n :} S\" trailer\n<< /Size 7 /Root 1 0 R" v +$
   prev 0 >= if s"  /Prev " v +$ prev v NUMBER+ then
   S\"  >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ ;
: OPEN+ ( ^ARENA:arena -- ^VEC:vector<u8> ^VEC:vector<n> )
   {: a:^ :} a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   a ARENA:ALLOCATOR 7 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets ;
: BASE+ ( ^ARENA:arena n -- ^VEC:vector<u8> ^VEC:vector<n> n )
   {: a:^ width:n :} a OPEN+ {: v:^ offsets:^ :}
   v offsets CATALOG+ v offsets 4 PAIR+ v offsets 3 width WIDTH+
   v offsets 4 400 WIDTH+ v offsets SHARED+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   v 0 5 65535 FREE+ 5 1 ?do v offsets i ROW+ loop
   v 5 0 0 FREE+ v offsets 6 ROW+ v cross -1 TRAILER+ v offsets cross ;
: FINAL+ ( ^ARENA:arena n -- ^VEC:vector<u8> )
   {: a:^ width:n :} a OPEN+ {: v:^ offsets:^ :}
   v offsets CATALOG+ v offsets 5 PAIR+ v offsets 3 width WIDTH+
   v offsets 5 500 WIDTH+ v offsets SHARED+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   v 0 4 65535 FREE+ 4 1 ?do v offsets i ROW+ loop
   v 4 0 1 FREE+ v offsets 5 ROW+ v offsets 6 ROW+
   v cross -1 TRAILER+ v ;

public
\ A base PDF and a normal appended update; the other returned file is the
\ independently authored fresh document of the same final logical state.
: REVISED ( ^ARENA:arena -- ^VEC:vector<u8> ^VEC:vector<u8> n )
   {: a:^ :} 1 800 PROP:BETWEEN {: width:n :}
   1 4 PROP:BETWEEN {: revisions:n :}
   a width revisions + BASE+ {: v:^ offsets:^ prev:n :}
   v offsets 5 PAIR+ v offsets 3 width revisions + 1- WIDTH+ v offsets 5 500 WIDTH+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   v 0 4 65535 FREE+ v offsets 2 ROW+ v offsets 3 ROW+
   v 4 0 1 FREE+ v offsets 5 ROW+ v cross prev TRAILER+
   cross revisions 1 ?do {: prior:n :}
      v offsets 3 width revisions + 1- i - WIDTH+
      v VEC:COUNT {: here:n :} S\" xref\n" v +$ v offsets 3 ROW+ v here prior TRAILER+ here
   loop drop
   v a width FINAL+ width ;
private
\ The newest section stands first and its Prev gives the offset old, with
\ the objects between them; the older one's Prev, where cyclic, leads back.
: LINEAR+ ( ^VEC:vector<u8> ^VEC:vector<n> n n bool -- n )
   {: v:^ offsets:^ width:n old:n cyclic:bool :} v 0 VEC:RESIZE-N S\" %PDF-1.4\n" v +$
   v VEC:COUNT {: first:n :} S\" xref\n" v +$ 4 1 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 7 /Root 1 0 R /Prev " v +$ old 10 v PAD+ S\"  >>\nstartxref\n0\n%%EOF\n" v +$
   v offsets CATALOG+ v offsets 5 PAIR+ v offsets 3 width WIDTH+
   v offsets 5 500 WIDTH+ v offsets SHARED+
   v VEC:COUNT {: main:n :} S\" xref\n" v +$
   v 0 4 65535 FREE+ v 4 0 1 FREE+ v offsets 5 ROW+ v offsets 6 ROW+
   v first cyclic if first else -1 then TRAILER+ main ;
public
\ A linearized file, and the ordinary one of the same state. Its offsets
\ have one width, so the second writing finds them where the first did.
: LINEARIZED ( ^ARENA:arena bool -- ^VEC:vector<u8> ^VEC:vector<u8> n )
   {: a:^ cyclic:bool :} 1 800 PROP:BETWEEN {: width:n :}
   a OPEN+ {: v:^ offsets:^ :}
   v offsets width  v offsets width 0 cyclic LINEAR+  cyclic LINEAR+ drop
   v a width FINAL+ width ;
private
: BYTE+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n 255 and >U8 v VEC:PUSH c! ;
: BE+ ( n n ^VEC:vector<u8> -- )
   {: n:n width:n v:^ :} width 0 ?do n width i - 1- 8 * rshift v BYTE+ loop ;
: XROW+ ( ^VEC:vector<u8> ^VEC:vector<n> n bool -- )
   {: rows:^ offsets:^ id:n omitted:bool :}
   omitted 0= if id 0= if 0 else 1 then rows BYTE+ then
   offsets id VEC:AT @ 4 rows BE+ id 0= if 65535 else 0 then 2 rows BE+ ;
: UP+ ( ^VEC:vector<u8> n ^VEC:vector<u8> -- )
   {: rows:^ columns:n out:^ :}
   rows VEC:COUNT columns / 0 ?do i {: row:n :}
      2 out BYTE+ columns 0 ?do
         rows row columns * i + VEC:AT c@ {: byte:n :}
         row 0= if 0 else rows row 1- columns * i + VEC:AT c@ then
         byte swap - out BYTE+
      loop
   loop ;
: ENCODE ( ^VEC:vector<u8> n n ^ARENA:arena -- str )
   {: rows:^ mode:n columns:n a:^ :}
   mode 0= if rows VEC:BYTES exit then
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: packed:^ :}
   mode 2 = if a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: predicted:^ :}
      rows columns predicted UP+ predicted VEC:BYTES
   else rows VEC:BYTES then packed ZLIB:DEFLATE-FRAMED packed VEC:BYTES ;

public
\ Complete, ordinary PDF with a cross-reference stream. Choose framing
\ independently of physical object order. The logical tree agrees with
\ DOCUMENT, with all page objects again numbered from 3.
: STREAM-DOCUMENT ( ^ARENA:arena -- ^VEC:vector<u8> n )
   {: a:^ :} 1 8 PROP:BETWEEN {: pages:n :} pages 3 + {: last:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   a ARENA:ALLOCATOR last 1+ [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.5\n" v +$
   0 1 PROP:BETWEEN 0= if v offsets CATALOG+ v offsets pages PAGES+ pages 0 ?do v offsets i 3 + PAGE+ loop
   else pages 0 ?do v offsets last 1- i - PAGE+ loop v offsets pages PAGES+ v offsets CATALOG+ then
   v VEC:COUNT {: cross:n :} last v offsets OBJ+
   0 1 PROP:BETWEEN 0<> {: omitted:bool :} omitted if 1 else 0 then {: first:n :}
   omitted if 6 else 7 then {: columns:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: rows:^ :}
   last 1+ first ?do rows offsets i omitted XROW+ loop
   0 2 PROP:BETWEEN {: mode:n :} rows mode columns a ENCODE {: encoded:str :}
   s" << /Type /XRef /Size " v +$ last 1+ v NUMBER+ s"  /Root 1 0 R /W [ " v +$
   omitted if s" 0 4 2" else s" 1 4 2" then v +$ s" ] /Index [ 0 0 " v +$
   first v NUMBER+ s"  " v +$ last 1+ first - v NUMBER+ s" ] /Length " v +$ encoded STR:LEN v NUMBER+
   mode 0<> if s"  /Filter /FlateDecode" v +$ then
   mode 2 = if s"  /DecodeParms << /Predictor 12 /Columns " v +$ columns v NUMBER+ s"  >>" v +$ then
   S\"  >>\nstream\n" v +$ encoded v +$ S\" \nendstream\nendobj\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$
   v pages ;
private
: OBJECT-STREAM+ ( ^VEC:vector<u8> ^VEC:vector<n> ^ARENA:arena -- )
   {: v:^ offsets:^ a:^ :}
   5 v offsets OBJ+ s" 4 0 << /Producer (Habu) >>" {: plain:str :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: packed:^ :}
   plain packed ZLIB:DEFLATE-FRAMED packed VEC:BYTES {: encoded:str :}
   s" << /Type /ObjStm /N 1 /First 4 /Filter /FlateDecode /Length " v +$
   encoded STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ encoded v +$ S\" \nendstream\nendobj\n" v +$ ;
: COMPRESSED-ROW+ ( ^VEC:vector<u8> -- )
   {: rows:^ :} 2 rows BYTE+ 5 4 rows BE+ 0 2 rows BE+ ;

public
\ Equivalent ordinary hybrid and pure cross-reference streams. The table
\ declares object 4 free for old readers; the supplemental stream maps its
\ metadata dictionary to compressed object stream 5, ordinal zero.
: COMPRESSED-DOCUMENT ( ^ARENA:arena bool -- ^VEC:vector<u8> )
   {: a:^ hybrid:bool :} a OPEN+ {: v:^ offsets:^ :}
   v VEC:BYTES STR:DATA 7 + 53 swap c! \ PDF 1.5, same byte length
   v offsets CATALOG+ v offsets 1 PAGES+ v offsets 3 PAGE+ v offsets a OBJECT-STREAM+
   v VEC:COUNT {: cross:n :} 6 v offsets OBJ+
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: rows:^ :}
   hybrid if rows COMPRESSED-ROW+ else 7 0 ?do i 4 = if rows COMPRESSED-ROW+ else rows offsets i false XROW+ then loop then
   s" << /Type /XRef /Size 7 /Root 1 0 R /Info 4 0 R /W [1 4 2] /Index " v +$
   hybrid if s" [4 1]" else s" [0 7]" then v +$ s"  /Length " v +$ rows VEC:COUNT v NUMBER+
   S\"  >>\nstream\n" v +$ rows VEC:BYTES v +$ S\" \nendstream\nendobj\n" v +$
   hybrid if v VEC:COUNT {: table:n :} S\" xref\n" v +$
      v 0 4 65535 FREE+ 4 1 ?do v offsets i ROW+ loop v 4 0 0 FREE+ v offsets 5 ROW+ v offsets 6 ROW+
      s" trailer" v +$ S\" \n<< /Size 7 /Root 1 0 R /XRefStm " v +$ cross v NUMBER+ S\"  >>\nstartxref\n" v +$ table v NUMBER+
   else S\" startxref\n" v +$ cross v NUMBER+ then S\" \n%%EOF\n" v +$ v ;
private
: OBJECT-TEXT+ ( n n ^VEC:vector<u8> -- )
   {: id:n marker:n v:^ :}
   id 1 = if s" << /Type /Catalog /Pages 2 0 R >>" v +$ exit then
   id 2 = if s" << /Type /Pages /Count 1 /Kids [3 0 R] >>" v +$ exit then
   s" << /Producer (Habu) /Marker " v +$ marker v NUMBER+ s"  /Note (" v +$
   marker 17 mod 0= if 40000 else marker 64 mod then 0 ?do 120 v VEC:PUSH c! loop
   s" ) >>" v +$ ;
: MULTI-ROW+ ( ^VEC:vector<n> ^VEC:vector<n> ^VEC:vector<u8> n -- )
   {: offsets:^ ordinals:^ rows:^ id:n :}
   id 1 = id 2 = or id 4 = or if
      2 rows BYTE+ 5 4 rows BE+ ordinals id VEC:AT @ 2 rows BE+
   else rows offsets id false XROW+ then ;
\ The cross-reference stream, object 6, over the catalog, root and object 4
\ in object stream 5.
: MULTI-END+ ( ^VEC:vector<u8> ^VEC:vector<n> ^VEC:vector<n> ^ARENA:arena -- )
   {: v:^ offsets:^ ordinals:^ a:^ :}
   v VEC:COUNT {: cross:n :} 6 v offsets OBJ+
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: rows:^ :}
   7 0 ?do offsets ordinals rows i MULTI-ROW+ loop
   s" << /Type /XRef /Size 7 /Root 1 0 R /Info 4 0 R /W [1 4 2] /Length " v +$
   rows VEC:COUNT v NUMBER+ S\"  >>\nstream\n" v +$ rows VEC:BYTES v +$
   S\" \nendstream\nendobj\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ ;
public
\ Catalog, page-tree root and metadata in a single object stream, in a
\ generated order independent of object number; body offsets are authored.
\ Raw and zlib-framed streams use the same expected logical graph.
: MULTI-OBJECT-DOCUMENT ( ^ARENA:arena -- ^VEC:vector<u8> n )
   {: a:^ :} 1 1000000 PROP:BETWEEN {: marker:n :}
   a OPEN+ {: v:^ offsets:^ :}
   v VEC:BYTES STR:DATA 7 + 53 swap c!
   v offsets 3 PAGE+
   a ARENA:ALLOCATOR 7 [type] n VEC:NEW-N {: ordinals:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: header:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: body:^ :}
   0 2 PROP:BETWEEN {: start:n :} 0 1 PROP:BETWEEN 0<> if 1 else 2 then {: step:n :}
   3 0 ?do
      start i step * + 3 mod 1+ dup 3 = if drop 4 then {: id:n :}
      i ordinals id VEC:AT ! id header NUMBER+ s"  " header +$
      body VEC:COUNT header NUMBER+ s"  " header +$
      id marker body OBJECT-TEXT+ s"  " body +$
   loop
   header VEC:COUNT {: first:n :} body VEC:BYTES header +$
   0 1 PROP:BETWEEN {: mode:n :} header mode 0 a ENCODE {: encoded:str :}
   5 v offsets OBJ+
   s" << /Type /ObjStm /N 3 /First " v +$ first v NUMBER+
   s"  /Length " v +$ encoded STR:LEN v NUMBER+
   mode 1 = if s"  /Filter /FlateDecode" v +$ then
   S\"  >>\nstream\n" v +$ encoded v +$ S\" \nendstream\nendobj\n" v +$
   v offsets ordinals a MULTI-END+
   v marker ;
\ Catalog, page-tree root and a number in a Flate object stream, each key of
\ whose dictionary is written in place. The count is its encoded length.
: OBJECT-STREAM-DOCUMENT ( ^ARENA:arena -- ^VEC:vector<u8> n )
   {: a:^ :} a OPEN+ {: v:^ offsets:^ :}
   v VEC:BYTES STR:DATA 7 + 53 swap c! v offsets 3 200 WIDTH+
   a ARENA:ALLOCATOR 7 [type] n VEC:NEW-N {: ordinals:^ :}
   1 ordinals 2 VEC:AT ! 2 ordinals 4 VEC:AT !
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: plain:^ :}
   s" 1 0 2 34 4 76 << /Type /Catalog /Pages 2 0 R >> << /Type /Pages /Count 1 /Kids [3 0 R] >> 7" plain +$
   plain 1 0 a ENCODE {: encoded:str :}
   5 v offsets OBJ+
   s" << /Type /ObjStm /N 3 /First 14 /Filter [/FlateDecode] /DecodeParms [<< /Predictor 1 >>] /Length " v +$
   encoded STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ encoded v +$ S\" \nendstream\nendobj\n" v +$
   v offsets ordinals a MULTI-END+ v encoded STR:LEN ;
private
: BRANCH+ ( ^VEC:vector<u8> ^VEC:vector<n> n n n -- )
   {: v:^ offsets:^ id:n first:n count:n :}
   id v offsets OBJ+ s" << /Type /Pages /Parent 2 0 R /Count " v +$ count v NUMBER+
   id 3 = if s"  /MediaBox [0 0 500 700] /Rotate 0" v +$
   else s"  /CropBox [0 0 400 600]" v +$ then
   s"  /Kids [" v +$ count 0 ?do s"  " v +$ first i + v REF+ loop
   S\"  ] >>\nendobj\n" v +$ ;
: INHERITED-PAGE+ ( ^VEC:vector<u8> ^VEC:vector<n> n n -- )
   {: v:^ offsets:^ id:n parent:n :}
   id v offsets OBJ+ s" << /Type /Page /Parent " v +$ parent v REF+
   id 2 mod 0= if s"  /Res#6furces << >>" v +$ else s"  /Resources null" v +$ then
   S\"  >>\nendobj\n" v +$ ;
public
\ A two-level page tree with inheritance and independent physical order.
\ Root and branch defaults differ, some leaves override shared resources.
: NESTED-DOCUMENT ( ^ARENA:arena -- ^VEC:vector<u8> n n )
   {: a:^ :} 1 6 PROP:BETWEEN {: left:n :} 1 6 PROP:BETWEEN {: right:n :}
   left right + {: pages:n :} pages 4 + {: last:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   a ARENA:ALLOCATOR last 1+ [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$
   0 1 PROP:BETWEEN 0= if
      pages 0 ?do i 5 + v offsets rot i left < if 3 else 4 then INHERITED-PAGE+ loop
   else pages 0 ?do v offsets last i - dup left 5 + < if 3 else 4 then INHERITED-PAGE+ loop then
   v offsets 3 5 left BRANCH+ v offsets 4 left 5 + right BRANCH+
   2 v offsets OBJ+ s" << /Type /P#61ges /Count " v +$ pages v NUMBER+
   S\"  /Kids [3 0 R 4 0 R] /Resources << /ProcSet [/PDF] >> /MediaBox [0 0 600 800] /Rotate 90 >>\nendobj\n" v +$
   1 v offsets OBJ+ S\" << /Type /C#61talog /P#61ges 2 0 R >>\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   last 1+ 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ last 1+ v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$
   cross v NUMBER+ S\" \n%%EOF\n" v +$ v left right ;
private
: CONTENT+ ( str n n ^VEC:vector<u8> ^VEC:vector<n> ^ARENA:arena -- )
   {: raw:str id:n mode:n v:^ offsets:^ a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: compressed:^ :}
   mode 1 and 0<> if raw compressed ZLIB:DEFLATE-FRAMED compressed VEC:BYTES else raw then {: bytes:str :}
   id v offsets OBJ+ s" << /Length " v +$
   mode 2 and 0<> if id 2 + v REF+ else bytes STR:LEN v NUMBER+ then
   mode 1 and 0<> if
      mode 4 and 0<> if s"  /Filter [/FlateDecode] /DecodeParms [null]" else s"  /Filter /FlateDecode /DecodeParms << /Predictor 1 >>" then v +$
   then
   S\"  >>\nstream\n" v +$ bytes v +$ S\" \nendstream\nendobj\n" v +$
   id 2 + v offsets OBJ+ bytes STR:LEN v NUMBER+ S\" \nendobj\n" v +$ ;
public
\ Independent two-stream page author. The expected bytes are supplied by the
\ property and never queried from the encoded file. Both lengths may be
\ references, while stream filters and array order vary independently.
: CONTENT-DOCUMENT ( str str n n n ^ARENA:arena -- ^VEC:vector<u8> )
   {: first:str second:str form:n m1:n m2:n a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   a ARENA:ALLOCATOR 9 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << >> /Contents " v +$
   form 0= if s" 4 0 R" else form 1 = if s" [4 0 R 5 0 R]" else s" 8 0 R" then then v +$
   S\"  >>\nendobj\n" v +$
   second 5 m2 v offsets a CONTENT+ first 4 m1 v offsets a CONTENT+
   8 v offsets OBJ+ S\" [4 0 R 5 0 R]\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   9 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 9 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;

public
: FONT-DOCUMENT-IN ( str str str str n n ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str cmap:str font:str child:str mode:n form:n a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 14 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+
   s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources " v +$
   form 0= if s" << /Font << /F1 8 0 R >> >>" else s" 13 0 R" then v +$
   S\"  /Contents 4 0 R >>\nendobj\n" v +$
   s" " 5 0 v offsets a CONTENT+ body 4 mode v offsets a CONTENT+
   8 v offsets OBJ+
   font v +$
   cmap STR:LEN 0= if s" /Encoding /WinAnsiEncoding" else s" /ToUnicode 10 0 R" then v +$
   S\"  >>\nendobj\n" v +$
   9 v offsets OBJ+ child v +$ S\" \nendobj\n" v +$
   cmap 10 mode v offsets a CONTENT+
   11 v offsets OBJ+ S\" null\nendobj\n" v +$
   13 v offsets OBJ+ S\" << /Font << /F1 8 0 R >> >>\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   14 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 14 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;

: FONT-DOCUMENT ( str str n n ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str map:str mode:n form:n a:^ :}
   body map s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 67 /Widths 9 0 R "
   s" [500 600 700]" mode form a FONT-DOCUMENT-IN ;
: CID-DOCUMENT ( str str n n ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str map:str mode:n form:n a:^ :}
   body map s" << /Type /Font /Subtype /Type0 /BaseFont /Example /Encoding /Identity-H /DescendantFonts [9 0 R] "
   s" << /Type /Font /Subtype /CIDFontType2 /DW 900 /W [10 12 700 1 [500 600]] >>" mode form a FONT-DOCUMENT-IN ;

\ A real embedded CIDFontType2. The mapping stream may be omitted, named
\ Identity, plain, or Flate-compressed, independent of the ToUnicode CMap.
\ A nonembedded built-in PDF font. The caller supplies the exact dictionary,
\ including any encoding or width override; no inherited fixture policy.
: STANDARD-RESOURCES ( str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str dict:str resources:str a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: v:^ :} al 9 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> " v +$
   resources v +$ S\"  >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ dict v +$ S\" \nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   9 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 9 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: STANDARD-DOCUMENT ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str dict:str a:^ :} body dict s" " a STANDARD-RESOURCES ;
private
: MAP-OBJECT+ ( str str n ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: body:str fields:str id:n v:^ offsets:^ :}
   id v offsets OBJ+ s" << " v +$ fields v +$ s"  /Length " v +$
   body STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ body v +$ S\" \nendstream\nendobj\n" v +$ ;
: CID-GEOMETRY-MAPS ( str str str n str str str str str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str mode:n image:str dict:str mask:str maskdict:str encoding:str unicode:str widths:str base-encoding:str base-unicode:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   base-encoding STR:LEN base-unicode STR:LEN or 0<> if 21 else 19 then {: objects:n :}
   a ARENA:ALLOCATOR objects [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >>" v +$
   dict STR:LEN 0<> if s"  /XObject << /Im 16 0 R /Fm 17 0 R >>" v +$ then
   S\"  >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ s" << /Type /Font /Subtype /Type0 /BaseFont /Example /Encoding " v +$
   encoding STR:LEN 0= if s" /Identity-H" else s" 12 0 R" then v +$
   S\"  /DescendantFonts [9 0 R] /ToUnicode 10 0 R >>\nendobj\n" v +$
   9 v offsets OBJ+ s" << /Type /Font /Subtype /CIDFontType2 /BaseFont /Example /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> /DW 500 /FontDescriptor 11 0 R" v +$
   widths v +$
   mode 1 = if s"  /CIDToGIDMap /Identity" v +$ then
   mode 2 >= if s"  /CIDToGIDMap 15 0 R" v +$ then
   S\"  >>\nendobj\n" v +$
   base-unicode STR:LEN 0<> if
      unicode s" /UseCMap 20 0 R" 10 v offsets MAP-OBJECT+
      base-unicode s" /CMapName /BaseUnicode" 20 v offsets MAP-OBJECT+
   else unicode STR:LEN 0<> if unicode else
      gids STR:LEN 8 = if s" 1 begincodespacerange <0000><FFFF> endcodespacerange 3 beginbfchar <0001><0041> <0002><002E> <0003><0020> endbfchar"
      else s" 1 begincodespacerange <0000><FFFF> endcodespacerange 1 beginbfchar <0001><0041> endbfchar" then then 10 0 v offsets a CONTENT+ then
   encoding STR:LEN 0<> if
      12 v offsets OBJ+ s" << /Type /CMap /CMapName /MixedEncoding /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> " v +$
      base-encoding STR:LEN 0<> if s" /UseCMap 19 0 R " v +$ then s" /Length " v +$
      encoding STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ encoding v +$ S\" \nendstream\nendobj\n" v +$
   then
   base-encoding STR:LEN 0<> if base-encoding s" /Type /CMap /CMapName /BaseEncoding /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >>" 19 v offsets MAP-OBJECT+ then
   11 v offsets OBJ+ S\" << /Type /FontDescriptor /FontName /Example /Flags 4 /FontBBox [-1000 -1000 2000 2000] /ItalicAngle 0 /Ascent 750 /Descent -250 /CapHeight 750 /StemV 80 /FontFile2 14 0 R >>\nendobj\n" v +$
   14 v offsets OBJ+ s" << /Length " v +$ font STR:LEN v NUMBER+
   s"  /Length1 " v +$ font STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ font v +$ S\" \nendstream\nendobj\n" v +$
   mode 2 >= if gids 15 mode 3 = if 1 else 0 then v offsets a CONTENT+ then
   dict STR:LEN 0<> if
      16 v offsets OBJ+ s" << /Type /XObject /Subtype /Image " v +$ dict v +$
      s"  /Length " v +$ image STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$
      image v +$ S\" \nendstream\nendobj\n" v +$
      17 v offsets OBJ+ S\" << /Type /XObject /Subtype /Form /BBox [0 0 100 100] /Resources << /XObject << /Im 16 0 R >> >> /Length 6 >>\nstream\n/Im Do\nendstream\nendobj\n" v +$
   then
   maskdict STR:LEN 0<> if
      18 v offsets OBJ+ s" << /Type /XObject /Subtype /Image " v +$ maskdict v +$
      s"  /Length " v +$ mask STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$
      mask v +$ S\" \nendstream\nendobj\n" v +$
   then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   objects 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ objects v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;

public
: CID-ENCODING-DOCUMENT ( str str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str encoding:str unicode:str widths:str a:^ :}
   body font gids 2 s" " s" " s" " s" " encoding unicode widths s" " s" " a CID-GEOMETRY-MAPS ;
: CID-INHERITED-DOCUMENT ( str str str str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str encoding:str unicode:str widths:str base-encoding:str base-unicode:str a:^ :}
   body font gids 2 s" " s" " s" " s" " encoding unicode widths base-encoding base-unicode a CID-GEOMETRY-MAPS ;
: CMAP-PAIR-DOCUMENT ( str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: base:str base-fields:str child:str child-fields:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :} a ARENA:ALLOCATOR 6 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+ v offsets 3 PAGE+
   base base-fields 4 v offsets MAP-OBJECT+ child child-fields 5 v offsets MAP-OBJECT+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 6 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 6 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: TYPE3-DOCUMENT ( str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str first:str second:str matrix:str bbox:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 12 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ s" << /Type /Font /Subtype /Type3 /Name /ToyType3 /FontMatrix " v +$ matrix v +$
   s" /FontBBox " v +$ bbox v +$ S\"  /FirstChar 65 /LastChar 66 /Widths [500 650] /Encoding << /Differences [65 /A /B] >> /CharProcs << /A 9 0 R /B 10 0 R >> /ToUnicode 11 0 R >>\nendobj\n" v +$
   first s" " 9 v offsets MAP-OBJECT+ second s" " 10 v offsets MAP-OBJECT+
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfrange <41><42><0041> endbfrange" s" " 11 v offsets MAP-OBJECT+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 12 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 12 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: CID-GEOMETRY-MASKED ( str str str n str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str mode:n image:str dict:str mask:str maskdict:str a:^ :}
   body font gids mode image dict mask maskdict s" " s" " s" " s" " s" " a CID-GEOMETRY-MAPS ;
: CID-GEOMETRY-PAINT ( str str str n str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str mode:n image:str dict:str a:^ :}
   body font gids mode image dict s" " s" " a CID-GEOMETRY-MASKED ;

: CID-GEOMETRY-CONTENT ( str str str n ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str gids:str mode:n a:^ :}
   body font gids mode s" " s" " a CID-GEOMETRY-PAINT ;

: CID-CFF-ENCODED ( str str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str subtype:str encoding:str compressed:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 15 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ s" << /Type /Font /Subtype /Type0 /BaseFont /Toy /Encoding " v +$
   encoding STR:LEN 0= if s" /Identity-H" else s" 12 0 R" then v +$
   S\"  /DescendantFonts [9 0 R] /ToUnicode 10 0 R >>\nendobj\n" v +$
   9 v offsets OBJ+ S\" << /Type /Font /Subtype /CIDFontType0 /BaseFont /Toy /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> /W [17 [500] 901 [700]] /FontDescriptor 11 0 R >>\nendobj\n" v +$
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0011><0041> <0385><0042> endbfchar" 10 0 v offsets a CONTENT+
   encoding STR:LEN 0<> if
      12 v offsets OBJ+ s" << /Type /CMap /CMapName /ToyMap /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> /Length " v +$
      encoding STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ encoding v +$ S\" \nendstream\nendobj\n" v +$ then
   11 v offsets OBJ+ S\" << /Type /FontDescriptor /FontName /Toy /Flags 4 /FontBBox [0 0 400 600] /ItalicAngle 0 /Ascent 600 /Descent 0 /CapHeight 600 /StemV 80 /FontFile3 14 0 R >>\nendobj\n" v +$
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: payload:^ :}
   compressed if font payload ZLIB:DEFLATE-FRAMED else font payload VEC:APPEND then
   14 v offsets OBJ+ s" << /Subtype " v +$ subtype v +$ s"  /Length " v +$ payload VEC:COUNT v NUMBER+
   compressed if s"  /Filter /FlateDecode" v +$ then S\"  >>\nstream\n" v +$ payload VEC:BYTES v +$ S\" \nendstream\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 15 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 15 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;

: CID-CFF-DOCUMENT ( str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str font:str subtype:str compressed:bool a:^ :}
   body font subtype s" " compressed a CID-CFF-ENCODED ;

: CID-GEOMETRY-DOCUMENT ( str str n ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str gids:str mode:n a:^ :}
   s" BT /F1 10 Tf <0001> Tj ET" font gids mode a CID-GEOMETRY-CONTENT ;

\ The display encoding and text extraction map intentionally disagree.
: EMBEDDED-FONT-DOCUMENT ( str n str str str bool str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str flags:n encoding:str body:str cmap:str compressed:bool type:str file:str fields:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 16 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ s" << /Type /Font /Subtype " v +$ type v +$ s"  /BaseFont /Example /FirstChar 0 /LastChar 255 /Widths [" v +$
   256 0 ?do s" 500 " v +$ loop
   s" ]" v +$ encoding STR:LEN 0<> if s"  /Encoding " v +$ encoding v +$ then s"  /FontDescriptor 11 0 R" v +$
   cmap STR:LEN 0<> if s"  /ToUnicode 10 0 R" v +$ then S\"  >>\nendobj\n" v +$
   cmap STR:LEN 0<> if cmap 10 0 v offsets a CONTENT+ then
   11 v offsets OBJ+ s" << /Type /FontDescriptor /FontName /Example /Flags " v +$ flags v NUMBER+
   s"  /FontBBox [-1000 -1000 2000 2000] /ItalicAngle 0 /Ascent 750 /Descent -250 /CapHeight 750 /StemV 80 " v +$ file v +$ S\"  14 0 R >>\nendobj\n" v +$
   compressed if a ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :} font packed ZLIB:DEFLATE-FRAMED packed VEC:BYTES else font then {: bytes:str :}
   14 v offsets OBJ+ s" << /Length " v +$ bytes STR:LEN v NUMBER+
   compressed if s"  /Filter /FlateDecode" v +$ then
   fields v +$ S\"  >>\nstream\n" v +$ bytes v +$ S\" \nendstream\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   16 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 16 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;

private
public
: SIMPLE-FONT-DOCUMENT ( str n str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str flags:n encoding:str body:str cmap:str compressed:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: fields:^ :}
   s"  /Length1 " fields +$ font STR:LEN fields NUMBER+
   font flags encoding body cmap compressed s" /TrueType" s" /FontFile2" fields VEC:BYTES a EMBEDDED-FONT-DOCUMENT ;
: CUSTOM-ENCODING ( str ^ARENA:arena -- str )
   {: clear:str a:^ :} s" /Encoding StandardEncoding def" {: before:str :}
   clear before STR:FIND-SUB MATCH option none OF -1 throw ENDOF some OF IDX>N ENDOF ;MATCH {: at:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   clear 0 at STR:SLICE out VEC:APPEND
   s" /Encoding 256 array 0 1 255 {1 index exch /.notdef put} for dup 65 /B put dup 66 /A put dup 67 /C put readonly def" out VEC:APPEND
   clear at before STR:LEN + clear STR:LEN at before STR:LEN + - STR:SLICE out VEC:APPEND out VEC:BYTES ;
: TYPE1-PARTS-IN ( str bool ^ARENA:arena -- str str )
   {: pfb:str custom:bool a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: body:^ :} al VEC:NEW-BYTES {: fields:^ :}
   0 3 0 ?do {: at:n :}
      pfb STR:LEN at - 6 < if -1 throw then
      pfb STR:DATA at + c@ 128 <> pfb STR:DATA at 1+ + c@ i 1 = if 2 else 1 then <> or if -1 throw then
      pfb STR:DATA at 2 + + LE:U32@ {: len:n :}
      pfb at 6 + len STR:SLICE i 0= custom and if a CUSTOM-ENCODING then {: part:str :}
      part body VEC:APPEND
      s"  /Length" fields +$ i 1+ fields NUMBER+ S\" \x20" fields +$ part STR:LEN fields NUMBER+
      at 6 + len +
   loop {: end:n :}
   pfb end 2 STR:SLICE S\" \x80\x03" STR:= 0= if -1 throw then
   body VEC:BYTES fields VEC:BYTES ;
: TYPE1-PARTS ( str ^ARENA:arena -- str str ) {: pfb:str a:^ :} pfb false a TYPE1-PARTS-IN ;
: TYPE1-CUSTOM ( str ^ARENA:arena -- str str ) {: pfb:str a:^ :} pfb true a TYPE1-PARTS-IN ;
\ Adobe's Type 1 cipher, of a program's second part and of each glyph's strokes.
: CIPHER+ ( str n ^VEC:vector<u8> -- )
   {: clear:str key:n out:^ :}
   key clear STR:LEN 0 ?do {: r:n :}
      clear STR:DATA i + c@ r 8 rshift xor 255 and {: c:n :} c >U8 out VEC:PUSH c!
      c r + 52845 * 22719 + 65535 and
   loop drop ;
: STROKES+ ( str str ^VEC:vector<u8> -- )
   {: name:str strokes:str out:^ :}
   name out +$ strokes STR:LEN out NUMBER+ s"  RD " out +$ strokes 4330 out CIPHER+ S\" \x20ND\n" out +$ ;
\ A Type 1 program whose code 65 draws a square of 500 units, 50 from the left,
\ in an advance of 600, under a name no list of glyphs knows; and its lengths.
: ODD-TYPE1 ( ^ARENA:arena -- str str )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: body:^ :} al VEC:NEW-BYTES {: fields:^ :}
   S\" %!PS-AdobeFont-1.0: Odd 1\n/FontType 1 def /PaintType 0 def /FontName /Odd def /FontMatrix [0.001 0 0 0.001 0 0] readonly def\n" body +$
   S\" /FontBBox {0 0 600 600} readonly def /Encoding 256 array 0 1 255 {1 index exch /.notdef put} for\ndup 65 /oddsquare put\nreadonly def\ncurrentdict end\ncurrentfile eexec\n" body +$
   body VEC:COUNT {: one:n :} al VEC:NEW-BYTES {: part:^ :}
   S\" 0000dup /Private 5 dict dup begin /RD {string currentfile exch readstring pop} executeonly def /ND {def} def /NP {put} def\n" part +$
   S\" /BlueValues [] def /password 5839 def /lenIV 4 def\n2 index /CharStrings 2 dict dup begin\n" part +$
   s" /.notdef " S\" \x30\x30\x30\x30\x8B\xF8\xEC\x0D\x0E" part STROKES+
   s" /oddsquare " S\" \x30\x30\x30\x30\x8B\xF8\xEC\x0D\xBD\x8B\x15\xF8\x88\x8B\x05\x8B\xF8\x88\x05\xFC\x88\x8B\x05\x09\x0E" part STROKES+
   S\" end end readonly put noaccess put dup /FontName get exch definefont pop mark currentfile closefile\n" part +$
   part VEC:BYTES 55665 body CIPHER+
   s"  /Length1 " fields +$ one fields NUMBER+ s"  /Length2 " fields +$ part VEC:COUNT fields NUMBER+ s"  /Length3 " fields +$
   body VEC:COUNT {: two:n :} 512 0 ?do s" 0" body +$ loop s" cleartomark" body +$ body VEC:COUNT two - fields NUMBER+
   body VEC:BYTES fields VEC:BYTES ;
: CFF-DATA ( str -- str )
   {: raw:str :} raw STR:DATA 4 + BE:U16@ 0 ?do 12 i 16 * + {: at:n :}
      raw STR:DATA at + BE:U32@ $43464620 = if
         raw raw STR:DATA at 8 + + BE:U32@ raw STR:DATA at 12 + + BE:U32@ STR:SLICE unloop exit then
   loop -1 throw ;
: POSTSCRIPT-DOCUMENT ( str str str str bool str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str encoding:str body:str cmap:str compressed:bool file:str fields:str a:^ :}
   font 32 encoding body cmap compressed s" /Type1" file fields a EMBEDDED-FONT-DOCUMENT ;
: SIMPLE-ENCODED-DOCUMENT ( str n str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str flags:n encoding:str body:str cmap:str a:^ :}
   font flags encoding body cmap false a SIMPLE-FONT-DOCUMENT ;
: SIMPLE-GEOMETRY-DOCUMENT ( str n bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: font:str flags:n mapped:bool a:^ :}
   font flags s" /WinAnsiEncoding" s" BT /F1 10 Tf <416A80A0AD7F> Tj ET"
   mapped if s" 1 begincodespacerange <00><FF> endcodespacerange 6 beginbfchar <41><0058> <6A><0058> <80><0058> <A0><0058> <AD><0058> <7F><0058> endbfchar"
   else s" " then a SIMPLE-ENCODED-DOCUMENT ;
private
: FORM+ ( str str n n ^VEC:vector<u8> ^VEC:vector<n> ^ARENA:arena -- )
   {: dictionary:str raw:str id:n mode:n v:^ offsets:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
   mode 1 and 0<> if raw packed ZLIB:DEFLATE-FRAMED packed VEC:BYTES else raw then {: bytes:str :}
   id v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [0 0 100 100] /Length " v +$
   id 2 + v REF+ mode 1 and 0<> if s"  /Filter /FlateDecode " v +$ then
   dictionary v +$ S\"  >>\nstream\n" v +$ bytes v +$ S\" \nendstream\nendobj\n" v +$
   id 2 + v offsets OBJ+ bytes STR:LEN v NUMBER+ S\" \nendobj\n" v +$ ;
public
\ Page-tree resources are inherited; a Form may borrow their scope or
\ provide its own fonts while inheriting the caller's actual alpha.
: KNOCKOUT-RESOURCES ( n ^ARENA:arena -- ^VEC:vector<u8> )
   {: mode:n a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 16 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+
   2 v offsets OBJ+ S\" << /Type /Pages /Kids [3 0 R] /Count 1" v +$
   mode 3 = if s"  /Rotate 90" v +$ then
   S\"  /MediaBox [0 0 100 100] /Resources << /Font << /F1 8 0 R >> /ExtGState << /S << /ca 0.5 >> >> /XObject << /Fm 10 0 R >> >> >>\nendobj\n" v +$
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Contents 4 0 R >>\nendobj\n" v +$
   s" BT /F1 40 Tf 10 10 Td (I) Tj /S gs 1 0 0 1 60 10 Tm (I) Tj 1 0 0 1 60 10 Tm (I) Tj ET" {: mixed:str :}
   s" BT /F1 40 Tf 60 10 Td (I) Tj 1 0 0 1 60 10 Tm (I) Tj ET" {: partial:str :}
   mode 0= if mixed else mode 1 = if s" /Fm Do" else s" /S gs /Fm Do" then then 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>\nendobj\n" v +$
   mode 1 = if s" " mixed else s" /Resources << /Font << /F1 8 0 R >> >>" partial then 10 0 v offsets a FORM+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   16 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 16 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: FORM-DOCUMENT ( n bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: mode:n cycle:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 16 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> /XObject << /Fm 10 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   s" " 5 0 v offsets a CONTENT+
   s" BT /F1 10 Tf 1 0 0 1 1 2 Tm (A) Tj ET /Fm Do /Fm Do BT /F1 10 Tf 1 0 0 1 3 4 Tm (C) Tj ET" 4 mode v offsets a CONTENT+
   8 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 0 /LastChar 0 /Widths [500] /FontDescriptor << /MissingWidth 500 >> /Encoding /WinAnsiEncoding >>\nendobj\n" v +$
   9 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 0 /LastChar 0 /Widths [800] /FontDescriptor << /MissingWidth 800 >> /Encoding /WinAnsiEncoding >>\nendobj\n" v +$
   s" /Matrix [2 0 0 3 10 20] /Resources << /Font << /F1 9 0 R >> /XObject << /Nested 13 0 R >> >>"
   s" BT /F1 10 Tf 1 0 0 1 1 2 Tm (B) Tj ET /Nested Do" 10 mode v offsets a FORM+
   11 v offsets OBJ+ S\" null\nendobj\n" v +$
   s" /Matrix [1 0 0 1 5 6]" cycle if s" /Nested Do" else s" BT /F1 10 Tf 1 0 0 1 1 2 Tm (N) Tj ET" then 13 mode v offsets a FORM+
   14 v offsets OBJ+ S\" null\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   16 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 16 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ Forms `depth` deep, each painting the next one twice: 2^(depth+1) - 2 in all.
: FORM-TREE ( n ^ARENA:arena -- ^VEC:vector<u8> )
   {: depth:n a:^ :} depth 4 * 10 + {: size:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: fields:^ :}
   a ARENA:ALLOCATOR size [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /XObject << /X 10 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   s" /X Do /X Do" 4 1 v offsets a CONTENT+
   depth 0 ?do i 4 * 10 + {: id:n :} i 1+ depth = {: last:bool :}
      fields 0 VEC:RESIZE-N
      last 0= if s" /Resources << /XObject << /X " fields +$ id 4 + fields REF+ s"  >> >>" fields +$ then
      fields VEC:BYTES last if s" 0 0 1 1 re f" else s" /X Do /X Do" then id 1 v offsets a FORM+
   loop
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   size 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ size v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ Two Forms of one content, each with the dictionary entries given; object 8
\ is Helvetica, 9 Courier, 10 and 11 the Forms and 14 the text given last.
: SCOPES-DOCUMENT ( str str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str resources:str child:str first:str second:str shared:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 15 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources " v +$
   resources v +$ S\"  /Contents 4 0 R >>\nendobj\n" v +$
   s" " 5 0 v offsets a CONTENT+ body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>\nendobj\n" v +$
   9 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Courier >>\nendobj\n" v +$
   first child 10 0 v offsets a FORM+ second child 11 0 v offsets a FORM+
   14 v offsets OBJ+ shared v +$ S\" \nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   15 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 15 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ A page of the first text, whose /A is a Form of the second and /I one black
\ pixel; /F1 is Helvetica and /S has alpha 0.5.
: DRAWN-DOCUMENT ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str form:str a:^ :}
   body s" << /Font << /F1 8 0 R >> /XObject << /A 10 0 R /I 14 0 R >> /ExtGState << /S << /ca 0.5 >> >> >>"
   form s" " s" "
   S\" << /Type /XObject /Subtype /Image /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Length 1 >>\nstream\n\x00\nendstream"
   a SCOPES-DOCUMENT ;
\ A single image appears directly and through a nested form alias.
\ Width is indirect; the stream contains real sample bytes.
public
: IMAGE-DOCUMENT ( n n bool n ^ARENA:arena -- ^VEC:vector<u8> )
   {: w:n h:n mask:bool repeat:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: v:^ :}
   al 16 [type] n VEC:NEW-N {: offsets:^ :}
   al VEC:NEW-BYTES {: ops:^ :}
   repeat 0 ?do s" q 2 0 0 3 11 17 cm /Im Do Q /Fm Do " ops +$ loop
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /XObject << /Im 8 0 R /Fm 10 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   ops VEC:BYTES 4 1 v offsets a CONTENT+
   7 v offsets OBJ+ w v NUMBER+ S\" \nendobj\n" v +$
   8 v offsets OBJ+ s" << /Type /XObject /Subtype /Image /Width 7 0 R /Height " v +$ h v NUMBER+
   mask if s"  /ImageMask true /BitsPerComponent 1" v +$ w 7 + 8 / h * else
      s"  /ColorSpace /DeviceRGB /BitsPerComponent 8" v +$ w h * 3 * then {: size:n :}
   s"  /Length " v +$ size v NUMBER+ S\"  >>\nstream\n" v +$
   size 0 ?do 0 v VEC:PUSH c! loop S\" \nendstream\nendobj\n" v +$
   s" /Matrix [4 0 0 5 23 29] /Resources << /XObject << /A 8 0 R >> >>"
   s" /A Do" 10 1 v offsets a FORM+
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   16 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 16 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
private
: RECT+ ( n n n n ^VEC:vector<u8> -- )
   {: x0:n y0:n x1:n y1:n v:^ :}
   s" [" v +$ x0 v NUMBER+ s"  " v +$ y0 v NUMBER+ s"  " v +$ x1 v NUMBER+ s"  " v +$ y1 v NUMBER+ s" ]" v +$ ;
public
\ One page with an inherited media box and rotation, page-local crop and
\ scale. The media box's own origin need not be the crop origin.
: PAGE-DOCUMENT ( n n n n n n bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: x:n y:n w:n h:n quarter:n unit:n indirect:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 6 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.6\n" v +$ v offsets CATALOG+
   2 v offsets OBJ+ s" << /Type /Pages /Count 1 /Kids [3 0 R] /MediaBox " v +$
   x y x w + y h + v RECT+ s"  /Rotate " v +$
   indirect if s" 4 0 R" v +$ else quarter 90 * v NUMBER+ then
   S\"  >>\nendobj\n" v +$
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /CropBox " v +$
   x 10 - y 5 + x w + y h + 10 + v RECT+ s"  /UserUnit " v +$
   indirect if s" 5 0 R" v +$ else unit v NUMBER+ then
   S\"  >>\nendobj\n" v +$
   4 v offsets OBJ+ quarter 90 * v NUMBER+ S\" \nendobj\n" v +$
   5 v offsets OBJ+ unit v NUMBER+ S\" \nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 6 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 6 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ All pages show one glyph. In the inherited case they refer to the
\ same resources; the varied case has one distinct resource dictionary
\ per page but only two distinct indirect font objects.
: SHARED-FONT-DOCUMENT ( n bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: pages:n varied:bool a:^ :}
   pages 3 + {: font:n :} pages 5 + {: stream:n :} pages 7 + {: last:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR last 1+ [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+
   2 v offsets OBJ+ s" << /Type /Pages /Count " v +$ pages v NUMBER+ s"  /Kids [" v +$
   pages 0 ?do i 3 + v REF+ s"  " v +$ loop
   s" ] /MediaBox [0 0 200 200] /Resources << /Font << /F1 " v +$ font v REF+ S\"  >> >> >>\nendobj\n" v +$
   pages 0 ?do
      i 3 + v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /Contents " v +$ stream v REF+
      varied if s"  /Resources << /Font << /F1 " v +$ font i 1 and + v REF+
         s"  >> /Properties << /Key << /Ordinal " v +$ i v NUMBER+ s"  >> >> >>" v +$ then
      S\"  >>\nendobj\n" v +$
   loop
   2 0 ?do font i + v offsets OBJ+
      s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 65 /Widths [" v +$
      i 250 * 500 + v NUMBER+ S\" ] /Encoding /WinAnsiEncoding >>\nendobj\n" v +$
   loop
   s" BT /F1 10 Tf (A) Tj ET" stream 1 v offsets a CONTENT+
   stream 1+ v offsets OBJ+ S\" null\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ last 1+ 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ last 1+ v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$
   cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
public
: IMAGE-RESOURCE-DOCUMENT ( str str str bool str str bool str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str raw:str dict:str flate:bool mask:str maskdict:str maskflate:bool resources:str a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: v:^ :}
   al 10 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << " v +$ resources v +$ S\"  >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 1 v offsets a CONTENT+
   al VEC:NEW-BYTES {: zipped:^ :} flate if raw zipped ZLIB:DEFLATE-FRAMED zipped VEC:BYTES else raw then {: bytes:str :}
   8 v offsets OBJ+ s" << /Type /XObject /Subtype /Image " v +$ dict v +$
   flate if s"  /Filter /FlateDecode" v +$ then
   s"  /Length " v +$ bytes STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$
   bytes v +$ S\" \nendstream\nendobj\n" v +$
   maskdict STR:LEN 0<> if
      zipped 0 VEC:RESIZE-N maskflate if mask zipped ZLIB:DEFLATE-FRAMED zipped VEC:BYTES else mask then
      {: samples:str :}
      9 v offsets OBJ+ s" << /Type /XObject /Subtype /Image " v +$ maskdict v +$
      maskflate if s"  /Filter /FlateDecode" v +$ then
      s"  /Length " v +$ samples STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$
      samples v +$ S\" \nendstream\nendobj\n" v +$
   then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   10 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 10 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: IMAGE-MASKED-DOCUMENT ( str str str bool str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str raw:str dict:str flate:bool mask:str maskdict:str maskflate:bool a:^ :}
   body raw dict flate mask maskdict maskflate s" /XObject << /Im 8 0 R >>" a IMAGE-RESOURCE-DOCUMENT ;
: IMAGE-PAINT-DOCUMENT ( str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str raw:str dict:str flate:bool a:^ :}
   body raw dict flate s" " s" " false a IMAGE-MASKED-DOCUMENT ;
: PAINT-DOCUMENT ( str str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str catalog:str page:str colors:str form:str child:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   a ARENA:ALLOCATOR 11 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$
   1 v offsets OBJ+ s" << /Type /Catalog /Pages 2 0 R " v +$ catalog v +$ S\"  >>\nendobj\n" v +$
   v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /XObject << /Fm 8 0 R /Im 9 0 R >> " v +$
   colors v +$ s"  >> /Contents 4 0 R " v +$ page v +$ S\"  >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [0 0 200 200] " v +$
   form v +$ s"  /Length " v +$ child STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ child v +$ S\" \nendstream\nendobj\n" v +$
   9 v offsets OBJ+ S\" << /Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceGray /OC 10 0 R /Length 1 >>\nstream\n\x00\nendstream\nendobj\n" v +$
   10 v offsets OBJ+ S\" << /Type /OCG /Name (hidden) >>\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 11 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 11 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ A page whose body may draw /A, a group that may draw /B, another. Each has
\ Helvetica as /F1, a picture /Im, black at its left and grey at its right, and the
\ states given; group is added to both dictionaries.
: GROUPED-DOCUMENT ( str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str outer:str inner:str group:str states:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :} a ARENA:ALLOCATOR 9 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources 7 0 R /Contents 4 0 R " v +$ S\"  >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   2 0 ?do
      i 5 + v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [0 0 200 200] /Resources 7 0 R /Group << /S /Transparency " v +$
      group v +$ s"  >> /Length " v +$ i 0= if outer else inner then {: child:str :}
      child STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$ child v +$ S\" \nendstream\nendobj\n" v +$
   loop
   7 v offsets OBJ+ s" << /Font << /F1 << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >> >> /XObject << /A 5 0 R /B 6 0 R /Im 8 0 R >> /ExtGState << " v +$
   states v +$ S\"  >> >>\nendobj\n" v +$
   8 v offsets OBJ+ S\" << /Type /XObject /Subtype /Image /Width 2 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceGray /Length 2 >>\nstream\n\x00\x80\nendstream\nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ 9 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 9 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
\ Puts a name in place of each of another as long, so no offset moves.
: RENAME ( str str str -- )
   {: bytes:str name:str new:str :} name STR:LEN new STR:LEN <> if -1 throw then
   bytes STR:LEN name STR:LEN - 0 ?do
      bytes i name STR:LEN STR:SLICE name STR:= if new STR:DATA bytes STR:DATA i + name STR:LEN BYTE-COPY then
   loop ;
: ANNOTATED-PAIR ( str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: annots:str annotation:str second:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   second STR:LEN 0= if 8 else 9 then {: count:n :}
   a ARENA:ALLOCATOR count [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ S\" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << >> /Contents 4 0 R /Annots 5 0 R >>\nendobj\n" v +$
   s" 0 0 20 20 re f" 4 0 v offsets a CONTENT+
   5 v offsets OBJ+ annots v +$ S\" \nendobj\n" v +$
   6 v offsets OBJ+ annotation v +$ S\" \nendobj\n" v +$
   7 v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [0 0 200 200] /Length " v +$
   s" 1 0 0 rg 0 0 200 200 re f" STR:LEN v NUMBER+ S\"  >>\nstream\n1 0 0 rg 0 0 200 200 re f\nendstream\nendobj\n" v +$
   second STR:LEN 0<> if 8 v offsets OBJ+ second v +$ S\" \nendobj\n" v +$ then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ count 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ count v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: ANNOTATED ( str str ^ARENA:arena -- ^VEC:vector<u8> ) {: annots:str annotation:str a:^ :} annots annotation s" " a ANNOTATED-PAIR ;
\ The two authored appearance streams have unequal paint; normal state
\ selection and fitting are independent of /V and the page's graphics.
\ A second widget shares the document policy and paints a disjoint square.
: WIDGET-PAIR ( str str str str str str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str acro:str widget:str matrix:str appearance:str rect:str owner:str second:str contents:bool a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   owner STR:LEN 0= if 10 else 11 then {: count:n :}
   a ARENA:ALLOCATOR count [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$
   1 v offsets OBJ+ s" << /Type /Catalog /Pages 2 0 R /AcroForm << /Fields [" v +$
   owner STR:LEN 0= if s" 5 0 R 9 0 R] " else s" 10 0 R 9 0 R] " then v +$
   acro v +$ S\"  >> >>\nendobj\n" v +$
   v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << /F1 8 0 R >> >> " v +$
   contents if s" /Contents 4 0 R " v +$ then S\" /Annots [5 0 R 9 0 R] >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   5 v offsets OBJ+ s" << /Type /Annot /Subtype /Widget " v +$
   owner STR:LEN 0= if s" /FT /Tx " else s" /Parent 10 0 R " then v +$
   s" /T (Field) /Rect " v +$ rect v +$ s" " v +$
   widget v +$ S\"  >>\nendobj\n" v +$
   6 v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [10 20 110 120] /Resources << /Font << /F1 8 0 R >> >> " v +$
   matrix v +$ s" /Length " v +$ appearance STR:LEN v NUMBER+ S\"  >>\nstream\n" v +$
   appearance v +$ S\" \nendstream\nendobj\n" v +$
   7 v offsets OBJ+ s" << /Type /XObject /Subtype /Form /BBox [0 0 100 100] /Length " v +$
   s" 0 0 1 rg 0 0 100 100 re f" STR:LEN v NUMBER+ s"  >>" v +$
   S\" \nstream\n0 0 1 rg 0 0 100 100 re f\nendstream\nendobj\n" v +$
   8 v offsets OBJ+ S\" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>\nendobj\n" v +$
   9 v offsets OBJ+ s" << /Type /Annot /Subtype /Widget /FT /Tx /T (Second) /Rect [0 0 10 10] " v +$ second v +$ S\"  >>\nendobj\n" v +$
   owner STR:LEN 0<> if 10 v offsets OBJ+ owner v +$ S\" \nendobj\n" v +$ then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ count 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size " v +$ count v NUMBER+ S\"  /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: WIDGET-OWNER ( str str str str str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str acro:str widget:str matrix:str appearance:str rect:str owner:str contents:bool a:^ :}
   body acro widget matrix appearance rect owner s" /AP << /N 7 0 R >>" contents a WIDGET-PAIR ;
: WIDGET-AT ( str str str str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str acro:str widget:str matrix:str appearance:str rect:str contents:bool a:^ :}
   body acro widget matrix appearance rect s" " contents a WIDGET-OWNER ;
: WIDGET-DOCUMENT ( str str str str str bool ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str acro:str widget:str matrix:str appearance:str contents:bool a:^ :}
   body acro widget matrix appearance s" [50 60 150 160]" contents a WIDGET-AT ;
: NAMED-FONTS ( str str str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str first:str second:str name1:str name2:str a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: v:^ :} al 10 [type] n VEC:NEW-N {: offsets:^ :}
   S\" %PDF-1.4\n" v +$ v offsets CATALOG+ v offsets 1 PAGES+
   3 v offsets OBJ+ s" << /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << /Font << " v +$
   name1 v +$ s"  8 0 R " v +$ name2 v +$ S\"  9 0 R >> >> /Contents 4 0 R >>\nendobj\n" v +$
   body 4 0 v offsets a CONTENT+
   8 v offsets OBJ+ first v +$ S\" \nendobj\n" v +$
   9 v offsets OBJ+ second v +$ S\" \nendobj\n" v +$
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   10 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Size 10 /Root 1 0 R >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v ;
: DIFFERENT-FONTS ( str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str first:str second:str a:^ :} body first second s" /F1" s" /F2" a NAMED-FONTS ;
: B85-ENCODE ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :} 0 begin dup raw STR:LEN < while {: at:n :}
      raw STR:LEN at - 4 min {: n:n :}
      0 n 0 ?do 8 lshift raw STR:DATA at i + + c@ or loop 4 n - 8 * lshift {: word:n :}
      word 0= n 4 = and if 122 >U8 out VEC:PUSH c!
      else n 1+ 0 ?do word 52200625 i 0 ?do 85 / loop / 85 mod 33 + >U8 out VEC:PUSH c! loop then
      at n +
   repeat drop s" ~>" out VEC:APPEND ;
private
: BODY+ ( str ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: body:str v:^ offsets:^ :}
   offsets VEC:COUNT {: id:n :} v VEC:COUNT offsets VEC:PUSH !
   id v NUMBER+ S\"  0 obj\n" v +$ body v +$ S\" \nendobj\n" v +$ ;
public
\ Objects 1, 2... whose bodies BODIES holds with ~ between them, then a
\ table of them all whose trailer says SIZE.
: WRITTEN ( str n ^ARENA:arena -- str )
   {: bodies:str size:n a:^ :} a OPEN+ {: v:^ offsets:^ :}
   offsets 0 VEC:RESIZE-N 0 offsets VEC:PUSH !
   bodies 126 [: v offsets BODY+ ;] STR:EACH-SPLIT
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$
   offsets VEC:COUNT 0 ?do v offsets i ROW+ loop
   S\" trailer\n<< /Root 1 0 R /Size " v +$ size v NUMBER+
   S\"  >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v VEC:BYTES ;
private
: FIND ( str str n -- n )
   {: text:str part:str from:n :}
   text part from STR:FIND-SUB-FROM MATCH option none OF -1 throw ENDOF some OF IDX>N ENDOF ;MATCH ;
: LAST ( str str -- n )
   {: text:str part:str :} text part 0 FIND begin {: at:n :}
      text part at 1+ STR:FIND-SUB-FROM MATCH option none OF at exit ENDOF some OF IDX>N ENDOF ;MATCH
   again ;
: UPDATE-ROW+ ( ^VEC:vector<u8> n n -- )
   {: v:^ id:n offset:n :}
   id v NUMBER+ S\"  1\n" v +$ offset 10 v PAD+ S\"  00000 n \n" v +$ ;
public
\ An incremental update of a document of one revision and fewer than 99
\ objects: in object ID the text OLD becomes FRESH, and object 99 holds BODY.
\ With an empty BODY nothing defines object 99. CONTENT+ may write a length
\ under a number its caller uses again, so the last object ID is the one read.
: UPDATED ( str n str str str ^ARENA:arena -- str )
   {: doc:str id:n old:str fresh:str body:str a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: v:^ :} al VEC:NEW-BYTES {: head:^ :}
   S\" \n" head +$ id head NUMBER+ S\"  0 obj\n" head +$
   doc head VEC:BYTES LAST 1+ {: start:n :}
   doc S\" \nendobj\n" start FIND 8 + {: end:n :}
   doc 0 end STR:SLICE old start FIND {: at:n :} at old STR:LEN + {: rest:n :}
   doc s" startxref" 0 FIND 10 + {: prior:n :}
   doc prior doc S\" \n" prior FIND prior - STR:SLICE {: previous:str :}
   doc v +$ v VEC:COUNT {: first:n :}
   doc start at start - STR:SLICE v +$ fresh v +$ doc rest end rest - STR:SLICE v +$
   v VEC:COUNT {: second:n :}
   body STR:LEN 0<> if S\" 99 0 obj\n" v +$ body v +$ S\" \nendobj\n" v +$ then
   v VEC:COUNT {: cross:n :} S\" xref\n" v +$ v id first UPDATE-ROW+
   body STR:LEN 0<> if v 99 second UPDATE-ROW+ then
   S\" trailer\n<< /Size 100 /Root 1 0 R /Prev " v +$ previous v +$
   S\"  >>\nstartxref\n" v +$ cross v NUMBER+ S\" \n%%EOF\n" v +$ v VEC:BYTES ;
;package
