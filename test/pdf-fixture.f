\ Ordinary PDF generator. The fixture writer computes its offsets from the
\ bytes it emits; it neither calls nor depends on the PDF reader. The caller
\ owns its arena. All page and object identities are known before reading.
require src/lib/arena.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/property.f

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
;package
