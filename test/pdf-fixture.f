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
;package
