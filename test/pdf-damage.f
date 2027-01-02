\ Files whose structure is damaged as every PDF reader passes over: each
\ reads as the whole file does.
require test/pdf-fixture.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/test/assert.f

package PDF-DAMAGE-TEST
private
\ A copy of DOC with its first OLD, FRESH of the same length.
: EDITED ( str str str ^ARENA:arena -- str )
   {: doc:str old:str fresh:str a:^ :}
   old STR:LEN fresh STR:LEN T= doc a ARENA:COPY {: out:str :}
   out old STR:FIND-SUB MATCH option
      none OF false TTRUE ENDOF
      some OF IDX>N out STR:DATA + fresh STR:DATA swap fresh STR:LEN BYTE-COPY ENDOF
   ;MATCH out ;
: PAGE+ ( ^PDF:index ^PDF:page ^VEC:vector<u8> -- )
   {: ix:^ p:^ out:^ :}
   p PDF-PAGE:MEDIA-BOX @ out VEC:APPEND s" :" out VEC:APPEND
   ix p [: out VEC:APPEND ;] PDF:CONTENTS-EACH drop s" ;" out VEC:APPEND ;
\ Each page's box and contents.
: READING ( str ^ARENA:arena -- str )
   {: doc:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   doc a PDF:INDEX {: ix:^ :}
   ix [: ix swap out PAGE+ ;] PDF:PAGES-EACH drop out VEC:BYTES ;
: READS ( str str str ^ARENA:arena -- )
   {: label:str doc:str want:str a:^ :} label T-LABEL
   [: doc a READING want T$= ;] catch 0 T= ;

: PAGES$ ( -- str )
   S\" << /Type /Catalog /Pages 2 0 R >>~<< /Type /Pages /Count 1 /Kids [3 0 R] >>~<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << >> /Contents 4 0 R >>~<< /Length 3 >>\nstream\n1 w\nendstream" ;
: ONE$ ( -- str ) s" [0 0 200 200]:1 w;" ;

\ The supplement lists object 4 alone, which the table calls free.
: PRODUCER ( str ^ARENA:arena -- str )
   {: doc:str a:^ :} a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   doc a PDF:INDEX 4 0 PDF-REFERENCE:MAKE c PDF:OBJECT c PDF:VALUE ;
: SUPPLEMENT ( str str ^ARENA:arena -- )
   {: label:str doc:str a:^ :} label T-LABEL
   [: doc a PRODUCER s" << /Producer (Habu) >>" T$= ;] catch 0 T= ;
: SIZES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /Size below the table's rows" PAGES$ 2 a PDF-FIXTURE:WRITTEN ONE$ a READS
   s" /Size above the table's rows" PAGES$ 9 a PDF-FIXTURE:WRITTEN ONE$ a READS
   a true PDF-FIXTURE:COMPRESSED-DOCUMENT VEC:BYTES {: hybrid:str :}
   s" the supplement's /Size below its row" hybrid s" /Size 7" s" /Size 4" a EDITED a SUPPLEMENT
   s" the supplement's own /Prev" hybrid s" /Info 4 0 R" s" /Prev 9    " a EDITED a SUPPLEMENT ;
\ qpdf writes a blank page's contents as no byte at all.
: EMPTIES ( ^ARENA:arena -- )
   {: a:^ :}
   s" an empty /FlateDecode stream"
   S\" << /Type /Catalog /Pages 2 0 R >>~<< /Type /Pages /Count 1 /Kids [3 0 R] >>~<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Resources << >> /Contents [4 0 R 5 0 R] >>~<< /Length 3 >>\nstream\n1 w\nendstream~<< /Filter /FlateDecode /Length 0 >>\nstream\n\nendstream"
   6 a PDF-FIXTURE:WRITTEN S\" [0 0 200 200]:1 w\n;" a READS ;
\ Objects 1 to 4 of one page, whose root node is ROOT, then MORE's from 5 on.
: TREE$ ( str str ^ARENA:arena -- str )
   {: root:str more:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" << /Type /Catalog /Pages 2 0 R >>~<< /Type /Pages " v VEC:APPEND root v VEC:APPEND
   S\"  >>~<< /Type /Page /Parent 1 0 R /MediaBox [0 0 200 200] /Resources << >> /Contents 4 0 R >>~<< /Length 3 >>\nstream\n1 w\nendstream" v VEC:APPEND
   more v VEC:APPEND v VEC:BYTES 9 a PDF-FIXTURE:WRITTEN ;
: TREE ( str str str str ^ARENA:arena -- )
   {: label:str root:str more:str want:str a:^ :} label root more a TREE$ want a READS ;
: TREES ( ^ARENA:arena -- )
   {: a:^ :}
   s" no /Count and another object's /Parent" s" /Kids [3 0 R]" s" " ONE$ a TREE
   s" a /Count that is no number" s" /Count /x /Kids [3 0 R]" s" " ONE$ a TREE
   s" a /Count below the kids" s" /Count 1 /Kids [3 0 R 3 0 R]" s" " s" [0 0 200 200]:1 w;[0 0 200 200]:1 w;" a TREE
   s" a loop of the tree" s" /Kids [5 0 R 2 0 R]" s" ~<< /Type /Pages /Kids [5 0 R 2 0 R 3 0 R] >>" ONE$ a TREE
   s" kids without /Type" s" /Kids [5 0 R]" s" ~<< /Kids [6 0 R] /MediaBox [0 0 9 9] >>~<< /Contents 4 0 R >>" s" [0 0 9 9]:1 w;" a TREE
   s" a kid that is null" s" /Kids [5 0 R 3 0 R]" s" ~null" ONE$ a TREE
   s" a /MediaBox its /Parent alone gives" s" /MediaBox [0 0 9 9] /Kids [5 0 R]" s" ~<< /Type /Page /Parent 6 0 R /Contents 4 0 R >>~<< /MediaBox [0 0 1 1] >>"
   s" [0 0 9 9]:1 w;" a TREE ;
\ A page that stands again under a node that turns it is another page; again
\ under its own, it is the first.
: REPEATS ( ^ARENA:arena -- )
   {: a:^ :} s" a page under two nodes" T-LABEL a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   S\" << /Pages 2 0 R /Type /Catalog >>~<< /Type /Pages /Kids [3 0 R 4 0 R 3 0 R] >>~<< /Type /Page /MediaBox [0 0 9 9] >>~<< /Type /Pages /Rotate 90 /Kids [3 0 R] >>"
   5 a PDF-FIXTURE:WRITTEN a PDF:INDEX
   [: dup PDF-PAGE:FIRST @ 48 + >U8 out VEC:PUSH c! PDF-PAGE:ROTATE @ out VEC:APPEND ;] PDF:PAGES-EACH 3 T=
   out VEC:BYTES s" 12901" T$= ;
\ A node that stands twice, or two nodes of one /Kids array, would let a few
\ bytes make pages without end.
: GROWING ( ^ARENA:arena -- )
   {: a:^ :}
   s" a node in two places" T-LABEL
   [: s" /Kids [5 0 R 5 0 R]" s" ~<< /Kids [3 0 R] >>" a TREE$ a READING drop ;] PDF:E-REFERENCE TTHROWSQ
   s" two nodes of one array" T-LABEL
   [: s" /Kids [5 0 R 6 0 R]" s" ~<< /Kids 7 0 R >>~<< /Kids 7 0 R >>~[3 0 R]" a TREE$ a READING drop ;] PDF:E-REFERENCE TTHROWSQ ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a SIZES a EMPTIES a TREES a REPEATS a GROWING ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
