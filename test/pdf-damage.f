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
   S\" << /Pages 2 0 R /Type /Catalog >>~<< /Type /Pages /Kids [3 0 R 4 0 R 3 0 R 3 0 R] >>~<< /Type /Page /MediaBox [0 0 9 9] >>~<< /Type /Pages /Rotate 90 /Kids [3 0 R] >>"
   5 a PDF-FIXTURE:WRITTEN a PDF:INDEX
   [: dup PDF-PAGE:FIRST @ 48 + >U8 out VEC:PUSH c! PDF-PAGE:ROTATE @ out VEC:APPEND ;] PDF:PAGES-EACH 4 T=
   out VEC:BYTES s" 129011" T$= ;
\ A node that stands twice, or two nodes of one /Kids array, would let a few
\ bytes make pages without end.
: GROWING ( ^ARENA:arena -- )
   {: a:^ :}
   s" a node in two places" T-LABEL
   [: s" /Kids [5 0 R 5 0 R]" s" ~<< /Kids [3 0 R] >>" a TREE$ a READING drop ;] PDF:E-REFERENCE TTHROWSQ
   s" two nodes of one array" T-LABEL
   [: s" /Kids [5 0 R 6 0 R]" s" ~<< /Kids 7 0 R >>~<< /Kids 7 0 R >>~[3 0 R]" a TREE$ a READING drop ;] PDF:E-REFERENCE TTHROWSQ ;
\ One page whose contents are object 4, then MORE's objects from 5 on.
: FILE$ ( str ^ARENA:arena -- str )
   {: more:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   PAGES$ v VEC:APPEND more v VEC:APPEND v VEC:BYTES 9 a PDF-FIXTURE:WRITTEN ;
: JOINED ( str str ^ARENA:arena -- str )
   {: first:str second:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   first v VEC:APPEND second v VEC:APPEND v VEC:BYTES ;
\ The file with its first OLD made FRESH still reads as the whole one.
: BROKEN ( str str str ^ARENA:arena -- )
   {: label:str old:str fresh:str a:^ :}
   label PAGES$ 5 a PDF-FIXTURE:WRITTEN old fresh a EDITED ONE$ a READS ;
\ MORE after a file without a table gives object 4 its contents, 2 w.
: APPENDED ( str str ^ARENA:arena -- )
   {: label:str more:str a:^ :}
   label PAGES$ 5 a PDF-FIXTURE:WRITTEN s" startxref" s" startxrfe" a EDITED more a JOINED s" [0 0 200 200]:2 w;" a READS ;
: TABLES ( ^ARENA:arena -- )
   {: a:^ :}
   s" no startxref" s" startxref" s" startxrfe" a BROKEN
   s" no table" S\" \nxref" S\" \nxrfe" a BROKEN
   s" a table that starts at 1" S\" xref\n0" S\" xref\n1" a BROKEN
   s" no trailer" s" trailer" s" trialer" a BROKEN
   s" an entry that leads elsewhere" s" 0000000009 00000 n" s" 0000000011 00000 n" a BROKEN
   s" an entry past the end" s" 0000000009 00000 n" s" 9000000009 00000 n" a BROKEN
   s" an entry of another generation" s" 0000000009 00000 n" s" 0000000009 00007 n" a BROKEN
   s" bytes before the header" S\" HTTP/1.1 200 OK\r\n\r\n" PAGES$ 5 a PDF-FIXTURE:WRITTEN a JOINED ONE$ a READS
   s" the last object of a number holds"
   S\" 4 0 obj\n<< /Length 3 >>\nstream\n2 w\nendstream\nendobj\n" a APPENDED
   s" an object after a stream that lost its end"
   S\" 5 0 obj\n<< /Length 9 >>\nstream\n1 w\nendobj\n4 0 obj\n<< /Length 3 >>\nstream\n2 w\nendstream\nendobj\n" a APPENDED ;
\ An object inside a stream is none of the file's. STREAM$'s data is 51 bytes.
: STREAM$ ( -- str ) S\" \nstream\n4 0 obj\n<< /Length 3 >>\nstream\n2 w\nendstream\nendobj\nendstream" ;
: HELD ( str str ^ARENA:arena -- )
   {: label:str length:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" ~<< /Length " v VEC:APPEND length v VEC:APPEND s"  >>" v VEC:APPEND STREAM$ v VEC:APPEND s" ~51" v VEC:APPEND
   label v VEC:BYTES a FILE$ s" startxref" s" startxrfe" a EDITED ONE$ a READS ;
: HOLDING ( ^ARENA:arena -- )
   {: a:^ :}
   s" an object in a stream of known length" s" 51" a HELD
   s" an object in a stream whose length is an object" s" 6 0 R" a HELD ;
\ Object 4 of a file whose objects are in object streams.
: PACKED ( ^ARENA:arena -- )
   {: a:^ :}
   s" object streams without a startxref" a false PDF-FIXTURE:COMPRESSED-DOCUMENT VEC:BYTES s" startxref" s" startxrfe" a EDITED a SUPPLEMENT
   s" a hybrid file without a startxref" a true PDF-FIXTURE:COMPRESSED-DOCUMENT VEC:BYTES s" startxref" s" startxrfe" a EDITED a SUPPLEMENT ;
\ The table's last row, object 4's, made free.
: FREED ( str ^ARENA:arena -- str )
   {: doc:str a:^ :} doc S\"  00000 n \ntrailer" S\"  00000 f \ntrailer" a EDITED ;
\ Nothing is where the reference leads. Contents the table once had are lost,
\ not empty: Poppler shows what a freed object 4 holds.
: NOWHERE ( ^ARENA:arena -- )
   {: a:^ :}
   s" contents that no table lists" PAGES$ 5 a PDF-FIXTURE:WRITTEN s" /Contents 4" s" /Contents 9" a EDITED s" [0 0 200 200]:;" a READS
   s" contents that are free" T-LABEL
   [: PAGES$ 5 a PDF-FIXTURE:WRITTEN a FREED a READING drop ;] PDF:E-REFERENCE TTHROWSQ
   s" a page that is not there" s" /Kids [9 0 R 3 0 R]" s" " ONE$ a TREE ;
: STREAMS ( ^ARENA:arena -- )
   {: a:^ :}
   s" a /Length too long" s" /Length 3" s" /Length 9" a BROKEN
   s" a /Length too short" s" /Length 3" s" /Length 1" a BROKEN
   s" no /Length" s" /Length 3" s" /Extent 3" a BROKEN
   s" a CR alone after stream" S\" stream\n1" S\" stream\r1" a BROKEN
   s" no endobj" S\" endstream\nendobj" S\" endstream\n      " a BROKEN
   s" a catalog without its /Type" s" /Type /Catalog" s" /Typo /Catalog" a BROKEN
   s" a key given twice" s" /Type /Pages /Count 1" s" /Kids [9 0 R]        " a BROKEN
   s" spaces after stream" PAGES$ S\" \nstream\n1 w" S\" stream \n1 w" a EDITED 5 a PDF-FIXTURE:WRITTEN ONE$ a READS ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a SIZES a EMPTIES a TREES a REPEATS a GROWING a TABLES a HOLDING a PACKED a NOWHERE a STREAMS ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
