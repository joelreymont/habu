require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/property.f

package TENDER-OFFICE-DOCX-TABLES
private
: NEW-PACKAGE ( str -- ZIP:archive )
   {: path:str :}
   path S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   path ZIP:EDIT ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: HEADER+ ( -- )
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body><w:tbl><w:tblGrid><w:gridCol w:w='100'/><w:gridCol w:w='100'/><w:gridCol w:w='100'/><w:gridCol w:w='100'/><w:gridCol w:w='100'/><w:gridCol w:w='100'/></w:tblGrid>" PROP:BUF+ ;

: NEST+ ( -- )
   s" <w:tc><w:tcPr><w:gridSpan w:val='2'/></w:tcPr><w:p><w:r><w:t>Outer before</w:t></w:r></w:p><w:tbl><w:tblGrid><w:gridCol w:w='100'/></w:tblGrid><w:tr><w:tc><w:p><w:r><w:t>Inner</w:t></w:r></w:p></w:tc></w:tr></w:tbl><w:p><w:r><w:t>Outer after</w:t></w:r></w:p></w:tc>" PROP:BUF+ ;

: ROW+ ( str str -- )
   {: properties:str text:str :}
   s" <w:tr>" PROP:BUF+ properties PROP:BUF+
   s" <w:tc><w:p><w:r><w:t>" PROP:BUF+ text PROP:BUF+
   s" </w:t></w:r></w:p></w:tc></w:tr>" PROP:BUF+ ;

: POSITIVE+ ( -- )
   s" <w:tr><w:trPr><w:gridBefore w:val='1'/><w:gridAfter w:val='2'/><w:hidden/></w:trPr>" PROP:BUF+
   NEST+
   s" <w:tc><w:tcPr><w:hMerge w:val='restart'/></w:tcPr><w:p><w:r><w:t>Neighbor</w:t></w:r></w:p></w:tc></w:tr>" PROP:BUF+
   s" <w:trPr><w:hidden w:val='off'/></w:trPr>" s" Forced shown" ROW+
   s" " s" Inherited visibility" ROW+ ;

: BAD-SPAN+ ( -- )
   s" <w:tr><w:tc><w:tcPr><w:gridSpan w:val='0'/></w:tcPr><w:p/></w:tc></w:tr>" PROP:BUF+ ;

: BAD-MERGE+ ( -- )
   s" <w:tr><w:tc><w:tcPr><w:vMerge w:val='contradiction'/></w:tcPr><w:p/></w:tc></w:tr>" PROP:BUF+ ;

: WRITE ( str [ -- ] -- )
   {: path:str body :}
   PROP:BUF-RESET HEADER+ body execute s" </w:tbl></w:body></w:document>" PROP:BUF+
   path NEW-PACKAGE {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   z s" word/document.xml" PROP:BUF$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;

: MAIN ( -- )
   s" test-output/tender-office-docx-tables/topology.docx" [: POSITIVE+ ;] WRITE
   s" test-output/tender-office-docx-tables/bad-before.docx"
      [: s" <w:trPr><w:gridBefore w:val='-1'/></w:trPr>" s" Invalid before" ROW+ ;] WRITE
   s" test-output/tender-office-docx-tables/bad-after.docx"
      [: s" <w:trPr><w:gridAfter w:val='oops'/></w:trPr>" s" Invalid after" ROW+ ;] WRITE
   s" test-output/tender-office-docx-tables/bad-hidden.docx"
      [: s" <w:trPr><w:hidden w:val='oops'/></w:trPr>" s" Invalid hidden" ROW+ ;] WRITE
   s" test-output/tender-office-docx-tables/bad-span.docx" [: BAD-SPAN+ ;] WRITE
   s" test-output/tender-office-docx-tables/bad-vmerge.docx" [: BAD-MERGE+ ;] WRITE
   s" DOCX tables: generated one topology and five malformed-attribute witnesses" type cr ;
MAIN
;package
