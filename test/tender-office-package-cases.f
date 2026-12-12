\ Canonical parser witnesses for OPC root and part relationships, not
\ additional randomized copies of the same physical feature.
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package TENDER-OFFICE-PACKAGE-CASES
private

: NEW-PACKAGE ( str -- ZIP:archive )
   {: path:str :}
   path S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   path ZIP:EDIT ;

: FINISH ( ZIP:archive -- ) dup $00210000 ZIP:STAMP ZIP:COMMIT ;

: WORD-CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Override PartName='/custom/text/main.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/><Override PartName='/custom/stories/top.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml'/><Override PartName='/stories/bottom.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml'/></Types>" ;

: WORD-ROOT$ ( bool -- str )
   if
      s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='custom/text/main.xml'/></Relationships>"
   else
      s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='custom/text/missing.xml'/></Relationships>"
   then ;

: WORD-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rH' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/header' Target='../stories/top.xml'/><Relationship Id='rF' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer' Target='/stories/bottom.xml'/></Relationships>" ;

: WORD-MAIN$ ( -- str )
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><w:body><w:p><w:r><w:t>Main question</w:t></w:r></w:p><w:sectPr><w:headerReference w:type='default' r:id='rH'/><w:footerReference w:type='default' r:id='rF'/></w:sectPr></w:body></w:document>" ;

: WRITE-WORD ( str bool -- )
   {: path:str valid:bool :} path NEW-PACKAGE {: z:ZIP:archive :}
   z s" [Content_Types].xml" WORD-CONTENT$ ZIP:ADD
   z s" _rels/.rels" valid WORD-ROOT$ ZIP:ADD
   z s" custom/text/_rels/main.xml.rels" WORD-RELS$ ZIP:ADD
   z s" custom/text/main.xml" WORD-MAIN$ ZIP:ADD
   z s" custom/stories/top.xml" s" <w:hdr xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:p><w:r><w:t>Header witness</w:t></w:r></w:p></w:hdr>" ZIP:ADD
   z s" stories/bottom.xml" s" <w:ftr xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:p><w:r><w:t>Footer witness</w:t></w:r></w:p></w:ftr>" ZIP:ADD
   z FINISH ;

: SHEET-CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Override PartName='/pkg/book/index.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/pkg/grid/questions.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/><Override PartName='/other/replies.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/></Types>" ;

: WRITE-SHEET ( str -- )
   NEW-PACKAGE {: z:ZIP:archive :}
   z s" [Content_Types].xml" SHEET-CONTENT$ ZIP:ADD
   z s" _rels/.rels" s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='workbook' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='/pkg/book/index.xml'/></Relationships>" ZIP:ADD
   z s" pkg/book/index.xml" s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets><sheet name='Questions' sheetId='8' r:id='q'/><sheet name='Replies' sheetId='13' r:id='a'/></sheets></workbook>" ZIP:ADD
   z s" pkg/book/_rels/index.xml.rels" s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='a' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='/other/replies.xml'/><Relationship Id='q' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='../grid/questions.xml'/></Relationships>" ZIP:ADD
   z s" pkg/grid/questions.xml" s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData><row r='3'><c r='B3' t='inlineStr'><is><t>Which option?</t></is></c></row></sheetData></worksheet>" ZIP:ADD
   z s" other/replies.xml" s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData><row r='3'><c r='B3' t='inlineStr'><is><t>Unassigned</t></is></c></row></sheetData></worksheet>" ZIP:ADD
   z FINISH ;

: MAIN ( -- )
   s" test-output/tender-office-package/relocated.docx" true WRITE-WORD
   s" test-output/tender-office-package/missing-main.docx" false WRITE-WORD
   s" test-output/tender-office-package/relocated.xlsx" WRITE-SHEET
   s" Tender Office OPC: generated three package witnesses" type cr ;

MAIN
;package
