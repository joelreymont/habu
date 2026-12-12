\ Native header/footer VML witness plus individually named intentional layout skips.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package TENDER-XLSX-HFVML
private

: B+ ( str -- ) PROP:BUF+ ;
: PATH$ ( -- str ) s" test-output/tender-office-diverse/xlsx-hfvml/header-vml.xlsx" ;

: CONTENT-TYPES$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Default Extension='vml' ContentType='application/vnd.openxmlformats-officedocument.vmlDrawing'/><Default Extension='png' ContentType='image/png'/><Override PartName='/xl/workbook.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/xl/worksheets/sheet1.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/></Types>" ;
: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='xl/workbook.xml'/></Relationships>" ;
: WORKBOOK$ ( -- str )
   s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets><sheet name='Header image' sheetId='1' r:id='rId1'/></sheets></workbook>" ;
: BOOK-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='worksheets/sheet1.xml'/></Relationships>" ;

: SHEET-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/vmlDrawing' Target='../drawings/vmlHeader.vml'/></Relationships>" ;
: VML-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/image' Target='../media/logo.png'/><Relationship Id='rId2' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/image' Target='../media/absent.png'/></Relationships>" ;
: VML$ ( -- str )
   s" <xml xmlns:v='urn:schemas-microsoft-com:vml' xmlns:o='urn:schemas-microsoft-com:office:office' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><v:shape id='LH'><v:imagedata o:relid='rId1'/></v:shape><v:shape id='RH'><v:imagedata r:id='rId1'/></v:shape><v:shape id='CF'><v:imagedata r:id='rId2'/></v:shape></xml>" ;
: IMAGE$ ( -- str )
   S\" \x89\x50\x4e\x47\x0d\x0a\x1a\x0a\x00\x00\x00\x0d\x49\x48\x44\x52\x00\x00\x00\x01\x00\x00\x00\x01\x08\x02\x00\x00\x00\x90\x77\x53\xde\x00\x00\x00\x0c\x49\x44\x41\x54\x78\x9c\x63\x10\xd0\xf1\x05\x00\x00\xd9\x00\x8a\x36\x0b\x3d\xd7\x00\x00\x00\x00\x49\x45\x4e\x44\xae\x42\x60\x82" ;

: FORMATTING ( -- )
   s" <sheetPr/><sheetData><row r='1'><c r='A1' t='inlineStr'><is><t>Primary cell</t></is></c></row></sheetData>" B+
   s" <sheetCalcPr/><sortState/><dataConsolidate/><phoneticPr/><conditionalFormatting/>" B+
   s" <printOptions/><pageMargins/><pageSetup/>" B+
   s" <headerFooter><oddHeader>&amp;L&amp;G</oddHeader></headerFooter>" B+
   s" <rowBreaks/><colBreaks/><cellWatches/><ignoredErrors/>" B+
   s" <legacyDrawingHF r:id='rId1'/><webPublishItems/><tableParts/>" B+
   s" <unrecognizedLayoutSentinel/>" B+ ;
: SHEET ( -- )
   PROP:BUF-RESET
   s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'>" B+
   FORMATTING s" </worksheet>" B+ ;
: MAIN ( -- )
   PATH$ S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT-TYPES$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   z s" xl/workbook.xml" WORKBOOK$ ZIP:ADD
   z s" xl/_rels/workbook.xml.rels" BOOK-RELS$ ZIP:ADD
   z s" xl/worksheets/_rels/sheet1.xml.rels" SHEET-RELS$ ZIP:ADD
   z s" xl/drawings/vmlHeader.vml" VML$ ZIP:ADD
   z s" xl/drawings/_rels/vmlHeader.vml.rels" VML-RELS$ ZIP:ADD
   z s" xl/media/logo.png" IMAGE$ ZIP:ADD
   SHEET z s" xl/worksheets/sheet1.xml" PROP:BUF$ ZIP:ADD
   z dup $00210000 ZIP:STAMP ZIP:COMMIT
   s" tender-office-xlsx-hfvml: wrote header VML and layout skip witnesses" type cr ;

MAIN
;package
