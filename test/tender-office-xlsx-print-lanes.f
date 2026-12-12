\ Native source templates for print views, an explicit unsupported drawing,
\ and extended validations. Keep valid and intentional rejection inputs
\ distinct. Run after mkdir -p test-output/tender-office-diverse/xlsx-print.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package TENDER-XLSX-PRINT-LANES
private

: B+ ( str -- ) PROP:BUF+ ;
: PATH$ ( n -- str )
   dup 0= if drop s" test-output/tender-office-diverse/xlsx-print/print-views.xlsx" exit then
   1 = if s" test-output/tender-office-diverse/xlsx-print/stray-row.xlsx"
   else s" test-output/tender-office-diverse/xlsx-print/x14-missing-wrapper.xlsx" then ;

: CONTENT-TYPES$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/xl/workbook.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/xl/worksheets/sheet1.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/></Types>" ;
: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='xl/workbook.xml'/></Relationships>" ;
: WORKBOOK$ ( -- str )
   s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets><sheet name='Print' sheetId='1' r:id='rId1'/></sheets></workbook>" ;
: BOOK-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='worksheets/sheet1.xml'/></Relationships>" ;

: SHEET-START ( -- )
   s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships' xmlns:x14='http://schemas.microsoft.com/office/spreadsheetml/2009/9/main' xmlns:xm='http://schemas.microsoft.com/office/excel/2006/main'>" B+ ;
: SHEET-VIEWS ( -- )
   s" <sheetViews><sheetView workbookViewId='0'><pane xSplit='1' ySplit='1' topLeftCell='B2' state='frozen'/><selection activeCell='B2' sqref='B2'/></sheetView></sheetViews>" B+ ;
: DATA ( -- )
   s" <sheetData><row r='2'><c r='B2' t='inlineStr'><is><t>Keep the sheet readable</t></is></c></row><row r='3'><c r='B3' t='inlineStr'><is><t>yes</t></is></c></row></sheetData>" B+ ;
: PAGE-TEXT ( -- )
   s" <headerFooter differentOddEven='1' differentFirst='1'>" B+
   s" <oddHeader>&amp;COdd heading _x0041_&#13;!</oddHeader><oddFooter>Odd footer</oddFooter>" B+
   s" <evenHeader>Even heading</evenHeader><evenFooter>Even footer</evenFooter>" B+
   s" <firstHeader>First heading</firstHeader><firstFooter>First footer</firstFooter></headerFooter>" B+ ;
: CUSTOM-VIEWS ( -- )
   s" <customSheetViews>" B+
   s" <customSheetView guid='{2A12E095-40DF-4D8B-A01F-6BFB96865441}'><pane xSplit='2' state='frozen'/>" B+
   s" <headerFooter differentOddEven='1' differentFirst='1'><oddHeader>Local odd heading</oddHeader><oddFooter>Local odd footer</oddFooter>" B+
   s" <evenHeader>Local even heading</evenHeader><evenFooter>Local even footer</evenFooter><firstHeader>Local first heading</firstHeader><firstFooter>Local first footer</firstFooter></headerFooter>" B+
   s" </customSheetView>" B+
   s" <customSheetView guid='{C5241937-48BE-4880-8BA2-7D7B1451A4CA}'><headerFooter><oddHeader>Second view heading</oddHeader><oddFooter/></headerFooter><unsupportedViewElement/></customSheetView>" B+
   s" </customSheetViews>" B+ ;
: EXTENSIONS ( bool -- )
   {: wrapped:bool :}
   s" <extLst><ext uri='{CCE6A557-97BC-4B89-ADB6-D9C93CAAB3DF}'><x14:dataValidations count='2'>" B+
   s" <x14:dataValidation type='list' allowBlank='1'><x14:formula1>" B+
   wrapped if s" <xm:f>" B+ then s" &quot;yes,no&quot;" B+ wrapped if s" </xm:f>" B+ then
   s" </x14:formula1><xm:sqref>B3 C4</xm:sqref></x14:dataValidation>" B+
   s" <x14:dataValidation type='whole' operator='between'><x14:formula1><xm:f>2</xm:f></x14:formula1><x14:formula2><xm:f>7</xm:f></x14:formula2><xm:sqref>D5</xm:sqref></x14:dataValidation>" B+
   s" </x14:dataValidations></ext><ext uri='urn:fixture:ignore'><ignoredFutureItem/></ext></extLst>" B+ ;
: WORKSHEET ( n -- )
   {: fixture:n :}
   PROP:BUF-RESET SHEET-START SHEET-VIEWS DATA
   fixture 1 = if s" <row r='3'><c r='A3'/></row>" B+ then
   CUSTOM-VIEWS PAGE-TEXT s" <drawingHF r:id='rIdFuture'/>" B+
   fixture 2 <> EXTENSIONS s" </worksheet>" B+ ;

: BUILD ( n -- )
   {: fixture:n :}
   fixture PATH$ S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   fixture PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT-TYPES$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   z s" xl/workbook.xml" WORKBOOK$ ZIP:ADD
   z s" xl/_rels/workbook.xml.rels" BOOK-RELS$ ZIP:ADD
   fixture WORKSHEET z s" xl/worksheets/sheet1.xml" PROP:BUF$ ZIP:ADD
   z dup $00210000 ZIP:STAMP ZIP:COMMIT ;
: MAIN ( -- )
   3 0 ?do i BUILD loop
   s" tender-office-xlsx-print-lanes: wrote normal and two malformed witnesses" type cr ;

MAIN
;package
