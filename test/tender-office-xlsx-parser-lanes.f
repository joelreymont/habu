\ Canonical branch witnesses: fixed geometry makes the parser acceptance
\ assertions independent of any random draw. The companion generated suite
\ covers shuffled combinations and exercises the same real XLSX reader.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package TENDER-XLSX-LANES
private

: B+ ( str -- ) PROP:BUF+ ;
: PATH$ ( -- str )
   s" test-output/tender-office-diverse/xlsx-lanes/worksheet-semantics.xlsx" ;
: CONTENT-TYPES ( -- )
   PROP:BUF-RESET
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'>" B+
   s" <Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/>" B+
   s" <Default Extension='xml' ContentType='application/xml'/>" B+
   s" <Override PartName='/xl/workbook.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/>" B+
   s" <Override PartName='/xl/worksheets/sheet1.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/>" B+
   s" <Override PartName='/xl/worksheets/sheet2.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/>" B+
   s" </Types>" B+ ;

: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='xl/workbook.xml'/></Relationships>" ;
: WORKBOOK$ ( -- str )
   s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets><sheet name='Bid' sheetId='1' r:id='rId1'/><sheet name='Options' sheetId='2' r:id='rId2'/></sheets><definedNames><definedName name='BidChoices'>Options!$A$2:$A$3</definedName></definedNames></workbook>" ;
: BOOK-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='worksheets/sheet1.xml'/><Relationship Id='rId2' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='worksheets/sheet2.xml'/></Relationships>" ;
: LINKS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rIdLink' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink' Target='https://example.invalid/tender?ref=1&amp;format=xlsx' TargetMode='External'/></Relationships>" ;
: OPTIONS$ ( -- str )
   s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData><row r='2'><c r='A2' t='inlineStr'><is><t>Alpha</t></is></c></row><row r='3'><c r='A3' t='inlineStr'><is><t>Beta</t></is></c></row></sheetData></worksheet>" ;

: GEOMETRY ( -- )
   s" <dimension ref='A1:I9'/><sheetFormatPr defaultRowHeight='15' zeroHeight='1'/>" B+
   s" <cols><col min='2' max='3' width='10' hidden='1'/><col min='4' max='4' hidden='0'/><col min='5' max='5' width='8'/></cols>" B+ ;
: ROWS ( -- )
   s" <sheetData><row r='2' hidden='0'><c r='A2' t='inlineStr'><is><t>Bid section</t></is></c></row>" B+
   s" <row r='3' hidden='1'><c r='B3' t='inlineStr'><is><t>Yes</t></is></c></row>" B+
   s" <row r='4'><c r='B4' t='inlineStr'><is><t>Gamma</t></is></c><c r='C4' t='inlineStr'><is><t>Alpha</t></is></c><c r='D4' t='inlineStr'><is><t>Beta</t></is></c></row>" B+
   s" <row r='5' hidden='0'><c r='B5' t='inlineStr'><is><t>Locked</t></is></c><c r='E5' t='inlineStr'><is><t>Tender link</t></is></c><c r='F5' t='inlineStr'><is><t>Local link</t></is></c></row>" B+
   s" <row r='7' hidden='0'><c r='A7' t='inlineStr'><is><t>Second block</t></is></c></row></sheetData>" B+ ;
: PROTECTION ( -- )
   s" <sheetProtection sheet='1'/>" B+
   s" <protectedRanges><protectedRange name='Public' sqref='B3:D4 F5'/><protectedRange name='Guarded' sqref='B5' password='ABCD'/></protectedRanges>" B+ ;
: MERGES-FILTER ( -- )
   s" <autoFilter ref='A2:F5'/><mergeCells count='2'><mergeCell ref='A2:D2'/><mergeCell ref='A7:A8'/></mergeCells>" B+ ;
: VALIDATIONS ( -- )
   s" <dataValidations count='4'><dataValidation type='list' allowBlank='0' showInputMessage='1' promptTitle='Bid' prompt='Pick one' sqref='B3'><formula1>&quot;Yes,No,Gamma&quot;</formula1></dataValidation>" B+
   s" <dataValidation type='list' allowBlank='1' sqref='C4 D4'><formula1>Options!$A$2:$A$3</formula1></dataValidation>" B+
   s" <dataValidation type='list' sqref='B4'><formula1>BidChoices</formula1></dataValidation>" B+
   s" <dataValidation type='whole' operator='between' sqref='I9'><formula1>1</formula1><formula2>10</formula2></dataValidation></dataValidations>" B+ ;
: LINKS ( -- )
   s" <hyperlinks><hyperlink ref='E5' r:id='rIdLink' tooltip='External link'/><hyperlink ref='F5' location='Options!A2' display='Local link'/></hyperlinks>" B+ ;
: BID ( -- )
   PROP:BUF-RESET
   s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'>" B+
   GEOMETRY ROWS PROTECTION MERGES-FILTER VALIDATIONS LINKS s" </worksheet>" B+ ;

: MAIN ( -- )
   PATH$ S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   PATH$ ZIP:EDIT {: z:ZIP:archive :}
   CONTENT-TYPES z s" [Content_Types].xml" PROP:BUF$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   z s" xl/workbook.xml" WORKBOOK$ ZIP:ADD
   z s" xl/_rels/workbook.xml.rels" BOOK-RELS$ ZIP:ADD
   z s" xl/worksheets/_rels/sheet1.xml.rels" LINKS$ ZIP:ADD
   z s" xl/worksheets/sheet2.xml" OPTIONS$ ZIP:ADD
   BID z s" xl/worksheets/sheet1.xml" PROP:BUF$ ZIP:ADD
   z dup $00210000 ZIP:STAMP ZIP:COMMIT
   s" tender-office-xlsx-parser-lanes: wrote worksheet semantic witnesses" type cr ;

MAIN
;package
