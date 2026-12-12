\ Native property-generated Office packages. Run from Habu root after
\ mkdir -p test-output/tender-office. Every case's path is derived solely
\ from the draws; replay and shrinking do not depend on a case counter.
\ The TSV is the source-coordinate oracle, not extracted from the package.
\ These tests prove ZIP/package materialization, not Zen roundtrips.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f

package TENDER-DOC-PROP
private

TYPED-VARIABLE RUN PROP:config
create PATH 128 allot
variable PATH-LEN

: B+ ( str -- ) PROP:BUF+ ;
: N+ ( n -- ) FMT:INT$ B+ ;
: TAB+ ( -- ) 9 PROP:BUF-C+ ;
: LF+ ( -- ) 10 PROP:BUF-C+ ;
: PATH$ ( -- str ) PATH PATH-LEN @ >str ;

: SET-PATH ( str n n n str -- )
   {: format:str layout:n count:n flavor:n suffix:str :}
   PROP:BUF-RESET s" test-output/tender-office/" B+ format B+
   s" -" B+ layout N+ s" -" B+ count N+ s" -" B+ flavor N+ suffix B+
   PROP:BUF$ {: p:str :}
   p STR:LEN 128 > if s" fixture path exceeds buffer" PROP:FAIL then
   p STR:DATA PATH p STR:LEN BYTE-COPY
   p STR:LEN PATH-LEN ! ;

: EMPTY-ZIP$ ( -- str )
   S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" ;

: NEW-ZIP ( -- ZIP:archive )
   PATH$ EMPTY-ZIP$ FS:WRITE-ALL
   PATH$ ZIP:EDIT ;

: FINISH-ZIP ( ZIP:archive -- )
   dup $00210000 ZIP:STAMP ZIP:COMMIT ;

: CHECK-MEMBER ( n str -- )
   {: count:n name:str :}
   PATH$ ZIP:OPEN {: z:ZIP:archive :}
   z ZIP:COUNT {: actual:n :}
   z actual 1- ZIP:ENTRY {: e:ZIP:entry :}
   z e ZIP:NAME$ name STR:= {: named:bool :}
   z e ZIP:READ PROP:BUF$ STR:= {: intact:bool :}
   z ZIP:CLOSE
   actual count s" package member count" PROP:AGREE
   named 0= if s" main part name differs" PROP:FAIL then
   intact 0= if s" main part bytes differ" PROP:FAIL then ;

: CONTENT-WORD$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: CONTENT-EXCEL$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/xl/workbook.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/xl/worksheets/sheet1.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/></Types>" ;

: ROOT-REL$ ( bool -- str )
   if s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>"
   else s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='xl/workbook.xml'/></Relationships>" then ;

: BOOK$ ( -- str )
   s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets><sheet name='Tender' sheetId='1' r:id='rId1'/></sheets></workbook>" ;

: BOOK-REL$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='worksheets/sheet1.xml'/></Relationships>" ;

\ The same semantic text is rendered as XML or plain TSV, not parsed back
\ from one into the other. Use ampersand/angle brackets to exercise escaping.
: QUESTION+ ( n n bool -- )
   {: ordinal:n flavor:n xml:bool :}
   s" Question " B+ ordinal 1+ N+ s" : " B+
   flavor 0= if s" Describe quality controls?" B+ exit then
   flavor 1 = if
      s" Explain safety " B+ xml if s" &amp;" else s" &" then B+
      s" risk management?" B+ exit
   then
   s" Confirm tolerance " B+ xml if s" &lt;" else s" <" then B+
   s" 5 mm?" B+ ;

: SLOT+ ( n -- )
   s" Response " B+ 1+ N+ s" : [pending]" B+ ;

: W-P-OPEN ( -- ) s" <w:p><w:r><w:t>" B+ ;
: W-P-CLOSE ( -- ) s" </w:t></w:r></w:p>" B+ ;

: W-PAIR ( n n n -- )
   {: ordinal:n layout:n flavor:n :}
   layout 1 = if s" <w:tr><w:tc>" B+ then
   W-P-OPEN ordinal flavor true QUESTION+ W-P-CLOSE
   layout 1 = if s" </w:tc><w:tc>" B+ then
   W-P-OPEN ordinal SLOT+ W-P-CLOSE
   layout 1 = if s" </w:tc></w:tr>" B+ then ;

: WORD-XML ( n n n -- )
   {: layout:n count:n flavor:n :}
   PROP:BUF-RESET
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body>" B+
   layout 1 = if s" <w:tbl><w:tblGrid><w:gridCol w:w='4800'/><w:gridCol w:w='4800'/></w:tblGrid>" B+ then
   count 0 ?do i layout flavor W-PAIR loop
   layout 1 = if s" </w:tbl>" B+ then
   s" </w:body></w:document>" B+ ;

: DOCX ( n n n -- )
   {: layout:n count:n flavor:n :}
   s" docx" layout count flavor s" .docx" SET-PATH
   NEW-ZIP {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT-WORD$ ZIP:ADD
   z s" _rels/.rels" true ROOT-REL$ ZIP:ADD
   layout count flavor WORD-XML
   z s" word/document.xml" PROP:BUF$ ZIP:ADD
   z FINISH-ZIP
   3 s" word/document.xml" CHECK-MEMBER ;

: SHEET-ROW ( n n -- n )
   {: ordinal:n layout:n :}
   layout 0= if ordinal 2 + else ordinal 2 * 3 + then ;

: Q-COL$ ( n -- str ) 0= if s" A" else s" B" then ;
: A-COL$ ( n -- str ) 0= if s" B" else s" D" then ;

: X-CELL-OPEN ( str n -- )
   {: col:str row:n :}
   s" <c r='" B+ col B+ row N+ s" ' t='inlineStr'><is><t>" B+ ;
: X-CELL-CLOSE ( -- ) s" </t></is></c>" B+ ;

: X-PAIR ( n n n -- )
   {: ordinal:n layout:n flavor:n :}
   ordinal layout SHEET-ROW {: row:n :}
   s" <row r='" B+ row N+ s" '>" B+
   layout Q-COL$ row X-CELL-OPEN ordinal flavor true QUESTION+ X-CELL-CLOSE
   layout A-COL$ row X-CELL-OPEN ordinal SLOT+ X-CELL-CLOSE
   s" </row>" B+ ;

: SHEET-XML ( n n n -- )
   {: layout:n count:n flavor:n :}
   PROP:BUF-RESET
   s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData><row r='1'>" B+
   layout Q-COL$ 1 X-CELL-OPEN s" Question" B+ X-CELL-CLOSE
   layout A-COL$ 1 X-CELL-OPEN s" Response" B+ X-CELL-CLOSE
   s" </row>" B+
   count 0 ?do i layout flavor X-PAIR loop
   s" </sheetData></worksheet>" B+ ;

: XLSX ( n n n -- )
   {: layout:n count:n flavor:n :}
   s" xlsx" layout count flavor s" .xlsx" SET-PATH
   NEW-ZIP {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT-EXCEL$ ZIP:ADD
   z s" _rels/.rels" false ROOT-REL$ ZIP:ADD
   z s" xl/workbook.xml" BOOK$ ZIP:ADD
   z s" xl/_rels/workbook.xml.rels" BOOK-REL$ ZIP:ADD
   layout count flavor SHEET-XML
   z s" xl/worksheets/sheet1.xml" PROP:BUF$ ZIP:ADD
   z FINISH-ZIP
   5 s" xl/worksheets/sheet1.xml" CHECK-MEMBER ;

\ Oracle addresses are calculated from physical coordinates. In Word use
\ paragraph addresses (including table cell paragraphs), not text guesses.
: W-ADDRESS+ ( n n n -- )
   {: ordinal:n layout:n slot:n :}
   s" word/document.xml#body/" B+
   layout 0= if
      s" p[" B+ ordinal 2 * slot + N+ s" ]" B+
   else
      s" tbl[0]/tr[" B+ ordinal N+ s" ]/tc[" B+ slot N+ s" ]/p[0]" B+
   then ;

: X-ADDRESS+ ( n n n -- )
   {: ordinal:n layout:n slot:n :}
   s" xl/worksheets/sheet1.xml#" B+
   slot 0= if layout Q-COL$ else layout A-COL$ then B+
   ordinal layout SHEET-ROW N+ ;

: MANIFEST ( bool n n n -- )
   {: word:bool layout:n count:n flavor:n :}
   word if s" docx" else s" xlsx" then
   layout count flavor s" .tsv" SET-PATH
   PROP:BUF-RESET
   s" question_id" B+ TAB+ s" question_address" B+ TAB+ s" slot_address" B+
   TAB+ s" question_text" B+ TAB+ s" slot_text" B+ LF+
   count 0 ?do
      i 1+ N+ TAB+
      i layout 0 word if W-ADDRESS+ else X-ADDRESS+ then TAB+
      i layout 1 word if W-ADDRESS+ else X-ADDRESS+ then TAB+
      i flavor false QUESTION+ TAB+ i SLOT+ LF+
   loop
   PATH$ PROP:BUF$ FS:WRITE-ALL ;

: CASE-DRAWS ( -- n n n )
   2 PROP:RND% {: layout:n :}
   1 8 PROP:BETWEEN {: count:n :}
   3 PROP:RND% {: flavor:n :}
   s" layout=" layout PROP:NOTE-N
   s" count=" count PROP:NOTE-N
   s" flavor=" flavor PROP:NOTE-N
   layout count flavor ;

: WORD-CASE ( -- bool )
   CASE-DRAWS {: layout:n count:n flavor:n :}
   layout count flavor DOCX
   true layout count flavor MANIFEST true ;

: EXCEL-CASE ( -- bool )
   CASE-DRAWS {: layout:n count:n flavor:n :}
   layout count flavor XLSX
   false layout count flavor MANIFEST true ;

: MAIN ( -- )
   100 RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   RUN [: WORD-CASE ;] PROP:CHECK
   0= if s" DOCX materialization property failed" PROP:FAIL then
   RUN [: EXCEL-CASE ;] PROP:CHECK
   0= if s" XLSX materialization property failed" PROP:FAIL then
   s" tender-office: 100 DOCX and 100 XLSX package cases passed" type cr ;

MAIN
;package
