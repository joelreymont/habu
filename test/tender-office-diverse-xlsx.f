\ Run from the Habu root after mkdir -p test-output/tender-office-diverse/xlsx.
\ Each generated shape is a bounded draw. Seed and trial label the artifacts;
\ only the draw controls the layout and content.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f

package TENDER-XLSX-DIVERSE
private

TYPED-VARIABLE RUN PROP:config
create PATH 160 allot
variable PATH-LEN
variable SEED
variable TRIAL
variable SHAPE
1287931 constant FIRST-SEED
9567713 constant SECOND-SEED
100 constant TRIALS

: B+ ( str -- ) PROP:BUF+ ;
: N+ ( n -- ) FMT:INT$ B+ ;
: TAB+ ( -- ) 9 PROP:BUF-C+ ;
: LF+ ( -- ) 10 PROP:BUF-C+ ;
: PATH$ ( -- str ) PATH PATH-LEN @ >str ;

: SET-PATH ( str -- )
   {: suffix:str :}
   PROP:BUF-RESET s" test-output/tender-office-diverse/xlsx/xlsx-" B+
   SEED @ N+ s" -" B+ TRIAL @ N+ suffix B+
   PROP:BUF$ {: p:str :}
   p STR:LEN 160 > if s" fixture path exceeds buffer" PROP:FAIL then
   p STR:DATA PATH p STR:LEN BYTE-COPY p STR:LEN PATH-LEN ! ;

\ Mix distinct shape coordinates rather than varying text independently of layout.
: DRAW% ( n n n n -- n )
   {: sheet:n ordinal:n domain:n bound:n :}
   SHAPE @ 49999 * sheet 104729 * + ordinal 181081 * + domain 75011 * +
   dup 65521 mod * 1048583 mod bound mod ;
: SHEETS ( -- n ) 0 0 1 3 DRAW% 1+ ;
: PAIRS ( n -- n ) 0 2 5 DRAW% 2 + ;
: ROW# ( n n -- n )
   {: sheet:n ordinal:n :}
   sheet 0 3 7 DRAW% 3 + ordinal 4 * +
   sheet ordinal 4 3 DRAW% + ;
: Q-COL ( n n -- n ) 5 6 DRAW% ;
: A-COL ( n n -- n ) 6 6 DRAW% 7 + ;
: Q-SHARED? ( n n -- bool ) 7 2 DRAW% 0= ;
: A-SHARED? ( n n -- bool ) 8 2 DRAW% 0= ;
: FORMULA? ( n n -- bool ) 9 3 DRAW% 0= ;

: COL+ ( n -- ) 65 + PROP:BUF-C+ ;
: CELL+ ( n n -- ) {: col:n row:n :} col COL+ row N+ ;
: SHEET-NAME+ ( n -- ) s" Lot " B+ 1+ N+ ;
: SHEET-PART+ ( n -- ) s" worksheets/sheet" B+ 1+ N+ s" .xml" B+ ;
: ADDRESS+ ( n n n -- )
   {: sheet:n col:n row:n :}
   s" xl/" B+ sheet SHEET-PART+ s" #" B+ col row CELL+ ;

: LABEL+ ( n n -- )
   {: sheet:n ordinal:n :}
   sheet 1+ N+ s" ." B+ ordinal 1+ N+ ;
: QUESTION+ ( n n bool -- )
   {: sheet:n ordinal:n xml:bool :}
   s" Question " B+ sheet ordinal LABEL+ s" : " B+
   sheet ordinal 10 3 DRAW%
   dup 0= if drop s" Describe quality controls?" B+ exit then
   1 = if
      s" Explain safety " B+ xml if s" &amp;" else s" &" then B+
      s" risk management?" B+ exit
   then
   s" Confirm tolerance " B+ xml if s" &lt;" else s" <" then B+ s" 5 mm?" B+ ;
: SLOT+ ( n n -- )
   s" Response " B+ LABEL+ s" : [pending]" B+ ;

: SHARED-INDEX ( n n n -- n )
   {: sheet:n ordinal:n role:n :}
   sheet 12 * ordinal 2 * + role + ;

: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='xl/workbook.xml'/></Relationships>" ;

: CONTENT-TYPES ( -- )
   PROP:BUF-RESET
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/xl/workbook.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/xl/sharedStrings.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml'/>" B+
   SHEETS 0 ?do
      s" <Override PartName='/xl/" B+ i SHEET-PART+
      s" ' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/>" B+
   loop s" </Types>" B+ ;

: WORKBOOK ( -- )
   PROP:BUF-RESET
   s" <workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'><sheets>" B+
   SHEETS 0 ?do s" <sheet name='" B+ i SHEET-NAME+
      s" ' sheetId='" B+ i 1+ N+ s" ' r:id='rId" B+ i 1+ N+ s" '/>" B+
   loop s" </sheets></workbook>" B+ ;

: BOOK-RELS ( -- )
   PROP:BUF-RESET
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'>" B+
   SHEETS 0 ?do
      s" <Relationship Id='rId" B+ i 1+ N+
      s" ' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet' Target='" B+
      i SHEET-PART+ s" '/>" B+
   loop
   s" <Relationship Id='rId" B+ SHEETS 1+ N+
   s" ' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings' Target='sharedStrings.xml'/></Relationships>" B+ ;

: SHARED-STRINGS ( -- )
   PROP:BUF-RESET s" <sst xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'>" B+
   SHEETS 0 ?do
      6 0 ?do
         s" <si><t>" B+ j i true QUESTION+ s" </t></si><si><t>" B+
         j i SLOT+ s" </t></si>" B+
      loop
   loop s" </sst>" B+ ;

: CELL-OPEN ( n n -- )
   s" <c r='" B+ CELL+ s" '" B+ ;
: SHARED-CELL ( n n n -- )
   {: col:n row:n index:n :}
   col row CELL-OPEN s"  t='s'><v>" B+ index N+ s" </v></c>" B+ ;
: INLINE-OPEN ( n n -- )
   CELL-OPEN s"  t='inlineStr'><is><t>" B+ ;
: INLINE-CLOSE ( -- ) s" </t></is></c>" B+ ;
: X-QUESTION ( n n n -- )
   {: sheet:n ordinal:n row:n :}
   sheet ordinal Q-COL row
   sheet ordinal Q-SHARED? if sheet ordinal 0 SHARED-INDEX SHARED-CELL
   else INLINE-OPEN sheet ordinal true QUESTION+ INLINE-CLOSE then ;
: X-SLOT ( n n n -- )
   {: sheet:n ordinal:n row:n :}
   sheet ordinal A-COL row
   sheet ordinal A-SHARED? if sheet ordinal 1 SHARED-INDEX SHARED-CELL
   else INLINE-OPEN sheet ordinal SLOT+ INLINE-CLOSE then ;
: X-FORMULA ( n n -- )
   {: row:n ordinal:n :}
   13 row CELL-OPEN s" ><f>" B+ ordinal 1+ N+ s" +1</f><v>" B+
   ordinal 2 + N+ s" </v></c>" B+ ;

: X-ROW ( n n -- )
   {: sheet:n ordinal:n :}
   sheet ordinal ROW# {: row:n :}
   s" <row r='" B+ row N+ s" '>" B+
   sheet ordinal row X-QUESTION sheet ordinal row X-SLOT
   sheet ordinal FORMULA? if row ordinal X-FORMULA then
   s" </row>" B+ ;
\ Parser-dispatch witnesses live outside the generated answer coordinates.
: VALUE-WITNESSES ( -- )
   s" <row r='2'><c r='A2'><v>42.5</v></c><c r='B2' t='n'><v>-2</v></c><c r='C2' t='str'><v>Cached text</v></c><c r='D2' t='b'><v>1</v></c><c r='E2' t='e'><v>#DIV/0!</v></c><c r='F2' t='d'><v>2026-12-12</v></c><c r='G2'/><c r='H2' t='b'><v>0</v></c></row>" B+ ;
: WORKSHEET ( n -- )
   {: sheet:n :}
   PROP:BUF-RESET s" <worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData>" B+
   VALUE-WITNESSES sheet PAIRS 0 ?do sheet i X-ROW loop s" </sheetData></worksheet>" B+ ;

: SHEET-PATH$ ( n -- str )
   dup 0= if drop s" xl/worksheets/sheet1.xml" exit then
   1 = if s" xl/worksheets/sheet2.xml" else s" xl/worksheets/sheet3.xml" then ;

: SHEET-ZIP ( ZIP:archive n -- )
   {: z:ZIP:archive sheet:n :}
   sheet WORKSHEET z sheet SHEET-PATH$ PROP:BUF$ ZIP:ADD ;

: XLSX ( -- )
   s" .xlsx" SET-PATH
   PATH$ S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   PATH$ ZIP:EDIT {: z:ZIP:archive :}
   CONTENT-TYPES z s" [Content_Types].xml" PROP:BUF$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   WORKBOOK z s" xl/workbook.xml" PROP:BUF$ ZIP:ADD
   BOOK-RELS z s" xl/_rels/workbook.xml.rels" PROP:BUF$ ZIP:ADD
   SHARED-STRINGS z s" xl/sharedStrings.xml" PROP:BUF$ ZIP:ADD
   SHEETS 0 ?do z i SHEET-ZIP loop
   z dup $00210000 ZIP:STAMP ZIP:COMMIT ;

: TEXT-KIND+ ( bool -- ) if s" shared" else s" inline" then B+ ;
: MANIFEST-ROW ( n n -- )
   {: sheet:n ordinal:n :}
   sheet ordinal ROW# {: row:n :}
   sheet ordinal LABEL+ TAB+
   sheet SHEET-NAME+ TAB+
   sheet sheet ordinal Q-COL row ADDRESS+ TAB+
   sheet sheet ordinal A-COL row ADDRESS+ TAB+
   sheet ordinal false QUESTION+ TAB+ sheet ordinal SLOT+ TAB+
   sheet ordinal Q-SHARED? TEXT-KIND+ TAB+
   sheet ordinal A-SHARED? TEXT-KIND+ TAB+
   sheet ordinal FORMULA? if sheet 13 row ADDRESS+ then LF+ ;
: MANIFEST-SHEET ( n -- ) {: sheet:n :}
   sheet PAIRS 0 ?do sheet i MANIFEST-ROW loop ;
: MANIFEST ( -- )
   s" .tsv" SET-PATH PROP:BUF-RESET
   s" question_id" B+ TAB+ s" sheet" B+ TAB+ s" question_address" B+
   TAB+ s" slot_address" B+ TAB+ s" question_text" B+ TAB+ s" slot_text" B+
   TAB+ s" question_encoding" B+ TAB+ s" slot_encoding" B+ TAB+ s" formula_address" B+ LF+
   SHEETS 0 ?do i MANIFEST-SHEET loop
   PATH$ PROP:BUF$ FS:WRITE-ALL ;

: DRAW-CASE ( -- bool )
   1 50000 PROP:BETWEEN SHAPE !
   XLSX MANIFEST 1 TRIAL +! true ;
: RUN-SEED ( n -- )
   dup SEED ! RUN PROP-CONFIG:SEED ! 1 TRIAL !
   TRIALS RUN PROP-CONFIG:COUNT !
   RUN [: DRAW-CASE ;] PROP:CHECK 0= if s" XLSX materialization failed" PROP:FAIL then ;
: MAIN ( -- )
   FIRST-SEED RUN-SEED SECOND-SEED RUN-SEED
   s" tender-office-diverse: 100 XLSX draws from each of 2 seeds" type cr ;

MAIN
;package
