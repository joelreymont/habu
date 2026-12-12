\ Four feature-isolating DOCX cases: gridSpan/vMerge crossed with inline
\ text/rich content controls. Keep these independent of the mixed campaign.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/byte-buffer.f

package TENDER-OFFICE-DOCX-PARSER-LANES
private
variable WIDTH
variable KIND
create XML BUF:HDR-BYTES allot

: APPEND ( str ^a -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: X+ ( str -- ) XML APPEND ;
: BYTES$ ( ^a -- str ) BUF:SPAN$ BUF:BLEN>N >str ;

: PATH$ ( str -- str )
   {: ext:str :}
   PROP:BUF-RESET s" test-output/tender-office-docx-parser-lanes/" PROP:BUF+
   WIDTH @ FMT:INT$ PROP:BUF+ s" -" PROP:BUF+
   KIND @ FMT:INT$ PROP:BUF+ ext PROP:BUF+ PROP:BUF$ ;

: EMPTY-ZIP$ ( -- str )
   S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: ROOT-REL$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: GRID-COLUMNS ( -- )
   WIDTH @ 1+ 0 ?do s" <w:gridCol w:w='2400'/>" X+ loop ;
: MERGED-START ( bool -- )
   {: start:bool :}
   s" <w:tc><w:tcPr><w:gridSpan w:val='" X+ WIDTH @ FMT:INT$ X+
   s" '/>" X+
   start if s" <w:vMerge w:val='restart'/>" else s" <w:vMerge/>" then X+
   s" </w:tcPr>" X+ ;
: PLAIN-P ( str -- ) s" <w:p><w:r><w:t>" X+ X+ s" </w:t></w:r></w:p>" X+ ;
: TABLE+ ( -- )
   s" <w:tbl><w:tblGrid>" X+ GRID-COLUMNS s" </w:tblGrid><w:tr>" X+
   true MERGED-START s" Merged requirement" PLAIN-P s" </w:tc><w:tc>" X+
   s" Row zero decoy" PLAIN-P s" </w:tc></w:tr><w:tr>" X+
   false MERGED-START s" <w:p/></w:tc><w:tc>" X+
   s" Row one decoy" PLAIN-P s" </w:tc></w:tr></w:tbl>" X+ ;
: CONTROL+ ( -- )
   s" <w:p><w:sdt><w:sdtPr><w:id w:val='15'/><w:alias w:val='Tender response'/><w:tag w:val='bid-response'/>" X+
   KIND @ 0= if s" <w:text w:multiLine='1'/>" X+ then
   s" </w:sdtPr><w:sdtContent><w:r><w:t>Replace me</w:t></w:r></w:sdtContent></w:sdt></w:p>" X+ ;
: XML+ ( -- )
   XML BUF:CLEAR
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body>" X+
   s" Tender question" PLAIN-P CONTROL+ TABLE+
   s" Keep this final note" PLAIN-P
   s" </w:body></w:document>" X+ ;
: MATERIALIZE ( n n -- )
   KIND ! WIDTH ! XML+
   s" .docx" PATH$ EMPTY-ZIP$ FS:WRITE-ALL
   s" .docx" PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-REL$ ZIP:ADD
   z s" word/document.xml" XML BYTES$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;
: MAIN ( -- )
   2 0 MATERIALIZE 2 1 MATERIALIZE 3 0 MATERIALIZE 3 1 MATERIALIZE
   XML BUF:DISPOSE
   s" tender-office-docx-parser-lanes: four fixtures generated" type cr ;
MAIN
;package
