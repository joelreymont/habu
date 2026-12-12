require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/byte-buffer.f

package TENDER-OFFICE-DOCX-TOKENS
private
create XML BUF:HDR-BYTES allot

: APPEND ( str ^a -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: X+ ( str -- ) XML APPEND ;
: BYTES$ ( ^a -- str ) BUF:SPAN$ BUF:BLEN>N >str ;

: PATH$ ( str -- str )
   {: ext:str :}
   PROP:BUF-RESET s" test-output/tender-office-docx-tokens/" PROP:BUF+
   ext PROP:BUF+ PROP:BUF$ ;

: EMPTY-ZIP$ ( -- str )
   S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: ROOT-REL$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: TOKENS+ ( -- )
   s" <w:p><w:r><w:t>A</w:t><w:tab/><w:t>B</w:t><w:br/><w:t>C</w:t><w:br w:type='textWrapping'/><w:t>D</w:t><w:br w:type='page'/><w:t>E</w:t><w:br w:type='column'/><w:t>F</w:t><w:cr/><w:t>G</w:t><w:noBreakHyphen/><w:t>H</w:t><w:softHyphen/><w:t>I</w:t><w:sym w:font='Symbol' w:char='F057'/><w:t>J</w:t></w:r></w:p>" X+ ;
: REVISIONS+ ( -- )
   s" <w:p><w:r><w:t>Keep</w:t></w:r><w:r><w:rPr><w:vanish/></w:rPr><w:t>Hidden</w:t></w:r><w:ins w:id='1' w:author='Fixture'><w:r><w:t>Insert</w:t></w:r></w:ins><w:del w:id='2' w:author='Fixture'><w:r><w:delText>Delete</w:delText></w:r></w:del><w:r><w:t>End</w:t></w:r></w:p>" X+ ;
: SIMPLE+ ( -- )
   s" <w:p><w:r><w:t>S:</w:t></w:r><w:fldSimple w:instr='AUTHOR'><w:r><w:t>Simple</w:t></w:r></w:fldSimple><w:r><w:t>!</w:t></w:r></w:p>" X+ ;
: COMPLEX+ ( -- )
   s" <w:p><w:r><w:t>C:</w:t></w:r><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>AUTH</w:instrText></w:r><w:r><w:instrText>OR</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>Complex</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r><w:r><w:t>!</w:t></w:r></w:p>" X+ ;
: LAYOUT-FIELD+ ( -- )
   s" <w:p><w:r><w:t>P:</w:t></w:r><w:fldSimple w:instr='PAGE'><w:r><w:t>123</w:t></w:r></w:fldSimple><w:r><w:t>!</w:t></w:r></w:p>" X+ ;
: EDGE-PARAGRAPHS+ ( -- )
   s" <w:p><w:r><w:t>U:</w:t></w:r><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>AUTHOR</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>Unended</w:t></w:r></w:p>" X+
   s" <w:p><w:r><w:t>Not a field result</w:t></w:r></w:p>" X+
   s" <w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr><w:r><w:t xml:space='preserve'>Hidden mark, </w:t></w:r></w:p><w:p><w:r><w:t>first owner.</w:t></w:r></w:p>" X+
   s" <w:p><w:pPr><w:rPr><w:del w:id='3' w:author='Fixture'/></w:rPr></w:pPr><w:r><w:t xml:space='preserve'>Deleted mark, </w:t></w:r></w:p><w:p><w:r><w:t>last owner.</w:t></w:r></w:p>" X+ ;
: INVALID-FIELD+ ( -- )
   s" <w:p><w:r><w:fldChar w:fldCharType='invalid'/></w:r></w:p>" X+ ;
: XML+ ( bool -- )
   {: broken:bool :}
   XML BUF:CLEAR
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body>" X+
   broken if INVALID-FIELD+ else TOKENS+ REVISIONS+ SIMPLE+ COMPLEX+ LAYOUT-FIELD+ EDGE-PARAGRAPHS+ then
   s" </w:body></w:document>" X+ ;
: MATERIALIZE ( str bool -- )
   {: filename:str broken:bool :}
   broken XML+
   filename PATH$ EMPTY-ZIP$ FS:WRITE-ALL
   filename PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-REL$ ZIP:ADD
   z s" word/document.xml" XML BYTES$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;
: MAIN ( -- )
   s" paragraph-fields.docx" false MATERIALIZE
   s" invalid-field.docx" true MATERIALIZE
   XML BUF:DISPOSE
   s" tender-office-docx-tokens: positive and invalid field fixtures generated" type cr ;
MAIN
;package
