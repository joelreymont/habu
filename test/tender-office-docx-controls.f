require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/byte-buffer.f

package TENDER-OFFICE-DOCX-CONTROLS
private
create XML BUF:HDR-BYTES allot

: APPEND ( str ^a -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: X+ ( str -- ) XML APPEND ;
: BYTES$ ( ^a -- str ) BUF:SPAN$ BUF:BLEN>N >str ;

: PATH$ ( str -- str )
   {: ext:str :}
   PROP:BUF-RESET s" test-output/tender-office-docx-controls/" PROP:BUF+
   ext PROP:BUF+ PROP:BUF$ ;

: EMPTY-ZIP$ ( -- str )
   S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: ROOT-REL$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: BODY-OPEN ( -- )
   XML BUF:CLEAR
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main' xmlns:w14='http://schemas.microsoft.com/office/word/2010/wordml'><w:body>" X+ ;
: BODY-CLOSE ( -- ) s" </w:body></w:document>" X+ ;
: SDT-OPEN ( -- ) s" <w:sdt><w:sdtPr>" X+ ;
: SDT-CONTENT-OPEN ( -- ) s" </w:sdtPr><w:sdtContent>" X+ ;
: SDT-CLOSE ( -- ) s" </w:sdtContent></w:sdt>" X+ ;
: RUN+ ( str -- ) s" <w:r><w:t>" X+ X+ s" </w:t></w:r>" X+ ;
: SIZED-P ( str str -- )
   {: properties:str body:str :}
   s" <w:p>" X+ SDT-OPEN properties X+ SDT-CONTENT-OPEN body RUN+
   SDT-CLOSE s" </w:p>" X+ ;
: MODERN ( str str -- )
   {: checked:str body:str :}
   s" <w:p>" X+ SDT-OPEN
   s" <w14:checkbox>" X+ checked X+ s" </w14:checkbox>" X+
   SDT-CONTENT-OPEN body RUN+ SDT-CLOSE s" </w:p>" X+ ;
: LEGACY-BOX ( str -- )
   {: metadata:str :}
   s" <w:p><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:name w:val='legacy-box'/><w:checkBox>" X+
   metadata X+
   s" </w:checkBox></w:ffData></w:fldChar></w:r><w:r><w:instrText>FORMCHECKBOX</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>" X+ ;
: LEGACY-TEXT+ ( -- )
   s" <w:p><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:name w:val='legacy-text'/><w:helpText w:val='Hint'/><w:statusText/><w:textInput><w:type w:val='regular'/><w:default w:val='Initial'/><w:maxLength w:val='24'/><w:format w:val='Uppercase'/></w:textInput></w:ffData></w:fldChar></w:r><w:r><w:instrText>FORMTEXT</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>Typed</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>" X+ ;
: LEGACY-TEXT-SPARSE+ ( -- )
   s" <w:p><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:textInput><w:default/></w:textInput></w:ffData></w:fldChar></w:r><w:r><w:instrText>FORMTEXT</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>Sparse</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>" X+ ;
: POSITIVE+ ( -- )
   BODY-OPEN
   s" <w:default/><w:checked w:val='0'/>" LEGACY-BOX
   s" <w:default w:val='on'/>" LEGACY-BOX
   s" " LEGACY-BOX
   s" <w:checked/>" LEGACY-BOX
   s" <w14:checked w14:val='true'/>" s" modern true" MODERN
   s" <w14:checked w14:val='0'/>" s" modern false" MODERN
   s" <w14:checked/>" s" modern implicit" MODERN
   s" " s" modern absent" MODERN
   s" <w:comboBox><w:listItem w:value='a' w:displayText='Alpha'/><w:listItem w:value='b' w:displayText='Beta'/><w:listItem/></w:comboBox>" s" Alpha" SIZED-P
   s" <w:dropDownList><w:listItem w:value='x' w:displayText='X-ray'/><w:listItem w:displayText='No token'/><w:listItem w:value='no-label'/></w:dropDownList>" s" X-ray" SIZED-P
   s" <w:alias w:val='Bid date'/><w:tag w:val='date-stamp'/><w:date w:fullDate='2026-12-12T00:00:00Z'><w:dateFormat w:val='dd MMM yyyy'/><w:lid w:val='en-US'/></w:date>" s" 12 Dec 2026" SIZED-P
   s" <w:p>" X+ SDT-OPEN s" <w:group/><w:tag w:val='parent'/>" X+ SDT-CONTENT-OPEN
   s" Before" RUN+ SDT-OPEN s" <w:text/><w:tag w:val='child'/>" X+ SDT-CONTENT-OPEN
   s" Child" RUN+ SDT-CLOSE s" After" RUN+ SDT-CLOSE s" </w:p>" X+
   s" <w:docPartObj/>" s" object choice" SIZED-P
   s" <w:docPartList/>" s" list choice" SIZED-P
   s" <w:showingPlcHdr/><w:lock w:val='sdtLocked'/><w:alias/><w:tag w:val=''/>" s" Prompt" SIZED-P
   s" <w:text/>" s" No metadata" SIZED-P
   LEGACY-TEXT+ LEGACY-TEXT-SPARSE+
   BODY-CLOSE ;
: BAD-LEGACY+ ( -- )
   BODY-OPEN s" <w:checked w:val='invalid'/>" LEGACY-BOX BODY-CLOSE ;
: BAD-MODERN+ ( -- )
   BODY-OPEN s" <w14:checked w14:val='invalid'/>" s" invalid state" MODERN BODY-CLOSE ;
: SAVE ( str -- )
   {: filename:str :}
   filename PATH$ EMPTY-ZIP$ FS:WRITE-ALL
   filename PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-REL$ ZIP:ADD
   z s" word/document.xml" XML BYTES$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;
: MAIN ( -- )
   POSITIVE+ s" control-matrix.docx" SAVE
   BAD-LEGACY+ s" invalid-legacy.docx" SAVE
   BAD-MODERN+ s" invalid-modern.docx" SAVE
   XML BUF:DISPOSE
   s" tender-office-docx-controls: three witnesses generated" type cr ;
MAIN
;package
