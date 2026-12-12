\ Canonical witnesses: notes share a numeric id but not a relationship kind.
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package TENDER-OFFICE-DOCX-STORIES
private
: NEW-PACKAGE ( str -- ZIP:archive )
   {: path:str :}
   path S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   path ZIP:EDIT ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/><Override PartName='/word/footnotes.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml'/><Override PartName='/word/endnotes.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.endnotes+xml'/><Override PartName='/word/comments.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.comments+xml'/></Types>" ;

: ROOT-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: WORD-RELS$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='foot' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes' Target='footnotes.xml'/><Relationship Id='end' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/endnotes' Target='endnotes.xml'/><Relationship Id='comment' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/comments' Target='comments.xml'/></Relationships>" ;

: MAIN-POSITIVE$ ( -- str )
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body><w:p><w:r><w:t>AΩ</w:t><w:footnoteReference w:id='7'/><w:t>B</w:t><w:endnoteReference w:id='0007'/><w:t>C</w:t><w:commentReference w:id='7'/><w:t>D</w:t></w:r></w:p></w:body></w:document>" ;

: MAIN-BROKEN$ ( -- str )
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body><w:p><w:r><w:t>AΩ</w:t><w:footnoteReference w:id='99'/><w:t>B</w:t><w:endnoteReference w:id='oops'/><w:t>C</w:t><w:commentReference/><w:t>D</w:t></w:r></w:p></w:body></w:document>" ;

: FOOT$ ( -- str )
   s" <w:footnotes xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:footnote w:type='separator' w:id='-1'><w:p><w:r><w:separator/></w:r></w:p></w:footnote><w:footnote w:type='continuationSeparator' w:id='0'><w:p><w:r><w:continuationSeparator/></w:r></w:p></w:footnote><w:footnote w:type='continuationNotice' w:id='1'><w:p><w:r><w:t>Layout only</w:t></w:r></w:p></w:footnote><w:footnote w:id='0007'><w:p><w:r><w:footnoteRef/><w:t>Footnote witness</w:t></w:r></w:p><w:p><w:r><w:t>Second footnote paragraph</w:t></w:r></w:p></w:footnote></w:footnotes>" ;

: FOOT-DUPLICATE$ ( -- str )
   s" <w:footnotes xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:footnote w:id='0007'><w:p><w:r><w:t>First lexical ID</w:t></w:r></w:p></w:footnote><w:footnote w:id='7'><w:p><w:r><w:t>Duplicate canonical ID</w:t></w:r></w:p></w:footnote></w:footnotes>" ;

: END$ ( -- str )
   s" <w:endnotes xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:endnote w:id='7'><w:p><w:r><w:endnoteRef/><w:t>Endnote witness</w:t></w:r></w:p></w:endnote></w:endnotes>" ;

: COMMENTS$ ( -- str )
   s" <w:comments xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:comment w:id='7' w:author='Fixture'><w:p><w:r><w:t>Comment witness</w:t></w:r></w:p></w:comment></w:comments>" ;

: WRITE-WORD ( str n -- )
   {: path:str mode:n :}
   path NEW-PACKAGE {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-RELS$ ZIP:ADD
   z s" word/_rels/document.xml.rels" WORD-RELS$ ZIP:ADD
   z s" word/document.xml" mode 1 = if MAIN-BROKEN$ else MAIN-POSITIVE$ then ZIP:ADD
   z s" word/footnotes.xml" mode 2 = if FOOT-DUPLICATE$ else FOOT$ then ZIP:ADD
   z s" word/endnotes.xml" END$ ZIP:ADD
   z s" word/comments.xml" COMMENTS$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;

: MAIN ( -- )
   s" test-output/tender-office-docx-stories/notes.docx" 0 WRITE-WORD
   s" test-output/tender-office-docx-stories/broken-note-refs.docx" 1 WRITE-WORD
   s" test-output/tender-office-docx-stories/duplicate-note-id.docx" 2 WRITE-WORD
   s" DOCX stories: generated three canonical witnesses" type cr ;
MAIN
;package
