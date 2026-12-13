\ Deterministic shared OPC witnesses; flags are native OPC invariants, not
\ random templates. The distinct verifier runs Zen's observable APIs.
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f

package OFFICE-OPC-FIXTURE
private
: NEW ( str -- ZIP:archive ) {: path:str :}
   path S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   path ZIP:EDIT ;
: END-PACK ( ZIP:archive -- ) dup $00210000 ZIP:STAMP ZIP:COMMIT ;
: CARRIER ( str -- ) NEW {: z:ZIP:archive :}
   z s" [Content_Types].xml" s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='xml' ContentType='application/xml'/><Override PartName='/Stories/Main.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ZIP:ADD
   z s" _rels/.rels" s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships' xmlns:f='urn:fixture:foreign'><Relationship Id='other' Type='urn:fixture:other' Target='absent.xml'/><f:Relationship Id='foreign' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='absent.xml'/><Relationship Id='main' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='/Stories//./Main.xml'/></Relationships>" ZIP:ADD
   z s" Stories/Main.xml" s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body><w:p><w:r><w:t>Independent OPC reader witness</w:t></w:r></w:p></w:body></w:document>" ZIP:ADD
   z s" Stories/Keep%25Name.xml" s" keep" ZIP:ADD
   z s" Stories/%2e%2e/dot.xml" s" dot" ZIP:ADD
   z END-PACK ;
: COLLISION ( str -- ) NEW {: z:ZIP:archive :}
   z s" Stories/Part.xml" s" first" ZIP:ADD
   z s" stories/part.xml" s" second" ZIP:ADD
   z END-PACK ;
: ESCAPE-COLLISION ( str -- ) NEW {: z:ZIP:archive :}
   z s" Part.xml" s" first" ZIP:ADD
   z s" P%61rt.xml" s" second" ZIP:ADD
   z END-PACK ;
: MAIN ( -- )
   s" test-output/opc-contract/path.docx" CARRIER
   s" test-output/opc-contract/swap.docx" CARRIER
   s" test-output/opc-contract/case-collision.docx" COLLISION
   s" test-output/opc-contract/escape-collision.docx" ESCAPE-COLLISION
   s" test-output/opc-contract/compound.docx" S\" \xD0\xCF\x11\xE0\xA1\xB1\x1A\xE1" FS:WRITE-ALL
   s" test-output/opc-contract/notzip.docx" s" not an office package" FS:WRITE-ALL
   s" OPC contract witnesses generated" type cr ;
MAIN
;package
