\ Run inside the actual Zen checkout. Cases assert public results, not XML names.
require ../src/document/opc.f
require ../src/document/read-office.f
require ../src/document/structure.f
require ../src/document/read-state.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/span.f

package OFFICE-OPC-ORACLE
private
: MUST ( bool -- ) 0= if -1 throw then ;
: PASS ( str -- ) type cr ;
: HELD ( ZIP:archive str str -- )
   {: z:ZIP:archive target:str expected:str :}
   z s" Stories/Main.xml" target OPC:TARGET-PART MUST >str expected STR:= MUST ;
: MISS ( ZIP:archive str str -- )
   {: z:ZIP:archive target:str expected:str :}
   z s" Stories/Main.xml" target OPC:TARGET-PART 0= MUST >str expected STR:= MUST ;
: BAD ( ZIP:archive str -- ) {: z:ZIP:archive target:str :}
   [: z s" " target OPC:RESOLVE 2drop ;] catch OPC:E-TARGET = MUST
   z s" " target OPC:TARGET-PART 0= MUST >str STR:LEN 0= MUST ;

: ASSERT-ROOT ( ZIP:archive -- ) {: z:ZIP:archive :}
   z OPC:MAIN >str s" Stories/Main.xml" STR:= MUST
   z DOCUMENT:OPEN-OFFICE-PACKAGE {: doc:OFFICE:document :}
   [:
      doc OFFICE:PARAGRAPHS 1 = MUST
      doc 0 OFFICE:PARAGRAPH@ OFFICE:PARA-TEXT$ >str
      s" Independent OPC reader witness" STR:= MUST
   ;] [: doc OFFICE:CLOSE ;] finally ;

: ASSERT-NAMES ( ZIP:archive -- ) {: z:ZIP:archive :}
   z s" ./../Stories//Main.xml" s" Stories/Main.xml" HELD
   z s" Main.xml?download" s" Stories/Main.xml" HELD
   s" PASS N05 repeated slash and raw dot resolved in actual package" PASS
   z s" Keep%25Name.xml" s" Stories/Keep%Name.xml" HELD
   z s" Stories/Keep%Name.xml" OPC:RAW-NAME >str s" Stories/Keep%25Name.xml" STR:= MUST
   s" PASS N09 escaped percent decoded once and raw name retained" PASS
   z s" %2e%2e/dot.xml" s" Stories/../dot.xml" HELD
   z s" Stories/../dot.xml" OPC:READ >str s" dot" STR:= MUST
   s" PASS N10 escaped dots do not navigate directories" PASS
   z s" missing.xml" s" Stories/missing.xml" MISS
   s" PASS N13 unheld target preserves candidate and returns false" PASS
   z s" main.XML" s" Stories/Main.xml" HELD
   z s" stories/main.xml" OPC:RAW-NAME >str s" Stories/Main.xml" STR:= MUST
   s" PASS N14 casefold lookup returns stored logical and physical spelling" PASS ;

: ASSERT-TARGET-ERRORS ( ZIP:archive -- ) {: z:ZIP:archive :}
   z s" ../outside.xml" BAD
   s" PASS N06 above-root target throws or resolves to absent by public API" PASS
   z s" " BAD z s" ?only-query" BAD z s" #only-fragment" BAD
   s" PASS N07 empty and suffix-only targets rejected" PASS
   z s" invalid%.xml" BAD z s" invalid%G0.xml" BAD z s" a%2fb.xml" BAD
   s" PASS N11 truncated/invalid escapes and encoded slash rejected" PASS
   z s\" a\\b.xml" BAD z s" a%5cb.xml" BAD
   z s" c:bad.xml" BAD z s" c%3abad.xml" BAD
   z s\" a\x00b.xml" BAD z s" a%00b.xml" BAD
   z s\" a\xFFb.xml" BAD z s" a%FFb.xml" BAD
   s" PASS N12 raw and escaped invalid name bytes rejected" PASS ;

: EXPECT-OPEN ( str n -- ) {: path:str error:n :}
   OPC:OPEN-PACKAGES {: before:n :}
   [: path OPC:OPEN OPC:CLOSE ;] catch error = MUST
   OPC:OPEN-PACKAGES before = MUST ;

: EXPECT-COLLISION ( str -- ) {: path:str :}
   path OPC:OPEN {: z:ZIP:archive :}
   [: [: z s" Part.xml" OPC:RAW-NAME 2drop ;] catch OPC:E-PART = MUST ;]
   [: z OPC:CLOSE ;] finally ;

: CHECK-SNAPSHOT ( -- )
   s" test-output/opc-contract/swap.docx" OPC:OPEN {: z:ZIP:archive :}
   z OPC:SOURCE-HASH$ >str {: initial:str :}
   [:
      s" test-output/opc-contract/compound.docx" s" test-output/opc-contract/swap.docx"
      FS:RENAME-FILE
      s" test-output/opc-contract/swap.docx" OPC:E-COMPOUND EXPECT-OPEN
      z OPC:SOURCE-HASH$ >str initial STR:= MUST
      z ASSERT-ROOT
   ;] [: z OPC:CLOSE ;] finally ;

: MAIN ( -- )
   s" test-output/opc-contract/absent.docx" OPC:E-MISSING EXPECT-OPEN
   s" PASS P02 absent file rejects without leaking handle" PASS
   s" test-output/opc-contract/compound.docx" OPC:E-COMPOUND EXPECT-OPEN
   s" PASS P03 OLE signature selects compound rejection, no encryption inference" PASS
   s" test-output/opc-contract/notzip.docx" ZIP:E-OPEN EXPECT-OPEN
   s" PASS P04 non-ZIP rejects at ZIP admission" PASS
   s" test-output/opc-contract/case-collision.docx" EXPECT-COLLISION
   s" test-output/opc-contract/escape-collision.docx" EXPECT-COLLISION
   s" PASS N15 duplicate lowercase or decoded identity rejects" PASS
   s" test-output/opc-contract/path.docx" OPC:OPEN {: z:ZIP:archive :}
   [:
      z ASSERT-ROOT
      z ASSERT-NAMES
      z ASSERT-TARGET-ERRORS
      s" PASS R03 irrelevant relationship and foreign lookalike ignored; real paragraph/address path selected" PASS
   ;] [: z OPC:CLOSE ;] finally
   CHECK-SNAPSHOT
   s" PASS P07 replacing path leaves previous package hash and paragraph authoritative" PASS
   OPC:OPEN-PACKAGES 0= MUST ;
MAIN
;package
