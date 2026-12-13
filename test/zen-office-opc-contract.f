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
require src/lib/xml/scalar.f

package OFFICE-OPC-ORACLE
private
: MUST ( bool -- ) 0= if -1 throw then ;
: PASS ( str -- ) type cr ;
: HELD ( ZIP:archive str str -- )
   {: z:ZIP:archive target:str expected:str :}
   z s" Stories/Main.xml" str> target str> OPC:TARGET-PART MUST >str expected STR:= MUST ;
: MISS ( ZIP:archive str str -- )
   {: z:ZIP:archive target:str expected:str :}
   z s" Stories/Main.xml" str> target str> OPC:TARGET-PART 0= MUST >str expected STR:= MUST ;
: BAD ( ZIP:archive str -- ) {: z:ZIP:archive target:str :}
   [: z s" " str> target str> OPC:RESOLVE 2drop ;] catch OPC:E-TARGET = MUST
   z s" " str> target str> OPC:TARGET-PART 0= MUST >str STR:LEN 0= MUST ;

: ASSERT-PARAGRAPH ( OFFICE:paragraph -- ) {: paragraph:OFFICE:paragraph :}
   paragraph OFFICE:PARA-TEXT$ >str s" Independent OPC reader witness" STR:= MUST
   paragraph OFFICE:PARA-ADDRESS$ >str s" Stories/Main.xml#body/p[0]" STR:= MUST ;

: ASSERT-ROOT ( ZIP:archive -- ) {: z:ZIP:archive :}
   z OPC:MAIN >str s" Stories/Main.xml" STR:= MUST
   z DOCUMENT:OPEN-OFFICE-PACKAGE {: doc:OFFICE:document :}
   [:
      doc OFFICE:PARAGRAPHS 1 = MUST
      doc 0 OFFICE:PARAGRAPH@ ASSERT-PARAGRAPH
   ;] [: doc OFFICE:CLOSE ;] finally ;

: ASSERT-NAMES ( ZIP:archive -- ) {: z:ZIP:archive :}
   z s" ./../Stories//Main.xml" s" Stories/Main.xml" HELD
   z s" Main.xml?download" s" Stories/Main.xml" HELD
   s" PASS N05 repeated slash and raw dot resolved in actual package" PASS
   z s" Keep%25Name.xml" s" Stories/Keep%Name.xml" HELD
   z s" Stories/Keep%Name.xml" str> OPC:RAW-NAME >str s" Stories/Keep%25Name.xml" STR:= MUST
   s" PASS N09 escaped percent decoded once and raw name retained" PASS
   z s" %2e%2e/dot.xml" s" Stories/../dot.xml" HELD
   z s" Stories/../dot.xml" str> OPC:READ >str s" <dot/>" STR:= MUST
   s" PASS N10 escaped dots do not navigate directories" PASS
   z s" missing.xml" s" Stories/missing.xml" MISS
   s" PASS N13 unheld target preserves candidate and returns false" PASS
   z s" main.XML" s" Stories/Main.xml" HELD
   z s" stories/main.xml" str> OPC:RAW-NAME >str s" Stories/Main.xml" STR:= MUST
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
   [: path str> OPC:OPEN OPC:CLOSE ;] catch error = MUST
   OPC:OPEN-PACKAGES before = MUST ;

: EXPECT-COLLISION ( str -- ) {: path:str :}
   path str> OPC:OPEN {: z:ZIP:archive :}
   [: [: z s" Part.xml" str> OPC:RAW-NAME 2drop ;] catch OPC:E-PART = MUST ;]
   [: z OPC:CLOSE ;] finally ;

create INITIAL-HASH 64 allot

: CHECK-SNAPSHOT ( -- )
   s" test-output/opc-contract/swap.docx" str> OPC:OPEN {: z:ZIP:archive :}
   z OPC:SOURCE-HASH$ {: address:^ length:n :}
   length 64 = MUST address INITIAL-HASH 64 BYTE-COPY
   [:
      s" test-output/opc-contract/compound.docx" s" test-output/opc-contract/swap.docx"
      FS:RENAME-FILE
      s" test-output/opc-contract/swap.docx" OPC:E-COMPOUND EXPECT-OPEN
      z OPC:SOURCE-HASH$ >str INITIAL-HASH 64 >str STR:= MUST
      z ASSERT-ROOT
   ;] [: z OPC:CLOSE ;] finally ;

: CHECK-REL ( str n n -- ) {: path:str first:n second:n :}
   path str> OPC:OPEN {: z:ZIP:archive :}
   [:
      [: z OPC:MAIN 2drop ;] catch dup first <> if path type space dup . first . cr then first = MUST
      [: z DOCUMENT:CHECK-OFFICE-PACKAGE ;] catch dup second <> if path type space dup . second . cr then second = MUST
   ;] [: z OPC:CLOSE ;] finally ;

: REL-BAD ( str -- ) OPC:E-RELATIONSHIP DOCUMENT:E-DOCUMENT CHECK-REL ;
: REL-MISSING ( str -- ) OPC:E-PART DOCUMENT:E-DOCUMENT CHECK-REL ;

: ROOT-NEGATIVES ( -- )
   s" test-output/opc-contract/rel-none.docx" REL-BAD
   s" test-output/opc-contract/rel-external.docx" REL-BAD
   s" test-output/opc-contract/rel-mode.docx" REL-BAD
   s" PASS R04 none/external/malformed do not select a main part" PASS
   s" test-output/opc-contract/rel-two.docx" REL-BAD
   s" PASS R05 duplicate main rejected even with identical target" PASS
   s" test-output/opc-contract/rel-no-id.docx" REL-BAD
   s" test-output/opc-contract/rel-empty-id.docx" REL-BAD
   s" PASS R06 absent and empty IDs do not select a main part" PASS
   s" test-output/opc-contract/rel-no-target.docx" REL-MISSING
   s" test-output/opc-contract/rel-escape.docx" REL-MISSING
   s" PASS R07 missing and illegal targets select missing-part and document errors" PASS
   s" test-output/opc-contract/rel-absent.docx" OPC:E-PART OPC:E-PART CHECK-REL
   s" test-output/opc-contract/rel-wrong-root.docx" REL-BAD
   s" test-output/opc-contract/rel-wrong-ns.docx" REL-BAD
   s" test-output/opc-contract/rel-invalid-xml.docx" XML:E-TRUNCATED XML:E-TRUNCATED CHECK-REL
   s" PASS R08 distinguished absent part, malformed relationships and XML syntax" PASS ;

: TYPE-ERROR ( str n -- ) {: path:str code:n :}
   path str> OPC:OPEN {: z:ZIP:archive :}
   [: [: z s" Stories/Main.xml" str> OPC:CONTENT-TYPE$ 2drop ;] catch code = MUST ;]
   [: z OPC:CLOSE ;] finally ;

: TYPE-WITNESSES ( ZIP:archive -- ) {: z:ZIP:archive :}
   z s" Stories/Main.xml" str> OPC:CONTENT-TYPE$ >str
   s" application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml" STR:= MUST
   s" PASS R09 override wins over matching Default" PASS
   z s" Stories/KeEp%NAME.XML" str> OPC:CONTENT-TYPE$ >str s" application/xml" STR:= MUST
   s" PASS R10 case-insensitive Default for unoverridden logical part" PASS
   s" test-output/opc-contract/type-empty.docx" OPC:E-CONTENT-TYPE TYPE-ERROR
   s" test-output/opc-contract/type-none.docx" OPC:E-CONTENT-TYPE TYPE-ERROR
   s" PASS R11 absent declaration or empty selected content type rejected" PASS
   s" test-output/opc-contract/type-duplicate.docx" OPC:E-CONTENT-TYPE TYPE-ERROR
   s" test-output/opc-contract/type-default-duplicate.docx" OPC:E-CONTENT-TYPE TYPE-ERROR
   s" PASS R12 duplicate override and default distinguished and rejected" PASS
   s" test-output/opc-contract/type-invalid-name.docx" OPC:E-TARGET TYPE-ERROR
   s" PASS R14 invalid escape in declared part name rejected" PASS
   s" test-output/opc-contract/type-absent.docx" OPC:E-PART TYPE-ERROR
   s" PASS R15 missing Types part gives explicit missing-part diagnostic" PASS ;

: MAIN ( -- )
   ROOT-NEGATIVES
   s" test-output/opc-contract/absent.docx" OPC:E-MISSING EXPECT-OPEN
   s" PASS P02 absent file rejects without leaking handle" PASS
   s" test-output/opc-contract/compound.docx" OPC:E-COMPOUND EXPECT-OPEN
   s" PASS P03 OLE signature selects compound rejection, no encryption inference" PASS
   s" test-output/opc-contract/notzip.docx" ZIP:E-OPEN EXPECT-OPEN
   s" PASS P04 non-ZIP rejects at ZIP admission" PASS
   s" test-output/opc-contract/case-collision.docx" EXPECT-COLLISION
   s" test-output/opc-contract/escape-collision.docx" EXPECT-COLLISION
   s" PASS N15 duplicate lowercase or decoded identity rejects" PASS
   s" test-output/opc-contract/path.docx" str> OPC:OPEN {: z:ZIP:archive :}
   [:
      z ASSERT-ROOT
      z ASSERT-NAMES
      z ASSERT-TARGET-ERRORS
      z TYPE-WITNESSES
      s" PASS R03 irrelevant relationship and foreign lookalike ignored; real paragraph/address path selected" PASS
   ;] [: z OPC:CLOSE ;] finally
   CHECK-SNAPSHOT
   s" PASS P07 replacing path leaves previous package hash and paragraph authoritative" PASS
   OPC:OPEN-PACKAGES 0= MUST ;
MAIN
;package
