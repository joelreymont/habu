\ Native Office XML source-encoding and namespace witnesses. All structural
\ choices are independent of the UTF-8/UTF-16 wire encoder.
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/property.f
require src/lib/byte-buffer.f
require src/lib/utf8-scalar.f

package TENDER-OFFICE-ENCODED-PACKAGE
private
create XML BUF:HDR-BYTES allot
create WIRE BUF:HDR-BYTES allot
: B+ ( str ^a -- ) {: s:str b:^ :} s STR:DATA s STR:LEN BUF:N>BLEN b BUF:APPEND-SPAN ;
: X+ ( str -- ) XML B+ ;
: W+ ( n -- ) WIRE BUF:APPEND-BYTE ;
: BYTES$ ( ^a -- str ) BUF:SPAN$ BUF:BLEN>N >str ;

: UNIT+ ( n bool -- )
   {: unit:n be:bool :}
   be if unit 8 rshift W+ unit $ff and W+
   else unit $ff and W+ unit 8 rshift W+ then ;

: SCALAR+ ( n bool -- )
   {: scalar:n be:bool :}
   scalar $ffff <= if scalar be UNIT+ exit then
   scalar $10000 - {: body:n :}
   body 10 rshift $d800 + be UNIT+
   body $3ff and $dc00 + be UNIT+ ;

: UTF16+ ( str bool -- )
   {: s:str be:bool :}
   0 begin dup s STR:LEN < while
      s swap UTF8:NEXT MATCH UTF8:scalar-step
         scalar OF {: scalar:n next:n :} scalar be SCALAR+ next ENDOF
         raw-byte OF 2drop -1 throw ENDOF
      ;MATCH
   repeat drop ;

: WIRE$ ( str n -- str )
   {: s:str mode:n :}
   mode 0= mode 7 = or if s exit then
   WIRE BUF:CLEAR
   mode 1 = if S\" \xEF\xBB\xBF" WIRE B+ s WIRE B+ WIRE BYTES$ exit then
   mode 3 = mode 5 = or mode 8 = or {: be:bool :}
   mode 2 = mode 3 = or mode 6 = or if $feff be UNIT+ then
   s be UTF16+
   WIRE BYTES$
   mode 6 = if dup STR:DATA swap STR:LEN 1- >str then ;

: DECL+ ( n -- )
   case
      2 OF s" <?xml version='1.0' encoding='UTF-16'?>" X+ ENDOF
      3 OF s" <?xml version='1.0' encoding='UTF-16'?>" X+ ENDOF
      4 OF s" <?xml version='1.0' encoding='UTF-16LE'?>" X+ ENDOF
      5 OF s" <?xml version='1.0' encoding='UTF-16BE'?>" X+ ENDOF
      6 OF s" <?xml version='1.0' encoding='UTF-16'?>" X+ ENDOF
      7 OF s" <?xml version='1.0' encoding='US-ASCII'?>" X+ ENDOF
      8 OF s" <?xml version='1.0' encoding='UTF-16LE'?>" X+ ENDOF
   endcase ;

: REL-BASE$ ( bool -- str )
   if s" http://purl.oclc.org/ooxml/officeDocument/relationships"
   else s" http://schemas.openxmlformats.org/officeDocument/2006/relationships" then ;
: WORD-NS$ ( bool -- str )
   if s" http://purl.oclc.org/ooxml/wordprocessingml/main"
   else s" http://schemas.openxmlformats.org/wordprocessingml/2006/main" then ;
: SHEET-NS$ ( bool -- str )
   if s" http://purl.oclc.org/ooxml/spreadsheetml/main"
   else s" http://schemas.openxmlformats.org/spreadsheetml/2006/main" then ;

: ROOT-REL$ ( bool bool -- str )
   {: word:bool strict:bool :}
   XML BUF:CLEAR
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='main' Type='" X+
   strict REL-BASE$ X+ s" /officeDocument' Target='" X+
   word if s" ./pkg/%E2%82%AC/main.xml?declared#text"
   else s" /pkg/%E2%82%AC/book.xml?declared#sheet" then X+
   s" '/></Relationships>" X+ XML BYTES$ ;

: CONTENT$ ( bool -- str )
   XML BUF:CLEAR
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/>" X+
   if
      s" <Override PartName='/pkg/%E2%82%AC/main.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/>" X+
   else
      s" <Override PartName='/pkg/%E2%82%AC/book.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml'/><Override PartName='/pkg/tab/%E2%82%AC.xml' ContentType='application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml'/>" X+
   then
   s" </Types>" X+ XML BYTES$ ;

: WORD$ ( bool n -- str )
   {: strict:bool mode:n :}
   XML BUF:CLEAR mode DECL+
   s" <w:document xmlns:w='" X+ strict WORD-NS$ X+
   s" '><w:body><w:p><w:r><w:t>Café 😀 &amp; &lt; &#x20AC;</w:t></w:r></w:p></w:body></w:document>" X+
   XML BYTES$ mode WIRE$ ;

: BOOK$ ( bool n -- str )
   {: strict:bool mode:n :}
   XML BUF:CLEAR mode DECL+
   s" <workbook xmlns='" X+ strict SHEET-NS$ X+ s" ' xmlns:r='" X+ strict REL-BASE$ X+
   s" '><sheets><sheet name='Details' sheetId='1' r:id='a'/></sheets></workbook>" X+
   XML BYTES$ mode WIRE$ ;

: SHEET-RELS$ ( bool -- str )
   XML BUF:CLEAR
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='a' Type='" X+
   REL-BASE$ X+ s" /worksheet' Target='../tab/%E2%82%AC.xml#B3'/></Relationships>" X+
   XML BYTES$ ;

: SHEET$ ( bool n -- str )
   {: strict:bool mode:n :}
   XML BUF:CLEAR mode DECL+
   s" <worksheet xmlns='" X+ strict SHEET-NS$ X+
   s" '><sheetData><row r='3'><c r='B3' t='inlineStr'><is><t>Café 😀 &amp; &lt; &#x20AC;</t></is></c></row></sheetData></worksheet>" X+
   XML BYTES$ mode WIRE$ ;

: PATH$ ( bool bool n -- str )
   {: word:bool strict:bool mode:n :}
   PROP:BUF-RESET s" test-output/tender-office-encoded/" PROP:BUF+
   word if s" docx-" else s" xlsx-" then PROP:BUF+
   strict if 1 else 0 then FMT:INT$ PROP:BUF+ s" -" PROP:BUF+ mode FMT:INT$ PROP:BUF+
   word if s" .docx" else s" .xlsx" then PROP:BUF+ PROP:BUF$ ;

: NEW-PACKAGE ( str -- ZIP:archive )
   {: path:str :}
   path S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" FS:WRITE-ALL
   path ZIP:EDIT ;

: GENERATE ( bool bool n -- )
   {: word:bool strict:bool mode:n :}
   word strict mode PATH$ NEW-PACKAGE {: z:ZIP:archive :}
   z s" [Content_Types].xml" word CONTENT$ ZIP:ADD
   z s" _rels/.rels" word strict ROOT-REL$ ZIP:ADD
   word if
      z s" pkg/€/main.xml" strict mode WORD$ ZIP:ADD
   else
      z s" pkg/€/book.xml" strict mode BOOK$ ZIP:ADD
      z s" pkg/€/_rels/book.xml.rels" strict SHEET-RELS$ ZIP:ADD
      z s" pkg/tab/€.xml" strict mode SHEET$ ZIP:ADD
   then
   z $00210000 ZIP:STAMP z ZIP:COMMIT ;

: MODES ( bool -- )
   {: strict:bool :}
   9 0 ?do true strict i GENERATE false strict i GENERATE loop ;

: MAIN ( -- )
   XML 512 BUF:N>BLEN BUF:INIT WIRE 1024 BUF:N>BLEN BUF:INIT
   false MODES true MODES
   WIRE BUF:DISPOSE XML BUF:DISPOSE
   s" Tender Office: 36 namespace and wire encoding witnesses" type cr ;
MAIN
;package
