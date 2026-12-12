\ Native DOCX cases. From Habu root:
\ mkdir -p test-output/tender-office-diverse/docx
\ hb --load test/tender-office-diverse-docx.f
\ The TSV is a logical oracle, calculated while laying out the document.
require src/lib/property.f
require src/lib/zip-types.f
require src/lib/zip.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/byte-buffer.f

package TENDER-OFFICE-DIVERSE-DOCX
private
100 constant TRIALS
TYPED-VARIABLE RUN PROP:config
variable SEED
variable TRIAL
variable BODY-P
variable TABLE
create XML BUF:HDR-BYTES allot
create ORACLE BUF:HDR-BYTES allot

: APPEND ( str ^a -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: X+ ( str -- ) XML APPEND ;
: O+ ( str -- ) ORACLE APPEND ;
: N+ ( n -- ) FMT:INT$ O+ ;
: TAB+ ( -- ) 9 ORACLE BUF:APPEND-BYTE ;
: LF+ ( -- ) 10 ORACLE BUF:APPEND-BYTE ;
: BYTES$ ( ^a -- str ) BUF:SPAN$ BUF:BLEN>N >str ;

: PATH$ ( str -- str )
   {: ext:str :}
   PROP:BUF-RESET s" test-output/tender-office-diverse/docx/" PROP:BUF+
   SEED @ FMT:INT$ PROP:BUF+ s" -" PROP:BUF+
   TRIAL @ FMT:INT$ PROP:BUF+ ext PROP:BUF+ PROP:BUF$ ;

: EMPTY-ZIP$ ( -- str )
   S\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" ;

: CONTENT$ ( -- str )
   s" <Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='rels' ContentType='application/vnd.openxmlformats-package.relationships+xml'/><Default Extension='xml' ContentType='application/xml'/><Override PartName='/word/document.xml' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml'/></Types>" ;

: ROOT-REL$ ( -- str )
   s" <Relationships xmlns='http://schemas.openxmlformats.org/package/2006/relationships'><Relationship Id='rId1' Type='http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument' Target='word/document.xml'/></Relationships>" ;

: RUN-OPEN ( n -- )
   s" <w:r>" X+
   case
      1 OF s" <w:rPr><w:b/></w:rPr>" X+ ENDOF
      2 OF s" <w:rPr><w:i/></w:rPr>" X+ ENDOF
      3 OF s" <w:rPr><w:u w:val='single'/></w:rPr>" X+ ENDOF
   endcase
   s" <w:t xml:space='preserve'>" X+ ;
: RUN-CLOSE ( -- ) s" </w:t></w:r>" X+ ;
: P-OPEN ( -- ) s" <w:p>" X+ ;
: P-CLOSE ( -- ) s" </w:p>" X+ ;
: BREAK-RUN ( bool -- )
   if RUN-CLOSE 4 PROP:RND% RUN-OPEN then ;

: PREFIX$ ( bool -- str )
   if s" Response " else s" Question " then ;
: DETAIL$ ( n bool bool -- str )
   {: flavor:n slot:bool xml:bool :}
   slot if
      flavor case
         0 OF s" Pending confirmation." exit ENDOF
         1 OF s" Supplier to complete." exit ENDOF
         2 OF s" Réponse à compléter." exit ENDOF
         3 OF s" Awaiting supporting evidence." exit ENDOF
      endcase s" Pending." exit
   then
   flavor case
      0 OF s" Describe your quality controls." exit ENDOF
      1 OF xml if s" Explain safety &amp; risk." else s" Explain safety & risk." then exit ENDOF
      2 OF xml if s" Confirm tolerance &lt; 5 mm." else s" Confirm tolerance < 5 mm." then exit ENDOF
      3 OF s" Décrivez le contrôle qualité." exit ENDOF
   endcase s" Confirm compliance." ;

: SEMANTIC+ ( n n bool -- )
   {: id:n flavor:n slot:bool :}
   slot PREFIX$ O+ id N+ s" : " O+ flavor slot false DETAIL$ O+ ;

: PARA ( n n bool -- )
   {: id:n flavor:n slot:bool :}
   P-OPEN 4 PROP:RND% RUN-OPEN
   slot PREFIX$ X+ 2 PROP:RND% 0<> BREAK-RUN
   id FMT:INT$ X+ 2 PROP:RND% 0<> BREAK-RUN
   s" : " X+ 2 PROP:RND% 0<> BREAK-RUN
   flavor slot true DETAIL$ X+ RUN-CLOSE P-CLOSE ;

: NOTE ( -- )
   P-OPEN 4 PROP:RND% RUN-OPEN
   3 PROP:RND% case
      0 OF s" Tender notes: see the requirements." X+ ENDOF
      1 OF s" Complete all required fields." X+ ENDOF
      2 OF s" Internal heading." X+ ENDOF
   endcase RUN-CLOSE P-CLOSE ;
: BODY-NOTE ( -- ) NOTE 1 BODY-P +! ;

: TABLE-OPEN ( n -- )
   s" <w:tbl><w:tblGrid>" X+
   0 ?do s" <w:gridCol w:w='3000'/>" X+ loop
   s" </w:tblGrid><w:tr>" X+ ;
: TABLE-CLOSE ( -- ) s" </w:tr></w:tbl>" X+ 1 TABLE +! ;
: TC-OPEN ( -- ) s" <w:tc>" X+ ;
: TC-CLOSE ( -- ) s" </w:tc>" X+ ;

: ADDRESS-P+ ( n -- ) s" p[" O+ N+ s" ]" O+ ;
: ADDRESS+ ( n n n -- )
   {: table:n cell:n paragraph:n :}
   s" word/document.xml#body/" O+
   table 0< if paragraph ADDRESS-P+ exit then
   s" tbl[" O+ table N+ s" ]/tr[0]/tc[" O+ cell N+ s" ]/" O+
   paragraph ADDRESS-P+ ;

: ORACLE-PAIR ( n n n n n n n -- )
   {: id:n qflavor:n aflavor:n table:n qcell:n qpar:n apar:n :}
   id N+ TAB+
   table qcell qpar ADDRESS+ TAB+
   table qcell 0= if 1 else 0 then apar ADDRESS+ TAB+
   id qflavor false SEMANTIC+ TAB+
   id aflavor true SEMANTIC+ LF+ ;

: BODY-PAIR ( n n n -- )
   {: id:n qflavor:n aflavor:n :}
   id qflavor aflavor -1 0 BODY-P @ BODY-P @ 1+ ORACLE-PAIR
   id qflavor false PARA id aflavor true PARA 2 BODY-P +! ;

: TABLE-PAIR ( n n n bool bool -- )
   {: id:n qflavor:n aflavor:n reversed:bool decoy:bool :}
   3 PROP:RND% {: qnotes:n :} 3 PROP:RND% {: anotes:n :}
   id qflavor aflavor TABLE @ reversed if 1 else 0 then qnotes anotes ORACLE-PAIR
   decoy if 3 else 2 then TABLE-OPEN
   reversed if
      TC-OPEN anotes 0 ?do NOTE loop id aflavor true PARA TC-CLOSE
      TC-OPEN qnotes 0 ?do NOTE loop id qflavor false PARA TC-CLOSE
   else
      TC-OPEN qnotes 0 ?do NOTE loop id qflavor false PARA TC-CLOSE
      TC-OPEN anotes 0 ?do NOTE loop id aflavor true PARA TC-CLOSE
   then
   decoy if TC-OPEN NOTE TC-CLOSE then TABLE-CLOSE ;

: PAIR ( n n n n -- )
   {: id:n q:n a:n mode:n :}
   mode 0= if id q a BODY-PAIR exit then
   id q a mode 2 = dup TABLE-PAIR ;

: DOCUMENT+ ( n -- )
   {: count:n :}
   XML BUF:CLEAR ORACLE BUF:CLEAR 0 BODY-P ! 0 TABLE !
   s" question_id" O+ TAB+ s" question_address" O+ TAB+ s" slot_address" O+
   TAB+ s" question_text" O+ TAB+ s" slot_text" O+ LF+
   s" <w:document xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'><w:body>" X+
   count 0 ?do
      3 PROP:RND% 0 ?do BODY-NOTE loop
      i 1+ 4 PROP:RND% 4 PROP:RND%
      3 PROP:RND% PAIR
   loop
   3 PROP:RND% 0 ?do BODY-NOTE loop
   s" </w:body></w:document>" X+ ;

: DOCX-CASE ( -- bool )
   3 8 PROP:BETWEEN DOCUMENT+
   s" .docx" PATH$ EMPTY-ZIP$ FS:WRITE-ALL
   s" .docx" PATH$ ZIP:EDIT {: z:ZIP:archive :}
   z s" [Content_Types].xml" CONTENT$ ZIP:ADD
   z s" _rels/.rels" ROOT-REL$ ZIP:ADD
   z s" word/document.xml" XML BYTES$ ZIP:ADD
   z $00210000 ZIP:STAMP z ZIP:COMMIT
   s" .tsv" PATH$ ORACLE BYTES$ FS:WRITE-ALL
   1 TRIAL +! true ;

: RUN-SEED ( n -- )
   dup SEED ! 0 TRIAL ! RUN PROP-CONFIG:SEED !
   RUN [: DOCX-CASE ;] PROP:CHECK
   0= if s" native diverse DOCX generation failed" PROP:FAIL then ;
: MAIN ( -- )
   TRIALS RUN PROP-CONFIG:COUNT !
   1 RUN-SEED 20261212 RUN-SEED 982451653 RUN-SEED
   XML BUF:DISPOSE ORACLE BUF:DISPOSE
   s" tender-office-diverse-docx: 300 fixtures generated" type cr ;

MAIN
;package
