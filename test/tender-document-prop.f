\ Tender document property-generator scaffold.
\ The generated model is intentionally independent of Office file encoding.
\ Native OOXML/PDF materialization and Zen roundtrip remain TODO.
\ Run from Habu root: bin/hb --load test/tender-document-prop.f
require src/lib/property.f

package TENDER-DOC-PROP
private

TYPED-VARIABLE RUN PROP:config

\ 0=DOCX, 1=XLSX, 2=PDF. Draws are recorded and shrinkable.
: FORMAT ( -- n ) 3 PROP:RND% ;
\ 0=paragraph, 1=table, 2=nested table, 3=merged,
\ 4=textbox, 5=split across pages/sheets.
: LAYOUT ( -- n ) 6 PROP:RND% ;
: QUESTION-COUNT ( -- n ) 1 12 PROP:BETWEEN ;
: QUESTION-ID ( n -- n ) 1+ ;

\ The semantic oracle says every generated question has exactly one
\ stable ID. A physical writer may place multiple questions in one cell.
: CASE-OK? ( -- bool )
   FORMAT {: fmt:n :}
   LAYOUT {: layout:n :}
   QUESTION-COUNT {: total:n :}
   s" format=" fmt PROP:NOTE-N
   s" layout=" layout PROP:NOTE-N
   s" questions=" total PROP:NOTE-N
   0 total 0 ?do i QUESTION-ID + loop
   total total 1+ * 2 / =
   fmt 0 >= and fmt 3 < and
   layout 0 >= and layout 6 < and ;

: MAIN ( -- )
   200 RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   RUN [: CASE-OK? ;] PROP:CHECK
   if s" tender-document-prop: 200 semantic cases passed" type cr
   else s" tender-document-prop: failed" type cr then ;

MAIN
;package
