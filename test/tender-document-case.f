\ Property-generated document cases. Format-independent semantic oracle.
\ Each draw is recorded by PROP, replayable and shrinkable.
\ This file intentionally does not claim to write OOXML.
require src/lib/property.f

package TENDER-CASE
public

0 constant WORD-DOC
1 constant EXCEL-BOOK

\ Word layouts: paragraphs, tables, nested tables, merged cells, text boxes.
: DOCX-LAYOUT ( -- n ) 5 PROP:RND% ;
\ Excel layouts: plain cells, merged ranges, hidden rows, formula-adjacent cells.
: XLSX-LAYOUT ( -- n ) 4 PROP:RND% ;
: QUESTION-COUNT ( -- n ) 1 24 PROP:BETWEEN ;
: ANSWER-KIND ( -- n ) 3 PROP:RND% ;
: REQUIRED? ( -- bool ) 2 PROP:RND% 0<> ;

\ A question's stable identity is its 1-based generation ordinal.
\ Its answer slot is generated independently, never inferred from question text.
: QUESTION-ID ( n -- n ) 1+ ;
: SLOT-ID ( n -- n ) 1001 + ;

: QUESTION-VALID? ( n -- bool )
   {: ordinal:n :}
   ordinal QUESTION-ID {: q:n :}
   ordinal SLOT-ID {: slot:n :}
   ANSWER-KIND drop
   REQUIRED? drop
   q 0 > slot q > and ;

: CASE-VALID? ( -- bool )
   2 PROP:RND% {: format:n :}
   format WORD-DOC = if DOCX-LAYOUT else XLSX-LAYOUT then
      {: layout:n :}
   QUESTION-COUNT {: total:n :}
   s" format=" format PROP:NOTE-N
   s" layout=" layout PROP:NOTE-N
   s" questions=" total PROP:NOTE-N
   true {: valid:bool :}
   total 0 ?do
      i QUESTION-VALID? 0= if false to valid then
   loop
   valid total 0 > and
   format WORD-DOC = if layout 5 < else layout 4 < then and ;

;package
