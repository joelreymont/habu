\ borrow-mark.f - `&` marks an input of a quotation type lent for one run.
\ Loaded here: a word, a type argument, a STRUCTURE field and an ENUM variant
\ taking such a type load, a word taking one runs, and XREF prints each mark
\ on the cell it marks, below a multi-cell input and at the top of 64 cells
\ too; an instance whose wider inputs push a field's or a variant's mark past
\ the top 48 cells keeps no mark, so every facts text reads back. In a child,
\ since a rejection ends its load: `&` before a word's own input, and a mark 48
\ cells deep, are E-BAD-SIGNATURE.
require src/lib/string.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/habu/xref.f

package BORROW-MARK
public

: BM-LEND ( R str [ R &str -- S ] -- S ) execute ;
: BM-TWO ( [ n &^u8 &str n -- ] -- ) drop ;
: BM-OPT ( option<[ str &^VEC:vector<u8> -- ]> -- ) drop ;
: BM-TOP ( [ n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n
   n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n &n -- ] -- ) drop ;
STRUCTURE bmbox DERIVE addr FIELD cb [ n &^u8 &str -- n ] ;STRUCTURE
ENUM bm-body VARIANT bm-plain FIELD bm-run [ &str -- ] ;VARIANT ;ENUM
: BM-MK construct bm-body bm-plain ;
: BM-READ BORROW--MARK-BMBOX:CB @ ;
: BM-LEN ( str -- n ) [: STR:LEN ;] BM-LEND ;
\ A field's mark on an input wider than a cell, and a variant's on a parameter an
\ instance makes wider, past the top 48 cells: the instance keeps no mark.
STRUCTURE bmwide DERIVE addr FIELD wide [ &str n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- ] ;STRUCTURE
: BM-WIDE BORROW--MARK-BMWIDE:WIDE @ ;
ENUM bmgen<a> VARIANT bmgv FIELD gen [ &a n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- ] ;VARIANT ;ENUM
defer BM-GEN-D ( -- bmgen<str> )
: BM-GEN BM-GEN-D MATCH bmgen bmgv OF ENDOF ;MATCH ;

private

\ The effect text XREF prints for the word named s.
: EFFECT-OF ( str -- str )
   XREF-FIND MATCH nullable
      none OF s" " ENDOF
      some OF XREF:EFFECT$ ENDOF
   ;MATCH ;

\ The word named s has an effect text holding t.
: SAYS ( str str -- ) {: s:str t:str :}
   s EFFECT-OF {: e:str :}
   e t STR:CONTAINS? dup 0= if e type cr then TTRUE ;

\ The source was rejected with rc 70 before it ran, its rejection holding each text.
: REJECTS ( str str str -- ) {: source:str a:str b:str :}
   source 70 a SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ b STR:CONTAINS? TTRUE ;

public
: RUN ( -- )
   T-RESET
   s" a word lent its quotation's input runs it" T-LABEL
   s" abc" BM-LEN 3 T=
   s" XREF prints a mark on the input it marks" T-LABEL
   s" BORROW-MARK:BM-LEND" s" ( A str [ A &str -- B ] -- B )" SAYS
   s" BORROW-MARK:BM-TWO" s" ( [ n &^u8 &str n -- ] -- )" SAYS
   s" BORROW-MARK:BM-OPT" s" ( option<[ str &^vec:vector<u8> -- ]> -- )" SAYS
   s" a mark at the top of 64 cells stays on the top" T-LABEL
   s" BORROW-MARK:BM-TOP" s"  n n &n -- ] -- )" SAYS
   s" a field and a variant keep their marks" T-LABEL
   s" BORROW--MARK-BMBOX:CB" s" ( ^borrow-mark:bmbox -- ^[ n &^u8 &str -- n ] )" SAYS
   s" BORROW-MARK:BM-READ" s" -- [ A n &^u8 &str -- A n" SAYS
   s" BORROW-MARK:BM-MK" s" ( [ &str -- ] -- borrow-mark:bm-body )" SAYS
   s" a mark an instance cannot hold leaves every facts text read back" T-LABEL
   CHECK:FACTS-MISREADS 0 T=
   s" `&` before a word's own input is E-BAD-SIGNATURE" T-LABEL
   s" : BM-OWN ( &str -- ) drop ;"
   s" error[E-BAD-SIGNATURE]: `&` marks only an input of a quotation type"
   s" not an input of a quotation type" REJECTS
   s" a mark 48 cells deep is E-BAD-SIGNATURE" T-LABEL
   s" : BM-DEEP ( [ &n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- ] -- ) drop ;"
   s" error[E-BAD-SIGNATURE]: `&` marks only an input of a quotation type"
   s" this input pushes a mark past the top 48 input cells" REJECTS
   T-REPORT
   s" borrow-mark: ok" type cr ;
;package

BORROW-MARK:RUN
