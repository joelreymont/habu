\ definer-parses.f - a does> definer whose parses: row counts the name it
\ makes and one operand more, and a use of it.
package RQC-DEFINER-PARSES
global
: RQC-TWO: ( -- )
   create parse-name drop 0 c,
   does> ( -- ^u8 ) ;
parses: RQC-TWO: 2
;package
RQC-TWO: RQC-TWO-ONE {abc}
