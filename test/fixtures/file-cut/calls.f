\ calls.f - the file of test/file-cut-test.f after words.f: it calls the
\ generated words of words.f's public and private families, which words.f's
\ end took out of the checker's symbols. A private family's words have no
\ qualified name.
require test/fixtures/file-cut/words.f
package FILECUT
private
: AREA ( shape -- n ) MATCH shape dot OF 0 ENDOF box OF * ENDOF ;MATCH ;
: PINNED ( mark -- n ) MATCH mark blank OF 0 ENDOF pin OF ENDOF ;MATCH ;
using FILECUT-SHAPE
: BOXED ( -- n ) 3 4 BOX AREA  DOT AREA + ;
;using
using FILECUT-SPOT
: SPOTTED ( -- n ) 5 6 MAKE UNMAKE *  8 0 SPOTS 1 AT DOWN !  1 SPOTS DOWN @ + ;
;using
public
: QUALIFIED ( -- n )
   2 3 FILECUT-SHAPE:BOX AREA
   4 5 FILECUT-SPOT:MAKE FILECUT-SPOT:UNMAKE * +
   7 0 SPOTS 1 FILECUT-SPOT:AT FILECUT-SPOT:ACROSS !  1 SPOTS FILECUT-SPOT:ACROSS @ + ;
: BARE ( -- n ) BOXED SPOTTED + ;
: HIDDEN ( -- n )
   9 MARK-PIN PINNED  MARK-BLANK PINNED +
   2 5 NOOK-MAKE NOOK-UNMAKE * +
   11 0 NOOKS 1 NOOK-AT NOOK-DOWN !  1 NOOKS NOOK-DOWN @ + ;
;package
