\ width-type.f - the built-in type `width<t>`: one cell holding the bytes t
\ takes in storage, read with `width>n`.
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/string.f

\ File-global: the programs below compile at run time, in the scope a real
\ program writes them in.
STRUCTURE turn DERIVE addr FIELD alive bool FIELD angle r ;STRUCTURE
DEFLINEAR wtlin
STRUCTURE wtbox FIELD t wtlin FIELD k n ;STRUCTURE

package WIDTH-TYPE-TEST

private


: ARM ( -- )
   REJECTION:CAPTURE  true REJECTION:JSON ! ;

: DISARM ( -- )
   false REJECTION:JSON !  REJECTION:BUFFER-OFF ;

: HAS? ( str -- ) {: s :}
   REJECTION:BUFFER$ s STR:CONTAINS? TTRUE ;

: STORED ( -- )
   S\" \"code\":\"E-BAD-STORAGE\"" HAS?
   S\" \"label\":\"width in a stored type\"" HAS? ;

: MISMATCH ( str -- )   \ the notes' expected and found
   S\" \"code\":\"E-MISMATCH\"" HAS?  HAS? ;

: CASE-GENERIC ( -- )
   s" a width of any type is read and passed on" T-LABEL
   [: s" : W1 ( width<t> -- n ) width>n ;" evaluate-closed ;] 0 TTHROWSQ
   [: s" : W2 ( width<t> -- width<t> ) ;" evaluate-closed ;] 0 TTHROWSQ ;

: CASE-RECORD ( -- )
   s" a record of two cells binds the slot" T-LABEL
   [: s" : W3 ( width<turn> -- n ) width>n ;" evaluate-closed ;] 0 TTHROWSQ
   [: s" : W4 ( width<turn> -- n ) W1 ;" evaluate-closed ;] 0 TTHROWSQ ;

: CASE-OTHER-TYPE ( -- )
   s" a width of one type is not a width of another" T-LABEL
   ARM
   [: s" : W5 ( width<n> -- n ) W3 ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"expected\":\"width<turn>\",\"found\":\"width<n>\"" MISMATCH
   DISARM
   ARM
   [: s" : W8 ( width<u8> -- width<u32> ) ;" evaluate-closed ;]
   70 TTHROWSQ
   S\" \"expected\":\"width<u32>\",\"found\":\"width<u8>\"" MISMATCH
   DISARM
   ARM
   [: s" : W9 ( width<n> -- width<u8> ) ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"expected\":\"width<u8>\",\"found\":\"width<n>\"" MISMATCH
   DISARM
   [: s" : W10 ( width<u32> -- n ) width>n ;" evaluate-closed ;] 0 TTHROWSQ
   ARM
   [: s" : W11 ( width<u8> -- n ) W10 ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"expected\":\"width<u32>\",\"found\":\"width<u8>\"" MISMATCH
   DISARM
   ARM
   [: s" : W12 ( [ -- width<u8> ] -- [ -- width<u32> ] ) ;" evaluate-closed ;]
   70 TTHROWSQ
   S\" \"expected\":\"[ -- width<u32> ]\",\"found\":\"[ -- width<u8> ]\""
   MISMATCH
   DISARM ;

: CASE-NOT-N ( -- )
   s" an n is not a width, and a width takes no arithmetic" T-LABEL
   ARM
   [: s" : W6 ( n -- width<n> ) ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"expected\":\"width<n>\",\"found\":\"n\"" MISMATCH
   DISARM
   ARM
   [: s" : W7 ( width<n> -- n ) 1 + ;" evaluate-closed ;] 70 TTHROWSQ
   S\" \"expected\":\"n n\",\"found\":\"width<n> n\"" MISMATCH
   DISARM ;

: ONE-CELL-REJECTED ( str -- )
   {: src:str :}
   ARM
   [: src evaluate-closed ;] 70 TTHROWSQ
   S\" \"found\":\"str ^str\"" MISMATCH
   DISARM ;

: CASE-ONE-CELL-STORE ( -- )
   s" a one-cell store takes no value wider than a cell" T-LABEL
   S\" TYPED-VARIABLE WPV str : WPS ( -- ) s\" abcde\" WPV ptr-cell! ;"
   ONE-CELL-REJECTED
   S\" TYPED-VARIABLE WAV str : WAS ( -- ) s\" abcde\" WAV atomic! ;"
   ONE-CELL-REJECTED
   S\" TYPED-VARIABLE WXV str : WXS ( -- ) s\" abcde\" WXV xt! ;"
   ONE-CELL-REJECTED ;

: CASE-STORAGE ( -- )
   s" no storage holds a width" T-LABEL
   ARM
   [: s" TYPED-VARIABLE WV width<n>" evaluate-closed ;] 70 TTHROWSQ
   STORED
   DISARM
   ARM
   [: s" 4 TYPED-BUFFER WB width<n>" evaluate-closed ;] 70 TTHROWSQ
   STORED
   DISARM ;

: DECL-REJECTED ( str -- )
   {: src:str :}
   ARM
   [: src evaluate-closed ;] 70 TTHROWSQ
   S\" \"code\":\"E-BAD-DECLARATION\"" HAS?
   s" a width is not stored: keep its bytes (width>n)" HAS?
   DISARM ;

: CASE-TYPE-FORM ( -- )
   s" [type] t in a body is the bytes t takes in storage" T-LABEL
   s" : TW1 ( -- width<turn> ) [type] turn ; TW1 width>n" TEST-EVAL:N 16 T=
   s" : TW2 ( -- width<n> ) [type] n ; TW2 width>n" TEST-EVAL:N 8 T=
   s" : TW3 ( -- width<u8> ) [type] u8 ; TW3 width>n" TEST-EVAL:N 1 T=
   s" : TW4 ( -- n ) [type] ^turn width>n ; TW4" TEST-EVAL:N 8 T=
   s" : TW5 ( -- n ) [: [type] turn ;] execute width>n ; TW5" TEST-EVAL:N 16 T=
   s" : TW6 ( -- n ) [type] turn W1 ; TW6" TEST-EVAL:N 16 T= ;

: FORM-REJECTED ( str -- )
   {: src:str :}
   ARM
   [: src evaluate-closed ;] 70 TTHROWSQ
   S\" \"code\":\"E-BAD-STORAGE\"" HAS?
   s" [type] names no type storage holds" HAS?
   DISARM ;

: FORM-PINNED ( str str -- )
   {: src:str f :}
   ARM
   [: src evaluate-closed ;] 70 TTHROWSQ
   f HAS?
   DISARM ;

: CASE-TYPE-FORM-REJECTED ( -- )
   s" [type] rejects a type storage cannot hold" T-LABEL
   s" : TX1 ( ^t -- n ) drop [type] t width>n ;"
   s" [type] names a type whose width is open" FORM-PINNED
   s" : TX2 ( ^t -- n ) drop [type] ^t width>n ;" FORM-REJECTED
   s" : TX3 ( -- n ) [type] wtlin width>n ;"
   s" [type] names a type that may hold a linear value" FORM-PINNED
   s" : TX4 ( -- n ) [type] wtbox width>n ;"
   s" [type] names a type that may hold a linear value" FORM-PINNED
   s" : TX5 ( -- n ) [type] xt width>n ;" FORM-REJECTED
   s" : TX6 ( -- n ) [type] width<n> width>n ;" FORM-REJECTED
   s" : TX7 ( -- n ) [type] nosuch width>n ;" FORM-REJECTED
   s" : TX8 ( -- n ) [type] ;" FORM-REJECTED
   s" : TX11 ( -- n ) drop [type] char width>n ;"
   S\" \"token\":\"char\"" FORM-PINNED
   s" : TX12 ( -- n ) drop [type] ;"
   S\" \"token\":\"[type]\"" FORM-PINNED
   s" : TX13 ( -- n ) [type] char then ;"
   S\" \"token\":\"char\"" FORM-PINNED ;

: CASE-TYPE-FORM-END ( -- )
   s" a [type] span ends where its definition or quotation ends" T-LABEL
   s" : TX9 [type] ^ ;" FORM-REJECTED
   s" : TX10 ( -- n ) [: [type] ^ ;] drop 1 ;"
   S\" \"token\":\"^\"" FORM-PINNED ;

: CASE-TYPE-FORM-NAME ( -- )
   s" [type] is a keyword no definition is named" T-LABEL
   s" : [type] ;" TEST-EVAL:RC 70 T= ;

: CASE-MEMBER ( -- )
   s" no declaration holds a width member" T-LABEL
   s" STRUCTURE sw1 FIELD w width<n> ;STRUCTURE" DECL-REJECTED
   s" STRUCTURE sw2<a> FIELD w width<a> ;STRUCTURE" DECL-REJECTED
   s" STRUCTURE sw3 FIELD w ^width<n> ;STRUCTURE" DECL-REJECTED
   s" STRUCTURE sw4 FIELD w option<width<n>> ;STRUCTURE" DECL-REJECTED
   s" SUMTYPE stw VARIANT one width<n> ;VARIANT ;SUMTYPE" DECL-REJECTED ;

public

: RUN ( -- )
   T-RESET
   CASE-GENERIC
   CASE-RECORD
   CASE-OTHER-TYPE
   CASE-NOT-N
   CASE-ONE-CELL-STORE
   CASE-STORAGE
   CASE-MEMBER
   CASE-TYPE-FORM
   CASE-TYPE-FORM-REJECTED
   CASE-TYPE-FORM-END
   CASE-TYPE-FORM-NAME
   T-REPORT ;

;package

WIDTH-TYPE-TEST:RUN
