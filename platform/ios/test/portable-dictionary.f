require src/arch/wasm/wasm-dictionary.f
require src/habu/layout.f
require src/habu/xref.f
require src/lib/le.f

DREC BUFFER: ROW

: MAKE-ROW ( n u8 -- )
   {: xt:n letter:u8 :}
   xt ROW LE:U64!
   1 ROW XREF-FLAGS-SLOT cells + LE:U64!
   letter ROW XREF-NAME-SLOT cells + c!
   7 ROW XREF-WORDLIST-SLOT cells + LE:U64! ;

: ADD ( n u8 -- )
   MAKE-ROW ROW DREC >str WASM-DICTIONARY:APPEND . ;

: FOUND ( str n -- )
   WASM-DICTIONARY:LOOKUP MATCH nullable
      none OF 0 . ENDOF
      some OF drop 1 . ENDOF
   ;MATCH ;

: MAIN ( -- )
   65 65 >U8 MAKE-ROW
   ROW DREC >str WASM-DICTIONARY:OPEN-FROM
   WASM-DICTIONARY:COUNT .
   0 WASM-DICTIONARY:OCCURRENCE .
   66 66 >U8 ADD
   1 WASM-DICTIONARY:OCCURRENCE .
   s" b" 7 FOUND
   s" b" 8 FOUND
   1 WASM-DICTIONARY:CUT
   s" b" 7 FOUND
   1 WASM-DICTIONARY:OCCURRENCE .
   67 67 >U8 ADD
   1 WASM-DICTIONARY:OCCURRENCE .
   0 WASM-DICTIONARY:RECORD LE:U64@ .
   1 WASM-DICTIONARY:RECORD LE:U64@ .
   s" a" 7 FOUND
   s" c" 7 FOUND ;
