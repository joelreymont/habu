require src/arch/wasm/wasm-dictionary.f
require src/arch/wasm/wasm-dictionary-kernel.f
require src/habu/layout.f
require src/habu/xref.f
require src/lib/le.f

package DICTIONARY-FIXTURE
private

EXPORT WASM-DICTIONARY:OPEN-FROM
EXPORT WASM-DICTIONARY:COUNT
EXPORT WASM-DICTIONARY:APPEND
EXPORT WASM-DICTIONARY-KERNEL:NDICT!
EXPORT WASM-DICTIONARY:LOOKUP
EXPORT WASM-DICTIONARY:OCCURRENCE
EXPORT WASM-DICTIONARY:RECORD
EXPORT WASM-DICTIONARY-KERNEL:DEF-OPEN
EXPORT WASM-DICTIONARY-KERNEL:DEF-CLOSE
EXPORT WASM-DICTIONARY-KERNEL:NDICT-APPEND

CAST: >BYTES ( n -- ^u8 )
: DATA-CELL ( n -- ^n ) WPROF:DATA-VA + >BYTES CELL-VIEW ;

: LIVE-OPEN ( -- )
   11 WPROF:CTX-BASE WPROF:CTX-CODE-NEXT + >BYTES CELL-VIEW !
   1 NCOMP-DISPATCH:COMP-CELL DATA-CELL !
   s" newly-opened-long-name" 7 0 DEF-OPEN
   COUNT .
   s" newly-opened-long-name" 7 LOOKUP MATCH nullable
      none OF 0 . ENDOF
      some OF drop 1 . ENDOF
   ;MATCH
   COUNT NDICT-APPEND
   DEF-CLOSE
   COUNT .
   COUNT 1- RECORD LE:U64@ .
   PEND-CELL DATA-CELL @ . ;

DREC BUFFER: ROW

: MAKE-ROW ( n u8 -- )
   {: xt:n letter:u8 :}
   xt ROW LE:U64!
   1 ROW XREF-FLAGS-SLOT cells + LE:U64!
   letter ROW XREF-NAME-SLOT cells + c!
   7 ROW XREF-WORDLIST-SLOT cells + LE:U64! ;

: ADD ( n u8 -- )
   MAKE-ROW ROW DREC >str APPEND . ;

: ADD-LONG ( str -- ) {: name:str :}
   68 68 >U8 MAKE-ROW
   name STR:LEN DNAME-EXT or ROW XREF-FLAGS-SLOT cells + LE:U64!
   name STR:DATA PTR>N ROW XREF-NAME-SLOT cells + LE:U64!
   ROW DREC >str APPEND . ;

: FOUND ( str n -- )
   LOOKUP MATCH nullable
      none OF 0 . ENDOF
      some OF drop 1 . ENDOF
   ;MATCH ;

public
: MAIN ( -- )
   65 65 >U8 MAKE-ROW
   ROW DREC >str OPEN-FROM
   COUNT .
   0 OCCURRENCE .
   66 66 >U8 ADD
   1 OCCURRENCE .
   s" b" 7 FOUND
   s" b" 8 FOUND
   1 NDICT!
   s" b" 7 FOUND
   1 OCCURRENCE .
   67 67 >U8 ADD
   1 OCCURRENCE .
   0 RECORD LE:U64@ .
   1 RECORD LE:U64@ .
   s" a" 7 FOUND
   s" c" 7 FOUND
   s" extended-dictionary-name" ADD-LONG
   s" EXTENDED-DICTIONARY-NAME" 7 FOUND
   s" extended-dictionary" 7 FOUND
   LIVE-OPEN
   s" NEWLY-OPENED-LONG-NAME" 7 FOUND ;

;package

: MAIN ( -- ) DICTIONARY-FIXTURE:MAIN ;
