require src/lib/test/assert.f
require src/lib/xml/read.f
require src/lib/xml/scalar.f
require src/lib/xml/state.f
require src/lib/xml/write.f
require src/lib/xml.f
require src/lib/byte-edit.f
require src/lib/property.f
require src/lib/vector.f
require src/lib/heap.f

package XML-ROUNDTRIP-TEST
using XML
CAST: TOKEN>N ( XML:kind -- n )
$1000 constant BYTE-CAP
create DOCUMENT BYTE-CAP allot
TYPED-VARIABLE READBACK ^VEC:vector<u8>
create SINGLE 1 allot
create RANDOM-BUF BYTE-CAP allot
variable TEMPLATE
TYPED-VARIABLE RD XML:cursor
TYPED-VARIABLE AGREES bool
2048 constant ROUNDTRIP-CASES
TYPED-VARIABLE ROUNDTRIP-RUN PROP:config

: ORIGINAL$ ( -- str )
   TEMPLATE @ case
      0 of s" <?xml version='1.0'?><p:a xmlns:p='urn:p' q='old'>old</p:a><!--keep-->" endof
      1 of s\" <?xml version=\"1.0\"?><p:a xmlns:p=\"urn:p\" q=\"&amp;\">&#65;</p:a><!--keep-->" endof
      2 of s" <?xml version='1.0'?><p:a xmlns:p='urn:p' q = '&#x1F600;' >é</p:a><!--keep-->" endof
      s" <?xml version='1.0'?><p:a xmlns:p='urn:p' q=''>long &lt; old</p:a><!--keep-->" swap
   endcase ;

: OPEN ( str -- XML:reader )
   {: source:str :}
   RD HEAP:ALLOCATOR source INIT ;

: ATTRIBUTE-RANGE ( -- off len )
   ORIGINAL$ OPEN NEXT drop NEXT drop
   ATTR-NEXT TTRUE ATTR-NEXT TTRUE
   ATTR-VALUE {: start:off size:len :}
   XML:CLOSE start size ;

: TEXT-RANGE ( -- off len )
   ORIGINAL$ OPEN NEXT drop NEXT drop NEXT drop
   CONTENT {: start:off size:len :}
   XML:CLOSE start size ;

: APPLY ( str -- n )
   {: value:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: attr:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   value attr ESCAPE-ATTR
   value text ESCAPE-TEXT
   ATTRIBUTE-RANGE {: attr-start:off attr-old:len :}
   TEXT-RANGE {: text-start:off text-old:len :}
   HEAP:ALLOCATOR ORIGINAL$ EDIT:INIT
   attr-start attr-old attr VEC:BYTES EDIT:REPLACE
   text-start text-old text VEC:BYTES EDIT:REPLACE
   DOCUMENT BYTE-CAP EDIT:WRITE {: document-size:n :}
   EDIT:CLOSE
   attr VEC:DELETE  text VEC:DELETE
   document-size ;

: READBACK-NEW ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW READBACK ! ;
: CLEARED ( -- ^VEC:vector<u8> ) READBACK @ dup 0 VEC:RESIZE ;
: READBACK$ ( -- str ) READBACK @ VEC:BYTES ;

: AGREE ( bool -- ) AGREES @ and AGREES ! ;

: VERIFY? ( str n -- bool )
   {: value:str document-size:n :}
   true AGREES !
   DOCUMENT document-size >str OPEN
   NEXT drop NEXT drop
   ATTR-NEXT AGREE ATTR-NEXT AGREE
   CLEARED ATTR-TEXT READBACK$ value STR:= AGREE
   NEXT drop
   CLEARED TEXT READBACK$ value STR:= AGREE
   NEXT drop NEXT drop
   CLEARED TEXT READBACK$ s" keep" STR:= AGREE
   NEXT drop XML:CLOSE AGREES @ ;

: ROUNDTRIP ( str -- )
   {: value:str :}
   value value APPLY VERIFY? TTRUE ;

: ASCII-ROUNDTRIPS ( -- )
   $7F $20 ?do
      i >U8 SINGLE c!
      SINGLE 1 >str ROUNDTRIP
   loop ;

\ Chunks include every XML escape, whitespace normalization, multi-byte
\ offsets, combining text, and expanding Unicode casefold inputs.
: CHUNK$ ( -- str )
   12 PROP:RND% case
      0 of s" <" endof
      1 of s" &" endof
      2 of s" >" endof
      3 of s" '" endof
      4 of s\" \"" endof
      5 of s\" \t\r\n" endof
      6 of s" éУКР" endof
      7 of s" Straße" endof
      8 of s" İi̇" endof
      9 of s" 😀🚀" endof
      10 of s" 名" endof
      s" abc 019" swap
   endcase ;

: RANDOM-VALUE$ ( -- str )
   0
   32 PROP:RND% 1+ 0 ?do
      {: size:n :}
      CHUNK$ {: chunk:str :}
      chunk STR:DATA RANDOM-BUF size + chunk STR:LEN BYTE-COPY
      size chunk STR:LEN +
   loop
   RANDOM-BUF swap >str ;

: DRAIN ( XML:reader -- XML:reader )
   begin NEXT TOKEN>N XML-KIND:EOF TOKEN>N <> while repeat ;

: NEXT-AFTER ( XML:reader -- XML:reader )
   NEXT drop ;

\ The body is a word reached by `[']`, not a quotation literal: the reader is read
\ and closed after the catch, `catch` restores stack depth but not contents, and
\ a literal would leave stale<XML:reader>, which can be neither read nor dropped.
: REJECTS? ( str -- bool )
   true AGREES !
   OPEN ['] DRAIN catch 0<> AGREE
   ['] NEXT-AFTER catch E-STATE = AGREE
   XML:CLOSE AGREES @ ;

\ The final 17 bytes close the root and retain its following comment.
\ Every drawn prefix stops before that close, including mid-UTF8,
\ mid-entity, mid-attribute, and incomplete processing-instruction cuts.
: ROUNDTRIP-OK? ( -- bool )
   4 PROP:RND% TEMPLATE !
   RANDOM-VALUE$ {: value:str :}
   s" template " TEMPLATE @ PROP:NOTE-N
   s" value [" PROP:NOTE  value PROP:NOTE  s" ]; " PROP:NOTE
   value APPLY {: document-size:n :}
   value document-size VERIFY? 0= if false exit then
   document-size 17 - PROP:RND% 1+ {: cut:n :}
   s" prefix " cut PROP:NOTE-N
   DOCUMENT cut >str REJECTS? ;

: RANDOM-ROUNDTRIPS ( -- )
   ROUNDTRIP-CASES ROUNDTRIP-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED ROUNDTRIP-RUN PROP-CONFIG:SEED !
   s" an escaped value reads back from the attribute and the text, and every prefix is rejected" T-LABEL
   ROUNDTRIP-RUN [: ROUNDTRIP-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

READBACK-NEW
T-RESET
RANDOM-ROUNDTRIPS
0 TEMPLATE !
ASCII-ROUNDTRIPS
s\" \t\n\r" ROUNDTRIP
s" <&>'é名😀🚀" ROUNDTRIP
READBACK @ VEC:DELETE
T-REPORT
;using
;package
