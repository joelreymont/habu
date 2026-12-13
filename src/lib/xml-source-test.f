require src/lib/test/assert.f
require src/lib/xml/names.f
require src/lib/xml/read.f
require src/lib/xml/scalar.f
require src/lib/xml/source.f
require src/lib/xml/state.f
require src/lib/xml/write.f
require src/lib/xml.f
require src/lib/byte-edit.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/test/counting-allocator.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/utf8-scalar.f

package XML-SOURCE-TEST

TYPED-VARIABLE ENCODED-OUT ^VEC:vector<u8>
create WRITTEN 256 allot
TYPED-VARIABLE DECODED ^VEC:vector<u8>
create BOMLESS 256 allot
create BOM-INPUT 256 allot
TYPED-VARIABLE ASCII-OWNER XML:source-owner
TYPED-VARIABLE RD XML:cursor
100000 constant CHILDREN
variable WIDE-BAD

: LE$ ( -- str )
   s\" \xFF\xFE<\za\z \zq\z=\z'\zx\z'\z>\z&\za\zm\zp\z;\z<\z/\za\z>\z" ;

: BE$ ( -- str )
   s\" \xFE\xFF\z<\za\z>\zx\z<\z/\za\z>" ;

: ASCII>UTF16 ( str bool -- str )
   {: ascii:str little:bool :}
   ascii STR:LEN 0 ?do
      ascii STR:DATA i + c@ {: byte:n :}
      little if
         byte BOMLESS i 2 * + c!
         0 BOMLESS i 2 * 1+ + c!
      else
         0 BOMLESS i 2 * + c!
         byte BOMLESS i 2 * 1+ + c!
      then
   loop
   BOMLESS ascii STR:LEN 2 * >str ;

: BOM-ASCII ( str bool -- str )
   {: ascii:str little:bool :}
   ascii little ASCII>UTF16 {: encoded:str :}
   little if
      $FF BOM-INPUT c! $FE BOM-INPUT 1+ c!
   else
      $FE BOM-INPUT c! $FF BOM-INPUT 1+ c!
   then
   encoded STR:DATA BOM-INPUT 2 + encoded STR:LEN BYTE-COPY
   BOM-INPUT encoded STR:LEN 2 + >str ;

: OPEN ( str -- XML:source )
   HEAP:ALLOCATOR swap XML:SOURCE-INIT ;

: READER ( XML:source -- XML:source XML:reader ) RD XML:INIT-SOURCE ;

: DECODED-NEW ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DECODED ! ;
: CLEARED ( -- ^VEC:vector<u8> ) DECODED @ dup 0 VEC:RESIZE ;
: DECODED$ ( -- str ) DECODED @ VEC:BYTES ;

: NEXT= ( XML:reader XML:kind -- XML:reader )
   XML-KIND:TAG {: want:n :}
   XML:NEXT XML-KIND:TAG want T= ;

: DRAIN ( XML:reader -- XML:reader )
   begin XML:NEXT XML-KIND:EOF XML-KIND:EQ 0= while repeat ;

: UTF16-READ ( -- )
   LE$ OPEN
   XML:SOURCE-ENCODING XML-ENCODING:UTF16-LE XML-ENCODING:EQ TTRUE
   XML:SOURCE-BOM$ s\" \xFF\xFE" T$=
   XML:SOURCE-LEXICAL$ s" <a q='x'>&amp;</a>" T$=
   READER
   XML-KIND:START NEXT=
   XML:RAW LEN>N 9 T= OFF>N 0 T=
   XML:ATTR-NEXT TTRUE
   XML:ATTR-VALUE$ s" x" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s" &" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE
   BE$ OPEN
   XML:SOURCE-ENCODING XML-ENCODING:UTF16-BE XML-ENCODING:EQ TTRUE
   XML:SOURCE-LEXICAL$ s" <a>x</a>" T$=
   READER XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s" x" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: UTF8-READ ( -- )
   s\" \xEF\xBB\xBF<a>é😀</a>" OPEN
   XML:SOURCE-ENCODING XML-ENCODING:UTF8 XML-ENCODING:EQ TTRUE
   XML:SOURCE-BOM$ s\" \xEF\xBB\xBF" T$=
   XML:SOURCE-LEXICAL$ s" <a>é😀</a>" T$=
   READER XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s" é😀" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: ASCII-READ ( -- )
   s\" <?xml version='1.0' encoding='us-ascii'?><a q=\q&#x4E2D;\q>&#x4E2D;</a>"
   OPEN
   XML:SOURCE-ENCODING XML-ENCODING:US-ASCII XML-ENCODING:EQ TTRUE
   XML:SOURCE-BOM$ STR:LEN 0 T=
   XML:SOURCE-LEXICAL$ {: lexical:str :}
   lexical s\" <?xml version='1.0' encoding='us-ascii'?><a q=\q&#x4E2D;\q>&#x4E2D;</a>" T$=
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML:ATTR-NEXT TTRUE
   CLEARED XML:ATTR-TEXT DECODED$ s" 中" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s" 中" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE
   s\" <?xml version='1.0' encoding=\quS-aScIi\q?><a/>" OPEN
   XML:SOURCE-ENCODING XML-ENCODING:US-ASCII XML-ENCODING:EQ TTRUE
   XML:SOURCE-CLOSE
   s" <?xml-stylesheet encoding='US-ASCII'?><a>é</a>" OPEN
   XML:SOURCE-ENCODING XML-ENCODING:UTF8 XML-ENCODING:EQ TTRUE
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML-KIND:TEXT NEXT= CLEARED XML:TEXT DECODED$ s" é" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: ASCII-OUTPUT ( -- )
   s" <?xml version='1.0' encoding='US-ASCII'?><a>old</a>" OPEN
   XML:SOURCE-OWN dup ASCII-OWNER ! {: owner :}
   owner XML:OWNER-ENCODING XML-ENCODING:US-ASCII XML-ENCODING:EQ TTRUE
   RD owner XML:OWNER-READER
   XML-KIND:PI NEXT= XML-KIND:START NEXT=
   owner XML:OWNER-ENCODING XML-ENCODING:US-ASCII XML-ENCODING:EQ TTRUE
   XML-KIND:TEXT NEXT= XML:CONTENT {: text-off:off text-len:len :}
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   owner text-off text-len XML:OWNER-RANGE
   {: edit-off:off edit-len:len :}
   edit-len LEN>N 3 T= edit-off OFF>N 44 T=
   owner s" &#x4E2D;" XML:OWNER-ENCODE-SIZE 8 T=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   out ENCODED-OUT !
   owner s" &#x4E2D;" out XML:OWNER-ENCODE
   out VEC:BYTES s" &#x4E2D;" T$=
   [: ASCII-OWNER @ s" 中" XML:OWNER-ENCODE-SIZE drop ;]
   XML:E-ENCODING TTHROWSQ
   [: ASCII-OWNER @ s" 中" ENCODED-OUT @ XML:OWNER-ENCODE ;]
   XML:E-ENCODING TTHROWSQ
   [: ASCII-OWNER @ s\" \z" XML:OWNER-ENCODE-SIZE drop ;]
   XML:E-SCALAR TTHROWSQ
   out VEC:BYTES s" &#x4E2D;" T$=
   owner XML:OWNER-ORIGINAL$ {: original:str :}
   HEAP:ALLOCATOR original EDIT:INIT
   edit-off edit-len out VEC:BYTES EDIT:REPLACE
   WRITTEN 256 EDIT:WRITE {: written:n :}
   EDIT:CLOSE
   out VEC:DELETE
   WRITTEN written >str s" <?xml version='1.0' encoding='US-ASCII'?><a>&#x4E2D;</a>" T$=
   WRITTEN written >str OPEN
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML-KIND:TEXT NEXT= CLEARED XML:TEXT DECODED$ s" 中" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE XML:SOURCE-CLOSE
   owner XML:OWNER-CLOSE ;

: DECLARED-BOM ( -- )
   s\" <?xml version=\q1.0\q encoding='UTF-16'?><p:a xmlns:p=\qu\q q='x&amp;y'>a\r\n<![CDATA[<b>]]><?go v?></p:a><!--keep-->"
   false BOM-ASCII OPEN
   XML:SOURCE-LEXICAL$
   s\" <?xml version=\q1.0\q encoding='UTF-16'?><p:a xmlns:p=\qu\q q='x&amp;y'>a\r\n<![CDATA[<b>]]><?go v?></p:a><!--keep-->"
   T$=
   READER
   XML-KIND:PI NEXT=
   XML-KIND:START NEXT=
   CLEARED XML:URI DECODED$ s\" u" T$=
   s" p" CLEARED XML:PREFIX-URI TTRUE
   DECODED$ s" u" T$=
   XML:ATTR-NEXT TTRUE XML:ATTR-NEXT TTRUE
   XML:ATTR-VALUE$ s\" x&amp;y" T$=
   CLEARED XML:ATTR-TEXT DECODED$ s\" x&y" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" a\n" T$=
   XML-KIND:CDATA NEXT=
   CLEARED XML:TEXT DECODED$ s\" <b>" T$=
   XML-KIND:PI NEXT= XML-KIND:END NEXT=
   XML-KIND:COMMENT NEXT=
   CLEARED XML:TEXT DECODED$ s\" keep" T$=
   XML-KIND:EOF NEXT= XML:CLOSE XML:SOURCE-CLOSE
   s\" <?xml version='1.0' encoding='UTF-16'?><a/>"
   true BOM-ASCII OPEN READER
   XML-KIND:PI NEXT= XML-KIND:START NEXT= XML-KIND:END NEXT=
   XML-KIND:EOF NEXT= XML:CLOSE XML:SOURCE-CLOSE ;

: UNICODE-UTF16 ( -- )
   s\" \xFF\xFE<\z\xE9\z>\z\x3D\xD8\z\xDE<\z/\z\xE9\z>\z" OPEN
   READER XML-KIND:START NEXT=
   XML:NAME$ s\" é" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" 😀" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE
   s\" \xFE\xFF\z<\z\xE9\z>\xD8\x3D\xDE\z\z<\z/\z\xE9\z>" OPEN
   READER XML-KIND:START NEXT=
   XML:NAME$ s\" é" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" 😀" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: INTERLEAVED ( -- )
   LE$ OPEN
   BE$ OPEN
   XML:SOURCE-ENCODING
   XML-ENCODING:UTF16-BE XML-ENCODING:EQ TTRUE
   swap XML:SOURCE-ENCODING
   XML-ENCODING:UTF16-LE XML-ENCODING:EQ TTRUE
   swap XML:SOURCE-CLOSE XML:SOURCE-CLOSE ;

: BOMLESS-READ ( -- )
   s\" <?xml version='1.0' encoding='UTF-16LE'?><a>x</a>"
   true ASCII>UTF16 OPEN
   XML:SOURCE-BOM$ STR:LEN 0 T=
   XML:SOURCE-LEXICAL$
   s\" <?xml version='1.0' encoding='UTF-16LE'?><a>x</a>" T$=
   READER
   XML-KIND:PI NEXT= XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" x" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE
   s\" <?xml version='1.0' encoding='utf-16be'?><a>x</a>"
   false ASCII>UTF16 OPEN
   XML:SOURCE-BOM$ STR:LEN 0 T=
   READER
   XML-KIND:PI NEXT= XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" x" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: BAD-NEXT ( str n -- )
   {: want:n :}
   OPEN READER
   ['] DRAIN catch want T=
   ['] DRAIN catch dup XML:E-STATE T= XML:INPUT-FAULT? TFALSE
   XML:CLOSE XML:SOURCE-CLOSE ;

: BAD-INIT ( str n -- )
   {: want:n :}
   [: dup OPEN XML:SOURCE-CLOSE ;] catch dup want T= XML:INPUT-FAULT? TTRUE
   drop ;

\ A rejection's text: the place, what was expected, the token found and the fix.
: SAID ( n str -- ) {: code:n ws:str :}
   code REASON:TEXT$ ws T$=
   REASON:RELEASE ;

: ASCII-REJECTIONS ( -- )
   s" <?xml version='1.0' encoding='ISO-8859-1'?><a/>"
      XML:E-ENCODING BAD-NEXT
   s\" <?xml version='1.0' encoding='US-ASCII'?><a>é</a>"
      XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0' encoding='US-ASCII'?><é/>"
      XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><!--é--></a>"
      XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><![CDATA[é]]></a>"
      XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/><?p é?>"
      XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/>é"
      XML:E-ENCODING BAD-INIT
   s\" \xEF\xBB\xBF<?xml version='1.0' encoding='US-ASCII'?><a/>"
      XML:E-ENCODING BAD-INIT
   XML:E-ENCODING s" 1:34: expected an encoding that matches the document's bytes, such as `UTF-8` or `UTF-16`, found `US-ASCII`; declare the encoding the document is saved in, or save it as US-ASCII without a byte order mark" SAID
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/>"
      true ASCII>UTF16 XML:E-ENCODING BAD-INIT
   XML:E-ENCODING s" 1:31: expected an encoding that matches the document's bytes, such as `UTF-8` or `UTF-16`, found unit $0055; declare the encoding the document is saved in, or save it as US-ASCII without a byte order mark" SAID
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/>"
      false ASCII>UTF16 XML:E-ENCODING BAD-INIT ;

: BOMLESS-REJECTIONS ( -- )
   s\" <a/>" true ASCII>UTF16 XML:E-ENCODING BAD-INIT
   XML:E-ENCODING s" 1:1: expected a byte order mark or `<?xml` at the start of a UTF-16 document, found unit $003C; begin the document with a byte order mark or an XML declaration, or save it as UTF-8" SAID
   s\" <a/>" false ASCII>UTF16 XML:E-ENCODING BAD-INIT
   s\" <?xml version='1.0'?><a/>"
   true ASCII>UTF16 XML:E-ENCODING BAD-NEXT
   s\" <?xml-stylesheet x?><a/>"
   false ASCII>UTF16 XML:E-ENCODING BAD-NEXT
   s\" <?xml version='1.0' encoding='UTF-16BE'?><a/>"
   true ASCII>UTF16 XML:E-ENCODING BAD-NEXT
   s\" <?xml version='1.0' encoding='UTF-16LE'?><a/>"
   false ASCII>UTF16 XML:E-ENCODING BAD-NEXT
   s\" <?xml version='1.0' encoding='UTF-16'?><a/>"
   true ASCII>UTF16 XML:E-ENCODING BAD-NEXT
   s\" <?xml version='1.0' encoding='UTF-16LE'"
   true ASCII>UTF16 XML:E-TRUNCATED BAD-NEXT
   s\" <?xml version '1.0' encoding='UTF-16LE'?><a/>"
   true ASCII>UTF16 XML:E-MALFORMED BAD-NEXT
   s\"  <?xml version='1.0' encoding='UTF-16LE'?><a/>"
   true ASCII>UTF16 XML:E-SCALAR BAD-INIT ;

: BOMLESS-EDIT ( bool -- )
   {: little:bool :}
   little if
      s\" <?xml version='1.0' encoding='UTF-16LE'?><a>x|KEEP</a>"
   else
      s\" <?xml version='1.0' encoding='UTF-16BE'?><a>x|KEEP</a>"
   then
   little ASCII>UTF16 OPEN
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   XML:CONTENT {: text-off:off text-len:len :}
   XML:CLOSE
   text-len LEN>N 6 T=
   text-off 1 >LEN XML:SOURCE-RANGE
   {: edit-off:off edit-len:len :}
   edit-len LEN>N 2 T=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   s\" A🚗" out XML:ENCODE
   out VEC:BYTES {: encoded:str :}
   encoded STR:LEN 6 T=
   little if
      encoded s\" A\z\x3D\xD8\x97\xDE" T$=
   else
      encoded s\" \zA\xD8\x3D\xDE\x97" T$=
   then
   XML:SOURCE-ORIGINAL$ {: original:str :}
   HEAP:ALLOCATOR original EDIT:INIT
   edit-off edit-len encoded EDIT:REPLACE
   WRITTEN 256 EDIT:WRITE {: written:n :}
   EDIT:CLOSE XML:SOURCE-CLOSE
   out VEC:DELETE
   edit-off OFF>N {: start:n :}
   edit-len LEN>N {: removed:n :}
   WRITTEN BYTE-VIEW start >str original STR:DATA start >str T$=
   WRITTEN BYTE-VIEW start encoded STR:LEN + + written start encoded STR:LEN + - >str
   original STR:DATA start removed + + original STR:LEN start removed + - >str
   T$=
   WRITTEN written >str OPEN
   XML:SOURCE-BOM$ STR:LEN 0 T=
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" A🚗|KEEP" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: COMPOSED-EDIT ( bool -- )
   {: little:bool :}
   s\" <?xml version='1.0' encoding='UTF-16'?><a q='old'>KEEP<![CDATA[old]]>tail</a><!--keep-->"
   little BOM-ASCII OPEN
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML:ATTR-NEXT TTRUE
   XML:ATTR-VALUE {: attr-off:off attr-len:len :}
   XML-KIND:TEXT NEXT=
   XML:CONTENT {: insert-off:off keep-len:len :}
   keep-len LEN>N 4 T=
   XML-KIND:CDATA NEXT=
   XML:CONTENT {: delete-off:off delete-len:len :}
   XML-KIND:TEXT NEXT= XML-KIND:END NEXT=
   XML-KIND:COMMENT NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE
   attr-off attr-len XML:SOURCE-RANGE
   {: attr-wire:off attr-old:len :}
   insert-off 0 >LEN XML:SOURCE-RANGE
   {: insert-wire:off insert-old:len :}
   insert-old LEN>N 0 T=
   delete-off delete-len XML:SOURCE-RANGE
   {: delete-wire:off delete-old:len :}
   XML:SOURCE-LEXICAL$ STR:LEN >OFF 0 >LEN XML:SOURCE-RANGE
   {: eof-wire:off eof-old:len :}
   eof-old LEN>N 0 T=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   s\" A🚗" out XML:ENCODE
   out VEC:COUNT {: attr-added:n :}
   s\" pre-" out XML:ENCODE
   out VEC:COUNT attr-added - {: insert-added:n :}
   s\" " out XML:ENCODE
   out VEC:COUNT attr-added insert-added + T=
   out VEC:BYTES STR:DATA {: encoded :}
   little if
      encoded attr-added >str s\" A\z\x3D\xD8\x97\xDE" T$=
   else
      encoded attr-added >str s\" \zA\xD8\x3D\xDE\x97" T$=
   then
   XML:SOURCE-ORIGINAL$ {: original:str :}
   HEAP:ALLOCATOR original EDIT:INIT
   attr-wire attr-old encoded attr-added >str EDIT:REPLACE
   insert-wire insert-old encoded attr-added + insert-added >str EDIT:REPLACE
   delete-wire delete-old encoded 0 >str EDIT:REPLACE
   eof-wire eof-old encoded 0 >str EDIT:REPLACE
   WRITTEN 256 EDIT:WRITE {: written:n :}
   EDIT:CLOSE XML:SOURCE-CLOSE
   out VEC:DELETE
   attr-wire OFF>N {: a:n :}
   attr-old LEN>N {: ar:n :}
   insert-wire OFF>N {: b:n :}
   delete-wire OFF>N {: c:n :}
   delete-old LEN>N {: cr:n :}
   attr-added ar T=
   WRITTEN BYTE-VIEW a >str original STR:DATA a >str T$=
   WRITTEN BYTE-VIEW a attr-added + + b a ar + - >str
   original STR:DATA a ar + + b a ar + - >str T$=
   WRITTEN BYTE-VIEW b insert-added + + c b - >str
   original STR:DATA b + c b - >str T$=
   WRITTEN BYTE-VIEW c insert-added + + written c insert-added + - >str
   original STR:DATA c cr + + original STR:LEN c cr + - >str T$=
   WRITTEN written >str OPEN
   XML:SOURCE-BOM$ STR:LEN 2 T=
   READER XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML:ATTR-NEXT TTRUE
   CLEARED XML:ATTR-TEXT DECODED$ s\" A🚗" T$=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" pre-KEEP" T$=
   XML-KIND:CDATA NEXT=
   CLEARED XML:TEXT DECODED @ VEC:COUNT 0 T=
   XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" tail" T$=
   XML-KIND:END NEXT= XML-KIND:COMMENT NEXT=
   CLEARED XML:TEXT DECODED$ s\" keep" T$=
   XML-KIND:EOF NEXT= XML:CLOSE XML:SOURCE-CLOSE ;

: WRITE-TINY ( EDIT:editor -- EDIT:editor )
   WRITTEN 1 EDIT:WRITE drop ;

: EDIT-LE ( -- )
   s\" \xFF\xFE<\za\z>\zx\z<\z/\za\z>\z" OPEN
   READER XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   XML:CONTENT {: text-off:off text-len:len :}
   XML:CLOSE
   text-off text-len XML:SOURCE-RANGE {: edit-off:off edit-len:len :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   s" é" out XML:ENCODE
   out VEC:BYTES {: encoded:str :}
   encoded s\" \xE9\z" T$=
   XML:SOURCE-ORIGINAL$ {: original:str :}
   HEAP:ALLOCATOR original EDIT:INIT
   edit-off edit-len encoded EDIT:REPLACE
   $5A WRITTEN c!
   ['] WRITE-TINY catch EDIT:E-CAPACITY T=
   WRITTEN c@ $5A T=
   WRITTEN 256 EDIT:WRITE {: written:n :}
   EDIT:CLOSE XML:SOURCE-CLOSE
   out VEC:DELETE
   WRITTEN written >str s\" \xFF\xFE<\za\z>\z\xE9\z<\z/\za\z>\z" T$=
   WRITTEN written >str OPEN
   READER XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s" é" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: NEGATIVE-RANGE ( XML:source -- XML:source )
   -1 >OFF 0 >LEN XML:SOURCE-RANGE 2drop ;

: HUGE-RANGE ( XML:source -- XML:source )
   $7FFFFFFFFFFFFFFF >OFF 1 >LEN XML:SOURCE-RANGE 2drop ;

: RANGE-RECOVERY ( -- )
   s\" \xFF\xFE<\za\z>\z\x3D\xD8\z\xDE<\z/\za\z>\z" OPEN
   ['] NEGATIVE-RANGE catch XML:E-RANGE T=
   ['] HUGE-RANGE catch XML:E-RANGE T=
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   s\" A🚗" out XML:ENCODE
   out VEC:COUNT 6 T=
   out VEC:DELETE
   READER XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   CLEARED XML:TEXT DECODED$ s\" 😀" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE XML:SOURCE-CLOSE ;

: UTF8-RANGES ( -- )
   s\" \xEF\xBB\xBF<a>é😀</a>" OPEN
   ['] NEGATIVE-RANGE catch XML:E-RANGE T=
   ['] HUGE-RANGE catch XML:E-RANGE T=
   XML:SOURCE-CLOSE ;

: APPENDS-KEEP ( -- )
   s" <a/>" OPEN
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   s" ab" out VEC:APPEND
   s" cd" out XML:ENCODE
   s" <e" out XML:ESCAPE-TEXT
   s" 'f" out XML:ESCAPE-ATTR
   out VEC:BYTES s" abcd&lt;e&apos;f" T$=
   out VEC:DELETE
   XML:SOURCE-CLOSE ;

\ The vector's own bytes escaped and encoded into it while its block moves:
\ STR:TRIM leaves no room, so each append grows the block.
: ESCAPE-OWN ( -- )
   ALLOC-TEST:MOVING 0 [type] u8 VEC:NEW {: v:^ :}
   s" a<b" v VEC:APPEND
   v 3 VEC:TRIM
   v VEC:BYTES v XML:ESCAPE-TEXT
   v VEC:BYTES s" a<ba&lt;b" T$=
   s" <a/>" OPEN
   v 9 VEC:TRIM
   v VEC:BYTES v XML:ENCODE
   v VEC:BYTES s" a<ba&lt;ba<ba&lt;b" T$=
   XML:SOURCE-CLOSE
   v VEC:DELETE ;

: COUNTED-STORAGE ( -- )
   ALLOC-TEST:COUNTING {: al:^ :}
   0 ALLOC-TEST:TAKEN !  0 ALLOC-TEST:FREED !
   s" a rejected document takes no storage" T-LABEL
   [: al s\" \xFF\xFE\x00\xDC" XML:SOURCE-INIT XML:SOURCE-CLOSE ;]
   catch XML:E-UTF16 T=
   ALLOC-TEST:TAKEN @ 0 T=
   s" a source's close frees the storage it took" T-LABEL
   al LE$ XML:SOURCE-INIT XML:SOURCE-CLOSE
   ALLOC-TEST:TAKEN @ 0 > TTRUE
   ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T=
   ALLOC-TEST:TAKEN @ {: before:n :}
   al s" <a/>" XML:SOURCE-INIT XML:SOURCE-OWN XML:OWNER-CLOSE
   ALLOC-TEST:TAKEN @ before > TTRUE
   ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T=
   s" a source rejected storage midway frees what it took" T-LABEL
   1
   begin
      {: k:n :}
      0 ALLOC-TEST:TAKEN !  0 ALLOC-TEST:FREED !  k ALLOC-TEST:REJECTED !
      [: al LE$ XML:SOURCE-INIT XML:SOURCE-CLOSE ;] catch {: code:n :}
      ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T=
      code 0<>
   while
      code E-MEM-SIZE T=
      k 1+
   repeat
   0 ALLOC-TEST:REJECTED ! ;

\ The range property: a document of drawn scalars, as UTF-16LE, UTF-16BE or
\ UTF-8 with or without a byte order mark, and ranges at drawn lexical offsets,
\ up to two past the end. MARKED holds the document; MARKED-AT holds, per
\ lexical offset, the original offset its scalar was written at, or -1 inside
\ one. SOURCE-RANGE, then OWNER-RANGE on the owned source, answers those
\ offsets, E-BOUNDARY when an end is -1, and E-RANGE past the end.
500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
1000 constant SCALARS-MOST
\ Room for SCALARS-MOST astral scalars, a BOM and the end offset.
4096 constant MARKED-CAP
create MARKED MARKED-CAP allot
create MARKED-AT MARKED-CAP cells allot
variable MARKED-LEX
variable MARKED-WIRE
\ 0 UTF-16LE, 1 UTF-16BE, 2 UTF-8 with a BOM, 3 UTF-8 without one.
variable FORM
variable GOT-OFF
variable GOT-LEN
variable MISSED

: WIDE? ( -- bool ) FORM @ 2 < ;

: MARK-UNIT ( n -- )
   {: unit:n :}
   MARKED-WIRE @ {: at:n :}
   FORM @ 0= if
      unit >U8 MARKED at + c!
      unit 8 rshift >U8 MARKED at 1+ + c!
   else
      unit 8 rshift >U8 MARKED at + c!
      unit >U8 MARKED at 1+ + c!
   then
   at 2 + MARKED-WIRE ! ;

: MARK-WIDE ( n -- )
   {: scalar:n :}
   scalar $10000 < if scalar MARK-UNIT exit then
   scalar $10000 - {: pair:n :}
   pair 10 rshift $D800 + MARK-UNIT
   pair $3FF and $DC00 + MARK-UNIT ;

: MARK-UTF8 ( n -- )
   {: scalar:n :}
   MARKED-WIRE @ {: at:n :}
   scalar MARKED at + UTF8:SCALAR! drop
   at scalar UTF8:SCALAR-WIDTH + MARKED-WIRE ! ;

: MARK-BOM ( -- )
   FORM @ 3 = if exit then
   WIDE? if $FEFF MARK-UNIT else $FEFF MARK-UTF8 then ;

: MARK-SCALAR ( n -- )
   {: scalar:n :}
   scalar UTF8:SCALAR-WIDTH {: width:n :}
   MARKED-LEX @ {: lex:n :}
   MARKED-WIRE @ MARKED-AT lex cells + !
   width 1 ?do -1 MARKED-AT lex i + cells + ! loop
   lex width + MARKED-LEX !
   WIDE? if scalar MARK-WIDE else scalar MARK-UTF8 then ;

\ A scalar XML 1.0 allows, of class + 1 UTF-8 bytes.
: DRAW-SCALAR ( n -- n )
   {: class:n :}
   class 0= if 26 PROP:RND% $61 + exit then
   class 1 = if $780 PROP:RND% $80 + exit then
   class 2 = if
      $EFFE PROP:RND% $800 + dup $D800 >= if $800 + then exit
   then
   $100000 PROP:RND% $10000 + ;

: FORM$ ( -- str )
   FORM @ 0= if s" UTF-16LE:" exit then
   FORM @ 1 = if s" UTF-16BE:" exit then
   FORM @ 2 = if s" UTF-8 with a BOM:" exit then
   s" UTF-8:" ;

: NOTE-SCALAR ( n -- )
   {: scalar:n :}
   s"  U+" PROP:NOTE
   scalar $10000 < if 4 else scalar $100000 < if 5 else 6 then then
   {: digits:n :}
   scalar digits FMT:HEX-WIDTH$ PROP:NOTE ;

\ A scalar is two draws, a kind and a value; kind 0 ends the document, so
\ deleting any two adjacent draws of the list drops one scalar. The low kinds
\ are the wide scalars: lowering widens, so reduction reaches fewer scalars.
: DRAW-DOC ( -- str )
   4 PROP:RND% FORM !
   0 MARKED-LEX ! 0 MARKED-WIRE !
   MARK-BOM FORM$ PROP:NOTE
   0
   begin
      dup SCALARS-MOST < if 129 PROP:RND% else 0 then
      dup 0<>
   while
      1- 4 mod 3 swap - DRAW-SCALAR dup NOTE-SCALAR MARK-SCALAR 1+
   repeat
   2drop s" ; " PROP:NOTE
   MARKED-WIRE @ MARKED-AT MARKED-LEX @ cells + !
   MARKED MARKED-WIRE @ >str ;

\ A start drawn back from two past the end: reduction moves it to the end,
\ which stays a boundary when a scalar widens.
: DRAW-RANGE ( -- n n )
   MARKED-LEX @ 2 + {: last:n :}
   last last 1+ PROP:RND% - {: start:n :}
   start last start - 1+ PROP:RND% ;

\ The model's answer for a range: original offset, length and throw code.
: WANT ( n n -- n n n )
   {: start:n count:n :}
   MARKED-LEX @ {: size:n :}
   start size > count size start - > or if 0 0 XML:E-RANGE exit then
   MARKED-AT start cells + @ {: from:n :}
   MARKED-AT start count + cells + @ {: to:n :}
   from 0< to 0< or if 0 0 XML:E-BOUNDARY exit then
   from to from - 0 ;

: NOTE-ANSWER ( n n n -- )
   {: off:n len:n code:n :}
   off FMT:INT$ PROP:NOTE s" +" PROP:NOTE len FMT:INT$ PROP:NOTE
   s"  code " PROP:NOTE code FMT:INT$ PROP:NOTE ;

\ Counts and notes a range whose answer, GOT-OFF and GOT-LEN after code,
\ differs from the model's.
: RANGE-CHECK ( n n n -- )
   {: start:n count:n code:n :}
   start count WANT {: off:n len:n want:n :}
   code want = want 0= if
      GOT-OFF @ off = and GOT-LEN @ len = and
   then
   if exit then
   1 MISSED +!
   s" range " PROP:NOTE start FMT:INT$ PROP:NOTE
   s" +" PROP:NOTE count FMT:INT$ PROP:NOTE
   s"  wants " PROP:NOTE off len want NOTE-ANSWER
   s" , got " PROP:NOTE GOT-OFF @ GOT-LEN @ code NOTE-ANSWER
   s" ; " PROP:NOTE ;

: SOURCE-CASE ( XML:source -- XML:source )
   DRAW-RANGE {: start:n count:n :}
   0 GOT-OFF ! 0 GOT-LEN !
   [: start >OFF count >LEN XML:SOURCE-RANGE
      LEN>N GOT-LEN ! OFF>N GOT-OFF ! ;] catch
   start count rot RANGE-CHECK ;

: OWNER-CASE ( XML:source-owner -- )
   {: owner :}
   DRAW-RANGE {: start:n count:n :}
   0 GOT-OFF ! 0 GOT-LEN !
   [: owner start >OFF count >LEN XML:OWNER-RANGE
      LEN>N GOT-LEN ! OFF>N GOT-OFF ! ;] catch
   start count rot RANGE-CHECK ;

: RANGES-OK? ( -- bool )
   0 MISSED !
   DRAW-DOC OPEN
   begin 6 PROP:MORE? while SOURCE-CASE repeat
   XML:SOURCE-OWN {: owner :}
   begin 6 PROP:MORE? while owner OWNER-CASE repeat
   owner XML:OWNER-CLOSE
   MISSED @ 0= ;

: RANGES ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" source ranges" T-LABEL
   PROPERTY-RUN [: RANGES-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;


: WIDE-PUT ( ^VEC:vector<u8> str -- )
   {: wire:^ text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ wire VEC:PUSH c!
      0 wire VEC:PUSH c!
   loop ;


\ Mapping costs time bounded whatever the offset, or the test overruns
\ its CPU budget.
: WIDE-OWNER-RANGES ( -- )
   CHILDREN 4 * 7 + 2 * 2 + {: size:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: wire:^ :}
   wire size VEC:RESERVE-N
   $FF wire VEC:PUSH c! $FE wire VEC:PUSH c!
   wire s" <r>" WIDE-PUT
   CHILDREN 0 ?do wire s" <a/>" WIDE-PUT loop
   wire s" </r>" WIDE-PUT
   wire VEC:COUNT size T=
   wire VEC:BYTES OPEN XML:SOURCE-OWN {: owner :}
   0 WIDE-BAD !
   CHILDREN 0 ?do
      owner i 4 * 3 + >OFF 4 >LEN XML:OWNER-RANGE
      LEN>N 8 <> swap OFF>N i 4 * 3 + 2 * 2 + <> or if 1 WIDE-BAD +! then
   loop
   WIDE-BAD @ 0 T=
   owner XML:OWNER-CLOSE
   wire VEC:DELETE ;

: REJECTIONS ( -- )
   s\" \xFF\xFE<" XML:E-UTF16 BAD-INIT
   s\" \xFF\xFE\x00\xDC" XML:E-UTF16 BAD-INIT
   s\" \xFF\xFE\x00\xD8" XML:E-UTF16 BAD-INIT
   s\" \xFE\xFF\xDC\x00" XML:E-UTF16 BAD-INIT
   s\" \xFF\xFE\x01\z" XML:E-SCALAR BAD-INIT
   s\" \xFF\xFE\z\xD8A\z" XML:E-UTF16 BAD-INIT
   s\" \xFF\xFE\z\z\z\z" XML:E-ENCODING BAD-INIT
   s\" \z\z\xFE\xFF" XML:E-ENCODING BAD-INIT
   s\" \z\z\xFE\xFF<a/>" XML:E-ENCODING BAD-INIT
   XML:E-ENCODING s" 1:1: expected a UTF-8 or UTF-16 document, found byte $00; save the document as UTF-8 or UTF-16" SAID
   s\" <\za\z/\z>\z" XML:E-ENCODING BAD-INIT
   s\" <a>\xC0\x80</a>" XML:E-UTF8 BAD-INIT
   s\" <a>\xED\xA0\x80</a>" XML:E-UTF8 BAD-INIT
   s\" \xFF\xFE<\za\z>\z\x01\z<\z/\za\z>\z" XML:E-SCALAR BAD-INIT
   s\" <?xml version='1.0' encoding='UTF-16LE'?><a/>"
   true BOM-ASCII XML:E-ENCODING BAD-NEXT
   s\" \xEF\xBB\xBF\xEF\xBB\xBF<a/>" OPEN READER
   ['] DRAIN catch XML:E-MALFORMED T=
   XML:CLOSE XML:SOURCE-CLOSE ;


\ A source reader's rejection: its code and its text, read at the catch.
: SAID-NEXT ( str n str -- )
   {: want:n ws:str :}
   OPEN READER
   ['] DRAIN catch want T=
   want REASON:TEXT$ ws T$=
   REASON:RELEASE
   XML:CLOSE XML:SOURCE-CLOSE ;

: DECLARATION-TEXTS ( -- )
   s" UTF-16 without a byte order mark names the encoding it is missing" T-LABEL
   s" <?xml version='1.0'?><a/>" true ASCII>UTF16 XML:E-ENCODING
   s\" 1:20: expected `encoding` after `version`, found `?`; declare `encoding=\qUTF-16LE\q` or `encoding=\qUTF-16BE\q`, as the document's bytes are"
   SAID-NEXT
   s" an attribute in the encoding's place is named" T-LABEL
   s" <?xml version='1.0' standalone='yes'?><a/>" true ASCII>UTF16 XML:E-ENCODING
   s\" 1:21: expected `encoding` after `version`, found `standalone`; declare `encoding=\qUTF-16LE\q` or `encoding=\qUTF-16BE\q`, as the document's bytes are"
   SAID-NEXT
   s" a byte order mark takes UTF-16" T-LABEL
   s" <?xml version='1.0' encoding='UTF-8'?><a/>" true BOM-ASCII XML:E-ENCODING
   s\" 1:32: expected `UTF-16`, as the byte order mark shows, found `UTF-8`; declare `encoding=\qUTF-16\q`"
   SAID-NEXT
   s" little-endian UTF-16 without a byte order mark takes UTF-16LE" T-LABEL
   s" <?xml version='1.0' encoding='UTF-16BE'?><a/>" true ASCII>UTF16 XML:E-ENCODING
   s\" 1:31: expected `UTF-16LE`, the encoding of the document's bytes, found `UTF-16BE`; declare `encoding=\qUTF-16LE\q`"
   SAID-NEXT
   s" big-endian UTF-16 without a byte order mark takes UTF-16BE" T-LABEL
   s" <?xml version='1.0' encoding='UTF-16LE'?><a/>" false ASCII>UTF16 XML:E-ENCODING
   s\" 1:31: expected `UTF-16BE`, the encoding of the document's bytes, found `UTF-16LE`; declare `encoding=\qUTF-16BE\q`"
   SAID-NEXT
   s" UTF-16 without a byte order mark begins with its declaration" T-LABEL
   s" <?xml-stylesheet x?><a/>" false ASCII>UTF16 XML:E-ENCODING
   s\" 1:1: expected an XML declaration, which a UTF-16 document without a byte order mark begins with, found `<`; begin the document with `<?xml version=\q1.0\q encoding=\qUTF-16LE\q?>` or its `UTF-16BE` form, or with a byte order mark"
   SAID-NEXT ;

: UNIT-TEXTS ( -- )
   s" a UTF-16 line ends at an LF unit, not at an LF byte of another unit" T-LABEL
   s\" \xFF\xFE<\za\z>\z\x0A\z\x0A\x01\z\xDC<\z/\za\z>\z" XML:E-UTF16 BAD-INIT
   XML:E-UTF16 s" 2:2: expected a character, or a high surrogate before a low one, found unit $DC00; write the high surrogate before the low one, or remove the low surrogate" SAID
   s" a lone last byte of UTF-16 is placed after the last unit" T-LABEL
   s\" \xFF\xFE<\za\z/\z>\zA" XML:E-UTF16 BAD-INIT
   XML:E-UTF16 s" 1:6: expected a UTF-16 unit of two bytes, found byte $41; write the last character whole, or remove the stray byte" SAID
   s" a big-endian high surrogate before another unit is placed at that unit" T-LABEL
   s\" \xFE\xFF\z<\za\z>\xD8\z\zA\z<\z/\za\z>" XML:E-UTF16 BAD-INIT
   XML:E-UTF16 s" 1:6: expected a low surrogate after the high surrogate, found unit $0041; write the low surrogate after the high one, or remove the high surrogate" SAID
   s" a hidden read places a lone high surrogate and hides the unit after it" T-LABEL
   [: s\" \xFE\xFF\z<\za\z>\xD8\z\zA\z<\z/\za\z>" XML:E-UTF16 BAD-INIT ;] REASON:HIDDEN
   XML:E-UTF16 s" 1:6: expected a low surrogate after the high surrogate, found (hidden); write the low surrogate after the high one, or remove the high surrogate" SAID
   s" a UTF-16 character XML 1.0 does not allow is found as its unit" T-LABEL
   s\" \xFF\xFE<\za\z>\z\xFE\xFF<\z/\za\z>\z" XML:E-SCALAR BAD-INIT
   XML:E-SCALAR s" 1:5: expected a character XML 1.0 allows, found unit $FFFE; remove the character, or write one XML 1.0 allows" SAID
   s" a byte no UTF-8 character starts is placed by lines" T-LABEL
   s\" <a>\x0A<b/>\x0A\xFF</a>" XML:E-UTF8 BAD-INIT
   XML:E-UTF8 s" 3:1: expected a UTF-8 character, found byte $FF; write the text in UTF-8" SAID ;

\ Each source-stage case and the reader case after it reject documents that
\ differ only at the rejected place, and give it one line and column.
: PLACE-TEXTS ( -- )
   s" a source stage counts a UTF-8 byte order mark on line 1" T-LABEL
   s\" \xEF\xBB\xBF<a><b>xxxxxxxx</b><c>yyyyyyyy</c>\x01</a>" XML:E-SCALAR BAD-INIT
   XML:E-SCALAR s" 1:37: expected a character XML 1.0 allows, found byte $01; remove the character, or write one XML 1.0 allows" SAID
   s" a source reader counts a UTF-8 byte order mark on line 1" T-LABEL
   s\" \xEF\xBB\xBF<a><b>xxxxxxxx</b><c>yyyyyyyy</c>&foo;</a>" XML:E-ENTITY
   s" 1:37: expected `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`, found `&foo;`; write `&amp;` for a literal `&`, and end each reference with `;`"
   SAID-NEXT
   s" a source stage counts UTF-16LE in units" T-LABEL
   s\" \xFF\xFE<\za\z>\z\n\z<\zb\z>\z\xE9\z\x3D\xD8\z\xDE\x01\z<\z/\zb\z>\z<\z/\za\z>\z" XML:E-SCALAR BAD-INIT
   XML:E-SCALAR s" 2:7: expected a character XML 1.0 allows, found unit $0001; remove the character, or write one XML 1.0 allows" SAID
   s" a source reader counts UTF-16LE in units" T-LABEL
   s\" \xFF\xFE<\za\z>\z\n\z<\zb\z>\z\xE9\z\x3D\xD8\z\xDE&\zf\zo\zo\z;\z<\z/\zb\z>\z<\z/\za\z>\z" XML:E-ENTITY
   s" 2:7: expected `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`, found `&foo;`; write `&amp;` for a literal `&`, and end each reference with `;`"
   SAID-NEXT
   s" a source stage counts UTF-16BE in units" T-LABEL
   s\" \xFE\xFF\z<\za\z>\z\n\z<\zb\z>\z\xE9\xD8\x3D\xDE\z\z\x01\z<\z/\zb\z>\z<\z/\za\z>" XML:E-SCALAR BAD-INIT
   XML:E-SCALAR s" 2:7: expected a character XML 1.0 allows, found unit $0001; remove the character, or write one XML 1.0 allows" SAID
   s" a source reader counts UTF-16BE in units" T-LABEL
   s\" \xFE\xFF\z<\za\z>\z\n\z<\zb\z>\z\xE9\xD8\x3D\xDE\z\z&\zf\zo\zo\z;\z<\z/\zb\z>\z<\z/\za\z>" XML:E-ENTITY
   s" 2:7: expected `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`, found `&foo;`; write `&amp;` for a literal `&`, and end each reference with `;`"
   SAID-NEXT ;

DECODED-NEW
T-RESET
UTF16-READ
UTF8-READ
ASCII-READ
ASCII-OUTPUT
ASCII-REJECTIONS
DECLARED-BOM
UNICODE-UTF16
INTERLEAVED
BOMLESS-READ
BOMLESS-REJECTIONS
true BOMLESS-EDIT
false BOMLESS-EDIT
true COMPOSED-EDIT
false COMPOSED-EDIT
EDIT-LE
RANGE-RECOVERY
UTF8-RANGES
RANGES
WIDE-OWNER-RANGES
APPENDS-KEEP
ESCAPE-OWN
COUNTED-STORAGE
REJECTIONS
DECLARATION-TEXTS
UNIT-TEXTS
PLACE-TEXTS
DECODED @ VEC:DELETE
T-REPORT
;package
