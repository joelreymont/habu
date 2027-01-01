require src/lib/test/assert.f
require src/lib/xml/names.f
require src/lib/xml/read.f
require src/lib/xml/scalar.f
require src/lib/xml/state.f
require src/lib/xml/write.f
require src/lib/xml.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/test/counting-allocator.f
require src/lib/property.f
require src/lib/utf16.f
require src/lib/xml/source.f

package XML-TEST
using XML

$400 constant TEXT-CAP
create OTHER-BUF TEXT-CAP allot
PTR-VARIABLE INPUT-SOURCE
variable INPUT-LEN
variable INPUT-POS
variable INPUT-LIMIT
variable INPUT-FAIL
create INPUT-BIG 8200 allot
TYPED-VARIABLE DEEP-DOC ^VEC:vector<u8>
TYPED-VARIABLE DECODED ^VEC:vector<u8>
TYPED-VARIABLE ESCAPED-OUT ^VEC:vector<u8>
100000 constant DEEP-LEVELS
4 BUFFER: DEEP-NAME
variable DEEP-BAD
TYPED-VARIABLE RD XML:cursor
TYPED-VARIABLE RD2 XML:cursor

CAST: TOKEN>N ( XML:kind -- n )

: OPEN ( str -- XML:reader )
   {: source:str :}
   RD HEAP:ALLOCATOR source INIT ;

: NEXT= ( XML:reader XML:kind -- XML:reader )
   TOKEN>N {: expected:n :}
   NEXT TOKEN>N expected T= ;

: RAW= ( XML:reader n n -- XML:reader )
   {: start:n size:n :}
   RAW LEN>N size T= OFF>N start T= ;

: NAME= ( XML:reader str -- XML:reader )
   {: expected:str :}
   NAME$ expected T$= ;

: LOCAL= ( XML:reader str -- XML:reader )
   {: expected:str :}
   LOCAL$ expected T$= ;

: DECODED-NEW ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DECODED ! ;
: DECODED-CLEAR ( -- ) DECODED @ 0 VEC:RESIZE ;
: CLEARED ( -- ^VEC:vector<u8> ) DECODED-CLEAR DECODED @ ;
: DECODED$ ( -- str ) DECODED @ VEC:BYTES ;

: URI= ( XML:reader str -- XML:reader )
   {: expected:str :}
   CLEARED URI DECODED$ expected T$= ;

: PREFIX= ( XML:reader str str -- XML:reader )
   {: prefix:str expected:str :}
   prefix T-LABEL
   prefix CLEARED PREFIX-URI TTRUE
   DECODED$ expected T$= ;

: PREFIX-MISSING ( XML:reader str -- XML:reader )
   {: prefix:str :}
   s" Z" CLEARED VEC:APPEND
   prefix DECODED @ PREFIX-URI TFALSE
   DECODED$ s" Z" T$= ;

: PREFIX-READ ( XML:reader -- XML:reader )
   s" p" CLEARED PREFIX-URI drop ;

: TEXT= ( XML:reader str -- XML:reader )
   {: expected:str :}
   CLEARED TEXT DECODED$ expected T$= ;

: ATTR-NAME= ( XML:reader str -- XML:reader )
   {: expected:str :}
   ATTR-NAME$ expected T$= ;

: ATTR-URI= ( XML:reader str -- XML:reader )
   {: expected:str :}
   CLEARED ATTR-URI DECODED$ expected T$= ;

: ATTR-TEXT= ( XML:reader str -- XML:reader )
   {: expected:str :}
   CLEARED ATTR-TEXT DECODED$ expected T$= ;

: DRAIN ( XML:reader -- XML:reader )
   begin NEXT TOKEN>N XML-KIND:EOF TOKEN>N <> while repeat ;

: INPUT-SET ( str n n -- )
   {: source:str limit:n fail-at:n :}
   source STR:DATA INPUT-SOURCE ! source STR:LEN INPUT-LEN !
   limit INPUT-LIMIT ! fail-at INPUT-FAIL !
   0 INPUT-POS ! ;

: INPUT-FILL ( ^n SPAN:span<u8> -- n )
   {: pos:^ output :}
   pos @ INPUT-FAIL @ >= if -9299 throw then
   INPUT-LEN @ pos @ -
   output SPAN:LEN min INPUT-LIMIT @ min {: count:n :}
   count 0= if 0 exit then
   INPUT-SOURCE @ pos @ + count >str output SPAN:COPY
   count pos +! count ;

: INPUT-OPEN ( -- XML:reader )
   RD HEAP:ALLOCATOR INPUT-POS ['] INPUT-FILL INIT-INPUT ;

: INPUT-FAILURE ( -- n )
   INPUT-OPEN ['] DRAIN catch swap XML:CLOSE ;

\ Answers one byte past the span it was lent.
: INPUT-OVER-COUNT ( ^n SPAN:span<u8> -- n )
   {: pos:^ output :}
   output SPAN:LEN 1 + ;

: INPUT-OVER-COUNT-RC ( -- n )
   RD HEAP:ALLOCATOR INPUT-POS ['] INPUT-OVER-COUNT INIT-INPUT
   ['] DRAIN catch swap XML:CLOSE ;

: INPUT-BAD ( str n -- )
   {: source:str expected:n :}
   source 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE expected T= ;

\ The reader opens inside the caught body: `catch` restores each stack's
\ depth, not its contents, so a reader opened before it comes back stale.
: BAD ( str n -- )
   {: expected:n :}
   [: dup OPEN ['] DRAIN catch swap XML:CLOSE throw ;] catch expected T=
   drop ;

: BAD-INIT ( str n -- )
   {: expected:n :}
   [: dup OPEN XML:CLOSE ;] catch expected T=
   drop ;

: EMPTY-ELEMENT ( -- )
   s" <a/>" OPEN
   XML-KIND:START NEXT= 0 4 RAW= s" a" NAME=
   XML:DEPTH 1 T=
   ATTR-NEXT TFALSE
   XML-KIND:END NEXT= 4 0 RAW= s" a" NAME=
   XML:DEPTH 1 T=
   XML-KIND:EOF NEXT= 4 0 RAW= XML:DEPTH 0 T=
   XML-KIND:EOF NEXT= XML:CLOSE ;

\ A DOCTYPE that holds no declarations gives no event, and what follows it
\ keeps its place.
: DOCTYPES ( -- )
   s\" <?xml version='1.0'?>\n<!DOCTYPE a SYSTEM 'http://x/\"&<a.dtd' ><!--c-->\n<a/>" OPEN
   XML-KIND:PI NEXT= XML-KIND:TEXT NEXT= XML-KIND:COMMENT NEXT= 62 8 RAW=
   XML-KIND:TEXT NEXT= XML-KIND:START NEXT= 71 4 RAW= s" a" NAME=
   DRAIN XML:CLOSE
   s\" <!DOCTYPE a PUBLIC \"-//X//DTD a//EN\"\n'a.dtd'><a/>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE 0 T=
   s" <!DOCTYPE b><a/>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE 0 T= ;

\ An entity only the unread DTD may declare reads as its letters, in text and in
\ a value, beside predefined ones; what is no reference to a name is no entity
\ there either, and a DOCTYPE that names no DTD declares none.
: DTD-ENTITIES ( -- )
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a k='&nbsp;&lt;&x;'>C:&backslash;b &amp;&quot;&é;&#65;</a>" OPEN
   XML-KIND:START NEXT= ATTR-NEXT TTRUE s" &nbsp;<&x;" ATTR-TEXT=
   XML-KIND:TEXT NEXT= s\" C:&backslash;b &\"&é;A" TEXT=
   DRAIN XML:CLOSE
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a k='&nbsp;'>&backslash;</a>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE 0 T=
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a>AT&T Ltd</a>" E-ENTITY BAD
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a>&amp</a>" E-ENTITY BAD
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a>a & b</a>" E-ENTITY BAD
   s" <!DOCTYPE a SYSTEM 'a.dtd'><a>&#x;</a>" E-ENTITY BAD
   s" <!DOCTYPE a><a>&nbsp;</a>" E-ENTITY BAD ;

: NAMESPACE-SCOPES ( -- )
   s\" <a xmlns='urn:outer' xmlns:p='urn:p' plain='x' p:id='1'><p:b xmlns:p='urn:inner'><c xmlns=''/></p:b></a>" OPEN
   XML-KIND:START NEXT= s" urn:outer" URI=
   ATTR-NEXT TTRUE s" xmlns" ATTR-NAME=
   s" http://www.w3.org/2000/xmlns/" ATTR-URI=
   ATTR-NEXT TTRUE s" xmlns:p" ATTR-NAME=
   ATTR-NEXT TTRUE s" plain" ATTR-NAME= s" " ATTR-URI=
   ATTR-NEXT TTRUE s" p:id" ATTR-NAME= s" urn:p" ATTR-URI=
   ATTR-LOCAL$ s" id" T$=
   ATTR-NEXT TFALSE
   ATTR-RESET ATTR-NEXT TTRUE s" xmlns" ATTR-NAME=
   XML-KIND:START NEXT= s" p:b" NAME= s" b" LOCAL= s" urn:inner" URI=
   XML-KIND:START NEXT= s" " URI=
   XML-KIND:END NEXT= s" " URI=
   XML-KIND:END NEXT= s" urn:inner" URI=
   XML-KIND:END NEXT= s" urn:outer" URI=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: NAMESPACE-ENTITIES ( -- )
   s\" <p:a p:x='1' xmlns:p='urn:&#x61;' xml:lang='en'/>" OPEN
   XML-KIND:START NEXT= s" urn:a" URI=
   ATTR-NEXT TTRUE s" urn:a" ATTR-URI=
   ATTR-NEXT TTRUE
   ATTR-NEXT TTRUE s" http://www.w3.org/XML/1998/namespace" ATTR-URI=
   XML:CLOSE ;

: PREFIX-VALUES ( -- )
   s" <a xmlns='urn:root' xmlns:req='urn:one' xmlns:alias='urn:one' xmlns:mc='urn:mc'><mc:Choice Requires='req alias'><b xmlns:req='urn:two' xmlns=''/></mc:Choice></a>" OPEN
   XML-KIND:START NEXT=
   s" req" s" urn:one" PREFIX=
   s" alias" s" urn:one" PREFIX=
   s" " s" urn:root" PREFIX=
   s" xml" s" http://www.w3.org/XML/1998/namespace" PREFIX=
   s" xmlns" PREFIX-MISSING
   s" absent" PREFIX-MISSING
   XML-KIND:START NEXT=
   ATTR-NEXT TTRUE s" Requires" ATTR-NAME=
   s" req alias" ATTR-TEXT=
   s" req" s" urn:one" PREFIX=
   s" alias" s" urn:one" PREFIX=
   s" absent" PREFIX-MISSING s" Requires" ATTR-NAME=
   XML-KIND:START NEXT=
   s" req" s" urn:two" PREFIX=
   s" alias" s" urn:one" PREFIX=
   s" " s" " PREFIX=
   XML-KIND:END NEXT= s" req" s" urn:two" PREFIX=
   XML-KIND:END NEXT= s" req" s" urn:one" PREFIX=
   s" " s" urn:root" PREFIX=
   XML-KIND:END NEXT= s" req" s" urn:one" PREFIX=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: PREFIX-ENTITY-AND-SCOPE ( -- )
   s\" <?go?><a xmlns:p='urn:&#97;\r\nz'><!--inside--><?go in?><b/></a><!--outside-->" OPEN
   XML-KIND:PI NEXT=
   ['] PREFIX-READ catch E-STATE T=
   XML-KIND:START NEXT=
   s" p" s" urn:a z" PREFIX=
   XML-KIND:COMMENT NEXT= s" p" s" urn:a z" PREFIX=
   XML-KIND:PI NEXT= s" p" s" urn:a z" PREFIX=
   XML-KIND:START NEXT= s" p" s" urn:a z" PREFIX=
   XML-KIND:END NEXT= s" p" s" urn:a z" PREFIX=
   XML-KIND:END NEXT= s" p" s" urn:a z" PREFIX=
   XML-KIND:COMMENT NEXT= ['] PREFIX-READ catch E-STATE T=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: SCALARS-AND-OFFSETS ( -- )
   s\" \xEF\xBB\xBF<é>😀&amp;&#x1F680;\r\nZ&#13;</é>" OPEN
   XML-KIND:START NEXT= 3 4 RAW= s" é" NAME=
   XML-KIND:TEXT NEXT= 7 26 RAW=
   s\" 😀&🚀\nZ\r" TEXT=
   XML-KIND:END NEXT= 33 5 RAW=
   XML-KIND:EOF NEXT= 38 0 RAW=
   XML:CLOSE ;

: ATTRIBUTES-AND-SPANS ( -- )
   s\" <a q = 'x\r\ny\t&amp;&#9;&#13;&quot;&apos;&lt;&gt;'/>" OPEN
   XML-KIND:START NEXT=
   ATTR-NEXT TTRUE
   ATTR-RAW LEN>N 45 T= OFF>N 3 T=
   s\" x y &\t\r\q'<>" ATTR-TEXT=
   ATTR-VALUE$ s\" x\r\ny\t&amp;&#9;&#13;&quot;&apos;&lt;&gt;" T$=
   XML:CLOSE ;

: MARKUP-TEXT ( -- )
   s\" <?xml version='1.0' encoding='uTf-8' standalone='yes'?><!--a&amp;--><a><![CDATA[]]><![CDATA[x&y\r\nz]]><?go a&b?></a>" OPEN
   XML-KIND:PI NEXT= s" xml" NAME=
   s" version='1.0' encoding='uTf-8' standalone='yes'" TEXT=
   XML-KIND:COMMENT NEXT= s" a&amp;" TEXT=
   XML-KIND:START NEXT=
   XML-KIND:CDATA NEXT= s" " TEXT=
   XML-KIND:CDATA NEXT= s\" x&y\nz" TEXT=
   XML-KIND:PI NEXT= s" go" NAME= s" a&b" TEXT=
   XML-KIND:END NEXT=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: UNICODE-NAMES ( -- )
   s" <名:根 xmlns:名='urn:名' 名:值='é'><𐀀/></名:根>" OPEN
   XML-KIND:START NEXT= s" 根" LOCAL= s" urn:名" URI=
   XML-KIND:START NEXT= s" 𐀀" NAME=
   DRAIN XML:CLOSE ;

: MALFORMED-INPUT ( -- )
   s" " E-MALFORMED BAD
   s" <a>" E-TRUNCATED BAD
   s" <a" E-TRUNCATED BAD
   s" x<a/>" E-MALFORMED BAD
   s" <a>]]></a>" E-MALFORMED BAD
   s" <!--a" E-TRUNCATED BAD
   s" <a><![CDATA[x" E-TRUNCATED BAD
   s" <?go" E-TRUNCATED BAD
   s" <?go?><a/>" OPEN DRAIN XML:CLOSE
   s" <a q='x/>" E-TRUNCATED BAD
   s" <a></a x='1'>" E-MALFORMED BAD
   s" <!DOCTYPE a [<!ENTITY x SYSTEM 'file:///no'>]><a/>" E-DTD BAD ;

: BAD-ENTITIES ( -- )
   s" <a>&unknown;</a>" E-ENTITY BAD
   s" <a>&amp</a>" E-ENTITY BAD
   s" <a>&#;</a>" E-ENTITY BAD
   s" <a>&#x;</a>" E-ENTITY BAD
   s" <a>&#x110000;</a>" E-ENTITY BAD
   s" <a>&#99999999999999999999;</a>" E-ENTITY BAD
   s" <a>&#xD800;</a>" E-SCALAR BAD
   s" <a>&#0;</a>" E-SCALAR BAD
   s" <a>&#12;</a>" E-SCALAR BAD
   s" <a>&#X20;</a>" E-ENTITY BAD ;

: BAD-NAMESPACES ( -- )
   s" <p:a/>" E-NAMESPACE BAD
   s" <a p:q='x'/>" E-NAMESPACE BAD
   s" <p:/>" E-NAMESPACE BAD
   s" <p:1/>" E-NAMESPACE BAD
   s" <a xmlns:p='u' xmlns:p='v'/>" E-NAMESPACE BAD
   s" <a xmlns:p='u0' xmlns:q='u&#48;' p:x='1' q:x='2'/>" E-NAMESPACE BAD
   s" <a xmlns:p=''/>" E-NAMESPACE BAD ;

\ Each start tag reuses the attribute table: a sibling with fewer or more
\ attributes than the one before still finds its own duplicates, and only them.
: SIBLING-ATTRIBUTES ( -- )
   s" <r><a x='1' y='2' z='3'/><b z='1' w='2'/></r>" OPEN DRAIN XML:CLOSE
   s" <r><a x='1' y='2' z='3'/><b y='1' y='2'/></r>" E-NAMESPACE BAD
   s" <r><a x='1'/><b y='1' z='2' y='3'/></r>" E-NAMESPACE BAD
   s" <r xmlns:p='u' xmlns:q='u'><a p:x='1' q:y='2' z='3'/><b z='1' p:x='2' q:x='3'/></r>"
      E-NAMESPACE BAD ;

\ A child's rebinding is seen by its descendants and ends with it, whether it
\ closes with an end tag or self-closes.
: NAMESPACE-SHADOWING ( -- )
   s" <a xmlns:p='urn:outer'><b xmlns:p='urn:inner'><p:c p:x='1'/></b><p:m/><d xmlns:p='urn:self' p:x='2'/><p:e p:x='3'/></a>" OPEN
   XML-KIND:START NEXT= s" p" s" urn:outer" PREFIX=
   XML-KIND:START NEXT= s" p" s" urn:inner" PREFIX=
   XML-KIND:START NEXT= s" urn:inner" URI= ATTR-NEXT TTRUE s" urn:inner" ATTR-URI=
   XML-KIND:END NEXT=
   XML-KIND:END NEXT= s" b" NAME= s" p" s" urn:inner" PREFIX=
   XML-KIND:START NEXT= s" urn:outer" URI= s" p" s" urn:outer" PREFIX=
   XML-KIND:END NEXT=
   XML-KIND:START NEXT= s" p" s" urn:self" PREFIX=
   ATTR-NEXT TTRUE ATTR-NEXT TTRUE s" urn:self" ATTR-URI=
   XML-KIND:END NEXT= s" d" NAME=
   XML-KIND:START NEXT= s" urn:outer" URI= s" p" s" urn:outer" PREFIX=
   ATTR-NEXT TTRUE s" urn:outer" ATTR-URI=
   XML-KIND:END NEXT=
   XML-KIND:END NEXT= s" a" NAME= s" p" s" urn:outer" PREFIX=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: BAD-ENCODINGS ( -- )
   s\" \xFF\xFE<\z" E-ENCODING BAD-INIT
   s\" \xFE\xFF\z<" E-ENCODING BAD-INIT
   s\" <\za\z/\z>\z" E-ENCODING BAD-INIT
   s\" \z<\za\z/\z>" E-ENCODING BAD-INIT
   s" <?xml version='1.0' encoding='UTF-16'?><a/>" E-ENCODING BAD
   s" <?xml version='1.0' standalone='maybe'?><a/>" E-MALFORMED BAD
   s\" <a>\xC0\x80</a>" E-UTF8 BAD
   s\" <a>\xED\xA0\x80</a>" E-UTF8 BAD
   s\" <a>\xF4\x90\x80\x80</a>" E-UTF8 BAD
   s\" <a>\z</a>" E-SCALAR BAD ;

: ASCII-WIRE ( -- )
   s\" <?xml version=\q1.0\q encoding='Us-AsCiI'?><a q='&#x4E2D;'>&#x4E2D;</a>"
   OPEN XML-KIND:PI NEXT= XML-KIND:START NEXT=
   ATTR-NEXT TTRUE s" 中" ATTR-TEXT=
   XML-KIND:TEXT NEXT= s" 中" TEXT=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><!--é--></a>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><![CDATA[é]]></a>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/><?p é?>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a>é</a>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/>é"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a x='é'/>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><é/>"
      E-ENCODING BAD
   s\" \xEF\xBB\xBF<?xml version='1.0' encoding='US-ASCII'?><a/>"
      E-ENCODING BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a>é</a>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><!--é--></a>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a><![CDATA[é]]></a>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/><?p é?>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><é/>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a q='é'/>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a/>é"
      E-ENCODING INPUT-BAD
   s\" \xEF\xBB\xBF<?xml version='1.0' encoding='US-ASCII'?><a/>"
      E-ENCODING INPUT-BAD
   s\" <?xml version='1.0' encoding='US-ASCII'?><a>&#x4E2D;</a>"
      1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-OPEN
   XML-KIND:PI NEXT= XML-KIND:START NEXT=
   XML-KIND:TEXT NEXT= s" 中" TEXT=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE ;

\ Every case below reads the reader after the catch, so the handle must SURVIVE
\ the caught failure. A quotation literal leaves it `stale<XML:reader>` - `catch`
\ restores the DEPTH of both stacks and never their contents - and a linear cell
\ can be neither read nor dropped, so each body is a name reached by `[']`: an
\ exceptional edge is not part of a quotation's TYPE, so that route keeps the
\ window typed until callee evidence lets the checker prove the handle intact.
\ ATTR-RESET already has that shape and is ticked by its bare name, the one a
\ `using` import resolves.
: NEXT-ONE ( XML:reader -- XML:reader ) NEXT drop ;
: ATTR-NEXT-ONE ( XML:reader -- XML:reader ) ATTR-NEXT drop ;
: NAME-READ ( XML:reader -- XML:reader ) NAME$ drop ;
: ATTR-NAME-READ ( XML:reader -- XML:reader ) ATTR-NAME$ drop ;
: ATTR-RAW-READ ( XML:reader -- XML:reader ) ATTR-RAW 2drop ;
: ATTR-VALUE-READ ( XML:reader -- XML:reader ) ATTR-VALUE 2drop ;
: ATTR-VALUE$-READ ( XML:reader -- XML:reader ) ATTR-VALUE$ drop ;
: CONTENT-READ ( XML:reader -- XML:reader ) CONTENT 2drop ;
: TEXT-FULL ( XML:reader -- XML:reader ) CLEARED TEXT ;

: FAILURE-AND-STATE ( -- )
   s" <a><b></a>" OPEN
   ['] DRAIN catch E-MALFORMED T=
   ['] NEXT-ONE catch E-STATE T=
   XML:CLOSE
   s" <a q='x'/>" OPEN
   ['] ATTR-NEXT-ONE catch E-STATE T=
   ['] ATTR-RESET catch E-STATE T=
   ['] NAME-READ catch E-STATE T=
   ['] ATTR-RAW-READ catch E-STATE T=
   ['] ATTR-VALUE-READ catch E-STATE T=
   ['] ATTR-VALUE$-READ catch E-STATE T=
   XML-KIND:START NEXT=
   ['] CONTENT-READ catch E-STATE T=
   ['] TEXT-FULL catch E-STATE T=
   s" a" NAME=
   ['] ATTR-NAME-READ catch E-STATE T=
   ATTR-NEXT TTRUE s" q" ATTR-NAME=
   ATTR-NEXT TFALSE
   ['] ATTR-NAME-READ catch E-STATE T=
   XML:CLOSE ;

\ A namespace error once bindings exist fails the reader. A new reader starts
\ with none of them.
: NAMESPACE-FAILURE ( -- )
   s" <a xmlns:p='urn:stale'><b xmlns:q='urn:q' q:x='1' x='2' x='3'/></a>" OPEN
   XML-KIND:START NEXT=
   ['] NEXT-ONE catch E-NAMESPACE T=
   ['] PREFIX-READ catch E-STATE T=
   ['] NAME-READ catch E-STATE T=
   ['] NEXT-ONE catch E-STATE T=
   XML:CLOSE
   s" <c xmlns:r='urn:r'><d/></c>" OPEN
   XML-KIND:START NEXT=
   s" p" PREFIX-MISSING s" q" PREFIX-MISSING s" r" s" urn:r" PREFIX=
   XML-KIND:START NEXT= s" p" PREFIX-MISSING s" r" s" urn:r" PREFIX=
   XML-KIND:END NEXT= XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE ;

\ A second TEXT appends after the first's bytes.
: TEXT-APPENDS ( -- )
   s" <a>long&amp;text</a>" OPEN
   NEXT drop NEXT drop
   CLEARED TEXT DECODED @ TEXT
   DECODED$ s" long&textlong&text" T$=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE ;

: PREFIX-RECOVERY ( -- )
   s" <a xmlns:p='urn:&#97;'/>" OPEN
   ['] PREFIX-READ catch E-STATE T=
   XML-KIND:START NEXT=
   s" " s" " PREFIX=
   s" p" s" urn:a" PREFIX=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   ['] PREFIX-READ catch E-STATE T=
   XML:CLOSE
   s" <a><b></a>" OPEN
   ['] DRAIN catch E-MALFORMED T=
   ['] PREFIX-READ catch E-STATE T=
   XML:CLOSE ;

: PREFIX-READERS ( -- )
   RD HEAP:ALLOCATOR s" <a xmlns:p='urn:first'/>" INIT
   RD2 HEAP:ALLOCATOR s" <b xmlns:p='urn:second'/>" INIT
   XML-KIND:START NEXT= s" p" s" urn:second" PREFIX=
   swap XML-KIND:START NEXT= s" p" s" urn:first" PREFIX=
   swap s" p" s" urn:second" PREFIX=
   XML:CLOSE XML:CLOSE ;

77 constant CALLER-CODE

: ALWAYS ( -- bool ) 0 0= ;

: CALLER-FAIL ( XML:reader -- XML:reader )
   ALWAYS if CALLER-CODE throw then ;

\ The caller's own throw abandons a live reader, so record RD keeps its tables
\ and, for an input reader, its stream.
: ABANDON ( -- )
   RD ALLOC-TEST:COUNTING s" <a><b/></a>" INIT
   XML-KIND:START NEXT= XML-KIND:START NEXT=
   CALLER-FAIL
   XML:CLOSE ;

: ABANDON-INPUT ( -- )
   s" <a><b/></a>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
   RD ALLOC-TEST:COUNTING INPUT-POS ['] INPUT-FILL INIT-INPUT
   XML-KIND:START NEXT=
   CALLER-FAIL
   XML:CLOSE ;

\ DISPOSE releases what each abandoned reader left; a second does nothing.
: ABANDON-DISPOSE ( -- )
   [: ABANDON ;] CALLER-CODE TTHROWSQ
   RD XML:DISPOSE RD XML:DISPOSE
   [: ABANDON-INPUT ;] CALLER-CODE TTHROWSQ
   RD XML:DISPOSE RD XML:DISPOSE ;

\ INIT on a record that still holds tables releases them before it reads.
: ABANDON-REINIT ( -- )
   [: ABANDON-INPUT ;] CALLER-CODE TTHROWSQ
   RD ALLOC-TEST:COUNTING s" <c/>" INIT
   XML-KIND:START NEXT= XML-KIND:END NEXT= XML-KIND:EOF NEXT=
   XML:CLOSE ;

\ The body opens its readers on the counting allocator.
: RELEASES ( [ -- ] -- )
   0 ALLOC-TEST:TAKEN !  0 ALLOC-TEST:FREED !
   execute
   ALLOC-TEST:TAKEN @ 0 > TTRUE
   ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T= ;

: ABANDONED-RECORD ( -- )
   s" DISPOSE releases what a caller's throw abandoned" T-LABEL
   [: ABANDON-DISPOSE ;] RELEASES
   s" a record holding a leftover reads again and gives back every block" T-LABEL
   [: ABANDON-REINIT ;] RELEASES ;

\ A failed build gives back what it took: a rejected INIT, and an INIT-INPUT
\ rejected at each of its requests in turn until one build succeeds.
: FAILED-BUILDS ( -- )
   s" a rejected INIT keeps nothing" T-LABEL
   [: [: RD ALLOC-TEST:COUNTING s\" \xFF\xFE<\z" INIT XML:CLOSE ;] catch
      E-ENCODING T= ;] RELEASES
   s" a rejected INIT-INPUT request keeps nothing" T-LABEL
   1 begin
      {: k:n :}
      0 ALLOC-TEST:TAKEN !  0 ALLOC-TEST:FREED !  k ALLOC-TEST:REJECTED !
      s" <a/>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
      [: RD ALLOC-TEST:COUNTING INPUT-POS ['] INPUT-FILL INIT-INPUT XML:CLOSE ;]
      catch {: code:n :}
      ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T=
      code 0<>
   while
      code E-MEM-SIZE T=  k 1+
   repeat
   0 ALLOC-TEST:REJECTED ! ;

\ One tag of WIDE-PREFIXES declarations and as many attributes p0:a, p1:a, ...
\ URI i has URI-SCALARS scalars, U+0061 or U+20061 by the bits of i. The two
\ differ only in bit 17, so under an unkeyed multiplicative hash such as FNV
\ every such URI, and every expanded name over it, shares the low 17 bits and
\ all the attributes fall in one bucket. The duplicate checks and prefix
\ lookups must stay linear in the tag, or this test runs out of its CPU budget.
\ A duplicate raw name, or an expanded name whose URI is spelled with character
\ references, placed last must still be found among them.
15 constant URI-SCALARS
1 URI-SCALARS lshift constant WIDE-PREFIXES
WIDE-PREFIXES 1- constant WIDE-LAST
$300000 constant WIDE-DOC-CAP
PTR-VARIABLE WIDE-DOC
variable WIDE-LEN
variable URI-LEN

: WIDE+ ( str -- )
   {: source:str :}
   source STR:DATA WIDE-DOC @ WIDE-LEN @ + source STR:LEN >LEN BYTE-COPY-LEN
   source STR:LEN WIDE-LEN +! ;

: WIDE-N+ ( n -- )
   {: value:n :}
   value 10 >= if value 10 / recurse then
   value 10 mod $30 + >U8 WIDE-DOC @ WIDE-LEN @ + c!
   1 WIDE-LEN +! ;

: URI+ ( str -- )
   {: source:str :}
   source STR:DATA OTHER-BUF URI-LEN @ + source STR:LEN >LEN BYTE-COPY-LEN
   source STR:LEN URI-LEN +! ;

\ Emit URI index, its U+20061 scalars as UTF-8 or as character references.
: WIDE-URI ( n bool [ str -- ] -- )
   {: index:n refs:bool emit :}
   URI-SCALARS 0 ?do
      index i rshift 1 and 0= if
         s" a" emit execute
      else
         refs if s" &#x20061;" else s\" \xF0\xA0\x81\xA1" then emit execute
      then
   loop ;

: EXPECTED-URI$ ( n -- str )
   0 URI-LEN !
   false [: URI+ ;] WIDE-URI
   OTHER-BUF URI-LEN @ >str ;

: WIDE-BUILD ( str -- )
   {: tail:str :}
   0 WIDE-LEN !
   s" <r" WIDE+
   WIDE-PREFIXES 0 ?do
      s"  xmlns:p" WIDE+ i WIDE-N+ s" ='" WIDE+
      i false [: WIDE+ ;] WIDE-URI s" '" WIDE+
   loop
   WIDE-PREFIXES 0 ?do s"  p" WIDE+ i WIDE-N+ s" :a='1'" WIDE+ loop
   tail WIDE+
   s" />" WIDE+ ;

: WIDE-OPEN ( -- XML:reader ) RD HEAP:ALLOCATOR WIDE-DOC @ WIDE-LEN @ >str INIT ;

: WIDE-BAD ( str -- )
   WIDE-BUILD
   [: WIDE-OPEN ['] DRAIN catch swap XML:CLOSE throw ;] catch E-NAMESPACE T= ;

: WIDE-ELEMENT ( -- )
   WIDE-DOC-CAP MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop WIDE-DOC !
   s" " WIDE-BUILD
   WIDE-OPEN XML-KIND:START NEXT=
   s" p0" s" aaaaaaaaaaaaaaa" PREFIX=
   s" p32767" WIDE-LAST EXPECTED-URI$ PREFIX=
   WIDE-PREFIXES 2 * 0 ?do ATTR-NEXT drop loop
   s" p32767:a" ATTR-NAME= WIDE-LAST EXPECTED-URI$ ATTR-URI=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   s"  p0:a='2'" WIDE-BAD
   0 URI-LEN !
   s"  xmlns:q='" URI+ WIDE-LAST true [: URI+ ;] WIDE-URI s" ' q:a='2'" URI+
   OTHER-BUF URI-LEN @ >str WIDE-BAD
   WIDE-DOC @ WIDE-DOC-CAP MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

: ESCAPING ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v ESCAPED-OUT !
   s\" A<&>\r\n\q'😀" v ESCAPE-TEXT
   v VEC:BYTES s\" A&lt;&amp;&gt;&#13;\n\q'😀" T$=
   v 0 VEC:RESIZE
   s\" A<&>\r\n\t\q'😀" v ESCAPE-ATTR
   v VEC:BYTES s" A&lt;&amp;&gt;&#13;&#10;&#9;&quot;&apos;😀" T$=
   v 0 VEC:RESIZE
   s" " v ESCAPE-TEXT  v VEC:COUNT 0 T=
   [: s\" \z" ESCAPED-OUT @ ESCAPE-TEXT ;] E-SCALAR TTHROWSQ
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

: CHECKED-OWNERSHIP ( -- )
   s" XML-TEST-DUP ( XML:reader -- XML:reader XML:reader ) dup" CHECK! 0 T=
   s" XML-TEST-DROP ( XML:reader -- ) drop" CHECK! 0 T=
   s" XML-TEST-OFFSET ( XML:reader -- XML:reader len off ) XML:RAW" CHECK! 0 T= ;

: INPUT-LARGE-SCOPE ( -- )
   s" <a><b xmlns:p='" {: prefix:str :}
   prefix STR:DATA INPUT-BIG prefix STR:LEN BYTE-COPY
   1000 0 ?do [char] x INPUT-BIG prefix STR:LEN i + + c! loop
   s" '><p:c/></b><d/></a>" {: suffix:str :}
   suffix STR:DATA INPUT-BIG prefix STR:LEN 1000 + + suffix STR:LEN BYTE-COPY
   INPUT-BIG prefix STR:LEN 1000 + suffix STR:LEN + >str
      1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-OPEN
   XML-KIND:START NEXT=
   XML-KIND:START NEXT=
   XML-KIND:START NEXT= s" p:c" NAME=
   CLEARED URI DECODED @ VEC:COUNT 1000 T=
   DECODED$ STR:DATA {: uri:^ :}
   uri c@ [char] x T=
   uri 999 + c@ [char] x T=
   XML-KIND:END NEXT= XML-KIND:END NEXT=
   XML-KIND:START NEXT= s" d" NAME=
   XML-KIND:END NEXT= XML-KIND:END NEXT=
   XML-KIND:EOF NEXT= XML:CLOSE ;

\ An input reader keeps the live frames' and bindings' strings in its scope
\ buffer while it drops consumed bytes, and one-byte fills grow the lexical
\ buffer within a tag. Shadowed prefixes must resolve and restore across
\ both, after ordinary and self-closing children, and the duplicate checks must
\ find a moved binding's URI equal to a fresh one spelled another way.
: INPUT-NAMESPACE-SCOPES ( -- )
   s" <a xmlns:p='urn:outer' xmlns='urn:d'><b xmlns:p='urn:inner'><p:c p:x='1'/><e xmlns:p='urn:self' p:y='2'/><p:f/></b><p:g p:z='3'/><h a0='0' a1='1' a2='2' a3='3' a4='4' a5='5' a6='6' a7='7' a8='8' a9='9' p:a0='x' xmlns:q='urn:outer' q:a1='y'/><i p:a0='1' a0='2'/></a>"
   1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-OPEN
   XML-KIND:START NEXT= s" urn:d" URI= s" p" s" urn:outer" PREFIX=
   XML-KIND:START NEXT= s" b" NAME= s" p" s" urn:inner" PREFIX=
   XML-KIND:START NEXT= s" urn:inner" URI=
   ATTR-NEXT TTRUE s" urn:inner" ATTR-URI=
   XML-KIND:END NEXT= s" p:c" NAME= s" urn:inner" URI=
   XML-KIND:START NEXT= s" e" NAME= s" urn:d" URI= s" p" s" urn:self" PREFIX=
   ATTR-NEXT TTRUE ATTR-NEXT TTRUE s" urn:self" ATTR-URI=
   XML-KIND:END NEXT= s" e" NAME= s" p" s" urn:self" PREFIX=
   XML-KIND:START NEXT= s" p:f" NAME= s" urn:inner" URI=
   s" p" s" urn:inner" PREFIX=
   XML-KIND:END NEXT=
   XML-KIND:END NEXT= s" b" NAME= s" p" s" urn:inner" PREFIX=
   XML-KIND:START NEXT= s" p:g" NAME= s" urn:outer" URI=
   s" p" s" urn:outer" PREFIX=
   ATTR-NEXT TTRUE s" urn:outer" ATTR-URI=
   XML-KIND:END NEXT=
   XML-KIND:START NEXT= s" h" NAME= s" q" s" urn:outer" PREFIX=
   s" " s" urn:d" PREFIX=
   12 0 ?do ATTR-NEXT drop loop
   ATTR-NEXT TTRUE s" q:a1" ATTR-NAME= s" urn:outer" ATTR-URI=
   ATTR-NEXT TFALSE
   XML-KIND:END NEXT=
   XML-KIND:START NEXT= s" i" NAME= s" q" PREFIX-MISSING
   ATTR-NEXT TTRUE s" urn:outer" ATTR-URI=
   ATTR-NEXT TTRUE s" a0" ATTR-NAME= s" " ATTR-URI=
   XML-KIND:END NEXT=
   XML-KIND:END NEXT= s" a" NAME= s" urn:d" URI= s" p" s" urn:outer" PREFIX=
   XML-KIND:EOF NEXT= XML:CLOSE
   s" <a xmlns:p='urn:u'><b xmlns:r='urn:v'><c xmlns:q='urn:&#117;' r:x='0' p:x='1' q:x='2'/></b></a>"
      E-NAMESPACE INPUT-BAD
   s" <a xmlns:p='urn:u' xmlns:q='urn:u'><b><c p:x='1' q:x='2'/></b></a>"
      E-NAMESPACE INPUT-BAD ;

: DOC-START ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DEEP-DOC ! ;
: DOC$ ( -- str ) DEEP-DOC @ VEC:BYTES ;
: DEEP+ ( str -- ) DEEP-DOC @ VEC:APPEND ;

\ Level i of the chain is p:aD, D the digit i mod 10.
: LEVEL-NAME ( n -- str )
   10 mod [char] 0 + >U8 {: digit:u8 :}
   s" p:a" STR:DATA DEEP-NAME 3 BYTE-COPY
   digit DEEP-NAME 3 + c!
   DEEP-NAME 4 >str ;

: DEEP-BUILD ( -- str )
   DOC-START
   s" <r xmlns:p='urn:p'>" DEEP+
   DEEP-LEVELS 0 ?do s" <" DEEP+ i LEVEL-NAME DEEP+ s" >" DEEP+ loop
   s" <p:z/>" DEEP+
   0 DEEP-LEVELS 1- ?do s" </" DEEP+ i LEVEL-NAME DEEP+ s" >" DEEP+ -1 +loop
   s" </r>" DEEP+
   DOC$ ;

: DEEP-EVENT ( XML:reader XML:kind n -- XML:reader )
   {: expected:XML:kind level:n :}
   NEXT TOKEN>N expected TOKEN>N = 0= if 1 DEEP-BAD +! exit then
   NAME$ level LEVEL-NAME STR:= 0= if 1 DEEP-BAD +! then ;

\ A chain 100000 elements deep streams through one-byte fills. Each level's name,
\ which its end tag must match, and the root's binding live in scope storage
\ while consumed bytes are dropped; reading costs time linear in the bytes,
\ whatever the depth, or the test overruns its CPU budget.
: INPUT-DEEP-CHAIN ( -- )
   DEEP-BUILD 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-OPEN
   0 DEEP-BAD !
   XML-KIND:START NEXT= s" r" NAME=
   DEEP-LEVELS 0 ?do XML-KIND:START i DEEP-EVENT loop
   DEEP-BAD @ 0 T=
   XML-KIND:START NEXT= s" p:z" NAME= s" urn:p" URI=
   XML:DEPTH DEEP-LEVELS 2 + T= s" p" s" urn:p" PREFIX=
   XML-KIND:END NEXT= s" p:z" NAME=
   0 DEEP-LEVELS 1- ?do XML-KIND:END i DEEP-EVENT -1 +loop
   DEEP-BAD @ 0 T=
   XML-KIND:END NEXT= s" r" NAME= s" p" s" urn:p" PREFIX=
   XML-KIND:EOF NEXT= XML:CLOSE
   DEEP-DOC @ VEC:DELETE ;

\ The reader's element, attribute and binding tables start small and grow: a
\ 5000-deep tree, a tag of 2000 attributes and 2000 live bindings read whole.
5000 constant TALL-LEVELS
2000 constant WIDE-ATTRS
1000 constant NS-LEVELS
variable SEEN


: DEEP-N+ ( n -- )
   {: value:n :}
   value 10 >= if value 10 / recurse then
   value 10 mod $30 + >U8 DEEP-NAME c!
   DEEP-NAME 1 >str DEEP+ ;

\ Read count events, counting each that is not expected in DEEP-BAD.
: EVENTS ( XML:reader XML:kind n -- XML:reader )
   {: expected:XML:kind count:n :}
   count 0 ?do
      NEXT TOKEN>N expected TOKEN>N <> if 1 DEEP-BAD +! then
   loop ;

: TALL-TREE ( -- )
   DOC-START
   TALL-LEVELS 0 ?do s" <a>" DEEP+ loop
   TALL-LEVELS 0 ?do s" </a>" DEEP+ loop
   0 DEEP-BAD !
   DOC$ OPEN
   XML-KIND:START TALL-LEVELS EVENTS
   XML:DEPTH TALL-LEVELS T=
   XML-KIND:END TALL-LEVELS EVENTS
   DEEP-BAD @ 0 T=
   XML-KIND:EOF NEXT= XML:CLOSE
   DEEP-DOC @ VEC:DELETE ;

: MANY-ATTRIBUTES ( -- )
   DOC-START s" <a" DEEP+
   WIDE-ATTRS 0 ?do
      s"  a" DEEP+ i DEEP-N+ s" ='" DEEP+ i DEEP-N+ s" '" DEEP+
   loop
   s" />" DEEP+
   DOC$ OPEN XML-KIND:START NEXT=
   0 SEEN !
   begin ATTR-NEXT while 1 SEEN +! repeat
   SEEN @ WIDE-ATTRS T=
   ATTR-RESET WIDE-ATTRS 0 ?do ATTR-NEXT drop loop
   s" a1999" ATTR-NAME= s" 1999" ATTR-TEXT=
   XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   DEEP-DOC @ VEC:DELETE ;

\ Level i rebinds p to urn:i and binds its own qi to urn:qi. Rebuilding the
\ prefix buckets as the binding table grows keeps every binding reachable, and
\ each pop restores the binding it shadowed.
: MANY-BINDINGS ( -- )
   DOC-START
   NS-LEVELS 0 ?do
      s" <p:e xmlns:p='urn:" DEEP+ i DEEP-N+
      s" ' xmlns:q" DEEP+ i DEEP-N+ s" ='urn:q" DEEP+ i DEEP-N+ s" '>" DEEP+
   loop
   NS-LEVELS 0 ?do s" </p:e>" DEEP+ loop
   0 DEEP-BAD !
   DOC$ OPEN
   XML-KIND:START NS-LEVELS EVENTS
   s" urn:999" URI= s" p" s" urn:999" PREFIX=
   s" q0" s" urn:q0" PREFIX= s" q999" s" urn:q999" PREFIX=
   XML-KIND:END NS-LEVELS 1- EVENTS
   XML-KIND:END NEXT= s" urn:0" URI= s" p" s" urn:0" PREFIX=
   s" q0" s" urn:q0" PREFIX= s" q1" PREFIX-MISSING
   DEEP-BAD @ 0 T=
   XML-KIND:EOF NEXT= XML:CLOSE
   DEEP-DOC @ VEC:DELETE ;

: INPUT-FAILURES ( -- )
   s" <a><b></a>" E-MALFORMED INPUT-BAD
   s" <a/>x" E-MALFORMED INPUT-BAD
   s" <a/><b/>" E-MALFORMED INPUT-BAD
   s" " E-MALFORMED INPUT-BAD
   s" <a>&amp" E-TRUNCATED INPUT-BAD
   s" <!DOCTYPE a [<!ELEMENT a ANY>]><a/>" E-DTD INPUT-BAD
   s\" \xFF\xFE\z\z" E-ENCODING INPUT-BAD
   s" <?xml version='1.0' encoding='UTF-16'?><a/>" E-ENCODING INPUT-BAD
   s" <a>&#12<later" 1 8 INPUT-SET
   INPUT-FAILURE E-ENTITY T=
   s" <a>&#1114112;tail" 1 12 INPUT-SET
   INPUT-FAILURE E-ENTITY T=
   s" <a>&#x110000;tail" 1 12 INPUT-SET
   INPUT-FAILURE E-ENTITY T=
   s" <1x/>" 1 2 INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   s\" <\xFFx/>" 1 2 INPUT-SET
   INPUT-FAILURE E-UTF8 T=
   s\" <\xE0\x80x/>" 1 3 INPUT-SET
   INPUT-FAILURE E-UTF8 T=
   s\" <a\xFFx/>" 1 3 INPUT-SET
   INPUT-FAILURE E-UTF8 T=
   s\" <a>\zx</a>" 1 4 INPUT-SET
   INPUT-FAILURE E-SCALAR T=
   s\" <a>\r\n</a>" 1 4 INPUT-SET
   INPUT-FAILURE -9299 T=
   s" <a>&#00000000000065;</a>" 1 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-OPEN XML-KIND:START NEXT= XML-KIND:TEXT NEXT=
   s" A" TEXT= XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   INPUT-OVER-COUNT-RC E-RANGE T=
   s" <a/>" 1 2 INPUT-SET
   INPUT-FAILURE -9299 T= ;

: UTF16-DOC ( str bool bool -- ^VEC:vector<u8> )
   {: doc:str be:bool bom:bool :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   bom if s\" \xFF\xFE" v VEC:APPEND then
   doc v UTF16:APPEND-UTF8>LE
   be if
      v VEC:BYTES STR:DATA {: p:^ :}
      v VEC:COUNT 0 ?do
         p i + c@ p i + 1+ c@ p i + c! p i + 1+ c!
      2 +loop
   then
   v ;

: UTF16-EVENTS ( bool bool -- )
   {: be:bool bom:bool :}
   bom if s" <?xml version='1.0' encoding='UTF-16'?>" else
      be if s" <?xml version='1.0' encoding='UTF-16BE'?>"
      else s" <?xml version='1.0' encoding='UTF-16LE'?>" then
   then {: decl:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   decl v VEC:APPEND s" <a>é😀中</a>" v VEC:APPEND
   v VEC:BYTES be bom UTF16-DOC {: bytes:^ :}
   12 1 do
      bytes VEC:BYTES i $7FFFFFFFFFFFFFFF INPUT-SET
      INPUT-OPEN XML-KIND:PI NEXT= 0 decl STR:LEN RAW=
      XML-KIND:START NEXT= decl STR:LEN 3 RAW= s" a" NAME=
      XML-KIND:TEXT NEXT= decl STR:LEN 3 + 9 RAW= s" é😀中" TEXT=
      XML-KIND:END NEXT= XML-KIND:EOF NEXT= XML:CLOSE
   loop
   bytes VEC:DELETE v VEC:DELETE ;

: UTF16-REBASE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" <?xml version='1.0' encoding='UTF-16LE'?>" v VEC:APPEND
   s" <r>" v VEC:APPEND 2000 0 ?do s" <a/>" v VEC:APPEND loop
   s" </r>" v VEC:APPEND
   v VEC:BYTES false false UTF16-DOC {: bytes:^ :}
   bytes VEC:BYTES 17 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-OPEN XML-KIND:PI NEXT= XML-KIND:START NEXT=
   0 DEEP-BAD !
   2000 0 ?do XML-KIND:START 1 EVENTS XML-KIND:END 1 EVENTS loop
   DEEP-BAD @ 0 T=
   XML-KIND:END NEXT= v VEC:COUNT 4 - 4 RAW=
   XML-KIND:EOF NEXT= XML:CLOSE
   bytes VEC:DELETE v VEC:DELETE ;
: INPUT-UTF16 ( -- )
   false false UTF16-EVENTS false true UTF16-EVENTS
   true false UTF16-EVENTS true true UTF16-EVENTS
   s\" \xFF\xFE<\z" E-TRUNCATED INPUT-BAD
   s\" \xFF\xFE<" E-UTF16 INPUT-BAD
   s\" \xFF\xFE\z\xD8" E-UTF16 INPUT-BAD
   s\" \xFE\xFF\xDC\z" E-UTF16 INPUT-BAD
   s" <?xml version='1.0' encoding='UTF-8'?><a/>" false true UTF16-DOC {: wrong:^ :}
   wrong VEC:BYTES E-ENCODING INPUT-BAD wrong VEC:DELETE ;
\ A rejection's text: the place, what was expected, the token found and the fix.
: SAID ( n str -- ) {: code:n ws:str :}
   code REASON:TEXT$ ws T$=
   REASON:RELEASE ;

: REJECTION-TEXTS ( -- )
   s" an end tag that closes another element names the open one" T-LABEL
   s" <a></b>" E-MALFORMED BAD
   E-MALFORMED s" 1:6: expected `</a>`, found `b`; close elements in the reverse of the order they were opened" SAID
   s" a found run takes a UTF-8 character above ASCII whole" T-LABEL
   s\" <a></caf\xC3\xA9>" E-MALFORMED BAD
   E-MALFORMED s\" 1:6: expected `</a>`, found `caf\xC3\xA9`; close elements in the reverse of the order they were opened" SAID
   s" a found run may start with a UTF-8 character above ASCII" T-LABEL
   s\" <a></\xC3\xA9crit>" E-MALFORMED BAD
   E-MALFORMED s\" 1:6: expected `</a>`, found `\xC3\xA9crit`; close elements in the reverse of the order they were opened" SAID
   s" a found run cut inside a character ends before it" T-LABEL
   s\" <a></xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\xC3\xA9z>" E-MALFORMED BAD
   E-MALFORMED s" 1:6: expected `</a>`, found `xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx...`; close elements in the reverse of the order they were opened" SAID
   s" a found run writes a control or format character as U+XXXX" T-LABEL
   s\" <a></c\xE2\x80\xAEd\xC2\x85e>" E-MALFORMED BAD
   E-MALFORMED s" 1:6: expected `</a>`, found `cU+202EdU+0085e`; close elements in the reverse of the order they were opened" SAID
   s" an expected end tag writes a format character in the open name as U+XXXX" T-LABEL
   s\" <a\xD8\x9C></b>" E-MALFORMED BAD
   E-MALFORMED s" 1:8: expected `</aU+061C>`, found `b`; close elements in the reverse of the order they were opened" SAID
   s" the end tag a truncated document expects writes a tag character as U+XXXX" T-LABEL
   s\" <a\xF3\xA0\x81\x81>" E-TRUNCATED BAD
   E-TRUNCATED s" 1:8: expected `</aU+E0041>`, found the end of the input; write the rest of the document, closing each open element" SAID
   s" a document that ends inside an element names its end tag" T-LABEL
   s\" <a>\n<b>" E-TRUNCATED BAD
   E-TRUNCATED s" 2:4: expected `</b>`, found the end of the input; write the rest of the document, closing each open element" SAID
   s" an input reader places a rejection in the whole input after it drops consumed bytes" T-LABEL
   s\" <a>\n<b>xxxxxxxx</b>\n<c>yyyyyyyy</c>\n<d></e>\n</a>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 4:6: expected `</d>`, found `e`; close elements in the reverse of the order they were opened" SAID
   s" a found run that reaches the end of an input reader's window ends in ..." T-LABEL
   s" <a></a bbbbbbbbbbbb>" 3 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 1:8: expected `>`, found `bb...`; write that byte here, or correct the markup before it" SAID
   s" a found run that stops at a character the end of an input reader's window cuts ends in ..." T-LABEL
   s\" <a></a b\xC3\xA9bbbbbbb>" 3 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 1:8: expected `>`, found `b...`; write that byte here, or correct the markup before it" SAID
   s" a character the end of an input reader's window cuts is found as ..." T-LABEL
   s\" <a></a \xC3\xA9>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 1:8: expected `>`, found `...`; write that byte here, or correct the markup before it" SAID
   s" an input reader rejects a character XML 1.0 does not allow as a plain reader does" T-LABEL
   s\" <a>\n<b>xxxxxxxx</b>\n<c>yyyyyyyy</c>\n<d>\x01</d>\n</a>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-SCALAR T=
   E-SCALAR s" 4:4: expected a character XML 1.0 allows, found byte $01; remove the character, or write one XML 1.0 allows" SAID
   s" an input reader rejects a bad character reference as a plain reader does" T-LABEL
   s\" <a>\n&#xZZ;</a>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-ENTITY T=
   E-ENTITY s" 2:1: expected a character reference such as `&#65;` or `&#x41;`, found `&#xZ...`; write the character's number in decimal after `&#`, or in hex after `&#x`, and end the reference with `;`" SAID
   s" an input reader rejects a document cut inside a reference as a plain reader does" T-LABEL
   s\" <a>\n&am" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-TRUNCATED T=
   E-TRUNCATED s" 2:4: expected the rest of the document, found the end of the input; write the rest of the document" SAID
   s" a found run that stops at bytes no character begins at the end of an input reader's window ends before them" T-LABEL
   s\" <a></a b\xC0\x80bbbbbbb>" 3 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 1:8: expected `>`, found `b`; write that byte here, or correct the markup before it" SAID
   s" a byte no character begins at the end of an input reader's window is found as that byte" T-LABEL
   s\" <a></a \xC0\x80>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-MALFORMED T=
   E-MALFORMED s" 1:8: expected `>`, found byte $C0; write that byte here, or correct the markup before it" SAID
   s" a rejected reader rejects a further NEXT" T-LABEL
   s\" <a>\n&bogus;</a>" 2 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-OPEN
   ['] DRAIN catch E-ENTITY T=
   E-ENTITY s" 2:1: expected `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`, found `&bogus;`; write `&amp;` for a literal `&`, and end each reference with `;`" SAID
   ['] NEXT-ONE catch E-STATE T=
   XML:CLOSE ;

\ HTML inside XML, as an Office VML text box holds it: `<br>` has no end tag.
: VOID-DOC ( -- str )
   s\" <r><div><font>a<br>\n</font><font>b</font></div></r>" ;

: VOID-BAD ( str n -- )
   {: expected:n :}
   [: dup OPEN HTML-VOIDS ['] DRAIN catch swap XML:CLOSE throw ;]
   catch expected T=
   drop ;

: VOID-OPENS ( XML:reader -- XML:reader )
   XML-KIND:START NEXT= s" r" NAME=
   XML-KIND:START NEXT= s" div" NAME=
   XML-KIND:START NEXT= s" font" NAME=
   XML-KIND:TEXT NEXT= s" a" TEXT= ;

: VOID-CLOSES ( XML:reader -- XML:reader )
   XML-KIND:TEXT NEXT= s\" \n" TEXT=
   XML-KIND:END NEXT= 20 7 RAW= s" font" NAME=
   XML-KIND:START NEXT= s" font" NAME=
   XML-KIND:TEXT NEXT= s" b" TEXT=
   XML-KIND:END NEXT= s" font" NAME=
   XML-KIND:END NEXT= s" div" NAME=
   XML-KIND:END NEXT= s" r" NAME=
   XML-KIND:EOF NEXT= ;

: VOID-OWN-END ( -- )
   s" <r><br></br><br>x</r>" OPEN HTML-VOIDS
   XML-KIND:START NEXT= s" r" NAME=
   XML-KIND:START NEXT= 3 4 RAW= s" br" NAME=
   XML-KIND:END NEXT= 7 5 RAW= s" br" NAME=
   XML-KIND:START NEXT= 12 4 RAW= s" br" NAME=
   XML-KIND:END NEXT= 16 0 RAW= s" br" NAME=
   XML-KIND:TEXT NEXT= s" x" TEXT=
   XML-KIND:END NEXT= s" r" NAME=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: VOID-STRAY ( -- )
   s" <r><br> </br><br><!-- --></br><br>x</br></r>" OPEN HTML-VOIDS
   XML-KIND:START NEXT= s" r" NAME=
   XML-KIND:START NEXT= s" br" NAME= XML-KIND:END NEXT= s" br" NAME=
   XML-KIND:TEXT NEXT= s"  " TEXT=
   XML-KIND:START NEXT= s" br" NAME= XML-KIND:END NEXT= s" br" NAME=
   XML-KIND:COMMENT NEXT=
   XML-KIND:START NEXT= s" br" NAME= XML-KIND:END NEXT= s" br" NAME=
   XML-KIND:TEXT NEXT= s" x" TEXT=
   XML-KIND:END NEXT= 40 4 RAW= s" r" NAME=
   XML-KIND:EOF NEXT= XML:CLOSE
   s" <r></br></r>" OPEN HTML-VOIDS
   XML-KIND:START NEXT= s" r" NAME=
   XML-KIND:END NEXT= 8 4 RAW= s" r" NAME=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: VOID-AHEAD-DOC ( -- str ) s" <r><br></br ><BR>x<b>y</b></r>" ;

: VOID-AHEAD ( XML:reader -- )
   XML-KIND:START NEXT= s" r" NAME=
   XML-KIND:START NEXT= 3 4 RAW= s" br" NAME=
   XML-KIND:END NEXT= 7 6 RAW= s" br" NAME=
   XML-KIND:START NEXT= 13 4 RAW= s" BR" NAME=
   XML-KIND:END NEXT= 17 0 RAW= s" BR" NAME=
   XML-KIND:TEXT NEXT= s" x" TEXT=
   XML-KIND:START NEXT= s" b" NAME=
   XML-KIND:TEXT NEXT= s" y" TEXT=
   XML-KIND:END NEXT= s" b" NAME=
   XML-KIND:END NEXT= s" r" NAME=
   XML-KIND:EOF NEXT= XML:CLOSE ;

: HTML-VOID-ELEMENTS ( -- )
   s" a reader set to read HTML's void elements reads `<br>` as empty" T-LABEL
   VOID-DOC OPEN HTML-VOIDS VOID-OPENS
   XML-KIND:START NEXT= 15 4 RAW= s" br" NAME= XML:DEPTH 4 T=
   XML-KIND:END NEXT= 19 0 RAW= s" br" NAME= XML:DEPTH 4 T=
   VOID-CLOSES XML:CLOSE
   s" a `<br>` followed at once by `</br>` ends there" T-LABEL
   VOID-OWN-END
   s" a `</br>` that closes no open element is skipped" T-LABEL
   VOID-STRAY
   s" `</br >` ends `<br>`, `<BR>` is void, `<b>` is not, at every refill" T-LABEL
   VOID-AHEAD-DOC OPEN HTML-VOIDS VOID-AHEAD
   VOID-AHEAD-DOC 1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-OPEN HTML-VOIDS VOID-AHEAD
   s" a `<br>` in a namespace still needs its end tag" T-LABEL
   s\" <r xmlns='urn:x'><f><br>\n</f></r>" E-MALFORMED VOID-BAD
   E-MALFORMED s" 2:3: expected `</br>`, found `f`; close elements in the reverse of the order they were opened" SAID
   s\" <r xmlns:x='urn:x'><f><x:br>\n</f></r>" E-MALFORMED VOID-BAD
   E-MALFORMED s" 2:3: expected `</x:br>`, found `f`; close elements in the reverse of the order they were opened" SAID
   s" <r xmlns='urn:x'></br></r>" E-MALFORMED VOID-BAD
   E-MALFORMED s" 1:20: expected `</r>`, found `br`; close elements in the reverse of the order they were opened" SAID
   s" <r/></br>" E-MALFORMED VOID-BAD
   E-MALFORMED s" 1:5: expected an end tag only after its start tag, found `<`; remove the end tag, or write its start tag before it" SAID
   s" a reader not set so reads `<br>` as XML" T-LABEL
   VOID-DOC E-MALFORMED BAD
   E-MALFORMED s" 2:3: expected `</br>`, found `font`; close elements in the reverse of the order they were opened" SAID
   s" <r></br></r>" E-MALFORMED BAD
   E-MALFORMED s" 1:6: expected `</r>`, found `br`; close elements in the reverse of the order they were opened" SAID
   T-LABEL-CLEAR ;

: MARKUP-TEXTS ( -- )
   s" a start tag with no space between attributes" T-LABEL
   s" <a q='x'v='y'/>" E-MALFORMED BAD
   E-MALFORMED s" 1:9: expected white space, `>` or `/>` after the element name or an attribute, found `v`; separate attributes with white space, and end the start tag with `>` or `/>`" SAID
   s" a second root element" T-LABEL
   s" <a/><b/>" E-MALFORMED BAD
   E-MALFORMED s" 1:5: expected white space, a comment or a processing instruction after the root element, found `<`; wrap the elements in one root element" SAID
   s" an end tag with no open element" T-LABEL
   s" <a/></a>" E-MALFORMED BAD
   E-MALFORMED s" 1:5: expected an end tag only after its start tag, found `<`; remove the end tag, or write its start tag before it" SAID
   s" `]]>` in text, after a newline and a two-byte character" T-LABEL
   s\" <a>\né]]></a>" E-MALFORMED BAD
   E-MALFORMED s" 2:3: expected text without `]]>`, found `]]`; write `]]&gt;` for a literal `]]>` in text" SAID
   s" text after the root element" T-LABEL
   s" <a/>x" E-MALFORMED BAD
   E-MALFORMED s" 1:5: expected only white space outside the root element, found `x`; move the text inside the root element, or remove it" SAID
   s" `--` inside a comment" T-LABEL
   s" <!--a--b--><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:6: expected `-->` or comment text without `--`, found `--b--`; remove `--` from the comment, or end the comment with `-->`" SAID
   s" a CDATA section outside the root element" T-LABEL
   s" <![CDATA[x]]><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:1: expected a CDATA section only inside the root element, found `<`; move the CDATA section inside the root element, or remove it" SAID
   s" an XML declaration after the document's start" T-LABEL
   s"  <?xml version='1.0'?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:2: expected `<?xml` only at the start of the document, found `<`; move the XML declaration to the start of the document, or remove it" SAID ;

\ The XML declaration's, a processing instruction's and `<!` markup's texts.
: PROLOG-TEXTS ( -- )
   s" an attribute after the declaration's last names the extra one" T-LABEL
   s" <?xml version='1.0' standalone='yes' foo='x'?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:38: expected `?>` to end the XML declaration, found `foo`; write only `version`, `encoding` and `standalone`, in that order" SAID
   s" a misnamed last declaration attribute names it" T-LABEL
   s" <?xml version='1.0' foo='x'?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:21: expected `standalone` as the declaration's last attribute, found `foo`; correct the attribute's name, or remove the attribute" SAID
   s" a standalone value other than yes or no names the value" T-LABEL
   s\" <?xml version='1.0'\nstandalone='maybe'?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 2:13: expected `yes` or `no`, found `maybe`; write `yes` or `no` as `standalone`'s value" SAID
   s" a declaration not in lower case names its target" T-LABEL
   s" <?XML version='1.0'?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:3: expected `xml` in lower case, found `XML`; begin the XML declaration with `<?xml`" SAID
   s" a document that ends inside the declaration asks for its end" T-LABEL
   s" <?xml version='1.0'" E-TRUNCATED BAD
   E-TRUNCATED s" 1:20: expected `?>` to end the XML declaration, found the end of the input; end the declaration with `?>`" SAID
   s" declaration attributes with no space between them" T-LABEL
   s" <?xml version='1.0'?x?><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:20: expected white space or `?>`, found `?`; separate the declaration's attributes with a space" SAID
   s" a document that ends after a processing instruction's target" T-LABEL
   s" <?p" E-TRUNCATED BAD
   E-TRUNCATED s" 1:4: expected `?>` to end the processing instruction, found the end of the input; end the processing instruction with `?>`" SAID
   s" a target joined to its content counts columns in bytes" T-LABEL
   s\" <a>\n\xC3\xA9<?p/?></a>" E-MALFORMED BAD
   E-MALFORMED s" 2:6: expected white space or `?>` after the target, found `/`; put a space between the target and the instruction's content" SAID
   s" a DOCTYPE that holds declarations is rejected at them" T-LABEL
   s" <!DOCTYPE a [<!ENTITY b 'c'>]><a/>" E-DTD BAD
   E-DTD s" 1:13: expected `>` to end the `<!DOCTYPE`, found `[`; remove the declarations between `[` and `]`: the reader reads no DTD" SAID
   s" a second DOCTYPE, and one inside or after the root" T-LABEL
   s" <!DOCTYPE a><!DOCTYPE a><a/>" E-MALFORMED BAD
   E-MALFORMED s" 1:13: expected one `<!DOCTYPE`, before the root element, found `<`; remove this `<!DOCTYPE`" SAID
   s" <a><!DOCTYPE a></a>" E-MALFORMED BAD
   s" <a/><!DOCTYPE a>" E-MALFORMED BAD
   s" a DOCTYPE's DTD named without quotes, by half or not at all" T-LABEL
   s" <!DOCTYPE a SYSTEM a.dtd><a/>" E-MALFORMED BAD
   E-MALFORMED s\" 1:20: expected the DTD's name in quotes, found `a.dtd`; write the name between `\"` or `'` quotes" SAID
   s" <!DOCTYPE a PUBLIC 'x'><a/>" E-MALFORMED BAD
   s" <!DOCTYPE a SYSTEM><a/>" E-MALFORMED BAD
   s" <!DOCTYPE a 'a.dtd'><a/>" E-MALFORMED BAD
   s" <!DOCTYPEa><a/>" E-MALFORMED BAD
   s" <!DOCTYPE a" E-TRUNCATED BAD
   s" `<!` that opens neither a comment nor CDATA" T-LABEL
   s" <a><!x></a>" E-MALFORMED BAD
   E-MALFORMED s" 1:4: expected `<!--` or `<![CDATA[`, found `<`; write `<!--` for a comment or `<![CDATA[` for character data" SAID ;

: NAME-TEXTS ( -- )
   s" a name that starts with neither a letter, `_` nor `:` is rejected at it" T-LABEL
   s\" <a>\n<\xC3\xA9 1='x'/></a>" E-MALFORMED BAD
   E-MALFORMED s" 2:5: expected a name, found `1`; start the name with a letter, `_` or `:`" SAID
   s" a name that starts with `:` is rejected at the name" T-LABEL
   s" <:a/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:2: expected a name that starts with a letter or `_`, found `:a`; write a prefix before the leading `:`, or remove it" SAID
   s" a name with a second `:` is rejected at the name" T-LABEL
   s" <p:a:b/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:2: expected a name with at most one `:`, between a prefix and a local name, found `p:a:b`; write the name as `prefix:local` or `local`" SAID
   s" an attribute whose local name starts with a digit is rejected at the attribute's name" T-LABEL
   s" <a p:1='x'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:4: expected a local name after `:` that starts with a letter or `_`, found `p:1`; start the part after `:` with a letter or `_`" SAID
   s" an unquoted attribute value is rejected at it" T-LABEL
   s" <a b=c/>" E-MALFORMED BAD
   E-MALFORMED s\" 1:6: expected a value in `\"` or `'` quotes, found `c`; write the value between `\"` or `'` quotes" SAID
   s" a `<` in an attribute value is rejected at it" T-LABEL
   s" <a q='<x'/>" E-MALFORMED BAD
   E-MALFORMED s" 1:7: expected the attribute value's closing quote, found `<`; close the value with its quote, or write `&lt;` for a literal `<`" SAID ;

: NAMESPACE-TEXTS ( -- )
   s" a declaration of the xmlns prefix is rejected at its name" T-LABEL
   s" <a xmlns:xmlns='u'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:4: expected a prefix other than `xmlns`, found `xmlns:xmlns`; remove the declaration: XML binds `xmlns` itself" SAID
   s" a binding of the xmlns namespace is rejected at its name" T-LABEL
   s" <a xmlns:p='http://www.w3.org/2000/xmlns/'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:4: expected a namespace other than `http://www.w3.org/2000/xmlns/`, found `xmlns:p`; declare another namespace URI, or remove the declaration" SAID
   s" the xml prefix bound to another namespace is rejected at its name" T-LABEL
   s" <a xmlns:xml='other'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:4: expected `xml` bound to `http://www.w3.org/XML/1998/namespace`, found `xmlns:xml`; remove the declaration: XML binds `xml` itself" SAID
   s" the XML namespace bound to another prefix is rejected at its name" T-LABEL
   s" <a xmlns='http://www.w3.org/XML/1998/namespace'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:4: expected a namespace other than `http://www.w3.org/XML/1998/namespace`, found `xmlns`; write the `xml` prefix for that namespace, and remove this declaration" SAID
   s" an empty prefix declaration counts the line and the bytes of the column" T-LABEL
   s\" <r>\n\xC3\xA9<a xmlns:p=''/></r>" E-NAMESPACE BAD
   E-NAMESPACE s" 2:6: expected a prefix declaration with a URI, found `xmlns:p`; write the prefix's URI: XML 1.0 cannot undeclare a prefix" SAID
   s" a repeated attribute is rejected at the second one" T-LABEL
   s" <a q='1' q='2'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:10: expected an attribute the element does not already have, found `q`; remove the repeated attribute, or give it another name or namespace" SAID
   s" a repeated expanded attribute name is rejected at the second one" T-LABEL
   s" <a xmlns:p='u' xmlns:q='u' p:x='1' q:x='2'/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:36: expected an attribute the element does not already have, found `q:x`; remove the repeated attribute, or give it another name or namespace" SAID
   s" an input reader rejects an unbound prefix at the name in the whole input" T-LABEL
   s\" <r>\n<a>\n<p:b/></a></r>" 2 $7FFFFFFFFFFFFFFF INPUT-SET
   INPUT-FAILURE E-NAMESPACE T=
   E-NAMESPACE s" 3:2: expected a prefix an `xmlns:` declaration binds in scope, found `p:b`; declare it with `xmlns:` on this element or an enclosing one" SAID
   s" an element name with the xmlns prefix is rejected at the name" T-LABEL
   s" <xmlns:a/>" E-NAMESPACE BAD
   E-NAMESPACE s" 1:2: expected an element name without the `xmlns` prefix, found `xmlns:a`; rename the element: `xmlns` marks only namespace declarations" SAID ;


: DECLARATION-TEXTS ( -- )
   s" a declaration without attributes names `version` where it is missing" T-LABEL
   s" <?xml?><a/>" E-MALFORMED BAD
   E-MALFORMED s\" 1:6: expected `version=\q1.0\q`, found `?`; write `version=\q1.0\q` after `<?xml`" SAID
   s" a declaration whose first attribute is not `version` names that attribute" T-LABEL
   s" <?xml encoding='UTF-8' version='1.0'?><a/>" E-MALFORMED BAD
   E-MALFORMED s\" 1:7: expected `version` as the first attribute, found `encoding`; write `version=\q1.0\q` before the declaration's other attributes" SAID
   s" a version other than 1.0 is rejected at its value" T-LABEL
   s" <?xml version='1.1'?><a/>" E-ENCODING BAD
   E-ENCODING s\" 1:16: expected `1.0`, found `1.1`; declare `version=\q1.0\q`: the reader reads XML 1.0" SAID
   s" an input reader counts a byte order mark's three bytes in the column" T-LABEL
   s\" \xEF\xBB\xBF<?xml version='1.0' encoding='US-ASCII'?><a/>"
   1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-FAILURE E-ENCODING T=
   E-ENCODING s\" 1:34: expected `UTF-8` after a UTF-8 byte order mark, found `US-ASCII`; declare `encoding=\qUTF-8\q`, or remove the byte order mark" SAID
   s" US-ASCII after a byte order mark is rejected at the value on its line" T-LABEL
   s\" \xEF\xBB\xBF<?xml\nversion='1.0' encoding='US-ASCII'?><a/>" E-ENCODING BAD
   E-ENCODING s\" 2:25: expected `UTF-8` after a UTF-8 byte order mark, found `US-ASCII`; declare `encoding=\qUTF-8\q`, or remove the byte order mark" SAID
   s" a plain reader takes UTF-8 or US-ASCII only" T-LABEL
   s" <?xml version='1.0' encoding='ISO-8859-1'?><a/>" E-ENCODING BAD
   E-ENCODING s\" 1:31: expected `UTF-8` or `US-ASCII`, found `ISO-8859-1`; save the document as UTF-8 and declare `encoding=\qUTF-8\q`" SAID ;

: SCALAR-TEXTS ( -- )
   s" a character XML 1.0 does not allow is rejected where it stands" T-LABEL
   s\" <a>\n\x01</a>" E-SCALAR BAD
   E-SCALAR s" 2:1: expected a character XML 1.0 allows, found byte $01; remove the character, or write one XML 1.0 allows" SAID
   s" a reference to a character XML 1.0 does not allow is rejected at its `&`" T-LABEL
   s" <a>&#1;</a>" E-SCALAR BAD
   E-SCALAR s" 1:4: expected a character XML 1.0 allows, found `&#1;`; remove the character, or write one XML 1.0 allows" SAID
   s" a reference to no predefined entity is rejected at its `&`" T-LABEL
   s" <a>&foo;</a>" E-ENTITY BAD
   E-ENTITY s" 1:4: expected `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;` or a character reference such as `&#65;`, found `&foo;`; write `&amp;` for a literal `&`, and end each reference with `;`" SAID
   s" a character reference with a digit outside its radix is rejected at its `&`" T-LABEL
   s" <a>&#xZZ;</a>" E-ENTITY BAD
   E-ENTITY s" 1:4: expected a character reference such as `&#65;` or `&#x41;`, found `&#xZZ;`; write the character's number in decimal after `&#`, or in hex after `&#x`, and end the reference with `;`" SAID
   s" a byte no UTF-8 character starts counts a two-byte character's bytes in the column" T-LABEL
   s\" <a>\n\xC3\xA9\xFF</a>" E-UTF8 BAD
   E-UTF8 s" 2:3: expected a UTF-8 character, found byte $FF; write the text in UTF-8" SAID
   s" ESCAPE-TEXT places bad UTF-8 in the text it is given" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ESCAPED-OUT !
   [: s\" ab\xFF" ESCAPED-OUT @ ESCAPE-TEXT ;] E-UTF8 TTHROWSQ
   ESCAPED-OUT @ VEC:DELETE
   E-UTF8 s" 1:3: expected a UTF-8 character, found byte $FF; write the text in UTF-8" SAID
   s" a US-ASCII input stream places a high byte of a later chunk in the whole input" T-LABEL
   s\" <?xml version='1.0' encoding='US-ASCII'?>\n<a>\xC3\xA9</a>"
   1 $7FFFFFFFFFFFFFFF INPUT-SET INPUT-FAILURE E-ENCODING T=
   E-ENCODING s\" 2:4: expected a US-ASCII character, found `...`; write it as a character reference such as `&#233;`, or save the document as UTF-8 and declare `encoding=\qUTF-8\q`" SAID
   s" a US-ASCII input stream places a high byte its first chunk holds" T-LABEL
   s\" <?xml version='1.0' encoding='US-ASCII'?>\n<a>\xC3\xA9</a>"
   $7FFFFFFFFFFFFFFF $7FFFFFFFFFFFFFFF INPUT-SET INPUT-FAILURE E-ENCODING T=
   E-ENCODING s\" 2:4: expected a US-ASCII character, found `\xC3\xA9`; write it as a character reference such as `&#233;`, or save the document as UTF-8 and declare `encoding=\qUTF-8\q`" SAID ;

\ The refill property: the events a drawn document gives through fills of a
\ drawn size equal those its generator wrote down, TEXT runs joined.
3 constant FILL-DEPTH
4 constant FILL-CHILDREN
6 constant FILL-PIECES
3 constant FILL-ATTRS
6000 constant FILL-LONG
300 constant FILL-CASES
TYPED-VARIABLE FILL-DOC ^VEC:vector<u8>
TYPED-VARIABLE FILL-WANT ^VEC:vector<u8>
TYPED-VARIABLE FILL-GOT ^VEC:vector<u8>
\ A start tag's attributes, expected.
TYPED-VARIABLE FILL-TAIL ^VEC:vector<u8>
\ The open text run's decoded bytes.
TYPED-VARIABLE FILL-RUN ^VEC:vector<u8>
\ Markup content or an attribute value.
TYPED-VARIABLE FILL-BODY ^VEC:vector<u8>
variable RUN-START                         \ -1 with no run open
variable RUN-END
create XS FILL-LONG allot
TYPED-VARIABLE FILL-CONFIG PROP:config

: FILL-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: B+ ( n ^VEC:vector<u8> -- )
   {: b:n v:^ :}
   b >U8 v VEC:PUSH c! ;
: LINE+ ( ^VEC:vector<u8> -- ) 10 swap B+ ;

: NUM+ ( n ^VEC:vector<u8> -- )
   {: n:n v:^ :}
   n 9 > if n 10 / v RECURSE then
   n 10 mod [char] 0 + v B+ ;

\ An event's kind letter, offset and length.
: HEAD+ ( n n n ^VEC:vector<u8> -- )
   {: c:n off:n len:n v:^ :}
   c v B+  off v NUM+  [char] , v B+  len v NUM+  [char] : v B+ ;

\ A content span: offset and length.
: SPAN+ ( n n ^VEC:vector<u8> -- )
   {: off:n len:n v:^ :}
   off v NUM+  [char] , v B+  len v NUM+  [char] ; v B+ ;

: RUN-FLUSH ( ^VEC:vector<u8> -- )
   {: v:^ :}
   RUN-START @ 0 < if exit then
   [char] T RUN-START @ RUN-END @ RUN-START @ - v HEAD+
   FILL-RUN @ VEC:BYTES v VEC:APPEND  v LINE+
   -1 RUN-START !  FILL-RUN @ 0 VEC:RESIZE ;

: DOC-AT ( -- n ) FILL-DOC @ VEC:COUNT ;
: DOC+ ( str -- ) FILL-DOC @ VEC:APPEND ;
: WANT+ ( str -- ) FILL-WANT @ VEC:APPEND ;
: WANT-FLUSH ( -- ) DOC-AT RUN-END !  FILL-WANT @ RUN-FLUSH ;

: TEXT+ ( str str -- )
   {: raw:str dec:str :}
   RUN-START @ 0 < if DOC-AT RUN-START ! then
   raw DOC+  dec FILL-RUN @ VEC:APPEND ;

: LETTER ( -- str str )
   3 PROP:RND% {: k:n :}
   k 0= if s" a" s" a" exit then
   k 1 = if s" b" s" b" exit then
   s" c" s" c" ;

: ENTITY ( -- str str )
   5 PROP:RND% {: k:n :}
   k 0= if s" &amp;" s" &" exit then
   k 1 = if s" &lt;" s" <" exit then
   k 2 = if s" &gt;" s" >" exit then
   k 3 = if s" &quot;" s\" \q" exit then
   s" &apos;" s" '" ;

\ A run of `x`, now and then longer than one fill.
: XS-RUN ( -- str str )
   8 PROP:RND% 0= if 3000 3000 PROP:RND% + else 64 PROP:RND% 1+ then
   {: n:n :}
   XS n >str XS n >str ;

: PIECE ( -- str str )
   10 PROP:RND% {: k:n :}
   k 0= if LETTER exit then
   k 1 = if s"  " s"  " exit then
   k 2 = if ENTITY exit then
   k 3 = if s" &#65;" s" A" exit then
   k 4 = if s" &#x3B1;" s" α" exit then
   k 5 = if s" é" s" é" exit then
   k 6 = if s" 😀" s" 😀" exit then
   k 7 = if s\" \r\n" s\" \n" exit then
   k 8 = if s\" \n" s\" \n" exit then
   XS-RUN ;

: VALUE-PIECE ( -- str str )
   5 PROP:RND% {: k:n :}
   k 0= if LETTER exit then
   k 1 = if s"  " s"  " exit then
   k 2 = if ENTITY exit then
   k 3 = if s" &#x3B1;" s" α" exit then
   s" é" s" é" ;

: COMMENT-PIECE ( -- str )
   4 PROP:RND% {: k:n :}
   k 0= if LETTER drop exit then
   k 1 = if s"  " exit then
   k 2 = if s" é" exit then
   s" -a" ;

: CDATA-PIECE ( -- str )
   5 PROP:RND% {: k:n :}
   k 0= if LETTER drop exit then
   k 1 = if s" <" exit then
   k 2 = if s" &" exit then
   k 3 = if s" ]a" exit then
   s" é" ;

: PI-PIECE ( -- str )
   2 PROP:RND% 0= if LETTER drop exit then
   s"  " ;

: MORE? ( n n -- bool ) < 24 PROP:MORE? and ;

: BODY ( [ -- str ] -- str )
   {: piece :}
   FILL-BODY @ 0 VEC:RESIZE
   0 begin dup FILL-PIECES MORE? while
      piece execute FILL-BODY @ VEC:APPEND 1+
   repeat drop
   FILL-BODY @ VEC:BYTES ;

\ Markup whose content TEXT answers as it is written, after the prefix.
: MARKUP ( n str str str str -- )
   {: c:n prefix:str open:str body:str close:str :}
   WANT-FLUSH DOC-AT {: start:n :}
   open DOC+ body DOC+ close DOC+
   c start DOC-AT start - FILL-WANT @ HEAD+
   start open STR:LEN + body STR:LEN FILL-WANT @ SPAN+
   prefix WANT+  body WANT+  FILL-WANT @ LINE+ ;

: TEXT-CHILD ( -- )
   0 begin dup FILL-PIECES MORE? while PIECE TEXT+ 1+ repeat drop ;

: CHILD ( n -- )
   {: k:n :}
   k 0= if TEXT-CHILD exit then
   k 1 = if
      [char] C s" " s" <!--"
      [: COMMENT-PIECE ;] BODY s" -->" MARKUP exit
   then
   k 2 = if
      [char] D s" " s" <![CDATA["
      [: CDATA-PIECE ;] BODY s" ]]>" MARKUP exit
   then
   FILL-BODY @ 0 VEC:RESIZE  s" q" FILL-BODY @ VEC:APPEND
   0 begin dup FILL-PIECES MORE? while
      PI-PIECE FILL-BODY @ VEC:APPEND 1+
   repeat drop
   [char] P s" go|" s" <?go " FILL-BODY @ VEC:BYTES s" ?>" MARKUP ;

: CHILD-KIND ( n -- n )
   0 > if 5 else 4 then PROP:RND% ;

: NAME-DRAW ( -- str )
   6 PROP:RND% {: k:n :}
   k 0= if s" a" exit then
   k 1 = if s" b" exit then
   k 2 = if s" cd" exit then
   k 3 = if s" é" exit then
   k 4 = if s" x-y" exit then
   s" _z" ;

: TAIL-NUM+ ( n -- ) FILL-TAIL @ NUM+ ;
: TAIL-B+ ( n -- ) FILL-TAIL @ B+ ;

: VALUE+ ( str str -- )
   {: raw:str dec:str :}
   raw DOC+  dec FILL-BODY @ VEC:APPEND ;

\ ` xI='value'`, its expectation added to the tag's.
: ATTR ( n -- )
   {: i:n :}
   s"  " DOC+ DOC-AT {: raw:n :}
   s" x" DOC+  [char] 0 i + FILL-DOC @ B+  s" =" DOC+
   2 PROP:RND% 0<> if [char] " else [char] ' then {: q:n :}
   q FILL-DOC @ B+  DOC-AT {: val:n :}
   FILL-BODY @ 0 VEC:RESIZE
   0 begin dup 4 MORE? while VALUE-PIECE VALUE+ 1+ repeat drop
   DOC-AT {: vend:n :}
   q FILL-DOC @ B+
   [char] | TAIL-B+  [char] x TAIL-B+  [char] 0 i + TAIL-B+
   [char] @ TAIL-B+  raw TAIL-NUM+  [char] , TAIL-B+
   DOC-AT raw - TAIL-NUM+  [char] , TAIL-B+
   val TAIL-NUM+  [char] , TAIL-B+  vend val - TAIL-NUM+
   [char] = TAIL-B+
   FILL-BODY @ VEC:BYTES FILL-TAIL @ VEC:APPEND ;

: END+ ( n str -- )
   {: start:n name:str :}
   [char] E start DOC-AT start - FILL-WANT @ HEAD+
   name WANT+  FILL-WANT @ LINE+ ;

: ELEMENT ( n -- )
   {: depth:n :}
   WANT-FLUSH DOC-AT {: start:n :}
   NAME-DRAW {: name:str :}
   s" <" DOC+ name DOC+
   FILL-TAIL @ 0 VEC:RESIZE
   0 begin dup FILL-ATTRS MORE? while dup ATTR 1+ repeat drop
   2 PROP:RND% 0<> if s"  " DOC+ then
   2 PROP:RND% 0= {: empty:bool :}
   empty if s" />" else s" >" then DOC+
   [char] S start DOC-AT start - FILL-WANT @ HEAD+
   name WANT+  FILL-TAIL @ VEC:BYTES WANT+  FILL-WANT @ LINE+
   empty if DOC-AT name END+ exit then
   0 begin dup FILL-CHILDREN MORE? while
      depth CHILD-KIND
      dup 4 = if drop depth 1- RECURSE else CHILD then 1+
   repeat drop
   WANT-FLUSH DOC-AT {: end:n :}
   s" </" DOC+ name DOC+ s" >" DOC+
   end name END+ ;

: DOCUMENT ( -- )
   FILL-DOC @ 0 VEC:RESIZE  FILL-WANT @ 0 VEC:RESIZE
   FILL-RUN @ 0 VEC:RESIZE  -1 RUN-START !
   2 PROP:RND% 0<> if s\" \xEF\xBB\xBF" DOC+ then
   2 PROP:RND% 0<> if
      [char] P s" xml|" s" <?xml " s" version='1.0'" s" ?>" MARKUP
   then
   FILL-DEPTH ELEMENT
   2 PROP:RND% 0<> if s"  " s"  " TEXT+ then
   WANT-FLUSH
   [char] Z DOC-AT 0 FILL-WANT @ HEAD+  FILL-WANT @ LINE+ ;

: GOT+ ( str -- ) FILL-GOT @ VEC:APPEND ;
: GOT-NUM+ ( n -- ) FILL-GOT @ NUM+ ;
: GOT-B+ ( n -- ) FILL-GOT @ B+ ;

: GOT-HEAD ( XML:reader n -- XML:reader )
   {: c:n :}
   RAW {: off:off len:len :}
   c off OFF>N len LEN>N FILL-GOT @ HEAD+ ;

: GOT-FLUSH ( -- ) FILL-GOT @ RUN-FLUSH ;

: GOT-CONTENT ( XML:reader -- XML:reader )
   CONTENT {: off:off len:len :}
   off OFF>N len LEN>N FILL-GOT @ SPAN+ ;

\ A TEXT event joins the open run when it starts where the run ends.
: GOT-TEXT ( XML:reader -- XML:reader )
   RAW {: off:off len:len :}
   off OFF>N {: at:n :}
   RUN-START @ 0 >=  RUN-END @ at <>  and if GOT-FLUSH then
   RUN-START @ 0 < if at RUN-START ! then
   at len LEN>N + RUN-END !
   FILL-RUN @ TEXT ;

: GOT-ATTR ( XML:reader -- XML:reader )
   [char] | GOT-B+  ATTR-NAME$ GOT+  [char] @ GOT-B+
   ATTR-RAW {: ro:off rl:len :}
   ro OFF>N GOT-NUM+  [char] , GOT-B+
   rl LEN>N GOT-NUM+  [char] , GOT-B+
   ATTR-VALUE {: vo:off vl:len :}
   vo OFF>N GOT-NUM+  [char] , GOT-B+
   vl LEN>N GOT-NUM+  [char] = GOT-B+
   FILL-BODY @ 0 VEC:RESIZE  FILL-BODY @ ATTR-TEXT
   FILL-BODY @ VEC:BYTES GOT+ ;

: GOT-BODY ( XML:reader n -- XML:reader )
   GOT-HEAD GOT-CONTENT
   FILL-BODY @ 0 VEC:RESIZE  FILL-BODY @ TEXT
   FILL-BODY @ VEC:BYTES GOT+  FILL-GOT @ LINE+ ;

: GOT-PI ( XML:reader -- XML:reader )
   [char] P GOT-HEAD GOT-CONTENT NAME$ GOT+  [char] | GOT-B+
   FILL-BODY @ 0 VEC:RESIZE  FILL-BODY @ TEXT
   FILL-BODY @ VEC:BYTES GOT+  FILL-GOT @ LINE+ ;

: GOT-EVENT ( XML:reader n -- XML:reader )
   {: kind:n :}
   kind XML-KIND:TEXT TOKEN>N = if GOT-TEXT exit then
   GOT-FLUSH
   kind XML-KIND:START TOKEN>N = if
      [char] S GOT-HEAD NAME$ GOT+
      begin ATTR-NEXT while GOT-ATTR repeat
      FILL-GOT @ LINE+ exit
   then
   kind XML-KIND:END TOKEN>N = if
      [char] E GOT-HEAD NAME$ GOT+ FILL-GOT @ LINE+ exit
   then
   kind XML-KIND:COMMENT TOKEN>N = if [char] C GOT-BODY exit then
   kind XML-KIND:CDATA TOKEN>N = if [char] D GOT-BODY exit then
   GOT-PI ;

: GOT-READ ( -- )
   FILL-GOT @ 0 VEC:RESIZE  FILL-RUN @ 0 VEC:RESIZE  -1 RUN-START !
   INPUT-OPEN
   begin NEXT TOKEN>N dup XML-KIND:EOF TOKEN>N <> while
      GOT-EVENT
   repeat
   drop GOT-FLUSH
   [char] Z GOT-HEAD FILL-GOT @ LINE+
   NEXT TOKEN>N XML-KIND:EOF TOKEN>N <> if [char] ! GOT-B+ then
   XML:CLOSE ;

\ One byte at a time, up to a few, up to the document, or a whole chunk.
: FILL-LIMIT ( n -- n )
   {: len:n :}
   3 PROP:RND% {: how:n :}
   how 0= if 8 PROP:RND% 1+ exit then
   how 1 = if len PROP:RND% 1+ exit then
   $7FFFFFFFFFFFFFFF ;

: REFILLS? ( -- bool )
   DOCUMENT
   FILL-DOC @ VEC:BYTES {: doc:str :}
   doc doc STR:LEN FILL-LIMIT $7FFFFFFFFFFFFFFF INPUT-SET
   s" document " PROP:NOTE  doc PROP:NOTE
   GOT-READ
   FILL-GOT @ VEC:BYTES  FILL-WANT @ VEC:BYTES  s" read" PROP:AGREE$ true ;

: REFILLS ( -- )
   s" an input reader at every refill size" T-LABEL
   FILL-LONG 0 do [char] x XS i + c! loop
   FILL-NEW FILL-DOC !  FILL-NEW FILL-WANT !  FILL-NEW FILL-GOT !
   FILL-NEW FILL-TAIL !  FILL-NEW FILL-RUN !  FILL-NEW FILL-BODY !
   FILL-CASES FILL-CONFIG PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED FILL-CONFIG PROP-CONFIG:SEED !
   FILL-CONFIG [: REFILLS? ;] PROP:CHECK TTRUE
   FILL-DOC @ VEC:DELETE  FILL-WANT @ VEC:DELETE  FILL-GOT @ VEC:DELETE
   FILL-TAIL @ VEC:DELETE  FILL-RUN @ VEC:DELETE  FILL-BODY @ VEC:DELETE
   T-LABEL-CLEAR ;

DECODED-NEW
T-RESET
EMPTY-ELEMENT
DOCTYPES
DTD-ENTITIES
NAMESPACE-SCOPES
NAMESPACE-ENTITIES
PREFIX-VALUES
PREFIX-ENTITY-AND-SCOPE
SCALARS-AND-OFFSETS
ATTRIBUTES-AND-SPANS
MARKUP-TEXT
UNICODE-NAMES
MALFORMED-INPUT
BAD-ENTITIES
BAD-NAMESPACES
SIBLING-ATTRIBUTES
NAMESPACE-SHADOWING
BAD-ENCODINGS
ASCII-WIRE
FAILURE-AND-STATE
NAMESPACE-FAILURE
TEXT-APPENDS
PREFIX-RECOVERY
PREFIX-READERS
ABANDONED-RECORD
FAILED-BUILDS
WIDE-ELEMENT
ESCAPING
CHECKED-OWNERSHIP
REFILLS
INPUT-LARGE-SCOPE
INPUT-NAMESPACE-SCOPES
INPUT-DEEP-CHAIN
INPUT-FAILURES
INPUT-UTF16
UTF16-REBASE
REJECTION-TEXTS
HTML-VOID-ELEMENTS
MARKUP-TEXTS
PROLOG-TEXTS
NAME-TEXTS
NAMESPACE-TEXTS
DECLARATION-TEXTS
SCALAR-TEXTS
TALL-TREE
MANY-ATTRIBUTES
MANY-BINDINGS
DECODED @ VEC:DELETE
T-REPORT
;using
;package
