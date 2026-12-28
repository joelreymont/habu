\ html.f - an HTML page read by structure, package HTML: libxml2's HTML parser
\ makes its tree, XPath 1.0 selects the tree's nodes, and a node answers its
\ name, text, attributes, markup and next sibling. FOLD folds a text's white
\ space as a page shows it.
\
\ ENCODING. OPEN decodes the page to UTF-8 in the encoding the HTML standard
\ settles on, named by the WHATWG Encoding Standard's labels, before libxml2
\ parses it: a byte-order mark's, else the served label's, else a tentative one:
\ the one PRESCAN finds in the first 1024 bytes (src/lib/html/encoding.f), else
\ UTF-8 for valid UTF-8 and windows-1252 for anything else. A tentative encoding
\ that is not UTF-16 gives way to the one the first meta element of its tree
\ declares, and the page is parsed again when that differs. An encoding no page
\ is read in (the Standard's replacement encoding; x-user-defined unless a meta
\ element declares it, which reads as windows-1252) is E-LABEL. A wrong label or
\ declaration, or a wrong guess of windows-1252, gives wrong text and no error
\ where the bytes decode in it, as every byte does in windows-1252. DECODE
\ decodes text as OPEN decodes a page, but reads no declaration in it and keeps
\ every scalar OPEN throws E-BYTES on.
\
\ STRICT OR LOSSY. OPEN throws E-LABEL on a served label outside the table, and
\ E-BYTES on bytes the tentative or the settled encoding cannot decode and on a
\ raw scalar no HTML text may hold: a C0 control other than TAB, LF, FF and CR,
\ U+FFFE or U+FFFF. OPEN-LOSSY takes such a label as none, as a browser does,
\ replaces bad bytes as ENCODING:DECODE-LOSSY does, and reads each such scalar as
\ U+FFFD. libxml2 would drop a NUL from text and write U+FFFD for it in a name,
\ an attribute's value, a script or a comment, and keep the others as
\ they are wherever they stand. A character reference is neither's concern:
\ libxml2 reads &#0; as U+FFFD and &#1; as the control.
\
\ THE TREE. libxml2 lowercases element and attribute names, closes what a page
\ leaves open (li, td, tr) and adds html, head and body, but not the tbody a
\ browser adds. It ends any element at a `/>`, where a browser leaves `<div/>`
\ open. It reads a title, textarea, style, script, xmp, iframe, noembed or
\ noframes element inside SVG or MathML as text up to its end tag, and a
\ plaintext one as text to the page's end, as it does outside them, where the
\ standard reads markup there: a meta element inside one settles no encoding,
\ and an unclosed one holds the rest of the page. An attribute written without
\ a value has its name as its value when HTML makes it a boolean one (checked),
\ else an empty one. A name past 100 bytes is cut to at most 100, and of an
\ element's attributes whose names are then the same only the first is kept. A
\ page past any other limit of libxml2's, such as 2048 open elements, is
\ E-PARSE, as the tree would lack the rest.
\
\ STORAGE CLASS. CALLER-OWNED: the caller deletes a document, and its nodes and
\ every text a node answers last until then; TEXT, MARKUP and FOLD append to
\ the caller's vector, and DECODE replaces its bytes, so the text FOLD or DECODE
\ reads may not lie in it. A selection, a serialization and an open's decoded
\ text are freed when their word returns or throws.

require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/utf16.f
require src/lib/utf8-scalar.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/adt/option.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/html/encoding.f

package HTML

private
-10240 constant E-FIRST
-10249 constant E-LAST

public
-10240 s" a charset label that names no encoding, or an encoding no text is read in; give the label the text came with, or none"
   ERROR:CODE E-LABEL
-10241 s" bytes their encoding cannot decode, or a control character or noncharacter in a page; HTML:OPEN-LOSSY reads a page's as U+FFFD"
   ERROR:CODE E-BYTES
-10242 s" a page libxml2 stopped reading, at one of its limits or at a fault of its own"
   ERROR:CODE E-PARSE
-10243 s" an XPath expression libxml2 cannot read, or one whose answer is no set of a page's nodes"
   ERROR:CODE E-PATH
-10244 s" a libxml2 call that found no memory" ERROR:CODE E-MEMORY

\ libxml2's xmlDoc and xmlNode.
NEWTYPE document ^u8
NEWTYPE node ^u8

private

CAST: >DOCUMENT ( ^u8 -- document )
CAST: DOCUMENT> ( document -- ^u8 )
CAST: >NODE ( ^u8 -- node )
CAST: NODE> ( node -- ^u8 )
CAST: >LINK ( ^u8 -- ^nullable<u8> )
CAST: >POINTER ( ^u8 -- ^^u8 )

\ HTML_PARSE_NODEFDTD, without which libxml2 adds a doctype to a page that has
\ none, HTML_PARSE_NOWARNING, HTML_PARSE_NONET and
\ HTML_PARSE_HUGE, which raises libxml2's limits: on open elements from 256 to
\ 2048, html and body included, on a text, attribute value or comment from
\ 10,000,000 bytes to 1,000,000,000, on a doctype's name or identifier from
\ 50,000 to 10,000,000.
$80844 constant PARSE-OPTIONS
$7FFFFFFF constant INT-MAX

\ xmlError: its code, message, level, the name it is about and the byte of an
\ XPath expression it is at. A parse libxml2 halts ends on a fatal error or a
\ limit's; one that found no memory ends on NO-MEMORY, whatever its domain.
4 constant ERROR-CODE
8 constant ERROR-MESSAGE
16 constant ERROR-LEVEL
40 constant ERROR-NAME
64 constant ERROR-AT
3 constant FATAL
2 constant NO-MEMORY
114 constant RESOURCE-LIMIT
76 constant TAG-MISMATCH

\ A byte of xmlDoc's _private, which libxml2 leaves to its caller, for what a
\ form's request turns on and the tree does not hold: that a form's end tag came
\ out of order, and that the page is in a legacy encoding.
0 constant DOC-NOTES
1 constant FORMS-ASTRAY
2 constant LEGACY-PAGE

\ xmlNode's public fields. xmlDoc and xmlAttr share those up to NODE-DOC, and
\ every other node type those up to NODE-NAME.
8 constant NODE-TYPE
16 constant NODE-NAME
24 constant NODE-CHILDREN
48 constant NODE-NEXT
64 constant NODE-DOC
80 constant NODE-CONTENT
88 constant NODE-ATTRS
1 constant ELEMENT
18 constant NAMESPACE

\ xmlXPathContext's last error, the xmlError of its last evaluation.
232 constant CONTEXT-ERROR

\ xmlXPathObject's type and node set, and xmlNodeSet's count and nodes.
1 constant NODE-SET
8 constant OBJECT-SET
8 constant SET-NODES

VERSIONED-LIBRARY xml2 16
FUNCTION: C-PARSER-NEW htmlNewParserCtxt ( -- nullable<u8> ) ;FUNCTION
FUNCTION: C-PARSER-FREE htmlFreeParserCtxt ( ^u8 -- ) ;FUNCTION
\ Context, text, address, encoding, options.
FUNCTION: C-PARSE htmlCtxtReadMemory
   ( ^u8 str nullable<u8> ^u8 i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-PARSE-HANDLER xmlCtxtSetErrorHandler ( ^u8 n ^u8 -- ) ;FUNCTION
FUNCTION: C-PARSE-ERROR xmlCtxtGetLastError ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-DOC-FREE xmlFreeDoc ( ^u8 -- ) ;FUNCTION
FUNCTION: C-XPATH-NEW xmlXPathNewContext ( ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-XPATH-FREE xmlXPathFreeContext ( ^u8 -- ) ;FUNCTION
FUNCTION: C-XPATH-HANDLER xmlXPathSetErrorHandler
   ( ^u8 n nullable<u8> -- ) ;FUNCTION
\ Node, expression, context.
FUNCTION: C-XPATH xmlXPathNodeEval ( ^u8 ^u8 ^u8 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-LAST-ERROR xmlGetLastError ( -- nullable<u8> ) ;FUNCTION
FUNCTION: C-OBJECT-FREE xmlXPathFreeObject ( ^u8 -- ) ;FUNCTION
FUNCTION: C-BUFFER-NEW xmlBufferCreate ( -- nullable<u8> ) ;FUNCTION
FUNCTION: C-BUFFER-FREE xmlBufferFree ( ^u8 -- ) ;FUNCTION
FUNCTION: C-BUFFER-TEXT xmlBufferContent ( ^u8 -- ^u8 ) ;FUNCTION
FUNCTION: C-BUFFER-LEN xmlBufferLength ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-CONTENT xmlNodeBufGetContent ( ^u8 ^u8 -- i32 ) ;FUNCTION
\ Buffer, encoding, options.
FUNCTION: C-SAVE-NEW xmlSaveToBuffer ( ^u8 ^u8 i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-SAVE xmlSaveTree ( ^u8 ^u8 -- n ) ;FUNCTION
FUNCTION: C-SAVE-END xmlSaveFinish ( ^u8 -- i32 ) ;FUNCTION

: UTF-8Z ( -- ^u8 ) s\" UTF-8\x00" STR:DATA ;

\ What a libxml2 call that answers NULL only for want of memory made.
: MADE ( nullable<u8> -- ^u8 )
   MATCH nullable
      none OF E-MEMORY throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ The pointer in the field at an offset of a C struct.
: LINK@ ( ^u8 n -- nullable<u8> ) + >LINK @ ;

\ LINK@ of a field libxml2 never leaves NULL.
: POINTER@ ( ^u8 n -- ^u8 ) + >POINTER @ ;

\ The C string at a pointer, empty for NULL.
: C$ ( nullable<u8> -- str )
   MATCH nullable
      none OF s" " ENDOF
      some OF dup ZLEN >str ENDOF
   ;MATCH ;

\ Whether the xmlError is a failed allocation's.
: STARVED? ( ^u8 -- bool ) ERROR-CODE + LE:U32@ NO-MEMORY = ;

\ ---- selecting -----------------------------------------------------------

\ xmlStructuredErrorFunc: without one libxml2 prints each error on stderr.
CALLBACK: UNPRINTED ( ^u8 ^u8 -- ) ;CALLBACK
: UNPRINTED-ERROR ( ^u8 ^u8 -- ) 2drop ;
' UNPRINTED-ERROR UNPRINTED-BODY !

: PATH+ ( str -- )
   REASON:OPEN s" the XPath expression " REASON:APPEND
   false REASON:QUOTE ;

\ Throws E-PATH with libxml2's message, which ends its line, and its place.
: MALFORMED ( str -- )
   PATH+
   C-LAST-ERROR MATCH nullable
      none OF ENDOF
      some OF {: e:^ :}
         s" : " REASON:APPEND
         e ERROR-MESSAGE LINK@ C$ STR:RTRIM REASON:APPEND
         s"  at byte " REASON:APPEND
         e ERROR-AT + LE:U32@ FMT:INT$ REASON:APPEND
      ENDOF
   ;MATCH
   E-PATH REASON:STOP ;

: NO-NODES ( str -- )
   PATH+ s"  answers a value that is no set of nodes" REASON:APPEND
   E-PATH REASON:STOP ;

\ Runs the expression, ended by a NUL at z, with the node as its context.
\ libxml2 answers NULL for a failed allocation as for a bad expression.
: EVALUATE ( node str ^u8 ^u8 -- ^u8 )
   {: x:node path:str z:^ ctx:^ :}
   ctx UNPRINTED TASK:CALLER-CONTEXT FFI-CB:ENTRY NULLABLE:NONE
   C-XPATH-HANDLER
   x NODE> z ctx C-XPATH MATCH nullable
      none OF
         ctx CONTEXT-ERROR + STARVED? if E-MEMORY throw then
         path MALFORMED
      ENDOF
      some OF ENDOF
   ;MATCH ;

: EVALUATE-IN ( node str ^u8 NUMBER:alloc-byte-len -- ^u8 )
   drop {: x:node path:str z:^ :}
   path STR:DATA z path STR:LEN BYTE-COPY  0 z path STR:LEN + c!
   x NODE> NODE-DOC POINTER@ C-XPATH-NEW MADE {: ctx:^ :}
   [: x path z ctx EVALUATE ;] [: ctx C-XPATH-FREE ;] finally ;

\ A NUL would end the expression early.
: NUL? ( str -- bool )
   {: s:str :}
   s 0 [: 0= ;] TO s STR:LEN < ;

\ The xmlXPathObject holding the nodes the expression selects.
: OBJECT ( node str -- ^u8 )
   {: x:node path:str :}
   path NUL? if
      path PATH+ s"  holds a NUL" REASON:APPEND  E-PATH REASON:STOP
   then
   x path path STR:LEN 1+ MEM:BYTES-ALLOC-LEN
   [: EVALUATE-IN ;] MEM:WITH-BYTES {: o:^ :}
   o LE:U32@ NODE-SET <> if o C-OBJECT-FREE path NO-NODES then
   o ;

\ The set of nodes, which libxml2 leaves in document order whatever the
\ expression's axes, and their count.
: SELECTED ( ^u8 -- ^u8 n )
   OBJECT-SET LINK@ MATCH nullable
      none OF NULL-PTR BYTE-VIEW 0 ENDOF
      some OF dup LE:U32@ ENDOF
   ;MATCH ;

\ A namespace node is the set's own, freed with it, and no xmlNode.
: NODE-AT ( ^u8 n -- node )
   {: set:^ i:n :}
   set SET-NODES POINTER@ i cells POINTER@ {: p:^ :}
   p NODE-TYPE + LE:U32@ NAMESPACE = if E-PATH throw then
   p >NODE ;

: SET-FIRST ( ^u8 n -- option<node> )
   {: set:^ k:n :}
   k 0= if OPTION:NONE exit then
   set 0 NODE-AT OPTION:SOME ;

: SET-EACH ( R ^u8 n [ R node -- R ] -- R )
   {: set:^ k:n body :}
   k 0 ?do set i NODE-AT body execute loop ;

\ ---- reading a node ------------------------------------------------------

: ELEMENT? ( node -- bool ) NODE> NODE-TYPE + LE:U32@ ELEMENT = ;

\ An attribute's value is its one text child's content.
: VALUE$ ( ^u8 -- str )
   NODE-CHILDREN LINK@ MATCH nullable
      none OF s" " ENDOF
      some OF NODE-CONTENT LINK@ C$ ENDOF
   ;MATCH ;

\ The value of the first attribute named so from one on, and whether there is
\ one.
: ATTR-FROM ( nullable<u8> str -- str bool )
   {: want:str :}
   begin
      MATCH nullable
         none OF s" " false exit ENDOF
         some OF ENDOF
      ;MATCH {: a:^ :}
      a NODE-NAME LINK@ C$ want STR:= if a VALUE$ true exit then
      a NODE-NEXT LINK@
   again ;

\ Appends what write puts in an xmlBuffer, answering 0 for success.
: BUFFERED ( node ^VEC:vector<u8> [ ^u8 ^u8 -- n ] -- )
   {: x:node v:^ write :}
   C-BUFFER-NEW MADE {: b:^ :}
   [: x NODE> b write execute 0<> if E-MEMORY throw then
      b C-BUFFER-TEXT b C-BUFFER-LEN >str v VEC:APPEND ;]
   [: b C-BUFFER-FREE ;] finally ;

: SAVE ( ^u8 ^u8 -- n )
   {: x:^ b:^ :}
   b UTF-8Z 0 C-SAVE-NEW MADE {: s:^ :}
   s x C-SAVE drop  s C-SAVE-END ;

public

\ ---- nodes ---------------------------------------------------------------

\ XPath's root node, which holds the html element: the context in which
\ `html/body` and `//a` read as at a document's top.
: ROOT ( document -- node ) DOCUMENT> >NODE ;

\ The document's xmlDoc, for libxml2's own calls; DELETE still frees it.
: TREE ( document -- ^u8 ) DOCUMENT> ;

\ Frees the document, its nodes and the texts they answered.
: DELETE ( document -- ) DOCUMENT> C-DOC-FREE ;

\ Runs the quotation on each node the XPath 1.0 expression selects with the
\ node as its context, in document order, so `a[1]` and `.//a` are under the
\ node and `//a` is in its whole document.
: EACH ( R node str [ R node -- R ] -- R )
   {: body :}
   OBJECT {: o:^ :}
   [: o SELECTED body SET-EACH ;] [: o C-OBJECT-FREE ;] finally ;

\ The first of the nodes EACH gives.
: FIND ( node str -- option<node> )
   OBJECT {: o:^ :}
   [: o SELECTED SET-FIRST ;] [: o C-OBJECT-FREE ;] finally ;

\ The element's name in lower case, empty for another node.
: NAME$ ( node -- str )
   {: x:node :}
   x ELEMENT? 0= if s" " exit then
   x NODE> NODE-NAME LINK@ C$ ;

\ The value of the element's attribute of the name, given in lower case, with
\ its character references read, and whether it has one.
: ATTR$ ( node str -- str bool )
   {: x:node name:str :}
   x ELEMENT? 0= if s" " false exit then
   x NODE> NODE-ATTRS LINK@ name ATTR-FROM ;

\ Appends the text in the node, every descendant's included, a script's and a
\ style's too, its white space as written.
: TEXT ( node ^VEC:vector<u8> -- ) [: swap C-CONTENT ;] BUFFERED ;

\ Appends the node's markup as libxml2 writes it, in UTF-8: every attribute in
\ double quotes, every element closed, an address's bytes outside ASCII and
\ spaces percent-encoded, and a head's meta element made to declare UTF-8.
: MARKUP ( node ^VEC:vector<u8> -- ) [: SAVE ;] BUFFERED ;

\ The node after it under its parent, which may be a text or a comment; for an
\ attribute, its element's next one.
: NEXT ( node -- option<node> )
   NODE> NODE-NEXT LINK@ MATCH nullable
      none OF OPTION:NONE ENDOF
      some OF >NODE OPTION:SOME ENDOF
   ;MATCH ;

private

\ Whether OPEN noted that of the node's page.
: NOTED? ( node n -- bool )
   {: x:node note:n :}
   x NODE> NODE-DOC POINTER@ DOC-NOTES + c@ note and 0<> ;

\ ---- opening -------------------------------------------------------------

: REPLACEMENT$ ( -- str ) s\" \xEF\xBF\xBD" ;

\ The bytes of the scalar at i when no HTML text may hold it, else 0, as at the
\ text's end. The text is valid UTF-8, so an EF has two bytes after it.
: BARRED ( str n -- n )
   {: s:str i:n :}
   s i BYTE-AT {: b:n :}
   b 0< b WHITE? or if 0 exit then
   b $20 < if 1 exit then
   b $EF <> if 0 exit then
   s i 1+ BYTE-AT $BF =  s i 2 + BYTE-AT $BE >=  and if 3 else 0 then ;

\ The index of the first barred scalar from i on, or the length.
: BARRED-FROM ( str n -- n )
   {: s:str i:n :}
   i begin dup s STR:LEN < if s over BARRED 0= else false then
   while 1+ repeat ;

\ Appends the vector's first k bytes to it with each barred scalar as U+FFFD.
\ The vector may move at each append, so its bytes are read anew.
: UNBAR ( ^VEC:vector<u8> n -- )
   {: v:^ k:n :}
   0 begin dup k < while
      {: i:n :}
      v VEC:BYTES 0 k STR:SLICE {: s:str :}
      s i BARRED-FROM {: e:n :}
      s e BARRED {: w:n :}
      s i e BETWEEN v VEC:APPEND
      w 0<> if REPLACEMENT$ v VEC:APPEND then
      e w +
   repeat drop ;

\ The vector's text, its barred scalars refused or replaced.
: CLEARED ( ^VEC:vector<u8> bool -- str )
   {: v:^ lossy:bool :}
   v VEC:BYTES {: s:str :}
   s STR:LEN {: k:n :}
   s 0 BARRED-FROM k = if s exit then
   lossy 0= if E-BYTES throw then
   v k UNBAR
   v VEC:BYTES k v VEC:COUNT BETWEEN ;

\ Not the Standard's replacement encoding, which reads any page as one
\ U+FFFD, nor x-user-defined.
: READ? ( ENCODING:encoding -- bool )
   {: e:ENCODING:encoding :}
   e ENCODING-ENCODING:REPLACEMENT ENCODING-ENCODING:EQ
   e ENCODING-ENCODING:X-USER-DEFINED ENCODING-ENCODING:EQ or 0= ;

: UNDECODED? ( n -- bool )
   {: code:n :} code ENCODING:E-DECODE = code UTF16:E-UTF16 = or ;

: DECODE-STRICT ( str ENCODING:encoding ^VEC:vector<u8> -- )
   [: ENCODING:DECODE ;] catch {: code:n :}
   code UNDECODED? if E-BYTES throw then
   code 0<> if code throw then ;

: DECODE-INTO ( str ENCODING:encoding bool ^VEC:vector<u8> -- )
   {: bytes:str e:ENCODING:encoding lossy:bool v:^ :}
   e READ? 0= if E-LABEL throw then
   v 0 VEC:RESIZE
   bytes e v lossy if ENCODING:DECODE-LOSSY else DECODE-STRICT then ;

\ The page in UTF-8, in the vector, which it replaces.
: DECODED ( str ENCODING:encoding bool ^VEC:vector<u8> -- str )
   {: page:str e:ENCODING:encoding lossy:bool v:^ :}
   page e lossy v DECODE-INTO
   v lossy CLEARED ;

\ Whether libxml2 halted the parse: a failed allocation or another fatal
\ error, or a limit. It recovers from every other error, and a halted parse
\ records no later one.
: HALTED? ( ^u8 -- bool )
   C-PARSE-ERROR MATCH nullable
      none OF false ENDOF
      some OF {: e:^ :}
         e ERROR-LEVEL + LE:U32@ FATAL =
         e ERROR-CODE + LE:U32@ RESOURCE-LIMIT = or
      ENDOF
   ;MATCH ;

\ What a halted parse throws.
: HALT-CODE ( ^u8 -- n )
   C-PARSE-ERROR MATCH nullable
      none OF E-PARSE ENDOF
      some OF STARVED? if E-MEMORY else E-PARSE then ENDOF
   ;MATCH ;

\ xmlStructuredErrorFunc of a parse: notes a form's end tag met while another
\ element, or no form, is open.
CALLBACK: PARSE-NOTED ( ^u8 ^u8 -- ) ;CALLBACK
: NOTE-ERROR ( ^u8 ^u8 -- )
   {: notes:^ e:^ :}
   e ERROR-CODE + LE:U32@ TAG-MISMATCH <> if exit then
   e ERROR-NAME LINK@ C$ s" form" STR:= if FORMS-ASTRAY notes c! then ;
' NOTE-ERROR PARSE-NOTED-BODY !

: PARSE-IN ( str ^u8 ^u8 NUMBER:alloc-byte-len -- document )
   drop {: text:str ctx:^ notes:^ :}
   0 notes c!
   ctx PARSE-NOTED TASK:CALLER-CONTEXT FFI-CB:ENTRY notes C-PARSE-HANDLER
   ctx text NULLABLE:NONE UTF-8Z PARSE-OPTIONS C-PARSE MATCH nullable
      none OF ctx HALT-CODE throw ENDOF
      some OF ENDOF
   ;MATCH {: doc:^ :}
   ctx HALTED? if doc C-DOC-FREE ctx HALT-CODE throw then
   notes c@ doc DOC-NOTES + c!
   doc >DOCUMENT ;

\ libxml2 takes the text's length as a C int, and copies what it keeps.
: PARSED ( str -- document )
   {: text:str :}
   text STR:LEN INT-MAX > if E-PARSE throw then
   C-PARSER-NEW MADE {: ctx:^ :}
   [: text ctx 1 MEM:BYTES-ALLOC-LEN [: PARSE-IN ;] MEM:WITH-BYTES ;]
   [: ctx C-PARSER-FREE ;] finally ;

\ The document of a page read in the encoding.
: READ-IN ( str ENCODING:encoding bool ^VEC:vector<u8> -- document )
   {: page:str e:ENCODING:encoding lossy:bool v:^ :}
   page e lossy v DECODED PARSED {: d:document :}
   e ENCODING-ENCODING:UTF-8 ENCODING-ENCODING:EQ e UTF-16? or if d exit then
   d DOCUMENT> DOC-NOTES + {: notes:^ :}
   notes c@ LEGACY-PAGE or >U8 notes c!
   d ;

\ The encoding a meta element of the tree declares, if any: its charset
\ attribute's when that names one, else its content attribute's.
: NODE-ENCODING ( node -- option<ENCODING:encoding> )
   {: x:node :}
   x s" charset" ATTR$ drop ENCODING:LABEL {: e:option<ENCODING:encoding> :}
   e SOME? if e exit then
   x s" http-equiv" ATTR$ drop  x s" content" ATTR$ drop  PRAGMA ;

: EARLIER ( option<ENCODING:encoding> node -- option<ENCODING:encoding> )
   {: found:option<ENCODING:encoding> x:node :}
   found SOME? if found else x NODE-ENCODING then ;

\ The encoding the first meta element of the tree that declares one names, if
\ any.
: TREE-ENCODING ( document -- option<ENCODING:encoding> )
   {: d:document :}
   OPTION:NONE d ROOT s" //meta" [: EARLIER ;] EACH ;

\ The encoding a tree parsed in e settles on.
: SETTLED ( document ENCODING:encoding -- ENCODING:encoding )
   {: d:document e:ENCODING:encoding :}
   e UTF-16? if e exit then
   d TREE-ENCODING MATCH option
      none OF e ENDOF
      some OF META-READ ENDOF
   ;MATCH ;

: UNKNOWN ( str -- )
   REASON:OPEN s" no encoding has the label " REASON:APPEND
   false REASON:QUOTE  E-LABEL REASON:STOP ;

\ The encoding a served label names, none for no label and for one a lossy open
\ does not know.
: SERVED ( str bool -- option<ENCODING:encoding> )
   {: label:str lossy:bool :}
   label ENCODING:LABEL {: e:option<ENCODING:encoding> :}
   e SOME?  lossy or  label STR:LEN 0=  or 0= if label UNKNOWN then
   e ;

\ The encoding the bytes' byte-order mark names, else the one their served label
\ names, if any.
: MARKED ( str str bool -- option<ENCODING:encoding> )
   {: bytes:str label:str lossy:bool :}
   bytes ENCODING:BOM {: e:option<ENCODING:encoding> :}
   e SOME? if e exit then
   label lossy SERVED ;

\ The encoding of bytes nothing names.
: FALLBACK ( str -- ENCODING:encoding )
   UTF8:VALID? if ENCODING-ENCODING:UTF-8 else ENCODING-ENCODING:WINDOWS-1252 then ;

\ As far as the standard advises. A declaration past it that a script or a title
\ spells names nothing, and a meta element's is found in the tree.
1024 constant PRESCAN-BYTES

: TENTATIVE ( str -- ENCODING:encoding )
   {: page:str :}
   page 0 page STR:LEN PRESCAN-BYTES min STR:SLICE PRESCAN MATCH option
      some OF exit ENDOF
      none OF ENDOF
   ;MATCH
   page FALLBACK ;

\ The encoding the page and its label settle without a tree, and whether it is
\ certain.
: CHOSEN ( str str bool -- ENCODING:encoding bool )
   {: page:str label:str lossy:bool :}
   page label lossy MARKED MATCH option
      some OF true ENDOF
      none OF page TENTATIVE false ENDOF
   ;MATCH ;

\ The document again in the encoding its tree settles on, when that is not e.
: RESETTLED ( str document ENCODING:encoding bool ^VEC:vector<u8> -- document )
   {: page:str d:document e:ENCODING:encoding lossy:bool v:^ :}
   [: d e SETTLED ;] catch {: code:n :}
   code 0<> if d DELETE code throw then
   {: new:ENCODING:encoding :}
   new e ENCODING-ENCODING:EQ if d exit then
   d DELETE
   page new lossy v READ-IN ;

: OPEN-WITH ( str str bool ^VEC:vector<u8> -- document )
   {: page:str label:str lossy:bool v:^ :}
   page label lossy CHOSEN {: e:ENCODING:encoding certain:bool :}
   page e lossy v READ-IN {: d:document :}
   certain if d exit then
   page d e lossy v RESETTLED ;

: OPENED ( str str bool -- document )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: v OPEN-WITH ;] [: v VEC:DELETE ;] finally ;

public

\ The document of a page's bytes and the charset label it was served with,
\ empty for none.
: OPEN ( str str -- document ) false OPENED ;

\ OPEN, reading as U+FFFD what it throws E-BYTES on, and taking a label that
\ names no encoding as none.
: OPEN-LOSSY ( str str -- document ) true OPENED ;

\ The text of bytes and the charset label they came with, empty for none, in
\ UTF-8 less its byte-order mark, in the vector, which it replaces.
: DECODE ( str str ^VEC:vector<u8> -- str )
   {: text:str label:str v:^ :}
   text label false MARKED MATCH option
      some OF ENDOF
      none OF text FALLBACK ENDOF
   ;MATCH {: e:ENCODING:encoding :}
   text e false v DECODE-INTO
   v VEC:BYTES ;

private

\ ---- folding -------------------------------------------------------------

\ The bytes of the blank at i: one for a space, tab, line feed or carriage
\ return, two for a no-break space (C2 A0), else 0. A form feed is text.
: BLANK ( str n -- n )
   {: s:str i:n :}
   s i BYTE-AT {: b:n :}
   b 32 = b 9 = or b 10 = or b 13 = or if 1 exit then
   b $C2 = s i 1+ BYTE-AT $A0 = and if 2 else 0 then ;

\ The index of the first byte from i on that begins no blank, or the length.
: PAST-BLANKS ( str n -- n )
   {: s:str i:n :}
   i begin s over BLANK dup 0<> while + repeat drop ;

\ The index of the first blank from i on, or the length.
: BLANK-FROM ( str n -- n )
   {: s:str i:n :}
   i begin dup s STR:LEN < if s over BLANK 0= else false then
   while 1+ repeat ;

public

\ Appends the text with each run of blanks as one space and none at its ends.
\ It reads no character reference and drops no tag, so a value ATTR$ answers
\ is read once.
: FOLD ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s 0 PAST-BLANKS begin dup s STR:LEN < while
      {: i:n :}
      s i BLANK-FROM {: e:n :}
      s i e BETWEEN v VEC:APPEND
      s e PAST-BLANKS {: j:n :}
      j s STR:LEN < if s"  " v VEC:APPEND then
      j
   repeat drop ;

;package
