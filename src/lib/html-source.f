\ HTML charset choice and native UTF-8 conversion, independent of any tree parser.
\ STORAGE CLASS. CALLER-OWNED: the caller's vector; the module keeps no state.
require src/lib/error.f
require src/lib/reason.f
require src/lib/utf16.f
require src/lib/utf8-scalar.f
require src/lib/vector.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/adt/option.f
require src/lib/string.f
require src/lib/html/encoding.f

package HTML-SOURCE
public
-10240 s" a charset label that names no encoding, or an encoding no text is read in; give the label the text came with, or none"
   ERROR:CODE E-LABEL
-10241 s" bytes their encoding cannot decode, or a control character or noncharacter in a page; HTML:OPEN-LOSSY reads a page's as U+FFFD"
   ERROR:CODE E-BYTES
-10242 s" a page its parser stopped reading, at one of its limits or at a fault of its own"
   ERROR:CODE E-PARSE
-10243 s" an XPath expression that cannot be read, or one whose answer is no set of a page's nodes"
   ERROR:CODE E-PATH
-10244 s" no memory was found to read a page, select from it or write it" ERROR:CODE E-MEMORY

private
EXPORT HTML:BYTE-AT
EXPORT HTML:WHITE?
EXPORT HTML:BETWEEN
EXPORT HTML:SOME?
EXPORT HTML:PRESCAN
\ Shared native charset choice and strict/lenient transcoding.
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
\ spells names nothing, and a meta element's is found as the page is read.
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

public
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


;package
