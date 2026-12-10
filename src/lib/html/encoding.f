\ encoding.f - the encoding an HTML page's own bytes state, a part of package
\ HTML (src/lib/html.f), by the HTML standard's "prescan a byte stream to
\ determine its encoding": a UTF-16 "<?x" at the start, else the first meta
\ element that declares an encoding, else the XML declaration at the start.
\ PRESCAN reads all it is given, and reads no text as such, so a meta element in
\ a title or a script counts. A scan that runs out of bytes answers the text's
\ length, where the loop ends with nothing found, as the standard's does.
\ STORAGE CLASS. None: every word reads the caller's text.

require src/lib/adt/option.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/string.f
require src/lib/string-option.f

package HTML
private

: SOME? ( option<ENCODING:encoding> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ HTML's whitespace: TAB, LF, FF, CR and SPACE.
: WHITE? ( n -- bool )
   {: b:n :}
   b 9 = b 10 = or b 12 = or b 13 = or b 32 = or ;

: LETTER? ( n -- bool )
   $20 or {: b:n :}
   b [char] a >= b [char] z <= and ;

\ The byte at i, or -1 past the end.
: BYTE-AT ( str n -- n )
   {: s:str i:n :}
   i s STR:LEN < if s STR:DATA i + c@ else -1 then ;

\ The bytes from i up to e.
: BETWEEN ( str n n -- str )
   {: s:str i:n e:n :}
   s i e i - STR:SLICE ;

\ The first index from i on whose byte the quotation takes, or the length.
: TO ( str n [ n -- bool ] -- n )
   {: s:str i:n stop :}
   i begin dup s STR:LEN < if
      dup s STR:DATA + c@ stop execute 0=
   else false then while 1+ repeat ;

: PAST-WHITE ( str n -- n ) [: WHITE? 0= ;] TO ;

\ The index of the needle from i on, or the length.
: FIND-FROM ( str str n -- n )
   {: s:str needle:str i:n :}
   s needle i STR:FIND-SUB-FROM MATCH option
      none OF s STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ The text in the quotes that open at i, if they close.
: QUOTED ( str n -- option<str> )
   {: s:str i:n :}
   s i BYTE-AT {: q:n :}
   s i 1+ [: q = ;] TO {: e:n :}
   e s STR:LEN = if OPTION:NONE exit then
   s i 1+ e BETWEEN OPTION:SOME ;

: QUOTE? ( n -- bool )
   {: b:n :}
   b [char] " = b [char] ' = or ;

\ ---- a tag's attributes --------------------------------------------------

\ An attribute as the standard's "get an attribute" reads it from the source,
\ and the index after it. One with an empty name is none: the index is the
\ ">" that ends the tag, or the length.
STRUCTURE attribute
   FIELD name str
   FIELD value str
   FIELD next n
;STRUCTURE

\ White space or "/", which come before an attribute.
: GAP? ( n -- bool ) {: b:n :} b WHITE? b [char] / = or ;

\ White space or ">", which end a tag name or an unquoted value.
: TAG-STOP? ( n -- bool ) {: b:n :} b WHITE? b [char] > = or ;

: NAME-STOP? ( n -- bool )
   {: b:n :}
   b TAG-STOP? b [char] / = or b [char] = = or ;

\ The quoted value at i and the index after it.
: QUOTED-VALUE ( str n -- str n )
   {: s:str i:n :}
   s i QUOTED MATCH option
      none OF s" " s STR:LEN ENDOF
      some OF dup STR:LEN i + 2 + ENDOF
   ;MATCH ;

\ The value after the "=" before i and the index after it.
: VALUE-AT ( str n -- str n )
   {: s:str i:n :}
   s i PAST-WHITE {: v:n :}
   s v BYTE-AT QUOTE? if s v QUOTED-VALUE exit then
   s v [: TAG-STOP? ;] TO {: e:n :}
   s v e BETWEEN e ;

\ The value of the attribute whose name ends at i and the index after it.
: AFTER-NAME ( str n -- str n )
   {: s:str i:n :}
   s i PAST-WHITE {: k:n :}
   s k BYTE-AT [char] = = if s k 1+ VALUE-AT exit then
   s" " k ;

\ A "=" that starts a name is part of it.
: ATTRIBUTE-AT ( str n -- attribute )
   {: s:str i:n :}
   s i [: GAP? 0= ;] TO {: a:n :}
   s a BYTE-AT {: b:n :}
   b 0< b [char] > = or if s" " s" " a ATTRIBUTE-MAKE exit then
   s a 1+ [: NAME-STOP? ;] TO {: e:n :}
   s a e BETWEEN  s e AFTER-NAME  ATTRIBUTE-MAKE ;

\ The index of the ">" after the attributes at i, or the length.
: TAG-END ( str n -- n )
   {: s:str i:n :}
   i begin
      {: at:n :}
      s at ATTRIBUTE-AT ATTRIBUTE-UNMAKE {: name:str value:str next:n :}
      name STR:LEN 0= if next exit then
      next
   again ;

\ The value of the first attribute named so among those at i, empty without
\ one, and whether there is one.
: SOURCE-ATTR ( str n str -- str bool )
   {: s:str i:n want:str :}
   i begin
      {: at:n :}
      s at ATTRIBUTE-AT ATTRIBUTE-UNMAKE {: name:str value:str next:n :}
      name STR:LEN 0= if s" " false exit then
      name want STR:=CI if value true exit then
      next
   again ;

\ ---- what a meta element declares ----------------------------------------

\ The index after the first "charset" from i on, in any case, or -1.
: PAST-CHARSET ( str n -- n )
   {: s:str i:n :}
   i begin dup 7 + s STR:LEN <= while
      s over 7 STR:SLICE s" charset" STR:=CI if 7 + exit then
      1+
   repeat drop -1 ;

\ The encoding the quoted or bare value at i names, if any.
: CONTENT-VALUE ( str n -- option<ENCODING:encoding> )
   {: s:str i:n :}
   s i BYTE-AT QUOTE? if
      s i QUOTED MATCH option
         none OF OPTION:NONE ENDOF
         some OF ENCODING:LABEL ENDOF
      ;MATCH exit
   then
   s i [: dup WHITE? swap [char] ; = or ;] TO {: e:n :}
   s i e BETWEEN ENCODING:LABEL ;

\ The standard's "extracting a character encoding from a meta element", from
\ its content attribute's value.
: CONTENT-ENCODING ( str -- option<ENCODING:encoding> )
   {: s:str :}
   0 begin
      s swap PAST-CHARSET {: i:n :}
      i 0< if OPTION:NONE exit then
      s i PAST-WHITE {: k:n :}
      s k BYTE-AT [char] = = if
         s s k 1+ PAST-WHITE CONTENT-VALUE exit
      then
      k
   again ;

\ The encoding a meta element's http-equiv and content values declare, each
\ empty for an attribute it has not.
: PRAGMA ( str str -- option<ENCODING:encoding> )
   {: equiv:str content:str :}
   equiv s" content-type" STR:=CI if content CONTENT-ENCODING exit then
   OPTION:NONE ;

: UTF-16? ( ENCODING:encoding -- bool )
   {: e:ENCODING:encoding :}
   e ENCODING-ENCODING:UTF-16BE ENCODING-ENCODING:EQ
   e ENCODING-ENCODING:UTF-16LE ENCODING-ENCODING:EQ or ;

\ Bytes that spell a declaration in ASCII are no UTF-16.
: NO-UTF-16 ( ENCODING:encoding -- ENCODING:encoding )
   {: e:ENCODING:encoding :}
   e UTF-16? if ENCODING-ENCODING:UTF-8 else e then ;

\ The encoding a page whose meta element declares e is read in.
: META-READ ( ENCODING:encoding -- ENCODING:encoding )
   {: e:ENCODING:encoding :}
   e ENCODING-ENCODING:X-USER-DEFINED ENCODING-ENCODING:EQ if
      ENCODING-ENCODING:WINDOWS-1252 exit
   then
   e NO-UTF-16 ;

: MAPPED ( option<ENCODING:encoding>
   [ ENCODING:encoding -- ENCODING:encoding ] -- option<ENCODING:encoding> )
   {: found:option<ENCODING:encoding> step :}
   found MATCH option
      none OF OPTION:NONE ENDOF
      some OF step execute OPTION:SOME ENDOF
   ;MATCH ;

\ The encoding the attributes at i of a meta element declare: a charset
\ attribute decides alone, whatever it names.
: META-ENCODING ( str n -- option<ENCODING:encoding> )
   {: s:str i:n :}
   s i s" charset" SOURCE-ATTR {: label:str has:bool :}
   has if label ENCODING:LABEL exit then
   s i s" http-equiv" SOURCE-ATTR drop
   s i s" content" SOURCE-ATTR drop PRAGMA ;

\ ---- the prescan ---------------------------------------------------------

\ A turn answers the encoding declared at a "<", if any, and the index the
\ next turn looks from.
: META-TURN ( str n -- option<ENCODING:encoding> n )
   {: s:str i:n :}
   s i TAG-END {: e:n :}
   e s STR:LEN = if OPTION:NONE e exit then
   s i META-ENCODING [: META-READ ;] MAPPED  e 1+ ;

\ "<meta" and white space or "/".
: META-AT? ( str n -- bool )
   {: s:str i:n :}
   i 5 + s STR:LEN >= if false exit then
   s i 5 STR:SLICE s" <meta" STR:=CI  s i 5 + BYTE-AT GAP?  and ;

\ The index after the "-->" that ends the comment at i, which may share the
\ dashes of its "<!--".
: PAST-COMMENT ( str n -- n )
   {: s:str i:n :}
   s s" -->" i 2 + FIND-FROM 3 + ;

\ The index of the name of a tag at i, start or end.
: TAG-NAME ( str n -- n )
   {: s:str i:n :}
   i 1+  s i 1+ BYTE-AT [char] / = if 1+ then ;

\ "<!", "</" or "<?" that opens no comment or tag.
: BOGUS? ( str n -- bool )
   1+ BYTE-AT {: b:n :}
   b [char] ! = b [char] / = or b [char] ? = or ;

: TURN ( str n -- option<ENCODING:encoding> n )
   {: s:str i:n :}
   s i s STR:LEN BETWEEN s" <!--" STR:STARTS-WITH? if
      OPTION:NONE s i PAST-COMMENT exit
   then
   s i META-AT? if s i 5 + META-TURN exit then
   s i TAG-NAME {: t:n :}
   s t BYTE-AT LETTER? if
      OPTION:NONE s s t [: TAG-STOP? ;] TO TAG-END 1+ exit
   then
   s i BOGUS? if OPTION:NONE s s" >" i FIND-FROM 1+ exit then
   OPTION:NONE i 1+ ;

: META-DECLARED ( str -- option<ENCODING:encoding> )
   {: s:str :}
   0 begin
      s swap [: [char] < = ;] TO {: i:n :}
      i s STR:LEN >= if OPTION:NONE exit then
      s i TURN {: e:option<ENCODING:encoding> next:n :}
      e SOME? if e exit then
      next
   again ;

: UTF-16-DECLARED ( str -- option<ENCODING:encoding> )
   {: s:str :}
   s s\" <\x00?\x00x\x00" STR:STARTS-WITH? if
      ENCODING-ENCODING:UTF-16LE OPTION:SOME exit
   then
   s s\" \x00<\x00?\x00x" STR:STARTS-WITH? if
      ENCODING-ENCODING:UTF-16BE OPTION:SOME exit
   then
   OPTION:NONE ;

\ The first index from i on of a byte past SPACE.
: PAST-LOW ( str n -- n ) [: 32 > ;] TO ;

\ A label holding a byte up to SPACE names nothing.
: XML-LABEL ( str -- option<ENCODING:encoding> )
   {: label:str :}
   label 0 [: 33 < ;] TO label STR:LEN < if OPTION:NONE exit then
   label ENCODING:LABEL ;

\ The encoding the "=" and quoted label from i on name, if any.
: XML-VALUE ( str n -- option<ENCODING:encoding> )
   {: s:str i:n :}
   s i PAST-LOW {: k:n :}
   s k BYTE-AT [char] = <> if OPTION:NONE exit then
   s k 1+ PAST-LOW {: v:n :}
   s v BYTE-AT QUOTE? 0= if OPTION:NONE exit then
   s v QUOTED MATCH option
      none OF OPTION:NONE ENDOF
      some OF XML-LABEL ENDOF
   ;MATCH ;

\ The standard's "get an XML encoding": the label after the first "encoding"
\ before the declaration's ">".
: XML-DECLARED ( str -- option<ENCODING:encoding> )
   {: s:str :}
   s s" <?xml" STR:STARTS-WITH? 0= if OPTION:NONE exit then
   s s" >" 0 FIND-FROM {: end:n :}
   end s STR:LEN = if OPTION:NONE exit then
   s 0 end BETWEEN s" encoding" 0 FIND-FROM {: e:n :}
   e end = if OPTION:NONE exit then
   s e 8 + XML-VALUE [: NO-UTF-16 ;] MAPPED ;

\ The encoding the page states for itself, if any.
: PRESCAN ( str -- option<ENCODING:encoding> )
   {: s:str :}
   s UTF-16-DECLARED {: x:option<ENCODING:encoding> :}
   x SOME? if x exit then
   s META-DECLARED {: m:option<ENCODING:encoding> :}
   m SOME? if m exit then
   s XML-DECLARED ;

;package
