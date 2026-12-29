\ Native HTML lexical event reader. It borrows the caller's UTF-8 bytes; no
\ DOM, string interning, recursive descent or allocation proportional to the
\ number of tags. A token contains byte slices of the source. Start and end
\ names retain their spelling; compare them using STR:=CI. Attribute values,
\ entity text and tree repair are deliberately separate from lexical scanning.
\ RAW-TEXT marks text in script/style/etc., as opposed to normal or RCDATA.
\ The event quotation may consume or copy borrowed spans during its call.
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f

package HTML-STREAM
public
SUMTYPE stream-event
   VARIANT start str str bool ;VARIANT
   VARIANT end str ;VARIANT
   VARIANT text str bool ;VARIANT
;SUMTYPE

private
: S-BYTE ( str n -- n ) {: s:str i:n :}
   i s STR:LEN < if s STR:DATA i + c@ else -1 then ;
: S-SLICE ( str n n -- str ) {: s:str a:n b:n :} s a b a - STR:SLICE ;
: S-WHITE? ( n -- bool ) {: b:n :}
   b 9 = b 10 = or b 12 = or b 13 = or b 32 = or ;
: S-LETTER? ( n -- bool ) $20 or {: b:n :} b 97 >= b 122 <= and ;
: S-NAME-STOP? ( n -- bool ) {: b:n :}
   b S-WHITE? b [char] / = or b [char] > = or b 0< or ;
: S-ATTR-STOP? ( n -- bool ) dup [char] = = swap S-NAME-STOP? or ;
: S-TO ( str n [ n -- bool ] -- n ) {: s:str i:n stop :}
   i begin dup s STR:LEN < if dup s STR:DATA + c@ stop execute 0= else false then while 1+ repeat ;
: S-SPACES ( str n -- n ) [: S-WHITE? 0= ;] S-TO ;
: S-PREFIX? ( str n str -- bool ) {: s:str i:n t:str :}
   i t STR:LEN + s STR:LEN > if false exit then
   s i t STR:LEN STR:SLICE t STR:= ;
: S-PREFIX-CI? ( str n str -- bool ) {: s:str i:n t:str :}
   i t STR:LEN + s STR:LEN > if false exit then
   s i t STR:LEN STR:SLICE t STR:=CI ;
: S-FIND ( str n str -- n ) {: s:str i:n t:str :}
   s t i STR:FIND-SUB-FROM MATCH option none OF s STR:LEN ENDOF some OF IDX>N ENDOF ;MATCH ;
: S-PASS ( str n str -- n ) {: s:str i:n t:str :}
   s i t S-FIND t STR:LEN + s STR:LEN min ;
: S-QUOTE? ( n -- bool ) dup [char] " = swap [char] ' = or ;
\ A quoted attribute ends only on its own quote; unquoted '/' is part of
\ the value. The state between attributes, not a trailing slash in a value,
\ is what identifies '/>'. A malformed tag at EOF is not emitted.
: S-VALUE-END ( str n -- n ) {: s:str i:n :}
   s i S-BYTE {: b:n :}
   b S-QUOTE? if s i 1+ [: b = ;] S-TO 1+ s STR:LEN min exit then
   s i [: dup S-WHITE? swap [char] > = or ;] S-TO ;
: S-ATTR-END ( str n -- n bool bool ) {: s:str i:n :}
   i begin
      {: p:n :} s p S-SPACES {: q:n :}
      s q S-BYTE {: b:n :}
      b 0< if q false false exit then
      b [char] > = if q 1+ false true exit then
      s q s" />" S-PREFIX? if q 2 + true true exit then
      b [char] / = if q 1+ else
         s q 1+ [: S-ATTR-STOP? ;] S-TO {: e:n :}
         s e S-SPACES {: k:n :}
         s k S-BYTE [char] = = if s k 1+ S-SPACES {: v:n :} s v S-VALUE-END else e then
      then
   again ;
: S-NAME ( str n -- str n ) {: s:str a:n :}
   s a [: S-NAME-STOP? ;] S-TO {: e:n :} s a e S-SLICE e ;
: S-RAW? ( str -- bool ) {: name:str :}
   name s" script" STR:=CI name s" style" STR:=CI or name s" xmp" STR:=CI or
   name s" iframe" STR:=CI or name s" noembed" STR:=CI or name s" noframes" STR:=CI or
   name s" plaintext" STR:=CI or ;
: S-RCDATA? ( str -- bool ) {: name:str :} name s" title" STR:=CI name s" textarea" STR:=CI or ;
\ Find the matching raw/RCDATA end tag, not a name prefix such as </scriptx>.
: S-RAW-END ( str n str -- n ) {: source:str i:n name:str :}
   name s" plaintext" STR:=CI if source STR:LEN exit then
   i begin
      {: at:n :} source at s" </" S-FIND {: p:n :}
      p source STR:LEN = if p exit then
      source p 2 + name S-PREFIX-CI? if
         source p 2 + name STR:LEN + S-BYTE S-NAME-STOP? if p exit then
      then
      p 2 +
   again ;
: S-END ( str n -- str n bool ) {: s:str i:n :}
   s i 2 + S-NAME {: name:str e:n :}
   s e S-ATTR-END {: next:n empty:bool complete:bool :}
   name next complete ;
: S-START ( str n -- str str n bool bool ) {: s:str i:n :}
   s i 1+ S-NAME {: name:str e:n :}
   s e S-ATTR-END {: next:n empty:bool complete:bool :}
   name s e next S-SLICE next empty complete ;
: S-TEXT ( str n n bool [ stream-event -- ] -- )
   {: s:str a:n b:n raw:bool emit :}
   a b < if s a b S-SLICE raw construct stream-event text emit execute then ;
: S-ELEMENT ( str n [ stream-event -- ] -- n ) {: s:str i:n emit :}
   s i S-START {: name:str attrs:str next:n empty:bool complete:bool :}
   complete 0= if s STR:LEN exit then
   name attrs empty construct stream-event start emit execute
   empty 0= if name S-RAW? name S-RCDATA? or if
      s next name S-RAW-END {: e:n :}
      s next e name S-RAW? emit S-TEXT e exit
   then then
   next ;
: S-MARKUP ( str n [ stream-event -- ] -- n ) {: s:str i:n emit :}
   s i s" <!--" S-PREFIX? if s i 4 + s" -->" S-PASS exit then
   s i 1+ S-BYTE {: b:n :}
   b [char] ! = b [char] ? = or if s i 2 + s" >" S-PASS exit then
   b [char] / = if s i 2 + S-BYTE S-LETTER? if
      s i S-END {: name:str next:n complete:bool :}
      complete if name construct stream-event end emit execute then next exit
   then then
   b S-LETTER? if s i emit S-ELEMENT exit then
   s i i 1+ false emit S-TEXT i 1+ ;
public
\ Lexical events, with comments/declarations skipped. A literal '<' that
\ does not begin a tag is text. Characters are emitted in source order.
: SCAN ( str [ stream-event -- ] -- ) {: s:str emit :}
   0 begin dup s STR:LEN < while
      {: i:n :} s i s" <" S-FIND {: p:n :}
      s i p false emit S-TEXT
      p s STR:LEN < if s p emit S-MARKUP else p then
   repeat drop ;
;package
