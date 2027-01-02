require src/lib/html-stream.f
require src/lib/html.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/arena.f
require src/lib/allocator.f

package HTML-STREAM-TEST
private
: ADD ( str ^VEC:vector<u8> -- ) VEC:APPEND ;
: SHOW ( HTML-STREAM:stream-event ^VEC:vector<u8> -- ) {: event:HTML-STREAM:stream-event v:^ :}
   event MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :}
         s" +" v ADD name v ADD s" |" v ADD attrs v ADD
         empty if s" !" v ADD then s" ;" v ADD ENDOF
      end OF {: name:str :} s" -" v ADD name v ADD s" ;" v ADD ENDOF
      text OF {: value:str raw:bool :} raw if s" R:" else s" T:" then v ADD value v ADD s" ;" v ADD ENDOF
   ;MATCH ;
: CHECK ( str str -- ) {: page:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: page [: v SHOW ;] HTML-STREAM:SCAN v VEC:BYTES expected T$= ;]
   [: v VEC:DELETE ;] finally ;
: CASES ( -- )
   s" tags, quoted > and / in unquoted values" T-LABEL
   s\" <P a=\"x>y\" b=/u/>z</P>" s\" +P| a=\"x>y\" b=/u/>;T:z;-P;" CHECK
   s" empty element, literal <, comments, declarations" T-LABEL
   s" <!doctype html><!--abc--><br/>x<1" s" +br|/>!;T:x;T:<;T:1;" CHECK
   s" raw tags ignore almost-matching ends; RCDATA stays identifiable" T-LABEL
   s" <script>a</scriptx><p></SCRIPT><textarea><b></textarea>" s" +script|>;R:a</scriptx><p>;-SCRIPT;+textarea|>;T:<b>;-textarea;" CHECK
   s" unterminated quoted tag is not published" T-LABEL
   s\" a<p a=\"x>" s" T:a;" CHECK
   s" unterminated comment is ignored" T-LABEL
   s" a<!--unfinished" s" T:a;" CHECK ;
  : MALFORMED ( -- )
   s" early or malformed comment closes do not swallow text" T-LABEL
   s" <!--><p>x" s" +p|>;T:x;" CHECK
   s" <!---><p>x" s" +p|>;T:x;" CHECK
   s" <!--a--!><p>x" s" +p|>;T:x;" CHECK
   s" opening comment hyphens cannot terminate malformed --!>" T-LABEL
   s" <p>A<!--!><meta charset=windows-1252>-->für" s" +p|>;T:A;T:für;" CHECK
   s" <p>A<!---!>hidden-->B" s" +p|>;T:A;T:B;" CHECK
   s" script escape ends can overlap the opening delimiter" T-LABEL
   s" <script><!--><script></script><p>PAY" s" +script|>;R:<!--><script>;-script;+p|>;T:PAY;" CHECK
   s" <script><!---><script></script><p>PAY" s" +script|>;R:<!---><script>;-script;+p|>;T:PAY;" CHECK
   s" escaped/double-escaped script keeps markup as script data" T-LABEL
   s" <script><!--<script></script><p>--></script>" s" +script|>;R:<!--<script></script><p>-->;-script;" CHECK
   s" truncated raw-text end tags without a delimiter remain literal" T-LABEL
   s" <textarea>x</textarea" s" +textarea|>;T:x</textarea;" CHECK
   s" <script>x</script" s" +script|>;R:x</script;" CHECK
   s" <style>x</style" s" +style|>;R:x</style;" CHECK
   s" invalid end tag opens are ignored as bogus comments" T-LABEL
   s" a</>b" s" T:a;T:b;" CHECK
   s" </1<p>x" s" T:x;" CHECK ;
: DECODE ( str bool str -- ) {: source:str attr:bool expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: source attr [: v VEC:APPEND ;] HTML-STREAM:TEXT v VEC:BYTES expected T$= ;]
   [: v VEC:DELETE ;] finally ;
: REFERENCES ( -- )
   s" named references: longest match, exact case, literal unknown" T-LABEL
   s" &amp; &notin; &notit; &CounterClockwiseContourIntegral; &AMP; &unknown; &" false
   s" & ∉ ¬it; ∳ & &unknown; &" DECODE
   s" legacy attribute ambiguity preserves characters" T-LABEL
   s" &notit; &amp=1 &amp;=2 &amp x" true s" &notit; &amp=1 &=2 & x" DECODE
   s" numeric references: bounds, control mapping, missing semicolon" T-LABEL
   s" &#65 &#x1F600; &#128; &#0; &#xD800; &#999999999999999999999; &#x;" false
   s" A 😀 € � � � &#x;" DECODE ;
 : TREE ( str str -- ) {: page:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: page [: v SHOW ;] HTML-STREAM:READ v VEC:BYTES expected T$= ;]
   [: v VEC:DELETE ;] finally ;
: REPAIR ( -- )
   s" implicit html and body; paragraph closed by div" T-LABEL
   s" <P>a<div>b</div>c" s" +html|;+body|;+p|>;T:a;-p;+div|>;T:b;-div;T:c;-body;-html;" TREE
   s" repeated list members and row/cell ends" T-LABEL
   s" <ul><li>a<li>b</ul>" s" +html|;+body|;+ul|>;+li|>;T:a;-li;+li|>;T:b;-li;-ul;-body;-html;" TREE
   s" <table><tr><td>a<td>b<tr><td>c</table>" s" +html|;+body|;+table|>;+tr|>;+td|>;T:a;-td;+td|>;T:b;-td;-tr;+tr|>;+td|>;T:c;-td;-tr;-table;-body;-html;" TREE
   s" implied head; an HTML void need not end in a slash" T-LABEL
   s" <meta charset=utf8><title>T</title> <p>x<br>y" s" +html|;+head|;+meta| charset=utf8>!;+title|>;T:T;-title;T: ;-head;+body|;+p|>;T:x;+br|>!;T:y;-p;-body;-html;" TREE
   s" decoded whitespace in head stays within head" T-LABEL
   s" <head>&#32;<meta charset=utf8></head><p>PAY"
   s" +html|;+head|>;T:&#32;;+meta| charset=utf8>!;-head;+body|;+p|>;T:PAY;-p;-body;-html;" TREE
   s" priority barrier prevents malformed outer close" T-LABEL
   s" <p><div>x</p>y</div>" s" +html|;+body|;+p|>;-p;+div|>;T:x;T:y;-div;-body;-html;" TREE
   s" raw and RCDATA after an explicit head cannot create a body in themselves" T-LABEL
   s" <head></head><script>x</script><body><table><tr><td>42</table>"
   s" +html|;+head|>;-head;+script|>;R:x;-script;+body|>;+table|>;+tr|>;+td|>;T:42;-td;-tr;-table;-body;-html;" TREE
   s" <head></head><title>x</title><p>42"
   s" +html|;+head|>;-head;+title|>;T:x;-title;+body|;+p|>;T:42;-p;-body;-html;" TREE
   s" a late head's ordinary text is visible, despite an earlier body" T-LABEL
   s" <body>A</body><head>B</head>" s" +html|;+body|>;T:A;-body;+head|>;-head;T:B;-html;" TREE
   s" misplaced root starts preserve legacy recovery of their matching ends" T-LABEL
   s" <p><html>x</html>y" s" +html|;+body|;+p|>;T:x;T:y;-p;-body;-html;" TREE
   s" <div><html/>x" s" +html|;+body|;+div|>;-div;T:x;-body;-html;" TREE
   \ html.spec.whatwg.org, 13.2.6.4.18 "in frameset" and 13.2.6.4.19 "after frameset".
   s" text straight in a frameset is dropped" T-LABEL
   s" <frameset>x" s" +html|;+frameset|>;-frameset;-html;" TREE
   s" <head></head><frameset> x<frame src=a>y</frameset>" s" +html|;+head|>;-head;+frameset|>;T: ;+frame| src=a>!;-frameset;-html;" TREE
   s" and so is text after it, its frameset in another or not, the page ended or not" T-LABEL
   s" <frameset><frameset>x</frameset>y</frameset> z</html>w" s" +html|;+frameset|>;+frameset|>;-frameset;-frameset;T: ;-html;" TREE
   s" text in an element there or in a body stays" T-LABEL
   s" <frameset></frameset><p>x" s" +html|;+frameset|>;-frameset;+body|;+p|>;T:x;-p;-body;-html;" TREE
   s" <frameset></frameset><body>x" s" +html|;+frameset|>;-frameset;+body|>;T:x;-body;-html;" TREE
   s" x<frameset>y</frameset>z" s" +html|;+body|;T:x;+frameset|>;T:y;-frameset;T:z;-body;-html;" TREE
   s" unknown mixed-case tags canonicalized and nested" T-LABEL
   s" <CUSTOM><Custom>x</cUSTOM>y</CUSTOM>" s" +html|;+body|;+custom|>;+custom|>;T:x;-custom;T:y;-custom;-body;-html;" TREE
   s" an empty or whitespace-only page remains empty" T-LABEL
   s"    " s" " TREE
   s" attribute lookup retains the first spelling and quoted value" T-LABEL
   s"  A='x>y' a=lost b=/x/ bare>" s" a" HTML-STREAM:ATTR TTRUE s" x>y" T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" b" HTML-STREAM:ATTR TTRUE s" /x/" T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" bare" HTML-STREAM:ATTR TTRUE s" " T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" nope" HTML-STREAM:ATTR TFALSE s" " T$= ;
\ Length-framed event receipt: punctuation and control-like delimiters in
\ generated names/attributes/text cannot make distinct events compare equal.
: BYTE+ ( n ^VEC:vector<u8> -- ) {: b:n v:^ :} b >U8 v VEC:PUSH c! ;
: FRAME$ ( str ^VEC:vector<u8> -- ) {: s:str v:^ :}
   8 0 do s STR:LEN i 8 * rshift $FF and v BYTE+ loop s v ADD ;
: F-START ( str str bool ^VEC:vector<u8> -- ) {: name:str attrs:str empty:bool v:^ :}
   1 v BYTE+ name v FRAME$ attrs v FRAME$ empty if 1 else 0 then v BYTE+ ;
: F-END ( str ^VEC:vector<u8> -- ) {: name:str v:^ :} 2 v BYTE+ name v FRAME$ ;
: F-TEXT ( str bool ^VEC:vector<u8> -- ) {: value:str raw:bool v:^ :}
   3 v BYTE+ value v FRAME$ raw if 1 else 0 then v BYTE+ ;
: FRAMED ( HTML-STREAM:stream-event ^VEC:vector<u8> -- ) {: event:HTML-STREAM:stream-event v:^ :}
   event MATCH HTML-STREAM:stream-event
      start OF v F-START ENDOF end OF v F-END ENDOF text OF v F-TEXT ENDOF
   ;MATCH ;
 : ID-CHECK ( ^HTML-STREAM:reader -- ) {: c:^ :}
   c HTML-STREAM:EVENT MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :} name HTML-STREAM:TAG-ID ENDOF
      end OF HTML-STREAM:TAG-ID ENDOF text OF 2drop 0 ENDOF
   ;MATCH c HTML-STREAM:EVENT-TAG-ID T= ;
: DRAIN ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   begin c HTML-STREAM:NEXT while c ID-CHECK c HTML-STREAM:EVENT v FRAMED repeat ;
: CURSOR ( str -- bool ) {: source:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   source HTML-STREAM:OPEN {: c:^ :}
   [: source [: expected FRAMED ;] HTML-STREAM:READ
      c actual DRAIN actual VEC:BYTES expected VEC:BYTES STR:= ;]
   [: c HTML-STREAM:CLOSE expected VEC:DELETE actual VEC:DELETE ;] finally ;
 : LOOK-CHECK ( ^HTML-STREAM:reader -- ) {: c:^ :}
   c HTML-STREAM:NEXT TTRUE c HTML-STREAM:DEPTH 0 T=
   c HTML-STREAM:NEXT TTRUE c HTML-STREAM:DEPTH 1 T=
   c HTML-STREAM:NEXT TTRUE c HTML-STREAM:DEPTH 2 T=
   c HTML-STREAM:NEXT TTRUE c HTML-STREAM:DEPTH 3 T=
   c HTML-STREAM:LOOK {: look:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: look a DRAIN c HTML-STREAM:SERIAL 4 T= ;] [: look HTML-STREAM:CLOSE ;] finally
   [: c b DRAIN a VEC:BYTES b VEC:BYTES T$= ;]
   [: a VEC:DELETE b VEC:DELETE ;] finally ;
: LOOKING ( -- )
   s" lookahead preserves its original cursor and active names" T-LABEL
   s" <CUSTOM><CUSTOM>x</CUSTOM></CUSTOM><br><span>y</span>" HTML-STREAM:OPEN {: c:^ :}
   [: c LOOK-CHECK ;] [: c HTML-STREAM:CLOSE ;] finally ;
\ A fork can close borrowed ancestors, open a same-named local element,
\ and fork again while its parent remains stationary.
: LOOK-CHAIN-FORK ( ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: first:^ a:^ b:^ :}
   6 0 do first HTML-STREAM:NEXT TTRUE loop
   first HTML-STREAM:LOOK HTML-STREAM:CLOSE
   first HTML-STREAM:LOOK {: second:^ :}
   [: second a DRAIN ;] [: second HTML-STREAM:CLOSE ;] finally
   first b DRAIN a VEC:BYTES b VEC:BYTES T$= ;
: LOOK-CHAIN-ON ( ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: original:^ a:^ b:^ :}
   5 0 do original HTML-STREAM:NEXT TTRUE loop
   original HTML-STREAM:LOOK {: first:^ :}
   [: first a b LOOK-CHAIN-FORK ;] [: first HTML-STREAM:CLOSE ;] finally
   original HTML-STREAM:SERIAL 5 T= ;
: LOOK-CHAIN ( -- )
   s" <OUTER><INNER><INNER>x</INNER></INNER><INNER><OUTER>y</OUTER></INNER></OUTER><p>end" HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: c a b LOOK-CHAIN-ON ;] [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
: LOOK-QUEUED ( -- )
   s" a copy read to its end leaves the ends its original has queued" T-LABEL
   s" <a><b>x" HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: c a b LOOK-CHAIN-FORK ;] [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
\ Repeated closes of the same borrowed name, then a new local occurrence.
: MANY-LOOK-ON ( ^VEC:vector<u8> -- ) {: page:^ :}
   1000 0 do s" <UNKNOWN>" page ADD loop s" x" page ADD
   1000 0 do s" </UNKNOWN>" page ADD loop s" <UNKNOWN>y</UNKNOWN>" page ADD
   page VEC:BYTES HTML-STREAM:OPEN {: c:^ :}
   [: 1002 0 do c HTML-STREAM:NEXT TTRUE loop ;] catch {: fault:n :}
   fault 0<> if c HTML-STREAM:CLOSE fault throw then
   c HTML-STREAM:LOOK {: look:^ :}
   [: begin look HTML-STREAM:NEXT while look ID-CHECK repeat
      look HTML-STREAM:SERIAL 2008 T= c HTML-STREAM:SERIAL 1002 T= ;]
   [: look HTML-STREAM:CLOSE c HTML-STREAM:CLOSE ;] finally ;
: MANY-LOOK ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   [: page MANY-LOOK-ON ;] [: page VEC:DELETE ;] finally ;
\ Resume starts at the same lexical table, with a saved ancestor path and
\ the same duplicate-root recovery state. Compare events and exact depths.
: DEPTH-DRAIN ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   begin c HTML-STREAM:NEXT while
      c HTML-STREAM:DEPTH v BYTE+ c HTML-STREAM:SERIAL v BYTE+ c HTML-STREAM:EVENT v FRAMED
   repeat ;
: SAVED-ANCESTOR ( n -- str ) {: i:n :}
   i 0= if s" html" exit then i 1 = if s" body" exit then s" outer" ;
: RESUME-ON ( str ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: source:str c:^ a:^ b:^ :}
   4 0 do c HTML-STREAM:NEXT TTRUE loop
   c HTML-STREAM:SITE {: pos:n phase:n discarded:n before:n :}
   source pos phase discarded before 3 ['] SAVED-ANCESTOR HTML-STREAM:RESUME {: resumed:^ :}
   c HTML-STREAM:DEPTH a BYTE+ c HTML-STREAM:SERIAL a BYTE+ c HTML-STREAM:EVENT a FRAMED c a DEPTH-DRAIN
   [: resumed b DEPTH-DRAIN ;] [: resumed HTML-STREAM:CLOSE ;] finally
   a VEC:BYTES b VEC:BYTES T$= ;
: RESUMING ( -- )
   s" <!--prefix--><OUTER><html><table><tr><td>z</td></tr></table></html></OUTER><p>end" {: source:str :}
   source HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: source c a b RESUME-ON ;] [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
\ An element passed by SEEK gives the events that reading through it gives
\ from its end on, with their depths and ordinals; a copy that passes it
\ leaves the reader it was made of where it stood.
: HERE+ ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   c HTML-STREAM:DEPTH v BYTE+ c HTML-STREAM:SERIAL v BYTE+ c HTML-STREAM:EVENT v FRAMED ;
: READ-THROUGH ( ^HTML-STREAM:reader ^VEC:vector<u8> -- n n n n ) {: c:^ v:^ :}
   c HTML-STREAM:DEPTH {: depth:n :}
   begin c HTML-STREAM:NEXT TTRUE c HTML-STREAM:DEPTH depth = until
   c HTML-STREAM:SITE c v HERE+ c v DEPTH-DRAIN ;
: PASS-ON ( ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: c:^ a:^ b:^ :}
   c HTML-STREAM:SERIAL {: serial:n :}
   c HTML-STREAM:LOOK {: look:^ :} [: look a READ-THROUGH ;] [: look HTML-STREAM:CLOSE ;] finally
   {: pos:n phase:n discarded:n before:n :}
   c HTML-STREAM:LOOK {: copy:^ :}
   [: copy pos phase discarded before HTML-STREAM:SEEK copy b DEPTH-DRAIN ;] [: copy HTML-STREAM:CLOSE ;] finally
   b VEC:BYTES a VEC:BYTES T$= c HTML-STREAM:SERIAL serial T=
   b 0 VEC:RESIZE c pos phase discarded before HTML-STREAM:SEEK c b DEPTH-DRAIN b VEC:BYTES a VEC:BYTES T$= ;
: HOLDS? ( HTML-STREAM:stream-event -- bool )
   MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :} empty 0= ENDOF end OF drop false ENDOF text OF 2drop false ENDOF
   ;MATCH ;
\ The page's event n, when it starts an element that has an end, and whether there is one.
: PASS-AT ( str n -- bool ) {: page:str n:n :}
   page HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: true n 0 ?do c HTML-STREAM:NEXT and loop
      dup if c HTML-STREAM:EVENT HOLDS? if c a b PASS-ON then then ;]
   [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
: PASS-EACH ( str -- ) {: page:str :} 1 begin page over PASS-AT while 1+ repeat 1 > TTRUE ;
: PASSING ( -- )
   s" tables in tables are passed as they are read" T-LABEL
   s" <p>a<table><tr><td>b<table><tr><td><b>c</table>d<table><td>e</table></td></tr></table>f<br>g" PASS-EACH
   s" a dl is passed to the start tag that ends it" T-LABEL
   s" <ul><li>a<dl><dt>b<dd><table><tr><td>c</table>d<li>e<dl>f<form>g</form>h</ul>i" PASS-EACH
   s" so is an element an outer end ends, misplaced roots in it" T-LABEL
   s" <div><OUTER><html><table><tr><td>x<html></div></html>y</OUTER>z</html>w" PASS-EACH
   s" and one with raw text, one text ends and those the page's end ends" T-LABEL
   s" <head><title>t&amp;</title><script>s<b></script> u<table><td>v<textarea><i>" PASS-EACH
   s" and a frameset with text in it and after it" T-LABEL
   s" <frameset>a<frameset>b</frameset>c<noframes>d</noframes></frameset>e<p>f" PASS-EACH ;
 : DECODED-SOURCE ( str str str -- ) {: original:str label:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: original label v HTML-STREAM:SOURCE expected T$= ;] [: v VEC:DELETE ;] finally ;
: ENCODINGS ( -- )
   s" served legacy label and BOM override meta" T-LABEL
   s\" <meta charset=windows-1252><p>\xF8" s" windows-1250" s" <meta charset=windows-1252><p>ř" DECODED-SOURCE
   s\" \xEF\xBB\xBF<p>ř" s" windows-1252" s" <p>ř" DECODED-SOURCE
   s" real meta outranks a raw-text lookalike" T-LABEL
   s\" <title><meta charset=windows-1252></title><meta charset=windows-1250><p>\xF8" s" "
   s" <title><meta charset=windows-1252></title><meta charset=windows-1250><p>ř" DECODED-SOURCE
   s" one decoded BOM is consumed by the markup reader; further BOMs remain" T-LABEL
   s\" \xEF\xBB\xBF\xEF\xBB\xBF<p>X" s" " s" <p>X" DECODED-SOURCE
   s\" \xEF\xBB\xBF\xEF\xBB\xBF\xEF\xBB\xBF<p>X" s" " s\" \xEF\xBB\xBF<p>X" DECODED-SOURCE
   s\" \xFF\xFE\xFF\xFE<\x00p\x00>\x00X\x00" s" " s" <p>X" DECODED-SOURCE
   s" UTF-8 input can be borrowed without allocating a decoded copy" T-LABEL
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" <p>Привіт 🌍" {: original:str :}
   [: original s" " v HTML-STREAM:SOURCE STR:DATA original STR:DATA = TTRUE v VEC:COUNT 0 T= ;]
   [: v VEC:DELETE ;] finally ;
: P-NAME ( ^VEC:vector<u8> -- ) {: v:^ :}
   v 0 VEC:RESIZE 1 32 PROP:BETWEEN 0 ?do
      52 PROP:RND% dup 26 >= if 26 - 97 + else 65 + then v BYTE+
   loop s" -x" v ADD ;
: P-SPACE ( ^VEC:vector<u8> -- ) {: v:^ :}
   1 4 PROP:BETWEEN 0 ?do
      3 PROP:RND% case 0 of 32 v BYTE+ endof 1 of 9 v BYTE+ endof 2 of 10 v BYTE+ endof endcase
   loop ;
: P-TEXT ( ^VEC:vector<u8> -- ) {: v:^ :}
   v 0 VEC:RESIZE
   1 32 PROP:BETWEEN 0 ?do
      6 PROP:RND% case
        0 of s" Привіт" v ADD endof 1 of s" 你好" v ADD endof 2 of s" 🌍" v ADD endof
        3 of s" |;+:!" v ADD endof 4 of s" &amp;" v ADD endof 5 of s" one two " v ADD endof
      endcase
   loop ;
: P-ATTRS ( ^VEC:vector<u8> -- ) {: v:^ :}
   v 0 VEC:RESIZE v P-SPACE s" title=" v ADD
   2 PROP:RND% 0<> if s" 'a|;!<b>🌍'" else s\" \"x > y &amp;\"" then v ADD
   v P-SPACE s" data-x=/path/a" v ADD v P-SPACE s" disabled" v ADD ;
: P-ELEMENT ( ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: page:^ expected:^ name:^ attrs:^ body:^ :}
   name P-NAME attrs P-ATTRS body P-TEXT
   s" <" page ADD name VEC:BYTES page ADD
   3 PROP:RND% {: mode:n :}
   attrs VEC:BYTES page ADD
   mode 0= if s" />" attrs ADD s" />" page ADD else s" >" attrs ADD s" >" page ADD then
   name VEC:BYTES attrs VEC:BYTES mode 0= expected F-START
   mode 0<> if
      body VEC:BYTES page ADD body VEC:BYTES false expected F-TEXT
      s" </" page ADD name VEC:BYTES page ADD s" >" page ADD
      name VEC:BYTES expected F-END
   then ;
: P-SUFFIX ( ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: page:^ expected:^ :}
   6 PROP:RND% case
      0 of s" <!--unfinished" page ADD endof
      1 of s\" <P x='lost" page ADD endof
      2 of s" </>" page ADD endof
      3 of s" <textarea>x</textare" page ADD
         s" textarea" s" >" false expected F-START
         s" x</textare" false expected F-TEXT endof
      4 of s" <script>z</script" page ADD
         s" script" s" >" false expected F-START
         s" z</script" true expected F-TEXT endof
      5 of s" </1unknown>" page ADD endof
   endcase ;
: P-RUN ( ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: page:^ expected:^ actual:^ name:^ attrs:^ body:^ :}
   0 64 PROP:BETWEEN 0 ?do
      4 PROP:RND% case
         0 of page expected name attrs body P-ELEMENT endof
         1 of s" <!-- <p> -->" page ADD endof
         2 of s" <script>1</scriptx>2</SCRIPT>" page ADD
            s" script" s" >" false expected F-START
            s" 1</scriptx>2" true expected F-TEXT
            s" SCRIPT" expected F-END endof
         3 of s" <textarea>&x;<p></textarea>" page ADD
            s" textarea" s" >" false expected F-START
            s" &x;<p>" false expected F-TEXT
            s" textarea" expected F-END endof
      endcase
   loop page expected P-SUFFIX
   page VEC:BYTES [: actual FRAMED ;] HTML-STREAM:SCAN
   actual VEC:BYTES expected VEC:BYTES STR:= page VEC:BYTES CURSOR and ;
\ A token can exceed any fixed scratch size; no truncation or arbitrary cap.
: LONG-TOKEN ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   [: s" <x q='" page ADD
      262144 0 ?do 97 page BYTE+ loop s" '>" page ADD
      s" x" page VEC:BYTES 2 262150 STR:SLICE false expected F-START
      page VEC:BYTES [: actual FRAMED ;] HTML-STREAM:SCAN
      expected VEC:BYTES actual VEC:BYTES T$= ;]
   [: page VEC:DELETE expected VEC:DELETE actual VEC:DELETE ;] finally ;
\ A room rejection may happen on any allocation of a cursor, name, queue,
\ lookahead or resume. After unwinding, the old room is available again.
: LIMITED-LOOK ( ^HTML-STREAM:reader -- ) {: current:^ :}
   current HTML-STREAM:LOOK {: look:^ :}
   [: begin look HTML-STREAM:NEXT while repeat ;] [: look HTML-STREAM:CLOSE ;] finally ;
: LIMITED-DRAIN ( ^HTML-STREAM:reader -- ) {: current:^ :}
   begin current HTML-STREAM:NEXT while
      current HTML-STREAM:SERIAL 7 = if current LIMITED-LOOK then
   repeat ;
: LIMITED-CURSOR ( ^ALLOC:allocator -- ) {: al:^ :}
   s" <ONE><TWO><THREE><FOUR><FIVE><SIX><SEVEN><EIGHT><NINE>x</ONE><TEN/><TEN>y</TEN>" al HTML-STREAM:OPEN-WITH {: c:^ :}
   [: c LIMITED-DRAIN ;] [: c HTML-STREAM:CLOSE ;] finally ;
: LIMITED-RESUME ( ^ALLOC:allocator -- ) {: al:^ :}
   s" <html><body><outer><table>x</table></outer></body></html>" {: source:str :}
   source 19 3 0 3 3 ['] SAVED-ANCESTOR al HTML-STREAM:RESUME-WITH {: c:^ :}
   [: c LIMITED-DRAIN ;] [: c HTML-STREAM:CLOSE ;] finally ;
: LIMITED-ON ( ^ARENA:arena n bool -- ) {: a:^ room:n resume:bool :}
   a ARENA:ALLOCATOR [type] ALLOC:allocator ALLOC:NEW {: al:^ :}
   a al ARENA:ACCOUNTED-HEAP
   a ARENA:PEAK {: baseline:n :}
   a baseline room + ARENA:LIMIT!
   [: resume if al LIMITED-RESUME else al LIMITED-CURSOR then ;] catch {: fault:n :}
   fault 0= fault ARENA:E-LIMIT = or TTRUE
   \ This allocation fits only if all prior accounted bytes were freed.
   a baseline 17 + ARENA:LIMIT!
   al 1 ALLOC:BYTES drop al swap ALLOC:FREE ;
: LIMITED-CASE ( n bool -- ) {: room:n resume:bool :}
   ARENA:NEW {: a:^ :}
   [: a room resume LIMITED-ON ;] [: a ARENA:RELEASE ;] finally ;
: LIMITED ( -- )
   s" every partial cursor, fork and resume allocation unwinds with the existing room" T-LABEL
   160 0 do i 64 * false LIMITED-CASE i 64 * true LIMITED-CASE loop ;
\ Reads the page to its text, with room left for eight of the ends after it.
: ENDS-ON ( ^ARENA:arena str -- ) {: a:^ page:str :}
   a ARENA:ALLOCATOR [type] ALLOC:allocator ALLOC:NEW {: al:^ :}
   a al ARENA:ACCOUNTED-HEAP
   page al HTML-STREAM:OPEN-WITH {: c:^ :}
   [: 503 0 do c HTML-STREAM:NEXT TTRUE loop
      a a ARENA:PEAK 1024 + ARENA:LIMIT!
      502 0 do c HTML-STREAM:NEXT TTRUE loop c HTML-STREAM:NEXT 0= TTRUE ;]
   [: c HTML-STREAM:CLOSE ;] finally ;
: ENDS-CASE ( ^VEC:vector<u8> str -- ) {: page:^ last:str :}
   page 0 VEC:RESIZE s" <div>" page ADD 499 0 do s" <b>" page ADD loop s" x" page ADD last page ADD
   ARENA:NEW {: a:^ :}
   [: a page VEC:BYTES ENDS-ON ;] [: a ARENA:RELEASE ;] finally ;
: ENDS-TOLD ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   [: s" the ends the page's end brings are told one at a time" T-LABEL page s" " ENDS-CASE
      s" and those one end tag brings" T-LABEL page s" </div>" ENDS-CASE ;]
   [: page VEC:DELETE ;] finally ;
TYPED-VARIABLE CONFIG PROP:config
: PROPERTY ( -- bool )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: name:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: attrs:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   [: page expected actual name attrs body P-RUN ;]
   [: page VEC:DELETE expected VEC:DELETE actual VEC:DELETE name VEC:DELETE attrs VEC:DELETE body VEC:DELETE ;] finally ;

\ ---- drawn pages against HTML:OPEN's tree --------------------------------

\ A page is written as its elements' starts, with their attributes, its texts
\ and its elements' ends in document order. The marks are bytes no drawn page's
\ text holds, so texts between two tags join.
: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;
TYPED-VARIABLE PAGE ^VEC:vector<u8>
TYPED-VARIABLE WANT ^VEC:vector<u8>
TYPED-VARIABLE GOT ^VEC:vector<u8>
\ The page's text in UTF-8, and an attribute's value.
TYPED-VARIABLE SOURCED ^VEC:vector<u8>
TYPED-VARIABLE VALUE ^VEC:vector<u8>
FRESH PAGE !  FRESH WANT !  FRESH GOT !  FRESH SOURCED !  FRESH VALUE !

: PAGE$ ( -- str ) PAGE @ VEC:BYTES ;

\ The attributes drawn pages write, looked up by name in every element.
: ATTRIBUTES$ ( -- str )
   s" id href charset content http-equiv name checked class disabled" ;

\ A boolean attribute without a value has its name as its value in the tree
\ and none in an event: both are written empty.
: ATTRIBUTE+ ( str str ^VEC:vector<u8> -- )
   {: name:str value:str v:^ :}
   s\" \x03" v ADD name v ADD s\" \x04" v ADD
   value name STR:= 0= if value v ADD then ;

\ The start of an element; the quotation looks an attribute up.
: START+ ( str ^VEC:vector<u8> [ str -- str bool ] -- )
   {: name:str v:^ find :}
   s\" \x01" v ADD name v ADD
   ATTRIBUTES$ 32 [:
      dup find execute if v ATTRIBUTE+ else 2drop then
   ;] STR:EACH-SPLIT
   s\" \x05" v ADD ;

: END+ ( str ^VEC:vector<u8> -- )
   {: name:str v:^ :}
   s\" \x02" v ADD name v ADD s\" \x05" v ADD ;

\ The node, a text or an element with the elements and texts in it.
: NODE+ ( HTML:node -- )
   {: x:HTML:node :}
   x HTML:NAME$ {: name:str :}
   name STR:LEN 0= if x WANT @ HTML:TEXT exit then
   name WANT @ [: x swap HTML:ATTR$ ;] START+
   x s" *|text()" [: RECURSE ;] HTML:EACH
   name WANT @ END+ ;

: WALK ( HTML:document -- )
   {: d:HTML:document :}
   [: d HTML:ROOT s" *|text()" [: NODE+ ;] HTML:EACH ;]
   [: d HTML:DELETE ;] finally ;

\ OPEN's code for the page, and the walk of its tree.
: OPENED ( -- n )
   WANT @ 0 VEC:RESIZE
   [: PAGE$ s" " HTML:OPEN WALK ;] catch ;

: VALUE$ ( str str -- str bool )
   HTML-STREAM:ATTR {: raw:str has:bool :}
   VALUE @ 0 VEC:RESIZE
   raw true [: VALUE @ ADD ;] HTML-STREAM:TEXT
   VALUE @ VEC:BYTES has ;

: EVENT+ ( HTML-STREAM:stream-event -- )
   MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :}
         name GOT @ [: attrs swap VALUE$ ;] START+
         empty if name GOT @ END+ then ENDOF
      end OF GOT @ END+ ENDOF
      text OF {: value:str raw:bool :}
         raw if value GOT @ ADD else
            value false [: GOT @ ADD ;] HTML-STREAM:TEXT
         then ENDOF
   ;MATCH ;

: STEPPED ( str -- )
   HTML-STREAM:OPEN {: c:^ :}
   [: begin c HTML-STREAM:NEXT while c HTML-STREAM:EVENT EVENT+ repeat ;]
   [: c HTML-STREAM:CLOSE ;] finally ;

\ The reader's code for the page, and its events.
: READ ( -- n )
   GOT @ 0 VEC:RESIZE
   [: PAGE$ s" " SOURCED @ HTML-STREAM:SOURCE STEPPED ;] catch ;

\ No carriage return, which the tree holds as a line feed, and no frameset,
\ whose own text the tree holds and a browser drops, is drawn.
: TAGS ( n -- str )
   case
      0 of s" <p>" endof
      1 of s" </p>" endof
      2 of s" <b class='x &amp; y' ID=q>" endof
      3 of s" </b>" endof
      4 of s" <table><tr><td>" endof
      5 of s" <td>" endof
      6 of s" </table>" endof
      7 of s" <ul><li>" endof
      8 of s" <li>" endof
      9 of s" </ul>" endof
      10 of s\" <a href=\"?a>b&copy=1\">" endof
      11 of s" </a>" endof
      12 of s" <input checked disabled=no class>" endof
      13 of s" <br/>" endof
      14 of s" <div/>" endof
      15 of s" <title>t &lt; <b></title>" endof
      16 of s" <script>if (a<b) '</b>' <!-- <script> </script> --></script>" endof
      17 of s" <style>a>b{}" endof
      18 of s" </style>" endof
      19 of s" <html id=h>" endof
      20 of s" <head>" endof
      21 of s" </head>" endof
      22 of s" <body class=c>" endof
      23 of s" </body>" endof
      24 of s" </html>" endof
      25 of s" <textarea>&amp;<p></textarea>" endof
      26 of s" <svg><path/></svg>" endof
      27 of s" <plaintext>" endof
      28 of s" <a id=1 id=2 href>" endof
      s" <option>o" swap
   endcase ;

: TEXTS ( n -- str )
   case
      0 of s" a" endof
      1 of s"  " endof
      2 of s\" \n" endof
      3 of s" &amp;" endof
      4 of s" &eacute" endof
      5 of s" &#233;" endof
      6 of s" &#x20AC" endof
      7 of s" &notit;&" endof
      8 of s" <" endof
      9 of s" </" endof
      10 of s" </>" endof
      11 of s" <!-- a -- <p> -->" endof
      12 of s" <!-->" endof
      13 of s" <!DOCTYPE html>" endof
      14 of s" <!x>" endof
      15 of s" <?xml version='1.0'?>" endof
      16 of s" <p class='" endof
      17 of s" >" endof
      18 of s" <meta name=charset>" endof
      s" '" swap
   endcase ;

\ Characters of UTF-8, windows-1250 and -1252, Shift_JIS, Big5 and
\ ISO-2022-JP, and bytes a page or an encoding refuses.
: CHARACTERS ( n -- str )
   case
      0 of s\" \xC3\xA9" endof
      1 of s\" \xE6\x97\xA5" endof
      2 of s\" \xF0\x9F\x98\x80" endof
      3 of s\" \xF8" endof
      4 of s\" \xC2\xA0" endof
      5 of s\" \x93\xFA" endof
      6 of s\" \xA4\x40" endof
      7 of s\" \x1B$B\x46\x7C\x1B(B" endof
      8 of s\" \xEF\xBF\xBF" endof
      9 of s\" \xEF\xBB\xBF" endof
      10 of s\" \xFF" endof
      11 of s\" \x01" endof
      s\" \x81" swap
   endcase ;

: METAS ( n -- str )
   case
      0 of s" <meta charset=windows-1250>" endof
      1 of s" <meta charset=windows-1252>" endof
      2 of s" <META charset='UTF-8'/>" endof
      3 of s" <meta charset=shift_jis>" endof
      4 of s" <meta charset=iso-2022-jp>" endof
      5 of s" <meta charset=utf-16le>" endof
      6 of s" <meta charset=x-user-defined>" endof
      7 of s" <meta charset=none content='text/html; charset=big5' http-equiv=content-type>" endof
      8 of s" <meta charset=iso-2022-kr>" endof
      9 of s" <title><meta charset=big5></title><metadata charset=big5>" endof
      10 of s" <?xml version='1.0' encoding='windows-1250'?>" endof
      s" <meta name=a content=b>" swap
   endcase ;

\ Blanks that put what follows past the bytes the prescan reads.
: PADDING ( -- ) 1024 0 ?do s"  " PAGE @ ADD loop ;

: DRAW-FRAGMENT ( -- )
   16 PROP:RND%
   case
      0 of 12 PROP:RND% METAS PAGE @ ADD endof
      1 of PADDING endof
      2 of 13 PROP:RND% CHARACTERS PAGE @ ADD endof
      3 of 13 PROP:RND% CHARACTERS PAGE @ ADD endof
      dup 9 < if 20 PROP:RND% TEXTS else 30 PROP:RND% TAGS then PAGE @ ADD
   endcase ;

\ Every page ends by closing a tag left open, in its quotes or not: the tree may
\ show a trace of a tag the page ends in, which gives no event. So no page is
\ two byte-order marks alone, of which the tree keeps one.
: FINISH ( -- ) s" '>'>" PAGE @ ADD ;

: PAGE-AGREES? ( -- bool )
   PAGE @ 0 VEC:RESIZE
   begin 24 PROP:MORE? while DRAW-FRAGMENT repeat FINISH
   PAGE$ PROP:NOTE
   READ {: code:n :} code OPENED s" code" PROP:AGREE
   code 0= if GOT @ VEC:BYTES WANT @ VEC:BYTES s" events" PROP:AGREE$ then
   true ;

: DRAWN-PAGES ( -- )
   4000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" a drawn page's events are a walk of HTML:OPEN's tree" T-LABEL
   CONFIG [: PAGE-AGREES? ;] PROP:CHECK TTRUE ;

public
: RUN ( -- )
   T-RESET CASES MALFORMED REFERENCES REPAIR LOOKING LOOK-CHAIN LOOK-QUEUED MANY-LOOK RESUMING PASSING ENCODINGS LONG-TOKEN LIMITED ENDS-TOLD
   2000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" lexical events of generated concatenated independent tokens" T-LABEL
   CONFIG [: PROPERTY ;] PROP:CHECK TTRUE
   DRAWN-PAGES T-REPORT ;
;package
HTML-STREAM-TEST:RUN
