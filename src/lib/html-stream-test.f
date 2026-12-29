require src/lib/html-stream.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f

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
   s" priority barrier prevents malformed outer close" T-LABEL
   s" <p><div>x</p>y</div>" s" +html|;+body|;+p|>;-p;+div|>;T:x;T:y;-div;-body;-html;" TREE
   s" unknown mixed-case tags canonicalized and nested" T-LABEL
   s" <CUSTOM><Custom>x</cUSTOM>y</CUSTOM>" s" +html|;+body|;+custom|>;+custom|>;T:x;-custom;T:y;-custom;-body;-html;" TREE
   s" an empty or whitespace-only page remains empty" T-LABEL
   s"    " s" " TREE
   s" attribute lookup retains the first spelling and quoted value" T-LABEL
   s"  A='x>y' a=lost b=/x/ bare>" s" a" HTML-STREAM:ATTR TTRUE s" x>y" T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" b" HTML-STREAM:ATTR TTRUE s" /x/" T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" bare" HTML-STREAM:ATTR TTRUE s" " T$=
   s"  A='x>y' a=lost b=/x/ bare>" s" nope" HTML-STREAM:ATTR TFALSE s" " T$= ;
 : DRAIN ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   begin c HTML-STREAM:NEXT while c HTML-STREAM:EVENT v SHOW repeat ;
: CURSOR ( str -- bool ) {: source:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   source HTML-STREAM:OPEN {: c:^ :}
   [: source [: expected SHOW ;] HTML-STREAM:READ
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
   s" UTF-8 input can be borrowed without allocating a decoded copy" T-LABEL
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" <p>Привіт 🌍" {: original:str :}
   [: original s" " v HTML-STREAM:SOURCE STR:DATA original STR:DATA = TTRUE v VEC:COUNT 0 T= ;]
   [: v VEC:DELETE ;] finally ;
TYPED-VARIABLE CONFIG PROP:config
: PROPERTY ( -- bool )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   [: 0 64 PROP:BETWEEN 0 ?do
         5 PROP:RND% case
            0 of s" <p/>" page ADD s" +p|/>!;" expected ADD endof
            1 of s\" <a x='<>/' >" page ADD s\" +a| x='<>/' >;" expected ADD endof
            2 of s" <script>1</scriptx>2</SCRIPT>" page ADD s" +script|>;R:1</scriptx>2;-SCRIPT;" expected ADD endof
            3 of s" <!-- <p> -->" page ADD endof
            4 of s" <textarea>&x;<p></textarea>" page ADD s" +textarea|>;T:&x;<p>;-textarea;" expected ADD endof
         endcase
      loop
      page VEC:BYTES [: actual SHOW ;] HTML-STREAM:SCAN
      actual VEC:BYTES expected VEC:BYTES STR:= page VEC:BYTES CURSOR and ;]
   [: page VEC:DELETE expected VEC:DELETE actual VEC:DELETE ;] finally ;
public
: RUN ( -- )
   T-RESET CASES MALFORMED REFERENCES REPAIR LOOKING ENCODINGS
   2000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" lexical events of generated concatenated independent tokens" T-LABEL
   CONFIG [: PROPERTY ;] PROP:CHECK TTRUE T-REPORT ;
;package
HTML-STREAM-TEST:RUN
