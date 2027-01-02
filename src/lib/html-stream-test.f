require src/lib/html-stream.f
require src/lib/html.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/fmt.f
require src/lib/perf.f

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
\ The events of a page below its body, written as tags and texts.
: BRIEF ( HTML-STREAM:stream-event ^VEC:vector<u8> -- ) {: event:HTML-STREAM:stream-event v:^ :}
   event MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :}
         s" <" v ADD name v ADD attrs STR:LEN 0= if s" >" else attrs then v ADD ENDOF
      end OF {: name:str :} s" </" v ADD name v ADD s" >" v ADD ENDOF
      text OF {: value:str raw:bool :} value v ADD ENDOF
   ;MATCH ;
: IN-BODY ( str -- str ) {: events:str :}
   s" <html><body>" STR:LEN {: head:n :}
   events head events STR:LEN head - s" </html>" STR:LEN - STR:SLICE ;
: FORMATTED ( str str -- ) {: page:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: page [: v BRIEF ;] HTML-STREAM:READ v VEC:BYTES IN-BODY expected T$= ;]
   [: v VEC:DELETE ;] finally ;
: FORMATTING ( -- )
   s" a formatting element goes on over the blocks in it" T-LABEL
   s" <b><p>x</p></b>y" s" <b><p>x</p></b>y</body>" FORMATTED
   s" <i><p>x</p></i>y" s" <i><p>x</p></i>y</body>" FORMATTED
   s" <u><p>x</p></u>y" s" <u><p>x</p></u>y</body>" FORMATTED
   s" <small><p>x</p></small>y" s" <small><p>x</p></small>y</body>" FORMATTED
   s" <div><b><p>x</p></b>y</div>" s" <div><b><p>x</p></b>y</div></body>" FORMATTED
   s" <table><tr><td><b><p>x</p></b>y</table>" s" <table><tr><td><b><p>x</p></b>y</td></tr></table></body>" FORMATTED
   s" <ul><li><b><p>x</p></b>y</ul>" s" <ul><li><b><p>x</p></b>y</li></ul></body>" FORMATTED
   s" <b><i><p>one<p>two</i></b><p>three" s" <b><i><p>one</p><p>two</i></b></p><p>three</p></body>" FORMATTED
   s" <b><center>x</center></b>y" s" <b><center>x</center></b>y</body>" FORMATTED
   s" <a href=u><table><tr><td>x</table></a>y" s" <a href=u><table><tr><td>x</td></tr></table></a>y</body>" FORMATTED
   s" <a href=u><div>x</div></a>y" s" <a href=u><div>x</div></a>y</body>" FORMATTED
   s" its end tag leaves the block open" T-LABEL
   s" <b>x<p>y</b>z" s" <b>x<p>y</b>z</p></body>" FORMATTED
   s" <strong>x<p>y</strong>z" s" <strong>x<p>y</strong>z</p></body>" FORMATTED
   s" <a href=u>x<p>y</a>z" s" <a href=u>x<p>y</a>z</p></body>" FORMATTED
   s" <h1><b>x<p>y</b></h1>z" s" <h1><b>x</h1><p>y</b>z</p></body>" FORMATTED
   s" it outlives the block it began in" T-LABEL
   s" <p><b>x<p>y" s" <p><b>x</p><p>y</p></body></b>" FORMATTED
   s" <p><b>x</p>y" s" <p><b>x</p>y</body></b>" FORMATTED
   s" <ul><li><strong>x<li>y</ul>" s" <ul><li><strong>x</li><li>y</li></ul></body></strong>" FORMATTED
   s" but not the cell" T-LABEL
   s" <table><tr><td><strong>x<td>y</table>" s" <table><tr><td><strong>x</strong></td><td>y</td></tr></table></body>" FORMATTED
   s" those begun in it go on after its end tag" T-LABEL
   s" <p><b>x<i>y</b>z</i>w" s" <p><b>x<i>y</b>z</i>w</p></body>" FORMATTED
   s" an ordinary element ends with it, and ends those in it" T-LABEL
   s" <b>x<span>y</b>z</span>w" s" <b>x<span>y</span></b>zw</body>" FORMATTED
   s" <b><span>x<i>y</span>z</b>w" s" <b><span>x<i>y</span>z</b>w</body></i>" FORMATTED
   s" <b><Word id=1>x<p>y</word>z" s" <b><word id=1>x<p>y</p></word>z</body></b>" FORMATTED
   s" a second link ends the first, in a table too" T-LABEL
   s" <a id=1>x<a id=2>y" s" <a id=1>x</a><a id=2>y</body></a>" FORMATTED
   s" <a id=1>x<table><a id=2>y</table>z" s" <a id=1>x<table><a id=2>y</a></table>z</body></a>" FORMATTED
   s" one with no text is told all the same" T-LABEL
   s" x<a name=top></a><p>y" s" x<a name=top></a><p>y</p></body>" FORMATTED
   s" <p><a name=top></p>" s" <p><a name=top></p></body></a>" FORMATTED
   s" one begun straight in a table goes on behind it" T-LABEL
   s" <table><b> <tr> <td>x</table>y" s" <table><b> <tr> <td>x</td></tr></table>y</body></b>" FORMATTED
   s" of four alike, whatever their attributes' order, the oldest ends with its block" T-LABEL
   s" <b id=1 class=a&amp;b><b class='a&b' id=1><b id=1 class=a&b><b id=1 id=2 class=a&b>x<p>y" s" <b id=1 class=a&amp;b><b class='a&b' id=1><b id=1 class=a&b><b id=1 id=2 class=a&b>x<p>y</p></b></body></b></b></b>" FORMATTED
   s" <b id=x&#65;y><b id=xAy><b id=xAy><b id=xAy>x" s" <b id=x&#65;y><b id=xAy><b id=xAy><b id=xAy>x</b></body></b></b></b>" FORMATTED
   s" an anchor before the body stands in it" T-LABEL
   s" <a name=top></a><p>hi" s" +html|;+body|;+a| name=top>;-a;+p|>;T:hi;-p;-body;-html;" TREE
   s" <a name=top></a>" s" +html|;+body|;+a| name=top>;-a;-body;-html;" TREE
   s" <head><a name=top></a><title>t</title></head>"
   s" +html|;+head|>;+title|>;T:t;-title;-head;+body|;+a| name=top>;-a;-body;-html;" TREE
   s" an object ends those begun in it" T-LABEL
   s" <object><i>x</object>y" s" <object><i>x</i></object>y</body>" FORMATTED
   s" one that the cell's end closes is as one with an end tag: the standard has y bold, and z not italic" T-LABEL
   s" <table><tr><td><b><object>x</td></tr></table>y" s" <table><tr><td><b><object>x</object></b></td></tr></table>y</body>" FORMATTED
   s" <p><i>x</p><table><tr><td><object>y</td></tr></table>z" s" <p><i>x</p><table><tr><td><object>y</object></td></tr></table>z</body></i>" FORMATTED
   s" one begun in a select goes on behind it" T-LABEL
   s" <select><b>x</select>y" s" <select><b>x</select>y</body></b>" FORMATTED
   s" that it is written empty means nothing" T-LABEL
   s" <b/>x" s" <b/>x</body></b>" FORMATTED ;
\ A page's events with their depths and serials, and a start with its marker last.
: TOLD+ ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   c HTML-STREAM:EVENT v BRIEF s"  " v ADD c HTML-STREAM:DEPTH FMT:INT$ v ADD s"  " v ADD c HTML-STREAM:SERIAL FMT:INT$ v ADD
   c HTML-STREAM:EVENT MATCH HTML-STREAM:stream-event
      start OF 2drop drop s"  " v ADD c HTML-STREAM:MARKER FMT:INT$ v ADD ENDOF end OF drop ENDOF text OF 2drop ENDOF
   ;MATCH s" ; " v ADD ;
: TOLD ( str str -- ) {: page:str expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :} page HTML-STREAM:OPEN {: c:^ :}
   [: begin c HTML-STREAM:NEXT while c v TOLD+ repeat v VEC:BYTES expected T$= ;]
   [: c HTML-STREAM:CLOSE v VEC:DELETE ;] finally ;
: RANGES ( -- )
   s" a b whose block ended does not hold in a cell, and holds again behind the table" T-LABEL
   s" <p><b>T</p><table><tr><td>x</table>y"
   s" <html> 0 1 1; <body> 1 2 2; <p> 2 3 3; <b> 3 4 4; T 3 5; </p> 2 3; <table> 2 7 7; <tr> 3 8 8; <td> 4 9 4; x 5 10; </td> 4 9; </tr> 3 8; </table> 2 7; y 2 14; </body> 1 2; </b> 1 4; </html> 0 1; " TOLD
   s" an older b that ends before a newer one: of four alike the first goes with its block" T-LABEL
   s" <p><b>1<b>2<b>3<b>4</p>5"
   s" <html> 0 1 1; <body> 1 2 2; <p> 2 3 3; <b> 3 4 4; 1 3 5; <b> 3 6 6; 2 3 7; <b> 3 8 8; 3 3 9; <b> 3 10 10; 4 3 11; </b> 3 4; </p> 2 3; 5 2 14; </body> 1 2; </b> 1 10; </b> 1 8; </b> 1 6; </html> 0 1; " TOLD
   s" a link not closed goes on over the next block: one start and one end" T-LABEL
   s" <p><a href=u>x<p>y</a>z"
   s" <html> 0 1 1; <body> 1 2 2; <p> 2 3 3; <a href=u> 3 4 4; x 3 5; </p> 2 3; <p> 2 7 7; y 3 8; </a> 3 4; z 3 10; </p> 2 7; </body> 1 2; </html> 0 1; " TOLD
   s" a template shuts out a b whose block ended, and ends those begun in it" T-LABEL
   s" <p><b>1</p><template>2<i>3</template>4"
   s" <html> 0 1 1; <body> 1 2 2; <p> 2 3 3; <b> 3 4 4; 1 3 5; </p> 2 3; <template> 2 7 4; 2 3 8; <i> 3 9 9; 3 3 10; </i> 3 9; </template> 2 7; 4 2 13; </body> 1 2; </b> 1 4; </html> 0 1; " TOLD
   s" a br's end tag brings a b back as its start does: the cell shuts none out" T-LABEL
   s" <!DOCTYPE html><p><b>1</p></br><table><tr><td>2"
   s" <html> 0 1 1; <body> 1 2 2; <p> 2 3 3; <b> 3 4 4; 1 3 5; </p> 2 3; <table> 2 7 7; <tr> 3 8 8; <td> 4 9 9; 2 5 10; </td> 4 9; </tr> 3 8; </table> 2 7; </body> 1 2; </b> 1 4; </html> 0 1; " TOLD
   s" so does one that waits for the body with them" T-LABEL
   s" <i><b></i></br><table><tr><td>1"
   s" <html> 0 1 1; <body> 1 2 2; <i> 2 3 3; <b> 2 4 4; </i> 2 3; <table> 2 6 6; <tr> 3 7 7; <td> 4 8 8; 1 5 9; </td> 4 8; </tr> 3 7; </table> 2 6; </body> 1 2; </b> 1 4; </html> 0 1; " TOLD
   s" a link that eight blocks take past a b shares serials with it, and holds in a later cell" T-LABEL
   s" <a><b><div><div><div><div><div><div><div><div><a><font></div>x</a><table><td>x"
   s" <html> 0 1 1; <body> 1 2 2; <a> 2 3 3; <b> 2 4 4; <div> 2 5 5; <div> 3 6 6; <div> 4 7 7; <div> 5 8 8; <div> 6 9 9; <div> 7 10 10; <div> 8 11 11; <div> 9 12 12; </b> 10 4; </a> 10 3; <b> 10 3 3; <a> 10 4 4; <a> 10 17 17; <font> 10 18 18; </div> 9 12; x 9 20; </a> 9 17; <table> 9 22 22; <td> 10 23 18; x 11 24; </td> 10 23; </table> 9 22; </div> 8 11; </div> 7 10; </div> 6 9; </div> 5 8; </div> 4 7; </div> 3 6; </div> 2 5; </body> 1 2; </font> 1 18; </a> 1 4; </b> 1 3; </html> 0 1; " TOLD ;
: NO-SITE ( ^HTML-STREAM:reader n -- ) {: c:^ count:n :}
   count 0 ?do c HTML-STREAM:NEXT TTRUE loop
   [: c HTML-STREAM:SITE 2drop 2drop ;] catch E-STR-BOUNDS T= ;
\ A start has a site where the page writes it, and none where an event comes between
\ its tag and the body it waits for.
: PLACED ( -- )
   s" a start told where the page writes it has a site" T-LABEL
   s" <body><p><b>x<p>y" HTML-STREAM:OPEN {: c:^ :}
   [: 4 0 ?do c HTML-STREAM:NEXT TTRUE loop
      c HTML-STREAM:SITE 3 T= 0 T= 3 T= 9 T= ;] [: c HTML-STREAM:CLOSE ;] finally
   s" and none where it waited for the body" T-LABEL
   s" <b>x" HTML-STREAM:OPEN {: d:^ :}
   [: d 3 NO-SITE ;] [: d HTML-STREAM:CLOSE ;] finally ;
: TABLE-END? ( HTML-STREAM:stream-event -- bool )
   MATCH HTML-STREAM:stream-event
      start OF 2drop drop false ENDOF end OF s" table" STR:= ENDOF text OF 2drop false ENDOF
   ;MATCH ;
: TABLE? ( ^HTML-STREAM:reader -- bool ) HTML-STREAM:EVENT-TAG-ID s" table" HTML-STREAM:TAG-ID = ;
\ SITE's second number at the end of the page's first table.
: TABLE-PHASE ( str -- n )
   HTML-STREAM:OPEN {: c:^ :}
   [: begin c HTML-STREAM:NEXT TTRUE c HTML-STREAM:EVENT TABLE-END? until c HTML-STREAM:SITE 2drop nip ;]
   [: c HTML-STREAM:CLOSE ;] finally ;
: PHASED ( -- )
   s" a table that changes no formatting element round it is passed in one step" T-LABEL
   s" <b>x<table><tr><td><i>y</i><td>z</table></b>" TABLE-PHASE 3 T=
   s" so is one before any text of the element round it" T-LABEL
   s" <b><table><tr><td>y</table></b>" TABLE-PHASE 3 T=
   s" one that leaves an element open is read through" T-LABEL
   s" <table><b><tr><td>y</table>z" TABLE-PHASE 3 4 + T=
   s" and so is one that leaves two" T-LABEL
   s" <table><b><i><tr><td>y</table>z" TABLE-PHASE 3 4 + T= ;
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
\ A copy made at each event reads what its original then reads, and ends the
\ marks they share for itself alone.
: LOOK-ON ( ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: c:^ a:^ b:^ :}
   c HTML-STREAM:LOOK {: look:^ :}
   [: look a DRAIN ;] [: look HTML-STREAM:CLOSE ;] finally
   c b DRAIN b VEC:BYTES a VEC:BYTES T$= ;
: LOOK-AT ( str n -- bool ) {: page:str n:n :}
   page HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: true n 0 ?do c HTML-STREAM:NEXT and loop dup if c a b LOOK-ON then ;]
   [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
: LOOK-MARKS ( -- )
   s" a copy at any event of a page with formatting leaves its original" T-LABEL
   1 begin s" <b><b><p><I><Custom>x</b>y<a id=1>z<p>u</a><table><td><b>v</table></custom>w" over LOOK-AT while 1+ repeat 1 > TTRUE ;
\ Repeated closes of the same borrowed name, then a new local occurrence.
: MANY-LOOK-ON ( ^VEC:vector<u8> -- ) {: page:^ :}
   1000 0 do s" <UNKNOWN>" page ADD loop s" x" page ADD
   1000 0 do s" </UNKNOWN>" page ADD loop s" <UNKNOWN>y</UNKNOWN>" page ADD
   page VEC:BYTES HTML-STREAM:OPEN {: c:^ :}
   [: 1002 0 do c HTML-STREAM:NEXT TTRUE loop ;] catch {: fault:n :}
   fault 0<> if c HTML-STREAM:CLOSE fault throw then
   c HTML-STREAM:LOOK {: look:^ :}
   [: 0 begin look HTML-STREAM:NEXT while look ID-CHECK 1+ repeat 1006 T= c HTML-STREAM:SERIAL 1002 T= ;]
   [: look HTML-STREAM:CLOSE c HTML-STREAM:CLOSE ;] finally ;
: MANY-LOOK ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: page:^ :}
   [: page MANY-LOOK-ON ;] [: page VEC:DELETE ;] finally ;
\ Resume starts at the same lexical table, with a saved ancestor path and
\ the same duplicate-root recovery state. Compare events and exact depths.
\ Three elements are open where it resumes, and their ends have no serial there.
: HERE+ ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   c HTML-STREAM:SERIAL {: serial:n :}
   c HTML-STREAM:DEPTH v BYTE+ serial 3 <= if 0 else serial then v BYTE+ c HTML-STREAM:EVENT v FRAMED ;
: DEPTH-DRAIN ( ^HTML-STREAM:reader ^VEC:vector<u8> -- ) {: c:^ v:^ :}
   begin c HTML-STREAM:NEXT while c v HERE+ repeat ;
: SAVED-ANCESTOR ( n -- str ) {: i:n :}
   i 0= if s" html" exit then i 1 = if s" body" exit then s" outer" ;
: RESUME-ON ( str ^HTML-STREAM:reader ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: source:str c:^ a:^ b:^ :}
   4 0 do c HTML-STREAM:NEXT TTRUE loop
   c HTML-STREAM:SITE {: pos:n phase:n discarded:n before:n :}
   source pos phase discarded before 3 ['] SAVED-ANCESTOR HTML-STREAM:RESUME {: resumed:^ :}
   c a HERE+ c a DEPTH-DRAIN
   [: resumed b DEPTH-DRAIN ;] [: resumed HTML-STREAM:CLOSE ;] finally
   a VEC:BYTES b VEC:BYTES T$= ;
: RESUMING ( -- )
   s" <!--prefix--><OUTER><html><table><tr><td>z</td></tr></table></html></OUTER><p>end" {: source:str :}
   source HTML-STREAM:OPEN {: c:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :} HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: source c a b RESUME-ON ;] [: c HTML-STREAM:CLOSE a VEC:DELETE b VEC:DELETE ;] finally ;
: REST-TOLD ( ^HTML-STREAM:reader str -- ) {: c:^ expected:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: begin c HTML-STREAM:NEXT while c v TOLD+ repeat v VEC:BYTES expected T$= ;] [: v VEC:DELETE ;] finally ;
\ The page, whose table stands straight in its body, resumed there.
: RESUME-TABLE ( str -- ^HTML-STREAM:reader ) {: page:str :}
   page HTML-STREAM:OPEN {: c:^ :}
   [: begin c HTML-STREAM:NEXT TTRUE c TABLE? until c HTML-STREAM:SITE ;] [: c HTML-STREAM:CLOSE ;] finally
   {: pos:n phase:n discarded:n before:n :}
   page pos phase discarded before 2 ['] SAVED-ANCESTOR HTML-STREAM:RESUME ;
: RESUMED-FORMATS ( -- )
   s" the end of an element open where a cursor resumed is not told, and its serials run behind" T-LABEL
   s" <a><i></a><table></i>1" {: page:str :}
   page s" <html> 0 1 1; <body> 1 2 2; <a> 2 3 3; <i> 2 4 4; </a> 2 3; <table> 2 6 6; </i> 3 4; 1 3 8; </table> 2 6; </body> 1 2; </html> 0 1; " TOLD
   page RESUME-TABLE {: c:^ :}
   [: c s" <table> 2 6 6; 1 3 7; </table> 2 6; </body> 1 0; </html> 0 0; " REST-TOLD ;] [: c HTML-STREAM:CLOSE ;] finally ;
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
\ An allocator over the heap refuses the request ASKS counts down to, and BLOCKS-OUT
\ counts those it has out.
variable ASKS
variable BLOCKS-OUT
: ASKED ( -- ) -1 ASKS +! ASKS @ 0= if ARENA:E-LIMIT throw then ;
: REFUSING-ALLOC ( ^u8 n -- ^u8 ) nip ASKED HEAP:ALLOCATOR swap ALLOC:BYTES drop 1 BLOCKS-OUT +! ;
: REFUSING-RESIZE ( ^u8 ^u8 n n -- ^u8 ) {: state:^ block:^ old:n new:n :}
   ASKED HEAP:ALLOCATOR block old new ALLOC:RESIZE drop ;
: REFUSING-FREE ( ^u8 ^u8 -- ) nip HEAP:ALLOCATOR swap ALLOC:FREE -1 BLOCKS-OUT +! ;
: REFUSING ( ^ARENA:arena -- ^ALLOC:allocator ) {: a:^ :}
   a ARENA:ALLOCATOR [type] ALLOC:allocator ALLOC:NEW {: al:^ :}
   a BYTE-VIEW [: REFUSING-ALLOC ;] [: REFUSING-RESIZE ;] [: REFUSING-FREE ;] al ALLOC:INIT al ;
\ Whether the run makes so many requests. The last is refused.
: REFUSED? ( [ -- ] n -- bool ) {: run nth:n :}
   BLOCKS-OUT @ {: before:n :} nth ASKS ! run catch {: fault:n :} 0 ASKS !
   BLOCKS-OUT @ before T=
   fault 0= fault ARENA:E-LIMIT = or TTRUE fault 0<> ;
: EACH-REFUSED ( [ -- ] -- ) {: run :} 1 begin run over REFUSED? while 1+ repeat 1 > TTRUE ;
\ A copy reads on from a table's start to the page's end, and the cursor passes the table.
: LIMITED-PASS ( ^HTML-STREAM:reader -- ) {: c:^ :}
   c HTML-STREAM:LOOK {: look:^ :}
   [: begin look HTML-STREAM:NEXT TTRUE look HTML-STREAM:EVENT TABLE-END? until look HTML-STREAM:SITE
      begin look HTML-STREAM:NEXT while repeat ;] [: look HTML-STREAM:CLOSE ;] finally
   {: pos:n phase:n discarded:n before:n :} c pos phase discarded before HTML-STREAM:SEEK ;
: LIMITED-DRAIN ( ^HTML-STREAM:reader -- ) {: c:^ :}
   begin c HTML-STREAM:NEXT while
      c TABLE? c HTML-STREAM:EVENT TABLE-END? 0= and if c LIMITED-PASS then
   repeat ;
\ Formatting tags that wait for the body, more of them than a block of marks holds, two
\ alike but in how their value is written, and unknown names, which are copied.
: LIMITED-CURSOR ( ^ALLOC:allocator -- ) {: al:^ :}
   s" <b id='x&amp;y'><i><title>t</title><b id='x&#38;y'><u><s><em><tt><big><code><font><small><strong><strike><nobr><i><u><s><em><tt><ONE><TWO><THREE><FOUR><FIVE><SIX><SEVEN><EIGHT><NINE>x<table><b><tr><td>z</table>w</ONE><TEN/><TEN>y</TEN>"
   al HTML-STREAM:OPEN-WITH {: c:^ :}
   [: c LIMITED-DRAIN ;] [: c HTML-STREAM:CLOSE ;] finally ;
: LIMITED-RESUME ( ^ALLOC:allocator -- ) {: al:^ :}
   s" <html><body><outer><table>x</table></outer></body></html>" {: source:str :}
   source 19 3 0 3 3 ['] SAVED-ANCESTOR al HTML-STREAM:RESUME-WITH {: c:^ :}
   [: c LIMITED-DRAIN ;] [: c HTML-STREAM:CLOSE ;] finally ;
: LIMITED ( ^ARENA:arena -- ) REFUSING {: al:^ :} 0 BLOCKS-OUT !
   s" a cursor, its copy and its SEEK refused any one request leave no block" T-LABEL
   [: al LIMITED-CURSOR ;] EACH-REFUSED
   s" nor does a resumed one" T-LABEL [: al LIMITED-RESUME ;] EACH-REFUSED ;
: REFUSED-LOOKS ( ^ARENA:arena -- ) REFUSING {: al:^ :}
   s" a copy refused any one request leaves no block" T-LABEL
   0 ASKS ! 0 BLOCKS-OUT ! s" <b id=1><p><i>x" al HTML-STREAM:OPEN-WITH {: c:^ :}
   [: 6 0 do c HTML-STREAM:NEXT TTRUE loop
      [: c HTML-STREAM:LOOK HTML-STREAM:CLOSE ;] EACH-REFUSED ;] [: c HTML-STREAM:CLOSE ;] finally
   BLOCKS-OUT @ 0 T= ;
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
   page 0 VEC:RESIZE s" <div><b>" page ADD 498 0 do s" <span>" page ADD loop s" x" page ADD last page ADD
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

\ Whether the page has formatting tags, which OPEN reads it without.
TYPED-VARIABLE FORMATS bool
\ A body begun for formatting tags alone, which OPEN's tree lacks, is left out.
: END+ ( str ^VEC:vector<u8> -- )
   {: name:str v:^ :}
   s\" \x01body\x05" {: bare:str :}
   FORMATS @ name s" body" STR:= and v VEC:BYTES bare STR:ENDS-WITH? and if
      v v VEC:COUNT bare STR:LEN - VEC:RESIZE-N exit then
   s\" \x02" v ADD name v ADD s\" \x05" v ADD ;

\ Whether an element is compared: no formatting one, nor an ordinary one begun in
\ one, which is told in the blocks too.
: COMPARED? ( str -- bool ) {: name:str :}
   FORMATS @ 0= if true exit then
   name s" a" STR:= name s" b" STR:= or name s" font" STR:= or name s" nobr" STR:= or
   name s" svg" STR:= or name s" path" STR:= or 0= ;

\ The node, a text or an element with the elements and texts in it.
: NODE+ ( HTML:node -- )
   {: x:HTML:node :}
   x HTML:NAME$ {: name:str :}
   name STR:LEN 0= if x WANT @ HTML:TEXT exit then
   name COMPARED? if name WANT @ [: x swap HTML:ATTR$ ;] START+ then
   x s" *|text()" [: RECURSE ;] HTML:EACH
   name COMPARED? if name WANT @ END+ then ;

: WALK ( HTML:document -- )
   {: d:HTML:document :}
   [: d HTML:ROOT s" *|text()" [: NODE+ ;] HTML:EACH ;]
   [: d HTML:DELETE ;] finally ;

\ OPEN's code for a page, and the walk of its tree.
: OPENED ( str -- n )
   WANT @ 0 VEC:RESIZE
   [: s" " HTML:OPEN WALK ;] catch ;

: VALUE$ ( str str -- str bool )
   HTML-STREAM:ATTR {: raw:str has:bool :}
   VALUE @ 0 VEC:RESIZE
   raw true [: VALUE @ ADD ;] HTML-STREAM:TEXT
   VALUE @ VEC:BYTES has ;

: EVENT+ ( HTML-STREAM:stream-event -- )
   MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :}
         name COMPARED? if
            name GOT @ [: attrs swap VALUE$ ;] START+
            empty if name GOT @ END+ then
         then ENDOF
      end OF {: name:str :} name COMPARED? if name GOT @ END+ then ENDOF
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
\ Those from OPEN-TAGS on leave raw text, or a quote, open.
: TAGS ( n -- str )
   case
      0 of s" <p>" endof
      1 of s" </p>" endof
      2 of s" <table><tr><td>" endof
      3 of s" <td>" endof
      4 of s" </table>" endof
      5 of s" <ul><li>" endof
      6 of s" <li>" endof
      7 of s" </ul>" endof
      8 of s" <input checked disabled=no class>" endof
      9 of s" <br/>" endof
      10 of s" <div/>" endof
      11 of s" <title>t &lt; <q></title>" endof
      12 of s" <script>if (a<b) '</b>' <!-- <script> </script> --></script>" endof
      13 of s" </style>" endof
      14 of s" <html id=h>" endof
      15 of s" <head>" endof
      16 of s" </head>" endof
      17 of s" <body class=c>" endof
      18 of s" </body>" endof
      19 of s" </html>" endof
      20 of s" <textarea>&amp;<p></textarea>" endof
      21 of s" <svg><path/></svg>" endof
      22 of s" <option>o" endof
      23 of s" <plaintext>" endof
      s" <style>a>b{}" swap
   endcase ;
23 constant OPEN-TAGS

: FORMAT-TAGS ( n -- str )
   case
      0 of s" <b class='x &amp; y' ID=q>" endof
      1 of s" </b>" endof
      2 of s\" <a href=\"?a>b&copy=1\">" endof
      3 of s" </a>" endof
      4 of s" <a id=1 id=2 href>" endof
      5 of s" <b/>" endof
      6 of s" <font class=x>" endof
      7 of s" </font>" endof
      s" <nobr>" swap
   endcase ;

: TEXTS ( n -- str )
   case
      0 of s" q" endof
      1 of s"  " endof
      2 of s\" \n" endof
      3 of s" &amp;" endof
      4 of s" &eacute" endof
      5 of s" &#233;" endof
      6 of s" &#x20AC" endof
      7 of s" &notit;&" endof
      8 of s" </>" endof
      9 of s" <!-- a -- <p> -->" endof
      10 of s" <!-->" endof
      11 of s" <!DOCTYPE html>" endof
      12 of s" <!x>" endof
      13 of s" <?xml version='1.0'?>" endof
      14 of s" >" endof
      15 of s" <meta name=charset>" endof
      16 of s" '" endof
      17 of s" <" endof
      18 of s" </" endof
      s" <p class='" swap
   endcase ;
17 constant OPEN-TEXTS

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
      9 of s" <?xml version='1.0' encoding='windows-1250'?>" endof
      10 of s" <meta name=a content=b>" endof
      s" <title><meta charset=big5></title><metadata charset=big5>" swap
   endcase ;
11 constant META-TAGS

\ What OPEN reads: the page, a comment as long in place of each formatting tag.
TYPED-VARIABLE BARE ^VEC:vector<u8>
FRESH BARE !
: FRAGMENT ( str -- ) {: text:str :} text PAGE @ ADD text BARE @ ADD ;
: FORMAT-FRAGMENT ( str -- ) {: tag:str :}
   tag PAGE @ ADD s" <!" BARE @ ADD tag STR:LEN 3 ?do s"  " BARE @ ADD loop s" >" BARE @ ADD ;
\ Blanks that put what follows past the bytes the prescan reads.
: PADDING ( -- ) 16 0 ?do s"                                                                 " FRAGMENT loop ;

\ A page with formatting tags has no fragment that would make text of one, and
\ no ordinary element left open, which a formatting one's end tag would end.
: DRAW-FRAGMENT ( -- )
   16 PROP:RND%
   case
      0 of FORMATS @ if META-TAGS else 12 then PROP:RND% METAS FRAGMENT endof
      1 of PADDING endof
      2 of 13 PROP:RND% CHARACTERS FRAGMENT endof
      3 of 13 PROP:RND% CHARACTERS FRAGMENT endof
      dup 9 < if FORMATS @ if OPEN-TEXTS else 20 then PROP:RND% TEXTS FRAGMENT else
         FORMATS @ if
            OPEN-TAGS 9 + PROP:RND% dup 9 < if FORMAT-TAGS FORMAT-FRAGMENT else 9 - TAGS FRAGMENT then
         else OPEN-TAGS 2 + PROP:RND% TAGS FRAGMENT then
      then
   endcase ;

\ Every page ends by closing a tag left open, in its quotes or not: the tree may
\ show a trace of a tag the page ends in, which gives no event. So no page is
\ two byte-order marks alone, of which the tree keeps one.
: FINISH ( -- ) s" '>'>" FRAGMENT ;

: PAGE-AGREES? ( -- bool )
   PAGE @ 0 VEC:RESIZE BARE @ 0 VEC:RESIZE 2 PROP:RND% 0<> FORMATS !
   begin 24 PROP:MORE? while DRAW-FRAGMENT repeat FINISH
   PAGE$ PROP:NOTE
   READ {: code:n :} code BARE @ VEC:BYTES OPENED s" code" PROP:AGREE
   code 0= if GOT @ VEC:BYTES WANT @ VEC:BYTES s" events" PROP:AGREE$ then
   true ;

: DRAWN-PAGES ( -- )
   4000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" a drawn page's events are a walk of HTML:OPEN's tree" T-LABEL
   CONFIG [: PAGE-AGREES? ;] PROP:CHECK TTRUE ;

\ ---- the standard's tree ---------------------------------------------------

\ html.spec.whatwg.org, 13.2.4.2 and 13.2.4.3 and, of 13.2.6.4, "in body", "in
\ table", "in table body", "in row" and "in cell", for the tags drawn here. A
\ node holds its parent alone: nothing here asks for the order of siblings.
1 constant N-HTML
2 constant N-BODY
3 constant N-P
4 constant N-DIV
5 constant N-TABLE
6 constant N-TBODY
7 constant N-TR
8 constant N-TD
9 constant N-SPAN
10 constant N-B
11 constant N-I
12 constant N-A
13 constant N-FONT
14 constant N-U
STRUCTURE node DERIVE addr
   FIELD parent n
   FIELD kind n
   FIELD attrs n
;STRUCTURE
ENUM mode DERIVE eq in-body in-table in-tbody in-row in-cell ;ENUM
TYPED-VARIABLE NODES ^VEC:vector<node>
TYPED-VARIABLE STACK ^VEC:vector<n>
\ The list of active formatting elements, -1 for a marker.
TYPED-VARIABLE ACTIVE ^VEC:vector<n>
TYPED-VARIABLE MODE mode
TYPED-VARIABLE FOSTER bool
\ How often the list held three alike, and on this page the algorithm ran its eight
\ rounds; EIGHT-PAGES counts the pages where it did.
variable ARKS
variable EIGHTS
variable EIGHT-PAGES
: NO-NODES ( -- ^VEC:vector<node> ) HEAP:ALLOCATOR 0 [type] node VEC:NEW ;
: NUMBERS ( -- ^VEC:vector<n> ) HEAP:ALLOCATOR 0 [type] n VEC:NEW ;
NO-NODES NODES !
NUMBERS STACK !
NUMBERS ACTIVE !

: LAST ( ^VEC:vector<n> -- n ) dup VEC:COUNT 1- VEC:AT @ ;
: PUT ( n ^VEC:vector<n> -- ) VEC:PUSH ! ;
: CUT-LAST ( ^VEC:vector<n> -- ) dup VEC:COUNT 1- VEC:RESIZE-N ;
: WHERE ( n ^VEC:vector<n> -- n ) {: x:n v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT @ x = if i unloop exit then loop -1 ;
: TAKE-AT ( n ^VEC:vector<n> -- ) {: at:n v:^ :}
   v VEC:COUNT 1- at ?do v i 1+ VEC:AT @ v i VEC:AT ! loop v CUT-LAST ;
: PUT-AT ( n n ^VEC:vector<n> -- ) {: x:n at:n v:^ :}
   0 v PUT
   at v VEC:COUNT 1- ?do i at > if v i 1- VEC:AT @ v i VEC:AT ! then -1 +loop x v at VEC:AT ! ;
: TAKE ( n ^VEC:vector<n> -- ) {: x:n v:^ :} x v WHERE dup 0< if drop else v TAKE-AT then ;
: NODE ( n -- ^node ) {: at:n :} NODES @ at VEC:AT ;
: KIND ( n -- n ) NODE NODE-KIND @ ;
: CURRENT ( -- n ) STACK @ LAST ;
: ADD-NODE ( n n n -- n ) {: parent:n kind:n attrs:n :}
   parent kind attrs NODE-MAKE NODES @ VEC:PUSH ! NODES @ VEC:COUNT 1- ;
: IN? ( mode -- bool ) MODE @ MODE-EQ ;
: FORMAT? ( n -- bool ) N-B >= ;
: SPECIAL? ( n -- bool ) {: kind:n :} kind N-HTML >= kind N-TD <= and ;
: ROWS? ( n -- bool ) {: kind:n :} kind N-TABLE >= kind N-TR <= and ;
: LISTED? ( n -- bool ) ACTIVE @ WHERE 0< 0= ;

\ "The appropriate place for inserting a node", given a target.
: HOME ( n -- n ) {: target:n :}
   FOSTER @ target KIND ROWS? and 0= if target exit then
   STACK @ VEC:COUNT 1- begin dup STACK @ swap VEC:AT @ KIND N-TABLE <> while 1- repeat
   STACK @ swap VEC:AT @ NODE NODE-PARENT @ ;
: INSERT ( n n -- ) {: kind:n attrs:n :} CURRENT HOME kind attrs ADD-NODE STACK @ PUT ;
: POP-TO ( n -- ) {: kind:n :} begin CURRENT KIND STACK @ CUT-LAST kind = until ;
\ An element has no scope past a table or a cell.
: IN-SCOPE? ( n -- bool ) {: kind:n :}
   0 STACK @ VEC:COUNT 1- ?do
      STACK @ i VEC:AT @ KIND {: at:n :}
      at kind = if true unloop exit then
      at N-HTML = at N-TABLE = or at N-TD = or if false unloop exit then
   -1 +loop false ;
: CLEAR-TO ( n -- ) {: kind:n :} begin CURRENT KIND kind <> while STACK @ CUT-LAST repeat ;
: CLEAR-ACTIVE ( -- ) begin ACTIVE @ LAST ACTIVE @ CUT-LAST -1 = until ;

: STANDS? ( n -- bool ) {: entry:n :} entry 0< if true else entry STACK @ WHERE 0< 0= then ;
: REOPEN ( n -- ) {: at:n :}
   ACTIVE @ at VEC:AT {: entry:^ :} entry @ NODE {: old:^ :}
   old NODE-KIND @ old NODE-ATTRS @ INSERT CURRENT entry ! ;
: RECONSTRUCT ( -- )
   ACTIVE @ VEC:COUNT begin dup 0<> if ACTIVE @ over 1- VEC:AT @ STANDS? 0= else false then while 1- repeat
   ACTIVE @ VEC:COUNT swap ?do i REOPEN loop ;
\ The Noah's Ark clause.
: ARK ( n n -- ) {: kind:n attrs:n :}
   0 -1 ACTIVE @ VEC:COUNT begin 1- dup 0< if false else ACTIVE @ over VEC:AT @ 0< 0= then while
      {: seen:n first:n at:n :} ACTIVE @ at VEC:AT @ NODE {: node:^ :}
      node NODE-KIND @ kind = node NODE-ATTRS @ attrs = and if seen 1+ at else seen first then at
   repeat drop {: seen:n first:n :}
   seen 3 >= if first ACTIVE @ TAKE-AT 1 ARKS +! then ;
: ACTIVATE ( n n -- ) {: kind:n attrs:n :} kind attrs INSERT kind attrs ARK CURRENT ACTIVE @ PUT ;
\ The newest entry of the kind after the last marker, or -1.
: ENTRY ( n -- n ) {: kind:n :}
   ACTIVE @ VEC:COUNT begin 1- dup 0< if exit then
      ACTIVE @ over VEC:AT @ {: node:n :}
      node 0< if drop -1 exit then node KIND kind = if drop node exit then
   again ;

\ "Any other end tag".
: OTHER-END ( n -- ) {: kind:n :}
   STACK @ VEC:COUNT 1- begin
      STACK @ over VEC:AT @ KIND {: at:n :}
      at kind = if STACK @ swap VEC:RESIZE-N exit then
      at SPECIAL? if drop exit then 1-
   again ;
\ The topmost special element over the formatting one, or -1.
: FURTHEST ( n -- n ) STACK @ WHERE {: at:n :}
   STACK @ VEC:COUNT at ?do STACK @ i VEC:AT @ dup KIND SPECIAL? if unloop exit then drop loop -1 ;
\ Whether a table stands over the element.
: SHUT-OFF? ( n -- bool ) STACK @ WHERE {: at:n :}
   STACK @ VEC:COUNT at ?do STACK @ i VEC:AT @ KIND dup N-TABLE = swap N-TD = or if true unloop exit then loop false ;
: CLONE ( n n -- n ) {: node:n parent:n :} node NODE {: old:^ :}
   parent old NODE-KIND @ old NODE-ATTRS @ ADD-NODE ;
variable BOOKMARK
: FORGET ( n -- ) {: at:n :}
   at ACTIVE @ TAKE-AT at BOOKMARK @ < if -1 BOOKMARK +! then ;
\ The inner loop: the nodes from the block down to the formatting element.
: INNER ( n n n -- n ) {: format:n block:n common:n :}
   block block STACK @ WHERE 1 begin
      {: last:n above:n count:n :} above 1- {: at:n :} STACK @ at VEC:AT @ {: node:n :}
      node format = if last exit then
      count 3 > node LISTED? and if node ACTIVE @ WHERE FORGET then
      node LISTED? 0= if at STACK @ TAKE-AT last else
         node common CLONE {: new:n :}
         node ACTIVE @ WHERE {: entry:n :} new ACTIVE @ entry VEC:AT ! new STACK @ at VEC:AT !
         last block = if entry 1+ BOOKMARK ! then
         new last NODE NODE-PARENT ! new
      then at count 1+
   again ;
: ADOPT-CHILDREN ( n n -- ) {: from:n to:n :}
   NODES @ VEC:COUNT 0 ?do i NODE NODE-PARENT dup @ from = if to swap ! else drop then loop ;
: ROUND ( n n -- ) {: format:n block:n :}
   STACK @ format STACK @ WHERE 1- VEC:AT @ {: common:n :}
   format ACTIVE @ WHERE BOOKMARK !
   format block common INNER common HOME swap NODE NODE-PARENT !
   format -1 CLONE {: new:n :} block new ADOPT-CHILDREN block new NODE NODE-PARENT !
   format ACTIVE @ WHERE FORGET new BOOKMARK @ ACTIVE @ PUT-AT
   format STACK @ TAKE new block STACK @ WHERE 1+ STACK @ PUT-AT ;
\ "The adoption agency algorithm".
: ADOPTION ( n -- ) {: kind:n :}
   CURRENT KIND kind = CURRENT LISTED? 0= and if STACK @ CUT-LAST exit then
   8 0 do
      kind ENTRY {: format:n :}
      format 0< if kind OTHER-END unloop exit then
      format STANDS? 0= if format ACTIVE @ TAKE unloop exit then
      format SHUT-OFF? if unloop exit then
      format FURTHEST {: block:n :}
      block 0< if STACK @ format STACK @ WHERE VEC:RESIZE-N format ACTIVE @ TAKE unloop exit then
      format block ROUND
   loop 1 EIGHTS +! ;

: CLOSE-P ( -- ) N-P IN-SCOPE? if N-P POP-TO then ;
: START-A ( n -- ) {: attrs:n :}
   N-A ENTRY {: old:n :} old 0< 0= if
      N-A ADOPTION old ACTIVE @ TAKE old STACK @ TAKE
   then RECONSTRUCT N-A attrs ACTIVATE ;
: BODY-START ( n n -- ) {: kind:n attrs:n :}
   kind SPECIAL? if CLOSE-P kind attrs INSERT exit then
   kind N-A = if attrs START-A exit then
   RECONSTRUCT kind attrs kind FORMAT? if ACTIVATE else INSERT then ;
: BODY-END ( n -- ) {: kind:n :}
   kind FORMAT? if kind ADOPTION exit then
   kind N-SPAN = if kind OTHER-END exit then
   kind IN-SCOPE? if kind POP-TO then ;
\ Runs the quotation with foster parenting on, as "in table" has it.
: FOSTERED ( [ -- ] -- ) true FOSTER ! execute false FOSTER ! ;
: TABLES? ( -- bool ) construct mode in-body IN? construct mode in-cell IN? or 0= ;
\ "Close the cell".
: END-CELL ( -- ) N-TD POP-TO CLEAR-ACTIVE construct mode in-row MODE ! ;
: END-ROW ( -- ) N-TR CLEAR-TO STACK @ CUT-LAST construct mode in-tbody MODE ! ;
\ "Reset the insertion mode appropriately", after a table's end.
: RESET ( -- )
   STACK @ VEC:COUNT 1- begin
      STACK @ over VEC:AT @ KIND {: kind:n :}
      kind N-TD = if drop construct mode in-cell MODE ! exit then
      kind N-BODY = if drop construct mode in-body MODE ! exit then 1-
   again ;
: TR-START ( -- )
   construct mode in-cell IN? if END-CELL then
   construct mode in-row IN? if END-ROW then
   construct mode in-table IN? if N-TABLE CLEAR-TO N-TBODY 0 INSERT then
   N-TBODY CLEAR-TO N-TR 0 INSERT construct mode in-row MODE ! ;
: TD-START ( -- )
   construct mode in-cell IN? if END-CELL then
   construct mode in-row IN? 0= if TR-START then
   N-TR CLEAR-TO N-TD 0 INSERT construct mode in-cell MODE ! -1 ACTIVE @ PUT ;
: TABLE-START ( -- ) N-TABLE 0 BODY-START construct mode in-table MODE ! ;
: TABLE-END ( -- ) construct mode in-cell IN? if END-CELL then N-TABLE POP-TO RESET ;
: M-START ( n n -- ) {: kind:n attrs:n :}
   kind N-TABLE = if TABLE-START exit then
   kind N-TR = if TR-START exit then
   kind N-TD = if TD-START exit then
   TABLES? if [: kind attrs BODY-START ;] FOSTERED else kind attrs BODY-START then ;
: M-END ( n -- ) {: kind:n :}
   kind N-TABLE = if TABLE-END exit then
   kind N-TD = if END-CELL exit then
   TABLES? if [: kind BODY-END ;] FOSTERED else kind BODY-END then ;
\ The elements open over a text, each a kind and its attributes.
TYPED-VARIABLE OVER-IT ^VEC:vector<n>
NUMBERS OVER-IT !
: CODE ( n n -- n ) {: kind:n attrs:n :} kind 16 * attrs + ;
\ The text, its nearest block, 0 in a table, whether it is in a cell, and its
\ formatting elements, the innermost first.
: OVER+ ( str n bool ^VEC:vector<u8> -- ) {: text:str block:n cell:bool v:^ :}
   text v ADD s" :" v ADD block 48 + v BYTE+ cell if s" c" v ADD then
   OVER-IT @ VEC:COUNT 0 ?do OVER-IT @ i VEC:AT @ v BYTE+ loop s\" \n" v ADD ;
\ Gathers the elements from the node up; answers the nearest block.
: OVER ( n -- n ) {: at:n :}
   OVER-IT @ 0 VEC:RESIZE 0 at begin dup 0< 0= while
      {: block:n up:n :} up NODE {: node:^ :} node NODE-KIND @ {: kind:n :}
      kind FORMAT? if kind node NODE-ATTRS @ CODE OVER-IT @ PUT then
      block 0= kind SPECIAL? and if kind else block then node NODE-PARENT @
   repeat drop ;
: IN-CELL? ( -- bool ) ACTIVE @ -1 swap WHERE 0< 0= ;
: M-TEXT ( str -- ) {: text:str :}
   TABLES? if [: RECONSTRUCT CURRENT HOME OVER drop text 0 IN-CELL? WANT @ OVER+ ;] FOSTERED
   else RECONSTRUCT text CURRENT OVER IN-CELL? WANT @ OVER+ then ;
: M-BEGIN ( -- ) WANT @ 0 VEC:RESIZE 0 EIGHTS !
   NODES @ 0 VEC:RESIZE STACK @ 0 VEC:RESIZE ACTIVE @ 0 VEC:RESIZE false FOSTER ! construct mode in-body MODE !
   -1 N-HTML 0 ADD-NODE STACK @ PUT N-BODY 0 INSERT ;

\ ---- what the stream has over a text -----------------------------------------

: KINDS$ ( -- str ) s" html body p div table tbody tr td span b i a font u" ;
: KIND-OF ( str -- n ) {: name:str :}
   KINDS$ 1 begin
      {: rest:str kind:n :} rest 32 STR:CUT {: word:str more:str any:bool :}
      word name STR:= if kind exit then any 0= if 0 exit then more kind 1+
   again ;
\ The number of an attribute's value, none 0.
: DIGIT ( str str -- n ) HTML-STREAM:ATTR {: value:str has:bool :} has if value STR:DATA c@ 48 - else 0 then ;
: ATTRS-OF ( str -- n ) {: attrs:str :} attrs s" id" DIGIT attrs s" class" DIGIT 2 * + ;
\ The elements open in the stream as a reader of it keeps them: the blocks a stack,
\ each with its serial, its marker and its kind, and the formatting elements a list in
\ the order of their serials, each with its serial and its code.
TYPED-VARIABLE OPEN-BLOCKS ^VEC:vector<n>
TYPED-VARIABLE OPEN-FORMS ^VEC:vector<n>
NUMBERS OPEN-BLOCKS !
NUMBERS OPEN-FORMS !
: BLOCK-AT ( n n -- n ) {: nth:n field:n :} OPEN-BLOCKS @ nth 3 * field + VEC:AT @ ;
: FORM-AT ( n n -- n ) {: nth:n field:n :} OPEN-FORMS @ nth 2 * field + VEC:AT @ ;
: BLOCKS-OPEN ( -- n ) OPEN-BLOCKS @ VEC:COUNT 3 / ;
: FORMS-OPEN ( -- n ) OPEN-FORMS @ VEC:COUNT 2 / ;
\ Whether a block open shuts the formatting element with the serial out.
: SHUT-OUT? ( n -- bool ) {: serial:n :}
   BLOCKS-OPEN 0 ?do i 1 BLOCK-AT serial <= serial i 0 BLOCK-AT < and if true unloop exit then loop false ;
\ Gathers the formatting elements that hold, the innermost first; answers the nearest
\ block that is not a span.
: STREAM-OVER ( -- n )
   OVER-IT @ 0 VEC:RESIZE FORMS-OPEN {: forms:n :}
   forms 0 ?do forms 1- i - {: at:n :} at 0 FORM-AT SHUT-OUT? 0= if at 1 FORM-AT OVER-IT @ PUT then loop
   0 BLOCKS-OPEN 0 ?do i 2 BLOCK-AT dup SPECIAL? if nip else drop then loop ;
\ The stream's table holds what the standard moves out of it.
: STREAM-TEXT ( str -- ) {: text:str :}
   text s\" \t" STR:= if exit then
   STREAM-OVER dup ROWS? if drop 0 then text swap
   false BLOCKS-OPEN 0 ?do i 2 BLOCK-AT N-TD = or loop GOT @ OVER+ ;
\ A page's events keep the contract where each of these holds.
: HELD ( bool str -- ) {: held:bool what:str :} held 0= if what PROP:FAIL then ;
: DEEP ( ^HTML-STREAM:reader n -- ) swap HTML-STREAM:DEPTH = s" depth" HELD ;
: FORM-START ( n n -- ) {: serial:n code:n :}
   0 begin dup FORMS-OPEN < if dup 0 FORM-AT serial < else false then while 1+ repeat {: at:n :}
   at FORMS-OPEN = if true else at 0 FORM-AT serial <> then s" a serial of one still open" HELD
   code at 2 * OPEN-FORMS @ PUT-AT serial at 2 * OPEN-FORMS @ PUT-AT ;
: STREAM-START ( ^HTML-STREAM:reader n n -- ) {: c:^ kind:n attrs:n :}
   c BLOCKS-OPEN DEEP c HTML-STREAM:SERIAL {: serial:n :}
   kind FORMAT? if serial kind attrs CODE FORM-START exit then
   serial OPEN-BLOCKS @ PUT c HTML-STREAM:MARKER OPEN-BLOCKS @ PUT kind OPEN-BLOCKS @ PUT ;
: FORM-END ( n n -- ) {: serial:n kind:n :}
   FORMS-OPEN begin 1- dup 0< if drop s" an end without a start" PROP:FAIL then dup 0 FORM-AT serial = until {: at:n :}
   at 1 FORM-AT 16 / kind = s" an end with another's serial" HELD
   at 2 * OPEN-FORMS @ TAKE-AT at 2 * OPEN-FORMS @ TAKE-AT ;
: STREAM-END ( ^HTML-STREAM:reader n -- ) {: c:^ kind:n :}
   c HTML-STREAM:SERIAL {: serial:n :}
   kind FORMAT? if serial kind FORM-END c BLOCKS-OPEN DEEP exit then
   BLOCKS-OPEN 1- {: last:n :} c last DEEP
   last 0 BLOCK-AT serial = last 2 BLOCK-AT kind = and s" blocks that do not nest" HELD
   OPEN-BLOCKS @ last 3 * VEC:RESIZE-N
   last 0<> FORMS-OPEN 0= or s" open behind html" HELD ;
: STREAM-EVENT ( ^HTML-STREAM:reader -- ) {: c:^ :}
   c HTML-STREAM:EVENT MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :} empty 0= if c name KIND-OF attrs ATTRS-OF STREAM-START then ENDOF
      end OF {: name:str :} c name KIND-OF STREAM-END ENDOF
      text OF drop {: text:str :} c BLOCKS-OPEN DEEP text STREAM-TEXT ENDOF
   ;MATCH ;
: STREAM-REST ( ^HTML-STREAM:reader -- ) {: c:^ :} begin c HTML-STREAM:NEXT while c STREAM-EVENT repeat ;
: FORM? ( ^HTML-STREAM:reader -- bool )
   HTML-STREAM:EVENT MATCH HTML-STREAM:stream-event
      start OF 2drop KIND-OF FORMAT? ENDOF end OF KIND-OF FORMAT? ENDOF text OF 2drop false ENDOF
   ;MATCH ;
: NONE-OPEN ( -- ) GOT @ 0 VEC:RESIZE OPEN-BLOCKS @ 0 VEC:RESIZE OPEN-FORMS @ 0 VEC:RESIZE ;
: STREAM-TEXTS ( str -- )
   NONE-OPEN HTML-STREAM:OPEN {: c:^ :}
   [: c STREAM-REST ;] [: c HTML-STREAM:CLOSE ;] finally ;

\ ---- drawn tags ------------------------------------------------------------------

\ The blocks open on the drawn page, a table as its row, and how many spans each
\ may have. A tag is left out where libxml2's blocks and the standard's differ.
TYPED-VARIABLE BLOCKS ^VEC:vector<n>
TYPED-VARIABLE SPANS ^VEC:vector<n>
NUMBERS BLOCKS !
NUMBERS SPANS !
TYPED-VARIABLE AFTER-TEXT bool
TYPED-VARIABLE HAS-BODY bool
: BLOCK ( -- n ) BLOCKS @ LAST ;
: SPAN-COUNT ( -- ^n ) SPANS @ dup VEC:COUNT 1- VEC:AT ;
: ALL-SPANS ( -- n ) 0 SPANS @ VEC:COUNT 0 ?do SPANS @ i VEC:AT @ + loop ;
: ENTER ( n -- ) BLOCKS @ PUT 0 SPANS @ PUT ;
: QUIT-BLOCK ( -- ) BLOCKS @ CUT-LAST SPANS @ CUT-LAST ;
: LEAVE-TO ( n -- ) {: kind:n :} begin BLOCK QUIT-BLOCK kind = until ;
: UNDER ( -- n ) BLOCKS @ VEC:COUNT 2 - ;
\ The innermost block but for a paragraph.
: OUTER ( -- n ) BLOCK N-P = if BLOCKS @ UNDER VEC:AT @ else BLOCK then ;
: ROW? ( -- bool ) BLOCK N-TR = ;
: CELL? ( -- bool ) ROW? 0= N-TR BLOCKS @ WHERE 0< 0= and ;
\ Whether no span is in the innermost block, nor in the one a paragraph is in.
: BARE? ( -- bool )
   SPAN-COUNT @ 0<> if false exit then
   BLOCK N-P = if SPANS @ UNDER VEC:AT @ 0= else true then ;
: TAG+ ( str -- ) PAGE @ ADD false AFTER-TEXT ! ;
: DRAW-START ( n n str -- ) {: kind:n enters:n tag:str :}
   ROW? BLOCK N-P = SPAN-COUNT @ 0<> and or if exit then
   BLOCK N-P = if QUIT-BLOCK then
   tag TAG+ kind 0 M-START enters ENTER true HAS-BODY ! ;
: DRAW-DIVS ( -- ) 1 10 PROP:BETWEEN 0 ?do N-DIV N-DIV s" <div>" DRAW-START loop ;
: DRAW-TR ( -- )
   ROW? if s" <tr>" TAG+ N-TR 0 M-START exit then
   OUTER N-TD = BARE? and if N-TD LEAVE-TO s" <tr>" TAG+ N-TR 0 M-START then ;
: DRAW-TD ( -- )
   ROW? OUTER N-TD = or 0= if exit then
   ROW? 0= if N-TD LEAVE-TO then s" <td>" TAG+ N-TD 0 M-START N-TD ENTER ;
: DRAW-END ( n str -- ) {: kind:n tag:str :} tag TAG+ kind M-END ;
: DRAW-BLOCK-END ( -- )
   BLOCK N-P = if N-P s" </p>" DRAW-END QUIT-BLOCK exit then
   BLOCK N-DIV = if N-DIV s" </div>" DRAW-END QUIT-BLOCK then ;
: DRAW-DIV-END ( -- ) OUTER N-DIV = if N-DIV s" </div>" DRAW-END N-DIV LEAVE-TO then ;
: DRAW-TD-END ( -- ) CELL? if N-TD s" </td>" DRAW-END N-TD LEAVE-TO then ;
: DRAW-TABLE-END ( -- ) N-TR BLOCKS @ WHERE 0< 0= if N-TABLE s" </table>" DRAW-END N-TR LEAVE-TO then ;
: DRAW-SPAN ( -- ) ROW? 0= if s" <span>" TAG+ N-SPAN 0 M-START 1 SPAN-COUNT +! true HAS-BODY ! then ;
\ The stream ends a span of an outer block too, as libxml2 does.
: DRAW-SPAN-END ( -- )
   SPAN-COUNT @ 0<> SPAN-COUNT @ ALL-SPANS = and if N-SPAN s" </span>" DRAW-END -1 SPAN-COUNT +! then ;
: DRAW-BR ( -- )
   s" <br>" TAG+ true HAS-BODY ! TABLES? if [: RECONSTRUCT ;] FOSTERED else RECONSTRUCT then ;
: FORMAT-NAME ( n -- str ) case N-B of s" b" endof N-I of s" i" endof N-A of s" a" endof s" font" swap endcase ;
: ATTR+ ( str n -- ) {: name:str value:n :} value 0<> if name PAGE @ ADD value 48 + PAGE @ BYTE+ then ;
\ The attributes in one order or the other, a repeated one meaning nothing.
: DRAW-FORMAT ( n n n -- ) {: kind:n id:n class:n :}
   s" <" PAGE @ ADD kind FORMAT-NAME PAGE @ ADD
   2 PROP:RND% 0= if s"  id=" id ATTR+ s"  class=" class ATTR+ else
      s"  class=" class ATTR+ s"  ID=" id ATTR+ s"  class=" class ATTR+ then
   s" >" TAG+ kind id class 2 * + M-START ;
: DRAW-FORMATS ( -- )
   4 PROP:RND% case
      0 of N-B 2 PROP:RND% 2 PROP:RND% DRAW-FORMAT endof
      1 of N-I 0 0 DRAW-FORMAT endof
      2 of N-A 2 PROP:RND% 2 PROP:RND% DRAW-FORMAT endof
      N-FONT 0 6 PROP:RND% DRAW-FORMAT
   endcase ;
: DRAW-FORMAT-END ( -- )
   N-B 4 PROP:RND% + {: kind:n :} s" </" PAGE @ ADD kind FORMAT-NAME PAGE @ ADD s" >" TAG+ kind M-END ;
\ Blanks straight in a table are not drawn: a tab, of which nothing is asked.
: DRAW-TAB ( -- ) s\" \t" TAG+ true AFTER-TEXT ! ;
: DRAW-TEXT ( -- )
   AFTER-TEXT @ if exit then
   4 PROP:RND% {: pick:n :} pick 2 >= HAS-BODY @ 0= and if exit then
   pick case 0 of s" x" endof 1 of s" y z" endof 2 of s"  w" endof s"  " swap endcase {: text:str :}
   pick 3 = TABLES? and CURRENT KIND ROWS? and if DRAW-TAB exit then
   text TAG+ true AFTER-TEXT ! text M-TEXT pick 3 <> if true HAS-BODY ! then ;
: DRAW-TAG ( -- )
   30 PROP:RND% case
      0 of N-P N-P s" <p>" DRAW-START endof
      1 of N-P N-P s" <p>" DRAW-START endof
      2 of DRAW-DIVS endof
      3 of N-TABLE N-TR s" <table>" DRAW-START endof
      4 of DRAW-TR endof
      5 of DRAW-TD endof
      6 of DRAW-TD endof
      7 of DRAW-BLOCK-END endof
      8 of DRAW-DIV-END endof
      9 of DRAW-TD-END endof
      10 of DRAW-TABLE-END endof
      11 of DRAW-SPAN endof
      12 of DRAW-SPAN-END endof
      13 of DRAW-BR endof
      dup 20 < if DRAW-FORMATS else dup 24 < if DRAW-FORMAT-END else DRAW-TEXT then then
   endcase ;
: DRAW-PAGE ( n -- ) {: longest:n :}
   PAGE @ 0 VEC:RESIZE s" <!DOCTYPE html>" TAG+ false HAS-BODY !
   BLOCKS @ 0 VEC:RESIZE SPANS @ 0 VEC:RESIZE N-BODY ENTER M-BEGIN
   begin longest PROP:MORE? while DRAW-TAG repeat ;
: FORMATS-AGREE? ( -- bool )
   60 DRAW-PAGE PAGE$ PROP:NOTE PAGE$ STREAM-TEXTS
   EIGHTS @ 0<> if 1 EIGHT-PAGES +! then
   GOT @ VEC:BYTES WANT @ VEC:BYTES s" texts" PROP:AGREE$ true ;
: DRAWN-FORMATS ( -- )
   1500 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" each text of a drawn page has the standard's formatting elements and block" T-LABEL
   CONFIG [: FORMATS-AGREE? ;] PROP:CHECK TTRUE ARKS @ 0 > TTRUE EIGHT-PAGES @ 0 > TTRUE ;

\ ---- drawn elements passed ------------------------------------------------------------

\ A block that SEEK passes leaves what reading it through leaves from its end on:
\ each event with its depth, serial and marker, and the formatting elements open.
: HOLDS? ( HTML-STREAM:stream-event -- bool )
   MATCH HTML-STREAM:stream-event
      start OF {: name:str attrs:str empty:bool :} empty 0= ENDOF end OF drop false ENDOF text OF 2drop false ENDOF
   ;MATCH ;
TYPED-VARIABLE THROUGH ^VEC:vector<u8>
FRESH THROUGH !
TYPED-VARIABLE WERE-BLOCKS ^VEC:vector<n>
TYPED-VARIABLE WERE-FORMS ^VEC:vector<n>
NUMBERS WERE-BLOCKS !
NUMBERS WERE-FORMS !
: COPIED ( ^VEC:vector<n> ^VEC:vector<n> -- ) {: from:^ to:^ :}
   to 0 VEC:RESIZE from VEC:COUNT 0 ?do from i VEC:AT @ to PUT loop ;
: N+ ( n -- ) FMT:INT$ GOT @ ADD s"  " GOT @ ADD ;
: EVENT-REST+ ( ^HTML-STREAM:reader -- ) {: c:^ :}
   c HTML-STREAM:EVENT GOT @ FRAMED c HTML-STREAM:DEPTH N+ c HTML-STREAM:SERIAL N+
   c HTML-STREAM:EVENT HOLDS? if c HTML-STREAM:MARKER N+ then
   FORMS-OPEN 0 ?do i 0 FORM-AT N+ loop ;
\ Reads on to the end of a block so deep and, gathering the rest, to the page's end;
\ answers the site of the block's end.
: READ-ON ( ^HTML-STREAM:reader n -- n n n n ) {: c:^ depth:n :}
   begin c HTML-STREAM:NEXT TTRUE c STREAM-EVENT c HTML-STREAM:DEPTH depth = until
   GOT @ 0 VEC:RESIZE c HTML-STREAM:SITE c EVENT-REST+
   begin c HTML-STREAM:NEXT while c STREAM-EVENT c EVENT-REST+ repeat ;
: AS-READ? ( ^HTML-STREAM:reader n n n n -- bool ) {: c:^ pos:n phase:n discarded:n before:n :}
   WERE-BLOCKS @ OPEN-BLOCKS @ COPIED WERE-FORMS @ OPEN-FORMS @ COPIED
   c HTML-STREAM:DEPTH {: depth:n :} c pos phase discarded before HTML-STREAM:SEEK
   c depth READ-ON 2drop 2drop GOT @ VEC:BYTES THROUGH @ VEC:BYTES STR:= ;
\ The reader stands at the block's start, and is left to pass it where the flag is set.
: PASSES? ( ^HTML-STREAM:reader bool -- bool ) {: c:^ self:bool :}
   OPEN-BLOCKS @ WERE-BLOCKS @ COPIED OPEN-FORMS @ WERE-FORMS @ COPIED
   c HTML-STREAM:LOOK {: look:^ :} [: look c HTML-STREAM:DEPTH READ-ON ;] [: look HTML-STREAM:CLOSE ;] finally
   {: pos:n phase:n discarded:n before:n :}
   THROUGH @ 0 VEC:RESIZE GOT @ VEC:BYTES THROUGH @ ADD
   c HTML-STREAM:LOOK {: copy:^ :}
   [: copy pos phase discarded before AS-READ? ;] [: copy HTML-STREAM:CLOSE ;] finally
   self if c pos phase discarded before AS-READ? and then
   WERE-BLOCKS @ OPEN-BLOCKS @ COPIED WERE-FORMS @ OPEN-FORMS @ COPIED ;
\ A block whose end is told.
: PASSED-BLOCK? ( ^HTML-STREAM:reader -- bool ) {: c:^ :}
   c HTML-STREAM:EVENT HOLDS? c FORM? 0= and ;
: ALL-PASS ( ^HTML-STREAM:reader -- ) {: c:^ :}
   NONE-OPEN begin c HTML-STREAM:NEXT while
      c STREAM-EVENT c PASSED-BLOCK? if c false PASSES? 0= if s" passed otherwise" PROP:FAIL then then
   repeat ;
\ Passes the page's event n where it is such a start; whether there is an event n.
: PASS-AT ( str n -- bool ) {: page:str n:n :}
   NONE-OPEN page HTML-STREAM:OPEN {: c:^ :}
   [: true n 0 ?do c HTML-STREAM:NEXT if c STREAM-EVENT else drop false leave then loop
      dup if c PASSED-BLOCK? if c true PASSES? TTRUE then then ;] [: c HTML-STREAM:CLOSE ;] finally ;
: PASS-EACH ( str -- ) {: page:str :} 1 begin dup page swap PASS-AT while 1+ repeat 1 > TTRUE ;
: PASSING ( -- )
   s" tables in tables are passed as they are read" T-LABEL
   s" <p>a<table><tr><td>b<table><tr><td><b>c</table>d<table><td>e</table></td></tr></table>f<br>g" PASS-EACH
   s" a dl is passed to the start tag that ends it" T-LABEL
   s" <ul><li>a<dl><dt>b<dd><table><tr><td>c</table>d<li>e<dl>f<form>g</form>h</ul>i" PASS-EACH
   s" so is an element an outer end ends, misplaced roots in it" T-LABEL
   s" <div><OUTER><html><table><tr><td>x<html></div></html>y</OUTER>z</html>w" PASS-EACH
   s" and one with raw text, one text ends and those the page's end ends" T-LABEL
   s" <head><title>t&amp;</title><script>s<b></script> u<table><td>v<textarea><i>" PASS-EACH
   s" one that leaves a formatting element open, or ends an older one" T-LABEL
   s" <b>a<div><i>b<p>c</b>d</div>e</i><p>f<table><b><td>g</b></table>h<span><u>k</span>l" PASS-EACH
   s" one left open in a table goes on behind it, and one in a cell does not" T-LABEL
   s" <i>a<table><b id=1><tr><td>c<table><b id=1><tr><td>d</table>e</table>f</b>g" PASS-EACH
   s" one in which two share serials with a third, old and begun in it" T-LABEL
   s" <b><u><i><div><div><div><div><div><div><div><div>a</u></b>c</i>d<p>e" PASS-EACH
   s" <ul><li><b><u><i><div><div><div><div><div><div><div><div>a</u></b><table><td>c</table></i>d</ul>e" PASS-EACH
   s" tags that wait for the body" T-LABEL
   s" <head><a name=top></a><b><title>t</title></head>x<body><p>y</b>z" PASS-EACH
   s" <html><b><frameset><p></b></frameset><td></b><p>x" PASS-EACH
   s" and a frameset with text in it and after it" T-LABEL
   s" <frameset>a<frameset>b</frameset>c<noframes>d</noframes></frameset>e<p>f" PASS-EACH ;
: PASSABLE? ( -- bool )
   40 DRAW-PAGE PAGE$ PROP:NOTE PAGE$ HTML-STREAM:OPEN {: c:^ :}
   [: c ALL-PASS ;] [: c HTML-STREAM:CLOSE ;] finally true ;
: DRAWN-PASSING ( -- )
   60 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" each element of a drawn page is passed as it is read" T-LABEL
   CONFIG [: PASSABLE? ;] PROP:CHECK TTRUE ;

\ ---- what a page costs ---------------------------------------------------------------

: TIMES+ ( str n ^VEC:vector<u8> -- ) {: part:str n:n v:^ :} n 0 ?do part v ADD loop ;
: COST ( [ -- ] ^ARENA:arena -- n ) swap PERF:INSTRUCTIONS ;
\ Whether twice the page takes less than 2.7 times the instructions; true where
\ no count is to be had. The first run is not counted: what the process pays
\ once would hide growth.
: LINEAR? ( [ -- ] [ -- ] ^ARENA:arena -- bool )
   {: some more a:^ :}
   some execute [: some a COST more a COST ;] catch {: code:n :}
   code PERF:E-PMU = if 2drop true exit then code 0<> if code throw then
   {: small:n large:n :} large 10 * small 27 * < {: held:bool :}
   held 0= if s" instructions: " type small . large . cr then held ;

: LONG-VALUES ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   s\" <p><b a=\"" v ADD s" v" n v TIMES+ s\" \" c=1><b c=1 a=\"" v ADD s" v" n v TIMES+ s\" \">" v ADD
   s" <p>x" n 2 / v TIMES+ ;
\ Each tag's id is its number in binary, a b in upper case for a 1.
: LETTER-CASES ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   n 0 ?do s" <font id=" v ADD 14 0 do j i rshift 1 and 0= if s" b" else s" B" then v ADD loop s" >" v ADD loop ;
: REPEATED-NAMES ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   s\" <b a=\"" v ADD s" v" n v TIMES+ s\" \"" v ADD s"  a" n v TIMES+ s" >" v ADD ;
\ Pairs of six letters: after the first in its pair or the second, a 64-bit
\ FNV-1a of font, id and the letters so far has the same low 46 bits, so a
\ table with no secret keeps every id drawn from them in one bucket.
: AIMED$ ( -- str )
   s" mb998d0n5zcqnn8emx8903t48qfb1dgaoahzfzgjxn9dly1tli85ca680gl5kgrchb87cb7x9i512odg5pgxaelahd4ygb1zepfdkg6bmy0ygg08oz188tt69c7erdgn97c0" ;
: AIMED ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   n 0 ?do s" <font id=" v ADD
      11 0 do AIMED$ i 2 * j i rshift 1 and + 6 * 6 STR:SLICE v ADD loop s" >" v ADD loop ;
: LEFT-LINKS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <a><table>" n v TIMES+ ;
: LEFT-ENDS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n v LEFT-LINKS s" <td>" v ADD s" </a>" n 2 * v TIMES+ ;
: OPEN-BOLDS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <b>" n v TIMES+ s" <hr>" n 2 / v TIMES+ ;
: BOLD-TABLES ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <b>" v ADD s" <table><tr><td>" n v TIMES+ s" x" v ADD ;
: BOLD-CELLS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <table><tr><td><b>" n v TIMES+ ;
: TABLES-WITH-BOLD ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <table><b><tr><td>" n v TIMES+ ;

: SPAN-BLOCKS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <b><span>" n v TIMES+ s" <p>x" n v TIMES+ ;
: LEFT-BUTTONS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   s" <p>" v ADD n 0 ?do s" <b id=" v ADD i FMT:INT$ v ADD s" >" v ADD loop s" </p>" v ADD
   s" <p><button></button></p>" n v TIMES+ ;
: UNDER-BOLDS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   n 0 ?do s" <b class=" v ADD i FMT:INT$ v ADD s" >" v ADD loop
   s" <div>y</div><table><tr><td>x</td></table>" n v TIMES+ ;
: BOLD-DIVS ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   n 0 ?do s" <div>" v ADD 4 0 do s" <b class=" v ADD j 4 * i + FMT:INT$ v ADD s" >" v ADD loop loop
   s" </div>x" n v TIMES+ ;
\ Elements begun before eight blocks with three more before each: of their end tags every
\ second takes one past the 24, and the next ends it there.
: NUMBERED ( str n ^VEC:vector<u8> -- ) {: tag:str n:n v:^ :} n 0 ?do tag v ADD i FMT:INT$ v ADD s" >" v ADD loop ;
: OVER-EIGHT ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   s" <b class=" n v NUMBERED
   24 0 do s" <i class=" v ADD i FMT:INT$ v ADD s" >" v ADD i 3 mod 2 = if s" <div>" v ADD then loop ;
: PASSED-24 ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n v OVER-EIGHT s" </b>" n v TIMES+ ;
: PASSED-UNDER ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n v OVER-EIGHT s" <u class=" n v NUMBERED s" </b>" n v TIMES+ ;
: PASSED-CLOSED ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   n v OVER-EIGHT s" <p>" v ADD s" <u class=" n v NUMBERED s" </p>" v ADD s" </b>" n v TIMES+ ;
: PASSED-TABLE ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} s" <table>" v ADD n v PASSED-24 s" </table>x" v ADD ;

\ The events of the page read last.
variable READ-EVENTS
: PASSED-OVER ( ^HTML-STREAM:reader -- ) {: c:^ :} 0 begin c HTML-STREAM:NEXT while 1+ repeat READ-EVENTS ! ;
: LOOKED ( ^HTML-STREAM:reader -- ) {: c:^ :}
   begin c HTML-STREAM:NEXT while c HTML-STREAM:LOOK HTML-STREAM:CLOSE repeat ;
\ As LOOKED, each copy read on to the next event.
: LOOKED-ON ( ^HTML-STREAM:reader -- ) {: c:^ :}
   begin c HTML-STREAM:NEXT while
      c HTML-STREAM:LOOK {: look:^ :} look HTML-STREAM:NEXT drop look HTML-STREAM:CLOSE
   repeat ;
\ The sites of the ends of a page's tables, each in another but the last to end.
TYPED-VARIABLE SITES ^VEC:vector<n>
NUMBERS SITES !
: SITE+ ( ^HTML-STREAM:reader -- ) HTML-STREAM:SITE {: pos:n phase:n discarded:n before:n :}
   pos SITES @ PUT phase SITES @ PUT discarded SITES @ PUT before SITES @ PUT ;
\ The latest site, which goes.
: SITE- ( -- n n n n ) SITES @ {: v:^ :} v VEC:COUNT 4 - {: at:n :}
   v at VEC:AT @ v at 1+ VEC:AT @ v at 2 + VEC:AT @ v at 3 + VEC:AT @ v at VEC:RESIZE-N ;
\ Reads the page, then again, a copy passing each table from its start.
: TABLES-PASSED ( ^HTML-STREAM:reader -- ) {: c:^ :}
   SITES @ 0 VEC:RESIZE c HTML-STREAM:LOOK {: first:^ :}
   begin first HTML-STREAM:NEXT while first HTML-STREAM:EVENT TABLE-END? if first SITE+ then repeat
   first HTML-STREAM:CLOSE
   begin c HTML-STREAM:NEXT while
      c TABLE? if c HTML-STREAM:EVENT HOLDS? else false then if
         c HTML-STREAM:LOOK {: look:^ :} look SITE- HTML-STREAM:SEEK look HTML-STREAM:NEXT TTRUE look HTML-STREAM:CLOSE
      then
   repeat ;
: RUN-OVER ( ^VEC:vector<u8> [ ^HTML-STREAM:reader -- ] -- ) {: page:^ run :}
   page VEC:BYTES HTML-STREAM:OPEN {: c:^ :} [: c run execute ;] [: c HTML-STREAM:CLOSE ;] finally ;
: GROWS ( [ n ^VEC:vector<u8> -- ] [ ^HTML-STREAM:reader -- ] n str ^ARENA:arena -- )
   {: shape run n:n label:str a:^ :} label T-LABEL
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: some:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: more:^ :}
   n some shape execute n 2 * more shape execute
   some ['] PASSED-OVER RUN-OVER READ-EVENTS @ more ['] PASSED-OVER RUN-OVER READ-EVENTS @ swap 27 * 10 / < TTRUE
   [: some run RUN-OVER ;] [: more run RUN-OVER ;] a LINEAR? TTRUE ;
\ A page twice as long has twice the events and costs twice as much, whatever its
\ formatting elements.
: GROWTH ( ^ARENA:arena -- ) {: a:^ :}
   ['] LONG-VALUES ['] PASSED-OVER 250 s" two alike with a long value, over each block" a GROWS
   ['] LETTER-CASES ['] PASSED-OVER 60 s" values that differ in letter case" a GROWS
   ['] REPEATED-NAMES ['] PASSED-OVER 1000 s" a long attribute's name written again" a GROWS
   ['] AIMED ['] PASSED-OVER 512 s" ids aimed at one bucket" a GROWS
   ['] LEFT-LINKS ['] PASSED-OVER 500 s" links left over tables" a GROWS
   ['] LEFT-ENDS ['] PASSED-OVER 250 s" end tags of links left" a GROWS
   ['] OPEN-BOLDS ['] LOOKED 500 s" a copy at each event" a GROWS
   ['] OPEN-BOLDS ['] LOOKED-ON 500 s" a copy at each event, read on" a GROWS
   ['] BOLD-TABLES ['] TABLES-PASSED 60 s" each table in one element passed" a GROWS
   ['] BOLD-CELLS ['] TABLES-PASSED 60 s" each table passed, a tag left open in each cell" a GROWS
   ['] TABLES-WITH-BOLD ['] PASSED-OVER 500 s" tables that leave one open each" a GROWS
   ['] SPAN-BLOCKS ['] PASSED-OVER 500 s" blocks under open elements and spans" a GROWS
   ['] LEFT-BUTTONS ['] PASSED-OVER 500 s" buttons behind elements left open" a GROWS
   ['] UNDER-BOLDS ['] PASSED-OVER 500 s" cells under open elements" a GROWS
   ['] BOLD-DIVS ['] PASSED-OVER 250 s" a text after each block that leaves four open" a GROWS
   ['] PASSED-24 ['] PASSED-OVER 250 s" end tags that take elements past 24 more" a GROWS
   ['] PASSED-UNDER ['] PASSED-OVER 250 s" the same under many open" a GROWS
   ['] PASSED-CLOSED ['] PASSED-OVER 250 s" the same before many closed" a GROWS
   ['] PASSED-TABLE ['] TABLES-PASSED 250 s" a table in which they do, passed" a GROWS ;

public
: RUN ( -- )
   T-RESET CASES MALFORMED REFERENCES REPAIR FORMATTING RANGES PLACED PHASED LOOKING LOOK-CHAIN LOOK-QUEUED LOOK-MARKS MANY-LOOK
   RESUMING RESUMED-FORMATS PASSING ENCODINGS LONG-TOKEN [: LIMITED ;] ARENA:WITH [: REFUSED-LOOKS ;] ARENA:WITH ENDS-TOLD
   2000 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   s" lexical events of generated concatenated independent tokens" T-LABEL
   CONFIG [: PROPERTY ;] PROP:CHECK TTRUE
   DRAWN-PAGES DRAWN-FORMATS DRAWN-PASSING ['] GROWTH ARENA:WITH T-REPORT ;
;package
HTML-STREAM-TEST:RUN
